/*
* Copyright (c) 2026 Calvin Rose
*
* Permission is hereby granted, free of charge, to any person obtaining a copy
* of this software and associated documentation files (the "Software"), to
* deal in the Software without restriction, including without limitation the
* rights to use, copy, modify, merge, publish, distribute, sublicense, and/or
* sell copies of the Software, and to permit persons to whom the Software is
* furnished to do so, subject to the following conditions:
*
* The above copyright notice and this permission notice shall be included in
* all copies or substantial portions of the Software.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
* AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS
* IN THE SOFTWARE.
*/

#ifndef JANET_AMALG
#include "features.h"
#include <janet.h>
#include "codegen.h"
#include "fiber.h"
#include "gc.h"
#include "state.h"
#include "util.h"
#endif

/* Compile bytecode to machine code, one function at a time.
 *
 * Every instruction is translated on its own, in order. Common cases are
 * emitted inline, while the rest is moved out of line after the main code, and
 * either calls the matching function in janet_vm_ops or leaves to the
 * interpreter. */

#ifdef JANET_CODEGEN

#include <stddef.h>
#include <sys/mman.h>
#include <unistd.h>

#if defined(MAP_ANONYMOUS)
#define CODEGEN_MAP_FLAGS (MAP_PRIVATE | MAP_ANONYMOUS)
#elif defined(MAP_ANON)
#define CODEGEN_MAP_FLAGS (MAP_PRIVATE | MAP_ANON)
#else
#define CODEGEN_MAP_FLAGS (MAP_PRIVATE | 0x20)
#endif

typedef enum {
    RAX, RCX, RDX, RBX, RSP, RBP, RSI, RDI,
    R8, R9, R10, R11, R12, R13, R14, R15
} Reg;

/* Registers with a fixed role in compiled code. All of them are callee saved,
 * and only CG_STACK ever changes. */
#define CG_STACK RBX /* fiber->data + fiber->frame */
#define CG_FIBER R12
#define CG_VM R13    /* &janet_vm */
#define CG_OPS R14   /* janet_vm_ops */

/* Condition codes. Flipping the lowest bit negates the condition. */
typedef enum {
    CC_AE = 0x3,
    CC_E = 0x4,
    CC_NE = 0x5,
    CC_BE = 0x6,
    CC_A = 0x7,
    CC_S = 0x8,
    CC_P = 0xA,
    CC_NP = 0xB,
    CC_L = 0xC,
    CC_LE = 0xE,
    CC_G = 0xF,
    CC_ALWAYS = 0x10
} Cond;

/* Jump targets, each relative to one bytecode instruction */
typedef enum {
    TO_INSTRUCTION, /* Run the instruction */
    TO_SLOW,        /* Run the instruction with janet_vm_ops */
    TO_INTERPRETER, /* Leave, and let the interpreter run the instruction */
    TARGET_COUNT
} Target;

typedef struct {
    uint32_t position; /* of a 32 bit displacement */
    int32_t pc;
    Target target;
} Fixup;

#define CG_NO_OFFSET UINT32_MAX

typedef struct {
    JanetFuncDef *def;
    uint8_t *code;
    size_t count;
    size_t capacity;
    Fixup *fixups;
    size_t fixup_count;
    size_t fixup_capacity;
    uint32_t *offsets[TARGET_COUNT]; /* CG_NO_OFFSET if not emitted */
    uint8_t *needed;                 /* Bit set of Targets to emit out of line, per pc */
} Codegen;

static void *cg_grow(void *mem, size_t *capacity, size_t needed, size_t itemsize) {
    if (needed <= *capacity) return mem;
    size_t newcap = 2 * needed;
    void *newmem = janet_realloc(mem, newcap * itemsize);
    if (NULL == newmem) {
        JANET_OUT_OF_MEMORY;
    }
    *capacity = newcap;
    return newmem;
}

/*
 * Assembler
 */

static void cg_emit_bytes(Codegen *c, const void *bytes, size_t n) {
    c->code = cg_grow(c->code, &c->capacity, c->count + n, 1);
    memcpy(c->code + c->count, bytes, n);
    c->count += n;
}

static void cg_emit1(Codegen *c, int byte) {
    uint8_t b = (uint8_t) byte;
    cg_emit_bytes(c, &b, 1);
}

static void cg_emit4(Codegen *c, int32_t x) {
    cg_emit_bytes(c, &x, 4);
}

static void cg_emit8(Codegen *c, uint64_t x) {
    cg_emit_bytes(c, &x, 8);
}

/* Opcodes are written as in the processor manuals, such as 0xF20F58 for addsd.
 * CG_W requests a 64 bit operand size. */
#define CG_W 0x1000000

static void cg_emit_opcode(Codegen *c, int op, int reg, int index, int base) {
    int prefix = (op >> 16) & 0xFF;
    int rex = ((op & CG_W) ? 8 : 0) | (reg >> 3 << 2) | (index >> 3 << 1) | (base >> 3);
    if (prefix) cg_emit1(c, prefix);
    if (rex) cg_emit1(c, 0x40 | rex);
    if (op & 0xFF00) cg_emit1(c, op >> 8);
    cg_emit1(c, op);
}

/* op with a register, or an opcode extension, and a second register */
static void cg_op_rr(Codegen *c, int op, int reg, int rm) {
    cg_emit_opcode(c, op, reg, 0, rm);
    cg_emit1(c, 0xC0 | (reg & 7) << 3 | (rm & 7));
}

/* op with a register, or an opcode extension, and memory at base + disp */
static void cg_op_rm(Codegen *c, int op, int reg, Reg base, int32_t disp) {
    int is_short = disp >= -128 && disp < 128;
    cg_emit_opcode(c, op, reg, 0, base);
    cg_emit1(c, (is_short ? 0x40 : 0x80) | (reg & 7) << 3 | (base & 7));
    if ((base & 7) == RSP) cg_emit1(c, 0x24);
    if (is_short) cg_emit1(c, disp);
    else cg_emit4(c, disp);
}

/* op with a register and memory at base + (index << scale) */
static void cg_op_rx(Codegen *c, int op, int reg, Reg base, Reg index, int scale) {
    cg_emit_opcode(c, op, reg, index, base);
    cg_emit1(c, 0x44 | (reg & 7) << 3);
    cg_emit1(c, scale << 6 | (index & 7) << 3 | (base & 7));
    cg_emit1(c, 0);
}

#define CG_MOV_LOAD (0x8B)
#define CG_MOV_STORE (0x89)
#define CG_MOVSXD_LOAD (CG_W | 0x63)
#define CG_LEA (0x8D)
#define CG_ADD_LOAD (0x03)
#define CG_SUB_LOAD (0x2B)
#define CG_CMP_LOAD (0x3B)
#define CG_TEST (0x85)
#define CG_TEST_IMM (0xF7)
#define CG_MOVZX_LOAD8 (0x0FB6)
#define CG_ALU_IMM8 (0x83)
#define CG_ALU_IMM (0x81)
#define CG_ALU_IMM_CMP 7
#define CG_SHIFT_IMM (0xC1)
#define CG_SHIFT_CL (0xD3)
#define CG_SHIFT_SHL 4
#define CG_SHIFT_SHR 5
#define CG_SHIFT_SAR 7
#define CG_GROUP5 (0xFF)
#define CG_GROUP5_CALL 2
#define CG_GROUP5_JMP 4
#define CG_MOVSD_LOAD (0xF20F10)
#define CG_MOVSD_STORE (0xF20F11)
#define CG_ADDSD (0xF20F58)
#define CG_MULSD (0xF20F59)
#define CG_SUBSD (0xF20F5C)
#define CG_DIVSD (0xF20F5E)
#define CG_UCOMISD (0x660F2E)
#define CG_CVTTSD2SI (0xF20F2C)
#define CG_CVTSI2SD (0xF20F2A)
#define CG_XORPS (0x0F57)
#define CG_MOVQ_XMM_REG (CG_W | 0x660F6E)

static void cg_mov_imm64(Codegen *c, Reg reg, uint64_t value) {
    if (value <= UINT32_MAX) {
        if (reg >> 3) cg_emit1(c, 0x41);
        cg_emit1(c, 0xB8 | (reg & 7));
        cg_emit4(c, (int32_t)(uint32_t) value);
    } else {
        cg_emit1(c, 0x48 | reg >> 3);
        cg_emit1(c, 0xB8 | (reg & 7));
        cg_emit8(c, value);
    }
}

static void cg_cmp_imm(Codegen *c, Reg reg, int32_t value) {
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_CMP, reg);
    cg_emit4(c, value);
}

static void cg_cmp_mem_imm(Codegen *c, Reg base, int32_t disp, int32_t value) {
    cg_op_rm(c, CG_ALU_IMM, CG_ALU_IMM_CMP, base, disp);
    cg_emit4(c, value);
}

static void cg_shift_imm(Codegen *c, int width, int kind, Reg reg, int amount) {
    cg_op_rr(c, width | CG_SHIFT_IMM, kind, reg);
    cg_emit1(c, amount);
}

/* Emit a jump with an unresolved displacement, and return its position. */
static size_t cg_jump_start(Codegen *c, Cond cc) {
    if (cc == CC_ALWAYS) {
        cg_emit1(c, 0xE9);
    } else {
        cg_emit1(c, 0x0F);
        cg_emit1(c, 0x80 | cc);
    }
    cg_emit4(c, 0);
    return c->count - 4;
}

static void cg_jump_patch(Codegen *c, size_t position, size_t target) {
    int32_t disp = (int32_t)((int64_t) target - (int64_t)(position + 4));
    memcpy(c->code + position, &disp, 4);
}

/* Make a jump arrive at the current position */
static void cg_jump_here(Codegen *c, size_t position) {
    cg_jump_patch(c, position, c->count);
}

static void cg_jump_to(Codegen *c, Cond cc, Target target, int32_t pc) {
    Fixup fixup;
    fixup.position = (uint32_t) cg_jump_start(c, cc);
    fixup.pc = pc;
    fixup.target = target;
    c->fixups = cg_grow(c->fixups, &c->fixup_capacity, c->fixup_count + 1, sizeof(Fixup));
    c->fixups[c->fixup_count++] = fixup;
    c->needed[pc] |= 1 << target;
}

/*
 * Pieces of instructions
 */

#define CG_SLOT(i) ((int32_t)((i) * sizeof(Janet)))
#define CG_FRAME(field) \
    ((int32_t) offsetof(JanetStackFrame, field) - (int32_t)(JANET_FRAME_SIZE * sizeof(Janet)))
#define CG_FIELD(type, field) ((int32_t) offsetof(type, field))

/* Relative to the contents of a tuple */
#define CG_TUPLE_LENGTH \
    ((int32_t) offsetof(JanetTupleHead, length) - (int32_t) offsetof(JanetTupleHead, data))

/* Instruction fields, as in vm.c */
#define CG_OPCODE(instr) ((instr) & 0x7F)
#define CG_IA(instr) (((instr) >> 8) & 0xFF)
#define CG_IB(instr) (((instr) >> 16) & 0xFF)
#define CG_IC(instr) ((instr) >> 24)
#define CG_ID(instr) ((instr) >> 8)
#define CG_IE(instr) ((instr) >> 16)
#define CG_ICS(instr) ((int32_t)(instr) >> 24)
#define CG_IDS(instr) ((int32_t)(instr) >> 8)
#define CG_IES(instr) ((int32_t)(instr) >> 16)

static void cg_load_slot(Codegen *c, Reg reg, uint32_t slot) {
    cg_op_rm(c, CG_W | CG_MOV_LOAD, reg, CG_STACK, CG_SLOT(slot));
}

static void cg_store_slot(Codegen *c, uint32_t slot, Reg reg) {
    cg_op_rm(c, CG_W | CG_MOV_STORE, reg, CG_STACK, CG_SLOT(slot));
}

static void cg_store_constant(Codegen *c, uint32_t slot, Janet value) {
    cg_mov_imm64(c, RAX, value.u64);
    cg_store_slot(c, slot, RAX);
}

static void cg_load_number(Codegen *c, int xmm, double value) {
    cg_mov_imm64(c, RAX, janet_wrap_number(value).u64);
    cg_op_rr(c, CG_MOVQ_XMM_REG, xmm, RAX);
}

static void cg_int_to_xmm(Codegen *c, int xmm, Reg reg) {
    cg_op_rr(c, CG_XORPS, xmm, xmm); /* Avoid depending on the old value */
    cg_op_rr(c, CG_CVTSI2SD, xmm, reg);
}

/* Set CG_STACK after something may have changed the frame or moved the stack */
static void cg_reload_stack(Codegen *c) {
    cg_op_rm(c, CG_MOVSXD_LOAD, CG_STACK, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_shift_imm(c, CG_W, CG_SHIFT_SHL, CG_STACK, 3);
    cg_op_rm(c, CG_W | CG_ADD_LOAD, CG_STACK, CG_FIBER, CG_FIELD(JanetFiber, data));
}

static void cg_load_pc(Codegen *c, Reg reg, int32_t pc) {
    cg_mov_imm64(c, reg, (uint64_t)(uintptr_t)(c->def->bytecode + pc));
}

/* Load two slots as doubles into xmm0 and xmm1. Every other type is a NaN when
 * seen as a double, so one unordered comparison checks both operands. An actual
 * NaN number takes the slow path as well, which gives the same result.
 *
 * Leaves the flags of comparing xmm0 with xmm1. */
static void cg_load_numbers(Codegen *c, int32_t pc, uint32_t lhs, uint32_t rhs) {
    cg_op_rm(c, CG_MOVSD_LOAD, 0, CG_STACK, CG_SLOT(lhs));
    cg_op_rm(c, CG_MOVSD_LOAD, 1, CG_STACK, CG_SLOT(rhs));
    cg_op_rr(c, CG_UCOMISD, 0, 1);
    cg_jump_to(c, CC_P, TO_SLOW, pc);
}

/* The same, but with a constant for xmm1 */
static void cg_load_number_and_constant(Codegen *c, int32_t pc, uint32_t lhs, int32_t rhs) {
    cg_op_rm(c, CG_MOVSD_LOAD, 0, CG_STACK, CG_SLOT(lhs));
    cg_load_number(c, 1, rhs);
    cg_op_rr(c, CG_UCOMISD, 0, 1);
    cg_jump_to(c, CC_P, TO_SLOW, pc);
}

/* Load a slot that must be a number equal to a 32 bit signed integer. Clobbers
 * xmm0 and xmm1. */
static void cg_load_int(Codegen *c, int32_t pc, Reg reg, uint32_t slot) {
    cg_op_rm(c, CG_MOVSD_LOAD, 0, CG_STACK, CG_SLOT(slot));
    cg_op_rr(c, CG_CVTTSD2SI, reg, 0);
    cg_int_to_xmm(c, 1, reg);
    cg_op_rr(c, CG_UCOMISD, 0, 1);
    cg_jump_to(c, CC_P, TO_SLOW, pc);
    cg_jump_to(c, CC_NE, TO_SLOW, pc);
}

static void cg_store_int(Codegen *c, uint32_t slot, Reg reg) {
    cg_int_to_xmm(c, 0, reg);
    cg_op_rm(c, CG_MOVSD_STORE, 0, CG_STACK, CG_SLOT(slot));
}

/* Split reg into a pointer and its tag, which goes to tag. */
static void cg_split_pointer(Codegen *c, Reg reg, Reg tag) {
    cg_op_rr(c, CG_W | CG_MOV_STORE, reg, tag);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHR, tag, 47);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHL, reg, 17);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHR, reg, 17);
}

#define CG_TAG(type) ((int32_t) janet_nanbox_lowtag(type))

/* Load the items of an array or tuple to rax, and its length to edx. */
static void cg_load_sequence(Codegen *c, int32_t pc, uint32_t slot, int allow_tuple) {
    cg_load_slot(c, RAX, slot);
    cg_split_pointer(c, RAX, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_ARRAY));
    size_t not_array = 0;
    if (allow_tuple) not_array = cg_jump_start(c, CC_NE);
    else cg_jump_to(c, CC_NE, TO_SLOW, pc);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetArray, data));
    if (allow_tuple) {
        size_t done = cg_jump_start(c, CC_ALWAYS);
        cg_jump_here(c, not_array);
        cg_cmp_imm(c, RCX, CG_TAG(JANET_TUPLE));
        cg_jump_to(c, CC_NE, TO_SLOW, pc);
        cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_TUPLE_LENGTH);
        cg_jump_here(c, done);
    }
}

/* Load a valid index into the sequence in rax and edx to rcx */
static void cg_load_index(Codegen *c, int32_t pc, uint32_t slot) {
    cg_load_int(c, pc, RCX, slot);
    cg_op_rr(c, 0x39, RDX, RCX);
    cg_jump_to(c, CC_AE, TO_SLOW, pc); /* unsigned, so includes negative indices */
}

static void cg_check_constant_index(Codegen *c, int32_t pc, uint32_t index) {
    cg_cmp_imm(c, RDX, (int32_t) index);
    cg_jump_to(c, CC_BE, TO_SLOW, pc);
}

/* Load the address of the captured variables that contain an upvalue to rax */
static void cg_load_environment(Codegen *c, int32_t pc, uint32_t env, uint32_t index) {
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_STACK, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetFunction, envs) + CG_SLOT(env));
    cg_cmp_mem_imm(c, RAX, CG_FIELD(JanetFuncEnv, length), (int32_t) index);
    cg_jump_to(c, CC_LE, TO_INTERPRETER, pc);
    cg_op_rm(c, CG_MOVSXD_LOAD, RCX, RAX, CG_FIELD(JanetFuncEnv, offset));
    cg_op_rr(c, CG_W | CG_TEST, RCX, RCX);
    cg_jump_to(c, CC_S, TO_INTERPRETER, pc); /* not validated yet */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetFuncEnv, as)); /* keeps flags */
    size_t off_stack = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, RAX, RAX, RCX, 3);
    cg_jump_here(c, off_stack);
}

/* Jump to bytecode at target if cc holds, on behalf of the jump at pc. */
static void cg_branch(Codegen *c, Cond cc, int32_t pc, int32_t target) {
#ifndef JANET_NO_INTERPRETER_INTERRUPT
    if (target <= pc) {
        size_t not_taken = 0;
        if (cc != CC_ALWAYS) not_taken = cg_jump_start(c, cc ^ 1);
        cg_cmp_mem_imm(c, CG_VM, CG_FIELD(JanetVM, auto_suspend), 0);
        cg_jump_to(c, CC_NE, TO_INTERPRETER, pc);
        cg_jump_to(c, CC_ALWAYS, TO_INSTRUCTION, target);
        if (cc != CC_ALWAYS) cg_jump_here(c, not_taken);
        return;
    }
#endif
    cg_jump_to(c, cc, TO_INSTRUCTION, target);
}

/* Go to a stub that changes the current frame, with pc in rsi. This never comes
 * back here directly, as doing so may free the running code. */
#define CG_TRANSFER(c, pc, stub) do { \
    cg_load_pc((c), RSI, (pc)); \
    cg_op_rm((c), CG_GROUP5, CG_GROUP5_JMP, CG_VM, CG_FIELD(JanetVM, stub)); \
} while (0)

/* Compiled comparisons are most often followed by a jump on their result */
static int cg_is_fused_jump(Codegen *c, int32_t pc) {
    uint32_t *bytecode = c->def->bytecode;
    if (pc < 1 || pc >= c->def->bytecode_length) return 0;
    uint32_t op = CG_OPCODE(bytecode[pc]);
    if (op != JOP_JUMP_IF && op != JOP_JUMP_IF_NOT) return 0;
    if (CG_IA(bytecode[pc]) != CG_IA(bytecode[pc - 1])) return 0;
    switch (CG_OPCODE(bytecode[pc - 1])) {
        default:
            return 0;
        case JOP_GREATER_THAN:
        case JOP_GREATER_THAN_IMMEDIATE:
        case JOP_GREATER_THAN_EQUAL:
        case JOP_LESS_THAN:
        case JOP_LESS_THAN_IMMEDIATE:
        case JOP_LESS_THAN_EQUAL:
        case JOP_EQUALS:
        case JOP_EQUALS_IMMEDIATE:
        case JOP_NOT_EQUALS:
        case JOP_NOT_EQUALS_IMMEDIATE:
            return 1;
    }
}

/* Finish a comparison whose result is cc. If the next instruction is a jump on
 * the result, include it. */
static void cg_finish_comparison(Codegen *c, int32_t pc, Cond cc) {
    uint32_t slot = CG_IA(c->def->bytecode[pc]);
    /* Nothing from here to the jump changes the flags */
    cg_emit1(c, 0x0F); /* setcc al */
    cg_emit1(c, 0x90 | cc);
    cg_emit1(c, 0xC0);
    cg_op_rr(c, CG_MOVZX_LOAD8, RAX, RAX); /* movzx eax, al */
    cg_mov_imm64(c, RCX, janet_wrap_false().u64);
    cg_op_rx(c, CG_W | CG_LEA, RAX, RCX, RAX, 0);
    cg_store_slot(c, slot, RAX);
    if (cg_is_fused_jump(c, pc + 1)) {
        uint32_t jump = c->def->bytecode[pc + 1];
        if (CG_OPCODE(jump) == JOP_JUMP_IF_NOT) cc ^= 1;
        cg_branch(c, cc, pc + 1, pc + 1 + CG_IES(jump));
    }
}

/* Equality with a constant is false for everything unordered */
static void cg_compare_equals_constant(Codegen *c, int32_t pc, int negate) {
    uint32_t instr = c->def->bytecode[pc];
    cg_op_rm(c, CG_MOVSD_LOAD, 0, CG_STACK, CG_SLOT(CG_IB(instr)));
    cg_load_number(c, 1, CG_ICS(instr));
    cg_op_rr(c, CG_UCOMISD, 0, 1);
    static const uint8_t ordered_and_equal[] = {
        0x0F, 0x9B, 0xC1, /* setnp cl */
        0x0F, 0x94, 0xC0, /* sete al */
        0x20, 0xC8 /* and al, cl */
    };
    cg_emit_bytes(c, ordered_and_equal, sizeof(ordered_and_equal));
    cg_finish_comparison(c, pc, negate ? CC_E : CC_NE);
}

static void cg_branch_if_nil(Codegen *c, int32_t pc, int negate) {
    uint32_t instr = c->def->bytecode[pc];
    cg_load_slot(c, RAX, CG_IA(instr));
    cg_shift_imm(c, CG_W, CG_SHIFT_SHR, RAX, 47);
    cg_cmp_imm(c, RAX, CG_TAG(JANET_NIL));
    cg_branch(c, negate ? CC_NE : CC_E, pc, pc + CG_IES(instr));
}

static void cg_branch_if_truthy(Codegen *c, int32_t pc, int negate) {
    uint32_t instr = c->def->bytecode[pc];
    /* al is 0 if and only if the value is falsy */
    cg_load_slot(c, RAX, CG_IA(instr));
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RCX);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHR, RCX, 47);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_BOOLEAN));
    size_t is_boolean = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_NIL));
    size_t done = cg_jump_start(c, CC_ALWAYS);
    cg_jump_here(c, is_boolean);
    cg_emit1(c, 0xA8); /* test al, 1 */
    cg_emit1(c, 1);
    cg_jump_here(c, done);
    cg_branch(c, negate ? CC_E : CC_NE, pc, pc + CG_IES(instr));
}

static void cg_push_slots(Codegen *c, int32_t pc, int n, const uint32_t *slots) {
    cg_op_rm(c, CG_MOVSXD_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_LEA, RDX, RCX, n);
    cg_op_rm(c, CG_CMP_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    cg_jump_to(c, CC_A, TO_SLOW, pc);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RSI, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, RSI, RSI, RCX, 3);
    for (int i = 0; i < n; i++) {
        cg_load_slot(c, RAX, slots[i]);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, RSI, CG_SLOT(i));
    }
    cg_op_rm(c, CG_MOV_STORE, RDX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
}

/*
 * Instructions
 */

static void cg_arithmetic(Codegen *c, int32_t pc, int op, int is_immediate) {
    uint32_t instr = c->def->bytecode[pc];
    if (is_immediate) cg_load_number_and_constant(c, pc, CG_IB(instr), CG_ICS(instr));
    else cg_load_numbers(c, pc, CG_IB(instr), CG_IC(instr));
    cg_op_rr(c, op, 0, 1);
    cg_op_rm(c, CG_MOVSD_STORE, 0, CG_STACK, CG_SLOT(CG_IA(instr)));
}

static void cg_bitwise(Codegen *c, int32_t pc, int op) {
    uint32_t instr = c->def->bytecode[pc];
    cg_load_int(c, pc, RAX, CG_IB(instr));
    cg_load_int(c, pc, RCX, CG_IC(instr));
    cg_op_rr(c, op, RCX, RAX);
    cg_store_int(c, CG_IA(instr), RAX);
}

static void cg_shift(Codegen *c, int32_t pc, int kind, int is_immediate) {
    uint32_t instr = c->def->bytecode[pc];
    cg_load_int(c, pc, RAX, CG_IB(instr));
    if (is_immediate) {
        cg_shift_imm(c, 0, kind, RAX, CG_ICS(instr) & 31);
    } else {
        cg_load_int(c, pc, RCX, CG_IC(instr));
        cg_op_rr(c, CG_SHIFT_CL, kind, RAX);
    }
    cg_store_int(c, CG_IA(instr), RAX);
}

/* Relational operators put the greater side first, so that an unordered result
 * would count as false. */
static void cg_compare(Codegen *c, int32_t pc, Cond cc, int swap) {
    uint32_t instr = c->def->bytecode[pc];
    if (swap) cg_load_numbers(c, pc, CG_IC(instr), CG_IB(instr));
    else cg_load_numbers(c, pc, CG_IB(instr), CG_IC(instr));
    cg_finish_comparison(c, pc, cc);
}

static void cg_compile_instruction(Codegen *c, int32_t pc) {
    JanetFuncDef *def = c->def;
    uint32_t instr = def->bytecode[pc];
    switch (CG_OPCODE(instr)) {
        default:
            /* No fast path */
            cg_jump_to(c, CC_ALWAYS, janet_vm_ops[CG_OPCODE(instr)] ? TO_SLOW : TO_INTERPRETER, pc);
            break;
        case JOP_NOOP:
            break;
        case JOP_RETURN:
        case JOP_RETURN_NIL:
            cg_op_rm(c, 0xF6, 0, CG_STACK, CG_FRAME(flags)); /* test byte, imm */
            cg_emit1(c, JANET_STACKFRAME_ENTRANCE);
            cg_jump_to(c, CC_NE, TO_INTERPRETER, pc);
            if (CG_OPCODE(instr) == JOP_RETURN) cg_load_slot(c, RAX, CG_ID(instr));
            else cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
            CG_TRANSFER(c, pc, codegen_return);
            break;
        case JOP_CALL:
            cg_load_slot(c, RAX, CG_IE(instr));
            CG_TRANSFER(c, pc, codegen_call);
            break;
        case JOP_TAILCALL:
            CG_TRANSFER(c, pc, codegen_tailcall);
            break;
        case JOP_ADD_IMMEDIATE:
            cg_arithmetic(c, pc, CG_ADDSD, 1);
            break;
        case JOP_ADD:
            cg_arithmetic(c, pc, CG_ADDSD, 0);
            break;
        case JOP_SUBTRACT_IMMEDIATE:
            cg_arithmetic(c, pc, CG_SUBSD, 1);
            break;
        case JOP_SUBTRACT:
            cg_arithmetic(c, pc, CG_SUBSD, 0);
            break;
        case JOP_MULTIPLY_IMMEDIATE:
            cg_arithmetic(c, pc, CG_MULSD, 1);
            break;
        case JOP_MULTIPLY:
            cg_arithmetic(c, pc, CG_MULSD, 0);
            break;
        case JOP_DIVIDE_IMMEDIATE:
            cg_arithmetic(c, pc, CG_DIVSD, 1);
            break;
        case JOP_DIVIDE:
            cg_arithmetic(c, pc, CG_DIVSD, 0);
            break;
        case JOP_BAND:
            cg_bitwise(c, pc, 0x21);
            break;
        case JOP_BOR:
            cg_bitwise(c, pc, 0x09);
            break;
        case JOP_BXOR:
            cg_bitwise(c, pc, 0x31);
            break;
        case JOP_SHIFT_LEFT:
            cg_shift(c, pc, CG_SHIFT_SHL, 0);
            break;
        case JOP_SHIFT_LEFT_IMMEDIATE:
            cg_shift(c, pc, CG_SHIFT_SHL, 1);
            break;
        case JOP_SHIFT_RIGHT:
            cg_shift(c, pc, CG_SHIFT_SAR, 0);
            break;
        case JOP_SHIFT_RIGHT_IMMEDIATE:
            cg_shift(c, pc, CG_SHIFT_SAR, 1);
            break;
        case JOP_MOVE_FAR:
            cg_load_slot(c, RAX, CG_IA(instr));
            cg_store_slot(c, CG_IE(instr), RAX);
            break;
        case JOP_MOVE_NEAR:
            cg_load_slot(c, RAX, CG_IE(instr));
            cg_store_slot(c, CG_IA(instr), RAX);
            break;
        case JOP_JUMP:
            cg_branch(c, CC_ALWAYS, pc, pc + CG_IDS(instr));
            break;
        case JOP_JUMP_IF:
            cg_branch_if_truthy(c, pc, 0);
            break;
        case JOP_JUMP_IF_NOT:
            cg_branch_if_truthy(c, pc, 1);
            break;
        case JOP_JUMP_IF_NIL:
            cg_branch_if_nil(c, pc, 0);
            break;
        case JOP_JUMP_IF_NOT_NIL:
            cg_branch_if_nil(c, pc, 1);
            break;
        case JOP_GREATER_THAN:
            cg_compare(c, pc, CC_A, 0);
            break;
        case JOP_GREATER_THAN_EQUAL:
            cg_compare(c, pc, CC_AE, 0);
            break;
        case JOP_LESS_THAN:
            cg_compare(c, pc, CC_A, 1);
            break;
        case JOP_LESS_THAN_EQUAL:
            cg_compare(c, pc, CC_AE, 1);
            break;
        case JOP_EQUALS:
            cg_compare(c, pc, CC_E, 0);
            break;
        case JOP_NOT_EQUALS:
            cg_compare(c, pc, CC_NE, 0);
            break;
        case JOP_GREATER_THAN_IMMEDIATE:
            cg_load_number_and_constant(c, pc, CG_IB(instr), CG_ICS(instr));
            cg_finish_comparison(c, pc, CC_A);
            break;
        case JOP_LESS_THAN_IMMEDIATE:
            cg_load_number_and_constant(c, pc, CG_IB(instr), CG_ICS(instr));
            cg_op_rr(c, CG_UCOMISD, 1, 0);
            cg_finish_comparison(c, pc, CC_A);
            break;
        case JOP_EQUALS_IMMEDIATE:
            cg_compare_equals_constant(c, pc, 0);
            break;
        case JOP_NOT_EQUALS_IMMEDIATE:
            cg_compare_equals_constant(c, pc, 1);
            break;
        case JOP_LOAD_NIL:
            cg_store_constant(c, CG_ID(instr), janet_wrap_nil());
            break;
        case JOP_LOAD_TRUE:
            cg_store_constant(c, CG_ID(instr), janet_wrap_true());
            break;
        case JOP_LOAD_FALSE:
            cg_store_constant(c, CG_ID(instr), janet_wrap_false());
            break;
        case JOP_LOAD_INTEGER:
            cg_store_constant(c, CG_IA(instr), janet_wrap_integer(CG_IES(instr)));
            break;
        case JOP_LOAD_CONSTANT:
            /* The funcdef keeps the constant alive, and values never move */
            if ((int32_t) CG_IE(instr) < def->constants_length)
                cg_store_constant(c, CG_IA(instr), def->constants[CG_IE(instr)]);
            else
                cg_jump_to(c, CC_ALWAYS, TO_INTERPRETER, pc);
            break;
        case JOP_LOAD_SELF:
            cg_mov_imm64(c, RAX, janet_nanbox_tag(JANET_FUNCTION));
            cg_op_rm(c, CG_W | 0x0B, RAX, CG_STACK, CG_FRAME(func)); /* or */
            cg_store_slot(c, CG_ID(instr), RAX);
            break;
        case JOP_LOAD_UPVALUE:
        case JOP_SET_UPVALUE:
            if ((int32_t) CG_IB(instr) >= def->environments_length) {
                cg_jump_to(c, CC_ALWAYS, TO_INTERPRETER, pc);
                break;
            }
            cg_load_environment(c, pc, CG_IB(instr), CG_IC(instr));
            if (CG_OPCODE(instr) == JOP_LOAD_UPVALUE) {
                cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RAX, CG_SLOT(CG_IC(instr)));
                cg_store_slot(c, CG_IA(instr), RDX);
            } else {
                cg_load_slot(c, RDX, CG_IA(instr));
                cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, RAX, CG_SLOT(CG_IC(instr)));
            }
            break;
        case JOP_PUSH: {
            uint32_t slots[1] = { CG_ID(instr) };
            cg_push_slots(c, pc, 1, slots);
            break;
        }
        case JOP_PUSH_2: {
            uint32_t slots[2] = { CG_IA(instr), CG_IE(instr) };
            cg_push_slots(c, pc, 2, slots);
            break;
        }
        case JOP_PUSH_3: {
            uint32_t slots[3] = { CG_IA(instr), CG_IB(instr), CG_IC(instr) };
            cg_push_slots(c, pc, 3, slots);
            break;
        }
        case JOP_IN:
        case JOP_GET:
            cg_load_sequence(c, pc, CG_IB(instr), 1);
            cg_load_index(c, pc, CG_IC(instr));
            cg_op_rx(c, CG_W | CG_MOV_LOAD, RAX, RAX, RCX, 3);
            cg_store_slot(c, CG_IA(instr), RAX);
            break;
        case JOP_GET_INDEX:
            cg_load_sequence(c, pc, CG_IB(instr), 1);
            cg_check_constant_index(c, pc, CG_IC(instr));
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_SLOT(CG_IC(instr)));
            cg_store_slot(c, CG_IA(instr), RAX);
            break;
        case JOP_PUT:
            cg_load_sequence(c, pc, CG_IA(instr), 0);
            cg_load_index(c, pc, CG_IB(instr));
            cg_load_slot(c, RDX, CG_IC(instr));
            cg_op_rx(c, CG_W | CG_MOV_STORE, RDX, RAX, RCX, 3);
            break;
        case JOP_PUT_INDEX:
            cg_load_sequence(c, pc, CG_IA(instr), 0);
            cg_check_constant_index(c, pc, CG_IC(instr));
            cg_load_slot(c, RDX, CG_IB(instr));
            cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, RAX, CG_SLOT(CG_IC(instr)));
            break;
    }
}

/*
 * Functions
 */

/* Make emitted code executable. It is never writable at the same time. */
static uint8_t *cg_map_code(const Codegen *c, size_t *mapped_size) {
    size_t page = (size_t) sysconf(_SC_PAGESIZE);
    size_t size = (c->count + page - 1) / page * page;
    void *mem = mmap(NULL, size, PROT_READ | PROT_WRITE, CODEGEN_MAP_FLAGS, -1, 0);
    if (mem == MAP_FAILED) return NULL;
    memcpy(mem, c->code, c->count);
    if (mprotect(mem, size, PROT_READ | PROT_EXEC)) {
        munmap(mem, size);
        return NULL;
    }
    *mapped_size = size;
    return mem;
}

typedef void (*EnterStub)(JanetFiber *fiber, const void *address, JanetVM *vm, const JanetVMOp *ops);

/* Call an out of line instruction with the fiber and rsi, and continue at the
 * address that it returns. */
static void cg_stub_transfer(Codegen *c, void *(*fn)(JanetFiber *, uint32_t *)) {
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) fn);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_reload_stack(c);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_JMP, RAX);
}

/* Jumps within a stub to its slow path */
typedef struct {
    size_t positions[16];
    int count;
} SlowJumps;

static void cg_slow_if(Codegen *c, SlowJumps *slow, Cond cc) {
    janet_assert(slow->count < 16, "too many jumps in stub");
    slow->positions[slow->count++] = cg_jump_start(c, cc);
}

static void cg_slow_here(Codegen *c, SlowJumps *slow) {
    for (int i = 0; i < slow->count; i++) cg_jump_here(c, slow->positions[i]);
}

/* Load the active machine code of the funcdef in def, or take the slow path */
static void cg_load_machine_code(Codegen *c, SlowJumps *slow, Reg mc, Reg def) {
    cg_op_rm(c, CG_W | CG_MOV_LOAD, mc, def, CG_FIELD(JanetFuncDef, machine_code));
    cg_op_rr(c, CG_W | CG_TEST, mc, mc);
    cg_slow_if(c, slow, CC_E);
    cg_cmp_mem_imm(c, mc, CG_FIELD(JanetMachineCode, active), 0);
    cg_slow_if(c, slow, CC_E);
}

/* JOP_CALL, with the callee in rax and pc in rsi. This is
 * janet_fiber_funcframe for a compiled function without variable arguments, and
 * leaves all other cases to janet_vm_op_call. */
static void cg_stub_call(Codegen *c) {
    SlowJumps slow = { {0}, 0 };
    const Reg func = RAX, def = RDX, top = RCX, mc = R8, frame = R9, next_top = R10, data = R11;
#ifndef JANET_NO_INTERPRETER_INTERRUPT
    cg_cmp_mem_imm(c, CG_VM, CG_FIELD(JanetVM, auto_suspend), 0);
    cg_slow_if(c, &slow, CC_NE);
#endif
    cg_split_pointer(c, func, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_FUNCTION));
    cg_slow_if(c, &slow, CC_NE);
    cg_op_rm(c, CG_TEST_IMM, 0, func, CG_FIELD(JanetFunction, gc.flags));
    cg_emit4(c, JANET_FUNCFLAG_TRACE);
    cg_slow_if(c, &slow, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, def, func, CG_FIELD(JanetFunction, def));
    cg_load_machine_code(c, &slow, mc, def);
    cg_op_rm(c, CG_TEST_IMM, 0, def, CG_FIELD(JanetFuncDef, flags));
    cg_emit4(c, JANET_FUNCDEF_FLAG_VARARG);
    cg_slow_if(c, &slow, CC_NE);

    /* Stack depth, then arity */
    cg_op_rm(c, CG_MOVSXD_LOAD, top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_CMP_LOAD, top, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
    cg_slow_if(c, &slow, CC_G);
    cg_op_rm(c, CG_MOVSXD_LOAD, frame, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rr(c, CG_MOV_STORE, top, RDI);
    cg_op_rr(c, 0x29, frame, RDI); /* sub edi, frame */
    cg_op_rm(c, CG_CMP_LOAD, RDI, def, CG_FIELD(JanetFuncDef, min_arity));
    cg_slow_if(c, &slow, CC_L);
    cg_op_rm(c, CG_CMP_LOAD, RDI, def, CG_FIELD(JanetFuncDef, max_arity));
    cg_slow_if(c, &slow, CC_G);

    /* Capacity, with 64 bit arithmetic to rule out overflow */
    cg_op_rm(c, CG_MOVSXD_LOAD, next_top, def, CG_FIELD(JanetFuncDef, slotcount));
    cg_op_rm(c, CG_MOVSXD_LOAD, RDI, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    cg_op_rx(c, CG_W | CG_LEA, next_top, next_top, frame, 0);
    cg_op_rm(c, CG_W | CG_LEA, next_top, next_top, JANET_FRAME_SIZE);
    cg_op_rr(c, CG_W | 0x39, RDI, next_top); /* cmp next_top, rdi */
    cg_slow_if(c, &slow, CC_G);

    /* Nothing has been changed until here. Set unused slots to nil. */
    cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_mov_imm64(c, RDI, janet_wrap_nil().u64);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rx(c, CG_W | CG_MOV_STORE, RDI, data, top, 3);
    cg_op_rm(c, CG_W | CG_LEA, top, top, 1);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_W | 0x39, next_top, top); /* cmp top, next_top */
    cg_jump_patch(c, cg_jump_start(c, CC_L), loop);

    /* Set up the frame */
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOV_STORE, frame, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rx(c, CG_W | CG_LEA, CG_STACK, data, frame, 3);
    cg_op_rm(c, CG_W | CG_MOV_STORE, func, CG_STACK, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, def, CG_FIELD(JanetFuncDef, bytecode));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(prevframe));
    cg_mov_imm64(c, RCX, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(env));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(flags));

    /* Start the function, unless it is time to collect garbage */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_VM, CG_FIELD(JanetVM, next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, CG_VM, CG_FIELD(JanetVM, gc_threshold));
    size_t collect = cg_jump_start(c, CC_AE);
    cg_op_rm(c, CG_MOV_LOAD, RAX, mc, CG_FIELD(JanetMachineCode, offsets));
    cg_op_rm(c, CG_W | CG_ADD_LOAD, RAX, mc, CG_FIELD(JanetMachineCode, code));
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_JMP, RAX);

    cg_jump_here(c, collect);
    cg_stub_transfer(c, janet_vm_op_collect);
    cg_slow_here(c, &slow);
    cg_stub_transfer(c, janet_vm_op_call);
}

/* JOP_RETURN outside of entrance frames, with the value in rax and pc in rsi.
 * This is janet_fiber_popframe for a frame without captured variables. */
static void cg_stub_return(Codegen *c) {
    SlowJumps slow = { {0}, 0 };
    SlowJumps interpret = { {0}, 0 };
    cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, CG_STACK, CG_FRAME(env));
    cg_emit1(c, 0);
    cg_slow_if(c, &slow, CC_NE);

    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOVSXD_LOAD, RDX, CG_STACK, CG_FRAME(prevframe));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_MOV_STORE, RDX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_reload_stack(c);

    /* Store the value for the calling instruction, and go to the next one */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_MOVZX_LOAD8, RDX, RCX, 1); /* A */
    cg_op_rx(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, RDX, 3);
    cg_op_rm(c, CG_W | CG_LEA, RCX, RCX, sizeof(uint32_t));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_STACK, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RDX, CG_FIELD(JanetFunction, def));
    cg_load_machine_code(c, &interpret, R8, RDX);

    /* Bytecode and the offset table both have 4 bytes per instruction */
    cg_op_rm(c, CG_W | CG_SUB_LOAD, RCX, RDX, CG_FIELD(JanetFuncDef, bytecode));
    cg_op_rx(c, CG_W | CG_LEA, RCX, R8, RCX, 0);
    cg_op_rm(c, CG_MOV_LOAD, RAX, RCX, CG_FIELD(JanetMachineCode, offsets));
    cg_op_rm(c, CG_W | CG_ADD_LOAD, RAX, R8, CG_FIELD(JanetMachineCode, code));
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_JMP, RAX);

    cg_slow_here(c, &slow);
    cg_stub_transfer(c, janet_vm_op_return);
    cg_slow_here(c, &interpret);
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_JMP, CG_VM, CG_FIELD(JanetVM, codegen_exit));
}

/* Map the code that connects C with compiled functions, and those to each
 * other. Unlike the functions it is never freed while the VM exists. */
static int cg_ensure_stubs(void) {
    if (janet_vm.codegen_stubs) return 1;
    Codegen c;
    memset(&c, 0, sizeof(c));

    /* Enter, as EnterStub. Calls need the machine stack aligned to 16 bytes,
     * and the return address and five words make for 48. */
    static const uint8_t save[] = {
        0x53, 0x41, 0x54, 0x41, 0x55, 0x41, 0x56, /* push rbx, r12, r13, r14 */
        0x50 /* push rax, for alignment */
    };
    cg_emit_bytes(&c, save, sizeof(save));
    cg_op_rr(&c, CG_W | CG_MOV_STORE, RDI, CG_FIBER);
    cg_op_rr(&c, CG_W | CG_MOV_STORE, RDX, CG_VM);
    cg_op_rr(&c, CG_W | CG_MOV_STORE, RCX, CG_OPS);
    cg_reload_stack(&c);
    cg_op_rr(&c, CG_GROUP5, CG_GROUP5_JMP, RSI);

    /* Return from the enter stub */
    size_t exit_offset = c.count;
    static const uint8_t restore[] = {
        0x59, /* pop rcx */
        0x41, 0x5E, 0x41, 0x5D, 0x41, 0x5C, 0x5B, /* pop r14, r13, r12, rbx */
        0xC3 /* ret */
    };
    cg_emit_bytes(&c, restore, sizeof(restore));

    size_t call_offset = c.count;
    cg_stub_call(&c);
    size_t return_offset = c.count;
    cg_stub_return(&c);
    size_t tailcall_offset = c.count;
    cg_stub_transfer(&c, janet_vm_op_tailcall);

    size_t mapped_size;
    uint8_t *code = cg_map_code(&c, &mapped_size);
    janet_free(c.code);
    if (NULL == code) return 0;
    janet_vm.codegen_stubs = code;
    janet_vm.codegen_stubs_size = mapped_size;
    janet_vm.codegen_exit = code + exit_offset;
    janet_vm.codegen_call = code + call_offset;
    janet_vm.codegen_return = code + return_offset;
    janet_vm.codegen_tailcall = code + tailcall_offset;
    return 1;
}

void janet_codegen_deinit(void) {
    if (janet_vm.codegen_stubs) {
        munmap(janet_vm.codegen_stubs, janet_vm.codegen_stubs_size);
        janet_vm.codegen_stubs = NULL;
    }
}

void janet_codegen_run(JanetFiber *fiber, const uint32_t *pc) {
    JanetFuncDef *def = janet_fiber_frame(fiber)->func->def;
    const JanetMachineCode *mc = def->machine_code;
    EnterStub enter;
    memcpy(&enter, &janet_vm.codegen_stubs, sizeof(enter));
    enter(fiber, mc->code + mc->offsets[pc - def->bytecode], &janet_vm, janet_vm_ops);
}

void *janet_codegen_continue(JanetFiber *fiber) {
    JanetStackFrame *frame = janet_fiber_frame(fiber);
    JanetFuncDef *def = frame->func->def;
    const JanetMachineCode *mc = def->machine_code;
    if (NULL == mc || !mc->active) return janet_vm.codegen_exit;
    return mc->code + mc->offsets[frame->pc - def->bytecode];
}

static int cg_has_breakpoint(const JanetFuncDef *def) {
    for (int32_t i = 0; i < def->bytecode_length; i++)
        if (def->bytecode[i] & 0x80) return 1;
    return 0;
}

static void cg_compile_body(Codegen *c) {
    int32_t length = c->def->bytecode_length;
    uint32_t **offsets = c->offsets;

    /* Main code. Jumps that are part of a comparison are skipped. */
    for (int32_t pc = 0; pc < length; pc++) {
        if (cg_is_fused_jump(c, pc)) continue;
        offsets[TO_INSTRUCTION][pc] = (uint32_t) c->count;
        cg_compile_instruction(c, pc);
    }

    /* Those jumps can still be reached by other means */
    for (int32_t pc = 0; pc < length; pc++) {
        if (offsets[TO_INSTRUCTION][pc] != CG_NO_OFFSET) continue;
        offsets[TO_INSTRUCTION][pc] = (uint32_t) c->count;
        cg_compile_instruction(c, pc);
        cg_jump_to(c, CC_ALWAYS, TO_INSTRUCTION, pc + 1);
    }

    for (int32_t pc = 0; pc < length; pc++) {
        if (!(c->needed[pc] & (1 << TO_SLOW))) continue;
        offsets[TO_SLOW][pc] = (uint32_t) c->count;
        cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
        cg_load_pc(c, RSI, pc);
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_CALL, CG_OPS, CG_SLOT(CG_OPCODE(c->def->bytecode[pc])));
        cg_reload_stack(c);
        cg_jump_to(c, CC_ALWAYS, TO_INSTRUCTION, pc + 1);
    }

    for (int32_t pc = 0; pc < length; pc++) {
        if (!(c->needed[pc] & (1 << TO_INTERPRETER))) continue;
        offsets[TO_INTERPRETER][pc] = (uint32_t) c->count;
        cg_load_pc(c, RAX, pc);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(pc));
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_JMP, CG_VM, CG_FIELD(JanetVM, codegen_exit));
    }

    for (size_t i = 0; i < c->fixup_count; i++) {
        Fixup *fixup = c->fixups + i;
        cg_jump_patch(c, fixup->position, offsets[fixup->target][fixup->pc]);
    }
}

/* Every instruction needs well under 256 bytes, so this keeps all offsets and
 * displacements within 31 bits. */
#define CODEGEN_MAX_INSTRUCTIONS 0x400000

static int cg_compile_def(JanetFuncDef *def) {
    size_t length = (size_t) def->bytecode_length;
    if (length == 0 || length > CODEGEN_MAX_INSTRUCTIONS) return 0;
    if (cg_has_breakpoint(def)) return 0;
    if (def->machine_code) {
        def->machine_code->active = 1;
        return 1;
    }
    if (!cg_ensure_stubs()) return 0;

    Codegen c;
    memset(&c, 0, sizeof(c));
    c.def = def;

    /* The first offset table stays with the machine code */
    JanetMachineCode *mc = janet_malloc(sizeof(JanetMachineCode) + length * sizeof(uint32_t));
    uint32_t *out_of_line = janet_malloc((TARGET_COUNT - 1) * length * sizeof(uint32_t));
    c.needed = janet_calloc(length, 1);
    if (NULL == mc || NULL == out_of_line || NULL == c.needed) {
        JANET_OUT_OF_MEMORY;
    }
    memset(mc->offsets, 0xFF, length * sizeof(uint32_t));
    c.offsets[TO_INSTRUCTION] = mc->offsets;
    c.offsets[TO_SLOW] = out_of_line;
    c.offsets[TO_INTERPRETER] = out_of_line + length;

    cg_compile_body(&c);

    mc->code = cg_map_code(&c, &mc->mapped_size);
    mc->size = c.count;
    mc->active = 1;
    janet_free(c.code);
    janet_free(c.fixups);
    janet_free(c.needed);
    janet_free(out_of_line);
    if (NULL == mc->code) {
        janet_free(mc);
        return 0;
    }
    janet_vm.next_collection += mc->mapped_size;
    def->machine_code = mc;
    return 1;
}

int janet_codegen_compile(JanetFuncDef *def) {
    int ok = cg_compile_def(def);
    for (int32_t i = 0; i < def->defs_length; i++)
        ok &= janet_codegen_compile(def->defs[i]);
    return ok;
}

void janet_codegen_toplevel(JanetFuncDef *thunk) {
    if (!janet_vm.codegen_auto || (janet_vm.sandbox_flags & JANET_SANDBOX_FFI_JIT)) return;
    /* A thunk runs only once, which is not worth it unless there is a loop */
    int has_loop = 0;
    for (int32_t i = 0; i < thunk->bytecode_length; i++) {
        uint32_t instr = thunk->bytecode[i];
        switch (CG_OPCODE(instr)) {
            default:
                break;
            case JOP_JUMP:
                has_loop |= CG_IDS(instr) <= 0;
                break;
            case JOP_JUMP_IF:
            case JOP_JUMP_IF_NOT:
            case JOP_JUMP_IF_NIL:
            case JOP_JUMP_IF_NOT_NIL:
                has_loop |= CG_IES(instr) <= 0;
                break;
        }
    }
    if (has_loop) cg_compile_def(thunk);
    for (int32_t i = 0; i < thunk->defs_length; i++)
        janet_codegen_compile(thunk->defs[i]);
}

void janet_codegen_deactivate(JanetFuncDef *def) {
    if (def->machine_code) def->machine_code->active = 0;
}

void janet_codegen_free(JanetFuncDef *def) {
    if (def->machine_code) {
        munmap(def->machine_code->code, def->machine_code->mapped_size);
        janet_free(def->machine_code);
    }
}

#else

int janet_codegen_compile(JanetFuncDef *def) {
    (void) def;
    return 0;
}

void janet_codegen_toplevel(JanetFuncDef *thunk) {
    (void) thunk;
}

void janet_codegen_deactivate(JanetFuncDef *def) {
    (void) def;
}

void janet_codegen_free(JanetFuncDef *def) {
    (void) def;
}

void janet_codegen_deinit(void) {
}

#endif

/*
 * C Functions
 */

static void codegen_assert_supported(void) {
    janet_sandbox_assert(JANET_SANDBOX_FFI_JIT);
#ifndef JANET_CODEGEN
    janet_panic("machine code generation is not supported on this platform");
#endif
}

JANET_CORE_FN(cfun_codegen_supported,
              "(codegen/supported?)",
              "Check if this build of Janet can compile functions to machine code.") {
    (void) argv;
    janet_fixarity(argc, 0);
#ifdef JANET_CODEGEN
    return janet_wrap_true();
#else
    return janet_wrap_false();
#endif
}

JANET_CORE_FN(cfun_codegen_compile,
              "(codegen/compile func)",
              "Compile a function and all functions defined inside of it to machine code. "
              "All closures that share a definition with `func` are affected. The behavior of the function does not "
              "change. Breakpoints turn a function back to bytecode, as they only work in the interpreter. "
              "Returns `func`.") {
    janet_fixarity(argc, 1);
    JanetFunction *func = janet_getfunction(argv, 0);
    codegen_assert_supported();
    if (!janet_codegen_compile(func->def))
        janet_panicf("could not compile %v to machine code", argv[0]);
    return argv[0];
}

JANET_CORE_FN(cfun_codegen_code,
              "(codegen/code func)",
              "Get the machine code of a function as a string, suitable for a disassembler. "
              "Returns nil if the function runs in the interpreter.") {
    janet_fixarity(argc, 1);
    JanetFunction *func = janet_getfunction(argv, 0);
    const JanetMachineCode *mc = func->def->machine_code;
    if (NULL == mc || !mc->active) return janet_wrap_nil();
    return janet_stringv(mc->code, (int32_t) mc->size);
}

JANET_CORE_FN(cfun_codegen_auto,
              "(codegen/auto &opt enable)",
              "Set if the current thread compiles all new functions to machine code, "
              "including those from `eval` and `import`. Off by default. Returns the current setting.") {
    janet_arity(argc, 0, 1);
    if (argc == 1) {
        int enable = janet_getboolean(argv, 0);
        if (enable) codegen_assert_supported();
        janet_vm.codegen_auto = enable;
    }
    return janet_wrap_boolean(janet_vm.codegen_auto);
}

/* Module entry point */
void janet_lib_codegen(JanetTable *env) {
    JanetRegExt cfuns[] = {
        JANET_CORE_REG("codegen/supported?", cfun_codegen_supported),
        JANET_CORE_REG("codegen/compile", cfun_codegen_compile),
        JANET_CORE_REG("codegen/code", cfun_codegen_code),
        JANET_CORE_REG("codegen/auto", cfun_codegen_auto),
        JANET_REG_END
    };
    janet_core_cfuns_ext(env, NULL, cfuns);
}
