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
#include "compile.h"
#include "fiber.h"
#include "gc.h"
#include "peg.h"
#include "state.h"
#include "util.h"
#endif

/* Compile bytecode to machine code, one function at a time.
 *
 * Every instruction is translated on its own, in order. Common cases are
 * emitted inline, while the rest is moved out of line after the main code, and
 * either calls the matching function in janet_vm_ops or leaves to the
 * interpreter.
 *
 * Loops are emitted a second time, specialized for slots that hold numbers.
 * Specialized code omits type checks, and keeps such slots in xmm registers.
 * It is entered through guards that check and load those slots, and that fall
 * back to the general code. Every change to a register is also written to its
 * slot, so the stack is always up to date and leaving specialized code needs no
 * further work.
 *
 * Calls of small functions are replaced by the instructions of the function. This
 * happens to the bytecode, before anything else. Such code uses the same slots as
 * the frame that a call would create, which only comes into being when something
 * besides common cases happens: then the function itself continues. Calls in such
 * functions are replaced as well, including tail calls.
 *
 * Most other calls count how often they run. After a while, the function gets
 * compiled again with a copy of whatever they call, which is used as long as the
 * callee has the same funcdef. This is what makes functions such as map fast. The
 * same happens when copies turn out to be incomplete, as they can only contain what
 * was known about the calls in them at that time.
 * Operators and data structures that are called with a key become single instructions,
 * and so do C functions such as math/floor, type and not. A call that has run any other C function
 * checks only for the type, and is the same for all of them.
 *
 * Other C functions can look at frames, or never return. Inlined code creates all frames
 * that would exist before it calls one, and removes them again afterwards.
 *
 * Closures, small tuples and arrays, and small structs and tables with constant keys take
 * their memory from the lists of free blocks in the VM. So does the tuple of a function
 * with variable arguments. C code takes over when a list is empty or it is time to
 * collect garbage, so that this happens at the same time as without machine code.
 *
 * The garbage collector does not know about values in inlined code. It never runs
 * there, but only once the outermost inlined function has returned, or while there are
 * frames for everything. */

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
 * and only CG_STACK changes, except that CG_FIBER does when another fiber goes on. */
#define CG_STACK RBX /* fiber->data + fiber->frame */
#define CG_FIBER RBP
#define CG_VM R13    /* &janet_vm + CG_VM_START */
#define CG_OPS R14   /* janet_vm_ops */

/* Condition codes. Flipping the lowest bit negates the condition. */
typedef enum {
    CC_B = 0x2,
    CC_AE = 0x3,
    CC_E = 0x4,
    CC_NE = 0x5,
    CC_BE = 0x6,
    CC_A = 0x7,
    CC_S = 0x8,
    CC_P = 0xA,
    CC_NP = 0xB,
    CC_L = 0xC,
    CC_GE = 0xD,
    CC_LE = 0xE,
    CC_G = 0xF,
    CC_ALWAYS = 0x10
} Cond;

/* Jump targets, each relative to one bytecode instruction */
typedef enum {
    TO_INSTRUCTION, /* Run the instruction */
    TO_SLOW,        /* Run the instruction with janet_vm_ops */
    TO_INTERPRETER, /* Leave, and let the interpreter run the instruction */
    TO_LOOP,        /* Run the instruction in specialized code */
    TO_LOOP_SLOW,   /* Like TO_SLOW, but continue in specialized code */
    TO_LOOP_GUARD,  /* Enter specialized code if possible */
    TARGET_COUNT
} Target;

typedef struct {
    uint32_t position; /* of a 32 bit displacement */
    int32_t pc;
    Target target;
} Fixup;

/* A direct jump or call to a stub */
typedef struct {
    uint32_t position; /* of a 32 bit displacement */
    int32_t field;     /* of the VM, relative to CG_VM */
} StubJump;

#define CG_NO_OFFSET UINT32_MAX

/* Specialized code keeps pointers to arrays in these. They are 0 if the slot contains
 * anything else. */
#define CG_ARRAY_COUNT 2
static const Reg cg_array_registers[CG_ARRAY_COUNT] = { R12, R15 };

/* Slots that can be kept in registers. Higher slots are only for far moves. */
#define CG_TRACKED_SLOTS 256

typedef struct {
    uint64_t bits[CG_TRACKED_SLOTS / 64];
} SlotSet;

/* What is certain before an instruction, no matter how it is reached. This follows from the
 * bytecode alone, so it also holds when the interpreter or a slow path has run the
 * instructions before. */
typedef struct {
    SlotSet integers; /* Numbers without a fraction, but maybe too large for an index, infinite or NaN */
    SlotSet booleans;
    uint8_t stack;    /* CG_NOTHING_PUSHED and CG_HAS_SPACE */
    uint8_t pushed;   /* The number of arguments pushed since the last call, CG_PUSHED_UNKNOWN if that
                       * depends on something, or CG_PUSHED_ANY if nothing gets here */
} Facts;

#define CG_NOTHING_PUSHED 1 /* The function has pushed no arguments since its last call */
#define CG_PUSHED_UNKNOWN 0xFE
#define CG_PUSHED_ANY 0xFF
#define CG_HAS_SPACE 2      /* An argument has been checked against the maximum size of the stack */

/* A call that was replaced by the instructions of the function. Such calls form a
 * tree, whose nodes are in depth first order. */
typedef struct {
    const JanetFunction *func; /* NULL if only known at runtime */
    const JanetFuncDef *def;
    int32_t parent;     /* Index of the call that func was called from, or -1 for source */
    int32_t tree_end;   /* Index after the last call below this one */
    int32_t call;       /* pc of the call in the caller */
    int32_t is_tail;    /* If the call would replace the frame of the caller */
    int32_t base;       /* Slot of source at which the slots of def start */
    int32_t constants;  /* Index at which the constants of def start */
    int32_t pushed;     /* The most values that are pushed at once */
    SlotSet nil_before; /* Slots that have to start as nil, as only some paths set them */
} Inlined;

/* The most functions that are inlined for a call whose callee is not constant */
#define CG_CALL_TARGETS 4
/* Takes the place of a target for data structures */
#define CG_DATA_TARGET CG_CALL_TARGETS
/* The same for any C function, and for each JanetIntrinsic */
#define CG_NATIVE_TARGET (CG_DATA_TARGET + 1)
#define CG_INTRINSIC_TARGET (CG_NATIVE_TARGET + 1)

/* What a call has called so far. Its code counts down, and has the callee looked at
 * when it gets to 0. So does inlined code when it has to leave because of a call that
 * is not inlined, except that it stops at 1 to leave the rest to the regular call. */
struct JanetCallProfile {
    int32_t pc;
    int32_t argument_count;
    uint32_t origin;      /* Where the callee comes from, which other calls can share */
    int32_t remaining;
    int32_t interval;     /* What remaining starts at */
    uint32_t others;      /* Bit set of what else was called, starting with CG_DATA_TARGET */
    int32_t target_count;
    uint32_t inlined;     /* Bit set of the targets that the newest code contains */
    int32_t replaced;     /* Number of calls that the newest code replaces for this one */
    JanetFuncDef *targets[CG_CALL_TARGETS];
};

/* Jumps to a slow path that follows later on */
typedef struct {
    size_t positions[16];
    int count;
} SlowJumps;

/* The part of an instruction for something else than the items of an array. It is moved out
 * of the way, as arrays are what loops use most, but not further than after all instructions. */
typedef struct {
    int32_t pc;
    int specialize;
    size_t other;   /* Jump for another type, with the pointer in rax and the tag in rcx,
                     * unless the slot has an array register */
    SlowJumps none; /* Jumps for an index outside of the array */
    size_t items;   /* Where to go on with other items, as cg_load_items leaves them */
    size_t done;    /* Where to go on with the result */
} Detour;

typedef struct {
    JanetFuncDef *def;          /* What to compile, after inlining */
    const JanetFuncDef *source; /* What this is about at runtime */
    const JanetMachineCode *machine_code; /* That is going to have the code */
    JanetCallProfile *calls;    /* Of source */
    int32_t call_count;
    uint8_t *code;
    size_t count;
    size_t capacity;
    Fixup *fixups;
    size_t fixup_count;
    size_t fixup_capacity;
    StubJump *stub_jumps;
    size_t stub_jump_count;
    size_t stub_jump_capacity;
    uint32_t *offsets[TARGET_COUNT]; /* CG_NO_OFFSET if not emitted */
    uint8_t *is_target;              /* Per pc, if anything jumps there */
    uint8_t *needed;                 /* Bit set of Targets to emit out of line, per pc */
    Facts *facts;                    /* Per pc */
    Detour *detours;
    size_t detour_count;
    size_t detour_capacity;

    /* Inlining. The arrays are NULL if def is source. */
    int32_t *origins;                /* Per pc, the pc in source or in the inlined function */
    int32_t *sites;                  /* Per pc, 1 + the index in inlined, 0 for source, or CG_REPLACEMENT */
    int32_t *pushed;                 /* Per pc, how many values its function has pushed */
    int32_t pushed_count;            /* The same for instructions to add */
    int32_t replaced;                /* Number of calls replaced so far, also inside of others */
    int can_allocate;                /* If inlined functions have added a CG_MAKE or CG_NATIVE */
    SlotSet *unset;                  /* Per pc, slots of an inlined function without any value yet */
    Inlined *inlined;
    int32_t inlined_count;
    size_t instruction_capacity;
    size_t inlined_capacity;
    size_t constant_capacity;

    /* Specialization of loops */
    int specialize;                  /* Set while emitting specialized code */
    uint8_t *loop_depth;             /* Per pc, or NULL without any loop to specialize */
    SlotSet *numbers;                /* Per pc, what guards ensure before the instruction */
    uint8_t registers[CG_TRACKED_SLOTS]; /* xmm register for each slot, or 0 */
    int32_t arrays[CG_ARRAY_COUNT];  /* Slots whose arrays are in cg_array_registers, or -1 */
    int needs_space;                 /* If guards have to check for CG_HAS_SPACE */
    int is_hidden;                   /* If only a register needs the number that an instruction stores */
} Codegen;

static void *cg_grow(void *mem, size_t *capacity, size_t needed, size_t itemsize) {
    if (needed <= *capacity) return mem;
    /* Most arrays stay smaller than the minimum */
    size_t newcap = needed < 32 ? 64 : 2 * needed;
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

#define CG_CODE_CAPACITY 4096 /* To start with */

/* Get the address of the next n bytes, without emitting them. Inlined as it is used several
 * times per instruction. */
static inline uint8_t *cg_reserve(Codegen *c, size_t n) {
    if (c->count + n > c->capacity)
        c->code = cg_grow(c->code, &c->capacity, c->count + n + CG_CODE_CAPACITY / 2, 1);
    return c->code + c->count;
}

static inline uint8_t *cg_emit(Codegen *c, size_t n) {
    uint8_t *bytes = cg_reserve(c, n);
    c->count += n;
    return bytes;
}

static void cg_emit_bytes(Codegen *c, const void *bytes, size_t n) {
    memcpy(cg_emit(c, n), bytes, n);
}

static void cg_emit1(Codegen *c, int byte) {
    *cg_emit(c, 1) = (uint8_t) byte;
}

static void cg_emit4(Codegen *c, int32_t x) {
    memcpy(cg_emit(c, 4), &x, 4);
}

/* Opcodes are written as in the processor manuals, such as 0xF20F58 for addsd.
 * CG_W requests a 64 bit operand size. */
#define CG_W 0x1000000

/* Emit an opcode and up to 8 bytes that follow it, of which the lowest comes first */
static void cg_emit_opcode(Codegen *c, int op, int reg, int index, int base, uint64_t operand, int operand_size) {
    int prefix = (op >> 16) & 0xFF;
    int escape = (op >> 8) & 0xFF;
    int rex = ((op & CG_W) ? 8 : 0) | (reg >> 3 << 2) | (index >> 3 << 1) | (base >> 3);
    /* Write everything that could be there, and only go on if it is */
    uint8_t *start = cg_reserve(c, 12);
    uint8_t *bytes = start;
    *bytes = (uint8_t) prefix;
    bytes += prefix != 0;
    *bytes = (uint8_t)(0x40 | rex);
    bytes += rex != 0;
    *bytes = (uint8_t) escape;
    bytes += escape != 0;
    *bytes++ = (uint8_t) op;
    memcpy(bytes, &operand, 8);
    c->count += (size_t)(bytes - start + operand_size);
}

/* op with a register, or an opcode extension, and a second register */
static void cg_op_rr(Codegen *c, int op, int reg, int rm) {
    cg_emit_opcode(c, op, reg, 0, rm, (uint64_t)(0xC0 | (reg & 7) << 3 | (rm & 7)), 1);
}

/* op with a register, or an opcode extension, and memory at base + disp */
static void cg_op_rm(Codegen *c, int op, int reg, Reg base, int32_t disp) {
    int bytes = disp == 0 && (base & 7) != RBP ? 0 : disp >= -128 && disp < 128 ? 1 : 4;
    uint64_t operand = (uint64_t)((bytes == 4 ? 0x80 : bytes << 6) | (reg & 7) << 3 | (base & 7));
    int size = 1;
    if ((base & 7) == RSP) operand |= 0x24 << 8 * size++;
    operand |= (uint64_t)(uint32_t) disp << 8 * size;
    cg_emit_opcode(c, op, reg, 0, base, operand, size + bytes);
}

/* op with a register and memory at base + (index << scale) */
static void cg_op_rxd(Codegen *c, int op, int reg, Reg base, Reg index, int scale, int8_t disp) {
    int bytes = disp != 0 || (base & 7) == RBP;
    uint64_t modes = (uint64_t)(bytes << 6 | 0x04 | (reg & 7) << 3 | (scale << 6 | (index & 7) << 3 | (base & 7)) << 8);
    cg_emit_opcode(c, op, reg, index, base, modes | (uint64_t)(uint8_t) disp << 16, 2 + bytes);
}

static void cg_op_rx(Codegen *c, int op, int reg, Reg base, Reg index, int scale) {
    cg_op_rxd(c, op, reg, base, index, scale, 0);
}

#define CG_MOV_LOAD (0x8B)
#define CG_MOV_STORE (0x89)
#define CG_MOV_STORE_IMM (0xC7)
#define CG_MOVSXD_LOAD (CG_W | 0x63)
#define CG_LEA (0x8D)
#define CG_ADD_LOAD (0x03)
#define CG_SUB_LOAD (0x2B)
#define CG_CMP_LOAD (0x3B)
#define CG_TEST (0x85)
#define CG_TEST8_IMM (0xF6) /* followed by 1 byte */
#define CG_ADD (0x01)
#define CG_XOR (0x31)
#define CG_XOR_LOAD (0x33)
#define CG_AND (0x21)
#define CG_OR (0x09)
#define CG_CMP (0x39)
#define CG_IMUL (0x0FAF)
#define CG_BSF (0x0FBC)
#define CG_BT (0x0FA3)
#define CG_CMOVAE_LOAD (0x0F43)
#define CG_CMOVNE_LOAD (0x0F45)
#define CG_TEST_IMM (0xF7)
#define CG_DIV (0xF7)
#define CG_DIV_UNSIGNED 6 /* edx and eax by an operand, with the remainder in edx */
#define CG_MOVZX_LOAD8 (0x0FB6)
#define CG_MOVZX_LOAD16 (0x0FB7)
#define CG_ALU_IMM8 (0x83)
#define CG_ALU_IMM (0x81)
#define CG_ALU_IMM_ADD 0
#define CG_ALU_IMM_OR 1
#define CG_ALU_IMM_AND 4
#define CG_ALU_IMM_SUB 5
#define CG_ALU_IMM_CMP 7
#define CG_SHIFT_IMM (0xC1)
#define CG_SHIFT_CL (0xD3)
#define CG_SHIFT_ROL 0
#define CG_SHIFT_SHL 4
#define CG_SHIFT_SHR 5
#define CG_SHIFT_SAR 7
#define CG_GROUP5 (0xFF)
#define CG_GROUP5_INC 0
#define CG_GROUP5_DEC 1
#define CG_GROUP5_CALL 2
#define CG_GROUP5_JMP 4
#define CG_GROUP5_PUSH 6
#define CG_POP (0x8F)
#define CG_MOVSD_LOAD (0xF20F10)
#define CG_MOVSD_STORE (0xF20F11)
#define CG_ADDSD (0xF20F58)
#define CG_MULSD (0xF20F59)
#define CG_SUBSD (0xF20F5C)
#define CG_DIVSD (0xF20F5E)
#define CG_UCOMISD (0x660F2E)
#define CG_CVTTSD2SI (0xF20F2C)
#define CG_CVTSI2SD (0xF20F2A)
#define CG_SQRTSD (0xF20F51)
#define CG_ANDPS (0x0F54)
#define CG_XORPS (0x0F57)
#define CG_MOVAPS (0x0F28)
#define CG_MOVUPS_STORE (0x0F11)
#define CG_PUNPCKLQDQ (0x660F6C)
#define CG_MOVQ_XMM_REG (CG_W | 0x660F6E)
#define CG_MOVQ_REG_XMM (CG_W | 0x660F7E)

static void cg_mov_imm64(Codegen *c, Reg reg, uint64_t value) {
    if (value >= (uint64_t) INT32_MIN) {
        /* Sign extended */
        uint64_t operand = (value & UINT32_MAX) << 8 | (uint64_t)(0xC0 | (reg & 7));
        cg_emit_opcode(c, CG_W | CG_MOV_STORE_IMM, 0, 0, reg, operand, 5);
        return;
    }
    int is_short = value <= UINT32_MAX;
    int rex = (is_short ? 0 : 8) | reg >> 3;
    uint8_t *start = cg_reserve(c, 10);
    uint8_t *bytes = start;
    *bytes = (uint8_t)(0x40 | rex);
    bytes += rex != 0;
    *bytes++ = (uint8_t)(0xB8 | (reg & 7));
    memcpy(bytes, &value, 8);
    c->count += (size_t)(bytes - start) + (is_short ? 4 : 8);
}

static int cg_fits_byte(int32_t value) {
    return value >= INT8_MIN && value <= INT8_MAX;
}

static void cg_cmp_imm(Codegen *c, Reg reg, int32_t value) {
    int is_short = cg_fits_byte(value);
    uint64_t operand = (uint64_t)(uint32_t) value << 8 | (uint64_t)(0xC0 | CG_ALU_IMM_CMP << 3 | (reg & 7));
    cg_emit_opcode(c, is_short ? CG_ALU_IMM8 : CG_ALU_IMM, 0, 0, reg, operand, is_short ? 2 : 5);
}

static void cg_cmp_mem_imm(Codegen *c, Reg base, int32_t disp, int32_t value) {
    if (cg_fits_byte(value)) {
        cg_op_rm(c, CG_ALU_IMM8, CG_ALU_IMM_CMP, base, disp);
        cg_emit1(c, value);
    } else {
        cg_op_rm(c, CG_ALU_IMM, CG_ALU_IMM_CMP, base, disp);
        cg_emit4(c, value);
    }
}

static void cg_shift_imm(Codegen *c, int width, int kind, Reg reg, int amount) {
    uint64_t operand = (uint64_t)(amount & 0xFF) << 8 | (uint64_t)(0xC0 | kind << 3 | (reg & 7));
    cg_emit_opcode(c, width | CG_SHIFT_IMM, 0, 0, reg, operand, 2);
}

/* Emit a jump with an unresolved displacement, and return its position. */
static size_t cg_jump_start(Codegen *c, Cond cc) {
    uint8_t *bytes = cg_reserve(c, 6);
    memset(bytes, 0, 6);
    if (cc == CC_ALWAYS) {
        bytes[0] = 0xE9;
        c->count += 5;
    } else {
        bytes[0] = 0x0F;
        bytes[1] = (uint8_t)(0x80 | cc);
        c->count += 6;
    }
    return c->count - 4;
}

/* The most that a direct jump can cover */
#ifndef CG_STUB_DISTANCE
#define CG_STUB_DISTANCE INT32_MAX
#endif

/* Go to the stub whose address is in a field of the VM, given as CG_VM_FIELD. Functions do so with a
 * direct jump or call, which the processor can follow without having seen it before. */
static void cg_go_to_stub(Codegen *c, int extension, int direct, int32_t field) {
    if (!c->def || janet_vm.codegen_far) {
        /* Stubs do not have an address yet, and patterns go to stubs of their own */
        cg_op_rm(c, CG_GROUP5, extension, CG_VM, field);
        return;
    }
    cg_emit1(c, direct);
    cg_emit4(c, 0);
    c->stub_jumps = cg_grow(c->stub_jumps, &c->stub_jump_capacity, c->stub_jump_count + 1, sizeof(StubJump));
    StubJump *jump = c->stub_jumps + c->stub_jump_count++;
    jump->position = (uint32_t)(c->count - 4);
    jump->field = field;
}

static void cg_call_stub(Codegen *c, int32_t field) {
    cg_go_to_stub(c, CG_GROUP5_CALL, 0xE8, field);
}

static void cg_jump_to_stub(Codegen *c, int32_t field) {
    cg_go_to_stub(c, CG_GROUP5_JMP, 0xE9, field);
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

/* A displacement for CG_VM. The register points between the fields that are only for machine code,
 * where a single byte is enough. */
#define CG_VM_START (CG_FIELD(JanetVM, codegen_exit) + 128)
#define CG_VM_FIELD(field) (CG_FIELD(JanetVM, field) - CG_VM_START)

/* Relative to the contents of a tuple */
#define CG_TUPLE_LENGTH CG_TUPLE_FIELD(length)

/* Relative to the contents of a string */
#define CG_STRING_FIELD(field) \
    ((int32_t) offsetof(JanetStringHead, field) - (int32_t) offsetof(JanetStringHead, data))

/* Relative to the contents of a struct */
#define CG_STRUCT_FIELD(field) \
    ((int32_t) offsetof(JanetStructHead, field) - (int32_t) offsetof(JanetStructHead, data))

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

/* Relative to the contents of a tuple */
#define CG_TUPLE_FIELD(field) \
    ((int32_t) offsetof(JanetTupleHead, field) - (int32_t) offsetof(JanetTupleHead, data))

/* The most inlined calls inside of each other */
#define CG_INLINE_DEPTH 8

/* Not a real instruction. Goes on with an inlined function that starts at the next
 * one, or jumps by E to the regular call. */
#define CG_INLINE JOP_INSTRUCTION_COUNT
/* Start of the body of an inlined function, once the arguments are in place */
#define CG_ENTER (JOP_INSTRUCTION_COUNT + 1)
/* Leave inlined code, and go on with the original instruction in its function */
#define CG_LEAVE (JOP_INSTRUCTION_COUNT + 2)
/* Go on with the inlined function that starts at the next instruction if that is
 * what gets called, or jump by E */
#define CG_EXPECT (JOP_INSTRUCTION_COUNT + 3)
/* Turn D arguments for inlined code into those of a regular call. They are already
 * where pushing them would put them. */
#define CG_PUSHED (JOP_INSTRUCTION_COUNT + 4)

/* Go on with the next instruction if slot A contains a data structure that gives
 * the value for a key when it is called, or jump by E */
#define CG_EXPECT_DATA (JOP_INSTRUCTION_COUNT + 5)

/* Store a new data structure in slot A, from C values that start at slot B. The
 * original instruction has its type. */
#define CG_MAKE (JOP_INSTRUCTION_COUNT + 6)
/* Go on if slot A contains the C function for the CG_INTRINSIC that follows, or any C
 * function if something else follows. Jump by E otherwise. */
#define CG_EXPECT_NATIVE (JOP_INSTRUCTION_COUNT + 10)
/* Call the C function of the original call, whose arguments are pushed, and store
 * its value in slot A */
#define CG_NATIVE (JOP_INSTRUCTION_COUNT + 8)
/* Store the result of the JanetIntrinsic C for the value in slot B in slot A */
#define CG_INTRINSIC (JOP_INSTRUCTION_COUNT + 9)
/* Store the value for the key in slot C in slot A if slot B contains one of the data
 * structures of CG_EXPECT_DATA. Only in place of a call of slot B. */
#define CG_LOOKUP (JOP_INSTRUCTION_COUNT + 11)
/* Collect garbage when it is time to */
#define CG_COLLECT (JOP_INSTRUCTION_COUNT + 7)

/* While a function is inlined whose identity is only known at runtime, it is in the
 * slot that would be the func of its frame */
#define CG_FUNCTION_SLOT(base) ((base) - JANET_FRAME_SIZE)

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

/* Not for inlined instructions */
static void cg_load_pc(Codegen *c, Reg reg, int32_t pc) {
    if (c->origins) pc = c->origins[pc];
    cg_mov_imm64(c, reg, (uint64_t)(uintptr_t)(c->source->bytecode + pc));
}

/* xmm0 and xmm1 are free for use within an instruction. */
#define CG_XMM_FIRST 2
#define CG_XMM_LAST 14
#define CG_XMM_TEMP 15

static void cg_set_add(SlotSet *set, int32_t slot) {
    if (slot >= 0 && slot < CG_TRACKED_SLOTS) set->bits[slot >> 6] |= (uint64_t) 1 << (slot & 63);
}

static void cg_set_remove(SlotSet *set, int32_t slot) {
    if (slot >= 0 && slot < CG_TRACKED_SLOTS) set->bits[slot >> 6] &= ~((uint64_t) 1 << (slot & 63));
}

static int cg_set_has(const SlotSet *set, int32_t slot) {
    return slot >= 0 && slot < CG_TRACKED_SLOTS && ((set->bits[slot >> 6] >> (slot & 63)) & 1);
}

/* The first slot of a set from slot on, or -1 */
static int32_t cg_set_next(const SlotSet *set, int32_t slot) {
    while (slot < CG_TRACKED_SLOTS) {
        uint64_t rest = set->bits[slot >> 6] >> (slot & 63);
        if (rest) return slot + __builtin_ctzll(rest);
        slot = (slot | 63) + 1;
    }
    return -1;
}

/* These return if the first set has changed */
static int cg_set_union(SlotSet *set, const SlotSet *other) {
    uint64_t change = 0;
    for (int i = 0; i < CG_TRACKED_SLOTS / 64; i++) {
        change |= other->bits[i] & ~set->bits[i];
        set->bits[i] |= other->bits[i];
    }
    return change != 0;
}

static int cg_set_intersect(SlotSet *set, const SlotSet *other) {
    uint64_t change = 0;
    for (int i = 0; i < CG_TRACKED_SLOTS / 64; i++) {
        change |= set->bits[i] & ~other->bits[i];
        set->bits[i] &= other->bits[i];
    }
    return change != 0;
}

static int cg_is_inlined(const Codegen *c, int32_t pc) {
    return c->sites && c->sites[pc] > 0;
}

#define CG_REPLACEMENT (-1)

/* If an instruction is a part of what replaces a call, but not of any inlined
 * function. When it has no fast path, the regular call starts over from the first
 * push. All values that this needs are still there. */
static int cg_is_replacement(const Codegen *c, int32_t pc) {
    return c->sites && c->sites[pc] == CG_REPLACEMENT;
}

static int cg_in_loop(const Codegen *c, int32_t pc) {
    return c->loop_depth && c->loop_depth[pc];
}

/* The register that mirrors a slot in the code being emitted, or 0 */
static int cg_slot_register(const Codegen *c, uint32_t slot) {
    return c->specialize && slot < CG_TRACKED_SLOTS ? c->registers[slot] : 0;
}

static int cg_is_number(const Codegen *c, int32_t pc, uint32_t slot) {
    return c->specialize && slot < CG_TRACKED_SLOTS &&
           ((c->numbers[pc].bits[slot >> 6] >> (slot & 63)) & 1);
}

static void cg_jump_slow(Codegen *c, Cond cc, int32_t pc) {
    cg_jump_to(c, cc, c->specialize ? TO_LOOP_SLOW : TO_SLOW, pc);
}

/* Get a slot as a double in some register, which is scratch unless the slot has
 * its own. The value is not checked. */
static int cg_operand(Codegen *c, int32_t pc, uint32_t slot, int scratch) {
    int xmm = cg_slot_register(c, slot);
    if (xmm && cg_is_number(c, pc, slot)) return xmm;
    if (!xmm) xmm = scratch;
    cg_op_rm(c, CG_MOVSD_LOAD, xmm, CG_STACK, CG_SLOT(slot));
    return xmm;
}

/* Write a number to a slot, and to its register */
static void cg_store_number(Codegen *c, uint32_t slot, int xmm) {
    int own = cg_slot_register(c, slot);
    if (own && own != xmm) cg_op_rr(c, CG_MOVAPS, own, xmm);
    if (c->is_hidden) return;
    cg_op_rm(c, CG_MOVSD_STORE, xmm, CG_STACK, CG_SLOT(slot));
}

typedef struct {
    int lhs;
    int rhs;
} Operands;

/* Get two slots as numbers, preferably in xmm0 and xmm1. Every other type is a
 * NaN when seen as a double, so one unordered comparison checks both operands.
 * An actual NaN number takes the slow path as well, which gives the same result.
 *
 * With compare, leaves the flags of comparing the numbers. Those may be NaNs in
 * specialized code. */
static Operands cg_load_numbers(Codegen *c, int32_t pc, uint32_t lhs, uint32_t rhs, int compare) {
    Operands ops;
    int check = !cg_is_number(c, pc, lhs) || !cg_is_number(c, pc, rhs);
    ops.lhs = cg_operand(c, pc, lhs, 0);
    ops.rhs = cg_operand(c, pc, rhs, 1);
    if (check || compare) cg_op_rr(c, CG_UCOMISD, ops.lhs, ops.rhs);
    if (check) cg_jump_slow(c, CC_P, pc);
    return ops;
}

/* The same, but with a constant for the right hand side. swap only affects the
 * comparison. */
static Operands cg_load_number_and_constant(Codegen *c, int32_t pc, uint32_t lhs, int32_t rhs,
        int compare, int swap) {
    Operands ops;
    int check = !cg_is_number(c, pc, lhs);
    ops.lhs = cg_operand(c, pc, lhs, 0);
    ops.rhs = 1;
    cg_load_number(c, 1, rhs);
    if (check || compare) cg_op_rr(c, CG_UCOMISD, swap ? ops.rhs : ops.lhs, swap ? ops.lhs : ops.rhs);
    if (check) cg_jump_slow(c, CC_P, pc);
    return ops;
}

/* Load a slot that must be a number equal to a 32 bit signed integer. Clobbers
 * xmm0 and xmm1. */
static void cg_load_int(Codegen *c, int32_t pc, Reg reg, uint32_t slot) {
    int xmm = cg_operand(c, pc, slot, 0);
    cg_op_rr(c, CG_CVTTSD2SI, reg, xmm);
    cg_int_to_xmm(c, 1, reg);
    cg_op_rr(c, CG_UCOMISD, xmm, 1);
    cg_jump_slow(c, CC_P, pc);
    cg_jump_slow(c, CC_NE, pc);
}

static void cg_store_int(Codegen *c, uint32_t slot, Reg reg) {
    int xmm = cg_slot_register(c, slot);
    cg_int_to_xmm(c, xmm, reg);
    cg_store_number(c, slot, xmm);
}

/* Split reg into a pointer and its tag, which goes to tag. */
static void cg_split_pointer(Codegen *c, Reg reg, Reg tag) {
    cg_op_rr(c, CG_W | CG_MOV_STORE, reg, tag);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, tag, 47);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHL, reg, 17);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHR, reg, 17);
}

/* The upper 17 bits of a value of some type as a signed number, which fits a single byte. As
 * unsigned numbers, tags are above what the same bits of any number are, except for NaN. */
#define CG_TAG(type) ((int32_t)(janet_nanbox_lowtag(type) | 0xFFFE0000u))

static void cg_slow_if(Codegen *c, SlowJumps *slow, Cond cc) {
    janet_assert(slow->count < 16, "too many jumps");
    slow->positions[slow->count++] = cg_jump_start(c, cc);
}

static void cg_slow_here(Codegen *c, const SlowJumps *slow) {
    for (int i = 0; i < slow->count; i++) cg_jump_here(c, slow->positions[i]);
}

/* Convert a value to a 32 bit signed integer if it is one. Clobbers xmm1. */
static void cg_convert_int(Codegen *c, SlowJumps *fail, Reg reg, int xmm) {
    cg_op_rr(c, CG_CVTTSD2SI, reg, xmm);
    cg_int_to_xmm(c, 1, reg);
    cg_op_rr(c, CG_UCOMISD, xmm, 1);
    cg_slow_if(c, fail, CC_P);
    cg_slow_if(c, fail, CC_NE);
}

/* Load the items of the array or tuple in rax to rax, and its length to edx. Any other
 * type jumps to other with its pointer in rax and tag in rcx. */
static void cg_load_items(Codegen *c, SlowJumps *other) {
    cg_split_pointer(c, RAX, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_ARRAY));
    size_t not_array = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetArray, data));
    size_t done = cg_jump_start(c, CC_ALWAYS);
    cg_jump_here(c, not_array);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_TUPLE));
    cg_slow_if(c, other, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_TUPLE_LENGTH);
    cg_jump_here(c, done);
}

static Detour *cg_add_detour(Codegen *c, int32_t pc) {
    size_t index = c->detour_count++;
    c->detours = cg_grow(c->detours, &c->detour_capacity, c->detour_count, sizeof(Detour));
    Detour *detour = c->detours + index;
    memset(detour, 0, sizeof(Detour));
    detour->pc = pc;
    detour->specialize = c->specialize;
    return detour;
}

/* Get the register with the array in a slot, or -1 */
static int cg_array_register(const Codegen *c, int32_t slot) {
    for (int i = 0; c->specialize && i < CG_ARRAY_COUNT; i++)
        if (c->arrays[i] == slot) return (int) cg_array_registers[i];
    return -1;
}

/* Load such a register from its slot. Clobbers rax and rcx. */
static void cg_load_array_register(Codegen *c, int i) {
    Reg reg = cg_array_registers[i];
    cg_load_slot(c, reg, (uint32_t) c->arrays[i]);
    cg_split_pointer(c, reg, RCX);
    cg_mov_imm64(c, RAX, 0);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_ARRAY));
    cg_op_rr(c, CG_W | CG_CMOVNE_LOAD, reg, RAX);
}

/* The slot that an instruction expects to contain an array, or -1 */
static int32_t cg_array_slot(uint32_t instr) {
    switch (CG_OPCODE(instr)) {
        default:
            return -1;
        case JOP_PUT:
        case JOP_PUT_INDEX:
            return (int32_t) CG_IA(instr);
        case JOP_LENGTH:
            return (int32_t) CG_IE(instr);
        case JOP_IN:
        case JOP_GET:
        case JOP_GET_INDEX:
        case JOP_NEXT:
        case CG_LOOKUP:
            return (int32_t) CG_IB(instr);
    }
}

/* Get a register with the array of such an instruction, which is rax or an array
 * register, with a detour for any other type */
static Reg cg_load_array(Codegen *c, int32_t pc, Detour **detour) {
    int32_t slot = cg_array_slot(c->def->bytecode[pc]);
    int reg = cg_array_register(c, slot);
    *detour = cg_add_detour(c, pc);
    if (reg >= 0) {
        cg_op_rr(c, CG_W | CG_TEST, reg, reg);
        (*detour)->other = cg_jump_start(c, CC_E);
        return (Reg) reg;
    }
    cg_load_slot(c, RAX, (uint32_t) slot);
    cg_split_pointer(c, RAX, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_ARRAY));
    (*detour)->other = cg_jump_start(c, CC_NE);
    return RAX;
}

/* cg_load_items for the cg_array_slot of an instruction. The detour is only valid until the
 * next one. */
static Detour *cg_load_sequence(Codegen *c, int32_t pc) {
    Detour *detour;
    Reg array = cg_load_array(c, pc, &detour);
    cg_op_rm(c, CG_MOV_LOAD, RDX, array, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, array, CG_FIELD(JanetArray, data));
    detour->items = c->count;
    return detour;
}

/* If a slot contains a 32 bit signed integer that the instruction before has loaded, get it */
static int cg_find_loaded_integer(const Codegen *c, int32_t pc, uint32_t slot, int32_t *value) {
    const JanetFuncDef *def = c->def;
    if (pc < 1 || c->is_target[pc]) return 0;
    uint32_t load = def->bytecode[pc - 1];
    if (CG_IA(load) != slot) return 0;
    if (CG_OPCODE(load) == JOP_LOAD_INTEGER) {
        *value = CG_IES(load);
        return 1;
    }
    if (CG_OPCODE(load) != JOP_LOAD_CONSTANT || (int32_t) CG_IE(load) >= def->constants_length ||
            !janet_checkint(def->constants[CG_IE(load)])) return 0;
    *value = janet_unwrap_integer(def->constants[CG_IE(load)]);
    return 1;
}

/* Load a slot as an index to reg if it certainly has no fraction, and return if it does.
 * The conversion turns everything that is not a 32 bit integer into the smallest one,
 * which is above every length in an unsigned comparison. */
static int cg_load_integer_index(Codegen *c, int32_t pc, Reg reg, uint32_t slot) {
    if (!cg_set_has(&c->facts[pc].integers, (int32_t) slot)) return 0;
    int32_t value;
    if (cg_find_loaded_integer(c, pc, slot, &value)) {
        cg_mov_imm64(c, reg, (uint32_t) value);
        return 1;
    }
    if (cg_is_number(c, pc, slot) && cg_slot_register(c, slot)) {
        cg_op_rr(c, CG_CVTTSD2SI, reg, cg_slot_register(c, slot));
    } else {
        cg_op_rm(c, CG_CVTTSD2SI, reg, CG_STACK, CG_SLOT(slot));
    }
    return 1;
}

/* Load a valid index into the sequence in rax and edx to rcx */
static void cg_load_index(Codegen *c, int32_t pc, uint32_t slot) {
    if (!cg_load_integer_index(c, pc, RCX, slot)) cg_load_int(c, pc, RCX, slot);
    cg_op_rr(c, 0x39, RDX, RCX);
    cg_jump_slow(c, CC_AE, pc); /* unsigned, so includes negative indices */
}

/* Load a slot that must be a number equal to a positive 32 bit signed integer */
static void cg_load_positive(Codegen *c, int32_t pc, Reg reg, uint32_t slot) {
    int32_t value;
    if (cg_find_loaded_integer(c, pc, slot, &value) && value > 0) {
        cg_mov_imm64(c, reg, (uint32_t) value);
        return;
    }
    /* What is no index becomes INT32_MIN */
    if (!cg_load_integer_index(c, pc, reg, slot)) cg_load_int(c, pc, reg, slot);
    cg_op_rr(c, CG_TEST, reg, reg);
    cg_jump_slow(c, CC_LE, pc);
}

/* Load the address of the captured variables that contain an upvalue to rax */
static void cg_load_environment(Codegen *c, int32_t pc, uint32_t env, uint32_t index) {
    if (cg_is_inlined(c, pc)) {
        const Inlined *site = c->inlined + c->sites[pc] - 1;
        if (site->func) {
            cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) site->func);
        } else {
            cg_load_slot(c, RAX, (uint32_t) CG_FUNCTION_SLOT(site->base));
            cg_split_pointer(c, RAX, RCX);
        }
    } else {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_STACK, CG_FRAME(func));
    }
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

/* Jump to an instruction. Specialized code goes on until the loop ends, while
 * general code tries to become specialized each time that it goes backwards. */
static void cg_jump_to_instruction(Codegen *c, Cond cc, int32_t pc, int32_t target) {
    Target kind = TO_INSTRUCTION;
    if (cg_in_loop(c, target)) {
        if (c->specialize) kind = TO_LOOP;
        else if (target <= pc) kind = TO_LOOP_GUARD;
    }
    cg_jump_to(c, cc, kind, target);
}

/* Jump to bytecode at target if cc holds, on behalf of the jump at pc. */
static void cg_branch(Codegen *c, Cond cc, int32_t pc, int32_t target) {
#ifndef JANET_NO_INTERPRETER_INTERRUPT
    if (target <= pc) {
        size_t not_taken = 0;
        if (cc != CC_ALWAYS) not_taken = cg_jump_start(c, cc ^ 1);
        cg_cmp_mem_imm(c, CG_VM, CG_VM_FIELD(auto_suspend), 0);
        cg_jump_to(c, CC_NE, TO_INTERPRETER, pc);
        cg_jump_to_instruction(c, CC_ALWAYS, pc, target);
        if (cc != CC_ALWAYS) cg_jump_here(c, not_taken);
        return;
    }
#endif
    cg_jump_to_instruction(c, cc, pc, target);
}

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
        case CG_INTRINSIC:
            return CG_IC(bytecode[pc - 1]) == JANET_INTRINSIC_NOT;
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

/* Load a condition to rax as a boolean. Keeps the flags. */
static void cg_load_condition(Codegen *c, Cond cc) {
    cg_emit1(c, 0x0F); /* setcc al */
    cg_emit1(c, 0x90 | cc);
    cg_emit1(c, 0xC0);
    cg_op_rr(c, CG_MOVZX_LOAD8, RAX, RAX); /* movzx eax, al */
    cg_op_rxd(c, CG_W | CG_MOV_LOAD, RAX, CG_VM, RAX, 3, CG_VM_FIELD(codegen_booleans));
}

/* Finish a comparison whose result is cc. If the next instruction is a jump on
 * the result, include it. */
static void cg_finish_comparison(Codegen *c, int32_t pc, Cond cc) {
    uint32_t slot = CG_IA(c->def->bytecode[pc]);
    cg_load_condition(c, cc);
    cg_store_slot(c, slot, RAX);
    if (cg_is_fused_jump(c, pc + 1)) {
        uint32_t jump = c->def->bytecode[pc + 1];
        if (CG_OPCODE(jump) == JOP_JUMP_IF_NOT) cc ^= 1;
        cg_branch(c, cc, pc + 1, pc + 1 + CG_IES(jump));
    }
}

/* Integers have a single representation as a number, besides 0, whose sign is ignored */
static void cg_compare_equals_constant(Codegen *c, int32_t pc, int negate) {
    uint32_t instr = c->def->bytecode[pc];
    int32_t value = CG_ICS(instr);
    int xmm = cg_is_number(c, pc, CG_IB(instr)) ? cg_slot_register(c, CG_IB(instr)) : 0;
    if (value) cg_mov_imm64(c, RCX, janet_wrap_integer(value).u64);
    if (xmm) cg_op_rr(c, CG_MOVQ_REG_XMM, xmm, RAX);
    else if (!value) cg_load_slot(c, RAX, CG_IB(instr));
    if (!value) cg_op_rr(c, CG_W | CG_ADD, RAX, RAX);
    else if (xmm) cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    else cg_op_rm(c, CG_W | CG_CMP_LOAD, RCX, CG_STACK, CG_SLOT(CG_IB(instr)));
    cg_finish_comparison(c, pc, negate ? CC_NE : CC_E);
}

static void cg_branch_if_nil(Codegen *c, int32_t pc, int negate) {
    uint32_t instr = c->def->bytecode[pc];
    cg_load_slot(c, RAX, CG_IA(instr));
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RAX, 47);
    cg_cmp_imm(c, RAX, CG_TAG(JANET_NIL));
    cg_branch(c, negate ? CC_NE : CC_E, pc, pc + CG_IES(instr));
}

/* Leave the flags as CC_E if the value in a slot is falsy, and as CC_NE otherwise */
static void cg_test_truthy(Codegen *c, int32_t pc, uint32_t slot) {
    if (cg_set_has(&c->facts[pc].booleans, (int32_t) slot)) {
        cg_op_rm(c, CG_TEST8_IMM, 0, CG_STACK, CG_SLOT(slot));
        cg_emit1(c, 1);
        return;
    }
    cg_load_slot(c, RAX, slot);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RCX);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RCX, 47);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_BOOLEAN));
    size_t is_boolean = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_NIL));
    size_t done = cg_jump_start(c, CC_ALWAYS);
    cg_jump_here(c, is_boolean);
    cg_emit1(c, 0xA8); /* test al, 1 */
    cg_emit1(c, 1);
    cg_jump_here(c, done);
}

static void cg_branch_if_truthy(Codegen *c, int32_t pc, int negate) {
    uint32_t instr = c->def->bytecode[pc];
    cg_test_truthy(c, pc, CG_IA(instr));
    cg_branch(c, negate ? CC_E : CC_NE, pc, pc + CG_IES(instr));
}

static void cg_push_slots(Codegen *c, int32_t pc, int n, const uint32_t *slots) {
    int32_t pushed = c->facts[pc].pushed;
    if (pushed < CG_PUSHED_UNKNOWN && !cg_is_inlined(c, pc)) {
        /* These are at a fixed distance from the frame */
        int32_t first = c->source->slotcount + JANET_FRAME_SIZE + pushed;
        cg_op_rm(c, CG_MOV_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
        cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_ADD, RDX);
        cg_emit1(c, n);
        cg_op_rm(c, CG_CMP_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, capacity));
        cg_jump_slow(c, CC_A, pc);
        for (int i = 0; i < n; i++) {
            cg_load_slot(c, RAX, slots[i]);
            cg_store_slot(c, (uint32_t)(first + i), RAX);
        }
        cg_op_rm(c, CG_MOV_STORE, RDX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
        return;
    }
    cg_op_rm(c, CG_MOVSXD_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_LEA, RDX, RCX, n);
    cg_op_rm(c, CG_CMP_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    cg_jump_slow(c, CC_A, pc);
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
    Operands ops = is_immediate
                   ? cg_load_number_and_constant(c, pc, CG_IB(instr), CG_ICS(instr), 0, 0)
                   : cg_load_numbers(c, pc, CG_IB(instr), CG_IC(instr), 0);
    int dest = cg_slot_register(c, CG_IA(instr));
    if (dest == ops.rhs && dest != ops.lhs) dest = 0; /* rhs is still needed */
    if (dest != ops.lhs) cg_op_rr(c, CG_MOVAPS, dest, ops.lhs);
    cg_op_rr(c, op, dest, ops.rhs);
    cg_store_number(c, CG_IA(instr), dest);
}

static int cg_can_round(void) {
    return __builtin_cpu_supports("sse4.1") != 0;
}

static JanetCFunction cg_intrinsic_function(JanetIntrinsic op) {
    if (op == JANET_INTRINSIC_TYPE) return janet_type_function;
    if (op == JANET_INTRINSIC_NOT) return janet_not_function;
    if (op == JANET_INTRINSIC_STATUS) return janet_fiber_status_function;
    return janet_math_functions[op];
}

/* Get the JanetIntrinsic for a C function, if there is one */
static JanetIntrinsic cg_find_intrinsic(JanetCFunction fun) {
    int op = JANET_INTRINSIC_COUNT - 1;
    while (op != JANET_INTRINSIC_NONE && cg_intrinsic_function((JanetIntrinsic) op) != fun) op--;
    if (op >= JANET_INTRINSIC_FLOOR && op <= JANET_INTRINSIC_ROUND && !cg_can_round()) return JANET_INTRINSIC_NONE;
    return (JanetIntrinsic) op;
}

/* The operand of roundsd, along with not raising an inexact exception */
#define CG_ROUND_DOWN 0x9
#define CG_ROUND_UP 0xA
#define CG_ROUND_TO_ZERO 0xB

/* Round xmm15 to an integer. Only if cg_can_round. */
static void cg_round_temp(Codegen *c, int mode) {
    static const uint8_t round_temp[] = {
        0x66, 0x45, 0x0F, 0x3A, 0x0B, 0xFF /* roundsd xmm15, xmm15, mode */
    };
    cg_emit_bytes(c, round_temp, sizeof(round_temp));
    cg_emit1(c, mode);
}

/* Floored division, and the matching modulo. A NaN result takes the slow path,
 * which includes a modulo by zero. */
static void cg_floor_divide(Codegen *c, int32_t pc, int is_modulo) {
    uint32_t instr = c->def->bytecode[pc];
    if (!cg_can_round()) {
        cg_jump_slow(c, CC_ALWAYS, pc);
        return;
    }
    Operands ops = cg_load_numbers(c, pc, CG_IB(instr), CG_IC(instr), 0);
    cg_op_rr(c, CG_MOVAPS, CG_XMM_TEMP, ops.lhs);
    cg_op_rr(c, CG_DIVSD, CG_XMM_TEMP, ops.rhs);
    cg_round_temp(c, CG_ROUND_DOWN);
    if (!is_modulo) {
        cg_store_number(c, CG_IA(instr), CG_XMM_TEMP);
        return;
    }
    cg_op_rr(c, CG_MULSD, CG_XMM_TEMP, ops.rhs);
    if (ops.lhs != 0) cg_op_rr(c, CG_MOVAPS, 0, ops.lhs);
    cg_op_rr(c, CG_SUBSD, 0, CG_XMM_TEMP);
    cg_op_rr(c, CG_UCOMISD, 0, 0);
    cg_jump_slow(c, CC_P, pc);
    cg_store_number(c, CG_IA(instr), 0);
}

/* Get the type of a value, as a keyword. Abstract types have names of their own. */
static void cg_type(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    if (cg_is_number(c, pc, CG_IB(instr))) {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_VM, CG_VM_FIELD(type_keywords[JANET_NUMBER]));
    } else {
        cg_load_slot(c, RAX, CG_IB(instr));
        cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RAX, 47);
        cg_cmp_imm(c, RAX, CG_TAG(JANET_ABSTRACT));
        cg_jump_slow(c, CC_E, pc);
        /* Everything below the first tag is a number as well */
        cg_cmp_imm(c, RAX, CG_TAG(JANET_NUMBER));
        size_t is_tag = cg_jump_start(c, CC_AE);
        cg_mov_imm64(c, RAX, (uint64_t) CG_TAG(JANET_NUMBER));
        cg_jump_here(c, is_tag);
        cg_op_rx(c, CG_W | CG_LEA, RAX, CG_VM, RAX, 3);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX,
                 CG_VM_FIELD(type_keywords) - 8 * CG_TAG(JANET_NUMBER));
    }
    cg_store_slot(c, CG_IA(instr), RAX);
}

/* Load where the first argument for a call goes, relative to the stack of the fiber */
static void cg_load_argument_position(Codegen *c) {
    cg_op_rm(c, CG_MOV_LOAD, RAX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_LEA, RAX, RAX, c->source->slotcount + JANET_FRAME_SIZE);
}

/* Leave a call to the regular one unless there is space for its argument, which must be
 * the only one. Inlined functions have checked that already. Clobbers rax. */
static void cg_check_argument(Codegen *c, int32_t pc) {
    int stack = c->facts[pc].stack;
    if (c->specialize) {
        /* Checked by cg_compile_guard */
        c->needs_space |= cg_is_replacement(c, pc) && !(stack & CG_HAS_SPACE);
        stack |= CG_HAS_SPACE;
    }
    if (!cg_is_replacement(c, pc) || stack == (CG_NOTHING_PUSHED | CG_HAS_SPACE)) return;
    cg_load_argument_position(c);
    if (!(stack & CG_NOTHING_PUSHED)) {
        cg_op_rm(c, CG_CMP_LOAD, RAX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
        cg_jump_slow(c, CC_NE, pc);
    }
    if (!(stack & CG_HAS_SPACE)) {
        cg_op_rm(c, CG_CMP_LOAD, RAX, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
        cg_jump_slow(c, CC_GE, pc);
    }
}

static void cg_intrinsic(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    cg_check_argument(c, pc);
    if (CG_IC(instr) == JANET_INTRINSIC_TYPE) {
        cg_type(c, pc);
        return;
    }
    if (CG_IC(instr) == JANET_INTRINSIC_NOT) {
        cg_test_truthy(c, pc, CG_IB(instr));
        cg_finish_comparison(c, pc, CC_E);
        return;
    }
    if (CG_IC(instr) == JANET_INTRINSIC_STATUS) {
        cg_load_slot(c, RAX, CG_IB(instr));
        cg_split_pointer(c, RAX, RCX);
        cg_cmp_imm(c, RCX, CG_TAG(JANET_FIBER));
        cg_jump_slow(c, CC_NE, pc);
        cg_op_rm(c, CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetFiber, flags));
        cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, RAX);
        cg_emit4(c, JANET_FIBER_STATUS_MASK);
        cg_shift_imm(c, 0, CG_SHIFT_SHR, RAX, JANET_FIBER_STATUS_OFFSET);
        cg_op_rx(c, CG_W | CG_LEA, RAX, CG_VM, RAX, 3);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_VM_FIELD(status_keywords));
        cg_store_slot(c, CG_IA(instr), RAX);
        return;
    }
    int xmm = cg_operand(c, pc, CG_IB(instr), 0);
    if (!cg_is_number(c, pc, CG_IB(instr))) {
        cg_op_rr(c, CG_UCOMISD, xmm, xmm);
        cg_jump_slow(c, CC_P, pc);
    }
    cg_op_rr(c, CG_MOVAPS, CG_XMM_TEMP, xmm);
    switch ((JanetIntrinsic) CG_IC(instr)) {
        default:
            break;
        case JANET_INTRINSIC_ABS:
            cg_mov_imm64(c, RAX, INT64_MAX);
            cg_op_rr(c, CG_MOVQ_XMM_REG, 1, RAX);
            cg_op_rr(c, CG_ANDPS, CG_XMM_TEMP, 1);
            break;
        case JANET_INTRINSIC_SQRT:
            cg_op_rr(c, CG_SQRTSD, CG_XMM_TEMP, CG_XMM_TEMP);
            break;
        case JANET_INTRINSIC_FLOOR:
            cg_round_temp(c, CG_ROUND_DOWN);
            break;
        case JANET_INTRINSIC_CEIL:
            cg_round_temp(c, CG_ROUND_UP);
            break;
        case JANET_INTRINSIC_TRUNC:
            cg_round_temp(c, CG_ROUND_TO_ZERO);
            break;
        case JANET_INTRINSIC_ROUND:
            /* Add the largest number below 0.5 with the same sign. With 0.5 itself, the
             * sum could be rounded up to the next integer. */
            cg_op_rr(c, CG_MOVQ_REG_XMM, CG_XMM_TEMP, RAX);
            cg_shift_imm(c, CG_W, CG_SHIFT_SHR, RAX, 63);
            cg_shift_imm(c, CG_W, CG_SHIFT_SHL, RAX, 63);
            cg_mov_imm64(c, RCX, janet_wrap_number(0.49999999999999994).u64);
            cg_op_rr(c, CG_W | CG_OR, RCX, RAX);
            cg_op_rr(c, CG_MOVQ_XMM_REG, 1, RAX);
            cg_op_rr(c, CG_ADDSD, CG_XMM_TEMP, 1);
            cg_round_temp(c, CG_ROUND_TO_ZERO);
            break;
    }
    cg_store_number(c, CG_IA(instr), CG_XMM_TEMP);
}

/* Only for positive integers, which rules out traps and a result of -0. */
static void cg_remainder(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    int is_integer = cg_set_has(&c->facts[pc].integers, CG_IB(instr)) &&
                     cg_set_has(&c->facts[pc].integers, CG_IC(instr));
    if (!c->specialize && !is_integer) {
        cg_op_rm(c, CG_MOVSD_LOAD, 0, CG_STACK, CG_SLOT(CG_IB(instr)));
        cg_op_rm(c, CG_MOVSD_LOAD, 1, CG_STACK, CG_SLOT(CG_IC(instr)));
        cg_call_stub(c, CG_VM_FIELD(codegen_remainder));
        cg_jump_slow(c, CC_B, pc);
        cg_store_number(c, CG_IA(instr), 0);
        return;
    }
    cg_load_positive(c, pc, RAX, CG_IB(instr));
    cg_load_positive(c, pc, RCX, CG_IC(instr));
    cg_op_rr(c, CG_XOR, RDX, RDX);
    cg_op_rr(c, CG_DIV, CG_DIV_UNSIGNED, RCX);
    cg_store_int(c, CG_IA(instr), RDX);
}

/* Specialized code only has to move numbers through registers. The source of a
 * move to a tracked number is a number as well. */
static void cg_move(Codegen *c, int32_t pc, uint32_t dest, uint32_t source) {
    if (cg_is_number(c, pc, source)) {
        cg_store_number(c, dest, cg_operand(c, pc, source, 0));
    } else {
        cg_load_slot(c, RAX, source);
        cg_store_slot(c, dest, RAX);
    }
}

/* Store a constant that might be a number */
static void cg_store_constant_number(Codegen *c, uint32_t slot, Janet value) {
    int xmm = cg_slot_register(c, slot);
    if (c->is_hidden) cg_mov_imm64(c, RAX, value.u64);
    else cg_store_constant(c, slot, value);
    if (xmm) cg_op_rr(c, CG_MOVQ_XMM_REG, xmm, RAX);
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
    if (swap) cg_load_numbers(c, pc, CG_IC(instr), CG_IB(instr), 1);
    else cg_load_numbers(c, pc, CG_IB(instr), CG_IC(instr), 1);
    cg_finish_comparison(c, pc, cc);
}

/* Check if a slot certainly contains a value that only equals itself, such as a
 * keyword. That is a constant, a type or a boolean. Only instructions that cannot run anything
 * else may follow the one that stores it. */
static int cg_is_identity(const Codegen *c, int32_t pc, uint32_t slot) {
    const JanetFuncDef *def = c->def;
    while (pc > 0 && !c->is_target[pc]) {
        uint32_t instr = def->bytecode[--pc];
        uint32_t opcode = CG_OPCODE(instr);
        if (opcode != JOP_LOAD_CONSTANT && opcode != CG_INTRINSIC) return 0;
        if (CG_IA(instr) != slot) continue;
        if (opcode == CG_INTRINSIC) return CG_IC(instr) >= JANET_INTRINSIC_TYPE;
        return (int32_t) CG_IE(instr) < def->constants_length &&
               !janet_checktypes(def->constants[CG_IE(instr)],
                                 JANET_TFLAG_NUMBER | JANET_TFLAG_STRING | JANET_TFLAG_TUPLE |
                                 JANET_TFLAG_STRUCT | JANET_TFLAG_ABSTRACT);
    }
    return 0;
}

/* Only strings and types that are compared by their contents need the slow path,
 * and only if they are not identical. */
static void cg_compare_equality(Codegen *c, int32_t pc, Cond cc) {
    uint32_t instr = c->def->bytecode[pc];
    if (cg_is_identity(c, pc, CG_IB(instr)) || cg_is_identity(c, pc, CG_IC(instr))) {
        cg_load_slot(c, RAX, CG_IB(instr));
        cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, CG_STACK, CG_SLOT(CG_IC(instr)));
        cg_finish_comparison(c, pc, cc);
        return;
    }
    int lhs = cg_operand(c, pc, CG_IB(instr), 0);
    int rhs = cg_operand(c, pc, CG_IC(instr), 1);
    static const JanetType contents[] = { JANET_STRING, JANET_TUPLE, JANET_STRUCT, JANET_ABSTRACT };
    SlowJumps done = { {0}, 0 };
    cg_op_rr(c, CG_UCOMISD, lhs, rhs);
    cg_slow_if(c, &done, CC_NP);

    /* Not two ordered numbers. Everything that goes to done has to set the flags. */
    cg_load_slot(c, RAX, CG_IB(instr));
    cg_load_slot(c, RCX, CG_IC(instr));
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RDX);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RDX, 47);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RCX, RSI);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RSI, 47);
    cg_op_rr(c, CG_CMP, RSI, RDX);
    cg_slow_if(c, &done, CC_NE);
    cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    size_t identical = cg_jump_start(c, CC_E);
    for (size_t i = 0; i < sizeof(contents) / sizeof(contents[0]); i++) {
        cg_cmp_imm(c, RDX, CG_TAG(contents[i]));
        cg_jump_slow(c, CC_E, pc);
    }
    cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    cg_slow_if(c, &done, CC_ALWAYS);
    cg_jump_here(c, identical);
    /* NaN differs from itself. All types besides numbers have a higher tag. */
    cg_cmp_imm(c, RDX, CG_TAG(JANET_NUMBER));
    size_t is_nan = cg_jump_start(c, CC_BE);
    cg_op_rr(c, CG_CMP, RDX, RDX);
    cg_slow_if(c, &done, CC_ALWAYS);
    cg_jump_here(c, is_nan);
    cg_op_rr(c, CG_W | CG_TEST, CG_STACK, CG_STACK); /* never NULL */
    cg_slow_here(c, &done);
    cg_finish_comparison(c, pc, cc);
}

/* What an instruction does to its slots, as far as numbers are concerned. Slots
 * are -1 if there are none. */
typedef struct {
    int32_t operands[2]; /* Need to be numbers for the fast path, which checks that */
    int32_t written;
    int32_t moved;       /* Slot that written is a copy of */
    int is_number;       /* written is a number, at least after the fast path */
} Effects;

static Effects cg_effects(const JanetFuncDef *def, uint32_t instr) {
    Effects e = { { -1, -1 }, (int32_t) CG_IA(instr), -1, 0 };
    switch (CG_OPCODE(instr)) {
        default:
            break;
        case JOP_ADD:
        case JOP_SUBTRACT:
        case JOP_MULTIPLY:
        case JOP_DIVIDE:
        case JOP_DIVIDE_FLOOR:
        case JOP_MODULO:
        case JOP_REMAINDER:
        case JOP_BAND:
        case JOP_BOR:
        case JOP_BXOR:
        case JOP_SHIFT_LEFT:
        case JOP_SHIFT_RIGHT:
            e.is_number = 1;
        /* fallthrough */
        case JOP_GREATER_THAN:
        case JOP_GREATER_THAN_EQUAL:
        case JOP_LESS_THAN:
        case JOP_LESS_THAN_EQUAL:
            e.operands[0] = CG_IB(instr);
            e.operands[1] = CG_IC(instr);
            break;
        case JOP_ADD_IMMEDIATE:
        case JOP_SUBTRACT_IMMEDIATE:
        case JOP_MULTIPLY_IMMEDIATE:
        case JOP_DIVIDE_IMMEDIATE:
        case JOP_SHIFT_LEFT_IMMEDIATE:
        case JOP_SHIFT_RIGHT_IMMEDIATE:
            e.is_number = 1;
        /* fallthrough */
        case JOP_GREATER_THAN_IMMEDIATE:
        case JOP_LESS_THAN_IMMEDIATE:
            e.operands[0] = CG_IB(instr);
            break;
        case CG_INTRINSIC:
            if (CG_IC(instr) >= JANET_INTRINSIC_TYPE) break;
            e.is_number = 1;
            e.operands[0] = CG_IB(instr);
            break;
        case JOP_BNOT:
        case JOP_SHIFT_RIGHT_UNSIGNED:
        case JOP_SHIFT_RIGHT_UNSIGNED_IMMEDIATE:
        case JOP_COMPARE:
        case JOP_LENGTH:
            /* Always a number, with operands that often are not */
            e.is_number = 1;
            break;
        case JOP_LOAD_INTEGER:
            e.is_number = 1;
            break;
        case JOP_LOAD_CONSTANT:
            e.is_number = (int32_t) CG_IE(instr) < def->constants_length &&
                          janet_checktype(def->constants[CG_IE(instr)], JANET_NUMBER);
            break;
        case JOP_MOVE_NEAR:
            e.moved = (int32_t) CG_IE(instr);
            break;
        case JOP_MOVE_FAR:
            e.moved = (int32_t) CG_IA(instr);
            e.written = (int32_t) CG_IE(instr);
            break;
        case JOP_LOAD_NIL:
        case JOP_LOAD_TRUE:
        case JOP_LOAD_FALSE:
        case JOP_LOAD_SELF:
        case JOP_MAKE_ARRAY:
        case JOP_MAKE_BUFFER:
        case JOP_MAKE_STRING:
        case JOP_MAKE_STRUCT:
        case JOP_MAKE_TABLE:
        case JOP_MAKE_TUPLE:
        case JOP_MAKE_BRACKET_TUPLE:
            e.written = (int32_t) CG_ID(instr);
            break;
        case CG_INLINE:
        case CG_ENTER:
        case CG_LEAVE:
        case CG_EXPECT:
        case CG_EXPECT_DATA:
        case CG_EXPECT_NATIVE:
        case CG_PUSHED:
        case CG_COLLECT:
        case JOP_NOOP:
        case JOP_ERROR:
        case JOP_TYPECHECK:
        case JOP_RETURN:
        case JOP_RETURN_NIL:
        case JOP_TAILCALL:
        case JOP_JUMP:
        case JOP_JUMP_IF:
        case JOP_JUMP_IF_NOT:
        case JOP_JUMP_IF_NIL:
        case JOP_JUMP_IF_NOT_NIL:
        case JOP_SET_UPVALUE:
        case JOP_PUSH:
        case JOP_PUSH_2:
        case JOP_PUSH_3:
        case JOP_PUSH_ARRAY:
        case JOP_PUT:
        case JOP_PUT_INDEX:
            e.written = -1;
            break;
    }
    return e;
}

/* Push all values of an array or tuple */
static void cg_push_array(Codegen *c, int32_t pc) {
    const Reg values = RAX, count = RDX, top = RCX, target = RSI, next_top = RDI;
    SlowJumps other = { {0}, 0 };
    cg_load_slot(c, RAX, CG_ID(c->def->bytecode[pc]));
    cg_load_items(c, &other);
    size_t is_sequence = cg_jump_start(c, CC_ALWAYS);
    cg_slow_here(c, &other);
    cg_jump_slow(c, CC_ALWAYS, pc);
    cg_jump_here(c, is_sequence);

    /* C code collects garbage after this instruction if it is time to */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDI, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RDI, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_jump_slow(c, CC_AE, pc);
    cg_op_rm(c, CG_MOVSXD_LOAD, top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rx(c, CG_W | CG_LEA, next_top, top, count, 0); /* less than 2^32 */
    cg_op_rm(c, CG_CMP_LOAD, next_top, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    cg_jump_slow(c, CC_A, pc);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, target, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, target, target, top, 3);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rm(c, CG_LEA, count, count, -1);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, RCX, values, count, 3);
    cg_op_rx(c, CG_W | CG_MOV_STORE, RCX, target, count, 3);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_TEST, count, count);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
}

/* Load the active machine code of the funcdef in def, or take the slow path */
static void cg_load_machine_code(Codegen *c, SlowJumps *slow, Reg mc, Reg def) {
    cg_op_rm(c, CG_W | CG_MOV_LOAD, mc, def, CG_FIELD(JanetFuncDef, machine_code));
    cg_op_rr(c, CG_W | CG_TEST, mc, mc);
    cg_slow_if(c, slow, CC_E);
    cg_cmp_mem_imm(c, mc, CG_FIELD(JanetMachineCode, active), 0);
    cg_slow_if(c, slow, CC_E);
}

/* What is known about a callee when compiling a call */
typedef enum {
    CALLEE_ANY,
    CALLEE_FUNCTION, /* A function in the constants of the caller, or the caller itself */
    CALLEE_METHOD    /* A keyword in the constants of the caller */
} CalleeKind;

/* Put the last arguments of a call into a tuple, for a function with variable arguments.
 * Works on the registers of cg_enter_function, once this is all that can still fail. */
static void cg_collect_rest(Codegen *c, SlowJumps *slow, int tail) {
    static const uint8_t save[] = { 0x50, 0x56, 0x41, 0x50, 0x41, 0x52 };    /* push rax, rsi, r8, r10 */
    static const uint8_t restore[] = { 0x41, 0x5A, 0x41, 0x58, 0x5E, 0x58 }; /* pop r10, r8, rsi, rax */
    const Reg func = RAX, arity = RCX, def = RDX, argc = RDI, args = R9, data = R11;
    const Reg count = RCX, values = R8, rest = RDX, nil = R9;

    cg_op_rm(c, CG_MOVSXD_LOAD, arity, def, CG_FIELD(JanetFuncDef, arity));
    if (tail) {
        /* The tuple can end up after everything that is on the stack */
        cg_op_rx(c, CG_W | CG_LEA, RDX, args, arity, 0);
        cg_op_rm(c, CG_CMP_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, capacity));
        cg_slow_if(c, slow, CC_GE);
    }
    cg_emit_bytes(c, save, sizeof(save));
    cg_op_rx(c, CG_W | CG_LEA, values, args, arity, 0);
    cg_shift_imm(c, CG_W, CG_SHIFT_SHL, values, 3);
    cg_op_rm(c, CG_W | CG_ADD_LOAD, values, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rr(c, 0x29, count, argc); /* sub argc, count */
    cg_op_rr(c, CG_MOV_STORE, argc, count);
    size_t has_rest = cg_jump_start(c, CC_GE);
    cg_op_rr(c, CG_XOR, count, count);
    cg_jump_here(c, has_rest);
    cg_call_stub(c, CG_VM_FIELD(codegen_tuple));
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, rest);
    cg_emit_bytes(c, restore, sizeof(restore));
    cg_slow_if(c, slow, CC_B);

    /* The tuple becomes the last argument, after nil for any that are missing */
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_TUPLE));
    cg_op_rr(c, CG_W | CG_OR, RCX, rest);
    cg_op_rm(c, CG_MOVSXD_LOAD, args, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOVSXD_LOAD, argc, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rr(c, 0x29, args, argc); /* sub argc, args */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, data, data, args, 3);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, arity, func, CG_FIELD(JanetFunction, def));
    cg_op_rm(c, CG_MOVSXD_LOAD, arity, arity, CG_FIELD(JanetFuncDef, arity));
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rx(c, CG_W | CG_MOV_STORE, nil, data, argc, 3);
    cg_op_rm(c, CG_LEA, argc, argc, 1);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_CMP, arity, argc);
    cg_jump_patch(c, cg_jump_start(c, CC_L), loop);
    cg_op_rx(c, CG_W | CG_MOV_STORE, rest, data, arity, 3);
    cg_op_rm(c, CG_LEA, argc, arity, 1);
    cg_op_rm(c, CG_MOVSXD_LOAD, args, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, def, func, CG_FIELD(JanetFunction, def));
}

/* Call cg_stub_detach if closures have captured variables of the current frame */
static void cg_detach_env(Codegen *c) {
    cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, CG_STACK, CG_FRAME(env));
    cg_emit1(c, 0);
    size_t none = cg_jump_start(c, CC_E);
    cg_call_stub(c, CG_VM_FIELD(codegen_detach));
    cg_jump_here(c, none);
}

/* Load the address of the entry for the current frame in codegen_returns, relative to what
 * CG_VM_FIELD is relative to */
static void cg_find_return_address(Codegen *c, Reg entry) {
    cg_op_rr(c, CG_MOV_STORE, CG_STACK, entry);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, entry);
    cg_emit4(c, (JANET_RETURN_ADDRESSES - 1) * (int32_t) sizeof(Janet));
    cg_op_rx(c, CG_W | CG_LEA, entry, CG_VM, entry, 1);
    cg_op_rm(c, CG_W | CG_LEA, entry, entry, CG_VM_FIELD(codegen_returns));
}

/* Set up the frame of a call, and start the function. Expects the function in rax, its
 * funcdef in rdx, its machine code in r8, the start of the arguments in r9, the stack
 * top in rcx, and pc in rsi. */
static void cg_enter_function(Codegen *c, SlowJumps *slow, int tail, int is_variadic) {
    const Reg func = RAX, top = RCX, def = RDX, argc = RDI, args = R9, next_top = R10, data = R11;
    cg_op_rr(c, CG_MOV_STORE, top, argc);
    cg_op_rr(c, 0x29, args, argc); /* sub argc, args */
    cg_op_rm(c, CG_CMP_LOAD, argc, def, CG_FIELD(JanetFuncDef, min_arity));
    cg_slow_if(c, slow, CC_L);
    cg_op_rm(c, CG_CMP_LOAD, argc, def, CG_FIELD(JanetFuncDef, max_arity));
    cg_slow_if(c, slow, CC_G);

    /* Capacity, with 64 bit arithmetic to rule out overflow */
    const Reg new_frame = tail ? RCX : args;
    if (tail) cg_op_rm(c, CG_MOVSXD_LOAD, new_frame, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOVSXD_LOAD, next_top, def, CG_FIELD(JanetFuncDef, slotcount));
    cg_op_rxd(c, CG_W | CG_LEA, next_top, next_top, new_frame, 0, JANET_FRAME_SIZE);
    cg_op_rm(c, CG_MOVSXD_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    cg_op_rr(c, CG_W | 0x39, data, next_top); /* cmp next_top, data */
    cg_slow_if(c, slow, CC_G);
    if (is_variadic) cg_collect_rest(c, slow, tail);

    /* Nothing has been changed until here. Set up the frame. */
    if (tail) cg_detach_env(c);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, data, data, args, 3); /* now the address of the arguments */
    if (tail) {
        cg_op_rm(c, CG_ALU_IMM8, 1, CG_STACK, CG_FRAME(flags)); /* or */
        cg_emit1(c, JANET_STACKFRAME_TAILCALL);
    } else {
        cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, CG_STACK, CG_FRAME(pc));
        cg_op_rr(c, CG_W | CG_MOV_STORE, data, CG_STACK);
        cg_find_return_address(c, RCX);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, RCX, CG_FIELD(JanetReturnAddress, pc));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RSI, CG_VM, CG_VM_FIELD(codegen_return_address));
        cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, RCX, CG_FIELD(JanetReturnAddress, address));
        cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
        cg_op_rm(c, CG_MOV_STORE, args, CG_FIBER, CG_FIELD(JanetFiber, frame));
        cg_op_rm(c, CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(prevframe));
        cg_mov_imm64(c, RCX, 0);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(env));
        cg_op_rm(c, CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(flags));
    }
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_W | CG_MOV_STORE, func, CG_STACK, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, def, CG_FIELD(JanetFuncDef, bytecode));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(pc));

    /* Move arguments to the reused frame, and set all other slots to nil */
    const Reg i = RCX;
    if (tail) {
        cg_mov_imm64(c, i, 0);
        size_t check = cg_jump_start(c, CC_ALWAYS);
        size_t loop = c->count;
        cg_op_rx(c, CG_W | CG_MOV_LOAD, RAX, data, i, 3);
        cg_op_rx(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, i, 3);
        cg_op_rm(c, CG_LEA, i, i, 1);
        cg_jump_here(c, check);
        cg_op_rr(c, CG_CMP, argc, i);
        cg_jump_patch(c, cg_jump_start(c, CC_L), loop);
    }
    /* Always 4 slots at a time, which most often is a single step. There is space for the head of
     * another frame after the last slot. */
    janet_assert(JANET_FRAME_SIZE >= 4, "too small");
    cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
    cg_op_rr(c, CG_MOVQ_XMM_REG, 0, RAX);
    cg_op_rr(c, CG_PUNPCKLQDQ, 0, 0);
    cg_op_rr(c, CG_MOV_STORE, argc, i);
    size_t loop = c->count;
    cg_op_rx(c, CG_MOVUPS_STORE, 0, CG_STACK, i, 3);
    cg_op_rxd(c, CG_MOVUPS_STORE, 0, CG_STACK, i, 3, 2 * sizeof(Janet));
    cg_op_rm(c, CG_LEA, i, i, 4);
    cg_op_rm(c, CG_CMP_LOAD, i, def, CG_FIELD(JanetFuncDef, slotcount));
    cg_jump_patch(c, cg_jump_start(c, CC_L), loop);

    /* Start the function, unless it is time to collect garbage */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, CG_VM, CG_VM_FIELD(gc_threshold));
    size_t start = cg_jump_start(c, CC_B);
    cg_jump_to_stub(c, CG_VM_FIELD(codegen_collect));
    cg_jump_here(c, start);
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_JMP, def, CG_FIELD(JanetFuncDef, machine_entry));
}

/* JOP_CALL and JOP_TAILCALL for a compiled function, as in janet_fiber_funcframe and
 * janet_fiber_funcframe_tail. Expects the callee as a value in rax, and pc in rsi.
 *
 * A callee with variable arguments jumps to variadic, with everything that cg_enter_function
 * expects. Other types jump to other, with the pointer and tag in rax and rcx. All of these
 * jumps happen before anything has changed, but clobber rax. */
static void cg_call_function(Codegen *c, SlowJumps *slow, SlowJumps *variadic, SlowJumps *other, int tail) {
    const Reg func = RAX, top = RCX, def = RDX, args = R9;
#ifndef JANET_NO_INTERPRETER_INTERRUPT
    cg_cmp_mem_imm(c, CG_VM, CG_VM_FIELD(auto_suspend), 0);
    cg_slow_if(c, slow, CC_NE);
#endif

    /* Get the function, and its active machine code */
    cg_split_pointer(c, func, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_FUNCTION));
    cg_slow_if(c, other, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, def, func, CG_FIELD(JanetFunction, def));
    cg_op_rm(c, CG_TEST_IMM, 0, func, CG_FIELD(JanetFunction, gc.flags));
    cg_emit4(c, JANET_FUNCFLAG_TRACE);
    cg_slow_if(c, slow, CC_NE);
    cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, def, CG_FIELD(JanetFuncDef, machine_entry));
    cg_emit1(c, 0);
    cg_slow_if(c, slow, CC_E);

    /* Stack depth and arity */
    cg_op_rm(c, CG_MOVSXD_LOAD, top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_CMP_LOAD, top, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
    cg_slow_if(c, slow, CC_G);
    cg_op_rm(c, CG_MOVSXD_LOAD, args, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_TEST_IMM, 0, def, CG_FIELD(JanetFuncDef, flags));
    cg_emit4(c, JANET_FUNCDEF_FLAG_VARARG);
    cg_slow_if(c, variadic, CC_NE);

    cg_enter_function(c, slow, tail, 0);
}

/* The most slots that a function which calls itself sets to nil without a loop */
#define CG_SELF_LOCALS 32

/* A tail call that most likely calls the running function, which is how many loops are written. The
 * arguments go straight from where they were pushed to the slots. Continues without any change if the
 * call needs more than that, or if the callee is another one. */
static void cg_call_itself(Codegen *c, int32_t pc, uint32_t slot) {
    const JanetFuncDef *def = c->source;
    SlowJumps slow = { {0}, 0 };
    if (cg_is_inlined(c, pc) || (def->flags & JANET_FUNCDEF_FLAG_VARARG) ||
            def->min_arity != def->arity || def->max_arity != def->arity ||
            c->facts[pc].pushed != def->arity || def->slotcount - def->arity > CG_SELF_LOCALS) return;
#ifndef JANET_NO_INTERPRETER_INTERRUPT
    cg_cmp_mem_imm(c, CG_VM, CG_VM_FIELD(auto_suspend), 0);
    cg_slow_if(c, &slow, CC_NE);
#endif
    cg_mov_imm64(c, RCX, (uint64_t)(uintptr_t) c->machine_code);
    cg_cmp_mem_imm(c, RCX, CG_FIELD(JanetMachineCode, active), 0);
    cg_slow_if(c, &slow, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_STACK, CG_FRAME(func));
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_FUNCTION));
    cg_op_rr(c, CG_W | CG_OR, RAX, RCX);
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RCX, CG_STACK, CG_SLOT(slot));
    cg_slow_if(c, &slow, CC_NE);
    cg_op_rm(c, CG_TEST_IMM, 0, RAX, CG_FIELD(JanetFunction, gc.flags));
    cg_emit4(c, JANET_FUNCFLAG_TRACE);
    cg_slow_if(c, &slow, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_CMP_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
    cg_slow_if(c, &slow, CC_G);

    cg_detach_env(c);
    cg_op_rm(c, CG_ALU_IMM8, CG_ALU_IMM_OR, CG_STACK, CG_FRAME(flags));
    cg_emit1(c, JANET_STACKFRAME_TAILCALL);
    for (int32_t i = 0; i < def->arity; i++) {
        cg_load_slot(c, RAX, (uint32_t)(def->slotcount + JANET_FRAME_SIZE + i));
        cg_store_slot(c, (uint32_t) i, RAX);
    }
    int32_t local = def->arity;
    if (local < def->slotcount) cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
    if (local + 1 < def->slotcount) {
        cg_op_rr(c, CG_MOVQ_XMM_REG, 0, RAX);
        cg_op_rr(c, CG_PUNPCKLQDQ, 0, 0);
    }
    for (; local + 1 < def->slotcount; local += 2) cg_op_rm(c, CG_MOVUPS_STORE, 0, CG_STACK, CG_SLOT(local));
    if (local < def->slotcount) cg_store_slot(c, (uint32_t) local, RAX);
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));

    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_jump_to(c, CC_B, TO_INSTRUCTION, 0);
    cg_load_pc(c, RAX, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(pc));
    cg_jump_to_stub(c, CG_VM_FIELD(codegen_collect));
    cg_slow_here(c, &slow);
}

/* How far away from a call to search for the callee, and the most arguments of inlined calls */
#define CG_KNOWN_CALL_DISTANCE 256
#define CG_KNOWN_CALL_ARITY 16

/* Find out what a call most likely calls, by looking for the closest previous
 * instruction that sets the callee. Leaves constant as it is for the caller itself. */
static CalleeKind cg_find_callee(const JanetFuncDef *def, int32_t pc, uint32_t slot, Janet *constant) {
    int32_t end = pc > CG_KNOWN_CALL_DISTANCE ? pc - CG_KNOWN_CALL_DISTANCE : 0;
    for (int32_t i = pc - 1; i >= end; i--) {
        uint32_t instr = def->bytecode[i];
        if (cg_effects(def, instr).written != (int32_t) slot) continue;
        if (CG_OPCODE(instr) == JOP_LOAD_SELF) return CALLEE_FUNCTION;
        if (CG_OPCODE(instr) != JOP_LOAD_CONSTANT || (int32_t) CG_IE(instr) >= def->constants_length) return CALLEE_ANY;
        *constant = def->constants[CG_IE(instr)];
        if (janet_checktype(*constant, JANET_KEYWORD)) return CALLEE_METHOD;
        return janet_checktype(*constant, JANET_FUNCTION) ? CALLEE_FUNCTION : CALLEE_ANY;
    }
    return CALLEE_ANY;
}

/* What to do with a key of a table or struct */
typedef enum {
    FIND_GET,   /* Get the value as janet_get, which is nil if there is none */
    FIND_IN,    /* Get the value as janet_in */
    FIND_INDEX, /* Get the value as janet_getindex */
    FIND_NEXT,  /* Get the key that follows in iteration order, or nil */
    FIND_PUT    /* Set the value to r11. Only for tables. */
} FindKind;

/* These include prototypes */
static int cg_finds_value(FindKind kind) {
    return kind == FIND_GET || kind == FIND_IN || kind == FIND_INDEX;
}

/* Load the entries of the table or struct with its pointer and tag in rax and
 * rcx: capacity to r8, and start to r9. */
static void cg_load_entries(Codegen *c, FindKind kind) {
    size_t is_struct = 0;
    if (kind != FIND_PUT) {
        cg_cmp_imm(c, RCX, CG_TAG(JANET_TABLE));
        is_struct = cg_jump_start(c, CC_NE);
    }
    cg_op_rm(c, CG_MOV_LOAD, R8, RAX, CG_FIELD(JanetTable, capacity));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, R9, RAX, CG_FIELD(JanetTable, data));
    if (cg_finds_value(kind)) cg_op_rm(c, CG_W | CG_MOV_LOAD, R10, RAX, CG_FIELD(JanetTable, proto));
    if (kind != FIND_PUT) {
        size_t done = cg_jump_start(c, CC_ALWAYS);
        cg_jump_here(c, is_struct);
        cg_op_rm(c, CG_MOV_LOAD, R8, RAX, CG_STRUCT_FIELD(capacity));
        cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, R9);
        if (cg_finds_value(kind)) cg_op_rm(c, CG_W | CG_MOV_LOAD, R10, RAX, CG_STRUCT_FIELD(proto));
        cg_jump_here(c, done);
    }
}

/* Load the address after the last entry to r8, given the result of cg_load_entries */
static void cg_load_end(Codegen *c) {
    cg_op_rx(c, CG_W | CG_LEA, R8, R8, R8, 0); /* an entry has two words */
    cg_op_rx(c, CG_W | CG_LEA, R8, R9, R8, 3);
}

/* Call what is in rax, with pc in rsi. Calls come back to the instructions after them, with the value
 * in rax. See cg_stub_return. */
static void cg_start_call(Codegen *c, int32_t pc, int tail) {
    if (tail) {
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_tailcall));
        return;
    }
    cg_call_stub(c, CG_VM_FIELD(codegen_call));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_SLOT(CG_IA(c->def->bytecode[pc])));
    cg_jump_to(c, CC_ALWAYS, cg_in_loop(c, pc + 1) ? TO_LOOP_GUARD : TO_INSTRUCTION, pc + 1);
}

/* Call the method with a constant name of the first argument, with the callee in
 * rax. Continues without any change for other callees, and if the first argument
 * has no such function. The search is the same as in cg_find_key.
 *
 * Objects and their prototypes can change at any time, so this only remembers
 * where to search. A result would need the same loads to check. */
static void cg_call_method(Codegen *c, int32_t pc, int tail, Janet name) {
    SlowJumps slow = { {0}, 0 };
    SlowJumps missing = { {0}, 0 };
    const Reg nil = RAX, tag = RCX, entry = RDX, key = RSI, capacity = R8, start = R9, proto = R10, depth = R11;
    const Reg end = capacity;

    cg_mov_imm64(c, key, name.u64);
    cg_op_rr(c, CG_W | CG_CMP, key, RAX);
    cg_slow_if(c, &slow, CC_NE);
    cg_op_rm(c, CG_MOVSXD_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_CMP_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_slow_if(c, &slow, CC_GE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_MOV_LOAD, RAX, RCX, RDX, 3);
    cg_split_pointer(c, RAX, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_TABLE));
    size_t is_table = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_STRUCT));
    cg_slow_if(c, &slow, CC_NE);
    cg_jump_here(c, is_table);
    cg_mov_imm64(c, depth, JANET_MAX_PROTO_DEPTH);

    size_t next_proto = c->count;
    cg_load_entries(c, FIND_GET);
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    cg_op_rr(c, CG_TEST, capacity, capacity);
    cg_slow_if(c, &missing, CC_E);
    cg_op_rm(c, CG_LEA, entry, capacity, -1);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, entry);
    cg_emit4(c, (uint32_t) janet_string_hash(janet_unwrap_keyword(name)));
    cg_op_rx(c, CG_W | CG_LEA, entry, entry, entry, 0);
    cg_op_rx(c, CG_W | CG_LEA, entry, start, entry, 3);
    cg_load_end(c);

    size_t probe = c->count;
    cg_op_rm(c, CG_W | CG_CMP, key, entry, CG_FIELD(JanetKV, key));
    size_t found = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_W | CG_CMP, nil, entry, CG_FIELD(JanetKV, key));
    size_t used = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_W | CG_CMP, nil, entry, CG_FIELD(JanetKV, value));
    cg_slow_if(c, &missing, CC_E);
    cg_jump_here(c, used);
    cg_op_rm(c, CG_W | CG_LEA, entry, entry, sizeof(JanetKV));
    cg_op_rr(c, CG_W | CG_CMP, end, entry);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), probe);
    cg_op_rr(c, CG_W | CG_TEST, start, start);
    cg_slow_if(c, &slow, CC_E);
    cg_op_rr(c, CG_W | CG_MOV_STORE, start, entry);
    cg_mov_imm64(c, start, 0);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), probe);

    cg_slow_here(c, &missing);
    cg_op_rr(c, CG_W | CG_TEST, proto, proto);
    cg_slow_if(c, &slow, CC_E);
    cg_op_rm(c, CG_LEA, depth, depth, -1);
    cg_op_rr(c, CG_TEST, depth, depth);
    cg_slow_if(c, &slow, CC_E);
    cg_op_rr(c, CG_W | CG_MOV_STORE, proto, RAX);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), next_proto);

    cg_jump_here(c, found);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, entry, CG_FIELD(JanetKV, value));
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, tag);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, tag, 47);
    cg_cmp_imm(c, tag, CG_TAG(JANET_FUNCTION));
    cg_slow_if(c, &slow, CC_NE);
    cg_load_pc(c, RSI, pc);
    cg_start_call(c, pc, tail);
    cg_slow_here(c, &slow);
}

static JanetCallProfile *cg_find_profile(JanetCallProfile *calls, int32_t count, int32_t pc) {
    for (int32_t i = 0; i < count; i++)
        if (calls[i].pc == pc) return calls + i;
    return NULL;
}

/* The functions that copy a part of an array or tuple. The last one makes an array. */
#define CG_SLICE_FUNCTIONS 3
static JanetCFunction cg_slice_function(int index) {
    switch (index) {
        default:
            return janet_slice_function;
        case 1:
            return janet_tuple_slice_function;
        case CG_SLICE_FUNCTIONS - 1:
            return janet_array_slice_function;
    }
}

/* If an instruction calls a constant with one of the types, that the instruction before has loaded */
static int cg_calls_constant(const JanetFuncDef *def, int32_t pc, int types) {
    if (pc < 1 || pc >= def->bytecode_length) return 0;
    uint32_t call = def->bytecode[pc];
    uint32_t load = def->bytecode[pc - 1];
    if (CG_OPCODE(call) != JOP_CALL && CG_OPCODE(call) != JOP_TAILCALL) return 0;
    return CG_OPCODE(load) == JOP_LOAD_CONSTANT &&
           CG_IA(load) == (CG_OPCODE(call) == JOP_CALL ? CG_IE(call) : CG_ID(call)) &&
           (int32_t) CG_IE(load) < def->constants_length &&
           janet_checktypes(def->constants[CG_IE(load)], types);
}

static int cg_calls_native(const JanetFuncDef *def, int32_t pc) {
    return cg_calls_constant(def, pc, JANET_TFLAG_CFUNCTION);
}

/* Get the field of the VM with a stub that can run what an instruction calls in most cases, or CG_NO_STUB.
 * Such a stub gets the callee in rax. It either removes the pushed arguments and returns the value of the call
 * in rax, or only sets the carry flag, and C code has to run the call. That includes all errors. */
#define CG_NO_STUB INT32_MAX
static int32_t cg_native_stub(const JanetFuncDef *def, int32_t pc) {
    if (!cg_calls_native(def, pc)) return CG_NO_STUB;
    JanetCFunction fun = janet_unwrap_cfunction(def->constants[CG_IE(def->bytecode[pc - 1])]);
    for (int i = 0; i < CG_SLICE_FUNCTIONS; i++)
        if (fun == cg_slice_function(i)) return CG_VM_FIELD(codegen_slice);
    if (fun == janet_string_function) return CG_VM_FIELD(codegen_string);
    if (fun == janet_array_push_function) return CG_VM_FIELD(codegen_array_push);
    if (fun == janet_fiber_new_function) return CG_VM_FIELD(codegen_new_fiber);
    for (int i = 0; i < JANET_PUSH_COUNT; i++)
        if (fun == janet_push_functions[i]) return CG_VM_FIELD(codegen_push[0]) + i * (int32_t) sizeof(void *);
    return CG_NO_STUB;
}

static void cg_call(Codegen *c, int32_t pc, int tail) {
    uint32_t instr = c->def->bytecode[pc];
    uint32_t slot = tail ? CG_ID(instr) : CG_IE(instr);
    Janet constant = janet_wrap_nil();
    CalleeKind kind = cg_find_callee(c->def, pc, slot, &constant);
    JanetCallProfile *profile = cg_find_profile(c->calls, c->call_count, c->origins ? c->origins[pc] : pc);
    if (profile && profile->target_count < CG_CALL_TARGETS) {
        cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) &profile->remaining);
        cg_op_rm(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, RAX, 0);
        cg_emit1(c, 1);
        size_t go_on = cg_jump_start(c, CC_NE);
        cg_load_pc(c, RSI, pc);
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_sample));
        cg_jump_here(c, go_on);
    }
    if (tail && kind == CALLEE_FUNCTION && janet_checktype(constant, JANET_NIL)) cg_call_itself(c, pc, slot);
    cg_load_slot(c, RAX, slot);
    if (kind == CALLEE_METHOD) {
        cg_call_method(c, pc, tail, constant);
        cg_load_slot(c, RAX, slot);
    }
    int32_t stub = cg_native_stub(c->def, pc);
    if (stub != CG_NO_STUB) {
        size_t is_entrance = 0;
        if (tail) {
            /* This is left to C code by JOP_RETURN */
            cg_op_rm(c, 0xF6, 0, CG_STACK, CG_FRAME(flags)); /* test byte, imm */
            cg_emit1(c, JANET_STACKFRAME_ENTRANCE);
            is_entrance = cg_jump_start(c, CC_NE);
        }
        cg_call_stub(c, stub);
        size_t use_c = cg_jump_start(c, CC_B);
        if (tail) {
            cg_jump_to_stub(c, CG_VM_FIELD(codegen_return));
            cg_jump_here(c, is_entrance);
        } else {
            cg_store_slot(c, CG_IA(instr), RAX);
            cg_jump_to(c, CC_ALWAYS, TO_INSTRUCTION, pc + 1);
        }
        cg_jump_here(c, use_c);
    }
    cg_load_pc(c, RSI, pc);
    cg_start_call(c, pc, tail);
}

/* Call cg_stub_find or cg_stub_length with the pointer and tag in rax and rcx */
static void cg_find(Codegen *c, int32_t pc, int32_t stub) {
    cg_call_stub(c, stub);
    cg_jump_slow(c, CC_B, pc);
}

static void cg_get(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    Detour *detour = cg_load_sequence(c, pc);
    if (CG_OPCODE(instr) == JOP_GET) {
        if (!cg_load_integer_index(c, pc, RCX, CG_IC(instr)))
            cg_convert_int(c, &detour->none, RCX, cg_operand(c, pc, CG_IC(instr), 0));
        cg_op_rr(c, CG_CMP, RDX, RCX);
        cg_slow_if(c, &detour->none, CC_AE); /* unsigned, so includes negative indices */
    } else {
        cg_load_index(c, pc, CG_IC(instr));
    }
    cg_op_rx(c, CG_W | CG_MOV_LOAD, RAX, RAX, RCX, 3);
    detour->done = c->count;
    cg_store_slot(c, CG_IA(instr), RAX);
}

static void cg_get_index(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    int32_t index = (int32_t) CG_IC(instr);
    Detour *detour = cg_load_sequence(c, pc);
    cg_cmp_imm(c, RDX, index);
    cg_slow_if(c, &detour->none, CC_LE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_SLOT(index));
    detour->done = c->count;
    cg_store_slot(c, CG_IA(instr), RAX);
}

/* The largest block from a list of free blocks */
#define CG_BLOCK_MAX ((JANET_GC_POOL_CLASSES - 1) * JANET_GC_POOL_UNIT)

/* The size class of a block */
#define CG_SIZE_CLASS(size) (((int32_t)(size) + JANET_GC_POOL_UNIT - 1) / JANET_GC_POOL_UNIT)
#define CG_FREE_LIST(size_class) \
    (CG_VM_FIELD(gc_free) + (size_class) * (int32_t) sizeof(JanetGCObject *))

/* Run the instruction in C if it would be time to collect garbage after allocating size bytes.
 * Otherwise reg is the new value of next_collection. */
static void cg_check_threshold(Codegen *c, int32_t pc, Reg reg, int32_t size) {
    cg_op_rm(c, CG_W | CG_MOV_LOAD, reg, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_LEA, reg, reg, size);
    cg_op_rm(c, CG_W | CG_CMP_LOAD, reg, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_jump_slow(c, CC_AE, pc);
}

/* Remove the first block from its list of free blocks, and add it to those the garbage
 * collector knows. Clobbers rdx. */
static void cg_track_block(Codegen *c, Reg block, enum JanetMemoryType type, int32_t size_class, int32_t flags) {
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, block, CG_FIELD(JanetGCObject, data.next));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, CG_VM, CG_FREE_LIST(size_class));
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, block, CG_FIELD(JanetGCObject, flags));
    cg_emit4(c, (int32_t) type | size_class << JANET_MEM_CLASS_SHIFT | flags);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_VM, CG_VM_FIELD(blocks));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, block, CG_FIELD(JanetGCObject, data.next));
    cg_op_rm(c, CG_W | CG_MOV_STORE, block, CG_VM, CG_VM_FIELD(blocks));
    cg_op_rm(c, CG_W | CG_GROUP5, CG_GROUP5_INC, CG_VM, CG_VM_FIELD(block_count));
}

/* Allocate a block with a constant size of at most CG_BLOCK_MAX, as janet_gcalloc. Runs the
 * instruction in C if there is no free block, or when it would be time to collect garbage
 * afterwards. Clobbers rdx. */
static void cg_allocate(Codegen *c, int32_t pc, Reg block, enum JanetMemoryType type, int32_t size) {
    int32_t size_class = CG_SIZE_CLASS(size);
    cg_check_threshold(c, pc, RDX, size);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, block, CG_VM, CG_FREE_LIST(size_class));
    cg_op_rr(c, CG_W | CG_TEST, block, block);
    cg_jump_slow(c, CC_E, pc);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, CG_VM, CG_VM_FIELD(next_collection));
    cg_track_block(c, block, type, size_class, 0);
}

/* Tag the pointer in rax, and store it in a slot */
static void cg_store_pointer(Codegen *c, uint32_t slot, JanetType type) {
    cg_mov_imm64(c, RCX, janet_nanbox_tag(type));
    cg_op_rr(c, CG_W | CG_OR, RCX, RAX);
    cg_store_slot(c, slot, RAX);
}

/* As vm_op_closure */
static void cg_closure(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    int32_t index = (int32_t) CG_IE(instr);
    JanetFuncDef *def = index < c->source->defs_length ? c->source->defs[index] : NULL;
    int32_t count = def ? def->environments_length : 0;
    if (!def || count > (CG_BLOCK_MAX - (int32_t) sizeof(JanetFunction)) / (int32_t) sizeof(JanetFuncEnv *)) {
        cg_jump_slow(c, CC_ALWAYS, pc);
        return;
    }

    /* If creating the function fails, C code finds the environment in the frame */
    int32_t parent_count = c->source->environments_length;
    int needs_frame = 0;
    for (int32_t i = 0; i < count; i++)
        needs_frame |= def->environments[i] < 0 || def->environments[i] >= parent_count;
    if (needs_frame) {
        cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, CG_STACK, CG_FRAME(env));
        cg_emit1(c, 0);
        size_t has_env = cg_jump_start(c, CC_NE);
        cg_allocate(c, pc, RSI, JANET_MEMORY_FUNCENV, sizeof(JanetFuncEnv));
        cg_op_rm(c, CG_MOV_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, frame));
        cg_op_rm(c, CG_MOV_STORE, RDX, RSI, CG_FIELD(JanetFuncEnv, offset));
        cg_op_rm(c, CG_W | CG_MOV_STORE, CG_FIBER, RSI, CG_FIELD(JanetFuncEnv, as.fiber));
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, RSI, CG_FIELD(JanetFuncEnv, length));
        cg_emit4(c, c->source->slotcount);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, CG_STACK, CG_FRAME(env));
        cg_jump_here(c, has_env);
    }

    cg_allocate(c, pc, RAX, JANET_MEMORY_FUNCTION,
                (int32_t) sizeof(JanetFunction) + count * (int32_t) sizeof(JanetFuncEnv *));
    cg_mov_imm64(c, RDX, (uint64_t)(uintptr_t) def);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, RAX, CG_FIELD(JanetFunction, def));
    if (count) cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(func));
    for (int32_t i = 0; i < count; i++) {
        int32_t inherit = def->environments[i];
        if (inherit < 0 || inherit >= parent_count)
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_STACK, CG_FRAME(env));
        else
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RCX, CG_FIELD(JanetFunction, envs) + inherit * (int32_t) sizeof(JanetFuncEnv *));
        cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, RAX, CG_FIELD(JanetFunction, envs) + i * (int32_t) sizeof(JanetFuncEnv *));
    }
    cg_store_pointer(c, CG_IA(instr), JANET_FUNCTION);
}

/* The longest tuple and array whose values are in a block from a list of free blocks */
#define CG_TUPLE_MAX ((CG_BLOCK_MAX - (int32_t) sizeof(JanetTupleHead)) / (int32_t) sizeof(Janet))
#define CG_ARRAY_MAX ((CG_BLOCK_MAX - (int32_t) sizeof(JanetGCValues)) / (int32_t) sizeof(Janet))

/* The most values with which machine code can run an instruction that makes a value, or -1 */
static int32_t cg_make_max(uint32_t opcode) {
    switch (opcode) {
        default:
            return -1;
        case JOP_MAKE_ARRAY:
            return CG_ARRAY_MAX;
        case JOP_MAKE_TUPLE:
        case JOP_MAKE_BRACKET_TUPLE:
            return CG_TUPLE_MAX;
    }
}

/* Store a new array or tuple in a slot, of the ecx values that start at r8 */
static void cg_make(Codegen *c, int32_t pc, uint32_t opcode, uint32_t slot) {
    int is_array = opcode == JOP_MAKE_ARRAY;
    cg_call_stub(c, is_array ? CG_VM_FIELD(codegen_array) : CG_VM_FIELD(codegen_tuple));
    cg_jump_slow(c, CC_B, pc);
    if (opcode == JOP_MAKE_BRACKET_TUPLE) {
        cg_op_rm(c, CG_ALU_IMM, CG_ALU_IMM_OR, RAX, CG_TUPLE_FIELD(gc.flags));
        cg_emit4(c, JANET_TUPLE_FLAG_BRACKETCTOR);
    }
    cg_store_pointer(c, slot, is_array ? JANET_ARRAY : JANET_TUPLE);
}

/* The most pairs and slots of tables and structs that are created in machine code */
#define CG_PAIRS_MAX 4
#define CG_PAIR_SLOTS_MAX (2 * CG_PAIRS_MAX)

/* A new table or struct whose keys are known in advance */
typedef struct {
    int32_t count;
    int32_t capacity;
    Janet keys[CG_PAIRS_MAX];
    int32_t pairs[CG_PAIR_SLOTS_MAX]; /* Index of the pair in each slot, or -1 */
} PairLayout;

/* Find the constant that is probably in a slot before the instruction at pc. This ignores
 * control flow, so machine code has to check the slot. */
static int cg_guess_constant(const Codegen *c, int32_t pc, int32_t slot, Janet *value) {
    const JanetFuncDef *def = c->def;
    while (--pc >= 0) {
        uint32_t instr = def->bytecode[pc];
        Effects effects = cg_effects(def, instr);
        if (effects.written != slot) continue;
        switch (CG_OPCODE(instr)) {
            default:
                return 0;
            case JOP_MOVE_NEAR:
            case JOP_MOVE_FAR:
                slot = effects.moved;
                break;
            case JOP_LOAD_INTEGER:
                *value = janet_wrap_integer(CG_IES(instr));
                return 1;
            case JOP_LOAD_TRUE:
                *value = janet_wrap_true();
                return 1;
            case JOP_LOAD_FALSE:
                *value = janet_wrap_false();
                return 1;
            case JOP_LOAD_CONSTANT:
                if ((int32_t) CG_IE(instr) >= def->constants_length) return 0;
                *value = def->constants[CG_IE(instr)];
                return 1;
        }
    }
    return 0;
}

/* Guess the keys that are pushed for the instruction at pc, in the same way */
static int cg_guess_pushed_keys(const Codegen *c, int32_t pc, PairLayout *layout) {
    int32_t slots[2 * CG_PAIRS_MAX], pushes[2 * CG_PAIRS_MAX];
    int32_t count = 0;
    while (--pc >= 0) {
        uint32_t instr = c->def->bytecode[pc];
        int32_t pushed[3];
        int n = 0;
        switch (CG_OPCODE(instr)) {
            default:
                continue;
            case JOP_PUSH:
                pushed[n++] = (int32_t) CG_ID(instr);
                break;
            case JOP_PUSH_2:
                pushed[n++] = (int32_t) CG_IA(instr);
                pushed[n++] = (int32_t) CG_IE(instr);
                break;
            case JOP_PUSH_3:
                pushed[n++] = (int32_t) CG_IA(instr);
                pushed[n++] = (int32_t) CG_IB(instr);
                pushed[n++] = (int32_t) CG_IC(instr);
                break;
            case JOP_PUSH_ARRAY:
                return 0;
            case JOP_CALL:
            case JOP_TAILCALL:
            case JOP_MAKE_ARRAY:
            case JOP_MAKE_BUFFER:
            case JOP_MAKE_STRING:
            case JOP_MAKE_STRUCT:
            case JOP_MAKE_TABLE:
            case JOP_MAKE_TUPLE:
            case JOP_MAKE_BRACKET_TUPLE:
                pc = 0;
                break;
        }
        while (n > 0) {
            if (count == 2 * CG_PAIRS_MAX) return 0;
            slots[count] = pushed[--n];
            pushes[count++] = pc;
        }
    }
    if (count & 1) return 0;
    layout->count = count / 2;
    for (int32_t i = 0; i < layout->count; i++) {
        int32_t push = count - 1 - 2 * i;
        if (!cg_guess_constant(c, pushes[push], slots[push], layout->keys + i)) return 0;
    }
    return 1;
}

/* Find out where the pairs go by creating the same table or struct with C code, with the
 * indices of the pairs as values. Fails if keys are ignored or equal. */
static int cg_find_layout(PairLayout *layout, uint32_t opcode) {
    int32_t count = layout->count;
    const JanetKV *slots;
    layout->capacity = janet_dict_capacity(count);
    if (layout->capacity > CG_PAIR_SLOTS_MAX) return 0;
    for (int32_t i = 0; i < count; i++)
        if (janet_checktype(layout->keys[i], JANET_ABSTRACT)) return 0;
    if (opcode == JOP_MAKE_STRUCT) {
        JanetKV *st = janet_struct_begin(count);
        for (int32_t i = 0; i < count; i++)
            janet_struct_put(st, layout->keys[i], janet_wrap_integer(i));
        slots = st;
    } else {
        JanetTable *table = janet_table(count);
        for (int32_t i = 0; i < count; i++)
            janet_table_put(table, layout->keys[i], janet_wrap_integer(i));
        janet_assert(table->capacity == layout->capacity, "unexpected capacity of a table");
        slots = table->data;
    }
    int32_t found = 0;
    for (int32_t i = 0; i < layout->capacity; i++) {
        int is_empty = janet_checktype(slots[i].key, JANET_NIL);
        layout->pairs[i] = is_empty ? -1 : janet_unwrap_integer(slots[i].value);
        found += !is_empty;
    }
    return found == count;
}

/* Take the first block from the free list of the size class in rax, as janet_gcalloc. The
 * contents after the head are at data. The size still has to be counted. Uses rcx and rdx. */
static void cg_track_contents(Codegen *c, Reg vm, Reg data, int32_t head, enum JanetMemoryType type) {
    cg_op_rm(c, CG_W | CG_LEA, RDX, vm, CG_VM_FIELD(gc_free));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, data, CG_FIELD(JanetGCObject, data.next) - head);
    cg_op_rx(c, CG_W | CG_MOV_STORE, RCX, RDX, RAX, 3);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, RAX, JANET_MEM_CLASS_SHIFT);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_OR, RAX);
    cg_emit4(c, (int32_t) type);
    cg_op_rm(c, CG_MOV_STORE, RAX, data, CG_FIELD(JanetGCObject, flags) - head);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, vm, CG_VM_FIELD(blocks));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, data, CG_FIELD(JanetGCObject, data.next) - head);
    cg_op_rm(c, CG_W | CG_LEA, RCX, data, -head);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, vm, CG_VM_FIELD(blocks));
    cg_op_rm(c, CG_W | CG_GROUP5, CG_GROUP5_INC, vm, CG_VM_FIELD(block_count));
}

/* Hash the bits of rsi to edi, as janet_hash_u64 */
static void cg_hash_bits(Codegen *c) {
    static const uint64_t factors[] = { 0xff51afd7ed558ccdULL, 0xc4ceb9fe1a85ec53ULL };
    cg_op_rr(c, CG_W | CG_MOV_STORE, RSI, RDI);
    for (int i = 0;; i++) {
        cg_op_rr(c, CG_W | CG_MOV_STORE, RDI, RDX);
        cg_shift_imm(c, CG_W, CG_SHIFT_SHR, RDX, 33);
        cg_op_rr(c, CG_W | CG_XOR, RDX, RDI);
        if (i == 2) break;
        cg_mov_imm64(c, RDX, factors[i]);
        cg_op_rr(c, CG_W | CG_IMUL, RDI, RDX);
    }
    cg_shift_imm(c, CG_W, CG_SHIFT_SHR, RDI, 32);
}

/* Compute janet_array_calchash of the slots of a struct to edi. The pairs start at values,
 * offset by disp. Clobbers rax, rdx, rsi, r9 and r10. */
static void cg_hash_pairs(Codegen *c, int32_t pc, const PairLayout *layout, Reg values, int32_t disp) {
    const uint64_t factors[] = { 0xc2b2ae3d27d4eb4fULL, 0x9e3779b185ebca87ULL };
    const Reg hash = R10, factor = R9;
    cg_mov_imm64(c, factor, factors[1]);
    cg_mov_imm64(c, hash, factors[0] * (uint64_t)(2 * layout->capacity + 1));
    for (int32_t i = 0; i < 2 * layout->capacity; i++) {
        int32_t pair = layout->pairs[i / 2];
        if (pair >= 0 && (i & 1)) {
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RSI, values, disp + CG_SLOT(2 * pair + 1));
            cg_call_stub(c, CG_VM_FIELD(codegen_hash));
            cg_jump_slow(c, CC_B, pc);
            cg_mov_imm64(c, RAX, factors[0]);
            cg_op_rr(c, CG_W | CG_IMUL, RAX, RDI);
            cg_op_rr(c, CG_W | CG_ADD, RAX, hash);
        } else if (pair >= 0) {
            cg_mov_imm64(c, RAX, factors[0] * (uint32_t) janet_hash(layout->keys[pair]));
            cg_op_rr(c, CG_W | CG_ADD, RAX, hash);
        }
        /* The hash of nil is 0 */
        cg_shift_imm(c, CG_W, CG_SHIFT_ROL, hash, 31);
        cg_op_rr(c, CG_W | CG_IMUL, hash, factor);
    }
    cg_op_rr(c, CG_W | CG_MOV_STORE, hash, RSI);
    cg_hash_bits(c);
}

/* Allocate a table in rax with the block of its slots in rsi. Clobbers rdx and rdi. */
static void cg_allocate_table(Codegen *c, int32_t pc, int32_t capacity) {
    const int32_t size = (int32_t) sizeof(JanetTable), data_size = capacity * (int32_t) sizeof(JanetKV);
    const int32_t size_class = CG_SIZE_CLASS(size);
    const int32_t data_class = CG_SIZE_CLASS((int32_t) sizeof(JanetGCValues) + data_size);
    const Reg table = RAX, data = RSI, collection = RDI;
    cg_check_threshold(c, pc, collection, size + data_size);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_VM, CG_FREE_LIST(data_class));
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    cg_jump_slow(c, CC_E, pc);
    /* Both blocks can be from the same list. Nothing changes until there are two. */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, data, CG_FIELD(JanetGCObject, data.next));
    if (data_class == size_class)
        cg_op_rr(c, CG_W | CG_MOV_STORE, RDX, table);
    else
        cg_op_rm(c, CG_W | CG_MOV_LOAD, table, CG_VM, CG_FREE_LIST(size_class));
    cg_op_rr(c, CG_W | CG_TEST, table, table);
    cg_jump_slow(c, CC_E, pc);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, CG_VM, CG_FREE_LIST(data_class));
    cg_op_rm(c, CG_W | CG_MOV_STORE, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_track_block(c, table, JANET_MEMORY_TABLE, size_class, JANET_MEM_POOLED_VALUES);
    cg_op_rm(c, CG_W | CG_ALU_IMM, 0, CG_VM, CG_VM_FIELD(gc_pool_values)); /* add */
    cg_emit4(c, data_class * JANET_GC_POOL_UNIT);
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, data, CG_FIELD(JanetGCValues, flags));
    cg_emit4(c, JANET_GC_VALUES_MARK | data_class << JANET_MEM_CLASS_SHIFT);
}

/* Store a new table or struct in a slot, as janet_vm_make. The pairs start at values, offset
 * by disp. Other keys than expected and nil as a value need C code, which can end up with a
 * different layout. */
static void cg_make_pairs(Codegen *c, int32_t pc, uint32_t opcode, const PairLayout *layout, uint32_t slot,
                          Reg values, int32_t disp) {
    const int is_struct = opcode == JOP_MAKE_STRUCT;
    const Reg nil = R11, object = RAX, slots = RSI;
    for (int32_t i = 0; i < layout->count; i++) {
        cg_mov_imm64(c, RAX, layout->keys[i].u64);
        cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, values, disp + CG_SLOT(2 * i));
        cg_jump_slow(c, CC_NE, pc);
    }
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    for (int32_t i = 0; i < layout->count; i++) {
        cg_op_rm(c, CG_W | CG_CMP_LOAD, nil, values, disp + CG_SLOT(2 * i + 1));
        cg_jump_slow(c, CC_E, pc);
    }

    cg_op_rr(c, CG_XOR, RCX, RCX);
    if (is_struct) {
        const int32_t head = (int32_t) sizeof(JanetStructHead);
        cg_hash_pairs(c, pc, layout, values, disp);
        cg_allocate(c, pc, object, JANET_MEMORY_STRUCT, head + layout->capacity * (int32_t) sizeof(JanetKV));
        cg_op_rm(c, CG_W | CG_LEA, object, object, head);
        cg_op_rm(c, CG_MOV_STORE, RDI, object, CG_STRUCT_FIELD(hash));
        cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, object, CG_STRUCT_FIELD(proto));
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, object, CG_STRUCT_FIELD(length));
        cg_emit4(c, layout->count);
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, object, CG_STRUCT_FIELD(capacity));
        cg_emit4(c, layout->capacity);
        cg_op_rr(c, CG_W | CG_MOV_STORE, object, slots);
    } else {
        cg_allocate_table(c, pc, layout->capacity);
        cg_op_rm(c, CG_W | CG_LEA, slots, slots, (int32_t) sizeof(JanetGCValues));
        cg_op_rm(c, CG_W | CG_MOV_STORE, slots, object, CG_FIELD(JanetTable, data));
        cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, object, CG_FIELD(JanetTable, proto));
        cg_op_rm(c, CG_MOV_STORE, RCX, object, CG_FIELD(JanetTable, deleted));
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, object, CG_FIELD(JanetTable, count));
        cg_emit4(c, layout->count);
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, object, CG_FIELD(JanetTable, capacity));
        cg_emit4(c, layout->capacity);
    }
    for (int32_t i = 0; i < layout->capacity; i++) {
        int32_t pair = layout->pairs[i];
        Reg key = nil, value = nil;
        if (pair >= 0) {
            key = RDX;
            value = RCX;
            cg_mov_imm64(c, key, layout->keys[pair].u64);
            cg_op_rm(c, CG_W | CG_MOV_LOAD, value, values, disp + CG_SLOT(2 * pair + 1));
        }
        cg_op_rm(c, CG_W | CG_MOV_STORE, key, slots, CG_SLOT(2 * i));
        cg_op_rm(c, CG_W | CG_MOV_STORE, value, slots, CG_SLOT(2 * i + 1));
    }
    cg_store_pointer(c, slot, is_struct ? JANET_STRUCT : JANET_TABLE);
}

static void cg_length(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    Detour *detour = cg_load_sequence(c, pc);
    detour->done = detour->items;
    cg_store_int(c, CG_IA(instr), RDX);
}

/* The key after another key, or nil */
static void cg_next(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    Detour *detour = cg_load_sequence(c, pc);
    cg_load_slot(c, RSI, CG_IC(instr));
    cg_mov_imm64(c, RDI, janet_wrap_nil().u64);
    cg_mov_imm64(c, RCX, 0);
    cg_op_rr(c, CG_W | 0x39, RDI, RSI); /* cmp rsi, rdi */
    size_t first = cg_jump_start(c, CC_E);
    cg_load_int(c, pc, RCX, CG_IC(instr));
    cg_op_rm(c, CG_LEA, RCX, RCX, 1);
    cg_jump_here(c, first);
    cg_op_rr(c, 0x39, RDX, RCX); /* cmp ecx, edx */
    cg_slow_if(c, &detour->none, CC_AE); /* unsigned, so includes negative keys */
    cg_store_int(c, CG_IA(instr), RCX);
    detour->done = c->count;
}

/* Change a table, replace an item of an array, or append one if there is capacity
 * left */
static void cg_put(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    int is_constant = CG_OPCODE(instr) == JOP_PUT_INDEX;
    Detour *detour;
    Reg array = cg_load_array(c, pc, &detour);
    if (array != RAX) cg_op_rr(c, CG_W | CG_MOV_STORE, array, RAX);
    if (is_constant) cg_mov_imm64(c, RCX, CG_IC(instr));
    else if (!cg_load_integer_index(c, pc, RCX, CG_IB(instr))) cg_load_int(c, pc, RCX, CG_IB(instr));
    cg_op_rm(c, CG_CMP_LOAD, RCX, RAX, CG_FIELD(JanetArray, count));
    cg_slow_if(c, &detour->none, CC_AE);
    detour->items = c->count;
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetArray, data));
    cg_load_slot(c, RDX, is_constant ? CG_IB(instr) : CG_IC(instr));
    cg_op_rx(c, CG_W | CG_MOV_STORE, RDX, RAX, RCX, 3);
    detour->done = c->count;
}

static void cg_jump_back(Codegen *c, size_t target) {
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), target);
}

static void cg_detour_put(Codegen *c, const Detour *detour) {
    int32_t pc = detour->pc;
    uint32_t instr = c->def->bytecode[pc];
    int is_constant = CG_OPCODE(instr) == JOP_PUT_INDEX;
    cg_load_slot(c, R11, is_constant ? CG_IB(instr) : CG_IC(instr));
    if (is_constant) cg_mov_imm64(c, RSI, janet_wrap_integer((int32_t) CG_IC(instr)).u64);
    else cg_load_slot(c, RSI, CG_IB(instr));
    cg_find(c, pc, CG_VM_FIELD(codegen_find_put));
    cg_jump_back(c, detour->done);

    /* The flags are still those of comparing the index in rcx with the length */
    cg_slow_here(c, &detour->none);
    cg_jump_slow(c, CC_NE, pc);
    cg_op_rm(c, CG_CMP_LOAD, RCX, RAX, CG_FIELD(JanetArray, capacity));
    size_t has_space = cg_jump_start(c, CC_B);
    cg_find(c, pc, CG_VM_FIELD(codegen_grow_array));
    cg_jump_here(c, has_space);
    cg_op_rm(c, CG_LEA, RDX, RCX, 1);
    cg_op_rm(c, CG_MOV_STORE, RDX, RAX, CG_FIELD(JanetArray, count));
    cg_jump_back(c, detour->items);
}

static void cg_compile_detour(Codegen *c, const Detour *detour) {
    int32_t pc = detour->pc;
    uint32_t instr = c->def->bytecode[pc];
    uint32_t opcode = CG_OPCODE(instr);
    c->specialize = detour->specialize;
    cg_jump_here(c, detour->other);
    if (cg_array_register(c, cg_array_slot(instr)) >= 0) {
        cg_load_slot(c, RAX, (uint32_t) cg_array_slot(instr));
        cg_split_pointer(c, RAX, RCX);
    }
    if (opcode == JOP_PUT || opcode == JOP_PUT_INDEX) {
        cg_detour_put(c, detour);
        return;
    }
    cg_cmp_imm(c, RCX, CG_TAG(JANET_TUPLE));
    size_t not_tuple = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_TUPLE_LENGTH);
    cg_jump_back(c, detour->items);
    cg_jump_here(c, not_tuple);
    switch (opcode) {
        case JOP_LENGTH:
            cg_find(c, pc, CG_VM_FIELD(codegen_length));
            break;
        case JOP_NEXT:
            cg_load_slot(c, RSI, CG_IC(instr));
            cg_find(c, pc, CG_VM_FIELD(codegen_find_next));
            cg_store_slot(c, CG_IA(instr), RAX);
            break;
        case JOP_GET_INDEX:
            cg_mov_imm64(c, RSI, janet_wrap_integer((int32_t) CG_IC(instr)).u64);
            cg_find(c, pc, CG_VM_FIELD(codegen_find_index));
            break;
        case CG_LOOKUP:
            /* Calling anything else can do something else */
            cg_op_rm(c, CG_LEA, RDX, RCX, -CG_TAG(JANET_TABLE));
            cg_cmp_imm(c, RDX, CG_TAG(JANET_STRUCT) - CG_TAG(JANET_TABLE));
            cg_jump_slow(c, CC_A, pc);
        /* fallthrough */
        default:
            cg_load_slot(c, RSI, CG_IC(instr));
            cg_find(c, pc, opcode == JOP_GET
                    ? CG_VM_FIELD(codegen_find_get)
                    : CG_VM_FIELD(codegen_find_in));
            break;
    }
    cg_jump_back(c, detour->done);
    if (!detour->none.count) return;
    cg_slow_here(c, &detour->none);
    cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
    if (opcode == JOP_NEXT) cg_store_slot(c, CG_IA(instr), RAX);
    cg_jump_back(c, detour->done);
}

/* Order two numbers as -1, 0 or 1. NaN takes the slow path. */
static void cg_order(Codegen *c, int32_t pc) {
    static const uint8_t flags_to_int[] = {
        0x0F, 0x97, 0xC0, /* seta al */
        0x1C, 0x00,       /* sbb al, 0 */
        0x0F, 0xBE, 0xC0  /* movsx eax, al */
    };
    uint32_t instr = c->def->bytecode[pc];
    int lhs = cg_operand(c, pc, CG_IB(instr), 0);
    int rhs = cg_operand(c, pc, CG_IC(instr), 1);
    cg_op_rr(c, CG_UCOMISD, lhs, rhs);
    cg_jump_slow(c, CC_P, pc);
    cg_emit_bytes(c, flags_to_int, sizeof(flags_to_int));
    cg_store_int(c, CG_IA(instr), RAX);
}

static void cg_clear_slots(Codegen *c, const SlotSet *slots) {
    int loaded = 0;
    for (int32_t slot = 0; slot < CG_TRACKED_SLOTS; slot++) {
        if (!cg_set_has(slots, slot)) continue;
        if (!loaded++) cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
        cg_store_slot(c, slot, RAX);
    }
}

/* Jump to the position code if that is not 0, or to the instruction at otherwise */
static void cg_fail_check(Codegen *c, Cond cc, int32_t pc, int32_t otherwise, size_t code) {
    if (code) cg_jump_patch(c, cg_jump_start(c, cc), code);
    else cg_jump_to_instruction(c, cc, pc, otherwise);
}

/* Check that the functions below and including an outermost inlined call have no
 * reason to be called for real, or jump to otherwise. */
static void cg_check_functions(Codegen *c, int32_t pc, int32_t root, int32_t otherwise, size_t code) {
    for (int32_t i = root; i < c->inlined[root].tree_end; i++) {
        const Inlined *site = c->inlined + i;
        int is_checked = 0;
        for (int32_t j = root; site->func && j < i; j++) is_checked |= c->inlined[j].func == site->func;
        if (is_checked) continue;
        if (site->func) {
            cg_mov_imm64(c, RCX, (uint64_t)(uintptr_t) site->func);
            cg_op_rm(c, CG_TEST_IMM, 0, RCX, CG_FIELD(JanetFunction, gc.flags));
            cg_emit4(c, JANET_FUNCFLAG_TRACE);
            cg_fail_check(c, CC_NE, pc, otherwise, code);
        }
        cg_mov_imm64(c, RCX, (uint64_t)(uintptr_t) site->def->machine_code);
        cg_cmp_mem_imm(c, RCX, CG_FIELD(JanetMachineCode, active), 0);
        cg_fail_check(c, CC_E, pc, otherwise, code);
    }
}

/* Check that the inlined function that starts next is the one that gets called */
static void cg_expect_function(Codegen *c, int32_t pc) {
    int32_t index = c->sites[pc + 1] - 1;
    const Inlined *site = c->inlined + index;
    int32_t otherwise = pc + CG_IES(c->def->bytecode[pc]);
    cg_load_slot(c, RAX, (uint32_t) CG_FUNCTION_SLOT(site->base));
    cg_split_pointer(c, RAX, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_FUNCTION));
    cg_jump_to_instruction(c, CC_NE, pc, otherwise);
    cg_mov_imm64(c, RCX, (uint64_t)(uintptr_t) site->def);
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RCX, RAX, CG_FIELD(JanetFunction, def));
    cg_jump_to_instruction(c, CC_NE, pc, otherwise);
    cg_op_rm(c, CG_TEST_IMM, 0, RAX, CG_FIELD(JanetFunction, gc.flags));
    cg_emit4(c, JANET_FUNCFLAG_TRACE);
    cg_jump_to_instruction(c, CC_NE, pc, otherwise);
    /* Calls inside of others were not possible to check before */
    if (site->parent < 0) cg_check_functions(c, pc, index, otherwise, 0);
}

/* Get the profile of the call in source that contains an inlined function, if the
 * regular call counts */
static JanetCallProfile *cg_get_outer_profile(const Codegen *c, int32_t index) {
    while (c->inlined[index].parent >= 0) index = c->inlined[index].parent;
    JanetCallProfile *profile = cg_find_profile(c->calls, c->call_count, c->inlined[index].call);
    return profile && profile->target_count < CG_CALL_TARGETS ? profile : NULL;
}

/* Find where the stack ends at most in the functions that are inlined for the same
 * call in source as the one at index first */
static int32_t cg_find_top(const Codegen *c, int32_t first) {
    int32_t top = 0;
    for (int32_t i = first; i < c->inlined_count; i++) {
        const Inlined *site = c->inlined + i;
        if (site->parent < 0 && site->call != c->inlined[first].call) break;
        int32_t site_top = site->base + site->def->slotcount + JANET_FRAME_SIZE + site->pushed;
        if (site_top > top) top = site_top;
    }
    return top;
}

/* Check everything that the inlined calls would check, so that nothing until the
 * outermost one returns can fail without notice. */
static void cg_check_inlined(Codegen *c, int32_t pc) {
    int32_t otherwise = pc + CG_IES(c->def->bytecode[pc]);
    int32_t base = c->source->slotcount + JANET_FRAME_SIZE;
    int32_t top = base;
    int32_t first = pc + 1;
    int can_leave = 0;
    for (int32_t i = first; i < otherwise; i++) can_leave |= CG_OPCODE(c->def->bytecode[i]) == CG_LEAVE;
    while (first < otherwise && !cg_is_inlined(c, first)) first++;
    if (first < otherwise) {
        /* There can be several functions for the same call */
        first = c->sites[first] - 1;
        JanetCallProfile *profile = can_leave ? cg_get_outer_profile(c, first) : NULL;
        if (profile) {
            /* Time to look at the callee, which the regular call does */
            cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) &profile->remaining);
            cg_cmp_mem_imm(c, RAX, 0, 1);
            cg_jump_to_instruction(c, CC_E, pc, otherwise);
        }
        top = cg_find_top(c, first);
        if (c->inlined[first].func) cg_check_functions(c, pc, first, otherwise, 0);
    }
    /* For the arguments of calls that do not need a frame */
    top += CG_KNOWN_CALL_ARITY;

    /* The arguments must be the only values on the stack */
    cg_op_rm(c, CG_MOV_LOAD, RAX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_LEA, RCX, RAX, base);
    cg_op_rm(c, CG_CMP_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_jump_to_instruction(c, CC_NE, pc, otherwise);

    /* Stricter than for regular calls, which decide what happens at the limits */
    cg_op_rm(c, CG_LEA, RCX, RAX, top);
    cg_op_rm(c, CG_CMP_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
    cg_jump_to_instruction(c, CC_G, pc, otherwise);
    /* Regular calls might never need as much, and so not help with this */
    cg_op_rm(c, CG_CMP_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    cg_jump_slow(c, CC_G, pc);
}

/* Set the frame pc of a function in the frame at CG_STACK */
static void cg_store_frame_pc(Codegen *c, const JanetFuncDef *def, int32_t pc) {
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t)(def->bytecode + pc));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(pc));
}

/* A frame for an inlined function */
typedef struct {
    int32_t index;    /* In inlined */
    int32_t location; /* First slot, relative to the frame of source */
} InlineFrame;

/* Create the frames of all inlined functions around an instruction, from the
 * outermost to the innermost, which becomes the current one. Returns their number. */
static int32_t cg_create_frames(Codegen *c, int32_t pc, InlineFrame *frames) {
    int32_t count = 0;
    int32_t path[CG_INLINE_DEPTH];
    int32_t depth = 0;
    for (int32_t i = c->sites[pc] - 1; i >= 0; i = c->inlined[i].parent) path[depth++] = i;

    /* Slots are relative to the frame of source, and frames are now where regular
     * calls would have put them. That is lower than base after tail calls. */
    const JanetFuncDef *def = c->source;
    int32_t frame = 0;
    int32_t origin = c->origins[pc];
    int32_t pushed = 0;
    cg_clear_slots(c, c->unset + pc);
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    for (int32_t i = depth - 1; i >= 0; i--) {
        const Inlined *site = c->inlined + path[i];
        int32_t flags = 0;
        cg_store_frame_pc(c, def, site->call);
        int32_t next_frame = frame + def->slotcount + JANET_FRAME_SIZE;
        for (; i > 0 && c->inlined[path[i - 1]].is_tail; i--) flags = JANET_STACKFRAME_TAILCALL;
        site = c->inlined + path[i];
        def = site->def;
        if (!site->func) {
            /* Before anything overwrites it */
            cg_load_slot(c, RDX, (uint32_t)(CG_FUNCTION_SLOT(site->base) - frame));
            cg_split_pointer(c, RDX, RAX);
        }
        int32_t length = def->slotcount;
        if (i == 0) {
            pushed = c->pushed[pc];
            if (pushed) length += JANET_FRAME_SIZE + pushed;
        }
        for (int32_t slot = 0; site->base != next_frame && slot < length; slot++) {
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_STACK, CG_SLOT(site->base - frame + slot));
            cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_SLOT(next_frame - frame + slot));
        }
        cg_op_rm(c, CG_W | CG_LEA, CG_STACK, CG_STACK, CG_SLOT(next_frame - frame));
        cg_op_rm(c, CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(prevframe));
        cg_op_rm(c, CG_LEA, RCX, RCX, next_frame - frame);
        cg_mov_imm64(c, RAX, 0);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(env));
        cg_mov_imm64(c, RAX, (uint64_t) flags);
        cg_op_rm(c, CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(flags));
        if (site->func) cg_mov_imm64(c, RDX, (uint64_t)(uintptr_t) site->func);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, CG_STACK, CG_FRAME(func));
        frame = next_frame;
        frames[count].index = path[i];
        frames[count++].location = frame;
    }
    cg_store_frame_pc(c, def, origin);
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_LEA, RCX, RCX, def->slotcount + JANET_FRAME_SIZE);
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    if (pushed) cg_op_rm(c, CG_LEA, RCX, RCX, pushed);
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    return count;
}

/* Create all frames, and continue in the code of the innermost function by running
 * the instruction again */
static void cg_leave_inlined(Codegen *c, int32_t pc) {
    InlineFrame frames[CG_INLINE_DEPTH];
    int32_t count = cg_create_frames(c, pc, frames);
    /* Neither this address nor active can change before getting here */
    const JanetMachineCode *mc = c->inlined[frames[count - 1].index].def->machine_code;
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t)(mc->code + mc->offsets[c->origins[pc]]));
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_JMP, RAX);
}

/* Go back from the innermost of some frames to inlined code. Does not change rax. */
static void cg_remove_frames(Codegen *c, const InlineFrame *frames, int32_t count) {
    int32_t current = frames[count - 1].location;
    while (count--) {
        const Inlined *site = c->inlined + frames[count].index;
        int32_t from = frames[count].location - current;
        int32_t to = site->base - current;
        for (int32_t slot = site->def->slotcount - 1; to != from && slot >= 0; slot--) {
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_SLOT(from + slot));
            cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, CG_STACK, CG_SLOT(to + slot));
        }
        if (!site->func) {
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_SLOT(from) + CG_FRAME(func));
            cg_mov_imm64(c, RDX, (uint64_t) CG_TAG(JANET_FUNCTION) << 47);
            cg_op_rr(c, CG_W | CG_OR, RDX, RCX);
            cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, CG_STACK, CG_SLOT(CG_FUNCTION_SLOT(to)));
        }
    }
    cg_op_rm(c, CG_W | CG_LEA, CG_STACK, CG_STACK, -CG_SLOT(current));
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_LEA, RCX, RCX, -current);
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_LEA, RCX, RCX, c->source->slotcount + JANET_FRAME_SIZE);
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
}

static void cg_compile_instruction(Codegen *c, int32_t pc) {
    JanetFuncDef *def = c->def;
    uint32_t instr = def->bytecode[pc];
    switch (CG_OPCODE(instr)) {
        default:
            /* No fast path */
            if (janet_vm_ops[CG_OPCODE(instr)]) cg_jump_slow(c, CC_ALWAYS, pc);
            else cg_jump_to(c, CC_ALWAYS, TO_INTERPRETER, pc);
            break;
        case JOP_NOOP:
            break;
        case CG_INLINE:
            cg_check_inlined(c, pc);
            break;
        case CG_ENTER:
            cg_clear_slots(c, &c->inlined[c->sites[pc] - 1].nil_before);
            break;
        case CG_LEAVE: {
            JanetCallProfile *profile = cg_get_outer_profile(c, c->sites[pc] - 1);
            if (profile) {
                cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) &profile->remaining);
                cg_cmp_mem_imm(c, RAX, 0, 1);
                size_t is_last = cg_jump_start(c, CC_E);
                cg_op_rm(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, RAX, 0);
                cg_emit1(c, 1);
                cg_jump_here(c, is_last);
            }
            cg_leave_inlined(c, pc);
            break;
        }
        case CG_EXPECT:
            cg_expect_function(c, pc);
            break;
        case CG_EXPECT_NATIVE:
            cg_load_slot(c, RAX, CG_IA(instr));
            if (CG_OPCODE(def->bytecode[pc + 1]) == CG_INTRINSIC) {
                JanetCFunction expected = cg_intrinsic_function((JanetIntrinsic) CG_IC(def->bytecode[pc + 1]));
                cg_mov_imm64(c, RCX, janet_wrap_cfunction(expected).u64);
                cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
            } else {
                cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RAX, 47);
                cg_cmp_imm(c, RAX, CG_TAG(JANET_CFUNCTION));
            }
            cg_jump_to_instruction(c, CC_NE, pc, pc + CG_IES(instr));
            break;
        case CG_EXPECT_DATA:
            /* The tags of array, tuple, table and struct follow each other */
            cg_load_slot(c, RCX, CG_IA(instr));
            cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RCX, 47);
            cg_op_rm(c, CG_LEA, RCX, RCX, -CG_TAG(JANET_ARRAY));
            cg_cmp_imm(c, RCX, CG_TAG(JANET_STRUCT) - CG_TAG(JANET_ARRAY));
            cg_jump_to_instruction(c, CC_A, pc, pc + CG_IES(instr));
            break;
        case CG_MAKE: {
            uint32_t type = CG_OPCODE(c->inlined[c->sites[pc] - 1].def->bytecode[c->origins[pc]]);
            if ((int32_t) CG_IC(instr) <= cg_make_max(type)) {
                cg_op_rm(c, CG_W | CG_LEA, R8, CG_STACK, CG_SLOT(CG_IB(instr)));
                cg_mov_imm64(c, RCX, CG_IC(instr));
                cg_make(c, pc, type, CG_IA(instr));
            } else if (type == JOP_MAKE_STRUCT || type == JOP_MAKE_TABLE) {
                PairLayout layout;
                int is_known = CG_IC(instr) <= 2 * CG_PAIRS_MAX;
                layout.count = (int32_t) CG_IC(instr) / 2;
                for (int32_t i = 0; is_known && i < layout.count; i++)
                    is_known = cg_guess_constant(c, pc, (int32_t) CG_IB(instr) + 2 * i, layout.keys + i);
                if (is_known && cg_find_layout(&layout, type))
                    cg_make_pairs(c, pc, type, &layout, CG_IA(instr), CG_STACK, CG_SLOT(CG_IB(instr)));
                else
                    cg_jump_slow(c, CC_ALWAYS, pc);
            } else {
                cg_jump_slow(c, CC_ALWAYS, pc);
            }
            break;
        }
        case JOP_MAKE_STRUCT:
        case JOP_MAKE_TABLE: {
            PairLayout layout;
            if (!cg_guess_pushed_keys(c, pc, &layout) || !cg_find_layout(&layout, CG_OPCODE(instr))) {
                cg_jump_slow(c, CC_ALWAYS, pc);
                break;
            }
            cg_op_rm(c, CG_MOVSXD_LOAD, RAX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
            cg_op_rm(c, CG_LEA, RDX, RAX, 2 * layout.count);
            cg_op_rm(c, CG_CMP_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
            cg_jump_slow(c, CC_NE, pc);
            cg_op_rm(c, CG_W | CG_MOV_LOAD, R8, CG_FIBER, CG_FIELD(JanetFiber, data));
            cg_op_rx(c, CG_W | CG_LEA, R8, R8, RAX, 3);
            cg_make_pairs(c, pc, CG_OPCODE(instr), &layout, CG_ID(instr), R8, 0);
            cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
            cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
            break;
        }
        case JOP_CLOSURE:
            cg_closure(c, pc);
            break;
        case JOP_MAKE_ARRAY:
        case JOP_MAKE_TUPLE:
        case JOP_MAKE_BRACKET_TUPLE:
            cg_op_rm(c, CG_MOVSXD_LOAD, RDX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
            cg_op_rm(c, CG_W | CG_MOV_LOAD, R8, CG_FIBER, CG_FIELD(JanetFiber, data));
            cg_op_rx(c, CG_W | CG_LEA, R8, R8, RDX, 3);
            cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
            cg_op_rm(c, CG_SUB_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
            cg_make(c, pc, CG_OPCODE(instr), CG_ID(instr));
            cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
            cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
            break;
        case CG_NATIVE:
            cg_jump_slow(c, CC_ALWAYS, pc);
            break;
        case JOP_RESUME:
            cg_load_slot(c, RAX, CG_IB(instr));
            cg_load_slot(c, R8, CG_IC(instr));
            cg_load_pc(c, RSI, pc);
            cg_jump_to_stub(c, CG_VM_FIELD(codegen_enter_fiber));
            break;
        case JOP_SIGNAL:
            cg_load_slot(c, RAX, CG_IB(instr));
            cg_mov_imm64(c, RDX, CG_IC(instr) > JANET_SIGNAL_USER9 ? JANET_SIGNAL_USER9 : CG_IC(instr));
            cg_load_pc(c, RSI, pc);
            cg_jump_to_stub(c, CG_VM_FIELD(codegen_leave_fiber));
            break;
        case JOP_ERROR:
            cg_load_slot(c, RAX, CG_ID(instr));
            cg_mov_imm64(c, RDX, JANET_SIGNAL_ERROR);
            cg_load_pc(c, RSI, pc);
            cg_jump_to_stub(c, CG_VM_FIELD(codegen_leave_fiber));
            break;
        case CG_INTRINSIC:
            cg_intrinsic(c, pc);
            break;
        case CG_LOOKUP:
            cg_check_argument(c, pc);
            cg_get(c, pc);
            break;
        case CG_COLLECT:
            cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_VM, CG_VM_FIELD(next_collection));
            cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, CG_VM, CG_VM_FIELD(gc_threshold));
            cg_jump_slow(c, CC_AE, pc);
            break;
        case CG_PUSHED:
            cg_op_rm(c, CG_ALU_IMM, 0, CG_FIBER, CG_FIELD(JanetFiber, stacktop)); /* add */
            cg_emit4(c, CG_IDS(instr));
            break;
        case JOP_RETURN:
        case JOP_RETURN_NIL:
            cg_op_rm(c, 0xF6, 0, CG_STACK, CG_FRAME(flags)); /* test byte, imm */
            cg_emit1(c, JANET_STACKFRAME_ENTRANCE);
            cg_jump_slow(c, CC_NE, pc);
            if (CG_OPCODE(instr) == JOP_RETURN) cg_load_slot(c, RAX, CG_ID(instr));
            else cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
            cg_jump_to_stub(c, CG_VM_FIELD(codegen_return));
            break;
        case JOP_CALL:
            cg_call(c, pc, 0);
            break;
        case JOP_TAILCALL:
            cg_call(c, pc, 1);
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
        case JOP_DIVIDE_FLOOR:
            cg_floor_divide(c, pc, 0);
            break;
        case JOP_MODULO:
            cg_floor_divide(c, pc, 1);
            break;
        case JOP_REMAINDER:
            cg_remainder(c, pc);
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
            cg_move(c, pc, CG_IE(instr), CG_IA(instr));
            break;
        case JOP_MOVE_NEAR:
            cg_move(c, pc, CG_IA(instr), CG_IE(instr));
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
            cg_compare_equality(c, pc, CC_E);
            break;
        case JOP_NOT_EQUALS:
            cg_compare_equality(c, pc, CC_NE);
            break;
        case JOP_GREATER_THAN_IMMEDIATE:
            cg_load_number_and_constant(c, pc, CG_IB(instr), CG_ICS(instr), 1, 0);
            cg_finish_comparison(c, pc, CC_A);
            break;
        case JOP_LESS_THAN_IMMEDIATE:
            cg_load_number_and_constant(c, pc, CG_IB(instr), CG_ICS(instr), 1, 1);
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
            cg_store_constant_number(c, CG_IA(instr), janet_wrap_integer(CG_IES(instr)));
            break;
        case JOP_LOAD_CONSTANT:
            /* The funcdef keeps the constant alive, and values never move */
            if ((int32_t) CG_IE(instr) < def->constants_length)
                cg_store_constant_number(c, CG_IA(instr), def->constants[CG_IE(instr)]);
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
            if (!cg_is_inlined(c, pc) && (int32_t) CG_IB(instr) >= def->environments_length) {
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
        case JOP_PUSH_ARRAY:
            cg_push_array(c, pc);
            break;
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
            cg_get(c, pc);
            break;
        case JOP_GET_INDEX:
            cg_get_index(c, pc);
            break;
        case JOP_NEXT:
            cg_next(c, pc);
            break;
        case JOP_LENGTH:
            cg_length(c, pc);
            break;
        case JOP_COMPARE:
            cg_order(c, pc);
            break;
        case JOP_PUT:
        case JOP_PUT_INDEX:
            cg_put(c, pc);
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
    for (size_t i = 0; i < c->stub_jump_count; i++) {
        const StubJump *jump = c->stub_jumps + i;
        const uint8_t *stub;
        memcpy(&stub, (const uint8_t *) &janet_vm + CG_VM_START + jump->field, sizeof(stub));
        int64_t distance = (int64_t)((intptr_t) stub - ((intptr_t) mem + jump->position + 4));
        if (distance > CG_STUB_DISTANCE || distance < -CG_STUB_DISTANCE) {
            janet_vm.codegen_far = 1;
            munmap(mem, size);
            return NULL;
        }
        int32_t disp = (int32_t) distance;
        memcpy((uint8_t *) mem + jump->position, &disp, sizeof(disp));
    }
    if (mprotect(mem, size, PROT_READ | PROT_EXEC)) {
        munmap(mem, size);
        return NULL;
    }
    *mapped_size = size;
    return mem;
}

typedef void (*EnterStub)(JanetFiber *fiber, const void *address, JanetVM *vm, const JanetVMOp *ops);

/* Call an out of line instruction with the fiber and rsi, and continue at the
 * address that it returns, which can be in another fiber. */
static void cg_stub_transfer(Codegen *c, void *(*fn)(JanetFiber *, uint32_t *)) {
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) fn);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, CG_FIBER, CG_VM, CG_VM_FIELD(fiber));
    cg_reload_stack(c);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_JMP, RAX);
}

/* Continue at the instruction in rcx. Clobbers rax. */
static void cg_continue(Codegen *c, Reg mc, Reg def) {
    /* Bytecode and the offset table both have 4 bytes per instruction */
    cg_op_rm(c, CG_W | CG_SUB_LOAD, RCX, def, CG_FIELD(JanetFuncDef, bytecode));
    cg_op_rx(c, CG_W | CG_LEA, RCX, mc, RCX, 0);
    cg_op_rm(c, CG_MOV_LOAD, RAX, RCX, CG_FIELD(JanetMachineCode, offsets));
    cg_op_rm(c, CG_W | CG_ADD_LOAD, RAX, mc, CG_FIELD(JanetMachineCode, code));
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_JMP, RAX);
}

/* Store the value in rax for the calling instruction in rcx, and go to the next
 * one. Jumps to interpret if there is no active machine code for it. With collect,
 * collects garbage first if it is time to. */
static void cg_finish_call(Codegen *c, SlowJumps *interpret, int collect) {
    cg_op_rm(c, CG_MOVZX_LOAD8, RDX, RCX, 1); /* A */
    cg_op_rx(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, RDX, 3);
    cg_op_rm(c, CG_W | CG_LEA, RCX, RCX, sizeof(uint32_t));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RCX, CG_STACK, CG_FRAME(pc));
    if (collect) {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_VM, CG_VM_FIELD(next_collection));
        cg_op_rm(c, CG_W | CG_CMP_LOAD, RDX, CG_VM, CG_VM_FIELD(gc_threshold));
        size_t go_on = cg_jump_start(c, CC_B);
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_collect));
        cg_jump_here(c, go_on);
    }
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_STACK, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RDX, CG_FIELD(JanetFunction, def));
    cg_load_machine_code(c, interpret, R8, RDX);
    cg_continue(c, R8, RDX);
}

/* Run an operator from the core library on two numbers without a call, which
 * avoids a tuple for the arguments. As in the bytecode compiler, a tag in the
 * funcdef identifies operators. Takes over from cg_call_function. */
static void cg_call_operator(Codegen *c, SlowJumps *slow) {
    static const struct {
        int tag;
        int op;  /* Arithmetic, or 0 */
        Cond cc; /* Comparison */
        int swap;
    } operators[] = {
        {JANET_FUN_ADD, CG_ADDSD, 0, 0},
        {JANET_FUN_MULTIPLY, CG_MULSD, 0, 0},
        {JANET_FUN_SUBTRACT, CG_SUBSD, 0, 0},
        {JANET_FUN_DIVIDE, CG_DIVSD, 0, 0},
        {JANET_FUN_LT, 0, CC_A, 1},
        {JANET_FUN_GT, 0, CC_A, 0},
        {JANET_FUN_LTE, 0, CC_AE, 1},
        {JANET_FUN_GTE, 0, CC_AE, 0},
        {JANET_FUN_EQ, 0, CC_E, 0},
        {JANET_FUN_NEQ, 0, CC_NE, 0}
    };
    const int count = sizeof(operators) / sizeof(operators[0]);
    SlowJumps done = { {0}, 0 };
    const Reg top = RCX, tag = RDX, args = R9, data = R11;

    cg_op_rr(c, 0x29, args, top); /* sub top, args */
    cg_cmp_imm(c, top, 2);
    cg_slow_if(c, slow, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, data, data, args, 3);
    cg_op_rm(c, CG_MOVSD_LOAD, 0, data, CG_SLOT(0));
    cg_op_rm(c, CG_MOVSD_LOAD, 1, data, CG_SLOT(1));
    cg_op_rr(c, CG_UCOMISD, 0, 1);
    cg_slow_if(c, slow, CC_P);

    cg_op_rm(c, CG_MOV_LOAD, tag, RDX, CG_FIELD(JanetFuncDef, flags));
    cg_op_rr(c, CG_MOVZX_LOAD16, tag, tag);
    cg_op_rr(c, CG_TEST, tag, tag);
    cg_slow_if(c, slow, CC_E);
    for (int i = 0; i < count; i++) {
        cg_cmp_imm(c, tag, operators[i].tag);
        size_t next = cg_jump_start(c, CC_NE);
        if (operators[i].op) {
            cg_op_rr(c, operators[i].op, 0, 1);
            cg_op_rr(c, CG_MOVQ_REG_XMM, 0, RAX);
        } else {
            cg_op_rr(c, CG_UCOMISD, operators[i].swap, !operators[i].swap);
            cg_load_condition(c, operators[i].cc);
        }
        cg_slow_if(c, &done, CC_ALWAYS);
        cg_jump_here(c, next);
    }
    cg_slow_if(c, slow, CC_ALWAYS);

    cg_slow_here(c, &done);
    cg_op_rm(c, CG_MOV_STORE, args, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_PUSH, CG_VM, CG_VM_FIELD(codegen_return_address));
    cg_emit1(c, 0xC3); /* ret */
}

/* The same as janet_fiber_popframe. Does not change rax. */
static void cg_pop_frame(Codegen *c) {
    cg_detach_env(c);
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOVSXD_LOAD, RDX, CG_STACK, CG_FRAME(prevframe));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_MOV_STORE, RDX, CG_FIBER, CG_FIELD(JanetFiber, frame));
}

/* Return the value in rax from the current frame, which is not an entrance frame */
static void cg_return(Codegen *c, SlowJumps *interpret, int collect) {
    cg_pop_frame(c);
    cg_reload_stack(c);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(pc));
    cg_finish_call(c, interpret, collect);
}

/* Use C code unless the running loop can go on with another fiber. Clobbers rcx. */
static void cg_check_switch(Codegen *c, SlowJumps *use_c) {
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_VM, CG_VM_FIELD(stackn));
    cg_op_rm(c, CG_CMP_LOAD, RCX, CG_VM, CG_VM_FIELD(switch_stackn));
    cg_slow_if(c, use_c, CC_NE);
}

/* Go on with the fiber in rax for the instruction at rsi, which passes the value in r8. This
 * includes vm_can_switch and vm_switch. */
static void cg_stub_enter_fiber(Codegen *c) {
    const int32_t pending = JANET_STATUS_PENDING << JANET_FIBER_STATUS_OFFSET;
    const int32_t created = JANET_STATUS_NEW << JANET_FIBER_STATUS_OFFSET |
                            JANET_FIBER_RESUME_NO_USEVAL | JANET_FIBER_RESUME_NO_SKIP;
    const int32_t changed = JANET_FIBER_STATUS_MASK | JANET_FIBER_RESUME_SIGNAL | JANET_FIBER_FLAG_MASK;
    const Reg child = RAX, value = R8, flags = RDX, state = R11, stack = R9, def = RDI, mc = R10;
    SlowJumps use_c = { {0}, 0 };

    cg_split_pointer(c, child, RCX);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_FIBER));
    cg_slow_if(c, &use_c, CC_NE);
    cg_cmp_mem_imm(c, CG_VM, CG_VM_FIELD(auto_suspend), 0);
    cg_slow_if(c, &use_c, CC_NE);
    cg_check_switch(c, &use_c);
    cg_cmp_imm(c, RCX, JANET_RECURSION_GUARD);
    cg_slow_if(c, &use_c, CC_GE);
    cg_op_rm(c, CG_TEST_IMM, 0, child, CG_FIELD(JanetFiber, gc.flags));
    cg_emit4(c, JANET_FIBER_EV_GCFLAG_ROOT);
    cg_slow_if(c, &use_c, CC_NE);
    cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, child, CG_FIELD(JanetFiber, child));
    cg_emit1(c, 0);
    cg_slow_if(c, &use_c, CC_NE);
#ifdef JANET_EV
    cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, child, CG_FIELD(JanetFiber, ev_callback));
    cg_emit1(c, 0);
    cg_slow_if(c, &use_c, CC_NE);
#endif
    cg_op_rm(c, CG_MOV_LOAD, flags, child, CG_FIELD(JanetFiber, flags));
    cg_op_rr(c, CG_MOV_STORE, flags, state);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, state);
    cg_emit4(c, changed);
    cg_cmp_imm(c, state, pending);
    size_t can_enter = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, state, created);
    cg_slow_if(c, &use_c, CC_NE);
    cg_mov_imm64(c, RCX, janet_wrap_nil().u64);
    cg_op_rr(c, CG_W | CG_CMP, RCX, value);
    cg_slow_if(c, &use_c, CC_NE);
    cg_jump_here(c, can_enter);
    cg_op_rm(c, CG_MOVSXD_LOAD, stack, child, CG_FIELD(JanetFiber, frame));
    cg_shift_imm(c, CG_W, CG_SHIFT_SHL, stack, 3);
    cg_op_rm(c, CG_W | CG_ADD_LOAD, stack, child, CG_FIELD(JanetFiber, data));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, def, stack, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, def, def, CG_FIELD(JanetFunction, def));
    cg_load_machine_code(c, &use_c, mc, def);

    /* From here on there is no way back */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, stack, CG_FRAME(pc));
    cg_cmp_imm(c, state, pending);
    size_t is_new = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_MOVZX_LOAD8, state, RCX, 1); /* A */
    cg_op_rx(c, CG_W | CG_MOV_STORE, value, stack, state, 3);
    cg_op_rm(c, CG_W | CG_LEA, RCX, RCX, sizeof(uint32_t));
    cg_jump_here(c, is_new);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, flags);
    cg_emit4(c, ~changed);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_OR, flags);
    cg_emit4(c, JANET_STATUS_ALIVE << JANET_FIBER_STATUS_OFFSET);
    cg_op_rm(c, CG_MOV_STORE, flags, child, CG_FIELD(JanetFiber, flags));
    cg_mov_imm64(c, state, janet_wrap_nil().u64);
    cg_op_rm(c, CG_W | CG_MOV_STORE, state, child, CG_FIELD(JanetFiber, last_value));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_W | CG_MOV_STORE, CG_FIBER, child, CG_FIELD(JanetFiber, parent));
    cg_op_rm(c, CG_W | CG_MOV_STORE, child, CG_FIBER, CG_FIELD(JanetFiber, child));
    cg_op_rm(c, CG_W | CG_MOV_STORE, child, CG_VM, CG_VM_FIELD(fiber));
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, CG_VM, CG_VM_FIELD(stackn));
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, CG_VM, CG_VM_FIELD(switch_stackn));
    cg_op_rr(c, CG_W | CG_MOV_STORE, child, CG_FIBER);
    cg_op_rr(c, CG_W | CG_MOV_STORE, stack, CG_STACK);
    cg_continue(c, mc, def);

    cg_slow_here(c, &use_c);
    cg_stub_transfer(c, janet_vm_op_enter_fiber);
}

/* Go on with the parent of the running fiber, which receives the value in rax. The
 * instruction at rsi either raises the signal in edx, or returns from the first frame of
 * the fiber. This includes vm_switch_back if the parent handles the signal. */
static void cg_stub_leave_fiber(Codegen *c, int is_return) {
    const Reg value = RAX, sig = RDX, parent = RDI, temp = R8;
    SlowJumps use_c = { {0}, 0 };
    SlowJumps interpret = { {0}, 0 };
    SlowJumps has_value = { {0}, 0 };

    cg_op_rm(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_CMP, CG_FIBER, CG_FIELD(JanetFiber, parent));
    cg_emit1(c, 0);
    cg_slow_if(c, &use_c, CC_E);
    cg_check_switch(c, &use_c);
    if (is_return) {
        cg_pop_frame(c);
        cg_mov_imm64(c, sig, JANET_SIGNAL_OK);
    } else {
        cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, flags));
        cg_op_rr(c, CG_BT, sig, RCX);
        cg_slow_if(c, &use_c, CC_AE);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, CG_STACK, CG_FRAME(pc));
    }
    cg_op_rm(c, CG_W | CG_MOV_STORE, value, CG_FIBER, CG_FIELD(JanetFiber, last_value));
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, flags));
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, RCX);
    cg_emit4(c, ~JANET_FIBER_STATUS_MASK);
    cg_op_rr(c, CG_MOV_STORE, sig, temp);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, temp, JANET_FIBER_STATUS_OFFSET);
    cg_op_rr(c, CG_OR, temp, RCX);
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, flags));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, parent, CG_FIBER, CG_FIELD(JanetFiber, parent));
    cg_mov_imm64(c, temp, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE, temp, CG_FIBER, CG_FIELD(JanetFiber, parent));
    cg_op_rm(c, CG_W | CG_MOV_STORE, temp, parent, CG_FIELD(JanetFiber, child));
    cg_op_rm(c, CG_W | CG_MOV_STORE, parent, CG_VM, CG_VM_FIELD(fiber));
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_DEC, CG_VM, CG_VM_FIELD(stackn));
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_DEC, CG_VM, CG_VM_FIELD(switch_stackn));
    cg_op_rr(c, CG_W | CG_MOV_STORE, parent, CG_FIBER);
    cg_reload_stack(c);

    /* Same as janet_fiber_next_key */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_MOVZX_LOAD8, temp, RCX, 0);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, temp);
    cg_emit4(c, 0x7F);
    cg_cmp_imm(c, temp, JOP_NEXT);
    cg_slow_if(c, &has_value, CC_NE);
    cg_mov_imm64(c, value, janet_wrap_nil().u64);
    if (!is_return) {
        cg_cmp_imm(c, sig, JANET_SIGNAL_ERROR);
        cg_slow_if(c, &has_value, CC_BE);
        cg_op_rm(c, CG_LEA, temp, sig, -JANET_SIGNAL_USER0);
        cg_cmp_imm(c, temp, JANET_SIGNAL_USER4 - JANET_SIGNAL_USER0);
        cg_slow_if(c, &has_value, CC_BE);
        cg_mov_imm64(c, value, janet_wrap_integer(0).u64);
    }
    cg_slow_here(c, &has_value);
    cg_finish_call(c, &interpret, 1);

    cg_slow_here(c, &interpret);
    cg_jump_to_stub(c, CG_VM_FIELD(codegen_exit));
    cg_slow_here(c, &use_c);
    cg_stub_transfer(c, janet_vm_op_leave_fiber);
}

/* Call a C function, get a value from a data structure that is called with a key, or
 * call a method by jumping to start with it in rax. Takes over from cg_call_function. */
static void cg_call_other(Codegen *c, SlowJumps *slow, SlowJumps *interpret, int tail, size_t start) {
    static const uint8_t save_pc[] = { 0x56 };    /* push rsi */
    static const uint8_t restore_pc[] = { 0x5E }; /* pop rsi, which keeps the flags */
    SlowJumps done = { {0}, 0 };
    const Reg tag = RCX, argc = RDX, args = R9, data = R11;

    /* These have values as well, but calling them looks them up in the argument */
    cg_cmp_imm(c, tag, CG_TAG(JANET_SYMBOL));
    cg_slow_if(c, slow, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_FIBER));
    cg_slow_if(c, slow, CC_E);
    if (tail) {
        /* This is left to C code by JOP_RETURN */
        cg_op_rm(c, 0xF6, 0, CG_STACK, CG_FRAME(flags)); /* test byte, imm */
        cg_emit1(c, JANET_STACKFRAME_ENTRANCE);
        cg_slow_if(c, slow, CC_NE);
    }
    cg_op_rm(c, CG_MOVSXD_LOAD, argc, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_CMP_LOAD, argc, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
    cg_slow_if(c, slow, CC_G);

    cg_cmp_imm(c, tag, CG_TAG(JANET_CFUNCTION));
    size_t not_native = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RSI, CG_STACK, CG_FRAME(pc));
    if (tail) {
        cg_call_stub(c, CG_VM_FIELD(codegen_native));
        cg_return(c, interpret, 1);
    } else {
        /* The function can deactivate the machine code of its caller */
        SlowJumps changed = { {0}, 0 };
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_PUSH, CG_VM, CG_VM_FIELD(codegen_return_address));
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_PUSH, CG_VM, CG_VM_FIELD(codegen_deactivations));
        cg_call_stub(c, CG_VM_FIELD(codegen_native));
        cg_emit1(c, 0x59); /* pop rcx */
        cg_op_rm(c, CG_W | CG_CMP_LOAD, RCX, CG_VM, CG_VM_FIELD(codegen_deactivations));
        cg_slow_if(c, &changed, CC_NE);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_VM, CG_VM_FIELD(next_collection));
        cg_op_rm(c, CG_W | CG_CMP_LOAD, RDX, CG_VM, CG_VM_FIELD(gc_threshold));
        cg_slow_if(c, &changed, CC_AE);
        cg_emit1(c, 0xC3); /* ret */
        cg_slow_here(c, &changed);
        cg_emit1(c, 0x59); /* pop rcx */
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(pc));
        cg_finish_call(c, interpret, 1);
    }
    cg_jump_here(c, not_native);

    cg_op_rm(c, CG_MOVSXD_LOAD, args, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rr(c, 0x29, args, argc); /* sub argc, args */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, data, data, args, 3);

    /* The first argument of a method call is the object */
    cg_cmp_imm(c, tag, CG_TAG(JANET_KEYWORD));
    size_t not_method = cg_jump_start(c, CC_NE);
    cg_cmp_imm(c, argc, 1);
    cg_slow_if(c, slow, CC_L);
    cg_emit_bytes(c, save_pc, sizeof(save_pc));
    cg_mov_imm64(c, RSI, janet_nanbox_tag(JANET_KEYWORD));
    cg_op_rr(c, CG_W | CG_OR, RAX, RSI);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, data, CG_SLOT(0));
    cg_split_pointer(c, RAX, RCX);
    cg_call_stub(c, CG_VM_FIELD(codegen_find_in));
    cg_emit_bytes(c, restore_pc, sizeof(restore_pc));
    cg_slow_if(c, slow, CC_B);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RCX);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RCX, 47);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_FUNCTION));
    cg_jump_patch(c, cg_jump_start(c, CC_E), start);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_CFUNCTION));
    cg_jump_patch(c, cg_jump_start(c, CC_E), start);
    cg_slow_if(c, slow, CC_ALWAYS);

    cg_jump_here(c, not_method);
    cg_cmp_imm(c, argc, 1);
    cg_slow_if(c, slow, CC_NE);
    cg_cmp_imm(c, tag, CG_TAG(JANET_ARRAY));
    size_t is_array = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_TUPLE));
    size_t is_tuple = cg_jump_start(c, CC_E);
    cg_emit_bytes(c, save_pc, sizeof(save_pc));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RSI, data, CG_SLOT(0));
    cg_call_stub(c, CG_VM_FIELD(codegen_find_in));
    cg_emit_bytes(c, restore_pc, sizeof(restore_pc));
    cg_slow_if(c, slow, CC_B); /* includes all other types */
    cg_slow_if(c, &done, CC_ALWAYS);

    cg_jump_here(c, is_array);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetArray, data));
    size_t get_item = cg_jump_start(c, CC_ALWAYS);
    cg_jump_here(c, is_tuple);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_TUPLE_LENGTH);
    cg_jump_here(c, get_item);
    cg_op_rm(c, CG_MOVSD_LOAD, 0, data, CG_SLOT(0));
    cg_convert_int(c, slow, RCX, 0);
    cg_op_rr(c, CG_CMP, RDX, RCX);
    cg_slow_if(c, slow, CC_AE); /* unsigned, so includes negative indices */
    cg_op_rx(c, CG_W | CG_MOV_LOAD, RAX, RAX, RCX, 3);

    cg_slow_here(c, &done);
    if (tail) {
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_return));
    } else {
        cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
        cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_PUSH, CG_VM, CG_VM_FIELD(codegen_return_address));
        cg_emit1(c, 0xC3); /* ret */
    }
}

/* Calls with any callee in rax, and pc in rsi */
static void cg_stub_call(Codegen *c, int tail) {
    SlowJumps slow = { {0}, 0 };
    SlowJumps variadic = { {0}, 0 };
    SlowJumps other = { {0}, 0 };
    SlowJumps not_operator = { {0}, 0 };
    SlowJumps not_data = { {0}, 0 };
    SlowJumps interpret = { {0}, 0 };
    if (!tail) {
        /* C code needs an aligned machine stack */
        cg_op_rm(c, CG_POP, 0, CG_VM, CG_VM_FIELD(codegen_return_address));
    }
    size_t start = c->count;
    cg_call_function(c, &slow, &variadic, &other, tail);
    cg_slow_here(c, &other);
    cg_call_other(c, &not_data, &interpret, tail, start);
    cg_slow_here(c, &variadic);
    if (!tail) {
        cg_call_operator(c, &not_operator);
        cg_slow_here(c, &not_operator);
        cg_op_rm(c, CG_MOVSXD_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RAX, CG_FIELD(JanetFunction, def));
    }
    cg_op_rm(c, CG_TEST_IMM, 0, RDX, CG_FIELD(JanetFuncDef, flags));
    cg_emit4(c, JANET_FUNCDEF_FLAG_STRUCTARG);
    cg_slow_if(c, &slow, CC_NE);
    cg_enter_function(c, &slow, tail, 1);
    cg_slow_here(c, &not_data);
    cg_slow_here(c, &slow);
    cg_stub_transfer(c, tail ? janet_vm_op_tailcall : janet_vm_op_call);
    cg_slow_here(c, &interpret);
    cg_jump_to_stub(c, CG_VM_FIELD(codegen_exit));
}

/* Load an optional argument of a slice to reg, as janet_gethalfrange. Keeps reg without
 * one. The arguments start at r11, and the length is in edx. */
static void cg_load_half_range(Codegen *c, SlowJumps *use_c, Reg reg, int32_t index) {
    const Reg length = RDX, data = R11, value = RCX, nil = R8;
    cg_op_rm(c, CG_W | CG_MOV_LOAD, value, data, CG_SLOT(index));
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    cg_op_rr(c, CG_W | CG_CMP, nil, value);
    size_t is_nil = cg_jump_start(c, CC_E);
    cg_op_rr(c, CG_MOVQ_XMM_REG, 0, value);
    cg_convert_int(c, use_c, reg, 0);
    cg_op_rr(c, CG_TEST, reg, reg);
    size_t is_positive = cg_jump_start(c, CC_GE);
    cg_op_rr(c, CG_ADD, length, reg);
    cg_op_rm(c, CG_LEA, reg, reg, 1);
    cg_jump_here(c, is_positive);
    cg_op_rr(c, CG_CMP, length, reg);
    cg_slow_if(c, use_c, CC_A); /* unsigned, so includes what is still negative */
    cg_jump_here(c, is_nil);
}

/* Get the address and number of pushed arguments, unless there are too many. Uses r9. */
static void cg_load_arguments(Codegen *c, SlowJumps *use_c, Reg data, Reg argc) {
    const Reg args = R9;
    cg_op_rm(c, CG_MOVSXD_LOAD, args, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, data, data, args, 3);
    cg_op_rm(c, CG_MOV_LOAD, argc, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_CMP_LOAD, argc, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
    cg_slow_if(c, use_c, CC_G);
    cg_op_rr(c, 0x29, args, argc); /* sub argc, args */
}

/* The end of a stub for a C function that has pushed the callee on the machine stack.
 * Its value has the pointer in rax. */
static void cg_native_stub_end(Codegen *c, SlowJumps *use_c) {
    static const uint8_t return_value[] = { 0x59, 0xF8, 0xC3 }; /* pop rcx, clc, ret */
    static const uint8_t return_callee[] = { 0x58, 0xF9, 0xC3 }; /* pop rax, stc, ret */
    cg_op_rr(c, CG_W | CG_OR, RCX, RAX);
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_emit_bytes(c, return_value, sizeof(return_value));

    cg_slow_here(c, use_c);
    cg_emit_bytes(c, return_callee, sizeof(return_callee));
}

/* Longer texts are left to memcpy */
#define CG_PUSH_LIMIT 256

/* Run a JanetPush function as described at cg_native_stub if the buffer has enough space. Its
 * count only changes at the end, so that C code can always start over. */
static void cg_stub_push(Codegen *c, JanetPush kind) {
    static const uint8_t save[] = { 0x50 }; /* push rax */
    const Reg value = RAX, tag = RCX, rounded = RCX, length = RDX, space = RSI, to = RDI;
    const Reg buffer = R8, word = R9, end = R10, item = R11;
    SlowJumps use_c = { {0}, 0 };
    cg_emit_bytes(c, save, sizeof(save));
    cg_mov_imm64(c, RCX, janet_wrap_cfunction(janet_push_functions[kind]).u64);
    cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    cg_slow_if(c, &use_c, CC_NE);
    cg_load_arguments(c, &use_c, item, end);
    cg_op_rr(c, CG_TEST, end, end);
    cg_slow_if(c, &use_c, CC_LE);
    cg_op_rx(c, CG_W | CG_LEA, end, item, end, 3);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, value, item, 0);
    cg_split_pointer(c, value, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_BUFFER));
    cg_slow_if(c, &use_c, CC_NE);
    cg_op_rr(c, CG_W | CG_MOV_STORE, value, buffer);
    /* Memory that is not from the buffer itself can be in use behind its end */
    cg_op_rm(c, CG_TEST_IMM, 0, buffer, CG_FIELD(JanetGCObject, flags));
    cg_emit4(c, JANET_BUFFER_FLAG_NO_REALLOC);
    cg_slow_if(c, &use_c, CC_NE);
    cg_op_rm(c, CG_MOVSXD_LOAD, to, buffer, CG_FIELD(JanetBuffer, count));
    cg_op_rm(c, CG_MOV_LOAD, space, buffer, CG_FIELD(JanetBuffer, capacity));
    cg_op_rr(c, 0x29, to, space); /* sub space, to */
    cg_op_rm(c, CG_W | CG_ADD_LOAD, to, buffer, CG_FIELD(JanetBuffer, data));

    size_t next = c->count;
    cg_op_rm(c, CG_W | CG_LEA, item, item, sizeof(Janet));
    cg_op_rr(c, CG_W | CG_CMP, end, item);
    size_t is_done = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, value, item, 0);
    if (kind != JANET_PUSH_INTEGER) {
        cg_op_rr(c, CG_W | CG_MOV_STORE, value, tag);
        cg_shift_imm(c, CG_W, CG_SHIFT_SAR, tag, 47);
        cg_op_rm(c, CG_LEA, tag, tag, -CG_TAG(JANET_STRING));
        cg_cmp_imm(c, tag, JANET_KEYWORD - JANET_STRING);
        size_t not_string = cg_jump_start(c, CC_A);
        cg_split_pointer(c, value, tag);
        cg_op_rm(c, CG_MOV_LOAD, length, value, CG_STRING_FIELD(length));

        /* Copy whole words. Strings start at a multiple of 8 bytes, so reading the last
         * word cannot leave their page. */
        size_t copy = c->count;
        cg_cmp_imm(c, length, CG_PUSH_LIMIT);
        cg_slow_if(c, &use_c, CC_A);
        cg_op_rm(c, CG_LEA, rounded, length, 7);
        cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_AND, rounded);
        cg_emit1(c, -8);
        cg_op_rr(c, CG_CMP, space, rounded);
        cg_slow_if(c, &use_c, CC_G);
        cg_op_rr(c, CG_TEST, rounded, rounded);
        cg_jump_patch(c, cg_jump_start(c, CC_E), next);
        size_t loop = c->count;
        cg_op_rxd(c, CG_W | CG_MOV_LOAD, word, value, rounded, 0, -8);
        cg_op_rxd(c, CG_W | CG_MOV_STORE, word, to, rounded, 0, -8);
        cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, rounded);
        cg_emit1(c, 8);
        cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
        cg_op_rr(c, 0x29, length, space); /* sub space, length */
        cg_op_rr(c, CG_W | CG_ADD, length, to);
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), next);

        /* The words of another buffer have to be in its capacity */
        cg_jump_here(c, not_string);
        cg_cmp_imm(c, tag, JANET_BUFFER - JANET_STRING);
        size_t not_buffer = cg_jump_start(c, CC_NE);
        cg_split_pointer(c, value, tag);
        cg_op_rr(c, CG_W | CG_CMP, buffer, value);
        cg_slow_if(c, &use_c, CC_E);
        cg_op_rm(c, CG_MOV_LOAD, length, value, CG_FIELD(JanetBuffer, count));
        cg_op_rm(c, CG_W | CG_LEA, rounded, length, 7);
        cg_op_rr(c, CG_W | CG_ALU_IMM8, CG_ALU_IMM_AND, rounded);
        cg_emit1(c, -8);
        cg_op_rm(c, CG_MOVSXD_LOAD, word, value, CG_FIELD(JanetBuffer, capacity));
        cg_op_rr(c, CG_W | CG_CMP, word, rounded);
        cg_slow_if(c, &use_c, CC_G);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, value, value, CG_FIELD(JanetBuffer, data));
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), copy);
        cg_jump_here(c, not_buffer);
    }
    if (kind == JANET_PUSH_BYTES) {
        cg_slow_if(c, &use_c, CC_ALWAYS);
    } else {
        /* Everything besides numbers is not equal to any integer */
        cg_op_rr(c, CG_MOVQ_XMM_REG, 0, value);
        cg_convert_int(c, &use_c, value, 0);
        cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, space);
        cg_emit1(c, 1);
        cg_slow_if(c, &use_c, CC_S);
        cg_op_rm(c, 0x88, value, to, 0); /* mov byte */
        cg_op_rm(c, CG_W | CG_LEA, to, to, 1);
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), next);
    }

    cg_jump_here(c, is_done);
    cg_op_rm(c, CG_W | CG_SUB_LOAD, to, buffer, CG_FIELD(JanetBuffer, data));
    cg_op_rm(c, CG_MOV_STORE, to, buffer, CG_FIELD(JanetBuffer, count));
    cg_op_rr(c, CG_W | CG_MOV_STORE, buffer, RAX);
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_BUFFER));
    cg_native_stub_end(c, &use_c);
}

/* Make a string from a single value as described at cg_native_stub */
static void cg_stub_string(Codegen *c) {
    static const uint8_t save[] = { 0x50 }; /* push rax, which also aligns the machine stack */
    const Reg data = R11, argc = R10, tag = RCX;
    SlowJumps use_c = { {0}, 0 };
    cg_emit_bytes(c, save, sizeof(save));
    cg_mov_imm64(c, RCX, janet_wrap_cfunction(janet_string_function).u64);
    cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    cg_slow_if(c, &use_c, CC_NE);
    cg_load_arguments(c, &use_c, data, argc);
    cg_cmp_imm(c, argc, 1);
    cg_slow_if(c, &use_c, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, data, CG_SLOT(0));
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RDI);
    cg_split_pointer(c, RAX, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_STRING));
    size_t is_string = cg_jump_start(c, CC_E);
    /* If the string could make it time to collect garbage, C code finds out */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_LEA, RCX, RCX, (int32_t) sizeof(JanetStringHead) + JANET_SHORT_TEXT + 1);
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RCX, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_slow_if(c, &use_c, CC_AE);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_short_string);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rr(c, CG_W | CG_TEST, RAX, RAX);
    cg_slow_if(c, &use_c, CC_E);
    cg_jump_here(c, is_string);
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_STRING));
    cg_native_stub_end(c, &use_c);
}

/* Add values to an array as described at cg_native_stub. If it has no space left, only a single value
 * can be added. */
static void cg_stub_array_push(Codegen *c) {
    static const uint8_t save[] = { 0x50 }; /* push rax */
    const Reg array = RAX, count = RCX, tag = RCX, total = RDX, to = RSI, value = RDI, argc = R10, data = R11;
    SlowJumps use_c = { {0}, 0 };
    cg_emit_bytes(c, save, sizeof(save));
    cg_mov_imm64(c, RCX, janet_wrap_cfunction(janet_array_push_function).u64);
    cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    cg_slow_if(c, &use_c, CC_NE);
    cg_load_arguments(c, &use_c, data, argc);
    cg_op_rr(c, CG_TEST, argc, argc);
    cg_slow_if(c, &use_c, CC_LE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, array, data, CG_SLOT(0));
    cg_split_pointer(c, array, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_ARRAY));
    cg_slow_if(c, &use_c, CC_NE);

    /* The arguments include the array */
    cg_op_rm(c, CG_MOV_LOAD, count, array, CG_FIELD(JanetArray, count));
    cg_op_rxd(c, CG_LEA, total, count, argc, 0, -1);
    cg_op_rm(c, CG_CMP_LOAD, total, array, CG_FIELD(JanetArray, capacity));
    size_t has_space = cg_jump_start(c, CC_BE);
    cg_cmp_imm(c, argc, 2);
    cg_slow_if(c, &use_c, CC_NE);
    cg_call_stub(c, CG_VM_FIELD(codegen_grow_array));
    cg_slow_if(c, &use_c, CC_B);
    /* That only keeps the array and its count */
    cg_load_arguments(c, &use_c, data, argc);
    cg_op_rm(c, CG_LEA, total, count, 1);
    cg_jump_here(c, has_space);

    cg_op_rm(c, CG_MOV_STORE, total, array, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, to, array, CG_FIELD(JanetArray, data));
    cg_op_rx(c, CG_W | CG_LEA, to, to, count, 3);
    size_t loop = c->count;
    cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, argc);
    cg_emit1(c, 1);
    size_t done = cg_jump_start(c, CC_E);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, value, data, argc, 3);
    cg_op_rxd(c, CG_W | CG_MOV_STORE, value, to, argc, 3, -8);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), loop);
    cg_jump_here(c, done);
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_ARRAY));
    cg_native_stub_end(c, &use_c);
}

/* Create a fiber as described at cg_native_stub, as janet_fiber does. C code handles functions that
 * collect their arguments or need a larger stack, new environments, and masks besides keywords.
 * It also does so if there is no free block or stack, or if it would be time to collect garbage
 * afterwards. */
static void cg_stub_new_fiber(Codegen *c) {
    static const uint8_t save[] = { 0x50 }; /* push rax */
    const int32_t head = JANET_FRAME_SIZE * (int32_t) sizeof(Janet);
    const int32_t flags_base = JANET_STATUS_NEW << JANET_FIBER_STATUS_OFFSET |
                               JANET_FIBER_RESUME_NO_USEVAL | JANET_FIBER_RESUME_NO_SKIP;
    const Reg tag = RCX, data = R11, argc = R10, func = RDI, flags = R8;
    SlowJumps use_c = { {0}, 0 };
    cg_emit_bytes(c, save, sizeof(save));
    cg_mov_imm64(c, RCX, janet_wrap_cfunction(janet_fiber_new_function).u64);
    cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
    cg_slow_if(c, &use_c, CC_NE);
    cg_load_arguments(c, &use_c, data, argc);
    cg_op_rm(c, CG_LEA, RCX, argc, -1);
    cg_cmp_imm(c, RCX, 1);
    cg_slow_if(c, &use_c, CC_A); /* unsigned, so includes no arguments */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, func, data, CG_SLOT(0));
    cg_split_pointer(c, func, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_FUNCTION));
    cg_slow_if(c, &use_c, CC_NE);

    const Reg mask = RAX, length = RDX, meanings = RSI, env = RSI;
    cg_mov_imm64(c, flags, flags_base | JANET_FIBER_MASK_YIELD);
    cg_cmp_imm(c, argc, 2);
    size_t no_mask = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, mask, data, CG_SLOT(1));
    cg_split_pointer(c, mask, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_KEYWORD));
    cg_slow_if(c, &use_c, CC_NE);
    cg_mov_imm64(c, flags, flags_base);
    cg_op_rm(c, CG_MOV_LOAD, length, mask, CG_STRING_FIELD(length));
    cg_mov_imm64(c, meanings, (uint64_t)(uintptr_t) janet_fiber_mask_flags);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rm(c, CG_LEA, length, length, -1);
    cg_op_rx(c, CG_MOVZX_LOAD8, RCX, mask, length, 0);
    cg_op_rx(c, CG_MOV_LOAD, RCX, meanings, RCX, 2);
    cg_op_rr(c, CG_TEST, RCX, RCX);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rr(c, CG_OR, RCX, flags);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_TEST, length, length);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    cg_jump_here(c, no_mask);
    cg_op_rr(c, CG_XOR, env, env);
    cg_cmp_imm(c, flags, JANET_FIBER_ENV_INHERIT);
    size_t no_env = cg_jump_start(c, CC_L);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, env, CG_FIBER, CG_FIELD(JanetFiber, env));
    cg_op_rr(c, CG_W | CG_TEST, env, env);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_SUB, flags);
    cg_emit4(c, JANET_FIBER_ENV_INHERIT);
    cg_cmp_imm(c, flags, JANET_FIBER_ENV_INHERIT);
    cg_slow_if(c, &use_c, CC_GE); /* JANET_FIBER_ENV_PROTO */
    cg_jump_here(c, no_env);

    const Reg def = RCX, top = R10, stack = R9, fiber = R11, collection = RAX, zero = RDX, nil = RDX;
    const int32_t size_class = CG_SIZE_CLASS(sizeof(JanetFiber));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, def, func, CG_FIELD(JanetFunction, def));
    cg_cmp_mem_imm(c, def, CG_FIELD(JanetFuncDef, min_arity), 1);
    cg_slow_if(c, &use_c, CC_G);
    cg_op_rm(c, CG_TEST_IMM, 0, def, CG_FIELD(JanetFuncDef, flags));
    cg_emit4(c, JANET_FUNCDEF_FLAG_VARARG);
    cg_slow_if(c, &use_c, CC_NE);
    cg_cmp_mem_imm(c, def, CG_FIELD(JanetFuncDef, unloaded), 0);
    cg_slow_if(c, &use_c, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, top, def, CG_FIELD(JanetFuncDef, slotcount));
    cg_op_rm(c, CG_LEA, top, top, 2 * JANET_FRAME_SIZE);
    cg_cmp_imm(c, top, JANET_GC_STACK_CAPACITY);
    cg_slow_if(c, &use_c, CC_G);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_LEA, collection, collection,
             (int32_t) sizeof(JanetFiber) + JANET_GC_STACK_CAPACITY * (int32_t) sizeof(Janet));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, collection, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_slow_if(c, &use_c, CC_AE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, stack, CG_VM, CG_VM_FIELD(gc_stacks));
    cg_op_rr(c, CG_W | CG_TEST, stack, stack);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, fiber, CG_VM, CG_FREE_LIST(size_class));
    cg_op_rr(c, CG_W | CG_TEST, fiber, fiber);
    cg_slow_if(c, &use_c, CC_E);

    cg_op_rm(c, CG_W | CG_MOV_STORE, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_track_block(c, fiber, JANET_MEMORY_FIBER, size_class, 0);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, stack, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_VM, CG_VM_FIELD(gc_stacks));
    cg_op_rm(c, CG_W | CG_MOV_STORE, stack, fiber, CG_FIELD(JanetFiber, data));
    cg_op_rm(c, CG_W | CG_MOV_STORE, env, fiber, CG_FIELD(JanetFiber, env));
    cg_op_rm(c, CG_MOV_STORE, flags, fiber, CG_FIELD(JanetFiber, flags));
    cg_op_rm(c, CG_MOV_STORE, top, fiber, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, top, fiber, CG_FIELD(JanetFiber, stacktop));

    /* Two at once. The last one can be in the frame, which is only set up afterwards. */
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    cg_op_rm(c, CG_W | CG_MOV_STORE, nil, fiber, CG_FIELD(JanetFiber, last_value));
    loop = c->count;
    cg_op_rxd(c, CG_W | CG_MOV_STORE, nil, stack, top, 3, -8);
    cg_op_rxd(c, CG_W | CG_MOV_STORE, nil, stack, top, 3, -16);
    cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, top);
    cg_emit1(c, 2);
    cg_cmp_imm(c, top, JANET_FRAME_SIZE);
    cg_jump_patch(c, cg_jump_start(c, CC_G), loop);

    cg_op_rr(c, CG_XOR, zero, zero);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, def, CG_FIELD(JanetFuncDef, bytecode));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, stack, head + CG_FRAME(pc));
    cg_op_rm(c, CG_W | CG_MOV_STORE, func, stack, head + CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, stack, head + CG_FRAME(env));
    cg_op_rm(c, CG_MOV_STORE, zero, stack, head + CG_FRAME(prevframe));
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, stack, head + CG_FRAME(flags));
    cg_emit4(c, JANET_STACKFRAME_ENTRANCE);
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, fiber, CG_FIELD(JanetFiber, frame));
    cg_emit4(c, JANET_FRAME_SIZE);
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, fiber, CG_FIELD(JanetFiber, capacity));
    cg_emit4(c, JANET_GC_STACK_CAPACITY);
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, fiber, CG_FIELD(JanetFiber, maxstack));
    cg_emit4(c, JANET_STACK_MAX);
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, child));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, parent));
#ifdef JANET_EV
    cg_op_rm(c, CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, sched_id));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, ev_callback));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, ev_stream));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, ev_state));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, fiber, CG_FIELD(JanetFiber, supervisor_channel));
#endif
    cg_op_rr(c, CG_W | CG_MOV_STORE, fiber, RAX);
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_FIBER));
    cg_native_stub_end(c, &use_c);
}

/* Slice an array or tuple as described at cg_native_stub, if it is small enough */
static void cg_stub_slice(Codegen *c) {
    static const uint8_t save[] = { 0x50 };                     /* push rax */
    const Reg items = RAX, length = RDX, start = RSI, end = RDI, data = R11, argc = R10;
    SlowJumps is_slice = { {0}, 0 };
    SlowJumps use_c = { {0}, 0 };
    cg_emit_bytes(c, save, sizeof(save));
    for (int i = 0; i < CG_SLICE_FUNCTIONS; i++) {
        cg_mov_imm64(c, RCX, janet_wrap_cfunction(cg_slice_function(i)).u64);
        cg_op_rr(c, CG_W | CG_CMP, RCX, RAX);
        cg_slow_if(c, &is_slice, CC_E);
    }
    cg_slow_if(c, &use_c, CC_ALWAYS);

    cg_slow_here(c, &is_slice);
    cg_load_arguments(c, &use_c, data, argc);
    cg_op_rm(c, CG_LEA, RCX, argc, -1);
    cg_cmp_imm(c, RCX, 2);
    cg_slow_if(c, &use_c, CC_A);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, data, CG_SLOT(0));
    cg_load_items(c, &use_c);

    cg_op_rr(c, CG_XOR, start, start);
    cg_op_rr(c, CG_MOV_STORE, length, end);
    cg_cmp_imm(c, argc, 2);
    size_t is_copy = cg_jump_start(c, CC_L);
    cg_load_half_range(c, &use_c, start, 1);
    cg_cmp_imm(c, argc, 3);
    size_t no_end = cg_jump_start(c, CC_L);
    cg_load_half_range(c, &use_c, end, 2);
    cg_jump_here(c, is_copy);
    cg_jump_here(c, no_end);

    /* The values and their count, as the stubs expect. They leave negative counts to C code. */
    cg_op_rx(c, CG_W | CG_LEA, R8, items, start, 3);
    cg_op_rr(c, CG_MOV_STORE, end, RCX);
    cg_op_rr(c, 0x29, start, RCX); /* sub count, start */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RSP, 0);
    cg_mov_imm64(c, RDX, janet_wrap_cfunction(cg_slice_function(CG_SLICE_FUNCTIONS - 1)).u64);
    cg_op_rr(c, CG_W | CG_CMP, RDX, RAX);
    size_t is_array = cg_jump_start(c, CC_E);
    cg_call_stub(c, CG_VM_FIELD(codegen_tuple));
    cg_slow_if(c, &use_c, CC_B);
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_TUPLE));
    size_t done = cg_jump_start(c, CC_ALWAYS);
    cg_jump_here(c, is_array);
    cg_call_stub(c, CG_VM_FIELD(codegen_array));
    cg_slow_if(c, &use_c, CC_B);
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_ARRAY));
    cg_jump_here(c, done);
    cg_native_stub_end(c, &use_c);
}

/* Call the C function in rax with the pushed arguments, as janet_fiber_cframe and
 * janet_fiber_popframe. Returns its value in rax. */
static void cg_stub_native(Codegen *c) {
    static const uint8_t save[] = { 0x50 };          /* push rax, which also aligns the machine stack */
    static const uint8_t restore[] = { 0x59, 0xC3 }; /* pop rcx, ret */
    const Reg top = RCX, args = RDX, argc = RDI, argv = RSI, next_top = R8, zero = R9;
    cg_emit_bytes(c, save, sizeof(save));
    size_t start = c->count;
    cg_op_rm(c, CG_MOVSXD_LOAD, top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_LEA, next_top, top, JANET_FRAME_SIZE);
    cg_op_rm(c, CG_CMP_LOAD, next_top, CG_FIBER, CG_FIELD(JanetFiber, capacity));
    size_t has_space = cg_jump_start(c, CC_LE);
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
    cg_op_rr(c, CG_MOV_STORE, next_top, RSI);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_fiber_grow);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RSP, 0);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), start);
    cg_jump_here(c, has_space);

    cg_op_rm(c, CG_MOVSXD_LOAD, args, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, argv, CG_FIBER, CG_FIELD(JanetFiber, data));
    cg_op_rx(c, CG_W | CG_LEA, argv, argv, args, 3);
    cg_op_rr(c, CG_MOV_STORE, top, argc);
    cg_op_rr(c, 0x29, args, argc); /* sub argc, args */
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOV_STORE, RCX, argv, CG_FRAME(prevframe));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, argv, CG_FRAME(pc));
    cg_mov_imm64(c, zero, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, argv, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_STORE, zero, argv, CG_FRAME(env));
    cg_op_rm(c, CG_MOV_STORE, zero, argv, CG_FRAME(flags));
    cg_op_rm(c, CG_MOV_STORE, args, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, next_top, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);

    /* The stack can have moved */
    cg_reload_stack(c);
    cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_op_rm(c, CG_MOV_LOAD, RDX, CG_STACK, CG_FRAME(prevframe));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stackstart));
    cg_op_rm(c, CG_MOV_STORE, RCX, CG_FIBER, CG_FIELD(JanetFiber, stacktop));
    cg_op_rm(c, CG_MOV_STORE, RDX, CG_FIBER, CG_FIELD(JanetFiber, frame));
    cg_reload_stack(c);
    cg_emit_bytes(c, restore, sizeof(restore));
}

/* JOP_RETURN outside of entrance frames, with the value in rax.
 *
 * Machine code that calls a function leaves the address after the call in codegen_returns, at an index that
 * only depends on where the frame of the callee is. Other calls can replace such an entry, but the
 * pc of the caller tells if it is the right one. This avoids looking up where to go on, which takes
 * many loads, and the processor can predict where ret goes from the matching call. */
static void cg_stub_return(Codegen *c) {
    const Reg entry = R8;
    SlowJumps look_up = { {0}, 0 };
    SlowJumps interpret = { {0}, 0 };
    cg_find_return_address(c, entry);
    cg_pop_frame(c);
    cg_reload_stack(c);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(pc));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RCX, entry, CG_FIELD(JanetReturnAddress, pc));
    cg_slow_if(c, &look_up, CC_NE);
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_PUSH, entry, CG_FIELD(JanetReturnAddress, address));
    cg_emit1(c, 0xC3); /* ret */
    cg_slow_here(c, &look_up);
    cg_finish_call(c, &interpret, 0);
    cg_slow_here(c, &interpret);
    cg_jump_to_stub(c, CG_VM_FIELD(codegen_exit));
}

/* Set up a block for the values of an array, table or closure, as janet_gcalloc_values.
 * Clobbers units, the size class. */
static void cg_track_values(Codegen *c, Reg data, Reg units) {
    cg_shift_imm(c, 0, CG_SHIFT_SHL, units, 4);
    cg_op_rm(c, CG_W | CG_ADD, units, CG_VM, CG_VM_FIELD(gc_pool_values));
    cg_shift_imm(c, 0, CG_SHIFT_SHL, units, JANET_MEM_CLASS_SHIFT - 4);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_OR, units);
    cg_emit4(c, JANET_GC_VALUES_MARK);
    cg_op_rm(c, CG_MOV_STORE, units, data, CG_FIELD(JanetGCValues, flags));
}

/* janet_gcfree_values for values from a list of free blocks */
static void cg_free_values(Codegen *c, Reg values, Reg list, Reg temp) {
    const int32_t head = (int32_t) sizeof(JanetGCValues), lists = CG_VM_FIELD(gc_free);
    cg_op_rm(c, CG_MOV_LOAD, list, values, CG_FIELD(JanetGCValues, flags) - head);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, list);
    cg_emit4(c, JANET_MEM_CLASSBITS);
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, values, CG_FIELD(JanetGCValues, flags) - head);
    cg_emit4(c, 0);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, list, JANET_MEM_CLASS_SHIFT - 4);
    cg_op_rm(c, CG_W | 0x29, list, CG_VM, CG_VM_FIELD(gc_pool_values)); /* sub */
    cg_shift_imm(c, 0, CG_SHIFT_SHR, list, 1);
    cg_op_rx(c, CG_W | CG_LEA, list, CG_VM, list, 0);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, temp, list, lists);
    cg_op_rm(c, CG_W | CG_MOV_STORE, temp, values, CG_FIELD(JanetGCObject, data.next) - head);
    cg_op_rm(c, CG_W | CG_LEA, temp, values, -head);
    cg_op_rm(c, CG_W | CG_MOV_STORE, temp, list, lists);
}

/* janet_fiber_detach_env for a frame whose variables closures have captured. Keeps rax,
 * rdx, rsi, rdi, r8, r9 and r10. */
static void cg_stub_detach(Codegen *c) {
    static const uint8_t save[] = { 0x50, 0x52, 0x56, 0x57 };          /* push rax, rdx, rsi, rdi */
    static const uint8_t restore[] = { 0x5F, 0x5E, 0x5A, 0x58, 0xC3 }; /* pop rdi, rsi, rdx, rax, ret */
    static const uint8_t save_more[] = { /* This also aligns the machine stack */
        0x41, 0x50, 0x41, 0x51, 0x41, 0x52 /* push r8, r9, r10 */
    };
    static const uint8_t restore_more[] = { 0x41, 0x5A, 0x41, 0x59, 0x41, 0x58 }; /* pop r10, r9, r8 */
    const int32_t head = (int32_t) sizeof(JanetGCValues);
    const Reg env = RCX, data = R11, size = RAX, units = RSI, lists = RDI;
    const Reg slot = RAX, captured = RDX, value = RSI, nil = RDI;
    SlowJumps use_c = { {0}, 0 };

    cg_emit_bytes(c, save, sizeof(save));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, env, CG_STACK, CG_FRAME(env));
    cg_cmp_mem_imm(c, env, CG_FIELD(JanetFuncEnv, offset), 0);
    cg_slow_if(c, &use_c, CC_LE);
    cg_op_rm(c, CG_MOV_LOAD, size, env, CG_FIELD(JanetFuncEnv, length));
    cg_op_rm(c, CG_LEA, RDX, size, -1);
    cg_cmp_imm(c, RDX, CG_ARRAY_MAX - 1);
    cg_slow_if(c, &use_c, CC_A);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, size, 3);
    cg_op_rm(c, CG_LEA, units, size, head + JANET_GC_POOL_UNIT - 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, units, 4);
    cg_op_rm(c, CG_W | CG_LEA, lists, CG_VM, CG_VM_FIELD(gc_free));
    cg_op_rx(c, CG_W | CG_MOV_LOAD, data, lists, units, 3);
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    cg_slow_if(c, &use_c, CC_E);

    /* Track the block, as janet_gcalloc_values */
    cg_op_rm(c, CG_W | CG_ADD, size, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, data, CG_FIELD(JanetGCObject, data.next));
    cg_op_rx(c, CG_W | CG_MOV_STORE, RDX, lists, units, 3);
    cg_op_rm(c, CG_ALU_IMM, CG_ALU_IMM_OR, env, CG_FIELD(JanetFuncEnv, gc.flags));
    cg_emit4(c, JANET_MEM_POOLED_VALUES);
    cg_track_values(c, data, units);

    cg_op_rm(c, CG_W | CG_LEA, data, data, head);
    cg_op_rm(c, CG_W | CG_MOV_STORE, data, env, CG_FIELD(JanetFuncEnv, as.values));
    cg_op_rm(c, CG_MOV_LOAD, slot, env, CG_FIELD(JanetFuncEnv, length));
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, env, CG_FIELD(JanetFuncEnv, offset));
    cg_emit4(c, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE_IMM, 0, CG_STACK, CG_FRAME(env));
    cg_emit4(c, 0);

    /* Everything is captured without a bitset, which has 32 bits per item */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_STACK, CG_FRAME(func));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, RCX, CG_FIELD(JanetFunction, def));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, RCX, CG_FIELD(JanetFuncDef, closure_bitset));
    cg_mov_imm64(c, captured, UINT32_MAX);
    cg_op_rr(c, CG_W | CG_TEST, RCX, RCX);
    size_t no_bitset = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_MOV_LOAD, captured, RCX, 0);
    cg_jump_here(c, no_bitset);
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    size_t loop = c->count;
    cg_op_rm(c, CG_LEA, slot, slot, -1);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, value, CG_STACK, slot, 3);
    cg_op_rr(c, CG_BT, slot, captured);
    cg_op_rr(c, CG_W | CG_CMOVAE_LOAD, value, nil);
    cg_op_rx(c, CG_W | CG_MOV_STORE, value, data, slot, 3);
    cg_op_rr(c, CG_TEST, slot, slot);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    size_t done = c->count;
    cg_emit_bytes(c, restore, sizeof(restore));

    cg_slow_here(c, &use_c);
    cg_emit_bytes(c, save_more, sizeof(save_more));
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_fiber_detach_env);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_emit_bytes(c, restore_more, sizeof(restore_more));
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), done);
}

/* janet_hash for a tuple */
static void cg_hash_tuple(Codegen *c, Reg hash, Reg pointer) {
    cg_op_rm(c, CG_MOV_LOAD, hash, pointer, CG_TUPLE_FIELD(gc.flags));
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, hash);
    cg_emit4(c, JANET_TUPLE_FLAG_BRACKETCTOR);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, hash, 16);
    cg_op_rm(c, CG_ADD_LOAD, hash, pointer, CG_TUPLE_FIELD(hash));
}

/* How to compare keys */
typedef enum {
    MATCH_BITS,  /* Equal keys have the same bits */
    MATCH_ZERO,  /* For 0 and -0. The hash is always 0. */
    MATCH_STRING, /* Strings with the pointer in rdx */
    MATCH_TUPLE   /* Tuples with the pointer in rdx */
} MatchKind;

/* The registers for comparing contents */
static void cg_match_save(Codegen *c) {
    static const uint8_t save[] = { 0x53, 0x55, 0x41, 0x54, 0x41, 0x57 }; /* push rbx, rbp, r12, r15 */
    cg_emit_bytes(c, save, sizeof(save));
}

static void cg_match_restore(Codegen *c, MatchKind match) {
    static const uint8_t restore[] = { 0x41, 0x5F, 0x41, 0x5C, 0x5D, 0x5B }; /* pop r15, r12, rbp, rbx */
    if (match >= MATCH_STRING) cg_emit_bytes(c, restore, sizeof(restore));
}

/* Return from a stub. The carry flag tells the caller to use C code. */
static void cg_find_return(Codegen *c, MatchKind match, int use_c) {
    cg_match_restore(c, match);
    cg_emit1(c, use_c ? 0xF9 : 0xF8); /* stc or clc */
    cg_emit1(c, 0xC3); /* ret */
}

/* Jump to equal if the string in entry has the same contents as the one that
 * starts 8 bytes after r12, given the hash in edi. */
static void cg_match_string(Codegen *c, SlowJumps *equal, Reg entry) {
    SlowJumps differ = { {0}, 0 };
    const Reg other = RBX, left = RBP, temp = R15;
    cg_op_rm(c, CG_W | CG_MOV_LOAD, other, entry, CG_FIELD(JanetKV, key));
    cg_split_pointer(c, other, temp);
    cg_cmp_imm(c, temp, CG_TAG(JANET_STRING));
    cg_slow_if(c, &differ, CC_NE);
    cg_op_rm(c, CG_CMP_LOAD, RDI, other, CG_STRING_FIELD(hash));
    cg_slow_if(c, &differ, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, left, R12, CG_STRING_FIELD(length) + 8);
    cg_op_rm(c, CG_CMP_LOAD, left, other, CG_STRING_FIELD(length));
    cg_slow_if(c, &differ, CC_NE);

    /* Compare 8 bytes at a time from the end. The last ones may include the
     * length and hash in front of the contents, which are known to be equal. */
    cg_op_rm(c, CG_W | CG_LEA, other, other, -8);
    size_t loop = c->count;
    cg_op_rr(c, CG_TEST, left, left);
    cg_slow_if(c, equal, CC_LE);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, temp, R12, left, 0);
    cg_op_rx(c, CG_W | CG_CMP_LOAD, temp, other, left, 0);
    cg_slow_if(c, &differ, CC_NE);
    cg_op_rm(c, CG_LEA, left, left, -8);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), loop);
    cg_slow_here(c, &differ);
}

/* Jump to equal if entry has a tuple with the same values as the one in r12. Only compares
 * bits, so C code has to look at any other tuple with the same hash. */
static void cg_match_tuple(Codegen *c, SlowJumps *equal, SlowJumps *use_c, Reg entry) {
    SlowJumps differ = { {0}, 0 };
    const Reg other = RBX, left = RBP, temp = R15;
    cg_op_rm(c, CG_W | CG_MOV_LOAD, other, entry, CG_FIELD(JanetKV, key));
    cg_split_pointer(c, other, temp);
    cg_cmp_imm(c, temp, CG_TAG(JANET_TUPLE));
    cg_slow_if(c, &differ, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, temp, R12, CG_TUPLE_FIELD(hash));
    cg_op_rm(c, CG_CMP_LOAD, temp, other, CG_TUPLE_FIELD(hash));
    cg_slow_if(c, &differ, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, left, R12, CG_TUPLE_LENGTH);
    cg_op_rm(c, CG_CMP_LOAD, left, other, CG_TUPLE_LENGTH);
    cg_slow_if(c, &differ, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, temp, R12, CG_TUPLE_FIELD(gc.flags));
    cg_op_rm(c, CG_XOR_LOAD, temp, other, CG_TUPLE_FIELD(gc.flags));
    cg_op_rr(c, CG_TEST_IMM, 0, temp);
    cg_emit4(c, JANET_TUPLE_FLAG_BRACKETCTOR);
    cg_slow_if(c, &differ, CC_NE);

    size_t loop = c->count;
    cg_op_rr(c, CG_TEST, left, left);
    cg_slow_if(c, equal, CC_E);
    cg_op_rm(c, CG_LEA, left, left, -1);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, temp, R12, left, 3);
    cg_op_rx(c, CG_W | CG_CMP_LOAD, temp, other, left, 3);
    cg_slow_if(c, use_c, CC_NE);
    /* NaN does not equal itself, whatever its sign is */
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, temp, 47);
    cg_op_rr(c, CG_MOVZX_LOAD16, temp, temp);
    cg_cmp_imm(c, temp, CG_TAG(JANET_NUMBER) & 0xFFFF);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    cg_slow_if(c, use_c, CC_ALWAYS);
    cg_slow_here(c, &differ);
}

/* Return the first key after the entry in rdx, up to the end in r8 */
static void cg_find_next(Codegen *c, MatchKind match) {
    const Reg nil = RAX, entry = RDX, end = R8;
    size_t loop = c->count;
    cg_op_rm(c, CG_W | CG_LEA, entry, entry, sizeof(JanetKV));
    cg_op_rr(c, CG_W | CG_CMP, end, entry);
    size_t none = cg_jump_start(c, CC_AE);
    cg_op_rm(c, CG_W | CG_CMP, nil, entry, CG_FIELD(JanetKV, key));
    cg_jump_patch(c, cg_jump_start(c, CC_E), loop);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, entry, CG_FIELD(JanetKV, key));
    cg_jump_here(c, none);
    cg_find_return(c, match, 0);
}

/* Search for the key in rsi with its hash in edi, as janet_dict_find, and then
 * return from the stub. */
static void cg_find_key(Codegen *c, FindKind kind, MatchKind match) {
    SlowJumps use_c = { {0}, 0 };
    SlowJumps missing = { {0}, 0 };
    SlowJumps found = { {0}, 0 };
    SlowJumps grow = { {0}, 0 };
    const Reg nil = RAX, table = RCX, entry = RDX, key = RSI, hash = RDI, end = R8, start = R9;
    const Reg proto = R10, depth = R11; /* cg_finds_value */
    const Reg value = R11;              /* FIND_PUT */

    if (match >= MATCH_STRING) cg_match_save(c);
    if (match == MATCH_STRING) cg_op_rm(c, CG_W | CG_LEA, R12, RDX, -8);
    if (match == MATCH_TUPLE) cg_op_rr(c, CG_W | CG_MOV_STORE, RDX, R12);
    if (cg_finds_value(kind)) cg_mov_imm64(c, depth, JANET_MAX_PROTO_DEPTH);
    size_t next_proto = c->count;
    cg_load_entries(c, kind);
    if (kind == FIND_PUT) {
        cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, table);
        cg_op_rm(c, CG_TEST_IMM, 0, table, CG_FIELD(JanetTable, gc.flags));
        cg_emit4(c, JANET_MEM_UNCHANGED);
        cg_slow_if(c, &use_c, CC_NE);
    }

    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    cg_op_rr(c, CG_TEST, R8, R8);
    cg_slow_if(c, cg_finds_value(kind) ? &missing : kind == FIND_PUT ? &grow : &use_c, CC_E);
    if (match == MATCH_ZERO) {
        cg_op_rr(c, CG_W | CG_MOV_STORE, start, entry);
    } else {
        cg_op_rm(c, CG_LEA, entry, R8, -1);
        cg_op_rr(c, CG_AND, hash, entry);
        cg_op_rx(c, CG_W | CG_LEA, entry, entry, entry, 0);
        cg_op_rx(c, CG_W | CG_LEA, entry, start, entry, 3);
    }
    cg_load_end(c);

    /* Unused entries have a nil key, and a value of false if they were deleted.
     * The search only ends at an entry that was never in use. */
    size_t probe = c->count;
    cg_op_rm(c, CG_W | CG_CMP, key, entry, CG_FIELD(JanetKV, key));
    cg_slow_if(c, &found, CC_E);
    cg_op_rm(c, CG_W | CG_CMP, nil, entry, CG_FIELD(JanetKV, key));
    size_t used = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_W | CG_CMP, nil, entry, CG_FIELD(JanetKV, value));
    cg_slow_if(c, &missing, CC_E);
    size_t deleted = cg_jump_start(c, CC_ALWAYS);
    cg_jump_here(c, used);
    if (match == MATCH_ZERO) {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RDI, entry, CG_FIELD(JanetKV, key));
        cg_op_rx(c, CG_W | CG_LEA, RDI, RDI, RDI, 0); /* drops the sign */
        cg_op_rr(c, CG_W | CG_TEST, RDI, RDI);
        cg_slow_if(c, &found, CC_E);
    } else if (match == MATCH_STRING) {
        cg_match_string(c, &found, entry);
    } else if (match == MATCH_TUPLE) {
        cg_match_tuple(c, &found, &use_c, entry);
    }
    cg_jump_here(c, deleted);
    cg_op_rm(c, CG_W | CG_LEA, entry, entry, sizeof(JanetKV));
    cg_op_rr(c, CG_W | CG_CMP, end, entry);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), probe);

    /* Go on from the start, but only once in case that everything is in use */
    cg_op_rr(c, CG_W | CG_TEST, start, start);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rr(c, CG_W | CG_MOV_STORE, start, entry);
    cg_mov_imm64(c, start, 0);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), probe);

    cg_slow_here(c, &missing);
    if (cg_finds_value(kind)) {
        cg_op_rr(c, CG_W | CG_TEST, proto, proto);
        size_t no_proto = cg_jump_start(c, CC_E);
        cg_op_rm(c, CG_LEA, depth, depth, -1);
        cg_op_rr(c, CG_TEST, depth, depth);
        size_t too_deep = cg_jump_start(c, CC_E);
        cg_op_rr(c, CG_W | CG_MOV_STORE, proto, RAX);
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), next_proto);
        cg_jump_here(c, no_proto);
        cg_jump_here(c, too_deep);
        cg_find_return(c, match, 0); /* nil is in rax */
        cg_slow_here(c, &found);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, entry, CG_FIELD(JanetKV, value));
        cg_find_return(c, match, 0);
    } else if (kind == FIND_NEXT) {
        cg_slow_here(c, &found);
        cg_find_next(c, match);
    } else {
        /* As janet_table_put for a new key */
        const Reg temp = R8;
        cg_op_rr(c, CG_W | CG_CMP, nil, value);
        size_t nothing = cg_jump_start(c, CC_E);
        cg_op_rm(c, CG_MOV_LOAD, temp, table, CG_FIELD(JanetTable, count));
        cg_op_rm(c, CG_ADD_LOAD, temp, table, CG_FIELD(JanetTable, deleted));
        cg_op_rx(c, CG_W | CG_LEA, temp, temp, temp, 0);
        cg_op_rm(c, CG_W | CG_LEA, temp, temp, 2);
        cg_op_rm(c, CG_CMP_LOAD, temp, table, CG_FIELD(JanetTable, capacity));
        cg_slow_if(c, &grow, CC_G);
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, table, CG_FIELD(JanetTable, count));
        cg_op_rm(c, CG_W | CG_MOV_STORE, key, entry, CG_FIELD(JanetKV, key));
        size_t store = c->count;
        cg_op_rm(c, CG_W | CG_MOV_STORE, value, entry, CG_FIELD(JanetKV, value));
        cg_jump_here(c, nothing);
        cg_find_return(c, match, 0);

        /* Replace the value, or remove the key as janet_table_remove */
        cg_slow_here(c, &found);
        cg_op_rr(c, CG_W | CG_CMP, nil, value);
        cg_jump_patch(c, cg_jump_start(c, CC_NE), store);
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_DEC, table, CG_FIELD(JanetTable, count));
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, table, CG_FIELD(JanetTable, deleted));
        cg_op_rm(c, CG_W | CG_MOV_STORE, nil, entry, CG_FIELD(JanetKV, key));
        cg_mov_imm64(c, value, janet_wrap_false().u64);
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), store);

        cg_slow_here(c, &grow);
        cg_match_restore(c, match);
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_grow_table));
    }

    cg_slow_here(c, &use_c);
    cg_find_return(c, match, 1);
}

/* Load the bytes of a string, symbol, keyword or buffer with its pointer and tag
 * in rax and rcx to rax, and its length to edx. */
static void cg_load_bytes(Codegen *c, SlowJumps *other) {
    static const JanetType strings[] = { JANET_STRING, JANET_KEYWORD, JANET_SYMBOL };
    SlowJumps is_string = { {0}, 0 };
    for (size_t i = 0; i < sizeof(strings) / sizeof(strings[0]); i++) {
        cg_cmp_imm(c, RCX, CG_TAG(strings[i]));
        cg_slow_if(c, &is_string, CC_E);
    }
    cg_cmp_imm(c, RCX, CG_TAG(JANET_BUFFER));
    cg_slow_if(c, other, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_FIELD(JanetBuffer, count));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetBuffer, data));
    size_t done = cg_jump_start(c, CC_ALWAYS);
    cg_slow_here(c, &is_string);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_STRING_FIELD(length));
    cg_jump_here(c, done);
}

/* The part of cg_stub_find for everything besides tables and structs */
static void cg_find_other(Codegen *c, FindKind kind) {
    SlowJumps not_bytes = { {0}, 0 };
    SlowJumps none = { {0}, 0 };
    SlowJumps use_c = { {0}, 0 };
    const Reg length = RDX, index = RCX, key = RSI;
    if (kind == FIND_PUT) {
        cg_find_return(c, MATCH_BITS, 1);
        return;
    }

    cg_load_bytes(c, &not_bytes);
    cg_op_rr(c, CG_MOVQ_XMM_REG, 0, key);
    if (kind == FIND_NEXT) {
        cg_mov_imm64(c, RDI, janet_wrap_nil().u64);
        cg_mov_imm64(c, index, 0);
        cg_op_rr(c, CG_W | CG_CMP, RDI, key);
        size_t first = cg_jump_start(c, CC_E);
        cg_convert_int(c, &none, index, 0);
        cg_op_rm(c, CG_LEA, index, index, 1);
        cg_jump_here(c, first);
    } else {
        cg_convert_int(c, &none, index, 0);
    }
    cg_op_rr(c, CG_CMP, length, index);
    cg_slow_if(c, &none, CC_AE); /* unsigned, so includes negative indices */
    if (kind != FIND_NEXT) cg_op_rx(c, CG_MOVZX_LOAD8, index, RAX, index, 0);
    cg_int_to_xmm(c, 0, index);
    cg_op_rr(c, CG_MOVQ_REG_XMM, 0, RAX);
    cg_find_return(c, MATCH_BITS, 0);

    if (cg_finds_value(kind)) {
        /* The last value of a fiber, for loops over all of them */
        cg_slow_here(c, &not_bytes);
        not_bytes.count = 0;
        cg_cmp_imm(c, RCX, CG_TAG(JANET_FIBER));
        size_t not_fiber = cg_jump_start(c, CC_NE);
        cg_op_rr(c, CG_W | CG_TEST, key, key);
        size_t not_zero = cg_jump_start(c, CC_NE);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetFiber, last_value));
        cg_find_return(c, MATCH_BITS, 0);
        cg_jump_here(c, not_fiber);
        cg_jump_here(c, not_zero);
        cg_slow_if(c, &not_bytes, CC_ALWAYS);
    }

    if (kind != FIND_IN) {
        cg_slow_here(c, &none);
        if (kind == FIND_GET) {
            size_t return_nil = cg_jump_start(c, CC_ALWAYS);
            cg_slow_here(c, &not_bytes);
            cg_cmp_imm(c, RCX, CG_TAG(JANET_ABSTRACT));
            cg_slow_if(c, &use_c, CC_E);
            cg_cmp_imm(c, RCX, CG_TAG(JANET_FIBER));
            cg_slow_if(c, &use_c, CC_E);
            cg_jump_here(c, return_nil);
        }
        cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
        cg_find_return(c, MATCH_BITS, 0);
    } else {
        cg_slow_here(c, &none);
    }
    if (kind != FIND_GET) cg_slow_here(c, &not_bytes);
    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* The most tuples in each other that machine code compares */
#define CG_COMPARE_DEPTH 64

/* Compare rax and rdx as janet_compare, and return a negative number, 0 or a positive
 * number in eax. Sets the carry flag if C code has to do it: for two numbers, for
 * structs, abstract values and tuples that are too deep. Clobbers xmm0 and xmm1. */
static void cg_stub_compare(Codegen *c) {
    static const uint8_t enter[] = { 0x55, 0x48, 0x89, 0xE5 };               /* push rbp; mov rbp, rsp */
    static const uint8_t leave[] = { 0xC9, 0xF8, 0xC3 };                     /* leave, clc, ret */
    static const uint8_t leave_to_c[] = { 0xC9, 0xF9, 0xC3 };                /* leave, stc, ret */
    static const uint8_t save[] = { 0x41, 0x50, 0x41, 0x51, 0x41, 0x52 };    /* push r8, r9, r10 */
    static const uint8_t restore[] = { 0x41, 0x5A, 0x41, 0x59, 0x41, 0x58 }; /* pop r10, r9, r8 */
    const Reg x = RAX, y = RDX;
    const Reg tuple_x = R8, tuple_y = R9, index = R10; /* The innermost tuples and their next index */
    const Reg tag_x = RCX, tag_y = RSI;
    SlowJumps use_c = { {0}, 0 };
    SlowJumps less = { {0}, 0 };
    SlowJumps greater = { {0}, 0 };
    SlowJumps equal = { {0}, 0 };
    cg_emit_bytes(c, enter, sizeof(enter));

    size_t start = c->count;
    cg_op_rr(c, CG_W | CG_MOV_STORE, x, tag_x);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, tag_x, 47);
    cg_op_rr(c, CG_W | CG_MOV_STORE, y, tag_y);
    cg_shift_imm(c, CG_W, CG_SHIFT_SAR, tag_y, 47);
    cg_cmp_imm(c, tag_x, CG_TAG(JANET_NUMBER));
    size_t is_number = cg_jump_start(c, CC_BE);
    cg_op_rr(c, CG_CMP, tag_y, tag_x);
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &greater, CC_A); /* The tags of numbers are the lowest */
    cg_cmp_imm(c, tag_x, CG_TAG(JANET_TUPLE));
    size_t is_tuple = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_LEA, tag_y, tag_x, -CG_TAG(JANET_STRING));
    cg_cmp_imm(c, tag_y, JANET_KEYWORD - JANET_STRING);
    size_t is_string = cg_jump_start(c, CC_BE);
    cg_cmp_imm(c, tag_x, CG_TAG(JANET_STRUCT));
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rr(c, CG_W | CG_CMP, y, x);
    cg_slow_if(c, &equal, CC_E);
    cg_cmp_imm(c, tag_x, CG_TAG(JANET_ABSTRACT));
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rr(c, CG_W | CG_CMP, y, x);
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &greater, CC_ALWAYS);

    cg_jump_here(c, is_number);
    cg_cmp_imm(c, tag_y, CG_TAG(JANET_NUMBER));
    cg_slow_if(c, &less, CC_A);
    /* Two numbers outside of tuples have other rules for NaN */
    cg_op_rr(c, CG_W | CG_CMP, RBP, RSP);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rr(c, CG_MOVQ_XMM_REG, 0, x);
    cg_op_rr(c, CG_MOVQ_XMM_REG, 1, y);
    cg_op_rr(c, CG_UCOMISD, 0, 1);
    cg_slow_if(c, &greater, CC_P);
    cg_slow_if(c, &greater, CC_A);
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &equal, CC_ALWAYS);

    /* Strings, symbols and keywords. Reading 8 bytes at once can go beyond the end, but
     * strings start at a multiple of 8, so this never gets to another page. */
    cg_jump_here(c, is_string);
    const Reg length = RCX, offset = R11, left = RSI, right = RDI;
    cg_split_pointer(c, x, length);
    cg_split_pointer(c, y, length);
    cg_op_rr(c, CG_W | CG_CMP, y, x);
    cg_slow_if(c, &equal, CC_E);
    cg_op_rm(c, CG_MOV_LOAD, length, x, CG_STRING_FIELD(length));
    cg_op_rm(c, CG_CMP_LOAD, length, y, CG_STRING_FIELD(length));
    cg_op_rm(c, CG_CMOVAE_LOAD, length, y, CG_STRING_FIELD(length));
    cg_op_rr(c, CG_XOR, offset, offset);
    size_t loop = c->count;
    cg_op_rr(c, CG_CMP, length, offset);
    size_t is_prefix = cg_jump_start(c, CC_AE);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, left, x, offset, 0);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, right, y, offset, 0);
    cg_op_rm(c, CG_LEA, offset, offset, 8);
    cg_op_rr(c, CG_W | CG_XOR, left, right);
    cg_jump_patch(c, cg_jump_start(c, CC_E), loop);
    cg_op_rr(c, CG_W | CG_BSF, right, right);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, right, 3);
    cg_op_rx(c, CG_LEA, offset, offset, right, 0);
    cg_op_rm(c, CG_LEA, offset, offset, -8);
    cg_op_rr(c, CG_CMP, length, offset);
    size_t is_prefix_too = cg_jump_start(c, CC_AE);
    cg_op_rx(c, CG_MOVZX_LOAD8, left, x, offset, 0);
    cg_op_rx(c, CG_MOVZX_LOAD8, right, y, offset, 0);
    cg_op_rr(c, CG_CMP, right, left);
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &greater, CC_ALWAYS);
    cg_jump_here(c, is_prefix);
    cg_jump_here(c, is_prefix_too);
    cg_op_rm(c, CG_MOV_LOAD, length, x, CG_STRING_FIELD(length));
    cg_op_rm(c, CG_CMP_LOAD, length, y, CG_STRING_FIELD(length));
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &greater, CC_A);

    /* Go on with the next items */
    cg_slow_here(c, &equal);
    size_t next = c->count;
    cg_op_rr(c, CG_W | CG_CMP, RBP, RSP);
    size_t is_done = cg_jump_start(c, CC_E);
    size_t next_index = c->count;
    cg_op_rm(c, CG_CMP_LOAD, index, tuple_x, CG_TUPLE_LENGTH);
    size_t is_end = cg_jump_start(c, CC_GE);
    cg_op_rm(c, CG_CMP_LOAD, index, tuple_y, CG_TUPLE_LENGTH);
    size_t is_other_end = cg_jump_start(c, CC_GE);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, x, tuple_x, index, 3);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, y, tuple_y, index, 3);
    cg_op_rm(c, CG_LEA, index, index, 1);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), start);
    cg_jump_here(c, is_end);
    cg_jump_here(c, is_other_end);
    cg_op_rm(c, CG_MOV_LOAD, RCX, tuple_x, CG_TUPLE_LENGTH);
    cg_op_rm(c, CG_CMP_LOAD, RCX, tuple_y, CG_TUPLE_LENGTH);
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &greater, CC_A);
    cg_emit_bytes(c, restore, sizeof(restore));
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), next);

    /* Even the same tuple can differ from itself because of NaN */
    cg_jump_here(c, is_tuple);
    cg_split_pointer(c, x, RCX);
    cg_split_pointer(c, y, RCX);
    cg_op_rm(c, CG_MOV_LOAD, RCX, x, CG_TUPLE_FIELD(gc.flags));
    cg_op_rm(c, CG_MOV_LOAD, RSI, y, CG_TUPLE_FIELD(gc.flags));
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, RCX);
    cg_emit4(c, JANET_TUPLE_FLAG_BRACKETCTOR);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, RSI);
    cg_emit4(c, JANET_TUPLE_FLAG_BRACKETCTOR);
    cg_op_rr(c, CG_CMP, RSI, RCX);
    cg_slow_if(c, &less, CC_B);
    cg_slow_if(c, &greater, CC_A);
    cg_op_rm(c, CG_W | CG_LEA, RCX, RSP, CG_COMPARE_DEPTH * (int32_t) sizeof(save) / 2 * 8);
    cg_op_rr(c, CG_W | CG_CMP, RBP, RCX);
    cg_slow_if(c, &use_c, CC_BE);
    cg_emit_bytes(c, save, sizeof(save));
    cg_op_rr(c, CG_W | CG_MOV_STORE, x, tuple_x);
    cg_op_rr(c, CG_W | CG_MOV_STORE, y, tuple_y);
    cg_op_rr(c, CG_XOR, index, index);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), next_index);

    cg_jump_here(c, is_done);
    cg_op_rr(c, CG_XOR, RAX, RAX);
    cg_emit_bytes(c, leave, sizeof(leave));
    cg_slow_here(c, &less);
    cg_mov_imm64(c, RAX, UINT32_MAX);
    cg_emit_bytes(c, leave, sizeof(leave));
    cg_slow_here(c, &greater);
    cg_mov_imm64(c, RAX, 1);
    cg_emit_bytes(c, leave, sizeof(leave));
    cg_slow_here(c, &use_c);
    cg_emit_bytes(c, leave_to_c, sizeof(leave_to_c));
}

/* Load the length of the value with its pointer and tag in rax and rcx to edx,
 * except for arrays and tuples. Called like cg_stub_find. */
static void cg_stub_length(Codegen *c) {
    SlowJumps not_bytes = { {0}, 0 };
    cg_cmp_imm(c, RCX, CG_TAG(JANET_TABLE));
    size_t not_table = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_FIELD(JanetTable, count));
    cg_find_return(c, MATCH_BITS, 0);
    cg_jump_here(c, not_table);
    cg_cmp_imm(c, RCX, CG_TAG(JANET_STRUCT));
    size_t not_struct = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, RDX, RAX, CG_STRUCT_FIELD(length));
    cg_find_return(c, MATCH_BITS, 0);
    cg_jump_here(c, not_struct);
    cg_load_bytes(c, &not_bytes);
    cg_find_return(c, MATCH_BITS, 0);
    cg_slow_here(c, &not_bytes);
    cg_find_return(c, MATCH_BITS, 1);
}

/* Handle a key of the value with its pointer and tag in rax and rcx.
 * This is a normal call, with the key in rsi and the result in rax. Sets the
 * carry flag, without any change, if C code needs to handle the case instead:
 * errors, abstract types and fibers, keys that need code of their own to compare,
 * and tables without space for a new key. Keeps all registers that hold numbers in specialized code. */
static void cg_stub_find(Codegen *c, FindKind kind) {
    static const JanetType needs_c[] = { JANET_STRUCT, JANET_ABSTRACT };
    SlowJumps use_c = { {0}, 0 };
    const Reg key = RSI, pointer = RDX, tag = RDI;

    cg_cmp_imm(c, RCX, CG_TAG(JANET_TABLE));
    size_t is_table = cg_jump_start(c, CC_E);
    size_t is_struct = 0;
    if (kind != FIND_PUT) {
        cg_cmp_imm(c, RCX, CG_TAG(JANET_STRUCT));
        is_struct = cg_jump_start(c, CC_E);
    }
    cg_find_other(c, kind);
    if (kind != FIND_PUT) cg_jump_here(c, is_struct);
    cg_jump_here(c, is_table);

    cg_mov_imm64(c, RDI, janet_wrap_nil().u64);
    cg_op_rr(c, CG_W | CG_CMP, RDI, key);
    size_t not_nil = cg_jump_start(c, CC_NE);
    if (kind == FIND_NEXT) {
        cg_load_entries(c, kind);
        cg_load_end(c);
        cg_op_rm(c, CG_W | CG_LEA, RDX, R9, -(int32_t) sizeof(JanetKV));
        cg_op_rr(c, CG_W | CG_MOV_STORE, RDI, RAX);
        cg_find_next(c, MATCH_BITS);
    } else {
        /* Never in use */
        cg_op_rr(c, CG_W | CG_MOV_STORE, RDI, RAX);
        cg_find_return(c, MATCH_BITS, 0);
    }
    cg_jump_here(c, not_nil);

    /* Numbers */
    cg_op_rr(c, CG_MOVQ_XMM_REG, 0, key);
    cg_op_rr(c, CG_UCOMISD, 0, 0);
    size_t not_number = cg_jump_start(c, CC_P);
    cg_op_rx(c, CG_W | CG_LEA, RDX, key, key, 0);
    cg_op_rr(c, CG_W | CG_TEST, RDX, RDX);
    size_t is_zero = cg_jump_start(c, CC_E);
    size_t hash_bits = c->count;
    cg_hash_bits(c);
    size_t find_bits = c->count;
    cg_find_key(c, kind, MATCH_BITS);
    cg_jump_here(c, is_zero);
    cg_find_key(c, kind, MATCH_ZERO);

    cg_jump_here(c, not_number);
    cg_op_rr(c, CG_W | CG_MOV_STORE, key, pointer);
    cg_split_pointer(c, pointer, tag);
    cg_cmp_imm(c, tag, CG_TAG(JANET_KEYWORD));
    size_t is_keyword = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_SYMBOL));
    size_t not_symbol = cg_jump_start(c, CC_NE);
    cg_jump_here(c, is_keyword);
    cg_op_rm(c, CG_MOV_LOAD, RDI, pointer, CG_STRING_FIELD(hash));
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), find_bits);
    cg_jump_here(c, not_symbol);
    cg_cmp_imm(c, tag, CG_TAG(JANET_STRING));
    size_t is_string = cg_jump_start(c, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_TUPLE));
    size_t is_tuple = cg_jump_start(c, CC_E);

    for (size_t i = 0; i < sizeof(needs_c) / sizeof(needs_c[0]); i++) {
        cg_cmp_imm(c, tag, CG_TAG(needs_c[i]));
        cg_slow_if(c, &use_c, CC_E);
    }
    if (kind == FIND_PUT) {
        /* NaN is ignored. All types besides numbers have a higher tag. */
        cg_cmp_imm(c, tag, CG_TAG(JANET_NUMBER));
        size_t is_valid = cg_jump_start(c, CC_A);
        cg_find_return(c, MATCH_BITS, 0);
        cg_jump_here(c, is_valid);
    }
    cg_cmp_imm(c, tag, CG_TAG(JANET_BOOLEAN));
    cg_jump_patch(c, cg_jump_start(c, CC_NE), hash_bits); /* addresses */
    cg_op_rr(c, CG_MOV_STORE, key, tag);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, tag);
    cg_emit4(c, 1);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), find_bits);

    cg_jump_here(c, is_string);
    cg_op_rm(c, CG_MOV_LOAD, RDI, pointer, CG_STRING_FIELD(hash));
    cg_find_key(c, kind, MATCH_STRING);

    cg_jump_here(c, is_tuple);
    cg_hash_tuple(c, RDI, pointer);
    cg_find_key(c, kind, MATCH_TUPLE);

    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* Load janet_hash of the value in rsi to rdi. Clobbers rax and rdx. */
static void cg_hash_value(Codegen *c, SlowJumps *use_c) {
    const Reg value = RSI, hash = RDI, tag = RAX, pointer = RDX;
    SlowJumps done = { {0}, 0 };
    cg_op_rr(c, CG_MOVQ_XMM_REG, 0, value);
    cg_op_rr(c, CG_UCOMISD, 0, 0);
    size_t not_number = cg_jump_start(c, CC_P);
    cg_op_rr(c, CG_XORPS, 1, 1);
    cg_op_rr(c, CG_ADDSD, 0, 1); /* -0 has the hash of 0 */
    cg_op_rr(c, CG_MOVQ_REG_XMM, 0, value);
    size_t hash_bits = c->count;
    cg_hash_bits(c);
    cg_slow_if(c, &done, CC_ALWAYS);

    cg_jump_here(c, not_number);
    cg_op_rr(c, CG_W | CG_MOV_STORE, value, pointer);
    cg_split_pointer(c, pointer, tag);
    cg_op_rm(c, CG_LEA, hash, tag, -CG_TAG(JANET_STRING));
    cg_cmp_imm(c, hash, CG_TAG(JANET_KEYWORD) - CG_TAG(JANET_STRING));
    size_t not_string = cg_jump_start(c, CC_A);
    cg_op_rm(c, CG_MOV_LOAD, hash, pointer, CG_STRING_FIELD(hash));
    cg_slow_if(c, &done, CC_ALWAYS);

    cg_jump_here(c, not_string);
    cg_cmp_imm(c, tag, CG_TAG(JANET_TUPLE));
    size_t not_tuple = cg_jump_start(c, CC_NE);
    cg_hash_tuple(c, hash, pointer);
    cg_slow_if(c, &done, CC_ALWAYS);

    cg_jump_here(c, not_tuple);
    cg_cmp_imm(c, tag, CG_TAG(JANET_STRUCT));
    size_t not_struct = cg_jump_start(c, CC_NE);
    cg_op_rm(c, CG_MOV_LOAD, hash, pointer, CG_STRUCT_FIELD(hash));
    cg_slow_if(c, &done, CC_ALWAYS);

    cg_jump_here(c, not_struct);
    cg_op_rr(c, CG_XOR, hash, hash);
    cg_cmp_imm(c, tag, CG_TAG(JANET_NIL));
    cg_slow_if(c, &done, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_NUMBER)); /* NaN */
    cg_slow_if(c, use_c, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_ABSTRACT));
    cg_slow_if(c, use_c, CC_E);
    cg_cmp_imm(c, tag, CG_TAG(JANET_BOOLEAN));
    cg_jump_patch(c, cg_jump_start(c, CC_NE), hash_bits); /* addresses */
    cg_op_rr(c, CG_MOV_STORE, value, hash);
    cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_AND, hash);
    cg_emit4(c, 1);
    cg_slow_here(c, &done);
}

/* cg_hash_value as a normal call. Sets the carry flag if C code needs to do it. */
static void cg_stub_hash(Codegen *c) {
    SlowJumps use_c = { {0}, 0 };
    cg_hash_value(c, &use_c);
    cg_find_return(c, MATCH_BITS, 0);
    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* Make space for one more value in the array in rax, whose count and capacity are in rcx,
 * as janet_array_ensure. Keeps both. Called like cg_stub_find. */
static void cg_stub_grow_array(Codegen *c) {
    const int32_t head = (int32_t) sizeof(JanetGCValues);
    const Reg array = RAX, count = RCX, capacity = RDX, collection = RDI;
    const Reg units = R8, old = R9, data = R10, lists = R11, temp = RSI;
    SlowJumps use_c = { {0}, 0 };

    cg_cmp_imm(c, count, CG_ARRAY_MAX / 2 - 1);
    cg_slow_if(c, &use_c, CC_A);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, old, array, CG_FIELD(JanetArray, data));
    cg_op_rr(c, CG_W | CG_TEST, old, old);
    size_t no_values = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_TEST_IMM, 0, array, CG_FIELD(JanetArray, gc.flags));
    cg_emit4(c, JANET_MEM_POOLED_VALUES);
    cg_slow_if(c, &use_c, CC_E);
    cg_jump_here(c, no_values);

    /* C code collects garbage after this instruction if it is time to */
    cg_op_rm(c, CG_LEA, collection, count, 2);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, collection, 3);
    cg_op_rm(c, CG_W | CG_ADD_LOAD, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, collection, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_slow_if(c, &use_c, CC_AE);

    cg_op_rx(c, CG_W | CG_LEA, capacity, count, count, 0);
    cg_op_rm(c, CG_LEA, capacity, capacity, 2);
    cg_op_rr(c, CG_MOV_STORE, capacity, units);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, units, 3);
    cg_op_rm(c, CG_LEA, units, units, head + JANET_GC_POOL_UNIT - 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, units, 4);
    cg_op_rm(c, CG_W | CG_LEA, lists, CG_VM, CG_VM_FIELD(gc_free));
    cg_op_rx(c, CG_W | CG_MOV_LOAD, data, lists, units, 3);
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    cg_slow_if(c, &use_c, CC_E);

    cg_op_rm(c, CG_W | CG_MOV_LOAD, temp, data, CG_FIELD(JanetGCObject, data.next));
    cg_op_rx(c, CG_W | CG_MOV_STORE, temp, lists, units, 3);
    cg_op_rm(c, CG_W | CG_MOV_STORE, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_track_values(c, data, units);
    cg_op_rm(c, CG_W | CG_LEA, data, data, head);
    cg_op_rm(c, CG_W | CG_MOV_STORE, data, array, CG_FIELD(JanetArray, data));
    cg_op_rm(c, CG_MOV_STORE, capacity, array, CG_FIELD(JanetArray, capacity));
    cg_op_rm(c, CG_ALU_IMM, CG_ALU_IMM_OR, array, CG_FIELD(JanetArray, gc.flags));
    cg_emit4(c, JANET_MEM_POOLED_VALUES);

    cg_op_rr(c, CG_W | CG_TEST, old, old);
    size_t done = cg_jump_start(c, CC_E);
    const Reg index = RDX;
    cg_op_rr(c, CG_MOV_STORE, count, index);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rm(c, CG_LEA, index, index, -1);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, temp, old, index, 3);
    cg_op_rx(c, CG_W | CG_MOV_STORE, temp, data, index, 3);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_TEST, index, index);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    cg_free_values(c, old, RDX, temp);
    cg_jump_here(c, done);
    cg_find_return(c, MATCH_BITS, 0);

    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* Find the unused entry for the key in rsi, which none of the entries in r10 has. Its
 * address is in rdx afterwards. */
static void cg_find_unused(Codegen *c, SlowJumps *use_c) {
    const Reg entry = RDX, index = RDI, data = R10, mask = RBX, nil = RBP;
    cg_hash_value(c, use_c);
    size_t probe = c->count;
    cg_op_rr(c, CG_AND, mask, index);
    cg_op_rx(c, CG_W | CG_LEA, entry, index, index, 0);
    cg_op_rx(c, CG_W | CG_LEA, entry, data, entry, 3);
    cg_op_rm(c, CG_W | CG_CMP, nil, entry, CG_FIELD(JanetKV, key));
    size_t found = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_LEA, index, index, 1);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), probe);
    cg_jump_here(c, found);
}

/* janet_table_put when the table in rcx has no space for a new key in rsi with the value in
 * r11, up to a capacity of 8. Called like cg_stub_find. */
static void cg_stub_grow_table(Codegen *c) {
    const int32_t head = (int32_t) sizeof(JanetGCValues);
    /* The size class of a block with these entries is 2 larger than mask */
    const int32_t lists = CG_VM_FIELD(gc_free) + 2 * (int32_t) sizeof(JanetGCObject *);
    const Reg table = RCX, old = R8, old_end = R9, data = R10, value = R11;
    const Reg mask = RBX, nil = RBP, key = R12, next_block = R15;
    SlowJumps use_c = { {0}, 0 };
    SlowJumps cannot_hash = { {0}, 0 };

    cg_match_save(c);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RSI, key);
    cg_mov_imm64(c, nil, janet_wrap_nil().u64);
    cg_op_rr(c, CG_W | CG_CMP, nil, value);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rm(c, CG_MOV_LOAD, RAX, table, CG_FIELD(JanetTable, count));
    cg_cmp_imm(c, RAX, 2);
    cg_slow_if(c, &use_c, CC_A);
    cg_mov_imm64(c, mask, 7);
    cg_op_rr(c, CG_TEST, RAX, RAX);
    size_t is_used = cg_jump_start(c, CC_NE);
    cg_mov_imm64(c, mask, 3);
    cg_jump_here(c, is_used);
    cg_op_rm(c, CG_TEST_IMM, 0, table, CG_FIELD(JanetTable, gc.flags));
    cg_emit4(c, JANET_TABLE_FLAG_STACK | JANET_TABLE_FLAG_RAW);
    cg_slow_if(c, &use_c, CC_NE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, old, table, CG_FIELD(JanetTable, data));
    cg_op_rr(c, CG_W | CG_TEST, old, old);
    size_t no_entries = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_TEST_IMM, 0, table, CG_FIELD(JanetTable, gc.flags));
    cg_emit4(c, JANET_MEM_POOLED_VALUES);
    cg_slow_if(c, &use_c, CC_E);
    cg_jump_here(c, no_entries);

    /* C code collects garbage after this instruction if it is time to */
    cg_op_rm(c, CG_LEA, RAX, mask, 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, RAX, 4);
    cg_op_rm(c, CG_W | CG_ADD_LOAD, RAX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RAX, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_slow_if(c, &use_c, CC_AE);

    /* The block stays in the list of free blocks until the end, but its link is overwritten */
    cg_op_rx(c, CG_W | CG_LEA, RAX, CG_VM, mask, 3);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, RAX, lists);
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, next_block, data, CG_FIELD(JanetGCObject, data.next));
    cg_op_rm(c, CG_W | CG_LEA, data, data, head);
    cg_op_rx(c, CG_W | CG_LEA, RAX, mask, mask, 0);
    cg_op_rm(c, CG_LEA, RAX, RAX, 2);
    size_t clear = c->count;
    cg_op_rm(c, CG_LEA, RAX, RAX, -1);
    cg_op_rx(c, CG_W | CG_MOV_STORE, nil, data, RAX, 3);
    cg_op_rr(c, CG_TEST, RAX, RAX);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), clear);

    /* As janet_table_rehash, in the same order */
    cg_op_rm(c, CG_MOV_LOAD, old_end, table, CG_FIELD(JanetTable, capacity));
    cg_shift_imm(c, CG_W, CG_SHIFT_SHL, old_end, 4);
    cg_op_rx(c, CG_W | CG_LEA, old_end, old, old_end, 0);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RSI, old, CG_FIELD(JanetKV, key));
    cg_op_rr(c, CG_W | CG_CMP, nil, RSI);
    size_t unused = cg_jump_start(c, CC_E);
    cg_find_unused(c, &cannot_hash);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, old, CG_FIELD(JanetKV, key));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, RDX, CG_FIELD(JanetKV, key));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, old, CG_FIELD(JanetKV, value));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, RDX, CG_FIELD(JanetKV, value));
    cg_jump_here(c, unused);
    cg_op_rm(c, CG_W | CG_LEA, old, old, sizeof(JanetKV));
    cg_jump_here(c, check);
    cg_op_rr(c, CG_W | CG_CMP, old_end, old);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    cg_op_rr(c, CG_W | CG_MOV_STORE, key, RSI);
    cg_find_unused(c, &cannot_hash);
    cg_op_rm(c, CG_W | CG_MOV_STORE, key, RDX, CG_FIELD(JanetKV, key));
    cg_op_rm(c, CG_W | CG_MOV_STORE, value, RDX, CG_FIELD(JanetKV, value));

    /* Replace the entries */
    cg_op_rx(c, CG_W | CG_LEA, RAX, CG_VM, mask, 3);
    cg_op_rm(c, CG_W | CG_MOV_STORE, next_block, RAX, lists);
    cg_op_rm(c, CG_LEA, RAX, mask, 1);
    cg_op_rm(c, CG_MOV_STORE, RAX, table, CG_FIELD(JanetTable, capacity));
    cg_shift_imm(c, 0, CG_SHIFT_SHL, RAX, 4);
    cg_op_rm(c, CG_W | CG_ADD, RAX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_LEA, RAX, data, -head);
    cg_op_rm(c, CG_LEA, RDX, mask, 2);
    cg_track_values(c, RAX, RDX);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, old, table, CG_FIELD(JanetTable, data));
    cg_op_rm(c, CG_W | CG_MOV_STORE, data, table, CG_FIELD(JanetTable, data));
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, table, CG_FIELD(JanetTable, deleted));
    cg_emit4(c, 0);
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, table, CG_FIELD(JanetTable, count));
    cg_op_rm(c, CG_ALU_IMM, CG_ALU_IMM_OR, table, CG_FIELD(JanetTable, gc.flags));
    cg_emit4(c, JANET_MEM_POOLED_VALUES);
    cg_op_rr(c, CG_W | CG_TEST, old, old);
    size_t done = cg_jump_start(c, CC_E);
    cg_free_values(c, old, RDX, RAX);
    cg_jump_here(c, done);
    cg_find_return(c, MATCH_STRING, 0);

    cg_slow_here(c, &cannot_hash);
    cg_op_rm(c, CG_W | CG_MOV_STORE, next_block, data, CG_FIELD(JanetGCObject, data.next) - head);
    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_STRING, 1);
}

/* Create a tuple of the ecx values that start at r8, as janet_tuple_n, and return its
 * contents in rax. This is a normal call. Sets the carry flag, without any change, if C code
 * needs to handle the case instead: larger tuples, values with other hash functions, when there
 * is no free block, and when it would be time to collect garbage afterwards. Keeps all
 * registers that hold numbers in specialized code. */
static void cg_stub_tuple(Codegen *c) {
    static const uint64_t factors[] = { 0xc2b2ae3d27d4eb4fULL, 0x9e3779b185ebca87ULL };
    const int32_t head = (int32_t) sizeof(JanetTupleHead);
    const Reg count = RCX, values = R8, index = R9, hash = R10, data = R11;
    SlowJumps use_c = { {0}, 0 };

    cg_cmp_imm(c, count, CG_TUPLE_MAX);
    cg_slow_if(c, &use_c, CC_A);
    cg_op_rr(c, CG_MOV_STORE, count, RAX);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, RAX, 3);
    cg_op_rm(c, CG_W | CG_LEA, RDX, RAX, head);
    cg_op_rm(c, CG_W | CG_ADD_LOAD, RDX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_CMP_LOAD, RDX, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_slow_if(c, &use_c, CC_AE);

    /* The block stays in the list of free blocks until the end */
    cg_op_rm(c, CG_LEA, RAX, RAX, head + JANET_GC_POOL_UNIT - 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, RAX, 4);
    cg_op_rm(c, CG_W | CG_LEA, RDX, CG_VM, CG_VM_FIELD(gc_free));
    cg_op_rx(c, CG_W | CG_MOV_LOAD, data, RDX, RAX, 3);
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rm(c, CG_W | CG_LEA, data, data, head);

    cg_op_rm(c, CG_LEA, hash, count, 1);
    cg_mov_imm64(c, RAX, factors[0]);
    cg_op_rr(c, CG_W | CG_IMUL, hash, RAX);
    cg_op_rr(c, CG_XOR, index, index);
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rx(c, CG_W | CG_MOV_LOAD, RSI, values, index, 3);
    cg_op_rx(c, CG_W | CG_MOV_STORE, RSI, data, index, 3);
    cg_hash_value(c, &use_c);
    cg_mov_imm64(c, RAX, factors[0]);
    cg_op_rr(c, CG_W | CG_IMUL, RDI, RAX);
    cg_op_rx(c, CG_W | CG_LEA, hash, hash, RDI, 0);
    cg_shift_imm(c, CG_W, CG_SHIFT_ROL, hash, 31);
    cg_mov_imm64(c, RAX, factors[1]);
    cg_op_rr(c, CG_W | CG_IMUL, hash, RAX);
    cg_op_rm(c, CG_LEA, index, index, 1);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_CMP, count, index);
    cg_jump_patch(c, cg_jump_start(c, CC_L), loop);
    cg_op_rr(c, CG_W | CG_MOV_STORE, hash, RSI);
    cg_hash_bits(c);

    /* Track the block, as janet_gcalloc */
    cg_op_rm(c, CG_MOV_STORE, RDI, data, CG_TUPLE_FIELD(hash));
    cg_op_rm(c, CG_MOV_STORE, count, data, CG_TUPLE_FIELD(length));
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, data, CG_TUPLE_FIELD(sm_line));
    cg_emit4(c, -1);
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, data, CG_TUPLE_FIELD(sm_column));
    cg_emit4(c, -1);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, count, 3);
    cg_op_rm(c, CG_W | CG_LEA, RDX, count, head);
    cg_op_rm(c, CG_W | CG_ADD, RDX, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_LEA, RAX, count, head + JANET_GC_POOL_UNIT - 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, RAX, 4);
    cg_track_contents(c, CG_VM, data, head, JANET_MEMORY_TUPLE);
    cg_op_rr(c, CG_W | CG_MOV_STORE, data, RAX);
    cg_find_return(c, MATCH_BITS, 0);

    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* The remainder of the numbers in xmm0 and xmm1, which replaces the first one. Only positive integers
 * need no C code. Clobbers xmm2, so this is not for specialized code. */
static void cg_stub_remainder(Codegen *c) {
    static const Reg operands[] = { RAX, RCX };
    SlowJumps use_c = { {0}, 0 };
    for (int i = 0; i < 2; i++) {
        cg_op_rr(c, CG_CVTTSD2SI, operands[i], i);
        cg_int_to_xmm(c, 2, operands[i]);
        cg_op_rr(c, CG_UCOMISD, i, 2);
        cg_slow_if(c, &use_c, CC_P);
        cg_slow_if(c, &use_c, CC_NE);
        cg_op_rr(c, CG_TEST, operands[i], operands[i]);
        cg_slow_if(c, &use_c, CC_LE);
    }
    cg_op_rr(c, CG_XOR, RDX, RDX);
    cg_op_rr(c, CG_DIV, CG_DIV_UNSIGNED, RCX);
    cg_int_to_xmm(c, 0, RDX);
    cg_find_return(c, MATCH_BITS, 0);
    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* Create an array of the ecx values that start at r8, as janet_array_n, and return it in rax.
 * Otherwise like the stub for tuples. */
static void cg_stub_array(Codegen *c) {
    const int32_t size = (int32_t) sizeof(JanetArray), head = (int32_t) sizeof(JanetGCValues);
    const int32_t size_class = (size + JANET_GC_POOL_UNIT - 1) / JANET_GC_POOL_UNIT;
    const int32_t list = CG_VM_FIELD(gc_free) + size_class * (int32_t) sizeof(JanetGCObject *);
    const Reg array = RAX, count = RCX, collection = RSI, values = R8, data = R9, units = R10, lists = R11;
    SlowJumps use_c = { {0}, 0 };

    cg_cmp_imm(c, count, CG_ARRAY_MAX);
    cg_slow_if(c, &use_c, CC_A);

    /* As in C, only the array itself counts for the next collection */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_W | CG_LEA, collection, collection, size);
    cg_op_rm(c, CG_W | CG_CMP_LOAD, collection, CG_VM, CG_VM_FIELD(gc_threshold));
    cg_slow_if(c, &use_c, CC_AE);

    /* The array and its values can have the same size, so take one block after the other */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, array, CG_VM, list);
    cg_op_rr(c, CG_W | CG_TEST, array, array);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, array, CG_FIELD(JanetGCObject, data.next));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, CG_VM, list);
    cg_op_rr(c, CG_MOV_STORE, count, units);
    cg_shift_imm(c, 0, CG_SHIFT_SHL, units, 3);
    cg_op_rm(c, CG_LEA, units, units, head + JANET_GC_POOL_UNIT - 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, units, 4);
    cg_op_rm(c, CG_W | CG_LEA, lists, CG_VM, CG_VM_FIELD(gc_free));
    cg_op_rx(c, CG_W | CG_MOV_LOAD, data, lists, units, 3);
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    size_t no_values = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, data, CG_FIELD(JanetGCObject, data.next));
    cg_op_rx(c, CG_W | CG_MOV_STORE, RDX, lists, units, 3);

    /* Track both, as janet_gcalloc and janet_gcalloc_values */
    cg_op_rm(c, CG_W | CG_MOV_STORE, collection, CG_VM, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_MOV_STORE_IMM, 0, array, CG_FIELD(JanetArray, gc.flags));
    cg_emit4(c, JANET_MEMORY_ARRAY | size_class << JANET_MEM_CLASS_SHIFT | JANET_MEM_POOLED_VALUES);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, CG_VM, CG_VM_FIELD(blocks));
    cg_op_rm(c, CG_W | CG_MOV_STORE, RDX, array, CG_FIELD(JanetArray, gc.data.next));
    cg_op_rm(c, CG_W | CG_MOV_STORE, array, CG_VM, CG_VM_FIELD(blocks));
    cg_op_rm(c, CG_W | CG_GROUP5, CG_GROUP5_INC, CG_VM, CG_VM_FIELD(block_count));
    cg_track_values(c, data, units);

    cg_op_rm(c, CG_W | CG_LEA, data, data, head);
    cg_op_rm(c, CG_W | CG_MOV_STORE, data, array, CG_FIELD(JanetArray, data));
    cg_op_rm(c, CG_MOV_STORE, count, array, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_MOV_STORE, count, array, CG_FIELD(JanetArray, capacity));
    size_t check = cg_jump_start(c, CC_ALWAYS);
    size_t loop = c->count;
    cg_op_rm(c, CG_LEA, count, count, -1);
    cg_op_rx(c, CG_W | CG_MOV_LOAD, RDX, values, count, 3);
    cg_op_rx(c, CG_W | CG_MOV_STORE, RDX, data, count, 3);
    cg_jump_here(c, check);
    cg_op_rr(c, CG_TEST, count, count);
    cg_jump_patch(c, cg_jump_start(c, CC_NE), loop);
    cg_find_return(c, MATCH_BITS, 0);

    cg_jump_here(c, no_values);
    cg_op_rm(c, CG_W | CG_MOV_STORE, array, CG_VM, list);
    cg_slow_here(c, &use_c);
    cg_find_return(c, MATCH_BITS, 1);
}

/* Map the code that connects C with compiled functions, and those to each
 * other. Unlike the functions it is never freed while the VM exists. */
static void *cg_sample_call(JanetFiber *fiber, uint32_t *pc);

static int cg_ensure_stubs(void) {
    if (janet_vm.codegen_stubs) return 1;
    janet_assert(CG_STRING_FIELD(length) == -8 && CG_STRING_FIELD(hash) == -4, "unexpected layout of strings");
    Codegen c;
    memset(&c, 0, sizeof(c));

    /* Enter, as EnterStub. Calls need the machine stack aligned to 16 bytes,
     * and the return address and seven words make for 64. */
    static const uint8_t save[] = {
        0x53, 0x55, 0x41, 0x54, 0x41, 0x55, 0x41, 0x56, 0x41, 0x57, /* push rbx, rbp, r12, r13, r14, r15 */
        0x50 /* push rax, for alignment */
    };
    cg_emit_bytes(&c, save, sizeof(save));
    cg_op_rr(&c, CG_W | CG_MOV_STORE, RDI, CG_FIBER);
    cg_op_rm(&c, CG_W | CG_LEA, CG_VM, RDX, CG_VM_START);
    cg_op_rr(&c, CG_W | CG_MOV_STORE, RCX, CG_OPS);
    cg_reload_stack(&c);
    cg_op_rr(&c, CG_GROUP5, CG_GROUP5_JMP, RSI);

    /* Return from the enter stub */
    size_t exit_offset = c.count;
    static const uint8_t restore[] = {
        0x59, /* pop rcx */
        0x41, 0x5F, 0x41, 0x5E, 0x41, 0x5D, 0x41, 0x5C, 0x5D, 0x5B, /* pop r15, r14, r13, r12, rbp, rbx */
        0xC3 /* ret */
    };
    cg_emit_bytes(&c, restore, sizeof(restore));

    size_t call_offset = c.count;
    cg_stub_call(&c, 0);
    size_t return_offset = c.count;
    cg_stub_return(&c);
    size_t tailcall_offset = c.count;
    cg_stub_call(&c, 1);
    size_t detach_offset = c.count;
    cg_stub_detach(&c);
    size_t native_offset = c.count;
    cg_stub_native(&c);
    size_t slice_offset = c.count;
    cg_stub_slice(&c);
    size_t push_offsets[JANET_PUSH_COUNT];
    for (int i = 0; i < JANET_PUSH_COUNT; i++) {
        push_offsets[i] = c.count;
        cg_stub_push(&c, (JanetPush) i);
    }
    size_t string_offset = c.count;
    cg_stub_string(&c);
    size_t array_push_offset = c.count;
    cg_stub_array_push(&c);
    size_t new_fiber_offset = c.count;
    cg_stub_new_fiber(&c);
    size_t collect_offset = c.count;
    cg_stub_transfer(&c, janet_vm_op_collect);
    size_t find_get_offset = c.count;
    cg_stub_find(&c, FIND_GET);
    size_t find_in_offset = c.count;
    cg_stub_find(&c, FIND_IN);
    size_t find_index_offset = c.count;
    cg_stub_find(&c, FIND_INDEX);
    size_t grow_array_offset = c.count;
    cg_stub_grow_array(&c);
    size_t grow_table_offset = c.count;
    cg_stub_grow_table(&c);
    size_t find_put_offset = c.count;
    cg_stub_find(&c, FIND_PUT);
    size_t find_next_offset = c.count;
    cg_stub_find(&c, FIND_NEXT);
    size_t enter_fiber_offset = c.count;
    cg_stub_enter_fiber(&c);
    size_t leave_fiber_offset = c.count;
    cg_stub_leave_fiber(&c, 0);
    size_t finish_fiber_offset = c.count;
    cg_stub_leave_fiber(&c, 1);
    size_t length_offset = c.count;
    cg_stub_length(&c);
    size_t compare_offset = c.count;
    cg_stub_compare(&c);
    size_t tuple_offset = c.count;
    cg_stub_tuple(&c);
    size_t array_offset = c.count;
    cg_stub_array(&c);
    size_t hash_offset = c.count;
    cg_stub_hash(&c);
    size_t remainder_offset = c.count;
    cg_stub_remainder(&c);
    size_t sample_offset = c.count;
    cg_stub_transfer(&c, cg_sample_call);

    size_t mapped_size;
    uint8_t *code = cg_map_code(&c, &mapped_size);
    janet_free(c.code);
    if (NULL == code) return 0;
    janet_vm.codegen_stubs = code;
    janet_vm.codegen_stubs_size = mapped_size;
    janet_vm.codegen_exit = code + exit_offset;
    janet_vm.codegen_booleans[0] = janet_wrap_false();
    janet_vm.codegen_booleans[1] = janet_wrap_true();
    janet_vm.codegen_call = code + call_offset;
    janet_vm.codegen_return = code + return_offset;
    janet_vm.codegen_tailcall = code + tailcall_offset;
    janet_vm.codegen_detach = code + detach_offset;
    janet_vm.codegen_native = code + native_offset;
    janet_vm.codegen_slice = code + slice_offset;
    janet_vm.codegen_string = code + string_offset;
    janet_vm.codegen_array_push = code + array_push_offset;
    janet_vm.codegen_new_fiber = code + new_fiber_offset;
    for (int i = 0; i < JANET_PUSH_COUNT; i++) janet_vm.codegen_push[i] = code + push_offsets[i];
    janet_vm.codegen_collect = code + collect_offset;
    janet_vm.codegen_find_get = code + find_get_offset;
    janet_vm.codegen_find_in = code + find_in_offset;
    janet_vm.codegen_find_index = code + find_index_offset;
    janet_vm.codegen_grow_array = code + grow_array_offset;
    janet_vm.codegen_grow_table = code + grow_table_offset;
    janet_vm.codegen_find_put = code + find_put_offset;
    janet_vm.codegen_find_next = code + find_next_offset;
    janet_vm.codegen_enter_fiber = code + enter_fiber_offset;
    janet_vm.codegen_leave_fiber = code + leave_fiber_offset;
    janet_vm.codegen_finish_fiber = code + finish_fiber_offset;
    janet_vm.codegen_length = code + length_offset;
    janet_vm.codegen_compare = code + compare_offset;
    janet_vm.codegen_tuple = code + tuple_offset;
    janet_vm.codegen_array = code + array_offset;
    janet_vm.codegen_hash = code + hash_offset;
    janet_vm.codegen_remainder = code + remainder_offset;
    janet_vm.codegen_sample = code + sample_offset;
    return 1;
}

/* Make all functions look up where to go on */
static void cg_forget_returns(void) {
    memset(janet_vm.codegen_returns, 0, sizeof(janet_vm.codegen_returns));
}

void janet_codegen_deinit(void) {
    cg_forget_returns();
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

/*
 * Analysis of loops
 */

/* Get the instructions that can follow an instruction */
static int cg_successors(const JanetFuncDef *def, int32_t pc, int32_t *successors) {
    uint32_t instr = def->bytecode[pc];
    int count = 0;
    switch (CG_OPCODE(instr)) {
        case CG_LEAVE:
        case JOP_ERROR:
        case JOP_RETURN:
        case JOP_RETURN_NIL:
        case JOP_TAILCALL:
            return 0;
        case JOP_JUMP:
            successors[count++] = pc + CG_IDS(instr);
            return count;
        case JOP_JUMP_IF:
        case JOP_JUMP_IF_NOT:
        case JOP_JUMP_IF_NIL:
        case JOP_JUMP_IF_NOT_NIL:
        case CG_INLINE:
        case CG_EXPECT:
        case CG_EXPECT_DATA:
        case CG_EXPECT_NATIVE:
            successors[count++] = pc + CG_IES(instr);
            break;
        default:
            break;
    }
    if (pc + 1 < def->bytecode_length) successors[count++] = pc + 1;
    return count;
}

/* The regular call that a part of its replacement can go back to, or -1. No instruction
 * jumps there. */
static int32_t cg_find_regular(const Codegen *c, int32_t pc) {
    if (!c->sites || !c->sites[pc]) return -1;
    while (c->sites[pc]) pc++;
    return pc;
}

static int cg_is_integer(const JanetFuncDef *def, int32_t constant) {
    if (constant >= def->constants_length || !janet_checktype(def->constants[constant], JANET_NUMBER)) return 0;
    double x = janet_unwrap_number(def->constants[constant]);
    return x == floor(x) || !isfinite(x);
}

/* Go on from what is certain before an instruction to what is certain after it. A
 * method can return anything, so operands have to be numbers already. */
static void cg_add_facts(const JanetFuncDef *def, uint32_t instr, Facts *facts) {
    Effects e = cg_effects(def, instr);
    int is_integer = 0, is_boolean = 0, runs_others = 0;
    switch (CG_OPCODE(instr)) {
        default:
            runs_others = 1;
            break;
        case JOP_LOAD_INTEGER:
            is_integer = 1;
            break;
        case JOP_LOAD_CONSTANT:
            is_integer = cg_is_integer(def, (int32_t) CG_IE(instr));
            break;
        case JOP_ADD:
        case JOP_SUBTRACT:
        case JOP_MULTIPLY:
        case JOP_DIVIDE_FLOOR:
        case JOP_MODULO:
        case JOP_REMAINDER:
            is_integer = cg_set_has(&facts->integers, CG_IB(instr)) && cg_set_has(&facts->integers, CG_IC(instr));
            break;
        case JOP_ADD_IMMEDIATE:
        case JOP_SUBTRACT_IMMEDIATE:
        case JOP_MULTIPLY_IMMEDIATE:
            is_integer = cg_set_has(&facts->integers, CG_IB(instr));
            break;
        case JOP_MOVE_NEAR:
        case JOP_MOVE_FAR:
            is_integer = cg_set_has(&facts->integers, e.moved);
            is_boolean = cg_set_has(&facts->booleans, e.moved);
            break;
        case CG_INTRINSIC: {
            JanetIntrinsic op = (JanetIntrinsic) CG_IC(instr);
            is_integer = op >= JANET_INTRINSIC_FLOOR && op <= JANET_INTRINSIC_ROUND;
            is_boolean = op == JANET_INTRINSIC_NOT;
            break;
        }
        case JOP_LOAD_TRUE:
        case JOP_LOAD_FALSE:
        case JOP_EQUALS:
        case JOP_EQUALS_IMMEDIATE:
        case JOP_NOT_EQUALS:
        case JOP_NOT_EQUALS_IMMEDIATE:
        case JOP_GREATER_THAN:
        case JOP_GREATER_THAN_IMMEDIATE:
        case JOP_GREATER_THAN_EQUAL:
        case JOP_LESS_THAN:
        case JOP_LESS_THAN_IMMEDIATE:
        case JOP_LESS_THAN_EQUAL:
            is_boolean = 1;
            break;
        case JOP_PUSH:
        case JOP_PUSH_2:
        case JOP_PUSH_3:
            facts->stack &= ~CG_NOTHING_PUSHED;
            /* These opcodes are in order */
            if (facts->pushed < CG_PUSHED_UNKNOWN - 3) facts->pushed += (uint8_t)(CG_OPCODE(instr) - JOP_PUSH + 1);
            else if (facts->pushed != CG_PUSHED_ANY) facts->pushed = CG_PUSHED_UNKNOWN;
            break;
        case JOP_PUSH_ARRAY:
        case CG_PUSHED:
            facts->stack &= ~CG_NOTHING_PUSHED;
            facts->pushed = CG_PUSHED_UNKNOWN;
            break;
        case JOP_CALL:
        case JOP_MAKE_ARRAY:
        case JOP_MAKE_BUFFER:
        case JOP_MAKE_STRING:
        case JOP_MAKE_STRUCT:
        case JOP_MAKE_TABLE:
        case JOP_MAKE_TUPLE:
        case JOP_MAKE_BRACKET_TUPLE:
            facts->stack |= CG_NOTHING_PUSHED;
            facts->pushed = 0;
            runs_others = 1;
            break;
        case JOP_NOOP:
        case JOP_LOAD_NIL:
        case JOP_LOAD_SELF:
        case JOP_LOAD_UPVALUE:
        case JOP_JUMP:
        case JOP_JUMP_IF:
        case JOP_JUMP_IF_NOT:
        case JOP_JUMP_IF_NIL:
        case JOP_JUMP_IF_NOT_NIL:
        case JOP_DIVIDE:
        case JOP_DIVIDE_IMMEDIATE:
        case JOP_LENGTH:
        case JOP_IN:
        case JOP_GET:
        case JOP_GET_INDEX:
        case JOP_PUT:
        case JOP_PUT_INDEX:
        case CG_LOOKUP:
        case CG_EXPECT:
        case CG_EXPECT_DATA:
        case CG_EXPECT_NATIVE:
            /* Methods could lower the maximum size of the stack, which then applies from the next
             * regular call on */
            break;
    }
    if (runs_others) facts->stack &= ~CG_HAS_SPACE;
    cg_set_remove(&facts->integers, e.written);
    cg_set_remove(&facts->booleans, e.written);
    if (is_integer) cg_set_add(&facts->integers, e.written);
    if (is_boolean) cg_set_add(&facts->booleans, e.written);
}

static int cg_keep_facts(Facts *facts, const Facts *other) {
    uint8_t stack = facts->stack, pushed = facts->pushed;
    facts->stack &= other->stack;
    if (pushed == CG_PUSHED_ANY) facts->pushed = other->pushed;
    else if (other->pushed != CG_PUSHED_ANY && other->pushed != pushed) facts->pushed = CG_PUSHED_UNKNOWN;
    return cg_set_intersect(&facts->integers, &other->integers) |
           cg_set_intersect(&facts->booleans, &other->booleans) | (stack != facts->stack) | (pushed != facts->pushed);
}

static uint32_t cg_match_constant_call(const JanetFuncDef *def, int32_t pc);

/* If an instruction is a regular call whose replacement comes from cg_match_constant_call,
 * instead of what a function did in earlier calls */
static int cg_is_replaced_call(const Codegen *c, int32_t pc) {
    return CG_OPCODE(c->def->bytecode[pc]) == JOP_CALL && pc >= 4 && cg_is_replacement(c, pc - 3) &&
           c->origins[pc] >= 2 && cg_match_constant_call(c->source, c->origins[pc] - 2) != JOP_NOOP;
}

/* Find what is certain before each instruction. Everything is, until some path to the
 * instruction shows otherwise. One pass is enough for everything but backward jumps. */
static void cg_find_facts(Codegen *c, const SlotSet *captured) {
    const JanetFuncDef *def = c->def;
    int32_t next[3];
    memset(c->facts, 0xFF, (size_t) def->bytecode_length * sizeof(Facts));
    memset(c->facts, 0, sizeof(Facts));
    c->facts[0].stack = CG_NOTHING_PUSHED;
    int changed;
    do {
        changed = 0;
        for (int32_t pc = 0; pc < def->bytecode_length; pc++) {
            uint32_t instr = def->bytecode[pc];
            int32_t regular = cg_find_regular(c, pc);
            if (regular >= 0) cg_keep_facts(c->facts + regular, c->facts + pc);
            Facts after = c->facts[pc];
            if (cg_is_replaced_call(c, pc)) {
                /* It does the same as the CG_INTRINSIC or CG_LOOKUP in front of it, which is
                 * followed by a jump, and then the push, load and call */
                cg_add_facts(def, def->bytecode[pc - 4], &after);
                after.stack = CG_NOTHING_PUSHED | CG_HAS_SPACE;
                after.pushed = 0;
            } else {
                cg_add_facts(def, instr, &after);
                if ((CG_OPCODE(instr) == CG_LOOKUP || CG_OPCODE(instr) == CG_INTRINSIC) && cg_is_replacement(c, pc))
                    after.stack |= CG_HAS_SPACE;
            }
            for (int i = 0; i < CG_TRACKED_SLOTS / 64; i++) {
                after.integers.bits[i] &= ~captured->bits[i];
                after.booleans.bits[i] &= ~captured->bits[i];
            }
            int count = cg_successors(def, pc, next);
            for (int i = 0; i < count; i++)
                if (cg_keep_facts(c->facts + next[i], &after) && next[i] <= pc) changed = 1;
        }
    } while (changed);
}

/* Slots that closures can read and change at any time */
static SlotSet cg_captured_slots(const JanetFuncDef *def) {
    SlotSet captured = { {0} };
    int has_closure = 0;
    for (int32_t pc = 0; pc < def->bytecode_length; pc++) has_closure |= CG_OPCODE(def->bytecode[pc]) == JOP_CLOSURE;
    for (int32_t slot = 0; slot < def->slotcount && slot < CG_TRACKED_SLOTS; slot++)
        if (def->closure_bitset ? (int)((def->closure_bitset[slot >> 5] >> (slot & 31)) & 1) : has_closure)
            cg_set_add(&captured, slot);
    return captured;
}

/* Set loop_depth to the number of backward jumps around each instruction.
 * Returns 0 without any loop. */
static int cg_find_loops(const JanetFuncDef *def, uint8_t *loop_depth) {
    int32_t length = def->bytecode_length;
    int found = 0;
    int32_t *starts = janet_calloc((size_t) length, sizeof(int32_t));
    if (NULL == starts) {
        JANET_OUT_OF_MEMORY;
    }
    for (int pass = 0; pass < 2; pass++) {
        int32_t depth = 0;
        for (int32_t pc = 0; pc < length; pc++) {
            int32_t next[2];
            int count = cg_successors(def, pc, next);
            depth += starts[pc];
            if (pass) loop_depth[pc] = depth > 255 ? 255 : (uint8_t) depth;
            for (int i = 0; i < count; i++) {
                if (next[i] > pc) continue;
                if (pass) depth--;
                else starts[next[i]]++;
                found = 1;
            }
        }
    }
    janet_free(starts);
    return found;
}

/* Find which slots to treat as numbers at each instruction of a loop.
 *
 * First go backwards to find slots that are going to be used as numbers. Assume
 * that all of them are numbers, and then go forwards to remove those that some
 * path in specialized code would set to something else. As guards check the
 * assumption for everything that comes from outside, it cannot be wrong. The same
 * goes for slots that closures change, as they only run outside of this code. */
static void cg_infer_numbers(Codegen *c) {
    const JanetFuncDef *def = c->def;
    SlotSet *numbers = c->numbers;
    int32_t next[2];
    int changed = 1;
    while (changed) {
        changed = 0;
        for (int32_t pc = def->bytecode_length - 1; pc >= 0; pc--) {
            if (!cg_in_loop(c, pc)) continue;
            Effects e = cg_effects(def, def->bytecode[pc]);
            SlotSet wanted = { {0} };
            int count = cg_successors(def, pc, next);
            for (int i = 0; i < count; i++)
                if (cg_in_loop(c, next[i])) cg_set_union(&wanted, numbers + next[i]);
            int is_move = e.moved >= 0 && cg_set_has(&wanted, e.written);
            cg_set_remove(&wanted, e.written);
            if (is_move) cg_set_add(&wanted, e.moved);
            cg_set_add(&wanted, e.operands[0]);
            cg_set_add(&wanted, e.operands[1]);
            changed |= cg_set_union(numbers + pc, &wanted);
        }
    }
    changed = 1;
    while (changed) {
        changed = 0;
        for (int32_t pc = 0; pc < def->bytecode_length; pc++) {
            if (!cg_in_loop(c, pc)) continue;
            /* Returning from a call goes through a guard */
            if (CG_OPCODE(def->bytecode[pc]) == JOP_CALL) continue;
            Effects e = cg_effects(def, def->bytecode[pc]);
            SlotSet after = numbers[pc];
            int is_number = e.is_number || (e.moved >= 0 && cg_set_has(&after, e.moved));
            cg_set_add(&after, e.operands[0]);
            cg_set_add(&after, e.operands[1]);
            if (is_number) cg_set_add(&after, e.written);
            else cg_set_remove(&after, e.written);
            int count = cg_successors(def, pc, next);
            for (int i = 0; i < count; i++)
                if (cg_in_loop(c, next[i])) changed |= cg_set_intersect(numbers + next[i], &after);
        }
    }
}

/* Give registers to the most used numbers, with more weight on inner loops.
 * Returns 0 if there are no numbers. */
static int cg_allocate_registers(Codegen *c) {
    const JanetFuncDef *def = c->def;
    uint64_t weights[CG_TRACKED_SLOTS] = {0};
    SlotSet numbers = { {0} };
    for (int32_t pc = 0; pc < def->bytecode_length; pc++) {
        if (!cg_in_loop(c, pc)) continue;
        Effects e = cg_effects(def, def->bytecode[pc]);
        int32_t slots[4] = { e.operands[0], e.operands[1], e.written, e.moved };
        int depth = c->loop_depth[pc] < 6 ? c->loop_depth[pc] : 6;
        cg_set_union(&numbers, c->numbers + pc);
        for (int i = 0; i < 4; i++)
            if (slots[i] >= 0 && slots[i] < CG_TRACKED_SLOTS) weights[slots[i]] += (uint64_t) 1 << (3 * depth);
    }
    int xmm = CG_XMM_FIRST;
    while (xmm <= CG_XMM_LAST) {
        int32_t best = -1;
        for (int32_t slot = cg_set_next(&numbers, 0); slot >= 0; slot = cg_set_next(&numbers, slot + 1))
            if (!c->registers[slot] && (best < 0 || weights[slot] > weights[best]))
                best = slot;
        if (best < 0) break;
        c->registers[best] = (uint8_t) xmm++;
    }
    return xmm > CG_XMM_FIRST;
}

/* Get the pc after a regular call that starts at pc and has a replacement in front of it,
 * or pc itself. It hardly ever runs, and only jumps lead there. */
static int32_t cg_skip_regular(const Codegen *c, int32_t pc) {
    if (pc < 1 || pc >= c->def->bytecode_length || cg_find_regular(c, pc - 1) != pc) return pc;
    while (CG_OPCODE(c->def->bytecode[pc]) != JOP_CALL) pc++;
    return pc + 1;
}

#define CG_ARRAY_GAIN 5 /* Instructions that an array register replaces */
#define CG_ARRAY_LOAD 8 /* Instructions of cg_load_array_register */

/* Choose the slots to keep in cg_array_registers, if that takes fewer instructions. Every
 * change of such a slot and every guard loads its register. Inlined code never
 * changes captured variables, so a guard follows whatever does. */
static void cg_allocate_arrays(Codegen *c) {
    const JanetFuncDef *def = c->def;
    int64_t gains[CG_TRACKED_SLOTS] = {0};
    int64_t guards = 0;
    SlotSet excluded = { {0} };
    for (int32_t pc = 0; pc < def->bytecode_length; pc++) {
        pc = cg_skip_regular(c, pc);
        if (pc >= def->bytecode_length) break;
        if (!cg_in_loop(c, pc)) continue;
        uint32_t instr = def->bytecode[pc];
        int32_t written = cg_effects(def, instr).written;
        int32_t slot = cg_array_slot(instr);
        int64_t weight = (int64_t) 1 << (3 * (c->loop_depth[pc] < 6 ? c->loop_depth[pc] : 6));
        if (slot >= 0 && slot < CG_TRACKED_SLOTS) gains[slot] += CG_ARRAY_GAIN * weight;
        switch (CG_OPCODE(instr)) {
            default:
                /* This includes comparisons, which can already jump before a load */
                cg_set_add(&excluded, written);
                break;
            case JOP_CALL:
            case JOP_RESUME:
            case JOP_SIGNAL:
            case CG_NATIVE:
                guards += CG_ARRAY_LOAD * weight;
                break;
            case JOP_IN:
            case JOP_GET:
            case JOP_GET_INDEX:
            case JOP_LOAD_CONSTANT:
            case JOP_LOAD_UPVALUE:
            case JOP_MOVE_NEAR:
            case JOP_MOVE_FAR:
            case CG_LOOKUP:
                if (written < CG_TRACKED_SLOTS) gains[written] -= CG_ARRAY_LOAD * weight;
                break;
        }
    }
    for (int i = 0; i < CG_ARRAY_COUNT; i++) {
        int32_t best = -1;
        for (int32_t slot = 0; slot < CG_TRACKED_SLOTS; slot++)
            if (gains[slot] > guards && !cg_set_has(&excluded, slot) && (best < 0 || gains[slot] > gains[best]))
                best = slot;
        c->arrays[i] = best;
        cg_set_add(&excluded, best);
    }
}

static void cg_free_loops(Codegen *c) {
    janet_free(c->loop_depth);
    janet_free(c->numbers);
    c->loop_depth = NULL;
    c->numbers = NULL;
}

static void cg_analyze_loops(Codegen *c) {
    size_t length = (size_t) c->def->bytecode_length;
    c->loop_depth = janet_calloc(length, 1);
    if (NULL == c->loop_depth) {
        JANET_OUT_OF_MEMORY;
    }
    if (cg_find_loops(c->def, c->loop_depth)) {
        c->numbers = janet_calloc(length, sizeof(SlotSet));
        if (NULL == c->numbers) {
            JANET_OUT_OF_MEMORY;
        }
        cg_infer_numbers(c);
        int has_registers = cg_allocate_registers(c);
        cg_allocate_arrays(c);
        /* Loops without any numbers, such as the one in map, gain from the arrays alone */
        if (has_registers || c->arrays[0] >= 0) return;
    }
    cg_free_loops(c);
}

/* Continue after the instruction at pc, unless the next one is emitted there */
static void cg_fall_through(Codegen *c, int32_t pc) {
    int32_t next[2];
    int count = cg_successors(c->def, pc, next);
    if (count && next[count - 1] == pc + 1) cg_jump_to_instruction(c, CC_ALWAYS, pc, pc + 1);
}

/* If a slot gets another value before anything besides specialized code could read the one
 * from the instruction at pc: no slow path, call, interrupt, or jump in between */
static int cg_is_store_hidden(const Codegen *c, int32_t pc) {
    const JanetFuncDef *def = c->def;
    int32_t slot = cg_effects(def, def->bytecode[pc]).written;
    if (slot < 0 || !cg_slot_register(c, (uint32_t) slot)) return 0;
    while (++pc < def->bytecode_length && cg_in_loop(c, pc)) {
        uint32_t instr = def->bytecode[pc];
        Effects e = cg_effects(def, instr);
        switch (CG_OPCODE(instr)) {
            default:
                return 0;
            case JOP_ADD:
            case JOP_SUBTRACT:
            case JOP_MULTIPLY:
            case JOP_DIVIDE:
                if (!cg_is_number(c, pc, CG_IC(instr))) return 0;
            /* fallthrough */
            case JOP_ADD_IMMEDIATE:
            case JOP_SUBTRACT_IMMEDIATE:
            case JOP_MULTIPLY_IMMEDIATE:
            case JOP_DIVIDE_IMMEDIATE:
                if (!cg_is_number(c, pc, CG_IB(instr))) return 0;
                break;
            case JOP_MOVE_NEAR:
            case JOP_MOVE_FAR:
                if (e.moved == slot && !cg_is_number(c, pc, (uint32_t) slot)) return 0;
                break;
            case JOP_LOAD_CONSTANT:
                if ((int32_t) CG_IE(instr) >= def->constants_length) return 0;
                break;
            case JOP_LOAD_INTEGER:
            case JOP_LOAD_NIL:
            case JOP_LOAD_TRUE:
            case JOP_LOAD_FALSE:
                break;
        }
        if (e.written == slot) return 1;
    }
    return 0;
}

/* Emit an instruction, and keep the registers for its slots up to date if that is
 * within specialized code */
static void cg_compile_specialized(Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    if (c->specialize) c->is_hidden = cg_is_store_hidden(c, pc);
    cg_compile_instruction(c, pc);
    c->is_hidden = 0;
    /* Calls return through a guard */
    if (!c->specialize || CG_OPCODE(instr) == JOP_CALL) return;
    int32_t written = cg_effects(c->def, instr).written;
    const SlotSet *cleared = CG_OPCODE(instr) == CG_ENTER ? &c->inlined[c->sites[pc] - 1].nil_before : NULL;
    for (int i = 0; i < CG_ARRAY_COUNT; i++)
        if (c->arrays[i] >= 0 && (c->arrays[i] == written || (cleared && cg_set_has(cleared, c->arrays[i]))))
            cg_load_array_register(c, i);
}

/* Emit all instructions, or those within loops to specialize them */
static void cg_compile_instructions(Codegen *c, int specialize) {
    int32_t length = c->def->bytecode_length;
    uint32_t *offsets = c->offsets[specialize ? TO_LOOP : TO_INSTRUCTION];
    c->specialize = specialize;

    /* In order, besides regular calls. Jumps that are part of a comparison are skipped. */
    for (int32_t pc = 0; pc < length; pc++) {
        pc = cg_skip_regular(c, pc);
        if (pc >= length) break;
        if (cg_is_fused_jump(c, pc) || (specialize && !cg_in_loop(c, pc))) continue;
        offsets[pc] = (uint32_t) c->count;
        uint32_t instr = c->def->bytecode[pc];
        int32_t last = cg_is_fused_jump(c, pc + 1) ? pc + 1 : pc;
        int32_t after = cg_skip_regular(c, last + 1);
        int skips = after > last + 1;
        /* Most replacements end with a jump to what comes next anyway */
        if (skips && CG_OPCODE(instr) == JOP_JUMP && pc + CG_IDS(instr) == after && after < length &&
                (!specialize || cg_in_loop(c, after))) continue;
        cg_compile_specialized(c, pc);
        if (specialize && !skips && last + 1 < length && !cg_in_loop(c, last + 1)) cg_fall_through(c, last);
    }

    /* Those jumps can still be reached by other means, and regular calls when a replacement
     * does not work */
    for (int32_t pc = 0; pc < length; pc++) {
        if (offsets[pc] != CG_NO_OFFSET || (specialize && !cg_in_loop(c, pc))) continue;
        offsets[pc] = (uint32_t) c->count;
        cg_compile_specialized(c, pc);
        cg_fall_through(c, pc);
    }
    c->specialize = 0;
}

static void cg_call_c(Codegen *c, uintptr_t address) {
    cg_mov_imm64(c, RAX, (uint64_t) address);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
}

/* Call a C function from inlined code, or from what replaces a call. Such functions can
 * also change everything that was checked before. Then the frames stay, and the
 * innermost function goes on after its call. */
static void cg_call_native(Codegen *c, int32_t pc, Target target) {
    InlineFrame frames[CG_INLINE_DEPTH];
    int32_t root = cg_is_inlined(c, pc) ? c->sites[pc] - 1 : -1;
    const JanetFuncDef *def = root < 0 ? c->source : c->inlined[root].def;
    int32_t origin = c->origins[pc];
    uint32_t instr = def->bytecode[origin];
    int is_tail = CG_OPCODE(instr) == JOP_TAILCALL;
    while (root >= 0 && c->inlined[root].parent >= 0) root = c->inlined[root].parent;

    /* With the value in rax */
    size_t go_on = c->count;
    if (is_tail) {
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_return));
    } else {
        cg_store_slot(c, CG_IA(instr), RAX);
        cg_store_frame_pc(c, def, origin + 1);
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_collect));
    }

    c->offsets[target][pc] = (uint32_t) c->count;
    int32_t count = 0;
    if (root < 0) {
        cg_store_frame_pc(c, def, origin);
        cg_op_rm(c, CG_ALU_IMM, 0, CG_FIBER, CG_FIELD(JanetFiber, stacktop)); /* add */
        cg_emit4(c, c->pushed[pc]);
    } else {
        count = cg_create_frames(c, pc, frames);
    }
    cg_load_slot(c, RAX, is_tail ? CG_ID(instr) : CG_IE(instr));
    int32_t stub = cg_calls_native(def, origin) ? cg_native_stub(def, origin) : CG_VM_FIELD(codegen_slice);
    size_t has_value = 0;
    if (stub != CG_NO_STUB) {
        cg_call_stub(c, stub);
        has_value = cg_jump_start(c, CC_AE);
    }
    cg_split_pointer(c, RAX, RCX);
    cg_call_stub(c, CG_VM_FIELD(codegen_native));
    if (stub != CG_NO_STUB) cg_jump_here(c, has_value);

    cg_mov_imm64(c, RCX, (uint64_t)(uintptr_t) c->machine_code);
    cg_cmp_mem_imm(c, RCX, CG_FIELD(JanetMachineCode, active), 0);
    cg_fail_check(c, CC_E, pc, 0, go_on);
    if (root >= 0) {
        cg_check_functions(c, pc, root, 0, go_on);
        cg_op_rm(c, CG_MOV_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, frame));
        cg_op_rm(c, CG_LEA, RCX, RCX, cg_find_top(c, root) - frames[count - 1].location);
        cg_op_rm(c, CG_CMP_LOAD, RCX, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
        cg_fail_check(c, CC_G, pc, 0, go_on);
        cg_remove_frames(c, frames, count);
    }
    cg_store_slot(c, CG_IA(c->def->bytecode[pc]), RAX);
}

/* If the slow path of an instruction is the same in inlined code */
static int cg_has_own_slow_path(const Codegen *c, int32_t pc) {
    uint32_t instr = c->def->bytecode[pc];
    uint32_t opcode = CG_OPCODE(instr);
    if (opcode == CG_INTRINSIC) return CG_IC(instr) == JANET_INTRINSIC_TYPE && cg_is_inlined(c, pc);
    return opcode == CG_INLINE || opcode == CG_MAKE || opcode == CG_NATIVE || opcode == CG_COLLECT;
}

/* The condition for a result of cg_stub_compare, or CC_ALWAYS for other instructions */
static Cond cg_find_order(uint32_t opcode) {
    switch (opcode) {
        default:
            return CC_ALWAYS;
        case JOP_LESS_THAN:
            return CC_L;
        case JOP_LESS_THAN_EQUAL:
            return CC_LE;
        case JOP_GREATER_THAN:
            return CC_G;
        case JOP_GREATER_THAN_EQUAL:
            return CC_GE;
    }
}

/* Run an instruction in C and continue with the next one, or get enough room on the
 * stack for inlined code and start it again. */
static void cg_compile_slow(Codegen *c, int32_t pc, Target target) {
    uint32_t instr = c->def->bytecode[pc];
    int32_t next = pc + 1;
    c->offsets[target][pc] = (uint32_t) c->count;
    if (CG_OPCODE(instr) == CG_INLINE) {
        cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
        cg_op_rr(c, CG_MOV_STORE, RCX, RSI);
        cg_call_c(c, (uintptr_t) janet_fiber_grow);
        cg_reload_stack(c);
        next = pc;
    } else if (CG_OPCODE(instr) == CG_MAKE) {
        const JanetFuncDef *def = c->inlined[c->sites[pc] - 1].def;
        cg_op_rm(c, CG_W | CG_LEA, RDI, CG_STACK, CG_SLOT(CG_IA(instr)));
        cg_mov_imm64(c, RSI, CG_OPCODE(def->bytecode[c->origins[pc]]));
        cg_op_rm(c, CG_W | CG_LEA, RDX, CG_STACK, CG_SLOT(CG_IB(instr)));
        cg_mov_imm64(c, RCX, CG_IC(instr));
        cg_call_c(c, (uintptr_t) janet_vm_make);
    } else if (CG_OPCODE(instr) == CG_NATIVE) {
        cg_call_native(c, pc, target);
    } else if (CG_OPCODE(instr) == CG_COLLECT) {
        cg_call_c(c, (uintptr_t) janet_collect);
    } else if (CG_OPCODE(instr) == JOP_RETURN || CG_OPCODE(instr) == JOP_RETURN_NIL) {
        if (CG_OPCODE(instr) == JOP_RETURN) cg_load_slot(c, RAX, CG_ID(instr));
        else cg_mov_imm64(c, RAX, janet_wrap_nil().u64);
        cg_load_pc(c, RSI, pc);
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_finish_fiber));
        return;
    } else if (CG_OPCODE(instr) == CG_INTRINSIC) {
        /* The type of an abstract value. This cannot fail, and needs no frame. */
        cg_mov_imm64(c, RDI, 1);
        cg_op_rm(c, CG_W | CG_LEA, RSI, CG_STACK, CG_SLOT(CG_IB(instr)));
        cg_call_c(c, (uintptr_t) janet_type_function);
        cg_store_slot(c, CG_IA(instr), RAX);
    } else {
        Cond cc = cg_find_order(CG_OPCODE(instr));
        size_t has_value = 0;
        if (cc != CC_ALWAYS) {
            cg_load_slot(c, RAX, CG_IB(instr));
            cg_load_slot(c, RDX, CG_IC(instr));
            cg_call_stub(c, CG_VM_FIELD(codegen_compare));
            size_t use_c = cg_jump_start(c, CC_B);
            cg_op_rr(c, CG_TEST, RAX, RAX);
            cg_load_condition(c, cc);
            cg_store_slot(c, CG_IA(instr), RAX);
            has_value = cg_jump_start(c, CC_ALWAYS);
            cg_jump_here(c, use_c);
        }
        cg_load_pc(c, RSI, pc);
        if (CG_OPCODE(instr) == JOP_NEXT) {
            cg_load_slot(c, RAX, CG_IB(instr));
            cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RCX);
            cg_shift_imm(c, CG_W, CG_SHIFT_SAR, RCX, 47);
            cg_cmp_imm(c, RCX, CG_TAG(JANET_FIBER));
            size_t not_fiber = cg_jump_start(c, CC_NE);
            cg_mov_imm64(c, R8, janet_wrap_nil().u64);
            cg_jump_to_stub(c, CG_VM_FIELD(codegen_enter_fiber));
            cg_jump_here(c, not_fiber);
        }
        cg_op_rr(c, CG_W | CG_MOV_STORE, CG_FIBER, RDI);
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_CALL, CG_OPS, CG_SLOT(CG_OPCODE(instr)));
        cg_reload_stack(c);
        if (cc != CC_ALWAYS) cg_jump_here(c, has_value);
    }
    if (target == TO_LOOP_SLOW && cg_in_loop(c, next))
        cg_jump_to(c, CC_ALWAYS, TO_LOOP_GUARD, next);
    else
        cg_jump_to(c, CC_ALWAYS, TO_INSTRUCTION, next);
}

/* Check and load everything that specialized code takes for granted */
static void cg_compile_guard(Codegen *c, int32_t pc) {
    c->offsets[TO_LOOP_GUARD][pc] = (uint32_t) c->count;
    const SlotSet *numbers = c->numbers + pc;
    for (int32_t slot = cg_set_next(numbers, 0); slot >= 0; slot = cg_set_next(numbers, slot + 1)) {
        int xmm = c->registers[slot];
        cg_op_rm(c, CG_MOVSD_LOAD, xmm, CG_STACK, CG_SLOT(slot));
        cg_op_rr(c, CG_UCOMISD, xmm, xmm);
        cg_jump_to(c, CC_P, TO_INSTRUCTION, pc);
    }
    if (c->needs_space) {
        /* Only what enters through a guard again can change the maximum size of the stack */
        cg_load_argument_position(c);
        cg_op_rm(c, CG_CMP_LOAD, RAX, CG_FIBER, CG_FIELD(JanetFiber, maxstack));
        cg_jump_to(c, CC_GE, TO_INSTRUCTION, pc);
    }
    for (int i = 0; i < CG_ARRAY_COUNT; i++)
        if (c->arrays[i] >= 0) cg_load_array_register(c, i);
    cg_jump_to(c, CC_ALWAYS, TO_LOOP, pc);
}

static void cg_compile_body(Codegen *c) {
    int32_t length = c->def->bytecode_length;
    uint32_t **offsets = c->offsets;

    for (int32_t pc = 0; pc < length; pc++) {
        int32_t next[2];
        int count = cg_successors(c->def, pc, next);
        for (int i = 0; i < count; i++)
            if (next[i] != pc + 1) c->is_target[next[i]] = 1;
    }
    SlotSet captured = cg_captured_slots(c->source);
    cg_find_facts(c, &captured);
    cg_analyze_loops(c);
    cg_compile_instructions(c, 0);
    if (c->loop_depth) cg_compile_instructions(c, 1);
    for (size_t i = 0; i < c->detour_count; i++) cg_compile_detour(c, c->detours + i);
    c->specialize = 0;

    /* Out of line code, in an order such that nothing needs earlier parts */
    for (int32_t pc = 0; pc < length; pc++) {
        int has_own = cg_has_own_slow_path(c, pc);
        if (cg_is_inlined(c, pc) && !has_own) {
            if (!(c->needed[pc] & (1 << TO_SLOW | 1 << TO_LOOP_SLOW | 1 << TO_INTERPRETER))) continue;
            offsets[TO_SLOW][pc] = (uint32_t) c->count;
            offsets[TO_LOOP_SLOW][pc] = (uint32_t) c->count;
            offsets[TO_INTERPRETER][pc] = (uint32_t) c->count;
            cg_leave_inlined(c, pc);
            continue;
        }
        if (cg_is_replacement(c, pc) && !has_own) {
            if (!(c->needed[pc] & (1 << TO_SLOW | 1 << TO_LOOP_SLOW | 1 << TO_INTERPRETER))) continue;
            int32_t regular = cg_find_regular(c, pc);
            offsets[TO_SLOW][pc] = (uint32_t) c->count;
            offsets[TO_LOOP_SLOW][pc] = (uint32_t) c->count;
            offsets[TO_INTERPRETER][pc] = (uint32_t) c->count;
            cg_jump_to(c, CC_ALWAYS, TO_INSTRUCTION, regular);
            continue;
        }
        if (c->needed[pc] & (1 << TO_SLOW)) cg_compile_slow(c, pc, TO_SLOW);
        if (c->needed[pc] & (1 << TO_LOOP_SLOW)) cg_compile_slow(c, pc, TO_LOOP_SLOW);
    }

    for (int32_t pc = 0; pc < length; pc++) {
        /* Also continue in specialized code after calls, other fibers and the interpreter */
        uint32_t previous = pc > 0 ? CG_OPCODE(c->def->bytecode[pc - 1]) : JOP_NOOP;
        int from_outside = pc > 0 && cg_in_loop(c, pc) && !cg_is_inlined(c, pc - 1) &&
                           (previous == JOP_CALL || previous == JOP_RESUME ||
                            previous == JOP_SIGNAL || previous == JOP_NEXT ||
                            (c->needed[pc - 1] & (1 << TO_INTERPRETER)));
        if (from_outside || (c->needed[pc] & (1 << TO_LOOP_GUARD))) cg_compile_guard(c, pc);
    }

    for (int32_t pc = 0; pc < length; pc++) {
        if (!(c->needed[pc] & (1 << TO_INTERPRETER)) || cg_is_inlined(c, pc) || cg_is_replacement(c, pc)) continue;
        offsets[TO_INTERPRETER][pc] = (uint32_t) c->count;
        cg_load_pc(c, RAX, pc);
        cg_op_rm(c, CG_W | CG_MOV_STORE, RAX, CG_STACK, CG_FRAME(pc));
        cg_jump_to_stub(c, CG_VM_FIELD(codegen_exit));
    }

    for (size_t i = 0; i < c->fixup_count; i++) {
        Fixup *fixup = c->fixups + i;
        cg_jump_patch(c, fixup->position, offsets[fixup->target][fixup->pc]);
    }

    /* The offsets of instructions are now for use by callers */
    for (int32_t pc = 0; pc < length; pc++)
        if (offsets[TO_LOOP_GUARD][pc] != CG_NO_OFFSET)
            offsets[TO_INSTRUCTION][pc] = offsets[TO_LOOP_GUARD][pc];

    cg_free_loops(c);
}

/*
 * Inlining
 */

static int cg_compile_def(JanetFuncDef *def);

/* The most instructions that a function can have to be inlined, that one call can
 * turn into, and that inlining can add to a caller */
#define CG_INLINE_LENGTH 24
#define CG_INLINE_TREE 128
#define CG_INLINE_TOTAL 2048

/* Fields of an instruction that are slots */
enum {
    SLOT_A = 1,
    SLOT_B = 2,
    SLOT_C = 4,
    SLOT_D = 8,
    SLOT_E = 16
};

/* Get the slots of an instruction that can be a part of inlined code, or -1. This
 * includes everything that has a fast path, does not leave the function and does
 * not need its frame. */
static int cg_inline_slots(uint32_t instr) {
    switch (CG_OPCODE(instr)) {
        default:
            return -1;
        case JOP_NOOP:
        case JOP_JUMP:
        case JOP_RETURN_NIL:
            return 0;
        case JOP_LOAD_INTEGER:
        case JOP_LOAD_CONSTANT:
        case JOP_LOAD_UPVALUE:
        case JOP_JUMP_IF:
        case JOP_JUMP_IF_NOT:
        case JOP_JUMP_IF_NIL:
        case JOP_JUMP_IF_NOT_NIL:
        case CG_EXPECT_NATIVE:
            return SLOT_A;
        case JOP_RETURN:
        case JOP_LOAD_NIL:
        case JOP_LOAD_TRUE:
        case JOP_LOAD_FALSE:
            return SLOT_D;
        case JOP_MOVE_NEAR:
        case JOP_MOVE_FAR:
        case JOP_LENGTH:
            return SLOT_A | SLOT_E;
        case JOP_ADD_IMMEDIATE:
        case JOP_SUBTRACT_IMMEDIATE:
        case JOP_MULTIPLY_IMMEDIATE:
        case JOP_DIVIDE_IMMEDIATE:
        case JOP_SHIFT_LEFT_IMMEDIATE:
        case JOP_SHIFT_RIGHT_IMMEDIATE:
        case JOP_GREATER_THAN_IMMEDIATE:
        case JOP_LESS_THAN_IMMEDIATE:
        case JOP_EQUALS_IMMEDIATE:
        case JOP_NOT_EQUALS_IMMEDIATE:
        case JOP_GET_INDEX:
        case JOP_PUT_INDEX:
        case CG_INTRINSIC:
            return SLOT_A | SLOT_B;
        case JOP_ADD:
        case JOP_SUBTRACT:
        case JOP_MULTIPLY:
        case JOP_DIVIDE:
        case JOP_DIVIDE_FLOOR:
        case JOP_MODULO:
        case JOP_REMAINDER:
        case JOP_BAND:
        case JOP_BOR:
        case JOP_BXOR:
        case JOP_SHIFT_LEFT:
        case JOP_SHIFT_RIGHT:
        case JOP_GREATER_THAN:
        case JOP_GREATER_THAN_EQUAL:
        case JOP_LESS_THAN:
        case JOP_LESS_THAN_EQUAL:
        case JOP_EQUALS:
        case JOP_NOT_EQUALS:
        case JOP_IN:
        case JOP_GET:
        case JOP_PUT:
        case JOP_NEXT:
        case CG_LOOKUP:
            return SLOT_A | SLOT_B | SLOT_C;
    }
}

/* Check if a function can be inlined at base. Without backward jumps there is no
 * need to check for interrupts. */
static int cg_can_inline(const JanetFuncDef *def, int32_t base) {
    int32_t length = def->bytecode_length;
    if (length > CG_INLINE_LENGTH ||
            (def->flags & JANET_FUNCDEF_FLAG_VARARG) ||
            def->min_arity != def->arity ||
            def->max_arity != def->arity ||
            base + def->slotcount > CG_TRACKED_SLOTS) return 0;
    for (int32_t pc = 0; pc < length; pc++) {
        int32_t next[2];
        uint32_t instr = def->bytecode[pc];
        int count = cg_successors(def, pc, next);
        for (int i = 0; i < count; i++)
            if (next[i] <= pc || next[i] >= length) return 0;
        if (CG_OPCODE(instr) == JOP_LOAD_CONSTANT && (int32_t) CG_IE(instr) >= def->constants_length) return 0;
        if (CG_OPCODE(instr) == JOP_LOAD_UPVALUE && (int32_t) CG_IB(instr) >= def->environments_length) return 0;
    }
    switch (CG_OPCODE(def->bytecode[length - 1])) {
        default:
            return 0; /* Goes on after the end */
        case JOP_RETURN:
        case JOP_RETURN_NIL:
        case JOP_TAILCALL:
        case JOP_ERROR:
            return 1;
    }
}

/* Get the instruction that does the same as an operator from the core library with
 * some number of arguments, or JOP_NOOP. As in the bytecode compiler, a tag in the
 * funcdef identifies operators. */
static uint32_t cg_find_operator(const JanetFuncDef *def, int32_t argument_count) {
    if (argument_count != 2) return JOP_NOOP;
    switch (def->flags & JANET_FUNCDEF_FLAG_TAG) {
        default:
            return JOP_NOOP;
        case JANET_FUN_ADD:
            return JOP_ADD;
        case JANET_FUN_SUBTRACT:
            return JOP_SUBTRACT;
        case JANET_FUN_MULTIPLY:
            return JOP_MULTIPLY;
        case JANET_FUN_DIVIDE:
            return JOP_DIVIDE;
        case JANET_FUN_DIVIDE_FLOOR:
            return JOP_DIVIDE_FLOOR;
        case JANET_FUN_MODULO:
            return JOP_MODULO;
        case JANET_FUN_REMAINDER:
            return JOP_REMAINDER;
        case JANET_FUN_BAND:
            return JOP_BAND;
        case JANET_FUN_BOR:
            return JOP_BOR;
        case JANET_FUN_BXOR:
            return JOP_BXOR;
        case JANET_FUN_LSHIFT:
            return JOP_SHIFT_LEFT;
        case JANET_FUN_RSHIFT:
            return JOP_SHIFT_RIGHT;
        case JANET_FUN_GT:
            return JOP_GREATER_THAN;
        case JANET_FUN_LT:
            return JOP_LESS_THAN;
        case JANET_FUN_GTE:
            return JOP_GREATER_THAN_EQUAL;
        case JANET_FUN_LTE:
            return JOP_LESS_THAN_EQUAL;
        case JANET_FUN_EQ:
            return JOP_EQUALS;
        case JANET_FUN_NEQ:
            return JOP_NOT_EQUALS;
        case JANET_FUN_GET:
            return JOP_GET;
    }
}

/* The instructions of a call that can be inlined: any number of pushes, loading
 * the function unless it is already in a slot, and the call. */
typedef struct {
    const JanetFunction *func; /* NULL if not constant */
    uint32_t arguments[CG_KNOWN_CALL_ARITY];
    int32_t argument_count;
    uint32_t callee; /* Slot */
    int32_t load;    /* pc of the first instruction after the pushes */
    int32_t call;
} InlineCall;

static int cg_match_inline_call(const JanetFuncDef *def, int32_t pc, InlineCall *call) {
    int32_t argc = 0;
    int32_t start = pc;
    for (;; pc++) {
        if (pc >= def->bytecode_length || argc + 3 > CG_KNOWN_CALL_ARITY) return 0;
        uint32_t instr = def->bytecode[pc];
        if (CG_OPCODE(instr) == JOP_PUSH) {
            if (CG_ID(instr) > 0xFFFF) return 0;
            call->arguments[argc++] = CG_ID(instr);
        } else if (CG_OPCODE(instr) == JOP_PUSH_2) {
            call->arguments[argc++] = CG_IA(instr);
            call->arguments[argc++] = CG_IE(instr);
        } else if (CG_OPCODE(instr) == JOP_PUSH_3) {
            call->arguments[argc++] = CG_IA(instr);
            call->arguments[argc++] = CG_IB(instr);
            call->arguments[argc++] = CG_IC(instr);
        } else {
            break;
        }
    }

    /* A constant, a captured variable, or a global variable, which is an array */
    uint32_t load = def->bytecode[pc];
    int is_constant = CG_OPCODE(load) == JOP_LOAD_CONSTANT;
    call->load = pc;
    call->func = NULL;
    if (is_constant || CG_OPCODE(load) == JOP_LOAD_UPVALUE) {
        if (++pc >= def->bytecode_length) return 0;
        if (is_constant && (int32_t) CG_IE(load) >= def->constants_length) return 0;
        if (is_constant && janet_checktype(def->constants[CG_IE(load)], JANET_FUNCTION)) {
            call->func = janet_unwrap_function(def->constants[CG_IE(load)]);
            janet_funcdef_load(call->func->def);
        } else if (is_constant) {
            uint32_t get = def->bytecode[pc];
            if (CG_OPCODE(get) != JOP_GET_INDEX || CG_IA(get) != CG_IA(load) || CG_IB(get) != CG_IA(load)) return 0;
            if (++pc >= def->bytecode_length) return 0;
        }
    }
    uint32_t instr = def->bytecode[pc];
    if (CG_OPCODE(instr) != JOP_CALL && CG_OPCODE(instr) != JOP_TAILCALL) return 0;
    call->callee = CG_OPCODE(instr) == JOP_CALL ? CG_IE(instr) : CG_ID(instr);
    call->argument_count = argc;
    call->call = pc;
    if (call->load < pc && CG_IA(load) != call->callee) return 0;
    if (call->func) return call->func->def->arity == argc;
    if (call->callee > 0xFFFF) return 0;
    if (pc == start) {
        /* Without arguments, or there is something else between those and the call */
        Janet constant;
        if (cg_find_callee(def, pc, call->callee, &constant) != CALLEE_ANY || cg_calls_native(def, pc)) return 0;
    }
    /* It has to be possible to start over with the pushes */
    for (int32_t i = 0; call->load < pc && i < argc; i++)
        if (call->arguments[i] == call->callee) return 0;
    return 1;
}

/* Add the slots that an instruction reads */
static void cg_add_operands(SlotSet *set, uint32_t instr, int32_t written) {
    int slots = cg_inline_slots(instr);
    if (slots < 0) return;
    if (written >= 0) slots &= ~(CG_OPCODE(instr) == JOP_MOVE_FAR ? SLOT_E : SLOT_A | SLOT_D);
    if (slots & SLOT_A) cg_set_add(set, CG_IA(instr));
    if (slots & SLOT_B) cg_set_add(set, CG_IB(instr));
    if (slots & SLOT_C) cg_set_add(set, CG_IC(instr));
    if (slots & SLOT_D) cg_set_add(set, CG_ID(instr));
    if (slots & SLOT_E) cg_set_add(set, CG_IE(instr));
}

static void *cg_calloc(size_t count, size_t size) {
    void *mem = janet_calloc(count, size);
    if (NULL == mem) {
        JANET_OUT_OF_MEMORY;
    }
    return mem;
}

/* Get the slots of an inlined function besides the arguments */
static SlotSet cg_local_slots(const Inlined *site) {
    SlotSet slots = { {0} };
    for (int32_t i = site->def->arity; i < site->def->slotcount; i++) cg_set_add(&slots, site->base + i);
    return slots;
}

/* Find the slots of inlined functions that have no value yet at each instruction
 * that replaces a call, from start to end. */
static void cg_find_unset(Codegen *c, int32_t start, int32_t end) {
    const JanetFuncDef *def = c->def;
    SlotSet *always = cg_calloc((size_t)(end - start), sizeof(SlotSet)); /* Set on all paths to an instruction */
    SlotSet *sometimes = c->unset + start; /* Set on any path */
    memset(always + 1, 0xFF, (size_t)(end - start - 1) * sizeof(SlotSet));
    for (int32_t pc = start; pc < end; pc++) {
        int32_t next[2];
        uint32_t instr = def->bytecode[pc];
        SlotSet *all = always + (pc - start);
        SlotSet *some = sometimes + (pc - start);
        if (CG_OPCODE(instr) == CG_ENTER) {
            /* Forget about earlier calls that used the same slots */
            const Inlined *site = c->inlined + c->sites[pc] - 1;
            for (int32_t slot = site->base + site->def->arity; slot < CG_TRACKED_SLOTS; slot++) {
                cg_set_remove(all, slot);
                cg_set_remove(some, slot);
            }
        }
        int32_t written = cg_effects(def, instr).written;
        SlotSet all_after = *all, some_after = *some;
        cg_set_add(&all_after, written);
        cg_set_add(&some_after, written);
        int count = cg_successors(def, pc, next);
        for (int i = 0; i < count; i++) {
            if (next[i] >= end) continue;
            cg_set_intersect(always + (next[i] - start), &all_after);
            cg_set_union(sometimes + (next[i] - start), &some_after);
        }
    }
    for (int32_t pc = start; pc < end; pc++) {
        uint32_t instr = def->bytecode[pc];
        SlotSet *some = sometimes + (pc - start);
        SlotSet *all = always + (pc - start);
        SlotSet used = *some;
        SlotSet unset = { {0} };
        cg_add_operands(&used, instr, cg_effects(def, instr).written);
        for (int32_t i = c->sites[pc] - 1; i >= 0; i = c->inlined[i].parent) {
            Inlined *site = c->inlined + i;
            SlotSet locals = cg_local_slots(site);
            for (int word = 0; word < CG_TRACKED_SLOTS / 64; word++) {
                site->nil_before.bits[word] |= locals.bits[word] & used.bits[word] & ~all->bits[word];
                unset.bits[word] |= locals.bits[word] & ~some->bits[word];
            }
        }
        *some = unset;
    }
    janet_free(always);
}

/* Move the slots of an instruction by base */
static uint32_t cg_move_slots(uint32_t instr, uint32_t base) {
    int slots = cg_inline_slots(instr);
    if (slots & SLOT_A) instr += base << 8;
    if (slots & SLOT_B) instr += base << 16;
    if (slots & SLOT_C) instr += base << 24;
    if (slots & SLOT_D) instr += base << 8;
    if (slots & SLOT_E) instr += base << 16;
    return instr;
}

static int cg_is_jump(uint32_t instr) {
    switch (CG_OPCODE(instr)) {
        default:
            return 0;
        case JOP_JUMP:
        case JOP_JUMP_IF:
        case JOP_JUMP_IF_NOT:
        case JOP_JUMP_IF_NIL:
        case JOP_JUMP_IF_NOT_NIL:
            return 1;
    }
}

/* Change the offset of a jump, including CG_INLINE */
static uint32_t cg_set_jump(uint32_t instr, int32_t offset) {
    if (CG_OPCODE(instr) == JOP_JUMP) return JOP_JUMP | (uint32_t) offset << 8;
    return (instr & 0xFFFF) | (uint32_t) offset << 16;
}

/* Add an instruction to def, and return its pc. site is an index in inlined or -1. */
static int32_t cg_add_instruction(Codegen *c, uint32_t instr, int32_t origin, int32_t site) {
    JanetFuncDef *def = c->def;
    int32_t pc = def->bytecode_length++;
    size_t count = (size_t) def->bytecode_length;
    size_t capacity = c->instruction_capacity;
    def->bytecode = cg_grow(def->bytecode, &capacity, count, sizeof(uint32_t));
    capacity = c->instruction_capacity;
    c->origins = cg_grow(c->origins, &capacity, count, sizeof(int32_t));
    capacity = c->instruction_capacity;
    c->sites = cg_grow(c->sites, &capacity, count, sizeof(int32_t));
    capacity = c->instruction_capacity;
    c->pushed = cg_grow(c->pushed, &capacity, count, sizeof(int32_t));
    c->instruction_capacity = capacity;
    def->bytecode[pc] = instr;
    c->origins[pc] = origin;
    c->sites[pc] = site + 1;
    c->pushed[pc] = c->pushed_count;
    return pc;
}

/* Where inlined functions return to. The jumps to there form a list, with each of
 * them containing the pc of the one before instead of an offset. */
typedef struct {
    uint32_t result; /* Slot for the value */
    int32_t last;    /* pc of the last jump, or -1 */
} InlineReturn;

static void cg_add_return(Codegen *c, InlineReturn *ret, int32_t origin, int32_t site) {
    ret->last = cg_add_instruction(c, JOP_JUMP | (uint32_t) ret->last << 8, origin, site);
}

/* Return to the next instruction */
static void cg_return_here(Codegen *c, const InlineReturn *ret) {
    uint32_t *bytecode = c->def->bytecode;
    for (int32_t pc = ret->last; pc >= 0;) {
        int32_t previous = CG_IDS(bytecode[pc]);
        bytecode[pc] = cg_set_jump(JOP_JUMP, c->def->bytecode_length - pc);
        pc = previous;
    }
}

/* Check if a function can be inlined as part of a tree of calls that starts at pc
 * tree, and make sure that it has machine code to go on with. */
static int cg_accepts_call(const Codegen *c, JanetFuncDef *def, int32_t argument_count, int32_t parent, int32_t base,
                           int32_t tree) {
    int32_t depth = 1;
    if (def == c->source) return 0;
    for (int32_t i = parent; i >= 0; i = c->inlined[i].parent) {
        if (c->inlined[i].def == def || ++depth > CG_INLINE_DEPTH) return 0;
    }
    /* Returning takes two instructions, and calls add up to 7 to their pushes */
    int32_t length = c->def->bytecode_length - tree + 3 * def->bytecode_length + def->arity + 7;
    if (cg_find_operator(def, argument_count) != JOP_NOOP) {
        return length - 3 * def->bytecode_length <= CG_INLINE_TREE &&
               base + def->slotcount <= CG_TRACKED_SLOTS &&
               cg_compile_def(def);
    }
    return length <= CG_INLINE_TREE &&
           c->def->constants_length + def->constants_length <= INT16_MAX &&
           cg_can_inline(def, base) &&
           cg_compile_def(def);
}

static void cg_inline_callee(Codegen *c, const JanetFunction *func, const JanetFuncDef *callee, int32_t call,
                             int32_t parent, int32_t base, int32_t tree, InlineReturn *ret);

static void cg_load_callee(Codegen *c, const InlineCall *call, int32_t origin, int32_t parent) {
    const JanetFuncDef *caller = parent < 0 ? c->source : c->inlined[parent].def;
    uint32_t caller_base = parent < 0 ? 0 : (uint32_t) c->inlined[parent].base;
    uint32_t constants = parent < 0 ? 0 : (uint32_t) c->inlined[parent].constants;
    for (int32_t pc = call->load; pc < call->call; pc++) {
        uint32_t load = cg_move_slots(caller->bytecode[pc], caller_base);
        if (CG_OPCODE(load) == JOP_LOAD_CONSTANT) load += constants << 16;
        cg_add_instruction(c, load, origin, parent);
    }
}

static void cg_move_arguments(Codegen *c, const InlineCall *call, int32_t origin, int32_t parent, int32_t base) {
    uint32_t caller_base = parent < 0 ? 0 : (uint32_t) c->inlined[parent].base;
    for (int32_t i = 0; i < call->argument_count; i++) {
        uint32_t argument = call->arguments[i] + caller_base;
        cg_add_instruction(c, JOP_MOVE_NEAR | (uint32_t)(base + i) << 8 | argument << 16, origin, parent);
    }
    if (!call->func) {
        uint32_t function_slot = (uint32_t) CG_FUNCTION_SLOT(base);
        cg_add_instruction(c, JOP_MOVE_NEAR | function_slot << 8 | (call->callee + caller_base) << 16, origin, parent);
    }
}

/* Add everything in front of a constant function. origin is the pc of the first push. */
static void cg_prepare_constant(Codegen *c, const InlineCall *call, int32_t origin, int32_t parent, int32_t base) {
    const JanetFuncDef *caller = parent < 0 ? c->source : c->inlined[parent].def;
    /* The arguments come first, as one of them can be in the same slot */
    cg_move_arguments(c, call, origin, parent, base);
    /* The frame of the caller contains the function, unless that replaces it */
    if (CG_OPCODE(caller->bytecode[call->call]) == JOP_CALL) cg_load_callee(c, call, origin, parent);
}

/* Get the value for a key instead of calling a data structure with it */
static void cg_inline_lookup(Codegen *c, const InlineCall *call, int32_t origin, int32_t parent, InlineReturn *ret) {
    uint32_t caller_base = parent < 0 ? 0 : (uint32_t) c->inlined[parent].base;
    uint32_t data = call->callee + caller_base;
    uint32_t key = call->arguments[0] + caller_base;
    c->replaced++;
    int32_t expect = cg_add_instruction(c, CG_EXPECT_DATA | data << 8, origin, parent);
    cg_add_instruction(c, JOP_IN | ret->result << 8 | data << 16 | key << 24, origin, parent);
    cg_add_return(c, ret, origin, parent);
    c->def->bytecode[expect] = cg_set_jump(c->def->bytecode[expect], c->def->bytecode_length - expect);
}

/* If a call has only slots that instructions with three of them can use */
static int cg_can_look_up(const Codegen *c, const JanetCallProfile *profile, const InlineCall *call, int32_t parent) {
    uint32_t caller_base = parent < 0 ? 0 : (uint32_t) c->inlined[parent].base;
    return (profile->others >> CG_DATA_TARGET & 1) && call->callee + caller_base <= 0xFF && call->arguments[0] + caller_base <= 0xFF;
}

static int32_t cg_add_site(Codegen *c, const JanetFunction *func, const JanetFuncDef *callee, int32_t call,
                           int32_t parent, int32_t base) {
    const JanetFuncDef *caller = parent < 0 ? c->source : c->inlined[parent].def;
    int32_t index = c->inlined_count++;
    c->replaced++;
    c->inlined = cg_grow(c->inlined, &c->inlined_capacity, (size_t) c->inlined_count, sizeof(Inlined));
    Inlined *site = c->inlined + index;
    memset(site, 0, sizeof(Inlined));
    site->func = func;
    site->def = callee;
    site->parent = parent;
    site->tree_end = c->inlined_count;
    site->call = call;
    site->is_tail = CG_OPCODE(caller->bytecode[call]) == JOP_TAILCALL;
    site->base = base;
    site->constants = c->def->constants_length;
    return index;
}

/* Add calls of the C functions in others, whose arguments cg_move_arguments has moved.
 * Returns the set of what is possible. */
static uint32_t cg_inline_natives(Codegen *c, const InlineCall *call, uint32_t others, int32_t origin,
                                  int32_t parent, InlineReturn *ret) {
    uint32_t caller_base = parent < 0 ? 0 : (uint32_t) c->inlined[parent].base;
    uint32_t callee = call->callee + caller_base;
    uint32_t added = 0;
    if (callee > 0xFF) return 0;
    for (uint32_t target = CG_INTRINSIC_TARGET + JANET_INTRINSIC_COUNT - 1; target >= CG_NATIVE_TARGET; target--) {
        if (!(others >> target & 1)) continue;
        int32_t expect = cg_add_instruction(c, CG_EXPECT_NATIVE | callee << 8, origin, parent);
        if (target >= CG_INTRINSIC_TARGET) {
            uint32_t operand = call->arguments[0] + caller_base;
            if (operand > 0xFF) {
                c->def->bytecode_length = expect;
                continue;
            }
            uint32_t op = target - CG_INTRINSIC_TARGET;
            cg_add_instruction(c, CG_INTRINSIC | ret->result << 8 | operand << 16 | op << 24, origin, parent);
        } else {
            c->pushed_count = call->argument_count;
            cg_add_instruction(c, CG_NATIVE | ret->result << 8, call->call, parent);
            c->pushed_count = 0;
            if (parent < 0) {
                cg_add_instruction(c, CG_COLLECT, origin, parent);
            } else {
                c->can_allocate = 1;
                if (call->argument_count > c->inlined[parent].pushed)
                    c->inlined[parent].pushed = call->argument_count;
            }
        }
        cg_add_return(c, ret, origin, parent);
        c->def->bytecode[expect] = cg_set_jump(c->def->bytecode[expect], c->def->bytecode_length - expect);
        c->replaced++;
        added |= (uint32_t) 1 << target;
    }
    return added;
}

/* Run the instruction for an operator. It belongs to the caller, so that anything
 * besides common cases starts the regular call. */
static void cg_inline_operator(Codegen *c, uint32_t opcode, const JanetFuncDef *callee, int32_t call, int32_t origin,
                               int32_t parent, int32_t base, InlineReturn *ret) {
    int32_t index = cg_add_site(c, NULL, callee, call, parent, base);
    cg_add_instruction(c, CG_ENTER, 0, index);
    uint32_t operands = (uint32_t) base << 16 | (uint32_t)(base + 1) << 24;
    cg_add_instruction(c, opcode | ret->result << 8 | operands, origin, parent);
    cg_add_return(c, ret, origin, parent);
}

static const JanetCallProfile *cg_get_profile(const JanetFuncDef *caller, const InlineCall *call) {
    const JanetMachineCode *mc = caller->machine_code;
    const JanetCallProfile *profile = cg_find_profile(mc->calls, mc->call_count, call->call);
    return profile && profile->argument_count == call->argument_count ? profile : NULL;
}

/* Inline a call inside of an inlined function. Returns 0 if that is not possible. */
static int cg_inline_inner_call(Codegen *c, const InlineCall *call, int32_t origin, int32_t parent, int32_t tree,
                                InlineReturn *ret) {
    const JanetFuncDef *caller = c->inlined[parent].def;
    int32_t base = c->inlined[parent].base + caller->slotcount + JANET_FRAME_SIZE;
    if (call->func) {
        if (!cg_accepts_call(c, call->func->def, call->argument_count, parent, base, tree)) return 0;
        cg_prepare_constant(c, call, origin, parent, base);
        cg_inline_callee(c, call->func, call->func->def, call->call, parent, base, tree, ret);
        return 1;
    }
    const JanetCallProfile *profile = cg_get_profile(caller, call);
    int is_inlined = 0;
    int has_arguments = 0;
    if (!profile) return 0;
    if (cg_can_look_up(c, profile, call, parent)) {
        cg_load_callee(c, call, origin, parent);
        cg_inline_lookup(c, call, origin, parent, ret);
        is_inlined = 1;
    }
    for (int32_t i = 0; i < profile->target_count; i++) {
        JanetFuncDef *target = profile->targets[i];
        if (!cg_accepts_call(c, target, call->argument_count, parent, base, tree)) continue;
        if (!is_inlined) cg_load_callee(c, call, origin, parent);
        if (!has_arguments) cg_move_arguments(c, call, origin, parent, base);
        is_inlined = 1;
        has_arguments = 1;
        int32_t expect = cg_add_instruction(c, CG_EXPECT, origin, parent);
        uint32_t operator = cg_find_operator(target, call->argument_count);
        if (operator != JOP_NOOP) cg_inline_operator(c, operator, target, call->call, origin, parent, base, ret);
        else cg_inline_callee(c, NULL, target, call->call, parent, base, tree, ret);
        c->def->bytecode[expect] = cg_set_jump(CG_EXPECT, c->def->bytecode_length - expect);
    }
    /* At most 3 instructions for each kind, besides those for the arguments */
    int32_t length = c->def->bytecode_length - tree + 3 * (JANET_INTRINSIC_COUNT + 1) + call->argument_count + 7;
    if ((profile->others >> CG_NATIVE_TARGET) && length <= CG_INLINE_TREE &&
            base + call->argument_count <= CG_TRACKED_SLOTS) {
        if (!is_inlined) cg_load_callee(c, call, origin, parent);
        if (!has_arguments) cg_move_arguments(c, call, origin, parent, base);
        is_inlined = 1;
        cg_inline_natives(c, call, profile->others, origin, parent, ret);
    }
    if (is_inlined) cg_add_instruction(c, CG_LEAVE, origin, parent);
    return is_inlined;
}

static int cg_count_pushes(uint32_t instr) {
    switch (CG_OPCODE(instr)) {
        default:
            return 0;
        case JOP_PUSH:
            return 1;
        case JOP_PUSH_2:
            return 2;
        case JOP_PUSH_3:
            return 3;
    }
}

/* Match a call of a constant with one argument, from the push at pc to the call itself,
 * which is the third instruction. Returns CG_INTRINSIC or CG_LOOKUP without its slots, or
 * JOP_NOOP if neither of them does the same. */
static uint32_t cg_match_constant_call(const JanetFuncDef *def, int32_t pc) {
    uint32_t push = def->bytecode[pc];
    if (CG_OPCODE(push) != JOP_PUSH) return JOP_NOOP;
    int is_native = cg_calls_native(def, pc + 2);
    if (!is_native && !cg_calls_constant(def, pc + 2, JANET_TFLAG_INDEXED | JANET_TFLAG_DICTIONARY)) return JOP_NOOP;
    uint32_t load = def->bytecode[pc + 1];
    /* It has to be possible to start over with the push */
    if (CG_ID(push) == CG_IA(load) || CG_ID(push) >= CG_TRACKED_SLOTS) return JOP_NOOP;
    if (!is_native) return CG_LOOKUP;
    JanetIntrinsic op = cg_find_intrinsic(janet_unwrap_cfunction(def->constants[CG_IE(load)]));
    return op == JANET_INTRINSIC_NONE ? JOP_NOOP : CG_INTRINSIC | (uint32_t) op << 24;
}

/* Add instructions that replace such a call */
static void cg_add_constant_call(Codegen *c, uint32_t instr, int32_t origin, int32_t parent, uint32_t result) {
    const JanetFuncDef *caller = parent < 0 ? c->source : c->inlined[parent].def;
    uint32_t base = parent < 0 ? 0 : (uint32_t) c->inlined[parent].base;
    uint32_t constants = parent < 0 ? 0 : (uint32_t) c->inlined[parent].constants;
    uint32_t load = cg_move_slots(caller->bytecode[origin + 1], base);
    uint32_t operand = CG_ID(caller->bytecode[origin]) + base;
    int is_lookup = CG_OPCODE(instr) == CG_LOOKUP;
    /* The frame of the caller contains the callee, unless the result replaces it */
    if (is_lookup || CG_IA(load) != result) cg_add_instruction(c, load + (constants << 16), origin, parent);
    instr |= result << 8 | (is_lookup ? CG_IA(load) << 16 | operand << 24 : operand << 16);
    cg_add_instruction(c, instr, origin, parent);
}

/* What an inlined function pushes for a new data structure or a C function, and other
 * instructions in between. Nothing jumps into or out of that. */
typedef struct {
    int32_t count; /* Number of values */
    int32_t use;   /* pc of the instruction that uses them */
} InlinePushes;

/* Match InlinePushes that start at pc, with something else first only if there are no
 * values */
static int cg_match_pushes(const JanetFuncDef *def, int32_t pc, const uint8_t *is_target, InlinePushes *pushes) {
    pushes->count = 0;
    for (int32_t start = pc; pc < def->bytecode_length; pc++) {
        uint32_t instr = def->bytecode[pc];
        int32_t next[2];
        if (pc > start && is_target[pc]) return 0;
        pushes->use = pc;
        switch (CG_OPCODE(instr)) {
            default:
                pushes->count += cg_count_pushes(instr);
                if (!pushes->count && !cg_calls_native(def, pc + 1)) return 0;
                if (cg_count_pushes(instr)) break;
                if (cg_inline_slots(instr) < 0 || cg_is_jump(instr) || cg_successors(def, pc, next) != 1) return 0;
                break;
            case JOP_MAKE_ARRAY:
            case JOP_MAKE_TUPLE:
            case JOP_MAKE_BRACKET_TUPLE:
                return 1;
            case JOP_MAKE_TABLE:
            case JOP_MAKE_STRUCT:
                return !(pushes->count & 1);
            case JOP_CALL:
            case JOP_TAILCALL:
                return pc > start && cg_calls_native(def, pc);
        }
    }
    return 0;
}

/* Add an instruction of an inlined function, which uses the same slots relative to
 * base and has its constants somewhere else */
static void cg_add_inlined(Codegen *c, uint32_t instr, int32_t pc, int32_t index) {
    const Inlined *site = c->inlined + index;
    instr = cg_move_slots(instr, (uint32_t) site->base);
    if (CG_OPCODE(instr) == JOP_LOAD_CONSTANT) instr += (uint32_t) site->constants << 16;
    cg_add_instruction(c, instr, pc, index);
}

/* Add the instructions of a function instead of a call to it. Parts that are not
 * possible to inline leave to the function itself. */
static void cg_inline_callee(Codegen *c, const JanetFunction *func, const JanetFuncDef *callee, int32_t call,
                             int32_t parent, int32_t base, int32_t tree, InlineReturn *ret) {
    int32_t starts[CG_INLINE_LENGTH];
    uint8_t is_reached[CG_INLINE_LENGTH + 1] = {1};
    uint8_t is_target[CG_INLINE_LENGTH] = {0};

    int32_t index = cg_add_site(c, func, callee, call, parent, base);
    if (callee->constants_length) {
        c->def->constants_length += callee->constants_length;
        c->def->constants = cg_grow(c->def->constants, &c->constant_capacity,
                                    (size_t) c->def->constants_length, sizeof(Janet));
        memcpy(c->def->constants + c->inlined[index].constants, callee->constants,
               (size_t) callee->constants_length * sizeof(Janet));
    }
    cg_add_instruction(c, CG_ENTER, 0, index);

    for (int32_t pc = 0; pc < callee->bytecode_length; pc++) {
        int32_t next[2];
        if (cg_successors(callee, pc, next) && next[0] != pc + 1) is_target[next[0]] = 1;
    }
    for (int32_t pc = 0; pc < callee->bytecode_length; pc++) {
        if (!is_reached[pc]) continue;
        uint32_t instr = callee->bytecode[pc];
        InlineCall inner;
        starts[pc] = c->def->bytecode_length;
        if (cg_match_inline_call(callee, pc, &inner)) {
            int is_split = 0;
            uint32_t call_instr = callee->bytecode[inner.call];
            int is_tail = CG_OPCODE(call_instr) == JOP_TAILCALL;
            InlineReturn inner_ret;
            inner_ret.result = CG_IA(call_instr) + (uint32_t) base;
            inner_ret.last = -1;
            for (int32_t i = pc + 1; i <= inner.call; i++) is_split |= is_target[i];
            if (!is_split && cg_inline_inner_call(c, &inner, pc, index, tree, is_tail ? ret : &inner_ret)) {
                if (!is_tail) {
                    cg_return_here(c, &inner_ret);
                    is_reached[inner.call + 1] = 1;
                }
                pc = inner.call;
                continue;
            }
        }
        uint32_t replacement = cg_match_constant_call(callee, pc);
        if (replacement != JOP_NOOP && !is_target[pc + 1] && !is_target[pc + 2]) {
            uint32_t call_instr = callee->bytecode[pc + 2];
            if (CG_OPCODE(call_instr) == JOP_TAILCALL) {
                cg_add_constant_call(c, replacement, pc, index, ret->result);
                cg_add_return(c, ret, pc, index);
            } else {
                cg_add_constant_call(c, replacement, pc, index, CG_IA(call_instr) + (uint32_t) base);
                is_reached[pc + 3] = 1;
            }
            pc += 2;
            continue;
        }
        InlinePushes pushed;
        int32_t values = base + callee->slotcount + JANET_FRAME_SIZE;
        if (cg_match_pushes(callee, pc, is_target, &pushed) && values + pushed.count <= CG_TRACKED_SLOTS) {
            /* The values go where pushing them would put them */
            for (; pc < pushed.use; pc++) {
                instr = callee->bytecode[pc];
                int pushes = cg_count_pushes(instr);
                uint32_t slots[3] = {CG_IA(instr), CG_IB(instr), CG_IC(instr)};
                if (pushes == 1) slots[0] = CG_ID(instr);
                if (pushes == 2) slots[1] = CG_IE(instr);
                for (int i = 0; i < pushes; i++) {
                    uint32_t from = slots[i] + (uint32_t) base;
                    uint32_t to = (uint32_t)(values + c->pushed_count);
                    cg_add_instruction(c, JOP_MOVE_NEAR | to << 8 | from << 16, pc, index);
                    c->pushed_count++;
                }
                if (!pushes) cg_add_inlined(c, instr, pc, index);
            }
            instr = callee->bytecode[pc];
            if (CG_OPCODE(instr) == JOP_TAILCALL) {
                cg_add_instruction(c, CG_NATIVE | ret->result << 8, pc, index);
            } else if (CG_OPCODE(instr) == JOP_CALL) {
                cg_add_instruction(c, CG_NATIVE | (CG_IA(instr) + (uint32_t) base) << 8, pc, index);
            } else {
                uint32_t operands = (uint32_t) values << 16 | (uint32_t) pushed.count << 24;
                cg_add_instruction(c, CG_MAKE | (CG_ID(instr) + (uint32_t) base) << 8 | operands, pc, index);
            }
            c->pushed_count = 0;
            if (pushed.count > c->inlined[index].pushed) c->inlined[index].pushed = pushed.count;
            c->can_allocate = 1;
            if (CG_OPCODE(instr) == JOP_TAILCALL) cg_add_return(c, ret, pc, index);
            else is_reached[pc + 1] = 1;
        } else if (cg_inline_slots(instr) < 0) {
            cg_add_instruction(c, CG_LEAVE, pc, index);
        } else if (CG_OPCODE(instr) == JOP_RETURN || CG_OPCODE(instr) == JOP_RETURN_NIL) {
            uint32_t value = CG_ID(instr) + (uint32_t) base;
            cg_add_instruction(c, CG_OPCODE(instr) == JOP_RETURN
                               ? JOP_MOVE_NEAR | ret->result << 8 | value << 16
                               : JOP_LOAD_NIL | ret->result << 8, pc, index);
            cg_add_return(c, ret, pc, index);
        } else {
            int32_t next[2];
            int count = cg_successors(callee, pc, next);
            for (int i = 0; i < count; i++) is_reached[next[i]] = 1;
            cg_add_inlined(c, instr, pc, index);
        }
    }
    for (int32_t pc = 0; pc < callee->bytecode_length; pc++) {
        int32_t next[2];
        if (!is_reached[pc] || !cg_is_jump(callee->bytecode[pc])) continue;
        cg_successors(callee, pc, next);
        uint32_t *copy = c->def->bytecode + starts[pc];
        *copy = cg_set_jump(*copy, starts[next[0]] - starts[pc]);
    }
    c->inlined[index].tree_end = c->inlined_count;
}

/* Check if inlined code from start to the end of def can get to the end without
 * leaving. Otherwise it would only be a detour. */
static int cg_can_return(const Codegen *c, int32_t start) {
    const JanetFuncDef *def = c->def;
    int32_t end = def->bytecode_length;
    uint8_t *is_reached = cg_calloc((size_t)(end - start) + 1, 1);
    is_reached[0] = 1;
    for (int32_t pc = start; pc < end; pc++) {
        int32_t next[2];
        if (!is_reached[pc - start]) continue;
        int count = cg_successors(def, pc, next);
        for (int i = 0; i < count; i++) is_reached[next[i] - start] = 1;
    }
    int result = is_reached[end - start];
    janet_free(is_reached);
    return result;
}

static void cg_free_inlined(Codegen *c) {
    if (c->def == c->source) return;
    janet_free(c->def->bytecode);
    janet_free(c->def->constants);
    janet_free(c->def);
    janet_free(c->origins);
    janet_free(c->sites);
    janet_free(c->pushed);
    janet_free(c->unset);
    janet_free(c->inlined);
}

/* Inline a function for a call in source. Returns 0 without any change if that is
 * not possible or useful. Otherwise jumps to *end return from the call. */
static int cg_inline_outer_callee(Codegen *c, const InlineCall *call, JanetFuncDef *callee, int32_t origin,
                                  int32_t *end) {
    int32_t start = c->def->bytecode_length;
    int32_t constants_length = c->def->constants_length;
    int32_t inlined_count = c->inlined_count;
    int32_t replaced = c->replaced;
    int32_t base = c->source->slotcount + JANET_FRAME_SIZE;
    InlineReturn ret;
    ret.result = CG_IA(c->source->bytecode[call->call]);
    ret.last = -1;
    c->can_allocate = 0;
    if (!cg_accepts_call(c, callee, call->argument_count, -1, base, start)) return 0;
    uint32_t operator = cg_find_operator(callee, call->argument_count);
    if (operator != JOP_NOOP) cg_inline_operator(c, operator, callee, call->call, origin, -1, base, &ret);
    else cg_inline_callee(c, call->func, callee, call->call, -1, base, start, &ret);
    cg_return_here(c, &ret);
    if (c->can_allocate) {
        cg_add_instruction(c, CG_COLLECT, origin, -1);
        cg_add_instruction(c, cg_set_jump(JOP_JUMP, 1), origin, -1);
    }
    *end = c->def->bytecode_length;
    if (cg_can_return(c, start)) return 1;
    c->def->bytecode_length = start;
    c->def->constants_length = constants_length;
    c->inlined_count = inlined_count;
    c->replaced = replaced;
    return 0;
}

/* Replace a call in source that starts at pc, by everything up to the regular call.
 * Returns 0 without any change if there is nothing to inline. */
static int cg_inline_outer_call(Codegen *c, const InlineCall *call, int32_t pc) {
    JanetFuncDef *def = c->def;
    JanetCallProfile *profile = cg_find_profile(c->calls, c->call_count, call->call);
    int32_t replaced = c->replaced;
    int32_t base = c->source->slotcount + JANET_FRAME_SIZE;
    int32_t start = def->bytecode_length;
    int32_t starts[CG_CALL_TARGETS + 2];
    int32_t ends[CG_CALL_TARGETS + 2];
    int32_t count = 0;
    if (!call->func && (!profile || !(profile->target_count || profile->others) ||
                        profile->argument_count != call->argument_count)) return 0;
    if (base + call->argument_count > CG_TRACKED_SLOTS) return 0;

    if (!call->func && profile->others == (uint32_t) 1 << CG_DATA_TARGET && !profile->target_count &&
            cg_can_look_up(c, profile, call, -1)) {
        cg_load_callee(c, call, pc, -1);
        uint32_t operands = call->callee << 16 | call->arguments[0] << 24;
        cg_add_instruction(c, CG_LOOKUP | CG_IA(c->source->bytecode[call->call]) << 8 | operands, pc, -1);
        cg_add_instruction(c, cg_set_jump(JOP_JUMP, 2 + call->call - pc), pc, -1);
        for (int32_t i = start; i < def->bytecode_length; i++) c->sites[i] = CG_REPLACEMENT;
        profile->inlined = (uint32_t) 1 << CG_DATA_TARGET;
        profile->replaced = 1;
        c->replaced++;
        return 1;
    }

    cg_add_instruction(c, CG_INLINE, pc, -1);
    if (call->func) {
        cg_prepare_constant(c, call, pc, -1, base);
        starts[0] = def->bytecode_length;
        count = cg_inline_outer_callee(c, call, call->func->def, pc, ends);
        if (profile) profile->inlined = (uint32_t) count;
    } else {
        cg_load_callee(c, call, pc, -1);
        if (cg_can_look_up(c, profile, call, -1)) {
            InlineReturn ret;
            ret.result = CG_IA(c->source->bytecode[call->call]);
            ret.last = -1;
            starts[count] = def->bytecode_length;
            cg_inline_lookup(c, call, pc, -1, &ret);
            cg_return_here(c, &ret);
            ends[count++] = def->bytecode_length;
            profile->inlined |= (uint32_t) 1 << CG_DATA_TARGET;
        }
        cg_move_arguments(c, call, pc, -1, base);
        for (int32_t i = 0; i < profile->target_count; i++) {
            int32_t expect = cg_add_instruction(c, CG_EXPECT, pc, -1);
            starts[count] = expect + 1;
            if (cg_inline_outer_callee(c, call, profile->targets[i], pc, ends + count)) {
                def->bytecode[expect] = cg_set_jump(CG_EXPECT, ends[count] - expect);
                profile->inlined |= (uint32_t) 1 << i;
                count++;
            } else {
                def->bytecode_length = expect;
            }
        }
        InlineReturn ret;
        ret.result = CG_IA(c->source->bytecode[call->call]);
        ret.last = -1;
        starts[count] = def->bytecode_length;
        uint32_t natives = cg_inline_natives(c, call, profile->others, pc, -1, &ret);
        if (natives) {
            profile->inlined |= natives;
            cg_return_here(c, &ret);
            ends[count++] = def->bytecode_length;
        }
    }
    if (!count) {
        def->bytecode_length = start;
        return 0;
    }
    if (profile) profile->replaced = c->replaced - replaced;
    if (!call->func) {
        cg_add_instruction(c, CG_PUSHED | (uint32_t) call->argument_count << 8, pc, -1);
        cg_add_instruction(c, cg_set_jump(JOP_JUMP, 1 + call->call - pc), pc, -1);
    }

    int32_t regular = def->bytecode_length;
    for (int32_t i = start; i < regular; i++)
        if (!c->sites[i]) c->sites[i] = CG_REPLACEMENT;

    /* Go on after the regular call */
    int32_t after = regular + call->call - pc + 1;
    def->bytecode[start] = cg_set_jump(CG_INLINE, regular - start);
    for (int32_t i = 0; i < count; i++) {
        for (int32_t j = starts[i]; j < ends[i]; j++)
            if (CG_OPCODE(def->bytecode[j]) == JOP_JUMP && j + CG_IDS(def->bytecode[j]) == ends[i])
                def->bytecode[j] = cg_set_jump(JOP_JUMP, after - j);
    }
    return 1;
}

/* Replace def by a copy with inlined functions, if there are any. Returns where
 * each instruction of the source starts, or NULL without any change. */
static int32_t *cg_inline_calls(Codegen *c) {
    JanetFuncDef *source = c->def;
    InlineCall call;
    int32_t length = source->bytecode_length;
    int is_useful = 0;
    for (int32_t pc = 0; pc < length && !is_useful; pc++)
        is_useful = (cg_match_inline_call(source, pc, &call) && call.func) || cg_match_constant_call(source, pc);
    for (int32_t i = 0; i < c->call_count; i++) is_useful |= c->calls[i].target_count > 0 || c->calls[i].others;
    /* All offsets of jumps and constants have to fit 16 bits */
    if (!is_useful || length > INT16_MAX - 2 * CG_INLINE_TOTAL) return NULL;

    JanetFuncDef *def = cg_calloc(1, sizeof(JanetFuncDef));
    int32_t *starts = cg_calloc((size_t) length, sizeof(int32_t));
    *def = *source;
    def->bytecode = NULL;
    def->bytecode_length = 0;
    c->constant_capacity = (size_t) source->constants_length + 1;
    def->constants = cg_calloc(c->constant_capacity, sizeof(Janet));
    if (source->constants_length)
        memcpy(def->constants, source->constants, (size_t) source->constants_length * sizeof(Janet));
    c->def = def;

    int is_changed = 0;

    /* Jumps to a call go to its replacement, which goes on after the regular call */
    for (int32_t pc = 0; pc < length; pc++) {
        int32_t start = def->bytecode_length;
        starts[pc] = start;
        if (start - pc < CG_INLINE_TOTAL &&
                cg_match_inline_call(source, pc, &call) &&
                CG_OPCODE(source->bytecode[call.call]) == JOP_CALL &&
                cg_inline_outer_call(c, &call, pc)) {
            is_changed = 1;
            cg_add_instruction(c, source->bytecode[pc], pc, -1);
            while (++pc <= call.call) starts[pc] = cg_add_instruction(c, source->bytecode[pc], pc, -1);
            pc = call.call;
            continue;
        }
        uint32_t replacement = start - pc < CG_INLINE_TOTAL ? cg_match_constant_call(source, pc) : JOP_NOOP;
        if (replacement != JOP_NOOP && CG_OPCODE(source->bytecode[pc + 2]) == JOP_CALL) {
            cg_add_constant_call(c, replacement, pc, -1, CG_IA(source->bytecode[pc + 2]));
            cg_add_instruction(c, cg_set_jump(JOP_JUMP, 4), pc, -1);
            for (int32_t i = start; i < def->bytecode_length; i++) c->sites[i] = CG_REPLACEMENT;
            is_changed = 1;
            /* The regular call stays in one piece */
            cg_add_instruction(c, source->bytecode[pc], pc, -1);
            for (int i = 0; i < 2; i++) {
                pc++;
                starts[pc] = cg_add_instruction(c, source->bytecode[pc], pc, -1);
            }
            continue;
        }
        cg_add_instruction(c, source->bytecode[pc], pc, -1);
    }
    if (!is_changed) {
        cg_free_inlined(c);
        janet_free(starts);
        c->def = source;
        c->origins = NULL;
        c->sites = NULL;
        c->pushed = NULL;
        c->inlined = NULL;
        return NULL;
    }

    for (int32_t pc = 0; pc < length; pc++) {
        int32_t next[2];
        if (!cg_is_jump(source->bytecode[pc])) continue;
        cg_successors(source, pc, next);
        uint32_t *copy = def->bytecode + starts[pc]; /* a jump never starts a call */
        *copy = cg_set_jump(*copy, starts[next[0]] - starts[pc]);
    }
    c->unset = cg_calloc((size_t) def->bytecode_length, sizeof(SlotSet));
    for (int32_t pc = 0; pc < def->bytecode_length; pc++)
        if (CG_OPCODE(def->bytecode[pc]) == CG_INLINE) cg_find_unset(c, pc + 1, pc + CG_IES(def->bytecode[pc]));
    return starts;
}

/* Guards need up to 5 KB, while everything else about an instruction is well
 * under 1 KB. This keeps all offsets and displacements within 31 bits. */
#define CODEGEN_MAX_INSTRUCTIONS 0x40000

/* Limits the stack space for chains of functions to inline */
#define CG_COMPILE_DEPTH 16

/* The most times that a function is compiled again to inline what its calls call.
 * Functions keep all of their code. */
#define CG_MAX_VERSIONS 8

/* Limits how often to look at callees. Compiling takes about as long as thousands
 * of calls. */
#define CG_SAMPLE_INTERVAL_MIN 512
#define CG_SAMPLE_INTERVAL_MAX (1 << 28)
#define CG_SAMPLE_INTERVAL_FACTOR 64

/* Find the calls in a function that need a profile. Calls of constant functions
 * have their only target from the start. They still need one, as it can take until
 * later to know what those functions call themselves. */
static JanetCallProfile *cg_create_profiles(const JanetFuncDef *def, int32_t *count) {
    JanetCallProfile *calls = NULL;
    size_t capacity = 0;
    int can_inline = cg_can_inline(def, 0);
    int32_t interval = CG_SAMPLE_INTERVAL_FACTOR * def->bytecode_length;
    *count = 0;
    for (int32_t pc = 0; pc < def->bytecode_length; pc++) {
        InlineCall call;
        if (!cg_match_inline_call(def, pc, &call)) continue;
        pc = call.call;
        /* Tail calls are only inlined along with the function */
        int is_tail = CG_OPCODE(def->bytecode[pc]) == JOP_TAILCALL;
        JanetFuncDef *known = call.func ? call.func->def : NULL;
        if (is_tail && (known || !can_inline)) continue;
        if (known && (known == def || known->arity != call.argument_count || !cg_can_inline(known, 0))) continue;
        calls = cg_grow(calls, &capacity, (size_t) *count + 1, sizeof(JanetCallProfile));
        JanetCallProfile *profile = calls + (*count)++;
        memset(profile, 0, sizeof(JanetCallProfile));
        profile->pc = pc;
        profile->argument_count = call.argument_count;
        profile->origin = call.load < pc
                          ? def->bytecode[call.load] & 0xFFFF00FF
                          : JOP_MOVE_NEAR | call.callee << 16;
        profile->interval = interval < CG_SAMPLE_INTERVAL_MIN ? CG_SAMPLE_INTERVAL_MIN : interval;
        profile->remaining = profile->interval;
        if (known) profile->targets[profile->target_count++] = known;
    }
    return calls;
}

/* Translate a function. Returns NULL if there is no memory for the code. */
static JanetMachineCode *cg_translate(JanetFuncDef *def, JanetCallProfile *calls, int32_t call_count) {
    size_t length = (size_t) def->bytecode_length;
    int is_near = !janet_vm.codegen_far;
    def->gc.flags |= JANET_FUNCDEF_GCFLAG_COMPILING;
    janet_vm.codegen_depth++;

    Codegen c;
    memset(&c, 0, sizeof(c));
    c.def = def;
    c.source = def;
    c.calls = calls;
    c.call_count = call_count;
    for (int32_t i = 0; i < call_count; i++) calls[i].inlined = calls[i].replaced = 0;
    int32_t *starts = cg_inline_calls(&c);
    size_t inlined_length = (size_t) c.def->bytecode_length;

    JanetMachineCode *mc = janet_malloc(sizeof(JanetMachineCode) + length * sizeof(uint32_t));
    uint32_t *offsets = janet_malloc(TARGET_COUNT * inlined_length * sizeof(uint32_t));
    c.machine_code = mc;
    c.needed = janet_calloc(inlined_length, 1);
    c.is_target = janet_calloc(inlined_length, 1);
    c.facts = janet_malloc(inlined_length * sizeof(Facts));
    if (NULL == mc || NULL == offsets || NULL == c.needed || NULL == c.is_target || NULL == c.facts) {
        JANET_OUT_OF_MEMORY;
    }
    memset(offsets, 0xFF, TARGET_COUNT * inlined_length * sizeof(uint32_t));
    for (int i = 0; i < TARGET_COUNT; i++) c.offsets[i] = offsets + (size_t) i * inlined_length;

    cg_compile_body(&c);
    for (size_t pc = 0; pc < length; pc++)
        mc->offsets[pc] = c.offsets[TO_INSTRUCTION][starts ? (size_t) starts[pc] : pc];

    def->gc.flags &= ~JANET_FUNCDEF_GCFLAG_COMPILING;
    janet_vm.codegen_depth--;
    mc->code = cg_map_code(&c, &mc->mapped_size);
    mc->size = c.count;
    mc->active = 1;
    mc->calls = calls;
    mc->call_count = call_count;
    mc->previous = def->machine_code;
    mc->version = mc->previous ? mc->previous->version + 1 : 0;
    janet_free(c.code);
    janet_free(c.fixups);
    janet_free(c.stub_jumps);
    janet_free(c.needed);
    janet_free(c.is_target);
    janet_free(c.facts);
    janet_free(c.detours);
    janet_free(offsets);
    janet_free(starts);
    cg_free_inlined(&c);
    if (NULL == mc->code) {
        janet_free(mc);
        return is_near && janet_vm.codegen_far ? cg_translate(def, calls, call_count) : NULL;
    }
    return mc;
}

static void cg_free_code(JanetMachineCode *mc) {
    munmap(mc->code, mc->mapped_size);
    janet_free(mc);
}

static void cg_set_code(JanetFuncDef *def, JanetMachineCode *mc) {
    def->machine_code = mc;
    def->machine_entry = mc->active ? mc->code + mc->offsets[0] : NULL;
}

void janet_codegen_set_active(JanetFuncDef *def, int active) {
    if (NULL == def->machine_code) return;
    /* Older code can still be running, or be a part of other functions */
    for (JanetMachineCode *mc = def->machine_code; mc; mc = mc->previous) mc->active = active;
    cg_set_code(def, def->machine_code);
    if (!active) {
        cg_forget_returns();
        janet_vm.codegen_deactivations++;
    }
}

static int cg_compile_def(JanetFuncDef *def) {
    if (def->bytecode_length == 0 || def->bytecode_length > CODEGEN_MAX_INSTRUCTIONS) return 0;
    if (cg_has_breakpoint(def)) return 0;
    if (def->machine_code) {
        janet_codegen_set_active(def, 1);
        return 1;
    }
    /* Functions that are inlined get here as well, and they might call def */
    if ((def->gc.flags & JANET_FUNCDEF_GCFLAG_COMPILING) || janet_vm.codegen_depth == CG_COMPILE_DEPTH) return 0;
    if (!cg_ensure_stubs()) return 0;
    int32_t call_count;
    JanetCallProfile *calls = cg_create_profiles(def, &call_count);
    JanetMachineCode *mc = cg_translate(def, calls, call_count);
    if (NULL == mc) {
        janet_free(calls);
        return 0;
    }
    janet_vm.next_collection += mc->mapped_size;
    janet_gc_change(def); /* The profiles refer to callees */
    cg_set_code(def, mc);
    return 1;
}

/* What a call has run, which is either the funcdef of a function, or one of the
 * CG_DATA_TARGET and so on */
typedef struct {
    JanetFuncDef *def;
    int other;
} CallTarget;

/* Get the bit for a target in a profile, or -1 */
static int cg_find_target(const JanetCallProfile *profile, CallTarget target) {
    if (NULL == target.def) return profile->others >> target.other & 1 ? target.other : -1;
    for (int i = 0; i < profile->target_count; i++)
        if (profile->targets[i] == target.def) return i;
    return -1;
}

/* Add a callee to the profiles of all calls with the same origin */
static void cg_add_target(JanetMachineCode *mc, const JanetCallProfile *profile, CallTarget target) {
    for (int32_t i = 0; i < mc->call_count; i++) {
        JanetCallProfile *other = mc->calls + i;
        if (other->origin != profile->origin || other->argument_count != profile->argument_count) continue;
        if (cg_find_target(other, target) >= 0) continue;
        if (NULL == target.def) other->others |= (uint32_t) 1 << target.other;
        else if (other->target_count < CG_CALL_TARGETS) other->targets[other->target_count++] = target.def;
    }
}

/* Add what a call in the current frame is about to call to its profile, and compile
 * def again if that allows to inline it, or more of what it calls. */
static void cg_learn_callee(JanetFiber *fiber, JanetFuncDef *def, JanetCallProfile *profile) {
    JanetMachineCode *mc = def->machine_code;
    uint32_t instr = def->bytecode[profile->pc];
    int is_tail = CG_OPCODE(instr) == JOP_TAILCALL;
    Janet callee = fiber->data[fiber->frame + (int32_t)(is_tail ? CG_ID(instr) : CG_IE(instr))];
    CallTarget target = { NULL, CG_DATA_TARGET };
    if (janet_vm.sandbox_flags & JANET_SANDBOX_FFI_JIT) return;
    if (!mc->active || mc->version >= CG_MAX_VERSIONS || profile->target_count == CG_CALL_TARGETS) return;
    int is_instruction = 1; /* Which contains no other calls to learn about */
    if (janet_checktype(callee, JANET_FUNCTION)) {
        target.def = janet_unwrap_function(callee)->def;
        janet_funcdef_load(target.def);
        is_instruction = cg_find_operator(target.def, profile->argument_count) != JOP_NOOP;
        if (target.def == def || cg_has_breakpoint(target.def)) return;
        if (!is_instruction &&
                (target.def->arity != profile->argument_count || !cg_can_inline(target.def, 0))) return;
    } else if (janet_checktype(callee, JANET_CFUNCTION)) {
        JanetIntrinsic op = profile->argument_count == 1
                                ? cg_find_intrinsic(janet_unwrap_cfunction(callee)) : JANET_INTRINSIC_NONE;
        target.other = op == JANET_INTRINSIC_NONE ? CG_NATIVE_TARGET : CG_INTRINSIC_TARGET + (int) op;
    } else if (profile->argument_count != 1 ||
               !janet_checktypes(callee, JANET_TFLAG_INDEXED | JANET_TFLAG_DICTIONARY)) {
        return;
    }

    int index = cg_find_target(profile, target);
    if (index >= 0 && (is_tail || (is_instruction && (profile->inlined >> index & 1)))) return;
    int32_t replaced = profile->replaced;
    size_t size = (size_t) mc->call_count * sizeof(JanetCallProfile);
    JanetCallProfile *saved = cg_calloc(1, size);
    memcpy(saved, mc->calls, size);
    cg_add_target(mc, profile, target);
    if (!is_tail) {
        JanetMachineCode *newer = cg_translate(def, mc->calls, mc->call_count);
        if (newer && (profile->inlined >> cg_find_target(profile, target) & 1) && profile->replaced > replaced) {
            janet_vm.next_collection += newer->mapped_size;
            cg_set_code(def, newer);
            cg_forget_returns(); /* Those go on with the newer code as well */
        } else {
            if (newer) cg_free_code(newer);
            memcpy(mc->calls, saved, size);
            /* Everything else about a callee is quick to find out */
            if (profile->interval < CG_SAMPLE_INTERVAL_MAX) profile->interval *= 2;
        }
    }
    janet_free(saved);
}

/* Look at what a call calls, and return the address at which to go on with it */
static void *cg_sample_call(JanetFiber *fiber, uint32_t *pc) {
    JanetFuncDef *def = janet_fiber_frame(fiber)->func->def;
    int32_t offset = (int32_t)(pc - def->bytecode);
    JanetCallProfile *profile = cg_find_profile(def->machine_code->calls, def->machine_code->call_count, offset);
    cg_learn_callee(fiber, def, profile);
    profile->remaining = profile->interval;
    return def->machine_code->code + def->machine_code->offsets[offset];
}

int janet_codegen_compile(JanetFuncDef *def) {
    janet_funcdef_load(def);
    int ok = cg_compile_def(def);
    for (int32_t i = 0; i < def->defs_length; i++)
        ok &= janet_codegen_compile(def->defs[i]);
    return ok;
}

/* Calls and passes through loops after which a function gets compiled. Both what compiling costs
 * and what it saves for each of them grow with the size of the function, and this is about where
 * they are equal. */
#define CG_USES_BEFORE_COMPILING 100

void janet_codegen_used(JanetFuncDef *def) {
    if (++def->interpreted < CG_USES_BEFORE_COMPILING) return;
    def->interpreted = 0;
    if (janet_vm.sandbox_flags & JANET_SANDBOX_FFI_JIT) return;
    cg_compile_def(def);
}

void janet_codegen_free(JanetFuncDef *def) {
    if (def->machine_code) {
        /* Another funcdef could get the same address */
        cg_forget_returns();
        janet_free(def->machine_code->calls);
    }
    for (JanetMachineCode *mc = def->machine_code; mc;) {
        JanetMachineCode *previous = mc->previous;
        cg_free_code(mc);
        mc = previous;
    }
}

JanetFuncDef *janet_codegen_next_target(const JanetFuncDef *def, int32_t *position) {
    const JanetMachineCode *mc = def->machine_code;
    for (; mc && *position < mc->call_count * CG_CALL_TARGETS; (*position)++) {
        const JanetCallProfile *profile = mc->calls + *position / CG_CALL_TARGETS;
        int32_t index = *position % CG_CALL_TARGETS;
        if (index >= profile->target_count) continue;
        (*position)++;
        return profile->targets[index];
    }
    return NULL;
}

#ifdef JANET_PEG

/*
 * Patterns
 *
 * A pattern becomes a set of procedures, one for every rule that is used more than
 * once, and all other rules are a part of the rule that uses them. As every cycle has
 * a rule with two uses, this always ends. Code for a rule goes on with the next one
 * after a match, and jumps to where its user wants it to go otherwise. What has to be
 * restored then is in the frame of the procedure, at a position known in advance.
 *
 * Procedures get the text in CG_PEG_TEXT and advance it. They set the carry flag if
 * there is no match, and the text can be anything then.
 *
 * Depth is not checked for each rule. If the depth that a procedure could need
 * is not left, the interpreter evaluates that rule, and fails exactly when it has to.
 */

/* Fixed registers, all of them callee saved */
#define CG_PEG_STATE RBX
#define CG_PEG_TEXT R12
#define CG_PEG_END R13      /* text_end, which only the interpreter changes */
#define CG_PEG_CAPTURES R14
#define CG_PEG_DEPTH R15    /* state->depth is not up to date */

#define CG_PEG_FIELD(field) CG_FIELD(PegState, field)

/* What is known about a rule. The first three say what is possible, and can only be missing
 * if it is not. */
#define CG_PEG_HAS_CAPTURES 1   /* Adds captures, maybe also without a match */
#define CG_PEG_MATCHES_EMPTY 2  /* Matches without advancing the text */
#define CG_PEG_MOVES_TEXT 4     /* Leaves another text when there is no match */
#define CG_PEG_IS_USED 8
#define CG_PEG_IS_PROCEDURE 16

/* The most rules that are a part of each other within a procedure. This also limits the
 * size of its frame, and of the frame of the compiler. */
#define CG_PEG_NESTING 16
/* The longest literal that is not left to memcmp */
#define CG_PEG_LITERAL 64
/* Rules that need more passes to find out what is known about them are not compiled */
#define CG_PEG_PASSES 32

/* Jumps with the same target that is not known yet. Contains the position of the last
 * jump, whose displacement is the position of the one before, up to 0. */
typedef uint32_t PegJumps;

typedef struct {
    Codegen c;
    const JanetPeg *peg;
    uint8_t *flags;      /* Per index of the bytecode */
    uint32_t *entries;
    uint32_t *procedures; /* Indexes of procedures, to be emitted in this order */
    size_t procedure_count;
    size_t procedure_capacity;
    size_t interpret;    /* Offset of the code that leaves the rule in RSI to the interpreter */
    size_t capture;      /* Of the code that captures the text from RDX to CG_PEG_TEXT with the tag in RSI */
    size_t push;         /* Of the code that captures the value in RAX with the tag in RSI */
    int accumulates;     /* If the mode is ever PEG_MODE_ACCUMULATE */

    /* Current procedure. Emitting it for the first time shows what it needs. */
    int32_t frame_size;
    int32_t slot_count;
    int has_calls;
    int needed_depth;
} PegCodegen;

/* Where in a procedure a rule is */
typedef struct {
    int nesting;
    int depth;  /* How far down1 has got since the start of the procedure */
    int slot;   /* First free slot of the frame */
    int is_last; /* If the procedure ends after the rule, with or without a match */
} PegPlace;

static void cg_peg_jump(Codegen *c, Cond cc, PegJumps *jumps) {
    uint32_t position = (uint32_t) cg_jump_start(c, cc);
    memcpy(c->code + position, jumps, 4);
    *jumps = position;
}

static void cg_peg_land(Codegen *c, PegJumps *jumps) {
    while (*jumps) {
        uint32_t position = *jumps;
        memcpy(jumps, c->code + position, 4);
        cg_jump_here(c, position);
    }
}

/* The number of words of a rule, or 0 if it is not known. Its rules are at rule[first] and
 * the following. */
static uint32_t cg_peg_layout(const uint32_t *rule, uint32_t *first, uint32_t *count) {
    *first = 1;
    *count = 0;
    switch (*rule) {
        case RULE_DEBUG:
            return 1;
        case RULE_LITERAL:
            return 2 + ((rule[1] + 3) >> 2);
        case RULE_NCHAR:
        case RULE_NOTNCHAR:
        case RULE_RANGE:
        case RULE_POSITION:
        case RULE_LINE:
        case RULE_COLUMN:
        case RULE_BACKMATCH:
            return 2;
        case RULE_SET:
            return 9;
        case RULE_ARGUMENT:
        case RULE_GETTAG:
        case RULE_CONSTANT:
        case RULE_READINT:
            return 3;
        case RULE_LOOK:
            *first = 2;
            *count = 1;
            return 3;
        case RULE_CHOICE:
        case RULE_SEQUENCE:
            *first = 2;
            *count = rule[1];
            return 2 + rule[1];
        case RULE_IF:
        case RULE_IFNOT:
        case RULE_LENPREFIX:
        case RULE_SUB:
        case RULE_TIL:
        case RULE_SPLIT:
            *count = 2;
            return 3;
        case RULE_BETWEEN:
            *first = 3;
            *count = 1;
            return 4;
        case RULE_NTH:
            *first = 2;
            *count = 1;
            return 4;
        case RULE_CAPTURE_NUM:
        case RULE_REPLACE:
        case RULE_MATCHTIME:
        case RULE_MATCHSPLICE:
            *count = 1;
            return 4;
        case RULE_ACCUMULATE:
        case RULE_GROUP:
        case RULE_CAPTURE:
        case RULE_UNREF:
            *count = 1;
            return 3;
        case RULE_ERROR:
        case RULE_DROP:
        case RULE_ONLY_TAGS:
        case RULE_NOT:
        case RULE_TO:
        case RULE_THRU:
            *count = 1;
            return 2;
        default:
            return 0;
    }
}

/* Rules that only look at the next bytes, and need no more than a few instructions */
static int cg_peg_is_simple(const uint32_t *rule) {
    switch (*rule) {
        case RULE_SET:
        case RULE_RANGE:
            return 1;
        case RULE_NCHAR:
        case RULE_NOTNCHAR:
            return rule[1] <= INT32_MAX;
        case RULE_LITERAL:
            return rule[1] <= CG_PEG_LITERAL;
        default:
            return 0;
    }
}

/* Rules that are better repeated than called */
static int cg_peg_is_small(const PegCodegen *p, const uint32_t *rule) {
    return cg_peg_is_simple(rule) ||
           (*rule == RULE_BETWEEN && cg_peg_is_simple(p->peg->bytecode + rule[3]));
}

/* What is known about a rule, given what is known about the rules in it so far */
static int cg_peg_properties(const PegCodegen *p, const uint32_t *rule) {
    uint32_t first, count;
    cg_peg_layout(rule, &first, &count);
    int any = 0;
    int all = ~0;
    for (uint32_t i = 0; i < count; i++) {
        any |= p->flags[rule[first + i]];
        all &= p->flags[rule[first + i]];
    }
    int last = count ? p->flags[rule[first + count - 1]] : 0;
    int captures = any & CG_PEG_HAS_CAPTURES;
    int first_moves = count && !cg_peg_is_simple(p->peg->bytecode + rule[first]) ? CG_PEG_MOVES_TEXT : 0;
    switch (*rule) {
        case RULE_LITERAL:
        case RULE_NCHAR:
            return rule[1] ? 0 : CG_PEG_MATCHES_EMPTY;
        case RULE_RANGE:
        case RULE_SET:
            return 0;
        case RULE_NOTNCHAR:
        case RULE_BACKMATCH:
        case RULE_DEBUG:
            return CG_PEG_MATCHES_EMPTY;
        case RULE_GETTAG:
        case RULE_POSITION:
        case RULE_LINE:
        case RULE_COLUMN:
        case RULE_ARGUMENT:
        case RULE_CONSTANT:
        case RULE_READINT:
            return CG_PEG_HAS_CAPTURES | CG_PEG_MATCHES_EMPTY;
        case RULE_CHOICE:
            return captures | (any & CG_PEG_MATCHES_EMPTY) | (last & CG_PEG_MOVES_TEXT);
        case RULE_SEQUENCE:
            return captures | (all & CG_PEG_MATCHES_EMPTY) | (count > 1 ? CG_PEG_MOVES_TEXT : last);
        case RULE_IF:
        case RULE_IFNOT:
            return captures | first_moves | (last & ~CG_PEG_HAS_CAPTURES);
        case RULE_NOT:
            return captures | first_moves | CG_PEG_MATCHES_EMPTY;
        case RULE_BETWEEN:
            return captures | (rule[1] ? last | CG_PEG_MOVES_TEXT : CG_PEG_MATCHES_EMPTY);
        case RULE_LOOK:
        case RULE_TO:
            return captures | CG_PEG_MATCHES_EMPTY | CG_PEG_MOVES_TEXT;
        case RULE_THRU:
            return last | CG_PEG_MOVES_TEXT;
        case RULE_ERROR:
        case RULE_DROP:
        case RULE_ONLY_TAGS:
        case RULE_UNREF:
            return last;
        case RULE_CAPTURE:
        case RULE_ACCUMULATE:
        case RULE_GROUP:
        case RULE_REPLACE:
            return last | CG_PEG_HAS_CAPTURES;
        case RULE_CAPTURE_NUM:
        case RULE_NTH:
        case RULE_MATCHTIME:
        case RULE_MATCHSPLICE:
            return last | CG_PEG_HAS_CAPTURES | CG_PEG_MOVES_TEXT;
        default: /* The interpreter evaluates it */
            return captures | CG_PEG_MATCHES_EMPTY;
    }
}

/* Find out about all rules. Returns 0 if that takes too long. */
static int cg_peg_analyze(PegCodegen *p) {
    const JanetPeg *peg = p->peg;
    uint32_t first, count, size;
    for (size_t i = 0; i < peg->bytecode_len; i += size) {
        const uint32_t *rule = peg->bytecode + i;
        size = cg_peg_layout(rule, &first, &count);
        if (!size) return 0;
        if (*rule == RULE_ACCUMULATE) p->accumulates = 1;
        for (uint32_t j = first; j < first + count; j++) {
            uint8_t *flags = p->flags + rule[j];
            if ((*flags & CG_PEG_IS_USED) && !cg_peg_is_small(p, peg->bytecode + rule[j]))
                *flags |= CG_PEG_IS_PROCEDURE;
            *flags |= CG_PEG_IS_USED;
        }
    }
    p->flags[0] |= CG_PEG_IS_PROCEDURE;
    for (int pass = 0; pass < CG_PEG_PASSES; pass++) {
        int changed = 0;
        for (size_t i = 0; i < peg->bytecode_len; i += size) {
            const uint32_t *rule = peg->bytecode + i;
            size = cg_peg_layout(rule, &first, &count);
            int flags = p->flags[i] | cg_peg_properties(p, rule);
            changed |= flags != p->flags[i];
            p->flags[i] = (uint8_t) flags;
        }
        if (!changed) return 1;
    }
    return 0;
}

/* Make sure that a rule can be called */
static void cg_peg_need_procedure(PegCodegen *p, uint32_t index) {
    if (p->entries[index] != CG_NO_OFFSET) return;
    p->entries[index] = 0; /* Until it is emitted */
    p->flags[index] |= CG_PEG_IS_PROCEDURE;
    p->procedures = cg_grow(p->procedures, &p->procedure_capacity, p->procedure_count + 1, sizeof(uint32_t));
    p->procedures[p->procedure_count++] = index;
}

static int32_t cg_peg_slot(PegCodegen *p, int slot) {
    if (slot >= p->slot_count) p->slot_count = slot + 1;
    return 8 * slot;
}

static void cg_peg_save_text(PegCodegen *p, int slot) {
    cg_op_rm(&p->c, CG_W | CG_MOV_STORE, CG_PEG_TEXT, RSP, cg_peg_slot(p, slot));
}

static void cg_peg_restore_text(PegCodegen *p, int slot) {
    cg_op_rm(&p->c, CG_W | CG_MOV_LOAD, CG_PEG_TEXT, RSP, cg_peg_slot(p, slot));
}

/* Slots for a CapState, followed by the mode */
#define CG_PEG_CAPSTATE_SLOTS 2
#define CG_PEG_MODE_OFFSET 12

static void cg_peg_save_captures(PegCodegen *p, int slot) {
    Codegen *c = &p->c;
    int32_t disp = cg_peg_slot(p, slot);
    cg_op_rm(c, CG_MOV_LOAD, RAX, CG_PEG_CAPTURES, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_MOV_STORE, RAX, RSP, disp + CG_FIELD(CapState, cap));
    if (p->peg->has_backref) {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_PEG_STATE, CG_PEG_FIELD(tagged_captures));
        cg_op_rm(c, CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetArray, count));
        cg_op_rm(c, CG_MOV_STORE, RAX, RSP, disp + CG_FIELD(CapState, tcap));
    }
    if (p->accumulates) {
        disp = cg_peg_slot(p, slot + 1) - 8;
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RAX, CG_PEG_STATE, CG_PEG_FIELD(scratch));
        cg_op_rm(c, CG_MOV_LOAD, RAX, RAX, CG_FIELD(JanetBuffer, count));
        cg_op_rm(c, CG_MOV_STORE, RAX, RSP, disp + CG_FIELD(CapState, scratch));
    }
}

static void cg_peg_restore_captures(PegCodegen *p, int slot, int keep_tags) {
    Codegen *c = &p->c;
    int32_t disp = cg_peg_slot(p, slot);
    cg_op_rm(c, CG_MOV_LOAD, RAX, RSP, disp + CG_FIELD(CapState, cap));
    cg_op_rm(c, CG_MOV_STORE, RAX, CG_PEG_CAPTURES, CG_FIELD(JanetArray, count));
    if (p->peg->has_backref && !keep_tags) {
        cg_op_rm(c, CG_MOV_LOAD, RAX, RSP, disp + CG_FIELD(CapState, tcap));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_PEG_STATE, CG_PEG_FIELD(tagged_captures));
        cg_op_rm(c, CG_MOV_STORE, RAX, RCX, CG_FIELD(JanetArray, count));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_PEG_STATE, CG_PEG_FIELD(tags));
        cg_op_rm(c, CG_MOV_STORE, RAX, RCX, CG_FIELD(JanetBuffer, count));
    }
    if (p->accumulates) {
        cg_op_rm(c, CG_MOV_LOAD, RAX, RSP, disp + CG_FIELD(CapState, scratch));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RCX, CG_PEG_STATE, CG_PEG_FIELD(scratch));
        cg_op_rm(c, CG_MOV_STORE, RAX, RCX, CG_FIELD(JanetBuffer, count));
    }
}

static void cg_peg_call_offset(PegCodegen *p, int opcode, size_t target) {
    cg_emit1(&p->c, opcode);
    cg_emit4(&p->c, 0);
    cg_jump_patch(&p->c, p->c.count - 4, target);
}
#define CG_PEG_CALL 0xE8
#define CG_PEG_JMP 0xE9

/* Load the address of a rule, or of a part of it. It stays where it is as long as the code. */
static void cg_peg_load_rule(PegCodegen *p, Reg reg, const uint32_t *rule) {
    cg_mov_imm64(&p->c, reg, (uint64_t)(uintptr_t) rule);
}

/* Let the interpreter evaluate a rule. The rules in it become procedures. */
static void cg_peg_interpret(PegCodegen *p, const uint32_t *rule, PegJumps *fail, PegPlace place) {
    uint32_t first, count;
    cg_peg_layout(rule, &first, &count);
    for (uint32_t i = first; i < first + count; i++) cg_peg_need_procedure(p, rule[i]);
    p->has_calls = 1;
    if (count && place.depth) {
        cg_op_rr(&p->c, CG_ALU_IMM8, CG_ALU_IMM_SUB, CG_PEG_DEPTH);
        cg_emit1(&p->c, place.depth);
    }
    cg_peg_load_rule(p, RSI, rule);
    cg_peg_call_offset(p, CG_PEG_CALL, p->interpret);
    if (count && place.depth) cg_op_rm(&p->c, CG_LEA, CG_PEG_DEPTH, CG_PEG_DEPTH, place.depth);
    cg_peg_jump(&p->c, CC_B, fail);
}

/* Call the procedure of a rule, or leave the current one to it. The latter is needed as a rule
 * at the end of another takes no depth, and so can repeat without any limit. */
static void cg_peg_call(PegCodegen *p, uint32_t index, PegJumps *fail, PegPlace place) {
    Codegen *c = &p->c;
    cg_peg_need_procedure(p, index);
    if (place.is_last) {
        if (p->frame_size) cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, p->frame_size);
        cg_emit1(c, CG_PEG_JMP);
    } else {
        p->has_calls = 1;
        if (place.depth) {
            cg_op_rr(c, CG_ALU_IMM8, CG_ALU_IMM_SUB, CG_PEG_DEPTH);
            cg_emit1(c, place.depth);
        }
        cg_emit1(c, CG_PEG_CALL);
    }
    cg_emit4(c, 0);
    c->fixups = cg_grow(c->fixups, &c->fixup_capacity, c->fixup_count + 1, sizeof(Fixup));
    Fixup *fixup = c->fixups + c->fixup_count++;
    fixup->position = (uint32_t) c->count - 4;
    fixup->pc = (int32_t) index;
    fixup->target = TO_INSTRUCTION;
    if (!place.is_last) {
        if (place.depth) cg_op_rm(c, CG_LEA, CG_PEG_DEPTH, CG_PEG_DEPTH, place.depth);
        cg_peg_jump(c, CC_B, fail);
    }
}

/* Jump unless there are n more bytes */
static void cg_peg_check_length(PegCodegen *p, uint32_t n, PegJumps *fail) {
    Codegen *c = &p->c;
    if (n == 1) {
        cg_op_rr(c, CG_W | CG_CMP, CG_PEG_END, CG_PEG_TEXT);
        cg_peg_jump(c, CC_AE, fail);
    } else {
        cg_op_rm(c, CG_W | CG_LEA, RAX, CG_PEG_TEXT, (int32_t) n);
        cg_op_rr(c, CG_W | CG_CMP, CG_PEG_END, RAX);
        cg_peg_jump(c, CC_A, fail);
    }
}

static void cg_peg_compare_byte(PegCodegen *p, int32_t disp, int byte, PegJumps *fail) {
    cg_op_rm(&p->c, 0x80, CG_ALU_IMM_CMP, CG_PEG_TEXT, disp);
    cg_emit1(&p->c, byte);
    cg_peg_jump(&p->c, CC_NE, fail);
}

/* Jump unless the next byte, which exists, is in a set */
static void cg_peg_check_set(PegCodegen *p, const uint32_t *set, PegJumps *fail) {
    Codegen *c = &p->c;
    int lowest = 0;
    int highest = 255;
    int size = 0;
#define CG_PEG_IN_SET(i) ((set[(i) >> 5] >> ((i) & 31)) & 1)
    for (int i = 0; i < 256; i++) size += CG_PEG_IN_SET(i);
    if (size == 256) return;
    if (size == 0) {
        cg_peg_jump(c, CC_ALWAYS, fail);
        return;
    }
    while (!CG_PEG_IN_SET(lowest)) lowest++;
    while (!CG_PEG_IN_SET(highest)) highest--;
    if (lowest == highest) {
        cg_peg_compare_byte(p, 0, lowest, fail);
        return;
    }
    cg_op_rm(c, CG_MOVZX_LOAD8, RAX, CG_PEG_TEXT, 0);
    int span = highest - lowest;
    if (size == span + 1 || span < 64) {
        if (lowest) {
            cg_op_rr(c, CG_ALU_IMM, CG_ALU_IMM_SUB, RAX);
            cg_emit4(c, lowest);
        }
        if (highest < 255) {
            cg_cmp_imm(c, RAX, size == span + 1 ? span : 63);
            cg_peg_jump(c, CC_A, fail);
        } else if (lowest) {
            /* Lower bytes have wrapped around */
            cg_peg_jump(c, CC_B, fail);
        }
        if (size == span + 1) return;
        uint64_t bits = 0;
        for (int i = lowest; i <= highest; i++) bits |= (uint64_t) CG_PEG_IN_SET(i) << (i - lowest);
        cg_mov_imm64(c, RCX, bits);
        cg_op_rr(c, CG_W | CG_BT, RAX, RCX);
    } else {
        cg_op_rr(c, CG_MOV_STORE, RAX, RCX);
        cg_shift_imm(c, 0, CG_SHIFT_SHR, RCX, 5);
        cg_peg_load_rule(p, RDX, set);
        cg_op_rx(c, CG_MOV_LOAD, RCX, RDX, RCX, 2);
        cg_op_rr(c, CG_BT, RAX, RCX); /* Uses the lowest bits of RAX */
    }
#undef CG_PEG_IN_SET
    cg_peg_jump(c, CC_AE, fail);
}

/* Returns by how much the text advances. The code does not do that itself. */
static int32_t cg_peg_simple(PegCodegen *p, const uint32_t *rule, PegJumps *fail) {
    Codegen *c = &p->c;
    switch (*rule) {
        default:
            return 0;
        case RULE_NCHAR:
            cg_peg_check_length(p, rule[1], fail);
            return (int32_t) rule[1];
        case RULE_NOTNCHAR:
            cg_op_rm(c, CG_W | CG_LEA, RAX, CG_PEG_TEXT, (int32_t) rule[1]);
            cg_op_rr(c, CG_W | CG_CMP, CG_PEG_END, RAX);
            cg_peg_jump(c, CC_BE, fail);
            return 0;
        case RULE_RANGE: {
            uint32_t set[8] = {0};
            int highest = (rule[1] >> 16) & 0xFF;
            for (int i = rule[1] & 0xFF; i <= highest; i++) set[i >> 5] |= (uint32_t) 1 << (i & 31);
            cg_peg_check_length(p, 1, fail);
            cg_peg_check_set(p, set, fail);
            return 1;
        }
        case RULE_SET:
            cg_peg_check_length(p, 1, fail);
            cg_peg_check_set(p, rule + 1, fail);
            return 1;
        case RULE_LITERAL: {
            int32_t length = (int32_t) rule[1];
            const uint8_t *bytes = (const uint8_t *)(rule + 2);
            cg_peg_check_length(p, rule[1], fail);
            int32_t i = 0;
            for (; length - i >= 8; i += 8) {
                uint64_t word;
                memcpy(&word, bytes + i, 8);
                cg_mov_imm64(c, RAX, word);
                cg_op_rm(c, CG_W | CG_CMP, RAX, CG_PEG_TEXT, i);
                cg_peg_jump(c, CC_NE, fail);
            }
            if (length - i >= 4) {
                int32_t word;
                memcpy(&word, bytes + i, 4);
                cg_cmp_mem_imm(c, CG_PEG_TEXT, i, word);
                cg_peg_jump(c, CC_NE, fail);
                i += 4;
            }
            for (; i < length; i++) cg_peg_compare_byte(p, i, bytes[i], fail);
            return length;
        }
    }
}

static void cg_peg_advance(PegCodegen *p, int32_t n) {
    if (n) cg_op_rm(&p->c, CG_W | CG_LEA, CG_PEG_TEXT, CG_PEG_TEXT, n);
}

/* The place of a rule in another one that calls down1 for it */
static PegPlace cg_peg_inside(PegCodegen *p, PegPlace place, int slots) {
    place.nesting++;
    place.depth++;
    place.slot += slots;
    place.is_last = 0;
    if (place.depth > p->needed_depth) p->needed_depth = place.depth;
    return place;
}

static void cg_peg_rule(PegCodegen *p, uint32_t index, PegJumps *fail, PegPlace place);

/* Go on if a rule does not match, with the text and captures from before */
static void cg_peg_not(PegCodegen *p, uint32_t index, PegJumps *fail, PegPlace place) {
    Codegen *c = &p->c;
    const uint32_t *rule = p->peg->bytecode + index;
    int flags = p->flags[index];
    PegJumps differs = 0;
    PegPlace inside = cg_peg_inside(p, place, 1 + CG_PEG_CAPSTATE_SLOTS);
    if (cg_peg_is_simple(rule)) {
        cg_peg_simple(p, rule, &differs);
        if (differs == c->count - 4 && c->code[c->count - 6] == 0x0F) {
            /* Turn the final jump around instead of jumping over another */
            uint32_t position = differs;
            memcpy(&differs, c->code + position, 4);
            memcpy(c->code + position, fail, 4);
            c->code[position - 1] ^= 1;
            *fail = position;
        } else {
            cg_peg_jump(c, CC_ALWAYS, fail);
        }
        cg_peg_land(c, &differs);
        return;
    }
    if (flags & CG_PEG_MOVES_TEXT) cg_peg_save_text(p, place.slot);
    if (flags & CG_PEG_HAS_CAPTURES) cg_peg_save_captures(p, place.slot + 1);
    cg_peg_rule(p, index, &differs, inside);
    cg_peg_jump(c, CC_ALWAYS, fail);
    cg_peg_land(c, &differs);
    if (flags & CG_PEG_MOVES_TEXT) cg_peg_restore_text(p, place.slot);
    if (flags & CG_PEG_HAS_CAPTURES) cg_peg_restore_captures(p, place.slot + 1, 0);
}

static void cg_peg_between(PegCodegen *p, const uint32_t *rule, PegJumps *fail, PegPlace place) {
    Codegen *c = &p->c;
    uint32_t lo = rule[1];
    uint32_t hi = rule[2];
    const uint32_t *repeated = p->peg->bytecode + rule[3];
    int flags = p->flags[rule[3]];
    int may_stall = hi == UINT32_MAX && (flags & CG_PEG_MATCHES_EMPTY);
    PegPlace inside = cg_peg_inside(p, place, 2 + CG_PEG_CAPSTATE_SLOTS);
    if (hi == 0) {
        if (lo) cg_peg_jump(c, CC_ALWAYS, fail);
        return;
    }
    if (lo == 1 && hi == UINT32_MAX && !may_stall && cg_peg_is_simple(repeated)) {
        cg_peg_advance(p, cg_peg_simple(p, repeated, fail));
        lo = 0;
    }
    int counts = lo > 0 || (hi > 1 && hi < UINT32_MAX);
    int32_t counter = counts ? cg_peg_slot(p, place.slot + 1) : 0;
    PegJumps done = 0;
    if (counts) {
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, RSP, counter);
        cg_emit4(c, 0);
    }
    size_t start = c->count;
    if (may_stall || (flags & CG_PEG_MOVES_TEXT)) cg_peg_save_text(p, place.slot);
    if (flags & CG_PEG_HAS_CAPTURES) cg_peg_save_captures(p, place.slot + 2);
    cg_peg_rule(p, rule[3], &done, inside);
    if (may_stall) {
        cg_op_rm(c, CG_W | CG_CMP_LOAD, CG_PEG_TEXT, RSP, cg_peg_slot(p, place.slot));
        cg_peg_jump(c, CC_E, &done);
    }
    if (counts) {
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, RSP, counter);
        if (hi < UINT32_MAX) cg_cmp_mem_imm(c, RSP, counter, (int32_t) hi);
    }
    PegJumps leave = 0;
    if (hi == UINT32_MAX) {
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), start);
    } else {
        if (hi > 1) cg_jump_patch(c, cg_jump_start(c, CC_B), start);
        if (lo > hi) cg_peg_jump(c, CC_ALWAYS, fail);
        else if (flags & (CG_PEG_MOVES_TEXT | CG_PEG_HAS_CAPTURES)) cg_peg_jump(c, CC_ALWAYS, &leave);
    }
    cg_peg_land(c, &done);
    if (flags & CG_PEG_MOVES_TEXT) cg_peg_restore_text(p, place.slot);
    if (flags & CG_PEG_HAS_CAPTURES) cg_peg_restore_captures(p, place.slot + 2, 0);
    if (lo) {
        cg_cmp_mem_imm(c, RSP, counter, (int32_t) lo);
        cg_peg_jump(c, CC_B, fail);
    }
    cg_peg_land(c, &leave);
}

/* Look for a rule at the current text and all later ones */
static void cg_peg_search(PegCodegen *p, const uint32_t *rule, PegJumps *fail, PegPlace place) {
    Codegen *c = &p->c;
    int flags = p->flags[rule[1]];
    int is_to = *rule == RULE_TO;
    const uint32_t *wanted = p->peg->bytecode + rule[1];
    PegPlace inside = cg_peg_inside(p, place, 1 + CG_PEG_CAPSTATE_SLOTS);
    PegJumps next = 0;
    size_t start = c->count;
    cg_op_rr(c, CG_W | CG_CMP, CG_PEG_END, CG_PEG_TEXT);
    cg_peg_jump(c, CC_A, fail);
    size_t retry;
    if (cg_peg_is_simple(wanted)) {
        int32_t length = cg_peg_simple(p, wanted, &next);
        if (!is_to) cg_peg_advance(p, length);
        retry = cg_jump_start(c, CC_ALWAYS);
        cg_peg_land(c, &next);
    } else {
        int saves_text = is_to || (flags & CG_PEG_MOVES_TEXT);
        if (saves_text) cg_peg_save_text(p, place.slot);
        if (flags & CG_PEG_HAS_CAPTURES) cg_peg_save_captures(p, place.slot + 1);
        cg_peg_rule(p, rule[1], &next, inside);
        if (is_to) {
            cg_peg_restore_text(p, place.slot);
            if (flags & CG_PEG_HAS_CAPTURES) cg_peg_restore_captures(p, place.slot + 1, 0);
        }
        retry = cg_jump_start(c, CC_ALWAYS);
        cg_peg_land(c, &next);
        if (flags & CG_PEG_MOVES_TEXT) cg_peg_restore_text(p, place.slot);
        if (flags & CG_PEG_HAS_CAPTURES) cg_peg_restore_captures(p, place.slot + 1, 0);
    }
    cg_peg_advance(p, 1);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), start);
    cg_jump_here(c, retry);
}

/* Finish a rule by its function in janet_peg_ends, with the text at a slot, and the CapState after it */
static void cg_peg_end(PegCodegen *p, const uint32_t *rule, PegJumps *fail, int slot) {
    Codegen *c = &p->c;
    int32_t state = 8 * (slot + 1);
    p->has_calls = 1;
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_STATE, RDI);
    cg_peg_load_rule(p, RSI, rule);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RSP, 8 * slot);
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_TEXT, RCX);
    if (*rule != RULE_CAPTURE_NUM) {
        /* Without tags, their count is always 0. The scratch buffer does not change unless
         * something accumulates. */
        cg_op_rm(c, (p->peg->has_backref ? CG_W : 0) | CG_MOV_LOAD, R8, RSP, state);
        if (p->accumulates) cg_op_rm(c, CG_MOV_LOAD, R9, RSP, state + CG_FIELD(CapState, scratch));
        else {
            cg_op_rm(c, CG_W | CG_MOV_LOAD, R9, CG_PEG_STATE, CG_PEG_FIELD(scratch));
            cg_op_rm(c, CG_MOV_LOAD, R9, R9, CG_FIELD(JanetBuffer, count));
        }
    }
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_peg_ends[*rule]);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rr(c, CG_TEST, RAX, RAX);
    cg_peg_jump(c, CC_E, fail);
}

/* Call the code at p->capture or p->push */
static void cg_peg_add(PegCodegen *p, size_t target, uint32_t tag) {
    p->has_calls = 1;
    if (p->peg->has_backref) {
        cg_op_rr(&p->c, 0xC7, 0, RSI); /* mov esi, imm */
        cg_emit4(&p->c, (int32_t) tag);
    }
    cg_peg_call_offset(p, CG_PEG_CALL, target);
}

/* Finish a rule that replaces captures, with the CapState at a slot. Returns 0 without
 * emitting anything if this is left to the function in janet_peg_ends. */
static int cg_peg_replace(PegCodegen *p, const uint32_t *rule, PegJumps *fail, int slot) {
    Codegen *c = &p->c;
    const Janet constant = p->peg->constants[rule[2]];
    const Reg count = RSI, values = RDX, first = RAX, value = RDX;
    int32_t cap = 8 * slot + CG_FIELD(CapState, cap);
    if (*rule == RULE_MATCHSPLICE) return 0;
    switch (janet_type(constant)) {
        default:
            if (*rule != RULE_REPLACE) return 0;
            cg_peg_restore_captures(p, slot, 1);
            cg_mov_imm64(c, RAX, constant.u64);
            cg_peg_add(p, p->push, rule[3]);
            return 1;
        case JANET_STRUCT:
        case JANET_TABLE:
            return 0;
        case JANET_CFUNCTION:
        case JANET_FUNCTION:
            break;
    }
    p->has_calls = 1;
    cg_op_rm(c, CG_MOVSXD_LOAD, first, RSP, cap);
    cg_op_rm(c, CG_MOV_LOAD, count, CG_PEG_CAPTURES, CG_FIELD(JanetArray, count));
    cg_op_rr(c, 0x29, first, count); /* sub count, first */
    cg_op_rm(c, CG_W | CG_MOV_LOAD, values, CG_PEG_CAPTURES, CG_FIELD(JanetArray, data));
    cg_op_rx(c, CG_W | CG_LEA, values, values, first, 3);
    if (janet_checktype(constant, JANET_FUNCTION)) {
        cg_mov_imm64(c, RDI, (uint64_t)(uintptr_t) janet_unwrap_function(constant));
        cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_call);
    } else {
        cg_op_rr(c, CG_MOV_STORE, count, RDI);
        cg_op_rr(c, CG_W | CG_MOV_STORE, values, RSI);
        cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_unwrap_cfunction(constant));
    }
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, value);
    cg_peg_restore_captures(p, slot, 1);
    if (*rule == RULE_MATCHTIME) {
        const Janet falsy[] = { janet_wrap_nil(), janet_wrap_false() };
        for (int i = 0; i < 2; i++) {
            cg_mov_imm64(c, RCX, falsy[i].u64);
            cg_op_rr(c, CG_W | CG_CMP, RCX, value);
            cg_peg_jump(c, CC_E, fail);
        }
    }
    cg_op_rr(c, CG_W | CG_MOV_STORE, value, RAX);
    cg_peg_add(p, p->push, rule[3]);
    return 1;
}

/* Rules that do something with a match of another rule, here or by a function in janet_peg_ends */
static void cg_peg_capture(PegCodegen *p, const uint32_t *rule, PegJumps *fail, PegPlace place) {
    Codegen *c = &p->c;
    int uses_state = *rule != RULE_CAPTURE && *rule != RULE_CAPTURE_NUM;
    int sets_mode = uses_state && *rule != RULE_UNREF && p->accumulates;
    int mode = *rule == RULE_ACCUMULATE ? PEG_MODE_ACCUMULATE : PEG_MODE_NORMAL;
    uint32_t index = rule[*rule == RULE_NTH ? 2 : 1];
    PegPlace inside = cg_peg_inside(p, place, 1 + CG_PEG_CAPSTATE_SLOTS);
    int32_t state = 8 * (place.slot + 1);
    PegJumps done = 0;
    PegJumps differs = 0;
    if (*rule == RULE_ACCUMULATE && !rule[2]) {
        /* Already accumulating, where this is only the rule in it */
        PegJumps accumulate = 0;
        PegPlace same = place;
        same.nesting++;
        cg_cmp_mem_imm(c, CG_PEG_STATE, CG_PEG_FIELD(mode), PEG_MODE_ACCUMULATE);
        cg_peg_jump(c, CC_NE, &accumulate);
        cg_peg_call(p, index, fail, same);
        cg_peg_jump(c, CC_ALWAYS, &done);
        cg_peg_land(c, &accumulate);
    }
    cg_peg_save_text(p, place.slot);
    if (uses_state) cg_peg_save_captures(p, place.slot + 1);
    if (sets_mode) {
        cg_op_rm(c, CG_MOV_LOAD, RAX, CG_PEG_STATE, CG_PEG_FIELD(mode));
        cg_op_rm(c, CG_MOV_STORE, RAX, RSP, state + CG_PEG_MODE_OFFSET);
        cg_op_rm(c, CG_MOV_STORE_IMM, 0, CG_PEG_STATE, CG_PEG_FIELD(mode));
        cg_emit4(c, mode);
    }
    if (*rule == RULE_ACCUMULATE && !rule[2]) cg_peg_call(p, index, sets_mode ? &differs : fail, inside);
    else cg_peg_rule(p, index, sets_mode ? &differs : fail, inside);
    if (sets_mode) {
        cg_op_rm(c, CG_MOV_LOAD, RAX, RSP, state + CG_PEG_MODE_OFFSET);
        cg_op_rm(c, CG_MOV_STORE, RAX, CG_PEG_STATE, CG_PEG_FIELD(mode));
    }
    if (*rule == RULE_CAPTURE) {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, RDX, RSP, 8 * place.slot);
        cg_peg_add(p, p->capture, rule[2]);
    } else if ((*rule != RULE_REPLACE && *rule != RULE_MATCHTIME) || !cg_peg_replace(p, rule, fail, place.slot + 1)) {
        cg_peg_end(p, rule, fail, place.slot);
    }
    if (differs) {
        cg_peg_jump(c, CC_ALWAYS, &done);
        cg_peg_land(c, &differs);
        cg_op_rm(c, CG_MOV_LOAD, RAX, RSP, state + CG_PEG_MODE_OFFSET);
        cg_op_rm(c, CG_MOV_STORE, RAX, CG_PEG_STATE, CG_PEG_FIELD(mode));
        cg_peg_jump(c, CC_ALWAYS, fail);
    }
    cg_peg_land(c, &done);
}

/* Emit a rule. Goes on after it with a match, and jumps to fail otherwise. */
static void cg_peg_rule(PegCodegen *p, uint32_t index, PegJumps *fail, PegPlace place) {
    Codegen *c = &p->c;
    const uint32_t *bytecode = p->peg->bytecode;
    const uint32_t *rule = bytecode + index;
    if (cg_peg_is_simple(rule)) {
        cg_peg_advance(p, cg_peg_simple(p, rule, fail));
        return;
    }
    /* A procedure starts with a nesting of 0 */
    if (place.nesting && ((p->flags[index] & CG_PEG_IS_PROCEDURE) || place.nesting > CG_PEG_NESTING)) {
        cg_peg_call(p, index, fail, place);
        return;
    }
    switch (*rule) {
        default:
            cg_peg_interpret(p, rule, fail, place);
            return;
        case RULE_CHOICE: {
            uint32_t len = rule[1];
            const uint32_t *args = rule + 2;
            if (len == 0) {
                cg_peg_jump(c, CC_ALWAYS, fail);
                return;
            }
            PegPlace inside = cg_peg_inside(p, place, 1 + CG_PEG_CAPSTATE_SLOTS);
            PegJumps done = 0;
            int any = 0;
            for (uint32_t i = 0; i < len - 1; i++) any |= p->flags[args[i]];
            if (any & CG_PEG_MOVES_TEXT) cg_peg_save_text(p, place.slot);
            if (any & CG_PEG_HAS_CAPTURES) cg_peg_save_captures(p, place.slot + 1);
            for (uint32_t i = 0; i < len - 1; i++) {
                PegJumps differs = 0;
                cg_peg_rule(p, args[i], &differs, inside);
                cg_peg_jump(c, CC_ALWAYS, &done);
                cg_peg_land(c, &differs);
                if (p->flags[args[i]] & CG_PEG_MOVES_TEXT) cg_peg_restore_text(p, place.slot);
                if (p->flags[args[i]] & CG_PEG_HAS_CAPTURES) cg_peg_restore_captures(p, place.slot + 1, 0);
            }
            place.nesting++;
            cg_peg_rule(p, args[len - 1], fail, place);
            cg_peg_land(c, &done);
            return;
        }
        case RULE_SEQUENCE: {
            uint32_t len = rule[1];
            const uint32_t *args = rule + 2;
            if (len == 0) return;
            PegPlace inside = cg_peg_inside(p, place, 0);
            for (uint32_t i = 0; i < len - 1; i++) cg_peg_rule(p, args[i], fail, inside);
            place.nesting++;
            cg_peg_rule(p, args[len - 1], fail, place);
            return;
        }
        case RULE_IF: {
            PegPlace inside = cg_peg_inside(p, place, 1);
            if (cg_peg_is_simple(bytecode + rule[1])) {
                cg_peg_simple(p, bytecode + rule[1], fail);
            } else {
                cg_peg_save_text(p, place.slot);
                cg_peg_rule(p, rule[1], fail, inside);
                cg_peg_restore_text(p, place.slot);
            }
            place.nesting++;
            cg_peg_rule(p, rule[2], fail, place);
            return;
        }
        case RULE_IFNOT:
            cg_peg_not(p, rule[1], fail, place);
            place.nesting++;
            cg_peg_rule(p, rule[2], fail, place);
            return;
        case RULE_NOT:
            cg_peg_not(p, rule[1], fail, place);
            return;
        case RULE_LOOK: {
            PegPlace inside = cg_peg_inside(p, place, 1);
            cg_peg_save_text(p, place.slot);
            cg_peg_advance(p, (int32_t) rule[1]);
            cg_op_rm(c, CG_W | CG_CMP_LOAD, CG_PEG_TEXT, CG_PEG_STATE, CG_PEG_FIELD(text_start));
            cg_peg_jump(c, CC_B, fail);
            cg_op_rr(c, CG_W | CG_CMP, CG_PEG_END, CG_PEG_TEXT);
            cg_peg_jump(c, CC_A, fail);
            cg_peg_rule(p, rule[2], fail, inside);
            cg_peg_restore_text(p, place.slot);
            return;
        }
        case RULE_BETWEEN:
            cg_peg_between(p, rule, fail, place);
            return;
        case RULE_TO:
        case RULE_THRU:
            cg_peg_search(p, rule, fail, place);
            return;
        case RULE_DROP:
        case RULE_ONLY_TAGS: {
            PegPlace inside = cg_peg_inside(p, place, CG_PEG_CAPSTATE_SLOTS);
            int has_captures = p->flags[rule[1]] & CG_PEG_HAS_CAPTURES;
            if (has_captures) cg_peg_save_captures(p, place.slot);
            cg_peg_rule(p, rule[1], fail, inside);
            if (has_captures) cg_peg_restore_captures(p, place.slot, *rule == RULE_ONLY_TAGS);
            return;
        }
        case RULE_CONSTANT:
            cg_mov_imm64(c, RAX, p->peg->constants[rule[1]].u64);
            cg_peg_add(p, p->push, rule[2]);
            return;
        case RULE_POSITION:
            cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_TEXT, RAX);
            cg_op_rm(c, CG_W | CG_SUB_LOAD, RAX, CG_PEG_STATE, CG_PEG_FIELD(text_start));
            cg_int_to_xmm(c, 0, RAX);
            cg_op_rr(c, CG_MOVQ_REG_XMM, 0, RAX);
            cg_peg_add(p, p->push, rule[1]);
            return;
        case RULE_CAPTURE:
        case RULE_CAPTURE_NUM:
        case RULE_ACCUMULATE:
        case RULE_GROUP:
        case RULE_NTH:
        case RULE_REPLACE:
        case RULE_MATCHTIME:
        case RULE_MATCHSPLICE:
        case RULE_ERROR:
        case RULE_UNREF:
            cg_peg_capture(p, rule, fail, place);
            return;
    }
}

static void cg_peg_leave(PegCodegen *p, int matches) {
    if (p->frame_size) cg_op_rm(&p->c, CG_W | CG_LEA, RSP, RSP, p->frame_size);
    cg_emit1(&p->c, matches ? 0xF8 : 0xF9); /* clc or stc */
    cg_emit1(&p->c, 0xC3); /* ret */
}

static void cg_peg_procedure(PegCodegen *p, uint32_t index) {
    Codegen *c = &p->c;
    p->entries[index] = (uint32_t) c->count;
    size_t fixup_count = c->fixup_count;
    p->frame_size = p->slot_count = p->has_calls = p->needed_depth = 0;
    for (int pass = 0; pass < 2; pass++) {
        c->count = p->entries[index];
        c->fixup_count = fixup_count;
        PegJumps interpret = 0;
        PegJumps fail = 0;
        if (p->needed_depth) {
            cg_cmp_imm(c, CG_PEG_DEPTH, p->needed_depth);
            cg_peg_jump(c, CC_LE, &interpret);
        }
        if (p->frame_size) cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, -p->frame_size);
        PegPlace place = {0, 0, 0, 1};
        cg_peg_rule(p, index, &fail, place);
        cg_peg_leave(p, 1);
        if (fail) {
            cg_peg_land(c, &fail);
            cg_peg_leave(p, 0);
        }
        if (interpret) {
            cg_peg_land(c, &interpret);
            cg_peg_load_rule(p, RSI, p->peg->bytecode + index);
            cg_peg_call_offset(p, CG_PEG_JMP, p->interpret);
        }
        /* Together with the return address, a multiple of 16 bytes */
        p->frame_size = 8 * p->slot_count;
        if ((p->has_calls || p->slot_count) && !(p->slot_count & 1)) p->frame_size += 8;
    }
}

/* Copy the text of length ecx from r8 to r9. This never reads or writes anything besides it.
 * With a hash, this updates the start of a hash in r10 and leaves the last bits for it
 * in rax, as janet_string_calchash. Moves r9 so that r9 + rcx is the end. Uses rdx and rsi. */
static void cg_copy_text(Codegen *c, int with_hash) {
    const Reg from = R8, to = R9, length = RCX, hash = R10, word = RDX, middle = RSI;
    size_t loop = c->count;
    cg_cmp_imm(c, length, 8);
    size_t no_word = cg_jump_start(c, CC_L);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, word, from, 0);
    cg_op_rm(c, CG_W | CG_MOV_STORE, word, to, 0);
    if (with_hash) {
        cg_mov_imm64(c, RAX, 0xc2b2ae3d27d4eb4fULL);
        cg_op_rr(c, CG_W | CG_IMUL, word, RAX);
        cg_op_rr(c, CG_W | CG_ADD, word, hash);
        cg_shift_imm(c, CG_W, CG_SHIFT_ROL, hash, 31);
        cg_mov_imm64(c, RAX, 0x9e3779b185ebca87ULL);
        cg_op_rr(c, CG_W | CG_IMUL, hash, RAX);
    }
    cg_op_rm(c, CG_W | CG_LEA, from, from, 8);
    cg_op_rm(c, CG_W | CG_LEA, to, to, 8);
    cg_op_rm(c, CG_LEA, length, length, -8);
    cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), loop);

    /* 4 to 7 bytes in two parts that can overlap */
    cg_jump_here(c, no_word);
    cg_cmp_imm(c, length, 4);
    size_t is_short = cg_jump_start(c, CC_L);
    cg_op_rm(c, CG_MOV_LOAD, RAX, from, 0);
    cg_op_rm(c, CG_MOV_STORE, RAX, to, 0);
    cg_op_rxd(c, CG_MOV_LOAD, word, from, length, 0, -4);
    cg_op_rxd(c, CG_MOV_STORE, word, to, length, 0, -4);
    if (with_hash) {
        cg_shift_imm(c, CG_W, CG_SHIFT_SHL, word, 32);
        cg_op_rr(c, CG_W | CG_OR, word, RAX);
    }
    size_t done = cg_jump_start(c, CC_ALWAYS);

    /* The first, middle and last one of up to 3 bytes */
    cg_jump_here(c, is_short);
    if (with_hash) cg_op_rr(c, CG_XOR, RAX, RAX);
    cg_op_rr(c, CG_TEST, length, length);
    size_t is_empty = cg_jump_start(c, CC_E);
    cg_op_rm(c, CG_MOVZX_LOAD8, RAX, from, 0);
    cg_op_rm(c, 0x88, RAX, to, 0); /* mov byte */
    cg_op_rr(c, CG_MOV_STORE, length, middle);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, middle, 1);
    cg_op_rx(c, CG_MOVZX_LOAD8, word, from, middle, 0);
    cg_op_rx(c, 0x88, word, to, middle, 0);
    if (with_hash) {
        cg_shift_imm(c, 0, CG_SHIFT_SHL, RAX, 16);
        cg_shift_imm(c, 0, CG_SHIFT_SHL, word, 24);
        cg_op_rr(c, CG_OR, word, RAX);
    }
    cg_op_rxd(c, CG_MOVZX_LOAD8, word, from, length, 0, -1);
    cg_op_rxd(c, 0x88, word, to, length, 0, -1);
    if (with_hash) {
        cg_op_rr(c, CG_OR, word, RAX);
        cg_op_rr(c, CG_MOV_STORE, length, word);
        cg_shift_imm(c, 0, CG_SHIFT_SHL, word, 8);
        cg_op_rr(c, CG_OR, word, RAX);
    }
    cg_jump_here(c, is_empty);
    cg_jump_here(c, done);
}

/* The free lists need these, and the hash of strings has to be the one of cg_copy_text */
#if JANET_GC_POOL_MAX > 0 && !defined(JANET_PRF)
#define CG_PEG_STRING_MAX (JANET_GC_POOL_MAX - (int32_t) sizeof(JanetStringHead) - 1)
#endif

/* The code at p->capture, which goes on with the code at p->push */
static void cg_peg_emit_capture(PegCodegen *p, size_t append) {
    Codegen *c = &p->c;
    const Reg from = R8, to = R9, length = RCX;
    p->capture = c->count;
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_TEXT, length);
    cg_op_rr(c, CG_W | 0x29, RDX, length); /* sub length, rdx */
    cg_op_rr(c, CG_W | CG_MOV_STORE, RDX, from);
    if (p->accumulates && !p->peg->has_backref) {
        cg_cmp_mem_imm(c, CG_PEG_STATE, CG_PEG_FIELD(mode), PEG_MODE_ACCUMULATE);
        cg_jump_patch(c, cg_jump_start(c, CC_E), append);
    }
    cg_emit1(c, 0x56); /* push rsi, which also aligns the machine stack */
#ifdef CG_PEG_STRING_MAX
    const int32_t head = (int32_t) sizeof(JanetStringHead);
    const Reg vm = RDI, hash = R10, data = R11;
    SlowJumps use_c = { {0}, 0 };
    cg_cmp_imm(c, length, CG_PEG_STRING_MAX);
    cg_slow_if(c, &use_c, CC_A);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, vm, CG_PEG_STATE, CG_PEG_FIELD(vm));
    cg_op_rm(c, CG_W | CG_LEA, vm, vm, CG_VM_START);
    cg_op_rm(c, CG_LEA, RAX, length, head + 1 + JANET_GC_POOL_UNIT - 1);
    cg_shift_imm(c, 0, CG_SHIFT_SHR, RAX, 4);
    cg_op_rm(c, CG_W | CG_LEA, RDX, vm, CG_VM_FIELD(gc_free));
    cg_op_rx(c, CG_W | CG_MOV_LOAD, data, RDX, RAX, 3);
    cg_op_rr(c, CG_W | CG_TEST, data, data);
    cg_slow_if(c, &use_c, CC_E);
    cg_op_rm(c, CG_W | CG_LEA, data, data, head);
    cg_op_rm(c, CG_MOV_STORE, length, data, CG_STRING_FIELD(length));
    cg_op_rm(c, CG_W | CG_LEA, RDX, length, head + 1);
    cg_op_rm(c, CG_W | CG_ADD, RDX, vm, CG_VM_FIELD(next_collection));
    cg_op_rm(c, CG_LEA, hash, length, 1);
    cg_op_rr(c, CG_MOV_STORE, length, RSI);
    cg_track_contents(c, vm, data, head, JANET_MEMORY_STRING);
    cg_op_rr(c, CG_MOV_STORE, RSI, length);
    cg_mov_imm64(c, RAX, 0x9e3779b97f4a7c15ULL);
    cg_op_rr(c, CG_W | CG_IMUL, hash, RAX);
    cg_op_rr(c, CG_W | CG_MOV_STORE, data, to);
    cg_copy_text(c, 1);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, RSI);
    cg_op_rr(c, CG_W | CG_XOR, hash, RSI);
    cg_op_rr(c, CG_XOR, RAX, RAX);
    cg_op_rx(c, 0x88, RAX, to, length, 0); /* mov byte */
    cg_hash_bits(c);
    cg_op_rm(c, CG_MOV_STORE, RDI, data, CG_STRING_FIELD(hash));
    cg_op_rr(c, CG_W | CG_MOV_STORE, data, RAX);
    size_t done = cg_jump_start(c, CC_ALWAYS);
    cg_slow_here(c, &use_c);
#endif
    cg_op_rr(c, CG_W | CG_MOV_STORE, from, RDI);
    cg_op_rr(c, CG_MOV_STORE, length, RSI);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_string);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
#ifdef CG_PEG_STRING_MAX
    cg_jump_here(c, done);
#endif
    cg_mov_imm64(c, RCX, janet_nanbox_tag(JANET_STRING));
    cg_op_rr(c, CG_W | CG_OR, RCX, RAX);
    cg_emit1(c, 0x5E); /* pop rsi */
}

/* The code at p->push, which does the same as janet_peg_push */
static void cg_peg_emit_push(PegCodegen *p, size_t append) {
    Codegen *c = &p->c;
    const Reg value = RAX, tag = RSI, tagged = R8, tags = R9, count = RCX, data = RDX;
    SlowJumps use_c = { {0}, 0 };
    PegJumps accumulate = 0;
    p->push = c->count;
    if (p->accumulates) {
        cg_cmp_mem_imm(c, CG_PEG_STATE, CG_PEG_FIELD(mode), PEG_MODE_NORMAL);
        cg_peg_jump(c, CC_NE, &accumulate);
    }
    if (p->peg->has_backref) {
        cg_op_rm(c, CG_W | CG_MOV_LOAD, tagged, CG_PEG_STATE, CG_PEG_FIELD(tagged_captures));
        cg_op_rm(c, CG_MOV_LOAD, count, tagged, CG_FIELD(JanetArray, count));
        cg_op_rm(c, CG_CMP_LOAD, count, tagged, CG_FIELD(JanetArray, capacity));
        cg_slow_if(c, &use_c, CC_GE);
        cg_op_rm(c, CG_W | CG_MOV_LOAD, tags, CG_PEG_STATE, CG_PEG_FIELD(tags));
        cg_op_rm(c, CG_MOV_LOAD, count, tags, CG_FIELD(JanetBuffer, count));
        cg_op_rm(c, CG_CMP_LOAD, count, tags, CG_FIELD(JanetBuffer, capacity));
        cg_slow_if(c, &use_c, CC_GE);
    }
    cg_op_rm(c, CG_MOV_LOAD, count, CG_PEG_CAPTURES, CG_FIELD(JanetArray, count));
    cg_op_rm(c, CG_CMP_LOAD, count, CG_PEG_CAPTURES, CG_FIELD(JanetArray, capacity));
    cg_slow_if(c, &use_c, CC_GE);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, data, CG_PEG_CAPTURES, CG_FIELD(JanetArray, data));
    cg_op_rx(c, CG_W | CG_MOV_STORE, value, data, count, 3);
    cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, CG_PEG_CAPTURES, CG_FIELD(JanetArray, count));
    if (p->peg->has_backref) {
        cg_op_rm(c, CG_MOV_LOAD, count, tagged, CG_FIELD(JanetArray, count));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, data, tagged, CG_FIELD(JanetArray, data));
        cg_op_rx(c, CG_W | CG_MOV_STORE, value, data, count, 3);
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, tagged, CG_FIELD(JanetArray, count));
        cg_op_rm(c, CG_MOV_LOAD, count, tags, CG_FIELD(JanetBuffer, count));
        cg_op_rm(c, CG_W | CG_MOV_LOAD, data, tags, CG_FIELD(JanetBuffer, data));
        cg_op_rr(c, CG_MOV_STORE, tag, RAX);
        cg_op_rx(c, 0x88, RAX, data, count, 0); /* mov byte */
        cg_op_rm(c, CG_GROUP5, CG_GROUP5_INC, tags, CG_FIELD(JanetBuffer, count));
    }
    cg_emit1(c, 0xC3); /* ret */

    cg_peg_land(c, &accumulate);
    if (p->accumulates && !p->peg->has_backref) {
        const Reg text = R8, type = RCX;
        cg_op_rr(c, CG_W | CG_MOV_STORE, value, text);
        cg_split_pointer(c, text, type);
        cg_cmp_imm(c, type, CG_TAG(JANET_STRING));
        cg_slow_if(c, &use_c, CC_NE);
        cg_op_rm(c, CG_MOV_LOAD, RCX, text, CG_STRING_FIELD(length));
        cg_jump_patch(c, cg_jump_start(c, CC_ALWAYS), append);
    }
    cg_slow_here(c, &use_c);
    cg_op_rr(c, CG_MOV_STORE, tag, RDX);
    cg_op_rr(c, CG_W | CG_MOV_STORE, value, RSI);
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_STATE, RDI);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_peg_push);
    cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, -8);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, 8);
    cg_emit1(c, 0xC3); /* ret */
}

/* Add the text of length ecx at r8 to the scratch buffer */
static void cg_peg_emit_append(PegCodegen *p) {
    Codegen *c = &p->c;
    const Reg from = R8, to = R9, length = RCX, buffer = RDI;
    SlowJumps use_c = { {0}, 0 };
    cg_op_rm(c, CG_W | CG_MOV_LOAD, buffer, CG_PEG_STATE, CG_PEG_FIELD(scratch));
    cg_cmp_imm(c, length, CG_PUSH_LIMIT);
    cg_slow_if(c, &use_c, CC_A);
    cg_op_rm(c, CG_MOVSXD_LOAD, to, buffer, CG_FIELD(JanetBuffer, count));
    cg_op_rm(c, CG_MOVSXD_LOAD, RDX, buffer, CG_FIELD(JanetBuffer, capacity));
    cg_op_rx(c, CG_W | CG_LEA, RAX, to, length, 0);
    cg_op_rr(c, CG_W | CG_CMP, RDX, RAX);
    cg_slow_if(c, &use_c, CC_G);
    cg_op_rm(c, CG_MOV_STORE, RAX, buffer, CG_FIELD(JanetBuffer, count));
    cg_op_rm(c, CG_W | CG_ADD_LOAD, to, buffer, CG_FIELD(JanetBuffer, data));
    cg_copy_text(c, 0);
    cg_emit1(c, 0xC3); /* ret */
    cg_slow_here(c, &use_c);
    cg_op_rr(c, CG_W | CG_MOV_STORE, from, RSI);
    cg_op_rr(c, CG_MOV_STORE, length, RDX);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_buffer_push_bytes);
    cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, -8);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, 8);
    cg_emit1(c, 0xC3); /* ret */
}

/* Code that all patterns start with */
static void cg_peg_prologue(PegCodegen *p) {
    Codegen *c = &p->c;
    /* Enter from C, as PegEnter. The return address and five words make for 48 bytes. */
    static const uint8_t save[] = {
        0x53, 0x41, 0x54, 0x41, 0x55, 0x41, 0x56, 0x41, 0x57 /* push rbx, r12, r13, r14, r15 */
    };
    cg_emit_bytes(c, save, sizeof(save));
    cg_op_rr(c, CG_W | CG_MOV_STORE, RDI, CG_PEG_STATE);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RSI, CG_PEG_TEXT);
    cg_op_rm(c, CG_W | CG_MOV_LOAD, CG_PEG_END, CG_PEG_STATE, CG_PEG_FIELD(text_end));
    cg_op_rm(c, CG_W | CG_MOV_LOAD, CG_PEG_CAPTURES, CG_PEG_STATE, CG_PEG_FIELD(captures));
    cg_op_rm(c, CG_MOV_LOAD, CG_PEG_DEPTH, CG_PEG_STATE, CG_PEG_FIELD(depth));
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RDX);
    PegJumps matches = 0;
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_TEXT, RAX);
    cg_peg_jump(c, CC_AE, &matches);
    cg_op_rr(c, CG_XOR, RAX, RAX);
    cg_peg_land(c, &matches);
    cg_op_rm(c, CG_MOV_STORE, CG_PEG_DEPTH, CG_PEG_STATE, CG_PEG_FIELD(depth));
    static const uint8_t restore[] = {
        0x41, 0x5F, 0x41, 0x5E, 0x41, 0x5D, 0x41, 0x5C, 0x5B, /* pop r15, r14, r13, r12, rbx */
        0xC3 /* ret */
    };
    cg_emit_bytes(c, restore, sizeof(restore));

    /* Like a procedure, but for the rule in RSI. Only moves the text with a match. */
    p->interpret = c->count;
    PegJumps differs = 0;
    cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, -8);
    cg_op_rm(c, CG_MOV_STORE, CG_PEG_DEPTH, CG_PEG_STATE, CG_PEG_FIELD(depth));
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_STATE, RDI);
    cg_op_rr(c, CG_W | CG_MOV_STORE, CG_PEG_TEXT, RDX);
    cg_mov_imm64(c, RAX, (uint64_t)(uintptr_t) janet_peg_interpret);
    cg_op_rr(c, CG_GROUP5, CG_GROUP5_CALL, RAX);
    cg_op_rm(c, CG_W | CG_LEA, RSP, RSP, 8);
    cg_op_rr(c, CG_W | CG_TEST, RAX, RAX); /* Clears the carry flag */
    cg_peg_jump(c, CC_E, &differs);
    cg_op_rr(c, CG_W | CG_MOV_STORE, RAX, CG_PEG_TEXT);
    cg_emit1(c, 0xC3); /* ret */
    cg_peg_land(c, &differs);
    cg_emit1(c, 0xF9); /* stc */
    cg_emit1(c, 0xC3); /* ret */

    size_t append = c->count;
    if (p->accumulates && !p->peg->has_backref) cg_peg_emit_append(p);
    cg_peg_emit_capture(p, append);
    cg_peg_emit_push(p, append);
}

int janet_codegen_compile_peg(JanetPeg *peg) {
    if (peg->machine_code) return 1;
    size_t length = peg->bytecode_len;
    if (length > INT32_MAX) return 0;
    PegCodegen p;
    memset(&p, 0, sizeof(p));
    p.peg = peg;
    p.flags = janet_calloc(length, 1);
    JanetPegCode *pc = janet_malloc(sizeof(JanetPegCode) + length * sizeof(uint32_t));
    if (NULL == p.flags || NULL == pc) {
        JANET_OUT_OF_MEMORY;
    }
    p.entries = pc->entries;
    memset(p.entries, 0xFF, length * sizeof(uint32_t));
    pc->code = NULL;
    if (cg_peg_analyze(&p)) {
        cg_peg_prologue(&p);
        cg_peg_need_procedure(&p, 0);
        for (size_t i = 0; i < p.procedure_count; i++) cg_peg_procedure(&p, p.procedures[i]);
        for (size_t i = 0; i < p.c.fixup_count; i++)
            cg_jump_patch(&p.c, p.c.fixups[i].position, p.entries[p.c.fixups[i].pc]);
        pc->code = cg_map_code(&p.c, &pc->mapped_size);
        pc->size = p.c.count;
    }
    janet_free(p.c.code);
    janet_free(p.c.fixups);
    janet_free(p.flags);
    janet_free(p.procedures);
    if (NULL == pc->code) {
        janet_free(pc);
        return 0;
    }
    peg->machine_code = pc;
    return 1;
}

typedef const uint8_t *(*PegEnter)(PegState *s, const uint8_t *text, const void *procedure);

const uint8_t *janet_codegen_match(const JanetPegCode *pc, uint32_t index, PegState *s, const uint8_t *text) {
    janet_assert(pc->entries[index] != CG_NO_OFFSET, "rule without machine code");
    return ((PegEnter)(uintptr_t) pc->code)(s, text, pc->code + pc->entries[index]);
}

/* A pattern gets compiled once it was used for about as many bytes of text as it takes to
 * make up for that. Every use counts as some more bytes. */
#define CG_PEG_BYTES 2048
#define CG_PEG_BYTES_PER_WORD 8
#define CG_PEG_BYTES_PER_USE 16
/* The first use counts less, as it could be the only one, and end long before the text */
#define CG_PEG_FIRST_USE_DIVISOR 8

void janet_codegen_peg_used(JanetPeg *peg, int32_t text_length) {
    if (janet_vm.sandbox_flags & JANET_SANDBOX_FFI_JIT) return;
    if (peg->interpreted == UINT32_MAX) return; /* Could not be compiled */
    if (!peg->interpreted) text_length /= CG_PEG_FIRST_USE_DIVISOR;
    uint64_t interpreted = (uint64_t) peg->interpreted + (uint64_t) text_length + CG_PEG_BYTES_PER_USE;
    if (interpreted < CG_PEG_BYTES + (uint64_t) peg->bytecode_len * CG_PEG_BYTES_PER_WORD && interpreted < UINT32_MAX) {
        peg->interpreted = (uint32_t) interpreted;
        return;
    }
    peg->interpreted = UINT32_MAX;
    janet_codegen_compile_peg(peg);
}

void janet_codegen_free_peg(JanetPeg *peg) {
    if (!peg->machine_code) return;
    munmap(peg->machine_code->code, peg->machine_code->mapped_size);
    janet_free(peg->machine_code);
    peg->machine_code = NULL;
}

#endif

#else

int janet_codegen_compile(JanetFuncDef *def) {
    (void) def;
    return 0;
}

void janet_codegen_set_active(JanetFuncDef *def, int active) {
    (void) def;
    (void) active;
}

void janet_codegen_free(JanetFuncDef *def) {
    (void) def;
}

void janet_codegen_deinit(void) {
}

#ifdef JANET_PEG

int janet_codegen_compile_peg(JanetPeg *peg) {
    (void) peg;
    return 0;
}

void janet_codegen_free_peg(JanetPeg *peg) {
    (void) peg;
}

#endif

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
              "Small functions that `func` calls can become a part of its code, and are compiled as well. "
              "This can take until `func` has called them often enough, such as for functions in variables or "
              "arguments. "
              "Also takes a pattern from `peg/compile` in place of a function. "
              "Returns `func`.") {
    janet_fixarity(argc, 1);
    int ok;
#ifdef JANET_PEG
    JanetPeg *peg = janet_checkabstract(argv[0], &janet_peg_type);
    if (peg) {
        codegen_assert_supported();
        ok = janet_codegen_compile_peg(peg);
    } else
#endif
    {
        JanetFunction *func = janet_getfunction(argv, 0);
        codegen_assert_supported();
        ok = janet_codegen_compile(func->def);
    }
    if (!ok) janet_panicf("could not compile %v to machine code", argv[0]);
    return argv[0];
}

JANET_CORE_FN(cfun_codegen_code,
              "(codegen/code func)",
              "Get the machine code of a function or pattern as a string, suitable for a disassembler. "
              "Returns nil if it runs in the interpreter.") {
    janet_fixarity(argc, 1);
#ifdef JANET_PEG
    JanetPeg *peg = janet_checkabstract(argv[0], &janet_peg_type);
    if (peg) {
        const JanetPegCode *pc = peg->machine_code;
        return pc ? janet_stringv(pc->code, (int32_t) pc->size) : janet_wrap_nil();
    }
#endif
    JanetFunction *func = janet_getfunction(argv, 0);
    const JanetMachineCode *mc = func->def->machine_code;
    if (NULL == mc || !mc->active) return janet_wrap_nil();
    return janet_stringv(mc->code, (int32_t) mc->size);
}

JANET_CORE_FN(cfun_codegen_auto,
              "(codegen/auto &opt enable)",
              "Set if the current thread compiles functions to machine code when it uses them, "
              "including those from the core library. As many functions run only a few times, they "
              "are compiled after a number of calls and passes through their loops. Patterns from `peg/compile` are compiled after matching enough text. "
              "Off by default. Returns the current setting.") {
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
