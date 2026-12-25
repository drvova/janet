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

#ifndef JANET_CODEGEN_H_defined
#define JANET_CODEGEN_H_defined

#ifndef JANET_AMALG
#include "features.h"
#include <janet.h>
#include "state.h"
#endif

/* The backend emits x86-64 code for the System V calling convention and knows
 * the 64 bit nanbox layout. Every other configuration only interprets. */
#if !defined(JANET_NO_CODEGEN) \
    && defined(__x86_64__) && defined(__LP64__) && defined(__GNUC__) \
    && defined(JANET_NANBOX_64) && JANET_NANBOX_64_POINTER_SHIFT == 0 \
    && !defined(JANET_WINDOWS) && !defined(JANET_PLAN9) && !defined(__COSMOPOLITAN__)
#define JANET_CODEGEN
#endif

/* Machine code for one JanetFuncDef.
 *
 * Compiled code keeps all Janet values in the same fiber stack frames that the
 * interpreter uses, so control can move between the two at any instruction:
 * offsets[i] is the address, relative to code, that continues at bytecode[i].
 * Frames are always up to date when control leaves compiled code. */
typedef struct JanetCallProfile JanetCallProfile;
struct JanetMachineCode {
    uint8_t *code;
    size_t size;
    size_t mapped_size;
    int active; /* 0 while breakpoints or stepping require interpretation */
    int32_t version;
    JanetMachineCode *previous; /* That was replaced by this code, with the same calls */
    JanetCallProfile *calls;
    int32_t call_count;
    uint32_t offsets[];
};

/* Machine code for one pattern. entries[i] is the address, relative to code, of the
 * procedure for the rule at bytecode[i] if it has its own. */
struct JanetPegCode {
    uint8_t *code;
    size_t size;
    size_t mapped_size;
    uint32_t entries[];
};

/* Bring a funcdef and all of its nested funcdefs to machine code. Returns 0 if
 * any of them stays interpreted, which is always safe. */
int janet_codegen_compile(JanetFuncDef *def);

/* Set while a funcdef is being compiled */
#define JANET_FUNCDEF_GCFLAG_COMPILING (1 << 16)

/* Make the interpreter run def, or its machine code again if there is some. The code
 * is kept because it may be running at the moment. */
void janet_codegen_set_active(JanetFuncDef *def, int active);

/* Free machine code along with its funcdef */
void janet_codegen_free(JanetFuncDef *def);

#ifdef JANET_CODEGEN
/* Iterate over the funcdefs that machine code expects to call, which have to stay
 * alive. Starts at position 0, and returns NULL at the end. */
JanetFuncDef *janet_codegen_next_target(const JanetFuncDef *def, int32_t *position);
#endif

/* Release per VM state */
void janet_codegen_deinit(void);

/* Out of line instructions, implemented in vm.c next to the interpreter. Indexed by opcode,
 * and NULL for instructions that only the interpreter implements. The functions run one
 * instruction to completion. */
typedef void (*JanetVMOp)(JanetFiber *fiber, uint32_t *pc);
extern const JanetVMOp janet_vm_ops[JOP_INSTRUCTION_COUNT];

/* Calls and returns for functions from janetc, also in vm.c. The first two are what a
 * JanetNativeCode returns. */
typedef enum {
    JANET_NATIVE_INTERPRET, /* The interpreter has to run the instruction */
    JANET_NATIVE_SWITCH, /* Go on with the current frame, which has changed */
    JANET_NATIVE_NEXT /* Done, go on with the next instruction */
} JanetNativeResult;
JanetNativeResult janet_vm_native_call(JanetFiber *fiber, uint32_t *pc);
JanetNativeResult janet_vm_native_tailcall(JanetFiber *fiber, uint32_t *pc); /* Never next */
JanetNativeResult janet_vm_native_return(JanetFiber *fiber, uint32_t *pc, Janet value); /* Never next */

#ifdef JANET_CODEGEN

/* Run compiled code for the current frame of the fiber, starting at pc. Upon
 * return, the interpreter must continue at the pc stored in the current frame,
 * which might be a different frame. */
void janet_codegen_run(JanetFiber *fiber, const uint32_t *pc);

/* Compile a funcdef that is about to run, or to go through a loop once more, if that
 * seems worthwhile. Only for use with automatic compilation, and if there is no
 * machine code yet. */
void janet_codegen_used(JanetFuncDef *def);

/* Address that continues the current frame at its stored pc, be it in compiled
 * code or by leaving to the interpreter. */
void *janet_codegen_continue(JanetFiber *fiber);

/* These are implemented in vm.c as well. They change the current frame, and return the
 * address at which to continue. */
void *janet_vm_op_call(JanetFiber *fiber, uint32_t *pc);
void *janet_vm_op_tailcall(JanetFiber *fiber, uint32_t *pc);
void *janet_vm_op_collect(JanetFiber *fiber, uint32_t *pc); /* only collects garbage */
/* These can change the running fiber as well */
void *janet_vm_op_enter_fiber(JanetFiber *fiber, uint32_t *pc); /* resume, or next of a fiber */
void *janet_vm_op_leave_fiber(JanetFiber *fiber, uint32_t *pc); /* signal, error, or return from its first frame */

/* Functions of one argument that take only a few machine instructions. All of them
 * take a number, except for those from JANET_INTRINSIC_TYPE on. The type and not take
 * any value, and the status takes a fiber. */
typedef enum {
    JANET_INTRINSIC_NONE,
    JANET_INTRINSIC_ABS,
    JANET_INTRINSIC_SQRT,
    JANET_INTRINSIC_FLOOR,
    JANET_INTRINSIC_CEIL,
    JANET_INTRINSIC_TRUNC,
    JANET_INTRINSIC_ROUND,
    JANET_INTRINSIC_TYPE,
    JANET_INTRINSIC_NOT,
    JANET_INTRINSIC_STATUS,
    JANET_INTRINSIC_COUNT
} JanetIntrinsic;

/* The C functions for numbers, implemented in math.c. Starts with NULL. */
extern const JanetCFunction janet_math_functions[JANET_INTRINSIC_TYPE];
/* The others, implemented in corelib.c, math.c and fiber.c */
extern const JanetCFunction janet_type_function;
extern const JanetCFunction janet_not_function;
extern const JanetCFunction janet_fiber_status_function;

/* The function that makes a string, from corelib.c */
extern const JanetCFunction janet_string_function;

/* The functions that copy a part of an array or tuple, from corelib.c, tuple.c and array.c */
extern const JanetCFunction janet_slice_function;
extern const JanetCFunction janet_tuple_slice_function;
extern const JanetCFunction janet_array_slice_function;

/* The functions that add their arguments to a buffer, from buffer.c */
extern const JanetCFunction janet_push_functions[JANET_PUSH_COUNT];

/* The function that adds its arguments to an array, from array.c */
extern const JanetCFunction janet_array_push_function;

/* The function that creates a fiber, from fiber.c */
extern const JanetCFunction janet_fiber_new_function;

#endif

/* Build the value of a JOP_MAKE_* instruction, implemented in vm.c. Never runs the
 * garbage collector, and cannot fail except for strings and buffers. Tables and
 * structs need an even number of values. */
void janet_vm_make(Janet *result, uint32_t type, const Janet *values, int32_t count);

#endif
