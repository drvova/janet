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

/* What the C code from janetc needs. See JanetNativeCode in janet.h for the interface of the
 * functions, and vm.c for the meaning of the instructions. */

#ifndef JANETC_H_defined
#define JANETC_H_defined

#include "core/features.h"
#include <janet.h>
#include "core/state.h"
#include "core/gc.h"
#include "core/fiber.h"
#include "core/codegen.h"
#include <math.h>
#include <string.h>

#define JANETC_CHECK_OPCODE(op, number) \
    _Static_assert(op == number, "janetc does not know this version of the bytecode")

#define JANETC_IS_NUMBER(x) janet_checktype((x), JANET_NUMBER)

/* The value of a C variable for a number, where otherwise a Janet value would be needed */
#define JANETC_NUMBER(x) ((double) (x))

/* A label before any statement, which not every version of the code uses */
#ifdef __GNUC__
#define JANETC_LABEL __attribute__((unused));
#else
#define JANETC_LABEL ;
#endif

/* For the common cases, which are short. A call would move the numbers in all C variables out of
 * the registers, and the C compiler does not see how often each of the cases happens. */
#ifdef __GNUC__
#define JANETC_INLINE static inline __attribute__((always_inline))
#else
#define JANETC_INLINE static inline
#endif

/* For conditions that nearly always hold, to keep the code for the other case out of the way */
#ifdef __GNUC__
#define JANETC_LIKELY(x) __builtin_expect(!!(x), 1)
#else
#define JANETC_LIKELY(x) (x)
#endif

/* The start of each function */
#define JANETC_BEGIN \
    uint32_t *const code = func->def->bytecode; \
    Janet *stack = fiber->data + fiber->frame; \
    Janet *upvalue; \
    int truth; \
    int32_t length; \
    (void) upvalue; \
    (void) truth; \
    (void) length; \
    (void) stack;

/* Leave the instruction at an offset to the interpreter */
#define JANETC_INTERPRET(at) do { \
    janet_stack_frame(stack)->pc = code + (at); \
    return JANET_NATIVE_INTERPRET; \
} while (0)

/* Run an instruction out of line. It can move the stack. */
#define JANETC_SLOW(op, at) do { \
    janet_vm_ops[op](fiber, code + (at)); \
    stack = fiber->data + fiber->frame; \
} while (0)

/* Whether anything has to happen before the next call or return: a garbage collection, or for
 * calls also suspending the fiber */
#define JANETC_MUST_COLLECT() (janet_vm.next_collection >= janet_vm.gc_threshold)
#ifdef JANET_NO_INTERPRETER_INTERRUPT
#define JANETC_MUST_SUSPEND() 0
#else
#define JANETC_MUST_SUSPEND() janet_atomic_load_relaxed(&janet_vm.auto_suspend)
#endif

/* Calls to and returns from functions of a fixed number of arguments. The functions return 0
 * without any change for the cases that need the general functions in vm.c. */

static inline int janetc_simple_call(JanetFiber *fiber, Janet callee, int32_t new_frame) {
    if (!janet_checktype(callee, JANET_FUNCTION)) return 0;
    JanetFunction *func = janet_unwrap_function(callee);
    JanetFuncDef *def = func->def;
    int32_t argc = fiber->stacktop - fiber->stackstart;
    return def->native && !def->unloaded
           && !(func->gc.flags & JANET_FUNCFLAG_TRACE)
           && !(def->flags & JANET_FUNCDEF_FLAG_VARARG)
           && argc >= def->min_arity && argc <= def->max_arity
           && new_frame + def->slotcount + JANET_FRAME_SIZE <= fiber->capacity
           && fiber->stacktop <= fiber->maxstack
           && !JANETC_MUST_COLLECT() && !JANETC_MUST_SUSPEND();
}

/* Set up the frame for a function whose first argc slots are already in place */
static inline void janetc_start_frame(JanetFiber *fiber, JanetFunction *func, int32_t argc) {
    Janet *stack = fiber->data + fiber->frame;
    for (int32_t i = argc; i < func->def->slotcount; i++) stack[i] = janet_wrap_nil();
    fiber->stacktop = fiber->stackstart = fiber->frame + func->def->slotcount + JANET_FRAME_SIZE;
    janet_stack_frame(stack)->func = func;
    janet_stack_frame(stack)->pc = func->def->bytecode;
}

static inline int janetc_enter(JanetFiber *fiber, uint32_t *pc, Janet callee) {
    if (!janetc_simple_call(fiber, callee, fiber->stackstart)) return 0;
    int32_t argc = fiber->stacktop - fiber->stackstart;
    janet_fiber_frame(fiber)->pc = pc;
    JanetStackFrame *frame = janet_stack_frame(fiber->data + fiber->stackstart);
    frame->prevframe = fiber->frame;
    frame->env = NULL;
    frame->flags = 0;
    fiber->frame = fiber->stackstart;
    janetc_start_frame(fiber, janet_unwrap_function(callee), argc);
    return 1;
}

/* Call a function written in C, and store its result in the slot that the call instruction at
 * pc names */
static inline int janetc_call_c(JanetFiber *fiber, uint32_t *pc, Janet callee) {
    if (!janet_checktype(callee, JANET_CFUNCTION) || fiber->stacktop > fiber->maxstack
            || JANETC_MUST_SUSPEND()) return 0;
    janet_fiber_frame(fiber)->pc = pc;
    int32_t argc = fiber->stacktop - fiber->stackstart;
    janet_fiber_cframe(fiber, janet_unwrap_cfunction(callee));
    Janet result = janet_unwrap_cfunction(callee)(argc, fiber->data + fiber->frame);
    int32_t frame = fiber->frame;
    fiber->frame = janet_fiber_frame(fiber)->prevframe;
    fiber->stacktop = fiber->stackstart = frame;
    (fiber->data + fiber->frame)[(*pc >> 8) & 0xFF] = result;
    if (JANETC_MUST_COLLECT()) janet_collect();
    return 1;
}

static inline int janetc_replace(JanetFiber *fiber, Janet callee) {
    JanetStackFrame *frame = janet_fiber_frame(fiber);
    if (frame->env || !janetc_simple_call(fiber, callee, fiber->frame)) return 0;
    int32_t argc = fiber->stacktop - fiber->stackstart;
    memmove(fiber->data + fiber->frame, fiber->data + fiber->stackstart, (size_t) argc * sizeof(Janet));
    frame->flags |= JANET_STACKFRAME_TAILCALL;
    janetc_start_frame(fiber, janet_unwrap_function(callee), argc);
    return 1;
}

static inline int janetc_leave(JanetFiber *fiber, Janet value) {
    JanetStackFrame *frame = janet_fiber_frame(fiber);
    if (frame->env || (frame->flags & JANET_STACKFRAME_ENTRANCE) || JANETC_MUST_COLLECT()) return 0;
    fiber->stacktop = fiber->stackstart = fiber->frame;
    fiber->frame = frame->prevframe;
    Janet *stack = fiber->data + fiber->frame;
    frame = janet_stack_frame(stack);
    stack[(*frame->pc >> 8) & 0xFF] = value;
    frame->pc++;
    return 1;
}

/* Go on with the new current frame. Only leaves this C function for a different Janet function. */
#define JANETC_CONTINUE_FRAME() do { \
    stack = fiber->data + fiber->frame; \
    if (janet_stack_frame(stack)->func != func || !func->def->native) return JANET_NATIVE_SWITCH; \
    pc = janet_stack_frame(stack)->pc; \
    goto start; \
} while (0)

#define JANETC_CALL(at, callee) do { \
    if (janetc_call_c(fiber, code + (at), callee)) { \
        stack = fiber->data + fiber->frame; \
        /* It might have set a breakpoint in this function */ \
        if (func->def->native) break; \
        janet_stack_frame(stack)->pc = code + (at) + 1; \
        return JANET_NATIVE_INTERPRET; \
    } \
    if (janetc_enter(fiber, code + (at), callee)) JANETC_CONTINUE_FRAME(); \
    int result = janet_vm_native_call(fiber, code + (at)); \
    if (result != JANET_NATIVE_NEXT) return result; \
    stack = fiber->data + fiber->frame; \
} while (0)

/* Point upvalue to a variable of an enclosing function. The interpreter handles the errors, and
 * environments of which it is not known yet whether they are still on a stack. */
#define JANETC_UPVALUE(env_index, index, interpret) do { \
    JanetFuncEnv *env; \
    if (func->def->environments_length <= (env_index) || \
            (env = func->envs[env_index])->length <= (index) || env->offset < 0) \
        interpret \
    upvalue = (env->offset ? env->as.fiber->data + env->offset : env->as.values) + (index); \
} while (0);

/* The remainder of natural numbers does not need the C library, which is slow. The others can
 * have a result of -0. */
JANETC_INLINE double janetc_remainder(double x, double y) {
    if (x >= 0 && x <= INT32_MAX && y >= 1 && y <= INT32_MAX) {
        int32_t a = (int32_t) x, b = (int32_t) y;
        if (a == x && b == y) return a % b;
    }
    return fmod(x, y);
}

static inline double janetc_modulo(double x, double y) {
    if (x >= 0 && x <= INT32_MAX && y >= 1 && y <= INT32_MAX) {
        int32_t a = (int32_t) x, b = (int32_t) y;
        if (a == x && b == y) return a % b;
    }
    return y == 0 ? x : x - y * floor(x / y);
}

/* The operands are numbers here, but can be out of range, which is an error. Wrap makes the
 * result fit dst, a slot or a C variable. */
#define JANETC_BITOP(type, in_range, dst, x, y, expression, slow, wrap) do { \
    double left = (x), right = (y); \
    if (in_range(left) && janet_checkintrange(right)) { \
        type a = (type) left; \
        int32_t b = (int32_t) right; \
        dst = wrap((type) (expression)); \
    } else { \
        slow \
    } \
} while (0);
#define JANETC_BAND(dst, x, y, slow, wrap) \
    JANETC_BITOP(int32_t, janet_checkintrange, dst, x, y, a & b, slow, wrap)
#define JANETC_BOR(dst, x, y, slow, wrap) \
    JANETC_BITOP(int32_t, janet_checkintrange, dst, x, y, a | b, slow, wrap)
#define JANETC_BXOR(dst, x, y, slow, wrap) \
    JANETC_BITOP(int32_t, janet_checkintrange, dst, x, y, a ^ b, slow, wrap)
/* Processors use the lowest bits of the distance, but in C it has to be in range */
#define JANETC_SHIFT_LEFT(dst, x, y, slow, wrap) \
    JANETC_BITOP(int32_t, janet_checkintrange, dst, x, y, (uint32_t) a << (b & 31), slow, wrap)
#define JANETC_SHIFT_RIGHT(dst, x, y, slow, wrap) \
    JANETC_BITOP(int32_t, janet_checkintrange, dst, x, y, a >> (b & 31), slow, wrap)
#define JANETC_SHIFT_RIGHT_UNSIGNED(dst, x, y, slow, wrap) \
    JANETC_BITOP(uint32_t, janet_checkuintrange, dst, x, y, a >> (b & 31), slow, wrap)

JANETC_INLINE int janetc_equals(Janet x, Janet y) {
    if (JANETC_IS_NUMBER(x) && JANETC_IS_NUMBER(y))
        return janet_unwrap_number(x) == janet_unwrap_number(y);
    return janet_equals(x, y);
}

/* The functions below handle the common cases of an instruction, or return 0 */

/* Resolve key to an index into a sequence of len elements */
JANETC_INLINE int janetc_index_at(double key, int32_t len, int32_t *index) {
    if (!(key >= 0 && key < (double) len)) return 0;
    *index = (int32_t) key;
    return (double) *index == key;
}

JANETC_INLINE int janetc_index(Janet key, int32_t len, int32_t *index) {
    return JANETC_IS_NUMBER(key) && janetc_index_at(janet_unwrap_number(key), len, index);
}

JANETC_INLINE int janetc_view(Janet ds, const Janet **data, int32_t *len) {
    if (janet_checktype(ds, JANET_ARRAY)) {
        *data = janet_unwrap_array(ds)->data;
        *len = janet_unwrap_array(ds)->count;
        return 1;
    }
    if (janet_checktype(ds, JANET_TUPLE)) {
        *data = janet_unwrap_tuple(ds);
        *len = janet_tuple_length(*data);
        return 1;
    }
    return 0;
}

static inline int janetc_get(Janet ds, Janet key, Janet *out) {
    const Janet *data;
    int32_t len, index;
    if (janetc_view(ds, &data, &len)) {
        if (!janetc_index(key, len, &index)) return 0;
        *out = data[index];
        return 1;
    }
    if (janet_checktype(ds, JANET_TABLE)) {
        *out = janet_table_get(janet_unwrap_table(ds), key);
        return 1;
    }
    if (janet_checktype(ds, JANET_STRUCT)) {
        *out = janet_struct_get(janet_unwrap_struct(ds), key);
        return 1;
    }
    return 0;
}

/* With a number as the key */
JANETC_INLINE int janetc_get_at(Janet ds, double key, Janet *out) {
    const Janet *data;
    int32_t len, index;
    if (janetc_view(ds, &data, &len)) {
        if (!janetc_index_at(key, len, &index)) return 0;
        *out = data[index];
        return 1;
    }
    return janetc_get(ds, janet_wrap_number(key), out);
}

JANETC_INLINE int janetc_get_index(Janet ds, int32_t index, Janet *out) {
    const Janet *data;
    int32_t len;
    if (!janetc_view(ds, &data, &len)) return 0;
    *out = index < len ? data[index] : janet_wrap_nil();
    return 1;
}

static inline int janetc_put(Janet ds, Janet key, Janet value) {
    int32_t index;
    if (janet_checktype(ds, JANET_TABLE)) {
        janet_table_put(janet_unwrap_table(ds), key, value);
        return 1;
    }
    if (!janet_checktype(ds, JANET_ARRAY)) return 0;
    JanetArray *array = janet_unwrap_array(ds);
    if (!janetc_index(key, array->count, &index)) return 0;
    array->data[index] = value;
    return 1;
}

JANETC_INLINE int janetc_put_at(Janet ds, double key, Janet value) {
    int32_t index;
    if (!janet_checktype(ds, JANET_ARRAY)) return janetc_put(ds, janet_wrap_number(key), value);
    JanetArray *array = janet_unwrap_array(ds);
    if (!janetc_index_at(key, array->count, &index)) return 0;
    array->data[index] = value;
    return 1;
}

JANETC_INLINE int janetc_put_index(Janet ds, int32_t index, Janet value) {
    if (!janet_checktype(ds, JANET_ARRAY)) return 0;
    JanetArray *array = janet_unwrap_array(ds);
    if (index >= array->count) return 0;
    array->data[index] = value;
    return 1;
}

static inline int janetc_next(Janet ds, Janet key, Janet *out) {
    const Janet *data;
    int32_t len, index = -1;
    if (!janetc_view(ds, &data, &len)) return 0;
    if (!janet_checktype(key, JANET_NIL) && !janetc_index(key, len, &index)) return 0;
    index++;
    *out = index < len ? janet_wrap_integer(index) : janet_wrap_nil();
    return 1;
}

/* The length of the types built into Janet, or -1 */
int32_t janetc_length_of_other(Janet ds);

JANETC_INLINE int32_t janetc_length(Janet ds) {
    const Janet *data;
    int32_t len;
    return janetc_view(ds, &data, &len) ? len : janetc_length_of_other(ds);
}

/* Run a compiled program, whose main function is in the image. The functions are in the order
 * of janet_unmarshal_defs. */
int janetc_main(int argc, char **argv, const unsigned char *image, size_t image_size,
                const JanetNativeCode *functions, int32_t function_count);

/* The functions of the core library, in the order of janet_vm.core_defs */
extern const JanetNativeCode janetc_core_functions[];
extern const int32_t janetc_core_function_count;

/* Make the core library of this VM use them */
void janetc_attach_core(void);

#endif
