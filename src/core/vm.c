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
#include "state.h"
#include "fiber.h"
#include "gc.h"
#include "symcache.h"
#include "util.h"
#include "codegen.h"
#endif

#include <math.h>

/* Virtual registers
 *
 * One instruction word
 * CC | BB | AA | OP
 * DD | DD | DD | OP
 * EE | EE | AA | OP
 */
#define A ((*pc >> 8)  & 0xFF)
#define B ((*pc >> 16) & 0xFF)
#define C (*pc >> 24)
#define D (*pc >> 8)
#define E (*pc >> 16)

/* Signed interpretations of registers */
#define CS (*((int32_t *)pc) >> 24)
#define DS (*((int32_t *)pc) >> 8)
#define ES (*((int32_t *)pc) >> 16)

/* How we dispatch instructions. By default, we use
 * a switch inside an infinite loop. For GCC/clang, we use
 * computed gotos. */
#if defined(__GNUC__) && !defined(__EMSCRIPTEN__)
#define JANET_USE_COMPUTED_GOTOS
#endif

#ifdef JANET_USE_COMPUTED_GOTOS
#define VM_START() { goto *op_lookup[first_opcode];
#define VM_END() }
#define VM_OP(op) label_##op :
#define VM_DEFAULT() label_unknown_op:
#define vm_next() goto *op_lookup[*pc & 0xFF]
#define opcode (*pc & 0xFF)
#else
#define VM_START() uint8_t opcode = first_opcode; for (;;) {switch(opcode) {
#define VM_END() }}
#define VM_OP(op) case op :
#define VM_DEFAULT() default:
#define vm_next() opcode = *pc & 0xFF; continue
#endif

/* Commit and restore VM state before possible longjmp */
#define vm_commit() do { janet_stack_frame(stack)->pc = pc; } while (0)
#define vm_restore() do { \
    stack = fiber->data + fiber->frame; \
    pc = janet_stack_frame(stack)->pc; \
    func = janet_stack_frame(stack)->func; \
} while (0)
#define vm_return(sig, val) do { \
    janet_vm.return_reg[0] = (val); \
    vm_commit(); \
    vm_leave(sig); \
} while (0)
#define vm_return_no_restore(sig, val) do { \
    janet_vm.return_reg[0] = (val); \
    vm_leave(sig); \
} while (0)
/* Return from the loop unless another fiber can go on in it */
#define vm_leave(sig) do { \
    if (!can_switch || !vm_switch_back(sig)) return (sig); \
    goto switched; \
} while (0)

/* Next instruction variations */
#define maybe_collect() do {\
    if (janet_vm.next_collection >= janet_vm.gc_threshold) janet_collect(); } while (0)
#define vm_pcnext() pc++; vm_next()
#define vm_checkgc_pcnext() maybe_collect(); vm_pcnext()

/* Continue with what janetc compiled if the current function comes from there */
#define vm_enter_native() do { \
    if (func->def->native) { \
        vm_commit(); \
        vm_run_native(fiber); \
        vm_restore(); \
    } \
} while (0)

/* Continue in machine code if the current function has some */
#ifdef JANET_CODEGEN
#define vm_enter_compiled() do { \
    if (func->def->machine_entry) { \
        janet_codegen_run(fiber, pc); \
        fiber = janet_vm.fiber; \
        vm_restore(); \
    } \
    vm_enter_native(); \
} while (0)
#define vm_auto_compile(func) do { \
    if (janet_vm.codegen_auto && !(func)->def->machine_code) janet_codegen_used((func)->def); \
} while (0)
#define vm_auto_compile_loop() do { \
    if (janet_vm.codegen_auto) { \
        vm_auto_compile(func); \
        vm_enter_compiled(); \
    } \
} while (0)
#else
#define vm_enter_compiled() vm_enter_native()
#define vm_auto_compile(func)
#define vm_auto_compile_loop()
#endif

/* Handle certain errors in main vm loop */
#define vm_throw(e) do { vm_commit(); janet_panic(e); } while (0)
#define vm_assert(cond, e) do {if (!(cond)) vm_throw((e)); } while (0)
#define vm_assert_type(X, T) do { \
    if (!(janet_checktype((X), (T)))) { \
        vm_commit(); \
        janet_panicf("expected %T, got %v", (1 << (T)), (X)); \
    } \
} while (0)
#define vm_assert_types(X, TS) do { \
    if (!(janet_checktypes((X), (TS)))) { \
        vm_commit(); \
        janet_panicf("expected %T, got %v", (TS), (X)); \
    } \
} while (0)
#ifdef JANET_NO_INTERPRETER_INTERRUPT
#define vm_maybe_auto_suspend(COND)
#else
/* Checked on all calls & backward jump, so avoid func call where compiler allows */
#if defined(__GNUC__) && !defined(JANET_USE_STDATOMIC) && !defined(JANET_PLAN9)
#define vm_load_relaxed(x) __atomic_load_n((x), __ATOMIC_RELAXED)
#else
#define vm_load_relaxed(x) janet_atomic_load_relaxed(x)
#endif
#define vm_maybe_auto_suspend(COND) do { \
    if ((COND) && vm_load_relaxed(&janet_vm.auto_suspend)) { \
        fiber->flags |= (JANET_FIBER_RESUME_NO_USEVAL | JANET_FIBER_RESUME_NO_SKIP); \
        vm_return(JANET_SIGNAL_INTERRUPT, janet_wrap_nil()); \
    } \
} while (0)
#endif

/* Loops always contain a jump that does not go forwards */
#define vm_jump(OFFSET) do { \
    int32_t offset = (OFFSET); \
    vm_maybe_auto_suspend(offset <= 0); \
    pc += offset; \
    if (offset <= 0) vm_auto_compile_loop(); \
} while (0)

/* Templates for certain patterns in opcodes */
#define vm_binop_immediate(op)\
    {\
        Janet op1 = stack[B];\
        if (!janet_checktype(op1, JANET_NUMBER)) {\
            vm_commit();\
            Janet _argv[2] = { op1, janet_wrap_number(CS) };\
            Janet a = janet_mcall(#op, 2, _argv);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        } else {\
            double x1 = janet_unwrap_number(op1);\
            stack[A] = janet_wrap_number(x1 op CS);\
            vm_pcnext();\
        }\
    }
#define _vm_bitop_immediate(op, type1, rangecheck, msg)\
    {\
        Janet op1 = stack[B];\
        if (!janet_checktype(op1, JANET_NUMBER)) {\
            vm_commit();\
            Janet _argv[2] = { op1, janet_wrap_number(CS) };\
            Janet a = janet_mcall(#op, 2, _argv);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        } else {\
            double y1 = janet_unwrap_number(op1);\
            if (!rangecheck(y1)) { vm_commit(); janet_panicf("value %v out of range for " msg, op1); }\
            type1 x1 = (type1) y1;\
            stack[A] = janet_wrap_number((type1) (x1 op CS));\
            vm_pcnext();\
        }\
    }
#define vm_bitop_immediate(op) _vm_bitop_immediate(op, int32_t, janet_checkintrange, "32-bit signed integers");
#define vm_bitopu_immediate(op) _vm_bitop_immediate(op, uint32_t, janet_checkuintrange, "32-bit unsigned integers");
#define _vm_binop(op, wrap)\
    {\
        Janet op1 = stack[B];\
        Janet op2 = stack[C];\
        if (janet_checktype(op1, JANET_NUMBER) && janet_checktype(op2, JANET_NUMBER)) {\
            double x1 = janet_unwrap_number(op1);\
            double x2 = janet_unwrap_number(op2);\
            stack[A] = wrap(x1 op x2);\
            vm_pcnext();\
        } else {\
            vm_commit();\
            Janet a = janet_binop_call(#op, "r" #op, op1, op2);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        }\
    }
#define vm_binop(op) _vm_binop(op, janet_wrap_number)
/* expr is in terms of x1 and x2 */
#define vm_mathop(lmethod, rmethod, expr)\
    {\
        Janet op1 = stack[B];\
        Janet op2 = stack[C];\
        if (janet_checktype(op1, JANET_NUMBER) && janet_checktype(op2, JANET_NUMBER)) {\
            double x1 = janet_unwrap_number(op1);\
            double x2 = janet_unwrap_number(op2);\
            stack[A] = janet_wrap_number(expr);\
            vm_pcnext();\
        } else {\
            vm_commit();\
            Janet a = janet_binop_call(lmethod, rmethod, op1, op2);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        }\
    }
#define _vm_bitop(op, type1, rangecheck, msg)\
    {\
        Janet op1 = stack[B];\
        Janet op2 = stack[C];\
        if (janet_checktype(op1, JANET_NUMBER) && janet_checktype(op2, JANET_NUMBER)) {\
            double y1 = janet_unwrap_number(op1);\
            double y2 = janet_unwrap_number(op2);\
            if (!rangecheck(y1)) { vm_commit(); janet_panicf("value %v out of range for " msg, op1); }\
            if (!janet_checkintrange(y2)) { vm_commit(); janet_panicf("rhs must be valid 32-bit signed integer, got %f", y2); }\
            type1 x1 = (type1) y1;\
            int32_t x2 = (int32_t) y2;\
            stack[A] = janet_wrap_number((type1) (x1 op x2));\
            vm_pcnext();\
        } else {\
            vm_commit();\
            Janet a = janet_binop_call(#op, "r" #op, op1, op2);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        }\
    }
#define vm_bitop(op) _vm_bitop(op, int32_t, janet_checkintrange, "32-bit signed integers")
#define vm_bitopu(op) _vm_bitop(op, uint32_t, janet_checkuintrange, "32-bit unsigned integers")
#define vm_compop(op) \
    {\
        Janet op1 = stack[B];\
        Janet op2 = stack[C];\
        if (janet_checktype(op1, JANET_NUMBER) && janet_checktype(op2, JANET_NUMBER)) {\
            double x1 = janet_unwrap_number(op1);\
            double x2 = janet_unwrap_number(op2);\
            stack[A] = janet_wrap_boolean(x1 op x2);\
            vm_pcnext();\
        } else {\
            vm_commit();\
            Janet a = janet_wrap_boolean(janet_compare(op1, op2) op 0);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        }\
    }
#define vm_compop_imm(op) \
    {\
        Janet op1 = stack[B];\
        if (janet_checktype(op1, JANET_NUMBER)) {\
            double x1 = janet_unwrap_number(op1);\
            double x2 = (double) CS; \
            stack[A] = janet_wrap_boolean(x1 op x2);\
            vm_pcnext();\
        } else {\
            vm_commit();\
            Janet a = janet_wrap_boolean(janet_compare(op1, janet_wrap_integer(CS)) op 0);\
            stack = fiber->data + fiber->frame;\
            stack[A] = a;\
            vm_checkgc_pcnext();\
        }\
    }

/* Resolve key to an index into a sequence of len elements. Returns 1 and
 * sets *index if key is an integer in [0, len), otherwise returns 0. */
static inline int vm_seq_index(Janet key, int32_t len, int32_t *index) {
    /* 64-bit nanboxing makes non-numbers NaN, failing the range check */
#ifndef JANET_NANBOX_64
    if (!janet_checktype(key, JANET_NUMBER)) return 0;
#endif
    double d = janet_unwrap_number(key);
    if (!(d >= 0 && d < (double) len)) return 0;
    int32_t i = (int32_t) d;
    if ((double) i != d) return 0;
    *index = i;
    return 1;
}

/* Template for JOP_IN and JOP_GET which reads arrays and tuples for
 * valid key indexes inline and tables and structs directly. The rest
 * fall through getter */
#define vm_getop(getter) \
    {\
        Janet ds = stack[B];\
        Janet key = stack[C];\
        int32_t index;\
        switch (janet_type(ds)) {\
            default:\
                break;\
            case JANET_ARRAY: {\
                JanetArray *array = janet_unwrap_array(ds);\
                if (!vm_seq_index(key, array->count, &index)) break;\
                stack[A] = array->data[index];\
                vm_pcnext();\
            }\
            case JANET_TUPLE: {\
                const Janet *tuple = janet_unwrap_tuple(ds);\
                if (!vm_seq_index(key, janet_tuple_length(tuple), &index)) break;\
                stack[A] = tuple[index];\
                vm_pcnext();\
            }\
            case JANET_TABLE: {\
                vm_commit();\
                Janet a = janet_table_get(janet_unwrap_table(ds), key);\
                stack = fiber->data + fiber->frame;\
                stack[A] = a;\
                vm_pcnext();\
            }\
            case JANET_STRUCT: {\
                vm_commit();\
                Janet a = janet_struct_get(janet_unwrap_struct(ds), key);\
                stack = fiber->data + fiber->frame;\
                stack[A] = a;\
                vm_pcnext();\
            }\
        }\
        /* Arrays and tuples with rejected keys and default reach this */\
        vm_commit();\
        Janet a = getter(ds, key);\
        stack = fiber->data + fiber->frame;\
        stack[A] = a;\
        vm_pcnext();\
    }

/* Trace a function call.
 * This is a macro to avoid stale argv if janet_eprintf resizes the stack
 */
#define vm_do_trace(func, argc, argv) do { \
    JanetFunction* _func = (func);\
    janet_funcdef_load(_func->def); \
    if (_func->def->name) {\
        janet_eprintf("trace (%S", _func->def->name);\
    } else {\
        janet_eprintf("trace (%p", janet_wrap_function(_func));\
    }\
    int32_t _argc = (argc);\
    for (int32_t i = 0; i < _argc; i++) {\
        janet_eprintf(" %p", (argv)[i]);\
    }\
    janet_eprintf(")\n");\
} while (0)

/* Invoke a method once we have looked it up */
static Janet janet_method_invoke(Janet method, int32_t argc, Janet *argv) {
    switch (janet_type(method)) {
        case JANET_CFUNCTION:
            return (janet_unwrap_cfunction(method))(argc, argv);
        case JANET_FUNCTION: {
            JanetFunction *fun = janet_unwrap_function(method);
            return janet_call(fun, argc, argv);
        }
        case JANET_ABSTRACT: {
            JanetAbstract abst = janet_unwrap_abstract(method);
            const JanetAbstractType *at = janet_abstract_type(abst);
            if (NULL != at->call) {
                return at->call(abst, argc, argv);
            }
        }
        /* fallthrough */
        case JANET_STRING:
        case JANET_BUFFER:
        case JANET_TABLE:
        case JANET_STRUCT:
        case JANET_ARRAY:
        case JANET_TUPLE: {
            if (argc != 1) {
                janet_panicf("%v called with %d arguments, possibly expected 1", method, argc);
            }
            return janet_in(method, argv[0]);
        }
        default: {
            if (argc != 1) {
                janet_panicf("%v called with %d arguments, possibly expected 1", method, argc);
            }
            return janet_in(argv[0], method);
        }
    }
}

/* Call a non function type from a JOP_CALL or JOP_TAILCALL instruction.
 * Assumes that the arguments are on the fiber stack. */
static Janet call_nonfn(JanetFiber *fiber, Janet callee) {
    int32_t argc = fiber->stacktop - fiber->stackstart;
    Janet *argv = fiber->data + fiber->stackstart;
    fiber->stacktop = fiber->stackstart;
    if (argc == 1) {
        /* The most common cases of janet_in */
        int32_t index;
        if (janet_checktype(callee, JANET_ARRAY)) {
            JanetArray *array = janet_unwrap_array(callee);
            if (vm_seq_index(argv[0], array->count, &index)) return array->data[index];
        } else if (janet_checktype(callee, JANET_TUPLE)) {
            const Janet *tuple = janet_unwrap_tuple(callee);
            if (vm_seq_index(argv[0], janet_tuple_length(tuple), &index)) return tuple[index];
        } else if (janet_checktype(callee, JANET_TABLE)) {
            return janet_table_get(janet_unwrap_table(callee), argv[0]);
        }
    }
    return janet_method_invoke(callee, argc, argv);
}

/* Method lookup could potentially handle tables specially... */
static Janet method_to_fun(Janet method, Janet obj) {
    return janet_get(obj, method);
}

/* Get a callable from a keyword method name and ensure that it is valid. */
static Janet resolve_method(Janet name, JanetFiber *fiber) {
    int32_t argc = fiber->stacktop - fiber->stackstart;
    if (argc < 1) janet_panicf("method call (%v) takes at least 1 argument, got 0", name);
    Janet callee = method_to_fun(name, fiber->data[fiber->stackstart]);
    if (janet_checktype(callee, JANET_NIL))
        janet_panicf("unknown method %v invoked on %v", name, fiber->data[fiber->stackstart]);
    return callee;
}

/* Lookup method on value x */
static Janet janet_method_lookup(Janet x, const char *name) {
    return method_to_fun(janet_ckeywordv(name), x);
}

static Janet janet_unary_call(const char *method, Janet arg) {
    Janet m = janet_method_lookup(arg, method);
    if (janet_checktype(m, JANET_NIL)) {
        janet_panicf("could not find method :%s for %v", method, arg);
    } else {
        Janet argv[1] = { arg };
        return janet_method_invoke(m, 1, argv);
    }
}

/* Call a method first on the righthand side, and then on the left hand side with a prefix */
static Janet janet_binop_call(const char *lmethod, const char *rmethod, Janet lhs, Janet rhs) {
    Janet lm = janet_method_lookup(lhs, lmethod);
    if (janet_checktype(lm, JANET_NIL)) {
        /* Invert order for rmethod */
        Janet lr = janet_method_lookup(rhs, rmethod);
        Janet argv[2] = { rhs, lhs };
        if (janet_checktype(lr, JANET_NIL)) {
            janet_panicf("could not find method :%s for %v or :%s for %v",
                         lmethod, lhs,
                         rmethod, rhs);
        }
        return janet_method_invoke(lr, 2, argv);
    } else {
        Janet argv[2] = { lhs, rhs };
        return janet_method_invoke(lm, 2, argv);
    }
}

/* Forward declaration */
static JanetSignal janet_check_can_resume(JanetFiber *fiber, Janet *out, int is_cancel);
static JanetSignal janet_continue_no_check(JanetFiber *fiber, Janet in, Janet *out);

/* JOP_CLOSURE */
static void vm_op_closure(JanetFiber *fiber, uint32_t *pc) {
    Janet *stack = fiber->data + fiber->frame;
    JanetFunction *func = janet_stack_frame(stack)->func;
    int32_t defindex = (int32_t)E;
    vm_assert(defindex < func->def->defs_length, "invalid funcdef");
    JanetFuncDef *fd = func->def->defs[defindex];
    int32_t elen = fd->environments_length;
    JanetFunction *fn = janet_gcalloc(JANET_MEMORY_FUNCTION, sizeof(JanetFunction) + ((size_t) elen * sizeof(JanetFuncEnv *)));
    fn->def = fd;
    for (int32_t i = 0; i < elen; ++i) {
        int32_t inherit = fd->environments[i];
        if (inherit < 0 || inherit >= func->def->environments_length) {
            JanetStackFrame *frame = janet_stack_frame(stack);
            if (!frame->env) {
                /* Lazy capture of current stack frame */
                JanetFuncEnv *env = janet_gcalloc(JANET_MEMORY_FUNCENV, sizeof(JanetFuncEnv));
                env->offset = fiber->frame;
                env->as.fiber = fiber;
                env->length = func->def->slotcount;
                frame->env = env;
            }
            fn->envs[i] = frame->env;
        } else {
            fn->envs[i] = func->envs[inherit];
        }
    }
    stack[A] = janet_wrap_function(fn);
}

void janet_vm_make(Janet *result, uint32_t type, const Janet *values, int32_t count) {
    switch (type) {
        default:
        case JOP_MAKE_ARRAY:
            *result = janet_wrap_array(janet_array_n(values, count));
            break;
        case JOP_MAKE_TUPLE:
            *result = janet_wrap_tuple(janet_tuple_n(values, count));
            break;
        case JOP_MAKE_BRACKET_TUPLE: {
            const Janet *tup = janet_tuple_n(values, count);
            janet_tuple_flag(tup) |= JANET_TUPLE_FLAG_BRACKETCTOR;
            *result = janet_wrap_tuple(tup);
            break;
        }
        case JOP_MAKE_TABLE: {
            JanetTable *table = janet_table(count / 2);
            for (int32_t i = 0; i < count; i += 2)
                janet_table_put(table, values[i], values[i + 1]);
            *result = janet_wrap_table(table);
            break;
        }
        case JOP_MAKE_STRUCT: {
            JanetKV *st = janet_struct_begin(count / 2);
            for (int32_t i = 0; i < count; i += 2)
                janet_struct_put(st, values[i], values[i + 1]);
            *result = janet_wrap_struct(janet_struct_end(st));
            break;
        }
        case JOP_MAKE_STRING: {
            JanetBuffer buffer;
            janet_buffer_init(&buffer, 10 * count);
            for (int32_t i = 0; i < count; i++)
                janet_to_string_b(&buffer, values[i]);
            *result = janet_stringv(buffer.data, buffer.count);
            janet_buffer_deinit(&buffer);
            break;
        }
        case JOP_MAKE_BUFFER: {
            JanetBuffer *buffer = janet_buffer(10 * count);
            for (int32_t i = 0; i < count; i++)
                janet_to_string_b(buffer, values[i]);
            *result = janet_wrap_buffer(buffer);
            break;
        }
    }
}

/* All JOP_MAKE_* instructions, which build a value from the pushed arguments */
static void vm_op_make(JanetFiber *fiber, uint32_t *pc) {
    Janet *stack = fiber->data + fiber->frame;
    int32_t count = fiber->stacktop - fiber->stackstart;
    uint32_t type = *pc & 0x7F;
    if ((count & 1) && (type == JOP_MAKE_TABLE || type == JOP_MAKE_STRUCT)) {
        vm_commit();
        janet_panicf("expected even number of arguments to %s constructor, got %d",
                     type == JOP_MAKE_TABLE ? "table" : "struct", count);
    }
    janet_vm_make(stack + D, type, fiber->data + fiber->stackstart, count);
    fiber->stacktop = fiber->stackstart;
}

/* Pass the value that a new fiber is resumed with to its function */
static void vm_pass_argument(JanetFiber *fiber, Janet in) {
    if (janet_checktype(in, JANET_NIL)) return;
    Janet *stack = fiber->data + fiber->frame;
    JanetFunction *func = janet_stack_frame(stack)->func;
    if (NULL == func) return;
    if (func->def->arity > 0) {
        stack[0] = in;
    } else if (func->def->flags & JANET_FUNCDEF_FLAG_VARARG) {
        stack[0] = janet_wrap_tuple(janet_tuple_n(&in, 1));
    }
}

/*
 * Fibers in the same loop
 *
 * Resuming a fiber usually does not need another call of janet_continue. Instead, the loop that
 * runs the parent goes on with the child until there is a signal, and then with the parent. Such
 * a child has fiber->parent set while it is running. All fibers of a loop share the state that
 * janet_continue has saved for the first one, including where signals from C functions go to.
 *
 * This is only possible while no C function is running between both fibers, as it would have
 * to return first. janet_vm.switch_stackn tells.
 */

/* Check if the running loop can go on with a fiber. Anything unusual is left to janet_continue. */
static int vm_can_switch(const JanetFiber *child) {
    JanetFiberStatus status = janet_fiber_status((JanetFiber *) child);
#ifdef JANET_EV
    if (child->ev_callback) return 0;
#endif
    return janet_vm.stackn == janet_vm.switch_stackn &&
           janet_vm.stackn < JANET_RECURSION_GUARD &&
           (status == JANET_STATUS_NEW || status == JANET_STATUS_PENDING) &&
           NULL == child->child &&
           !(child->gc.flags & JANET_FIBER_EV_GCFLAG_ROOT) &&
           !(child->flags & (JANET_FIBER_RESUME_SIGNAL | JANET_FIBER_BREAKPOINT | JANET_FIBER_DID_LONGJUMP));
}

/* Make child the running fiber. The parent has to be at the instruction that receives the
 * value of the child. The loop has to go on in the frame of janet_vm.fiber afterwards. */
static void vm_switch(JanetFiber *parent, JanetFiber *child, Janet in) {
    JanetStackFrame *frame = janet_fiber_frame(child);
    if (janet_fiber_status(child) == JANET_STATUS_NEW) vm_pass_argument(child, in);
    if (!(child->flags & JANET_FIBER_RESUME_NO_USEVAL)) {
        uint32_t *pc = frame->pc;
        child->data[child->frame + A] = in;
    }
    if (!(child->flags & JANET_FIBER_RESUME_NO_SKIP)) frame->pc++;
    child->flags &= ~JANET_FIBER_FLAG_MASK;
    child->last_value = janet_wrap_nil();
    child->parent = parent;
    parent->child = child;
    janet_fiber_set_status(child, JANET_STATUS_ALIVE);
    janet_vm.stackn++;
    janet_vm.switch_stackn++;
    janet_vm.fiber = child;
#ifdef JANET_CODEGEN
    if (frame->pc == frame->func->def->bytecode) vm_auto_compile(frame->func);
#endif
}

/* Suspend or finish the running fiber with a signal, whose value is in janet_vm.return_reg. Makes
 * the closest parent that handles the signal the running fiber, with the value stored and at its
 * next instruction. If there is none in this loop, the signal is for the first fiber of the loop,
 * which becomes the running one, and the result is 0. */
static int vm_switch_back(JanetSignal sig) {
    JanetFiber *child = janet_vm.fiber;
    while (child->parent) {
        JanetFiber *parent = child->parent;
        Janet value = janet_vm.return_reg[0];
        child->parent = NULL;
        child->last_value = value;
        janet_fiber_set_status(child, sig);
        janet_vm.stackn--;
        janet_vm.switch_stackn--;
        janet_vm.fiber = parent;
        if (sig == JANET_SIGNAL_OK || (child->flags & (1 << sig))) {
            Janet *stack = parent->data + parent->frame;
            uint32_t *pc = janet_stack_frame(stack)->pc;
            stack[A] = (*pc & 0x7F) == JOP_NEXT ? janet_fiber_next_key(sig) : value;
            janet_stack_frame(stack)->pc = pc + 1;
            parent->child = NULL;
            maybe_collect();
            return 1;
        }
        child = parent;
    }
    return 0;
}

/* Run functions from janetc until the interpreter has to go on at the pc of the current frame */
static void vm_run_native(JanetFiber *fiber) {
    JanetStackFrame *frame;
    do {
        frame = janet_fiber_frame(fiber);
    } while (frame->func->def->native && frame->func->def->native(fiber, frame->func, frame->pc));
}

/* Interpreter main loop */
static JanetSignal run_vm(JanetFiber *fiber, Janet in) {

    /* opcode -> label lookup if using clang/GCC */
#ifdef JANET_USE_COMPUTED_GOTOS
    static void *op_lookup[255] = {
        &&label_JOP_NOOP,
        &&label_JOP_ERROR,
        &&label_JOP_TYPECHECK,
        &&label_JOP_RETURN,
        &&label_JOP_RETURN_NIL,
        &&label_JOP_ADD_IMMEDIATE,
        &&label_JOP_ADD,
        &&label_JOP_SUBTRACT_IMMEDIATE,
        &&label_JOP_SUBTRACT,
        &&label_JOP_MULTIPLY_IMMEDIATE,
        &&label_JOP_MULTIPLY,
        &&label_JOP_DIVIDE_IMMEDIATE,
        &&label_JOP_DIVIDE,
        &&label_JOP_DIVIDE_FLOOR,
        &&label_JOP_MODULO,
        &&label_JOP_REMAINDER,
        &&label_JOP_BAND,
        &&label_JOP_BOR,
        &&label_JOP_BXOR,
        &&label_JOP_BNOT,
        &&label_JOP_SHIFT_LEFT,
        &&label_JOP_SHIFT_LEFT_IMMEDIATE,
        &&label_JOP_SHIFT_RIGHT,
        &&label_JOP_SHIFT_RIGHT_IMMEDIATE,
        &&label_JOP_SHIFT_RIGHT_UNSIGNED,
        &&label_JOP_SHIFT_RIGHT_UNSIGNED_IMMEDIATE,
        &&label_JOP_MOVE_FAR,
        &&label_JOP_MOVE_NEAR,
        &&label_JOP_JUMP,
        &&label_JOP_JUMP_IF,
        &&label_JOP_JUMP_IF_NOT,
        &&label_JOP_JUMP_IF_NIL,
        &&label_JOP_JUMP_IF_NOT_NIL,
        &&label_JOP_GREATER_THAN,
        &&label_JOP_GREATER_THAN_IMMEDIATE,
        &&label_JOP_LESS_THAN,
        &&label_JOP_LESS_THAN_IMMEDIATE,
        &&label_JOP_EQUALS,
        &&label_JOP_EQUALS_IMMEDIATE,
        &&label_JOP_COMPARE,
        &&label_JOP_LOAD_NIL,
        &&label_JOP_LOAD_TRUE,
        &&label_JOP_LOAD_FALSE,
        &&label_JOP_LOAD_INTEGER,
        &&label_JOP_LOAD_CONSTANT,
        &&label_JOP_LOAD_UPVALUE,
        &&label_JOP_LOAD_SELF,
        &&label_JOP_SET_UPVALUE,
        &&label_JOP_CLOSURE,
        &&label_JOP_PUSH,
        &&label_JOP_PUSH_2,
        &&label_JOP_PUSH_3,
        &&label_JOP_PUSH_ARRAY,
        &&label_JOP_CALL,
        &&label_JOP_TAILCALL,
        &&label_JOP_RESUME,
        &&label_JOP_SIGNAL,
        &&label_JOP_PROPAGATE,
        &&label_JOP_IN,
        &&label_JOP_GET,
        &&label_JOP_PUT,
        &&label_JOP_GET_INDEX,
        &&label_JOP_PUT_INDEX,
        &&label_JOP_LENGTH,
        &&label_JOP_MAKE_ARRAY,
        &&label_JOP_MAKE_BUFFER,
        &&label_JOP_MAKE_STRING,
        &&label_JOP_MAKE_STRUCT,
        &&label_JOP_MAKE_TABLE,
        &&label_JOP_MAKE_TUPLE,
        &&label_JOP_MAKE_BRACKET_TUPLE,
        &&label_JOP_GREATER_THAN_EQUAL,
        &&label_JOP_LESS_THAN_EQUAL,
        &&label_JOP_NEXT,
        &&label_JOP_NOT_EQUALS,
        &&label_JOP_NOT_EQUALS_IMMEDIATE,
        &&label_JOP_CANCEL,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op,
        &&label_unknown_op
    };
#endif

    /* Interpreter state */
    const int can_switch = janet_vm.stackn == janet_vm.switch_stackn;
    register Janet *stack;
    register uint32_t *pc;
    register JanetFunction *func;

    /* NOTE: Flag smuggling! We "smuggle" the fiber sigal in the gc.flags field instead of the usual flags field */
    if (fiber->flags & JANET_FIBER_RESUME_SIGNAL) {
        /* Get the signal */
        JanetSignal sig = (fiber->gc.flags & JANET_FIBER_STATUS_MASK) >> JANET_FIBER_STATUS_OFFSET;
        /* Clear the signal */
        fiber->gc.flags &= ~JANET_FIBER_STATUS_MASK;
        fiber->flags &= ~JANET_FIBER_RESUME_SIGNAL;
        janet_vm.return_reg[0] = in;
        return sig;
    }

    vm_restore();

    if (fiber->flags & JANET_FIBER_DID_LONGJUMP) {
        if (janet_fiber_frame(fiber)->func == NULL) {
            /* Inside a c function */
            janet_fiber_popframe(fiber);
            vm_restore();
        }
        /* Check if we were at a tail call instruction. If so, do implicit return */
        if ((*pc & 0xFF) == JOP_TAILCALL) {
            /* Tail call resume */
            int entrance_frame = janet_stack_frame(stack)->flags & JANET_STACKFRAME_ENTRANCE;
            janet_fiber_popframe(fiber);
            if (entrance_frame) {
                fiber->flags &= ~JANET_FIBER_FLAG_MASK;
                vm_return(JANET_SIGNAL_OK, in);
            }
            vm_restore();
        }
    }

    if (!(fiber->flags & JANET_FIBER_RESUME_NO_USEVAL)) stack[A] = in;
    if (!(fiber->flags & JANET_FIBER_RESUME_NO_SKIP)) pc++;

#ifdef JANET_CODEGEN
    /* A function with a breakpoint has no active machine code, so
     * JANET_FIBER_BREAKPOINT needs no special care here. */
    if (pc == func->def->bytecode) vm_auto_compile(func);
    if (func->def->machine_entry) {
        fiber->flags &= ~JANET_FIBER_FLAG_MASK;
        vm_enter_compiled();
    }
#endif
    if (func->def->native) {
        fiber->flags &= ~JANET_FIBER_FLAG_MASK;
        vm_enter_native();
    }

    uint8_t first_opcode = *pc & ((fiber->flags & JANET_FIBER_BREAKPOINT) ? 0x7F : 0xFF);

    fiber->flags &= ~JANET_FIBER_FLAG_MASK;

    /* Main interpreter loop. Semantically is a switch on
     * (*pc & 0xFF) inside of an infinite loop. */
    VM_START();

switched:
    fiber = janet_vm.fiber;
    vm_restore();
    vm_enter_compiled();
    vm_next();

    VM_DEFAULT();
    fiber->flags |= JANET_FIBER_BREAKPOINT | JANET_FIBER_RESUME_NO_USEVAL | JANET_FIBER_RESUME_NO_SKIP;
    vm_return(JANET_SIGNAL_DEBUG, janet_wrap_nil());

    VM_OP(JOP_NOOP)
    vm_pcnext();

    VM_OP(JOP_ERROR)
    vm_return(JANET_SIGNAL_ERROR, stack[D]);

    VM_OP(JOP_TYPECHECK)
    vm_assert_types(stack[A], E);
    vm_pcnext();

    VM_OP(JOP_RETURN) {
        Janet retval = stack[D];
        int entrance_frame = janet_stack_frame(stack)->flags & JANET_STACKFRAME_ENTRANCE;
        janet_fiber_popframe(fiber);
        if (entrance_frame) vm_return_no_restore(JANET_SIGNAL_OK, retval);
        vm_restore();
        stack[A] = retval;
        maybe_collect();
        pc++;
        vm_enter_compiled();
        vm_next();
    }

    VM_OP(JOP_RETURN_NIL) {
        Janet retval = janet_wrap_nil();
        int entrance_frame = janet_stack_frame(stack)->flags & JANET_STACKFRAME_ENTRANCE;
        janet_fiber_popframe(fiber);
        if (entrance_frame) vm_return_no_restore(JANET_SIGNAL_OK, retval);
        vm_restore();
        stack[A] = retval;
        maybe_collect();
        pc++;
        vm_enter_compiled();
        vm_next();
    }

    VM_OP(JOP_ADD_IMMEDIATE)
    vm_binop_immediate(+);

    VM_OP(JOP_ADD)
    vm_binop(+);

    VM_OP(JOP_SUBTRACT_IMMEDIATE)
    vm_binop_immediate(-);

    VM_OP(JOP_SUBTRACT)
    vm_binop(-);

    VM_OP(JOP_MULTIPLY_IMMEDIATE)
    vm_binop_immediate(*);

    VM_OP(JOP_MULTIPLY)
    vm_binop(*);

    VM_OP(JOP_DIVIDE_IMMEDIATE)
    vm_binop_immediate( /);

    VM_OP(JOP_DIVIDE)
    vm_binop( /);

    VM_OP(JOP_DIVIDE_FLOOR)
    vm_mathop("div", "rdiv", floor(x1 / x2));

    VM_OP(JOP_MODULO)
    vm_mathop("mod", "rmod", x2 == 0 ? x1 : x1 - x2 * floor(x1 / x2));

    VM_OP(JOP_REMAINDER)
    vm_mathop("%", "r%", fmod(x1, x2));

    VM_OP(JOP_BAND)
    vm_bitop(&);

    VM_OP(JOP_BOR)
    vm_bitop( |);

    VM_OP(JOP_BXOR)
    vm_bitop(^);

    VM_OP(JOP_BNOT) {
        Janet op = stack[E];
        if (janet_checktype(op, JANET_NUMBER)) {
            stack[A] = janet_wrap_integer(~janet_unwrap_integer(op));
            vm_pcnext();
        } else {
            vm_commit();
            Janet a = janet_unary_call("~", op);
            stack = fiber->data + fiber->frame;
            stack[A] = a;
            vm_checkgc_pcnext();
        }
    }

    VM_OP(JOP_SHIFT_RIGHT_UNSIGNED)
    vm_bitopu( >>);

    VM_OP(JOP_SHIFT_RIGHT_UNSIGNED_IMMEDIATE)
    vm_bitopu_immediate( >>);

    VM_OP(JOP_SHIFT_RIGHT)
    vm_bitop( >>);

    VM_OP(JOP_SHIFT_RIGHT_IMMEDIATE)
    vm_bitop_immediate( >>);

    VM_OP(JOP_SHIFT_LEFT)
    vm_bitop( <<);

    VM_OP(JOP_SHIFT_LEFT_IMMEDIATE)
    vm_bitop_immediate( <<);

    VM_OP(JOP_MOVE_NEAR)
    stack[A] = stack[E];
    vm_pcnext();

    VM_OP(JOP_MOVE_FAR)
    stack[E] = stack[A];
    vm_pcnext();

    VM_OP(JOP_JUMP)
    vm_jump(DS);
    vm_next();

    VM_OP(JOP_JUMP_IF)
    if (janet_truthy(stack[A])) {
        vm_jump(ES);
    } else {
        pc++;
    }
    vm_next();

    VM_OP(JOP_JUMP_IF_NOT)
    if (janet_truthy(stack[A])) {
        pc++;
    } else {
        vm_jump(ES);
    }
    vm_next();

    VM_OP(JOP_JUMP_IF_NIL)
    if (janet_checktype(stack[A], JANET_NIL)) {
        vm_jump(ES);
    } else {
        pc++;
    }
    vm_next();

    VM_OP(JOP_JUMP_IF_NOT_NIL)
    if (janet_checktype(stack[A], JANET_NIL)) {
        pc++;
    } else {
        vm_jump(ES);
    }
    vm_next();

    VM_OP(JOP_LESS_THAN)
    vm_compop( <);

    VM_OP(JOP_LESS_THAN_EQUAL)
    vm_compop( <=);

    VM_OP(JOP_LESS_THAN_IMMEDIATE)
    vm_compop_imm( <);

    VM_OP(JOP_GREATER_THAN)
    vm_compop( >);

    VM_OP(JOP_GREATER_THAN_EQUAL)
    vm_compop( >=);

    VM_OP(JOP_GREATER_THAN_IMMEDIATE)
    vm_compop_imm( >);

    VM_OP(JOP_EQUALS)
    stack[A] = janet_wrap_boolean(janet_equals(stack[B], stack[C]));
    vm_pcnext();

    VM_OP(JOP_EQUALS_IMMEDIATE)
    stack[A] = janet_wrap_boolean(janet_checktype(stack[B], JANET_NUMBER) && (janet_unwrap_number(stack[B]) == (double) CS));
    vm_pcnext();

    VM_OP(JOP_NOT_EQUALS)
    stack[A] = janet_wrap_boolean(!janet_equals(stack[B], stack[C]));
    vm_pcnext();

    VM_OP(JOP_NOT_EQUALS_IMMEDIATE)
    stack[A] = janet_wrap_boolean(!janet_checktype(stack[B], JANET_NUMBER) || (janet_unwrap_number(stack[B]) != (double) CS));
    vm_pcnext();

    VM_OP(JOP_COMPARE) {
        Janet a = janet_wrap_integer(janet_compare(stack[B], stack[C]));
        stack = fiber->data + fiber->frame;
        stack[A] = a;
    }
    vm_pcnext();

    VM_OP(JOP_NEXT) {
        Janet ds = stack[B];
        Janet key = stack[C];
        int32_t index = -1;
        /* Stays -1 when ds is neither an array nor a tuple */
        int32_t len = -1;
        if (janet_checktype(ds, JANET_ARRAY)) {
            len = janet_unwrap_array(ds)->count;
        } else if (janet_checktype(ds, JANET_TUPLE)) {
            len = janet_tuple_length(janet_unwrap_tuple(ds));
        }
        if (len >= 0 && (janet_checktype(key, JANET_NIL) || vm_seq_index(key, len, &index))) {
            int32_t next = index + 1;
            stack[A] = next < len ? janet_wrap_integer(next) : janet_wrap_nil();
            vm_pcnext();
        } else {
            vm_commit();
            if (can_switch && janet_checktype(ds, JANET_FIBER) && vm_can_switch(janet_unwrap_fiber(ds))) {
                vm_switch(fiber, janet_unwrap_fiber(ds), janet_wrap_nil());
                goto switched;
            }
            Janet temp = janet_next_impl(ds, key, 1);
            vm_restore();
            stack[A] = temp;
            pc++;
            vm_enter_compiled();
            vm_next();
        }
    }

    VM_OP(JOP_LOAD_NIL)
    stack[D] = janet_wrap_nil();
    vm_pcnext();

    VM_OP(JOP_LOAD_TRUE)
    stack[D] = janet_wrap_true();
    vm_pcnext();

    VM_OP(JOP_LOAD_FALSE)
    stack[D] = janet_wrap_false();
    vm_pcnext();

    VM_OP(JOP_LOAD_INTEGER)
    stack[A] = janet_wrap_integer(ES);
    vm_pcnext();

    VM_OP(JOP_LOAD_CONSTANT) {
        int32_t cindex = (int32_t)E;
        vm_assert(cindex < func->def->constants_length, "invalid constant");
        stack[A] = func->def->constants[cindex];
        vm_pcnext();
    }

    VM_OP(JOP_LOAD_SELF)
    stack[D] = janet_wrap_function(func);
    vm_pcnext();

    VM_OP(JOP_LOAD_UPVALUE) {
        int32_t eindex = B;
        int32_t vindex = C;
        JanetFuncEnv *env;
        vm_assert(func->def->environments_length > eindex, "invalid upvalue environment");
        env = func->envs[eindex];
        vm_assert(env->length > vindex, "invalid upvalue index");
        vm_assert(janet_env_valid(env), "invalid upvalue environment");
        if (env->offset > 0) {
            /* On stack */
            stack[A] = env->as.fiber->data[env->offset + vindex];
        } else {
            /* Off stack */
            stack[A] = env->as.values[vindex];
        }
        vm_pcnext();
    }

    VM_OP(JOP_SET_UPVALUE) {
        int32_t eindex = B;
        int32_t vindex = C;
        JanetFuncEnv *env;
        vm_assert(func->def->environments_length > eindex, "invalid upvalue environment");
        env = func->envs[eindex];
        vm_assert(env->length > vindex, "invalid upvalue index");
        vm_assert(janet_env_valid(env), "invalid upvalue environment");
        if (env->offset > 0) {
            env->as.fiber->data[env->offset + vindex] = stack[A];
        } else {
            env->as.values[vindex] = stack[A];
        }
        vm_pcnext();
    }

    VM_OP(JOP_CLOSURE)
    vm_op_closure(fiber, pc);
    vm_checkgc_pcnext();

    VM_OP(JOP_PUSH)
    janet_fiber_push(fiber, stack[D]);
    stack = fiber->data + fiber->frame;
    vm_checkgc_pcnext();

    VM_OP(JOP_PUSH_2)
    janet_fiber_push2(fiber, stack[A], stack[E]);
    stack = fiber->data + fiber->frame;
    vm_checkgc_pcnext();

    VM_OP(JOP_PUSH_3)
    janet_fiber_push3(fiber, stack[A], stack[B], stack[C]);
    stack = fiber->data + fiber->frame;
    vm_checkgc_pcnext();

    VM_OP(JOP_PUSH_ARRAY) {
        const Janet *vals;
        int32_t len;
        if (janet_indexed_view(stack[D], &vals, &len)) {
            janet_fiber_pushn(fiber, vals, len);
        } else {
            janet_panicf("expected %T, got %v", JANET_TFLAG_INDEXED, stack[D]);
        }
    }
    stack = fiber->data + fiber->frame;
    vm_checkgc_pcnext();

    VM_OP(JOP_CALL) {
        vm_maybe_auto_suspend(1);
        Janet callee = stack[E];
        if (fiber->stacktop > fiber->maxstack) {
            vm_throw("stack overflow");
        }
        if (janet_checktype(callee, JANET_KEYWORD)) {
            vm_commit();
            callee = resolve_method(callee, fiber);
        }
        if (janet_checktype(callee, JANET_FUNCTION)) {
            func = janet_unwrap_function(callee);
            if (func->gc.flags & JANET_FUNCFLAG_TRACE) {
                vm_do_trace(func, fiber->stacktop - fiber->stackstart, fiber->data + fiber->stackstart);
            }
            vm_commit();
            if (janet_fiber_funcframe(fiber, func)) {
                int32_t n = fiber->stacktop - fiber->stackstart;
                janet_panicf("%v called with %d argument%s, expected %d",
                             callee, n, n == 1 ? "" : "s", func->def->arity);
            }
            stack = fiber->data + fiber->frame;
            pc = func->def->bytecode;
            maybe_collect();
            vm_auto_compile(func);
            vm_enter_compiled();
            vm_next();
        } else if (janet_checktype(callee, JANET_CFUNCTION)) {
            vm_commit();
            int32_t argc = fiber->stacktop - fiber->stackstart;
            janet_fiber_cframe(fiber, janet_unwrap_cfunction(callee));
            Janet ret = janet_unwrap_cfunction(callee)(argc, fiber->data + fiber->frame);
            janet_fiber_popframe(fiber);
            stack = fiber->data + fiber->frame;
            stack[A] = ret;
            vm_checkgc_pcnext();
        } else {
            vm_commit();
            stack[A] = call_nonfn(fiber, callee);
            vm_pcnext();
        }
    }

    VM_OP(JOP_TAILCALL) {
        vm_maybe_auto_suspend(1);
        Janet callee = stack[D];
        if (fiber->stacktop > fiber->maxstack) {
            vm_throw("stack overflow");
        }
        if (janet_checktype(callee, JANET_KEYWORD)) {
            vm_commit();
            callee = resolve_method(callee, fiber);
        }
        if (janet_checktype(callee, JANET_FUNCTION)) {
            func = janet_unwrap_function(callee);
            if (func->gc.flags & JANET_FUNCFLAG_TRACE) {
                vm_do_trace(func, fiber->stacktop - fiber->stackstart, fiber->data + fiber->stackstart);
            }
            if (janet_fiber_funcframe_tail(fiber, func)) {
                janet_stack_frame(fiber->data + fiber->frame)->pc = pc;
                int32_t n = fiber->stacktop - fiber->stackstart;
                janet_panicf("%v called with %d argument%s, expected %d",
                             callee, n, n == 1 ? "" : "s", func->def->arity);
            }
            stack = fiber->data + fiber->frame;
            pc = func->def->bytecode;
            maybe_collect();
            vm_auto_compile(func);
            vm_enter_compiled();
            vm_next();
        } else {
            Janet retreg;
            int entrance_frame = janet_stack_frame(stack)->flags & JANET_STACKFRAME_ENTRANCE;
            vm_commit();
            if (janet_checktype(callee, JANET_CFUNCTION)) {
                int32_t argc = fiber->stacktop - fiber->stackstart;
                janet_fiber_cframe(fiber, janet_unwrap_cfunction(callee));
                retreg = janet_unwrap_cfunction(callee)(argc, fiber->data + fiber->frame);
                janet_fiber_popframe(fiber);
            } else {
                retreg = call_nonfn(fiber, callee);
            }
            janet_fiber_popframe(fiber);
            if (entrance_frame) {
                vm_return_no_restore(JANET_SIGNAL_OK, retreg);
            }
            vm_restore();
            stack[A] = retreg;
            maybe_collect();
            pc++;
            vm_enter_compiled();
            vm_next();
        }
    }

    VM_OP(JOP_RESUME) {
        Janet retreg;
        vm_maybe_auto_suspend(1);
        vm_assert_type(stack[B], JANET_FIBER);
        JanetFiber *child = janet_unwrap_fiber(stack[B]);
        if (janet_check_can_resume(child, &retreg, 0)) {
            vm_commit();
            janet_panicv(retreg);
        }
        if (can_switch && vm_can_switch(child)) {
            vm_commit();
            vm_switch(fiber, child, stack[C]);
            goto switched;
        }
        fiber->child = child;
        JanetSignal sig = janet_continue_no_check(child, stack[C], &retreg);
        stack = fiber->data + fiber->frame;
        if (sig != JANET_SIGNAL_OK && !(child->flags & (1 << sig))) {
            vm_return(sig, retreg);
        }
        fiber->child = NULL;
        stack[A] = retreg;
        maybe_collect();
        pc++;
        vm_enter_compiled();
        vm_next();
    }

    VM_OP(JOP_SIGNAL) {
        int32_t s = C;
        if (s > JANET_SIGNAL_USER9) s = JANET_SIGNAL_USER9;
        if (s < 0) s = 0;
        vm_return(s, stack[B]);
    }

    VM_OP(JOP_PROPAGATE) {
        Janet fv = stack[C];
        vm_assert_type(fv, JANET_FIBER);
        JanetFiber *f = janet_unwrap_fiber(fv);
        JanetFiberStatus sub_status = janet_fiber_status(f);
        if (sub_status > JANET_STATUS_USER9) {
            vm_commit();
            janet_panicf("cannot propagate from fiber with status :%s",
                         janet_status_names[sub_status]);
        }
        fiber->child = f;
        vm_return((int) sub_status, stack[B]);
    }

    VM_OP(JOP_CANCEL) {
        Janet retreg;
        vm_assert_type(stack[B], JANET_FIBER);
        JanetFiber *child = janet_unwrap_fiber(stack[B]);
        if (janet_check_can_resume(child, &retreg, 1)) {
            vm_commit();
            janet_panicv(retreg);
        }
        fiber->child = child;
        JanetSignal sig = janet_continue_signal(child, stack[C], &retreg, JANET_SIGNAL_ERROR);
        if (sig != JANET_SIGNAL_OK && !(child->flags & (1 << sig))) {
            vm_return(sig, retreg);
        }
        fiber->child = NULL;
        stack = fiber->data + fiber->frame;
        stack[A] = retreg;
        maybe_collect();
        pc++;
        vm_enter_compiled();
        vm_next();
    }

    VM_OP(JOP_PUT)
    vm_commit();
    fiber->flags |= JANET_FIBER_RESUME_NO_USEVAL;
    janet_put(stack[A], stack[B], stack[C]);
    stack = fiber->data + fiber->frame;
    fiber->flags &= ~JANET_FIBER_RESUME_NO_USEVAL;
    vm_checkgc_pcnext();

    VM_OP(JOP_PUT_INDEX) {
        Janet ds = stack[A];
        if (janet_checktype(ds, JANET_ARRAY) && (int32_t) C < janet_unwrap_array(ds)->count) {
            janet_unwrap_array(ds)->data[C] = stack[B];
            vm_pcnext();
        } else {
            vm_commit();
            fiber->flags |= JANET_FIBER_RESUME_NO_USEVAL;
            janet_putindex(ds, C, stack[B]);
            stack = fiber->data + fiber->frame;
            fiber->flags &= ~JANET_FIBER_RESUME_NO_USEVAL;
            vm_checkgc_pcnext();
        }
    }

    VM_OP(JOP_IN)
    vm_getop(janet_in);

    VM_OP(JOP_GET)
    vm_getop(janet_get);

    VM_OP(JOP_GET_INDEX) {
        Janet ds = stack[B];
        if (janet_checktype(ds, JANET_ARRAY)) {
            JanetArray *array = janet_unwrap_array(ds);
            stack[A] = (int32_t) C < array->count ? array->data[C] : janet_wrap_nil();
            vm_pcnext();
        } else if (janet_checktype(ds, JANET_TUPLE)) {
            const Janet *tuple = janet_unwrap_tuple(ds);
            stack[A] = (int32_t) C < janet_tuple_length(tuple) ? tuple[C] : janet_wrap_nil();
            vm_pcnext();
        } else {
            vm_commit();
            Janet a = janet_getindex(ds, C);
            stack = fiber->data + fiber->frame;
            stack[A] = a;
            vm_pcnext();
        }
    }

    VM_OP(JOP_LENGTH)
    vm_commit();
    {
        Janet a = janet_lengthv(stack[E]);
        stack = fiber->data + fiber->frame;
        stack[A] = a;
    }
    vm_pcnext();

    VM_OP(JOP_MAKE_ARRAY)
    /* fallthrough */
    VM_OP(JOP_MAKE_TUPLE)
    /* fallthrough */
    VM_OP(JOP_MAKE_BRACKET_TUPLE)
    /* fallthrough */
    VM_OP(JOP_MAKE_TABLE)
    /* fallthrough */
    VM_OP(JOP_MAKE_STRUCT)
    /* fallthrough */
    VM_OP(JOP_MAKE_STRING)
    /* fallthrough */
    VM_OP(JOP_MAKE_BUFFER)
    vm_op_make(fiber, pc);
    vm_checkgc_pcnext();

    VM_END()
}

/* Instructions for compiled code. These reuse the interpreter templates, but
 * return to compiled code instead of dispatching the next instruction. */
#undef vm_next
#define vm_next() return

#define VM_OP_FN(name, body) \
static void name(JanetFiber *fiber, uint32_t *pc) { \
    Janet *stack = fiber->data + fiber->frame; \
    body; \
}

VM_OP_FN(op_typecheck, vm_assert_types(stack[A], E))
VM_OP_FN(op_add_imm, vm_binop_immediate(+))
VM_OP_FN(op_add, vm_binop(+))
VM_OP_FN(op_subtract_imm, vm_binop_immediate(-))
VM_OP_FN(op_subtract, vm_binop(-))
VM_OP_FN(op_multiply_imm, vm_binop_immediate(*))
VM_OP_FN(op_multiply, vm_binop(*))
VM_OP_FN(op_divide_imm, vm_binop_immediate( /))
VM_OP_FN(op_divide, vm_binop( /))
VM_OP_FN(op_divide_floor, vm_mathop("div", "rdiv", floor(x1 / x2)))
VM_OP_FN(op_modulo, vm_mathop("mod", "rmod", x2 == 0 ? x1 : x1 - x2 * floor(x1 / x2)))
VM_OP_FN(op_remainder, vm_mathop("%", "r%", fmod(x1, x2)))
VM_OP_FN(op_band, vm_bitop(&))
VM_OP_FN(op_bor, vm_bitop( |))
VM_OP_FN(op_bxor, vm_bitop(^))
VM_OP_FN(op_shift_left, vm_bitop( <<))
VM_OP_FN(op_shift_left_imm, vm_bitop_immediate( <<))
VM_OP_FN(op_shift_right, vm_bitop( >>))
VM_OP_FN(op_shift_right_imm, vm_bitop_immediate( >>))
VM_OP_FN(op_shift_right_unsigned, vm_bitopu( >>))
VM_OP_FN(op_shift_right_unsigned_imm, vm_bitopu_immediate( >>))
VM_OP_FN(op_greater_than, vm_compop( >))
VM_OP_FN(op_greater_than_imm, vm_compop_imm( >))
VM_OP_FN(op_greater_than_equal, vm_compop( >=))
VM_OP_FN(op_less_than, vm_compop( <))
VM_OP_FN(op_less_than_imm, vm_compop_imm( <))
VM_OP_FN(op_less_than_equal, vm_compop( <=))
VM_OP_FN(op_in, vm_getop(janet_in))
VM_OP_FN(op_get, vm_getop(janet_get))
VM_OP_FN(op_equals, stack[A] = janet_wrap_boolean(janet_equals(stack[B], stack[C])))
VM_OP_FN(op_not_equals, stack[A] = janet_wrap_boolean(!janet_equals(stack[B], stack[C])))

/* Instructions whose value comes from a single function that may run arbitrary
 * code, and so may move the stack. */
#define VM_OP_VALUE_FN(name, value) \
static void name(JanetFiber *fiber, uint32_t *pc) { \
    Janet *stack = fiber->data + fiber->frame; \
    vm_commit(); \
    Janet a = (value); \
    stack = fiber->data + fiber->frame; \
    stack[A] = a; \
    maybe_collect(); \
}

VM_OP_VALUE_FN(op_bnot, janet_checktype(stack[E], JANET_NUMBER)
               ? janet_wrap_integer(~janet_unwrap_integer(stack[E]))
               : janet_unary_call("~", stack[E]))
VM_OP_VALUE_FN(op_compare, janet_wrap_integer(janet_compare(stack[B], stack[C])))
VM_OP_VALUE_FN(op_next, janet_next_impl(stack[B], stack[C], 1))
VM_OP_VALUE_FN(op_length, janet_lengthv(stack[E]))
VM_OP_VALUE_FN(op_get_index, janet_getindex(stack[B], C))

#define VM_OP_PUSH_FN(name, push) \
static void name(JanetFiber *fiber, uint32_t *pc) { \
    Janet *stack = fiber->data + fiber->frame; \
    vm_commit(); \
    push; \
    maybe_collect(); \
}

VM_OP_PUSH_FN(op_push, janet_fiber_push(fiber, stack[D]))
VM_OP_PUSH_FN(op_push_2, janet_fiber_push2(fiber, stack[A], stack[E]))
VM_OP_PUSH_FN(op_push_3, janet_fiber_push3(fiber, stack[A], stack[B], stack[C]))

static void op_push_array(JanetFiber *fiber, uint32_t *pc) {
    Janet *stack = fiber->data + fiber->frame;
    const Janet *vals;
    int32_t len;
    vm_commit();
    if (!janet_indexed_view(stack[D], &vals, &len))
        janet_panicf("expected %T, got %v", JANET_TFLAG_INDEXED, stack[D]);
    janet_fiber_pushn(fiber, vals, len);
    maybe_collect();
}

/* These have no value to receive if the fiber is suspended inside of them */
#define VM_OP_PUT_FN(name, put) \
static void name(JanetFiber *fiber, uint32_t *pc) { \
    Janet *stack = fiber->data + fiber->frame; \
    vm_commit(); \
    fiber->flags |= JANET_FIBER_RESUME_NO_USEVAL; \
    put; \
    fiber->flags &= ~JANET_FIBER_RESUME_NO_USEVAL; \
    maybe_collect(); \
}

VM_OP_PUT_FN(op_put, janet_put(stack[A], stack[B], stack[C]))
VM_OP_PUT_FN(op_put_index, janet_putindex(stack[A], C, stack[B]))

static void op_closure(JanetFiber *fiber, uint32_t *pc) {
    vm_op_closure(fiber, pc);
    maybe_collect();
}

static void op_make(JanetFiber *fiber, uint32_t *pc) {
    vm_op_make(fiber, pc);
    maybe_collect();
}

const JanetVMOp janet_vm_ops[JOP_INSTRUCTION_COUNT] = {
    [JOP_TYPECHECK] = op_typecheck,
    [JOP_ADD_IMMEDIATE] = op_add_imm,
    [JOP_ADD] = op_add,
    [JOP_SUBTRACT_IMMEDIATE] = op_subtract_imm,
    [JOP_SUBTRACT] = op_subtract,
    [JOP_MULTIPLY_IMMEDIATE] = op_multiply_imm,
    [JOP_MULTIPLY] = op_multiply,
    [JOP_DIVIDE_IMMEDIATE] = op_divide_imm,
    [JOP_DIVIDE] = op_divide,
    [JOP_DIVIDE_FLOOR] = op_divide_floor,
    [JOP_MODULO] = op_modulo,
    [JOP_REMAINDER] = op_remainder,
    [JOP_BAND] = op_band,
    [JOP_BOR] = op_bor,
    [JOP_BXOR] = op_bxor,
    [JOP_BNOT] = op_bnot,
    [JOP_SHIFT_LEFT] = op_shift_left,
    [JOP_SHIFT_LEFT_IMMEDIATE] = op_shift_left_imm,
    [JOP_SHIFT_RIGHT] = op_shift_right,
    [JOP_SHIFT_RIGHT_IMMEDIATE] = op_shift_right_imm,
    [JOP_SHIFT_RIGHT_UNSIGNED] = op_shift_right_unsigned,
    [JOP_SHIFT_RIGHT_UNSIGNED_IMMEDIATE] = op_shift_right_unsigned_imm,
    [JOP_GREATER_THAN] = op_greater_than,
    [JOP_GREATER_THAN_IMMEDIATE] = op_greater_than_imm,
    [JOP_GREATER_THAN_EQUAL] = op_greater_than_equal,
    [JOP_LESS_THAN] = op_less_than,
    [JOP_LESS_THAN_IMMEDIATE] = op_less_than_imm,
    [JOP_LESS_THAN_EQUAL] = op_less_than_equal,
    [JOP_EQUALS] = op_equals,
    [JOP_NOT_EQUALS] = op_not_equals,
    [JOP_COMPARE] = op_compare,
    [JOP_NEXT] = op_next,
    [JOP_CLOSURE] = op_closure,
    [JOP_PUSH] = op_push,
    [JOP_PUSH_2] = op_push_2,
    [JOP_PUSH_3] = op_push_3,
    [JOP_PUSH_ARRAY] = op_push_array,
    [JOP_IN] = op_in,
    [JOP_GET] = op_get,
    [JOP_PUT] = op_put,
    [JOP_GET_INDEX] = op_get_index,
    [JOP_PUT_INDEX] = op_put_index,
    [JOP_LENGTH] = op_length,
    [JOP_MAKE_ARRAY] = op_make,
    [JOP_MAKE_BUFFER] = op_make,
    [JOP_MAKE_STRING] = op_make,
    [JOP_MAKE_STRUCT] = op_make,
    [JOP_MAKE_TABLE] = op_make,
    [JOP_MAKE_TUPLE] = op_make,
    [JOP_MAKE_BRACKET_TUPLE] = op_make
};

static int vm_op_must_suspend(void) {
#ifdef JANET_NO_INTERPRETER_INTERRUPT
    return 0;
#else
    return vm_load_relaxed(&janet_vm.auto_suspend) != 0;
#endif
}

/* Finish a call instruction in the current frame, with its value */
static void vm_op_store_result(JanetFiber *fiber, Janet value) {
    Janet *stack = fiber->data + fiber->frame;
    uint32_t *pc = janet_stack_frame(stack)->pc;
    stack[A] = value;
    janet_stack_frame(stack)->pc = pc + 1;
    maybe_collect();
}

/* Shared by calls and tail calls once the callee is known to be a function */
static void vm_op_push_function(JanetFiber *fiber, uint32_t *pc, Janet callee, int tail) {
    JanetFunction *func = janet_unwrap_function(callee);
    if (func->gc.flags & JANET_FUNCFLAG_TRACE) {
        vm_do_trace(func, fiber->stacktop - fiber->stackstart, fiber->data + fiber->stackstart);
    }
    janet_fiber_frame(fiber)->pc = pc;
    if (tail ? janet_fiber_funcframe_tail(fiber, func) : janet_fiber_funcframe(fiber, func)) {
        int32_t n = fiber->stacktop - fiber->stackstart;
        janet_panicf("%v called with %d argument%s, expected %d",
                     callee, n, n == 1 ? "" : "s", func->def->arity);
    }
    maybe_collect();
    vm_auto_compile(func);
}

/* Call something that is not a Janet function */
static Janet vm_op_call_native(JanetFiber *fiber, Janet callee) {
    if (!janet_checktype(callee, JANET_CFUNCTION)) return call_nonfn(fiber, callee);
    int32_t argc = fiber->stacktop - fiber->stackstart;
    janet_fiber_cframe(fiber, janet_unwrap_cfunction(callee));
    Janet ret = janet_unwrap_cfunction(callee)(argc, fiber->data + fiber->frame);
    janet_fiber_popframe(fiber);
    return ret;
}

/* The callee of a call instruction, after the checks that come before every call */
static Janet vm_op_callee(JanetFiber *fiber, uint32_t *pc, Janet callee) {
    janet_fiber_frame(fiber)->pc = pc;
    if (fiber->stacktop > fiber->maxstack) janet_panic("stack overflow");
    return janet_checktype(callee, JANET_KEYWORD) ? resolve_method(callee, fiber) : callee;
}

JanetNativeResult janet_vm_native_call(JanetFiber *fiber, uint32_t *pc) {
    janet_fiber_frame(fiber)->pc = pc;
    if (vm_op_must_suspend()) return JANET_NATIVE_INTERPRET;
    Janet callee = vm_op_callee(fiber, pc, (fiber->data + fiber->frame)[E]);
    if (janet_checktype(callee, JANET_FUNCTION)) {
        vm_op_push_function(fiber, pc, callee, 0);
        return JANET_NATIVE_SWITCH;
    }
    vm_op_store_result(fiber, vm_op_call_native(fiber, callee));
    /* It might have set a breakpoint in the calling function */
    return janet_fiber_frame(fiber)->func->def->native ? JANET_NATIVE_NEXT : JANET_NATIVE_INTERPRET;
}

JanetNativeResult janet_vm_native_tailcall(JanetFiber *fiber, uint32_t *pc) {
    Janet *stack = fiber->data + fiber->frame;
    Janet callee = stack[D];
    janet_stack_frame(stack)->pc = pc;
    /* Only the interpreter can return from an entrance frame */
    if (vm_op_must_suspend() ||
            (!janet_checktype(callee, JANET_FUNCTION) &&
             (janet_stack_frame(stack)->flags & JANET_STACKFRAME_ENTRANCE)))
        return JANET_NATIVE_INTERPRET;
    callee = vm_op_callee(fiber, pc, callee);
    if (janet_checktype(callee, JANET_FUNCTION)) {
        vm_op_push_function(fiber, pc, callee, 1);
    } else {
        Janet ret = vm_op_call_native(fiber, callee);
        janet_fiber_popframe(fiber);
        vm_op_store_result(fiber, ret);
    }
    return JANET_NATIVE_SWITCH;
}

JanetNativeResult janet_vm_native_return(JanetFiber *fiber, uint32_t *pc, Janet value) {
    JanetStackFrame *frame = janet_fiber_frame(fiber);
    if (frame->flags & JANET_STACKFRAME_ENTRANCE) {
        frame->pc = pc;
        return JANET_NATIVE_INTERPRET;
    }
    janet_fiber_popframe(fiber);
    vm_op_store_result(fiber, value);
    return JANET_NATIVE_SWITCH;
}

#ifdef JANET_CODEGEN

/* Leave the instruction at pc to the interpreter */
static void *vm_op_interpret(JanetFiber *fiber, uint32_t *pc) {
    janet_fiber_frame(fiber)->pc = pc;
    return janet_vm.codegen_exit;
}

void *janet_vm_op_call(JanetFiber *fiber, uint32_t *pc) {
    if (vm_op_must_suspend()) return vm_op_interpret(fiber, pc);
    Janet callee = vm_op_callee(fiber, pc, (fiber->data + fiber->frame)[E]);
    if (janet_checktype(callee, JANET_FUNCTION)) {
        vm_op_push_function(fiber, pc, callee, 0);
    } else {
        vm_op_store_result(fiber, vm_op_call_native(fiber, callee));
    }
    return janet_codegen_continue(fiber);
}

void *janet_vm_op_tailcall(JanetFiber *fiber, uint32_t *pc) {
    if (janet_vm_native_tailcall(fiber, pc) == JANET_NATIVE_INTERPRET) return janet_vm.codegen_exit;
    return janet_codegen_continue(fiber);
}

void *janet_vm_op_collect(JanetFiber *fiber, uint32_t *pc) {
    (void) pc;
    janet_collect();
    return janet_codegen_continue(fiber);
}

void *janet_vm_op_enter_fiber(JanetFiber *fiber, uint32_t *pc) {
    Janet *stack = fiber->data + fiber->frame;
    int is_next = (*pc & 0x7F) == JOP_NEXT;
    if ((is_next || !vm_op_must_suspend()) && janet_checktype(stack[B], JANET_FIBER)) {
        JanetFiber *child = janet_unwrap_fiber(stack[B]);
        if (vm_can_switch(child)) {
            vm_commit();
            vm_switch(fiber, child, is_next ? janet_wrap_nil() : stack[C]);
            return janet_codegen_continue(child);
        }
    }
    if (!is_next) return vm_op_interpret(fiber, pc);
    op_next(fiber, pc);
    janet_fiber_frame(fiber)->pc = pc + 1;
    return janet_codegen_continue(fiber);
}

void *janet_vm_op_leave_fiber(JanetFiber *fiber, uint32_t *pc) {
    Janet *stack = fiber->data + fiber->frame;
    JanetSignal sig = JANET_SIGNAL_OK;
    Janet value = janet_wrap_nil();
    switch (*pc & 0x7F) {
        case JOP_SIGNAL:
            sig = C > JANET_SIGNAL_USER9 ? JANET_SIGNAL_USER9 : (JanetSignal)(C);
            value = stack[B];
            break;
        case JOP_ERROR:
            sig = JANET_SIGNAL_ERROR;
            value = stack[D];
            break;
        case JOP_RETURN:
            value = stack[D];
            break;
    }
    /* Only the interpreter can leave the loop */
    if (NULL == fiber->parent || janet_vm.stackn != janet_vm.switch_stackn ||
            (sig != JANET_SIGNAL_OK && !(fiber->flags & (1 << sig))))
        return vm_op_interpret(fiber, pc);
    vm_commit();
    janet_vm.return_reg[0] = value;
    if (sig == JANET_SIGNAL_OK && (*pc & 0x7F) != JOP_SIGNAL) janet_fiber_popframe(fiber);
    vm_switch_back(sig);
    return janet_codegen_continue(janet_vm.fiber);
}

#endif

/*
 * Execute a single instruction in the fiber. Does this by inspecting
 * the fiber, setting a breakpoint at the next instruction, executing, and
 * resetting breakpoints to how they were prior. Yes, it's a bit hacky.
 */
JanetSignal janet_step(JanetFiber *fiber, Janet in, Janet *out) {
    /* No finished or currently alive fibers. */
    JanetFiberStatus status = janet_fiber_status(fiber);
    if (status == JANET_STATUS_ALIVE ||
            status == JANET_STATUS_DEAD ||
            status == JANET_STATUS_ERROR) {
        janet_panicf("cannot step fiber with status :%s", janet_status_names[status]);
    }

    /* Get PC for setting breakpoints */
    uint32_t *pc = janet_stack_frame(fiber->data + fiber->frame)->pc;

    /* Check current opcode (sans debug flag). This tells us where the next or next two candidate
     * instructions will be. Usually it's the next instruction in memory,
     * but for branching instructions it is also the target of the branch. */
    uint32_t *nexta = NULL, *nextb = NULL, olda = 0, oldb = 0;

    /* Set temporary breakpoints */
    switch (*pc & 0x7F) {
        default:
            nexta = pc + 1;
            break;
        /* These we just ignore for now. Supporting them means
         * we could step into and out of functions (including JOP_CALL). */
        case JOP_RETURN_NIL:
        case JOP_RETURN:
        case JOP_ERROR:
        case JOP_TAILCALL:
            break;
        case JOP_JUMP:
            nexta = pc + DS;
            break;
        case JOP_JUMP_IF:
        case JOP_JUMP_IF_NOT:
            nexta = pc + 1;
            nextb = pc + ES;
            break;
    }
    if (nexta) {
        olda = *nexta;
        *nexta |= 0x80;
    }
    if (nextb) {
        oldb = *nextb;
        *nextb |= 0x80;
    }

    /* Breakpoints only work in the interpreter */
    JanetFunction *func = janet_fiber_frame(fiber)->func;
    if (func) func->def->native = NULL;
    int code_active = func && func->def->machine_entry;
    if (code_active) {
        janet_codegen_set_active(func->def, 0);
        janet_gcroot(janet_wrap_function(func)); /* It can return during the step */
    }

    /* Go */
    JanetSignal signal = janet_continue(fiber, in, out);

    /* Restore */
    if (nexta) *nexta = olda;
    if (nextb) *nextb = oldb;
    if (code_active) {
        janet_codegen_set_active(func->def, 1);
        janet_gcunroot(janet_wrap_function(func));
    }

    return signal;
}

static Janet void_cfunction(int32_t argc, Janet *argv) {
    (void) argc;
    (void) argv;
    janet_panic("placeholder");
}

Janet janet_call(JanetFunction *fun, int32_t argc, const Janet *argv) {
    /* Check entry conditions */
    if (!janet_vm.fiber)
        janet_panic("janet_call failed because there is no current fiber");
    if (janet_vm.stackn >= JANET_RECURSION_GUARD)
        janet_panic("C stack recursed too deeply");

    /* Dirty stack */
    int32_t dirty_stack = janet_vm.fiber->stacktop - janet_vm.fiber->stackstart;
    if (dirty_stack) {
        janet_fiber_cframe(janet_vm.fiber, void_cfunction);
    }

    /* Tracing */
    if (fun->gc.flags & JANET_FUNCFLAG_TRACE) {
        janet_vm.stackn++;
        vm_do_trace(fun, argc, argv);
        janet_vm.stackn--;
    }

    /* Push frame */
    janet_fiber_pushn(janet_vm.fiber, argv, argc);
    if (janet_fiber_funcframe(janet_vm.fiber, fun)) {
        int32_t min = fun->def->min_arity;
        int32_t max = fun->def->max_arity;
        Janet funv = janet_wrap_function(fun);
        if (min == max && min != argc)
            janet_panicf("arity mismatch in %v, expected %d, got %d", funv, min, argc);
        if (min >= 0 && argc < min)
            janet_panicf("arity mismatch in %v, expected at least %d, got %d", funv, min, argc);
        janet_panicf("arity mismatch in %v, expected at most %d, got %d", funv, max, argc);
    }
    janet_fiber_frame(janet_vm.fiber)->flags |= JANET_STACKFRAME_ENTRANCE;

    /* Set up */
    int32_t oldn = janet_vm.stackn++;
    int handle = janet_gclock();

    /* Run vm */
    janet_vm.fiber->flags |= JANET_FIBER_RESUME_NO_USEVAL | JANET_FIBER_RESUME_NO_SKIP;
    int old_coerce_error = janet_vm.coerce_error;
    janet_vm.coerce_error = 1;
    JanetSignal signal = run_vm(janet_vm.fiber, janet_wrap_nil());
    janet_vm.coerce_error = old_coerce_error;

    /* Teardown */
    janet_vm.stackn = oldn;
    janet_gcunlock(handle);
    if (dirty_stack) {
        janet_fiber_popframe(janet_vm.fiber);
        janet_vm.fiber->stacktop += dirty_stack;
    }

    if (signal != JANET_SIGNAL_OK) {
        /* Should match logic in janet_signalv */
#ifdef JANET_EV
        if (janet_vm.root_fiber != NULL && signal == JANET_SIGNAL_EVENT) {
            janet_vm.root_fiber->sched_id++;
        }
#endif
        if (signal != JANET_SIGNAL_ERROR) {
            *janet_vm.return_reg = janet_wrap_string(janet_formatc("%v coerced from %s to error", *janet_vm.return_reg, janet_signal_names[signal]));
        }
        janet_panicv(*janet_vm.return_reg);
    }

    return *janet_vm.return_reg;
}

static JanetSignal janet_check_can_resume(JanetFiber *fiber, Janet *out, int is_cancel) {
    /* Check conditions */
    JanetFiberStatus old_status = janet_fiber_status(fiber);
    if (janet_vm.stackn >= JANET_RECURSION_GUARD) {
        janet_fiber_set_status(fiber, JANET_STATUS_ERROR);
        *out = janet_cstringv("C stack recursed too deeply");
        return JANET_SIGNAL_ERROR;
    }
    /* If a "task" fiber is trying to be used as a normal fiber, detect that. See bug #920.
     * Fibers must be marked as root fibers manually, or by the ev scheduler. */
    if (janet_vm.fiber != NULL && (fiber->gc.flags & JANET_FIBER_EV_GCFLAG_ROOT)) {
#ifdef JANET_EV
        *out = janet_cstringv(is_cancel
                              ? "cannot cancel root fiber, use ev/cancel"
                              : "cannot resume root fiber, use ev/go");
#else
        *out = janet_cstringv(is_cancel
                              ? "cannot cancel root fiber"
                              : "cannot resume root fiber");
#endif
        return JANET_SIGNAL_ERROR;
    }
    if (old_status == JANET_STATUS_ALIVE ||
            old_status == JANET_STATUS_DEAD ||
            (old_status >= JANET_STATUS_USER0 && old_status <= JANET_STATUS_USER4) ||
            old_status == JANET_STATUS_ERROR) {
        const uint8_t *str = janet_formatc("cannot resume fiber with status :%s",
                                           janet_status_names[old_status]);
        *out = janet_wrap_string(str);
        return JANET_SIGNAL_ERROR;
    }
#ifdef JANET_EV
    if (janet_vm.fiber == NULL) {
        /* Make sure we don't run root fibers without this flag */
        fiber->gc.flags |= JANET_FIBER_EV_GCFLAG_ROOT;
    }
#endif
    return JANET_SIGNAL_OK;
}

void janet_try_init(JanetTryState *state) {
    state->stackn = janet_vm.stackn++;
    state->gc_handle = janet_vm.gc_suspend;
    state->vm_fiber = janet_vm.fiber;
    state->vm_jmp_buf = janet_vm.signal_buf;
    state->vm_return_reg = janet_vm.return_reg;
    state->coerce_error = janet_vm.coerce_error;
    state->scratch_count = janet_vm.string_scratch.count;
    janet_vm.return_reg = &(state->payload);
    janet_vm.signal_buf = &(state->buf);
    janet_vm.coerce_error = 0;
}

static void vm_restore_scratch(const JanetTryState *state) {
    /* scratch count = min(scratch capacity, old count) */
    if (janet_vm.string_scratch.capacity < state->scratch_count) {
        janet_vm.string_scratch.count = janet_vm.string_scratch.capacity;
    } else {
        janet_vm.string_scratch.count = state->scratch_count;
    }
}

void janet_restore(JanetTryState *state) {
    janet_vm.stackn = state->stackn;
    janet_vm.gc_suspend = state->gc_handle;
    janet_vm.fiber = state->vm_fiber;
    janet_vm.signal_buf = state->vm_jmp_buf;
    janet_vm.return_reg = state->vm_return_reg;
    janet_vm.coerce_error = state->coerce_error;
    vm_restore_scratch(state);
}

static JanetSignal janet_continue_no_check(JanetFiber *fiber, Janet in, Janet *out) {

    JanetFiberStatus old_status = janet_fiber_status(fiber);

#ifdef JANET_EV
    janet_fiber_did_resume(fiber);
#endif

    /* Clear last value */
    fiber->last_value = janet_wrap_nil();

    /* Continue child fiber if it exists */
    if (fiber->child) {
        if (janet_vm.root_fiber == NULL) janet_vm.root_fiber = fiber;
        JanetFiber *child = fiber->child;
        uint32_t instr = (janet_stack_frame(fiber->data + fiber->frame)->pc)[0];
        janet_vm.stackn++;
        JanetSignal sig = janet_continue(child, in, &in);
        janet_vm.stackn--;
        if (janet_vm.root_fiber == fiber) janet_vm.root_fiber = NULL;
        if (sig != JANET_SIGNAL_OK && !(child->flags & (1 << sig))) {
            *out = in;
            janet_fiber_set_status(fiber, sig);
            fiber->last_value = child->last_value;
            return sig;
        }
        if ((instr & 0x7F) == JOP_NEXT) in = janet_fiber_next_key(sig);
        fiber->child = NULL;
    }

    if (old_status == JANET_STATUS_NEW) vm_pass_argument(fiber, in);

    /* If this is a nested continue (root_fiber already set), root the fiber
     * so it survives GC. janet_collect only marks root_fiber and its children,
     * so without this other nested fibers (e.g., from janet_pcall in a C function)
     * would be invisible to GC and could be collected while actively running. */
    int is_child = janet_vm.fiber != NULL && janet_vm.fiber->child == fiber;
    int fiber_rooted = janet_vm.root_fiber != NULL && !is_child;
    if (fiber_rooted) {
        janet_gcroot(janet_wrap_fiber(fiber));
    }

    /* Save global state */
    JanetTryState tstate;
    const int switch_stackn = janet_vm.switch_stackn;
    JanetSignal sig = janet_try(&tstate);
    if (!sig) {
        /* Normal setup */
        if (janet_vm.root_fiber == NULL) janet_vm.root_fiber = fiber;
        janet_vm.fiber = fiber;
        janet_fiber_set_status(fiber, JANET_STATUS_ALIVE);
        janet_vm.switch_stackn = janet_vm.stackn;
        sig = run_vm(fiber, in);
    } else if (janet_vm.fiber != fiber) {
        /* A C function has raised this in another fiber of the loop, which may go on with one
         * of its parents. The C functions that were running are gone. */
        janet_vm.stackn = janet_vm.switch_stackn;
        janet_vm.gc_suspend = tstate.gc_handle;
        janet_vm.coerce_error = 0;
        vm_restore_scratch(&tstate);
        if (vm_switch_back(sig)) {
            janet_vm.fiber->flags |= JANET_FIBER_RESUME_NO_USEVAL | JANET_FIBER_RESUME_NO_SKIP;
            sig = run_vm(janet_vm.fiber, janet_wrap_nil());
        }
    }
    janet_vm.switch_stackn = switch_stackn;

    /* Restore */
    if (janet_vm.root_fiber == fiber) janet_vm.root_fiber = NULL;
    janet_fiber_set_status(fiber, sig);
    janet_restore(&tstate);
    if (fiber_rooted) {
        janet_gcunroot(janet_wrap_fiber(fiber));
    }
    fiber->last_value = tstate.payload;
    *out = tstate.payload;

    return sig;
}

/* Enter the main vm loop */
JanetSignal janet_continue(JanetFiber *fiber, Janet in, Janet *out) {
    /* Check conditions */
    JanetSignal tmp_signal = janet_check_can_resume(fiber, out, 0);
    if (tmp_signal) return tmp_signal;
    return janet_continue_no_check(fiber, in, out);
}

/* Enter the main vm loop but immediately raise a signal */
JanetSignal janet_continue_signal(JanetFiber *fiber, Janet in, Janet *out, JanetSignal sig) {
    JanetSignal tmp_signal = janet_check_can_resume(fiber, out, sig != JANET_SIGNAL_OK);
    if (tmp_signal) return tmp_signal;
    if (sig != JANET_SIGNAL_OK) {
        JanetFiber *child = fiber;
        while (child->child) child = child->child;
        /* NOTE: We are "smuggling" flags in for later use in an unusal place. This is odd but intentional and
         * saves a bit of memory per fiber rather than creating a new field. There is likely a better way to do this. */
        child->gc.flags &= ~JANET_FIBER_STATUS_MASK;
        child->gc.flags |= sig << JANET_FIBER_STATUS_OFFSET;
        child->flags |= JANET_FIBER_RESUME_SIGNAL;
    }
    return janet_continue_no_check(fiber, in, out);
}

JanetSignal janet_pcall(
    JanetFunction *fun,
    int32_t argc,
    const Janet *argv,
    Janet *out,
    JanetFiber **f) {
    JanetFiber *fiber;
    if (f && *f) {
        fiber = janet_fiber_reset(*f, fun, argc, argv);
    } else {
        fiber = janet_fiber(fun, 64, argc, argv);
    }
    if (f) *f = fiber;
    if (NULL == fiber) {
        *out = janet_cstringv("arity mismatch");
        return JANET_SIGNAL_ERROR;
    }
    return janet_continue(fiber, janet_wrap_nil(), out);
}

Janet janet_mcall(const char *name, int32_t argc, Janet *argv) {
    /* At least 1 argument */
    if (argc < 1) {
        janet_panicf("method :%s expected at least 1 argument", name);
    }
    /* Find method */
    Janet method = janet_method_lookup(argv[0], name);
    if (janet_checktype(method, JANET_NIL)) {
        janet_panicf("could not find method :%s for %v", name, argv[0]);
    }
    /* Invoke method */
    return janet_method_invoke(method, argc, argv);
}

/* Setup VM */
int janet_init(void) {

    /* Garbage collection */
    janet_vm.blocks = NULL;
    janet_vm.weak_blocks = NULL;
    janet_vm.abstract_blocks = NULL;
    janet_vm.permanent_blocks = NULL;
    janet_vm.gc_permanent_bytes = 0;
    janet_vm.gc_permanent_pool = 0;
    janet_vm.gc_changed = NULL;
    janet_vm.gc_changed_count = 0;
    janet_vm.gc_changed_capacity = 0;
    janet_vm.next_collection = 0;
    janet_vm.gc_interval = 0x400000;
    janet_vm.gc_threshold = janet_vm.gc_interval;
    janet_vm.gc_live_bytes = 0;
    janet_vm.block_count = 0;
    memset(janet_vm.gc_free, 0, sizeof(janet_vm.gc_free));
    janet_vm.gc_chunks = NULL;
    janet_vm.gc_last_chunk = NULL;
    janet_vm.gc_chunk_count = 0;
    janet_vm.gc_stacks = NULL;
    janet_vm.gc_pool_live = 0;
    janet_vm.gc_pool_values = 0;
    janet_vm.gc_pool_credit = 0;
    janet_vm.gc_mark_phase = 0;

    janet_symcache_init();
    janet_forget_formats();

    /* Initialize gc roots */
    janet_vm.roots = NULL;
    janet_vm.root_count = 0;
    janet_vm.root_capacity = 0;

    /* Scratch memory */
    janet_vm.user = NULL;
    janet_vm.scratch_mem = NULL;
    janet_vm.scratch_len = 0;
    janet_vm.scratch_cap = 0;
    janet_buffer_init(&janet_vm.string_scratch, 64);

    memset(janet_vm.peg_cache, 0, sizeof(janet_vm.peg_cache));

    /* Sandbox flags */
    janet_vm.sandbox_flags = 0;

    /* Machine code */
    janet_vm.codegen_auto = 0;
    janet_vm.codegen_depth = 0;
    janet_vm.codegen_stubs = NULL;
    janet_vm.codegen_deactivations = 0;
    janet_vm.codegen_far = 0;

    /* Initialize registry */
    janet_vm.registry = NULL;
    janet_vm.registry_cap = 0;
    janet_vm.registry_count = 0;
    janet_vm.registry_dirty = 0;

    /* Initialize abstract registry */
    janet_vm.abstract_registry = janet_table(0);
    janet_gcroot(janet_wrap_table(janet_vm.abstract_registry));

    /* Type names */
    for (int i = 0; i < JANET_COUNT_TYPES; i++) {
        janet_vm.type_keywords[i] = janet_ckeywordv(janet_type_names[i]);
        janet_gcroot(janet_vm.type_keywords[i]);
    }
    for (int i = 0; i <= JANET_STATUS_ALIVE; i++) {
        janet_vm.status_keywords[i] = janet_ckeywordv(janet_status_names[i]);
        janet_gcroot(janet_vm.status_keywords[i]);
    }
    for (int i = 0; i < JANET_KNOWN_COUNT; i++) {
        janet_vm.known_keywords[i] = janet_ckeywordv(janet_known_names[i]);
        janet_gcroot(janet_vm.known_keywords[i]);
    }

    /* Traversal */
    janet_vm.traversal = NULL;
    janet_vm.traversal_base = NULL;
    janet_vm.traversal_top = NULL;

    /* Core env */
    janet_vm.core_env = NULL;
    janet_vm.core_bodies = NULL;
    janet_vm.core_image_end = NULL;
    janet_vm.core_values = NULL;
    janet_vm.core_value_count = 0;
    janet_vm.core_defs = NULL;
    janet_vm.core_def_count = 0;

    /* Auto suspension */
    janet_vm.auto_suspend = 0;

    /* Dynamic bindings */
    janet_vm.top_dyns = NULL;

    /* Seed RNG */
    janet_rng_seed(janet_default_rng(), 0);

    /* Fibers */
    janet_vm.fiber = NULL;
    janet_vm.root_fiber = NULL;
    janet_vm.stackn = 0;
    janet_vm.switch_stackn = 0;

#ifdef JANET_EV
    janet_ev_init();
#endif
#ifdef JANET_NET
    janet_net_init();
#endif
    return 0;
}

/* Disable some features at runtime with no way to re-enable them */
void janet_sandbox(uint32_t flags) {
    janet_sandbox_assert(JANET_SANDBOX_SANDBOX);
    janet_vm.sandbox_flags |= flags;
}

void janet_sandbox_assert(uint32_t forbidden_flags) {
    if (forbidden_flags & janet_vm.sandbox_flags) {
        janet_panic("operation forbidden by sandbox");
    }
}

/* Clear all memory associated with the VM */
void janet_deinit(void) {
    janet_clear_memory();
    janet_codegen_deinit();
    janet_symcache_deinit();
    janet_free(janet_vm.roots);
    janet_vm.roots = NULL;
    janet_vm.root_count = 0;
    janet_vm.root_capacity = 0;
    janet_vm.abstract_registry = NULL;
    janet_vm.core_env = NULL;
    janet_free(janet_vm.core_values);
    janet_vm.core_values = NULL;
    janet_vm.core_value_count = 0;
    janet_free(janet_vm.core_defs);
    janet_vm.core_defs = NULL;
    janet_vm.core_def_count = 0;
    janet_vm.top_dyns = NULL;
    janet_vm.user = NULL;
    janet_free(janet_vm.traversal_base);
    janet_vm.fiber = NULL;
    janet_vm.root_fiber = NULL;
    janet_free(janet_vm.registry);
    janet_vm.registry = NULL;
#ifdef JANET_EV
    janet_ev_deinit();
#endif
#ifdef JANET_NET
    janet_net_deinit();
#endif
}
