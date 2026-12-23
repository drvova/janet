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
#include "symcache.h"
#include "gc.h"
#include "codegen.h"
#include "util.h"
#include "fiber.h"
#include "vector.h"
#endif

#if defined(__GLIBC__) && !defined(__UCLIBC__)
#include <malloc.h>
#define JANET_MALLOC_TRIM
#endif

/* Helpers for marking the various gc types */
static void janet_mark_funcenv(JanetFuncEnv *env);
static void janet_mark_funcdef(JanetFuncDef *def);
static void janet_mark_function(JanetFunction *func);
static void janet_mark_array(JanetArray *array);
static void janet_mark_table(JanetTable *table);
static void janet_mark_struct(const JanetKV *st);
static void janet_mark_tuple(const Janet *tuple);
static void janet_mark_buffer(JanetBuffer *buffer);
static void janet_mark_string(const uint8_t *str);
static void janet_mark_fiber(JanetFiber *fiber);
static void janet_mark_abstract(void *adata);

/* Local state that is only temporary for gc */
static JANET_THREAD_LOCAL uint32_t depth = JANET_RECURSION_GUARD;
static JANET_THREAD_LOCAL size_t orig_rootcount;
static JANET_THREAD_LOCAL size_t live_bytes;

/* Hint to the GC that we may need to collect */
void janet_gcpressure(size_t s) {
    janet_vm.next_collection += s;
}

/* Report memory held outside GC heap when marking abstract type */
void janet_gclive(size_t s) {
    live_bytes += s;
}

/* Mark a value */
void janet_mark(Janet x) {
    if (depth) {
        depth--;
        switch (janet_type(x)) {
            default:
                break;
            case JANET_STRING:
            case JANET_KEYWORD:
            case JANET_SYMBOL:
                janet_mark_string(janet_unwrap_string(x));
                break;
            case JANET_FUNCTION:
                janet_mark_function(janet_unwrap_function(x));
                break;
            case JANET_ARRAY:
                janet_mark_array(janet_unwrap_array(x));
                break;
            case JANET_TABLE:
                janet_mark_table(janet_unwrap_table(x));
                break;
            case JANET_STRUCT:
                janet_mark_struct(janet_unwrap_struct(x));
                break;
            case JANET_TUPLE:
                janet_mark_tuple(janet_unwrap_tuple(x));
                break;
            case JANET_BUFFER:
                janet_mark_buffer(janet_unwrap_buffer(x));
                break;
            case JANET_FIBER:
                janet_mark_fiber(janet_unwrap_fiber(x));
                break;
            case JANET_ABSTRACT:
                janet_mark_abstract(janet_unwrap_abstract(x));
                break;
        }
        depth++;
    } else {
        janet_gcroot(x);
    }
}

/* Live bytes of a block of a type that can be permanent */
static inline size_t janet_live_size(const void *mem, enum JanetMemoryType type) {
    switch (type) {
        default:
            return 0;
        case JANET_MEMORY_STRING:
        case JANET_MEMORY_SYMBOL:
            return sizeof(JanetStringHead) + (size_t)((const JanetStringHead *) mem)->length + 1;
        case JANET_MEMORY_TUPLE:
            return sizeof(JanetTupleHead) + (size_t)((const JanetTupleHead *) mem)->length * sizeof(Janet);
        case JANET_MEMORY_STRUCT:
            return sizeof(JanetStructHead) + (size_t)((const JanetStructHead *) mem)->capacity * sizeof(JanetKV);
        case JANET_MEMORY_TABLE:
            return sizeof(JanetTable) + (size_t)((const JanetTable *) mem)->capacity * sizeof(JanetKV);
        case JANET_MEMORY_FUNCTION: {
            const JanetFuncDef *def = ((const JanetFunction *) mem)->def;
            /* A function that is only partially constructed has no definition */
            return sizeof(JanetFunction) + (def ? (size_t) def->environments_length * sizeof(JanetFuncEnv *) : 0);
        }
        case JANET_MEMORY_FUNCDEF: {
            const JanetFuncDef *def = mem;
            return sizeof(JanetFuncDef)
                   + (size_t) def->bytecode_length * sizeof(uint32_t)
                   + (size_t) def->constants_length * sizeof(Janet)
                   + (size_t) def->defs_length * sizeof(JanetFuncDef *);
        }
    }
}

static void janet_mark_string(const uint8_t *str) {
    JanetStringHead *head = janet_string_head(str);
    if (janet_gc_reachable(head))
        return;
    janet_gc_mark(head);
    live_bytes += janet_live_size(head, JANET_MEMORY_STRING);
}

static void janet_mark_buffer(JanetBuffer *buffer) {
    if (janet_gc_reachable(buffer))
        return;
    janet_gc_mark(buffer);
    live_bytes += sizeof(JanetBuffer);
    if (!(buffer->gc.flags & JANET_BUFFER_FLAG_NO_REALLOC))
        live_bytes += (size_t) buffer->capacity;
}

static void janet_mark_abstract(void *adata) {
#ifdef JANET_EV
    /* Check if abstract type is a threaded abstract type. If it is, marking means
     * updating the threaded_abstract table. */
    if ((janet_abstract_head(adata)->gc.flags & JANET_MEM_TYPEBITS) == JANET_MEMORY_THREADED_ABSTRACT) {
        janet_table_put(&janet_vm.threaded_abstracts, janet_wrap_abstract(adata), janet_wrap_true());
        return;
    }
#endif
    if (janet_gc_reachable(janet_abstract_head(adata)))
        return;
    janet_gc_mark(janet_abstract_head(adata));
    live_bytes += sizeof(JanetAbstractHead) + janet_abstract_size(adata);
    if (janet_abstract_head(adata)->type->gcmark) {
        janet_abstract_head(adata)->type->gcmark(adata, janet_abstract_size(adata));
    }
}

/* Mark a bunch of items in memory */
static void janet_mark_many(const Janet *values, int32_t n) {
    if (values == NULL)
        return;
    const Janet *end = values + n;
    while (values < end) {
        janet_mark(*values);
        values += 1;
    }
}

/* Mark a bunch of key values items in memory */
static void janet_mark_keys(const JanetKV *kvs, int32_t n) {
    const JanetKV *end = kvs + n;
    while (kvs < end) {
        janet_mark(kvs->key);
        kvs++;
    }
}

/* Mark a bunch of key values items in memory */
static void janet_mark_values(const JanetKV *kvs, int32_t n) {
    const JanetKV *end = kvs + n;
    while (kvs < end) {
        janet_mark(kvs->value);
        kvs++;
    }
}

/* Mark a bunch of key values items in memory */
static void janet_mark_kvs(const JanetKV *kvs, int32_t n) {
    const JanetKV *end = kvs + n;
    while (kvs < end) {
        janet_mark(kvs->key);
        janet_mark(kvs->value);
        kvs++;
    }
}

static void janet_mark_array(JanetArray *array) {
    if (janet_gc_reachable(array))
        return;
    janet_gc_mark(array);
    live_bytes += sizeof(JanetArray) + (size_t) array->capacity * sizeof(Janet);
    if (janet_gc_type((JanetGCObject *) array) == JANET_MEMORY_ARRAY) {
        janet_mark_many(array->data, array->count);
    }
}

static void janet_mark_table(JanetTable *table) {
recur: /* Manual tail recursion */
    if (janet_gc_reachable(table))
        return;
    janet_gc_mark(table);
    live_bytes += janet_live_size(table, JANET_MEMORY_TABLE);
    enum JanetMemoryType memtype = janet_gc_type(table);
    if (memtype == JANET_MEMORY_TABLE_WEAKK) {
        janet_mark_values(table->data, table->capacity);
    } else if (memtype == JANET_MEMORY_TABLE_WEAKV) {
        janet_mark_keys(table->data, table->capacity);
    } else if (memtype == JANET_MEMORY_TABLE) {
        janet_mark_kvs(table->data, table->capacity);
    }
    /* do nothing for JANET_MEMORY_TABLE_WEAKKV */
    if (table->proto) {
        table = table->proto;
        goto recur;
    }
}

static void janet_mark_struct(const JanetKV *st) {
recur:
    if (janet_gc_reachable(janet_struct_head(st)))
        return;
    janet_gc_mark(janet_struct_head(st));
    live_bytes += janet_live_size(janet_struct_head(st), JANET_MEMORY_STRUCT);
    janet_mark_kvs(st, janet_struct_capacity(st));
    st = janet_struct_proto(st);
    if (st) goto recur;
}

static void janet_mark_tuple(const Janet *tuple) {
    if (janet_gc_reachable(janet_tuple_head(tuple)))
        return;
    janet_gc_mark(janet_tuple_head(tuple));
    live_bytes += janet_live_size(janet_tuple_head(tuple), JANET_MEMORY_TUPLE);
    janet_mark_many(tuple, janet_tuple_length(tuple));
}

/* Helper to mark function environments */
static void janet_mark_funcenv(JanetFuncEnv *env) {
    if (janet_gc_reachable(env))
        return;
    janet_gc_mark(env);
    live_bytes += sizeof(JanetFuncEnv);
    /* If closure env references a dead fiber, we can just copy out the stack frame we need so
     * we don't need to keep around the whole dead fiber. */
    janet_env_maybe_detach(env);
    if (env->offset > 0) {
        /* On stack */
        janet_mark_fiber(env->as.fiber);
    } else {
        /* Not on stack */
        live_bytes += (size_t) env->length * sizeof(Janet);
        janet_mark_many(env->as.values, env->length);
    }
}

/* GC helper to mark a FuncDef */
static void janet_mark_funcdef(JanetFuncDef *def) {
    int32_t i;
    if (janet_gc_reachable(def))
        return;
    janet_gc_mark(def);
    live_bytes += janet_live_size(def, JANET_MEMORY_FUNCDEF);
    janet_mark_many(def->constants, def->constants_length);
    for (i = 0; i < def->defs_length; ++i) {
        janet_mark_funcdef(def->defs[i]);
    }
    if (def->source)
        janet_mark_string(def->source);
    if (def->name)
        janet_mark_string(def->name);
    if (def->symbolmap) {
        for (int i = 0; i < def->symbolmap_length; i++) {
            janet_mark_string(def->symbolmap[i].symbol);
        }
    }
#ifdef JANET_CODEGEN
    JanetFuncDef *target;
    i = 0;
    while ((target = janet_codegen_next_target(def, &i))) janet_mark_funcdef(target);
#endif
}

static void janet_mark_function(JanetFunction *func) {
    int32_t i;
    int32_t numenvs;
    if (janet_gc_reachable(func))
        return;
    janet_gc_mark(func);
    live_bytes += janet_live_size(func, JANET_MEMORY_FUNCTION);
    if (NULL != func->def) {
        /* this should always be true, except if function is only partially constructed */
        numenvs = func->def->environments_length;
        for (i = 0; i < numenvs; ++i) {
            janet_mark_funcenv(func->envs[i]);
        }
        janet_mark_funcdef(func->def);
    }
}

static void janet_mark_fiber(JanetFiber *fiber) {
    int32_t i, j;
    JanetStackFrame *frame;
recur:
    if (janet_gc_reachable(fiber))
        return;
    janet_gc_mark(fiber);
    live_bytes += sizeof(JanetFiber) + (size_t) fiber->capacity * sizeof(Janet);

    janet_mark(fiber->last_value);

    /* Mark values on the argument stack */
    janet_mark_many(fiber->data + fiber->stackstart,
                    fiber->stacktop - fiber->stackstart);

    i = fiber->frame;
    j = fiber->stackstart - JANET_FRAME_SIZE;
    while (i > 0) {
        frame = (JanetStackFrame *)(fiber->data + i - JANET_FRAME_SIZE);
        if (NULL != frame->func)
            janet_mark_function(frame->func);
        if (NULL != frame->env)
            janet_mark_funcenv(frame->env);
        /* Mark all values in the stack frame */
        janet_mark_many(fiber->data + i, j - i);
        j = i - JANET_FRAME_SIZE;
        i = frame->prevframe;
    }

    if (fiber->env)
        janet_mark_table(fiber->env);

#ifdef JANET_EV
    if (fiber->supervisor_channel) {
        janet_mark_abstract(fiber->supervisor_channel);
    }
    if (fiber->ev_stream) {
        janet_mark_abstract(fiber->ev_stream);
    }
    if (fiber->ev_callback) {
        fiber->ev_callback(fiber, JANET_ASYNC_EVENT_MARK);
    }
#endif

    /* Explicit tail recursion */
    if (fiber->child) {
        fiber = fiber->child;
        goto recur;
    }
}

static void janet_mark_block(JanetGCObject *mem) {
    switch (janet_gc_type(mem)) {
        default:
            break;
        case JANET_MEMORY_ARRAY:
        case JANET_MEMORY_ARRAY_WEAK:
            janet_mark_array((JanetArray *) mem);
            break;
        case JANET_MEMORY_TABLE:
        case JANET_MEMORY_TABLE_WEAKK:
        case JANET_MEMORY_TABLE_WEAKV:
        case JANET_MEMORY_TABLE_WEAKKV:
            janet_mark_table((JanetTable *) mem);
            break;
        case JANET_MEMORY_FIBER:
            janet_mark_fiber((JanetFiber *) mem);
            break;
        case JANET_MEMORY_BUFFER:
            janet_mark_buffer((JanetBuffer *) mem);
            break;
        case JANET_MEMORY_ABSTRACT:
            janet_mark_abstract(((JanetAbstractHead *) mem)->data);
            break;
        case JANET_MEMORY_FUNCENV:
            janet_mark_funcenv((JanetFuncEnv *) mem);
            break;
        case JANET_MEMORY_FUNCDEF:
            janet_mark_funcdef((JanetFuncDef *) mem);
            break;
    }
}

/* Mark a block in each collection from now on */
static void janet_gc_always_mark(JanetGCObject *mem) {
    if (janet_vm.gc_changed_count == janet_vm.gc_changed_capacity) {
        size_t capacity = 2 * janet_vm.gc_changed_capacity + 16;
        janet_vm.gc_changed = janet_realloc(janet_vm.gc_changed, capacity * sizeof(JanetGCObject *));
        if (NULL == janet_vm.gc_changed) {
            JANET_OUT_OF_MEMORY;
        }
        janet_vm.gc_changed_capacity = capacity;
    }
    janet_vm.gc_changed[janet_vm.gc_changed_count++] = mem;
}

void janet_gc_change_block(JanetGCObject *mem) {
    mem->flags &= ~JANET_MEM_UNCHANGED;
    janet_vm.gc_permanent_bytes -= janet_live_size(mem, janet_gc_type(mem));
    janet_gc_always_mark(mem);
}

/* All of these have a size in janet_live_size. The other types either change without notice, or
 * are rare in the core library. */
#define JANET_GC_PERMANENT_TYPES \
    ((1u << JANET_MEMORY_STRING) | (1u << JANET_MEMORY_SYMBOL) | (1u << JANET_MEMORY_TUPLE) | \
     (1u << JANET_MEMORY_STRUCT) | (1u << JANET_MEMORY_TABLE) | (1u << JANET_MEMORY_FUNCTION) | \
     (1u << JANET_MEMORY_FUNCDEF))

void janet_gc_make_permanent(const void *previous, const void *previous_abstract) {
    JanetGCObject *kept = NULL;
    JanetGCObject *permanent = NULL;
    JanetGCObject **kept_link = &kept;
    JanetGCObject **permanent_link = &permanent;
    int is_new = 1;
    janet_assert(NULL == janet_vm.permanent_blocks, "there already are permanent blocks");
    for (JanetGCObject *mem = janet_vm.blocks; NULL != mem; mem = mem->data.next) {
        enum JanetMemoryType type = janet_gc_type(mem);
        if (mem == previous) is_new = 0;
        if (is_new ? (JANET_GC_PERMANENT_TYPES >> type) & 1 : type == JANET_MEMORY_SYMBOL) {
            janet_gc_mark(mem);
            if (type == JANET_MEMORY_TABLE || type == JANET_MEMORY_FUNCDEF) mem->flags |= JANET_MEM_UNCHANGED;
            janet_vm.gc_permanent_bytes += janet_live_size(mem, type);
            janet_vm.gc_permanent_pool += janet_gc_class(mem) * JANET_GC_POOL_UNIT;
            *permanent_link = mem;
            permanent_link = &mem->data.next;
        } else {
            if (is_new) janet_gc_always_mark(mem);
            *kept_link = mem;
            kept_link = &mem->data.next;
        }
    }
    *kept_link = NULL;
    *permanent_link = NULL;
    janet_vm.blocks = kept;
    janet_vm.permanent_blocks = permanent;
    for (JanetGCObject *mem = janet_vm.weak_blocks; NULL != mem; mem = mem->data.next)
        janet_gc_always_mark(mem);
    for (JanetGCObject *mem = janet_vm.abstract_blocks; mem != previous_abstract; mem = mem->data.next)
        janet_gc_always_mark(mem);
}

/* Stacks with the usual capacity are kept when their fibers are freed, as most programs
 * with many short fibers will soon need them again. Those that nothing has needed until
 * the next collection are freed. */
Janet *janet_gcalloc_stack(int32_t capacity) {
    void *stack = janet_vm.gc_stacks;
    if (capacity != JANET_GC_STACK_CAPACITY || NULL == stack) return array_allocate(sizeof(Janet), capacity);
    janet_vm.gc_stacks = *(void **) stack;
    return stack;
}

static void janet_gcfree_stack(Janet *stack, int32_t capacity) {
    if (!JANET_GC_POOL_MAX || capacity != JANET_GC_STACK_CAPACITY || NULL == stack) {
        janet_free(stack);
        return;
    }
    *(void **) stack = janet_vm.gc_stacks;
    janet_vm.gc_stacks = stack;
}

static void janet_gc_free_stacks(void) {
    while (NULL != janet_vm.gc_stacks) {
        void *next = *(void **) janet_vm.gc_stacks;
        janet_free(janet_vm.gc_stacks);
        janet_vm.gc_stacks = next;
    }
}

static void janet_finalize_abstract(JanetAbstractHead *head) {
    if (head->type->gcperthread) {
        janet_assert(!head->type->gcperthread(head->data, head->size), "per-thread finalizer failed");
    }
    if (head->type->gc) {
        janet_assert(!head->type->gc(head->data, head->size), "finalizer failed");
    }
}

/* Deinitialize a block of memory */
static void janet_deinit_block(JanetGCObject *mem) {
    switch (mem->flags & JANET_MEM_TYPEBITS) {
        default:
        case JANET_MEMORY_FUNCTION:
            break; /* Do nothing for non gc types */
        case JANET_MEMORY_SYMBOL:
            janet_symbol_deinit(((JanetStringHead *) mem)->data);
            break;
        case JANET_MEMORY_ARRAY:
        case JANET_MEMORY_ARRAY_WEAK:
            janet_gcfree_values(mem, ((JanetArray *) mem)->data);
            break;
        case JANET_MEMORY_TABLE:
        case JANET_MEMORY_TABLE_WEAKK:
        case JANET_MEMORY_TABLE_WEAKV:
        case JANET_MEMORY_TABLE_WEAKKV:
            janet_gcfree_values(mem, ((JanetTable *) mem)->data);
            break;
        case JANET_MEMORY_FIBER: {
            JanetFiber *f = (JanetFiber *)mem;
#ifdef JANET_EV
            if (f->ev_state && !(f->flags & JANET_FIBER_EV_FLAG_IN_FLIGHT)) {
                janet_ev_dec_refcount();
                janet_free(f->ev_state);
            } else if (f->gc.flags & JANET_FIBER_EV_GCFLAG_SUSPENDED) {
                janet_ev_dec_refcount();
            }
#endif
            janet_gcfree_stack(f->data, f->capacity);
        }
        break;
        case JANET_MEMORY_BUFFER:
            janet_buffer_deinit((JanetBuffer *) mem);
            break;
        case JANET_MEMORY_ABSTRACT:
            janet_finalize_abstract((JanetAbstractHead *) mem);
            break;
        case JANET_MEMORY_FUNCENV: {
            JanetFuncEnv *env = (JanetFuncEnv *)mem;
            if (0 == env->offset)
                janet_gcfree_values(mem, env->as.values);
        }
        break;
        case JANET_MEMORY_FUNCDEF: {
            JanetFuncDef *def = (JanetFuncDef *)mem;
            janet_free(def->constants);
            if (!(mem->flags & JANET_FUNCDEF_GCFLAG_ONE_BLOCK)) {
                janet_free(def->defs);
                janet_free(def->environments);
                janet_free(def->bytecode);
                janet_free(def->sourcemap);
                janet_free(def->closure_bitset);
                janet_free(def->symbolmap);
            }
            janet_codegen_free(def);
        }
        break;
    }
}

/* Check that a value x has been visited in the mark phase */
static int janet_check_liveref(Janet x) {
    switch (janet_type(x)) {
        default:
            return 1;
        case JANET_ARRAY:
        case JANET_TABLE:
        case JANET_FUNCTION:
        case JANET_BUFFER:
        case JANET_FIBER:
            return janet_gc_reachable(janet_unwrap_pointer(x));
        case JANET_STRING:
        case JANET_SYMBOL:
        case JANET_KEYWORD:
            return janet_gc_reachable(janet_string_head(janet_unwrap_string(x)));
        case JANET_ABSTRACT:
            return janet_gc_reachable(janet_abstract_head(janet_unwrap_abstract(x)));
        case JANET_TUPLE:
            return janet_gc_reachable(janet_tuple_head(janet_unwrap_tuple(x)));
        case JANET_STRUCT:
            return janet_gc_reachable(janet_struct_head(janet_unwrap_struct(x)));
    }
}

/* One reachable block keeps the whole chunk, and other sizes cannot use the rest of it. When
 * the sizes in use change over time, larger chunks need a multiple of the memory, and are
 * hardly faster. This leaves room for the header of the system allocator. */
#define JANET_GC_CHUNK_SIZE (1024 - JANET_GC_POOL_UNIT)

/* Offset of the first block. Blocks get the same alignment as the chunk. */
#define JANET_GC_CHUNK_HEADER \
    ((sizeof(JanetGCChunk) + JANET_GC_POOL_UNIT - 1) / JANET_GC_POOL_UNIT * JANET_GC_POOL_UNIT)

/* Release the memory of a block */
static void janet_gc_free_block(JanetVM *vm, JanetGCObject *mem) {
    uint32_t size_class = janet_gc_class(mem);
    if (size_class) {
        mem->flags = 0;
        mem->data.next = vm->gc_free[size_class];
        vm->gc_free[size_class] = mem;
    } else {
        janet_free(mem);
    }
}

/* Add a chunk to an empty free list, in order of address. The list of chunks starts with the
 * oldest one: most allocators merge chunks better when they are freed in order of address,
 * and the oldest chunks are the most likely to have a size that is no longer in use. */
static void janet_gc_add_chunk(uint32_t size_class) {
    JanetGCChunk *chunk = janet_malloc(JANET_GC_CHUNK_SIZE);
    if (NULL == chunk) {
        JANET_OUT_OF_MEMORY;
    }
    chunk->size_class = size_class;
    chunk->next = NULL;
    if (NULL == janet_vm.gc_chunks) {
        janet_vm.gc_chunks = chunk;
    } else {
        janet_vm.gc_last_chunk->next = chunk;
    }
    janet_vm.gc_last_chunk = chunk;
    janet_vm.gc_chunk_count++;
    size_t size = (size_t) size_class * JANET_GC_POOL_UNIT;
    char *first = (char *) chunk + JANET_GC_CHUNK_HEADER;
    char *block = first + (JANET_GC_CHUNK_SIZE - JANET_GC_CHUNK_HEADER) / size * size;
    JanetGCObject *list = NULL;
    while (block > first) {
        block -= size;
        JanetGCObject *mem = (JanetGCObject *) block;
        mem->flags = 0;
        mem->data.next = list;
        list = mem;
    }
    janet_vm.gc_free[size_class] = list;
}

/* Return empty chunks to the system when much more is free than will be allocated until the
 * next collection. This visits every block in every chunk, so only do that after a proportional
 * amount of allocation, even if the last attempt found few empty chunks. Half of the total is
 * enough to return the chunks of a size that is no longer in use before those of another size
 * have taken as much again. */
static void janet_gc_trim_chunks(void) {
    size_t total = janet_vm.gc_chunk_count * JANET_GC_CHUNK_SIZE;
    size_t unused = total - janet_vm.gc_pool_live;
    size_t keep = janet_vm.gc_threshold;
    size_t released = 0;
    if (janet_vm.gc_pool_credit < total / 2) janet_vm.gc_pool_credit += janet_vm.next_collection;
    if (janet_vm.gc_pool_credit < total / 2 || unused - unused / 4 <= keep) return;
    janet_vm.gc_pool_credit = 0;

    /* Rebuild the free lists without the blocks of released chunks */
    memset(janet_vm.gc_free, 0, sizeof(janet_vm.gc_free));
    JanetGCChunk **link = &janet_vm.gc_chunks;
    JanetGCChunk *chunk;
    while (NULL != (chunk = *link)) {
        size_t size = (size_t) chunk->size_class * JANET_GC_POOL_UNIT;
        char *first = (char *) chunk + JANET_GC_CHUNK_HEADER;
        char *block = first + (JANET_GC_CHUNK_SIZE - JANET_GC_CHUNK_HEADER) / size * size;
        JanetGCObject *list = janet_vm.gc_free[chunk->size_class];
        int is_empty = 1;
        while (block > first) {
            block -= size;
            JanetGCObject *mem = (JanetGCObject *) block;
            if (mem->flags) {
                is_empty = 0;
            } else {
                mem->data.next = list;
                list = mem;
            }
        }
        if (is_empty && unused > keep) {
            *link = chunk->next;
            janet_free(chunk);
            janet_vm.gc_chunk_count--;
            unused -= JANET_GC_CHUNK_SIZE;
            released += JANET_GC_CHUNK_SIZE;
        } else {
            janet_vm.gc_free[chunk->size_class] = list;
            janet_vm.gc_last_chunk = chunk;
            link = &chunk->next;
        }
    }

#ifdef JANET_MALLOC_TRIM
    /* By default, free only returns memory at the end of the heap to the system. Do not
     * bother if the memory is likely to be used again soon. */
    if (released > total / 2) malloc_trim(keep);
#endif
}

/* Types for which janet_deinit_block does nothing */
#define JANET_GC_PLAIN_TYPES \
    ((1u << JANET_MEMORY_STRING) | (1u << JANET_MEMORY_TUPLE) | \
     (1u << JANET_MEMORY_STRUCT) | (1u << JANET_MEMORY_FUNCTION))

/* Free the blocks in a list that are not marked as reachable, and reset the mark of
 * all others. Returns the size of the remaining blocks that are in chunks. */
static size_t janet_sweep_list(void **list) {
    JanetGCObject *previous = NULL;
    JanetGCObject *current = *list;
    JanetVM *vm = &janet_vm;
    size_t live = 0;
    size_t freed = 0;
    while (NULL != current) {
        JanetGCObject *next = current->data.next;
        if (current->flags & (JANET_MEM_REACHABLE | JANET_MEM_DISABLED)) {
            /* Blocks in between were freed */
            if (NULL != previous) {
                previous->data.next = current;
            } else {
                *list = current;
            }
            previous = current;
            current->flags &= ~JANET_MEM_REACHABLE;
            live += janet_gc_class(current);
        } else {
            freed++;
            if (!((JANET_GC_PLAIN_TYPES >> janet_gc_type(current)) & 1)) janet_deinit_block(current);
            janet_gc_free_block(vm, current);
        }
        current = next;
    }
    if (NULL != previous) {
        previous->data.next = NULL;
    } else {
        *list = NULL;
    }
    vm->block_count -= freed;
    return live * JANET_GC_POOL_UNIT;
}

/* Iterate over all allocated memory, and free memory that is not
 * marked as reachable. Flip the gc color flag for next sweep. */
void janet_sweep() {
    JanetGCObject *current = janet_vm.weak_blocks;
    JanetGCObject *next;

    /* Sweep weak heap to drop weak refs */
    while (NULL != current) {
        next = current->data.next;
        if (current->flags & (JANET_MEM_REACHABLE | JANET_MEM_DISABLED)) {
            /* Check for dead references */
            enum JanetMemoryType type = janet_gc_type(current);
            if (type == JANET_MEMORY_ARRAY_WEAK) {
                JanetArray *array = (JanetArray *) current;
                for (uint32_t i = 0; i < (uint32_t) array->count; i++) {
                    if (!janet_check_liveref(array->data[i])) {
                        array->data[i] = janet_wrap_nil();
                    }
                }
            } else {
                JanetTable *table = (JanetTable *) current;
                int check_values = (type == JANET_MEMORY_TABLE_WEAKV) || (type == JANET_MEMORY_TABLE_WEAKKV);
                int check_keys = (type == JANET_MEMORY_TABLE_WEAKK) || (type == JANET_MEMORY_TABLE_WEAKKV);
                JanetKV *end = table->data + table->capacity;
                JanetKV *kvs = table->data;
                while (kvs < end) {
                    int drop = 0;
                    if (check_keys && !janet_check_liveref(kvs->key)) drop = 1;
                    if (check_values && !janet_check_liveref(kvs->value)) drop = 1;
                    if (drop) {
                        /* Inlined from janet_table_remove without search */
                        table->count--;
                        table->deleted++;
                        kvs->key = janet_wrap_nil();
                        kvs->value = janet_wrap_false();
                    }
                    kvs++;
                }
            }
        }
        current = next;
    }

    /* Free blocks */
    janet_gc_free_stacks();
    /* Abstracts first, so that their finalizers can still read other blocks */
    janet_vm.gc_pool_live = janet_sweep_list(&janet_vm.abstract_blocks);
    janet_vm.gc_pool_live += janet_sweep_list(&janet_vm.weak_blocks);
    janet_vm.gc_pool_live += janet_sweep_list(&janet_vm.blocks);
    janet_vm.gc_pool_live += janet_vm.gc_pool_values + janet_vm.gc_permanent_pool;

#ifdef JANET_EV
    /* Sweep threaded abstract types for references to decrement */
    JanetKV *items = janet_vm.threaded_abstracts.data;
    for (int32_t i = 0; i < janet_vm.threaded_abstracts.capacity; i++) {
        if (janet_checktype(items[i].key, JANET_ABSTRACT)) {

            /* If item was not visited during the mark phase, then this
             * abstract type isn't present in the heap and needs its refcount
             * decremented, and shouuld be removed from table. If the refcount is
             * then 0, the item will be collected. This ensures that only one interpreter
             * will clean up the threaded abstract. */

            /* If not visited... */
            if (!janet_truthy(items[i].value)) {
                void *abst = janet_unwrap_abstract(items[i].key);
                JanetAbstractHead *head = janet_abstract_head(abst);
                if (head->type->gcperthread) {
                    janet_assert(!head->type->gcperthread(head->data, head->size), "per-thread finalizer failed");
                }
                janet_abstract_decref_maybe_free(abst);

                /* Mark as tombstone in place */
                items[i].key = janet_wrap_nil();
                items[i].value = janet_wrap_false();
                janet_vm.threaded_abstracts.deleted++;
                janet_vm.threaded_abstracts.count--;
            }

            /* Reset for next sweep */
            items[i].value = janet_wrap_false();
        }
    }
#endif
}

/* Track a new block. The address of the VM is passed because looking up a thread local
 * variable can take a function call in position independent code. */
static void *janet_gc_add_block(JanetVM *vm, JanetGCObject *mem, enum JanetMemoryType type, size_t size, uint32_t size_class) {
    mem->flags = (int32_t)(type | (size_class << JANET_MEM_CLASS_SHIFT));

    /* Prepend block to heap list */
    vm->next_collection += size;
    vm->block_count++;
    if ((uint32_t) type - 1 < JANET_MEMORY_TABLE_WEAKK - 1) {
        /* normal heap */
        mem->data.next = vm->blocks;
        vm->blocks = mem;
    } else if (type == JANET_MEMORY_NONE) {
        /* janet_abstract_begin */
        mem->data.next = vm->abstract_blocks;
        vm->abstract_blocks = mem;
    } else {
        /* weak heap */
        mem->data.next = vm->weak_blocks;
        vm->weak_blocks = mem;
    }

    return (void *)mem;
}

/* Allocate a block that needs memory from the system. This is a separate function to keep
 * the common path in janet_gcalloc short. */
static JANET_NO_INLINE void *janet_gcalloc_system(enum JanetMemoryType type, size_t size, uint32_t size_class) {
    JanetGCObject *mem;

    /* Make sure everything is inited. All free lists are empty if not. */
    janet_assert(NULL != janet_vm.cache, "please initialize janet before use");
    if (size_class) {
        janet_gc_add_chunk(size_class);
        mem = janet_vm.gc_free[size_class];
        janet_vm.gc_free[size_class] = mem->data.next;
    } else {
        mem = janet_malloc(size);
        if (NULL == mem) {
            JANET_OUT_OF_MEMORY;
        }
    }
    return janet_gc_add_block(&janet_vm, mem, type, size, size_class);
}

/* Allocate some memory that is tracked for garbage collection */
void *janet_gcalloc(enum JanetMemoryType type, size_t size) {
    if (size > JANET_GC_POOL_MAX) return janet_gcalloc_system(type, size, 0);
    uint32_t size_class = (uint32_t)((size + JANET_GC_POOL_UNIT - 1) / JANET_GC_POOL_UNIT);
    JanetVM *vm = &janet_vm;
    JanetGCObject *mem = vm->gc_free[size_class];
    if (NULL == mem) return janet_gcalloc_system(type, size, size_class);
    vm->gc_free[size_class] = mem->data.next;
    return janet_gc_add_block(vm, mem, type, size, size_class);
}

static JanetGCObject *janet_gc_values_block(void *values) {
    JanetGCObject *mem = (JanetGCObject *)((char *) values - offsetof(JanetGCValues, values));
    janet_assert((mem->flags & ~JANET_MEM_CLASSBITS) == JANET_GC_VALUES_MARK,
                 "contents of an array or table were replaced or overwritten");
    return mem;
}

void *janet_gcalloc_values(JanetGCObject *owner, size_t item_size, int32_t count) {
    if (!JANET_GC_POOL_MAX || count < 0 || (size_t) count > (JANET_GC_POOL_MAX - sizeof(JanetGCValues)) / item_size) {
        void *values = array_allocate(item_size, count);
        if (NULL != values) owner->flags &= ~JANET_MEM_POOLED_VALUES;
        return values;
    }
    size_t size = sizeof(JanetGCValues) + (size_t) count * item_size;
    uint32_t size_class = (uint32_t)((size + JANET_GC_POOL_UNIT - 1) / JANET_GC_POOL_UNIT);
    JanetVM *vm = &janet_vm;
    if (NULL == vm->gc_free[size_class]) janet_gc_add_chunk(size_class);
    JanetGCObject *mem = vm->gc_free[size_class];
    vm->gc_free[size_class] = mem->data.next;
    vm->gc_pool_values += size_class * JANET_GC_POOL_UNIT;
    owner->flags |= JANET_MEM_POOLED_VALUES;
    JanetGCValues *block = (JanetGCValues *) mem;
    block->flags = (int32_t)(JANET_GC_VALUES_MARK | (size_class << JANET_MEM_CLASS_SHIFT));
    return block->values;
}

Janet *janet_gcrealloc_values(JanetGCObject *owner, Janet *values, int32_t old_count, int32_t count) {
    if (NULL == values) return janet_gcalloc_values(owner, sizeof(Janet), count);
    if (!(owner->flags & JANET_MEM_POOLED_VALUES)) return janet_realloc(values, (size_t) count * sizeof(Janet));
    if (count <= old_count) return values;
    JanetGCObject old_owner = *owner;
    Janet *new_values = janet_gcalloc_values(owner, sizeof(Janet), count);
    if (NULL == new_values) return NULL;
    memcpy(new_values, values, (size_t) old_count * sizeof(Janet));
    janet_gcfree_values(&old_owner, values);
    return new_values;
}

void janet_gcfree_values(JanetGCObject *owner, void *values) {
    if (!(owner->flags & JANET_MEM_POOLED_VALUES)) {
        janet_free(values);
        return;
    }
    JanetVM *vm = &janet_vm;
    JanetGCObject *mem = janet_gc_values_block(values);
    owner->flags &= ~JANET_MEM_POOLED_VALUES;
    vm->gc_pool_values -= janet_gc_class(mem) * JANET_GC_POOL_UNIT;
    janet_gc_free_block(vm, mem);
}

static void free_one_scratch(JanetScratch *s) {
    if (NULL != s->finalize) {
        s->finalize((char *) s->mem);
    }
    janet_free(s);
}

/* Free all allocated scratch memory */
static void janet_free_all_scratch(void) {
    for (size_t i = 0; i < janet_vm.scratch_len; i++) {
        free_one_scratch(janet_vm.scratch_mem[i]);
    }
    janet_vm.scratch_len = 0;
}

static JanetScratch *janet_mem2scratch(void *mem) {
    JanetScratch *s = (JanetScratch *)mem;
    return s - 1;
}

/* Run garbage collection */
void janet_collect(void) {
    uint32_t i;
    if (janet_vm.gc_suspend) return;
    depth = JANET_RECURSION_GUARD;
    janet_vm.gc_mark_phase = 1;
    live_bytes = janet_vm.gc_permanent_bytes;
    orig_rootcount = janet_vm.root_count;
    /* These come first, as anything that is already marked would be marked twice. Sweeping does
     * not reset the mark of permanent blocks. */
    for (size_t k = 0; k < janet_vm.gc_changed_count; k++)
        janet_vm.gc_changed[k]->flags &= ~JANET_MEM_REACHABLE;
    for (size_t k = 0; k < janet_vm.gc_changed_count; k++)
        janet_mark_block(janet_vm.gc_changed[k]);
#ifdef JANET_PEG
    janet_peg_mark_cache();
#endif
#ifdef JANET_EV
    janet_ev_mark();
#endif
    if (janet_vm.top_dyns) {
        janet_mark(janet_wrap_table(janet_vm.top_dyns));
    }
    if (janet_vm.root_fiber != NULL) { /* Can be NULL if janet_collect called outside of interpreter loop */
        janet_mark_fiber(janet_vm.root_fiber);
    }
    for (i = 0; i < orig_rootcount; i++)
        janet_mark(janet_vm.roots[i]);
    while (orig_rootcount < janet_vm.root_count) {
        Janet x = janet_vm.roots[--janet_vm.root_count];
        janet_mark(x);
    }
    janet_vm.gc_mark_phase = 0;
    janet_forget_formats();
    janet_sweep();
    janet_vm.gc_live_bytes = live_bytes;
    janet_gc_update_threshold();
    janet_gc_trim_chunks();
    janet_vm.next_collection = 0;
    janet_free_all_scratch();
}

/* Garbage collection costs more as heap size grows, so wait
 * until as many bytes get allocated as are live
 * so collection's a constant fraction of allocation time. */
void janet_gc_update_threshold(void) {
    size_t t = janet_vm.gc_live_bytes;
    janet_vm.gc_threshold = t > janet_vm.gc_interval ? t : janet_vm.gc_interval;
}

/* Add a root value to the GC. This prevents the GC from removing a value
 * and all of its children. If gcroot is called on a value n times, unroot
 * must also be called n times to remove it as a gc root. */
void janet_gcroot(Janet root) {
    size_t newcount = janet_vm.root_count + 1;
    if (newcount > janet_vm.root_capacity) {
        size_t newcap = 2 * newcount;
        janet_vm.roots = janet_realloc(janet_vm.roots, sizeof(Janet) * newcap);
        if (NULL == janet_vm.roots) {
            JANET_OUT_OF_MEMORY;
        }
        janet_vm.root_capacity = newcap;
    }
    janet_vm.roots[janet_vm.root_count] = root;
    janet_vm.root_count = newcount;
}

/* Identity equality for GC purposes */
static int janet_gc_idequals(Janet lhs, Janet rhs) {
    if (janet_type(lhs) != janet_type(rhs))
        return 0;
    switch (janet_type(lhs)) {
        case JANET_BOOLEAN:
        case JANET_NIL:
        case JANET_NUMBER:
            /* These values don't really matter to the gc so returning 1 all the time is fine. */
            return 1;
        default:
            return janet_unwrap_pointer(lhs) == janet_unwrap_pointer(rhs);
    }
}

/* Remove a root value from the GC. This allows the gc to potentially reclaim
 * a value and all its children. */
int janet_gcunroot(Janet root) {
    /* Search from top to bottom as access is most likely LIFO */
    for (Janet *v = janet_vm.roots + janet_vm.root_count; v > janet_vm.roots;) {
        v--;
        if (janet_gc_idequals(root, *v)) {
            *v = janet_vm.roots[--janet_vm.root_count];
            return 1;
        }
    }
    return 0;
}

/* Remove a root value from the GC. This sets the effective reference count to 0. */
int janet_gcunrootall(Janet root) {
    int ret = 0;
    /* Search from top to bottom as access is most likely LIFO */
    for (Janet *v = janet_vm.roots + janet_vm.root_count; v > janet_vm.roots;) {
        v--;
        if (janet_gc_idequals(root, *v)) {
            *v = janet_vm.roots[--janet_vm.root_count];
            ret = 1;
        }
    }
    return ret;
}

/* Free all blocks in a list that is no longer used */
static void janet_clear_list(void **list) {
    JanetGCObject *current = *list;
    while (NULL != current) {
        janet_deinit_block(current);
        JanetGCObject *next = current->data.next;
        if (!janet_gc_class(current)) janet_free(current);
        current = next;
    }
    *list = NULL;
}

/* Finalize what this thread shares with other threads */
static void janet_release_threaded_abstracts(void) {
#ifdef JANET_EV
    JanetKV *items = janet_vm.threaded_abstracts.data;
    for (int32_t i = 0; i < janet_vm.threaded_abstracts.capacity; i++) {
        if (janet_checktype(items[i].key, JANET_ABSTRACT)) {
            void *abst = janet_unwrap_abstract(items[i].key);
            JanetAbstractHead *head = janet_abstract_head(abst);
            if (head->type->gcperthread) {
                janet_assert(!head->type->gcperthread(head->data, head->size), "per-thread finalizer failed");
            }
            janet_abstract_decref_maybe_free(abst);
        }
    }
#endif
}

void janet_finalize(void) {
    janet_release_threaded_abstracts();
    for (JanetGCObject *mem = janet_vm.abstract_blocks; NULL != mem; mem = mem->data.next) {
        if (janet_gc_type(mem) == JANET_MEMORY_ABSTRACT) janet_finalize_abstract((JanetAbstractHead *) mem);
    }
}

/* Free all allocated memory */
void janet_clear_memory(void) {
    janet_release_threaded_abstracts();
    janet_clear_list(&janet_vm.abstract_blocks);
    janet_clear_list(&janet_vm.weak_blocks);
    janet_clear_list(&janet_vm.blocks);
    janet_clear_list(&janet_vm.permanent_blocks);
    janet_gc_free_stacks();
    janet_free(janet_vm.gc_changed);
    janet_vm.gc_changed = NULL;
    janet_vm.gc_changed_count = 0;
    janet_vm.gc_changed_capacity = 0;
    while (NULL != janet_vm.gc_chunks) {
        JanetGCChunk *next = janet_vm.gc_chunks->next;
        janet_free(janet_vm.gc_chunks);
        janet_vm.gc_chunks = next;
    }
    janet_vm.gc_chunk_count = 0;
    janet_vm.gc_pool_values = 0;
    memset(janet_vm.gc_free, 0, sizeof(janet_vm.gc_free));
    janet_free_all_scratch();
    janet_free(janet_vm.scratch_mem);
    janet_buffer_deinit(&janet_vm.string_scratch);
}

/* Primitives for suspending GC. */
int janet_gclock(void) {
    return janet_vm.gc_suspend++;
}
void janet_gcunlock(int handle) {
    janet_vm.gc_suspend = handle;
}

/* Scratch memory API
 * Scratch memory allocations do not need to be free (but optionally can be), and will be automatically cleaned
 * up in the next call to janet_collect. */

void *janet_smalloc(size_t size) {
    JanetScratch *s = janet_malloc(sizeof(JanetScratch) + size);
    if (NULL == s) {
        JANET_OUT_OF_MEMORY;
    }
    s->finalize = NULL;
    if (janet_vm.scratch_len == janet_vm.scratch_cap) {
        size_t newcap = 2 * janet_vm.scratch_cap + 2;
        JanetScratch **newmem = (JanetScratch **) janet_realloc(janet_vm.scratch_mem, newcap * sizeof(JanetScratch));
        if (NULL == newmem) {
            JANET_OUT_OF_MEMORY;
        }
        janet_vm.scratch_cap = newcap;
        janet_vm.scratch_mem = newmem;
    }
    janet_vm.scratch_mem[janet_vm.scratch_len++] = s;
    return (char *)(s->mem);
}

void *janet_scalloc(size_t nmemb, size_t size) {
    if (nmemb && size > SIZE_MAX / nmemb) {
        JANET_OUT_OF_MEMORY;
    }
    size_t n = nmemb * size;
    void *p = janet_smalloc(n);
    memset(p, 0, n);
    return p;
}

void *janet_srealloc(void *mem, size_t size) {
    if (NULL == mem) return janet_smalloc(size);
    JanetScratch *s = janet_mem2scratch(mem);
    if (janet_vm.scratch_len) {
        for (size_t i = janet_vm.scratch_len - 1; ; i--) {
            if (janet_vm.scratch_mem[i] == s) {
                JanetScratch *news = janet_realloc(s, size + sizeof(JanetScratch));
                if (NULL == news) {
                    JANET_OUT_OF_MEMORY;
                }
                janet_vm.scratch_mem[i] = news;
                return (char *)(news->mem);
            }
            if (i == 0) break;
        }
    }
    JANET_EXIT("invalid janet_srealloc");
}

void janet_sfinalizer(void *mem, JanetScratchFinalizer finalizer) {
    JanetScratch *s = janet_mem2scratch(mem);
    s->finalize = finalizer;
}

void janet_sfree(void *mem) {
    if (NULL == mem) return;
    JanetScratch *s = janet_mem2scratch(mem);
    if (janet_vm.scratch_len) {
        for (size_t i = janet_vm.scratch_len - 1; ; i--) {
            if (janet_vm.scratch_mem[i] == s) {
                janet_vm.scratch_mem[i] = janet_vm.scratch_mem[--janet_vm.scratch_len];
                free_one_scratch(s);
                return;
            }
            if (i == 0) break;
        }
    }
    JANET_EXIT("invalid janet_sfree");
}
