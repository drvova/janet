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

#ifndef JANET_STATE_H_defined
#define JANET_STATE_H_defined

#ifndef JANET_AMALG
#include "features.h"
#include <janet.h>
#include <stdint.h>
#endif

#ifdef JANET_EV
#ifdef JANET_WINDOWS
#include <windows.h>
#else
#include <pthread.h>
#endif
#endif

typedef int64_t JanetTimestamp;

typedef struct JanetScratch {
    JanetScratchFinalizer finalize;
    long long mem[]; /* for proper alignment */
} JanetScratch;

typedef struct {
    JanetGCObject *self;
    JanetGCObject *other;
    int32_t index;
    int32_t index2;
} JanetTraversalNode;

typedef struct {
    int32_t capacity;
    int32_t head;
    int32_t tail;
    void *data;
} JanetQueue;

#ifdef JANET_EV
typedef struct {
    JanetTimestamp when;
    JanetFiber *fiber;
    JanetFiber *curr_fiber;
    uint32_t sched_id;
    int is_error;
    int has_worker;
#ifdef JANET_WINDOWS
    HANDLE worker;
    HANDLE worker_event;
#else
    pthread_t worker;
#endif
} JanetTimeout;
#endif

/* Registry table for C functions - contains metadata that can
 * be looked up by cfunction pointer. All strings here are pointing to
 * static memory not managed by Janet. */
typedef struct {
    JanetCFunction cfun;
    const char *name;
    const char *name_prefix;
    const char *source_file;
    int32_t source_line;
    /* int32_t min_arity; */
    /* int32_t max_arity; */
} JanetCFunRegistry;

/* Number of size classes for small garbage collected blocks. Class 0 is unused.
 * Each class can hold on to unused memory, so only cover the most common sizes. */
#define JANET_GC_POOL_CLASSES 12

/* Blocks of a single size class. The chunk is allocated with janet_malloc, the blocks
 * follow the header. A free block has 0 as flags, and is in the free list of its class. */
typedef struct JanetGCChunk JanetGCChunk;

/* A piece of a format for string/format: text, and maybe the conversion of an argument after it */
typedef struct {
    int32_t text; /* Offsets in the format */
    int32_t text_length;
    int32_t spec; /* After the % */
    uint8_t conversion; /* 0 for none */
    uint8_t flags; /* JANET_FORMAT_* */
    uint8_t width;
    int8_t precision; /* -1 for none */
} JanetFormatPiece;

#define JANET_FORMAT_LEFT 1
#define JANET_FORMAT_ZEROS 2
#define JANET_FORMAT_PLUS 4
#define JANET_FORMAT_SPACE 8

/* The start of a format that was used before. See find_format. */
#define JANET_FORMAT_CACHE_SIZE 16
#define JANET_FORMAT_PIECES 8
typedef struct {
    JanetString format; /* NULL if the entry is not in use */
    int32_t rest; /* Offset of what the pieces do not cover */
    int32_t count;
    JanetFormatPiece pieces[JANET_FORMAT_PIECES];
} JanetFormatCacheEntry;

/* Patterns that were compiled for a call. See peg_find_compiled. */
#define JANET_PEG_CACHE_SETS 16
#define JANET_PEG_CACHE_WAYS 4
#define JANET_PEG_CACHE_COMPARE_MAX 4096
typedef struct {
    Janet source;
    void *peg; /* NULL if the entry is not in use */
    const Janet *lookups; /* Tuple of keywords and what they were in the default grammar, or NULL */
    int uses; /* 1 for a new entry, 2 once it was reused. Each garbage collection takes 1. */
} JanetPegCacheEntry;
struct JanetGCChunk {
    JanetGCChunk *next;
    uint32_t size_class;
};

/* The kinds of C functions that add their arguments to a buffer, by what these can be */
typedef enum {
    JANET_PUSH_ANY,
    JANET_PUSH_BYTES,
    JANET_PUSH_INTEGER,
    JANET_PUSH_COUNT
} JanetPush;

/* Keywords that the compiler looks up or stores for most forms. See janet_known_names. */
enum {
    JANET_KNOWN_DEPRECATED,
    JANET_KNOWN_DOC,
    JANET_KNOWN_MACRO,
    JANET_KNOWN_MACRO_FORM,
    JANET_KNOWN_MACRO_LINTS,
    JANET_KNOWN_OPTIMIZE,
    JANET_KNOWN_REDEF,
    JANET_KNOWN_REF,
    JANET_KNOWN_SHADOW,
    JANET_KNOWN_SOURCE_MAP,
    JANET_KNOWN_UNUSED,
    JANET_KNOWN_VALUE,
    JANET_KNOWN_COUNT
};

/* Where machine code goes on after a call */
#define JANET_RETURN_ADDRESSES 256
typedef struct {
    const uint32_t *pc; /* of the call, or NULL */
    const void *address;
} JanetReturnAddress;

struct JanetVM {
    /* Place for user data */
    void *user;

    /* Top level dynamic bindings */
    JanetTable *top_dyns;

    /* Cache the core environment */
    JanetTable *core_env;

    /* What function definitions of the core library that are not loaded yet can refer to */
    const uint8_t *core_bodies;
    const uint8_t *core_image_end;
    Janet *core_values;
    int32_t core_value_count;
    JanetFuncDef **core_defs;
    int32_t core_def_count;

    /* How many VM stacks have been entered */
    int stackn;

    /* What stackn is while no C function is running on top of the interpreter loop of the
     * last janet_continue. Only then can that loop go on with another fiber. */
    int switch_stackn;

    /* If this flag is true, suspend on function calls and backwards jumps.
     * When this occurs, this flag will be reset to 0. */
    volatile JanetAtomicInt auto_suspend;

    /* The current running fiber on the current thread.
     * Set and unset by functions in vm.c */
    JanetFiber *fiber;
    JanetFiber *root_fiber;

    /* The current pointer to the inner most jmp_buf. The current
     * return point for panics. */
    jmp_buf *signal_buf;
    Janet *return_reg;
    int coerce_error;

    /* The global registry for c functions. Used to store meta-data
     * along with otherwise bare c function pointers. */
    JanetCFunRegistry *registry;
    size_t registry_cap;
    size_t registry_count;
    int registry_dirty;

    /* Registry for abstract types that can be marshalled.
     * We need this to look up the constructors when unmarshalling. */
    JanetTable *abstract_registry;

    /* What (type x) returns for each JanetType besides JANET_ABSTRACT. These are roots. */
    Janet type_keywords[JANET_COUNT_TYPES];

    /* What (fiber/status x) returns for each JanetFiberStatus. These are roots as well. */
    Janet status_keywords[JANET_STATUS_ALIVE + 1];

    /* The keywords for JANET_KNOWN_*, also roots. Looking up one of these needs no hashing. */
    Janet known_keywords[JANET_KNOWN_COUNT];

    /* Immutable value cache */
    const uint8_t **cache;
    uint32_t cache_capacity;
    uint32_t cache_count;
    uint32_t cache_deleted;
    uint8_t gensym_counter[8];

    /* Garbage collection */
    void *blocks;
    void *weak_blocks;
    void *abstract_blocks; /* All that can have a finalizer, besides threaded abstracts */
    void *permanent_blocks; /* See janet_gc_make_permanent */
    size_t gc_permanent_bytes; /* Live bytes of permanent blocks, without those that have changed */
    size_t gc_permanent_pool; /* Bytes in chunks used by permanent blocks */
    JanetGCObject **gc_changed; /* Blocks to mark in each collection */
    size_t gc_changed_count;
    size_t gc_changed_capacity;
    size_t gc_interval;
    size_t gc_threshold;
    size_t gc_live_bytes;
    size_t next_collection;
    JanetGCObject *gc_free[JANET_GC_POOL_CLASSES]; /* Free blocks by size class */
    JanetGCChunk *gc_chunks;
    JanetGCChunk *gc_last_chunk; /* Only valid if there are chunks */
    size_t gc_chunk_count;
    size_t gc_pool_live; /* Bytes in chunks used by blocks that survived the last sweep */
    size_t gc_pool_values; /* The same for contents of arrays, tables and function environments, at any time */
    void *gc_stacks; /* Stacks of dead fibers. Each starts with a pointer to the next one. */
    size_t gc_pool_credit; /* Bytes allocated since chunks were last trimmed */
    size_t block_count;
    int gc_suspend;
    int gc_mark_phase;

    /* GC roots */
    Janet *roots;
    size_t root_count;
    size_t root_capacity;

    /* Scratch memory */
    JanetScratch **scratch_mem;
    size_t scratch_cap;
    size_t scratch_len;

    /* Reusable bytes for building strings, symbols and keywords, not GC object */
    JanetBuffer string_scratch;

    /* Reused patterns */
    JanetFormatCacheEntry format_cache[JANET_FORMAT_CACHE_SIZE];
    JanetPegCacheEntry peg_cache[JANET_PEG_CACHE_SETS * JANET_PEG_CACHE_WAYS];

    /* Sandbox flags */
    uint32_t sandbox_flags;

    /* Machine code generation. The stubs are mapped upon first use. */
    int codegen_auto; /* Compile functions when they are called */
    int codegen_depth; /* Number of functions being compiled */
    void *codegen_stubs;
    size_t codegen_stubs_size;
    void *codegen_exit; /* The fields from here on have a short encoding */
    Janet codegen_booleans[2]; /* false and true */
    void *codegen_return_address; /* of the last call */
    uint64_t codegen_deactivations; /* How often the debugger made the interpreter run a function */
    int codegen_far; /* If machine code got mapped too far away from the stubs for direct jumps */
    void *codegen_call;
    void *codegen_remainder;
    void *codegen_return;
    void *codegen_tailcall;
    void *codegen_detach;
    void *codegen_native;
    void *codegen_slice;
    void *codegen_push[JANET_PUSH_COUNT];
    void *codegen_string;
    void *codegen_array_push;
    void *codegen_new_fiber;
    void *codegen_compare;
    void *codegen_collect;
    void *codegen_find_get;
    void *codegen_find_in;
    void *codegen_find_index;
    void *codegen_find_put;
    void *codegen_grow_array;
    void *codegen_grow_table;
    void *codegen_find_next;
    void *codegen_enter_fiber;
    void *codegen_leave_fiber;
    void *codegen_finish_fiber;
    void *codegen_length;
    void *codegen_tuple;
    void *codegen_array;
    void *codegen_hash;
    void *codegen_sample;
    JanetReturnAddress codegen_returns[JANET_RETURN_ADDRESSES];

    /* Random number generator */
    JanetRNG rng;

    /* Traversal pointers */
    JanetTraversalNode *traversal;
    JanetTraversalNode *traversal_top;
    JanetTraversalNode *traversal_base;

    /* Thread safe strerror error buffer - for janet_strerror */
#ifndef JANET_WINDOWS
    char strerror_buf[256];
#endif

    /* Event loop and scheduler globals */
#ifdef JANET_EV
    size_t tq_count;
    size_t tq_capacity;
    JanetQueue spawn;
    JanetTimeout *tq;
    JanetRNG ev_rng;
    volatile JanetAtomicInt listener_count; /* used in signal handler, must be volatile */
    JanetTable threaded_abstracts; /* All abstract types that can be shared between threads (used in this thread) */
    JanetTable active_tasks; /* All possibly live task fibers - used just for tracking */
    JanetTable signal_handlers;
#ifdef JANET_WINDOWS
    void **iocp;
    void *connect_ex; /* MSWsock extension if available */
    int connect_ex_loaded;
#elif defined(JANET_EV_EPOLL)
    pthread_attr_t new_thread_attr;
    JanetHandle selfpipe[2];
    int epoll;
    int timerfd;
    int timer_enabled;
#elif defined(JANET_EV_KQUEUE)
    pthread_attr_t new_thread_attr;
    JanetHandle selfpipe[2];
    int kq;
    int timer;
    int timer_enabled;
#else
    JanetStream **streams;
    size_t stream_count;
    size_t stream_capacity;
    pthread_attr_t new_thread_attr;
    JanetHandle selfpipe[2];
    struct pollfd *fds;
#endif
#endif

};

extern JANET_THREAD_LOCAL JanetVM janet_vm;

#ifdef JANET_NET
void janet_net_init(void);
void janet_net_deinit(void);
#endif

#ifdef JANET_EV
void janet_ev_init(void);
void janet_ev_deinit(void);
#endif

#endif /* JANET_STATE_H_defined */
