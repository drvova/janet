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

#ifndef JANET_GC_H
#define JANET_GC_H

#ifndef JANET_AMALG
#include "features.h"
#include <janet.h>
#endif

/* The metadata header associated with an allocated block of memory */
#define janet_gc_header(mem) ((JanetGCObject *)(mem))

#define JANET_MEM_TYPEBITS 0xFF
#define JANET_MEM_REACHABLE 0x100
#define JANET_MEM_DISABLED 0x200

/* Small blocks are carved from chunks, which are owned by one VM. The size class is
 * the block size in units of JANET_GC_POOL_UNIT, and is kept in bits 10 to 13 of the flags
 * for the lifetime of a block. Flags that are specific to a type start at bit 16.
 * Class 0 means the block was allocated with janet_malloc. */
#define JANET_MEM_CLASS_SHIFT 10
#define JANET_MEM_CLASSBITS 0x3C00
#define JANET_GC_POOL_UNIT 16
#define janet_gc_class(m) ((uint32_t)(janet_gc_header(m)->flags & JANET_MEM_CLASSBITS) >> JANET_MEM_CLASS_SHIFT)

/* Set for arrays, tables and function environments whose contents are in a chunk as well */
#define JANET_MEM_POOLED_VALUES 0x4000

/* Set for tables and function definitions of the core library until they change */
#define JANET_MEM_UNCHANGED 0x8000

/* Tables that are not garbage collected. The memory of the first kind is scratch memory. The
 * second kind can outlive the chunks of the garbage collector, and only uses janet_malloc. */
#define JANET_TABLE_FLAG_STACK 0x10000
#define JANET_TABLE_FLAG_RAW 0x20000

/* AddressSanitizer can only check blocks that are allocated one by one. */
#ifndef JANET_NO_GC_POOL
#if defined(__SANITIZE_ADDRESS__)
#define JANET_NO_GC_POOL
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define JANET_NO_GC_POOL
#endif
#endif
#endif

/* Largest block that is carved from a chunk */
#ifdef JANET_NO_GC_POOL
#define JANET_GC_POOL_MAX 0
#else
#define JANET_GC_POOL_MAX ((JANET_GC_POOL_CLASSES - 1) * JANET_GC_POOL_UNIT)
#endif

#define janet_gc_settype(m, t) ((janet_gc_header(m)->flags |= (0xFF & (t))))
#define janet_gc_type(m) (janet_gc_header(m)->flags & 0xFF)

#define janet_gc_mark(m) (janet_gc_header(m)->flags |= JANET_MEM_REACHABLE)
#define janet_gc_reachable(m) (janet_gc_header(m)->flags & JANET_MEM_REACHABLE)

/* Memory types for the GC. Different from JanetType to include funcenv and funcdef. */
enum JanetMemoryType {
    JANET_MEMORY_NONE,
    JANET_MEMORY_STRING,
    JANET_MEMORY_SYMBOL,
    JANET_MEMORY_ARRAY,
    JANET_MEMORY_TUPLE,
    JANET_MEMORY_TABLE,
    JANET_MEMORY_STRUCT,
    JANET_MEMORY_FIBER,
    JANET_MEMORY_BUFFER,
    JANET_MEMORY_FUNCTION,
    JANET_MEMORY_ABSTRACT,
    JANET_MEMORY_FUNCENV,
    JANET_MEMORY_FUNCDEF,
    JANET_MEMORY_THREADED_ABSTRACT,
    JANET_MEMORY_TABLE_WEAKK,
    JANET_MEMORY_TABLE_WEAKV,
    JANET_MEMORY_TABLE_WEAKKV,
    JANET_MEMORY_ARRAY_WEAK
};

/* Set in the gc flags of a funcdef whose arrays are all in one block, which starts with constants */
#define JANET_FUNCDEF_GCFLAG_ONE_BLOCK (1 << 17)

/* To allocate collectable memory, one must call janet_alloc, initialize the memory,
 * and then call when janet_enablegc when it is initialized and reachable by the gc (on the JANET stack) */
void *janet_gcalloc(enum JanetMemoryType type, size_t size);

/* Values in chunks follow a header, whose flags have the size class like those of objects.
 * The other bits tell if other code has replaced the values. */
typedef struct {
    int32_t flags;
    int32_t unused;
    Janet values[];
} JanetGCValues;

#define JANET_GC_VALUES_MARK 0x56A100FF

/* Memory for the values of an array or function environment, or the pairs of a table. Small
 * contents are in a chunk, which the flags of the owner remember, so only use these functions
 * for them. The functions that allocate return NULL if there is no memory, and then change
 * nothing. */
void *janet_gcalloc_values(JanetGCObject *owner, size_t item_size, int32_t count);
Janet *janet_gcrealloc_values(JanetGCObject *owner, Janet *values, int32_t old_count, int32_t count);
void janet_gcfree_values(JanetGCObject *owner, void *values);

/* The usual capacity of a new fiber */
#define JANET_GC_STACK_CAPACITY 64
/* Allocate the stack of a fiber, which belongs to it like memory from janet_malloc. Returns
 * NULL if there is no memory. */
Janet *janet_gcalloc_stack(int32_t capacity);

/* Never free what was allocated since previous was the first of janet_vm.blocks, and
 * previous_abstract of janet_vm.abstract_blocks, and skip it in each collection. That needs
 * no check when marking, as these blocks stay marked as reachable. They can only refer to
 * each other, to roots, and to symbols and keywords of any age.
 *
 * Blocks of a type that can change without notice are not permanent, but are always marked.
 * Tables and function definitions are as well from their first change on, so call
 * janet_gc_change before one can refer to something else. */
void janet_gc_make_permanent(const void *previous, const void *previous_abstract);
void janet_gc_change_block(JanetGCObject *mem);
#define janet_gc_change(m) do { \
        if (janet_gc_header(m)->flags & JANET_MEM_UNCHANGED) janet_gc_change_block(janet_gc_header(m)); \
    } while (0)

/* Recompute allocation threshold for next collection */
void janet_gc_update_threshold(void);

#endif
