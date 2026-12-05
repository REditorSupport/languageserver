#define STRICT_R_HEADERS
#include <R_ext/RS.h>
#include <stdint.h>
#include <string.h>
#include "tree-sitter-arena.h"

/* R's supported native toolchains supply thread-local storage. The serial
 * wasm build enters and leaves the same bounded allocator on one thread. */
#if defined(__wasm__) || defined(LS_SERIAL_INDEX)
static LSTreeArena *active;
#elif defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L
static _Thread_local LSTreeArena *active;
#else
static __thread LSTreeArena *active;
#endif

void ls_tree_use_arena(LSTreeArena *arena) {
    active = arena;
}

struct LSBlock {
    size_t bin;
    LSBlock *next;
};

static void *arena_alloc(size_t bytes) {
    /* Parser stacks and subtrees repeatedly release small allocations. Reuse
     * those blocks within a lane to bound scratch by live working data. */
    size_t bin = 0, capacity = 16;
    while (capacity < bytes && bin + 1 < LS_ARENA_BINS) {
        capacity *= 2;
        bin++;
    }
    if (capacity < bytes) longjmp(active->exhausted, 1);
    LSBlock *block = active->available[bin];
    if (block) {
        active->available[bin] = block->next;
        return block + 1;
    }
    union Align { void *pointer; double number; uint64_t integer; };
    struct Padded { char byte; union Align field; };
    const size_t alignment = offsetof(struct Padded, field);
    size_t left = active->capacity - active->used;
    if (left < sizeof(LSBlock) + alignment || capacity > left - sizeof(LSBlock) - alignment)
        longjmp(active->exhausted, 1);
    uintptr_t addr = (uintptr_t)(active->data + active->used + sizeof(LSBlock));
    size_t padding = (alignment - addr % alignment) % alignment;
    block = (LSBlock *)(active->data + active->used + padding);
    block->bin = bin;
    active->used += sizeof(LSBlock) + padding + capacity;
    return block + 1;
}

void *ls_tree_calloc(size_t count, size_t size) {
    if (!active) return R_chk_calloc(count, size);
    if (size && count > SIZE_MAX / size) longjmp(active->exhausted, 1);
    size_t n = count * size;
    return memset(arena_alloc(n), 0, n);
}

void *ls_tree_realloc(void *ptr, size_t size) {
    if (!active) return R_chk_realloc(ptr, size);
    size_t old = ptr ? (size_t)16 << (((LSBlock *)ptr)[-1].bin) : 0;
    if (ptr && old >= size) return ptr;
    void *out = arena_alloc(size);
    if (ptr) {
        memcpy(out, ptr, old);
        ls_tree_free(ptr);
    }
    return out;
}

void ls_tree_free(void *ptr) {
    if (!active) {
        R_chk_free(ptr);
    } else if (ptr) {
        LSBlock *block = (LSBlock *)ptr - 1;
        block->next = active->available[block->bin];
        active->available[block->bin] = block;
    }
}
