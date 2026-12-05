#ifndef LANGUAGESERVER_TREE_SITTER_ARENA_H
#define LANGUAGESERVER_TREE_SITTER_ARENA_H

#include <setjmp.h>
#include <stddef.h>

/* Only a temporary disk scan owns an arena. A parse that exceeds its arena
 * declines the fast path; no native objects outlive the scan. */
typedef struct LSBlock LSBlock;
enum { LS_ARENA_BINS = 21 };

typedef struct {
    LSBlock *available[LS_ARENA_BINS];
    char *data;
    size_t used;
    size_t capacity;
    jmp_buf exhausted;
} LSTreeArena;

void ls_tree_use_arena(LSTreeArena *arena);
void *ls_tree_calloc(size_t count, size_t size);
void *ls_tree_realloc(void *ptr, size_t size);
void ls_tree_free(void *ptr);

#endif
