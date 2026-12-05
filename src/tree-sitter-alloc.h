#ifndef LANGUAGESERVER_TREE_SITTER_ALLOC_H
#define LANGUAGESERVER_TREE_SITTER_ALLOC_H

#include "tree-sitter-arena.h"

/* Ordinary document trees use R's checked allocation. Batch index trees
 * use the calling lane's bounded native arena, including scanner state. */
#define ts_malloc(size) ls_tree_calloc(1, (size))
#define ts_calloc ls_tree_calloc
#define ts_realloc ls_tree_realloc
#define ts_free ls_tree_free

#endif
