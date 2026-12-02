#ifndef LANGUAGESERVER_TREE_SITTER_ALLOC_H
#define LANGUAGESERVER_TREE_SITTER_ALLOC_H

#ifndef STRICT_R_HEADERS
#define STRICT_R_HEADERS
#endif
#include <R_ext/RS.h>

/* Use the checked R heap for both the parser and its external scanner. */
#define ts_malloc(size) R_chk_calloc(1, (size))
#define ts_calloc R_chk_calloc
#define ts_realloc R_chk_realloc
#define ts_free R_chk_free

#endif
