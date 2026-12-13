#include "document-tree.h"
#include "syntax-query.h"
#include <tree_sitter/api.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <time.h>
#endif

const TSLanguage *tree_sitter_r(void);

/* Tree-sitter exposes numeric symbols and field IDs for each language. The
 * foreground document owns this small dispatch table for structural queries. */
typedef struct {
    uint32_t count;
    TSFieldId parameters, arguments, open, close, lhs, rhs, op;
    unsigned char kind[];
} OutlineGrammar;

typedef struct {
    TSParser *parser;
    TSTree *tree;
    bool dirty;
    uint32_t byte_limit;
    int budget_ms;
    char *text;
    uint32_t length;
    size_t text_capacity;
    uint32_t *line_starts;
    uint32_t line_count;
    size_t line_capacity;
    OutlineGrammar *outline_grammar;
    uint32_t unit_row;
    int *unit_blocks;
} DocumentTree;

static SEXP document_tag(void) {
    return Rf_install("languageserver_document_tree");
}

static DocumentTree *get_document(SEXP ptr) {
    if (TYPEOF(ptr) != EXTPTRSXP || R_ExternalPtrTag(ptr) != document_tag())
        return NULL;
    return R_ExternalPtrAddr(ptr);
}

static void destroy_document(SEXP ptr) {
    DocumentTree *doc = R_ExternalPtrAddr(ptr);
    if (!doc) return;
    ts_tree_delete(doc->tree);
    ts_parser_delete(doc->parser);
    free(doc->text);
    free(doc->line_starts);
    free(doc->outline_grammar);
    free(doc->unit_blocks);
    free(doc);
    R_ClearExternalPtr(ptr);
    R_SetExternalPtrProtected(ptr, R_NilValue);
}

SEXP ls_tree_release(SEXP ptr) {
    if (get_document(ptr)) destroy_document(ptr);
    return R_NilValue;
}

SEXP ls_tree_declined(SEXP ptr) {
    DocumentTree *doc = get_document(ptr);
    return Rf_ScalarLogical(doc && !doc->dirty && !doc->tree);
}

SEXP ls_tree_ready(SEXP ptr) {
    DocumentTree *doc = get_document(ptr);
    return Rf_ScalarLogical(doc && !doc->dirty && doc->tree);
}

static const char *utf8_text(SEXP value) {
    if (TYPEOF(value) != STRSXP || XLENGTH(value) != 1) return NULL;
    SEXP string = STRING_ELT(value, 0);
    if (string == NA_STRING || Rf_getCharCE(string) == CE_BYTES) return NULL;
    return Rf_translateCharUTF8(string);
}

static uint32_t count_newlines(const char *text, size_t length) {
    uint32_t rows = 0;
    for (size_t i = 0; i < length; i++) rows += text[i] == '\n';
    return rows;
}

static void *reserve(void *buffer, size_t *capacity, size_t count, size_t width) {
    if (count <= *capacity) return buffer;
    size_t limit = SIZE_MAX / width;
    if (count > limit) return NULL;
    size_t extra = count / 4 + 8;
    size_t next = limit - count >= extra ? count + extra : count;
    void *result = realloc(buffer, next * width);
    if (result) *capacity = next;
    return result;
}

static SEXP new_document(SEXP text, uint32_t byte_limit, int budget_ms) {
    const char *input = utf8_text(text);
    if (!input) return R_NilValue;
    size_t length = strlen(input);
    if (length > byte_limit) return R_NilValue;
    SEXP ptr = PROTECT(R_MakeExternalPtr(NULL, document_tag(), R_NilValue));
    R_RegisterCFinalizerEx(ptr, destroy_document, TRUE);
    DocumentTree *doc = calloc(1, sizeof(*doc));
    if (!doc) {
        UNPROTECT(1);
        return R_NilValue;
    }
    R_SetExternalPtrAddr(ptr, doc);
    doc->byte_limit = byte_limit;
    doc->budget_ms = budget_ms;
    doc->length = (uint32_t) length;
    doc->line_count = 1 + count_newlines(input, length);
    doc->text = reserve(NULL, &doc->text_capacity, length + 1, 1);
    doc->line_starts = reserve(NULL, &doc->line_capacity, doc->line_count, sizeof(uint32_t));
    if (!doc->text || !doc->line_starts) {
        destroy_document(ptr);
        UNPROTECT(1);
        return R_NilValue;
    }
    memcpy(doc->text, input, length + 1);
    uint32_t row = 0;
    doc->line_starts[0] = 0;
    for (uint32_t i = 0; i < length; i++)
        if (input[i] == '\n') doc->line_starts[++row] = i + 1;
    doc->dirty = true;
    UNPROTECT(1);
    return ptr;
}

SEXP ls_tree_new(SEXP text) {
    return new_document(text, INT_MAX, -1);
}

SEXP ls_tree_new_bounded(SEXP text, SEXP bytes, SEXP milliseconds) {
    int limit = Rf_asInteger(bytes), budget = Rf_asInteger(milliseconds);
    if (limit <= 0 || budget < 0) return R_NilValue;
    return new_document(text, (uint32_t) limit, budget);
}

static uint32_t line_end(const DocumentTree *doc, uint32_t row) {
    return row + 1 < doc->line_count ? doc->line_starts[row + 1] - 1 : doc->length;
}

/* A byte column cannot split an encoded code point, even if the row exists. */
static bool read_point(const DocumentTree *doc, SEXP value, TSPoint *point, uint32_t *byte) {
    if (TYPEOF(value) != INTSXP || XLENGTH(value) != 2) return false;
    int row = INTEGER(value)[0], column = INTEGER(value)[1];
    if (row < 0 || (uint32_t) row >= doc->line_count || column < 0) return false;
    uint32_t start = doc->line_starts[row];
    if ((uint32_t) column > line_end(doc, (uint32_t) row) - start) return false;
    *byte = start + (uint32_t) column;
    if (*byte < doc->length && ((unsigned char) doc->text[*byte] & 0xc0) == 0x80) return false;
    *point = (TSPoint){(uint32_t) row, (uint32_t) column};
    return true;
}

/* Map an edited document point to the query VM's chunk-local UTF-8 offset
 * using the same line-start table maintained by incremental edits. */
SEXP ls_tree_byte_offset(SEXP ptr, SEXP value) {
    DocumentTree *doc = get_document(ptr);
    TSPoint point;
    uint32_t byte;
    if (!doc || !read_point(doc, value, &point, &byte)) return R_NilValue;
    return Rf_ScalarInteger((int) byte);
}

SEXP ls_tree_edit(SEXP ptr, SEXP from, SEXP to, SEXP replacement) {
    DocumentTree *doc = get_document(ptr);
    TSInputEdit edit;
    if (!doc || !read_point(doc, from, &edit.start_point, &edit.start_byte) ||
            !read_point(doc, to, &edit.old_end_point, &edit.old_end_byte) ||
            edit.old_end_byte < edit.start_byte) return Rf_ScalarLogical(FALSE);
    const char *insert = utf8_text(replacement);
    if (!insert) return Rf_ScalarLogical(FALSE);
    size_t inserted = strlen(insert);
    uint32_t removed = edit.old_end_byte - edit.start_byte;
    if (inserted > INT_MAX - (doc->length - removed)) return Rf_ScalarLogical(FALSE);
    if (inserted == removed && memcmp(doc->text + edit.start_byte, insert, inserted) == 0)
        return Rf_ScalarLogical(TRUE);

    uint32_t new_length = doc->length - removed + (uint32_t) inserted;
    if (new_length > doc->byte_limit) return Rf_ScalarLogical(FALSE);
    uint32_t added_rows = count_newlines(insert, inserted);
    uint32_t removed_rows = edit.old_end_point.row - edit.start_point.row;
    uint32_t new_count = doc->line_count - removed_rows + added_rows;
    char *text = reserve(doc->text, &doc->text_capacity, (size_t) new_length + 1, 1);
    if (!text) return Rf_ScalarLogical(FALSE);
    doc->text = text;
    uint32_t *starts = reserve(doc->line_starts, &doc->line_capacity, new_count, sizeof(uint32_t));
    if (!starts) return Rf_ScalarLogical(FALSE);
    doc->line_starts = starts;

    /* Keep all unchanged prefix rows. Shift the suffix and record just the new lines. */
    uint32_t new_last = edit.start_point.row + added_rows;
    uint32_t suffix = doc->line_count - edit.old_end_point.row - 1;
    memmove(starts + new_last + 1, starts + edit.old_end_point.row + 1, suffix * sizeof(*starts));
    for (uint32_t i = new_last + 1; i < new_count; i++)
        starts[i] = starts[i] - removed + (uint32_t) inserted;
    uint32_t row = edit.start_point.row;
    for (uint32_t i = 0; i < inserted; i++)
        if (insert[i] == '\n') starts[++row] = edit.start_byte + i + 1;

    edit.new_end_byte = edit.start_byte + (uint32_t) inserted;
    edit.new_end_point = (TSPoint){new_last, edit.new_end_byte - starts[new_last]};
    memmove(text + edit.new_end_byte, text + edit.old_end_byte, doc->length - edit.old_end_byte + 1);
    memcpy(text + edit.start_byte, insert, inserted);
    doc->length = new_length;
    doc->line_count = new_count;
    if (doc->tree) ts_tree_edit(doc->tree, &edit);
    if (doc->unit_blocks && doc->unit_row >= edit.start_point.row) {
        if (doc->unit_row > edit.old_end_point.row) {
            doc->unit_row = new_last + (doc->unit_row - edit.old_end_point.row);
        } else {
            free(doc->unit_blocks);
            doc->unit_blocks = NULL;
        }
    }
    R_SetExternalPtrProtected(ptr, R_NilValue);
    doc->dirty = true;
    return Rf_ScalarLogical(TRUE);
}

typedef struct {
    DocumentTree *doc;
    double deadline;
    bool expired;
    uint32_t supplied_end;
} ParseBudget;

static double monotonic_ms(void) {
#ifdef _WIN32
    return (double) GetTickCount64();
#else
    struct timespec t;
    if (clock_gettime(CLOCK_MONOTONIC, &t) != 0) return -1;
    return 1000.0 * t.tv_sec + t.tv_nsec / 1000000.0;
#endif
}

static bool budget_expired(ParseBudget *budget) {
    double now = monotonic_ms();
    if (now < 0 || now >= budget->deadline) budget->expired = true;
    return budget->expired;
}

static bool stop_parse(TSParseState *state) {
    return budget_expired(state->payload);
}

static const char *read_chunk(void *payload, uint32_t byte, TSPoint point, uint32_t *size) {
    (void) point;
    ParseBudget *budget = payload;
    *size = 0;
    /* The lexer can reread bytes it has already seen to decode UTF-8. After
     * cancellation stop extending the input, but keep those bytes available. */
    uint32_t end = budget_expired(budget) ? budget->supplied_end : budget->doc->length;
    if (byte >= end) return "";
    uint32_t remaining = end - byte;
    *size = remaining < 16384 ? remaining : 16384;
    if (byte + *size > budget->supplied_end) budget->supplied_end = byte + *size;
    return budget->doc->text + byte;
}

static TSTree *current_tree(DocumentTree *doc) {
    if (!doc->dirty) return doc->tree;
    if (!doc->parser) {
        doc->parser = ts_parser_new();
        if (!ts_parser_set_language(doc->parser, tree_sitter_r())) return NULL;
    }
    TSTree *tree;
    if (doc->budget_ms < 0) {
        tree = ts_parser_parse_string(doc->parser, doc->tree, doc->text, doc->length);
    } else {
        ParseBudget budget = {.doc = doc, .deadline = monotonic_ms() + doc->budget_ms};
        TSInput input = {.payload = &budget, .read = read_chunk, .encoding = TSInputEncodingUTF8};
        TSParseOptions options = {.payload = &budget, .progress_callback = stop_parse};
        tree = ts_parser_parse_with_options(doc->parser, doc->tree, input, options);
        if (budget.expired) {
            /* A deadline during an input read can look like EOF to the lexer. */
            ts_tree_delete(tree);
            tree = NULL;
            ts_parser_reset(doc->parser);
        }
    }
    /* A declined parse has no current tree. Retry only after a real edit. */
    ts_tree_delete(doc->tree);
    doc->tree = tree;
    doc->dirty = false;
    return tree;
}

/* Build an immutable snapshot from the retained current tree. No CST rows
 * cross the R boundary. The result owns its source, independently of edits. */
SEXP ls_query_snapshot_tree(SEXP handle) {
    DocumentTree *doc = get_document(handle);
    if (!doc) return Rf_mkString("tree unavailable");
    SEXP cached = R_ExternalPtrProtected(handle);
    if (cached != R_NilValue) return cached;
    SEXP snapshot = PROTECT(query_snapshot_from_ts(current_tree(doc), doc->text, doc->length));
    SEXP index = PROTECT(query_get_snapshot(snapshot) ? ls_query_index(snapshot) : snapshot);
    R_SetExternalPtrProtected(handle, index);
    UNPROTECT(2);
    return index;
}


typedef struct {
    TSNode statement;
    TSNode parent;
    TSNode grandparent;
    TSNode lhs;
    TSNode op;
    TSNode rhs;
} Accessor;

/* Walk only the path at the byte just before the cursor. An outer access can
 * have a complex receiver, while the cursor is still inside a simple inner one. */
static bool accessor_at(const DocumentTree *doc, TSTree *tree, uint32_t byte, Accessor *access) {
    TSTreeCursor cursor = ts_tree_cursor_new(ts_tree_root_node(tree));
    TSNode parent = {0}, grandparent = {0};
    bool found = false;
    do {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        if (ts_node_start_byte(node) > byte || ts_node_end_byte(node) <= byte) break;
        if (ts_node_is_error(node)) {
            found = false;
            break;
        }
        const char *type = ts_node_type(node);
        if (strcmp(type, "namespace_operator") == 0 || strcmp(type, "extract_operator") == 0) {
            TSNode lhs = ts_node_child_by_field_name(node, "lhs", 3);
            TSNode op = ts_node_child_by_field_name(node, "operator", 8);
            TSNode rhs = ts_node_child_by_field_name(node, "rhs", 3);
            /* Quoted names and compound receivers go through the full provider. */
            found = !ts_node_has_error(node) && !ts_node_is_null(lhs) && !ts_node_is_null(op) &&
                strcmp(ts_node_type(lhs), "identifier") == 0 && doc->text[ts_node_start_byte(lhs)] != '`' &&
                (ts_node_is_null(rhs) || (strcmp(ts_node_type(rhs), "identifier") == 0 &&
                        doc->text[ts_node_start_byte(rhs)] != '`')) &&
                ts_node_start_point(lhs).row == ts_node_end_point(ts_node_is_null(rhs) ? op : rhs).row;
            if (found) *access = (Accessor){node, parent, grandparent, lhs, op, rhs};
        }
        grandparent = parent;
        parent = node;
    } while (ts_tree_cursor_goto_first_child_for_byte(&cursor, byte) >= 0);
    ts_tree_cursor_delete(&cursor);
    return found;
}

static bool blank(char c) {
    return c == ' ' || c == '\t' || c == '\r';
}

/* A dangling extract operator can absorb the hidden newline after '$' or '@'.
 * Use the extent of its visible tokens to check the physical statement line. */
static bool whole_line(const DocumentTree *doc, const Accessor *access) {
    uint32_t row = ts_node_start_point(access->lhs).row;
    TSNode last = ts_node_is_null(access->rhs) ? access->op : access->rhs;
    for (uint32_t i = doc->line_starts[row]; i < ts_node_start_byte(access->lhs); i++)
        if (!blank(doc->text[i])) return false;
    for (uint32_t i = ts_node_end_byte(last); i < line_end(doc, row); i++)
        if (!blank(doc->text[i])) return false;
    return true;
}

static SEXP substring_utf8(const DocumentTree *doc, uint32_t start, uint32_t end) {
    return Rf_ScalarString(Rf_mkCharLenCE(doc->text + start, (int)(end - start), CE_UTF8));
}

static int codepoints(const char *text, uint32_t start, uint32_t end) {
    int length = 0;
    for (uint32_t i = start; i < end; i++)
        if (((unsigned char) text[i] & 0xc0) != 0x80) length++;
    return length;
}

SEXP ls_tree_cursor(SEXP ptr, SEXP position) {
    DocumentTree *doc = get_document(ptr);
    TSPoint point;
    uint32_t at;
    if (!doc || !read_point(doc, position, &point, &at) || !point.column) return R_NilValue;
    uint32_t probe = at;
    uint32_t start = doc->line_starts[point.row];
    while (probe > start && blank(doc->text[probe - 1])) --probe;
    if (probe == start) return R_NilValue;
    TSTree *tree = current_tree(doc);
    Accessor access;
    if (!tree || !accessor_at(doc, tree, probe - 1, &access) ||
            point.row != ts_node_start_point(access.lhs).row || at < ts_node_end_byte(access.op))
        return R_NilValue;
    bool has_rhs = !ts_node_is_null(access.rhs);
    if (has_rhs && at > ts_node_end_byte(access.rhs)) return R_NilValue;
    uint32_t prefix = has_rhs ? ts_node_start_byte(access.rhs) : at;
    bool in_name = has_rhs && at >= prefix;
    if (!in_name) prefix = at;
    bool member = doc->text[ts_node_start_byte(access.op)] != ':';
    const char *common[] = {"receiver", "operator", "prefix", "standalone", ""};
    const char *with_range[] = {"receiver", "operator", "prefix", "standalone",
        "operator_col", "name_start", "name_end", ""};
    SEXP result = PROTECT(Rf_mkNamed(VECSXP, member ? with_range : common));
    SET_VECTOR_ELT(result, 0, substring_utf8(doc, ts_node_start_byte(access.lhs), ts_node_end_byte(access.lhs)));
    SET_VECTOR_ELT(result, 1, substring_utf8(doc, ts_node_start_byte(access.op), ts_node_end_byte(access.op)));
    SET_VECTOR_ELT(result, 2, substring_utf8(doc, prefix, at));
    bool standalone = !ts_node_has_error(ts_tree_root_node(tree)) &&
        !ts_node_is_null(access.parent) && strcmp(ts_node_type(access.parent), "program") == 0 &&
        whole_line(doc, &access);
    SET_VECTOR_ELT(result, 3, Rf_ScalarLogical(standalone));
    if (member) {
        uint32_t operator_byte = ts_node_start_byte(access.op);
        int operator_col = codepoints(doc->text, start, operator_byte);
        int name_start = operator_col + codepoints(doc->text, operator_byte, prefix);
        int name_end = in_name ? name_start + codepoints(doc->text, prefix, ts_node_end_byte(access.rhs)) : name_start;
        SET_VECTOR_ELT(result, 4, Rf_ScalarInteger(operator_col));
        SET_VECTOR_ELT(result, 5, Rf_ScalarInteger(name_start));
        SET_VECTOR_ELT(result, 6, Rf_ScalarInteger(name_end));
    }
    UNPROTECT(1);
    return result;
}

/* A single complete read on its own line. Return the unquoted name span to
 * R in code points, matching the columns in the accepted R syntax index. */
SEXP ls_tree_read_name(SEXP ptr, SEXP row) {
    DocumentTree *doc = get_document(ptr);
    if (!doc || TYPEOF(row) != INTSXP || XLENGTH(row) != 1) return R_NilValue;
    int index = INTEGER(row)[0];
    if (index < 0 || (uint32_t)index >= doc->line_count) return R_NilValue;
    uint32_t start = doc->line_starts[index], end = line_end(doc, index);
    while (end > start && blank(doc->text[end - 1])) --end;
    if (end == start) return R_NilValue;
    TSTree *tree = current_tree(doc);
    Accessor access;
    if (!tree || ts_node_has_error(ts_tree_root_node(tree)) ||
            !accessor_at(doc, tree, end - 1, &access) || ts_node_is_null(access.rhs) ||
            ts_node_end_byte(access.rhs) != end ||
            ts_node_is_null(access.parent)) return R_NilValue;
    TSNode statement = access.statement, parent = access.parent;
    bool assigned = strcmp(ts_node_type(parent), "binary_operator") == 0;
    if (assigned) {
        TSNode lhs = ts_node_child_by_field_name(parent, "lhs", 3);
        TSNode op = ts_node_child_by_field_name(parent, "operator", 8);
        TSNode rhs = ts_node_child_by_field_name(parent, "rhs", 3);
        if (ts_node_is_null(lhs) || strcmp(ts_node_type(lhs), "identifier") ||
                ts_node_is_null(op) || (strcmp(ts_node_type(op), "<-") && strcmp(ts_node_type(op), "=")) ||
                !ts_node_eq(rhs, statement)) return R_NilValue;
        statement = parent;
        parent = access.grandparent;
        if (ts_node_is_null(parent)) return R_NilValue;
    }
    const char *owner = ts_node_type(parent);
    if (strcmp(owner, "program") && strcmp(owner, "braced_expression")) return R_NilValue;
    if (ts_node_start_point(statement).row != (uint32_t)index || ts_node_end_byte(statement) != end)
        return R_NilValue;
    for (uint32_t i = start; i < ts_node_start_byte(statement); i++)
        if (!blank(doc->text[i])) return R_NilValue;
    uint32_t name = ts_node_start_byte(access.rhs);
    SEXP span = PROTECT(Rf_allocVector(INTSXP, 3));
    INTEGER(span)[0] = codepoints(doc->text, start, name);
    INTEGER(span)[1] = INTEGER(span)[0] + codepoints(doc->text, name, end);
    INTEGER(span)[2] = !assigned;
    UNPROTECT(1);
    return span;
}

/* Report the complete current literal or comment starting at this point. A
 * digit or '#' inside a quoted/multiline string is not a candidate leaf. */
SEXP ls_tree_plain_token(SEXP ptr, SEXP position) {
    DocumentTree *doc = get_document(ptr);
    TSPoint point;
    uint32_t at;
    if (!doc || !read_point(doc, position, &point, &at) || at >= line_end(doc, point.row))
        return R_NilValue;
    TSTree *tree = current_tree(doc);
    if (!tree) return R_NilValue;
    TSNode root = ts_tree_root_node(tree);
    if (ts_node_has_error(root)) return R_NilValue;
    TSNode node = ts_node_named_descendant_for_byte_range(root, at, at + 1);
    if (ts_node_is_null(node) || ts_node_start_byte(node) != at ||
            ts_node_end_point(node).row != point.row) return R_NilValue;
    const char *kind = ts_node_type(node);
    if (strcmp(kind, "float") && strcmp(kind, "comment")) return R_NilValue;
    return substring_utf8(doc, at, ts_node_end_byte(node));
}

SEXP ls_tree_gap(SEXP ptr, SEXP row) {
    DocumentTree *doc = get_document(ptr);
    if (!doc || TYPEOF(row) != INTSXP || XLENGTH(row) != 1) return R_NilValue;
    int index = INTEGER(row)[0];
    if (index < 0 || (uint32_t) index >= doc->line_count) return R_NilValue;
    uint32_t start = doc->line_starts[index], end = line_end(doc, index);
    while (end > start && blank(doc->text[end - 1])) --end;
    if (end == start || !strchr(":$@", doc->text[end - 1])) return R_NilValue;
    TSTree *tree = current_tree(doc);
    Accessor access;
    if (!tree || ts_node_has_error(ts_tree_root_node(tree)) ||
            !accessor_at(doc, tree, end - 1, &access) || !ts_node_is_null(access.rhs) ||
            ts_node_is_null(access.parent) || !whole_line(doc, &access)) return R_NilValue;
    const char *owner = ts_node_type(access.parent);
    if (strcmp(owner, "program") && strcmp(owner, "braced_expression")) return R_NilValue;
    return Rf_mkString(owner);
}

/* Strings and numeric constants can have internal lexer nodes in tree-sitter.
 * R exposes each as one terminal, including quotation marks and suffixes. */
static bool selection_literal(const char *type) {
    return !strcmp(type, "string") || !strcmp(type, "integer") ||
        !strcmp(type, "complex") || !strcmp(type, "na");
}

static TSRange node_span(TSNode node) {
    return (TSRange){ts_node_start_point(node), ts_node_end_point(node),
        ts_node_start_byte(node), ts_node_end_byte(node)};
}

/* Leave the cursor on the terminal (or on the owner of an invisible ';'). */
static bool selection_token(const DocumentTree *doc, TSTreeCursor *cursor, TSNode root,
                            uint32_t byte, TSPoint point, TSRange *span, bool *semicolon) {
    ts_tree_cursor_reset(cursor, root);
    *semicolon = false;
    for (unsigned depth = 0; ; depth++) {
        TSNode node = ts_tree_cursor_current_node(cursor);
        if (ts_node_start_byte(node) > byte || ts_node_end_byte(node) <= byte) return false;
        const char *type = ts_node_type(node);
        /* Beyond this depth return the current enclosing range. Repeated
         * descent through a very deep tree must not monopolize a worker. */
        if (depth == 512) {
            *span = node_span(node);
            return true;
        }
        if (selection_literal(type) || (!ts_node_child_count(node) && !ts_node_is_error(node) && strcmp(type, "program"))) {
            *span = node_span(node);
            if (!strcmp(type, "]]")) {
                /* R has a separate terminal for each closing bracket. */
                span->start_byte = byte;
                span->end_byte = byte + 1;
                span->start_point = point;
                span->end_point = (TSPoint){point.row, point.column + 1};
            }
            return true;
        }
        if (ts_tree_cursor_goto_first_child_for_byte(cursor, byte) >= 0) {
            TSNode child = ts_tree_cursor_current_node(cursor);
            if (ts_node_start_byte(child) <= byte && byte < ts_node_end_byte(child)) continue;
            ts_tree_cursor_goto_parent(cursor);
        }
        if (doc->text[byte] != ';') return false;
        *semicolon = true;
        *span = (TSRange){point, (TSPoint){point.row, point.column + 1}, byte, byte + 1};
        return true;
    }
}

/* Preserve R's terminal + expr ranges for literals and identifiers. Names
 * serving as formal/argument labels or accessor keys are bare terminals. */
static bool selection_expr_wrapper(TSNode token, TSNode parent, const char *field) {
    const char *type = ts_node_type(token);
    if (!ts_node_is_named(token) || !strcmp(type, "comment") || !strcmp(type, "comma") ||
            !strcmp(type, "special")) return false;
    const char *owner = ts_node_type(parent);
    return strcmp(owner, "namespace_operator") &&
        !(field && (!strcmp(field, "variable") || !strcmp(field, "name") ||
                (!strcmp(owner, "extract_operator") && !strcmp(field, "rhs"))));
}

static bool selection_at(const DocumentTree *doc, TSTreeCursor *cursor, TSNode root,
                         uint32_t byte, TSPoint point, TSRange *span, bool *semicolon) {
    if (byte < doc->length && selection_token(doc, cursor, root, byte, point, span, semicolon)) {
        /* R gives a string priority when probing one character ahead. Just
         * before the parenthesis in f("x"), the accepted index selects f. */
        if (!point.column || span->start_byte != byte || span->end_byte != byte + 1 ||
                byte + 1 >= doc->length || !strchr("\"'rR", doc->text[byte + 1])) return true;
        TSRange following;
        bool separator;
        if (selection_token(doc, cursor, root, byte + 1, (TSPoint){point.row, point.column + 1},
                &following, &separator) && !strcmp(ts_node_type(ts_tree_cursor_current_node(cursor)), "string") &&
                following.start_byte == byte + 1 && selection_token(doc, cursor, root, byte - 1,
                (TSPoint){point.row, point.column - 1}, span, semicolon)) return true;
        return selection_token(doc, cursor, root, byte, point, span, semicolon);
    }
    /* At end of line or immediately before whitespace, try the left token. */
    return point.column && selection_token(doc, cursor, root, byte - 1,
        (TSPoint){point.row, point.column - 1}, span, semicolon);
}

/* Counts at byte-block boundaries include every scalar starting before
 * that boundary, including a scalar divided by the block boundary. The
 * queried TSPoint itself always starts on a character boundary. */
enum { UNIT_BLOCK_BYTES = 256 };
static void index_selection_line(DocumentTree *doc, uint32_t row) {
    if (doc->unit_blocks && doc->unit_row == row) return;
    uint32_t start = doc->line_starts[row], length = line_end(doc, row) - start;
    if (length < 4096 || length > 4 * 1024 * 1024) return;
    uint32_t blocks = length / UNIT_BLOCK_BYTES + 1;
    int *ranks = realloc(doc->unit_blocks, (size_t)blocks * sizeof(*ranks));
    if (!ranks) return;
    doc->unit_blocks = ranks;
    doc->unit_row = row;
    int units = 0;
    for (uint32_t b = 0; b < blocks; b++) {
        ranks[b] = units;
        uint32_t stop = (b + 1) * UNIT_BLOCK_BYTES;
        if (stop > length) stop = length;
        for (uint32_t i = b * UNIT_BLOCK_BYTES; i < stop; i++) {
            unsigned char ch = (unsigned char)doc->text[start + i];
            if ((ch & 0xc0) != 0x80) units += ch >= 0xf0 ? 2 : 1;
        }
    }
}

/* Endpoints are visited in source order, so a deeply nested expression
 * written on one line only needs one UTF-8 scan per set of endpoints. */
static void selection_endpoint(const DocumentTree *doc, TSPoint point, TSPoint *previous,
                               int *units, int *out) {
    if (point.row != previous->row) {
        previous->column = 0;
        *units = 0;
    }
    uint32_t line = doc->line_starts[point.row];
    uint32_t block = point.column / UNIT_BLOCK_BYTES;
    if (doc->unit_blocks && point.row == doc->unit_row && block * UNIT_BLOCK_BYTES > previous->column) {
        *units = doc->unit_blocks[block];
        previous->column = block * UNIT_BLOCK_BYTES;
    }
    for (uint32_t i = previous->column; i < point.column; i++) {
        unsigned char ch = (unsigned char)doc->text[line + i];
        if ((ch & 0xc0) != 0x80) *units += ch >= 0xf0 ? 2 : 1;
    }
    *previous = point;
    out[0] = (int)point.row;
    out[1] = *units;
}

/* A complete expression on its own line in a brace block cannot change the
 * extent of an enclosing function when both versions are ordinary reads. */
SEXP ls_tree_body_statement(SEXP ptr, SEXP row) {
    DocumentTree *doc = get_document(ptr);
    int r = Rf_asInteger(row);
    if (!doc || r < 0 || (uint32_t)r >= doc->line_count) return R_NilValue;
    uint32_t a = doc->line_starts[r], b = line_end(doc, r);
    while (a < b && blank(doc->text[a])) a++;
    while (b > a && blank(doc->text[b - 1])) b--;
    TSTree *tree = a < b ? current_tree(doc) : NULL;
    if (!tree) return R_NilValue;
    TSNode root = ts_tree_root_node(tree);
    if (ts_node_has_error(root)) return R_NilValue;
    TSNode node = ts_node_named_descendant_for_byte_range(root, a, b);
    if (ts_node_is_null(node) || ts_node_start_byte(node) != a || ts_node_end_byte(node) != b) return R_NilValue;
    TSNode parent = ts_node_parent(node);
    return Rf_ScalarLogical(!ts_node_is_null(parent) && !strcmp(ts_node_type(parent), "braced_expression"));
}

typedef enum {
    OUT_OTHER, OUT_PLAIN, OUT_PROGRAM, OUT_COMMENT, OUT_BRACES, OUT_GROUP, OUT_CONTROL, OUT_CALL,
    OUT_BINARY, OUT_ASSIGN, OUT_PARAMETERS, OUT_FUNCTION, OUT_IDENTIFIER,
    OUT_INTEGER, OUT_FLOAT, OUT_LOGICAL
} OutlineKind;

static OutlineKind classify_outline_symbol(const char *type) {
    if (!strcmp(type, "comment")) return OUT_COMMENT;
    if (!strcmp(type, "function_definition")) return OUT_FUNCTION;
    if (!strcmp(type, "parameters")) return OUT_PARAMETERS;
    if (!strcmp(type, "program")) return OUT_PROGRAM;
    if (!strcmp(type, "braced_expression")) return OUT_BRACES;
    if (!strcmp(type, "parenthesized_expression")) return OUT_GROUP;
    if (!strcmp(type, "call") || !strcmp(type, "subset") || !strcmp(type, "subset2")) return OUT_CALL;
    if (!strcmp(type, "if_statement") || !strcmp(type, "while_statement")) return OUT_CONTROL;
    if (!strcmp(type, "binary_operator")) return OUT_BINARY;
    if (!strcmp(type, "identifier")) return OUT_IDENTIFIER;
    if (!strcmp(type, "integer")) return OUT_INTEGER;
    if (!strcmp(type, "float")) return OUT_FLOAT;
    if (!strcmp(type, "true") || !strcmp(type, "false")) return OUT_LOGICAL;
    if (!strcmp(type, "<-")) return OUT_ASSIGN;
    if (!strcmp(type, "unary_operator") || !strcmp(type, "parameter") ||
            !strcmp(type, "function") || !strcmp(type, "L") ||
            (type[0] && !type[1] && strchr("(){}+-*/^", type[0]))) return OUT_PLAIN;
    return OUT_OTHER;
}

static const OutlineGrammar *outline_grammar(DocumentTree *doc, const TSLanguage *language) {
    if (doc->outline_grammar) return doc->outline_grammar;
    uint32_t count = ts_language_symbol_count(language);
    OutlineGrammar *grammar = malloc(sizeof(*grammar) + count);
    if (!grammar) return NULL;
    grammar->count = count;
    for (uint32_t i = 0; i < count; i++) {
        const char *type = ts_language_symbol_name(language, (TSSymbol)i);
        grammar->kind[i] = type ? classify_outline_symbol(type) : OUT_OTHER;
    }
    grammar->parameters = ts_language_field_id_for_name(language, "parameters", 10);
    grammar->arguments = ts_language_field_id_for_name(language, "arguments", 9);
    grammar->open = ts_language_field_id_for_name(language, "open", 4);
    grammar->close = ts_language_field_id_for_name(language, "close", 5);
    grammar->lhs = ts_language_field_id_for_name(language, "lhs", 3);
    grammar->rhs = ts_language_field_id_for_name(language, "rhs", 3);
    grammar->op = ts_language_field_id_for_name(language, "operator", 8);
    doc->outline_grammar = grammar;
    return grammar;
}

static inline OutlineKind outline_kind(const OutlineGrammar *grammar, TSNode node) {
    TSSymbol id = ts_node_symbol(node);
    return id < grammar->count ? (OutlineKind)grammar->kind[id] : OUT_OTHER;
}

/* R indexes a block by the first and last delimiter directly owned by an
 * expression. For headers belong to a separate forcond. */
static bool outline_delimiters(const OutlineGrammar *g, TSNode node, OutlineKind kind, TSNode *open, TSNode *close) {
    switch (kind) {
    case OUT_FUNCTION: node = ts_node_child_by_field_id(node, g->parameters); break;
    case OUT_CALL: node = ts_node_child_by_field_id(node, g->arguments); break;
    case OUT_BRACES: case OUT_GROUP: case OUT_CONTROL: break;
    default: return false;
    }
    if (ts_node_is_null(node)) return false;
    *open = ts_node_child_by_field_id(node, g->open);
    *close = ts_node_child_by_field_id(node, g->close);
    return !ts_node_is_null(*open) && !ts_node_is_null(*close) &&
        ts_node_start_point(*open).row < ts_node_start_point(*close).row;
}

/* Recognize the common intersection of the editor and R grammars. */
static bool outline_simple_node(const DocumentTree *doc, TSNode node, OutlineKind kind, unsigned depth) {
    switch (kind) {
    case OUT_PLAIN: case OUT_PROGRAM: case OUT_BRACES: case OUT_GROUP: case OUT_BINARY:
    case OUT_ASSIGN: case OUT_COMMENT: case OUT_LOGICAL:
        return true;
    case OUT_PARAMETERS: {
        uint32_t n = ts_node_named_child_count(node);
        return ts_node_child_count(node) == 2 + n && (n == 0 || (n == 1 &&
            ts_node_child_count(ts_node_named_child(node, 0)) == 1));
    }
    case OUT_FUNCTION: return depth == 2;
    case OUT_IDENTIFIER: case OUT_INTEGER: case OUT_FLOAT: break;
    default: return false;
    }
    uint32_t start = ts_node_start_byte(node), end = ts_node_end_byte(node);
    const char *text = doc->text + start;
    if (kind == OUT_IDENTIFIER) {
        if (start == end || !(text[0] == '.' || (text[0] >= 'A' && text[0] <= 'Z') ||
                (text[0] >= 'a' && text[0] <= 'z'))) return false;
        for (uint32_t j = 1; j < end - start; j++) {
            char c = text[j];
            if (!(c == '.' || c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
                    (c >= '0' && c <= '9'))) return false;
        }
        return true;
    }
    if (kind == OUT_INTEGER) end--; /* L suffix */
    if (start == end || end - start > 9) return false;
    for (uint32_t j = start; j < end; j++)
        if (doc->text[j] < '0' || doc->text[j] > '9') return false;
    return true;
}

static const char *outline_simple_binding(const OutlineGrammar *g, TSNode expr, OutlineKind kind, TSRange *name) {
    if (kind != OUT_BINARY) return NULL;
    TSNode lhs = ts_node_child_by_field_id(expr, g->lhs);
    TSNode rhs = ts_node_child_by_field_id(expr, g->rhs);
    TSNode op = ts_node_child_by_field_id(expr, g->op);
    if (ts_node_is_null(lhs) || ts_node_is_null(rhs) || ts_node_is_null(op) ||
            outline_kind(g, op) != OUT_ASSIGN || outline_kind(g, lhs) != OUT_IDENTIFIER) return NULL;
    *name = node_span(lhs);
    switch (outline_kind(g, rhs)) {
    case OUT_FUNCTION: return "function";
    case OUT_FLOAT: return "double";
    case OUT_INTEGER: return "integer";
    case OUT_IDENTIFIER: return "symbol";
    case OUT_LOGICAL: return "logical";
    default: return NULL;
    }
}

/* Walk only small current trees. Caps also bound the R objects the main loop
 * must materialize before it can handle another message. All ranges are
 * physical source positions; keep comment columns in R code points. */
SEXP ls_tree_structure(SEXP ptr) {
    DocumentTree *doc = get_document(ptr);
    if (!doc || doc->length > 1048576 || doc->line_count > 65536) return R_NilValue;
    bool native_only = doc->length > 32768 || doc->line_count > 2048;
    if (native_only && (doc->dirty || !doc->tree)) return R_NilValue;
    double deadline = monotonic_ms() + 25;
    TSTree *tree = current_tree(doc);
    if (!tree) return R_NilValue;
    TSNode root = ts_tree_root_node(tree);
    uint32_t nodes = ts_node_descendant_count(root);
    if (ts_node_has_error(root) || nodes > 32768) return R_NilValue;
    enum { limit = 512 };
    TSRange roots[limit], comments[limit], names[limit];
    const char *types[limit];
    uint32_t first[limit], last[limit];
    size_t nr = 0, nc = 0, nb = 0;
    TSTreeCursor cursor = ts_tree_cursor_new(root);
    bool ok = true, simple = true;
    /* The editor lexer may discard non-R whitespace and empty semicolon
     * statements. Keep those on the compatibility path. */
    for (uint32_t i = 0; i < doc->length; i++) {
        unsigned char c = (unsigned char)doc->text[i];
        if (c == ';' || (c < 32 && c != '\n' && c != '\t') || c >= 127) {
            simple = false;
            break;
        }
    }
    const OutlineGrammar *grammar = outline_grammar(doc, ts_tree_language(tree));
    if (!grammar) {
        ts_tree_cursor_delete(&cursor);
        return R_NilValue;
    }
    enum { max_depth = 48 };
    bool statement_list[max_depth + 1];
    uint32_t previous_end[max_depth + 1];
    unsigned visited = 0, depth = 0;
    for (;;) {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        if (depth > max_depth || (!(visited++ % 128) && monotonic_ms() >= deadline)) {
            ok = false;
            break;
        }
        OutlineKind kind = outline_kind(grammar, node);
        if (simple) {
            /* The editor grammar accepts "x <- 1 y <- 2" as two siblings.
             * R requires a real separator. Semicolons use the ordinary
             * compatibility check above, leaving physical newlines here. */
            if (depth && statement_list[depth - 1] && kind != OUT_COMMENT && ts_node_is_named(node)) {
                if (previous_end[depth - 1] == ts_node_start_point(node).row) simple = false;
                previous_end[depth - 1] = ts_node_end_point(node).row;
            }
            statement_list[depth] = kind == OUT_PROGRAM || kind == OUT_BRACES;
            if (statement_list[depth]) previous_end[depth] = UINT32_MAX;
            if (!outline_simple_node(doc, node, kind, depth)) simple = false;
        }
        bool multiline = ts_node_start_point(node).row != ts_node_end_point(node).row;
        TSNode open, close;
        if (kind == OUT_COMMENT) {
            if (nc >= limit) { ok = false; break; }
            comments[nc++] = node_span(node);
        } else {
            if (depth == 1 && ts_node_is_named(node)) {
                if (nr >= limit) { ok = false; break; }
                if (simple) {
                    types[nr] = outline_simple_binding(grammar, node, kind, &names[nr]);
                    if (!types[nr]) simple = false;
                }
                roots[nr++] = node_span(node);
            }
            if (multiline && outline_delimiters(grammar, node, kind, &open, &close)) {
                if (nb >= limit) { ok = false; break; }
                first[nb] = ts_node_start_point(open).row + 1;
                last[nb++] = ts_node_start_point(close).row;
            }
        }
        if (native_only && !simple) { ok = false; break; }
        /* A single-line subtree can contain neither a multiline delimiter
         * pair nor a comment unless its source contains '#'. Its internals
         * matter only while checking the simple-binding grammar. */
        bool descend = simple || multiline;
        if (!descend && ts_node_child_count(node)) {
            uint32_t start = ts_node_start_byte(node);
            descend = memchr(doc->text + start, '#', ts_node_end_byte(node) - start) != NULL;
        }
        if (descend && ts_tree_cursor_goto_first_child(&cursor)) {
            depth++;
            continue;
        }
        while (!ts_tree_cursor_goto_next_sibling(&cursor)) {
            if (!ts_tree_cursor_goto_parent(&cursor)) goto done;
            depth--;
        }
    }
done:
    ts_tree_cursor_delete(&cursor);
    if (!ok || monotonic_ms() >= deadline) return R_NilValue;
    SEXP out = PROTECT(Rf_allocVector(VECSXP, 7));
    SEXP spans = PROTECT(Rf_allocMatrix(INTSXP, 4, (int) nr));
    SET_VECTOR_ELT(out, 0, spans);
    TSPoint previous = {0};
    int units = 0;
    for (size_t i = 0; i < nr; i++) {
        selection_endpoint(doc, roots[i].start_point, &previous, &units, INTEGER(spans) + 4 * i);
        selection_endpoint(doc, roots[i].end_point, &previous, &units, INTEGER(spans) + 4 * i + 2);
    }
    SET_VECTOR_ELT(out, 1, Rf_allocVector(INTSXP, nb));
    SET_VECTOR_ELT(out, 2, Rf_allocVector(INTSXP, nb));
    for (size_t i = 0; i < nb; i++) {
        INTEGER(VECTOR_ELT(out, 1))[i] = first[i];
        INTEGER(VECTOR_ELT(out, 2))[i] = last[i];
    }
    SET_VECTOR_ELT(out, 3, Rf_allocVector(STRSXP, nc));
    SET_VECTOR_ELT(out, 4, Rf_allocVector(INTSXP, nc));
    SET_VECTOR_ELT(out, 5, Rf_allocVector(INTSXP, nc));
    for (size_t i = 0; i < nc; i++) {
        TSRange c = comments[i];
        int col = 1;
        for (uint32_t j = doc->line_starts[c.start_point.row]; j < c.start_byte; j++)
            col += ((unsigned char)doc->text[j] & 0xc0) != 0x80;
        SET_STRING_ELT(VECTOR_ELT(out, 3), i, Rf_mkCharLenCE(doc->text + c.start_byte,
            (int)(c.end_byte - c.start_byte), CE_UTF8));
        INTEGER(VECTOR_ELT(out, 4))[i] = (int)c.start_point.row + 1;
        INTEGER(VECTOR_ELT(out, 5))[i] = col;
    }
    if (simple) {
        SEXP bindings = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(out, 6, bindings);
        SET_VECTOR_ELT(bindings, 0, Rf_allocVector(STRSXP, nr));
        SET_VECTOR_ELT(bindings, 1, Rf_allocVector(STRSXP, nr));
        for (size_t i = 0; i < nr; i++) {
            SET_STRING_ELT(VECTOR_ELT(bindings, 0), i, Rf_mkCharLenCE(doc->text + names[i].start_byte,
                (int)(names[i].end_byte - names[i].start_byte), CE_UTF8));
            SET_STRING_ELT(VECTOR_ELT(bindings, 1), i, Rf_mkChar(types[i]));
        }
        UNPROTECT(1);
    }
    UNPROTECT(2);
    return out;
}

/* A standalone arithmetic read cannot introduce a binding or modify another
 * statement's syntax. Bound both the line and the amount of tree traversal
 * before using this proof on the request thread. */
#define READ_TOKEN_LIMIT 128

SEXP ls_tree_read_expression(SEXP ptr, SEXP position) {
    DocumentTree *doc = get_document(ptr);
    int row = Rf_asInteger(position);
    if (!doc || row < 0 || (uint32_t)row >= doc->line_count) return R_NilValue;
    uint32_t first = doc->line_starts[row], end = line_end(doc, row);
    if (end - first > 4096) return R_NilValue;
    while (first < end && blank(doc->text[first])) first++;
    while (end > first && blank(doc->text[end - 1])) end--;
    if (first == end) return R_NilValue;
    TSTree *tree = current_tree(doc);
    if (!tree) return R_NilValue;
    TSNode root = ts_tree_root_node(tree), parameters = {0}, statement = {0};
    if (ts_node_has_error(root)) return R_NilValue;
    TSTreeCursor cursor = ts_tree_cursor_new(root);
    bool direct = false;
    for (unsigned depth = 0; depth < 64; depth++) {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        if (direct && ts_node_start_byte(node) == first && ts_node_end_byte(node) == end) {
            statement = node;
            break;
        }
        const char *type = ts_node_type(node);
        direct = !strcmp(type, "program") || !strcmp(type, "braced_expression");
        if (!strcmp(type, "function_definition")) {
            /* A local binding can shadow a formal from an outer function. */
            if (!ts_node_is_null(parameters)) break;
            parameters = ts_node_child_by_field_name(node, "parameters", 10);
        } else if (!direct) {
            if (strcmp(type, "binary_operator")) break;
            TSNode lhs = ts_node_child_by_field_name(node, "lhs", 3);
            TSNode rhs = ts_node_child_by_field_name(node, "rhs", 3);
            TSNode op = ts_node_child_by_field_name(node, "operator", 8);
            if (ts_node_is_null(lhs) || ts_node_is_null(rhs) || ts_node_is_null(op) ||
                    strcmp(ts_node_type(lhs), "identifier") || strcmp(ts_node_type(rhs), "function_definition") ||
                    (strcmp(ts_node_type(op), "<-") && strcmp(ts_node_type(op), "="))) break;
        }
        if (ts_tree_cursor_goto_first_child_for_byte(&cursor, first) < 0) break;
    }
    ts_tree_cursor_delete(&cursor);
    if (ts_node_is_null(statement)) return R_NilValue;

    TSNode formals[READ_TOKEN_LIMIT];
    unsigned nformals = 0;
    if (!ts_node_is_null(parameters)) {
        unsigned n = ts_node_named_child_count(parameters);
        if (n > READ_TOKEN_LIMIT) return R_NilValue;
        for (unsigned i = 0; i < n; i++) {
            TSNode param = ts_node_named_child(parameters, i);
            if (strcmp(ts_node_type(param), "parameter")) continue;
            TSNode name = ts_node_child_by_field_name(param, "name", 4);
            if (ts_node_is_null(name) || doc->text[ts_node_start_byte(name)] == '`') return R_NilValue;
            formals[nformals++] = name;
        }
    }

    TSNode tokens[READ_TOKEN_LIMIT];
    int kinds[READ_TOKEN_LIMIT], count = 0;
    cursor = ts_tree_cursor_new(statement);
    for (;;) {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        const char *type = ts_node_type(node);
        if (!strcmp(type, "binary_operator") || !strcmp(type, "unary_operator")) {
            if (ts_tree_cursor_goto_first_child(&cursor)) continue;
            goto decline;
        }
        if (count == READ_TOKEN_LIMIT || ts_node_is_missing(node)) goto decline;
        uint32_t start = ts_node_start_byte(node), width = ts_node_end_byte(node) - start;
        int kind;
        if (!strcmp(type, "identifier") && doc->text[start] != '`') {
            /* The pipe placeholder and ... have distinct R token modifiers. */
            if (doc->text[start] == '_' || (width >= 2 && !memcmp(doc->text + start, "..", 2))) goto decline;
            kind = 0;
            for (unsigned i = 0; i < nformals; i++) {
                uint32_t name = ts_node_start_byte(formals[i]);
                if (ts_node_end_byte(formals[i]) - name == width &&
                        !memcmp(doc->text + name, doc->text + start, width)) kind = 1;
            }
        } else if (!strcmp(type, "integer") || !strcmp(type, "float") || !strcmp(type, "complex")) {
            kind = 2;
        } else if (width == 1 && strchr("+-*/^", doc->text[start])) {
            kind = 3;
        } else goto decline;
        tokens[count] = node;
        kinds[count++] = kind;
        while (!ts_tree_cursor_goto_next_sibling(&cursor)) {
            if (!ts_tree_cursor_goto_parent(&cursor)) goto finished;
        }
    }
decline:
    ts_tree_cursor_delete(&cursor);
    return R_NilValue;
finished:
    ts_tree_cursor_delete(&cursor);
    SEXP values = PROTECT(Rf_allocMatrix(INTSXP, 3, count));
    TSPoint previous = {(uint32_t)row, 0};
    int units = 0, point[2];
    for (int i = 0; i < count; i++) {
        selection_endpoint(doc, ts_node_start_point(tokens[i]), &previous, &units, point);
        int col = units;
        selection_endpoint(doc, ts_node_end_point(tokens[i]), &previous, &units, point);
        INTEGER(values)[3*i] = col;
        INTEGER(values)[3*i + 1] = units - col;
        INTEGER(values)[3*i + 2] = kinds[i];
    }
    UNPROTECT(1);
    return values;
}

/* Keep the closest ranges and the outermost enclosing expression. The last
 * slot is updated as the cursor ascends. */
static void add_selection(TSRange *ranges, size_t *n, size_t limit, TSRange span) {
    if (*n < limit) ranges[(*n)++] = span;
    else ranges[limit - 1] = span;
}

static SEXP select_ranges(SEXP ptr, SEXP position, size_t limit) {
    DocumentTree *doc = get_document(ptr);
    TSPoint point;
    uint32_t at;
    if (!doc || !read_point(doc, position, &point, &at)) return R_NilValue;
    TSTree *tree = current_tree(doc);
    if (!tree) return R_NilValue;
    TSNode root = ts_tree_root_node(tree);
    TSTreeCursor cursor = ts_tree_cursor_new(root);
    TSRange token;
    bool semicolon;
    if (!selection_at(doc, &cursor, root, at, point, &token, &semicolon)) {
        ts_tree_cursor_delete(&cursor);
        return R_NilValue;
    }
    if (point.column >= UNIT_BLOCK_BYTES ||
            (token.end_point.row == point.row && token.end_point.column >= UNIT_BLOCK_BYTES)) {
        index_selection_line(doc, point.row);
    }

    /* One range per ancestor, with room for R's leaf wrapper and forcond
     * (the parenthesized header) at each enclosing for statement. */
    size_t capacity = 2 * (size_t)ts_tree_cursor_current_depth(&cursor) + 3;
    if (capacity > limit) capacity = limit;
    TSRange *ranges = (TSRange *)R_alloc(capacity, sizeof(*ranges));
    size_t n = 0;
    add_selection(ranges, &n, capacity, token);
    bool parent = semicolon;
    if (!semicolon) {
        TSNode leaf = ts_tree_cursor_current_node(&cursor);
        const char *field = ts_tree_cursor_current_field_name(&cursor);
        parent = ts_tree_cursor_goto_parent(&cursor);
        if (parent && selection_expr_wrapper(leaf, ts_tree_cursor_current_node(&cursor), field))
            add_selection(ranges, &n, capacity, token);
    }
    while (parent) {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        const char *type = ts_node_type(node);
        if (!strcmp(type, "program") || ts_node_is_error(node)) break;
        if (!strcmp(type, "for_statement")) {
            TSNode open = ts_node_child_by_field_name(node, "open", 4);
            TSNode close = ts_node_child_by_field_name(node, "close", 5);
            if (!ts_node_is_null(open) && !ts_node_is_null(close) &&
                    ts_node_start_byte(open) <= token.start_byte && token.end_byte <= ts_node_end_byte(close)) {
                add_selection(ranges, &n, capacity, (TSRange){ts_node_start_point(open), ts_node_end_point(close),
                    ts_node_start_byte(open), ts_node_end_byte(close)});
            }
        }
        if (strcmp(type, "arguments") && strcmp(type, "argument") &&
                strcmp(type, "parameters") && strcmp(type, "parameter"))
            add_selection(ranges, &n, capacity, node_span(node));
        parent = ts_tree_cursor_goto_parent(&cursor);
    }
    ts_tree_cursor_delete(&cursor);

    SEXP out = PROTECT(Rf_allocMatrix(INTSXP, 4, (int)n));
    TSPoint start = {0}, end = {0};
    int start_units = 0, end_units = 0;
    for (size_t i = 0; i < n; i++) {
        size_t j = n - 1 - i;
        selection_endpoint(doc, ranges[j].start_point, &start, &start_units, INTEGER(out) + 4 * j);
        selection_endpoint(doc, ranges[i].end_point, &end, &end_units, INTEGER(out) + 4 * i + 2);
    }
    UNPROTECT(1);
    return out;
}


SEXP ls_tree_selection(SEXP ptr, SEXP position) {
    return select_ranges(ptr, position, 96);
}

SEXP ls_tree_selection_bounded(SEXP ptr, SEXP position, SEXP max_ranges) {
    int limit = Rf_asInteger(max_ranges);
    if (limit < 2 || limit > 96) Rf_error("invalid selection range limit");
    return select_ranges(ptr, position, (size_t)limit);
}
