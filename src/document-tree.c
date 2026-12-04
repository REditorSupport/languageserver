#include "document-tree.h"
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
    free(doc);
    R_ClearExternalPtr(ptr);
}

SEXP ls_tree_release(SEXP ptr) {
    if (get_document(ptr)) destroy_document(ptr);
    return R_NilValue;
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

typedef struct {
    TSNode parent;
    TSNode lhs;
    TSNode op;
    TSNode rhs;
} Accessor;

/* Walk only the path at the byte just before the cursor. An outer access can
 * have a complex receiver, while the cursor is still inside a simple inner one. */
static bool accessor_at(const DocumentTree *doc, TSTree *tree, uint32_t byte, Accessor *access) {
    TSTreeCursor cursor = ts_tree_cursor_new(ts_tree_root_node(tree));
    TSNode parent = {0};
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
            if (found) *access = (Accessor){parent, lhs, op, rhs};
        }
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
    TSNode statement = ts_node_parent(access.rhs), parent = access.parent;
    bool assigned = strcmp(ts_node_type(parent), "binary_operator") == 0;
    if (assigned) {
        TSNode lhs = ts_node_child_by_field_name(parent, "lhs", 3);
        TSNode op = ts_node_child_by_field_name(parent, "operator", 8);
        TSNode rhs = ts_node_child_by_field_name(parent, "rhs", 3);
        if (ts_node_is_null(lhs) || strcmp(ts_node_type(lhs), "identifier") ||
                ts_node_is_null(op) || (strcmp(ts_node_type(op), "<-") && strcmp(ts_node_type(op), "=")) ||
                !ts_node_eq(rhs, statement)) return R_NilValue;
        statement = parent;
        parent = ts_node_parent(statement);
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
    for (;;) {
        TSNode node = ts_tree_cursor_current_node(cursor);
        if (ts_node_start_byte(node) > byte || ts_node_end_byte(node) <= byte) return false;
        const char *type = ts_node_type(node);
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

/* Endpoints are visited in source order, so a deeply nested expression
 * written on one line only needs one UTF-8 scan per set of endpoints. */
static void selection_endpoint(const DocumentTree *doc, TSPoint point, TSPoint *previous,
                               int *units, int *out) {
    if (point.row != previous->row) {
        previous->column = 0;
        *units = 0;
    }
    uint32_t line = doc->line_starts[point.row];
    for (uint32_t i = previous->column; i < point.column; i++) {
        unsigned char ch = (unsigned char)doc->text[line + i];
        if ((ch & 0xc0) != 0x80) *units += ch >= 0xf0 ? 2 : 1;
    }
    *previous = point;
    out[0] = (int)point.row;
    out[1] = *units;
}

SEXP ls_tree_selection(SEXP ptr, SEXP position) {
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

    /* One range per ancestor, with room for R's leaf wrapper and forcond
     * (the parenthesized header) at each enclosing for statement. */
    size_t depth = ts_tree_cursor_current_depth(&cursor);
    TSRange *ranges = (TSRange *)R_alloc(2 * depth + 3, sizeof(*ranges));
    size_t n = 0;
    ranges[n++] = token;
    bool parent = semicolon;
    if (!semicolon) {
        TSNode leaf = ts_tree_cursor_current_node(&cursor);
        const char *field = ts_tree_cursor_current_field_name(&cursor);
        parent = ts_tree_cursor_goto_parent(&cursor);
        if (parent && selection_expr_wrapper(leaf, ts_tree_cursor_current_node(&cursor), field))
            ranges[n++] = token;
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
                ranges[n++] = (TSRange){ts_node_start_point(open), ts_node_end_point(close),
                    ts_node_start_byte(open), ts_node_end_byte(close)};
            }
        }
        if (strcmp(type, "arguments") && strcmp(type, "argument") &&
                strcmp(type, "parameters") && strcmp(type, "parameter")) ranges[n++] = node_span(node);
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
