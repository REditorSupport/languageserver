/* A streaming VM over the common preorder tree. Instructions contain no
 * parser or provider identities. A branch borrows its parent's capture
 * bindings and rolls back only the slots it bound. */
#include <R.h>
#include <Rversion.h>
#include <Rinternals.h>
#include <R_ext/Utils.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include "syntax-query.h"

#define ALLOC(count, type) ((type *)R_alloc((size_t)(count), sizeof(type)))
enum { MAX_SLOTS = 128, MAX_CODE = 1024, MAX_PRED = 128 };
enum { KIND = 1, TEXT, BIND, EDGE, BACK, SPLIT, JUMP, ABSENT, ACCEPT, EXISTS, TOKEN };
enum { ROLE, CHILD, DESC, PARENT, ANCESTOR, NEXT_ONE, PREV_ONE, NEXT_CODE, PREV_CODE, BEFORE, AFTER };
enum { STRING = 1, NUMBER, BOOLEAN };
enum { RAW_KIND, RAW_TEXT, RAW_PARENT, CHILD_START, CHILD_END, CHILDREN, ROOTS,
    LINE1, COL1, LINE2, COL2, RAW_INPUTS };
enum { ORIGINAL, PREORDER, UP, FIRST, NEXT, PREV, LAST, ORDINAL, KIND_NEXT, RAW_ARRAYS };
enum { KIND_BUCKETS = 256 };
static char raw_tag;
static const char *raw_columns[] = {"token", "text", "parent_row", "child_start", "child_end", "children",
    "roots", "line1", "col1", "line2", "col2"};

static int present_id(int value, int count) { return value > 0 && value <= count; }

static SEXP column(SEXP tree, const char *name, SEXPTYPE type, int n) {
    SEXP names = Rf_getAttrib(tree, R_NamesSymbol);
    for (int i = 0; i < Rf_length(tree); i++) {
        if (!strcmp(CHAR(STRING_ELT(names, i)), name)) {
            SEXP col = VECTOR_ELT(tree, i);
            if ((SEXPTYPE)TYPEOF(col) != type || (n >= 0 && XLENGTH(col) != n)) break;
            return col;
        }
    }
    Rf_error("Invalid syntax column %s", name);
}

static uint32_t mix(uint32_t x) {
    x ^= x >> 16;
    x *= UINT32_C(0x7feb352d);
    x ^= x >> 15;
    return x;
}

static int same_text(SEXP a, SEXP b) {
    if (a == b) return 1;
    if (a == NA_STRING || b == NA_STRING) return 0;
    if (Rf_getCharCE(a) == Rf_getCharCE(b)) return !strcmp(CHAR(a), CHAR(b));
    return !strcmp(Rf_translateCharUTF8(a), Rf_translateCharUTF8(b));
}

typedef struct {
    int type;
    double number;
    const char *text;
    int length;
} Value;
typedef struct {
    int op, arg, axis, key;
    SEXP constant;
    Value value;
} Instruction;
typedef struct Frame {
    int node;
    const struct Frame *previous;
} Frame;

typedef struct {
    int n, ncode, ntests, width, root, trailed, exhausted;
    int bound[MAX_SLOTS], trail[MAX_SLOTS];
    const int *parent, *first, *next, *prev, *last, *ordinal, *original, *coords[4], *projection;
    SEXP kind, text;
    QuerySnapshot *snapshot;
    Instruction *program, *tests;
    Value *args;
    double remaining;
    unsigned int ticks;
    /* Row zero is valid, so hash slots contain the row number plus one. */
    int records, capacity, hash_size, ordered;
    int *rows, *hash;
} Machine;

static Value scalar(SEXP x) {
    Value v = {0};
    if (x == R_NilValue || XLENGTH(x) != 1 || Rf_isObject(x)) Rf_error("Expected a scalar query value");
    switch (TYPEOF(x)) {
    case STRSXP:
        if (STRING_ELT(x, 0) == NA_STRING) Rf_error("Missing string operand");
        v.type = STRING;
        v.text = Rf_translateCharUTF8(STRING_ELT(x, 0)); v.length = (int)strlen(v.text);
        break;
    case LGLSXP:
        v.type = BOOLEAN; v.number = LOGICAL(x)[0];
        if (LOGICAL(x)[0] == NA_LOGICAL) Rf_error("Missing logical operand");
        break;
    case INTSXP:
        if (INTEGER(x)[0] == NA_INTEGER) Rf_error("Missing numeric operand");
        v.type = NUMBER; v.number = INTEGER(x)[0]; break;
    case REALSXP:
        if (ISNAN(REAL(x)[0])) Rf_error("Missing numeric operand");
        v.type = NUMBER; v.number = REAL(x)[0]; break;
    default: Rf_error("Unsupported predicate operand");
    }
    return v;
}

static int matrix_rows(SEXP x, int limit) {
    SEXP dim = Rf_getAttrib(x, R_DimSymbol);
    if (TYPEOF(x) != INTSXP || TYPEOF(dim) != INTSXP || XLENGTH(dim) != 2 ||
            INTEGER(dim)[1] != 2 || INTEGER(dim)[0] < 0 || INTEGER(dim)[0] > limit ||
            XLENGTH(x) != 2 * INTEGER(dim)[0]) Rf_error("Invalid query bytecode matrix");
    return INTEGER(dim)[0];
}

static SEXP operand(SEXP pool, int slot) {
    if (TYPEOF(pool) != VECSXP || !present_id(slot, Rf_length(pool))) Rf_error("Invalid operand slot");
    return VECTOR_ELT(pool, slot - 1);
}

static int symbol_key(SEXP symbol, int field) {
    const char *key = CHAR(symbol);
    int n = field ? query_field_count() : query_kind_count();
    for (int i = 0; i < n; i++) {
        if (!strcmp(key, field ? query_field_name(i) : query_kind_name(i))) return i;
    }
    return -1;
}

static int parent_of(Machine *m, int id) {
    return m->snapshot ? m->snapshot->nodes[id].parent : m->parent[id - 1];
}

static Value string_value(const char *p, int n) {
    Value v = {STRING, 0, p, n};
    return v;
}

static Value node_string(Machine *m, int id, int op) {
    if (m->snapshot) {
        QuerySnapshotNode *node = &m->snapshot->nodes[id];
        if (op == 3) return string_value(m->snapshot->text + node->text_start, node->text_end - node->text_start);
        const char *s = op == 4 ? query_kind_name(node->kind) : query_field_name(node->field);
        return string_value(s, (int)strlen(s));
    }
    if (op == 5) return string_value("", 0);
    SEXP col = op == 3 ? m->text : m->kind;
    const char *s = Rf_translateCharUTF8(STRING_ELT(col, m->original[id - 1] - 1));
    return string_value(s, (int)strlen(s));
}

static void decode_program(Machine *m, SEXP code, SEXP pool, int portable) {
    for (int i = 0; i < m->ncode; i++) {
        Instruction *in = m->program + i;
        int op = INTEGER(code)[i], arg = INTEGER(code)[i + m->ncode];
        in->op = op; in->arg = arg;
        switch (op) {
        case TOKEN: case KIND: case TEXT: case EDGE:
            in->constant = operand(pool, arg);
            if (TYPEOF(in->constant) != STRSXP || !XLENGTH(in->constant) ||
                    (op != TEXT && op != TOKEN && XLENGTH(in->constant) != 1)) Rf_error("Invalid string operand");
            if (portable && op == KIND) in->key = symbol_key(STRING_ELT(in->constant, 0), 0);
            if (op == EDGE) {
                const char *a = CHAR(STRING_ELT(in->constant, 0));
                in->axis = !strcmp(a, ".child") ? CHILD : !strcmp(a, ".desc") ? DESC :
                    !strcmp(a, ".parent") ? PARENT : !strcmp(a, ".ancestor") ? ANCESTOR :
                    !strcmp(a, ".next") ? NEXT_ONE : !strcmp(a, ".prev") ? PREV_ONE :
                    !strcmp(a, ".next_code") ? NEXT_CODE : !strcmp(a, ".prev_code") ? PREV_CODE :
                    !strcmp(a, ".before") ? BEFORE : !strcmp(a, ".after") ? AFTER : ROLE;
                if (in->axis >= NEXT_ONE && portable) Rf_error("Concrete sibling axis requires parser rows");
                if (portable && in->axis == ROLE) in->key = symbol_key(STRING_ELT(in->constant, 0), 1);
            }
            break;
        case BIND:
            if (!present_id(arg, MAX_SLOTS)) Rf_error("Invalid capture slot");
            in->arg--; break;
        case SPLIT: case JUMP: case ABSENT: case EXISTS:
            if (arg <= i + 1 || arg > m->ncode) Rf_error("Invalid forward query jump");
            in->arg--; break;
        case BACK: case ACCEPT: break;
        default: Rf_error("Invalid query opcode");
        }
    }
}

static int comparison_type(int op, int a, int b) {
    if ((a && b && a != b) || (op >= 12 && op <= 15 && ((a && a != NUMBER) || (b && b != NUMBER))) ||
            (op >= 16 && ((a && a != BOOLEAN) || (b && b != BOOLEAN)))) Rf_error("Incompatible predicate types");
    return BOOLEAN;
}

static void decode_tests(Machine *m, SEXP tests, SEXP pool, SEXP signature) {
    int types[MAX_PRED], top = 0;
    for (int i = 0; i < m->ntests; i++) {
        Instruction *in = m->tests + i;
        int op = INTEGER(tests)[i], arg = INTEGER(tests)[m->ntests + i];
        in->op = op; in->arg = arg;
        if (op == 1) {
            in->constant = operand(pool,arg);
            in->value = scalar(in->constant);
            /* The compiler normalizes literal strings to UTF-8. A caller can
             * also supply a modified plan; never cache a transient translation. */
            if (in->value.type == STRING) {
                SEXP value = STRING_ELT(in->constant,0);
                if (Rf_getCharCE(value) == CE_UTF8 || !strcmp(CHAR(value),in->value.text)) {
                    in->value.text = CHAR(value);
                } else Rf_error("Expected a UTF-8 query literal");
            }
            types[top++] = in->value.type;
        } else if (op == 2) {
            if (!present_id(arg,Rf_length(signature))) Rf_error("Invalid predicate parameter");
            const char *type = CHAR(STRING_ELT(signature,arg-1));
            types[top++] = !strcmp(type,"string") ? STRING : !strcmp(type,"number") ? NUMBER :
                !strcmp(type,"boolean") ? BOOLEAN : 0;
            in->arg--;
        } else if ((op >= 3 && op <= 9) || (op >= 18 && op <= 22)) {
            if (!present_id(arg, MAX_SLOTS)) Rf_error("Invalid predicate capture slot");
            in->arg--;
            types[top++] = op <= 5 ? STRING : NUMBER;
        } else if (op >= 10 && op <= 17 && top >= 2) {
            int b = types[--top], a = types[top - 1];
            types[top - 1] = comparison_type(op,a,b);
        } else Rf_error("Invalid predicate program");
    }
    if (m->ntests && (top != 1 || (types[0] && types[0] != BOOLEAN))) Rf_error("Predicate must return a boolean");
}

/* Property IDs are the output mapping shared with the query compiler. */
static int numeric_property(Machine *m, int id, int property) {
    if (property == 0) return m->snapshot ? id : m->original[id - 1];
    if (property == 6) return m->ordinal[id - 1];
    if (property >= 8) {
        if (!m->original) Rf_error("Parser coordinates require a concrete tree");
        int row = m->original[id - 1];
        return property == 8 ? row : m->coords[property - 9][row - 1];
    }
    if (!m->snapshot) Rf_error("Byte ranges require a portable source snapshot");
    QuerySnapshotNode *node = &m->snapshot->nodes[id];
    return property == 1 ? node->start : property == 2 ? node->end : node->end - node->start;
}

static int matches_predicate(Machine *m) {
    if (!m->ntests) return 1;
    Value stack[MAX_PRED];
    int top = 0;
    for (int i = 0; i < m->ntests; i++) {
        Instruction *in = m->tests + i;
        int op = in->op;
        if (op <= 2) {
            stack[top++] = op == 1 ? in->value : m->args[in->arg];
        } else if (op <= 9 || op >= 18) {
            int id = m->bound[in->arg];
            if (!id) Rf_error("Predicate reads an unbound capture");
            Value *v = &stack[top++];
            if (op <= 5) {
                *v = node_string(m, id, op);
            } else {
                v->type = NUMBER;
                int property = op >= 18 ? op - 10 : op == 8 ? 2 : op == 7 ? 1 : op == 6 ? 6 : 7;
                v->number = numeric_property(m, id, property);
            }
        } else {
            Value *b = &stack[--top], *a = &stack[top - 1];
            int yes;
            switch (op) {
            case 10: case 11:
                yes = a->type == STRING ? (a->length == b->length && !memcmp(a->text, b->text, a->length)) : a->number == b->number;
                if (op == 11) yes = !yes;
                break;
            case 12: yes = a->number < b->number; break;
            case 13: yes = a->number <= b->number; break;
            case 14: yes = a->number > b->number; break;
            case 15: yes = a->number >= b->number; break;
            case 16: yes = a->number && b->number; break;
            default: yes = a->number || b->number; break;
            }
            a->type = BOOLEAN; a->number = yes;
        }
    }
    return stack[0].number != 0;
}

static void poll_interrupt(Machine *m) {
    if ((++m->ticks & 16383u) == 0) R_CheckUserInterrupt();
}

static int spend(Machine *m, int amount) {
    m->remaining -= amount;
    poll_interrupt(m);
    if (m->remaining < 0) m->exhausted = 1;
    return !m->exhausted;
}

static uint32_t row_hash(const int *row, int width) {
    uint32_t h = UINT32_C(2166136261);
    for (int i = 0; i < width; i++) h = (h ^ (uint32_t)row[i]) * UINT32_C(16777619);
    return mix(h);
}

static int compare(const int *a, const int *b, int width) {
    for (int i = 0; i < width; i++) if (a[i] != b[i]) return a[i] < b[i] ? -1 : 1;
    return 0;
}

static void grow_output(Machine *m) {
    int stride = m->width + 1;
    /* Budgeted traversal bounds duplicate work; cap separately the number
     * of buffered integer cells when a caller raises the work budget. */
    int cap = m->capacity ? 2 * m->capacity : 16;
    if ((size_t)cap * stride > QUERY_OUTPUT_CELLS) { m->exhausted = 1; return; }
    int *rows = ALLOC((size_t)cap * stride, int);
    if (m->records) memcpy(rows, m->rows, (size_t)m->records * stride * sizeof(int));
    m->rows = rows;
    m->hash_size = 2 * cap;
    m->hash = ALLOC(m->hash_size, int);
    memset(m->hash, 0, m->hash_size * sizeof(int));
    for (int i = 0; i < m->records; i++) {
        uint32_t h = row_hash(rows + (size_t)i * stride + 1, m->width) & (m->hash_size - 1);
        while (m->hash[h]) h = (h + 1) & (m->hash_size - 1);
        m->hash[h] = i + 1;
    }
    m->capacity = cap;
}

static void emit_row(Machine *m) {
    if ((m->ntests && !spend(m, m->ntests)) || !matches_predicate(m)) return;
    int tuple[MAX_SLOTS + 1], stride = m->width + 1;
    tuple[0] = m->root;
    for (int i = 0; i < m->width; i++) {
        tuple[i + 1] = m->bound[m->projection[i] - 1];
        if (!tuple[i + 1]) Rf_error("Output reads an unbound capture");
    }
    if (m->records == m->capacity) {
        grow_output(m);
        if (m->exhausted) return;
    }
    uint32_t h = row_hash(tuple + 1, m->width) & (m->hash_size - 1);
    while (m->hash[h]) {
        int *old = m->rows + (size_t)(m->hash[h] - 1) * stride;
        if (!memcmp(old + 1, tuple + 1, m->width * sizeof(int))) {
            if (tuple[0] < old[0]) { old[0] = tuple[0]; m->ordered = 0; }
            return;
        }
        h = (h + 1) & (m->hash_size - 1);
    }
    int *out = m->rows + (size_t)m->records * stride;
    if (m->ordered && m->records && compare(out - stride, tuple, stride) > 0) m->ordered = 0;
    memcpy(out, tuple, stride * sizeof(int));
    m->hash[h] = ++m->records;
}

/* Deterministic ordering depends on the minimum root witnessing a projected
 * tuple, including roots encountered later by alternative plans. */
static SEXP result_columns(Machine *m, SEXP output) {
    int n = m->records, stride = m->width + 1;
    int nout = output == R_NilValue ? m->width : matrix_rows(output, MAX_CODE);
    size_t bytes_per_row = 0;
    for (int j = 0; j < nout; j++) {
        int slot = output == R_NilValue ? j + 1 : INTEGER(output)[j];
        int property = output == R_NilValue ? 0 : INTEGER(output)[j + nout];
        if (!present_id(slot, m->width) || property < 0 || property > 12)
            Rf_error("Invalid primitive output column");
        bytes_per_row += property >= 3 && property <= 5 ? sizeof(SEXP) : sizeof(int);
    }
    /* A single captured node may supply many requested columns. Check their
     * full vector payload before allocating the sort or projection buffers.
     * The division also bounds n * nout before we charge the work budget. */
    if (!nout) Rf_error("Expected an output column");
    if ((size_t)n > QUERY_OUTPUT_BYTES / bytes_per_row || !spend(m, n * nout)) return R_NilValue;
    size_t bytes_left = QUERY_OUTPUT_BYTES - (size_t)n * bytes_per_row;
    int *order = NULL;
    if (!m->ordered) {
        if (!spend(m, n)) return R_NilValue;
        order = ALLOC(n, int);
        int *tmp = ALLOC(n, int);
        for (int i = 0; i < n; i++) {
            poll_interrupt(m);
            order[i] = i;
        }
        for (int width = 1; width < n; width *= 2) {
            if (!spend(m, n)) return R_NilValue;
            for (int lo = 0; lo < n; lo += width * 2) {
                int mid = lo + width < n ? lo + width : n;
                int end = mid + width < n ? mid + width : n;
                int a = lo, b = mid;
                for (int i = lo; i < end; i++) {
                    poll_interrupt(m);
                    if (a < mid && (b == end || compare(m->rows + (size_t)order[a] * stride,
                            m->rows + (size_t)order[b] * stride, stride) <= 0)) tmp[i] = order[a++];
                    else tmp[i] = order[b++];
                }
            }
            int *swap = order; order = tmp; tmp = swap;
        }
    }
    SEXP out = PROTECT(Rf_allocVector(VECSXP, nout));
    for (int j = 0; j < nout; j++) {
        int slot = output == R_NilValue ? j + 1 : INTEGER(output)[j];
        int property = output == R_NilValue ? 0 : INTEGER(output)[j + nout];
        int string = property >= 3 && property <= 5;
        SEXP col = Rf_allocVector(string ? STRSXP : INTSXP, n);
        SET_VECTOR_ELT(out, j, col);
        for (int i = 0; i < n; i++) {
            poll_interrupt(m);
            int row = order ? order[i] : i;
            int id = m->rows[(size_t)row * stride + slot];
            if (string) {
                SEXP value;
                size_t length;
                Value span;
                if (m->snapshot) {
                    span = node_string(m, id, property);
                    length = (size_t)span.length;
                } else {
                    value = property == 5 ? R_BlankString :
                        STRING_ELT(property == 3 ? m->text : m->kind, m->original[id - 1] - 1);
                    length = (size_t)LENGTH(value);
                }
                /* Charge spelling bytes per occurrence, even for shared R
                 * strings. Never intern an unaffordable portable slice. */
                if (length > bytes_left || (length >= 64 && !spend(m, (int)(length / 64)))) {
                    UNPROTECT(1);
                    return R_NilValue;
                }
                bytes_left -= length;
                if (m->snapshot) value = Rf_mkCharLenCE(span.text, span.length, CE_UTF8);
                SET_STRING_ELT(col, i, value);
            } else INTEGER(col)[i] = numeric_property(m, id, property);
        }
    }
    UNPROTECT(1);
    return out;
}

/* Each branching instruction borrows the capture trail until return. Frame
 * chains are immutable, so a sibling path cannot overwrite an older parent
 * after traversing a BACK instruction. True means an existential witness. */
static int run(Machine *m, int pc, int id, const Frame *stack, int exists, int depth) {
    int mark = m->trailed, found = 0;
    if (depth > 2 * MAX_SLOTS + 4) Rf_error("Invalid query program depth");
    if ((depth & 31) == 0) R_CheckStack();
    while (!m->exhausted && pc < m->ncode && spend(m, 1)) {
        Instruction *in = m->program + pc++;
        int row = id - 1;
        switch (in->op) {
        case KIND:
            if (!m->snapshot || m->snapshot->nodes[id].kind != in->key) goto done;
            break;
        case TOKEN: case TEXT: {
            R_xlen_t n = XLENGTH(in->constant), i = 0;
            if (m->snapshot) {
                if (in->op == TOKEN) goto done;
                Value val = node_string(m, id, 3);
                for (; i < n; i++) {
                    SEXP literal = STRING_ELT(in->constant, i);
                    if (LENGTH(literal) == val.length && !memcmp(val.text, CHAR(literal), val.length)) break;
                }
            } else {
                SEXP value = STRING_ELT(in->op == TOKEN ? m->kind : m->text, m->original[row] - 1);
                while (i < n && !same_text(value, STRING_ELT(in->constant, i))) i++;
            }
            if (i == n) goto done;
            break;
        }
        case BIND:
            if (m->bound[in->arg] && m->bound[in->arg] != id) goto done;
            if (!m->bound[in->arg]) {
                m->bound[in->arg] = id;
                m->trail[m->trailed++] = in->arg;
            }
            break;
        case EDGE: {
            Frame frame = {id, stack};
            int axis = in->axis;
            int candidate;
            if (axis == DESC) candidate = m->last[row] > id ? id + 1 : 0;
            else if (axis == PARENT || axis == ANCESTOR) candidate = parent_of(m, id);
            else if (axis == NEXT_ONE || axis == NEXT_CODE || axis == AFTER) candidate = m->next[row];
            else if (axis == PREV_ONE || axis == PREV_CODE || axis == BEFORE) candidate = m->prev[row];
            else candidate = m->first[row];
            if (axis == NEXT_CODE || axis == PREV_CODE) {
                while (candidate && !strcmp(CHAR(STRING_ELT(m->kind, m->original[candidate-1]-1)), "COMMENT")) {
                    if (!spend(m, 1)) goto done;
                    candidate = axis == NEXT_CODE ? m->next[candidate-1] : m->prev[candidate-1];
                }
            }
            while (candidate && !m->exhausted && spend(m, 1)) {
                if (axis != ROLE || (m->snapshot && m->snapshot->nodes[candidate].field == in->key)) {
                    found = run(m, pc, candidate, &frame, exists, depth + 1);
                    if (found) break;
                }
                if (axis == DESC) candidate = candidate == m->last[row] ? 0 : candidate + 1;
                else if (axis == ANCESTOR) candidate = parent_of(m, candidate);
                else if (axis == BEFORE) candidate = m->prev[candidate - 1];
                else if (axis == PARENT || axis == NEXT_ONE || axis == PREV_ONE ||
                         axis == NEXT_CODE || axis == PREV_CODE) candidate = 0;
                else candidate = m->next[candidate - 1];
            }
            goto done;
        }
        case BACK:
            if (!stack) Rf_error("Invalid query frame");
            id = stack->node; stack = stack->previous; break;
        case SPLIT:
            found = run(m, pc, id, stack, exists, depth + 1);
            if (found) goto done;
            pc = in->arg; break;
        case JUMP: pc = in->arg; break;
        case ABSENT: case EXISTS:
            if (run(m, in->arg, id, stack, 1, depth + 1) != (in->op == EXISTS)) goto done;
            break;
        case ACCEPT:
            if (exists) found = 1;
            else emit_row(m);
            goto done;
        }
    }
done:
    while (m->trailed > mark) m->bound[m->trail[--m->trailed]] = 0;
    return found;
}

/* Plans stay plain serializable R values. The process cache retains validated
 * instructions plus their owning R constants, without retaining documents,
 * request parameter values, roots, results or work counters. 128 entries
 * with at most MAX_CODE+MAX_PRED instructions bound native retention. */
enum { PLAN_CACHE_SLOTS = 128, PLAN_CACHE_WAYS = 4 };
typedef struct {
    int portable, ncode, ntests, width;
    SEXP vm, signature, params, projection, pool, seed;
    int check_dynamic;
    Instruction instructions[];
} Prepared;

static SEXP plan_field(SEXP object, const char *name) {
    if (TYPEOF(object) != VECSXP) Rf_error("Expected a query plan");
    SEXP names = Rf_getAttrib(object,R_NamesSymbol);
    if (TYPEOF(names) != STRSXP || XLENGTH(names) != XLENGTH(object)) Rf_error("Invalid query plan fields");
    for (int i = 0; i < Rf_length(object); i++)
        if (!strcmp(CHAR(STRING_ELT(names,i)),name)) return VECTOR_ELT(object,i);
    Rf_error("Missing query plan field %s",name);
    return R_NilValue;
}

static void free_prepared(SEXP handle) {
    free(R_ExternalPtrAddr(handle));
    R_ClearExternalPtr(handle);
}

static SEXP prepared_query(SEXP vm, SEXP cache, int portable, Machine *m) {
    if (TYPEOF(cache) != ENVSXP) Rf_error("Expected process-local query cache");
    /* Only the owning VM is retained. R copy-on-modify invalidates the key
     * when the caller edits its code, constants, parameter types or captures. */
    SEXP key = Rf_install("native_plans");
#if R_VERSION >= R_Version(4, 5, 0)
    SEXP entries = PROTECT(R_getVarEx(key,cache,FALSE,R_NilValue));
#else
    SEXP entries = PROTECT(Rf_findVarInFrame(cache,key));
#endif
    if (TYPEOF(entries) != VECSXP || XLENGTH(entries) != PLAN_CACHE_SLOTS) {
        UNPROTECT(1);
        entries = PROTECT(Rf_allocVector(VECSXP,PLAN_CACHE_SLOTS));
        Rf_defineVar(key,entries,cache);
    }
    uint32_t which = mix((uint32_t)((uintptr_t)vm >> 4) + (uint32_t)portable);
    int first = (which % (PLAN_CACHE_SLOTS/PLAN_CACHE_WAYS))*PLAN_CACHE_WAYS;
    SEXP tag = Rf_install("languageserver_prepared_query");
    for (int i = first; i < first+PLAN_CACHE_WAYS; i++) {
        SEXP handle = VECTOR_ELT(entries,i);
        if (TYPEOF(handle) != EXTPTRSXP || R_ExternalPtrTag(handle) != tag) continue;
        Prepared *p = R_ExternalPtrAddr(handle);
        if (!p || p->vm != vm || p->portable != portable) continue;
        if (i != first) {
            SET_VECTOR_ELT(entries,i,VECTOR_ELT(entries,first));
            SET_VECTOR_ELT(entries,first,handle);
        }
        UNPROTECT(1);
        return handle;
    }
    SEXP code = plan_field(vm,"code"), pool = plan_field(vm,"pool"), tests = plan_field(vm,"tests");
    SEXP signature = plan_field(vm,"signature"), params = plan_field(vm,"params"), projection = plan_field(vm,"projection");
    SEXP seed = plan_field(vm,"seed");
    int ncode = matrix_rows(code,MAX_CODE), ntests = matrix_rows(tests,MAX_PRED);
    if (!ncode || TYPEOF(pool) != VECSXP || TYPEOF(signature) != STRSXP || TYPEOF(params) != STRSXP ||
            XLENGTH(params) != XLENGTH(signature) || TYPEOF(seed) != VECSXP || XLENGTH(seed) != 3 ||
            XLENGTH(signature) > MAX_PRED || TYPEOF(projection) != INTSXP ||
            !XLENGTH(projection) || XLENGTH(projection) > MAX_SLOTS) Rf_error("Invalid query execution plan");
    int width = Rf_length(projection);
    for (int i = 0; i < width; i++) if (!present_id(INTEGER(projection)[i],MAX_SLOTS)) Rf_error("Invalid output capture");
    size_t bytes = sizeof(Prepared)+(size_t)(ncode+ntests)*sizeof(Instruction);
    SEXP handle = PROTECT(R_MakeExternalPtr(NULL,tag,vm));
    R_RegisterCFinalizerEx(handle,free_prepared,TRUE);
    Prepared *p = calloc(1,bytes);
    if (!p) Rf_error("Could not allocate query instructions");
    R_SetExternalPtrAddr(handle,p);
    p->portable = portable; p->vm = vm; p->pool = pool; p->seed = seed; p->projection = projection;
    p->signature = signature; p->params = params; p->width = width; p->ncode = ncode; p->ntests = ntests;
    for (int i = 0; i < Rf_length(signature); i++)
        if (CHAR(STRING_ELT(signature,i))[0] == '?') p->check_dynamic = 1;
    m->ncode = ncode; m->ntests = ntests;
    m->program = p->instructions; m->tests = p->instructions+ncode;
    decode_program(m,code,pool,portable);
    decode_tests(m,tests,pool,signature);
    for (int i = first+PLAN_CACHE_WAYS-1; i > first; i--) SET_VECTOR_ELT(entries,i,VECTOR_ELT(entries,i-1));
    SET_VECTOR_ELT(entries,first,handle);
    UNPROTECT(2);
    return handle;
}

static int eq_type(const char *name, int type) {
    return type == STRING ? !strcmp(name,"string") : type == BOOLEAN ? !strcmp(name,"boolean") : !strcmp(name,"number");
}

static Prepared *prepare(Machine *m, SEXP owner, SEXP params, SEXP budget) {
    Prepared *p = R_ExternalPtrAddr(owner);
    if (!p) Rf_error("Invalid prepared query");
    m->program = p->instructions; m->tests = p->instructions+p->ncode;
    m->width = p->width; m->projection = INTEGER(p->projection);
    m->ncode = p->ncode; m->ntests = p->ntests;
    int count = Rf_length(p->signature);
    if (count) {
        if (TYPEOF(params) != VECSXP) Rf_error("Expected named query parameters");
        SEXP names = PROTECT(Rf_getAttrib(params,R_NamesSymbol));
        if (TYPEOF(names) != STRSXP || XLENGTH(names) != XLENGTH(params)) Rf_error("Expected a scalar query value");
        m->args = ALLOC(count,Value);
        for (int i = 0; i < count; i++) {
            SEXP key = STRING_ELT(p->params,i);
            int at = 0;
            while (at < Rf_length(names) && !same_text(key,STRING_ELT(names,at))) at++;
            if (at == Rf_length(names)) Rf_error("Expected a scalar query value");
            Value v = scalar(VECTOR_ELT(params,at));
            const char *type = CHAR(STRING_ELT(p->signature,i));
            if (*type != '?' && !eq_type(type,v.type)) Rf_error("Incompatible query parameter type");
            m->args[i] = v;
        }
        UNPROTECT(1);
    }
    /* The common typed plan was checked at decode. Unconstrained equality
     * variables must additionally agree at execution, including on empty trees. */
    if (p->check_dynamic) {
        int stack[MAX_PRED], top = 0;
        for (int i = 0; i < m->ntests; i++) {
            Instruction *in = m->tests+i;
            if (in->op == 1) stack[top++] = in->value.type;
            else if (in->op == 2) stack[top++] = m->args[in->arg].type;
            else if ((in->op >= 3 && in->op <= 9) || in->op >= 18) stack[top++] = in->op <= 5 ? STRING : NUMBER;
            else {
                int b = stack[--top];
                stack[top-1] = comparison_type(in->op,stack[top-1],b);
            }
        }
        if (m->ntests && stack[0] != BOOLEAN) Rf_error("Predicate must return a boolean");
    }
    m->remaining = Rf_asReal(budget);
    if (!R_FINITE(m->remaining) || m->remaining < 0) Rf_error("Invalid native query budget");
    m->ordered = 1;
    return p;
}

/* The resident path keeps both posting families in contiguous integer
 * arrays, ordered by UTF-8 start and preorder ID. The text hash stores
 * source node IDs, so it never interns spellings into R's string pool. */
static char packed_tag;
typedef struct {
    int n, nkind, hash_size, *first, *next, *last, *ordinal;
    int *kind_ids, *kind_end, *text_ids, *text_end;
    int *kind_offsets, *text_offsets, *text_key;
} PackedIndex;
typedef struct { int start, node; } Entry;

static int by_position(const void *a, const void *b) {
    const Entry *left = a, *right = b;
    if (left->start != right->start) return left->start < right->start ? -1 : 1;
    return left->node < right->node ? -1 : left->node > right->node;
}

static size_t packed_layout(PackedIndex *p, int *data, int n) {
    p->n = n; p->nkind = query_kind_count(); p->hash_size = 2;
    while (p->hash_size < 2 * n) p->hash_size *= 2;
    size_t words = (size_t)8 * n + p->nkind + 1 + 2 * p->hash_size + 1;
    if (data) {
        p->first = data; p->next = data + n; p->last = data + 2*n; p->ordinal = data + 3*n;
        p->kind_ids = data + 4*n; p->kind_end = data + 5*n;
        p->text_ids = data + 6*n; p->text_end = data + 7*n;
        p->kind_offsets = data + 8*n;
        p->text_key = p->kind_offsets + p->nkind + 1;
        p->text_offsets = p->text_key + p->hash_size;
    }
    return words;
}

static int text_group(PackedIndex *p, QuerySnapshot *s, const char *text, int length) {
    uint32_t h = UINT32_C(2166136261);
    for (int i = 0; i < length; i++) h = (h ^ (unsigned char)text[i]) * UINT32_C(16777619);
    h = mix(h) & (p->hash_size - 1);
    while (p->text_key[h]) {
        QuerySnapshotNode *key = &s->nodes[p->text_key[h]];
        if (key->text_end - key->text_start == length && !memcmp(text, s->text + key->text_start, length)) break;
        h = (h + 1) & (p->hash_size - 1);
    }
    return (int)h;
}

static void offsets(int *offsets, int *write, int groups) {
    for (int i = 0; i < groups; i++) {
        offsets[i + 1] += offsets[i];
        write[i] = offsets[i];
    }
}

SEXP ls_query_index(SEXP handle) {
    QuerySnapshot *s = query_get_snapshot(handle);
    if (!s || s->count < 1 || s->count > INT_MAX / 16) Rf_error("Native syntax snapshot is unavailable");
    PackedIndex p;
    int n = s->count, nfields = query_field_count();
    size_t words = packed_layout(&p, NULL, n);
    SEXP data = PROTECT(Rf_allocVector(INTSXP, words));
    packed_layout(&p, INTEGER(data), n);
    memset(INTEGER(data), 0, words * sizeof(int));
    int *tail = ALLOC(n, int), *keys = ALLOC(n, int);
    memset(tail, 0, n * sizeof(int));
    Entry *order = ALLOC(n, Entry);
    int sorted = 1;
    for (int i = 1; i <= n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        QuerySnapshotNode *v = &s->nodes[i];
        if ((i == 1 ? v->parent != 0 : !present_id(v->parent, i-1)) || v->kind >= p.nkind ||
                v->field >= nfields || v->start < 0 || v->end < v->start || v->end > s->bytes ||
                v->text_start < 0 || v->text_end < v->text_start || v->text_end > s->bytes)
            Rf_error("Invalid resident syntax node");
        if (v->parent) {
            int parent = v->parent-1, prev = tail[parent];
            if (prev) p.next[prev-1] = i;
            else p.first[parent] = i;
            tail[parent] = i;
        }
        p.last[i-1] = i;
        int key = text_group(&p, s, s->text + v->text_start, v->text_end - v->text_start);
        p.text_key[key] = i; keys[i-1] = key;
        p.text_offsets[key+1]++; p.kind_offsets[v->kind+1]++;
        order[i-1] = (Entry){v->start,i};
        if (i > 1 && order[i-2].start > v->start) sorted = 0;
    }
    for (int i = n; i > 1; i--) {
        int parent = s->nodes[i].parent-1;
        if (p.last[i-1] > p.last[parent]) p.last[parent] = p.last[i-1];
    }
    p.ordinal[0] = 1;
    int *seen = ALLOC(nfields,int), *counts = ALLOC(nfields,int);
    memset(seen,0,nfields*sizeof(int));
    for (int i = 1; i <= n; i++) {
        for (int child = p.first[i-1]; child; child = p.next[child-1]) {
            int field = s->nodes[child].field;
            if (seen[field] != i) { seen[field] = i; counts[field] = 0; }
            p.ordinal[child-1] = ++counts[field];
        }
    }
    if (!sorted) qsort(order, n, sizeof(*order), by_position);
    int *kind_at = ALLOC(p.nkind,int), *text_at = ALLOC(p.hash_size,int);
    offsets(p.kind_offsets,kind_at,p.nkind); offsets(p.text_offsets,text_at,p.hash_size);
    for (int i = 0; i < n; i++) {
        int id = order[i].node, k = s->nodes[id].kind, t = keys[id-1];
        int at = kind_at[k]++, end = s->nodes[id].end;
        p.kind_ids[at] = id;
        p.kind_end[at] = at == p.kind_offsets[k] || p.kind_end[at-1] < end ? end : p.kind_end[at-1];
        at = text_at[t]++;
        p.text_ids[at] = id;
        p.text_end[at] = at == p.text_offsets[t] || p.text_end[at-1] < end ? end : p.text_end[at-1];
    }
    SEXP owned = PROTECT(Rf_allocVector(VECSXP,2));
    SET_VECTOR_ELT(owned,0,handle); SET_VECTOR_ELT(owned,1,data);
    SEXP ptr = R_MakeExternalPtr(&packed_tag,R_NilValue,owned);
    UNPROTECT(2);
    return ptr;
}

typedef struct { const int *ids, *ends; int lo, hi; } Candidates;
static Candidates candidates(QuerySnapshot *s, PackedIndex *p, SEXP seed, SEXP pool, const Value *args, int nargs) {
    if (TYPEOF(seed) != VECSXP || XLENGTH(seed) != 3) Rf_error("Invalid native seed");
    SEXP kind = VECTOR_ELT(seed,0), texts = VECTOR_ELT(seed,1), bounds = VECTOR_ELT(seed,2);
    Candidates c = {NULL,NULL,0,s->count};
    if (kind != R_NilValue) {
        if (TYPEOF(kind) != STRSXP || XLENGTH(kind) != 1) Rf_error("Invalid seed kind");
        int k = symbol_key(STRING_ELT(kind,0),0);
        if (k < 0) { c.hi = 0; return c; }
        c = (Candidates){p->kind_ids,p->kind_end,p->kind_offsets[k],p->kind_offsets[k+1]};
    }
    if (TYPEOF(texts) == STRSXP && XLENGTH(texts) == 1) {
        SEXP literal = STRING_ELT(texts,0);
        int t = text_group(p,s,CHAR(literal),LENGTH(literal));
        int lo = p->text_offsets[t], hi = p->text_offsets[t+1];
        if (!c.ids || hi - lo < c.hi - c.lo) c = (Candidates){p->text_ids,p->text_end,lo,hi};
    }
    if (!c.ids || bounds == R_NilValue) return c;
    SEXP dim = Rf_getAttrib(bounds,R_DimSymbol);
    if (TYPEOF(bounds) != INTSXP || TYPEOF(dim) != INTSXP || XLENGTH(dim) != 2 ||
            INTEGER(dim)[1] != 3 || INTEGER(dim)[0] < 0 || INTEGER(dim)[0] > MAX_PRED)
        Rf_error("Invalid native seed bounds");
    int n = INTEGER(dim)[0];
    for (int i = 0; i < n && c.lo < c.hi; i++) {
        int op = INTEGER(bounds)[i], src = INTEGER(bounds)[n+i], slot = INTEGER(bounds)[2*n+i];
        if (!present_id(op,4) || !present_id(src,2)) Rf_error("Invalid native seed predicate");
        if (src == 2 && !present_id(slot,nargs)) Rf_error("Invalid seed parameter slot");
        Value limit = src == 1 ? scalar(operand(pool,slot)) : args[slot-1];
        if (limit.type != NUMBER) Rf_error("Expected a numeric range bound");
        int lo = c.lo, hi = c.hi;
        while (lo < hi) {
            int mid = lo + (hi-lo)/2;
            int value = op <= 2 ? s->nodes[c.ids[mid]].start : c.ends[mid];
            if (value < limit.number || ((op == 2 || op == 3) && value == limit.number)) lo = mid+1;
            else hi = mid;
        }
        if (op <= 2) c.hi = lo; else c.lo = lo;
    }
    return c;
}

SEXP ls_query_match(SEXP ptr, SEXP vm, SEXP args, SEXP budget, SEXP output, SEXP cache) {
    if (TYPEOF(ptr) != EXTPTRSXP || R_ExternalPtrAddr(ptr) != &packed_tag)
        Rf_error("Native posting index is unavailable in this process");
    SEXP owned = R_ExternalPtrProtected(ptr);
    Machine m = {0};
    m.snapshot = query_get_snapshot(VECTOR_ELT(owned,0));
    if (!m.snapshot) Rf_error("Native syntax snapshot is unavailable");
    PackedIndex p;
    m.n = m.snapshot->count;
    packed_layout(&p, INTEGER(VECTOR_ELT(owned,1)), m.n);
    m.first = p.first; m.next = p.next; m.last = p.last; m.ordinal = p.ordinal;
    /* Keep the program alive for this call even if an interrupt/finalizer
     * runs another query and evicts the entry. */
    SEXP owner = PROTECT(prepared_query(vm,cache,1,&m));
    Prepared *plan = prepare(&m,owner,args,budget);
    Candidates c = candidates(m.snapshot,&p,plan->seed,plan->pool,m.args,Rf_length(plan->params));
    for (int i = c.lo; i < c.hi; i++) {
        m.root = c.ids ? c.ids[i] : i+1;
        if (!spend(&m,1)) break;
        run(&m,0,m.root,NULL,0,0);
        if (m.exhausted) break;
    }
    SEXP result = m.exhausted ? R_NilValue : result_columns(&m, output);
    UNPROTECT(1); /* owner */
    return result;
}

/* Concrete parser rows retain punctuation, comments and expr wrappers. The
 * view borrows the immutable token/position columns and stores only integer
 * traversal links, stable original row IDs and source-order kind postings. */
static unsigned kind_bucket(SEXP token) {
    const unsigned char *s = (const unsigned char *)CHAR(token);
    uint32_t hash = UINT32_C(2166136261);
    for (; *s; s++) hash = (hash ^ *s) * UINT32_C(16777619);
    return hash % KIND_BUCKETS;
}

SEXP ls_query_rows_index(SEXP syntax) {
    SEXP inputs = PROTECT(Rf_allocVector(VECSXP, RAW_INPUTS + 1));
    int n = Rf_length(column(syntax, "token", STRSXP, -1));
    if (n > (INT_MAX - KIND_BUCKETS) / RAW_ARRAYS) Rf_error("Concrete syntax tree too large");
    for (int k = 0; k < RAW_INPUTS; k++) {
        SEXP col = column(syntax, raw_columns[k], k <= RAW_TEXT ? STRSXP : INTSXP,
            k == ROOTS || k == CHILDREN ? -1 : n);
        SET_VECTOR_ELT(inputs, k, col);
    }
    SEXP storage = Rf_allocVector(INTSXP, n * RAW_ARRAYS + KIND_BUCKETS);
    SET_VECTOR_ELT(inputs, RAW_INPUTS, storage);
    int *v[RAW_ARRAYS], *data = INTEGER(storage);
    memset(data, 0, (n * RAW_ARRAYS + KIND_BUCKETS) * sizeof(int));
    for (int k = 0; k < RAW_ARRAYS; k++) v[k] = data + n * k;
    int *buckets = data + n * RAW_ARRAYS;
    SEXP token = VECTOR_ELT(inputs, RAW_KIND), roots = VECTOR_ELT(inputs, ROOTS);
    const int *up = INTEGER(VECTOR_ELT(inputs, RAW_PARENT));
    const int *start = INTEGER(VECTOR_ELT(inputs, CHILD_START)), *end = INTEGER(VECTOR_ELT(inputs, CHILD_END));
    SEXP children = VECTOR_ELT(inputs, CHILDREN);
    int nchildren = Rf_length(children), top = 0, count = 0;
    int *stack = ALLOC(n+1, int), *tail = ALLOC(n+1, int);
    memset(tail, 0, (n+1) * sizeof(int));
    if (XLENGTH(roots) > n) Rf_error("Invalid root count");
    for (int i = Rf_length(roots); i > 0; i--) stack[top++] = INTEGER(roots)[i-1];
    while (top) {
        int row = stack[--top], id = ++count;
        if ((id & 16383) == 0) R_CheckUserInterrupt();
        if (!present_id(row, n) || v[PREORDER][row-1] || id > n) Rf_error("Invalid concrete syntax tree");
        v[ORIGINAL][id-1] = row;
        v[PREORDER][row-1] = id;
        int p = up[row-1];
        if (p < 0 || p > n || (p && !v[PREORDER][p-1])) Rf_error("Invalid concrete parent");
        p = p ? v[PREORDER][p-1] : 0;
        v[UP][id-1] = p;
        int previous = tail[p];
        if (previous) v[NEXT][previous-1] = id;
        else if (p) v[FIRST][p-1] = id;
        v[PREV][id-1] = previous;
        v[ORDINAL][id-1] = previous ? v[ORDINAL][previous-1] + 1 : 1;
        v[LAST][id-1] = id;
        tail[p] = id;
        int a = start[row-1], b = end[row-1];
        if (a < 1 || a > nchildren + 1 || b < a-1 || b > nchildren || b-a+1 > n-top)
            Rf_error("Invalid concrete child interval");
        for (int j = b; j >= a; j--) stack[top++] = INTEGER(children)[j-1];
    }
    if (count != n) Rf_error("Unreachable concrete syntax rows");
    for (int id = n; id > 0; id--) {
        int p = v[UP][id-1];
        if (p && v[LAST][p-1] < v[LAST][id-1]) v[LAST][p-1] = v[LAST][id-1];
        unsigned bucket = kind_bucket(STRING_ELT(token, v[ORIGINAL][id-1]-1));
        v[KIND_NEXT][id-1] = buckets[bucket];
        buckets[bucket] = id;
    }
    SEXP ptr = R_MakeExternalPtr(&raw_tag, R_NilValue, inputs);
    UNPROTECT(1);
    return ptr;
}

enum { ROW_CACHE_ENTRIES = 8, ROW_CACHE_BYTES = 16 * 1024 * 1024 };

/* Charge the native adjacency and all borrowed column-vector payloads.
 * Strings are interned by R; charging their spellings per occurrence is a
 * conservative approximation when many rows share the same string. */
static double row_index_bytes(SEXP ptr) {
    SEXP input = R_ExternalPtrProtected(ptr);
    if (TYPEOF(input) != VECSXP || XLENGTH(input) != RAW_INPUTS+1)
        Rf_error("Invalid cached syntax index");
    double bytes = (RAW_INPUTS+2) * 128.;
    for (int k = 0; k <= RAW_INPUTS; k++) {
        SEXP col = VECTOR_ELT(input,k);
        R_xlen_t n = XLENGTH(col);
        if (k == RAW_TEXT || k == RAW_KIND) {
            bytes += (double)n * sizeof(SEXP);
            for (R_xlen_t i = 0; i < n; i++) bytes += LENGTH(STRING_ELT(col,i)) + 1.;
        } else bytes += (double)n * sizeof(int);
    }
    return bytes;
}

/* Only the active entry can exceed the aggregate budget. This makes a
 * large document's successive queries reuse one index; opening/querying
 * any newer revision evicts that large entry. No handles cross workers. */
SEXP ls_query_cached_rows(SEXP syntax, SEXP cache) {
    if (TYPEOF(cache) != ENVSXP) return ls_query_rows_index(syntax);
    SEXP key = Rf_install("native_rows"), bytes_key = Rf_install("native_row_bytes");
#if R_VERSION >= R_Version(4, 5, 0)
    SEXP entries = PROTECT(R_getVarEx(key, cache, FALSE, R_NilValue));
#else
    SEXP entries = PROTECT(Rf_findVarInFrame(cache, key));
#endif
    SEXP sizes = PROTECT(TYPEOF(entries) == VECSXP ? Rf_getAttrib(entries,bytes_key) : R_NilValue);
    SEXP cols[RAW_INPUTS];
    for (int k = 0; k < RAW_INPUTS; k++)
        cols[k] = column(syntax, raw_columns[k], k <= RAW_TEXT ? STRSXP : INTSXP, -1);
    if (TYPEOF(entries) == VECSXP && XLENGTH(entries) == ROW_CACHE_ENTRIES &&
            TYPEOF(sizes) == REALSXP && XLENGTH(sizes) == ROW_CACHE_ENTRIES) {
        for (int i = 0; i < ROW_CACHE_ENTRIES; i++) {
            SEXP ptr = VECTOR_ELT(entries,i);
            if (TYPEOF(ptr) != EXTPTRSXP || R_ExternalPtrAddr(ptr) != &raw_tag) continue;
            SEXP inputs = R_ExternalPtrProtected(ptr);
            int k = 0;
            while (k < RAW_INPUTS && VECTOR_ELT(inputs,k) == cols[k]) k++;
            if (k == RAW_INPUTS) {
                if (i) {
                    double bytes = REAL(sizes)[i];
                    for (int j = i; j > 0; j--) {
                        SET_VECTOR_ELT(entries,j,VECTOR_ELT(entries,j-1));
                        REAL(sizes)[j] = REAL(sizes)[j-1];
                    }
                    SET_VECTOR_ELT(entries,0,ptr);
                    REAL(sizes)[0] = bytes;
                }
                UNPROTECT(2);
                return ptr;
            }
        }
    } else {
        UNPROTECT(2);
        entries = PROTECT(Rf_allocVector(VECSXP,ROW_CACHE_ENTRIES));
        sizes = PROTECT(Rf_allocVector(REALSXP,ROW_CACHE_ENTRIES));
        memset(REAL(sizes),0,ROW_CACHE_ENTRIES*sizeof(double));
        Rf_setAttrib(entries,bytes_key,sizes);
        Rf_defineVar(key,entries,cache);
    }
    SEXP index = PROTECT(ls_query_rows_index(syntax));
    double cost = row_index_bytes(index), retained = cost;
    int keep = 0;
    while (keep+1 < ROW_CACHE_ENTRIES && VECTOR_ELT(entries,keep) != R_NilValue &&
            retained + REAL(sizes)[keep] <= ROW_CACHE_BYTES) {
        retained += REAL(sizes)[keep];
        keep++;
    }
    for (int i = ROW_CACHE_ENTRIES-1; i > keep; i--) {
        SET_VECTOR_ELT(entries,i,R_NilValue);
        REAL(sizes)[i] = 0;
    }
    for (int i = keep; i > 0; i--) {
        SET_VECTOR_ELT(entries,i,VECTOR_ELT(entries,i-1));
        REAL(sizes)[i] = REAL(sizes)[i-1];
    }
    SET_VECTOR_ELT(entries,0,index);
    REAL(sizes)[0] = cost;
    UNPROTECT(3);
    return index;
}

static SEXP match_rows(SEXP ptr, SEXP vm, SEXP args, SEXP budget, SEXP output, SEXP roots, SEXP cache) {
    if (TYPEOF(ptr) != EXTPTRSXP || R_ExternalPtrAddr(ptr) != &raw_tag) Rf_error("Unavailable concrete query index");
    Machine m = {0};
    SEXP input = R_ExternalPtrProtected(ptr);
    m.kind = VECTOR_ELT(input, RAW_KIND);
    m.text = VECTOR_ELT(input, RAW_TEXT);
    int n = m.n = Rf_length(m.kind);
    int *data = INTEGER(VECTOR_ELT(input, RAW_INPUTS));
    m.original = data + ORIGINAL*n; m.parent = data + UP*n; m.first = data + FIRST*n;
    m.prev = data + PREV*n; m.next = data + NEXT*n; m.last = data + LAST*n; m.ordinal = data + ORDINAL*n;
    for (int k = 0; k < 4; k++) m.coords[k] = INTEGER(VECTOR_ELT(input, LINE1+k));
    SEXP owner = PROTECT(prepared_query(vm,cache,0,&m));
    Prepared *plan = prepare(&m,owner,args,budget);
    SEXP kinds = operand(plan->seed,1);
    if (roots != R_NilValue) {
        if (TYPEOF(roots) != INTSXP) Rf_error("Expected integer root rows");
        for (R_xlen_t i = 0; i < XLENGTH(roots) && !m.exhausted; i++) {
            int row = INTEGER(roots)[i];
            if (!present_id(row,n)) continue;
            m.root = data[PREORDER*n+row-1];
            run(&m, 0, m.root, NULL, 0, 0);
        }
    } else if (kinds != R_NilValue) {
        if (TYPEOF(kinds) != STRSXP) Rf_error("Invalid kind seed");
        int seen[KIND_BUCKETS] = {0};
        for (R_xlen_t k = 0; k < XLENGTH(kinds); k++) {
            unsigned bucket = kind_bucket(STRING_ELT(kinds,k));
            if (seen[bucket]++) continue;
            for (int i = data[RAW_ARRAYS*n+bucket]; i && !m.exhausted; i = data[KIND_NEXT*n+i-1]) {
                m.root = i;
                run(&m, 0, i, NULL, 0, 0);
            }
        }
    } else {
        for (int i = 1; i <= n && !m.exhausted; i++) {
            m.root = i;
            run(&m, 0, i, NULL, 0, 0);
        }
    }
    SEXP result = m.exhausted ? R_NilValue : result_columns(&m,output);
    UNPROTECT(1); /* owner */
    return result;
}

SEXP ls_query_match_rows(SEXP ptr, SEXP vm, SEXP args, SEXP budget, SEXP output, SEXP roots, SEXP cache) {
    return match_rows(ptr,vm,args,budget,output,roots,cache);
}

/* Built-in source queries acquire the row index, bind request parameters and
 * execute the prepared plan in one call. Preserve original row anchors, the
 * trusted work limit, typed empty columns, and the common result ordering. */
SEXP ls_query_select_rows(SEXP syntax, SEXP plan, SEXP params, SEXP roots, SEXP cache) {
    SEXP vm = plan_field(plan,"vm"), profile = plan_field(plan,"profile");
    if (TYPEOF(profile) != STRSXP || XLENGTH(profile) != 1 || !strcmp(CHAR(STRING_ELT(profile,0)),"portable"))
        Rf_error("Query vocabulary and snapshot differ");
    SEXP names = plan_field(plan,"columns");
    if (TYPEOF(names) != STRSXP) Rf_error("Invalid result columns");
    SEXP index = PROTECT(ls_query_cached_rows(syntax,cache));
    SEXP budget = PROTECT(Rf_ScalarReal(1e9));
    SEXP ids = PROTECT(roots == R_NilValue ? R_NilValue : Rf_coerceVector(roots,INTSXP));
    SEXP result = PROTECT(match_rows(index,vm,params,budget,plan_field(plan,"render"),ids,cache));
    if (result != R_NilValue) {
        if (TYPEOF(result) != VECSXP || !XLENGTH(result) || XLENGTH(result) != XLENGTH(names)) Rf_error("Invalid query result");
        int rows = Rf_length(VECTOR_ELT(result,0));
        SEXP rn = PROTECT(Rf_allocVector(INTSXP,rows ? 2 : 0));
        if (rows) { INTEGER(rn)[0] = NA_INTEGER; INTEGER(rn)[1] = -rows; }
        Rf_setAttrib(result,R_NamesSymbol,names);
        Rf_setAttrib(result,R_RowNamesSymbol,rn);
        Rf_setAttrib(result,R_ClassSymbol,Rf_mkString("data.frame"));
        UNPROTECT(1);
    }
    UNPROTECT(4);
    return result;
}

/* Lower an anchored, unfiltered child projection directly to its contiguous
 * adjacency slice, including on compact worker snapshots. */
SEXP ls_query_children(SEXP starts, SEXP ends, SEXP children, SEXP root) {
    int row = Rf_asInteger(root);
    if (TYPEOF(starts) != INTSXP || TYPEOF(ends) != INTSXP || TYPEOF(children) != INTSXP ||
            !present_id(row, Rf_length(starts)) || XLENGTH(starts) != XLENGTH(ends))
        Rf_error("Invalid syntax child projection");
    int first = INTEGER(starts)[row - 1], last = INTEGER(ends)[row - 1];
    if (first < 1 || last < first - 1 || last > XLENGTH(children)) Rf_error("Invalid child interval");
    int n = last - first + 1;
    SEXP result = PROTECT(Rf_allocVector(INTSXP, n));
    if (n) {
        int *out = INTEGER(result);
        const int *input = INTEGER(children) + first - 1;
        while (n > 16384) {
            memcpy(out, input, 16384 * sizeof(int));
            R_CheckUserInterrupt();
            out += 16384;
            input += 16384;
            n -= 16384;
        }
        memcpy(out, input, (size_t)n * sizeof(int));
    }
    UNPROTECT(1);
    return result;
}
