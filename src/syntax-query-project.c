/* Project either parser's rows in one pass over compact adjacency. Names and
 * raw literal spellings are materialized once after the traversal succeeds. */
#include "syntax-query.h"
#include <stdlib.h>
#include <ctype.h>
#include <string.h>
#include <stdbool.h>

enum { MAX_ROWS = 65536, MAX_BYTES = 262144 };
typedef enum {
    PROGRAM, ASSIGN, CALL, ARG, MEMBER, NS, BINARY, UNARY, BLOCK, GROUP, FN,
    PARAM, SUB, ID, STR, NUM, CONST, PLACEHOLDER, IF, FOR, WHILE, REPEAT, CONTROL, NKIND
} Kind;
typedef enum {
    ROOT, QUERY_BODY, TARGET, VALUE, CALLEE, ARGUMENT, NAME, RECEIVER, PACKAGE, LEFT, RIGHT,
    PARAMETER, DEFAULT, CONDITION, CONSEQUENCE, ALTERNATIVE, VARIABLE, SEQUENCE, NFIELD
} Field;
static const char *kinds[] = {"program","assignment","call","argument","member","namespace",
    "binary","unary","block","group","function_def","parameter","subscript","identifier","string",
    "number","constant","placeholder","conditional","for_loop","while_loop","repeat_loop","loop_control"};
static const char *fields[] = {"","body","target","value","callee","argument","name","receiver",
    "package","left","right","parameter","default","condition","consequence","alternative","variable","sequence"};

typedef struct {
    const char *kind, *field;
    int start, end, first, count;
    bool terminal;
} Raw;
typedef struct { int parent, start, end, spelling; Kind kind; Field field; } Row;
typedef struct {
    bool ts, accepted;
    const char *src, *error;
    int bytes, count, capacity;
    Raw *raw;
    Row *rows;
    int *children, *origins;
} Context;

static bool eq(const char *a, const char *b) { return strcmp(a, b) == 0; }
static bool text_is(Context *c, int row, const char *text) {
    Raw *r = &c->raw[row];
    size_t length = strlen(text);
    return r->end - r->start == (int)length && !memcmp(c->src + r->start, text, length);
}
static int emit(Context *c, int parent, Field field, Kind kind, int start, int end, int spelling) {
    if (c->count >= c->capacity) { c->error = "portable node budget"; return 0; }
    int id = ++c->count;
    c->rows[id] = (Row){parent, start, end, spelling, kind, field};
    return id;
}
static int node(Context *c, int row, int parent, Field field, Kind kind, int spelling) {
    int id = emit(c, parent, field, kind, c->raw[row].start, c->raw[row].end, spelling);
    if (id && c->origins) c->origins[id] = row;
    return id;
}
static bool r_expr(const char *kind) { return eq(kind, "expr") || eq(kind, "expr_or_assign_or_help"); }
static void visit(Context *c, int row, int parent, Field field, int depth);

static bool left_assign(Context *c, int row) {
    return text_is(c,row,"<-") || text_is(c,row,"<<-") || text_is(c,row,":=");
}
static void binary(Context *c, int row, int parent, Field field, int lhs, int op, int rhs, int depth) {
    if (!lhs || !op || !rhs) { c->error = "operator missing operand"; return; }
    int enclosing_op = c->rows[parent].spelling;
    if ((text_is(c,op,"=") && left_assign(c,enclosing_op)) ||
            (left_assign(c,op) && text_is(c,enclosing_op,"="))) {
        c->error = "mixed assignment precedence";
        return;
    }
    Kind kind = BINARY;
    Field left = LEFT, right = RIGHT;
    if (text_is(c,op,"<-") || text_is(c,op,"<<-") || text_is(c,op,"=")) {
        kind = ASSIGN; left = TARGET; right = VALUE;
    } else if (text_is(c,op,"->") || text_is(c,op,"->>")) {
        kind = ASSIGN; left = VALUE; right = TARGET;
    } else if (text_is(c,op,"$") || text_is(c,op,"@")) {
        kind = MEMBER; left = RECEIVER; right = NAME;
    } else if (text_is(c,op,"::") || text_is(c,op,":::")) {
        kind = NS; left = PACKAGE; right = NAME;
    }
    int id = node(c,row,parent,field,kind,op);
    visit(c,lhs,id,left,depth+1);
    visit(c,rhs,id,right,depth+1);
}
static int by_field(Context *c, int row, const char *field) {
    Raw *r = &c->raw[row];
    for (int i = 0; i < r->count; i++) {
        int child = c->children[r->first + i];
        if (eq(c->raw[child].field, field)) return child;
    }
    return 0;
}
static void slots(Context *c, const int *items, int length, int close, int parent, bool formal, int depth) {
    if (!length) return;
    Field tag = formal ? PARAMETER : ARGUMENT;
    Kind kind = formal ? PARAM : ARG;
    int begin = 0;
    for (int i = 0; i <= length && !c->error; i++) {
        int anchor = i == length ? close : items[i];
        if (i < length && !eq(c->raw[anchor].kind, c->ts ? "comma" : "','")) continue;
        int n = i - begin;
        if (!n) {
            if (formal) { c->error = "empty formal parameter"; return; }
            emit(c,parent,tag,kind,c->raw[anchor].start,c->raw[anchor].start,0);
        } else {
            int first = items[begin], name = 0, value = 0;
            int id = emit(c,parent,tag,kind,c->raw[first].start,c->raw[items[i-1]].end,0);
            if (c->ts) {
                if (n != 1 || !eq(c->raw[first].kind, formal ? "parameter" : "argument")) {
                    c->error = "unrecognized slot"; return;
                }
                name = by_field(c,first,"name");
                value = by_field(c,first,formal ? "default" : "value");
            } else if (n == 1) {
                if (formal) name = first; else value = first;
            } else if ((n == 2 || n == 3) &&
                    eq(c->raw[items[begin+1]].kind, formal ? "EQ_FORMALS" : "EQ_SUB")) {
                name = first;
                if (n == 3) value = items[begin+2];
            } else { c->error = "unrecognized argument or formal"; return; }
            if (name) visit(c,name,id,NAME,depth+1);
            if (value) visit(c,value,id,formal ? DEFAULT : VALUE,depth+1);
        }
        begin = i + 1;
    }
}
static void ts_slots(Context *c, int row, int id, bool formal, int depth) {
    Raw *r = &c->raw[row];
    if (r->count < 2) { c->error = "unrecognized delimiters"; return; }
    const int *items = c->children + r->first;
    slots(c,items+1,r->count-2,items[r->count-1],id,formal,depth);
}

static void ts_visit(Context *c, int row, int parent, Field field, int depth) {
    Raw *r = &c->raw[row];
    const char *k = r->kind;
    Kind leaf = NKIND;
    if (eq(k,"identifier") || eq(k,"dots") || eq(k,"dot_dot_i")) leaf = text_is(c,row,"_") ? PLACEHOLDER : ID;
    else if (eq(k,"string")) leaf = STR;
    else if (eq(k,"float") || eq(k,"integer") || eq(k,"complex")) leaf = NUM;
    else if (eq(k,"true") || eq(k,"false") || eq(k,"na") || eq(k,"inf") || eq(k,"nan") || eq(k,"null")) leaf = CONST;
    else if (eq(k,"next") || eq(k,"break")) leaf = CONTROL;
    if (leaf != NKIND) { node(c,row,parent,field,leaf,row); return; }
    if (eq(k,"binary_operator") || eq(k,"extract_operator") || eq(k,"namespace_operator")) {
        binary(c,row,parent,field,by_field(c,row,"lhs"),by_field(c,row,"operator"),by_field(c,row,"rhs"),depth);
    } else if (eq(k,"call") || eq(k,"subset") || eq(k,"subset2")) {
        bool call = eq(k,"call");
        int args = by_field(c,row,"arguments");
        int id = node(c,row,parent,field,call ? CALL : SUB,call ? 0 : by_field(c,args,"open"));
        visit(c,by_field(c,row,"function"),id,call ? CALLEE : RECEIVER,depth+1);
        ts_slots(c,args,id,false,depth);
    } else if (eq(k,"function_definition")) {
        int id = node(c,row,parent,field,FN,0);
        ts_slots(c,by_field(c,row,"parameters"),id,true,depth);
        visit(c,by_field(c,row,"body"),id,QUERY_BODY,depth+1);
    } else if (eq(k,"braced_expression")) {
        int id = node(c,row,parent,field,BLOCK,0);
        for (int i = 0; i < r->count; i++) {
            int child = c->children[r->first+i];
            if (eq(c->raw[child].field,"body")) visit(c,child,id,QUERY_BODY,depth+1);
        }
    } else if (eq(k,"parenthesized_expression") || eq(k,"unary_operator")) {
        bool group = eq(k,"parenthesized_expression");
        int id = node(c,row,parent,field,group ? GROUP : UNARY,group ? 0 : by_field(c,row,"operator"));
        visit(c,by_field(c,row,group ? "body" : "rhs"),id,VALUE,depth+1);
    } else if (eq(k,"if_statement") || eq(k,"while_statement") || eq(k,"for_statement") || eq(k,"repeat_statement")) {
        Kind kind = eq(k,"if_statement") ? IF : eq(k,"while_statement") ? WHILE : eq(k,"for_statement") ? FOR : REPEAT;
        int id = node(c,row,parent,field,kind,0);
        if (kind == IF || kind == WHILE) visit(c,by_field(c,row,"condition"),id,CONDITION,depth+1);
        if (kind == FOR) {
            visit(c,by_field(c,row,"variable"),id,VARIABLE,depth+1);
            visit(c,by_field(c,row,"sequence"),id,SEQUENCE,depth+1);
        }
        if (kind == IF) {
            visit(c,by_field(c,row,"consequence"),id,CONSEQUENCE,depth+1);
            int other = by_field(c,row,"alternative");
            if (other) visit(c,other,id,ALTERNATIVE,depth+1);
        } else visit(c,by_field(c,row,"body"),id,QUERY_BODY,depth+1);
    } else c->error = "unsupported Tree-sitter node";
}

static void r_visit(Context *c, int row, int parent, Field field, int depth) {
    Raw *r = &c->raw[row];
    const char *k = r->kind;
    if (r->terminal) {
        Kind leaf;
        if (!strncmp(k,"SYMBOL",6) || eq(k,"SLOT")) leaf = ID;
        else if (eq(k,"STR_CONST")) leaf = STR;
        else if (eq(k,"NUM_CONST")) {
            char first = c->src[r->start];
            leaf = first == 'T' || first == 'F' || first == 'N' || first == 'I' ? CONST : NUM;
        } else if (eq(k,"NULL_CONST")) leaf = CONST;
        else if (eq(k,"PLACEHOLDER")) leaf = PLACEHOLDER;
        else if (eq(k,"NEXT") || eq(k,"BREAK")) leaf = CONTROL;
        else { c->error = "unsupported R token"; return; }
        node(c,row,parent,field,leaf,row);
        return;
    }
    const int *items = c->children + r->first;
    int n = r->count;
    if (eq(k,"exprlist")) {
        for (int i = 0; i < n; i++) visit(c,items[i],parent,field,depth+1);
        return;
    }
    if (!r_expr(k) || !n) { c->error = "unsupported R node"; return; }
    if (n == 1) {
        int id = c->count+1;
        visit(c,items[0],parent,field,depth+1);
        /* R binding indexes address the outer expr around a leaf. Preserve
         * that identity directly even when token and expr have equal spans. */
        if (c->origins && !c->error && c->count >= id) c->origins[id] = row;
        return;
    }
    int a = items[0], b = items[1], last = items[n-1];
    const char *first = c->raw[a].kind;
    if (eq(first,"FUNCTION") || text_is(c,a,"\\")) {
        if (n < 4 || !text_is(c,items[n-2],")")) { c->error = "unrecognized formals"; return; }
        int id = node(c,row,parent,field,FN,0);
        slots(c,items+2,n-4,items[n-2],id,true,depth);
        visit(c,last,id,QUERY_BODY,depth+1);
    } else if (eq(first,"IF") || eq(first,"WHILE")) {
        bool cond = eq(first,"IF");
        if (n != 5 && !(cond && n == 7)) { c->error = "unrecognized control statement"; return; }
        int id = node(c,row,parent,field,cond ? IF : WHILE,0);
        visit(c,items[2],id,CONDITION,depth+1);
        visit(c,items[4],id,cond ? CONSEQUENCE : QUERY_BODY,depth+1);
        if (n == 7) visit(c,items[6],id,ALTERNATIVE,depth+1);
    } else if (eq(first,"REPEAT") || eq(first,"FOR")) {
        bool loop = eq(first,"FOR");
        int id = node(c,row,parent,field,loop ? FOR : REPEAT,0);
        if (loop) {
            if (n != 3 || c->raw[b].count != 5) { c->error = "unrecognized for header"; return; }
            const int *header = c->children + c->raw[b].first;
            visit(c,header[1],id,VARIABLE,depth+1);
            visit(c,header[3],id,SEQUENCE,depth+1);
        }
        visit(c,last,id,QUERY_BODY,depth+1);
    } else if (text_is(c,a,"{") && c->raw[a].terminal) {
        int id = node(c,row,parent,field,BLOCK,0);
        for (int i = 1; i < n-1; i++) visit(c,items[i],id,QUERY_BODY,depth+1);
    } else if (n == 3 && text_is(c,a,"(") && c->raw[a].terminal) {
        visit(c,b,node(c,row,parent,field,GROUP,0),VALUE,depth+1);
    } else if (r_expr(first) && c->raw[b].terminal && (text_is(c,b,"(") || text_is(c,b,"[") || text_is(c,b,"[["))) {
        bool call = text_is(c,b,"(");
        int close = n - (text_is(c,b,"[[") ? 2 : 1);
        if (close < 2) { c->error = "unrecognized call or subscript"; return; }
        int id = node(c,row,parent,field,call ? CALL : SUB,call ? 0 : b);
        visit(c,a,id,call ? CALLEE : RECEIVER,depth+1);
        slots(c,items+2,close-2,items[close],id,false,depth);
    } else if (n == 2 && c->raw[a].terminal &&
            (text_is(c,a,"-") || text_is(c,a,"+") || text_is(c,a,"!") || text_is(c,a,"~") || text_is(c,a,"?"))) {
        visit(c,b,node(c,row,parent,field,UNARY,a),VALUE,depth+1);
    } else if (n == 3 && c->raw[b].terminal && (r_expr(first) || eq(first,"SYMBOL_PACKAGE") || eq(first,"STR_CONST"))) {
        binary(c,row,parent,field,a,b,last,depth);
    } else c->error = "unsupported R construct";
}
static void visit(Context *c, int row, int parent, Field field, int depth) {
    if (c->error) return;
    if (!row || depth > 64) { c->error = row ? "projection depth budget" : "missing structural field"; return; }
    if (c->ts) ts_visit(c,row,parent,field,depth); else r_visit(c,row,parent,field,depth);
}

typedef struct { int *lines, *map, count, length; } Boundaries;
static Boundaries r_columns(Context *c) {
    int lines = 1, extra = 0;
    for (int i = 0; i < c->bytes; i++) {
        if (c->src[i] == '\n') lines++;
        else if (!c->accepted && c->src[i] == '\t') extra += 7;
    }
    Boundaries b = {(int*)R_alloc(lines+1,sizeof(int)), (int*)R_alloc(c->bytes+extra+1,sizeof(int)), lines, 0};
    b.lines[0] = b.map[0] = 0;
    int line = 0, at = 0, column = 0;
    while (at < c->bytes) {
        unsigned char ch = (unsigned char)c->src[at];
        if (ch == '\n') {
            at++;
            b.map[++b.length] = at;
            b.lines[++line] = b.length;
            column = 0;
        } else {
            if (!c->accepted && ch == '\t') {
                int padding = 7 - column % 8;
                column += padding;
                while (padding--) b.map[++b.length] = -1;
            }
            at += ch < 0x80 ? 1 : ch < 0xe0 ? 2 : ch < 0xf0 ? 3 : 4;
            if (at > c->bytes) { c->error = "unmapped UTF-8 boundary"; return b; }
            b.map[++b.length] = at;
            column++;
        }
    }
    b.lines[lines] = b.length+1;
    return b;
}
static int offset(Boundaries *b, int line, int column) {
    if (line < 1 || line > b->count || column < 0 || column >= b->lines[line]-b->lines[line-1]) return -1;
    return b->map[b->lines[line-1]+column];
}
static SEXP column(SEXP df, const char *name) {
    if (TYPEOF(df) != VECSXP) return R_NilValue;
    SEXP names = Rf_getAttrib(df, R_NamesSymbol);
    if (TYPEOF(names) != STRSXP || XLENGTH(names) != XLENGTH(df)) return R_NilValue;
    for (int i = 0; i < Rf_length(names); i++)
        if (eq(CHAR(STRING_ELT(names,i)),name)) return VECTOR_ELT(df,i);
    return R_NilValue;
}
static bool array(SEXP x, SEXPTYPE type, int n) { return (SEXPTYPE)TYPEOF(x) == type && XLENGTH(x) == n; }

static bool read_r(Context *c, SEXP data, int *parents, int n) {
    if (!n) {
        for (int i = 0; i < c->bytes; i++) {
            if (!isspace((unsigned char)c->src[i])) { c->error = "missing R parse rows"; return false; }
        }
        return true;
    }
    SEXP id = column(data,"id"), p = column(data,"parent"), token = column(data,"token"),
        terminal = column(data,"terminal"), l1 = column(data,"line1"), l2 = column(data,"line2"),
        c1 = column(data,"col1"), c2 = column(data,"col2");
    if (!array(id,INTSXP,n) || !array(p,INTSXP,n) || !array(token,STRSXP,n) || !array(terminal,LGLSXP,n) ||
            !array(l1,INTSXP,n) || !array(l2,INTSXP,n) || !array(c1,INTSXP,n) || !array(c2,INTSXP,n)) return false;
    int max_id = 0;
    for (int i = 0; i < n; i++) {
        int key = INTEGER(id)[i];
        if (key <= 0 || key > MAX_BYTES*16) return false;
        if (key > max_id) max_id = key;
    }
    int *by_id = (int*)R_alloc(max_id+1,sizeof(int));
    memset(by_id,0,(size_t)(max_id+1)*sizeof(int));
    for (int i = 0; i < n; i++) {
        int key = INTEGER(id)[i];
        if (by_id[key]) return false;
        by_id[key] = i+1;
    }
    Boundaries map = r_columns(c);
    if (c->error) return false;
    const int *row1 = INTEGER(l1), *row2 = INTEGER(l2), *col1 = INTEGER(c1), *col2 = INTEGER(c2);
    for (int i = 0; i < n; i++) {
        Raw *r = &c->raw[i+1];
        if (STRING_ELT(token,i) == NA_STRING || LOGICAL(terminal)[i] == NA_LOGICAL) return false;
        r->kind = CHAR(STRING_ELT(token,i));
        r->terminal = LOGICAL(terminal)[i];
        if (col1[i] < 1) return false;
        r->start = offset(&map,row1[i],col1[i]-1);
        r->end = offset(&map,row2[i],col2[i]);
        int owner = INTEGER(p)[i];
        parents[i+1] = owner > 0 && owner <= max_id ? by_id[owner] : 0;
        if (owner > 0 && !parents[i+1] && !eq(r->kind,"COMMENT")) {
            c->error = "orphaned R parse row"; return false;
        }
    }
    /* A corrupt parent cycle can otherwise appear as an empty forest. Base R
     * rows are in lexical order, so a parent may follow a child in the table. */
    unsigned char *state = (unsigned char*)R_alloc(n+1,1);
    memset(state,0,(size_t)n+1);
    for (int i = 1; i <= n; i++) {
        int node = i;
        while (node && !state[node]) { state[node] = 1; node = parents[node]; }
        if (node && state[node] == 1) return false;
        for (node = i; node && state[node] == 1; node = parents[node]) state[node] = 2;
    }
    return true;
}

const char *query_kind_name(int kind) { return kind >= 0 && kind < NKIND ? kinds[kind] : ""; }
const char *query_field_name(int field) { return field >= 0 && field < NFIELD ? fields[field] : ""; }
int query_kind_count(void) { return NKIND; }
int query_field_count(void) { return NFIELD; }

static SEXP snapshot_tag(void) { return Rf_install("languageserver_query_snapshot"); }
QuerySnapshot *query_get_snapshot(SEXP handle) {
    if (TYPEOF(handle) != EXTPTRSXP || R_ExternalPtrTag(handle) != snapshot_tag()) return NULL;
    return (QuerySnapshot *)R_ExternalPtrAddr(handle);
}
static void dispose_snapshot(SEXP handle) {
    free(R_ExternalPtrAddr(handle));
    R_ClearExternalPtr(handle);
}
static SEXP own_snapshot(Context *c) {
    SEXP result = PROTECT(R_MakeExternalPtr(NULL,snapshot_tag(),R_NilValue));
    R_RegisterCFinalizerEx(result,dispose_snapshot,TRUE);
    size_t node_bytes = ((size_t)c->count+1)*sizeof(QuerySnapshotNode);
    QuerySnapshot *s = malloc(sizeof(*s)+node_bytes+(size_t)c->bytes+1);
    if (!s) Rf_error("Could not allocate syntax snapshot");
    R_SetExternalPtrAddr(result,s);
    s->count = c->count;
    s->bytes = c->bytes;
    s->nodes = (QuerySnapshotNode*)(s+1);
    char *owned_text = (char*)s->nodes+node_bytes;
    s->text = owned_text;
    memcpy(owned_text,c->src,(size_t)c->bytes+1);
    memset(s->nodes,0,sizeof(QuerySnapshotNode));
    for (int i = 1; i <= c->count; i++) {
        Row *r = &c->rows[i];
        Raw *token = &c->raw[r->spelling];
        s->nodes[i] = (QuerySnapshotNode){r->parent,r->start,r->end,token->start,token->end,r->kind,r->field};
    }
    Rf_setAttrib(result,R_ClassSymbol,Rf_mkString("query_snapshot"));
    SEXP status = Rf_install("status");
    Rf_setAttrib(result,status,Rf_mkString("complete"));
    UNPROTECT(1);
    return result;
}

static SEXP project_rows(Context c, int *parents, int n) {
    for (int i = 1; i <= n; i++) {
        Raw *r = &c.raw[i];
        if (r->start < 0 || r->end > c.bytes || r->end < r->start) return Rf_mkString("unmapped source range");
        if (eq(r->kind,"comment") || eq(r->kind,"COMMENT") || eq(r->kind,"';'")) {
            parents[i] = -1;
        } else {
            int p = parents[i];
            if (p && (r->start < c.raw[p].start || r->end > c.raw[p].end)) return Rf_mkString("invalid child range");
            c.raw[p].count++;
        }
    }
    int total = 0;
    for (int i = 0; i <= n; i++) { c.raw[i].first = total; total += c.raw[i].count; c.raw[i].count = 0; }
    c.children = (int*)R_alloc(n+1,sizeof(int));
    for (int i = 1; i <= n; i++) {
        if (parents[i] < 0) continue;
        Raw *parent = &c.raw[parents[i]];
        c.children[parent->first+parent->count++] = i;
    }
    c.capacity = n*2+2 < MAX_ROWS ? n*2+2 : MAX_ROWS;
    c.rows = (Row*)R_alloc(c.capacity+1,sizeof(Row));
    if (c.accepted) {
        c.origins = (int*)R_alloc(c.capacity+1,sizeof(int));
        memset(c.origins,0,(c.capacity+1)*sizeof(int));
    }
    int root = emit(&c,0,ROOT,PROGRAM,0,c.bytes,0);
    Raw *program = &c.raw[c.ts ? 1 : 0];
    for (int i = 0; i < program->count && !c.error; i++)
        visit(&c,c.children[program->first+i],root,QUERY_BODY,0);
    if (c.error) return Rf_mkString(c.error);
    if (!c.accepted) return own_snapshot(&c);
    /* Only the accepted-R adapter exposes this private correspondence.
     * Public portable captures remain local to their snapshot. */
    SEXP out = PROTECT(Rf_allocVector(VECSXP,3));
    SET_VECTOR_ELT(out,0,own_snapshot(&c));
    SEXP rows = PROTECT(Rf_allocVector(INTSXP,c.count));
    SEXP spellings = PROTECT(Rf_allocVector(INTSXP,c.count));
    for (int i = 1; i <= c.count; i++) {
        INTEGER(rows)[i-1] = c.origins[i];
        INTEGER(spellings)[i-1] = c.rows[i].spelling;
    }
    SET_VECTOR_ELT(out,1,rows);
    SET_VECTOR_ELT(out,2,spellings);
    UNPROTECT(3);
    return out;
}

static SEXP snapshot_r(SEXP source, SEXP data, bool accepted) {
    if (TYPEOF(source) != STRSXP || XLENGTH(source) != 1 || STRING_ELT(source, 0) == NA_STRING)
        return Rf_mkString("expected source text");
    Context c = {0};
    c.accepted = accepted;
    c.src = Rf_translateCharUTF8(STRING_ELT(source, 0));
    size_t bytes = strlen(c.src);
    if (bytes > MAX_BYTES) return Rf_mkString("source byte budget");
    c.bytes = (int)bytes;
    SEXP ids = column(data, "id");
    R_xlen_t length = ids == R_NilValue ? 0 : XLENGTH(ids);
    if (length > MAX_ROWS) return Rf_mkString("raw node budget");
    int n = (int)length;
    c.raw = (Raw*)R_alloc(n + 1, sizeof(Raw));
    memset(c.raw, 0, (size_t)(n + 1) * sizeof(Raw));
    int *parents = (int*)R_alloc(n + 1, sizeof(int));
    if (!read_r(&c, data, parents, n)) return Rf_mkString(c.error ? c.error : "invalid parse data");
    return project_rows(c, parents, n);
}

SEXP ls_query_snapshot_r(SEXP source, SEXP data) { return snapshot_r(source,data,false); }

SEXP ls_query_accepted_r(SEXP source, SEXP data) { return snapshot_r(source,data,true); }

typedef struct { TSTreeCursor cursor; Context *ctx; int *parents; int total, visited; } CursorProjection;
static void close_cursor(void *data) {
    CursorProjection *walk = data;
    ts_tree_cursor_delete(&walk->cursor);
}
static SEXP project_cursor(void *data) {
    CursorProjection *walk = data;
    Context *c = walk->ctx;
    int *parents = walk->parents;
    int total = walk->total;
    int stack[128] = {0}, n = 0, depth = 0;
    TSTreeCursor *cursor = &walk->cursor;
    do {
        if (depth >= 128 || n >= total) { c->error = "raw traversal budget"; break; }
        TSNode current = ts_tree_cursor_current_node(cursor);
        Raw *r = &c->raw[++n];
        r->kind = ts_node_type(current);
        r->field = ts_tree_cursor_current_field_name(cursor);
        if (!r->field) r->field = "";
        r->start = ts_node_start_byte(current); r->end = ts_node_end_byte(current);
        parents[n] = stack[depth];
        if (ts_tree_cursor_goto_first_child(cursor)) {
            if (++depth == 128) { c->error = "raw traversal budget"; break; }
            stack[depth] = n;
            continue;
        }
        while (depth && !ts_tree_cursor_goto_next_sibling(cursor)) {
            ts_tree_cursor_goto_parent(cursor);
            depth--;
        }
    } while (depth);
    walk->visited = n;
    return R_NilValue;
}

/* Stream field IDs, ranges and parentage from a live Tree-sitter cursor into
 * native scratch space. The tree remains owned by the foreground DocumentTree;
 * the returned immutable snapshot owns its source and its portable rows. */
SEXP query_snapshot_from_ts(TSTree *tree, const char *source, int bytes) {
    if (!tree) return Rf_mkString("Tree-sitter parse unavailable");
    if (bytes < 0 || bytes > MAX_BYTES) return Rf_mkString("source byte budget");
    for (int i = 0; i < bytes; i++) {
        if (source[i] == '\r') return Rf_mkString("source requires normalized LF boundaries");
        if ((i == 0 || source[i-1] == '\n') && bytes-i >= 5 && !memcmp(source+i,"#line",5) &&
                (i+5 == bytes || isspace((unsigned char)source[i+5]))) return Rf_mkString("source line directive");
    }
    TSNode root = ts_tree_root_node(tree);
    if (ts_node_has_error(root)) return Rf_mkString("Tree-sitter parse error");
    uint32_t total = ts_node_descendant_count(root);
    if (!total || total > MAX_ROWS) return Rf_mkString("raw node budget");
    Context c = {0};
    c.ts = true; c.src = source; c.bytes = bytes;
    c.raw = (Raw*)R_alloc(total+1,sizeof(Raw));
    memset(c.raw,0,(size_t)(total+1)*sizeof(Raw));
    int *parents = (int*)R_alloc(total+1,sizeof(int));
    CursorProjection walk = {ts_tree_cursor_new(root),&c,parents,(int)total,0};
    R_ExecWithCleanup(project_cursor,&walk,close_cursor,&walk);
    return c.error ? Rf_mkString(c.error) : project_rows(c,parents,walk.visited);
}
