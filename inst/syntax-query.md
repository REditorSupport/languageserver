# Querying syntax

The package exports three functions for working with portable source snapshots. Compile a rule with `syntax_query_compile(text)`, build a reusable index with
`syntax_query_index(source, parser = "r")` or `parser = "tree-sitter"`, and
call `syntax_query_run(plan, index, params)`. The internal API returns a status
and a data frame of projected columns. A complete empty answer, an unavailable
parse and an exhausted work budget have distinct statuses.

```r
select(assignment(target = identifier()@name,
                  value = function_def(body = node()@body))@decl,
       name = text(name), first = start(decl), last = end(body))
```

The portable vocabulary includes programs, blocks, assignments with target and
value roles in either direction, unary and binary operators, groups, namespace
and member accesses, subscripts, calls, arguments, functions, parameters,
conditionals, loops, and literals. Arguments retain empty slots and distinguish
an absent value from an explicit NULL. A named edge matches an immediate child
with that role. Extra children are allowed. A positional string or literal
`c(...)` filters raw spelling. All byte intervals are zero-based, half open,
and refer to LF-normalized UTF-8 source. LSP conversion belongs to the document.

The concrete `r_node()` vocabulary addresses the full accepted parse data,
including comments, delimiters and equal-span expression wrappers. Its first
argument selects token kinds. Its optional `.text` selects spelling. Concrete
queries run over `syntax_query_for_rows(syntax)`. Captures can return
`row`, `line`, `col`, `end_line`, and `end_col` with the owning table's
coordinates. Existing row IDs may anchor a query before traversal.

```r
select(r_node("SYMBOL_FUNCTION_CALL", .parent=r_node("expr")@head)@name,
       call_head=row(head), name=text(name), line=line(name))
```

Patterns support child, descendant, parent and ancestor axes (`.child`, `.desc`,
`.parent`, `.ancestor`). Concrete trees also support adjacent and transitive
sibling axes (`.prev`, `.next`, `.before`, `.after`), and adjacency ignoring
comments (`.prev_code`, `.next_code`). `either(P,Q)` accepts alternatives
binding the same names. An `absent(P)` edge requires zero witnesses, and cannot
bind a capture. Repeated capture names unify by node identity. Unordered
independent child constraints may use the same node. Use ordinal comparisons
to express ordered distinct argument slots.

`where` supports typed scalars, `param("key")`, capture properties,
equality and numeric comparisons, and boolean conjunction/disjunction. Output
properties are computed in C after deduplicating underlying capture tuples.
Ordering uses earliest matching root then captured nodes, all in preorder.
Distinct occurrences of the same spelling stay distinct.

Both parser adapters use a shared native instruction interpreter. The hot path
selects indexed candidates, walks native adjacency or contiguous subtree
intervals, and emits only the requested columns. Compiled rules can outlive a
snapshot. An accepted row index borrows the worker's token/position columns
and rehydrates lazily in a receiving process. A retained Tree-sitter document
caches the index until a successful edit. Older snapshot handles retain their
own immutable source. Package identity, dispatch, binding resolution and edit
validation use the resulting syntax facts.

The portable view declines malformed or unsupported input, source-map directives
and unparenthesized mixed assignment precedence that differs between parsers.
The concrete adapter retains the accepted parser's full rows for consumers
that require exact R grammar behavior. The native retained-tree services can
also supply bounded structural results before a worker accepts an edit.

## Provider integration

The server builds query-derived records at the point where each provider family
can reuse them. Local definition, hover, signature, completion, references,
highlight and rename share declaration and use indexes. Selection, folding,
document and workspace symbols, semantic tokens, inline values, inlay hints,
links, colors, linked editing and code lenses consume structural projections.
Call and type hierarchy, type definition, implementations, code actions and
refactorings use captured call sites, declarations, class records or edit
boundaries. The server retains lexical and package resolution, LSP conversion,
rankings, edit validation, and external formatting and diagnostic backends.

Workspace scans can also query native R language objects. The executor recognizes
single node selections, direct child selections and excluded ancestor patterns
and can stream over original expressions without producing a second tree.
Source edges, indirect argument tags, assignments, class declarations, members
and method registrations share these operations. Older XML-only snapshots are
adapted where the original parse rows are unavailable. Bounded Tree-sitter
cursor operations remain for pending and incomplete edits, where recovering
concrete delimiters or reproducing R's selection wrappers requires additional
information.


Repeated queries reuse prepared native instructions within a process. A worker
receiving a serialized R plan prepares its own native copy on first use.
The cache is bounded and retains only immutable plan data. Each request binds
its own arguments and starts with a fresh work budget and capture state. An
anchored projection of plain parent/child pairs can copy the accepted tree's
adjacency slices directly into two ordered result columns.
