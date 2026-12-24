# Table and expression semantics, `table@1`

This profile models named fields, references to fields, expression expansion, and changes to a specific mutable table. The [schema](table.schema.json) defines the effect records. Scope and return facts are separate: being able to complete an argument does not imply the engine knows the return schema. The examples use exact S3 implementation guards for data.frame verbs and data.table subscripting.

## Facts

A schema carries ordered distinct field names, a knowledge state, and an optional **declaration** for each field. A declaration identifies a token in source that introduces that field at this stage. Projecting an existing column inherits its declaration; renaming or replacing it can establish a new one. Two fields with the same spelling in different tables can have different declarations. When successful execution is possible but a declaration is ambiguous, report its name with no unique definition.

| Knowledge | Interpretation |
| --- | --- |
| `complete` | All output names and their order are established. The empty ordered list is a known zero-column schema. |
| `partial` | The listed fields are guaranteed on successful execution. Additional fields can exist. Keep known relative order when established, otherwise use a deterministic presentation order without inferring positions. |
| `unknown` | No output field can be established. Normalize a partial schema with no known fields to this state. |

Consumers may carry ordinary value-shape facts alongside these fields, e.g. that a column came from a numeric scalar literal. An otherwise valid runtime column whose name cannot be represented in the common field domain keeps the schema partial.

These are facts about results **if the operation succeeds**. A provably invalid operation, such as a missing literal column in a complete input to a strict projection, yields no schema (`unknown` in fixtures). Ordinary completion can offer known names from a partial input. An absent name in a partial input cannot establish a missing-column diagnostic. For a bare R symbol, a consumer must also resolve any allowed lexical fallback.

A column expression is a distinct value from a table. It describes ordered outputs when applied to an input schema; its possible output count may be zero, one, many, or unknown. The expression can exist before its input table exists. Inferring its output names must not read data or execute its arguments.

### Diagnostic predicate

At a reference site, the semantic predicate `unknown-column` is true only when the call's owner and applicable dispatch are proven, the occurrence requires one specific column, the input schema is complete, and that column is absent. Include an explicit `.data$name` or a strict singleton column selector in this test. A bare data-mask symbol can also resolve in the caller; failure to find it among the columns alone never proves this predicate. A wildcard or regex selector that legitimately matches zero columns also leaves the predicate false. Partial input, opaque dispatch, and absence of an enclosing table provide insufficient evidence and yield `present: false` in these fixtures. False means that this diagnostic is unwarranted on the available facts; it does not certify successful execution. Consumers choose whether and how to present a proven diagnostic in the editor.

## Operations

Each effect acts on the source selected by its source references. Result facts attach to the matched expression. A missing optional argument makes an argument-scope effect vacuous.

| Effect | Meaning |
| --- | --- |
| `table.construct(fields, grammar, identity)` | Consume the selected arguments in source order. An explicit name introduces a field at its argument tag. With `named-series`, each explicitly tagged ordinary argument constructs one series. With `named-scalars`, establish one field for a tagged inert, non-NULL atomic scalar. A consumer can also prove an atomic column from a literal numeric range or an unnamed sequence of atomic literals passed to the resolved base `c()`. Other inputs can be spliced, dropped or expanded. An unrecognized argument makes the result partial and may invalidate a colliding declaration. Duplicate guaranteed names decline the schema. `fresh` allocates a new abstract mutable identity; `value` creates an ordinary result. |
| `table.unknown` | Return a table of unknown schema. For example a scan can be recognized by type before a file exists. |
| `table.preserve(input)` | Carry the input schema, order and origins to the result. A separate type effect can describe the result's type. Preservation of the schema alone does not establish a shared mutable identity. |
| `table.scope(at, input, mode)` | Annotate evaluation of the selected arguments with the input table and lookup rules below. A scope contributes reference and completion facts. It does not evaluate an argument. |
| `table.column(selector, input, syntax)` | Construct a column expression referencing names in `input` using the selected syntax. An enclosing scope is bound when the expression is used. Its role name is exactly `table.input`. At an unresolved construction site the expression remains symbolic; its current expansion is unknown. This differs from a bound input table with unknown columns, where an ordinary literal column selector has exactly one output on success. |
| `table.alias(expression, name)` | Apply a single literal alias to an expression. If expansion yields exactly one output, that output has the new name and its origin is the alias literal. Zero outputs remain zero even when the eventual alias literal is unknown, conditional on successful alias evaluation; multiple outputs with the same alias collide when a projection requires unique names. Unknown expansion cannot establish the alias as a guaranteed output. |
| `table.project(input, fields, syntax, mode)` | Interpret the ordered selections against the same input at the start of this stage, then construct the result as specified below. This models parallel projection; a sibling expression cannot use a name newly introduced by its neighbor. |
| `table.copy(input)` | Return the same schema on a fresh mutable identity. Subsequent writes to either identity are independent. |
| `table.assign(input, at, syntax)` | Recognize a by-reference column write in the designated argument of a table subscript. Update facts for the receiver and its known aliases. The supported assignment and subscript results are defined below. |

### Evaluation modes

- **`data-mask`** resolves value-position bare names against input columns first, then the calling environment. A known column wins even if an R variable shares its name. If a partial schema lacks a name, both resolutions can be possible. `.data$name` requires a column; `.env$name` is lexical and `.data[[name]]` obtains the key from the caller. Preserve R function-position lookup. Nested functions establish new lexical boundaries. Unhandled injection or an unresolved mask yields uncertainty.
- **`tidy-select`** interprets bare identifiers and literal names as column selectors; argument tags in a named selection introduce output names. External names or helper arguments can be lexical, e.g. the vector in resolved `tidyselect::all_of(cols)`. Ordinary data-mask fallback is inappropriate here. The projection subset below specifies which selections yield exact schema facts.
- **`expression`** publishes the source table as the enclosing role `table.input` for column expressions in the selected arguments. It traverses known transparent expression composition and groups, stops at opaque calls and scopes, and gives an inner consumer precedence over an outer one. Package-specific constructors such as `pl$col` take effect only after owner resolution. R variables supplying expressions remain lexical.
- **`column-string`** associates literal character names or elements of an ordinary constant character vector with input columns. A variable supplying the vector is lexical. **`subscript-i`** supports a lone ordinary symbol looked up in the caller, and compound predicates with column-first lookup. Special tokens, joins and unresolved dispatch require their own rules. **`subscript-j`** applies column-first lookup to value names. A consumer can decline a definition when an ordinary `j` name falls outside the tracked columns, particularly after a by-reference write. The `..name` escape looks up `name` in the caller. A literal ordinary field name at an exclusive column reference can use its tracked declaration. Do not give data.table special symbols such as `.SD` the identity of an ordinary column.

### Projecting and expanding

In `table.column`, `literal-star-anchored-regex` accepts one literal string. A plain name references one input field. Against an unknown or partial input it can still establish that name as an output **if the selection succeeds**, with an unknown declaration. A literal `"*"` selects all input fields in order. A string beginning with `^` and ending with `$` is a regex selector. On complete input, portable readers can determine the matching names for the shared subset of anchored ASCII letters, digits and underscores (for example `^missing$`), with exact, case-sensitive whole-name matching. Other patterns can conservatively yield unknown expansion. On a partial schema an anchored literal matching a guaranteed field still yields a complete singleton because field names are distinct. If that literal is absent from the known subset, the expansion remains unknown. An empty match on a complete schema yields zero fields. An empty selector literal offers no bound expression schema. Do not pass the pattern, the row data or the source expression to R. Readers extending the regex subset must honor the target package's regex semantics and resource budget.

| Projection syntax | Semantics |
| --- | --- |
| `selection` | A bare input name or literal input string selects that field. A tagged selection such as `net = revenue` introduces `net` at the tag and references the previous `revenue` declaration at the value. The example models atomic selections of distinct source fields. |
| `expressions` | A plain literal name selects an input field. A column expression contributes its ordered expansion; other profiles can produce the same expression facts. A named projection tag applies the single-output condition of an alias. In a literal-value position, a scalar can produce one value. |

For `select`, concatenate recognized outputs in argument order. For `rename`, start with the input columns and apply a simultaneous one-to-one mapping in their original positions. For `extend`, start with the input, replace existing names in place and append new names in expression order. Unknown selections preserve only guarantees. For example, `select("cost", opaque())` guarantees `cost` on success. An unknown expression in an extension can overwrite an existing field, leaving its name known with its definition unknown. If an unsupported rename might remove any field, retain only provable output guarantees. A duplicate output that makes the modeled call invalid yields an unknown schema; consumers can decline constructs with unmodeled duplicate-selection/name-repair semantics. Supported pairs are `selection` with `select` or `rename`, and `expressions` with `select` or `extend`.

The Polars manifest uses separate tags corresponding to the installed R classes: `polars::polars_data_frame`, `polars::polars_lazy_frame`, and `polars::polars_expr`. Common frame methods have separate eager and lazy rules. Eager `lazy()` returns a lazy frame; lazy `collect()` returns an eager frame. The other receiver/method combinations decline. These matcher spellings, formal arguments and receiver identities can be generated from the package's method registries. The semantic effects, such as which methods preserve columns, are explicit annotations. Scope the dplyr examples to the selected data.frame implementation and an exact plain base data.frame. In particular, grouped subclasses can retain grouping columns through `select()`.

### Expression operators, `expressions@1`

The [expression-operation schema](expressions.schema.json) adds `expressions.combine` to packages that use `table@1`. In the Polars 2.1.0 model each arithmetic, comparison or elementwise logical operator names its selected S3 method. `receiver_operand: "either"` permits an expression on either side. One or two operands must be known expressions of the declared type or classless scalar literals; at least one must be an expression. An opaque operand, competing method, shadowed operator or unsupported short-circuit operator leaves the result unknown. The core syntax query can recognize the same `+` form regardless of package; the manifest gives the proved Polars method its meaning. Overrides of `+.polars_expr` consequently require their own model.

`expressions.combine` uses ordered operand expansions. Its one-based `name_from` selects the operand that supplies output names and their declaration origins. Its `scalar_name` gives the implicit name of a scalar literal in that position; this synthetic name has no declaration. Thus `pl$col("cost") + 2L` selects `cost`, whereas `2L - pl$col("cost")` selects `literal`. An explicit alias supersedes either origin. An expression applied later can retain this operation and its operands until a table schema is available.

For known widths, singletons broadcast across a wider expansion with matching names taken from the naming operand. Zero combined with zero or a singleton yields no columns. Unknown widths, incompatible expansions and a singleton naming operand that would duplicate its name across wider output yield unknown. These facts describe columns on successful evaluation; dtype checking and row evaluation are outside this operation.

When reading an older draft 0.1 rule, languageserver retains the earlier width-only approximation for arithmetic on expression facts produced by that rule's `table.column` or `table.alias`. This lets an existing explicit alias keep its known name when all expression operands are singletons. It supplies no implicit output name and requires legacy expression facts. In a 0.2 manifest, omitting an operator rule leaves that operator's expression expansion unknown.

Constructors and frame verbs using `rlang::list2()` declare `dots: "dynamic"`. Ordinary arguments, including ordinary tagged expressions, retain their source origins. Splicing, unresolved forwarded dots, injection and `:=` name construction cause the matched rule to decline as a whole. For example `df$select("cost", !!!columns)` can alter the apparent number of arguments. Analysis requires no evaluation of `columns`. `scan_parquet()` and `collect()` use ordinary dots guarded to be empty on this release.

### Binding an expression to its input

For `q$filter(pl$col("profit") > 0)`, resolve the receiver and outer method first. The scope on its dots supplies the schema of `q` under the role `table.input`. The comparison preserves the expression context. Match `pl$col` against the resolved package root and bind its input to that role. A completion request treats the cursor text (including an empty string) as an editable prefix and offers admissible input names; a definition request for an exact name uses that field’s origin. If R code assigns `p <- pl$col("profit")` separately, a consumer can carry the expression symbolically into a later stage. A cursor at its construction has no intrinsic table or unique target.

### By-reference subscripts

The `infix-symbol-or-literal` grammar recognizes top-level `lhs := rhs` in the table's matched `j` slot, including a simple symbol or literal string naming a column. With ordinary `[.data.table` dispatch, an omitted `i`, and default controls:

1. A provably non-NULL single-column RHS adds a field at the end or replaces its value in place; its new declaration is the LHS. The supported subset includes inert non-NULL scalar literals and ordinary numeric arithmetic on known numeric scalar/vector columns. A literal `NULL` removes the field. If the RHS might be `NULL`, merge add/replace and deletion outcomes conservatively.
2. Expressions that may write but use a computed LHS invalidate all facts they might affect. For example a dynamic set of possible deletions can invalidate every known name. This mutation must be accounted for even when neither the old nor the new name is identifiable.
3. Return the mutated table identity. `y <- x` on a known mutable table makes both bindings point to it. A write through one definite alias is visible through all of them. For a possible alias, join the updated and unmodified states; retain only guaranteed names and origins. A potentially mutating unsupported call that receives the identity also invalidates affected facts.
4. With `i` and `j` both omitted and default controls, `DT[]` carries its receiver's schema and identity. For a supported row predicate with omitted `j`, report the input schema on success without assuming an alias. Other subscript return shapes need additional rules. In particular a read in `j` is not a guarantee that the result is a table. Grouping, joins, injected expressions and assignments restricted by unknown rows decline unsupported return/mutation facts. Expanding the subset requires explicit alias and uncertainty behavior for the added forms.

## Examples and tests

| Package | Manifest | Conformance fixtures | Package semantics |
| --- | --- | --- | --- |
| dplyr | [manifest](../examples/dplyr.json) | [cases](../cases/dplyr.json) | [Filter](https://dplyr.tidyverse.org/reference/filter.html), [select](https://dplyr.tidyverse.org/reference/select.html) |
| Polars | [manifest](../examples/polars.json) | [cases](../cases/polars.json) | [Column expressions](https://pola-rs.github.io/r-polars/man/pl__col.html) |
| data.table | [manifest](../examples/data.table.json) | [cases](../cases/data.table.json) | [Subsetting](https://rdatatable.gitlab.io/data.table/reference/data.table.html), [assignment](https://rdatatable.gitlab.io/data.table/reference/assign.html) |
