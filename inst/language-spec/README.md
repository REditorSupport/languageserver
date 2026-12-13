# R package semantics · draft 0.2

A package can ship a JSON manifest that explains how its API uses R syntax. For example, dplyr can declare that the predicates in `filter()` see columns from `.data`, and Polars can declare that a literal passed to `alias()` introduces a column name. A language server can use those declarations for completion and Go to Definition. A linter can use the same facts to decide whether it has enough evidence to diagnose a missing column.

**Status.** Languageserver compiles structural patterns with the [portable syntax query engine](../syntax-query.md), resolves package identity and bindings on an accepted R snapshot, and applies the declared semantic effects for completion, Go to Definition and proven missing-column diagnostics. The bundled catalog below is enabled by default for compatible package installations. The [configuration guide](configuration.md) shows how to use an official manifest, choose a different base or add rules from another package or a project file. The independent R and Python probes exercise a subset of the same rules on normalized inputs.

| Package | Example modeled by the manifest | Rules and source cases |
| --- | --- | --- |
| dplyr | A filter sees columns and the calling environment. A rename introduces a new declaration. | [Manifest](examples/dplyr.json) · [Cases](cases/dplyr.json) |
| Polars | A projection expands column expressions. A later filter sees its result and can navigate to an alias. | [Manifest](examples/polars.json) · [Cases](cases/polars.json) |
| data.table | A `:=` write changes a shared table, while `copy()` creates a new identity. | [Manifest](examples/data.table.json) · [Cases](cases/data.table.json) |
| ggplot2 | An aesthetic expression retains its lexical scope and can see different data in different layers. | [Manifest](examples/ggplot2.json) · [Cases](cases/ggplot2.json) |
| box | A static module import introduces a namespace alias or selected exports and preserves their source origins. | [Manifest](examples/box.json) · [Cases](cases/box.json) |
| R6 | A class declaration supplies public and private members and a `super` view tied to the declaring class. | [Manifest](examples/R6.json) · [Cases](cases/R6.json) |
| S7 | A callable class descriptor constructs instances. A property has the same declaration through `@` and `S7::prop()`. | [Manifest](examples/S7.json) · [Cases](cases/S7.json) |

## Authoring and distribution

Place the UTF-8 JSON at `inst/r-package-semantics/manifest.json` in package source. Installation places it at `r-package-semantics/manifest.json` below the installed package directory. Readers resolve the target against the project's selected library or source tree and read the file directly. A maintainer can generate it at build time from annotations or an existing API registry. The installed artifact is a plain data file that any tool with a JSON reader can open. A community-maintained manifest can be delivered separately as an explicitly configured sidecar. Languageserver can also bundle a catalog of models for packages that have not adopted the format. Every source uses the same contents and target-version checks.

Here is a complete manifest for one dplyr rule. The [full example](examples/dplyr.json) also distinguishes tidy selection in `.by` and handles `select()` and `rename()`.

```json
{
  "format": "r-package-semantics",
  "version": "0.1",
  "package": { "name": "dplyr", "version_range": ">= 1.2.1, < 1.2.2" },
  "rules": [{
    "id": "filter",
    "requires": ["table@1"],
    "match": { "kind": "call", "export": "filter", "dispatch": { "s3_method": "filter.data.frame" } },
    "when": [{ "test": "type", "source": { "ref": "arg", "name": ".data" }, "id": "base::data.frame" }],
    "effects": [
      { "op": "table.scope", "at": { "ref": "dots" }, "input": { "ref": "arg", "name": ".data" }, "mode": "data-mask" },
      { "op": "table.preserve", "input": { "ref": "arg", "name": ".data" } },
      { "op": "core.type", "id": "base::data.frame" }
    ]
  }]
}
```

At `dplyr::filter(sales, revenue > cutoff)`, the consumer first resolves the export, dispatch implementation and `sales` binding. For a plain data frame with a complete schema containing `revenue` alone, the rule exposes that column at `revenue` and permits `cutoff` to resolve in the lexical environment. The result keeps the column and its declaration. A custom S3 implementation requires its own evidence. A partial schema that omits `cutoff` leaves a possible column binding unresolved.

### A Polars example for review

```r
sales <- polars::pl$DataFrame(revenue = 10, cost = 6)
q <- sales$select(polars::pl$col("revenue")$alias("net"))
q$filter(polars::pl$col("net") > 0)
```

The constructor establishes two fields at the argument tags. The inner `col("revenue")` selects one existing field. The single-output `alias("net")` establishes a new field at the alias literal. The projection leaves precisely `net`, so the last selector has one completion and its exact reference points to that literal. Change the first selector to `col("^missing$")` and its expansion is empty. Applying the same alias then introduces zero fields. The format represents both results, including the difference between a proven empty selection and an input with unknown names. [Polars rules](examples/polars.json) · [Polars cases](cases/polars.json)

## Wire contract

The [manifest schema](manifest.schema.json) defines the envelope, match constraints and supported profiles. JSON objects have unordered, unique keys. Array order is significant for arguments, columns and declared operations. Rules have unique IDs within their manifest. UTF-8 strings are case-sensitive. Unknown top-level fields, guards and core operations are invalid in this draft. An optional `description` is for humans. An optional `$schema` is an authoring hint; consumer behavior follows the format and version. Schemas in this directory are registered locally; their identifiers use a reserved example domain.

**Three versions have different purposes.** The envelope version selects the matching and fact model. The reader accepts 0.1 manifests and the 0.2 additions described below. Each base or overlay rule retains the format version of its originating file. A 0.1 reader declines a 0.2 manifest. Existing 0.1 files and overlays that use the original vocabulary can continue to work. The package range describes the target implementation. It is a comma-separated conjunction of explicit `==`, `<`, `<=`, `>` or `>=` bounds over R package versions. Each version has at least two unsigned decimal components separated by periods or hyphens. Compare components numerically, with trailing zeros insignificant, as in `package_version()`. Empty intersections are invalid. A reader needs a known compatible target version. The sample ranges delimit the releases used for the examples. Finally, each `requires` entry selects a major version of a profile, such as `table@1`.

Select one base manifest per target installation. Prefer an explicitly selected project override, then the file in the target package, then a configured sidecar, then a bundled catalog entry. Apply the target-version range before choosing among catalog entries. A tie within one tier declines that target until the user selects a source. A present higher-tier file with invalid or incompatible metadata produces a configuration diagnostic and no package facts. Ordinary R analysis remains available. Importing a package in edited text does not execute it or install metadata.

After selecting the base, a consumer may apply an ordered list of explicit overlays for the same package and release. The unit of composition is a whole rule ID. New IDs add rules. Replacing a previously selected ID requires an explicit entry in the overlay's `replace` list; that list must exactly match the collisions. Validate the complete composition before publishing the effective model. A rejected overlay disables the target's package rules until corrected. Different IDs that match the same semantic event still use the ambiguity rule below. [Configuration schema and examples](configuration.md)

### Matches, operands and guards

| Match | Required proof |
| --- | --- |
| `call` + `export` | The resolved function binding is the named export of the manifest's package. A qualified call, unmasked attachment or proven alias can establish this identity. |
| `member` + `root` + `name` | A method call `root$name(...)` whose receiver resolves to the declared export of the target package and whose accessor and method binding have the modeled meaning. |
| `member` + `receiver_type` + `name` | A method call on a value with this semantic tag and a known compatible member implementation. |
| `operator` + `name` + `receiver_type` | A resolved operator applied to a receiver carrying the tag. Its effective dispatch must implement the modeled operation. This includes subscript calls and member reads. |
| `invoke` + `callee_type` | Application of a callable value carrying that semantic tag, such as an S7 class descriptor or its lexical alias. |

An optional `dispatch.s3_method` on a function or operator requires the selected method to be that implementation in the target namespace. A `core.type` effect may declare `s3_classes`, the exact ordered S3 dispatch classes its successful result guarantees. The consumer checks this evidence and applicable source overrides before using the method guard. An abstract tag alone cannot establish S3 dispatch. A binding with the same spelling elsewhere is insufficient. The `context@1` profile can require a chain of S3/S7 selections for plot composition. A tag names an analysis category (`package::id`); the manifest defines the guarantees of that category. The Polars model distinguishes `polars::polars_data_frame`, `polars::polars_lazy_frame` and `polars::polars_expr`. Common operations have a rule for each supported receiver; `$lazy()` changes an eager frame into a lazy frame and `$collect()` changes it back. Operators may set `receiver_operand: "either"` with a specific S3 dispatch guard. The consumer checks the actual operand classes, honors a competing method and preserves operand order even if dispatch comes from the right.

Consumers expose normalized *source operands* after ordinary R resolution. They retain each supplied argument's expression, tag, order, source origin, lexical scope and presence state. Explicit `NULL`, a missing actual and a supplied expression with unknown value are distinct. Match formal arguments according to the resolved call's R argument-matching rules, including arguments following dots. Expand pipes or forwarded dots only when their semantics are known.

| Source reference | Meaning |
| --- | --- |
| `{"ref":"arg","name":".data"}` or `{"ref":"arg","position":1}` | The actual matched to that formal. Position is the one-based **formal** index. Use `dots` for the variadic sequence. |
| `{"ref":"dots"}` | Ordered unmatched actuals captured by `...`, with literal tags and holes preserved. |
| `{"ref":"operand","position":2}` | One-based syntactic operand of an operator; position 1 is the receiver. Subscripts retain missing slots. |
| `{"ref":"capture","name":"key"}` | A unique source node projected for this event by its portable `syntax` query. |
| `{"ref":"receiver"}`, `{"ref":"callee"}`, `{"ref":"result"}` | The member-call receiver, the applied callable expression, or the result fact for the current event. |
| `{"ref":"enclosing","role":"table.input"}` | The nearest applicable context explicitly published for this role by an enclosing rule. Unknown wrappers, scope boundaries and delayed evaluation stop propagation unless a profile supplies its meaning. |

A rule can provide an ordered `formals` array of unique, nonempty R formal names, including a single `...` where appropriate. A manifest author can derive this array at build time for the target release. It enables named and positional argument resolution without loading the target namespace. An analyzer needs the effective signature before claiming a named formal; the languageserver adapter uses the declaration in the rule for this purpose. A bracket method's signature includes its receiver. In 0.2 a rule may declare `dots: "ordinary"` or `dots: "dynamic"` when its formals contain `...`. The default is ordinary R dots. Dynamic dots can splice or inject names before argument matching. The current reader declines a rule when it cannot resolve such an expansion statically. A rule with no signature can use syntactic operands or the sequence of supplied arguments where every argument is variadic.

The optional `when` array is a conjunction. `omitted` tests provable absence of an actual; on dots it tests a provably empty sequence with no holes or unresolved splices. `literal` compares a proven scalar literal with a JSON string, boolean, finite number or null; numeric comparisons use value, booleans stay distinct from numbers, and null denotes a supplied R `NULL`. Missing values, `NA` and computed expressions cannot establish literal equality. `type` tests a proven semantic tag. A missing prerequisite yields an indeterminate guard. Only a proven guard enables its rule.

### Structural queries and named operands (`syntax@1`)

A rule can use the query engine's portable pattern language to restrict where it applies and capture syntax for its effects. For example, the bundled box rule uses the following pattern:

```text
select(member('$', receiver=node()@module, name=identifier()@key)@site, site, module, key)
```

The rule's semantic matcher still requires a `box::module` receiver. The `modules.member` effect reads `{"ref":"capture","name":"module"}` and `{"ref":"capture","name":"key"}`. An ordinary list access with exactly the same syntax is ineligible. The S7 model uses a simpler site-only query for literal property arguments. [box manifest](examples/box.json) · [S7 manifest](examples/S7.json)

A manifest using this feature declares version `0.2`, includes `syntax@1` in the rule's requirements, and supplies its query text in `syntax`. Write `select(pattern@site, site, ...)`. Project the root node ID as `site` first, optionally followed by up to seven named node IDs with their original capture names. Concrete R rows, rendered properties as output, user parameters and executable callbacks are outside this contract. Portable predicates and axes can narrow matches. A consumer that cannot interpret these queries skips rules requiring this profile.

Query matches belong to one immutable snapshot. Repeated identical tuples count once. Multiple distinct operand tuples for a site, or an operand that cannot be mapped to an accepted source node, give an indeterminate result at that site. A completed query with no matching site declines only that rule. An unavailable or exhausted structural query cannot prove a competing rule is inapplicable: withhold a result that depends on that decision. Consumers supply source locations from their own parser; the manifest stores neither native handles nor parser-row IDs. [Portable language and parity contract](../syntax-query.md)

### Evaluation, composition and uncertainty

1. Index enabled and compatible rules by event kind, package identity and export, member, operator or callee tag. At a site, apply the match and guards to facts from the accepted source snapshot. Distinct events may occur at nested syntax sites. Every rule's guarantees must hold whenever its own guards hold. A broad rule cannot rely on another rule overriding it. Within one event, exactly one applicable rule may contribute. If two enabled rules match, decline the event and report an ambiguous model. File order carries no priority.
2. Interpret the selected rule as one transaction. Establish argument scopes/delayed captures before analyzing their bodies, evaluate demanded input facts, then compute outputs and successor state. The profile defines these dependencies. Within a phase process operations in manifest order; conflicting writes to one fact or a dependency cycle with no stable fact yield unknown. A rule may contribute multiple facets to a result (for example `core.type` and `table.project`). `core.type` attaches the specified nominal tag to the successful result. Publishing an argument scope with no actuals is harmless.
3. A recognized operation can legitimately compute an unknown schema while still establishing a type. An unavailable required profile, unrecognized operation or unproved dispatch prerequisite declines the **entire rule**, including sibling effects. No partial side effects are committed. Analysis continues using ordinary R behavior. Never let an ignored rule preserve stale state after a possibly mutating call.
4. Ordinary assignment, lexical shadowing, source order and control flow belong to the consumer. At a control-flow join keep only facts true on every feasible path. Reference identities track objects separately from bindings. A proven copy has a distinct identity, while a by-reference update invalidates dependents of all known aliases. An opaque write, escape, dynamically sourced file or uncertain module search path can invalidate an earlier fact. Indexing profiles requires no execution of source expressions, methods, active bindings or module initialization.

Facts describe **successful execution reaching the queried point**. A name set can be `complete` (exact, including known empty), `partial` (the listed ordered names are guaranteed; more may exist), or `unknown` (no membership guarantee). A declaration origin is a semantic identity tied to a source span and document snapshot. Projection can preserve a name but lose its unique origin. The runtime identity of a table, the declaration identity of a field and the characters spelling that field serve different purposes.

Completion can offer guaranteed names in a partial model. Go to Definition needs an exact use-to-declaration binding and a unique origin. An absence-based diagnostic needs a complete relevant scope, a valid selector and a proven resolution path, including any permitted lexical fallback. A shared origin is one input to Rename; reference enumeration and edit safety require additional evidence. No manifest contains LSP ranges or editor-specific responses.

### Profiles and evolution

| Profile | Fact and operation families |
| --- | --- |
| [syntax@1](../syntax-query.md) | Match source shape and capture source operands on the portable R/Tree-sitter vocabulary. |
| [expressions@1](profiles/table.md) | Describe dispatched operators on column expressions, including expansion and output naming. Requires `table@1`. |
| [table@1](profiles/table.md) | Ordered fields, literal and expanding selectors, masks, projection/rename/extend, mutable table updates and copying. |
| [context@1](profiles/context.md) | Capture mappings with their lexical environments, carry defaults and overrides, and resolve them at a later composition. Requires `table@1`. |
| [modules@1](profiles/modules.md) | Parse literal import declarations, resolve indexed module files, export and attach bindings, and navigate qualified members. |
| [classes@1](profiles/classes.md) | Declare class descriptors, instantiate values, resolve inherited members, and introduce implicit method scopes. |

A profile defines a namespaced set of operations, their input/output facts, dependency phases, failure behavior and a schema. Several packages can share a profile. An independent profile may consume an established fact such as a table schema or a member value. Its rule must declare every profile it needs. One rule cannot require two major versions of the same profile. Publishers introducing an incompatible operation or semantic change issue a new profile major. Consumers advertise exact profile majors; the `@1` documents in this draft form a fixed vocabulary.

New standard profile names can also appear without changing the envelope. Use lowercase ASCII names with hyphen-separated components and a positive major version. The namespace `core` is reserved. For experimentation use an owner-qualified identifier such as `x-acme-spatial@1` and operation `x-acme-spatial.crs`. Supply a local payload schema, semantics and tests when introducing it to a reader. An older reader can validate the common envelope and skip the unsupported rule. A rule elsewhere using only understood profiles remains usable. Unknown profile payloads are inert JSON. Profiles introduce reusable operations through an engine upgrade; a manifest cannot define executable functions, load a schema over the network or introduce unbounded loops.

## Languageserver integration and performance

Languageserver builds a workspace registry indexed by package and call identity. Prepared queries supply structural records for calls, argument slots, member and namespace access, subscripts and operators. The adapter associates their captures with the accepted R snapshot for lexical resolution. Source-order effects, S3/S7 dispatch, object identity, module dependencies and field provenance remain semantic operations. While an edit awaits its R parse, a retained Tree-sitter query can identify a relevant cursor site; new bindings and diagnostics require current semantic evidence. Completion edits use the client's negotiated position encoding. An explicitly enabled legacy R callback provider can also contribute to quoted completions. The declarative setting controls JSON models independently. [Configure models and overlays](configuration.md)

The document cache is tied to the accepted document version, import context, and a digest of the validated effective rules. Module dependencies include consulted candidates and open-buffer versions. An edit to a module can change a result in an unchanged importer. The adapter bounds tree size, inference work, recursion, model size and unfinished-input recovery. Exceeding a work budget discards unfinished analysis. Dynamic R code, opaque dispatch and out-of-scope selectors can yield partial or unknown facts.

Local manifest discovery applies to the workspace server. An embedded host supplies its own package universe; the open-buffer-only workspace does not discover manifests from the host filesystem. The public syntax API is independent of manifest discovery. An accepted structural index belongs to a single source generation. Package query predicates share bounded results across rules with identical text. The implementation caches at most 32 such selections per document, each limited to 250,000 VM work units, 8,192 matches and 32,768 projected cells. A new or same-version replacement buffer invalidates the old handles.

The bundled models cover the operations and target releases in their manifests. Other package features may use existing languageserver providers. The source cases exercise static analysis in the current document and modeled module files. Describing more third-party semantics uses existing profile effects; introducing a new profile requires teaching a reader its operations and adding conformance cases.

## Validation and conformance

Run these commands from the repository root.

```sh
python3 -m pip install 'jsonschema>=4.22,<5'  # in a development environment
python3 tools/check-language-spec.py
Rscript --vanilla tools/probe-language-spec.R
python3 tools/probe-language-spec.py
```

- The [manifest schema](manifest.schema.json), profile schemas and [format validation cases](validation-cases.json) check the wire format. The checker also rejects duplicate IDs, contradictory package ranges and undeclared operation namespaces. It resolves schema references offline. The example manifests model selected calls within narrow version ranges; they are review material, not a support claim by package maintainers.
- The [source cases](cases/) are expectations for an end-to-end consumer. Each is a self-contained virtual `main.R` plus optional named files relative to it. A harness supplies the example package version, those indexed files, standard R bindings and the obvious base fact for `base::data.frame` constructed with unique ordinary named scalar columns and effective defaults. That fact has the exact tag `base::data.frame` and origins at the source argument tags. It does not apply to arbitrary subclasses. The checker validates cases and anchors. The languageserver test suite separately runs these cases against the source analyzer and compares the resulting bindings, origins, schemas and diagnostics.
- A query's `at` is a unique verbatim substring. For cursor queries, `offset` is the number of Unicode code points from its start, defaulting to its end. For schema queries, `at` selects the expression. Definition `origin` must identify the declaration in the indicated file (default `main.R`); `origin_offset` selects a point within that uniquely anchored declaration. A null origin expects no exact definition. Completion lists required and excluded names and allows other valid names. Binding names the semantic category; a diagnostic tests a semantic predicate at that point independently of display settings. Schema comparisons include order and knowledge.
- Two independent readers, in R and Python, interpret the **same dplyr and Polars manifests** on [normalized effect vectors](cases/effect-vectors.json). A vector supplies resolved call identity and source-operand facts, and asserts returned facts, scopes and symbolic origin IDs. See the probe sources for the operations they exercise. This tests rule meaning separately from parsing, editor transport and third-party engine adoption. An independently maintained analyzer can use these vectors before running the source cases for its supported profiles.
