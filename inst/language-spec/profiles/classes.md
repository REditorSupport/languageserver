# Class declarations and member references

Profile identifier: `classes@1`. The [profile schema](classes.schema.json) describes the effect payloads. The [R6](../examples/R6.json) and [S7](../examples/S7.json) manifests use the same operations. Class analysis supplies an expression's class descriptor, the instance it constructs, the member declarations visible through an accessor, and the origins of member references.

## Class facts

A **descriptor** identifies a particular class declaration and carries two type tags, one for the descriptor and one for its instances. The tags in a manifest are analysis identifiers understood by other rules. Each descriptor also carries its defining source location, optional display name, optional parent descriptor, and its own member declarations. Each declaration has a key, kind, visibility, owning descriptor, and origin (the source name introducing it). Inherited members retain their owners and origins.

An **instance** points to its descriptor. A **view** pairs that instance with a starting inheritance layer and visibility/kind filters. Views use the instance type tag for access matching. These facts survive proven aliases such as `Factory <- Child`. Two classes both named `"Child"` acquire separate identities from their declarations. A factory called repeatedly can create distinct runtime classes at one declaration site. A source origin can be shared across these calls. Inferring that the resulting objects are identical requires independent binding evidence.

All facts describe successful execution up to the query point, subject to the consumer's proven bindings and dispatch. Uncertain declarations produce partial or unknown member sets. An uncertain overwrite drops the affected origin. A dynamic class mutation such as `G$set(...)`, including through an escaped alias, can alter a generator before a later construction. A consumer must invalidate facts that depend on that generator when it cannot prove the affected names. Existing instances can use their construction snapshot when their own shape and its origin are still known. Unknown inheritance, recursion and dependency cycles terminate conservatively.

## Operations

### `classes.declare`

When its rule matches, this effect attaches a fresh descriptor to the call result. `descriptor_type` and `instance_type` are nominal tags. `name` selects an argument for a literal display name. The call site's identity is available with an omitted or dynamic name. `parent` selects a single parent descriptor. An omitted parent or literal `NULL` contributes no user declarations under the example manifests' defaults. A present, unresolvable parent may contribute unknown names.

Each entry in `sections` has a `from` argument, `visibility` (`public` or `private`), and an `entry_kind`. An omitted section or literal `NULL` is empty. Resolve entries of a proven `base::list(...)` by their literal argument tags. A quoted or backticked tag uses its decoded name and its original source span. Dynamic list construction, unnamed entries, or an unproven binding for `list` can leave names unknown. A consumer may reuse a proven immutable list declaration and its tag origins. Duplicate same-layer declarations of the same key and visibility have an ambiguous origin and cannot yield an exact definition.

| Entry kind | Interpretation |
| --- | --- |
| `function_or_field` | A literal function is a method, a proven data value is a field, and a value of uncertain kind still contributes its explicit name. A view restricted to methods can only offer it once its kind is known. |
| `active` | The key declares a public active member. A function expression supplies its body for scope analysis. Reading the member never executes the getter as part of analysis. |
| `property` | The key declares a property. A function-backed getter and a stored property share the same declaration role. A dynamic or unnamed descriptor can leave this view partial. |

An optional `value_from` describes facts available for a subsequent member read. `initializer` applies to fields and forwards the entry value's established facts if the consumer can prove that construction, method calls, or alias writes have not replaced that value before use. This may include facts provided by other profiles, such as a table schema. `declared_class` applies to properties whose entry resolves to a class descriptor. It gives the property value that class as a *declared supertype*. A subtype can add or override properties; without an exact receiver, retain partial results and decline origins that depend on the subtype. A descriptor-producing expression that cannot be resolved gives only the property name, with unknown value facts. Reject a `value_from` on an incompatible section. Omission gives the member its name and origin with no inferred value fact.

`coverage` specifies the exhaustiveness of the source sections. `declared_only` allows additional framework-supplied members even when every source declaration is known. For example, R6 can supply `clone`. `all_properties` describes the entire *property* surface when all sections and ancestry are known. It makes no claim about unrelated operators or metadata on the class descriptor. The consumer may offer every proven name in a partial set. Absence in that set cannot justify a missing-member diagnostic.

`method_scope` introduces named views in literal method or active-member function bodies contributed by the sections. A binding applies in the method's enclosing environment. Normal R lookup still lets a formal or a local binding shadow it, and a nested closure can capture it if it remains visible. A method value obtained from unknown code supplies no source body to decorate. Each binding chooses a `from` layer, visibility set and kind set:

- `instance` starts at the actual receiver's most-derived layer when known. `self` selects public members, and `private` selects the private members available on that receiver. When analyzing a declaration without an exact receiver, overrides in an unknown subclass can leave a reference ambiguous.
- `declaring_parent` starts at the parent of the class that **declared the current method**, even when a more-derived receiver invokes it. The `super` view in the R6 manifest admits public and private methods and active members. A data field that hides an ancestor method blocks that spelling before the kind filter applies.

For each visibility, traverse ancestors from the view's starting layer to the root. The nearest declaration with the key wins before applying kind filters. An unknown nearer declaration that could shadow the key prevents an exact origin. If a view with multiple visibilities yields competing candidates, retain uncertainty. This profile models single inheritance.

### `classes.instantiate`

`descriptor` selects a value carrying a descriptor produced by `classes.declare`. When the matched constructor is known to return an instance of that descriptor on success, attach an instance fact and its `instance_type` tag to the call result. The R6 rule selects the receiver of the recognized generator's `$new()`. The S7 rule selects the callee of a direct invocation of a known class value, including through a proven alias. Static construction analyzes class facts without invoking a constructor, initializer or validator. A descriptor type tag alone, with no specific known descriptor, provides no declaration origins.

### `classes.member`

`object` selects a value with the required `instance_type`. Use its active view or, by default, all public declared members beginning at the most-derived known layer. Intersect that view with `kinds` and use `key` as the reference site. A `key_form` of `token` accepts a member-name token, including a backticked identifier. A `key_form` of `string` accepts an ordinary scalar string literal. Before a key is complete, the same view supplies completion candidates. An exact resolved key supplies a reference to its selected member declaration. When the declaration carries a valid value fact, the member read contributes it to the result expression; a chained accessor can consume it. A computed string expression cannot create a reference to a particular member unless the consumer can independently prove its value and editable origin. General Rename requires a separate proof of references and edits. A custom accessor can change the meaning even on an exact receiver: an ordinary S3 `$.Widget` method can override access on an R6 object with class `Widget`. When effective dispatch differs from the modeled access behavior or the operator is shadowed, decline the reference.

## Example boundaries

The R6 manifest models classes created with the default portable and class options, ordinary named public/private entries, and named active members. The S7 manifest models default-constructor class definitions, named property lists, and single inheritance between proven class descriptors. It connects both `x@title` and `S7::prop(x, "title")` to the same property. R6 structural mutations, cross-system S4 inheritance, S7 generic dispatch, and signatures of custom constructors need additional rules or capabilities. For example, `S7::prop(Child, "title")` addresses the class object itself; the instance property rule declines this site.

The [R6 cases](../cases/R6.json) and [S7 cases](../cases/S7.json) check override resolution, the lexical owner of `super`, private visibility, class aliases, and conservative lookup after an opaque mutation. They include negative cases for an ordinary replacement function named `R6Class` and a computed property list, plus an S7 getter whose body would throw if analysis evaluated it.
