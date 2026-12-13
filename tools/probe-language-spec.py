#!/usr/bin/env python3
"""Run the portable effect vectors on already-resolved sites, using Python's standard library.

Supported effects are core.type, table.unknown, table.scope, table.preserve,
table.column, table.alias, expressions.combine, and table.project in expressions/select mode applied
to normalized dots. A rule containing any other operation or mode contributes
no facts, including facts tentatively produced by its supported operations.
Syntax-guarded rules need parser-backed evidence outside this probe and decline.
This is a normalized-input smoke test; R, an R parser, and the target packages
are unnecessary. The source-level corpus exercises a wider profile vocabulary.
"""
import json
import operator
import re
from pathlib import Path

SPEC = Path(__file__).resolve().parents[1] / "inst" / "language-spec"
COMPARISONS = {
    "<": operator.lt, "<=": operator.le, "==": operator.eq,
    ">=": operator.ge, ">": operator.gt,
}


def version_key(version):
    """Compare R numeric versions, treating trailing zero components as equal."""
    if not re.fullmatch(r"[0-9]+(?:[.-][0-9]+)+", version):
        raise ValueError(f"Invalid package version: {version}")
    parts = [int(part) for part in re.split(r"[.-]", version)]
    while parts and parts[-1] == 0:
        parts.pop()
    return tuple(parts)


def in_range(version, constraints):
    actual = version_key(version)
    for part in constraints.split(","):
        match = re.fullmatch(r"\s*(<=|>=|==|<|>)\s*([0-9.-]+)\s*", part)
        if not match or not COMPARISONS[match[1]](actual, version_key(match[2])):
            return False
    return True


def source(inputs, ref):
    kind = ref["ref"]
    if kind == "arg" and "name" in ref:
        return inputs.get("args", {}).get(ref["name"])
    if kind == "enclosing":
        return inputs.get("enclosing", {}).get(ref["role"])
    if kind == "dots":
        return inputs.get("dots")
    if kind == "receiver":
        return inputs.get("receiver")
    raise ValueError(f"Unsupported probe input reference: {ref}")


def matches(pattern, site):
    return all(site.get(key) == value for key, value in pattern.items())


def guard_holds(guard, inputs):
    value = source(inputs, guard["source"])
    if guard["test"] == "type":
        return value is not None and value.get("type") == guard["id"]
    if guard["test"] == "omitted":
        if guard["source"]["ref"] == "dots":
            return isinstance(value, list) and not value
        return guard["source"]["ref"] == "arg" and value is None
    if guard["test"] == "literal":
        if not isinstance(value, dict) or "literal" not in value:
            return False
        actual, expected = value["literal"], guard["value"]
        return isinstance(actual, bool) == isinstance(expected, bool) and actual == expected
    return False


def fields(knowledge, values=()):
    return {"knowledge": knowledge, "fields": list(values)}


def column(input_schema, selector):
    if not isinstance(selector, str) or not selector:
        return fields("unknown")
    if selector == "*":
        return input_schema
    if selector.startswith("^") and selector.endswith("$"):
        # The mandatory common regex subset is an anchored literal.
        if not re.fullmatch(r"\^[A-Za-z_0-9]+\$", selector):
            return fields("unknown")
        lookup = selector[1:-1]
        known = [item for item in input_schema["fields"] if item["name"] == lookup]
        if known or input_schema["knowledge"] == "complete":
            return fields("complete", known)
        return fields("unknown")
    for item in input_schema["fields"]:
        if item["name"] == selector:
            return fields("complete", [item])
    if input_schema["knowledge"] == "complete":
        return fields("unknown")  # strict lookup fails
    return fields("complete", [{"name": selector, "origin": None}])


def alias(expression, name):
    if expression["knowledge"] != "complete":
        return fields("unknown")
    if not expression["fields"]:
        return fields("complete")
    if len(expression["fields"]) > 1 or not isinstance(name.get("literal"), str) or not name["literal"]:
        return fields("unknown")
    return fields("complete", [{"name": name["literal"], "origin": name.get("origin")}])


def project(expressions):
    """Flatten selected fields in order, tracking which names are proven."""
    if not isinstance(expressions, list):
        raise ValueError("Expected ordered normalized dots")
    selected = {}
    complete = True
    for item in expressions:
        if not isinstance(item, dict) or set(item) != {"expression"}:
            raise ValueError("Expected an unnamed, normalized expression in dots")
        expression = item["expression"]
        if expression["knowledge"] != "complete":
            complete = False
        for field in expression["fields"]:
            name = field["name"]
            if name in selected:
                return fields("unknown")  # provable duplicate output is invalid
            selected[name] = field
    if complete:
        return fields("complete", selected.values())
    return fields("partial", selected.values()) if selected else fields("unknown")


def operator_matches(pattern, case):
    site = case["site"]
    operands = case["inputs"].get("operands", [])
    if (site.get("kind") != "operator" or site.get("name") != pattern["name"]
            or site.get("dispatch") != pattern["dispatch"] or not 1 <= len(operands) <= 2):
        return False
    target = pattern["receiver_type"]
    expression = any(item.get("type") == target for item in operands)
    return expression and all(item.get("type") == target or
                              ("type" not in item and isinstance(item.get("literal"), (str, int, float)))
                              for item in operands)


def combine(operands, effect):
    expansions = []
    for item in operands:
        if "expression" in item:
            expansions.append(item["expression"])
        elif "literal" in item:
            expansions.append(fields("complete", [{"name": effect["scalar_name"], "origin": None}]))
        else:
            return fields("unknown")
    source_index = effect["name_from"] - 1
    if source_index >= len(expansions) or any(part["knowledge"] != "complete" for part in expansions):
        return fields("unknown")
    widths = [len(part["fields"]) for part in expansions]
    if 0 in widths:
        return fields("complete") if max(widths) <= 1 else fields("unknown")
    expanded = {width for width in widths if width > 1}
    if len(expanded) > 1 or (expanded and widths[source_index] == 1):
        return fields("unknown")
    return expansions[source_index]


def apply_rule(rule, inputs):
    result = {}
    for effect in rule["effects"]:
        op = effect["op"]
        if op == "core.type":
            result["type"] = effect["id"]
        elif op == "expressions.combine":
            result["expression"] = combine(inputs["operands"], effect)
        elif op == "table.unknown":
            result["schema"] = fields("unknown")
        elif op == "table.scope":
            scope = {key: effect[key] for key in ("at", "input", "mode")}
            result.setdefault("scopes", []).append(scope)
        elif op == "table.preserve":
            result["schema"] = (source(inputs, effect["input"]) or {}).get("schema", fields("unknown"))
        elif op == "table.column" and effect["syntax"] == "literal-star-anchored-regex":
            context = source(inputs, effect["input"]) or {}
            selector = (source(inputs, effect["selector"]) or {}).get("literal")
            result["expression"] = column(context["schema"], selector) if "schema" in context else fields("unknown")
        elif op == "table.project" and effect["syntax"] == "expressions" and effect["mode"] == "select":
            input_table = source(inputs, effect["input"]) or {}
            if "schema" not in input_table or effect["fields"] != {"ref": "dots"}:
                return None
            result["schema"] = project(source(inputs, effect["fields"]))
        elif op == "table.alias":
            expression = (source(inputs, effect["expression"]) or {}).get("expression", fields("unknown"))
            result["expression"] = alias(expression, source(inputs, effect["name"]) or {})
        else:
            return None  # Discard every tentative effect from this rule.
    return result


def read_site(manifest, case):
    if manifest["format"] != "r-package-semantics" or manifest["version"] not in ("0.1", "0.2"):
        return None
    package = manifest["package"]
    if package["name"] != case["package"] or not in_range(case["target_version"], package["version_range"]):
        return None
    if manifest["version"] == "0.1" and any(
            "dots" in r or "syntax" in r or "receiver_operand" in r["match"] for r in manifest["rules"]):
        return None
    applicable = []
    for rule in manifest["rules"]:
        if set(rule["requires"]) - {"table@1", "expressions@1"} or "syntax" in rule:
            continue
        pattern = rule["match"]
        if pattern.get("receiver_operand") == "either":
            if not operator_matches(pattern, case):
                continue
        elif not matches(pattern, case["site"]):
            continue
        if rule.get("dots") == "dynamic" and any(
                any(arg.get(key) is True for key in ("splice", "injected_name", "injection", "forwarded"))
                for arg in case["inputs"].get("dots", [])):
            continue
        try:
            if all(guard_holds(guard, case["inputs"]) for guard in rule.get("when", [])):
                applicable.append(rule)
        except ValueError:
            continue  # The probe cannot establish a reference outside its subset.
    if len(applicable) != 1:
        return None
    try:
        return apply_rule(applicable[0], case["inputs"])
    except ValueError:
        return None


def main():
    manifests = {}
    for path in (SPEC / "examples").glob("*.json"):
        model = json.loads(path.read_text(encoding="utf-8"))
        manifests[model["package"]["name"]] = model
    corpus = json.loads((SPEC / "cases" / "effect-vectors.json").read_text(encoding="utf-8"))
    if corpus["format"] != "r-package-semantics/effect-vectors" or corpus["version"] != "0.1":
        raise ValueError("Unsupported effect corpus")
    for case in corpus["cases"]:
        actual = read_site(manifests[case["package"]], case)
        if actual != case["expect"]:
            raise SystemExit(f"{case['id']}: expected {case['expect']!r}, got {actual!r}")
    print(f"Passed {len(corpus['cases'])} normalized effect vectors (Python reader).")


if __name__ == "__main__":
    main()
