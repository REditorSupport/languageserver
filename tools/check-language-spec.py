"""Validate the offline draft schemas, package manifests and source-case anchors.

Requires Python 3.9+ and jsonschema 4.22+. Accepts a corpus directory as argv[1].
The two probe-language-spec scripts separately interpret normalized semantic vectors.
"""
import json
import re
import sys
from pathlib import Path

from jsonschema import Draft202012Validator, ValidationError
from referencing import Registry, Resource

ROOT = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).resolve().parents[1] / "inst/language-spec"
BASE = "https://r-editor-support.example/language-spec/0.2/"
PROFILES = ("table", "classes", "modules", "context", "expressions")


def unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"duplicate JSON key {key!r}")
        result[key] = value
    return result


def rejected_constant(word):
    invalid(f"invalid JSON number {word}")


def load(path):
    try:
        return json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique_object,
                          parse_constant=rejected_constant)
    except ValueError as exc:
        raise ValueError(f"{path}: {exc}") from exc


def invalid(message):
    raise ValueError(message)


def index_ids(values, where):
    ids = [value["id"] for value in values]
    if len(set(ids)) != len(ids):
        invalid(f"{where}: duplicate id")


def version_key(text):
    parts = [int(piece) for piece in re.split(r"[.-]", text)]
    while parts and parts[-1] == 0:
        parts.pop()
    return tuple(parts)


def check_interval(spec):
    lo = hi = None
    for term in spec.split(","):
        op, raw = re.fullmatch(r"(==|>=|<=|>|<) *([0-9.-]+)", term.strip()).groups()
        v = version_key(raw)
        if op in ("==", ">", ">="):
            b = (v, op == ">")
            lo = max(lo, b) if lo else b
        if op in ("==", "<", "<="):
            b = (v, op != "<")
            hi = min(hi, b) if hi else b
    if lo and hi and (lo[0] > hi[0] or (lo[0] == hi[0] and (lo[1] or not hi[1]))):
        invalid(f"empty package version interval {spec!r}")


def check_manifest(doc, validator):
    validator.validate(doc)
    check_interval(doc["package"]["version_range"])
    index_ids(doc["rules"], doc["package"]["name"])
    for rule in doc["rules"]:
        profiles = [value.split("@")[0] for value in rule["requires"]]
        if len(profiles) != len(set(profiles)):
            invalid(f"{rule['id']}: multiple versions of a profile")
        for effect in rule["effects"]:
            ns = effect["op"].split(".")[0]
            if ns != "core" and ns not in profiles:
                invalid(f"{rule['id']}: undeclared profile for {effect['op']}")


def check_anchor(code, anchor, offset):
    first = code.find(anchor)
    if first < 0 or code.find(anchor, first + 1) >= 0:
        invalid(f"missing or ambiguous anchor {anchor!r}")
    if not 0 <= offset <= len(anchor):
        invalid(f"offset outside {anchor!r}")


def check_cases(doc, validator):
    validator.validate(doc)
    index_ids(doc["cases"], doc["package"])
    for case in doc["cases"]:
        query, expect = case["query"], case["expect"]
        try:
            files = {"main.R": case["code"]}
            for name, code in case.get("files", {}).items():
                if name == "main.R" or any(p in ("", ".", "..") for p in name.split("/")) or ":" in name or "\\" in name:
                    invalid(f"invalid virtual file {name!r}")
                files[name] = code
            check_anchor(case["code"], query["at"], query.get("offset", len(query["at"])))
            if expect.get("origin") is not None:
                check_anchor(files[expect.get("file", "main.R")], expect["origin"], expect.get("origin_offset", 0))
            if set(expect.get("include", ())) & set(expect.get("exclude", ())):
                invalid("a completion cannot be required and excluded")
            if expect.get("knowledge") == "partial" and not expect["names"]:
                invalid("a partial case needs at least one guaranteed name")
            if expect.get("knowledge") == "unknown" and expect["names"]:
                invalid("unknown schema cannot promise field names")
        except (ValueError, KeyError) as exc:
            raise ValueError(f"{doc['package']} / {case['id']}: {exc}") from exc


def main():
    schemas = {"manifest.schema.json": load(ROOT / "manifest.schema.json"),
               "cases.schema.json": load(ROOT / "cases.schema.json"),
               "config.schema.json": load(ROOT / "config.schema.json")}
    for name in PROFILES:
        path = f"profiles/{name}.schema.json"
        schemas[path] = load(ROOT / path)
    registry = Registry().with_resources((BASE + path, Resource.from_contents(schema))
                                         for path, schema in schemas.items())
    for schema in schemas.values():
        Draft202012Validator.check_schema(schema)
    model = Draft202012Validator(schemas["manifest.schema.json"], registry=registry)
    fixture = Draft202012Validator(schemas["cases.schema.json"], registry=registry)
    manifests = {p.stem: load(p) for p in (ROOT / "examples").glob("*.json")}
    cases = {p.stem: load(p) for p in (ROOT / "cases").glob("*.json") if p.stem != "effect-vectors"}
    if not manifests or set(manifests) != set(cases):
        invalid("package manifests and source case files must correspond")
    for pkg in sorted(manifests):
        m, c = manifests[pkg], cases[pkg]
        if m["package"]["name"] != pkg or c["package"] != pkg:
            invalid(f"package identity mismatch in {pkg}")
        check_manifest(m, model)
        check_cases(c, fixture)
    config_model = Draft202012Validator(schemas["config.schema.json"], registry=registry)
    config_examples = re.findall(r"```json\n(.+?)\n```", (ROOT / "configuration.md").read_text(encoding="utf-8"), re.S)
    for block in config_examples:
        example = json.loads(block, object_pairs_hook=unique_object)
        if "rules" in example:
            check_manifest(example, model)
        elif "packages" in example:
            config_model.validate(example)
    checks = load(ROOT / "validation-cases.json")
    index_ids(checks, "format-validation cases")
    for example in checks:
        try:
            check_manifest(example["manifest"], model)
        except (ValueError, ValidationError):
            if example["valid"]:
                raise
        else:
            if not example["valid"]:
                invalid(f"invalid manifest accepted: {example['id']}")
    print(f"Validated {len(manifests)} package manifests, {sum(len(m['rules']) for m in manifests.values())} rules, "
          f"{sum(len(c['cases']) for c in cases.values())} source fixtures and {len(checks)} format-validation cases.")


if __name__ == "__main__":
    main()
