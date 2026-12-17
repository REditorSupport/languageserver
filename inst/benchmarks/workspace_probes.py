"""Verified cross-file requests for workspace-reopen.py, one fresh process per workload."""
import json
import math
import shutil
import statistics
import time


CASES = ("definition", "hierarchy", "completion", "hover", "references", "rename")
BOX = "ProbeBox"
PARENT = "ProbeParent"
FIELD = "probe_value"
FORMAL = "probe_input"
NEW = "new_input"
CLASS = f'{BOX} <- R6::R6Class("{BOX}", public = list({FIELD} = 73L, gain = function(x) x))'
OWNER = f"probe_api <- function({FORMAL}) {FORMAL} + 1L"
CALLER = f"probe_caller <- function() probe_api({FORMAL} = 2L)"


def prepare(root, case, package, peers):
    src = root / "R"
    if package:
        for name in ("DESCRIPTION", "NAMESPACE"):
            if (package / name).is_file():
                shutil.copy2(package / name, root / name)
        shutil.copytree(package / "R", src)
    else:
        src.mkdir()
        (root / "DESCRIPTION").write_text("Package: probefixture\nVersion: 0.0.1\n")
        (root / "NAMESPACE").write_text('exportPattern("^[[:alpha:]]")\n')
        for i in range(peers):
            (src / f"peer-{i:04}.R").write_text(f"peer_{i:04} <- function(x) x + {i}L\n")

    if case in ("references", "rename"):
        files = {"owner": OWNER, "caller": CALLER}
        opened, symbol = "owner", "probe_caller"
    else:
        files = {"owner": CLASS, "caller": f"{BOX}$new()"}
        if case == "hierarchy":
            files["parent"] = f'{PARENT} <- R6::R6Class("{PARENT}")'
            files["owner"] = f'{BOX} <- R6::R6Class("{BOX}", inherit = {PARENT})'
        if case == "completion":
            files["caller"] = f"probe_box <- {BOX}$new()\nprobe_box$probe_v"
        if case == "hover":
            files["caller"] += f"${FIELD}"
        opened, symbol = "caller", BOX
    paths = {k: src / f"rls-probe-{k}.R" for k in files}
    for key, path in paths.items():
        with path.open("x", encoding="utf-8") as f:
            f.write(files[key] + "\n")
    return paths[opened], paths["caller" if opened == "owner" else "owner"], symbol


def span(col, length, line=0):
    return dict(start=dict(line=line, character=col), end=dict(line=line, character=col + length))


def request(send, case, path):
    src = path.parent
    owner = (src / "rls-probe-owner.R").as_uri()
    caller = (src / "rls-probe-caller.R").as_uri()
    target = dict(textDocument=dict(uri=path.as_uri()), position=dict(line=0, character=1))
    method = "prepareTypeHierarchy" if case == "hierarchy" else case
    if case == "hover":
        col = len(f"{BOX}$new()$")
        target["position"]["character"] = col + 1
    elif case == "completion":
        target["position"] = dict(line=1, character=len("probe_box$probe_v"))
    elif case in ("references", "rename"):
        target["position"]["character"] = OWNER.index(FORMAL) + 1
        if case == "rename":
            target["newName"] = NEW
        else:
            target["context"] = dict(includeDeclaration=True)
    result = send("textDocument/" + method, target)
    if case == "definition":
        valid = result == dict(uri=owner, range=span(0, len(CLASS)))
    elif case == "hierarchy":
        def matches(items, name, uri):
            return (len(items) == 1 and items[0]["name"] == name and items[0]["uri"] == uri
                    and items[0]["selectionRange"] == span(0, len(name)))
        valid = matches(result, BOX, owner)
        if valid:
            parents = send("typeHierarchy/supertypes", {"item": result[0]})
            valid = matches(parents, PARENT, (src / "rls-probe-parent.R").as_uri())
            if valid:
                children = send("typeHierarchy/subtypes", {"item": parents[0]})
                valid = matches(children, BOX, owner)
    elif case == "completion":
        # A generic document word can have the same label as the field.
        matches = [item for item in result["items"] if item["label"] == FIELD]
        valid = (len(matches) == 1 and matches[0]["kind"] == 5 and matches[0]["textEdit"] ==
                 dict(newText=FIELD, range=span(len("probe_box$"), len("probe_v"), line=1)))
    elif case == "hover":
        valid = result["range"] == span(col, len(FIELD)) and result["contents"][0] == "```r\n73L\n```"
    else:
        expected = [(owner, OWNER.index(FORMAL)), (owner, OWNER.rindex(FORMAL)), (caller, CALLER.index(FORMAL))]
        expected = [dict(uri=uri, range=span(col, len(FORMAL))) for uri, col in expected]
        if case == "rename":
            expected = [dict(item, newText=NEW) for item in expected]
            result = [dict(uri=uri, **edit) for uri, edits in result["changes"].items() for edit in edits]
        valid = len(result) == len(expected) and all(item in result for item in expected)
    if not valid:
        raise AssertionError(f"Incorrect {case} result: {str(result)[:600]}")


def measure(send, case, path, repeats, launched):
    # Wait only for the opened file. Indexing can continue during the request.
    send("textDocument/documentSymbol", dict(textDocument=dict(uri=path.as_uri())))
    elapsed = []
    for _ in range(1 + repeats):
        start = time.monotonic()
        request(send, case, path)
        finished = time.monotonic()
        if not elapsed:
            launch_to_first = (finished - launched) * 1000
        elapsed.append((finished - start) * 1000)
    return dict(launch_to_first_ms=round(launch_to_first, 2), first_ms=round(elapsed[0], 2),
                repeat_ms=[round(x, 2) for x in elapsed[1:]])


def summary(rows):
    def median(key):
        return round(statistics.median(r[key] for r in rows), 2)

    result = {key: median(key) for key in ("initialize_ms", "catalog_ms", "launch_to_first_ms", "first_ms", "semantic_documents",
                                           "peak_family_mib", "peak_server_mib")}
    repeats = sorted(x for r in rows for x in r["repeat_ms"])
    result["repeat_p50_ms"] = round(statistics.median(repeats), 2)
    result["repeat_p95_ms"] = repeats[math.ceil(0.95 * len(repeats)) - 1]
    return result


def compare(args, output, revisions, replay):
    failures = []
    for case in CASES if args.probe == "all" else (args.probe,):
        samples = {}
        for i in range(args.rounds):
            for label, library in (revisions if i % 2 == 0 else reversed(revisions)):
                run = output / f"{case}-{i}-{label}"
                root = run / "package"
                root.mkdir(parents=True)
                cache = run / "cache"
                cache.mkdir()
                editor, peer, symbol = prepare(root, case, args.package, args.peers)
                for phase in ("cold", "warm"):
                    row = replay(root, cache, run / phase, library, peer, symbol, args.timeout,
                                 opened=[editor], probe=case, repeats=args.repeats)
                    print(json.dumps(dict(case=case, round=i + 1, revision=label, phase=phase, **row)), flush=True)
                    if phase == "warm" and row["restored"] == 0:
                        failures.append(f"{case} {label} did not reuse the cold launch's index")
                    if label == "candidate" and args.max_documents and row["semantic_documents"] > args.max_documents:
                        failures.append(f"{case} {phase} loaded {row['semantic_documents']} documents")
                    samples.setdefault((label, phase), []).append(row)
        for phase in ("cold", "warm"):
            base, candidate = (summary(samples[label, phase]) for label, _ in revisions)
            print(json.dumps(dict(case=case, phase=phase, baseline=base, candidate=candidate)), flush=True)
            if args.max_ratio is not None:
                # Avoid flagging sub-millisecond jitter on repeated lookups.
                for key in ("first_ms", "catalog_ms", "initialize_ms", "launch_to_first_ms",
                            "repeat_p95_ms", "peak_family_mib", "peak_server_mib"):
                    slack = 16 if key.endswith("_mib") else 10
                    if candidate[key] > base[key] * args.max_ratio + slack:
                        failures.append(f"{case} {phase} {key}: {base[key]} -> {candidate[key]}")
    if failures:
        raise SystemExit("Exceeded regression limits:\n" + "\n".join(failures))
