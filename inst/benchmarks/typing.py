# End-to-end typing latency. Requires Python 3 and an installed languageserver.
# Usage: python3 inst/benchmarks/typing.py /tmp/languageserver-after --wait-parse --providers
import argparse
import json
import os
from pathlib import Path
import subprocess
import shutil
import tempfile
import threading
import time

parser = argparse.ArgumentParser()
parser.add_argument("library")
parser.add_argument("--lines", type=int)
parser.add_argument("--binding-edits", action="store_true",
    help="Time selection, folding, viewport tokens and Definition together while switching a local binding")
parser.add_argument("--structure-edits", action="store_true",
    help="Time Selection and Folding after changing a function declaration in a larger R document")
parser.add_argument("--providers", action="store_true")
parser.add_argument("--semantic-edits", action="store_true",
    help="Measure didChange to semantic tokens for the viewport containing an incomplete R edit")
parser.add_argument("--member-read-edits", metavar="SOURCE", type=Path,
    help="Time completion while editing a standalone member prefix, checking complete responses after a worker barrier")
parser.add_argument("--namespace-edits", metavar="SOURCE", type=Path,
    help="Open an R source file and measure completion and outline while editing stats::median at EOF")
parser.add_argument("--selection-edits", metavar="SOURCE", type=Path,
    help="Measure the first current selection range after an edit, retrying empty replies every 10 ms")
parser.add_argument("--glue", action="store_true",
    help="Measure completion while typing inside an interpolation")
parser.add_argument("--glue-every", type=int,
    help="Use a glue template every N fixture assignments (0 for ordinary R; default 1 with --glue, otherwise 0)")
parser.add_argument("--fresh-rounds", action="store_true",
    help="Change a preceding comment before each round so repeated prefixes cannot hit earlier parse snapshots")
parser.add_argument("--burst", action="store_true",
    help="Send completion on each keystroke without waiting until the final result; --pause sets the typing interval")
parser.add_argument("--warm-request", action="store_true",
    help="Repeat each completed foreground completion at the same position and version")
parser.add_argument("--wait-parse", action="store_true")
parser.add_argument("--index", choices=("off", "auto"), default="off")
parser.add_argument("--rounds", type=int, default=1)
parser.add_argument("--pause", type=float, default=0.25)
parser.add_argument("--open-delay", type=float, default=0)
parser.add_argument("--keep-fixture", action="store_true")
parser.add_argument("--profile")
args = parser.parse_args()
if args.lines is None:
    args.lines = 1500 if args.binding_edits else 20000
    if args.structure_edits:
        args.lines = 3900
if args.lines < 1 or args.rounds < 1 or min(args.pause, args.open_delay) < 0:
    parser.error("lines/rounds must be positive and delays nonnegative")
if args.glue_every is None:
    args.glue_every = 1 if args.glue else 0
if args.glue_every < 0:
    parser.error("--glue-every must be nonnegative")
if args.semantic_edits and (args.glue or args.burst or args.warm_request or args.fresh_rounds):
    parser.error("completion modes cannot be combined with --semantic-edits")
if args.namespace_edits and (args.semantic_edits or args.glue or args.glue_every):
    parser.error("--namespace-edits requires ordinary R source")

edit_modes = (args.selection_edits, args.member_read_edits, args.binding_edits, args.structure_edits)
if any(edit_modes):
    if sum(map(bool, edit_modes)) > 1:
        parser.error("choose one edit replay")
    if any((args.semantic_edits, args.namespace_edits, args.glue, args.glue_every,
            args.fresh_rounds, args.burst, args.warm_request, args.providers)):
        parser.error("the selected edit replay runs separately from other provider modes")

root = Path(tempfile.mkdtemp(prefix="completion-fixture-"))
file = root / "script.R"


def assignment(index):
    expression = "sum(c(1, 2, 3))"
    if args.glue_every and index % args.glue_every == 0:
        expression = 'glue::glue("total {sum(c(1, 2, 3))}")'
    return f"value_{index:05d} <- {expression}"


def binding_line(version):
    name = "probe_left" if version % 2 else "probe_right_binding"
    return f"    {name} + {10000 + version}L"


prefix = 'glue::glue("{' if args.glue else ""
last_line = prefix + '}")' if args.glue else ""
if args.structure_edits:
    lines = []
    for i in range(max(1, args.lines // 15)):
        lines.extend([f"fun{i:05d} <- function(x) {{", *(f"    x + {j}L" for j in range(13)), "}"])
elif args.binding_edits:
    lines = ["probe_left <- 7L", "probe_right_binding <- 3L"]
    for i in range(max(1, args.lines // 4)):
        lines.extend([f"f_{i:05d} <- function(arg) {{", "    z <- arg + 1L", "    z * 2L", "}"])
    lines.extend(["probe_test <- function() {", binding_line(1), "}"])
elif args.selection_edits:
    lines = args.selection_edits.read_text(encoding="utf-8").splitlines()
    lines.extend(["bench <- function(arg) {", "    arg + 12345L", "}"])
elif args.member_read_edits:
    lines = args.member_read_edits.read_text(encoding="utf-8").splitlines()
    lines.extend(["bench_box <- list(alpha = 1L, amber = function(value) TRUE, other = 2L)", "bench_box$old"])
elif args.namespace_edits:
    lines = args.namespace_edits.read_text(encoding="utf-8").splitlines() + [""]
else:
    lines = [assignment(i) for i in range(args.lines)] + [last_line]
if args.fresh_rounds:
    lines.insert(0, "# round 0")
cursor_line = len(lines) - 1
file.write_text("\n".join(lines), encoding="utf-8")
env = os.environ.copy()
env["R_LIBS"] = os.pathsep.join(filter(None, (str(Path(args.library).resolve()), env.get("R_LIBS", ""))))
program = ('options(languageserver.diagnostics=FALSE, '
           'languageserver.index_persistent_cache=FALSE, '
           f'languageserver.index_mode="{args.index}"); library(languageserver); ')
if args.profile:
    program += f'Rprof({json.dumps(str(Path(args.profile).resolve()))}, interval=0.001); '
program += 'languageserver::run(); Rprof(NULL)'
stderr = open(root / "stderr.log", "wb")
process = subprocess.Popen(["Rscript", "--vanilla", "-e", program], env=env,
    stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=stderr, cwd=root)
next_id = 0
condition = threading.Condition()
requests = {}
responses = {}
background_responses = {}
reader_failure = None
reader_finished = False
bytes_received = 0
closing = threading.Event()


def check_reader(allow_exit=False):
    # The caller holds condition, keeping error/EOF checks atomic with waits.
    if reader_failure is not None:
        raise RuntimeError("Language server response reader failed") from reader_failure
    if reader_finished and not allow_exit:
        raise RuntimeError("Language server output closed:\n" +
            (root / "stderr.log").read_text(errors="replace"))


def read_responses():
    global reader_failure, reader_finished, bytes_received
    buffer = bytearray()
    expected = None
    try:
        while True:
            chunk = os.read(process.stdout.fileno(), 1048576)
            if not chunk:
                if buffer or expected is not None:
                    raise RuntimeError("Incomplete JSON-RPC frame at end of server output")
                break
            bytes_received += len(chunk)
            buffer.extend(chunk)
            while True:
                if expected is None:
                    header_end = buffer.find(b"\r\n\r\n")
                    if header_end < 0:
                        break
                    headers = {}
                    for line in bytes(buffer[:header_end]).split(b"\r\n"):
                        name, value = line.split(b":", 1)
                        headers[name.strip().lower()] = value.strip()
                    expected = int(headers[b"content-length"])
                    if expected < 0:
                        raise RuntimeError("Negative JSON-RPC Content-Length")
                    del buffer[:header_end + 4]
                if len(buffer) < expected:
                    break
                body_size = expected
                payload = json.loads(buffer[:expected])
                arrived = time.monotonic()
                del buffer[:expected]
                expected = None
                if "method" in payload:
                    if "id" in payload:
                        raise RuntimeError(f"Unexpected server request: {payload}")
                    continue  # Notifications need no response in this fixture.
                with condition:
                    response_id = payload.get("id")
                    request = requests.pop(response_id, None)
                    if request is None:
                        raise RuntimeError(f"Response to unknown request: {payload}")
                    method, background = request
                    error = payload.get("error")
                    # Only fire-and-forget provider requests can legitimately
                    # be cancelled after the next edit supersedes their version.
                    allowed_cancellation = background and error is not None and \
                        error.get("code") == -32800
                    if error is not None and not allowed_cancellation:
                        raise RuntimeError(f"{method} failed: {payload}")
                    if background:
                        # Keep errors and counts, without retaining enormous
                        # symbol/token results for every benchmark round.
                        background_responses[response_id] = {
                            "method": method, "error": error, "bytes": body_size
                        }
                    else:
                        responses[response_id] = (payload.get("result"), arrived)
                    condition.notify_all()
    except Exception as error:
        if not closing.is_set():
            with condition:
                reader_failure = error
                condition.notify_all()
    finally:
        with condition:
            reader_finished = True
            condition.notify_all()


def send(method, params=None, request=True, background=False):
    global next_id
    payload = {"jsonrpc": "2.0", "method": method}
    if params is not None:
        payload["params"] = params
    with condition:
        check_reader()
        if request:
            next_id += 1
            payload["id"] = next_id
            requests[next_id] = (method, background)
    body = json.dumps(payload, separators=(",", ":")).encode("utf-8")
    process.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
    process.stdin.flush()
    return next_id if request else None


def receive_timed(target, timeout=60):
    deadline = time.monotonic() + timeout
    with condition:
        while True:
            check_reader(allow_exit=True)
            if target in responses:
                return responses.pop(target)
            check_reader()
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise TimeoutError(f"No response to request {target} within {timeout}s")
            condition.wait(remaining)


def receive(target, timeout=60):
    return receive_timed(target, timeout)[0]


def pause(duration):
    with condition:
        condition.wait_for(lambda: reader_failure is not None or reader_finished, duration)
        check_reader()


def selection_edit(version, previous):
    row = len(lines) - 2
    value = str(10 ** (3 + version % 5) + version)
    edit = {"range": {"start": {"line": row, "character": 10},
                      "end": {"line": row, "character": 10 + len(previous)}}, "text": value}
    params = {**doc, "positions": [{"line": row, "character": 11}]}
    started = time.monotonic()
    send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
        "contentChanges": [edit]}, False)
    attempts = 1
    result = receive(send("textDocument/selectionRange", params))
    first_ms = (time.monotonic() - started) * 1000
    while not result:
        if time.monotonic() - started > 10:
            raise RuntimeError("Timed out waiting for a current selection range")
        pause(0.01)
        attempts += 1
        result = receive(send("textDocument/selectionRange", params))
    elapsed_ms = (time.monotonic() - started) * 1000
    wanted = {"start": {"line": row, "character": 10}, "end": {"line": row, "character": 11 + len(value)}}
    if len(result) != 1 or result[0]["range"] != wanted or not result[0].get("parent"):
        raise RuntimeError(f"Wrong selection range for version {version}: {result}")
    print(json.dumps({"version": version, "attempts": attempts,
        "first_ms": round(first_ms, 3), "useful_ms": round(elapsed_ms, 3)}), flush=True)
    return value


def member_read_edit(version, previous):
    import hashlib
    col = len("bench_box$")
    token = "a" + "x" * (version - 1)
    edit = {"range": {"start": {"line": cursor_line, "character": col},
                      "end": {"line": cursor_line, "character": col + len(previous)}}, "text": token}
    params = {**doc, "position": {"line": cursor_line, "character": col + 1}}
    started = time.monotonic()
    send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
        "contentChanges": [edit]}, False)
    result = receive(send("textDocument/completion", params))
    elapsed = (time.monotonic() - started) * 1000
    receive(send("textDocument/codeLens", doc))
    settled = receive(send("textDocument/completion", params))
    items = result.get("items", [])
    wanted = {"start": {"line": cursor_line, "character": col},
              "end": {"line": cursor_line, "character": col + len(token)}}
    if (result != settled or {item["label"] for item in items} != {"alpha", "amber"} or
            any(item["textEdit"]["range"] != wanted for item in items)):
        raise RuntimeError(f"Wrong current member completion on version {version}")
    payload = json.dumps(result, sort_keys=True).replace(uri, "file:///fixed.R")
    print(json.dumps({"version": version, "elapsed_ms": round(elapsed, 3),
        "sha256": hashlib.sha256(payload.encode()).hexdigest()}), flush=True)
    return token


def structure_round(version):
    row = (len(lines) // 30) * 15
    old_name = lines[row].split()[0]
    name = f"edit{version:04d}"
    edit = {"range": {"start": {"line": row, "character": 0},
        "end": {"line": row, "character": len(old_name)}}, "text": name}
    lines[row] = name + lines[row][len(old_name):]
    started = time.monotonic()
    send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version}, "contentChanges": [edit]}, False)
    selection = send("textDocument/selectionRange", {**doc, "positions": [{"line": row, "character": 2}]})
    folds = send("textDocument/foldingRange", doc)
    selected, selected_at = receive_timed(selection)
    early, folded_at = receive_timed(folds)
    target = {"start": {"line": row, "character": 0}, "end": {"line": row, "character": len(name)}}
    if selected[0]["range"] != target or len(early) != len(lines) // 15:
        raise RuntimeError("Unexpected current selection or fold count")
    # The changed declaration needs a current full semantic snapshot.
    receive(send("textDocument/semanticTokens/full", doc))
    if early != receive(send("textDocument/foldingRange", doc)):
        raise RuntimeError("Early folds differ from their accepted ranges")
    print(json.dumps({"round": version - 1, "folds": len(early),
        "selection_ms": round(1000 * (selected_at - started), 3),
        "folding_ms": round(1000 * (folded_at - started), 3)}), flush=True)


def binding_round(version, started, phase, token_types):
    row = len(lines) - 2
    line = lines[row]
    name, operator, number = line.split()

    def position(r, c):
        return {"line": r, "character": c}

    def span(r, a, b):
        return {"start": position(r, a), "end": position(r, b)}

    requests = {
        "selection": ("textDocument/selectionRange", {**doc, "positions": [position(row, line.index(number) + 2)]}),
        "folding": ("textDocument/foldingRange", doc),
        "viewport": ("textDocument/semanticTokens/range", {**doc, "range": {
            "start": position(row, 0), "end": position(row + 1, 0)}}),
        "definition": ("textDocument/definition", {**doc, "position": position(row, 7)}),
    }

    def batch():
        ids = {label: send(method, params) for label, (method, params) in requests.items()}
        replies = {label: receive_timed(ident) for label, ident in ids.items()}
        return {label: result for label, (result, _) in replies.items()}, {
            label: arrived for label, (_, arrived) in replies.items()}

    def emit(label, start, arrivals):
        print(json.dumps({"phase": label, "version": version, "lines": len(lines),
            "ms": {key: round(1000 * (at - start), 3) for key, at in arrivals.items()}}), flush=True)

    early, arrivals = batch()
    # This interior edit changes both the identifier and the number. Neither
    # the single-token full-result reuse nor trailing-line recovery applies.
    full = receive(send("textDocument/semanticTokens/full", doc))
    accepted_start = time.monotonic()
    accepted, accepted_arrivals = batch()
    for label in requests:
        if early[label] != accepted[label]:
            raise RuntimeError(f"Version {version}: early {label} differs from accepted result")

    target = 0 if version % 2 else 1
    definition = {"uri": uri, "range": span(target, 0, len(lines[target]))}
    if accepted["definition"] not in (definition, [definition]):
        raise RuntimeError(f"Version {version}: incorrect Definition")
    wanted_folds = [{"startLine": i, "endLine": i + 2, "kind": "region"} for i in range(2, row - 1, 4)]
    wanted_folds.append({"startLine": row - 1, "endLine": row, "kind": "region"})
    if accepted["folding"] != wanted_folds:
        raise RuntimeError(f"Version {version}: incorrect folding ranges")
    selection = accepted["selection"]
    if len(selection) != 1 or selection[0]["range"] != span(row, line.index(number), len(line)):
        raise RuntimeError(f"Version {version}: incorrect selection")
    tokens = [[4, len(name), token_types.index("variable"), 0],
              [line.index(operator), 1, token_types.index("operator"), 0],
              [line.index(number), len(number), token_types.index("number"), 0]]

    encoded_view = []
    previous_row = previous_col = 0
    for col, length, kind, flags in tokens:
        delta = row - previous_row
        encoded_view.extend([delta, col if delta else col - previous_col, length, kind, flags])
        previous_row, previous_col = row, col
    if accepted["viewport"].get("data") != encoded_view:
        raise RuntimeError(f"Version {version}: incorrect viewport token ranges or roles")
    matches = []
    token_row = col = 0
    for i in range(0, len(full["data"]), 5):
        delta_row, delta_col, length, kind, flags = full["data"][i:i + 5]
        token_row += delta_row
        col = delta_col if delta_row else col + delta_col
        if token_row == row:
            matches.append([col, length, kind, flags])
    if matches != tokens:
        raise RuntimeError(f"Version {version}: full semantic barrier does not describe the current edit")
    emit(phase, started, arrivals)
    emit("accepted", accepted_start, accepted_arrivals)


# Editors keep consuming stdout between keystrokes. Continuously drain the
# pipe here too, otherwise large background responses block the server during
# the pauses and artificially inflate the following completion measurement.
reader = threading.Thread(target=read_responses, name="lsp-response-reader", daemon=True)
reader.start()

try:
    initialized = receive(send("initialize", {"rootUri": root.as_uri(), "capabilities": {
        "textDocument": {"completion": {"completionItem": {"snippetSupport": True}}}}}))
    send("initialized", {}, False)
    uri = file.as_uri()
    opened = time.monotonic()
    send("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "r",
        "version": 1, "text": "\n".join(lines)}}, False)
    doc = {"textDocument": {"uri": uri}}
    previous = "12345" if args.selection_edits else ""
    version = 1
    pause(args.open_delay)
    if args.semantic_edits:
        viewport = {**doc, "range": {"start": {"line": max(0, cursor_line - 40), "character": 0},
            "end": {"line": cursor_line + 1, "character": 0}}}
        reference = receive(send("textDocument/semanticTokens/range", viewport))["data"]
        if not reference:
            raise RuntimeError("The valid fixture must return semantic tokens")
        tokens = ["stats", "stats:", "stats::", "stats::median", "+", "+1"]
    elif args.namespace_edits:
        tokens = ["stats::", "stats::med", "stats::medi", "stats::median"]
    else:
        tokens = ["v", "va", "val", "valu", "value", "value_", "value_0", "value_00"]
    if args.member_read_edits:
        receive(send("textDocument/documentSymbol", doc))
        previous = "old"
    if args.binding_edits:
        token_types = initialized["capabilities"]["semanticTokensProvider"]["legend"]["tokenTypes"]
        binding_round(version, opened, "open", token_types)
    if args.structure_edits:
        receive(send("textDocument/semanticTokens/full", doc))
    for round_number in range(1, args.rounds + 1):
        if args.structure_edits:
            version += 1
            structure_round(version)
            continue
        if args.binding_edits:
            version += 1
            row = len(lines) - 2
            previous_line = lines[row]
            lines[row] = binding_line(version)
            edit = {"range": {"start": {"line": row, "character": 0},
                "end": {"line": row, "character": len(previous_line)}}, "text": lines[row]}
            started = time.monotonic()
            send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                "contentChanges": [edit]}, False)
            binding_round(version, started, "post_edit", token_types)
            continue
        if args.selection_edits:
            # Start each edit with the preceding version accepted by the worker.
            receive(send("textDocument/documentSymbol", doc))
            version += 1
            previous = selection_edit(version, previous)
            continue
        if args.member_read_edits:
            version += 1
            previous = member_read_edit(version, previous)
            continue
        if args.fresh_rounds:
            version += 1
            changes = [{"range": {"start": {"line": 0, "character": 0},
                "end": {"line": 0, "character": len(f"# round {round_number - 1}")}},
                "text": f"# round {round_number}"}]
            # A barrier on the previous round's final prefix would prewarm the
            # very snapshot we want to time at the end of this round's burst.
            if previous:
                changes.append({"range": {"start": {"line": cursor_line, "character": len(prefix)},
                    "end": {"line": cursor_line, "character": len(prefix) + len(previous)}}, "text": ""})
                previous = ""
            send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                "contentChanges": changes}, False)
        if args.wait_parse or round_number > 1 or args.fresh_rounds or args.namespace_edits:
            started = time.monotonic()
            reference_symbols = receive(send("textDocument/documentSymbol", doc))
            print(json.dumps({"round": round_number, "prepare_ms": round(
                (time.monotonic() - started) * 1000, 2)}), flush=True)
            pause(0.1)
        if args.providers:
            send("textDocument/documentSymbol", doc, background=True)
            send("textDocument/semanticTokens/full", doc, background=True)
            send("textDocument/foldingRange", doc, background=True)
        for token in tokens:
            pause(args.pause)
            version += 1
            point = {"line": cursor_line, "character": len(prefix) + len(token)}
            # Distinct source each round avoids replaying an identical cached parse.
            replacement = f"{token} # round {round_number}" if args.semantic_edits else token
            start = time.monotonic()
            send("textDocument/didChange", {"textDocument": {"uri": uri, "version": version},
                "contentChanges": [{"range": {"start": {"line": cursor_line, "character": len(prefix)},
                    "end": {"line": cursor_line, "character": len(prefix) + len(previous)}}, "text": replacement}]}, False)
            if args.burst and token != tokens[-1]:
                send("textDocument/completion", {**doc, "position": point}, background=True)
                previous = replacement
                continue
            if args.semantic_edits:
                data = receive(send("textDocument/semanticTokens/range", viewport))["data"]
                count = {"tokens": len(data) // 5, "unchanged_tokens_match": data[:len(reference)] == reference}
            else:
                result = receive(send("textDocument/completion", {**doc, "position": point}))
                items = result.get("items", [])
                if args.namespace_edits:
                    if not items or (token != "stats::" and not any(item["label"] == "median" for item in items)):
                        raise RuntimeError(f"Missing stats completion for {token}")
                    count = {"items": len(items)}
                else:
                    count = {"items": len(items), "has_fixture_name": any(item["label"] == "value_00000" for item in items)}
            elapsed = (time.monotonic() - start) * 1000
            if args.warm_request:
                warm = time.monotonic()
                receive(send("textDocument/completion", {**doc, "position": point}))
                count["warm_ms"] = round((time.monotonic() - warm) * 1000, 2)
            if args.semantic_edits and args.wait_parse:
                full = receive(send("textDocument/semanticTokens/full", doc))
                count["full_ms"] = round((time.monotonic() - start) * 1000, 2)
                count["full_tokens"] = len(full["data"]) // 5
                symbols = receive(send("textDocument/documentSymbol", doc)) or []
                count["outline_ms"] = round((time.monotonic() - start) * 1000, 2)
                count["symbols"] = len(symbols)
            if args.namespace_edits:
                symbols = receive(send("textDocument/documentSymbol", doc))
                count["outline_ms"] = round((time.monotonic() - start) * 1000, 2)
                if symbols != reference_symbols:
                    raise RuntimeError(f"Outline changed during a namespace edit at {token}")
            print(json.dumps({"round": round_number, "token": token,
                "elapsed_ms": round(elapsed, 2), **count}), flush=True)
            previous = replacement
    receive(send("shutdown", {}))
    send("exit", {}, False)
    exit_code = process.wait(timeout=10)
    reader.join(timeout=10)
    if reader.is_alive():
        raise RuntimeError("Response reader did not finish after server shutdown")
    with condition:
        check_reader(allow_exit=True)
        if exit_code:
            raise RuntimeError(f"Language server exited with status {exit_code}:\n" +
                (root / "stderr.log").read_text(errors="replace"))
        print(json.dumps({"transport": {
            "bytes_received": bytes_received,
            "providers_completed": sum(item["error"] is None for item in background_responses.values()),
            "providers_cancelled": sum(item["error"] is not None for item in background_responses.values()),
            "providers_pending": sum(background for _, background in requests.values())
        }}), flush=True)
finally:
    closing.set()
    if process.poll() is None:
        process.kill()
        process.wait()
    try:
        process.stdin.close()
    except BrokenPipeError:
        pass
    reader.join(timeout=5)
    process.stdout.close()
    stderr.close()
    if args.keep_fixture:
        print("fixture", root)
    else:
        shutil.rmtree(root)
