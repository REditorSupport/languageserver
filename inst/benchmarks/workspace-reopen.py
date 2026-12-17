"""Compare real-package reopen by replaying stdio against two installed revisions.

python3 inst/benchmarks/workspace-reopen.py --package /path/to/lintr \
    --baseline /path/to/base/library --candidate /path/to/new/library --rounds 2
DESCRIPTION, NAMESPACE, R/ and any --open files are copied to isolated fixtures.
The default opens no buffers. Check a workspace symbol in an opaque R file.
The changed run replaces the name (same byte length) in the temporary copy.
With --probe, check a particular editor operation on cold and warm launches.
Omit --package to use a generated fixture with --peers unrelated files.
"""
import argparse
import json
import math
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import threading
import time


def snapshots(cache):
    return {p.relative_to(cache): (p.stat().st_mtime_ns, p.stat().st_size)
            for p in cache.rglob("*.rds") if p.parent.name.endswith("-parses")}


def replay(root, cache, state, library, changed_file, name, timeout, opened=(), metadata_idle=False,
           inlay_range=None, probe=None, repeats=0):
    state.mkdir()
    observer = Path(__file__).with_suffix(".R").resolve()
    env = dict(os.environ, R_LIBS=os.pathsep.join(filter(None, [str(library), os.environ.get("R_LIBS")])),
               R_USER_CACHE_DIR=str(cache), XDG_CACHE_HOME=str(cache),
               R_LANGSVR_PACKAGE_CACHE_DIR=str(cache / "metadata"), LANGSVR_REOPEN_STATE=str(state),
               LANGSVR_REOPEN_METADATA="true" if metadata_idle else "false",
               LANGSVR_REOPEN_EDITOR="true" if opened else "false")
    before = snapshots(cache)
    started = time.time()
    launched = time.monotonic()
    deadline = launched + timeout
    probe_metrics = {}
    if probe:
        import workspace_probes
        import workspace_resources
        env.update(LANGSVR_BENCH_STATE=str(state),
                   LANGSVR_BENCH_OBSERVER=str(observer.with_name("workspace-resources.R")))
    with (state / "stderr.log").open("wb") as stderr:
        process = subprocess.Popen(["Rscript", "--vanilla", str(observer)], cwd=root, env=env,
                                   stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=stderr)
        response = {}
        seq = 0
        condition = threading.Condition()
        progress = []
        write_lock = threading.Lock()

        def write(packet):
            body = json.dumps(packet).encode()
            with write_lock:
                process.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
                process.stdin.flush()

        def read():
            try:
                while True:
                    headers = {}
                    while True:
                        line = process.stdout.readline()
                        if not line:
                            return
                        if line == b"\r\n":
                            break
                        k, v = line.decode().split(":", 1)
                        headers[k.lower()] = v.strip()
                    packet = json.loads(process.stdout.read(int(headers["content-length"])))
                    if packet.get("method") == "window/workDoneProgress/create":
                        write({"jsonrpc": "2.0", "id": packet["id"], "result": None})
                    elif packet.get("method") == "$/progress" and str(packet["params"]["token"]).startswith("r-workspace-index-"):
                        progress.append((time.time(), packet["params"]["value"]))
                    elif "id" in packet and "method" not in packet:
                        with condition:
                            response[packet["id"]] = packet
                            condition.notify_all()
            finally:
                with condition:
                    response["closed"] = True
                    condition.notify_all()

        def dispatch(method, params=None, notify=False):
            nonlocal seq
            seq += 1
            msg = {"jsonrpc": "2.0", "method": method, "params": params}
            if not notify:
                msg["id"] = seq
            write(msg)
            return seq

        def receive(request_id, method):
            with condition:
                condition.wait_for(lambda: request_id in response or "closed" in response,
                                   timeout=max(0, deadline - time.monotonic()))
                if request_id not in response:
                    raise RuntimeError(f"no {method} response: {(state / 'stderr.log').read_text()[-1500:]}")
                result = response.pop(request_id)
                if "error" in result:
                    raise RuntimeError(result["error"])
                return result["result"]

        def send(method, params=None, notify=False):
            request_id = dispatch(method, params, notify)
            if not notify:
                return receive(request_id, method)

        inlay_metrics = {}
        sampler = None
        threading.Thread(target=read, daemon=True).start()
        try:
            if probe:
                sampler = workspace_resources.start_sampler(process, env, stderr)
            send("initialize", {"rootUri": root.as_uri(), "capabilities": {"window": {"workDoneProgress": True}}})
            if probe:
                probe_metrics["initialize_ms"] = round(1000 * (time.monotonic() - launched), 2)
            send("initialized", {}, notify=True)
            for path in opened:
                language = {".r": "r", ".rmd": "rmd", ".qmd": "quarto"}[path.suffix.lower()]
                send("textDocument/didOpen", {"textDocument": {
                    "uri": path.as_uri(), "version": 1, "languageId": language,
                    "text": path.read_text(encoding="utf-8")}}, notify=True)
            if probe:
                probe_metrics.update(workspace_probes.measure(send, probe, opened[0], repeats, launched))
            if inlay_range:
                method = "textDocument/inlayHint"
                start, end = inlay_range
                sent_inlay = time.monotonic()
                inlay_id = dispatch(method, {"textDocument": {"uri": opened[0].as_uri()}, "range": {
                    "start": {"line": start, "character": 0}, "end": {"line": end, "character": 0}}})
            t = time.monotonic()
            found = send("workspace/symbol", {"query": name})
            symbol_ms = 1000 * (time.monotonic() - t)
            if not any(item["name"] == name and item["location"]["uri"] == changed_file.as_uri() for item in found):
                raise ValueError(f"Missing workspace symbol {name}")
            if inlay_range:
                hints = receive(inlay_id, method)
                inlay_metrics = {"inlay_and_symbol_ms": round(1000 * (time.monotonic() - sent_inlay), 2),
                                 "inlay_hints": [[h["position"], h["label"]] for h in hints]}
            if name.endswith("_new") and any(item["name"] == "reopen_probe_old" for item in
                                             send("workspace/symbol", {"query": "reopen_probe_old"})):
                raise ValueError("Changed definition retained its old name")
            while not (state / "done").is_file() or not any(v["kind"] == "end" for _, v in progress):
                if time.monotonic() >= deadline:
                    raise TimeoutError("Workspace index did not settle")
                if send("completionItem/resolve", {"label": "reopen-heartbeat"})["label"] != "reopen-heartbeat":
                    raise ValueError("Invalid heartbeat")
                time.sleep(0.1)
            send("shutdown")
            send("exit", notify=True)
            process.wait(timeout=15)
        finally:
            if process.poll() is None:
                process.kill()
                process.wait()
            if sampler:
                try:
                    sampler.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    sampler.kill()
                    sampler.wait()

    if probe:
        samples = state / "rss.csv"
        lines = samples.read_bytes().split(b"\n")[:-1] if samples.is_file() else []
        rss = [[float(x) for x in line.split(b",")] for line in lines]
        if not rss or not any(row[3] > 1 for row in rss):
            raise RuntimeError("Process-family RSS unavailable. Check permissions for ps::ps_children().")
        probe_metrics.update(peak_server_mib=max(row[1] for row in rss), peak_family_mib=max(row[2] for row in rss))
    after = snapshots(cache)
    retained = sum(after.get(k) == v for k, v in before.items())
    return dict(**inlay_metrics, **probe_metrics, symbol_ms=round(symbol_ms, 2),
                catalog_ms=round(1000 * (float((state / "catalog").read_text()) - started), 2),
                idle_ms=round(1000 * (float((state / "source-done").read_text()) - started), 2),
                **({"all_background_ms": round(1000 * (float((state / "done").read_text()) - started), 2)}
                   if metadata_idle else {}),
                progress_end_ms=round(1000 * (next(t for t, v in progress if v["kind"] == "end") - started), 2),
                progress_message=next(v.get("message", "") for _, v in progress if v["kind"] == "end"),
                **json.loads((state / "counts.json").read_text()), full_snapshots=len(after),
                full_files_preserved=retained, full_files_written=len(after) - retained)


def main():
    sys.dont_write_bytecode = True
    import workspace_probes
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path)
    parser.add_argument("--probe", choices=(*workspace_probes.CASES, "all"),
                        help="Verify first and repeated cross-file requests on cold and warm launches")
    parser.add_argument("--peers", type=int, default=48, help="Unrelated files for a generated probe package")
    parser.add_argument("--repeats", type=int, default=10, help="Repeat each probe after the first correct answer")
    parser.add_argument("--max-ratio", type=float, help="Fail when a probe exceeds the baseline ratio plus noise allowance")
    parser.add_argument("--max-documents", type=int, help="Limit the candidate's retained semantic documents per probe")
    parser.add_argument("--baseline", type=Path, required=True)
    parser.add_argument("--candidate", type=Path, required=True)
    parser.add_argument("--rounds", type=int, default=2)
    parser.add_argument("--timeout", type=int, default=180)
    parser.add_argument("--open", type=Path, action="append", default=[], metavar="FILE",
                        help="Restore this R/Rmd/Quarto editor buffer, relative to the package source (repeatable)")
    parser.add_argument("--metadata-idle", action="store_true",
                        help="Also measure launch to empty parse, resolve and member queues")
    parser.add_argument("--inlay-range", type=int, nargs=2, metavar=("START", "END"),
                        help="Also request hints on the first open buffer, over zero-based lines [START, END)")
    args = parser.parse_args()
    if args.inlay_range and (not args.open or not 0 <= args.inlay_range[0] < args.inlay_range[1]):
        parser.error("--inlay-range requires --open and an increasing nonnegative line range")
    if args.rounds < 1 or args.timeout <= 0:
        parser.error("rounds and timeout must be positive")
    if args.probe and (args.open or args.inlay_range or args.metadata_idle or args.peers < 1 or args.repeats < 1):
        parser.error("probes need positive peer/repeat counts and run separately from open, hint and metadata modes")
    if args.max_ratio is not None and (not args.probe or not math.isfinite(args.max_ratio) or args.max_ratio <= 0):
        parser.error("--max-ratio requires --probe and a finite positive ratio")
    if args.max_documents is not None and (not args.probe or args.max_documents < 1):
        parser.error("--max-documents requires --probe and a positive document limit")
    if args.package is None and not args.probe:
        parser.error("provide --package or --probe")
    if args.package and (not (args.package / "DESCRIPTION").is_file() or not (args.package / "R").is_dir()):
        parser.error("package must be a source checkout with DESCRIPTION and R/")
    if args.probe and args.package and not (args.package / "NAMESPACE").is_file():
        parser.error("the probe package must also have a NAMESPACE file")
    paths = list(dict.fromkeys(args.open))
    for path in paths:
        if (path.is_absolute() or ".." in path.parts or path.suffix.lower() not in {".r", ".rmd", ".qmd"}
                or not (args.package / path).is_file()):
            parser.error(f"--open must name an existing package-relative R, Rmd or Quarto source: {path}")
    revisions = [("base", args.baseline.resolve()), ("candidate", args.candidate.resolve())]
    for _, library in revisions:
        if not (library / "languageserver" / "DESCRIPTION").is_file():
            parser.error(f"{library} must contain an installed languageserver package")
    with tempfile.TemporaryDirectory(prefix="rls-workspace-reopen-") as output:
        if args.probe:
            return workspace_probes.compare(args, Path(output).resolve(), revisions, replay)
        by_phase = {}
        for i in range(args.rounds):
            for label, library in (revisions if i % 2 == 0 else reversed(revisions)):
                run = Path(output) / f"{i}-{label}"
                root = run / "package"
                cache = run / "cache"
                root.mkdir(parents=True)
                cache.mkdir()
                for f in ("DESCRIPTION", "NAMESPACE"):
                    if (args.package / f).is_file():
                        shutil.copy2(args.package / f, root / f)
                shutil.copytree(args.package / "R", root / "R")
                for path in paths:
                    target = root / path
                    if not target.exists():
                        target.parent.mkdir(parents=True, exist_ok=True)
                        shutil.copy2(args.package / path, target)
                sources = sorted(p for p in (root / "R").iterdir() if p.suffix.lower() == ".r" and p.is_file())
                if not sources:
                    parser.error("package has no direct R source files")
                changed = (root / "R" / "AAA.R") if (root / "R" / "AAA.R").is_file() else sources[0]
                with changed.open("ab") as f:
                    f.write(b"\ninvisible(NULL)\nreopen_probe_old <- function() NULL\n")
                for phase in ("cold", "warm", "changed"):
                    name = "reopen_probe_new" if phase == "changed" else "reopen_probe_old"
                    if phase == "changed":
                        changed.write_bytes(changed.read_bytes().replace(b"reopen_probe_old", name.encode()))
                    result = replay(root, cache, run / phase, library, changed, name, args.timeout,
                                    [root / path for path in paths], args.metadata_idle, args.inlay_range)
                    if args.inlay_range:
                        actual = result["inlay_hints"]
                        if actual != by_phase.setdefault(phase, actual):
                            raise ValueError(f"Inlay positions or labels changed during {phase} replay")
                    print(json.dumps(dict(round=i + 1, revision=label, phase=phase, **result)), flush=True)


if __name__ == "__main__":
    main()
