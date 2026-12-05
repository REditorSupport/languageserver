"""Resource measurements for the package-workspace mode of workspace-loading.py."""
import json
import platform
from pathlib import Path
import statistics
import subprocess
import time


def prepare_fixture(root, files, lines):
    contexts = [
        ("R6", "jsonlite"), ("R6", "jsonlite", "digest"), ("fs", "callr", "digest"),
        ("collections", "fs"), ("xml2", "R6"), ("callr", "collections", "digest"),
        ("jsonlite", "xml2", "fs"), ("digest", "R6", "jsonlite")
    ]
    contents = {root / "DESCRIPTION": "Package: loadingfixture\nVersion: 0.0.1\n",
                root / "NAMESPACE": "exportPattern(\"^bench_metadata_\")\n"}
    for i in range(files):
        imports = [f"library({package})" for package in contexts[i % len(contexts)]]
        definition = [f"bench_metadata_{i:04d} <- function(x) {{",
                      *[f"  x <- x + {j + 1}L" for j in range(lines)], "  x", "}"]
        contents[root / "R" / f"file-{i:05d}.R"] = "\n".join(imports + definition) + "\n"

    # Keep mtimes identical on warm runs and reject unrelated/existing fixtures.
    existing = set(root.iterdir()) - {root / "R"}
    if existing - set(contents) or set((root / "R").iterdir()) - set(contents):
        raise ValueError("use a dedicated, empty directory for the first --metadata-resources run")
    for path, value in contents.items():
        if path.exists():
            if path.read_text(encoding="utf-8") != value:
                raise ValueError(f"existing fixture contents differ: {path}")
        else:
            path.write_text(value, encoding="utf-8")


def server_env(args, state):
    cache = args.cache_dir.resolve()
    root = args.root.resolve()
    if cache == root or root in cache.parents:
        raise ValueError("use a cache directory outside the source fixture")
    cache.mkdir(parents=True, exist_ok=True)
    return {
        "R_USER_CACHE_DIR": str(cache), "XDG_CACHE_HOME": str(cache),
        "R_LANGSVR_PACKAGE_CACHE_DIR": str(cache / "metadata"),
        "LANGSVR_BENCH_OBSERVER": str(Path(__file__).with_name("workspace-resources.R").resolve()),
        "LANGSVR_BENCH_STATE": str(state), "LANGSVR_BENCH_FILES": str(args.files),
        "LANGSVR_BENCH_CORES": str(args.cores), "R_MAX_VSIZE": f"{args.heap_mib}M",
        "LANGSVR_BENCH_INDEX_MODE": args.index_mode,
        "LANGSVR_BENCH_AVAILABLE_MIB": "" if args.available_mib is None else str(args.available_mib),
        "OMP_NUM_THREADS": "1", "OPENBLAS_NUM_THREADS": "1", "VECLIB_MAXIMUM_THREADS": "1",
    }


def start_sampler(process, env, stderr):
    return subprocess.Popen(["Rscript", "--vanilla", env["LANGSVR_BENCH_OBSERVER"], str(process.pid)],
                            env=env, stdout=subprocess.DEVNULL, stderr=stderr)


def measure(send, receive, args, root, state, started):
    path = root / "R" / "file-00000.R"
    send("textDocument/didOpen", dict(textDocument=dict(uri=path.as_uri(), languageId="r",
         version=1, text=path.read_text(encoding="utf-8"))), notification=True)
    document = dict(textDocument=dict(uri=path.as_uri()))
    outline = send("textDocument/documentSymbol", document)
    symbols = send("workspace/symbol", dict(query="bench_metadata_"))
    probes = []
    active_file = state / "active.csv"
    while time.time() - started < 360:
        before = time.time()
        tick = time.monotonic()
        result = receive(send("completionItem/resolve", dict(label="startup-probe")))
        elapsed = time.monotonic() - tick
        if result.get("label") != "startup-probe":
            raise RuntimeError(f"Unexpected probe result: {result}")
        probes.append((before, 1000 * elapsed))
        if active_file.exists():
            # Only read complete samples; the process may be appending a row.
            rows = active_file.read_bytes().split(b"\n")[:-1]
            if len(rows) >= 3 and all(row.split(b",")[1:3] == [b"1", b"0"] for row in rows[-3:]):
                break
        time.sleep(0.1)
    else:
        raise TimeoutError("source index and metadata queues did not drain")

    actual = receive(symbols)
    names = [symbol["name"] for symbol in actual]
    expected = [f"bench_metadata_{i:04d}" for i in range(args.files)]
    if sorted(names) != sorted(expected) or not any(s["name"] == expected[0] for s in receive(outline)):
        raise AssertionError("incomplete workspace symbol or open outline result")

    active = [[float(x) for x in row.split(b",")] for row in rows]
    ready = next(row[0] for row in active if row[1])
    last_busy = max((row[0] for row in active if row[2]), default=started)
    idle = next(row[0] for row in active if row[1] and not row[2] and row[0] >= last_busy)
    memory = [[float(x) for x in row.split(b",")] for row in
              (state / "rss.csv").read_bytes().split(b"\n")[:-1]]
    memory = [row for row in memory if row[0] <= idle]
    if not memory or not any(row[3] > 1 for row in memory):
        raise RuntimeError("missing process-family memory observations")
    def latencies(values):
        if not values:
            return dict(n=0, median_ms=None, p95_ms=None)
        p95 = statistics.quantiles(values, n=100, method="inclusive")[94] if len(values) > 1 else values[0]
        return dict(n=len(values), median_ms=round(statistics.median(values), 2), p95_ms=round(p95, 2))

    limits = json.loads((state / "limits.json").read_text(encoding="utf-8"))
    return dict(platform=platform.system(), files=args.files, workspace_symbols=len(names), limits=limits,
                source_ready_s=round(ready - started, 3), all_idle_s=round(idle - started, 3),
                peak_server_mib=round(max(row[1] for row in memory), 1),
                peak_family_mib=round(max(row[2] for row in memory), 1),
                max_family_processes=int(max(row[3] for row in memory)), rss_samples=len(memory),
                peak_running_namespace=int(max(row[3] for row in active)),
                peak_running_members=int(max(row[4] for row in active)),
                source_probes=latencies([ms for stamp, ms in probes if stamp <= ready]),
                metadata_tail_probes=latencies([ms for stamp, ms in probes if ready < stamp <= idle]))
