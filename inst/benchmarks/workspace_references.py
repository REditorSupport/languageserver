"""Sparse, verified package References requests for workspace-loading.py."""
import statistics
import time


def prepare(root, files):
    owner = root / "R" / "owner.R"
    caller = root / "R" / "caller.R"
    lines = {owner: "needle <- function() 1L", caller: "caller <- function() needle()"}
    for i in range(files - 2):
        body = "needle()" if i % 200 == 0 else "1L"
        lines[root / "R" / f"file-{i:05d}.R"] = f"helper_{i:05d} <- function() {body}"
    contents = {root / "DESCRIPTION": "Package: postingsfixture\nVersion: 0.0.1\n",
                root / "NAMESPACE": "export(needle)\n"}
    contents.update({path: text + "\n" for path, text in lines.items()})
    if set(root.iterdir()) - set(contents) - {root / "R"} or set((root / "R").iterdir()) - set(lines):
        raise ValueError("use a dedicated, empty directory for the first reference replay")
    for path, text in contents.items():
        if path.exists():
            if path.read_text(encoding="utf-8") != text:
                raise ValueError(f"existing fixture contents differ: {path}")
        else:
            path.write_text(text, encoding="utf-8")
    expected = sorted((path.as_uri(), text.index("needle"), text.index("needle") + 6)
                      for path, text in lines.items() if "needle" in text)
    return caller, owner, expected


def measure(send, receive, fixture, requests):
    caller, owner, expected = fixture
    doc = dict(textDocument=dict(uri=caller.as_uri()))
    source = caller.read_text(encoding="utf-8")
    send("textDocument/didOpen", dict(textDocument=dict(uri=caller.as_uri(), languageId="r",
        version=1, text=source)), notification=True)
    start = time.monotonic()
    symbols = receive(send("workspace/symbol", dict(query="needle")))
    inventory_ms = 1000 * (time.monotonic() - start)
    if len(symbols) != 1 or symbols[0]["location"]["uri"] != owner.as_uri():
        raise RuntimeError("unexpected workspace symbol result")
    receive(send("textDocument/documentSymbol", doc))
    times = []
    for i in range(requests):
        start = time.monotonic()
        result = receive(send("textDocument/references", dict(**doc,
            position=dict(line=0, character=source.index("needle") + 1), context=dict(includeDeclaration=True))))
        times.append(1000 * (time.monotonic() - start))
        actual = sorted((x["uri"], x["range"]["start"]["character"], x["range"]["end"]["character"]) for x in result)
        if actual != expected or any(x["range"]["start"]["line"] or x["range"]["end"]["line"] for x in result):
            raise RuntimeError("incorrect reference locations")
    return dict(locations=len(expected), inventory_ms=inventory_ms, first_ms=times[0],
                repeat_median_ms=statistics.median(times[1:]))
