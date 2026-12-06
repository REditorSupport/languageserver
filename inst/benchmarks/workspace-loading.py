# Workspace startup latency. Requires Python 3 and an installed languageserver.
import argparse
import json
import math
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import sys
import tempfile
import threading
import time

parser = argparse.ArgumentParser()
parser.add_argument('library')
parser.add_argument('--root', type=Path)
parser.add_argument('--files', type=int)
parser.add_argument('--lines', type=int)
parser.add_argument('--symbols', type=int, default=50)
parser.add_argument('--requests', type=int, default=100)
parser.add_argument('--cached', action='store_true')
parser.add_argument('--package', action='store_true')
parser.add_argument('--keep-fixture', action='store_true')
parser.add_argument('--metadata-resources', action='store_true',
                    help='Measure source indexing, metadata workers, peak memory and probe latency')
parser.add_argument('--reference-postings', action='store_true',
                    help='Measure first and repeated exact References on a sparse package workspace')
parser.add_argument('--provider-edits', action='store_true',
                    help='Send interactive requests across document versions during package preparation')
parser.add_argument('--source', type=Path, help='Existing package-relative R source for --provider-edits')
parser.add_argument('--post-preparation', type=Path, metavar='LENS_SOURCE',
                    help='After package preparation, resolve member lenses from this R source during --provider-edits')
parser.add_argument('--peer', type=Path, help='Package-relative R source to open for type hierarchy preparation')
parser.add_argument('--lens-names',
                    help='First member lens with each of these comma-separated names in --post-preparation')
parser.add_argument('--max-heartbeat-ms', type=float, metavar='MS',
                    help='Require every heartbeat overlapping post-preparation code lens resolution to meet this budget')
parser.add_argument('--require-early', action='store_true',
                    help='Require all final edit replies before the competing preparation or lens requests finish')
parser.add_argument('--cache-dir', type=Path, help='Dedicated cache for this revision in metadata or reference replays')
parser.add_argument('--cores', type=int, default=4, help='Model this many logical CPUs in the worker pools')
parser.add_argument('--heap-mib', type=int, default=768, help='R vector heap limit per process in MiB')
parser.add_argument('--available-mib', type=int, help='Model this much available RAM for background metadata admission')
parser.add_argument('--index-mode', choices=('auto', 'full'), default='auto', help='Workspace mode for the resource replay')
args = parser.parse_args()
observed = args.metadata_resources or args.provider_edits
if args.provider_edits and (args.metadata_resources or args.reference_postings):
    parser.error('--provider-edits runs separately from other fixture modes')
if (args.source or args.require_early) and not args.provider_edits:
    parser.error('--source and --require-early require --provider-edits')
if (args.post_preparation or args.peer) and not (args.provider_edits and args.source):
    parser.error('--post-preparation and --peer require --provider-edits with an existing --source')
if args.max_heartbeat_ms is not None and (not args.post_preparation or
        not math.isfinite(args.max_heartbeat_ms) or args.max_heartbeat_ms <= 0):
    parser.error('--max-heartbeat-ms requires --post-preparation and a positive finite budget')
if args.lens_names and not args.post_preparation:
    parser.error('--lens-names requires --post-preparation')
if args.provider_edits and args.index_mode != 'auto':
    parser.error('--provider-edits measures automatic package loading')
if args.files is None:
    args.files = 48 if observed else 3000
if args.lines is None:
    args.lines = 25 if observed else 1000
if min(args.files, args.lines, args.symbols, args.requests) < 1:
    parser.error('files, lines, symbols and requests must be positive')
if observed:
    if args.available_mib is not None and args.available_mib <= 0:
        parser.error('--available-mib must be positive')
    if not args.root or not args.cache_dir or args.cached or min(args.cores, args.heap_mib) < 1:
        parser.error('observed workspace replays need --root and --cache-dir, positive limits, and natural cache warmup')
    # The helper lives inside the R package source tree.
    sys.dont_write_bytecode = True
    import workspace_resources as resources
    if args.provider_edits:
        import workspace_provider_edits
if args.reference_postings:
    if args.cached or args.metadata_resources or args.files < 2 or args.requests < 2:
        parser.error('--reference-postings needs an independent fixture, two files and two requests or more')
    sys.dont_write_bytecode = True
    import workspace_references

root = args.root.resolve() if args.root else Path(tempfile.mkdtemp(prefix='workspace-loading-'))
if args.source and (not (root / 'DESCRIPTION').is_file() or not (root / 'R').is_dir()):
    parser.error('--source needs an existing package workspace')
root.mkdir(parents=True, exist_ok=True)
source_dir = root / 'R' if args.package or observed or args.reference_postings else root
source_dir.mkdir(exist_ok=True)
lens_source = None
if args.provider_edits and args.source:
    path = (root / args.source).resolve()
    sources = sorted(p for p in source_dir.iterdir() if p.is_file() and p.suffix.lower() == '.r')
    if path not in sources or len(sources) < 3:
        parser.error('--source must be in the package R directory, with at least two peer sources')
    args.files = len(sources)
    lens_source = (root / args.post_preparation).resolve() if args.post_preparation else None
    if lens_source is not None and len(sources) < 4:
        parser.error('--post-preparation needs the edit, lens and preparation files plus a closed peer')
    if lens_source is not None and (lens_source not in sources or lens_source == path):
        parser.error('--post-preparation must name a different file in the package R directory')
    peer = (root / args.peer).resolve() if args.peer else next(p for p in sources if p not in (path, lens_source))
    if peer not in sources or peer in (path, lens_source):
        parser.error('--peer must name another file in the package R directory')
elif observed:
    if args.provider_edits and args.files < 3:
        parser.error('--provider-edits needs at least three package files')
    resources.prepare_fixture(root, args.files, args.lines)
    if args.provider_edits:
        path, peer = source_dir / 'file-00000.R', source_dir / 'file-00001.R'
elif args.reference_postings:
    reference_fixture = workspace_references.prepare(root, args.files)
else:
    if args.package:
        (root / 'DESCRIPTION').write_text('Package: loadingfixture\nVersion: 0.0.1\n')
    content = '\n'.join(f'value_{i % args.symbols:04d} <- sum(c(1, 2, 3))'
                        for i in range(args.lines)) + '\n'
    for i in range(args.files):
        (source_dir / f'file-{i:05d}.R').write_text(content, encoding='utf-8')
env = os.environ.copy()
env['R_LIBS'] = os.pathsep.join(filter(None, (
    str(Path(args.library).resolve()), env.get('R_LIBS', ''))))
env['R_USER_CACHE_DIR'] = str(root / '.cache')
env['LANGSVR_BENCH_ROOT'] = str(root)
env['LANGSVR_BENCH_SOURCES'] = str(source_dir)
if args.cached:
    # All files share content. Parse it once to construct an exact warm cache,
    # without waiting for thousands of asynchronous indexing tasks to finish.
    subprocess.run(['Rscript', '--vanilla', '-e', '''
        library(languageserver)
        root <- Sys.getenv("LANGSVR_BENCH_ROOT")
        paths <- list.files(Sys.getenv("LANGSVR_BENCH_SOURCES"),
            pattern = "^file-.*[.]R$", full.names = TRUE)
        index <- languageserver:::WorkspaceIndex$new(root)
        template <- languageserver:::index_shallow_summary(paths[[1L]],
            languageserver:::read_text_lines(paths[[1L]]), root)
        metadata <- file.info(paths)
        summaries <- lapply(seq_along(paths), function(i) {
            summary <- template
            summary$path <- paths[[i]]
            summary$uri <- languageserver:::path_to_uri(paths[[i]])
            summary$size <- as.numeric(metadata$size[[i]])
            summary$mtime <- as.numeric(metadata$mtime[[i]])
            summary
        })
        dir.create(dirname(index$cache_file()), recursive = TRUE, showWarnings = FALSE)
        saveRDS(list(version = languageserver:::index_cache_version,
            root = index$root, summaries = summaries), index$cache_file())
    '''], env=env, check=True)
program = ('options(languageserver.diagnostics=FALSE, '
           f'languageserver.index_persistent_cache={"TRUE" if args.cached else "FALSE"}); '
           'library(languageserver); Rprof("startup.Rprof", interval=0.001); '
           'languageserver::run(); Rprof(NULL)')
if observed:
    # Keep worker logs and samples outside the workspace being indexed.
    state = tempfile.TemporaryDirectory(prefix='metadata-resources-')
    env.update(resources.server_env(args, Path(state.name)))
    program = 'source(Sys.getenv("LANGSVR_BENCH_OBSERVER"))'
elif args.reference_postings:
    state = tempfile.TemporaryDirectory(prefix='workspace-references-')
    cache = args.cache_dir.resolve() if args.cache_dir else Path(state.name) / 'cache'
    if cache == root or root in cache.parents:
        parser.error('use a cache directory outside the source fixture')
    env.update(R_USER_CACHE_DIR=str(cache), XDG_CACHE_HOME=str(cache), R_LANGSVR_PACKAGE_CACHE_DIR=str(cache / 'metadata'))
    program = 'options(languageserver.diagnostics=FALSE, languageserver.index_mode="auto"); languageserver::run()'
condition = threading.Condition()
responses = {}
seen_edit_responses = set() if args.provider_edits else None
reader_errors = []
reader_finished = False
next_id = 0
stderr_path = (Path(state.name) if observed or args.reference_postings else root) / 'stderr.log'
stderr = stderr_path.open('wb')
started = time.time()
process = subprocess.Popen(['Rscript', '--vanilla', '-e', program], env=env, cwd=root,
    stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=stderr)


def read_responses():
    global reader_finished
    try:
        while True:
            headers = {}
            while True:
                line = process.stdout.readline()
                if not line:
                    return
                if line == b'\r\n':
                    break
                key, value = line.decode().split(':', 1)
                headers[key.lower()] = value.strip()
            payload = json.loads(process.stdout.read(int(headers['content-length'])))
            if 'id' in payload and 'method' not in payload:
                with condition:
                    if seen_edit_responses is not None:
                        if payload['id'] in seen_edit_responses:
                            raise AssertionError(f"Multiple responses to request {payload['id']}")
                        seen_edit_responses.add(payload['id'])
                    responses[payload['id']] = (time.time(), payload)
                    condition.notify_all()
    except Exception as error:
        with condition:
            reader_errors.append(error)
    finally:
        with condition:
            reader_finished = True
            condition.notify_all()


def send(method, params=None, notification=False):
    global next_id
    payload = dict(jsonrpc='2.0', method=method, params=params or {})
    if not notification:
        next_id += 1
        payload['id'] = next_id
    body = json.dumps(payload, separators=(',', ':')).encode()
    process.stdin.write(f'Content-Length: {len(body)}\r\n\r\n'.encode() + body)
    process.stdin.flush()
    return next_id


def receive_packet(request_id, timeout=120):
    with condition:
        if not condition.wait_for(lambda: request_id in responses or reader_errors or reader_finished,
                                  timeout=timeout):
            raise TimeoutError(f'No response to request {request_id}')
        if reader_errors:
            raise reader_errors[0]
        if request_id not in responses:
            raise RuntimeError('Server output closed: ' + stderr_path.read_text(errors='replace'))
        return responses.pop(request_id)


def response_available(request_id):
    with condition:
        return request_id in responses


def receive(request_id):
    _, response = receive_packet(request_id)
    if 'error' in response:
        raise RuntimeError(response)
    return response.get('result')


sampler = resources.start_sampler(process, env, stderr) if args.metadata_resources else None
reader = threading.Thread(target=read_responses, daemon=True)
reader.start()
try:
    receive(send('initialize', dict(rootUri=root.as_uri(), capabilities={})))
    send('initialized', notification=True)
    if args.metadata_resources:
        result = resources.measure(send, receive, args, root, Path(state.name), started)
        print(json.dumps(result), flush=True)
    elif args.provider_edits:
        lens_names = (args.lens_names or 'has,get,set,remove,clear,size').split(',')
        result = workspace_provider_edits.measure(send, receive_packet, path, peer, Path(state.name), started,
                                                  generated=not args.source, lens_source=lens_source,
                                                  lens_names=lens_names, response_available=response_available)
        print(json.dumps(result), flush=True)
    elif args.reference_postings:
        result = workspace_references.measure(send, receive, reference_fixture, args.requests)
        print(json.dumps(dict(files=args.files, **result)), flush=True)
    else:
        timings = []
        for i in range(args.requests):
            started = time.monotonic()
            result = receive(send('completionItem/resolve', dict(label='startup-probe')))
            if result.get('label') != 'startup-probe':
                raise RuntimeError(f'Unexpected probe result: {result}')
            elapsed = (time.monotonic() - started) * 1000
            timings.append(elapsed)
            print(json.dumps(dict(request=i + 1, elapsed_ms=round(elapsed, 3))), flush=True)
            time.sleep(0.1)
        print(json.dumps(dict(root=str(root), files=args.files, lines=args.files * args.lines,
            cached=args.cached, package=args.package, first_ms=round(timings[0], 3),
            median_ms=round(statistics.median(timings), 3), max_ms=round(max(timings), 3))), flush=True)
    receive(send('shutdown'))
    send('exit', notification=True)
    process.wait(timeout=10)
    if process.returncode:
        raise RuntimeError(f'Server exited with status {process.returncode}')
    if args.max_heartbeat_ms is not None:
        peak = result['heartbeat_max_ms']
        if peak is None:
            raise AssertionError('No heartbeat overlapped the lens batch; select a longer workload')
        if peak > args.max_heartbeat_ms:
            raise AssertionError(f'In-batch heartbeat took {peak:.2f} ms, exceeding {args.max_heartbeat_ms:g} ms')
    if args.require_early and result.get('late_finished_while_busy') is False:
        raise AssertionError('The repeated viewport or Hover waited for all observed lenses')
    if args.require_early and not result['final_version_finished_while_busy']:
        raise AssertionError('The current edit did not receive all replies while the competing workload was active')
finally:
    if process.poll() is None:
        process.kill()
        process.wait()
    reader.join(timeout=10)
    if sampler is not None:
        try:
            sampler.wait(timeout=5)
        except subprocess.TimeoutExpired:
            sampler.kill()
            sampler.wait()
    stderr.close()
    if observed or args.reference_postings:
        state.cleanup()
    if args.root is None and not args.keep_fixture:
        shutil.rmtree(root)
if args.provider_edits and reader_errors:
    raise reader_errors[0]
