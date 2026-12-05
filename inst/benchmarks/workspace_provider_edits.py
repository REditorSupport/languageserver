"""Replay simultaneous editor requests across incremental edits during package loading."""
import bisect
import json
import re
import statistics
import time


def utf16(text):
    return len(text.encode('utf-16-le')) // 2


def peer_function(path, opened):
    for source in sorted(path.parent.iterdir()):
        if source.is_file() and source.suffix.lower() == '.r' and source not in opened:
            text = source.read_text(encoding='utf-8')
            found = re.search(r'^([A-Za-z.][\w.]*)\s*(?:<-|=)\s*function\s*\(', text, re.MULTILINE)
            if found:
                return found.group(1)
    raise ValueError('the fixture needs a closed peer defining an ordinary function')


def version_text(prefix, version):
    names = ('early', 'intermediate_name', 'current_edit')
    tag = names[version - 1]
    fn = f'startup_probe_{tag}'
    arg = f'{prefix}_local_{tag}'
    second = f'step_{tag}'
    number = ('1L', '1234L', '987654L')[version - 1]
    # One astral character makes the checked positions genuinely UTF-16.
    line = f'    "🚀"; {fn}({arg}, {number})'
    return fn, arg, second, number, line


def position(row, line, offset):
    return dict(line=row, character=utf16(line[:offset]))


def token_row(data, row):
    if not data or len(data) % 5:
        raise AssertionError('empty or malformed semantic tokens')
    current = col = 0
    result = {}
    for offset in range(0, len(data), 5):
        delta, column, width, kind, modifiers = data[offset:offset + 5]
        current += delta
        col = column if delta else col + column
        if current == row:
            result[col] = (width, kind, modifiers)
        elif current > row:
            break
    return result


def samples(state):
    path = state / 'active.csv'
    if not path.exists():
        return []
    return [tuple(map(float, line.split(b','))) for line in path.read_bytes().split(b'\n')[:-1]]


def wait_idle(state, after):
    deadline = time.monotonic() + 240
    while time.monotonic() < deadline:
        activity = samples(state)
        if len(activity) >= 3 and activity[-3][0] >= after and all(r[1:3] == (1., 0.) for r in activity[-3:]):
            return activity
        time.sleep(.05)
    raise TimeoutError('source index and metadata did not settle')


def checked_result(receive_packet, request, timeout=120):
    arrival, reply = receive_packet(request, timeout=timeout)
    if 'error' in reply:
        raise RuntimeError(reply)
    return arrival, reply['result']


def open_source(send, path):
    send('textDocument/didOpen', dict(textDocument=dict(uri=path.as_uri(), languageId='r', version=1,
         text=path.read_text(encoding='utf-8'))), notification=True)


def start_lenses(send, receive_packet, path, names):
    open_source(send, path)
    _, offered = checked_result(receive_packet, send('textDocument/codeLens', dict(textDocument=dict(uri=path.as_uri()))))
    members = [lens for lens in offered if lens['data'].get('memberDefinition')]
    requests = []
    for name in names:
        lens = next((lens for lens in members if lens['data']['symbol'] == name), None)
        if lens is None:
            raise ValueError(f'{path} has no member lens for {name!r}')
        sent = time.time()
        requests.append((lens, send('codeLens/resolve', lens), sent))
    return requests


def lens_results(receive_packet, requests, started):
    replies = []
    last = 0
    for lens, request, sent in requests:
        arrival, resolved = checked_result(receive_packet, request)
        last = max(last, arrival)
        if resolved['data'] != lens['data'] or resolved['range'] != lens['range']:
            raise AssertionError(('resolved wrong lens', lens, resolved))
        command = resolved['command']
        hits = command['arguments'][2] if command['command'] == 'editor.action.peekLocations' else []
        count = len(hits)
        if command['title'] != f"{count} call{'' if count == 1 else 's'}" or bool(command['command']) != bool(hits):
            raise AssertionError(('incorrect lens count', resolved))
        replies.append(dict(symbol=lens['data']['symbol'], range=lens['range'], definition=lens['data']['memberDefinition'],
                            count=count, locations=hits,
                            sent_s=round(sent - started, 4), arrival_s=round(arrival - started, 4),
                            ms=round((arrival - sent) * 1000, 2)))
    return replies, last


def measure_heartbeats(send, receive_packet, response_available, lenses, heartbeat, sent, current, repeat):
    late = None
    probes = []
    deadline = time.monotonic() + 240
    while True:
        arrival, value = checked_result(receive_packet, heartbeat)
        if value.get('label') != 'lens-heartbeat':
            raise AssertionError(value)
        probes.append((sent, arrival))
        finished = [response_available(request) for _, request, _ in lenses]
        if all(finished):
            return probes, late
        if late is None and any(finished) and all(response_available(request) for request, _ in current.values()):
            late = repeat()
        if time.monotonic() >= deadline:
            raise TimeoutError('member code lenses did not finish')
        time.sleep(.1)
        sent = time.time()
        heartbeat = send('completionItem/resolve', dict(label='lens-heartbeat'))


def heartbeat_stats(probes, start, end):
    # Include a probe sent into a blocked dispatcher even if its reply was
    # delivered after the final lens. Exclude idle probes sent after that lens.
    active = [(sent - start, 1000 * (arrival - sent)) for sent, arrival in probes if sent < end and arrival >= start]
    if not active:
        return dict(heartbeat_count=0, heartbeat_p50_ms=None, heartbeat_p95_ms=None,
                    heartbeat_max_ms=None, slowest_heartbeat_offset_s=None)
    times = [ms for _, ms in active]
    slowest, peak = max(active, key=lambda sample: sample[1])
    p95 = statistics.quantiles(times, n=100, method='inclusive')[94] if len(times) > 1 else times[0]
    return dict(heartbeat_count=len(times), heartbeat_p50_ms=statistics.median(times),
                heartbeat_p95_ms=p95, heartbeat_max_ms=peak, slowest_heartbeat_offset_s=slowest)


def measure(send, receive_packet, path, peer, state, started, generated, lens_source=None, lens_names=(),
            response_available=None):
    doc = dict(textDocument=dict(uri=path.as_uri()))
    closed = peer_function(path, (path, peer, lens_source))
    cases = [version_text(closed, v) for v in range(1, 4)]
    definitions = [f'{fn} <- function(x, {second}) x + {second}' for fn, _, second, _, _ in cases]
    formals = ', '.join(case[1] for case in cases)
    # Existing source files are only overlaid in the editor's didOpen message.
    prefix = path.read_text(encoding='utf-8') + '\n' + '\n'.join(definitions) + '\n'
    prefix += f'startup_probe_driver <- function({formals}) {{\n'
    if generated:
        prefix += f'    glue::glue("value {{{cases[0][1]}}}")\n'
    row = len(prefix.splitlines())

    def open_probe():
        send('textDocument/didOpen', dict(textDocument=dict(**doc['textDocument'], languageId='r', version=1,
             text=prefix + cases[0][-1] + '\n}\n')), notification=True)

    if lens_source is None:
        open_probe()
    open_source(send, peer)
    # A separate document owns the package-wide request, so edits of the probe
    # do not cancel its preparation.
    deep = send('textDocument/prepareTypeHierarchy', dict(textDocument=dict(uri=peer.as_uri()),
                position=dict(line=0, character=0)))
    if lens_source is not None:
        # Initial full-package hydration can take several minutes on a busy host.
        # Its completion is a prerequisite for the timed post-preparation batch.
        deep_arrival, _ = checked_result(receive_packet, deep, timeout=600)
        before_scan = wait_idle(state, deep_arrival)
        lenses = start_lenses(send, receive_packet, lens_source, lens_names)
        time.sleep(.075)
        probe_start = time.time()
        heartbeat = send('completionItem/resolve', dict(label='lens-heartbeat'))
        open_probe()

    def burst(version, keys=None):
        fn, arg, _, number, line = cases[version - 1]
        area = dict(start=dict(line=row, character=0), end=dict(line=row + 1, character=0))
        queries = dict(full=('semanticTokens/full', {}),
                       viewport=('semanticTokens/range', dict(range=area)),
                       completion=('completion', dict(position=position(row, line, line.index(arg) + len(closed)),
                                                       context=dict(triggerKind=1))),
                       hover=('hover', dict(position=position(row, line, line.index(fn) + 2))),
                       signature=('signatureHelp', dict(position=position(row, line, line.index(number)))))
        requests = {}
        for key, (method, params) in queries.items():
            if keys is not None and key not in keys:
                continue
            before = time.time()
            requests[key] = (send('textDocument/' + method, {**doc, **params}), before)
        return requests

    rounds = [burst(1)]
    if lens_source is None:
        deadline = time.monotonic() + 120
        while time.monotonic() < deadline:
            activity = samples(state)
            if activity and sum(activity[-1][3:5]) > 0:
                break
            time.sleep(.025)
        else:
            raise TimeoutError('no observed running namespace or member job; increase the fixture size')

    for version in (2, 3):
        previous = cases[version - 2][-1]
        edit = dict(start=dict(line=row, character=0), end=position(row, previous, len(previous)))
        send('textDocument/didChange', dict(textDocument=dict(**doc['textDocument'], version=version),
             contentChanges=[dict(range=edit, text=cases[version - 1][-1])]), notification=True)
        rounds.append(burst(version))

    def collect(requests, version, obsolete=False):
        fn, arg, parameter, number, line = cases[version - 1]
        stats = {}
        data = {}
        for key, (request, before) in requests.items():
            arrival, reply = receive_packet(request)
            timing = dict(ms=round((arrival - before) * 1000, 2), sent_s=before - started,
                          arrival_s=arrival - started)
            stats[key] = timing
            if 'error' in reply:
                code = reply['error']['code']
                if obsolete and code in (-32800, -32801):
                    timing['cancelled'] = True
                    continue
                raise RuntimeError(reply)
            result = reply['result']
            if key in ('full', 'viewport'):
                tokens = token_row(result['data'], row)
                for name, kind in ((fn, 12), (arg, 7), (number, 19)):
                    col = position(row, line, line.index(name))['character']
                    if tokens.get(col, ())[:2] != (utf16(name), kind):
                        raise AssertionError((version, key, name, col, tokens))
                data[key] = tokens
            elif key == 'completion':
                items = {item['label']: item for item in result['items']}
                labels = set(items)
                if arg not in labels or (closed not in labels and not result['isIncomplete']):
                    raise AssertionError((version, closed, arg, sorted(labels), result['isIncomplete']))
                context = items[arg].get('data', {})
                if 'completion_version' in context and context['completion_version'] != version:
                    raise AssertionError((version, 'stale completion', context))
                expected = dict(row=row, col=line.index(arg) + len(closed))
                if 'completion_position' in context and context['completion_position'] != expected:
                    raise AssertionError((version, 'wrong completion position', context, expected))
                timing.update(has_closed=closed in labels, incomplete=result['isIncomplete'])
                data[key] = labels
            elif key == 'hover':
                loc = result['range']
                if loc != dict(start=position(row, line, line.index(fn)),
                               end=position(row, line, line.index(fn) + len(fn))) or fn not in str(result['contents']):
                    raise AssertionError((version, key, result))
                data[key] = result
            else:
                label = result['signatures'][0]['label']
                if fn not in label or parameter not in label or result['activeParameter'] != 1:
                    raise AssertionError((version, key, result))
                data[key] = result
        return stats, data

    if lens_source is not None:
        # Collect heartbeats before waiting on any editor provider. The reader
        # timestamps every response as it arrives, including cancelled views.
        probes, late = measure_heartbeats(send, receive_packet, response_available, lenses, heartbeat, probe_start,
                                          rounds[-1], lambda: burst(3, ('viewport', 'hover')))
        resolved, last_lens = lens_results(receive_packet, lenses, started)

    results = []
    for v, requests in enumerate(rounds, 1):
        timing, checked = collect(requests, v, obsolete=v < len(rounds))
        results.append(timing)
    if lens_source is None:
        deep_arrival, _ = checked_result(receive_packet, deep)
    activity = wait_idle(state, time.time())

    settled_timing, settled = collect(burst(3), 3)
    for key in ('full', 'viewport', 'hover', 'signature'):
        if checked[key] != settled[key]:
            raise AssertionError(f'current {key} output differs after preparation')
    if closed not in settled['completion'] or not checked['completion'] <= settled['completion']:
        raise AssertionError('settled completion failed to include current local and closed names')
    stamps = [r[0] for r in activity]

    def phase(at):
        index = bisect.bisect_right(stamps, at + started) - 1
        if index < 0:
            return None
        _, ready, busy, namespace, member = activity[index]
        return dict(source_ready=bool(ready), busy=bool(busy), namespace=int(namespace), member=int(member))

    if lens_source is not None:
        if closed not in checked['completion']:
            raise AssertionError('post-preparation completion omitted the known closed function')
        beat_arrival = probes[0][1]
        last_edit = max(item['arrival_s'] for item in results[-1].values())
        late_timing = None
        late_busy = None
        if late is not None:
            late_timing, late_data = collect(late, 3)
            if any(value != checked[key] for key, value in late_data.items()):
                raise AssertionError('late viewport or hover differs from the verified current version')
            overlapping = [item for item in late_timing.values() if item['sent_s'] + started < last_lens]
            if overlapping:
                late_busy = all(item['arrival_s'] + started < last_lens for item in overlapping)
        # All arrival times come from the independent stdout reader, even when
        # the client collects the corresponding response much later.
        return dict(source=path.name, preparation_source=peer.name, lens_source=lens_source.name,
                    closed_completion=closed, versions=results, settled=settled_timing,
                    limits=json.loads((state / 'limits.json').read_text()),
                    prepared_s=round(before_scan[-1][0] - started, 4), lenses=resolved,
                    heartbeat_ms=round(1000 * (beat_arrival - probe_start), 2), late_providers=late_timing,
                    late_finished_while_busy=late_busy,
                    **heartbeat_stats(probes, lenses[0][2], last_lens),
                    final_version_finished_while_busy=max(started + last_edit, beat_arrival) < last_lens)

    for timing in results:
        for item in timing.values():
            item['workers_at_send'] = phase(item['sent_s'])
            item['workers_at_reply'] = phase(item['arrival_s'])
    last_reply = max(item['arrival_s'] for item in results[-1].values()) + started
    # Require a subsequent busy sample too: a stale pre-idle sample can precede
    # a buffered reply that actually arrived after all jobs finished.
    busy_at_reply = all(item['workers_at_reply'] and item['workers_at_reply']['busy'] for item in results[-1].values())
    later_source = any(r[0] >= last_reply and not r[1] and r[2] for r in activity)
    later_metadata = any(r[0] >= last_reply and r[3] + r[4] > 0 for r in activity)
    return dict(source=path.name, closed_completion=closed, versions=results, settled=settled_timing,
                limits=json.loads((state / 'limits.json').read_text()),
                source_ready_s=round(next(r[0] for r in activity if r[1]) - started, 4),
                competing_reply_s=round(deep_arrival - started, 4),
                last_metadata_observation_s=round(max(r[0] for r in activity if r[3] + r[4] > 0) - started, 4),
                later_source_work=later_source, later_metadata_work=later_metadata,
                final_version_finished_while_busy=bool(busy_at_reply and (later_source or later_metadata)))
