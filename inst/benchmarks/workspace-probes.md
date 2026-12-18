# Cross-file regression checks

Run `workspace-reopen.py` from the checkout containing the benchmarks. Each
probe starts a fresh server over stdio, opens one file, and checks the answer
to every request, including the first. A wrong location, missing field or
unexpected edit fails the run. The probes leave the original sources alone.

## Run a comparison

Use Python 3.9 or newer, Rscript and two separate R libraries with the server
installed. Both installations need the same dependencies. The RSS sampler
uses the R package `ps` to inspect the server and its children.

```sh
python3 -B inst/benchmarks/workspace-reopen.py \
  --baseline /path/to/base/library --candidate /path/to/candidate/library \
  --probe all --peers 48 --rounds 2 --repeats 20 --max-documents 3
```

This creates a package with 48 unrelated source files and two or three
files for the request. The document limit checks that automatic indexing
leaves the unrelated files closed. To exercise a real package, supply
`--package /path/to/lintr` in place of `--peers 48 --max-documents 3`.
The runner copies DESCRIPTION, NAMESPACE and R/ into a temporary workspace
and adds the same small probe files. Real packages can require eager
analysis of additional sources. A filename collision stops setup.

| Probe | Checks |
| --- | --- |
| `definition` | Go to Definition on the generator in `ProbeBox$new()` returns the full assignment in the closed file. |
| `hierarchy` | Prepare Type Hierarchy on the generator, follow the parent, then return through its children. All three selections must have the expected URI and name range. |
| `completion` | After `probe_box <- ProbeBox$new()`, completing `probe_box$probe_v` offers the field and replaces the correct prefix. |
| `hover` | Hover on `ProbeBox$new()$probe_value` shows the declared literal at the correct range. |
| `references` | The parameter declaration, body use and named argument in the other file are the complete set of locations. |
| `rename` | All three sites receive the expected replacement. No edits are applied. |

## Interpret the output

Each JSON line describes a single launch or a comparison by phase. Each
revision starts with a new cache. The warm launch reuses that revision's
cache and must restore at least one summary. The runner alternates which
revision runs first between rounds. Use the same machine, R version and
installed packages for both builds. Keep other work off the host when
comparing small differences.

- `initialize_ms` measures process launch through the initialize reply.
  `catalog_ms` measures launch through the first complete source catalog.
- `first_ms` measures the first verified operation after an outline request
  on the open buffer. It includes any wait for indexing and, for hierarchy,
  the three requests together. `launch_to_first_ms` also includes process
  startup, opening the buffer and getting the outline.
- `repeat_ms` records immediate repeats in that process. The summary reports
  their pooled median and nearest-rank p95. Other summary values are medians
  across launches of that revision and phase.
- `semantic_documents` counts retained documents after source indexing and
  cache writes settle. Some package metadata may still be in flight.
- `peak_server_mib` and `peak_family_mib` are maximum resident memory samples
  taken every 200 ms for the server and for the process family respectively.
  Summed RSS can count shared pages more than once and miss short spikes.

To enforce a time and memory budget, pass `--max-ratio` with a positive
multiplier. For example, `--max-ratio 1.5` fails when a candidate's summary
exceeds 1.5 times baseline plus 10 ms for a latency or 16 MiB for a memory
measurement. The latency checks cover initialization, catalog readiness,
launch to first reply, first operation and repeated p95. Choose a budget
using repeated measurements on the intended host. `--max-documents` applies
to every candidate launch independently of the timing budget.

## Local comparison on lintr

I used R 4.6.1 on macOS arm64 with the 148 R source files from
[lintr at c3d2935d](https://github.com/r-lib/lintr/tree/c3d2935d355230e28ee79c0a541fd137d005bc22).
The table compares the server at `e7b9d0e8` with `2a7602d0`. Values read
from baseline to candidate. Two pairs of fresh processes per workload and
phase ran in opposite revision orders, each with 20 repeats. Each pair used
the inserted examples above in a clean copy of the lintr workspace. These
measurements include lintr's indexing load. They do not estimate the
frequency of these operations in a typical editing session.

| Probe | Cache | First (s) | Launch to first (s) | Retained documents | Peak family RSS (MiB) | Repeat p95 (ms) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| definition | cold | 14.68 → 1.92 | 17.53 → 4.79 | 150 → 32 | 3,927 → 2,489 | 22.0 → 6.6 |
| definition | warm | 11.38 → 1.06 | 12.46 → 2.17 | 150 → 3 | 3,377 → 1,315 | 7.0 → 10.3 |
| hierarchy | cold | 14.98 → 2.21 | 17.81 → 5.17 | 151 → 32 | 3,704 → 2,379 | 82.6 → 127.5 |
| hierarchy | warm | 11.45 → 1.03 | 12.64 → 2.09 | 151 → 3 | 3,396 → 2,039 | 83.5 → 115.3 |
| completion | cold | 12.92 → 1.95 | 15.79 → 4.81 | 150 → 32 | 3,890 → 2,546 | 5.8 → 11.7 |
| completion | warm | 10.20 → 0.98 | 11.30 → 2.09 | 150 → 3 | 3,364 → 1,290 | 3.6 → 18.4 |
| hover | cold | 13.40 → 2.10 | 16.16 → 4.92 | 150 → 32 | 3,994 → 2,125 | 5.8 → 10.6 |
| hover | warm | 10.27 → 1.11 | 11.22 → 2.09 | 150 → 3 | 3,512 → 1,228 | 15.8 → 17.9 |
| references | cold | 5.86 → 4.06 | 8.58 → 6.99 | 150 → 91 | 3,632 → 3,385 | 445.2 → 115.5 |
| references | warm | 6.43 → 3.46 | 7.45 → 4.47 | 150 → 91 | 3,247 → 3,180 | 396.9 → 131.3 |
| rename | cold | 15.61 → 4.93 | 18.52 → 7.81 | 150 → 100 | 4,020 → 3,548 | 89.2 → 105.9 |
| rename | warm | 12.10 → 4.03 | 13.12 → 5.10 | 150 → 100 | 3,301 → 3,414 | 99.8 → 116.4 |

The first reply arrived earlier in every pair. For example, warm class
navigation retained three documents, while the baseline retained the full
package. Parameter lookups still examined many files because dynamic calls
and glue can affect argument matching. Several immediate repeats had a
higher p95, particularly the three-request hierarchy sequence. Background
work can continue during repeats, and a short run has few tail samples.
Warm Rename also had a slightly higher peak family RSS. Recheck those
metrics with more rounds before choosing limits for a specific runner.

## Follow-up on warm package requests

The follow-up compares `2dfddbdc` with `ff643a7d` on macOS arm64 and R
4.6.1. Both ran against the same lintr checkout and the same inserted probe
files as above. Each of three rounds alternated the revision order, with 20
immediate repeats per fresh server. Each row shows baseline → candidate.
The first operation and launch-to-first values are medians. Repeat p95
uses all 60 repeats for the indicated operation and cache state.

```sh
python3 -B inst/benchmarks/workspace-reopen.py \
  --baseline /path/to/base/library --candidate /path/to/candidate/library \
  --package /path/to/lintr --probe all --rounds 3 --repeats 20
```

| Probe | Cache | First (ms) | Launch to first (ms) | Repeat p95 (ms) | Retained documents | Peak family RSS (MiB) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| definition | cold | 2025 → 1717 | 5144 → 4692 | 10.3 → 39.7 | 32 → 32 | 2,291 → 2,442 |
| definition | warm | 1019 → 269 | 2192 → 1457 | 20.8 → 11.4 | 3 → 2 | 1,368 → 1,385 |
| hierarchy | cold | 2172 → 2056 | 5377 → 5131 | 140.0 → 25.8 | 32 → 32 | 2,492 → 2,185 |
| hierarchy | warm | 1071 → 280 | 2229 → 1451 | 123.8 → 14.4 | 3 → 2 | 2,099 → 1,397 |
| completion | cold | 2075 → 1670 | 5143 → 4689 | 10.2 → 53.5 | 32 → 32 | 2,477 → 2,454 |
| completion | warm | 1016 → 236 | 2236 → 1465 | 19.2 → 6.8 | 3 → 2 | 1,217 → 1,386 |
| hover | cold | 2116 → 1741 | 5159 → 4592 | 9.8 → 55.4 | 32 → 32 | 2,539 → 2,475 |
| hover | warm | 1145 → 381 | 2164 → 1493 | 19.9 → 16.2 | 3 → 2 | 1,291 → 1,351 |
| references | cold | 3860 → 1774 | 6768 → 4568 | 117.4 → 20.4 | 91 → 32 | 3,064 → 1,719 |
| references | warm | 3299 → 348 | 4325 → 1376 | 137.0 → 3.5 | 91 → 2 | 2,996 → 699 |
| rename | cold | 4411 → 1768 | 7270 → 4621 | 105.2 → 21.8 | 100 → 32 | 3,457 → 1,772 |
| rename | warm | 3768 → 357 | 4806 → 1393 | 114.3 → 3.7 | 100 → 2 | 3,213 → 698 |

R6 instances can lose method bytecode when their environments are rebound.
The server now keeps the large discovery, indexing and request handlers
in package functions. It starts the disk worker during initialization and
accepts cached summaries in small slices. For these examples the warm
parameter queries kept just the function definition and caller loaded.
Files with unresolved argument labels or ambiguous glue lookups can still
require wider analysis.

First operations and launch-to-first medians improved across the six cases.
The warm first-operation medians for Definition and Completion were below
300 ms, and those for References and Rename were below one second. The
warm hierarchy sequence had a repeated p95 below 50 ms. On cold launches
the repeated p95 rose for Definition, Completion and Hover. Warm Completion
also used about 169 MiB more peak family RSS. These are local measurements
of specific requests during startup. Timing and worker memory vary by host.
