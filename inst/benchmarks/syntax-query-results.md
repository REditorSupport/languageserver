# Syntax query performance review

The before build is `ecaf66a9` on master. The reviewed build is the source of
`34403d2a` on the integration branch. Both were byte-compiled, installed and
measured on the same Apple arm64 machine with R 4.6.1. Times are milliseconds.
Small differences in sub-millisecond operations vary between runs.

## Editor providers

The in-process harness used `R/semantic.R` from the before revision (1,397
lines) with three probe lines appended. Every process loaded a single package
installation. Five comparisons alternated which installation ran first. The
table reports the median across those comparisons, each of which verified 45
ordered provider results. The differing-cursor p95 measures 36 groups of 24
cursors. The repeated-cursor case exercises shared ancestry.

| Operation | Before | Reviewed |
| --- | ---: | ---: |
| Parse complete document and build provider indexes | 47.00 | 45.00 |
| Build viewport index | 0.875 | 1.000 |
| Build outline index | 0.625 | 0.438 |
| Selection, one cursor | 0.125 | 0.141 |
| Selection, 24 overlapping cursors | 1.906 | 0.281 |
| Selection, 24 differing cursors, p95 | 3.219 | 3.250 |
| Warm inline value request | 0.109 | 0.109 |
| First color response on already accepted source | 0.188 | 0.250 |
| Warm color or folding response | 0.047 | 0.047 |

The matcher shares one ancestry selection per distinct lexical site in a
request. This saves substantial work when cursors overlap. Distinct-cursor
tail latency was close to baseline in this run. First-use viewport and color
costs remain above baseline on this fixture.

A separate stdio replay alternated three fresh servers per revision on the
same source, with four edit cycles per launch. Each of the 24 edited requests
returned a nonempty selection on the first response. The first edit-to-selection
median was 68.43 ms before and 63.66 ms after the provider changes. Subsequent
steady-state requests measured 1.59 and 1.54 ms. This replay measured the
provider optimization in isolation, before packaging the fixed plans at install
time. In a separate 961-line fixture, warm hover and signature help measured
0.40 and 0.25 ms on both builds. Extract-action construction used 8 structural
queries after sharing facts within a request, down from 14 on the original PR
tip. It measured 0.47 ms versus 0.40 ms on master and 0.53 ms on that PR tip.

## Workspace operations

For the in-process tests, each workspace contained 24 files in a source chain.
Sparse files had one function each. Busy files had 16 functions, a class with
a method, and nested member expressions. Four fresh processes ran in
before/reviewed/reviewed/before order. The numbers are the median of each
installation's two runs, each using five timed batches. The harness verifies
the selected symbol, source graph and member definition range.

| Operation | Sparse before | Sparse reviewed | Busy before | Busy reviewed |
| --- | ---: | ---: | ---: | ---: |
| Index all 24 files | 281.00 | 211.25 | 315.50 | 265.00 |
| Replace one source edge and check invalidation | 8.78 | 6.56 | 8.81 | 6.72 |
| Warm workspace-symbol request | 0.086 | 0.086 | 0.098 | 0.098 |
| Parse and find member definition | 2.20 | 2.60 | 8.90 | 9.20 |
| Repeat member definition | 0.422 | 0.438 | 0.430 | 0.445 |

Workspace source selection now shares one filesystem observation with the
cache invalidation certificate. Native language scanning avoids allocating
scratch buffers for the common small query.

The full stdio References replay used a 28-file workspace and six fresh
server launches per revision in balanced order. Each response contained the
three expected URI and UTF-16 range pairs. Median time to workspace inventory
was 802.42 ms before and 799.30 ms reviewed. The first References reply took
175.48 and 175.46 ms. Repeated References took 4.94 and 4.98 ms. A fresh
parse worker previously compiled 30 fixed rules, taking about 5 ms per newly
started worker. With install-time compilation, its first small parse measured
9 ms, compared with 15 ms on the original PR tip and 8 ms on master. Workspace
startup and worker scheduling are included in the stdio measurements.

## Reproduction

Install the two revisions into separate R libraries and use the same source
file for both. The benchmark scripts take an installed package from the
specified library. They include independent correctness checks and require
no preexisting workspace data.

```sh
git show ecaf66a9:R/semantic.R > /tmp/query-provider-fixture.R
Rscript --vanilla inst/benchmarks/provider-query-latency.R BASE_LIB NEW_LIB /tmp/query-provider-fixture.R
R_LIBS=BASE_LIB Rscript --vanilla inst/benchmarks/workspace-query-latency.R 24 5
R_LIBS=NEW_LIB Rscript --vanilla inst/benchmarks/workspace-query-latency.R 24 5
```

For transport timings use the stdio runners in this directory,
`typing.py --selection-edits` and `workspace-loading.py --reference-postings`.
Run the two servers sequentially, alternating the order across launches.

## Prepared plans and package reopen

This comparison starts at `51c78530`, the previously reviewed integration
tip. The native matcher now caches validated static instructions per process
and fuses concrete index lookup, parameter binding and typed result construction.
On the same 961-line fixture, a warm anchored traversal took 2.71 µs versus
7.57 µs previously. A parameterized anchored lookup took 2.43 µs versus
11.0 µs. The direct child-pair projection and sparse operator lookup reduced
viewport index preparation from 1.057 to 0.839 ms on the fixed semantic source
and from 1.552 to 1.333 ms on the completion source. Whole-document parsing
and already-cached viewport replies showed little consistent change.

The reopen replay used actual stdio servers in two balanced before/after
rounds on macOS arm64 with R 4.6.1, two workers, and disposable copies of
package source. Each cold run started with an empty cache. The next two
launches reused the first run's cache. The third launch made a same-length
rename in one opaque source file and checked that the old result disappeared
and the new declaration resolved to that file. The table gives median seconds
from launch. Progress end is the LSP work-done notification sent to an editor.

| Package and state | First workspace symbol before | After | Progress end before | After |
| --- | ---: | ---: | ---: | ---: |
| languageserver, cold | 8.12 | 8.30 | 12.48 | 12.56 |
| languageserver, unchanged | 8.34 | 5.95 | 9.74 | 7.33 |
| languageserver, one edit | 8.85 | 5.78 | 10.47 | 7.24 |
| lintr, cold | 2.60 | 2.64 | 6.69 | 6.85 |
| lintr, unchanged | 2.44 | 1.80 | 3.81 | 3.17 |
| lintr, one edit | 2.45 | 2.05 | 3.76 | 3.38 |

The unchanged languageserver fixture restored 137 shallow records and reused
65 full snapshots. The lintr fixture restored 148 and reused 30. The changed
runs restored 136 and 147 shallow records respectively. In each case only the
edited file's full snapshot was rewritten. Cold startup includes creating
those snapshots. Warm startup still includes file discovery, validation,
transport, building live indexes and preparing package context.

Run from the repository root with separate installed libraries:

```sh
R_LANGSVR_POOL_SIZE=2 python3 inst/benchmarks/workspace-reopen.py --package /path/to/package-source --baseline /path/to/before-lib --candidate /path/to/after-lib --rounds 2
```

## Deferring verified closed package files on reopen

The baseline was `a6fbb47b` from #960, which already restores shallow
summaries and persists full parses. Each package ran twice in each revision,
alternating which revision ran first. Each round started three fresh stdio
servers over the same disposable package copy. The first created the cache,
the second reopened the unchanged package, and the third reopened after a
same-length symbol rename in one opaque R source. All 24 launches checked
the symbol's name and URI. The changed-file runs also checked that the old
symbol disappeared.

The table reports median seconds from two observations per cell on Apple
arm64, R 4.6.1, with two worker slots. The symbol column times the first
`workspace/symbol` request sent immediately after initialization. Progress
end and idle both start at server launch. Progress end is the client's arrival
time for the workspace-index `$/progress` end notification. Idle is the
server's first observation of complete indexing, no active index worker and
no pending catalog write. Their relative order can vary with the progress
notification interval. Each pair lists baseline then candidate.

| Source fixture | Cache state | Workspace symbol (s) | Index progress end (s) | Index and cache idle (s) | Full semantic documents loaded |
| --- | --- | ---: | ---: | ---: | ---: |
| languageserver, 137 R files | Cold | 7.388 → 7.590 | 11.176 → 10.714 | 11.478 → 10.770 | 65 → 65 |
| languageserver | Unchanged | 5.060 → 2.152 | 6.393 → 3.136 | 6.242 → 3.028 | 65 → 17 |
| languageserver | One file changed | 5.267 → 2.332 | 6.449 → 3.301 | 6.809 → 3.541 | 65 → 18 |
| lintr, 148 R files | Cold | 2.482 → 2.585 | 6.317 → 5.752 | 6.251 → 5.655 | 30 → 30 |
| lintr | Unchanged | 1.855 → 1.017 | 3.021 → 2.030 | 3.014 → 1.912 | 30 → 1 |
| lintr | One file changed | 2.032 → 1.275 | 3.265 → 2.313 | 3.467 → 2.980 | 30 → 2 |

On unchanged reopen the candidate restored all 137 languageserver and 148
lintr summaries. The validated catalogs deferred 48 and 29 additional closed
sources, respectively. The remaining 17 and one followed normal semantic
loading. The benchmark checked that all 65 and 30 persisted full-parse files
kept their timestamps and sizes. Each changed-file run restored all but
one summary, rebuilt exactly one snapshot and left the others intact.
Cold symbol requests took 0.20 s and 0.10 s longer in these two fixtures.

To reproduce, install the baseline and candidate into separate R libraries.
Use the same source snapshot in both runs. The measurements above used
languageserver `a6fbb47b` and lintr `c3d2935d` as the input packages.
The runner copies the sources and uses a private disk cache for each round.

```sh
R_LANGSVR_POOL_SIZE=2 python3 inst/benchmarks/workspace-reopen.py \
    --baseline BASE_LIB --candidate CANDIDATE_LIB --rounds 2 --package PACKAGE_SOURCE
```

## Reopening a project with editor tabs

Use repeated `--open FILE` arguments to restore package-relative buffers in
`workspace-reopen.py`. Add `--inlay-range START END` to request hints on the
first buffer before the index is ready, using a zero-based, half-open line
range. The harness checks workspace-symbol locations and compares hint
positions and labels across revisions.

The optional `--metadata-idle` measurement ends once the requested editors
have opened, the inlay reply has arrived, and the source, resolve and member
queues have settled. The source-only measurement records the last transition
to an idle source index within the same run. A package metadata worker may
need to validate live R bindings even when its model is already on disk.
