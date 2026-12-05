# Native shallow-index validation

## Allocator and worker recovery

The regression passes one valid R function with 60,000 numeric statements in
its body to the production parser. It has one top-level declaration and fits
the 128 KiB input limit. The native result marks the affected lane only when
the allocator's `longjmp` reaches the scanner's exhaustion handler. The tests
check each lane independently, both lanes together, and a successful subsequent
pair large enough to use both workers. A previously created ordinary document
tree retains its cursor result, and a fresh ordinary tree can be queried and
released after exhaustion.

On macOS 27.2.1 arm64, R 4.6.1 and Apple Clang 21.0.0, the complete package
was instrumented in two separate builds. Each passed four consecutive runs of
the 94 native-source assertions, including the exhaustion cases, with zero
skips and zero sanitizer diagnostics. An independent debugger run stopped
inside `scan_thread` on a pthread while the main thread was inside
`ts_parser_parse` on its own file.

```sh
sh tools/check-native-source-sanitizers.sh address,undefined
sh tools/check-native-source-sanitizers.sh thread
```

The script retains build and run logs in its printed temporary directory and
stops on the first sanitizer error. ASan leak detection was disabled for the
host R process. The checked code includes the package allocator, vendored
runtime, grammar, scanner and pthread dispatch. R and its system libraries
were ordinary release binaries. Linux/Windows OpenMP and 32-bit platforms
were outside this sanitizer run.

A separate unsanitized build compiled all 25 C units for webR 0.6.1, R 4.6.0
(`wasm32-unknown-emscripten`, Wasm exceptions and longjmp enabled). The
same 60,000-node input reached the allocator handler on the 32-bit runtime.
Each input position, two failed files in one batch, subsequent clean batches
and the retained and new ordinary cursor checks passed. Wasm used its serial
implementation for both requested lane counts.

## Where the paths ran

The workload uses every top-level `.R` or `.r` file under each package's
`R/` directory, in sorted order. The table counts a scan when the production
R and native input filters admit the buffer. A verified file uses R's parser
and passes the native name/range cross-check. A direct file obtains its
expression objects from the native collector. Pair eligibility requires two
admitted files with at least 4,096 bytes combined.

| Package source | Files | Scanned | Verified | Direct | Full R fallback | Eligible pairs / batches |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| MASS 7.3-65 | 42 | 17 | 16 | 0 | 26 | 1 / 21 |
| codetools 0.2-20 | 1 | 0 | 0 | 0 | 1 | 0 / 1 |
| lintr `c3d2935d` | 148 | 4 | 4 | 0 | 144 | 0 / 74 |
| styler `2f1cc9b6` | 49 | 2 | 2 | 0 | 47 | 0 / 25 |
| languageserver `f423cabe` | 124 | 6 | 5 | 0 | 119 | 0 / 62 |
| Generated call-assignment control | 12 | 12 | 0 | 12 | 0 | 6 / 6 |

Across these five real packages, 27 of 364 files (7.4%) used the verified
projection. None used direct expression construction or exhausted an arena.
The workload contained one eligible pair. Source ordering and filters for
roxygen, class-related syntax, tabs, encoding and size affect these counts.
The generated control uses 300 positional-call assignments per file with
60 recurring targets.

## Contributions to elapsed time

Measurements below used unsanitized release builds on the same machine.
Each cell is median elapsed / process CPU milliseconds across five timed
passes after warm-up. Modes were rotated within each corpus. Files were read
once before timing so these values measure shallow summary construction.
Every mode's complete summaries were compared file-by-file with the
conventional path using `all.equal(..., check.environment = FALSE)`.

| #928 at `f423cabe` | R only | One lane, require R expressions | One lane, allow direct | Two lanes, allow direct |
| --- | ---: | ---: | ---: | ---: |
| MASS | 155 / 118 | 170 / 134 | 176 / 138 | 180 / 143 |
| codetools | 20 / 19 | 25 / 22 | 24 / 23 | 24 / 23 |
| lintr | 459 / 336 | 510 / 381 | 540 / 409 | 514 / 391 |
| styler | 242 / 194 | 263 / 213 | 268 / 220 | 265 / 220 |
| languageserver | 1,398 / 1,252 | 1,679 / 1,550 | 1,643 / 1,497 | 1,650 / 1,511 |
| Generated control | 189 / 176 | 144 / 131 | 132 / 119 | 125 / 120 |

The R-expression control discards the scanner's direct expression vector
before the real R validation step. Its timing includes constructing that
discarded vector. On the generated files, consuming the native expressions
saved 12 ms elapsed on one lane, and enabling a second lane saved a further
7 ms. On the real sources the conventional path had the lowest elapsed time
in this run. These timings measure aggregate indexing work. They do not
measure keystroke-to-reply latency or R worker startup.

## #937 and binding histories

The same sources were measured on #937's immediate base `5fcf72d9` and its
head `3f83bd10`. The third column uses the same head and removes only the
native binding history supplied to `s3_index_summary()`, forcing it to rebuild
that history from the same ordered items. Both runs still construct those
items using the head's native projection.

| Package | #936 base of #937 | #937 | #937 rebuild histories |
| --- | ---: | ---: | ---: |
| MASS | 172 / 136 | 190 / 147 | 189 / 146 |
| codetools | 23 / 21 | 24 / 22 | 24 / 22 |
| lintr | 534 / 403 | 536 / 410 | 539 / 408 |
| styler | 262 / 213 | 275 / 225 | 272 / 223 |
| languageserver | 1,676 / 1,540 | 1,694 / 1,545 | 1,668 / 1,528 |
| Generated control | 123 / 121 | 106 / 100 | 114 / 111 |

History reuse applied only to the generated control and saved 8 ms elapsed
and 11 ms CPU within #937. The total change from its immediate base saved
17 ms elapsed on that control. Small timing differences between the history
modes on real packages are run-to-run variation because those files supplied
no direct histories.

## Prefilter cost and production worker comparison

Checking the existing roxygen, line-directive and tab exclusions before the
class-related regular expression let the languageserver worker skip that
expression on most sources. In a separate five-pass measurement the two
predicates alone fell from 246 to 80 ms for languageserver, 54 to 5 ms for
lintr, 25 to 2 ms for styler and 21 to 7 ms for MASS. Both orders yielded
the same admission decision for every source.

The following seven-pass comparison rotated the original worker, reordered
worker and two in-memory controls within one R process with all 18 host cores
visible. Both worker entry points used the same native library, on-disk files,
empty initial index and unbounded batch deadline. Worker timings include disk
reads and post-read file checks. The in-memory columns use the same preloaded
contents, which makes their difference the remaining native indexing overhead
or saving. Values are median elapsed / process CPU milliseconds.

| Package | Original worker | Reordered worker | In-memory R only | In-memory reordered native |
| --- | ---: | ---: | ---: | ---: |
| MASS | 151 / 150 | 134 / 133 | 122 / 121 | 127 / 127 |
| codetools | 22 / 22 | 22 / 22 | 17 / 17 | 22 / 21 |
| lintr | 369 / 368 | 324 / 323 | 293 / 292 | 296 / 297 |
| styler | 208 / 208 | 185 / 185 | 175 / 175 | 178 / 178 |
| languageserver | 1,778 / 1,770 | 1,548 / 1,533 | 1,451 / 1,443 | 1,545 / 1,532 |
| Generated control | 117 / 126 | 119 / 127 | 184 / 183 | 116 / 124 |

All complete worker summaries matched the R baseline. The reordered
languageserver worker saved 230 ms (13%) over its previous implementation.
Its in-memory native path still took 94 ms (6.5%) longer than conventional
shallow indexing. The documentation-heavy lintr and styler sources had
3 ms of residual overhead apiece in the in-memory comparison.

## Reproduction

Install each revision into a separate R library. Use the same package source
directories for all revisions. The MASS and codetools snapshots are the
`7.3-65` and `0.2-20` tags of their CRAN mirrors. The other sources are the
Git revisions in the coverage table. Pass the script from this change even
when testing an older installed library.

```sh
R_LIBS=/path/to/928/lib Rscript --vanilla inst/benchmarks/native-source-coverage.R 5 \
    /src/MASS /src/codetools /src/lintr /src/styler /src/languageserver
LS_INDEX_BENCH_MODES=native/2 R_LIBS=/path/to/936/lib \
    Rscript --vanilla inst/benchmarks/native-source-coverage.R 5 /src/MASS /src/codetools /src/lintr /src/styler /src/languageserver
LS_INDEX_BENCH_MODES=native/2,native/2-rebuild-history R_LIBS=/path/to/937/lib \
    Rscript --vanilla inst/benchmarks/native-source-coverage.R 5 /src/MASS /src/codetools /src/lintr /src/styler /src/languageserver
git show f423cabe:R/index_worker.R > /tmp/original-index-worker.R
LS_INDEX_BENCH_PRIOR_WORKER=/tmp/original-index-worker.R LS_INDEX_BENCH_MODES=prior-worker,worker,R-only,native/2 \
    R_LIBS=/path/to/reordered/lib Rscript --vanilla inst/benchmarks/native-source-coverage.R 7 \
    /src/MASS /src/codetools /src/lintr /src/styler /src/languageserver
```
