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
