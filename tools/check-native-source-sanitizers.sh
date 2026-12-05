#!/bin/sh
# Usage: sh tools/check-native-source-sanitizers.sh address,undefined|thread
# Requires the package's R dependencies, testthat, and a sanitizer-enabled C compiler.
set -eu
mode=${1:?choose address,undefined or thread}
case "$mode" in
    address,undefined) runtime=asan; extra="-fno-sanitize-recover=undefined" ;;
    thread) runtime=tsan; extra="" ;;
    *) echo "Expected address,undefined or thread" >&2; exit 2 ;;
esac
source_dir=$(CDPATH= cd "$(dirname "$0")/.." && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/languageserver-native-$runtime.XXXXXXXX")
echo "Build, library and logs: $scratch"
mkdir "$scratch/lib"
r_home=$(R RHOME)
case "$(uname -s)" in
    Darwin)
        compiler=${CC:-clang}
        san_lib=$("$compiler" -print-resource-dir)/lib/darwin/libclang_rt.${runtime}_osx_dynamic.dylib
        preload=DYLD_INSERT_LIBRARIES
        ;;
    Linux)
        compiler=${CC:-gcc}
        san_lib=$("$compiler" -print-file-name=lib${runtime}.so)
        preload=LD_PRELOAD
        ;;
    *) echo "Configure the sanitizer runtime loader for this platform." >&2; exit 2 ;;
esac
test -f "$san_lib"
cat > "$scratch/Makevars" <<EOF
CC = $compiler
CFLAGS = -O1 -g -fno-omit-frame-pointer -fsanitize=$mode $extra
LDFLAGS += -fsanitize=$mode
EOF
cd "$scratch"
R CMD build --no-build-vignettes --no-manual --no-resave-data "$source_dir" > build.log 2>&1
R_MAKEVARS_USER="$scratch/Makevars" R CMD INSTALL --no-test-load --install-tests \
    -l "$scratch/lib" languageserver_*.tar.gz > install.log 2>&1
env R_HOME="$r_home" R_LIBS="$scratch/lib" "$preload=$san_lib" \
    ASAN_OPTIONS=detect_leaks=0:halt_on_error=1 UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1 \
    TSAN_OPTIONS=halt_on_error=1 "$r_home/bin/exec/R" --vanilla --slave -e '
    path <- system.file("tests/testthat/test-native-source-index.R", package = "languageserver", mustWork = TRUE)
    for (i in seq_len(4L)) {
        result <- testthat::test_file(path, package = "languageserver", reporter = "silent", stop_on_failure = TRUE)
        counts <- colSums(as.data.frame(result)[c("failed", "error", "warning", "skipped", "passed")])
        print(counts)
        stopifnot(all(counts[1L:4L] == 0L), counts[["passed"]] > 0L)
    }' > run.log 2>&1 || { cat run.log >&2; exit 1; }
cat run.log
