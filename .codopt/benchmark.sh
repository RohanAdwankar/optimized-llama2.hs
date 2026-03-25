#!/bin/sh
set -eu

build_dir="./.codopt-build"
metric_file="./.codopt/metric.json"
stdout_file="$build_dir/benchmark.stdout"
stderr_file="$build_dir/benchmark.stderr"

mkdir -p "$build_dir/obj" "$build_dir/hi" "./.codopt"
rm -f "$build_dir/runhs"
rm -f "$build_dir/obj/"*.o "$build_dir/obj/"*.hi "$build_dir/hi/"*.o "$build_dir/hi/"*.hi

ghc --make Run.hs -XFlexibleContexts -O2 -package array -package time \
  -odir "$build_dir/obj" \
  -hidir "$build_dir/hi" \
  -o "$build_dir/runhs"

"$build_dir/runhs" stories15M.bin -n 64 -t 0 -s 1 -i "Once upon a time" \
  >"$stdout_file" \
  2>"$stderr_file"

score="$(sed -n 's/^achieved tok\/s: //p' "$stderr_file")"
[ -n "$score" ]
printf '{"score": %s}\n' "$score" > "$metric_file"
