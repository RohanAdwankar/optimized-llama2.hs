#!/bin/sh
set -eu

build_dir="./.codopt-build"
stdout_file="$build_dir/test.stdout"
stderr_file="$build_dir/test.stderr"
expected="Once upon a time, there was a little girl named Lily. She loved"

mkdir -p "$build_dir/obj" "$build_dir/hi"
rm -f "$build_dir/runhs"
rm -f "$build_dir/obj/"*.o "$build_dir/obj/"*.hi "$build_dir/hi/"*.o "$build_dir/hi/"*.hi

ghc --make Run.hs -XFlexibleContexts -O2 -package array -package time \
  -odir "$build_dir/obj" \
  -hidir "$build_dir/hi" \
  -o "$build_dir/runhs"

"$build_dir/runhs" stories15M.bin -n 16 -t 0 -s 1 -i "Once upon a time" \
  >"$stdout_file" \
  2>"$stderr_file"

actual="$(cat "$stdout_file")"
[ "$actual" = "$expected" ]
