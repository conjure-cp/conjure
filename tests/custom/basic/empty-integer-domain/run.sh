#!/bin/sh
set -eu
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
conjure pretty model.essence > "$work/printed.essence"
cat "$work/printed.essence"
conjure solve "$work/printed.essence" input.param --output-directory="$work/out" --number-of-solutions=all --copy-solutions=no --log-level=LogNone
set -- "$work/out"/*.solution
test "$#" -eq 1
conjure validate-solution --essence=model.essence --param=input.param --solution="$1"
grep '^letting m be' "$1"
