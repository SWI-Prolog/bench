#!/bin/sh
#
# Run the GNU Prolog benchmarks as native code.  Usage:
#
#     port/run/gprolog-native.sh Factor
#
# (Re)compiles port/run/gprolog-native using gplc if the driver or the
# prepared programs (see port/prepare/gprolog.pl) are newer.

set -e

dir=$(dirname "$0")
exe=$dir/gprolog-native

if [ ! -x "$exe" ] ||
   [ -n "$(find "$dir/gprolog.pl" "$dir/gprolog_native.pl" \
		"$dir/../programs/gprolog" "$dir/../../programs.pl" \
		-newer "$exe" | head -1)" ]; then
  (cd "$dir" && gplc --no-top-level -o gprolog-native gprolog_native.pl) >&2
fi

exec "$exe" "$@"
