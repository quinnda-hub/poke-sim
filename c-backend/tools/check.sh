#!/usr/bin/env bash
# The differential check over several processes. Run from c-backend/ (B=build/x for another build, JOBS=4 for the number of processes).
#   tools/check.sh fuzz PROFILE SEED COUNT [focus arguments of c-oracle fuzz]    random battles, COUNT in all, numbered from 0
#   tools/check.sh traces EVERY PATH..                                          recorded battles, every EVERY-th; PATH from the repository root
# With COVERED=FILE and a build with COVERAGE=1, appends which native handlers ran (tools/coverage.py reads the file).
# Prints the first differences of each part and the sums. Exit status 0: every battle asked for was played and agrees.
{ # read whole before it runs, so that an edit does not change a run under way
set -u; shopt -s nullglob
B=${B:-build}; JOBS=${JOBS:-4}; COVERED=${COVERED:-}
O=${ORACLE:-$(cd .. && cabal list-bin exe:c-oracle 2>/dev/null)}
out=$(mktemp -d); trap 'rm -rf "$out"' EXIT
mode=$1; shift
root=$(cd .. && pwd); here=$PWD
for ((j = 0; j < JOBS; j++)); do
  (
    cd "$root" || exit 2
    if [ "$mode" = fuzz ]; then
      n=$(($3 / JOBS + (j < $3 % JOBS))); first=$((j * ($3 / JOBS) + (j < $3 % JOBS ? j : $3 % JOBS)))
      [ $n -gt 0 ] && "$O" fuzz "$1" "$2" $n $first "${@:4}" 2>"$out/$j.err" | "$here/$B/ps_replay" "$here/build/ps_dex.bin" -k "${SHOW:-3}" ${COVERED:+--covered "$out/$j.cov"} >"$out/$j.txt"
    else
      every=$1; shift
      files=(); i=0
      for p in "$@"; do for f in "$p"/*.trace; do [ $((i % every)) = 0 ] && [ $((i / every % JOBS)) = $j ] && files+=("$f"); i=$((i + 1)); done; done
      echo ${#files[@]} >"$out/$j.want"
      [ ${#files[@]} -gt 0 ] && "$O" traces "${files[@]}" 2>"$out/$j.err" | "$here/$B/ps_replay" "$here/build/ps_dex.bin" -k "${SHOW:-3}" ${COVERED:+--covered "$out/$j.cov"} >"$out/$j.txt"
    fi
  ) &
done
wait
[ -n "$COVERED" ] && cat "$out"/*.cov >>"$COVERED"
grep -hv -e '^[0-9]* battles:' -e '^not ported:' "$out"/*.txt
grep -hv '^c-oracle: [0-9]' "$out"/*.err | cut -c1-300 | sort | uniq -c | head -5
if [ "$mode" = fuzz ]; then want=$3; else want=$(cat "$out"/*.want | awk '{ n += $1 } END { print n }'); fi
awk -v want="$want" '/^[0-9]+ battles:/ { b += $1; a += $3; d += $5; g += $7; p += $16; n += $20 } /^not ported:/ { for (i = 3; i < NF; i += 2) gap[$i] += $(i + 1) }
  END { printf "%d battles: %d agree, %d differ, %d stop at a handler that is not ported; %d decision points and %d draws compared\n", b, a, d, g, p, n
        for (k in gap) printf "  not ported: %6d %s\n", gap[k], k | "sort -k3nr | head -40"; close("sort -k3nr | head -40")
        if (b < want) printf "SHORT: the oracle wrote %d of %d battles\n", b, want
        exit !(b > 0 && a == b && b >= want) }' "$out"/*.txt
exit
}
