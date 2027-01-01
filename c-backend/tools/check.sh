#!/usr/bin/env bash
# The differential check over several processes. Run from c-backend/ (B=build/x for another build, JOBS=4 for the number of processes).
#   tools/check.sh fuzz PROFILE SEED COUNT [focus arguments of c-oracle fuzz]    random battles, COUNT in all, numbered from 0
#   tools/check.sh traces EVERY PATH..                                          recorded battles, every EVERY-th; PATH from the repository root
# ORACLE=FILE: this c-oracle; without it the repository's own, brought up to date first.
# With ASKS=N, every N-th decision point of a battle is also asked for damage (the query, the range, batches), and the answers are compared.
# With COVERED=FILE and a build with COVERAGE=1, appends which native handlers ran (tools/coverage.py reads the file).
# Prints the first differences of each part and the sums. Exit status 0: every process ended well, and exactly the battles asked for were played and agree.
{ # read whole before it runs, so that an edit does not change a run under way
set -u -o pipefail; shopt -s nullglob
fail() { echo "check.sh: $*" >&2; exit 2; }
B=${B:-build}; case $B in /*) at=$B ;; *) at=$PWD/$B ;; esac; JOBS=${JOBS:-4}; COVERED=${COVERED:-}; ASKS=${ASKS:-}
[[ $JOBS =~ ^[1-9][0-9]*$ ]] || fail "JOBS=$JOBS is not a number of processes"
if [ -z "${ORACLE:-}" ]; then make --no-print-directory -s oracle >&2 || fail "the oracle does not build"; fi
O=${ORACLE:-$(cd .. && cabal list-bin exe:c-oracle 2>/dev/null)} || fail "cabal does not name the oracle"
case $O in /*) ;; *) O=$PWD/$O ;; esac # (it runs from the repository's root)
[ -x "$O" ] || fail "no oracle at '$O'"
# (not built here: B may have been built with other flags, which make does not know)
make -q B="$B" "$B/ps_replay" >&2 || fail "$B/ps_replay is missing or older than its sources: build it first (make B=$B, with the flags of that build)"
mode=${1:-}; shift || true
case $mode in
  fuzz)
    [[ $# -ge 3 && $3 =~ ^[1-9][0-9]*$ ]] || fail "fuzz PROFILE SEED COUNT [focus arguments]"
    # (each process gets the number of its first battle from here: another number would give them all the same battles)
    focus=("${@:4}")
    for ((i = 0; i < ${#focus[@]}; i++)); do
      case ${focus[i]} in
        --long) ;;
        --moves | --abilities | --items | --species)
          [[ " ${seen:-} " != *" ${focus[i]} "* ]] || fail "${focus[i]} twice: name all in one list, a,b"
          seen="${seen:-} ${focus[i]}"; i=$((i + 1))
          [ $i -lt ${#focus[@]} ] && [ -n "${focus[i]//,/}" ] || fail "${focus[i - 1]} names nothing" ;;
        *) fail "'${focus[i]}' is no focus argument (--moves, --abilities, --items or --species NAMES, --long)" ;;
      esac
    done ;;
  traces) [[ $# -ge 2 && $1 =~ ^[1-9][0-9]*$ ]] || fail "traces EVERY PATH.." ;;
  *) fail "fuzz or traces, not '$mode'" ;;
esac
out=$(mktemp -d) || fail "no directory for the parts"
case $out in /*) ;; *) out=$PWD/$out ;; esac # (a relative TMPDIR: the parts run in the repository's root)
trap 'rm -rf "$out"' EXIT
root=$(cd .. && pwd); here=$PWD
if [ "$mode" = traces ]; then
  every=$1; shift
  all=(); i=0
  for p in "$@"; do
    found=("$root/$p"/*.trace); [ "${p#/}" = "$p" ] || found=("$p"/*.trace)
    [ ${#found[@]} -gt 0 ] || fail "no .trace file in $p"
    for f in "${found[@]}"; do [ $((i % every)) = 0 ] && all+=("$f"); i=$((i + 1)); done
  done
  want=${#all[@]}
else
  want=$3
fi

replay() { # of part $1, on what the oracle writes
  "$at/ps_replay" "$here/build/ps_dex.bin" -k "${SHOW:-3}" ${COVERED:+--covered "$out/$1.cov"} >"$out/$1.txt" 2>"$out/$1.replay.err"
}
part() { # one process's battles; fails when the oracle or the replay does
  local j=$1; shift
  cd "$root" || return 2
  if [ "$mode" = fuzz ]; then
    local n=$(($3 / JOBS + (j < $3 % JOBS))) first=$((j * ($3 / JOBS) + (j < $3 % JOBS ? j : $3 % JOBS)))
    "$O" fuzz "$1" "$2" $n $first "${@:4}" ${ASKS:+--asks $ASKS} 2>"$out/$j.err" | replay "$j"
  else
    local files=() i
    for ((i = j; i < want; i += JOBS)); do files+=("${all[i]}"); done
    "$O" traces "${files[@]}" ${ASKS:+--asks $ASKS} 2>"$out/$j.err" | replay "$j"
  fi
}
[ "$want" -ge "$JOBS" ] || JOBS=$want
pids=()
for ((j = 0; j < JOBS; j++)); do part "$j" "$@" & pids+=($!); done
bad=0
for ((j = 0; j < JOBS; j++)); do
  wait "${pids[j]}"; code=$?
  [ $code = 0 ] || { bad=1; echo "part $j of $JOBS failed (exit status $code)"; }
done
if [ -n "$COVERED" ]; then
  for ((j = 0; j < JOBS; j++)); do [ -s "$out/$j.cov" ] && cat "$out/$j.cov" >>"$COVERED" || { bad=1; echo "part $j wrote no coverage"; }; done
fi
grep -hv -e '^[0-9]* battles:' -e '^not ported:' -e '^asked: ' -e '^attackers: ' "$out"/*.txt
cat "$out"/*.err | grep -v '^c-oracle: [0-9]' | cut -c1-300 | sort | uniq -c | head -5
cat "$out"/*.txt | awk -F'[ =]' '/^attackers: / { t += $3; f += $5 } END { printf "attackers: turns=%d forgotten=%d\n", t, f }'
cat "$out"/*.txt | awk '/^asked: / { for (i = 2; i <= NF; i++) { split($i, kv, "="); if (!(kv[1] in n)) k[++m] = kv[1]; n[kv[1]] += kv[2] } }
  END { if (m) { printf "asked:"; for (i = 1; i <= m; i++) if (n[k[i]]) printf " %s %d", k[i], n[k[i]]; print "" } }'
if [ -n "$ASKS" ] && ! grep -qh '^asked: points=[1-9]' "$out"/*.txt; then bad=1; echo "ASKS=$ASKS, but no decision point was asked"; fi
awk -v want="$want" -v bad=$bad '/^[0-9]+ battles:/ { b += $1; a += $3; d += $5; g += $7; p += $16; n += $20 } /^not ported:/ { for (i = 3; i < NF; i += 2) gap[$i] += $(i + 1) }
  END { printf "%d battles: %d agree, %d differ, %d stop at a handler that is not ported; %d decision points and %d draws compared\n", b, a, d, g, p, n
        for (k in gap) printf "  not ported: %6d %s\n", gap[k], k | "sort -k3nr | head -40"; close("sort -k3nr | head -40")
        if (b != want) printf "%d battles were asked for, %d were played\n", want, b
        exit bad || b != want || a != b }' "$out"/*.txt
exit
}
