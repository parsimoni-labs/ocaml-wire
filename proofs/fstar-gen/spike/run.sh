#!/bin/sh
# Spike runner, on a worker with EverParse in $EVERPARSE and the build
# directory at $1: F* on each module of $2.., in that order, from a
# directory that holds C254's generated modules, 3d.exe's and the spike's.
# One line per module: wall, user, peak RSS, rc; then its slowest
# declarations and first error.
set -u
B=$1; shift
EP=$EVERPARSE
Z3DIR=$(ls -d "$EP"/lib/fstar/z3-* | tail -1)
V=$("$EP/bin/fstar.exe" --version | sed -n 's/^F\* //p')
CACHE=$B/fstar-cache/$V
HERE=$B/default/proofs/fstar-gen
X=${TMPDIR:-/tmp}/spike; rm -rf "$X"; mkdir -p "$X/3d" "$X/cache"
cp "$B"/default/fuzz/diff/fstar/fstar/C254.* "$X/"
cp "$X/C254.3d" "$X/3d/"
cp -r "$(dirname "$0")"/*.fst "$(dirname "$0")"/*.fsti "$(dirname "$0")"/only "$X/"
"$EP/bin/everparse-3d.exe" --batch --odir "$X/3d" "$X/3d/C254.3d" >"$X/3d.log" 2>&1 || { tail -20 "$X/3d.log"; exit 7; }
cp "$CACHE"/*.checked "$X/cache/"
cd "$X" || exit 1
one() {
  m=$1; n=$(echo "$m" | tr / _); d=$X
  case $m in only/*) d=$X/$(dirname "$m"); m=$(basename "$m") ;; esac
  (cd "$d" && /usr/bin/time -f "$1: wall %es user %Us maxrss %MKB rc %x" -o "$X/$n.time" \
    timeout "${T:-1800}" "$EP/bin/fstar.exe" --z3version "${Z3DIR##*z3-}" --smt "$Z3DIR/bin/z3" \
    --message_format human --timing \
    --already_cached 'Prims,LowStar,FStar,LowParse,C,PulseCore,Pulse,EverParse3d.*,Spec' \
    --include "$EP/lib/everparse/lowparse" --include "$EP/lib/krml" \
    --include "$EP/lib/everparse/3d" --include "$X/3d" --include "$X" \
    --include "$HERE/lib" --include "$HERE/../fstar" --include "$HERE" \
    --cache_dir "$X/cache" $2 "$m" >"$X/$n.log" 2>&1)
  cat "$X/$n.time"
  grep -E "profiled" "$X/$n.log" | sort -t"	" -k2 -n -r | head -${TOP:-8}
  echo "leaves $(grep -c LEAF "$X/$n.log") via $(grep -c VIA "$X/$n.log")"
  grep -m1 -A25 -E "^\* Error" "$X/$n.log"
}
# A module named only/KEY/M is a variant of M that proves one lemma and
# admits the others: those run at once, each to its own lines, and write
# no checked file.
for m in "$@"; do
  case $m in
  only/*) one "$m" "" >"$X/out.$(echo "$m" | tr / _)" 2>&1 & ;;
  *) one "$m" --cache_checked_modules ;;
  esac
done
wait
cat "$X"/out.* 2>/dev/null
