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
cp "$(dirname "$0")"/*.fst "$(dirname "$0")"/*.fsti "$X/"
"$EP/bin/everparse-3d.exe" --batch --odir "$X/3d" "$X/3d/C254.3d" >"$X/3d.log" 2>&1 || { tail -20 "$X/3d.log"; exit 7; }
cp "$CACHE"/*.checked "$X/cache/"
cd "$X" || exit 1
for m in "$@"; do
  /usr/bin/time -f "$m: wall %es user %Us maxrss %MKB rc %x" -o "$X/$m.time" \
    timeout "${T:-1800}" "$EP/bin/fstar.exe" --z3version "${Z3DIR##*z3-}" --smt "$Z3DIR/bin/z3" \
    --message_format human --timing \
    --already_cached 'Prims,LowStar,FStar,LowParse,C,PulseCore,Pulse,EverParse3d.*,Spec' \
    --include "$EP/lib/everparse/lowparse" --include "$EP/lib/krml" \
    --include "$EP/lib/everparse/3d" --include "$X/3d" \
    --include "$HERE/lib" --include "$HERE/../fstar" --include "$HERE" \
    --cache_checked_modules --cache_dir "$X/cache" "$m" >"$X/$m.log" 2>&1
  cat "$X/$m.time"
  grep -E "profiled" "$X/$m.log" | sort -t"	" -k2 -n -r | head -14
  grep -m1 -A25 -E "^\* Error" "$X/$m.log"
done
