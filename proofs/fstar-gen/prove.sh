#!/bin/sh
# The F* lane of make prove, run by the rules of ./dune from the build
# directory, which holds lib/ and ../fstar/.
#
#   prove.sh lib FILE...          check the fixed library, in order
#   prove.sh codec DIR NAME       3d.exe on DIR/NAME.3d, then every module
#                                 DIR/NAME.modules lists must verify, in
#                                 that order
#   prove.sh refused DIR NAME     the modules DIR/NAME.modules lists before
#                                 the one DIR/NAME.refused names verify,
#                                 that one must not
#   prove.sh each DIR             for each DIR/NAME.modules, 3d.exe on
#                                 DIR/NAME.3d, then each module it lists on
#                                 its own: one line per module, ok or F*'s
#                                 first error, its time and memory on
#                                 stderr, and a failure does not stop
#                                 the others; WIRE_PROVE_JOBS codecs
#                                 (default 1) at a time and, where
#                                 WIRE_PROVE_SHARD is I/N, only the Ith of
#                                 every N codecs, the modules of the others
#                                 each on a line "elsewhere"
#   prove.sh prune USED...        check that a USED file is there for each
#                                 codec and mutant of gen/, then remove from
#                                 the cache all but the entries they list
#
# The generator that writes DIR lists each codec's modules in NAME.modules,
# each after those it reads (scripts/fstar-gen/gen.exe, test/diff/gen_fstar.exe).
# lib writes used.lib, codec and refused used.NAME: the cache entries the
# run read or wrote, relative to WIRE_FSTAR_CACHE. prune runs once they are
# all written, so the cache holds only what the current sources need.
#
# F*, Z3 and 3d.exe come with EverParse (EVERPARSE, default
# ~/.local/everparse). scripts/fstar-gen/prove.exe finds 3d.exe there as
# Wire_3d does, under the name everparse-3d.exe, and runs each tool.
# Checked modules go to WIRE_FSTAR_CACHE, one directory per F* version, and
# 3d.exe's output to a directory named by the digest of the .3d; prune
# removes every other version and digest. The default is fstar-cache in the
# build directory, beside default/: each tree has its own, so a prune never
# touches another tree's, and dune neither digests nor removes it (dune
# clean does). Each module gets WIRE_PROVE_TIMEOUT seconds (default 900) and
# WIRE_PROVE_MEMORY megabytes (default its share of the machine, prove.exe
# share WIRE_PROVE_JOBS); a module that runs out of either fails, so a mutant
# refused by a timeout counts as refused.
set -eu

EP=${EVERPARSE:-$HOME/.local/everparse}
FSTAR=$EP/bin/fstar.exe
Z3DIR=$(ls -d "$EP"/lib/fstar/z3-* | tail -1)
VERSION=$("$FSTAR" --version | sed -n 's/^F\* //p')
HERE=$(pwd)
ROOT=${WIRE_FSTAR_CACHE:-$(cd "$HERE/../../.." && pwd)/fstar-cache}
CACHE=$ROOT/$VERSION
TIMEOUT=${WIRE_PROVE_TIMEOUT:-900}
PROVE=$HERE/../../scripts/fstar-gen/prove.exe
MEMORY=${WIRE_PROVE_MEMORY:-$("$PROVE" share "${WIRE_PROVE_JOBS:-1}")}
if [ "$1" = prune ]; then
  shift
  # Each codec and mutant gen/ holds is one a rule ran: a NAME.modules with
  # no used.NAME among the runs is one make prove would pass unproved.
  # dune passes each USED as a path (./used.NAME): compare their names.
  ran=" "
  for u in "$@"; do ran="$ran$(basename "$u") "; done
  for f in "$HERE"/gen/*.modules; do
    name=$(basename "$f" .modules)
    case "$ran" in
    *" used.$name "*) ;;
    *)
      echo "prove.sh: no rule proves $name: add used.$name to ./dune" >&2
      exit 1
      ;;
    esac
  done
  exec "$PROVE" prune "$ROOT" "$@"
fi
THREED=$("$PROVE" 3d "$EP")
mkdir -p "$CACHE"

# use ENTRY: ENTRY of the cache, relative to CACHE, is one this run needs.
use() {
  echo "$VERSION/$1" >>"$USED"
}

# verify FILE DIR...: F* checks FILE with the modules of each DIR in scope,
# from the directory of FILE: F* reads the modules of its working directory
# first, and those of the build directory are not the ones under proof. Its
# messages are the human ones, which refused reads, wherever it runs: under
# GITHUB_ACTIONS, F* writes GitHub annotations by default.
verify() {
  file=$1
  shift
  includes=""
  for d in "$@"; do includes="$includes --include $d"; done
  # shellcheck disable=SC2086
  (cd "$(dirname "$file")" && "$PROVE" run "$TIMEOUT" "$MEMORY" "$(basename "$file")" \
    "$FSTAR" --z3version "${Z3DIR##*z3-}" --smt "$Z3DIR/bin/z3" \
    --message_format human \
    --already_cached 'Prims,LowStar,FStar,LowParse,C,PulseCore,Pulse,EverParse3d.*,Spec' \
    --include "$EP/lib/everparse/lowparse" --include "$EP/lib/krml" \
    --include "$EP/lib/everparse/3d" \
    $includes --include "$HERE/lib" --include "$HERE/../fstar" \
    --cache_checked_modules --cache_dir "$CACHE" "$file") || return
  use "$(basename "$file").checked"
}

# schema NAME: the directory of 3d.exe's F* module for NAME.3d, written and
# checked once per digest of the .3d.
schema() {
  src=$2
  digest=$(cksum <"$src/$1.3d" | tr ' ' '-')
  out=$CACHE/3d/$1-$digest
  if [ ! -f "$out/done" ]; then
    rm -rf "$out"
    mkdir -p "$out"
    cp "$src/$1.3d" "$out/"
    "$PROVE" run "$TIMEOUT" "$MEMORY" "$1.3d" \
      "$THREED" --batch --odir "$out" "$out/$1.3d" >"$out/3d.log" 2>&1 ||
      { cat "$out/3d.log" >&2; exit 1; }
    touch "$out/done"
  fi
  use "3d/$1-$digest"
  echo "$out"
}

# modules DIR NAME: the files of NAME's modules, in the order F* checks them.
modules() {
  cat "$1/$2.modules"
}

case $1 in
lib)
  shift
  USED=$HERE/used.lib
  : >"$USED"
  for m in "$@"; do verify "$HERE/$m"; done
  ;;
codec)
  USED=$HERE/used.$3
  : >"$USED"
  dir=$(cd "$2" && pwd)
  out=$(schema "$3" "$dir")
  # An interface is checked on its own, so that its checked file is kept.
  for m in $(modules "$dir" "$3"); do
    verify "$dir/$m" "$dir" "$out"
  done
  ;;
each)
  USED=$HERE/used.each
  : >"$USED"
  dir=$(cd "$2" && pwd)
  # Each codec writes its lines to a file of its own, printed in the order
  # of the codecs once all have run.
  lines=$(mktemp -d "${TMPDIR:-/tmp}/wire-prove.XXXXXX")
  shard=${WIRE_PROVE_SHARD:-1/1}
  i=0
  for f in "$dir"/*.modules; do
    name=$(basename "$f" .modules)
    i=$((i + 1))
    if [ $(((i - 1) % ${shard#*/} + 1)) = "${shard%/*}" ]; then
      echo "$name"
    else
      for m in $(modules "$dir" "$name"); do echo "$m elsewhere"; done \
        >"$lines/$name"
    fi
  done |
    xargs -P "${WIRE_PROVE_JOBS:-1}" -I NAME sh "$0" one "$dir" NAME "$lines"
  for f in "$dir"/*.modules; do cat "$lines/$(basename "$f" .modules)"; done
  rm -rf "$lines"
  ;;
one)
  # One codec of each: its lines in $4/$3.
  USED=$HERE/used.each
  dir=$2
  name=$3
  exec >"$4/$name"
  if ! out=$(schema "$name" "$dir" 2>/dev/null); then
    echo "$name.3d failed: 3d.exe refuses it"
    exit 0
  fi
  for m in $(modules "$dir" "$name"); do
    if log=$(verify "$dir/$m" "$dir" "$out" 2>&1); then
      echo "$m ok"
    else
      echo "$m failed: $(printf '%s\n' "$log" |
        grep -m1 -A3 -e '^\* Error' -e 'timeout' -e 'memory' | tr -s ' \n' ' ')"
    fi
    printf '%s\n' "$log" | grep "^$m: wall" >&2 || true
  done
  ;;
refused)
  USED=$HERE/used.$3
  : >"$USED"
  dir=$(cd "$2" && pwd)
  out=$(schema "$3" "$dir")
  refused=$(cat "$dir/$3.refused")
  for m in $(modules "$dir" "$3"); do
    [ "$m" = "$refused" ] && break
    verify "$dir/$m" "$dir" "$out"
  done
  log=$(mktemp "${TMPDIR:-/tmp}/wire-prove.XXXXXX")
  if verify "$dir/$refused" "$dir" "$out" >"$log" 2>&1; then
    cat "$log"
    rm -f "$log"
    echo "FAIL $3: the mutant verifies" >&2
    exit 1
  fi
  echo "refused $3: $(grep -m1 -E '^\* Error|timeout|memory' "$log")"
  grep "^$refused: wall" "$log" >&2
  rm -f "$log"
  ;;
*)
  echo "prove.sh: unknown command $1" >&2
  exit 2
  ;;
esac
