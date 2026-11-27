#!/bin/sh
# The F* lane of the DER validator's proofs (docs/asn1.md, Proofs), run by
# the rule of ./dune from the build directory.
#
#   prove.sh MODULE...       F* checks the library, then each MODULE, in order
#   prove.sh refused SED     SED applied to WireDer.Boolean.fst: the code
#                            still checks, its proof must not
#
# F*, Z3 and LowParse come with EverParse (EVERPARSE, default
# ~/.local/everparse). The ASN.1 specification does not: it is read from an
# EverParse source tree, EVERPARSE_SRC, at the commit docs/asn1.md cites,
# and copied into a directory of its own with LowParse.Spec.UTF8, which the
# release lacks; nothing is written under EVERPARSE_SRC. Checked modules go
# to WIRE_ASN1_CACHE (default fstar-cache-asn1 in the build directory, apart
# from proofs/fstar-gen's, which its prune empties of what it did not use),
# one directory per F* version. Each module gets WIRE_PROVE_TIMEOUT seconds
# (default 900).
set -eu

EP=${EVERPARSE:-$HOME/.local/everparse}
if [ -z "${EVERPARSE_SRC:-}" ]; then
  echo "prove.sh: EVERPARSE_SRC must name an EverParse source tree" >&2
  exit 2
fi
FSTAR=$EP/bin/fstar.exe
Z3DIR=$(ls -d "$EP"/lib/fstar/z3-* | tail -1)
VERSION=$("$FSTAR" --version | sed -n 's/^F\* //p')
HERE=$(pwd)
ROOT=${WIRE_ASN1_CACHE:-$(cd "$HERE/../../.." && pwd)/fstar-cache-asn1}
CACHE=$ROOT/$VERSION
TIMEOUT=${WIRE_PROVE_TIMEOUT:-900}
PROVE=$HERE/../../scripts/fstar-gen/prove.exe
SPEC=$(mktemp -d "${TMPDIR:-/tmp}/wire-asn1.XXXXXX")
trap 'rm -rf "$SPEC"' EXIT
cp "$EVERPARSE_SRC"/lib/everparse/asn1/spec/*.fst "$SPEC/"
cp "$EVERPARSE_SRC"/lib/everparse/lowparse/LowParse.Spec.UTF8.fst "$SPEC/"
mkdir -p "$CACHE"

# verify FILE: F* checks FILE from its directory, the library and the
# specification in scope.
verify() {
  (cd "$(dirname "$1")" && "$PROVE" run "$TIMEOUT" "$(basename "$1")" \
    "$FSTAR" --z3version "${Z3DIR##*z3-}" --smt "$Z3DIR/bin/z3" \
    --message_format human \
    --already_cached 'Prims,FStar,LowStar,LowParse,-LowParse.Spec.UTF8,C,EverParse3d.*' \
    --include "$EP/lib/everparse/lowparse" --include "$EP/lib/krml" \
    --include "$EP/lib/everparse/3d" --include "$SPEC" \
    --include "$DIR" --include "$HERE/../fstar-gen/lib" \
    --include "$HERE/../fstar" \
    --cache_checked_modules --cache_dir "$CACHE" "$1")
}

# The library: the primitives of proofs/fstar-gen, then the specification
# modules the proofs open, in their dependency order.
DIR=$HERE
for m in "$HERE/../fstar/Plan.Word.fst" "$HERE/../fstar-gen/lib/WireGen.Lib.fst" \
  "$HERE/../fstar-gen/lib/WireGen.OCaml.fst" "$SPEC/LowParse.Spec.UTF8.fst" \
  "$SPEC/ASN1.Bytes.fst" "$SPEC/ASN1.Spec.Content.INTEGER.fst" \
  "$SPEC/ASN1.Spec.Time.fst" "$SPEC/ASN1.Spec.IRI.fst" "$SPEC/ASN1.Base.fst" \
  "$SPEC/ASN1.Spec.LengthU32.fst" "$SPEC/ASN1.Spec.Content.BOOLEAN.fst"; do
  verify "$m"
done

if [ "$1" != refused ]; then
  for m in "$@"; do verify "$HERE/$m"; done
  exit 0
fi

# The mutant: its modules in a directory of their own, checked against a
# copy of the library's cache, so the cache keeps the real ones.
DIR=$(mktemp -d "${TMPDIR:-/tmp}/wire-asn1-mutant.XXXXXX")
trap 'rm -rf "$SPEC" "$DIR"' EXIT
sed "$2" "$HERE/WireDer.Boolean.fst" >"$DIR/WireDer.Boolean.fst"
if cmp -s "$HERE/WireDer.Boolean.fst" "$DIR/WireDer.Boolean.fst"; then
  echo "FAIL: the mutation does not apply" >&2
  exit 1
fi
cp "$HERE/WireDer.BooleanProof.fst" "$DIR/"
mkdir "$DIR/cache"
for f in "$CACHE"/*.checked; do
  case $(basename "$f") in WireDer.*) ;; *) cp "$f" "$DIR/cache/" ;; esac
done
CACHE=$DIR/cache
verify "$DIR/WireDer.Boolean.fst"
if verify "$DIR/WireDer.BooleanProof.fst" >"$DIR/log" 2>&1; then
  cat "$DIR/log"
  echo "FAIL: the mutant's proof verifies" >&2
  exit 1
fi
echo "refused: $(grep -m1 -E '^\* Error|timeout' "$DIR/log")"
