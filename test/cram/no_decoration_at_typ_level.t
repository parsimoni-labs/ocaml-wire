Field decorations -- [optional], [optional_or], [repeat], [repeat_seq]
-- are not exposed at the typ level. Anything that would project to
invalid 3D (nested decoration in [array], [casetype], ...)
is therefore unreachable: the names simply do not exist as functions
returning a typ.

  $ cat > dune-project << 'EOF'
  > (lang dune 3.0)
  > EOF

  $ cat > dune << 'EOF'
  > (executable (name probe) (libraries wire))
  > EOF

[Wire.optional] does not exist:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > let _ = array ~len:(int 4) (Wire.optional (Expr.bool true) uint8)
  > EOF
  $ dune build probe.exe 2>&1 | grep 'Unbound value' | tr -d '"'
  Error: Unbound value Wire.optional

[Wire.optional_or] does not exist:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > let _ = array ~len:(int 2) (Wire.optional_or (Expr.bool true) ~default:0 uint8)
  > EOF
  $ dune build probe.exe 2>&1 | grep 'Unbound value' | tr -d '"'
  Error: Unbound value Wire.optional_or

[Wire.repeat] does not exist:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > let _ = casetype "Bad" uint8
  >   [ case ~index:0 (Wire.repeat ~size:(int 8) uint8)
  >       ~inject:(fun x -> x) ~project:(fun x -> Some x) ]
  > EOF
  $ dune build probe.exe 2>&1 | grep 'Unbound value' | tr -d '"'
  Error: Unbound value Wire.repeat

[Wire.repeat_seq] does not exist:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > let _ = Wire.repeat_seq seq_list ~size:(int 8) uint8
  > EOF
  $ dune build probe.exe 2>&1 | grep 'Unbound value' | tr -d '"'
  Error: Unbound value Wire.repeat_seq

The same operations are exposed at the field level and accept
fixed-size scalars as well as sized payloads (e.g. [byte_array {size}]):

  $ cat > probe.ml << 'EOF'
  > open Wire
  > let f_present = Field.v "present" uint8
  > let _ =
  >   Field.optional "Body"
  >     ~present:Expr.(Field.ref f_present <> int 0)
  >     (byte_array ~size:(int 8))
  > EOF
  $ dune build probe.exe 2>&1
