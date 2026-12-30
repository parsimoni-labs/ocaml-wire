[optional], [optional_or], [repeat] and [repeat_seq] decorate a field, not
a typ, so a decoration nested where 3D cannot express it (in an [array] or a
[casetype]) cannot be built.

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

At the field level they take a fixed-size scalar or a sized payload:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > let f_present = Field.make "present" uint8
  > let _ =
  >   Field.optional "Body"
  >     ~present:Expr.(Field.ref f_present <> int 0)
  >     (byte_array ~size:(int 8))
  > EOF
  $ dune build probe.exe 2>&1
