open Wire

type codec = Codec : string * 'a Codec.t -> codec

let tiny =
  Codec.make "Tiny"
    (fun a b -> (a, b))
    Codec.
      [
        (Field.make "a" uint8 $ fun (a, _) -> a);
        ( Field.make "b" uint16be ~where:(fun self ->
              Expr.(Field.ref self >= int 4))
        $ fun (_, b) -> b );
      ]

(* Two fields whose names lower-case alike, which the module labels [x] and
   [x_2]. *)
let folded =
  Codec.make "Folded"
    (fun a b -> (a, b))
    Codec.
      [
        (Field.make "X" uint8 $ fun (a, _) -> a);
        ( Field.make "x" uint16be ~where:(fun self ->
              Expr.(Field.ref self >= int 4))
        $ fun (_, b) -> b );
      ]

(* A variable-size field between two fields: the second is read at a
   position the first gives. *)
let span =
  let len = Field.make "len" uint8 in
  Codec.make "Span"
    (fun len _ x -> (len, x))
    Codec.
      [
        (len $ fun (len, _) -> len);
        ( Field.make "data" (byte_slice ~size:(Field.ref len)) $ fun _ ->
          Bytesrw.Bytes.Slice.eod );
        (Field.make "x" uint8 $ fun (_, x) -> x);
      ]

(* A codec of a variable size, which 3D reads an optional field of as a
   casetype. *)
let inner =
  let a = Field.make "a" uint8 in
  Codec.make "Inner"
    (fun a _ -> a)
    Codec.
      [
        (a $ fun a -> a);
        ( Field.make "b" (byte_slice ~size:(Field.ref a)) $ fun _ ->
          Bytesrw.Bytes.Slice.eod );
      ]

let tag = Field.make "tag" uint8

(* One optional field, present on its tag. *)
let gate =
  Codec.make "Gate"
    (fun tag o x -> (tag, o, x))
    Codec.
      [
        (tag $ fun (tag, _, _) -> tag);
        ( Field.optional "o" ~present:Expr.(Field.ref tag = int 1) (codec inner)
        $ fun (_, o, _) -> o );
        (Field.make "x" uint8 $ fun (_, _, x) -> x);
      ]

(* Two optional fields on one tag, which the scanner dispatches on. *)
let dispatch =
  Codec.make "Dispatch"
    (fun tag o p x -> (tag, o, p, x))
    Codec.
      [
        (tag $ fun (tag, _, _, _) -> tag);
        ( Field.optional "o" ~present:Expr.(Field.ref tag = int 1) (codec inner)
        $ fun (_, o, _, _) -> o );
        ( Field.optional "p" ~present:Expr.(Field.ref tag = int 2) (codec inner)
        $ fun (_, _, p, _) -> p );
        (Field.make "x" uint8 $ fun (_, _, _, x) -> x);
      ]

(* An optional codec in a region of at most [len] bytes. *)
let region =
  let len = Field.make "len" uint8 in
  Codec.make "Region"
    (fun tag len o x -> (tag, len, o, x))
    Codec.
      [
        (tag $ fun (tag, _, _, _) -> tag);
        (len $ fun (_, len, _, _) -> len);
        ( Field.optional "o"
            ~present:Expr.(Field.ref tag = int 1)
            (nested_at_most ~size:(Field.ref len) (codec inner))
        $ fun (_, _, o, _) -> o );
        (Field.make "x" uint8 $ fun (_, _, _, x) -> x);
      ]

let all =
  [
    Codec ("Tiny", tiny);
    Codec ("Ethernet", Headers.eth);
    Codec ("IPv4", Headers.ipv4);
    Codec ("Clcw", Space.clcw_codec);
    Codec ("SpacePacket", Space.packet_codec);
    Codec ("Span", span);
    Codec ("Gate", gate);
    Codec ("Dispatch", dispatch);
    Codec ("Region", region);
    Codec ("Folded", folded);
  ]
