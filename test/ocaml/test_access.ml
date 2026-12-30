(* The loads of a field in the code Wire_ocaml writes: each width, byte order
   and bitfield read as the target holds integers. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let has what src sub =
  if not (contains src sub) then
    Alcotest.failf "%s: %S is not in the module" what sub

let loads =
  Codec.make "Loads"
    (fun a b c d -> (a, b, c, d))
    Codec.
      [
        (Field.make "a" uint16be $ fun (a, _, _, _) -> a);
        (Field.make "b" uint16 $ fun (_, b, _, _) -> b);
        (Field.make "c" (bits ~width:3 U8) $ fun (_, _, c, _) -> c);
        (Field.make "d" uint64be $ fun (_, _, _, d) -> d);
      ]

(* On OCaml a field is one unchecked load of its width and byte order, a
   bitfield its word shifted and masked; on OxCaml a load takes its offset
   as an [int64_u], the field's distance in the load itself. *)
let test_loads () =
  let ml target = Wire_ocaml.(to_ml (make ~target loads)) in
  let ocaml = ml `OCaml in
  has "a big-endian 16-bit field" ocaml "Wire_runtime.Unchecked.u16be buf";
  has "a little-endian 16-bit field" ocaml "Wire_runtime.Unchecked.u16le buf";
  has "a bitfield" ocaml "lsr 5";
  has "a field of 64 bits" ocaml "Wire_runtime.Unchecked.i64be buf";
  let ox = ml `OxCaml in
  has "OxCaml: an unboxed offset" ox "Int64_u";
  has "OxCaml: a field of 64 bits" ox "i64be"

(* The check of the two enums of [Schemas.tail] reads them from the word at
   byte 0: the word that ends the record holds both too and is not loaded for
   them, or [G_tail] would not compile, its warnings errors. The check refuses
   what [View.check] refuses. *)
let test_shared_word () =
  let valid = "\000\000\001\002\000\000\000\000\000\000" in
  List.iter
    (fun (what, i, c) ->
      let buf = Bytes.of_string valid in
      Bytes.set buf i c;
      Alcotest.(check bool)
        what
        (Result.is_ok (View.check Schemas.tail buf ~off:0))
        (Result.is_ok (G_tail.check buf ~off:0)))
    [ ("valid", 0, '\007'); ("c", 2, '\003'); ("d", 3, '\000') ]

let suite =
  ( "access",
    [
      Alcotest.test_case "loads" `Quick test_loads;
      Alcotest.test_case "a word an earlier word serves" `Quick test_shared_word;
    ] )
