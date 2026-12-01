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
  Codec.v "Loads"
    (fun a b c d -> (a, b, c, d))
    Codec.
      [
        (Field.v "a" uint16be $ fun (a, _, _, _) -> a);
        (Field.v "b" uint16 $ fun (_, b, _, _) -> b);
        (Field.v "c" (bits ~width:3 U8) $ fun (_, _, c, _) -> c);
        (Field.v "d" uint64be $ fun (_, _, _, d) -> d);
      ]

(* On OCaml a field is one unchecked load of its width and byte order, a
   bitfield its word shifted and masked; on OxCaml a load takes its offset
   as an [int64_u], the field's distance in the load itself. *)
let test_loads () =
  let ml target = Wire_ocaml.(to_ml (v ~target loads)) in
  let ocaml = ml `OCaml in
  has "a big-endian 16-bit field" ocaml "Wire_runtime.Unchecked.u16be buf";
  has "a little-endian 16-bit field" ocaml "Wire_runtime.Unchecked.u16le buf";
  has "a bitfield" ocaml "lsr 5";
  has "a field of 64 bits" ocaml "Wire_runtime.Unchecked.i64be buf";
  let ox = ml `OxCaml in
  has "OxCaml: an unboxed offset" ox "Int64_u";
  has "OxCaml: a field of 64 bits" ox "i64be"

let suite = ("access", [ Alcotest.test_case "loads" `Quick test_loads ])
