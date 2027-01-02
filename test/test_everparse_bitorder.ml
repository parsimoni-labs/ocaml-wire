open Wire
open Wire.Private.Everparse.Raw
open Test_helpers

(* EverParse reads a bit group in its base's native order, so a group declared
   in the other order is reversed and, when its widths leave bits unused,
   padded with an anonymous field. *)

let test_3d_bitorder_u8msb_reorder () =
  (* UINT8 is LSB-first in EverParse, so an MSB-first [a; b] that fills the
     byte is emitted as [b; a]. *)
  let codec =
    let open Codec in
    make "ReorderU8"
      (fun a b -> (a, b))
      [
        Field.make "a" (bits ~width:3 U8) $ fst;
        Field.make "b" (bits ~width:5 U8) $ snd;
      ]
  in
  let schema = Everparse.project ~mode:`Ffi codec in
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  let ia = index_of ~sub:"UINT8 a" s in
  let ib = index_of ~sub:"UINT8 b" s in
  Alcotest.(check bool) "a found" true (ia >= 0);
  Alcotest.(check bool) "b found" true (ib >= 0);
  Alcotest.(check bool) "reordered: b before a" true (ib < ia)

let test_3d_bitorder_u8msb_padding () =
  (* Two MSB-first 3-bit fields occupy bits 2..7, so 2 bits of padding come
     first in LSB-first order. *)
  let codec =
    let open Codec in
    make "ReorderU8Pad"
      (fun a b -> (a, b))
      [
        Field.make "a" (bits ~width:3 U8) $ fst;
        Field.make "b" (bits ~width:3 U8) $ snd;
      ]
  in
  let schema = Everparse.project ~mode:`Ffi codec in
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  Alcotest.(check bool)
    "has anonymous padding field" true
    (contains ~sub:"UINT8 _anon_" s);
  Alcotest.(check bool) "padding width = 2" true (contains ~sub:": 2" s)

let test_3d_bitorder_constraint_collapse () =
  (* Reversed to [b; a], the constraint [a + b <= 10] of [b] would be checked
     before [a] is read, so every constraint of the group moves to the last
     field emitted. *)
  let f_a_placeholder = Field.make "a" (bits ~width:4 U8) in
  let f_b_placeholder = Field.make "b" (bits ~width:4 U8) in
  let f_a =
    Field.make "a"
      ~where:(fun _ -> Expr.(Field.ref f_a_placeholder <= int 5))
      (bits ~width:4 U8)
  in
  let f_b =
    Field.make "b"
      ~where:(fun _ ->
        Expr.(Field.ref f_a_placeholder + Field.ref f_b_placeholder <= int 10))
      (bits ~width:4 U8)
  in
  let codec =
    let open Codec in
    make "Ranged" (fun a b -> (a, b)) [ f_a $ fst; f_b $ snd ]
  in
  let schema = Wire.Everparse.project ~mode:`Ffi codec in
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  let ia = index_of ~sub:"UINT8 a : 4" s in
  let ib = index_of ~sub:"UINT8 b : 4" s in
  Alcotest.(check bool) "b before a" true (ib < ia);
  Alcotest.(check bool)
    "a still referenced in combined constraint" true (contains ~sub:"a <= 5" s);
  Alcotest.(check bool)
    "b still referenced in combined constraint" true
    (contains ~sub:"(a + b) <= 10" s)

let test_3d_bitorder_native_noreorder () =
  (* UINT32BE is MSB-first in EverParse. *)
  let codec =
    let open Codec in
    make "NativeU32Be"
      (fun a b -> (a, b))
      [
        Field.make "x" (bits ~width:4 U32be) $ fst;
        Field.make "y" (bits ~width:28 U32be) $ snd;
      ]
  in
  let schema = Everparse.project ~mode:`Ffi codec in
  let s =
    Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ schema)
  in
  let ix = index_of ~sub:"UINT32BE x" s in
  let iy = index_of ~sub:"UINT32BE y" s in
  Alcotest.(check bool) "x found" true (ix >= 0);
  Alcotest.(check bool) "y found" true (iy >= 0);
  Alcotest.(check bool) "x before y (no reorder)" true (ix < iy);
  Alcotest.(check bool) "no padding" false (contains ~sub:"_anon_" s)

(* A constrained MSB-first group in an LSB-first base, emitted at top level and
   as a sub-codec in a field, an array element and a casetype case: each
   emission is reversed. *)
let msb_group (name, base, bits_word) =
  ( name,
    bits_word,
    Codec.make name
      (fun a b -> (a, b))
      Codec.
        [
          Field.make "a"
            ~where:(fun r -> Expr.(Field.ref r <= int 5))
            (bits ~width:3 base)
          $ fst;
          Field.make "b"
            ~where:(fun r -> Expr.(Field.ref r <= int 20))
            (bits ~width:5 base)
          $ snd;
        ] )

let msb_groups =
  List.map msb_group
    [
      ("MsbU8", U8, "UINT8");
      ("MsbU16", U16, "UINT16");
      ("MsbU32", U32, "UINT32");
    ]

let msb_group_positions (name, inner) =
  let top =
    ( Fmt.str "%s at top level" name,
      fun () -> Everparse.project ~mode:`Ffi inner )
  in
  let field =
    ( Fmt.str "%s in a field" name,
      fun () ->
        Everparse.project ~mode:`Ffi
          (Codec.make (name ^ "Field")
             (fun g x -> (g, x))
             Codec.
               [
                 Field.make "g" (codec inner) $ fst; Field.make "x" uint8 $ snd;
               ]) )
  in
  let array =
    ( Fmt.str "%s as an array element" name,
      fun () ->
        Everparse.project ~mode:`Ffi
          (Codec.make (name ^ "Array")
             (fun v -> v)
             Codec.
               [
                 (Field.make "v" (array ~len:(int 2) (codec inner)) $ fun v -> v);
               ]) )
  in
  let case =
    ( Fmt.str "%s in a casetype case" name,
      fun () ->
        let body = name ^ "Body" in
        Everparse.project ~mode:`Ffi
          (Codec.make (name ^ "Case")
             (fun v -> v)
             Codec.
               [
                 ( Field.make "v"
                     (casetype body uint8
                        [
                          case ~index:(UInt8.of_int 1) (codec inner)
                            ~inject:(fun v -> `G v)
                            ~project:(function `G v -> Some v);
                        ])
                 $ fun v -> v );
               ]) )
  in
  [ top; field; array; case ]

(* The body of the typedef of struct [name] in [out]. *)
let typedef_body name out =
  let start = index_of ~sub:("typedef struct Wire" ^ name ^ "\n") out in
  let start =
    if start >= 0 then start
    else index_of ~sub:("typedef struct Wire" ^ name) out
  in
  if start < 0 then Alcotest.failf "no typedef for %s in:\n%s" name out;
  let rest = String.sub out start (String.length out - start) in
  let stop = index_of ~sub:("} " ^ name ^ ";") rest in
  if stop < 0 then Alcotest.failf "unterminated typedef for %s" name;
  String.sub rest 0 stop

let test_3d_bitorder_msb_constrained_everywhere () =
  List.iter
    (fun (name, word, inner) ->
      List.iter
        (fun (label, project) ->
          let out =
            to_3d (Wire.Private.Everparse.module_ (project () : Everparse.t))
          in
          let body = typedef_body name out in
          let ia = index_of ~sub:(word ^ " a : 3") body in
          let ib = index_of ~sub:(word ^ " b : 5") body in
          if ia < 0 || ib < 0 then
            Alcotest.failf "%s: fields missing from:\n%s" label body;
          if ib > ia then
            Alcotest.failf "%s: the group is not reversed:\n%s" label body;
          if word <> "UINT8" && not (contains ~sub:"_anon_" body) then
            Alcotest.failf "%s: the group is not padded:\n%s" label body)
        (msb_group_positions (name, inner)))
    msb_groups

let suite =
  ( "everparse_bitorder",
    [
      Alcotest.test_case "3d: bit_order U8 Msb_first reorder" `Quick
        test_3d_bitorder_u8msb_reorder;
      Alcotest.test_case "3d: bit_order U8 Msb_first padding" `Quick
        test_3d_bitorder_u8msb_padding;
      Alcotest.test_case "3d: bit_order native no reorder" `Quick
        test_3d_bitorder_native_noreorder;
      Alcotest.test_case "3d: bit_order constraint collapse" `Quick
        test_3d_bitorder_constraint_collapse;
      Alcotest.test_case "3d: bit_order Msb_first constrained everywhere" `Quick
        test_3d_bitorder_msb_constrained_everywhere;
    ] )
