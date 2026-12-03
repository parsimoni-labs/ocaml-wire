(** Fuzz tests for the deterministic CBOR codecs of {!Wire.Cbor}, on every type
    of [Cbor_modules] (test/cbor), on the COSE structures of [Rfc9052]
    (examples/cose), and on the binary and DER records that nest them. *)

open Wire
open Alcobar
module Det = Wire.Private.Cbor_det

let of_hex h =
  String.init
    (String.length h / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let hex_of_string s =
  let d = "0123456789abcdef" in
  String.init
    (2 * String.length s)
    (fun i ->
      let c = Char.code s.[i / 2] in
      d.[if i mod 2 = 0 then c lsr 4 else c land 15])

(* -- Targets -- *)

(* A codec with encodings it accepts. [cbor] is whether the whole input is one
   CBOR data item, so that {!Det.skip} rules on it; [any] is whether the codec
   is CDDL's [any], which accepts exactly what {!Det.skip} accepts. *)
type target =
  | Target : {
      name : string;
      codec : 'a Codec.t;
      cbor : bool;
      any : bool;
      seeds : string list;
    }
      -> target

let cose_key =
  "a50101024231312006215820"
  ^ "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
  ^ "235820"
  ^ "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"

(* ECDSA-01 of the cose-wg examples, and messages of test/test_cbor.ml's
   [cose_probes] the C accepts. *)
let cose_sign1 =
  [
    "d28445a201260300a10442313154546869732069732074686520636f6e74656e742e58406520bbaf2081d7e0ed0f95f76eb0733d667005f7467cec4b87b9381a6ba1ede8e00df29f32a37230f39a842a54821fdd223092819d7728efb9d3a0080b75380b";
    "d28440a10407f640";
    "d28440a10280f640";
    "d28440a10540f640";
    "d28440a20126182a01f640";
    "d28440a1182af820f640";
    "d28441a0a0f640";
    "d2844aa2012604456b65792d31a0f640";
  ]

(* Encodings of each type of [Cbor_modules.types], by module name. *)
let seeds =
  [
    ("COSE_Sign1_Tagged", cose_sign1);
    ("COSE_Key", [ cose_key; "a201012006"; "a3010120062100" ]);
    ("Cbor_uint", [ "820020"; "821bffffffffffffffff3bffffffffffffffff" ]);
    ("Cbor_int", [ "00"; "20"; "1818"; "3bffffffffffffffff" ]);
    ("Cbor_range", [ "832918ff387f"; "83200000" ]);
    ("Cbor_strings", [ "82406161"; "82430102036461626364" ]);
    ("Cbor_simple", [ "82f4f6"; "82f5f6" ]);
    ("Cbor_literal", [ "8301206a5369676e617475726531" ]);
    ( "Cbor_any",
      [ "a10102"; "c11a514b67b0"; "f7"; "80"; "f820"; "a2616101616280" ] );
    ("Cbor_size", [ "834061615820" ^ String.make 64 'a' ]);
    ("Cbor_tag", [ "d82a43010203"; "d82a40" ]);
    ("Cbor_array", [ "8280816161"; "82830102038261616162" ]);
    ("Cbor_tuple", [ "8301616140"; "820140" ]);
    ("Cbor_assoc", [ "a0"; "a2616101616202" ]);
    ("Cbor_record", [ "a30105206161616340"; "a2010561634100" ]);
    ( "Cbor_exclusive",
      [ "a10100"; "a201000540"; "a201000641aa"; "a20100646e616d656161" ] );
    ("Cbor_keep_unknown", [ "a0"; "a10102"; "a200f60102"; "a201022080" ]);
    ("Cbor_choice", [ "01"; "6161"; "820102"; "80" ]);
    ("Cbor_nullable", [ "f6"; "6161" ]);
    ("Cbor_encoded", [ "824101426161"; "824218184100" ]);
    ("Cbor_containing", [ "824200014400000002" ]);
    ("Cbor_keep_bytes", [ "a30105206161616340"; "a2010561634100" ]);
    ("Cbor_map", [ "00"; "1903e8" ]);
    ("Clash", [ "85a10100810081616181f581f6" ]);
  ]

let seeds_of name = try List.assoc name seeds with Not_found -> []

let targets =
  let cbor (name, Cbor_modules.Packed t) =
    Target
      {
        name;
        codec = Cbor.codec t;
        cbor = true;
        any = String.equal name "Cbor_any";
        seeds = seeds_of name;
      }
  in
  Array.of_list
    (List.map cbor Cbor_modules.types
    @ [
        Target
          {
            name = "Rfc9052.sign1";
            codec = Rfc9052.sign1_codec;
            cbor = true;
            any = false;
            seeds = cose_sign1;
          };
        Target
          {
            name = "Rfc9052.key";
            codec = Rfc9052.key_codec;
            cbor = true;
            any = false;
            seeds = [ cose_key; "a201012006"; "a3010120062100" ];
          };
        Target
          {
            name = "Framed";
            codec = Cbor_modules.framed;
            cbor = false;
            any = false;
            seeds = [ "0008d28440a10407f640" ];
          };
        Target
          {
            name = "Enveloped";
            codec = Cbor_modules.enveloped;
            cbor = false;
            any = false;
            seeds = [ "300a02010004058242000105" ];
          };
      ])

(* The targets whose input is one CBOR data item, for the mutations that
   rewrite that item. *)
let cbor_targets =
  Array.of_list (List.filter (fun (Target t) -> t.cbor) (Array.to_list targets))

let seed (Target t) i =
  match t.seeds with
  | [] -> failf "%s: no seed" t.name
  | l -> of_hex (List.nth l (i mod List.length l))

(* -- The properties -- *)

(* The deterministic core on its own: [skip], [decode] and [of_string] agree,
   an item [of_string] reads writes back as its bytes, and printing does not
   raise. *)
let check_det s =
  let b = Bytes.of_string s in
  let len = String.length s in
  let skipped = Det.skip b ~off:0 ~limit:len in
  (match (skipped, Det.decode b ~off:0 ~limit:len) with
  | Ok n, Ok (_, m) when n = m -> ()
  | Error e, Error e' when e = e' -> ()
  | _ -> failf "Det %s: skip and decode disagree" (hex_of_string s));
  match (Det.of_string s, skipped) with
  | Error e, Ok n when n = len ->
      failf "Det %s: skip reads it all, of_string refuses (%a)"
        (hex_of_string s) Det.pp_error e
  | Error e, _ -> Fmt.kstr ignore "%a" Det.pp_error e
  | Ok v, Ok n when n = len ->
      Fmt.kstr ignore "%a" Det.pp v;
      let s' = Det.to_string v in
      if not (String.equal s s') then
        failf "Det %s writes back as %s" (hex_of_string s) (hex_of_string s')
  | Ok _, _ ->
      failf "Det %s: of_string accepts, skip does not" (hex_of_string s)

(* On one CBOR data item, what [View.check] accepts is an item [Det.skip]
   accepts, and [size_at] and [decode ~consume:`All] agree with where it ends;
   [any] accepts exactly what [Det.skip] does. *)
let check_item (Target t) s ~validated ~decoded =
  let b = Bytes.of_string s in
  let len = String.length s in
  let skipped = Det.skip b ~off:0 ~limit:len in
  if t.any && validated <> Result.is_ok skipped then
    failf "%s %s: View.check %b, Det.skip %b" t.name (hex_of_string s) validated
      (Result.is_ok skipped);
  match skipped with
  | Error e when validated ->
      failf "%s %s: accepted, Det.skip refuses (%a)" t.name (hex_of_string s)
        Det.pp_error e
  | Ok n when validated -> (
      if decoded <> (n = len) then
        failf "%s %s: the item ends at %d of %d, decode %b" t.name
          (hex_of_string s) n len decoded;
      match Codec.size_at t.codec b ~off:0 with
      | Ok m when m = n -> ()
      | Ok m ->
          failf "%s %s: size_at %d, Det.skip %d" t.name (hex_of_string s) m n
      | Error e ->
          failf "%s %s: size_at: %a" t.name (hex_of_string s) Error.pp e)
  | _ -> ()

(* [decode] and [View.check] answer and never raise, with the same error, and
   [View.check] accepts what [decode ~consume:`All] accepts. Bytes [decode]
   accepts are the bytes its value writes, deterministic CBOR having one
   encoding per value, so decoding what it writes reads them again. *)
let check_bytes (Target t as target) s =
  let b = Bytes.of_string s in
  let checked = View.check t.codec b ~off:0 in
  (match
     ( Result.map ignore (Codec.decode t.codec b ~off:0),
       Result.map ignore checked )
   with
  | Ok _, Ok _ -> ()
  | Error d, Error e when Error.equal d e -> ()
  | d, e ->
      let pp = Fmt.result ~ok:(Fmt.any "accepts") ~error:Error.pp in
      failf "%s %s: decode %a, View.check %a" t.name (hex_of_string s) pp d pp e);
  let validated = Result.is_ok checked in
  let decoded = Codec.decode ~consume:`All t.codec b ~off:0 in
  if Result.is_ok decoded && not validated then
    failf "%s %s: decode accepts what View.check refuses" t.name
      (hex_of_string s);
  if t.cbor then check_item target s ~validated ~decoded:(Result.is_ok decoded);
  match decoded with
  | Error _ -> ()
  | Ok v ->
      let s' = Codec.to_string t.codec v in
      if not (String.equal s s') then
        failf "%s %s writes back as %s" t.name (hex_of_string s)
          (hex_of_string s')

let check_all s =
  check_det s;
  Array.iter (fun t -> check_bytes t s) targets

let refused (Target t) s =
  match Codec.decode ~consume:`All t.codec (Bytes.of_string s) ~off:0 with
  | Ok _ -> failf "%s %s: accepted" t.name (hex_of_string s)
  | Error _ -> ()

(* -- Arbitrary and generated bytes -- *)

let test_arbitrary i s = check_bytes targets.(i) s
let test_det s = check_det s

(* Deterministic data items, from [Det.to_string] of generated values: small
   and boundary arguments, ASCII and multi-byte text, and the simple values
   [Det] writes. *)
let arg =
  choose
    [
      map [ range 30 ] Int64.of_int;
      const 255L;
      const 256L;
      const 65535L;
      const 65536L;
      const 0xffff_ffffL;
      const 0x1_0000_0000L;
      const (-1L);
      int64;
    ]

let letters s = String.map (fun c -> Char.chr (97 + (Char.code c mod 26))) s

let text =
  choose [ map [ bytes ] letters; const "\xc3\xa9"; const "\xf0\x9f\x90\xab" ]

(* The first entry of each key, as [Det.encode] refuses two equal keys. *)
let distinct entries =
  let seen = Hashtbl.create 8 in
  List.filter
    (fun (k, _) ->
      let e = Det.to_string k in
      if Hashtbl.mem seen e then false
      else (
        Hashtbl.add seen e ();
        true))
    entries

let item =
  fix (fun item ->
      choose
        [
          map [ arg ] (fun n -> Det.Uint n);
          map [ arg ] (fun n -> Det.Nint n);
          map [ bytes ] (fun s -> Det.Bytes s);
          map [ text ] (fun s -> Det.Text s);
          map
            [ range 256 ]
            (fun n -> Det.Simple (if n >= 24 && n < 32 then n + 8 else n));
          map [ list item ] (fun l -> Det.Array l);
          map [ list (pair item item) ] (fun l -> Det.Map (distinct l));
          map [ arg; item ] (fun n v -> Det.Tag (n, v));
        ])

let test_items v = check_all (Det.to_string v)

(* -- Mutations of accepted encodings -- *)

(* Every seed is accepted, and writes back as its bytes. *)
let test_seeds () =
  Array.iter
    (fun (Target t as target) ->
      if t.seeds = [] then failf "%s: no seed" t.name;
      List.iter
        (fun h ->
          let s = of_hex h in
          match
            Codec.decode ~consume:`All t.codec (Bytes.of_string s) ~off:0
          with
          | Error e -> failf "%s: seed %s refused: %a" t.name h Error.pp e
          | Ok _ -> check_bytes target s)
        t.seeds)
    targets

let test_flipped i j at mask =
  let target = targets.(i) in
  let b = Bytes.of_string (seed target j) in
  let at = at mod Bytes.length b in
  Bytes.set b at (Char.chr (Char.code (Bytes.get b at) lxor mask));
  check_det (Bytes.to_string b);
  check_bytes target (Bytes.to_string b)

(* A strict prefix of an accepted encoding is refused: a CBOR data item, a
   DER value and a record with its length in front all say where they end. *)
let test_cut i j at =
  let target = targets.(i) in
  let s = seed target j in
  let s = String.sub s 0 (at mod String.length s) in
  check_det s;
  check_bytes target s;
  refused target s

(* Bytes inserted into an accepted encoding; after it, they are trailing
   bytes, which [decode ~consume:`All] refuses after the item [Det.skip]
   reads. *)
let test_extended i j at extra =
  let (Target t as target) = targets.(i) in
  let s = seed target j in
  let at = at mod (String.length s + 1) in
  let s' = String.sub s 0 at ^ extra ^ String.sub s at (String.length s - at) in
  check_det s';
  check_bytes target s';
  if at = String.length s && extra <> "" then (
    refused target s';
    if t.cbor then
      match Det.skip (Bytes.of_string s') ~off:0 ~limit:(String.length s') with
      | Ok n when n = String.length s -> ()
      | _ ->
          failf "%s %s: Det.skip does not end the item" t.name
            (hex_of_string s'))

(* Rewriting the data item of a seed with one change, each rule of
   deterministic encoding broken in a way the input states: [Lengthen k]
   writes the head of the [k]-th item one size longer, [Swap (k, j)] swaps
   entries [j] and [j + 1] of the [k]-th map, [Repeat (k, j)] writes entry [j]
   of the [k]-th map twice, and [Replace (k, v)] writes [v] for the [k]-th
   item. Items are counted in the order of the bytes. *)
type edit =
  | Lengthen of int
  | Swap of int * int
  | Repeat of int * int
  | Replace of int * Det.t

(* The size of the argument after the first byte of a head: 0, 1, 2, 4 or
   8. *)
let arg_size n =
  if Int64.unsigned_compare n 24L < 0 then 0
  else if Int64.unsigned_compare n 0x100L < 0 then 1
  else if Int64.unsigned_compare n 0x1_0000L < 0 then 2
  else if Int64.unsigned_compare n 0x1_0000_0000L < 0 then 4
  else 8

let write_head buf major n size =
  let ai =
    match size with
    | 0 -> Int64.to_int n
    | 1 -> 24
    | 2 -> 25
    | 4 -> 26
    | _ -> 27
  in
  Buffer.add_char buf (Char.chr ((major lsl 5) lor ai));
  for i = size - 1 downto 0 do
    Buffer.add_char buf
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical n (8 * i)) 0xffL)))
  done

(* The head of [major] and [n] one size longer, and the rule it breaks, if
   there is a longer size. *)
let lengthened buf major n =
  let size = arg_size n in
  if size = 8 then (
    write_head buf major n size;
    None)
  else (
    write_head buf major n (if size = 0 then 1 else 2 * size);
    Some
      (match (major, size) with
      | 7, 0 -> (Det.Simple : Det.reason)
      | 7, _ -> Det.Float
      | _ -> Det.Not_shortest))

(* The entries of a map with entries [j] and [j + 1] swapped, or entry [j]
   twice, and the rule that breaks. *)
let swapped l j =
  let n = List.length l in
  if n < 2 then (l, None)
  else
    let j = j mod (n - 1) in
    let a = List.nth l j and b = List.nth l (j + 1) in
    ( List.mapi (fun x e -> if x = j then b else if x = j + 1 then a else e) l,
      Some Det.Unsorted )

let repeated l j =
  match l with
  | [] -> (l, None)
  | _ ->
      let j = j mod List.length l in
      ( List.concat (List.mapi (fun x e -> if x = j then [ e; e ] else [ e ]) l),
        Some Det.Duplicate )

(* The entries of the [m]-th map with [edit], and the rule that breaks. *)
let edited edit m l =
  match edit with
  | Swap (i, j) when i = m -> swapped l j
  | Repeat (i, j) when i = m -> repeated l j
  | _ -> (l, None)

(* [rewrite edit v] is the bytes of [v] with [edit], and the rule [Det.skip]
   answers they break, if [edit] applies. *)
let rewrite edit v =
  let buf = Buffer.create 64 in
  let count = ref 0 and maps = ref 0 in
  let broken = ref None in
  let rec go v =
    let k = !count in
    incr count;
    let head major n =
      match edit with
      | Lengthen i when i = k -> broken := lengthened buf major n
      | _ -> write_head buf major n (arg_size n)
    in
    let string major s =
      head major (Int64.of_int (String.length s));
      Buffer.add_string buf s
    in
    match (edit, v) with
    | Replace (i, v'), _ when i = k -> Det.encode buf v'
    | _, Det.Uint n -> head 0 n
    | _, Nint n -> head 1 n
    | _, Bytes s -> string 2 s
    | _, Text s -> string 3 s
    | _, Array l ->
        head 4 (Int64.of_int (List.length l));
        List.iter go l
    | _, Map l ->
        let m = !maps in
        incr maps;
        let l =
          match edited edit m l with
          | l, None -> l
          | l, b ->
              broken := b;
              l
        in
        head 5 (Int64.of_int (List.length l));
        List.iter
          (fun (k, v) ->
            go k;
            go v)
          l
    | _, Tag (t, v) ->
        head 6 t;
        go v
    | _, Simple n -> head 7 (Int64.of_int n)
  in
  go v;
  (Buffer.contents buf, !broken)

(* The number of items and of maps in [v]. *)
let rec counts = function
  | Det.Array l ->
      List.fold_left
        (fun (i, m) v ->
          let i', m' = counts v in
          (i + i', m + m'))
        (1, 0) l
  | Map l ->
      List.fold_left
        (fun (i, m) (k, v) ->
          let ik, mk = counts k and iv, mv = counts v in
          (i + ik + iv, m + mk + mv))
        (1, 1) l
  | Tag (_, v) ->
      let i, m = counts v in
      (i + 1, m)
  | Uint _ | Nint _ | Bytes _ | Text _ | Simple _ -> (1, 0)

(* [edit] on an item and a map that [v] has. *)
let within v edit =
  let items, maps = counts v in
  let maps = max maps 1 in
  match edit with
  | Lengthen k -> Lengthen (k mod items)
  | Swap (k, j) -> Swap (k mod maps, j)
  | Repeat (k, j) -> Repeat (k mod maps, j)
  | Replace (k, v') -> Replace (k mod items, v')

let test_rewritten i j edit =
  let (Target t as target) = cbor_targets.(i) in
  let s = seed target j in
  match Det.of_string s with
  | Error e -> failf "%s: seed %s: %a" t.name (hex_of_string s) Det.pp_error e
  | Ok v -> (
      let s', broken = rewrite (within v edit) v in
      check_det s';
      check_bytes target s';
      match broken with
      | None -> ()
      | Some reason -> (
          refused target s';
          match
            Det.skip (Bytes.of_string s') ~off:0 ~limit:(String.length s')
          with
          | Error e when e.Det.reason = reason -> ()
          | Error e ->
              failf "%s %s: Det.skip answers %a" t.name (hex_of_string s')
                Det.pp_error e
          | Ok _ -> failf "%s %s: Det.skip accepts" t.name (hex_of_string s')))

let edit =
  choose
    [
      map [ uint8 ] (fun k -> Lengthen k);
      map [ uint8; uint8 ] (fun k j -> Swap (k, j));
      map [ uint8; uint8 ] (fun k j -> Repeat (k, j));
      map [ uint8; item ] (fun k v -> Replace (k, v));
    ]

let suite =
  let target = range (Array.length targets) in
  ( "cbor",
    [
      test_case "seeds" [ const () ] test_seeds;
      test_case "arbitrary bytes" [ target; bytes ] test_arbitrary;
      test_case "Cbor_det: arbitrary bytes" [ bytes ] test_det;
      test_case "generated items" [ item ] test_items;
      test_case "seed: byte flipped"
        [ target; uint8; uint16; range ~min:1 255 ]
        test_flipped;
      test_case "seed: cut" [ target; uint8; uint16 ] test_cut;
      test_case "seed: extended" [ target; uint8; uint16; bytes ] test_extended;
      test_case "seed: rewritten"
        [ range (Array.length cbor_targets); uint8; edit ]
        test_rewritten;
    ] )
