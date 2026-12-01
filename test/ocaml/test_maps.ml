(* A map [~maps] does not name, against the codec: the module reads its value
   on the wire and calls none of its functions, so it links no [wire]. A [bit]
   is the [bool] it decodes to, as the codec decodes it, and is written as [1]
   for [true]; the bound of a [lookup] and the cases of [variants] are checks
   of the wire value. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let ok = function Ok v -> v | Error e -> Wire_runtime.Errors.fail e

let outcome f =
  match f () with
  | s -> "ok " ^ s
  | exception exn when Wire.Private.Types.is_parse_error exn ->
      Fmt.str "parse error %a" Error.pp (Wire.Private.Types.parse_error_of exn)
  | exception Invalid_argument m -> "invalid " ^ m

let ml c = Wire_ocaml.(to_ml (v ~target:`OCaml c))
let mli ?(target = `OCaml) c = Wire_ocaml.(to_mli (v ~target c))
let rand = Random.State.make [| 11 |]
let kind_index = function `A -> 0 | `B -> 1 | `C -> 2
let code_index c = Char.code c - Char.code 'a'

(* The record at [off] in random bytes, as the codec decodes it and writes
   it back, and as the generated [decode] and [encode] do; [validate] against
   [View.check]; and [check] then [show], against [expect] of the codec's
   record. *)
let compare codec ~decode ~encode ~validate ~check ~show ~expect =
  let size = Codec.min_size codec in
  for _ = 1 to 3000 do
    let len = size + Random.State.int rand 4 in
    let buf = Bytes.init len (fun _ -> Char.chr (Random.State.int rand 256)) in
    let off = Random.State.int rand (len - size + 2) in
    let written decode encode =
      outcome (fun () ->
          let out = Bytes.make size '\000' in
          encode (ok (decode buf ~off)) out ~off:0;
          Bytes.to_string out)
    in
    Alcotest.(check string)
      "decode"
      (written (Codec.decode codec) (Codec.encode codec))
      (written decode encode);
    Alcotest.(check string)
      "validate"
      (outcome (fun () ->
           ignore (ok (View.check codec buf ~off));
           ""))
      (outcome (fun () ->
           ok (validate buf ~off);
           ""));
    Alcotest.(check string)
      "check then each accessor"
      (outcome (fun () -> expect (ok (Codec.decode codec buf ~off))))
      (outcome (fun () -> show (ok (check buf ~off))))
  done

let test_flags () =
  compare Schemas.flags ~decode:G_flags.decode ~encode:G_flags.encode
    ~validate:G_flags.validate ~check:G_flags.check
    ~show:(fun v ->
      Fmt.str "%b %b %d %b %b %d" (G_flags.ack v) (G_flags.syn v)
        (UInt8.to_int (G_flags.kind v))
        (G_flags.on v) (G_flags.wide v)
        (UInt8.to_int (G_flags.code v)))
    ~expect:(fun (r : Schemas.flags) ->
      Fmt.str "%b %b %d %b %b %d" r.ack r.syn (kind_index r.kind) r.on r.wide
        (code_index r.code));
  (* [write] stores what the codec encodes. *)
  List.iter
    (fun (r : Schemas.flags) ->
      let buf = Bytes.make 6 '\xaa' and out = Bytes.make 6 '\xaa' in
      Codec.encode Schemas.flags r buf ~off:0;
      G_flags.write out ~off:0 ~ack:r.ack ~syn:r.syn
        ~kind:(UInt8.v (kind_index r.kind))
        ~on:r.on ~wide:r.wide
        ~code:(UInt8.v (code_index r.code));
      Alcotest.(check string)
        "write" (Bytes.to_string buf) (Bytes.to_string out))
    [
      {
        ack = true;
        syn = false;
        kind = `C;
        on = true;
        wide = false;
        code = 'b';
      };
      {
        ack = false;
        syn = true;
        kind = `A;
        on = false;
        wide = true;
        code = 'c';
      };
    ]

let test_unmapped () =
  compare Schemas.mapped ~decode:G_unmapped.decode ~encode:G_unmapped.encode
    ~validate:G_unmapped.validate ~check:G_unmapped.check
    ~show:(fun v ->
      Fmt.str "%d %d"
        (UInt16.to_int (G_unmapped.len v))
        (UInt8.to_int (G_unmapped.proto v)))
    ~expect:(fun (len, _, p, _, _) ->
      Fmt.str "%d %d" len (match p with `Icmp -> 0 | `Tcp -> 1 | `Udp -> 2))

let test_source () =
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  let lacks what src needle =
    if contains src needle then
      Alcotest.failf "%s: %S is in the module" what needle
  in
  let intf = mli Schemas.flags in
  has "a bit" intf "val ack : t -> bool";
  has "a bit over a byte" intf "val on : t -> bool";
  has "variants" intf "val kind : t -> Wire_runtime.UInt8.t";
  has "a lookup" intf "val code : t -> Wire_runtime.UInt8.t";
  has "a bit's setter" intf "val set_on : t -> bool -> unit";
  has "a bit in the record" intf "  wide : bool;";
  lacks "the setter of a lookup" intf "val set_code";
  has "a map over 16 bits" (mli Schemas.mapped)
    "val len : t -> Wire_runtime.UInt16.t";
  let src = ml Schemas.mapped in
  lacks "a map's functions" src "Wire.Private";
  has "the bound of a lookup" src "Wire_runtime.Errors.invalid_tag";
  has "OxCaml: a bit allocates nothing"
    (mli ~target:`OxCaml Schemas.flags)
    "val[@zero_alloc] ack : t @ local -> bool"

let suite =
  ( "maps",
    [
      Alcotest.test_case "bit, variants and lookup" `Quick test_flags;
      Alcotest.test_case "maps read on the wire" `Quick test_unmapped;
      Alcotest.test_case "the module's source" `Quick test_source;
    ] )
