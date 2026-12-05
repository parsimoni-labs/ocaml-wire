(* The text of the modules written for OxCaml, and the interfaces: what
   compiling them does not check. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let ml ?(target = `OCaml) ?simd c = Wire_ocaml.(to_ml (v ~target ?simd c))
let mli ?(target = `OCaml) c = Wire_ocaml.(to_mli (v ~target c))

(* The OxCaml target checks the hot paths for allocation, marks the cold ones
   as raising, takes each buffer it does not keep [local], and holds a 32-bit
   or 64-bit value unboxed. The stock compiler cannot build it; the OxCaml
   tests do. *)
let test_oxcaml () =
  let src = ml ~target:`OxCaml Schemas.ipv4 in
  List.iter
    (fun s -> Alcotest.(check bool) s true (contains src s))
    [
      "let[@inline] check (buf : bytes) ~(off : int)";
      "let[@inline always][@zero_alloc] src (v : t @ local)";
      "[@zero_alloc assume error] too_short";
      "let[@inline][@zero_alloc] write (buf : bytes @ local) ~(off : int)";
      "module Int32_u = Wire_runtime.Target.Int32_u";
    ];
  (* Only the frame refuses a record with no check: [check] tests it and
     builds the end of input in place, with no walk and no call. A record
     with checks keeps the walk and finds its error out of line. *)
  Alcotest.(check bool)
    "frame check" true
    (contains src
       "if ((((off lor (length_2 - 20)) lor ((length_2 - 20) - off)) : int) < \
        0) then");
  List.iter
    (fun s -> Alcotest.(check bool) ("no " ^ s) false (contains src s))
    [ "check'"; "refused" ];
  (* The walk of a record with checks answers an [int] and is checked to
     allocate nothing, as the emitter's [is_valid] was; a write checks what
     it wrote with it. *)
  let checked = ml ~target:`OxCaml Schemas.checked in
  List.iter
    (fun s -> Alcotest.(check bool) s true (contains checked s))
    [
      "let[@inline always][@zero_alloc] check' (buf : bytes @ local) (length_2 \
       : int) ~(off : int)";
      "let[@inline never] refused (buf : bytes @ local) (off : int)";
      "if ((c : int) >= 0) then (Ok { buf; off = c }) else\n\
       (Error (refused buf off))";
    ];
  (* A store of more than one byte takes its place as an [int64_u] distance
     from the untagged offset, bound once. *)
  List.iter
    (fun s -> Alcotest.(check bool) s true (contains src s))
    [ "let o = Int64_u.of_int off in"; "_at buf (Int64_u.add o #" ];
  (* A write checks what it wrote only where the record has checks. *)
  Alcotest.(check bool)
    "no check of what is written without checks" false (contains src "rejected");
  Alcotest.(check bool)
    "a check of what is written" true
    (contains
       (ml ~target:`OxCaml Schemas.checked)
       "if (((check' buf (Bytes.length buf) ~off) : int) < 0) then (rejected \
        buf off)");
  (* Every allocation check runs: only a path that ends in a raise is assumed
     to allocate nothing, so none is taken on trust. *)
  Alcotest.(check bool)
    "no unchecked zero_alloc" false
    (contains src "[@zero_alloc assume]");
  let stock = ml Schemas.ipv4 in
  Alcotest.(check bool)
    "stock has no OxCaml syntax" false
    (contains stock "exclave_" || contains stock "#{"
   || contains stock "_at buf")

(* [~simd:true] gives a 4-byte record whose fields each sit in one byte an [X4]
   of NEON lanes, each field at its byte's bits of a little-endian lane, and
   gives every other record none. *)
let test_simd () =
  let ox ?simd c = ml ~target:`OxCaml ?simd c in
  let lanes = ox ~simd:true Schemas.lanes in
  let intf = Wire_ocaml.(to_mli (v ~target:`OxCaml ~simd:true Schemas.lanes)) in
  let lane = Fmt.str "let[@inline] %s (v : Wire_runtime.Vec.t) : %s =\n" in
  let lane n = lane n "Wire_runtime.Vec.t" in
  List.iter
    (fun (src, s) -> Alcotest.(check bool) s true (contains src s))
    [ (intf, "module X4 : sig"); (intf, "val ( ++ ) : part -> part -> part") ];
  List.iter
    (fun s -> Alcotest.(check bool) s true (contains lanes s))
    [
      "module X4 = struct";
      lane "a" ^ "(V.logand (V.shift_right_logical 4 v)";
      lane "c" ^ "(V.logand (V.shift_right_logical 8 v)";
      lane "d" ^ "(V.logand (V.shift_right_logical 21 v)";
      lane "f" ^ "(V.shift_right_logical 26 v)";
      "let[@inline] write_int_at";
    ];
  Alcotest.(check bool)
    "no X4 without ~simd" false
    (contains (ox Schemas.lanes) "module X4");
  List.iter
    (fun (name, src) ->
      Alcotest.(check bool) name false (contains src "module X4"))
    [
      ("ipv4", ox ~simd:true Schemas.ipv4);
      ("small", ox ~simd:true Schemas.small);
      ("checked", ox ~simd:true Schemas.checked);
      ("mixed", ox ~simd:true Schemas.mixed);
    ];
  match ml ~target:`OCaml ~simd:true Schemas.lanes with
  | _ -> Alcotest.fail "~simd on the OCaml target is refused"
  | exception Invalid_argument m ->
      Alcotest.(check bool) m true (contains m "OxCaml")

(* The interface states the public API and hides the rest. The one for the
   default target is OCaml that js_of_ocaml and wasm_of_ocaml read; the one
   for OxCaml states the modes and the allocation checks. Compiling the
   generated modules checks each against its implementation; this checks what
   the text promises. *)
let test_interfaces () =
  let stock = mli Schemas.checked
  and ox = mli ~target:`OxCaml Schemas.checked in
  List.iter
    (fun name ->
      Alcotest.(check bool) ("hides " ^ name) false (contains stock name))
    [
      "first_error";
      "no_error";
      "cast";
      "codec_name";
      "validate";
      "validate_written";
      "is_valid";
    ];
  Alcotest.(check bool) "stock: no mode" false (contains stock "@ local");
  Alcotest.(check bool) "stock: no check" false (contains stock "zero_alloc");
  List.iter
    (fun s -> Alcotest.(check bool) s true (contains ox s))
    [ "val pp : Format.formatter -> record -> unit @@ portable"; "t @ local" ];
  (* The constraints of the codec are documented with its fields. *)
  Alcotest.(check bool) "constraint" true (contains stock "where [");
  let lim = Param.input "lim" uint64be in
  let x =
    Field.v "x" uint8 ~where:(fun x -> Expr.(Field.ref x <= Param.expr lim))
  in
  match mli (Codec.v "Param" Fun.id Codec.[ x $ Fun.id ]) with
  | _ -> Alcotest.fail "the interface of a refused codec was generated"
  | exception Invalid_argument _ -> ()

let suite =
  ( "oxcaml",
    [
      Alcotest.test_case "OxCaml target" `Quick test_oxcaml;
      Alcotest.test_case "NEON lanes" `Quick test_simd;
      Alcotest.test_case "interfaces" `Quick test_interfaces;
    ] )
