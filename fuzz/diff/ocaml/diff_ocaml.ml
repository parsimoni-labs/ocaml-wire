open Wire.Private
module T = Types

(* [View.check], its view dropped: the answer a generated [validate] gives. *)
let view_check c buf ~off = Result.map ignore (Wire.View.check c buf ~off)

type t = {
  decode : bytes -> int -> (string, Wire.Error.t) result;
  validate : bytes -> int -> (unit, Wire.Error.t) result;
  encode : string -> bytes -> int -> unit;
  reads : string list;
  valid : bytes -> (string list, Wire.Error.t) result;
  view : bytes -> int -> (string list, Wire.Error.t) result;
  checked : bytes -> int -> bool * string list;
}

(* {1 Rendering}

   A field's value as both sides show it: an integer in decimal, a byte array
   quoted; a field of 64 bits and a float as the [int] of its bits, which the
   backends hand over ([Int64.to_int]). The generator writes the code that shows a generated getter's
   value; [show] shows the value the codec's own reader returns. *)

let rec show_code : type a. a T.typ -> string option = function
  | T.Uint8 -> Some "(fun v -> string_of_int (Wire.UInt8.to_int v))"
  | T.Int8 -> Some "(fun v -> string_of_int (Wire.SInt8.to_int v))"
  | T.Uint16 _ -> Some "(fun v -> string_of_int (Wire.UInt16.to_int v))"
  | T.Int16 _ -> Some "(fun v -> string_of_int (Wire.SInt16.to_int v))"
  | T.Uint32 _ -> Some "(fun v -> string_of_int (Wire.UInt32.to_int v))"
  | T.Int32 _ -> Some "(fun v -> string_of_int (Wire.SInt32.to_int v))"
  | T.Bits _ -> Some "string_of_int"
  | T.Uint64 _ ->
      Some "(fun v -> string_of_int (Int64.to_int (Wire.UInt64.to_int64 v)))"
  | T.Int64 _ -> Some "(fun v -> string_of_int (Int64.to_int v))"
  | T.Float32 _ ->
      Some
        "(fun v -> string_of_int (Int32.to_int (Wire.Float32.to_bits v) land \
         0xFFFF_FFFF))"
  | T.Float64 _ ->
      Some "(fun v -> string_of_int (Int64.to_int (Int64.bits_of_float v)))"
  | T.Uint_var { size = T.Int _; _ } ->
      Some "(fun v -> string_of_int (Wire.Private.UInt63.to_int v))"
  | T.Byte_array _ | T.Byte_array_where _ -> Some "(fun v -> Fmt.str \"%S\" v)"
  | T.Where { inner; _ } -> show_code inner
  | T.Enum { base; _ } -> show_code base
  | T.Map { kind = T.Bit; _ } -> Some "string_of_bool"
  | T.Map { inner; _ } -> show_code inner
  | T.Optional_or { inner; _ } -> show_code inner
  | T.Unit -> Some "(fun () -> \"()\")"
  | _ -> None

let rec show : type a. a T.typ -> (a -> string) option = function
  | T.Uint8 -> Some (fun v -> string_of_int (Wire.UInt8.to_int v))
  | T.Int8 -> Some (fun v -> string_of_int (Wire.SInt8.to_int v))
  | T.Uint16 _ -> Some (fun v -> string_of_int (Wire.UInt16.to_int v))
  | T.Int16 _ -> Some (fun v -> string_of_int (Wire.SInt16.to_int v))
  | T.Uint32 _ -> Some (fun v -> string_of_int (Wire.UInt32.to_int v))
  | T.Int32 _ -> Some (fun v -> string_of_int (Wire.SInt32.to_int v))
  | T.Bits _ -> Some string_of_int
  | T.Uint64 _ ->
      Some (fun v -> string_of_int (Int64.to_int (Wire.UInt64.to_int64 v)))
  | T.Int64 _ -> Some (fun v -> string_of_int (Int64.to_int v))
  | T.Float32 _ ->
      Some
        (fun v ->
          string_of_int (Int32.to_int (Wire.Float32.to_bits v) land 0xFFFF_FFFF))
  | T.Float64 _ ->
      Some (fun v -> string_of_int (Int64.to_int (Int64.bits_of_float v)))
  | T.Uint_var { size = T.Int _; _ } ->
      Some (fun v -> string_of_int (UInt63.to_int v))
  | T.Byte_array _ -> Some (fun v -> Fmt.str "%S" v)
  | T.Byte_array_where _ -> Some (fun v -> Fmt.str "%S" v)
  | T.Where { inner; _ } -> show inner
  | T.Enum { base; _ } -> show base
  | T.Map { kind = T.Bit; _ } -> Some string_of_bool
  | T.Map { inner; encode; _ } ->
      (* A map [~maps] does not name is read as its value on the wire, which
         its encoder gives back from the value it decodes to. *)
      Option.map (fun show v -> show (encode v)) (show inner)
  | T.Optional_or { inner; _ } -> show inner
  | T.Unit -> Some (fun () -> "()")
  | T.Casetype { tag; cases; _ } -> show_case tag cases
  | T.Union { tag; cases; _ } -> show_case tag cases
  | _ -> None

(* A value of a casetype or a union as its tag and its body, ["tag:body"],
   which the generated variant's case shows the same. *)
and show_case : type a k.
    k T.typ -> (a, k) T.case_branch list -> (a -> string) option =
 fun tag cases ->
  match show tag with
  | None -> None
  | Some show_tag ->
      let shown =
        List.map
          (fun (T.Case_branch { cb_inner; cb_project; _ }) ->
            Option.map
              (fun show_body v ->
                Option.map
                  (fun (t, w) -> show_tag t ^ ":" ^ show_body w)
                  (cb_project v))
              (show cb_inner))
          cases
      in
      if List.exists Option.is_none shown then None
      else
        let shown = List.map Option.get shown in
        Some
          (fun v ->
            match List.find_map (fun f -> f v) shown with
            | Some s -> s
            | None -> "no case")

(* {1 What the generator handles}

   Written from its documentation rather than from its code: a fixed-size,
   parameter-free record of named, action-free fields, each an integer of up to
   64 bits, a float, a [uint], a bitfield or a constant-size byte array, under
   closed or open enums and refinements over integer expressions, and a byte
   array without a constraint. *)

let rec expr_ok : type a. a T.expr -> bool = function
  | T.Int _ | T.Bool _ | T.Ref (T.I, _) | T.Sizeof _ | T.Sizeof_this -> true
  | T.Int64 _ | T.Ref (T.I64, _) -> true
  | T.Land64 (a, b) -> expr_ok a && expr_ok b
  | T.Lsr64 (a, b) -> expr_ok a && expr_ok b
  | T.Add (a, b)
  | T.Sub (a, b)
  | T.Mul (a, b)
  | T.Div (a, b)
  | T.Mod (a, b)
  | T.Land (a, b)
  | T.Lor (a, b)
  | T.Lxor (a, b)
  | T.Lsl (a, b)
  | T.Lsr (a, b) ->
      expr_ok a && expr_ok b
  | T.Lnot a -> expr_ok a
  | T.Eq (a, b) -> expr_ok a && expr_ok b
  | T.Ne (a, b) -> expr_ok a && expr_ok b
  | T.Lt (a, b) -> expr_ok a && expr_ok b
  | T.Le (a, b) -> expr_ok a && expr_ok b
  | T.Gt (a, b) -> expr_ok a && expr_ok b
  | T.Ge (a, b) -> expr_ok a && expr_ok b
  | T.And (a, b) | T.Or (a, b) -> expr_ok a && expr_ok b
  | T.Not a -> expr_ok a
  | T.Cast (_, a) -> expr_ok a
  | T.If_then_else (c, a, b) -> expr_ok c && expr_ok a && expr_ok b
  | _ -> false

let wide = Sys.int_size > 32

let rec integer : type a. a T.typ -> bool = function
  | T.Uint8 | T.Int8 | T.Uint16 _ | T.Int16 _ -> true
  | T.Uint32 _ | T.Int32 _ -> wide
  | T.Uint64 _ | T.Int64 _ | T.Float32 _ | T.Float64 _ -> wide
  | T.Uint_var { size = T.Int _; _ } -> wide
  | T.Where { cond; inner } -> expr_ok cond && integer inner
  | T.Enum { base; _ } -> integer base
  | T.Map { inner; _ } -> integer inner
  | T.Optional_or { present; inner; _ } -> expr_ok present && integer inner
  | _ -> false

let field_ok (T.Field f) =
  Option.is_some f.field_name
  && Option.is_none f.action
  && Option.fold ~none:true ~some:expr_ok f.constraint_
  &&
  match f.field_typ with
  | T.Bits { base = T.U32 _; _ } -> wide
  | T.Bits _ -> true
  | T.Byte_array { size = T.Int n } | T.Byte_array_where { size = T.Int n; _ }
    ->
      n >= 0 && Option.is_none f.constraint_
  | t -> integer t

let specialisable c =
  let s = Gen.to_struct c in
  s.params = []
  && Option.fold ~none:true ~some:expr_ok s.where
  && List.for_all field_ok s.fields
  && Option.is_some (Wire.Codec.fixed_size c)

(* A refusal is expected of a codec outside that set, and of one whose field
   names would spell the same OCaml name twice. *)
let find sub s =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then None
    else if String.equal (String.sub s i n) sub then Some i
    else go (i + 1)
  in
  go 0

let name_clash msg = Option.is_some (find " define" msg)

(* {1 The codecs} *)

(* The flat records of a sample this long that are in the generator's scope
   join the EverParse backend's codecs: a sample of [Diff_codecs.sample_count]
   holds almost none, and they are the records the generator specialises
   whole, adversarial field names included.
   Generating OCaml costs nothing like a run of EverParse. *)
let flat_count = 4096

(* A record holding two leaves that embed the same sub-codec does not project
   to 3D, so it is out of the EverParse backend's scope too. *)
let specialisable_packed (Fuzz_gen.Pack g) = specialisable (Fuzz_gen.codec g)

(* The EverParse backend's scope, less its refusal of field names the FFI
   pipeline spells alike: the generator names fields its own way and refuses
   its own clashes, so a codec the visitor alone refuses ([restrict] and
   [restrict_]) is still compared here. *)
let in_scope p =
  match Diff_codecs.scope_exclusion p with
  | None | Some Name_clash -> true
  | Some _ -> false
  | exception Invalid_argument _ -> false

let sampled = List.filter (fun (_, p) -> in_scope p) Diff_codecs.candidates

(* The shapes of {!Fuzz_gen.registry} the generators cover that no sample
   draws, by their labels there: each family joins as the generators come to
   cover it, so that the registry's own streams drive the comparison. *)
let registry_shapes =
  [
    "expr_ops";
    "sizeof";
    "uint64";
    "uint64be";
    "uint64(endian_edges)";
    "uint64be(endian_edges)";
    "int64";
    "int64be";
    "int64(endian_edges)";
    "int64be(endian_edges)";
    "float32";
    "float32be";
    "float64";
    "float64be";
    "self_int64";
    "finite_float64";
    "nan_float64";
    "uint_var(1,little)";
    "uint_var(2,little)";
    "uint_var(3,little)";
    "uint_var(3,big)";
    "uint_var(5,little)";
    "uint_var(5,big)";
    "uint_var(7,little)";
    "uint_var(7,big)";
    "uint_var(3,little_edges)";
    "uint_var(3,big_edges)";
    "uint_var(7,little_edges)";
    "uint_var(7,big_edges)";
    "all_bytes";
    "all_zeros";
    "zeroterm";
    "zeroterm_at_most(1)";
    "zeroterm_at_most(8)";
    "optional_dyn_after_span";
    "nested(8,zeroterm_at_most8)";
    "subcodec_ztonly(zeroterm)";
    "bit(uint8)";
    "bit(uint16)";
    "bit(uint16be)";
    "bit(int8)";
    "bit(int16)";
    "bit(int16be)";
    "map(uint8)";
    "variants";
    "variants_u16be";
    "lookup";
    "optional_or(uint8)";
    "optional_or(false)";
    "optional_or_dynamic";
    "array(0,uint8)";
    "array(3,uint16be)";
    "array_seq(3,uint16be)";
    "array_seq(0,uint8)";
    "array(2,record)";
    "array(3,bounded_u8)";
    "array(2,enum_u16be)";
    "repeat(6,enum)";
    "repeat(0,uint8)";
    "repeat(8,uint8)";
    "repeat(7,uint16be)";
    "repeat_seq(8,uint8)";
    "repeat_seq(7,uint16be)";
    "subcodec_var(repeat)";
    "byte_array_where(4)";
    "nested(4,byte_array_where4)";
    "union_after_span";
    "union_sized";
    "casetype_sized";
    "union_literal";
    "casetype_u8";
    "casetype_u16be_default";
    "casetype_literal";
    "casetype_enum_tag";
    "casetype_lookup_tag";
    "casetype_u64_tag";
    "casetype_keyword_tag";
    "action";
    "action_on_act";
  ]

let registry =
  List.filter
    (fun (label, _) -> List.mem label registry_shapes)
    Fuzz_gen.registry

let codecs =
  sampled
  @ List.filter (fun (_, p) -> in_scope p && specialisable_packed p) registry
  @ List.filter
      (fun (label, p) ->
        (not (List.mem_assoc label sampled))
        && in_scope p && specialisable_packed p)
      (Fuzz_gen.flat_records ~seed:Diff_codecs.sample_seed ~count:flat_count)

(* {1 The comparison} *)

(* An error answered as a value, raised to stop where it is answered, so a
   decoder and a reader that raises it compare the same. *)
exception Refused of Wire.Error.t

let ok = function Ok v -> v | Error e -> raise (Refused e)

let outcome f =
  match f () with
  | s -> "ok " ^ s
  | exception Refused e -> Fmt.str "parse error %a" Wire.Error.pp e
  | exception Invalid_argument m -> "invalid " ^ m

(* The decoder's reader of a field, its value shown. *)
let reference codec name =
  let k typ read =
    match show typ with
    | Some show -> fun buf off -> show (ok (read buf off))
    | None ->
        Fmt.failwith "diff: field %s has a type the backend cannot show" name
  in
  match Gen.with_field_reader codec name { k } with
  | Some read -> read
  | None -> Fmt.failwith "diff: the codec has no field %s" name

(* The output parameters of [c], named by {!Diff_codecs.param_output}, and what
   [Param.get] reads of each once [c] has decoded a frame it accepts. *)
let param_outputs c =
  let params =
    List.filter_map
      (fun (p : T.param) ->
        let (T.Pack_typ typ) = p.param_typ in
        let param = Wire.Param.output p.param_name typ in
        if p.mutable_ then
          Some
            ( Diff_codecs.param_output p.param_name,
              fun env -> Eval.int_of_exn typ (Wire.Param.get env param) )
        else None)
      (Gen.to_struct c).params
  in
  let read b =
    if params = [] then []
    else begin
      let env = Wire.Codec.env c in
      ignore (ok (Wire.Codec.decode ~env c b ~off:0));
      List.map (fun (n, get) -> (n, get env)) params
    end
  in
  (List.map fst params, read)

let same label what expected got =
  if not (String.equal expected got) then
    Alcobar.failf "%s: %s: Wire.Codec %s, but the generated code %s" label what
      expected got

(* One codec and its generated module, with the codec's reader of each field
   staged once. *)
type case = {
  label : string;
  m : t;
  refs : (string * (bytes -> int -> string)) list;
}

(* [validate] then the accessors, and [check] at [off], against [View.check]
   and each field's reader there. *)
let views_at case c ~what m buf off =
  let expected =
    outcome (fun () ->
        ok (view_check c buf ~off);
        String.concat ","
          (List.map (fun name -> List.assoc name case.refs buf off) m.reads))
  in
  (* The generated [validate] raises at a negative offset, where its [check]
     and [View.check] answer an error. *)
  if off >= 0 then
    same case.label
      (what "validate then each view read")
      expected
      (outcome (fun () -> String.concat "," (ok (m.view buf off))));
  let checked =
    outcome (fun () ->
        match m.checked buf off with
        | true, reads -> String.concat "," reads
        | false, _ ->
            ok (view_check c buf ~off);
            "")
  in
  same case.label (what "check then each read") expected checked

(* Decode, validate and the accessors at [off]. *)
let reads_at case (Fuzz_gen.Pack g) buf off =
  let c = Fuzz_gen.codec g in
  let decoded =
    outcome (fun () ->
        Wire.Codec.to_string c (ok (Wire.Codec.decode c buf ~off)))
  in
  let validated =
    outcome (fun () ->
        ok (view_check c buf ~off);
        "")
  in
  let m = case.m in
  let what w = Fmt.str "%s at offset %d" w off in
  same case.label (what "decode") decoded
    (outcome (fun () -> ok (m.decode buf off)));
  if off >= 0 then
    same case.label (what "validate") validated
      (outcome (fun () ->
           ok (m.validate buf off);
           ""));
  views_at case c ~what m buf off

(* The record [buf] holds at [off], when it decodes, encoded into buffers
   around it, too short, and at an offset out of range. *)
let encodes_at case (Fuzz_gen.Pack g) buf off =
  let c = Fuzz_gen.codec g in
  let size = Wire.Codec.min_size c in
  match Wire.Codec.decode c buf ~off with
  | Error _ | (exception Invalid_argument _) -> ()
  | Ok v ->
      let canonical = Wire.Codec.to_string c v in
      let into (len, off) =
        let run f =
          outcome (fun () ->
              let out = Bytes.make (max 0 len) '\xaa' in
              f out off;
              Bytes.to_string out)
        in
        let expected = run (fun out off -> Wire.Codec.encode c v out ~off) in
        same case.label
          (Fmt.str "encode into %d bytes at offset %d" len off)
          expected
          (run (case.m.encode canonical))
      in
      List.iter into
        [
          (size, 0);
          (Bytes.length buf, off);
          (size + 2, 1);
          (size - 1, 0);
          (size, -1);
        ]

(* [check] at offset 0 and each accessor, against [View.check] and each field's
   reader there. *)
let valid case (Fuzz_gen.Pack g) buf =
  let c = Fuzz_gen.codec g in
  let expected =
    outcome (fun () ->
        ok (view_check c buf ~off:0);
        String.concat ","
          (List.map (fun name -> List.assoc name case.refs buf 0) case.m.reads))
  in
  same case.label "check at 0 then each read" expected
    (outcome (fun () -> String.concat "," (ok (case.m.valid buf))))

let check label (Fuzz_gen.Pack g as codec) m =
  let c = Fuzz_gen.codec g in
  let size = Wire.Codec.min_size c in
  let refs =
    List.sort_uniq compare m.reads |> List.map (fun n -> (n, reference c n))
  in
  let case = { label; m; refs } in
  fun buf ->
    let n = Bytes.length buf in
    List.iter
      (fun off ->
        reads_at case codec buf off;
        encodes_at case codec buf off)
      (List.sort_uniq compare [ 0; 1; -1; n - size; n - size + 1 ]);
    valid case codec buf

let pp ppf m = Fmt.pf ppf "@[<h>%a@]" Fmt.(list ~sep:sp string) m.reads

(* {1 Refusals} *)

let reason msg =
  (* "Wire_ocaml: cannot specialise codec: field f1: its type, UINT64" reads as
     "its type, UINT64". *)
  let after sep s =
    match find sep s with
    | Some i ->
        let j = i + String.length sep in
        String.sub s j (String.length s - j)
    | None -> s
  in
  let r = after "cannot specialise codec: " msg in
  if String.starts_with ~prefix:"field " r then after ": " r else r

let report name refused =
  let sampled_refused, flat =
    List.partition (fun (label, _, _) -> List.mem_assoc label sampled) refused
  in
  let total = List.length sampled and n = List.length sampled_refused in
  let tally =
    List.fold_left
      (fun acc (_, _, msg) ->
        let k = reason msg in
        let c = Option.value ~default:0 (List.assoc_opt k acc) in
        (k, c + 1) :: List.remove_assoc k acc)
      [] sampled_refused
  in
  Fmt.epr
    "%s: %d of the %d sampled codecs have a fixed record's members, %d not \
     (%d%%)@."
    name (total - n) total n
    (if total = 0 then 0 else 100 * n / total);
  List.iter (fun (k, c) -> Fmt.epr "%s:   %d %s@." name c k) (List.rev tally);
  let extra = List.length codecs - total in
  Fmt.epr "%s: %d of the %d flat records in scope of %d samples specialised@."
    name
    (extra - List.length flat)
    extra flat_count;
  let unexpected =
    List.filter
      (fun (_, Fuzz_gen.Pack g, msg) ->
        specialisable (Fuzz_gen.codec g) && not (name_clash msg))
      refused
  in
  List.iter
    (fun (label, _, msg) ->
      Fmt.epr
        "%s: FATAL %s is in the generator's documented scope but was refused: \
         %s@."
        name label msg)
    unexpected;
  unexpected = []

(* {1 Scanners}

   A scanner hands out scalars from a bounded frame rather than a record from
   an offset, so it is compared on snapshots: the outputs the reference can
   state, or [None] for a frame the codec rejects. *)

type scan_ops = {
  scan_name : string;
  scan_fields : string list;
  scan : bytes -> int -> int -> (string * int) list option;
  scan_batch :
    (bytes -> int -> int -> int -> (string * int) list option list option)
    option;
  scan_index :
    (bytes -> int array -> int array -> (string * int) list option list) option;
  scan_back :
    (bytes -> (string * int) list option list * Wire.Error.t option) option;
  scan_reduce :
    (int option -> bytes -> (string, Wire.Error.t * string) result) option;
}

(* {2 Reductions}

   A scanner module also declares a reduction of its codec, made of random
   expressions over the integer fields at the top of the codec, [previous]
   among them, the same for a codec wherever it is built. The reduction the
   module computes is compared with [View.reduce] and with a reference that
   evaluates the expressions on the fields each record decodes to, a
   [previous] on the fields of the record before. *)

type leaf =
  | I of [ `Sum | `Min | `Max ] * int T.expr
  | B of [ `Count | `Any | `All ] * bool T.expr

type tree = Leaf of leaf | Pair of tree * tree
type reduction = R : 'a Wire.Reduce.t * ('a -> string) -> reduction

let rec reduction_of = function
  | Leaf (I (k, e)) ->
      let r =
        match k with
        | `Sum -> Wire.Reduce.sum e
        | `Min -> Wire.Reduce.min e
        | `Max -> Wire.Reduce.max e
      in
      R (r, string_of_int)
  | Leaf (B (k, e)) ->
      let r =
        match k with
        | `Count -> R (Wire.Reduce.count e, string_of_int)
        | `Any -> R (Wire.Reduce.any e, string_of_bool)
        | `All -> R (Wire.Reduce.all e, string_of_bool)
      in
      r
  | Pair (a, b) ->
      let (R (a, sa)) = reduction_of a in
      let (R (b, sb)) = reduction_of b in
      R (Wire.Reduce.pair a b, fun (x, y) -> "(" ^ sa x ^ ", " ^ sb y ^ ")")

(* The source of the function that shows the value of [t], as
   {!reduction_of} shows it. *)
let rec show_reduction = function
  | Leaf (I _) | Leaf (B (`Count, _)) -> "string_of_int"
  | Leaf (B _) -> "string_of_bool"
  | Pair (a, b) ->
      Fmt.str "(fun (x, y) -> \"(\" ^ %s x ^ \", \" ^ %s y ^ \")\")"
        (show_reduction a) (show_reduction b)

(* An integer field, as a sampled codec's reference reads it. *)
let rec is_int : type a. a T.typ -> bool = function
  | T.Uint8 | T.Int8 | T.Uint16 _ | T.Int16 _ | T.Uint32 _ | T.Int32 _
  | T.Bits _ ->
      true
  | T.Where { inner; _ } -> is_int inner
  | T.Enum { base; _ } -> is_int base
  | _ -> false

(* The integer fields at the top of [c] a reduction reads, but a map, whose
   value on the wire its decoded value does not give back to the reference. *)
let reducible c =
  let s = Gen.to_struct c in
  let ints =
    List.filter_map
      (fun (T.Field f) -> if is_int f.field_typ then f.field_name else None)
      s.fields
  in
  List.filter
    (fun n -> List.mem n ints)
    (List.map fst (Wire.Private.Reduce.fields s))

(* A random reduction over [fields], from [rnd]. *)
let random_tree rnd fields =
  let int n = Random.State.int rnd n in
  let field () = T.Ref (T.I, List.nth fields (int (List.length fields))) in
  let rec iexpr ~lag d : int T.expr =
    if d = 0 then
      match int 4 with
      | 0 -> T.Int (int 300)
      | 1 when lag -> T.Previous (T.Int (int 256), field ())
      | _ -> field ()
    else
      let sub () = iexpr ~lag (d - 1) in
      match int 12 with
      | 0 -> T.Add (sub (), sub ())
      | 1 -> T.Sub (sub (), sub ())
      | 2 -> T.Mul (sub (), T.Int (int 9))
      | 3 -> T.Land (sub (), T.Int (int 256))
      | 4 -> T.Lor (sub (), sub ())
      | 5 -> T.Lxor (sub (), sub ())
      | 6 -> T.Lsr (sub (), T.Int (int 8))
      | 7 -> T.Lsl (sub (), T.Int (int 4))
      | 8 -> T.Div (sub (), sub ())
      | 9 -> T.Cast (`U8, sub ())
      | 10 -> T.If_then_else (bexpr ~lag (d - 1), sub (), sub ())
      | _ when lag -> T.Previous (T.Int (int 256), iexpr ~lag:false (d - 1))
      | _ -> sub ()
  and bexpr ~lag d : bool T.expr =
    let i () = iexpr ~lag (max 0 d) in
    match int (if d = 0 then 6 else 9) with
    | 0 -> T.Eq (i (), i ())
    | 1 -> T.Ne (i (), i ())
    | 2 -> T.Lt (i (), i ())
    | 3 -> T.Le (i (), i ())
    | 4 -> T.Gt (i (), i ())
    | 5 -> T.Ge (i (), i ())
    | 6 -> T.And (bexpr ~lag (d - 1), bexpr ~lag (d - 1))
    | 7 -> T.Or (bexpr ~lag (d - 1), bexpr ~lag (d - 1))
    | _ -> T.Not (bexpr ~lag (d - 1))
  in
  let leaf () =
    let d = int 3 in
    match int 6 with
    | 0 -> Leaf (I (`Sum, iexpr ~lag:true d))
    | 1 -> Leaf (I (`Min, iexpr ~lag:true d))
    | 2 -> Leaf (I (`Max, iexpr ~lag:true d))
    | 3 -> Leaf (B (`Count, bexpr ~lag:true d))
    | 4 -> Leaf (B (`Any, bexpr ~lag:true d))
    | _ -> Leaf (B (`All, bexpr ~lag:true d))
  in
  match int 3 with
  | 0 -> leaf ()
  | 1 -> Pair (leaf (), leaf ())
  | _ -> Pair (leaf (), Pair (leaf (), leaf ()))

let rec checked c = function
  | Leaf l -> (
      let (R (r, _)) = reduction_of (Leaf l) in
      match Wire.View.reduce c r Bytes.empty with
      | _ -> true
      | exception Invalid_argument _ -> false)
  | Pair (a, b) -> checked c a && checked c b

(* The reduction of [c], or [None] for a codec with no field it reads: the
   first random one {!Wire.View.reduce} takes, from a seed of [c]'s name. *)
let reduction c =
  match reducible c with
  | [] -> None
  | fields ->
      let rnd = Random.State.make [| Hashtbl.hash (Wire.Codec.name c); 640 |] in
      let rec go n =
        if n = 0 then None
        else
          let t = random_tree rnd fields in
          if checked c t then Some t else go (n - 1)
      in
      go 50

(* The reference: [e] over the record whose field [n] is [get n], the
   record before [before], [None] for the first. *)
let rec ref_int ~get ~before (e : int T.expr) =
  let r = ref_int ~get ~before in
  match e with
  | T.Int n -> n
  | T.Ref (T.I, n) -> get n
  | T.Add (a, b) -> r a + r b
  | T.Sub (a, b) -> r a - r b
  | T.Mul (a, b) -> r a * r b
  | T.Div (a, b) -> ( match r b with 0 -> 0 | d -> r a / d)
  | T.Mod (a, b) -> ( match r b with 0 -> 0 | d -> r a mod d)
  | T.Land (a, b) -> r a land r b
  | T.Lor (a, b) -> r a lor r b
  | T.Lxor (a, b) -> r a lxor r b
  | T.Lsl (a, b) -> r a lsl r b
  | T.Lsr (a, b) -> r a lsr r b
  | T.Cast (`U8, a) -> r a land 0xFF
  | T.Cast (`U16, a) -> r a land 0xFFFF
  | T.Cast (`U32, a) -> r a land 0xFFFF_FFFF
  | T.Cast (`U64, a) -> r a
  | T.If_then_else (c, a, b) -> if ref_bool ~get ~before c then r a else r b
  | T.Previous (first, a) -> (
      match before with
      | None -> ref_int ~get:(fun _ -> assert false) ~before:None first
      | Some get -> ref_int ~get ~before:None a)
  | _ -> Fmt.invalid_arg "reference: %a" T.pp_expr e

and ref_bool ~get ~before (e : bool T.expr) =
  let i = ref_int ~get ~before and b = ref_bool ~get ~before in
  match e with
  | T.Bool v -> v
  | T.Eq (x, y) -> (
      match (Wire.Private.Reduce.as_int x, Wire.Private.Reduce.as_int y) with
      | Some x, Some y -> i x = i y
      | _ -> (
          match
            (Wire.Private.Reduce.as_bool x, Wire.Private.Reduce.as_bool y)
          with
          | Some x, Some y -> b x = b y
          | _ -> assert false))
  | T.Ne (x, y) -> not (ref_bool ~get ~before (T.Eq (x, y)))
  | T.Lt (x, y) -> ord ~get ~before x y < 0
  | T.Le (x, y) -> ord ~get ~before x y <= 0
  | T.Gt (x, y) -> ord ~get ~before x y > 0
  | T.Ge (x, y) -> ord ~get ~before x y >= 0
  | T.And (x, y) -> b x && b y
  | T.Or (x, y) -> b x || b y
  | T.Not x -> not (b x)
  | T.Ref _ -> .

and ord : type a. get:_ -> before:_ -> a T.expr -> a T.expr -> int =
 fun ~get ~before x y ->
  match (Wire.Private.Reduce.as_int x, Wire.Private.Reduce.as_int y) with
  | Some x, Some y -> compare (ref_int ~get ~before x) (ref_int ~get ~before y)
  | _ -> assert false

type acc = Int of int | Bool of bool | Both of acc * acc

let rec ref_init = function
  | Leaf (I (`Sum, _)) | Leaf (B (`Count, _)) -> Int 0
  | Leaf (I (`Min, _)) -> Int max_int
  | Leaf (I (`Max, _)) -> Int min_int
  | Leaf (B (`Any, _)) -> Bool false
  | Leaf (B (`All, _)) -> Bool true
  | Pair (a, b) -> Both (ref_init a, ref_init b)

let rec ref_step ~get ~before t acc =
  match (t, acc) with
  | Leaf (I (`Sum, e)), Int a -> Int (a + ref_int ~get ~before e)
  | Leaf (I (`Min, e)), Int a -> Int (min a (ref_int ~get ~before e))
  | Leaf (I (`Max, e)), Int a -> Int (max a (ref_int ~get ~before e))
  | Leaf (B (`Count, e)), Int a ->
      Int (if ref_bool ~get ~before e then a + 1 else a)
  | Leaf (B (`Any, e)), Bool a -> Bool (a || ref_bool ~get ~before e)
  | Leaf (B (`All, e)), Bool a -> Bool (a && ref_bool ~get ~before e)
  | Pair (a, b), Both (x, y) ->
      Both (ref_step ~get ~before a x, ref_step ~get ~before b y)
  | _ -> assert false

let rec show_acc = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | Both (a, b) -> "(" ^ show_acc a ^ ", " ^ show_acc b ^ ")"

type reference =
  | Reference : {
      label : string;
      codec : 'a Wire.Codec.t;
      known : string list option;
      project : bytes -> 'a -> (string * int) list;
      inputs : bytes -> bytes list;
    }
      -> reference

let of_scan_case (Diff_codecs.Scan c) =
  Reference
    {
      label = c.label;
      codec = c.codec;
      known = None;
      project = (fun _ v -> c.project v);
      inputs = c.inputs;
    }

(* The [int] a fold's output of a 64-bit integer, a float or a [uint] is
   compared as: the low bits of the field's, as [Int64.to_int] keeps them. *)
let rec num_int : type a. a T.typ -> (a -> int) option = function
  | T.Uint64 _ -> Some (fun v -> Int64.to_int (Wire.UInt64.to_int64 v))
  | T.Int64 _ -> Some Int64.to_int
  | T.Float32 _ ->
      Some (fun v -> Int32.to_int (Wire.Float32.to_bits v) land 0xFFFF_FFFF)
  | T.Float64 _ -> Some (fun v -> Int64.to_int (Int64.bits_of_float v))
  | T.Uint_var { size = T.Int _; _ } -> Some UInt63.to_int
  | T.Where { inner; _ } -> num_int inner
  | T.Enum { base; _ } -> num_int base
  | _ -> None

(* A sampled codec's reference: its top-level integer fields, each read by
   the decoder's reader. *)
let of_sampled label (Fuzz_gen.Pack g) =
  let c = Fuzz_gen.codec g in
  let fields =
    List.filter_map
      (fun (T.Field f) ->
        (* Only an integer field is read: the codec stages no reader of a
           field that takes the rest of its bytes. *)
        let read = is_int f.field_typ || Option.is_some (num_int f.field_typ) in
        Option.bind
          (if read then f.field_name else None)
          (fun name ->
            Option.join
              (Gen.with_field_reader c name
                 {
                   k =
                     (fun typ read ->
                       if is_int typ then
                         Some
                           ( Names.ocaml_label name,
                             fun b -> Eval.int_of_exn typ (ok (read b 0)) )
                       else
                         Option.map
                           (fun bits ->
                             ( Names.ocaml_label name,
                               fun b -> bits (ok (read b 0)) ))
                           (num_int typ));
                 })))
      (Gen.to_struct c).fields
  in
  let params, read_params = param_outputs c in
  Reference
    {
      label;
      codec = c;
      known = Some (List.map fst fields @ params);
      project =
        (fun b _ ->
          List.map (fun (n, read) -> (n, read b)) fields @ read_params b);
      inputs = (fun b -> [ b ]);
    }

let scan_frame buf off len =
  let n = Bytes.length buf in
  if off < 0 || len < 0 || off > n || len > n - off then None
  else Some (Bytes.sub buf off len)

type values = {
  decode : bytes -> int -> (string, Wire.Error.t) result;
  validate : bytes -> int -> (unit, Wire.Error.t) result;
}

let pp_result pp_ok =
  Fmt.result ~ok:pp_ok ~error:(fun ppf e ->
      Fmt.pf ppf "error %a" Wire.Error.pp e)

(* The value of a frame as the codec decodes it, written back by its
   encoder, or its error. *)
let codec_value codec frame =
  match Wire.Codec.decode codec frame ~off:0 with
  | Error e -> Error e
  | Ok x ->
      (* [Codec.size] takes no size a field gives a region, so the
         codec's record is measured where it encoded it. *)
      let out = Bytes.make (Bytes.length frame) '\000' in
      Wire.Codec.encode codec x out ~off:0;
      Result.map
        (fun n -> Bytes.sub_string out 0 n)
        (Wire.Codec.size_at codec out ~off:0)

let same_result ok a b = Result.equal ~ok ~error:Wire.Error.equal a b

(* The module's record of a frame against the codec's: the same bytes written
   back, or the same error. The codec cannot encode a record whose region a
   field sizes ([Codec.size] asks for an env): the module's bytes
   must then decode with the codec, to as many bytes as the frame's. *)
let check_decoded ~name codec frame got =
  match (codec_value codec frame, got) with
  | exception Invalid_argument _ -> (
      match got with
      | Error _ ->
          Alcobar.failf "%s: the module refuses %S" name (Bytes.to_string frame)
      | Ok s ->
          if
            Wire.Codec.size_at codec frame ~off:0 <> Ok (String.length s)
            || Result.is_error
                 (Wire.Codec.decode codec (Bytes.of_string s) ~off:0)
          then
            Alcobar.failf "%s: on %S the module writes back %S" name
              (Bytes.to_string frame) s)
  | want, got ->
      (* A value the codec's own maps cannot tell apart, as a default case
         whose value drops its tag, is written back as the codec writes it:
         the module's bytes must then read as that value. *)
      let same_value =
        match (want, got) with
        | Ok w, Ok g -> (
            match codec_value codec (Bytes.of_string g) with
            | Ok w' -> String.equal w w'
            | Error _ | (exception Invalid_argument _) -> false)
        | _ -> false
      in
      if not (same_result String.equal want got || same_value) then
        Alcobar.failf "%s: on %S the codec decodes %a, the module %a" name
          (Bytes.to_string frame)
          (pp_result Fmt.Dump.string)
          want
          (pp_result Fmt.Dump.string)
          got

(* The values of a module on a frame's bytes alone, against the codec's:
   [decode] gives the record the codec gives, written back by the module's
   encoder in the bytes it measures, or the codec's error; [validate] agrees
   with the codec's. *)
let check_values ~name codec v frame =
  check_decoded ~name codec frame (v.decode frame 0);
  let want = view_check codec frame ~off:0 and got = v.validate frame 0 in
  if not (same_result (fun () () -> true) want got) then
    Alcobar.failf "%s: on %S the codec validates %a, the module %a" name
      (Bytes.to_string frame) (pp_result Fmt.nop) want (pp_result Fmt.nop) got

let values_scan ~name ~codec ~fields ~full v =
  let scan buf off len =
    Option.iter (check_values ~name codec v) (scan_frame buf off len);
    full buf off len
  in
  {
    scan_name = name;
    scan_fields = fields;
    scan;
    scan_batch = None;
    scan_index = None;
    scan_back = None;
    scan_reduce = None;
  }

(* The views, checked on each frame against [View.check] on the frame's
   bytes alone and against the outputs of the module's fold, each of which the
   views hand out too. *)
let tail_outputs = Diff_codecs.tail_outputs

let view_scan (type r) ~name ~(codec : r Wire.Codec.t) ~fields ~full view =
  let scan buf off len =
    let got = view buf off len in
    let accepted =
      match scan_frame buf off len with
      | None -> false
      | Some frame -> Result.is_ok (Wire.View.check codec frame ~off:0)
    in
    if accepted <> Option.is_some got then
      Alcobar.failf "%s: View.check %s the frame, the generated check %s" name
        (if accepted then "accepts" else "rejects")
        (if accepted then "rejects" else "accepts");
    let want = full buf off len in
    let sorted = Option.map (List.sort compare) in
    let folded =
      match want with
      | None -> got
      | Some w ->
          Option.map (List.filter (fun (n, _) -> List.mem_assoc n w)) got
    in
    if sorted want <> sorted folded then
      Alcobar.failf "%s: the fold hands out %a, the views %a" name
        Fmt.(option ~none:(any "nothing") (list (pair string int)))
        want
        Fmt.(option ~none:(any "nothing") (list (pair string int)))
        folded;
    got
  in
  {
    scan_name = name;
    scan_fields = fields;
    scan;
    scan_batch = None;
    scan_index = None;
    scan_back = None;
    scan_reduce = None;
  }

let scan_same label what show a b =
  if a <> b then
    Alcobar.failf "%s: %s: Wire.Codec %s, but the generated code %s" label what
      (show a) (show b)

let show_snapshot =
  Fmt.(
    str "%a"
      (option ~none:(any "rejects")
         (list ~sep:comma (pair ~sep:(any "=") string int))))

let expected (Reference r) b =
  match Wire.Codec.decode r.codec b ~off:0 with
  | Error _ -> None
  | Ok v -> Some (r.project b v)

(* The outputs of [fields] a reference states, absent ones as 0. *)
let snapshot (Reference r) fields =
  let fields =
    match r.known with
    | None -> fields
    | Some known -> List.filter (fun n -> List.mem n known) fields
  in
  Option.map (fun pairs ->
      List.map
        (fun n -> (n, Option.value ~default:0 (List.assoc_opt n pairs)))
        fields)

let restrict (Reference r) fields got =
  match r.known with
  | None -> got
  | Some known ->
      Option.map
        (List.filter (fun (n, _) -> List.mem n known && List.mem n fields))
        got

(* The visitor members a reference states, each with the value its C member
   holds: the field's low [bits] bits, so a signed field reads as its two's
   complement there, and an absent one as 0. *)
let visitor_snapshot (Reference r) fields pairs =
  let fields =
    match r.known with
    | None -> fields
    | Some known -> List.filter (fun (n, _) -> List.mem n known) fields
  in
  List.map
    (fun (n, bits) ->
      let v = Option.value ~default:0 (List.assoc_opt n pairs) in
      (n, if bits >= Sys.int_size - 1 then v else v land ((1 lsl bits) - 1)))
    fields

let scan_oracle (Reference r as ref_) oracle bounded value buf off len =
  Option.iter
    (fun (o : Diff_codecs.c_oracle) ->
      let consumed =
        match (bounded, value) with
        | Some b, Some _ -> (
            match Wire.Codec.size_at r.codec b ~off:0 with
            | Ok n -> n
            | Error _ -> -1)
        | _ -> -1
      in
      let end_, members = o.scan buf off len in
      scan_same r.label "EverParse C acceptance and consumed prefix"
        string_of_int consumed end_;
      let standalone_end, params = o.standalone buf off len in
      scan_same r.label "EverParse C standalone acceptance and consumed prefix"
        string_of_int consumed standalone_end;
      let same what fields pairs got =
        scan_same r.label what
          (fun l -> show_snapshot (Some l))
          (visitor_snapshot ref_ fields pairs)
          (visitor_snapshot ref_ fields got)
      in
      Option.iter
        (fun pairs ->
          same "EverParse C visitor scalars and output parameters" o.fields
            pairs members;
          same "EverParse C standalone output parameters"
            (List.filter (fun (n, _) -> List.mem_assoc n params) o.fields)
            pairs params)
        value)
    oracle

(* [View.iter] of no field calls [invalid] once for each record [values]
   refuses, as [View.fold] does. *)
let iter_refuses (Reference r) what values iter =
  let refused = ref 0 in
  (match iter ~invalid:(fun () -> incr refused) with
  | Ok () -> ()
  | Error e ->
      Alcobar.failf "%s: View.iter %s: %a, View.fold goes on" r.label what
        Wire.Error.pp e);
  let want = List.length (List.filter Option.is_none values) in
  if !refused <> want then
    Alcobar.failf "%s: View.iter %s refuses %d records, View.fold %d" r.label
      what !refused want

let scan_batches ?strides (Reference r as ref_) oracle backends buf off len =
  let bounded = scan_frame buf off len in
  let strides =
    match (strides, bounded) with
    | Some strides, _ -> strides
    | None, None -> [ 1 ]
    | None, Some _ ->
        List.sort_uniq compare
          [ 0; -1; max_int; max 1 len; max 1 (len / 2); len + 1 ]
  in
  List.iter
    (fun stride ->
      let frames =
        if stride <= 0 then None
        else
          Option.map
            (fun b ->
              List.init
                (Bytes.length b / stride)
                (fun i ->
                  let frame = Bytes.sub b (i * stride) stride in
                  let value = expected ref_ frame in
                  scan_oracle ref_ oracle (Some frame) value buf
                    (off + (i * stride))
                    stride;
                  value))
            bounded
      in
      (match (bounded, frames) with
      | Some b, Some values ->
          iter_refuses ref_ "over slots" values (fun ~invalid ->
              Wire.View.iter ~stride ~invalid r.codec Wire.Codec.[] b ~f:())
      | _ -> ());
      List.iter
        (fun backend ->
          Option.iter
            (fun batch ->
              let want =
                Option.map (List.map (snapshot ref_ backend.scan_fields)) frames
              in
              let got =
                Option.map
                  (List.map (restrict ref_ backend.scan_fields))
                  (batch buf off len stride)
              in
              if want <> got then
                Alcobar.failf "%s: %s fold over slots of %d bytes diverged"
                  r.label backend.scan_name stride)
            backend.scan_batch)
        backends)
    strides

(* The fold over the index [frames] of [buf], whose bad bounds reject only
   their own frame. *)
let scan_index (Reference r as ref_) backends buf frames =
  let offs = Array.of_list (List.map fst frames)
  and lens = Array.of_list (List.map snd frames) in
  let values =
    List.map
      (fun (off, len) -> Option.bind (scan_frame buf off len) (expected ref_))
      frames
  in
  iter_refuses ref_ "over an index" values (fun ~invalid ->
      Wire.View.iter ~offs ~lens ~invalid r.codec Wire.Codec.[] buf ~f:());
  List.iter
    (fun backend ->
      Option.iter
        (fun index ->
          let want = List.map (snapshot ref_ backend.scan_fields) values in
          let got =
            List.map (restrict ref_ backend.scan_fields) (index buf offs lens)
          in
          if want <> got then
            Alcobar.failf "%s: %s fold over an index diverged" r.label
              backend.scan_name)
        backend.scan_index)
    backends

(* The fold over records of constant size back to back from offset 0, against
   [View.fold] of no field, which counts the records it accepts and answers the
   error of the first it refuses or of the bytes after the last whole one, as
   [View.iter] does. *)
let scan_back (Reference r as ref_) backends buf =
  match Wire.Codec.fixed_size r.codec with
  | None | Some 0 -> ()
  | Some size ->
      let records, error =
        match Wire.View.fold r.codec Wire.Codec.[] buf ~init:0 ~f:succ with
        | Ok n -> (n, None)
        | Error (e, n) -> (n, Some e)
      in
      let iterated =
        Result.fold
          ~ok:(fun () -> None)
          ~error:Option.some
          (Wire.View.iter r.codec Wire.Codec.[] buf ~f:())
      in
      if not (Option.equal Wire.Error.equal error iterated) then
        Alcobar.failf "%s: back to back, View.fold %a, View.iter %a" r.label
          Fmt.(option ~none:(any "accepts") Wire.Error.pp)
          error
          Fmt.(option ~none:(any "accepts") Wire.Error.pp)
          iterated;
      let values =
        List.init records (fun i ->
            expected ref_ (Bytes.sub buf (i * size) size))
      in
      List.iter
        (fun backend ->
          Option.iter
            (fun back ->
              let want = List.map (snapshot ref_ backend.scan_fields) values in
              let got, got_error = back buf in
              let got = List.map (restrict ref_ backend.scan_fields) got in
              if want <> got then
                Alcobar.failf
                  "%s: %s fold of %d records back to back diverged on %d bytes"
                  r.label backend.scan_name records (Bytes.length buf);
              if not (Option.equal Wire.Error.equal error got_error) then
                Alcobar.failf
                  "%s: %s fold back to back: Wire.Codec %a, the generated code \
                   %a"
                  r.label backend.scan_name
                  Fmt.(option ~none:(any "accepts") Wire.Error.pp)
                  error
                  Fmt.(option ~none:(any "accepts") Wire.Error.pp)
                  got_error)
            backend.scan_back)
        backends

(* The buffers of records back to back made of [b]: [b] itself, then, when
   one of its records is accepted, runs of that record, shorter than an
   unrolled iteration and longer, with one of its refused records first, in
   the middle or last, and the bytes after them none or all but one of a
   record. *)
let back_buffers (Reference r as ref_) b =
  match Wire.Codec.fixed_size r.codec with
  | None | Some 0 -> []
  | Some n -> (
      let records =
        List.init (Bytes.length b / n) (fun i -> Bytes.sub b (i * n) n)
      in
      let find p =
        List.find_opt (fun x -> p (Option.is_some (expected ref_ x))) records
      in
      match find Fun.id with
      | None -> [ b ]
      | Some good ->
          let bad = find not in
          let runs count =
            let at =
              None
              ::
              (if Option.is_some bad then
                 [ Some 0; Some (count / 2); Some (count - 1) ]
               else [])
            in
            List.concat_map
              (fun at ->
                List.map
                  (fun tail ->
                    Bytes.concat Bytes.empty
                      (List.init count (fun i ->
                           if at = Some i then Option.get bad else good)
                      @ [ Bytes.sub good 0 tail ]))
                  (List.sort_uniq compare [ 0; n - 1 ]))
              at
          in
          b :: List.concat_map runs [ 1; 3; 4; 5; 8; 9; 16; 17 ])

(* The frames of an index over a buffer of [n] bytes: the whole buffer, the
   bad bounds [check_scan] tries, then the buffer cut in two. *)
let index_frames n =
  [
    (0, n);
    (-1, n);
    (0, -1);
    (max_int, 1);
    (1, max_int);
    (0, n + 1);
    (0, n / 2);
    (n / 2, n - (n / 2));
    (min 1 n, n - min 1 n);
  ]

(* The codec's answer on a frame through its general path, and through
   [View.check], which must agree with [decode]. *)
let codec_agrees (Reference r) ~general bounded value =
  let slow = Option.bind bounded general in
  scan_same r.label "the general decoder" show_snapshot value slow;
  let validated =
    Option.fold ~none:false
      ~some:(fun b -> Result.is_ok (view_check r.codec b ~off:0))
      bounded
  in
  scan_same r.label "View.check" string_of_bool (Option.is_some value) validated

(* The reduction [t] of the records of [c] in [buf], back to back or in the
   slots of [stride] bytes, each read by the codec's field readers, stopped at
   the first record [View.check] refuses with the error [View.fold]
   answers. *)
let reference_reduce c t ?stride buf =
  let readers =
    List.map
      (fun n ->
        ( n,
          Option.get
            (Gen.with_field_reader c n
               { k = (fun typ read b -> Eval.int_of_exn typ (ok (read b 0))) })
        ))
      (reducible c)
  in
  let records, error =
    match
      Wire.View.fold ?stride c
        Wire.Codec.[]
        buf ~init:[]
        ~f:(fun l -> List.length l :: l)
    with
    | Ok l -> (List.length l, None)
    | Error (e, l) -> (List.length l, Some e)
    | exception Invalid_argument _ -> (0, None)
  in
  let size =
    match stride with
    | Some s -> s
    | None -> Option.value ~default:1 (Wire.Codec.fixed_size c)
  in
  let acc = ref (ref_init t) and before = ref None in
  for i = 0 to records - 1 do
    let frame = Bytes.sub buf (i * size) size in
    let values = List.map (fun (n, read) -> (n, read frame)) readers in
    let get n = List.assoc n values in
    acc := ref_step ~get ~before:!before t !acc;
    before := Some get
  done;
  match error with
  | None -> Ok (show_acc !acc)
  | Some e -> Error (e, show_acc !acc)

let scan_reduce (Reference r) backends buf =
  match (Wire.Codec.fixed_size r.codec, reduction r.codec) with
  | None, _ | Some 0, _ | _, None -> ()
  | Some size, Some t ->
      let (R (red, show)) = reduction_of t in
      let shown = function
        | Ok v -> Ok (show v)
        | Error (e, v) -> Error (e, show v)
      in
      let pp =
        Fmt.(result ~ok:string ~error:(pair ~sep:comma Wire.Error.pp string))
      in
      List.iter
        (fun stride ->
          let want = shown (Wire.View.reduce ?stride r.codec red buf) in
          let reference = reference_reduce r.codec t ?stride buf in
          if want <> reference then
            Alcobar.failf "%s: View.reduce %a, the reference %a" r.label pp want
              pp reference;
          List.iter
            (fun backend ->
              Option.iter
                (fun reduce ->
                  let got = reduce stride buf in
                  if want <> got then
                    Alcobar.failf "%s: %s reduce: View.reduce %a, the module %a"
                      r.label backend.scan_name pp want pp got)
                backend.scan_reduce)
            backends)
        [ None; Some size; Some (size + 3) ]

let check_scan ?oracle ?strides ?(expand = true) (Reference r as ref_) backends
    =
  let general =
    let c = Testing.general r.codec in
    fun b ->
      match Wire.Codec.decode c b ~off:0 with
      | Error _ -> None
      | Ok v -> Some (r.project b v)
  in
  let at buf off len =
    let original = Bytes.copy buf in
    let bounded = scan_frame buf off len in
    let value = Option.bind bounded (expected ref_) in
    codec_agrees ref_ ~general bounded value;
    scan_oracle ref_ oracle bounded value buf off len;
    List.iter
      (fun backend ->
        scan_same r.label backend.scan_name show_snapshot
          (snapshot ref_ backend.scan_fields value)
          (restrict ref_ backend.scan_fields (backend.scan buf off len)))
      backends;
    scan_batches ?strides ref_ oracle backends buf off len;
    if not (Bytes.equal original buf) then
      Alcobar.failf "%s: a read changed the input" r.label
  in
  fun raw ->
    List.iter
      (fun b ->
        let n = Bytes.length b in
        at b 0 n;
        let padded =
          Bytes.cat (Bytes.make 7 '\255') (Bytes.cat b (Bytes.make 5 '\165'))
        in
        at padded 7 n;
        at b (-1) n;
        at b 0 (-1);
        at b max_int 1;
        at b 1 max_int;
        at b 0 (n + 1);
        if n > 0 then at b 1 (n - 1);
        scan_index ref_ backends b (index_frames n);
        List.iter
          (fun b ->
            scan_back ref_ backends b;
            scan_reduce ref_ backends b)
          (back_buffers ref_ b))
      (if expand then r.inputs raw else [ raw ])

(* The fold over an index walks frames of every length and shape in a row,
   a frame with bad bounds every fifth, so that each frame of the index is
   read where the one before it took another branch. *)
let scan_corpus_index ref_ backends corpus =
  let all = Bytes.concat Bytes.empty corpus in
  let _, frames =
    List.fold_left
      (fun (off, acc) b ->
        let n = Bytes.length b in
        let acc = (off, n) :: acc in
        let acc =
          if List.length acc mod 5 = 4 then (off, Bytes.length all + 1) :: acc
          else acc
        in
        (off + n, acc))
      (0, []) corpus
  in
  scan_index ref_ backends all (List.rev frames)

let scan_corpus ?oracle (Diff_codecs.Scan c as case) backends =
  let ref_ = of_scan_case case in
  let check = check_scan ?oracle ~expand:false ref_ backends in
  let corpus = c.corpus () in
  List.iter check corpus;
  scan_corpus_index ref_ backends corpus;
  (* The batch fold recovers after a rejected frame and keeps the order of
     the accumulator. Runs of three, six and nine frames, then a partial one,
     leave every remainder for a fold that walks four frames an iteration. *)
  let frames = Hashtbl.create 16 in
  List.iter
    (fun b ->
      let n = Bytes.length b in
      if n > 0 then
        let good, bad =
          Option.value ~default:(None, None) (Hashtbl.find_opt frames n)
        in
        let accepted = Option.is_some (expected ref_ b) in
        Hashtbl.replace frames n
          (if accepted then (Some b, bad) else (good, Some b)))
    corpus;
  Hashtbl.iter
    (fun n (good, bad) ->
      Option.iter
        (fun good ->
          let bad = Option.value ~default:good bad in
          let partial = Bytes.sub good 0 (n / 2) in
          List.iter
            (fun frames ->
              let joined = Bytes.concat Bytes.empty (frames @ [ partial ]) in
              check_scan ?oracle ~strides:[ n ] ~expand:false ref_ backends
                joined)
            [
              [ good; bad; good ];
              [ good; bad; good; good; good; bad ];
              [ good; bad; good; good; bad; good; good; bad; good ];
            ])
        good)
    frames

(* {2 Sampled shapes}

   Every sampled codec, fixed or not, goes through the scanner as well. *)

(* Written from the scanner's documentation: integers up to 64 bits (on a
   64-bit host), floats, [uint]s, bitfields, byte arrays and slices of any
   size, fields that take the rest of their bytes or end at a zero byte,
   nested codecs, optional fields and sized regions, arrays and repeats of
   elements of a constant size that hold no array nor repeat, with no input
   parameter, a fold taking none, and actions on integer fields only, whose
   expressions read the integer fields before them in their own record, an
   element's its own fields only. *)
let rec elements_free : type a. a T.typ -> bool = function
  | T.Array _ | T.Repeat _ -> false
  (* An element is a run of fields at constant offsets: the bytes of a
     [byte_array_where] are a loop of their own, which no element holds. *)
  | T.Byte_array_where _ -> false
  | T.Codec { codec_struct; _ } ->
      List.for_all
        (fun (T.Field f) -> elements_free f.field_typ)
        codec_struct.fields
  | T.Where { inner; _ } -> elements_free inner
  | T.Enum { base; _ } -> elements_free base
  | _ -> true

let rec scan_typ_ok : type a. string list -> a T.typ -> bool =
 fun scope t ->
  let e : type b. b T.expr -> bool =
   fun x ->
    expr_ok x && List.for_all (fun r -> List.mem r scope) (T.collect_refs x)
  in
  match t with
  | T.Uint8 | T.Int8 | T.Uint16 _ | T.Int16 _ | T.Bits _ -> true
  | T.Uint32 _ | T.Int32 _ -> wide
  | T.Uint64 _ | T.Int64 _ | T.Float32 _ | T.Float64 _ -> wide
  | T.Uint_var { size; _ } -> wide && e size
  | T.Byte_array { size } -> e size
  | T.Byte_slice { size } -> e size
  | T.Byte_array_where { size; _ } -> e size
  | T.All_bytes | T.All_zeros | T.Zeroterm -> true
  | T.Zeroterm_at_most { size } -> e size
  | T.Where { cond; inner } -> e cond && scan_typ_ok scope inner
  | T.Enum { base; _ } -> scan_typ_ok scope base
  | T.Map { inner; _ } -> scan_typ_ok scope inner
  | T.Optional_or { present; inner; _ } -> e present && scan_typ_ok scope inner
  | T.Codec { codec_struct; _ } -> struct_ok codec_struct
  | T.Single_elem { size; elem; _ } -> e size && scan_typ_ok scope elem
  | T.Optional { present; inner } -> e present && scan_typ_ok scope inner
  | T.Unit -> true
  | T.Array { elem; _ } -> elem_ok elem
  | T.Repeat { size; elem; _ } -> e size && elem_ok elem
  | _ -> false

and elem_ok : type a. a T.typ -> bool =
 fun t ->
  match T.field_wire_size t with
  | Some n -> n > 0 && elements_free t && scan_typ_ok [] t
  | None -> false

(* A field's type: a casetype or a union whose tag is an integer and whose
   cases hold an integer, a record or nothing, a union with a default, or any
   type the scanner reads elsewhere. *)
and field_typ_ok : type a. string list -> a T.typ -> bool =
 fun scope t ->
  let body : type b. b T.typ -> bool = function
    | T.Unit -> true
    | T.Codec { codec_struct; _ } -> struct_ok codec_struct
    | b -> (is_int b || Option.is_some (num_int b)) && scan_typ_ok [] b
  in
  let bodies cases =
    List.for_all (fun (T.Case_branch { cb_inner; _ }) -> body cb_inner) cases
  in
  let tag_ok : type k. k T.typ -> bool =
   fun tag -> (is_int tag || Option.is_some (num_int tag)) && scan_typ_ok [] tag
  in
  match t with
  | T.Casetype { tag; cases; _ } -> tag_ok tag && bodies cases
  | T.Union { tag; on; cases; _ } ->
      tag_ok tag && expr_ok on
      && List.for_all (fun r -> List.mem r scope) (T.collect_refs on)
      && List.exists
           (fun (T.Case_branch { cb_tag; _ }) -> Option.is_none cb_tag)
           cases
      && bodies cases
  | t -> scan_typ_ok scope t

and struct_ok (s : T.struct_) =
  let rec fields scope = function
    | [] ->
        Option.fold ~none:true
          ~some:(fun w ->
            expr_ok w
            && List.for_all (fun r -> List.mem r scope) (T.collect_refs w))
          s.where
    | T.Field f :: rest ->
        let self = Option.to_list f.field_name in
        let leaf = is_int f.field_typ || Option.is_some (num_int f.field_typ) in
        let own = if leaf then self @ scope else scope in
        (Option.is_none f.action || leaf)
        && Option.fold ~none:true
             ~some:(fun c ->
               expr_ok c
               && List.for_all (fun r -> List.mem r own) (T.collect_refs c))
             f.constraint_
        && (leaf || Option.is_none f.constraint_)
        && field_typ_ok own f.field_typ
        && fields own rest
  in
  List.for_all (fun (p : T.param) -> p.mutable_) s.params && fields [] s.fields

let scannable c = struct_ok (Gen.to_struct c)

let scan_codecs =
  let sampled =
    List.filter
      (fun (_, p) ->
        match Diff_codecs.scope_exclusion p with
        | Some Parameterised -> false
        | _ -> true
        | exception Invalid_argument _ -> false)
      Diff_codecs.candidates
  in
  sampled
  @ List.filter (fun (label, _) -> not (List.mem_assoc label sampled)) codecs
  @ List.filter (fun (label, _) -> not (List.mem_assoc label codecs)) registry

let scan_report name ~scanned refused =
  let total = List.length scan_codecs in
  Fmt.epr "%s: %d of the %d sampled shapes scanned, %d refused@." name
    (List.length scanned) total (List.length refused);
  let dropped =
    List.filter
      (fun (label, _) ->
        not
          (List.mem label scanned
          || List.exists (fun (l, _, _) -> String.equal l label) refused))
      scan_codecs
  in
  List.iter
    (fun (label, _) ->
      Fmt.epr "%s: FATAL %s was neither scanned nor refused@." name label)
    dropped;
  let unexpected =
    List.filter
      (fun (_, Fuzz_gen.Pack g, msg) ->
        scannable (Fuzz_gen.codec g)
        && Option.is_none (find "ambiguous" msg)
        && not (name_clash msg))
      refused
  in
  List.iter
    (fun (label, _, msg) ->
      Fmt.epr
        "%s: FATAL %s is in the scanner's documented scope but was refused: \
         %s@."
        name label msg)
    unexpected;
  dropped = [] && unexpected = []
