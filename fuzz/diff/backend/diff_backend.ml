type outputs = (string * string) list
type refusal = string
type 'a op = ('a, string) result

module type S = sig
  type t

  val name : string
  val offsets : [ `Signed | `Unsigned ]
  val find : string -> Fuzz_gen.packed option -> t
  val refused : (string * string) list
  val scan_refused : (string * string) list
  val scope : (string * string) list
  val validate : t -> (bytes -> int -> (unit, Wire.Error.t) result) op
  val decode : t -> (bytes -> int -> (string, Wire.Error.t) result) op
  val encode : t -> (string -> bytes -> int -> (unit, refusal) result) op
  val check : t -> (bytes -> int -> outputs option) op
  val view : t -> (bytes -> int -> (unit -> unit) option) op

  val set :
    t -> (string list * (string -> bytes -> int -> (unit, refusal) result)) op

  val raw : t -> (bytes -> bytes -> int -> (unit, refusal) result) op
  val scans : t -> Diff_ocaml.scan_ops list op
end

(* {1 Refusals} *)

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

(* The text after [prefix] in [s], up to its last character. *)
let inside prefix s =
  let n = String.length prefix and len = String.length s in
  let rec go i =
    if i + n > len then None
    else if String.sub s i n = prefix then
      Some (String.sub s (i + n) (len - i - n - 1))
    else go (i + 1)
  in
  go 0

let error_refusal e = Fmt.str "%a" Wire.Error.pp e

(* An encoder's [Invalid_argument] as the error a form that answers errors
   names: a record its checks refuse, the error they name; a buffer too short,
   the end of input at [off]; anything else, the message. *)
let refusal ~off msg =
  match inside "constraints (" msg with
  | Some e -> e
  | None -> (
      match
        Option.bind (inside "buffer too short (" msg) (fun s ->
            Scanf.sscanf_opt s "need %d, got %d" (fun n g -> (n, g)))
      with
      | Some (expected, got) ->
          error_refusal
            {
              at = off;
              field = [];
              kind = Unexpected_eof { expected; got = max 0 got };
            }
      | None -> msg)

(* {1 The interpreted form} *)

module Reference = struct
  type t =
    | Codec : {
        label : string;
        g : 'a Fuzz_gen.t;
        reads : (string * (bytes -> int -> string)) list;
        fields : 'a Wire.Codec.t * 'a Fuzz_gen.field list;
            (** A codec of [g]'s layout whose views reach its fields. *)
      }
        -> t
    | None_ of string

  let name = "wire"
  let offsets = `Signed
  let refused = []
  let scan_refused = []
  let no_codec = "no sampled shape: the codec is read through its scanners"
  let no_raw = "the interpreted form reads a record only through its check"
  let no_scans = "the interpreted form is the scanners' reference"
  let scope = [ ("raw", no_raw); ("scans", no_scans) ]

  (* The fields of [c] its decoder's readers show. *)
  let readers c =
    List.filter_map
      (fun (Wire.Private.Types.Field f) ->
        match f.field_name with
        | None -> None
        | Some n -> (
            match Diff_ocaml.reference c n with
            | read -> Some (n, read)
            | exception (Failure _ | Invalid_argument _) -> None))
      (Wire.Private.Gen.to_struct c).fields

  let find label = function
    | None -> None_ label
    | Some (Fuzz_gen.Pack g) ->
        Codec
          {
            label;
            g;
            reads = readers (Fuzz_gen.codec g);
            fields = Fuzz_gen.fields g;
          }

  let view_check c buf ~off = Result.map ignore (Wire.View.check c buf ~off)

  let validate = function
    | None_ _ -> Error no_codec
    | Codec { g; _ } ->
        let c = Fuzz_gen.codec g in
        Ok (fun b o -> view_check c b ~off:o)

  let decode = function
    | None_ _ -> Error no_codec
    | Codec { g; _ } ->
        let c = Fuzz_gen.codec g in
        Ok
          (fun b o ->
            Result.map (Wire.Codec.to_string c) (Wire.Codec.decode c b ~off:o))

  let encode_value c v b o =
    match Wire.Codec.encode c v b ~off:o with
    | () -> Ok ()
    | exception Invalid_argument msg -> Error (refusal ~off:o msg)

  let encode = function
    | None_ _ -> Error no_codec
    | Codec { g; _ } ->
        let c = Fuzz_gen.codec g in
        Ok
          (fun s b o ->
            match Wire.Codec.decode c (Bytes.of_string s) ~off:0 with
            | Ok v -> encode_value c v b o
            | Error e -> Error (error_refusal e))

  let check = function
    | None_ _ -> Error no_codec
    | Codec { g; reads; _ } ->
        let c = Fuzz_gen.codec g in
        Ok
          (fun b o ->
            match view_check c b ~off:o with
            | Error _ -> None
            | Ok () -> Some (List.map (fun (n, read) -> (n, read b o)) reads))

  let view = function
    | None_ _ -> Error no_codec
    | Codec { fields = c, fields; _ } ->
        Ok
          (fun b o ->
            match Wire.View.check c b ~off:o with
            | Error _ -> None
            | Ok v ->
                Some
                  (fun () ->
                    List.iter
                      (fun (Fuzz_gen.Field f) ->
                        ignore (Wire.View.get v f.field))
                      fields))

  let field_named fields n =
    List.find_opt (fun (Fuzz_gen.Field f) -> String.equal f.name n) fields

  (* The setters of the fields [names], from the record [s] encodes, in the
     record at [o] in [b]. *)
  let set_fields (c, fields) names s b o =
    match
      ( Wire.Codec.decode c (Bytes.of_string s) ~off:0,
        Wire.View.check c b ~off:o )
    with
    | Error e, _ | _, Error e -> Error (error_refusal e)
    | Ok r, Ok v ->
        List.fold_left
          (fun acc n ->
            Result.bind acc (fun () ->
                match field_named fields n with
                | None -> Error ("no field " ^ n)
                | Some (Fuzz_gen.Field f) ->
                    Result.map_error error_refusal
                      (Wire.View.set v f.field (f.proj r))))
          (Ok ()) names

  let set = function
    | None_ _ -> Error no_codec
    | Codec { fields; _ } ->
        let names = List.map (fun (Fuzz_gen.Field f) -> f.name) (snd fields) in
        Ok (names, set_fields fields names)

  let raw _ = Error no_raw
  let scans _ = Error no_scans
end

(* {1 The codecs} *)

type codec =
  | Sampled of string * Fuzz_gen.packed
  | Structured of Diff_codecs.scan_case
  | Schema of {
      label : string;
      reference : Diff_ocaml.reference;
      corpus : bytes list;
    }
  | Checked

let label = function
  | Sampled (l, _) -> l
  | Structured (Diff_codecs.Scan c) -> c.label
  | Schema s -> s.label
  | Checked -> "checked"

(* Scanned schemas of test/ocaml, each with its boundary corpus. In [sized],
   products of the high half of a 32-bit [n] fill 32 bits: an optional slice's
   condition and size. In [overflow], checks add to a field near the largest
   int. In [shared], the decision tree of three optional fields reaches a test
   from two paths. In [skipped], a condition the facts decide is still
   evaluated where the codec evaluates it. *)
let schema label codec project corpus =
  Schema
    {
      label;
      reference =
        Diff_ocaml.Reference
          { label; codec; known = None; project; inputs = (fun b -> [ b ]) };
      corpus;
    }

(* [n], then each of [rests]: the values around the top of a 32-bit [n * n]. *)
let wrapped rests =
  List.concat_map
    (fun n ->
      List.map
        (fun rest ->
          let b = Bytes.create (4 + String.length rest) in
          Bytes.set_int32_be b 0 n;
          Bytes.blit_string rest 0 b 4 (String.length rest);
          b)
        rests)
    [ 0l; 1l; 2l; 3l; 6l; 46341l; 0x5a827999l; 0x7fffffffl; -1l ]

let sizes =
  wrapped [ ""; "\001"; "\001\002"; "abcdefghij"; String.make 40 '\255' ]

(* [x] picks the optional field whose condition skips [n * n]. *)
let skips =
  wrapped
    (List.concat_map
       (fun x -> [ x; x ^ "\007"; x ^ "\007\008" ])
       [ "\003"; "\004"; "\005" ])

(* Every [a], [b] and [c] the conditions test, then up to two bytes. *)
let tags =
  List.concat_map
    (fun i ->
      List.map
        (fun rest ->
          Fmt.kstr Bytes.of_string "%c%c%c%s"
            (Char.chr (i mod 4))
            (Char.chr (i / 4 mod 4))
            (Char.chr (i / 16))
            rest)
        [ ""; "\007"; "\007\008" ])
    (List.init 48 Fun.id)

let schemas =
  let int8 = Wire.UInt8.to_int in
  let opt name v =
    [
      (name ^ "_present", if Option.is_some v then 1 else 0);
      (name, Option.fold ~none:0 ~some:int8 v);
    ]
  in
  [
    schema "sized" Schemas.sized
      (fun _ (n, body, tail) ->
        [
          ("n", Wire.UInt32.to_int n);
          ("body_present", if Option.is_some body then 1 else 0);
          ("tail", int8 tail);
        ])
      sizes;
    schema "overflow" Schemas.overflow
      (fun _ (a, hi, lo, b, c) ->
        [
          ("a", Wire.UInt32.to_int a);
          ("hi", hi);
          ("lo", lo);
          ("b", Wire.UInt32.to_int b);
          ("c", Wire.UInt32.to_int c);
        ])
      sizes;
    schema "shared" Schemas.shared
      (fun _ (r : Schemas.shared) ->
        [ ("a", int8 r.a); ("b", int8 r.b); ("c", int8 r.c) ]
        @ opt "x" r.x @ opt "y" r.y @ opt "z" r.z)
      tags;
    schema "skipped" Schemas.skipped
      (fun _ (n, x, a, b) ->
        [ ("n", Wire.UInt32.to_int n); ("x", int8 x) ] @ opt "a" a @ opt "b" b)
      skips;
  ]

let codecs =
  List.map (fun (l, p) -> Sampled (l, p)) Diff_ocaml.scan_codecs
  @ List.map (fun c -> Structured c) Diff_codecs.scan_cases
  @ schemas @ [ Checked ]

(* {1 Regressions} *)

type regression = { codec : string; input : string; property : string }

(* The inputs the generated forms were found to fail on. *)
let generated =
  [
    (* A casetype's default case declares [~tag:0xFF] and its [project]
       answers that tag (Fuzz_gen.casetype_u8), so the codec writes 0xFF
       back for an unclaimed tag 5, as Wire.default documents; the
       generated OCaml and Rust write back the 5 they read. *)
    {
      codec = "casetype_u8";
      input = "\005\007";
      property = "decode at offset 0";
    };
    {
      codec = "casetype_literal";
      input = "\005\001\002";
      property = "decode at offset 0";
    };
    (* The OCaml and OxCaml encoder of a record without a specialised
       layout writes field by field into a buffer too short for it, until
       the standard library's bounds check raises; at a negative offset it
       raises naming no codec. Codec.encode refuses both before it writes,
       naming the bytes it needs or the codec. *)
    {
      codec = "smp1_arr5:f64be";
      input = String.make 40 '\000';
      property = "encode into 39 bytes at offset 0";
    };
    {
      codec = "all_zeros";
      input = "";
      property = "encode into 0 bytes at offset -1";
    };
    (* At an offset past the end of the buffer, the OCaml and OxCaml decoder
       of a zero-terminated string answers a missing terminator in its
       field, where its own validator and the codec's decoder answer the end
       of input at that offset. *)
    { codec = "zeroterm"; input = ""; property = "decode at offset 1" };
    (* Where its gate is 0, an [optional_or] reads as its default, 0xCAFE,
       in View.get as in the codec's decoder; the accessor of the generated
       view read the bytes of the field, which only the decoder and the
       fold chose against the gate. *)
    {
      codec = "optional_or_dynamic";
      input =
        "\000L\177Q4\139\198i\222\226\202\238'\r)!)4\218\231(\186\165\011<>\136\152\211\237~\163?\1474\127Sy\139\1798\004\016\031\165\005\191&b\030\"e\214~\230\242\026\156\127\183(\002g\251";
      property = "the views against the fold";
    };
  ]

(* The inputs the modules printed from the code tree were found to fail
   on. *)
let printed =
  [
    (* The [refused] Wire_gen.ir lowered for a constraint on a field of a
       nested record named the field alone, [b], where the codec names its
       path, [f1.b]: a = 4 breaks [b]'s constraint a < 4 in the record of
       [f1]. *)
    {
      codec = "smp43_(u64be,fconstraint)";
      input = "\000\000\000\000\000\000\000\000\004\000";
      property = "validate at offset 0";
    };
    (* A setter Wire_rust printed, at a negative offset, answered the
       end of input with [got] the bytes from that offset to the end of the
       buffer, more than the buffer holds, where its check and its decoder
       answer that no byte is left. *)
    { codec = "smp2_u16"; input = "\000\000"; property = "set at offset -3" };
    (* On a record the buffer holds only part of, the decoder
       Wire_rust printed answered the end of input before the error of
       a field in the bytes it holds: here [c0], whose constraint 1 breaks,
       in the first of the 3 bytes of the record. The codec and
       Wire_ocaml answer the field's error. *)
    {
      codec = "smp4_flat:even,u16";
      input = "\001\000";
      property = "decode at offset 0";
    };
    (* Wire_rust printed the 64-bit [n * n] of [skipped]'s condition on
       [b] as an [i64] product, which overflows past [2^63] for [n] =
       0xffffffff: built with overflow checks, as Rust's debug profile does,
       the module panics, and the crate's panic aborts the test. The codec
       and Wire_ocaml compute it as [Int64.mul] does, modulo [2^64]. *)
    {
      codec = "scan skipped";
      input = "\255\255\255\255\003";
      property = "fold on one frame";
    };
  ]

(* The inputs the error walk was found to fail on: a buffer that ends inside
   an optional record. The codec reports the end of input of the record, at
   its start and expecting its size; the walk Wire_gen.ir lowered reported
   the first field the buffer cuts, or a check of a field it holds. *)
let cut_short =
  let capture =
    (* The frame of test/ocaml's test_value_module: Ethernet, IPv4, TCP. *)
    let b = Bytes.make 54 '\000' in
    Bytes.set_uint16_be b 12 0x0800;
    Bytes.set_uint8 b 14 0x45;
    Bytes.set_uint16_be b 16 40;
    Bytes.set_uint8 b 22 64;
    Bytes.set_uint8 b 23 6;
    Bytes.set_int32_be b 26 0x0a000001l;
    Bytes.set_int32_be b 30 0x0a000002l;
    Bytes.set_uint16_be b 34 1234;
    Bytes.set_uint16_be b 36 80;
    Bytes.set_uint8 b 46 0x50;
    Bytes.to_string b
  in
  List.init 40 (fun i ->
      {
        codec = "scan scan_capture";
        input = String.sub capture 0 (14 + i);
        property = "validate at offset 0";
      })
  @ [
      {
        codec = "scan scan_cut_gated";
        input = "\000\000\001\000\007";
        property = "validate at offset 0";
      };
      {
        codec = "scan scan_refined_sizes";
        input = "\001\015\002";
        property = "validate at offset 0";
      };
    ]

let regressions = generated @ printed @ cut_short

(* {1 Outcomes} *)

(* What an operation answers, an [Invalid_argument] included, so that two
   forms compare whatever they answer. *)
type 'a outcome = Ok_ of 'a | Error_ of Wire.Error.t | Invalid of string

let outcome f =
  match f () with
  | Ok v -> Ok_ v
  | Error e -> Error_ e
  | exception Invalid_argument m -> Invalid m
  | exception Diff_ocaml.Refused e -> Error_ e

let pp_outcome pp ppf = function
  | Ok_ v -> Fmt.pf ppf "ok %a" pp v
  | Error_ e -> Fmt.pf ppf "error %a" Wire.Error.pp e
  | Invalid m -> Fmt.pf ppf "invalid %s" m

let equal_outcome eq a b =
  match (a, b) with
  | Ok_ a, Ok_ b -> eq a b
  | Error_ a, Error_ b -> Wire.Error.equal a b
  | Invalid a, Invalid b -> String.equal a b
  | _ -> false

(* A bit shows as [true] or [false] in OCaml and as [1] or [0] in Rust. *)
let normal = function "true" -> "1" | "false" -> "0" | v -> v

let pp_outputs =
  Fmt.(
    option ~none:(any "refused")
      (list ~sep:(any ",") (pair ~sep:(any "=") string string)))

let pp_written = Fmt.(result ~ok:Dump.string ~error:string)

(* {1 The fuzzer} *)

type verdict = Covered | Skipped | Fatal

module Make (B : S) = struct
  module R = Reference

  let fail label what pp expected got =
    Alcobar.failf "%s: %s: %s %a, but %s %a" label what R.name pp expected
      B.name pp got

  (* Each refusal of [B]: the operation and its reason, with the codecs it
     refused them for. *)
  let refusals = Hashtbl.create 8

  (* The refusals neither the reference shares nor the generator documents. *)
  let undocumented = ref []

  (* The codecs whose fields [B] sets and the interpreted form cannot
     address. *)
  let unaddressed = Hashtbl.create 8

  (* [B]'s operation [what] for the codec [label]. A refusal stands when the
     interpreted form refuses that codec too, or when the generator documents
     it: for that codec ({!S.refused}, {!S.scan_refused}) or for every codec
     ({!S.scope}). Any other is a skip, which {!report} fails on. *)
  let use ?(shared = false) label what = function
    | Ok x -> Some x
    | Error reason ->
        let documented =
          List.mem (label, reason)
            (if what = "scans" then B.scan_refused else B.refused)
          || List.mem (what, reason) B.scope
        in
        let key = (what, reason) in
        Hashtbl.replace refusals key
          (label :: Option.value ~default:[] (Hashtbl.find_opt refusals key));
        if not (documented || shared) then
          undocumented := (label, what, reason) :: !undocumented;
        None

  type form = {
    r : R.t;
    size : int;
    decode : (bytes -> int -> (string, Wire.Error.t) result) option;
    validate : (bytes -> int -> (unit, Wire.Error.t) result) option;
    encode : (string -> bytes -> int -> (unit, refusal) result) option;
    check : (bytes -> int -> outputs option) option;
    view : (bytes -> int -> (unit -> unit) option) option;
    set :
      (string list * (string -> bytes -> int -> (unit, refusal) result)) option;
  }

  (* An offset [B] cannot be handed as it is: [`Unsigned] reads [-k] as [k]
     before the end of the address space, where every decoder finds the buffer
     too short. *)
  let past_the_end off = B.offsets = `Unsigned && off < 0

  let eof label what = function
    | Error_ { Wire.Error.kind = Unexpected_eof _; _ } -> ()
    | o ->
        Alcobar.failf "%s: %s past the end of the address space: %s %a" label
          what B.name (pp_outcome Fmt.nop) o

  (* At an offset past the end of the address space, a setter finds the
     buffer too short where its field would start, the offset saturated at
     the largest [usize] once it passes it. *)
  let sets_past_the_end label f buf off =
    match (f.set, outcome (fun () -> (Result.get_ok (R.decode f.r)) buf 0)) with
    | Some (first :: _, set), Ok_ src -> (
        let what = Fmt.str "set at offset %d" off in
        match set src (Bytes.copy buf) off with
        | Ok () -> Alcobar.failf "%s: %s: %s wrote it" label what B.name
        | Error r -> (
            match
              Scanf.sscanf_opt r
                "%s@@%d: unexpected EOF: expected %d bytes, got 0%!"
                (fun n at _ -> (n, at))
            with
            | Some (n, at)
              when n = first && (at = -1 || (at >= off && at < off + f.size)) ->
                ()
            | _ ->
                Alcobar.failf "%s: %s: %s refused it with %s" label what B.name
                  r))
    | _ -> ()

  (* Decode, validate and the check with its accessors at [off]. *)
  let reads_at label f buf off =
    let what w = Fmt.str "%s at offset %d" w off in
    Option.iter
      (fun decode ->
        let got = outcome (fun () -> decode buf off) in
        if past_the_end off then eof label (what "decode") got
        else
          let expected =
            outcome (fun () -> (Result.get_ok (R.decode f.r)) buf off)
          in
          if not (equal_outcome String.equal expected got) then
            fail label (what "decode") (pp_outcome Fmt.Dump.string) expected got)
      f.decode;
    Option.iter
      (fun validate ->
        let got = outcome (fun () -> validate buf off) in
        if past_the_end off then eof label (what "validate") got
        else if off < 0 then
          (* A generated [validate] raises at a negative offset, as the
             interpreted [decode] does; [View.check] answers an error. *)
          match got with
          | Invalid _ | Error_ _ -> ()
          | Ok_ () -> fail label (what "validate") Fmt.nop (Invalid "") got
        else
          let expected =
            outcome (fun () -> (Result.get_ok (R.validate f.r)) buf off)
          in
          if not (equal_outcome (fun () () -> true) expected got) then
            fail label (what "validate") (pp_outcome Fmt.nop) expected got)
      f.validate;
    Option.iter
      (fun check ->
        let got =
          match check buf off with
          | v -> v
          | exception Invalid_argument m ->
              Alcobar.failf "%s: %s: %s raised %s" label (what "check") B.name m
        in
        let expected = (Result.get_ok (R.check f.r)) buf off in
        let known = Option.value ~default:[] expected in
        (* The outputs the interpreted form reads, of those [B] hands out: a
           presence, a tail or an output parameter is the scanners'. *)
        let got =
          Option.map
            (List.filter_map (fun (n, v) ->
                 if List.mem_assoc n known then Some (n, normal v) else None))
            got
        and expected =
          Option.map
            (fun e ->
              List.filter_map
                (fun (n, v) ->
                  match got with
                  | Some g when not (List.mem_assoc n g) -> None
                  | _ -> Some (n, normal v))
                e)
            expected
        in
        let sort = Option.map (List.sort compare) in
        if sort expected <> sort got then
          fail label (what "check then each accessor") pp_outputs expected got)
      f.check

  (* The record at [off], when it decodes, encoded into buffers around it, too
     short, and at an offset out of range. *)
  let encodes_at label f buf off =
    match
      (f.encode, outcome (fun () -> (Result.get_ok (R.decode f.r)) buf off))
    with
    | None, _ | _, (Error_ _ | Invalid _) -> ()
    | Some encode, Ok_ canonical ->
        let into (len, off) =
          let run e =
            let out = Bytes.make (max 0 len) '\xaa' in
            match e canonical out off with
            | Ok () -> Ok (Bytes.to_string out)
            | Error r -> Error r
            | exception Invalid_argument m -> Error (refusal ~off m)
          in
          let got = run encode in
          let what = Fmt.str "encode into %d bytes at offset %d" len off in
          if past_the_end off then (
            if Result.is_ok got then
              Alcobar.failf "%s: %s: %s wrote it" label what B.name)
          else
            let expected = run (Result.get_ok (R.encode f.r)) in
            if expected <> got then fail label what pp_written expected got
        in
        List.iter into
          [
            (f.size, 0);
            (Bytes.length buf, off);
            (f.size + 2, 1);
            (f.size - 1, 0);
            (f.size, -1);
          ]

  (* The setters at offset 0 of [buf], from the record [buf] holds at 1: the
     same bytes written, or the same refusal. *)
  let sets label f buf =
    match (f.set, (Result.get_ok (R.check f.r)) buf 0) with
    | None, _ | _, None -> ()
    | Some (names, set), Some _ -> (
        match outcome (fun () -> (Result.get_ok (R.decode f.r)) buf 1) with
        | Error_ _ | Invalid _ -> ()
        | Ok_ src ->
            let only =
              match f.r with
              | R.Codec { fields; _ }
                when List.for_all
                       (fun n -> Option.is_some (R.field_named (snd fields) n))
                       names ->
                  R.set_fields fields names
              | R.Codec _ | R.None_ _ -> fun _ _ _ -> Error "unaddressed"
            in
            let run set =
              let out = Bytes.copy buf in
              match set src out 0 with
              | Ok () -> Ok (Bytes.to_string out)
              | Error r -> Error r
              | exception Invalid_argument m -> Error m
              | exception Diff_ocaml.Refused e -> Error (error_refusal e)
            in
            let expected = run only and got = run set in
            if expected <> Error "unaddressed" && expected <> got then
              fail label "set each field from another record" pp_written
                expected got)

  (* Bytes changed after the check are input the view reads again: no read
     raises on them. The interpreted form may raise where a field under a map
     no longer decodes, as {!Wire.View.get} documents. *)
  let views_after_writes label f buf =
    Option.iter
      (fun view ->
        let buf = Bytes.copy buf in
        match view buf 0 with
        | None -> ()
        | Some read ->
            let n = min (Bytes.length buf) (max f.size 1) in
            for i = 0 to min n 32 - 1 do
              let old = Bytes.get buf i in
              Bytes.set buf i (Char.chr (Char.code old lxor 0xff));
              (match read () with
              | () -> ()
              | exception e
                when B.name = R.name
                     && (Wire_runtime.Errors.is_error e
                        ||
                        match e with
                        | Invalid_argument _ -> true
                        | _ -> false) ->
                  ()
              | exception Invalid_argument m ->
                  Alcobar.failf
                    "%s: %s: a read of the view raised once byte %d changed: %s"
                    label B.name i m);
              Bytes.set buf i old
            done)
      f.view

  (* Every answer about the record at [off]. *)
  let answers_at f buf off =
    let d = Option.map (fun d -> outcome (fun () -> d buf off)) f.decode
    and v = Option.map (fun v -> outcome (fun () -> v buf off)) f.validate
    and c = Option.map (fun c -> c buf off) f.check in
    (d, v, c)

  let answers f buf = answers_at f buf 0

  (* The same answers [k] bytes on, an error's offset taken back by [k]. *)
  let shifted k (d, v, c) =
    let back = function
      | Error_ (e : Wire.Error.t) -> Error_ { e with at = e.at - k }
      | o -> o
    in
    (Option.map back d, Option.map back v, c)

  let pp_answers ppf (d, v, c) =
    let opt pp = Fmt.option ~none:(Fmt.any "-") pp in
    Fmt.pf ppf "%a; %a; %a"
      (opt (pp_outcome Fmt.Dump.string))
      d
      (opt (pp_outcome Fmt.nop))
      v (opt pp_outputs) c

  let same_answers label what a b =
    if a <> b then
      Alcobar.failf "%s: %s: %s answers %a, then %a" label what B.name
        pp_answers a pp_answers b

  (* Reads at an offset answer as at 0; reads change no byte; reading another
     buffer in between changes no answer; nothing shorter than the fewest
     bytes a record takes decodes. *)
  let metamorphic label f buf =
    let base = answers f buf in
    let pad = 3 in
    let padded = Bytes.cat (Bytes.make pad '\xaa') buf in
    same_answers label "at offset 3, behind 3 bytes" base
      (shifted pad (answers_at f padded pad));
    let copy = Bytes.copy buf in
    ignore (answers f buf);
    if not (Bytes.equal copy buf) then
      Alcobar.failf "%s: %s: a read changed the buffer" label B.name;
    let other =
      Bytes.of_string
        (String.init (Bytes.length buf) (fun i ->
             Bytes.get buf (Bytes.length buf - 1 - i)))
    in
    ignore (answers f other);
    same_answers label "after reading another buffer" base (answers f buf);
    let short = min f.size (Bytes.length buf) in
    for k = 0 to short - 1 do
      let prefix = Bytes.sub buf 0 k in
      Option.iter
        (fun d ->
          match outcome (fun () -> d prefix 0) with
          | Ok_ _ ->
              Alcobar.failf "%s: %s decodes %d bytes, fewer than its %d" label
                B.name k f.size
          | _ -> ())
        f.decode;
      Option.iter
        (fun v ->
          match outcome (fun () -> v prefix 0) with
          | Ok_ () ->
              Alcobar.failf "%s: %s validates %d bytes, fewer than its %d" label
                B.name k f.size
          | _ -> ())
        f.validate
    done

  let record b label p =
    let r = R.find label (Some p) in
    let (Fuzz_gen.Pack g) = p in
    let use what op r = use ~shared:(Result.is_error r) label what op in
    let f =
      {
        r;
        size = Wire.Codec.min_size (Fuzz_gen.codec g);
        decode = use "decode" (B.decode b) (R.decode r);
        validate = use "validate" (B.validate b) (R.validate r);
        encode = use "encode" (B.encode b) (R.encode r);
        check = use "check" (B.check b) (R.check r);
        view = use "view" (B.view b) (R.view r);
        set = use "set" (B.set b) (R.set r);
      }
    in
    (* A gen that keeps no field of its own addresses its record as a whole:
       the interpreted form has no setter to compare [B]'s with. *)
    (match (f.set, r) with
    | Some (names, _), R.Codec { fields; _ }
      when not
             (List.for_all
                (fun n -> Option.is_some (R.field_named (snd fields) n))
                names) ->
        Hashtbl.replace unaddressed label ()
    | _ -> ());
    (* Each property runs the operations [B] has: a form with a check and no
       decoder is driven on its check. *)
    if
      Option.(
        is_none f.decode && is_none f.validate && is_none f.encode
        && is_none f.check && is_none f.view && is_none f.set)
    then None
    else
      Some
        (fun buf ->
          let n = Bytes.length buf in
          List.iter
            (fun off ->
              reads_at label f buf off;
              if past_the_end off then sets_past_the_end label f buf off;
              if off >= 0 || B.offsets = `Signed then encodes_at label f buf off)
            (List.sort_uniq compare
               [
                 0;
                 1;
                 -1;
                 -f.size;
                 -f.size - 1;
                 n - f.size;
                 n - f.size + 1;
                 max_int;
               ]);
          sets label f buf;
          views_after_writes label f buf;
          metamorphic label f buf)

  (* The scans are refused by the interpreted form, the reference of every
     scanner: a refusal of [B] stands only when documented. *)
  let scans = Hashtbl.create 64

  let scanned label b =
    match Hashtbl.find_opt scans label with
    | Some ops -> ops
    | None ->
        let ops = use label "scans" (B.scans b) in
        Hashtbl.add scans label ops;
        ops

  (* Records of [Schemas.checked] whose values each field holds, so that only
     its constraints and its [where] clause refuse them: the clause, that
     [Length] holds [IHL] words of 4 bytes, fails for about half. Encoded by
     both from the bytes the codec writes before it refuses them. *)
  let checked raw buf =
    let c = Schemas.checked in
    let protos = [| 1; 6; 17 |] in
    let byte i =
      if i < Bytes.length buf then Char.code (Bytes.get buf i) else 0
    in
    let v =
      Schemas.checked_make
        (byte 0 land 0xf)
        (byte 1 land 0xf)
        (Wire.UInt16.v (byte 2 land 0x3f))
        (Wire.UInt8.v (byte 4))
        (Wire.UInt8.v protos.(byte 5 mod 3))
    in
    let size = Wire.Codec.min_size c in
    let src = Bytes.make size '\000' in
    (try Wire.Codec.encode c v src ~off:0 with Invalid_argument _ -> ());
    List.iter
      (fun (len, off) ->
        let len = max 0 len in
        let expected =
          let out = Bytes.make len '\xaa' in
          match R.encode_value c v out off with
          | Ok () -> Ok (Bytes.to_string out)
          | Error r -> Error r
        and got =
          let out = Bytes.make len '\xaa' in
          match raw src out off with
          | Ok () -> Ok (Bytes.to_string out)
          | Error r -> Error r
        in
        if expected <> got then
          fail "checked"
            (Fmt.str "encode into %d bytes at offset %d" len off)
            pp_written expected got)
      [ (size + 3, 3); (size + 2, 1); (size, 0); (size + 1, 2); (size - 1, 0) ]

  let case = function
    | Sampled (label, p) ->
        let b = B.find label (Some p) in
        let records = record b label p in
        let scans =
          Option.map
            (fun ops ->
              Diff_ocaml.check_scan
                ?oracle:(Diff_sampled.oracle label)
                (Diff_ocaml.of_sampled label p)
                ops)
            (scanned label b)
        in
        if Option.is_none records && Option.is_none scans then None
        else
          Some
            ( label,
              fun buf ->
                Option.iter (fun k -> k buf) records;
                Option.iter (fun k -> k buf) scans )
    | Structured (Diff_codecs.Scan c as case) ->
        Option.map
          (fun ops ->
            ( "scan " ^ c.label,
              Diff_ocaml.check_scan
                ?oracle:(Diff_driver.oracle c.label)
                (Diff_ocaml.of_scan_case case)
                ops ))
          (scanned c.label (B.find c.label None))
    | Schema s ->
        Option.map
          (fun ops ->
            ("scan " ^ s.label, Diff_ocaml.check_scan s.reference ops))
          (scanned s.label (B.find s.label None))
    | Checked ->
        Option.map
          (fun raw -> ("encode checked", checked raw))
          (use "checked" "raw" (B.raw (B.find "checked" None)))

  (* Each codec once: its operations resolved, its refusals counted. *)
  let all = lazy (List.map (fun c -> (c, case c)) codecs)
  let cases () = List.filter_map snd (Lazy.force all)

  let with_codec l =
    List.filter_map
      (fun (label, msg) ->
        Option.map
          (fun p -> (label, p, msg))
          (List.assoc_opt label Diff_ocaml.scan_codecs))
      l

  let report () =
    ignore (cases ());
    (* A module's views and folds name each field by its output, so two
       fields whose outputs would be one name are a clash of names, as for
       the scanners: reported apart. *)
    let ambiguous, refused =
      List.partition (fun (_, msg) -> contains msg "ambiguous") B.refused
    in
    if ambiguous <> [] then
      Fmt.epr "%s: %d records refused for an ambiguous output name@." B.name
        (List.length ambiguous);
    let fixed = Diff_ocaml.report B.name (with_codec refused) in
    let scans_ok =
      B.name = R.name
      || Diff_ocaml.scan_report B.name
           ~documented:(fun msg -> List.mem ("scans", msg) B.scope)
           ~scanned:
             (List.filter_map
                (fun (l, _) ->
                  match Hashtbl.find_opt scans l with
                  | Some (Some _) -> Some l
                  | _ -> None)
                Diff_ocaml.scan_codecs)
           (with_codec B.scan_refused)
    in
    Fmt.epr "%s: %d codecs, %d operations refused@." B.name (List.length codecs)
      (Hashtbl.fold (fun _ ls n -> n + List.length ls) refusals 0);
    List.iter
      (fun ((what, reason), ls) ->
        Fmt.epr "%s:   %s refused for %d codecs: %s@." B.name what
          (List.length ls) reason)
      (List.sort compare (List.of_seq (Hashtbl.to_seq refusals)));
    List.iter
      (fun (label, what, reason) ->
        Fmt.epr "%s: %s skips %s with no documented reason: %s@." B.name label
          what reason)
      (List.rev !undocumented);
    if Hashtbl.length unaddressed > 0 then
      Fmt.epr "%s: setters of %d codecs uncompared: no field of the gen@."
        B.name
        (Hashtbl.length unaddressed);
    Diff_driver.report_oracle ~sampled:Diff_sampled.enabled B.name;
    List.iter
      (function
        | Structured (Diff_codecs.Scan c as case) ->
            Option.iter
              (Diff_ocaml.scan_corpus ?oracle:(Diff_driver.oracle c.label) case)
              (scanned c.label (B.find c.label None))
        | Schema s ->
            Option.iter
              (fun ops ->
                List.iter (Diff_ocaml.check_scan s.reference ops) s.corpus)
              (scanned s.label (B.find s.label None))
        | Sampled _ | Checked -> ())
      codecs;
    if not (fixed && scans_ok) then Fatal
    else if !undocumented <> [] then Skipped
    else Covered

  (* Each regression on its input, where [B] has a case for its codec. *)
  let replays cases =
    List.filter_map
      (fun r ->
        Option.map
          (fun check ->
            (Fmt.str "regression %s: %s" r.codec r.property, r.input, check))
          (List.assoc_opt r.codec cases))
      regressions

  let run () =
    if not (Fuzz_gen.afl_mode ()) then if report () <> Covered then exit 1;
    let cases = cases () in
    Diff_driver.run ~replays:(replays cases) B.name cases
end

(* {1 The OCaml forms} *)

module type OCAML_INDEX = sig
  val name : string
  val covered : (string * (Fuzz_gen.packed -> Diff_ocaml.t)) list
  val refused : (string * string) list
  val scanners : (string * (unit -> Diff_ocaml.scan_ops list)) list

  val sampled_scanners :
    (string * (Fuzz_gen.packed -> Diff_ocaml.scan_ops list)) list

  val scan_refused : (string * string) list
end

(* Why a generated form has no setter for a record: {!Wire_gen.Records.settable}
   documents a setter only for an integer or a bitfield at a constant offset
   that no constraint, enum, size, presence or where clause reads. *)
let no_setter = "no field a setter writes in place (Wire_gen.Records.settable)"

let encoder encode s b o =
  match encode s b o with
  | () -> Ok ()
  | exception Invalid_argument msg -> Error (refusal ~off:o msg)

let checker reads checked b o =
  match checked b o with
  | true, values -> Some (List.combine reads values)
  | false, _ -> None

let setter set s b o =
  match set s b o with
  | () -> Ok ()
  | exception Invalid_argument msg -> Error msg
  | exception Diff_ocaml.Refused e -> Error (error_refusal e)

(* Why a sampled shape the index lacks has no generated module: nothing the
   generator documents. *)
let not_indexed = "not in the index"

module Ocaml (I : OCAML_INDEX) = struct
  type t = {
    label : string;
    record : Diff_ocaml.t option;
    scans : Diff_ocaml.scan_ops list;
  }

  let name = I.name
  let offsets = `Signed
  let refused = I.refused
  let scan_refused = I.scan_refused
  let no_raw = "a generated module reads a record only through its check"
  let scope = [ ("raw", no_raw); ("set", no_setter) ]

  let find label p =
    let record =
      match (p, List.assoc_opt label I.covered) with
      | Some p, Some make -> Some (make p)
      | _ -> None
    in
    let scans =
      match (p, List.assoc_opt label I.sampled_scanners) with
      | Some p, Some make -> make p
      | _ -> (
          match List.assoc_opt label I.scanners with
          | Some make -> make ()
          | None -> [])
    in
    { label; record; scans }

  let op f t =
    match t.record with
    | Some m -> Ok (f m)
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))

  let validate = op (fun m -> m.Diff_ocaml.validate)
  let decode = op (fun m -> m.Diff_ocaml.decode)
  let encode = op (fun m -> encoder m.Diff_ocaml.encode)
  let check = op (fun m -> checker m.Diff_ocaml.reads m.checked)
  let view = op (fun m -> m.Diff_ocaml.view)

  let set t =
    Result.bind (op Fun.id t) (fun m ->
        if m.Diff_ocaml.setters = [] then Error no_setter
        else Ok (m.setters, setter m.set))

  let raw _ = Error no_raw

  let scans t =
    match t.scans with
    | [] ->
        Error
          (Option.value ~default:not_indexed
             (List.assoc_opt t.label I.scan_refused))
    | ops -> Ok ops
end
