(** Generate EverParse C validators + FFI stubs for the differential fuzzer.

    Every codec in {!Diff_codecs.included} is run through EverParse to produce
    its validator. A codec the registry deemed includable but EverParse rejects
    is a hard error rather than a silent skip: dropping it would shrink
    differential coverage without anyone noticing (it lands in neither the
    fuzzed set nor {!Diff_codecs.excluded}), so projection and the [includable]
    predicate must stay in agreement. Emits the EverParse C into [<argv1>/]
    (default [schemas/]) and [wire_ffi.c] + [stubs.ml] + [diff_index.ml] (a
    [covered] array pairing each codec's label with a [bytes -> bool] accept
    check) into the current directory. Run by the code generation rule in
    [fuzz/diff/].

    EverParse spends ~9s verifying each module; {!Wire_3d.run} overlaps the
    modules in {!Wire_3d.Private.pool}, whose concurrency [WIRE_3D_JOBS] caps.
*)

let module_name g =
  Wire_stubs.Private.module_name
    (Option.get
       (Wire.Private.Everparse.entrypoint_struct
          (Wire.Everparse.project ~mode:`Ffi (Fuzz_gen.codec g))))

let schema_of (_, Fuzz_gen.Pack g) =
  Wire.Everparse.project ~mode:`Ffi (Fuzz_gen.codec g)

(* Generate the EverParse C of [schemas] into [schema_dir]. Is [None], or
   EverParse's diagnostics for the schemas it rejected, each named by its
   [.3d] file. *)
let generate_schemas schema_dir schemas =
  Fmt.epr "diff-gen: generating %d validators, up to %d in parallel\n%!"
    (List.length schemas)
    (Wire_3d.Private.max_jobs ());
  match Wire_3d.run ~outdir:schema_dir schemas with
  | () -> None
  | exception (Failure msg | Invalid_argument msg) -> Some msg

(* The generated OCaml that reads one codec's field values back out of the C
   visitor. [decode_k] applies its continuation to one argument per named
   field, in declaration order and in the OCaml type [field_kinds] gives it, so
   the continuation only has to name the arguments and keep the compared ones.
   A field the comparison leaves out ([Diff_codecs.compared_fields]) gets a
   [_]-prefixed argument, and a codec with nothing to compare never calls into
   C at all. *)
let value_reader label (Fuzz_gen.Pack g as p) ppf =
  let kinds =
    Wire.Private.Everparse.Raw.field_kinds
      (Wire.Private.Everparse.Raw.struct_of_codec (Fuzz_gen.codec g))
    |> List.mapi (fun i (name, kind) -> (i, name, kind))
  in
  let compared = Diff_codecs.compared_fields p in
  let is_compared name =
    List.exists (fun (c : Diff_codecs.compared_field) -> c.name = name) compared
  in
  let int64_of (i, name, kind) =
    match kind with
    | Wire.Private.Everparse.Raw.Int -> Fmt.str "Int64.of_int a%d" i
    | Int64 -> Fmt.str "a%d" i
    | Float32 | Float64 | Offset ->
        Fmt.failwith
          "gen_diff: %s field %s is compared by value, but the FFI hands back \
           a float or the field's offset"
          label name
  in
  let arg ppf (i, name, _) =
    Fmt.pf ppf "%sa%d" (if is_compared name then "" else "_") i
  in
  let binding ppf ((_, name, _) as f) =
    Fmt.pf ppf "(%S, %s)" name (int64_of f)
  in
  if compared = [] then Fmt.pf ppf "fun _ -> []"
  else
    Fmt.pf ppf
      "fun b ->@\n\
      \      Result.value ~default:[]@\n\
      \        (S.decode_k (fun %a -> [ %a ]) b ~off:0)"
      Fmt.(list ~sep:(any " ") arg)
      kinds
      Fmt.(list ~sep:(any "; ") binding)
      (List.filter (fun (_, name, _) -> is_compared name) kinds)

(* The stubs of the [i]th included codec, applied to that codec: its accept
   check and its value reader. *)
let pp_stubs ppf i (label, (Fuzz_gen.Pack g as p)) =
  Fmt.pf ppf
    "let stubs_%d (type a) (codec : a Wire.Codec.t) =@\n\
    \  let module S = Stubs.%s.Make (struct@\n\
    \    type r = a@\n\
     @\n\
    \    let codec = codec@\n\
    \  end) in@\n\
    \  ((fun b -> Result.is_ok (S.decode b ~off:0)), %t)@\n\
     @\n\
     let stubs_%d =@\n\
    \  match List.nth Diff_codecs.included %d with@\n\
    \  | _, Fuzz_gen.Pack g -> stubs_%d (Fuzz_gen.codec g)@\n\
     @\n"
    i (module_name g) (value_reader label p) i i i

let fixed schema_dir =
  Fmt.epr "diff-gen: %s\n" Diff_codecs.summary;
  (match
     generate_schemas schema_dir (List.map schema_of Diff_codecs.included)
   with
  | None -> ()
  | Some msg ->
      Fmt.epr
        "diff-gen: FATAL included codecs EverParse rejected:\n\
         %s\n\
         diff-gen: differential coverage would shrink silently. Project the \
         shape, or give it an explicit exclusion reason in diff_codecs.\n"
        msg;
      exit 1);
  Wire_stubs.generate ~schema_dir ~outdir:"."
    (List.map
       (fun (_, Fuzz_gen.Pack g) -> Wire_3d.pack (Fuzz_gen.codec g))
       Diff_codecs.included);
  (* Archive the per-codec validators so [wire_ffi.c] (headers only) links
     against them as separate translation units. *)
  Wire_stubs.build_codec_archive ~schema_dir ~archive:"libdiffcodecs.a" ();
  let oc = open_out "diff_index.ml" in
  let ppf = Format.formatter_of_out_channel oc in
  let pr fmt = Fmt.pf ppf fmt in
  pr "(* Generated by gen_diff: each included codec's stubs, applied to the\n";
  pr "   codec. *)\n\n";
  List.iteri (pp_stubs ppf) Diff_codecs.included;
  pr "(* Each included codec's label paired with a [bytes -> bool] accept\n";
  pr "   check: an error (validation reject or short input) reads as\n";
  pr "   reject. *)\n";
  pr "let covered : (string * (bytes -> bool)) array =\n  [|\n";
  List.iteri
    (fun i (label, _) -> pr "    (%S, fst stubs_%d);\n" label i)
    Diff_codecs.included;
  pr "  |]\n\n";
  pr "(* Each codec's label paired with a [bytes -> (string * int64) list]\n";
  pr "   reader of the field values the EverParse validator extracted, taken\n";
  pr "   from the default <Name>Fields visitor through the generated FFI\n";
  pr "   continuation. Scoped by [Diff_codecs.compared_fields], which the\n";
  pr "   OCaml side of the comparison scopes off too. *)\n";
  pr "let values : (string * (bytes -> (string * int64) list)) array =\n  [|\n";
  List.iteri
    (fun i (label, _) -> pr "    (%S, snd stubs_%d);\n" label i)
    Diff_codecs.included;
  pr "  |]\n";
  Format.pp_print_flush ppf ();
  close_out oc

(* The width of an unsigned integer C type. *)
let c_bits = function
  | "uint8_t" -> Some 8
  | "uint16_t" -> Some 16
  | "uint32_t" -> Some 32
  | "uint64_t" -> Some 64
  | _ -> None

(* The scalar members of a schema's default visitor, with the width of their C
   type: a byte span's member holds an offset, not a value, and a float has no
   integer view, so neither is compared. *)
let scalar_members (schema : Wire.Everparse.t) =
  List.filter_map
    (fun (f : Wire.Private.Everparse.visitor_field) ->
      match c_bits f.c_type with
      | Some bits when not (String.ends_with ~suffix:"SetBytes" f.setter) ->
          Some (f.name, bits)
      | _ -> None)
    (Wire.Private.Everparse.visitor_fields schema)

(* The output parameters of a codec, in the order its validators take them:
   each one's name, C type and width. The codec the scanners are compared with
   decodes without an env, so a case with an input parameter has no value to
   hand its validator. *)
let output_params codec =
  List.map
    (fun p ->
      let name = Wire.Private.param_name p in
      if not (Wire.Private.param_is_mutable p) then
        Fmt.invalid_arg "the oracle has no value for the input parameter %s"
          name;
      let c_type = Wire.Private.param_c_type p in
      match c_bits c_type with
      | Some bits -> (name, c_type, bits)
      | None ->
          Fmt.invalid_arg "the output parameter %s has the C type %s" name
            c_type)
    Wire.Private.Everparse.Raw.(struct_params (struct_of_codec codec))

(* The cells of [params] in a stub, each 0 as [Wire.Codec.env] sets it. Their
   addresses come first in the validator's arguments, and their values go into
   [out] from the slot [from]. *)
let pp_param_cells ppf params =
  List.iteri (fun k (_, t, _) -> Fmt.pf ppf "  %s p%d = 0;@\n" t k) params

let pp_param_args ppf params =
  List.iteri (fun k _ -> Fmt.pf ppf "&p%d, " k) params

let pp_param_values ppf ~from params =
  List.iteri
    (fun k _ ->
      Fmt.pf ppf "  Field(out, %d) = Val_long((intnat) p%d);@\n" (from + k) k)
    params

(* Each case through its FFI projection, as the [i]th stub of the oracle
   [set]: the stub runs the verified validator with a zeroed default visitor,
   as the generated stubs do, and copies each of [members], a visitor field's
   name and what the oracle calls it, then each of [params] into [out]. It
   returns the consumed prefix, or [-1] for a rejected or out-of-bounds
   frame. *)
let pp_scan_stub ppf ~set i (schema : Wire.Everparse.t) members params =
  Fmt.pf ppf
    "CAMLprim value wire_diff_%s_%d(value buffer, value offset, value length, \
     value out) {@\n"
    set i;
  Fmt.pf ppf "  uint8_t *data; uint64_t len;@\n";
  Fmt.pf ppf
    "  if (!scan_frame(buffer, offset, length, &data, &len)) return \
     Val_long(-1);@\n";
  Fmt.pf ppf "  %sFields f;@\n  memset(&f, 0, sizeof f);@\n"
    (Wire_3d.Private.everparse_name (Wire.Everparse.name schema));
  pp_param_cells ppf params;
  Fmt.pf ppf
    "  uint64_t end = %s(%a(WIRECTX *) &f, NULL, scan_error, data, len, 0);@\n"
    (Wire_3d.Private.validator_name (Wire.Everparse.name schema))
    pp_param_args params;
  Fmt.pf ppf "  if (!scan_ok(end, len)) return Val_long(-1);@\n";
  List.iteri
    (fun k (member, _, _) ->
      Fmt.pf ppf "  Field(out, %d) = Val_long((intnat) f.%s);@\n" k
        (Wire.Private.Everparse.visitor_member member))
    members;
  pp_param_values ppf ~from:(List.length members) params;
  Fmt.pf ppf "  return Val_long((intnat) end);@\n}@\n"

(* The same case through its standalone projection, the default [.3d] output:
   the consumed prefix, or [-1], and each of [params] in [out]. *)
let pp_standalone_stub ppf ~set i (schema : Wire.Everparse.t) params =
  Fmt.pf ppf
    "CAMLprim value wire_diff_%s_standalone_%d(value buffer, value offset, \
     value length, value out) {@\n"
    set i;
  if params = [] then Fmt.pf ppf "  (void)out;@\n";
  Fmt.pf ppf "  uint8_t *data; uint64_t len;@\n";
  Fmt.pf ppf
    "  if (!scan_frame(buffer, offset, length, &data, &len)) return \
     Val_long(-1);@\n";
  pp_param_cells ppf params;
  Fmt.pf ppf "  uint64_t end = %s(%aNULL, scan_error, data, len, 0);@\n"
    (Wire_3d.Private.validator_name (Wire.Everparse.name schema))
    pp_param_args params;
  Fmt.pf ppf "  if (!scan_ok(end, len)) return Val_long(-1);@\n";
  pp_param_values ppf ~from:0 params;
  Fmt.pf ppf "  return Val_long((intnat) end);@\n}@\n"

(* The standalone projection is of the codec under a name of its own, so its
   validator links next to the FFI one. *)
let standalone codec =
  let name =
    "Standalone"
    ^ Wire.Private.Everparse.Raw.(struct_name (struct_of_codec codec))
  in
  Wire.Everparse.project ~mode:`Standalone (Wire.Codec.rename name codec)

(* Every sampled shape the OCaml scanner takes, as the scanner lanes run
   them. *)
let sampled_shapes () =
  List.filter
    (fun (_, Fuzz_gen.Pack g) ->
      match Wire_ocaml.outputs (Fuzz_gen.codec g) with
      | _ -> true
      | exception Invalid_argument _ -> false)
    Diff_ocaml.scan_codecs

(* A sampled shape's reference states its top-level integer fields under
   their OCaml label, so the oracle reads those members under that label. *)
let top_level codec members =
  let top =
    List.filter_map
      (fun (Wire.Private.Types.Field f) -> f.field_name)
      (Wire.Private.Gen.to_struct codec).fields
  in
  List.filter_map
    (fun (name, bits) ->
      if List.mem name top then
        Some (name, Wire.Private.Names.ocaml_label name, bits)
      else None)
    members

let fatal failures =
  List.iter
    (fun (label, message) -> Fmt.epr "diff-gen: FATAL %s: %s@." label message)
    failures;
  if failures <> [] then failwith "a scanned shape has no EverParse validator"

let scan_prelude =
  {|
static void scan_error(const char *s, const char *f, const char *r, uint64_t k,
                       uint8_t *ctx, uint8_t *input, uint64_t pos) {
  (void)s; (void)f; (void)r; (void)k; (void)ctx; (void)input; (void)pos;
}
static int scan_frame(value buffer, value offset, value length,
                      uint8_t **data, uint64_t *len) {
  intnat off = Long_val(offset), n = Long_val(length);
  mlsize_t available = caml_string_length(buffer);
  if (off < 0 || n < 0 || (uintnat)off > available ||
      (uintnat)n > available - (uintnat)off || (uintnat)n > UINT32_MAX)
    return 0;
  *data = (uint8_t *)Bytes_val(buffer) + off;
  *len = (uint64_t)n;
  return 1;
}
static int scan_ok(uint64_t end, uint64_t len) {
  return EverParseIsSuccess(end) && end <= len && end <= (uint64_t)Max_long;
}
|}

(* The oracle [set]: the validators of [units], each the FFI and standalone
   projections of a codec with the visitor members its stub reads and its
   output parameters, in [schema_dir] and [lib<set>validators.a], their stubs
   in [<set>_ffi.c], and [<set>_oracle_index.ml], whose [covered] gives each of
   [entries], a label with the index of its unit, the members it reads, as the
   oracle names them and with their width in bits, its output parameters
   likewise, and the two stubs of its unit. *)
let oracle ~set schema_dir units entries =
  Option.iter
    (fun msg -> fatal [ ("EverParse", msg) ])
    (generate_schemas schema_dir
       (List.concat_map
          (fun (ffi, standalone, _, _) -> [ ffi; standalone ])
          units));
  Wire_stubs.build_codec_archive ~schema_dir
    ~archive:(Fmt.str "lib%svalidators.a" set)
    ();
  let b = Buffer.create 2048 in
  let ppf = Format.formatter_of_buffer b in
  Fmt.pf ppf
    "#include <stdint.h>\n#include <string.h>\n#include <caml/mlvalues.h>\n";
  Fmt.pf ppf "#include \"EverParse.h\"\n";
  List.iter
    (fun ((ffi : Wire.Everparse.t), (standalone : Wire.Everparse.t), _, _) ->
      let base = String.capitalize_ascii (Wire.Everparse.name ffi) in
      Fmt.pf ppf "#include \"%s_Fields.h\"\n#include \"%s.h\"\n" base base;
      Fmt.pf ppf "#include \"%s.h\"\n"
        (String.capitalize_ascii (Wire.Everparse.name standalone)))
    units;
  Fmt.pf ppf "%s" scan_prelude;
  List.iteri
    (fun i (ffi, standalone, members, params) ->
      pp_scan_stub ppf ~set i ffi members params;
      pp_standalone_stub ppf ~set i standalone params)
    units;
  Format.pp_print_flush ppf ();
  Out_channel.with_open_text (set ^ "_ffi.c") (fun oc ->
      output_string oc (Buffer.contents b));
  Out_channel.with_open_text (set ^ "_oracle_index.ml") (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      List.iteri
        (fun i _ ->
          Fmt.pf ppf
            "external scan_%d : bytes -> int -> int -> int array -> int = \
             \"wire_diff_%s_%d\" [@@@@noalloc]\n\
             external standalone_%d : bytes -> int -> int -> int array -> int \
             = \"wire_diff_%s_standalone_%d\" [@@@@noalloc]\n"
            i set i i set i)
        units;
      let units = Array.of_list units in
      Fmt.pf ppf
        "(* Each case's label, the scalar members of its visitor with their \
         width in bits, its output parameters with theirs, the stub of its FFI \
         projection and the stub of its standalone one. *)@\n";
      Fmt.pf ppf "let covered = [\n";
      List.iter
        (fun (label, i) ->
          let _, _, members, params = units.(i) in
          let named =
            Fmt.(list ~sep:(any "; ") (fun ppf (n, w) -> pf ppf "(%S, %d)" n w))
          in
          Fmt.pf ppf "(%S, ([ %a ], [ %a ], scan_%d, standalone_%d));\n" label
            named
            (List.map (fun (_, n, w) -> (n, w)) members)
            named
            (List.map (fun (n, _, w) -> (Diff_codecs.param_output n, w)) params)
            i i)
        entries;
      Fmt.pf ppf "]@.";
      Format.pp_print_flush ppf ())

(* The structured cases, each with its visitor members under their OCaml
   label, as a fold hands them out and the case projects its values. *)
let scanners schema_dir =
  let units =
    List.map
      (fun (Diff_codecs.Scan c) ->
        let schema = Wire.Everparse.project ~mode:`Ffi c.codec in
        ( schema,
          standalone c.codec,
          List.map
            (fun (n, bits) -> (n, Wire.Private.Names.ocaml_label n, bits))
            (scalar_members schema),
          output_params c.codec ))
      Diff_codecs.scan_cases
  in
  Fmt.epr "diff-gen: structured oracle: %d cases@." (List.length units);
  oracle ~set:"scan" schema_dir units
    (List.mapi
       (fun i (Diff_codecs.Scan c) -> (c.label, i))
       Diff_codecs.scan_cases)

(* The sampled shapes, each validator under a name of its own so it links
   next to the fixed pipeline's of the same codec. Shapes with the same
   projections and members under one name, as a [uint64be] and a [float64be]
   have, share one: EverParse would verify the same module twice. A shape the
   scanner takes must project: one that does not is a defect, as an EverParse
   rejection is. *)
let sampled schema_dir =
  let unit_of name codec =
    let codec = Wire.Codec.rename name codec in
    let schema = Wire.Everparse.project ~mode:`Ffi codec in
    ( schema,
      standalone codec,
      top_level codec (scalar_members schema),
      output_params codec )
  in
  let key (ffi, standalone, members, params) =
    let text s = Wire.Private.Everparse.(Raw.to_3d (module_ s)) in
    (text ffi, text standalone, members, params)
  in
  let shapes = sampled_shapes () in
  let keyed, unprojected =
    List.partition_map
      (fun (label, Fuzz_gen.Pack g) ->
        match key (unit_of "Sampled" (Fuzz_gen.codec g)) with
        | k -> Left (label, k, Fuzz_gen.Pack g)
        | exception Invalid_argument message -> Right (label, message))
      shapes
  in
  fatal unprojected;
  let index = Hashtbl.create 97 in
  let units = ref [] in
  let entries =
    List.map
      (fun (label, k, Fuzz_gen.Pack g) ->
        match Hashtbl.find_opt index k with
        | Some i -> (label, i)
        | None ->
            let i = Hashtbl.length index in
            Hashtbl.add index k i;
            units :=
              unit_of (Fmt.str "Sampled%d" i) (Fuzz_gen.codec g) :: !units;
            (label, i))
      keyed
  in
  let units = List.rev !units in
  Fmt.epr "diff-gen: sampled oracle: %d shapes, %d distinct@."
    (List.length shapes) (List.length units);
  oracle ~set:"sampled" schema_dir units entries

let () =
  match Array.to_list Sys.argv with
  | [ _; "--scanners"; schema_dir ] -> scanners schema_dir
  | [ _; "--sampled"; schema_dir ] -> sampled schema_dir
  | [ _; schema_dir ] -> fixed schema_dir
  | _ -> fixed "schemas"
