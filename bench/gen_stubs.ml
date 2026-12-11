(** Generate EverParse schemas and benchmark infrastructure.

    Usage: gen_stubs.exe <schema_dir>

    1. Generates .3d files with output pattern (extern callbacks). 2. Runs
    EverParse to produce C validators. 3. Writes the default [<Name>_Fields]
    visitor (typed struct + switch dispatchers) and the FFI parse / timed-loop C
    stubs that consume it. *)

let ml_only = Array.length Sys.argv > 1 && Sys.argv.(1) = "--ml-only"
let schema_dir = if Array.length Sys.argv > 1 then Sys.argv.(1) else "schemas"

(* Keep full schemas for the optional scenario-benchmark tier. *)
let structs =
  Demo_bench_cases.projection_structs
  @ [ Space.clcw_struct; Space.packet_struct; Space.tm_frame_struct ]

(* Variable-size schemas whose validator and default visitor only C benchmark
   loops use (bench/rust/everparse): archived with the others, no OCaml stub. *)
let c_only_structs =
  [
    Wire.Private.Everparse.Raw.struct_of_codec Packet_stack.codec;
    Wire.Private.Everparse.Raw.struct_of_codec Packet_stack.capture;
  ]

let struct_size s =
  match Wire.Private.Everparse.Raw.struct_size s with
  | Some n -> n
  | None ->
      Fmt.failwith "benchmark schema %s has variable-length fields"
        (Wire.Private.Everparse.Raw.struct_name s)

let projection_structs = Demo_bench_cases.projection_structs

(* Projection pair for a struct: a reader per kind of field, extracting the
   field through the stubs [S] when the kind matches and a no-op constant
   otherwise. *)
let projection_strings ~is_proj ~field_kinds =
  let zero_int = "(fun _ _ -> 0)" and zero_int64 = "(fun _ _ -> 0L)" in
  if not is_proj then (zero_int, zero_int64)
  else
    match field_kinds with
    | [ (_, Wire.Private.Everparse.Raw.Int64) ] ->
        ( zero_int,
          "(fun b off -> Result.value ~default:0L (S.decode_k Fun.id b ~off))"
        )
    | [ _ ] ->
        ( "(fun b off -> Result.value ~default:0 (S.decode_k Fun.id b ~off))",
          zero_int64 )
    | _ -> (zero_int, zero_int64)

(* [ffi_parse] uses [decode_k] directly (the single C entry point) with a
   no-op continuation. The record-returning [decode] adds an extra C-to-OCaml
   callback hop just to build a record we'd then discard; the bench measures
   pure validation cost, so skip it. *)
let noop_continuation ~n_args =
  "(fun " ^ String.concat " " (List.init n_args (fun _ -> "_")) ^ " -> ())"

(* The registry applies each schema's stubs to the codec its caller passes:
   the codec a refused record's error comes from. *)
let generate_stub_registry ppf structs projection_structs =
  let pr fmt = Fmt.pf ppf fmt in
  let all_structs = structs @ projection_structs in
  pr "type stubs = {\n";
  pr "  check : bytes -> bool;\n";
  pr "  ffi_parse : bytes -> int -> unit;\n";
  pr "  loop : bytes -> int -> int -> int;\n";
  pr "  projected_int : bytes -> int -> int;\n";
  pr "  projected_int64 : bytes -> int -> int64;\n";
  pr "}\n\n";
  pr "let stubs_of_name (type r) name (codec : r Wire.Codec.t) =\n";
  pr "  let module C = struct\n";
  pr "    type nonrec r = r\n\n";
  pr "    let codec = codec\n";
  pr "  end in\n";
  pr "  match name with\n";
  List.iter
    (fun s ->
      let name = Wire.Private.Everparse.Raw.struct_name s in
      let lower = String.lowercase_ascii name in
      let is_proj =
        List.exists
          (fun p -> Wire.Private.Everparse.Raw.struct_name p = name)
          projection_structs
      in
      let field_kinds = Wire.Private.Everparse.Raw.field_kinds s in
      let proj_int, proj_int64 = projection_strings ~is_proj ~field_kinds in
      let n_args =
        List.length
          (Wire.Private.Everparse.Raw.field_kinds
             (List.find
                (fun p -> Wire.Private.Everparse.Raw.struct_name p = name)
                all_structs))
      in
      let cont = noop_continuation ~n_args in
      pr
        "  | %S ->\n\
        \      let module S = %s.Make (C) in\n\
        \      { check = %s_check; ffi_parse = (fun b off -> ignore \
         (S.decode_k %s b ~off)); loop = %s_loop; projected_int = %s; \
         projected_int64 = %s }\n"
        name
        (Wire_stubs.Private.module_name s)
        lower cont lower proj_int proj_int64)
    structs;
  pr "  | name -> failwith (\"C_stubs: unknown schema \" ^ name)\n"

let generate_ml oc =
  output_string oc (Wire_stubs.Private.to_ml_stubs structs);
  let ppf = Format.formatter_of_out_channel oc in
  let pr fmt = Fmt.pf ppf fmt in
  List.iter
    (fun s ->
      let lower =
        String.lowercase_ascii (Wire.Private.Everparse.Raw.struct_name s)
      in
      pr "external %s_check : bytes -> bool = \"caml_wire_%s_check\"\n\n" lower
        lower)
    structs;
  pr "(* Timed C benchmark loops *)\n\n";
  List.iter
    (fun s ->
      let lower =
        String.lowercase_ascii (Wire.Private.Everparse.Raw.struct_name s)
      in
      pr "external %s_loop : bytes -> int -> int -> int = \"ep_loop_%s\"\n\n"
        lower lower)
    structs;
  pr "\n(* Per-schema stub registry *)\n\n";
  generate_stub_registry ppf structs projection_structs;
  Format.pp_print_flush ppf ()

let generate_c oc =
  output_string oc (Wire_stubs.Private.to_c_stubs structs);
  let ppf = Format.formatter_of_out_channel oc in
  let pr fmt = Fmt.pf ppf fmt in
  pr "\n/* -- Timed C benchmark loops -- */\n\n";
  pr "#include \"bench_common.h\"\n\n";
  List.iter
    (fun s ->
      let name = Wire.Private.Everparse.Raw.struct_name s in
      let ep = Wire_3d.Private.everparse_name name in
      let validator = Wire_3d.Private.validator_name name in
      let lower = String.lowercase_ascii name in
      let n_fields = List.length (Wire.Private.Everparse.Raw.field_names s) in
      ignore n_fields;
      pr "CAMLprim value caml_wire_%s_check(value v_buf) {\n" lower;
      pr "  CAMLparam1(v_buf);\n";
      pr "  uint8_t *data = (uint8_t *)Bytes_val(v_buf);\n";
      pr "  uint32_t len = caml_string_length(v_buf);\n";
      pr "  %sFields ctx = {0};\n" ep;
      pr "  uint64_t r = %s((WIRECTX *) &ctx, NULL, bench_err, data, len, 0);\n"
        validator;
      pr "  CAMLreturn(Val_bool(EverParseIsSuccess(r)));\n";
      pr "}\n\n";
      let item_size = struct_size s in
      pr "CAMLprim value ep_loop_%s(value v_buf, value v_off, value v_n) {\n"
        lower;
      pr "  CAMLparam3(v_buf, v_off, v_n);\n";
      pr "  uint8_t *buf = (uint8_t *)Bytes_val(v_buf) + Int_val(v_off);\n";
      pr "  uint32_t len = caml_string_length(v_buf) - Int_val(v_off);\n";
      pr "  const uint32_t item_size = %d;\n" item_size;
      pr "  const uint32_t n_items = len / item_size;\n";
      pr "  int count = Int_val(v_n);\n";
      pr "  volatile uint64_t result = 0;\n";
      pr "  if (n_items == 0) CAMLreturn(Val_int(0));\n";
      pr "  %sFields ctx = {0};\n" ep;
      pr "  int64_t t0 = now_ns();\n";
      pr "  for (int i = 0; i < count; i++) {\n";
      pr "    uint8_t *item = buf + ((uint32_t)i %% n_items) * item_size;\n";
      pr
        "    result = %s((WIRECTX *) &ctx, NULL, bench_err, item, item_size, 0);\n"
        validator;
      pr "  }\n";
      pr "  (void)result;\n";
      pr "  int64_t t1 = now_ns();\n";
      pr "  CAMLreturn(Val_int(t1 - t0));\n";
      pr "}\n\n")
    structs;
  Format.pp_print_flush ppf ()

let () =
  if ml_only then generate_ml stdout
  else begin
    let schemas =
      List.map
        (Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi)
        (structs @ c_only_structs)
    in

    (* 1. Generate .3d *)
    Wire_3d.Private.generate_3d ~outdir:schema_dir schemas;

    (* 2. Run EverParse, then write default ExternalTypedefs + _Fields visitor *)
    let quiet = Sys.getenv_opt "EVERPARSE_VERBOSE" = None in
    Wire_3d.Private.run_everparse ~quiet ~outdir:schema_dir schemas;
    Wire_3d.Private.write_external_typedefs ~outdir:schema_dir schemas;
    Wire_3d.Private.write_fields ~outdir:schema_dir schemas;

    (* 3. Generate c_stubs.c *)
    let oc = open_out "c_stubs.c" in
    generate_c oc;
    close_out oc;

    (* 4. Archive the per-codec validators so c_stubs.c (headers only) and the
       per-bench app C link against them as separate translation units. *)
    (* With the optimisation the C stubs get, not [cc]'s default [-O0]: these
       are the validators the benchmarks time. *)
    Wire_stubs.build_codec_archive ~cflags:[ "-O2" ] ~schema_dir
      ~archive:"libbenchcodecs.a" ();

    Fmt.pr "Generated %d schemas in %s/@." (List.length schemas) schema_dir;
    Fmt.pr "Generated c_stubs.c and libbenchcodecs.a@."
  end
