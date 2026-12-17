(** Fuzz tests for the 3D projection: every registry codec and nested
    composition projects and pretty-prints. With [3d.exe] available and
    [WIRE_3D_BATCH=1], EverParse also verifies the whole registry in both
    projection modes, the C of a few shapes is compiled, and the corpus of each
    codec is replayed against it. *)

open Alcobar

let err_c_compile fmt = Fmt.kstr (fun s -> Error s) fmt

(* Every shape that builds projects and pretty-prints. *)
let pp_cases () =
  List.concat_map
    (fun (name, Fuzz_gen.Pack g) -> Fuzz_gen.everparse_cases name g)
    Fuzz_gen.registry

let nested_pp_cases () =
  Fuzz_gen.everparse_nested_cases "nested(d2)" 2
  @ Fuzz_gen.everparse_nested_cases "nested(d3)" 3
  @ Fuzz_gen.everparse_nested_cases "nested(d4)" 4

let normal_mode () = not (Fuzz_gen.afl_mode ())

(* Every registry shape that builds must verify in both projection modes. The
   set is verified once at module load, one [.3d] module per schema run
   concurrently, since verifying inside a test outlasts alcobar's per-test
   timeout; the run takes minutes, so it waits for [WIRE_3D_BATCH=1]. *)
let batch_requested () = Sys.getenv_opt "WIRE_3D_BATCH" = Some "1"

(* A valid 3D module name per schema, carrying the registry label and the mode
   tag, so a failure names the codec and its projection and the two sweeps
   never write the same file. *)
let batch_module_name i tag label =
  let b = Buffer.create (String.length label + 8) in
  Buffer.add_string b ("S" ^ string_of_int i ^ tag ^ "_");
  String.iter
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
      then Buffer.add_char b c)
    label;
  Buffer.contents b

let batch_enabled () =
  Option.is_some (Wire_3d.tool ()) && normal_mode () && batch_requested ()

(* Every registry entry projected under [mode], each schema named apart from its
   sibling in the other mode. *)
let sweep_schemas ~mode ~tag =
  if not (batch_enabled ()) then []
  else
    Fuzz_gen.registry
    |> List.mapi (fun i (label, Fuzz_gen.Pack g) ->
        let name = batch_module_name i tag label in
        Wire.Everparse.project ~mode (Wire.Codec.rename name (Fuzz_gen.codec g)))

(* Each mode is verified through the writer that emits it, as the two spell an
   enum field differently: the FFI writer ([Wire_3d.Private.batch_check]) as
   its base type with a membership refinement, the standalone writer as the
   named 3D enum. *)
let standalone_check schemas =
  let job (s : Wire.Everparse.t) dir =
    Wire.Everparse.write
      ~mode:(`Standalone (Wire.Everparse.name s))
      ~outdir:dir [ s ];
    match
      Wire_3d.parse_3d ~batch:true ~outdir:dir (Wire.Everparse.filename s)
    with
    | Ok () -> ()
    | Error m -> failwith m
  in
  Wire_3d.Private.pool
    (List.map (fun s -> (Wire.Everparse.name s, job s)) schemas)
  |> Result.map ignore

let run check = function [] -> None | schemas -> Some (check schemas)

(* One sweep: its mode's name, the schemas it covers, and EverParse's verdict on
   them ([None] when the sweep is off). *)
let sweep ~mode ~tag ~check ~name =
  let schemas = sweep_schemas ~mode ~tag in
  (name, schemas, run check schemas)

let sweeps =
  [
    sweep ~mode:`Standalone ~tag:"S" ~check:standalone_check ~name:"standalone";
    sweep ~mode:`Ffi ~tag:"F" ~check:Wire_3d.Private.batch_check ~name:"ffi";
  ]

let verdict_case (name, schemas, result) =
  Option.map
    (fun res ->
      Alcobar.test_case
        (Fmt.str "3d.exe accepts %s (%d schemas)" name (List.length schemas))
        [ const () ]
        (fun () ->
          match res with
          | Ok () -> ()
          | Error m ->
              Alcobar.failf "EverParse rejected a generated schema:\n%s" m))
    result

let extract_cases = List.filter_map verdict_case sweeps

(* {1 The generated C compiles}

   [Wire_3d.Private.generate_c] splices a full-consumption test naming a
   variable EverParse chose into the [<Base>CheckWire<Codec>] wrapper, so a
   verified schema can still give C that does not compile. A few shapes, which
   cover the wrapper kinds (plain, parameterised, variable-size,
   tag-dispatched), go through EverParse and the strict flags of the dune
   rule. *)

let c_compile_labels =
  [
    "uint32be";
    "record";
    "casetype_u8";
    "subcodec_last(record)";
    "repeat(8,uint8)";
    "zeroterm";
    "param_size";
  ]

(* Listing the [.3d] leaves its module name to [Wire_3d]. *)
let sole_3d_base outdir =
  Sys.readdir outdir |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".3d")

let shell cmd =
  let ic = Unix.open_process_in (cmd ^ " 2>&1") in
  let out = In_channel.input_all ic in
  (out, Unix.close_process_in ic)

let c_compiles (Fuzz_gen.Pack g) =
  let outdir = Filename.temp_dir "wire_fuzz3d_cc" "" in
  Fun.protect
    ~finally:(fun () -> Wire_3d.Private.rm_rf outdir)
    (fun () ->
      let name = "fuzzcc" in
      Wire_3d.Private.generate_standalone ~outdir ~name ~package:name
        [ Wire_3d.pack (Fuzz_gen.codec g) ];
      match sole_3d_base outdir with
      | [ file ] -> (
          let base = Filename.remove_extension file in
          let out, status =
            Fmt.kstr shell "cd %s && cc %s %s -c %s.c %sWrapper.c"
              (Filename.quote outdir) Wire_3d.Private.strict_cc_flags
              Wire_3d.Private.everparse_type_defines base base
          in
          match status with Unix.WEXITED 0 -> Ok () | _ -> Error out)
      | files ->
          err_c_compile "expected one .3d in %s, found [%s]" outdir
            (String.concat "; " files))

(* Run at module load, as the sweeps are. *)
let c_compile_results =
  if not (batch_enabled ()) then []
  else
    Fuzz_gen.registry
    |> List.filter (fun (label, _) -> List.mem label c_compile_labels)
    |> List.map (fun (label, packed) -> (label, c_compiles packed))

let c_compile_cases =
  List.map
    (fun (label, res) ->
      Alcobar.test_case ("cc " ^ label)
        [ const () ]
        (fun () ->
          match res with
          | Ok () -> ()
          | Error out ->
              Alcobar.failf "%s: the generated C does not compile:\n%s" label
                out))
    c_compile_results

(* {1 Corpus oracle}

   The differential tests check the generated C against the verdicts
   [Wire_3d.Private.generate_corpus] writes. Each line is replayed here without
   [Wire_3d]'s verdict code: the record decodes, passes its check and spans
   exactly the line's bytes under the line's parameters. *)

let corpus_count = 24

let bytes_of_hex h =
  let nibble = function
    | '0' .. '9' as c -> Char.code c - Char.code '0'
    | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
    | c -> Fmt.invalid_arg "bytes_of_hex: %C is not a hex digit" c
  in
  if String.equal h "-" then Bytes.empty
  else
    Bytes.init
      (String.length h / 2)
      (fun i -> Char.chr ((nibble h.[2 * i] lsl 4) lor nibble h.[(2 * i) + 1]))

(* [name params hex verdict] per line; [params] is "-" or comma separated. *)
let corpus_lines codec =
  let buf = Buffer.create 4096 in
  let ppf = Fmt.with_buffer buf in
  Wire_3d.Private.generate_corpus ~count:corpus_count ppf [ Wire_3d.pack codec ];
  Format.pp_print_flush ppf ();
  Buffer.contents buf |> String.split_on_char '\n'
  |> List.filter_map (fun line ->
      match String.split_on_char ' ' line with
      | [ _; params; hex; verdict ] ->
          let pvals =
            if String.equal params "-" then []
            else List.map int_of_string (String.split_on_char ',' params)
          in
          Some (pvals, hex, String.equal verdict "1")
      | _ -> None)

let input_params codec =
  match
    Wire.Private.Everparse.source
      (Wire.Everparse.project ~mode:`Standalone codec)
  with
  | Some source -> Wire.Private.Everparse.Raw.input_param_names source
  | None -> []

(* Each codec's corpus and input parameters, built once for all its cases:
   [generate_corpus] draws from a fixed seed, and building it in an iteration
   can outlast Alcobar's per-iteration timeout. *)
let corpora = Hashtbl.create 64

let corpus label codec =
  match Hashtbl.find_opt corpora label with
  | Some c -> c
  | None ->
      let c =
        match corpus_lines codec with
        | exception Failure msg -> Error msg
        | lines -> Ok (input_params codec, Array.of_list lines)
      in
      Hashtbl.add corpora label c;
      c

(* One corpus line per iteration, the next one each time, since a line can
   hold a large repeat. *)
let next_line cursor lines =
  let line = lines.(!cursor mod Array.length lines) in
  incr cursor;
  line

let env_of codec pnames pvals =
  match pnames with
  | [] -> None
  | _ ->
      Some
        (List.fold_left2
           (fun env name value ->
             Wire.Private.Param.bind_by_name name value env)
           (Wire.Codec.env codec) pnames pvals)

let record_spans codec env b =
  match Wire.Codec.decode ?env codec b ~off:0 with
  | Error _ -> false
  | Ok _ -> (
      match Wire.View.check ?env codec b ~off:0 with
      | Error _ -> false
      | Ok _ -> Wire.Codec.size_at ?env codec b ~off:0 = Ok (Bytes.length b))

(* Shapes whose corpus would give every line the same verdict, which
   [generate_corpus] refuses; a shape that joins or leaves the set fails its
   case. *)
let no_corpus_seed =
  [
    (* Accepts every buffer. *)
    "all_bytes";
    (* [Private.Everparse.Raw.field_seeds] seeds no per-byte refinement. *)
    "nested(4,byte_array_where4)";
  ]

let corpus_oracle_case (label, Fuzz_gen.Pack g) =
  let codec = Fuzz_gen.codec g in
  let corpus = corpus label codec in
  let cursor = ref 0 in
  Alcobar.test_case ("corpus oracle " ^ label)
    [ const () ]
    (fun () ->
      match corpus with
      | Error msg ->
          if not (List.mem label no_corpus_seed) then
            Alcobar.failf "%s: generate_corpus refused a corpus: %s" label msg
      | Ok (pnames, lines) ->
          if List.mem label no_corpus_seed then
            Alcobar.failf "%s: is seedable now; drop it from [no_corpus_seed]"
              label;
          if Array.length lines > 0 then begin
            let pvals, hex, verdict = next_line cursor lines in
            let env = env_of codec pnames pvals in
            let b = bytes_of_hex hex in
            let spans = record_spans codec env b in
            if not (Bool.equal spans verdict) then
              Alcobar.failf
                "%s: corpus records %b for params [%s] %s, the codec answers %b"
                label verdict
                (String.concat "," (List.map string_of_int pvals))
                hex spans
          end)

(* {1 What a corpus line carries beyond its verdict}

   An accepted buffer must agree with the size and value the codec gives it,
   and a rejected one must name the field that failed. *)

(* Re-encoding an accepted record preserves its value, compared with the
   generator's equality since a padded region re-encodes to other bytes. *)
let reencodes g codec env v sz =
  let buf = Bytes.create sz in
  match Wire.Codec.encode ?env codec v buf ~off:0 with
  | exception exn when Wire.Private.Types.is_parse_error exn ->
      Fmt.kstr
        (fun s -> Some s)
        "re-encoding raised %a" Wire.Error.pp
        (Wire.Private.Types.parse_error_of exn)
  | () -> (
      match Wire.Codec.decode ?env codec buf ~off:0 with
      | Error e ->
          Fmt.kstr
            (fun s -> Some s)
            "re-encoded bytes no longer decode: %a" Wire.Error.pp e
      | Ok v' ->
          if Fuzz_gen.equal g v v' then None
          else Some "re-encoding does not preserve the value")

(* An accepted record: [Codec.size] is the buffer's length, and the value
   survives a round trip. *)
let accepted_agrees g codec env b =
  match Wire.Codec.decode ?env codec b ~off:0 with
  | Error _ -> None
  | Ok v -> (
      let len = Bytes.length b in
      match Wire.Codec.size ?env codec v with
      | exception Invalid_argument m ->
          Fmt.kstr
            (fun s -> Some s)
            "Codec.size refused an accepted record: %s" m
      | sz when not (Int.equal sz len) ->
          Fmt.kstr
            (fun s -> Some s)
            "Codec.size answers %d for a %d byte record" sz len
      | sz -> reencodes g codec env v sz)

(* A rejected record: the offset lies in the buffer, and a failure about a
   field's value names that field; other kinds may come from an anonymous
   position with an empty path. *)
let rejection_is_attributed codec env b =
  let len = Bytes.length b in
  match Wire.Codec.decode ?env codec b ~off:0 with
  | Ok _ -> None
  | Error e -> (
      if e.Wire.Error.at < 0 || e.Wire.Error.at > len then
        Fmt.kstr
          (fun s -> Some s)
          "reports offset %d outside a %d byte buffer, for %a at [%s]"
          e.Wire.Error.at len Wire.Error.pp_kind e.Wire.Error.kind
          (String.concat "/" e.Wire.Error.field)
      else
        match e.Wire.Error.kind with
        | Wire.Error.Invalid_tag _ | Wire.Error.Invalid_enum _
        | Wire.Error.Value_out_of_range _
          when List.compare_length_with e.Wire.Error.field 0 = 0 ->
            Fmt.kstr
              (fun s -> Some s)
              "blames no field for %a" Wire.Error.pp_kind e.Wire.Error.kind
        | _ -> None)

let corpus_property_case (label, Fuzz_gen.Pack g) =
  let codec = Fuzz_gen.codec g in
  let corpus = corpus label codec in
  let cursor = ref 0 in
  Alcobar.test_case
    ("corpus properties " ^ label)
    [ const () ]
    (fun () ->
      match corpus with
      | Error _ -> ()
      | Ok (_, [||]) -> ()
      | Ok (pnames, lines) -> (
          let pvals, hex, verdict = next_line cursor lines in
          let env = env_of codec pnames pvals in
          let b = bytes_of_hex hex in
          let check =
            if verdict then accepted_agrees g codec env b
            else rejection_is_attributed codec env b
          in
          match check with
          | None -> ()
          | Some msg -> Alcobar.failf "%s: %s (on %s)" label msg hex))

let corpus_property_cases () =
  if not (normal_mode ()) then []
  else List.map corpus_property_case Fuzz_gen.registry

let corpus_cases () =
  if not (normal_mode ()) then []
  else List.map corpus_oracle_case Fuzz_gen.registry

let suite =
  if Fuzz_gen.afl_mode () then
    ("everparse", Fuzz_gen.afl_everparse_cases "everparse")
  else
    ( "everparse",
      pp_cases () @ nested_pp_cases () @ corpus_cases ()
      @ corpus_property_cases () @ extract_cases @ c_compile_cases )
