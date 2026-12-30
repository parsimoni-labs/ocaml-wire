(** Tests of Wire_stubs, the OCaml FFI stub generator. Each generated ML stub is
    compiled with ocamlfind. *)

open Wire
open Wire.Private.Everparse.Raw

let contains ~sub s = Re.execp (Re.compile (Re.str sub)) s

(** [compile_ml_stub ml] compiles [ml] and fails the case if it does not. *)
let compile_ml_stub ml =
  let dir = Filename.temp_dir "wire_stub_test" "" in
  let ml_path = Filename.concat dir "stub.ml" in
  let cmi_path = Filename.concat dir "stub.cmi" in
  let oc = open_out ml_path in
  output_string oc ml;
  close_out oc;
  let cmd =
    Fmt.str "ocamlfind ocamlc -package wire -c %s -o %s 2>&1" ml_path cmi_path
  in
  let ic = Unix.open_process_in cmd in
  let output = In_channel.input_all ic in
  let status = Unix.close_process_in ic in
  (try Sys.remove ml_path with Sys_error _ -> ());
  (try Sys.remove cmi_path with Sys_error _ -> ());
  (try
     Sys.remove
       (Filename.concat dir
          (Filename.chop_extension (Filename.basename ml_path) ^ ".cmo"))
   with Sys_error _ -> ());
  (try Sys.rmdir dir with Sys_error _ | Unix.Unix_error _ -> ());
  match status with
  | Unix.WEXITED 0 -> ()
  | _ -> Alcotest.failf "stub compilation failed:\n%s\nGenerated:\n%s" output ml

(** [check_struct s] compiles both [to_ml_stub s] and [to_ml_stubs [ s ]]. *)
let check_struct s =
  let single = Wire_stubs.Private.to_ml_stub s in
  let multi = Wire_stubs.Private.to_ml_stubs [ s ] in
  compile_ml_stub single;
  compile_ml_stub multi;
  Alcotest.(check bool)
    "single has decode" true
    (contains ~sub:"val decode :" single);
  Alcotest.(check bool)
    "multi has decode" true
    (contains ~sub:"val decode :" multi)

(* No params *)

let test_no_params () =
  check_struct
    (struct_ "SimpleHeader"
       [ field "version" uint8; field "length" uint16; field "flags" uint8 ])

let test_single_field () = check_struct (struct_ "Tiny" [ field "x" uint8 ])

let test_bitfield_struct () =
  check_struct
    (struct_ "BitFields"
       [
         field "a" (bits ~width:3 U8);
         field "b" (bits ~width:5 U8);
         field "c" (bits ~width:16 U32be);
       ])

let test_many_fields () =
  check_struct
    (struct_ "Wide"
       [
         field "a" uint8;
         field "b" uint16be;
         field "c" uint32be;
         field "d" uint8;
         field "e" uint16be;
         field "f" uint32be;
         field "g" uint8;
         field "h" uint16be;
       ])

(* Input params only *)

let test_one_input () =
  check_struct
    (param_struct "OneInput" [ param "limit" uint8 ] [ field "x" uint8 ])

let test_two_inputs () =
  check_struct
    (param_struct "TwoInputs"
       [ param "lo" uint8; param "hi" uint16be ]
       [ field "x" uint8 ])

(* Output params only *)

let test_one_output () =
  check_struct
    (param_struct "OneOutput"
       [ mutable_param "out" uint16be ]
       [ field "x" uint8 ])

let test_two_outputs () =
  check_struct
    (param_struct "TwoOutputs"
       [ mutable_param "out_a" uint8; mutable_param "out_b" uint16be ]
       [ field "x" uint8 ])

(* Mixed input + output *)

let test_mixed () =
  check_struct
    (param_struct "Mixed"
       [ param "max_len" uint16be; mutable_param "out_len" uint16be ]
       [ field "Length" uint16be ])

let test_mixed_many () =
  check_struct
    (param_struct "MixedMany"
       [
         param "a" uint8;
         param "b" uint8;
         mutable_param "out_a" uint8;
         mutable_param "out_b" uint16be;
       ]
       [ field "x" uint8 ])

(* More than five arguments, the bytecode path *)

let test_many_params_bytecode () =
  check_struct
    (param_struct "ManyParams"
       [
         param "a" uint8;
         param "b" uint8;
         param "c" uint8;
         param "d" uint8;
         param "e" uint8;
         mutable_param "out" uint8;
       ]
       [ field "x" uint8 ])

let test_exactly_five_args () =
  (* A decode stub takes bytes alone, whatever the parameters. *)
  let s =
    param_struct "FiveArgs"
      [ param "a" uint8; param "b" uint8; param "c" uint8; param "d" uint8 ]
      [ field "x" uint8 ]
  in
  check_struct s

let test_six_args () =
  (* A decode stub takes bytes alone, whatever the parameters. *)
  let s =
    param_struct "SixArgs"
      [
        param "a" uint8;
        param "b" uint8;
        param "c" uint8;
        param "d" uint8;
        param "e" uint8;
      ]
      [ field "x" uint8 ]
  in
  check_struct s

(* Bitfield params *)

let test_bitfield_param () =
  check_struct
    (param_struct "BfParam"
       [ param "mask" (bits ~width:4 U8) ]
       [ field "v" uint8 ])

(* Multiple structs in one to_ml_stubs call *)

let test_multiple_structs () =
  let s1 = struct_ "Foo" [ field "x" uint8 ] in
  let s2 = struct_ "Bar" [ field "y" uint16be ] in
  let s3 = param_struct "Baz" [ param "limit" uint8 ] [ field "z" uint32be ] in
  let ml = Wire_stubs.Private.to_ml_stubs [ s1; s2; s3 ] in
  compile_ml_stub ml;
  Alcotest.(check bool) "has foo" true (contains ~sub:"module Foo :" ml);
  Alcotest.(check bool) "has bar" true (contains ~sub:"module Bar :" ml);
  Alcotest.(check bool) "has baz" true (contains ~sub:"module Baz :" ml)

(* C stubs, checked as text: they need the EverParse headers to compile *)

let test_c_stubs_no_params () =
  let s =
    struct_ "SimpleHeader"
      [ field "version" uint8; field "length" uint16; field "flags" uint8 ]
  in
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  Alcotest.(check bool)
    "has decode" true
    (contains ~sub:"caml_wire_simpleheader_decode" c);
  Alcotest.(check bool)
    "has error handler" true
    (contains ~sub:"simpleheader_err" c);
  Alcotest.(check bool)
    "uses generated Wire-prefixed validator" true
    (contains ~sub:"ValidateWire" c);
  Alcotest.(check bool) "has EverParse.h" true (contains ~sub:"EverParse.h" c)

let test_c_stubs_with_params () =
  let s =
    param_struct "Bounded"
      [ param "max_len" uint16be; mutable_param "out_len" uint16be ]
      [ field "Length" uint16be ]
  in
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  Alcotest.(check bool)
    "has decode" true
    (contains ~sub:"caml_wire_bounded_decode" c);
  Alcotest.(check bool) "has WIRECTX" true (contains ~sub:"WIRECTX" c);
  Alcotest.(check bool) "has error handler" true (contains ~sub:"bounded_err" c)

let test_normalised_fields_name () =
  let s = struct_ "CLCWReport" [ field "x" uint8 ] in
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  Alcotest.(check bool)
    "uses EverParse-normalised <Name>Fields type" true
    (contains ~sub:"ClcwreportFields" c);
  Alcotest.(check bool)
    "does not reference the raw-name Fields type" false
    (contains ~sub:"CLCWReportFields" c)

let test_c_stubs_many_params () =
  let s =
    param_struct "ManyParams"
      [
        param "a" uint8;
        param "b" uint8;
        param "c" uint8;
        param "d" uint8;
        param "e" uint8;
        mutable_param "out" uint8;
      ]
      [ field "x" uint8 ]
  in
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  Alcotest.(check bool)
    "has decode" true
    (contains ~sub:"caml_wire_manyparams_decode" c);
  Alcotest.(check bool) "has WIRECTX" true (contains ~sub:"WIRECTX" c)

let test_c_stubs_bounds_check () =
  let s =
    struct_ "SimpleHeader" [ field "version" uint8; field "length" uint16 ]
  in
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  Alcotest.(check bool)
    "refuses a negative offset or window" true
    (contains ~sub:"if (off < 0 || win < 0" c);
  Alcotest.(check bool)
    "never raises on an offset" false
    (contains ~sub:"caml_invalid_argument" c);
  Alcotest.(check bool)
    "refuses a window past the buffer" true
    (contains ~sub:"(mlsize_t) win > buf_len - (mlsize_t) off" c);
  Alcotest.(check bool)
    "answers a refused record, never raises Failure" false
    (contains ~sub:"caml_failwith" c);
  Alcotest.(check bool)
    "no unchecked length subtraction remains" false
    (contains ~sub:"caml_string_length(v_buf) - Int_val(v_off)" c)

(* The values passed to [caml_callbackN] are boxed one by one
   ([caml_copy_int64], [caml_copy_double]) and each box can trigger a minor
   collection, so the array holding them is a registered root block. *)
let test_c_stubs_callback_args_rooted () =
  let s =
    struct_ "Quad"
      [
        field "a" uint64be;
        field "b" uint64be;
        field "c" uint64be;
        field "d" uint64be;
      ]
  in
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  Alcotest.(check bool)
    "callback arguments live in a CAMLlocalN root block" true
    (contains ~sub:"CAMLlocalN(args, 4)" c);
  Alcotest.(check bool)
    "no unrooted value array" false
    (contains ~sub:"value args[" c);
  let index sub = Re.Group.start (Re.exec (Re.compile (Re.str sub)) c) 0 in
  Alcotest.(check bool)
    "roots registered before the first allocation" true
    (index "CAMLlocalN(args, 4)" < index "caml_copy_int64")

(* to_ml_stub_name *)

let test_name_camel () =
  Alcotest.(check string)
    "camel" "simple_header"
    (Wire_stubs.Private.to_ml_stub_name
       (struct_ "SimpleHeader" [ field "x" uint8 ]))

let test_name_allcaps () =
  Alcotest.(check string)
    "allcaps" "c_l_c_w"
    (Wire_stubs.Private.to_ml_stub_name (struct_ "CLCW" [ field "x" uint8 ]))

let test_name_single () =
  Alcotest.(check string)
    "single" "foo"
    (Wire_stubs.Private.to_ml_stub_name (struct_ "Foo" [ field "x" uint8 ]))

(* Field names *)

let rejects what subs f =
  match f () with
  | _ -> Alcotest.failf "%s: accepted" what
  | exception Invalid_argument msg ->
      List.iter
        (fun sub ->
          if not (contains ~sub msg) then
            Alcotest.failf "%s: %S does not mention %S" what msg sub)
        subs

(* The record labels fold case, so two field names can spell one label: [X]
   and [x] are [x] and [x_2], as the generated module labels them, past a
   label another field has ([X_2] is [x_2], so [x] is [x_3]). The keyword
   escape is injective: [done] and [done_] are [done_] and [done__]. *)
let test_ml_labels_apart () =
  let labels what names want =
    let s = struct_ "Apart" (List.map (fun n -> field n uint8) names) in
    check_struct s;
    let ml = Wire_stubs.Private.to_ml_stubs [ s ] in
    Alcotest.(check bool)
      (what ^ ": the record") true
      (contains
         ~sub:
           (Fmt.str "type t = { %s }"
              (String.concat "; " (List.map (fun l -> l ^ " : int") want)))
         ml);
    let c = Wire_stubs.Private.to_c_stubs [ s ] in
    List.iter
      (fun n ->
        Alcotest.(check bool)
          (Fmt.str "%s: reads member %s" what n)
          true
          (contains ~sub:("fields." ^ n ^ ")") c))
      names
  in
  labels "X and x" [ "X"; "x" ] [ "x"; "x_2" ];
  labels "past X_2" [ "X"; "x"; "X_2" ] [ "x"; "x_3"; "x_2" ];
  labels "done and done_" [ "done"; "done_" ] [ "done_"; "done__" ];
  labels "Done and done" [ "Done"; "done" ] [ "done_"; "done__2" ]

(* A path can spell a field's name: [ip.src] flattens to the member [ip_src],
   so the field [ip_src] after it is the member [ip_src_2], which the C reads
   for the label [ip_src]. *)
let test_spelled_member () =
  let c =
    Wire_stubs.Private.to_c_stubs
      [ Wire.Private.Everparse.Raw.struct_of_codec Stub_codecs.Spelled.codec ]
  in
  Alcotest.(check bool)
    "reads ip_src_2" true
    (contains ~sub:"args[1] = Val_long(fields.ip_src_2);" c);
  Alcotest.(check bool) "not ip_src" false (contains ~sub:"fields.ip_src)" c)

(* A label that is a keyword of OCaml, or of OxCaml, is escaped, so the stub
   compiles on either compiler; the C side reads the visitor member, which escapes
   C's keywords on its own. *)
let test_keyword_fields () =
  let s =
    struct_ "Kw"
      [
        field "done" uint8;
        field "effect" uint8;
        field "local_" uint8;
        field "int" uint8;
        field "typeof" uint8;
      ]
  in
  check_struct s;
  let ml = Wire_stubs.Private.to_ml_stubs [ s ] in
  List.iter
    (fun l ->
      Alcotest.(check bool) ("label " ^ l) true (contains ~sub:(l ^ " :") ml))
    [ "done_"; "effect_"; "local__"; "int"; "typeof" ];
  let c = Wire_stubs.Private.to_c_stubs [ s ] in
  List.iter
    (fun m ->
      Alcotest.(check bool)
        ("reads member " ^ m) true
        (contains ~sub:("fields." ^ m ^ ")") c))
    [ "done"; "effect"; "local_"; "int_"; "typeof_" ]

(* A codec's name, capitalised, is the module of its stubs, which no keyword
   spells: [Type] is the module [Type]. A name that starts with no letter
   gives no module. *)
let test_keyword_codec_name () =
  let s = struct_ "Type" [ field "x" uint8 ] in
  check_struct s;
  Alcotest.(check bool)
    "module Type" true
    (contains ~sub:"module Type :" (Wire_stubs.Private.to_ml_stubs [ s ]));
  rejects "_type" [ "\"_type\"" ] (fun () ->
      Wire_stubs.Private.to_ml_stubs [ struct_ "_type" [ field "x" uint8 ] ])

(* Two codecs whose names fold to one are one stub module and one C stub. *)
let test_codec_names_clash () =
  let both a b =
    let structs = List.map (fun n -> struct_ n [ field "x" uint8 ]) [ a; b ] in
    let subs = [ Fmt.str "%S" a; Fmt.str "%S" b ] in
    rejects
      (a ^ " and " ^ b)
      subs
      (fun () -> Wire_stubs.Private.to_ml_stubs structs);
    rejects
      (a ^ " and " ^ b ^ " (C)")
      subs
      (fun () -> Wire_stubs.Private.to_c_stubs structs)
  in
  both "foo" "FOO";
  both "FooBar" "Foobar";
  let structs =
    List.map (fun n -> struct_ n [ field "x" uint8 ]) [ "Type"; "Type_" ]
  in
  let ml = Wire_stubs.Private.to_ml_stubs structs in
  compile_ml_stub ml;
  Alcotest.(check bool)
    "Type and Type_ apart" true
    (contains ~sub:"module Type :" ml && contains ~sub:"module Type_ :" ml);
  ignore (Wire_stubs.Private.to_c_stubs structs)

(* End to end: generate, run EverParse, compile the C and the ML, call *)

let has_3d = Option.is_some (Wire_3d.tool ())

let run cmd =
  let ic = Unix.open_process_in (cmd ^ " 2>&1") in
  let output = In_channel.input_all ic in
  let status = Unix.close_process_in ic in
  match status with
  | Unix.WEXITED 0 -> ()
  | _ -> Alcotest.failf "command failed: %s\n%s" cmd output

let write_file path contents =
  let oc = open_out path in
  output_string oc contents;
  close_out oc

(* [build_codec_archive] writes each object in the current directory, so a
   unit that does not compile must not leave the objects built before it
   there. *)
let test_archive_failed_unit () =
  let dir = Filename.temp_dir "wire_archive" "" in
  let built = "wire_archive_a.codec.o" in
  Fun.protect
    ~finally:(fun () ->
      Wire_3d.Private.rm_rf dir;
      if Sys.file_exists built then Sys.remove built)
    (fun () ->
      write_file
        (Filename.concat dir "wire_archive_a.c")
        "int wire_archive_a(void) { return 0; }\n";
      write_file
        (Filename.concat dir "wire_archive_b.c")
        "int wire_archive_b(void) { return }\n";
      let archive = Filename.concat dir "libwire_archive.a" in
      (match Wire_stubs.build_codec_archive ~schema_dir:dir ~archive () with
      | () -> Alcotest.fail "archived a unit that does not compile"
      | exception Failure _ -> ());
      Alcotest.(check bool)
        "no object of the unit that compiled is left" false
        (Sys.file_exists built))

let capture cmd =
  let ic = Unix.open_process_in (cmd ^ " 2>/dev/null") in
  let output = In_channel.input_all ic in
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> Some (String.trim output)
  | _ -> None

(* The GC stress test links the debug runtime, which poisons the minor heap
   it has just collected, so an unrooted argument reads back wrong. A switch
   built without the debug runtime skips the test. *)
let has_debug_runtime =
  match capture "ocamlopt -config-var standard_library" with
  | Some dir -> Sys.file_exists (Filename.concat dir "libasmrund.a")
  | None -> false

(** [e2e ~name ~codecs ~test_ml ()] generates the stubs of [codecs], links them
    with [stub_codecs.ml] and [test_ml], a program that exits 0 when its checks
    pass, and runs it. [ocamlopt_flags] extend the link command and [run_env]
    prefixes the run. *)
let e2e ?(ocamlopt_flags = "") ?(run_env = "") ~name ~codecs ~test_ml () =
  if not has_3d then ()
  else begin
    let dir = Filename.temp_dir ("wire_e2e_" ^ name) "" in
    (* 1. Generate .3d and run EverParse *)
    let schemas =
      List.map
        (fun p ->
          let (Wire_3d.Private.Pack c) = Wire_3d.Private.unpack p in
          Wire.Everparse.project ~mode:`Ffi c)
        codecs
    in
    Wire_3d.Private.generate_3d ~outdir:dir schemas;
    Wire_3d.Private.run_everparse ~outdir:dir schemas;
    (* 2. Generate C and ML stubs *)
    Wire_stubs.generate ~schema_dir:dir ~outdir:dir codecs;
    write_file
      (Filename.concat dir "stub_codecs.ml")
      (In_channel.with_open_bin "stub_codecs.ml" In_channel.input_all);
    write_file (Filename.concat dir "main.ml") test_ml;
    (* 3. Compile. [wire_ffi.c] includes only the headers, and each validator
       and [_Fields] visitor is its own translation unit. [<Name>Wrapper.c] is
       left out: it calls a [<Name>EverParseError] the stubs never provide. *)
    let cmd =
      Fmt.str
        "cd %s && ocamlfind ocamlopt -package wire,wire.stubs -linkpkg %s \
         -ccopt '-I %s' $(ls *.c | grep -v Wrapper) stub_codecs.ml stubs.ml \
         main.ml -o test_e2e 2>&1"
        dir ocamlopt_flags dir
    in
    run cmd;
    (* 4. Run *)
    Fmt.kstr run "%s %s" run_env (Filename.concat dir "test_e2e")
  end

(* [Foo2Bar] and [myField] check the C names the stubs call against the ones
   EverParse emits: a capital after a digit, and a lower-case first letter. *)
let test_e2e_no_params () =
  List.iter
    (fun label ->
      e2e ~name:label
        ~codecs:[ Wire_3d.pack (Stub_codecs.named label) ]
        ~test_ml:
          (Fmt.str
             {|module S = Stubs.%s.Make (struct
  type r = Wire.UInt8.t * Wire.UInt16.t

  let codec = Stub_codecs.named %S
end)

let () =
  let buf = Bytes.create 3 in
  Bytes.set_uint8 buf 0 1;
  Bytes.set_uint16_be buf 1 42;
  let r = Result.get_ok (S.decode buf ~off:0) in
  assert (r.Stubs.%s.version = 1);
  assert (r.Stubs.%s.length = 42)
|}
             (String.capitalize_ascii label)
             label
             (String.capitalize_ascii label)
             (String.capitalize_ascii label))
        ())
    [ "TestHeader"; "Foo2Bar"; "myField" ]

(* Fields whose names lower-case alike, and a keyword beside its escape: the
   C reads the members [X], [x], [done] and [done_] the visitor holds, and the
   stub hands them as [x], [x_2], [done_] and [done__]. *)
let test_e2e_folded () =
  e2e ~name:"Folded"
    ~codecs:[ Wire_3d.pack Stub_codecs.Folded.codec ]
    ~test_ml:
      {|module S = Stubs.Folded.Make (Stub_codecs.Folded)

let () =
  let buf = Bytes.of_string "\001\002\003\004" in
  let r = Result.get_ok (S.decode buf ~off:0) in
  assert (r.Stubs.Folded.x = 1);
  assert (r.Stubs.Folded.x_2 = 2);
  assert (r.Stubs.Folded.done_ = 3);
  assert (r.Stubs.Folded.done__ = 4)
|}
    ()

(* A field after a codec one of whose paths spells its name: the stub reads
   the member [ip_src_2], the field's, not [ip_src], the nested [ip.src]. *)
let test_e2e_spelled () =
  e2e ~name:"Spelled"
    ~codecs:[ Wire_3d.pack Stub_codecs.Spelled.codec ]
    ~test_ml:
      {|module S = Stubs.Spelled.Make (Stub_codecs.Spelled)

let () =
  let buf = Bytes.of_string "\001\002\003" in
  let r = Result.get_ok (S.decode buf ~off:0) in
  assert (r.Stubs.Spelled.ip = 0);
  assert (r.Stubs.Spelled.ip_src = 3)
|}
    ()

let test_e2e_offset_bounds () =
  e2e ~name:"OffsetHeader"
    ~codecs:[ Wire_3d.pack Stub_codecs.Offset_header.codec ]
    ~test_ml:
      {|module S = Stubs.OffsetHeader.Make (Stub_codecs.Offset_header)

let () =
  let buf = Bytes.create 3 in
  Bytes.set_uint8 buf 0 1;
  Bytes.set_uint16_be buf 1 42;
  (* in-range decode still works *)
  let r = Result.get_ok (S.decode buf ~off:0) in
  assert (r.Stubs.OffsetHeader.version = 1);
  assert (r.Stubs.OffsetHeader.length = 42);
  (* off past the end is input: the end of input, not an OOB read *)
  (match S.decode buf ~off:4 with
   | Error { Wire.Error.at = 4; _ } -> ()
   | _ -> assert false);
  (* a negative off is input too: the error View.check answers *)
  (match S.decode buf ~off:(-1) with
   | Error { Wire.Error.at = -1; kind = Unexpected_eof _; _ } -> ()
   | _ -> assert false)
|}
    ()

let test_e2e_with_constraint () =
  e2e ~name:"Constrained"
    ~codecs:[ Wire_3d.pack Stub_codecs.Constrained.codec ]
    ~test_ml:
      {|module S = Stubs.Constrained.Make (Stub_codecs.Constrained)

let () =
  let buf = Bytes.create 1 in
  (* x=50 <= 100: passes *)
  Bytes.set_uint8 buf 0 50;
  let r = Result.get_ok (S.decode buf ~off:0) in
  assert (r.Stubs.Constrained.x = 50);
  (* x=200 > 100: refused, an error *)
  Bytes.set_uint8 buf 0 200;
  assert (Result.is_error (S.decode buf ~off:0))
|}
    ()

(* A record the validator refuses is input, so a stub answers its error, the
   one [View.check] answers, and never raises on the bytes: a constraint
   that fails, a buffer that cuts the record, an offset past its end. The
   functor refuses a codec other than the one the stubs come from. *)
let test_e2e_refused_is_error () =
  e2e ~name:"Refused"
    ~codecs:[ Wire_3d.pack Stub_codecs.Refused.codec ]
    ~test_ml:
      {|module S = Stubs.Refused.Make (Stub_codecs.Refused)

let () =
  let buf = Bytes.of_string "\x32\x00\x2a" in
  (match S.decode buf ~off:0 with
   | Ok r -> assert (r.Stubs.Refused.x = 50 && r.Stubs.Refused.y = 42)
   | Error _ -> assert false);
  Bytes.set_uint8 buf 0 200;
  (match S.decode buf ~off:0 with
   | Error
       { Wire.Error.at = 0; field = [ "x" ];
         kind = Wire.Error.Constraint_failed { which = Field; value = Some 200L } } -> ()
   | _ -> assert false);
  (match S.decode buf ~off:1 with
   | Error
       { Wire.Error.at = 1; field = [];
         kind = Wire.Error.Unexpected_eof { expected = 3; got = 2 } } -> ()
   | _ -> assert false);
  (match S.decode buf ~off:4 with
   | Error
       { Wire.Error.at = 4; field = [];
         kind = Wire.Error.Unexpected_eof { expected = 3; got = 0 } } -> ()
   | _ -> assert false);
  match
    let module M = Stubs.Refused.Make (Stub_codecs.Limits) in
    ()
  with
  | () -> assert false
  | exception Invalid_argument _ -> ()
|}
    ()

let test_e2e_bitfields () =
  (* The byte [0x45] through the EverParse-generated C: with the default
     MSB-first order, [version] is the top nibble and [flags] the bottom. *)
  e2e ~name:"BfHeader"
    ~codecs:[ Wire_3d.pack Stub_codecs.Bf_header.codec ]
    ~test_ml:
      {|module S = Stubs.BfHeader.Make (Stub_codecs.Bf_header)

let () =
  let buf = Bytes.create 3 in
  Bytes.set_uint8 buf 0 0x45;
  Bytes.set_uint16_be buf 1 100;
  let r = Result.get_ok (S.decode buf ~off:0) in
  (* Default Msb_first: version = top nibble (4), flags = bottom nibble (5). *)
  assert (r.Stubs.BfHeader.version = 4);
  assert (r.Stubs.BfHeader.flags = 5);
  assert (r.Stubs.BfHeader.length = 100)
|}
    ()

(* Four [uint64be] fields fill the argument array with young boxes. A tiny
   minor heap under the debug runtime puts a collection between two boxes on
   many iterations and poisons what it collected, so every field value
   surviving shows the array is rooted. *)
let test_e2e_gc_stress () =
  if not has_debug_runtime then ()
  else
    e2e ~ocamlopt_flags:"-runtime-variant d" ~run_env:"OCAMLRUNPARAM=s=1k,v=0"
      ~name:"GcQuad"
      ~codecs:[ Wire_3d.pack Stub_codecs.Gc_quad.codec ]
      ~test_ml:
        {|module S = Stubs.GcQuad.Make (Stub_codecs.Gc_quad)

let () =
  let buf = Bytes.create 32 in
  Bytes.set_int64_be buf 0 0x1122334455667788L;
  Bytes.set_int64_be buf 8 0x2233445566778899L;
  Bytes.set_int64_be buf 16 0x33445566778899aaL;
  Bytes.set_int64_be buf 24 0x445566778899aabbL;
  let bad = ref 0 in
  for _ = 1 to 200_000 do
    let r = Result.get_ok (S.decode buf ~off:0) in
    if r.Stubs.GcQuad.a <> 0x1122334455667788L
       || r.Stubs.GcQuad.b <> 0x2233445566778899L
       || r.Stubs.GcQuad.c <> 0x33445566778899aaL
       || r.Stubs.GcQuad.d <> 0x445566778899aabbL
    then incr bad
  done;
  if !bad <> 0 then begin
    Printf.eprintf "%d corrupted parses out of 200000\n" !bad;
    exit 1
  end
|}
      ()

(* A float field reaches the visitor as its bit pattern, a [uint32_t] or a
   [uint64_t] member, so the stub answers the float those bits encode, in
   either byte order: 1.0, a negative value, and a quiet NaN whose payload
   survives, compared by bits. *)
let test_e2e_floats () =
  e2e ~name:"Floats"
    ~codecs:[ Wire_3d.pack Stub_codecs.Floats.codec ]
    ~test_ml:
      {|module S = Stubs.Floats.Make (Stub_codecs.Floats)

let check (a, b, c, d) =
  let buf = Bytes.create 24 in
  Bytes.set_int32_le buf 0 a;
  Bytes.set_int32_be buf 4 b;
  Bytes.set_int64_le buf 8 c;
  Bytes.set_int64_be buf 16 d;
  let r = Result.get_ok (S.decode buf ~off:0) in
  let got =
    ( Int32.bits_of_float r.Stubs.Floats.a,
      Int32.bits_of_float r.Stubs.Floats.b,
      Int64.bits_of_float r.Stubs.Floats.c,
      Int64.bits_of_float r.Stubs.Floats.d )
  in
  if got <> (a, b, c, d) then begin
    let ga, gb, gc, gd = got in
    Printf.eprintf "expected %08lx %08lx %016Lx %016Lx, got %08lx %08lx %016Lx %016Lx (%g %g %g %g)\n"
      a b c d ga gb gc gd r.Stubs.Floats.a r.Stubs.Floats.b r.Stubs.Floats.c
      r.Stubs.Floats.d;
    exit 1
  end

let () =
  let f32 = Int32.bits_of_float and f64 = Int64.bits_of_float in
  check (f32 1.0, f32 1.0, f64 1.0, f64 1.0);
  check (f32 (-2.5), f32 (-1e-3), f64 (-2.5), f64 (-1e300));
  check (0x7fc00123l, 0xffc00001l, 0x7ff8000000000123L, 0xfff8000000000001L)
|}
    ()

(* A byte span reaches the visitor as its offset from the start of the
   record, a [uint32_t] member, so the stub answers that offset as an [int]:
   the bytes at it, in the caller's buffer, are the ones the codec decodes.
   The record starts past the start of the buffer, so an offset from the
   buffer would be off by one. *)
let test_e2e_spans () =
  e2e ~name:"Spans"
    ~codecs:[ Wire_3d.pack Stub_codecs.Spans.codec ]
    ~test_ml:
      {|module S = Stubs.Spans.Make (Stub_codecs.Spans)

let () =
  let buf = Bytes.of_string "\xee\x03abcxy\x00\x00tail" in
  let off = 1 in
  let r = Result.get_ok (S.decode buf ~off:off) in
  let len, payload, name, rest =
    Result.get_ok (Wire.Codec.decode Stub_codecs.Spans.codec buf ~off)
  in
  let span at s = Bytes.sub_string buf (off + at) (String.length s) in
  let got =
    ( r.Stubs.Spans.payload, r.Stubs.Spans.name, r.Stubs.Spans.rest,
      span r.Stubs.Spans.payload payload, span r.Stubs.Spans.name name,
      span r.Stubs.Spans.rest rest )
  in
  if r.Stubs.Spans.len <> (len :> int) || got <> (1, 4, 8, "abc", "xy", "tail")
  then begin
    let p, n, t, sp, sn, st = got in
    Printf.eprintf "len %d, offsets %d %d %d, spans %S %S %S\n" r.Stubs.Spans.len
      p n t sp sn st;
    exit 1
  end
|}
    ()

(* A stub decodes the record in the [len] bytes at [off] and reads none after
   them: a payload that runs past the window is the end of input
   [View.check ~len] answers, whatever bytes follow it. *)
let test_e2e_window () =
  e2e ~name:"Window"
    ~codecs:[ Wire_3d.pack Stub_codecs.Sized.codec ]
    ~test_ml:
      {|module S = Stubs.DiffSized.Make (Stub_codecs.Sized)

(* At 1, a payload of 2 bytes and the tail: 4 bytes, then 2 more. *)
let () =
  let buf = Bytes.of_string "\xee\x02ab\x09zz" in
  let cut len =
    match
      ( S.decode ~len buf ~off:1,
        Wire.View.check ~len Stub_codecs.Sized.codec buf ~off:1 )
    with
    | Error ({ Wire.Error.kind = Unexpected_eof _; _ } as e), Error e' ->
        e = e'
    | _ -> false
  in
  assert (List.for_all cut [ 0; 1; 2; 3; 7 ]);
  (match S.decode ~len:4 buf ~off:1 with
   | Ok r -> assert (r.Stubs.DiffSized.len = 2 && r.Stubs.DiffSized.tail = 9)
   | Error _ -> assert false);
  assert (Result.is_ok (S.decode buf ~off:1))

(* A window of 2^32 + 2 bytes holds the record whole, as it does for
   View.check. Neither reads past the record, so the rest of the buffer is
   never touched and costs no memory. *)
let () =
  if Sys.word_size = 64 then begin
    let len = (1 lsl 32) + 2 in
    let big = Bytes.create (len + 1) in
    Bytes.blit_string "\xee\x02ab\x09" 0 big 0 5;
    let codec = Stub_codecs.Sized.codec in
    assert (Result.is_ok (Wire.View.check ~len codec big ~off:1));
    match S.decode ~len big ~off:1 with
    | Ok r -> assert (r.Stubs.DiffSized.len = 2 && r.Stubs.DiffSized.tail = 9)
    | Error _ -> assert false
  end
|}
    ()

(* A [uint 3] has no C integer for 3D to read in an action, so the visitor
   holds its offset, as for a byte span, and the stub answers that offset:
   the three bytes at it are the value the codec decodes. *)
let test_e2e_uint_offset () =
  e2e ~name:"Wide"
    ~codecs:[ Wire_3d.pack Stub_codecs.Wide.codec ]
    ~test_ml:
      {|module S = Stubs.Wide.Make (Stub_codecs.Wide)

let () =
  let buf = Bytes.of_string "\xee\x07\x12\x34\x56\x00\x2a" in
  let off = 1 in
  let r = Result.get_ok (S.decode buf ~off:off) in
  let _, id, _ =
    Result.get_ok (Wire.Codec.decode Stub_codecs.Wide.codec buf ~off)
  in
  let at = off + r.Stubs.Wide.id in
  let bytes =
    (Bytes.get_uint8 buf at lsl 16)
    lor (Bytes.get_uint8 buf (at + 1) lsl 8)
    lor Bytes.get_uint8 buf (at + 2)
  in
  let got = (r.Stubs.Wide.tag, r.Stubs.Wide.id, r.Stubs.Wide.tail, bytes) in
  if got <> (7, 1, 42, Optint.Int63.to_int id) then begin
    let tag, o, tail, v = got in
    Printf.eprintf "tag %d, offset %d, tail %d, bytes at offset %06x, decoded %06x\n"
      tag o tail v (Optint.Int63.to_int id);
    exit 1
  end
|}
    ()

(* A field absent in every record ([~present:false]) is never parsed, so the
   visitor has no member for it and the stub's record has no field for it:
   the stubs compile, and the fields around it answer their values. *)
let test_e2e_absent_optional () =
  e2e ~name:"Absent"
    ~codecs:[ Wire_3d.pack Stub_codecs.Absent.codec ]
    ~test_ml:
      {|module S = Stubs.Absent.Make (Stub_codecs.Absent)

let () =
  let buf = Bytes.of_string "\x07\x00\x2a" in
  let { Stubs.Absent.x; y } = Result.get_ok (S.decode buf ~off:0) in
  if (x, y) <> (7, 42) then begin
    Printf.eprintf "x %d, y %d\n" x y;
    exit 1
  end
|}
    ()

(* A stub and [View.check] read the same bytes with the same codec, so they
   accept the same records and refuse the others with one error (kind, field
   path, offset). The bytes are random, near the bounds of the codecs of
   [Stub_codecs], at offsets inside and past the buffer. *)

type diff_codec =
  | D : {
      name : string;
      module_ : string;
      codec : _ Wire.Codec.t;
    }
      -> diff_codec

let diff_codecs =
  [
    D { name = "header"; module_ = "Header"; codec = Stub_codecs.Header.codec };
    D { name = "limits"; module_ = "Limits"; codec = Stub_codecs.Limits.codec };
    D { name = "bits"; module_ = "Bits"; codec = Stub_codecs.Bits.codec };
    D { name = "pair"; module_ = "Pair"; codec = Stub_codecs.Pair.codec };
    D { name = "kind"; module_ = "Kind"; codec = Stub_codecs.Kind.codec };
    D { name = "sized"; module_ = "Sized"; codec = Stub_codecs.Sized.codec };
    D { name = "padded"; module_ = "Padded"; codec = Stub_codecs.Padded.codec };
  ]

(* The stub of [codec], as [bytes -> int -> (unit, Wire.Error.t) result]. *)
let diff_stub ppf (D { module_; codec; _ }) =
  Fmt.pf ppf
    "(let module S = Stubs.%s.Make (Stub_codecs.%s) in@\n\
    \     fun b off -> Result.map ignore (S.decode b ~off:off))"
    (Wire_stubs.Private.module_name
       (Wire.Private.Everparse.Raw.struct_of_codec codec))
    module_

let diff_main =
  {|let bytes_near =
  [| 0; 1; 2; 3; 4; 5; 7; 0x45; 0x54; 99; 100; 101; 199; 200; 201; 255 |]

let random_bytes () =
  let n = Random.int 12 in
  Bytes.init n (fun _ ->
      if Random.int 4 = 0 then Char.chr (Random.int 256)
      else Char.chr bytes_near.(Random.int (Array.length bytes_near)))

let hex b =
  String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c))
    (List.of_seq (Bytes.to_seq b)))

let verdict = function
  | Ok () -> "accept"
  | Error e -> Fmt.str "%a" Wire.Error.pp e

let compare name codec stub =
  let runs = ref 0 and refused = ref 0 and verdicts = ref 0 and errors = ref 0 in
  let witness = Hashtbl.create 2 in
  for _ = 1 to 4000 do
    let b = random_bytes () in
    let len = Bytes.length b in
    let off = match Random.int 8 with 0 -> len | 1 -> len + 1 | 2 -> 1 | _ -> 0 in
    let ocaml = Result.map ignore (Wire.View.check codec b ~off) in
    let stub = stub b off in
    incr runs;
    if Result.is_error ocaml then incr refused;
    let disagree what count =
      incr count;
      if not (Hashtbl.mem witness what) then
        Hashtbl.add witness what
          (Fmt.str "  %s: bytes %s off %d: codec %s, stub %s" what (hex b) off
             (verdict ocaml) (verdict stub))
    in
    match ocaml, stub with
    | Ok (), Ok () -> ()
    | Error e, Error e' ->
        if not (Wire.Error.equal e e') then disagree "error" errors
    | _ -> disagree "verdict" verdicts
  done;
  Printf.printf "%s: %d runs, %d refused, %d verdicts differ, %d errors differ\n"
    name !runs !refused !verdicts !errors;
  Hashtbl.iter (fun _ w -> print_endline w) witness;
  !verdicts + !errors

let () =
  Random.init 42;
  let bad = List.fold_left ( + ) 0 [
|}

let test_e2e_differential () =
  let test_ml =
    Fmt.str "%s%a  ] in@\n  if bad > 0 then exit 1@\n" diff_main
      Fmt.(
        list ~sep:nop (fun ppf (D { name; module_; _ } as d) ->
            pf ppf "    compare %S Stub_codecs.%s.codec@\n      %a;@\n" name
              module_ diff_stub d))
      diff_codecs
  in
  e2e ~name:"diff"
    ~codecs:(List.map (fun (D { codec; _ }) -> Wire_3d.pack codec) diff_codecs)
    ~test_ml ()

(* Output pattern invariants, checked on the typed module [Wire.Everparse]
   returns, not on its text. *)

let pp_action_form = function
  | Wire.Private.Everparse.No_action -> "none"
  | On_act -> ":act"
  | On_success -> ":on-success"

let expected_action_form ~named ~is_bitfield =
  if not named then Wire.Private.Everparse.No_action
  else if is_bitfield then Wire.Private.Everparse.On_act
  else Wire.Private.Everparse.On_success

(* Invariant 1: every named field in the output module carries an action
   whose form matches the field's kind (bitfield -> :act, otherwise
   :on-success). Anonymous fields carry no action. *)
let check_action_forms codec =
  let schema = Wire.Everparse.project ~mode:`Ffi codec in
  let ep =
    match Wire.Private.Everparse.entrypoint_struct schema with
    | Some st -> st
    | None ->
        Alcotest.failf "%s: no entrypoint struct" (Wire.Everparse.name schema)
  in
  List.iter
    (fun (name, is_bitfield, form) ->
      let expected =
        expected_action_form ~named:(Option.is_some name) ~is_bitfield
      in
      if not (Wire.Private.Everparse.equal_field_action_form form expected) then
        Alcotest.failf "%s field %s: expected %s, got %s"
          (Wire.Everparse.name schema)
          (Option.value name ~default:"<anon>")
          (pp_action_form expected) (pp_action_form form))
    (Wire.Private.Everparse.field_action_forms ep)

let visitor_field_names s =
  List.map
    (fun f -> f.Wire.Private.Everparse.name)
    (Wire.Private.Everparse.visitor_fields s)

(* Invariant 2: [visitor_fields] enumerates exactly the named fields of the
   source struct in declaration order, with consecutive indices starting at
   0. *)
let check_visitor_completeness codec =
  let schema = Wire.Everparse.project ~mode:`Ffi codec in
  let source = Option.get (Wire.Private.Everparse.source schema) in
  let expected = Wire.Private.Everparse.Raw.field_names source in
  let got = visitor_field_names schema in
  Alcotest.(check (list string))
    "visitor_fields matches named source fields" expected got;
  let idxs =
    List.map
      (fun f -> f.Wire.Private.Everparse.idx)
      (Wire.Private.Everparse.visitor_fields schema)
  in
  let expected_idxs = List.init (List.length idxs) Fun.id in
  Alcotest.(check (list int)) "indices consecutive from 0" expected_idxs idxs

(* Invariant 3: setter names are namespaced per schema; two schemas' setter
   sets never collide. *)
let check_setter_scoping codec_a codec_b =
  let sa = Wire.Everparse.project ~mode:`Ffi codec_a in
  let sb = Wire.Everparse.project ~mode:`Ffi codec_b in
  let names s = List.map fst (Wire.Private.Everparse.visitor_setters s) in
  let na = names sa in
  let nb = names sb in
  let intersection =
    List.filter (fun n -> List.mem n nb) na |> List.sort_uniq String.compare
  in
  Alcotest.(check (list string))
    "no shared setter names across schemas" [] intersection;
  List.iter
    (fun n ->
      if not (String.starts_with ~prefix:(Wire.Everparse.name sa) n) then
        Alcotest.failf "setter %s missing schema prefix %s" n
          (Wire.Everparse.name sa))
    na

(* Invariant 4: every setter appears in visitor_setters, and every setter in
   visitor_setters is declared in the module as an extern_fn. *)
let check_setter_declarations codec =
  let schema = Wire.Everparse.project ~mode:`Ffi codec in
  let declared_externs = Wire.Private.Everparse.extern_fn_names schema in
  List.iter
    (fun (setter, _) ->
      if not (List.mem setter declared_externs) then
        Alcotest.failf
          "visitor_setters claims %s but module has no Extern_fn for it" setter)
    (Wire.Private.Everparse.visitor_setters schema);
  List.iter
    (fun f ->
      let setter = f.Wire.Private.Everparse.setter in
      if
        not
          (List.mem_assoc setter
             (Wire.Private.Everparse.visitor_setters schema))
      then
        Alcotest.failf "field %s references setter %s not in visitor_setters"
          f.Wire.Private.Everparse.name setter)
    (Wire.Private.Everparse.visitor_fields schema)

(* Invariant 5: a field has a kind only where it has a visitor member, and
   its kind is what that member holds, an offset exactly where the validator
   passes the field's position to [<Name>SetBytes]. *)
let check_kinds_follow_visitor codec =
  let schema = Wire.Everparse.project ~mode:`Ffi codec in
  let source = Option.get (Wire.Private.Everparse.source schema) in
  let members = visitor_field_names schema in
  let by_position =
    List.filter_map
      (fun (f : Wire.Private.Everparse.visitor_field) ->
        if String.ends_with ~suffix:"SetBytes" f.setter then Some f.name
        else None)
      (Wire.Private.Everparse.visitor_fields schema)
  in
  List.iter
    (fun (name, kind) ->
      if not (List.mem name members) then
        Alcotest.failf "field %s has a kind but no visitor member" name;
      Alcotest.(check bool)
        (name ^ " is an offset where SetBytes sets it")
        (List.mem name by_position)
        (kind = Wire.Private.Everparse.Raw.Offset))
    (Wire.Private.Everparse.Raw.field_kinds source)

(* Fixtures for the invariants: scalar, bitfield, mixed, byte, constrained
   and action codecs. *)

let scalars_codec =
  let f_a = Field.make "a" uint8 in
  let f_b = Field.make "b" uint16be in
  let f_c = Field.make "c" uint32be in
  let open Codec in
  make "PureUint"
    (fun a b c -> (a, b, c))
    [
      (f_a $ fun (a, _, _) -> a);
      (f_b $ fun (_, b, _) -> b);
      (f_c $ fun (_, _, c) -> c);
    ]

let bitfields_codec =
  let f_hi = Field.make "hi" (bits ~width:4 U8) in
  let f_lo = Field.make "lo" (bits ~width:4 U8) in
  let open Codec in
  make "PureBitfield"
    (fun hi lo -> (hi, lo))
    [ (f_hi $ fun (h, _) -> h); (f_lo $ fun (_, l) -> l) ]

let mixed_codec =
  let f_version = Field.make "version" (bits ~width:4 U8) in
  let f_flags = Field.make "flags" (bits ~width:4 U8) in
  let f_length = Field.make "length" uint16be in
  let open Codec in
  make "MixedOutput"
    (fun v f l -> (v, f, l))
    [
      (f_version $ fun (v, _, _) -> v);
      (f_flags $ fun (_, f, _) -> f);
      (f_length $ fun (_, _, l) -> l);
    ]

let byte_array_codec =
  let f_tag = Field.make "tag" uint8 in
  let f_payload = Field.make "payload" (byte_array ~size:(int 4)) in
  let open Codec in
  make "ByteArrayOut"
    (fun tag payload -> (tag, payload))
    [ (f_tag $ fun (t, _) -> t); (f_payload $ fun (_, p) -> p) ]

let constrained_codec =
  let f_x =
    Field.make "x" ~where:(fun x -> Expr.(Field.ref x <= int 100)) uint8
  in
  let open Codec in
  make "ConstrainedOut" (fun x -> x) [ (f_x $ fun x -> x) ]

let with_existing_action_codec =
  let out_len = Param.output "out_len" uint16be in
  let f_len = Field.make "len" uint16be in
  let f_data =
    Field.make "data" uint8
      ~action:(Action.on_success [ Action.assign out_len (Field.ref f_len) ])
  in
  let open Codec in
  make "WithAction"
    (fun len data -> (len, data))
    [ (f_len $ fun (l, _) -> l); (f_data $ fun (_, d) -> d) ]

let test_action_forms_scalars () = check_action_forms scalars_codec
let test_action_forms_bitfields () = check_action_forms bitfields_codec
let test_action_forms_mixed () = check_action_forms mixed_codec
let test_action_forms_bytes () = check_action_forms byte_array_codec
let test_action_forms_constrained () = check_action_forms constrained_codec

let test_action_forms_with_action () =
  check_action_forms with_existing_action_codec

let test_visitor_completeness_scalars () =
  check_visitor_completeness scalars_codec

let test_visitor_completeness_mixed () = check_visitor_completeness mixed_codec

let test_visitor_completeness_bytes () =
  check_visitor_completeness byte_array_codec

let test_setter_scoping () =
  check_setter_scoping scalars_codec mixed_codec;
  check_setter_scoping bitfields_codec byte_array_codec

let test_setter_declarations_scalars () =
  check_setter_declarations scalars_codec

let test_setter_declarations_mixed () = check_setter_declarations mixed_codec

let test_setter_declarations_bytes () =
  check_setter_declarations byte_array_codec

let test_kinds_follow_visitor () =
  check_kinds_follow_visitor scalars_codec;
  check_kinds_follow_visitor mixed_codec;
  check_kinds_follow_visitor byte_array_codec;
  check_kinds_follow_visitor Stub_codecs.Spans.codec;
  check_kinds_follow_visitor Stub_codecs.Wide.codec;
  check_kinds_follow_visitor Stub_codecs.Absent.codec

(* The whole pipeline: 3D, EverParse, the [WireSet] setters, compile, call *)

let test_e2e_output_parse () =
  if not has_3d then ()
  else begin
    let dir = Filename.temp_dir "wire_e2e_output" "" in
    (* 1. Build a codec *)
    let codec = Stub_codecs.Test_parse.codec in
    let s = Wire.Private.Everparse.Raw.struct_of_codec codec in
    (* 2. Generate 3D with output pattern and run EverParse *)
    let schema = Wire.Everparse.project ~mode:`Ffi codec in
    Wire.Everparse.write ~layout:`Separate ~outdir:dir [ schema ];
    Wire_3d.Private.run_everparse ~outdir:dir [ schema ];
    (* 3. Emit the default ExternalTypedefs and the [_Fields] visitor, which
       [wire_ffi.c] allocates on the stack. *)
    Wire_3d.Private.write_external_typedefs ~outdir:dir [ schema ];
    Wire_3d.Private.write_fields ~outdir:dir [ schema ];
    (* 4. Generate parse stubs *)
    Wire_stubs.Private.of_structs ~schema_dir:dir ~outdir:dir [ s ];
    (* 5. Generate ML stubs *)
    let ml_stubs = Wire_stubs.Private.to_ml_stubs [ s ] in
    write_file (Filename.concat dir "stubs.ml") ml_stubs;
    (* 6. Write test program *)
    write_file
      (Filename.concat dir "main.ml")
      {|module S = Stubs.TestParse.Make (Stub_codecs.Test_parse)

let () =
  let buf = Bytes.create 7 in
  Bytes.set_int32_be buf 0 0x12345678l;
  Bytes.set_uint16_be buf 4 1000;
  Bytes.set_uint8 buf 6 42;
  let r = Result.get_ok (S.decode buf ~off:0) in
  assert (r.Stubs.TestParse.id = 0x12345678);
  assert (r.Stubs.TestParse.length = 1000);
  assert (r.Stubs.TestParse.tag = 42)
|};
    write_file
      (Filename.concat dir "stub_codecs.ml")
      (In_channel.with_open_bin "stub_codecs.ml" In_channel.input_all);
    (* 7. Compile, without [<Name>Wrapper.c] as in [e2e]. *)
    let cmd =
      Fmt.str
        "cd %s && ocamlfind ocamlopt -package wire,wire.stubs -linkpkg -ccopt \
         '-I %s' $(ls *.c | grep -v Wrapper) stub_codecs.ml stubs.ml main.ml \
         -o test_output 2>&1"
        dir dir
    in
    run cmd;
    (* 8. Run *)
    run (Filename.concat dir "test_output")
  end

(* The Ethernet, IPv4 and TCP parsers, each its own translation unit, link
   into one C program under strict C11 and parse a frame through the stack:
   validator names are per codec, and shared sub-types stay local to their
   translation unit. *)
let test_e2e_full_stack () =
  if not has_3d then ()
  else begin
    let dir = Filename.temp_dir "wire_e2e_stack" "" in
    let schemas =
      [
        Wire.Everparse.project ~mode:`Ffi Net.ethernet_codec;
        Wire.Everparse.project ~mode:`Ffi Net.ipv4_codec;
        Wire.Everparse.project ~mode:`Ffi Net.tcp_codec;
      ]
    in
    List.iter
      (fun schema ->
        Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
        Wire_3d.Private.run_everparse ~outdir:dir [ schema ];
        Wire_3d.Private.write_external_typedefs ~outdir:dir [ schema ];
        Wire_3d.Private.write_fields ~outdir:dir [ schema ])
      schemas;
    let validator = Wire_3d.Private.validator_name in
    let fields name = Wire_3d.Private.everparse_name name ^ "Fields" in
    let ip_off = Net.ethernet_size - Net.ethernet_payload_size in
    let tcp_off = ip_off + (Net.ipv4_size - Net.ipv4_payload_size) in
    (* A zero frame validates: the net codecs carry no refinements, only
       fixed-width fields. The IPv4 header sits in the Ethernet payload, the TCP
       header in the IPv4 payload, so each validator runs at its offset into the
       one shared buffer. *)
    let driver =
      Fmt.str
        {c|#include "Ethernet.h"
#include "Ethernet_Fields.h"
#include "IPv4.h"
#include "IPv4_Fields.h"
#include "TCP.h"
#include "TCP_Fields.h"
#include <string.h>
#include <stdio.h>

static void eh(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
               uint64_t c, uint8_t *ct, uint8_t *in, uint64_t p) {
  (void)t; (void)f; (void)r; (void)c; (void)ct; (void)in; (void)p;
}

int main(void) {
  uint8_t frame[%d] = {0};
  %s ef; memset(&ef, 0, sizeof ef);
  %s i4; memset(&i4, 0, sizeof i4);
  %s tf; memset(&tf, 0, sizeof tf);
  if (!EverParseIsSuccess(%s((WIRECTX *) &ef, NULL, eh, frame, sizeof frame, 0)))
    { fprintf(stderr, "ethernet failed\n"); return 1; }
  if (!EverParseIsSuccess(%s((WIRECTX *) &i4, NULL, eh, frame, sizeof frame, %d)))
    { fprintf(stderr, "ipv4 failed\n"); return 1; }
  if (!EverParseIsSuccess(%s((WIRECTX *) &tf, NULL, eh, frame, sizeof frame, %d)))
    { fprintf(stderr, "tcp failed\n"); return 1; }
  printf("OK: ethernet+ipv4+tcp parsed by three linked per-codec parsers\n");
  return 0;
}
|c}
        Net.ethernet_size (fields "Ethernet") (fields "IPv4") (fields "TCP")
        (validator "Ethernet") (validator "IPv4") ip_off (validator "TCP")
        tcp_off
    in
    write_file (Filename.concat dir "stack.c") driver;
    (* Each codec [.c] and [_Fields.c] is its own translation unit, and
       [Wrapper.c] is left out as in [e2e]. *)
    let cmd =
      Fmt.str
        "cd %s && cc %s -I . $(ls *.c | grep -v Wrapper) -o stack_test 2>&1" dir
        Wire_3d.Private.strict_cc_flags
    in
    run cmd;
    run (Filename.concat dir "stack_test")
  end

(* A 64-bit integer under [map] in an embedded codec reaches the default visitor
   whole: the member the verified validator fills is compared with what the
   codec decodes, on a value with bits above the 32nd. *)
let test_e2e_nested_wide () =
  if not has_3d then ()
  else begin
    let wide = map ~decode:Fun.id ~encode:Fun.id uint64be in
    let inner =
      Codec.make "WideIn"
        (fun w g -> (w, g))
        Codec.[ Field.make "w" wide $ fst; Field.make "g" uint8 $ snd ]
    in
    let codec =
      Codec.make "WideTop"
        (fun t i -> (t, i))
        Codec.[ Field.make "t" uint8 $ fst; Field.make "i" (codec inner) $ snd ]
    in
    let frame = Bytes.of_string "\001\x81\x23\x45\x67\x89\xab\xcd\xef\007" in
    let expected =
      match Codec.decode codec frame ~off:0 with
      | Ok (_, (w, _)) -> Fmt.str "%Lx" (UInt64.to_int64 w)
      | Error e -> Alcotest.failf "decode: %a" Error.pp e
    in
    let dir = Filename.temp_dir "wire_e2e_wide" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.run_everparse ~outdir:dir [ schema ];
    Wire_3d.Private.write_external_typedefs ~outdir:dir [ schema ];
    Wire_3d.Private.write_fields ~outdir:dir [ schema ];
    let driver =
      Fmt.str
        {c|#include "WideTop.h"
#include "WideTop_Fields.h"
#include <inttypes.h>
#include <string.h>
#include <stdio.h>

static void eh(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
               uint64_t c, uint8_t *ct, uint8_t *in, uint64_t p) {
  (void)t; (void)f; (void)r; (void)c; (void)ct; (void)in; (void)p;
}

int main(void) {
  uint8_t frame[] = {%a};
  %s f; memset(&f, 0, sizeof f);
  if (!EverParseIsSuccess(%s((WIRECTX *) &f, NULL, eh, frame, sizeof frame, 0)))
    return 1;
  printf("%%" PRIx64 "\n", (uint64_t) f.i_w);
  return 0;
}
|c}
        Fmt.(list ~sep:comma int)
        (List.init (Bytes.length frame) (Bytes.get_uint8 frame))
        (Wire_3d.Private.everparse_name "WideTop" ^ "Fields")
        (Wire_3d.Private.validator_name "WideTop")
    in
    write_file (Filename.concat dir "wide.c") driver;
    Fmt.kstr run
      "cd %s && cc %s -I . $(ls *.c | grep -v Wrapper) -o wide_test 2>&1" dir
      Wire_3d.Private.strict_cc_flags;
    Alcotest.(check (option string))
      "i_w, as the codec decodes it" (Some expected)
      (capture (Filename.concat dir "wide_test"))
  end

let hex s =
  String.concat ""
    (List.map (fun c -> Fmt.str "%02x" (Char.code c)) (List.of_seq s))

(* A byte span of an embedded codec reaches the default visitor as its
   position: the bytes the C reads there, over the length the visitor holds,
   are the ones the codec decodes. *)
let test_e2e_nested_bytes () =
  if not has_3d then ()
  else begin
    let f_len = Field.make "len" uint16be in
    let inner =
      Codec.make "SpanIn"
        (fun len key -> (len, key))
        Codec.
          [
            f_len $ fst;
            Field.make "key" (byte_array ~size:(Field.ref f_len)) $ snd;
          ]
    in
    let codec =
      Codec.make "SpanTop"
        (fun t i -> (t, i))
        Codec.[ Field.make "t" uint8 $ fst; Field.make "i" (codec inner) $ snd ]
    in
    let frame = Bytes.of_string "\007\000\003\xab\xcd\xef" in
    let expected =
      match Codec.decode codec frame ~off:0 with
      | Ok (_, (_, key)) -> hex (String.to_seq key)
      | Error e -> Alcotest.failf "decode: %a" Error.pp e
    in
    let dir = Filename.temp_dir "wire_e2e_span" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.run_everparse ~outdir:dir [ schema ];
    Wire_3d.Private.write_external_typedefs ~outdir:dir [ schema ];
    Wire_3d.Private.write_fields ~outdir:dir [ schema ];
    let driver =
      Fmt.str
        {c|#include "SpanTop.h"
#include "SpanTop_Fields.h"
#include <string.h>
#include <stdio.h>

static void eh(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
               uint64_t c, uint8_t *ct, uint8_t *in, uint64_t p) {
  (void)t; (void)f; (void)r; (void)c; (void)ct; (void)in; (void)p;
}

int main(void) {
  uint8_t frame[] = {%a};
  %s f; memset(&f, 0, sizeof f);
  if (!EverParseIsSuccess(%s((WIRECTX *) &f, NULL, eh, frame, sizeof frame, 0)))
    return 1;
  if ((uint64_t) f.i_key + f.i_len > sizeof frame) return 1;
  for (uint32_t k = 0; k < f.i_len; k++) printf("%%02x", frame[f.i_key + k]);
  printf("\n");
  return 0;
}
|c}
        Fmt.(list ~sep:comma int)
        (List.init (Bytes.length frame) (Bytes.get_uint8 frame))
        (Wire_3d.Private.everparse_name "SpanTop" ^ "Fields")
        (Wire_3d.Private.validator_name "SpanTop")
    in
    write_file (Filename.concat dir "span.c") driver;
    Fmt.kstr run
      "cd %s && cc %s -I . $(ls *.c | grep -v Wrapper) -o span_test 2>&1" dir
      Wire_3d.Private.strict_cc_flags;
    Alcotest.(check (option string))
      "i_key, as the codec decodes it" (Some expected)
      (capture (Filename.concat dir "span_test"))
  end

(* The members [ip_src], the nested [ip.src], and [ip_src_2], the field
   [ip_src] declared after it, hold what the codec decodes for each, at the
   indices their macros name. *)
let test_e2e_spelled_members () =
  if not has_3d then ()
  else begin
    let codec = Stub_codecs.Spelled.codec in
    let frame = Bytes.of_string "\001\002\003" in
    let expected =
      match Codec.decode codec frame ~off:0 with
      | Ok ((src, _), ip_src) ->
          Fmt.str "%d %d" (UInt8.to_int src) (UInt8.to_int ip_src)
      | Error e -> Alcotest.failf "decode: %a" Error.pp e
    in
    let dir = Filename.temp_dir "wire_e2e_spelled" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.run_everparse ~outdir:dir [ schema ];
    Wire_3d.Private.write_external_typedefs ~outdir:dir [ schema ];
    Wire_3d.Private.write_fields ~outdir:dir [ schema ];
    let driver =
      Fmt.str
        {c|#include "Spelled.h"
#include "Spelled_Fields.h"
#include <string.h>
#include <stdio.h>

_Static_assert(SPELLED_IDX_IP_SRC == 1, "ip.src");
_Static_assert(SPELLED_IDX_IP_SRC_2 == 3, "ip_src");

static void eh(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
               uint64_t c, uint8_t *ct, uint8_t *in, uint64_t p) {
  (void)t; (void)f; (void)r; (void)c; (void)ct; (void)in; (void)p;
}

int main(void) {
  uint8_t frame[] = {%a};
  %s f; memset(&f, 0, sizeof f);
  if (!EverParseIsSuccess(%s((WIRECTX *) &f, NULL, eh, frame, sizeof frame, 0)))
    return 1;
  printf("%%d %%d\n", f.ip_src, f.ip_src_2);
  return 0;
}
|c}
        Fmt.(list ~sep:comma int)
        (List.init (Bytes.length frame) (Bytes.get_uint8 frame))
        (Wire_3d.Private.everparse_name "Spelled" ^ "Fields")
        (Wire_3d.Private.validator_name "Spelled")
    in
    write_file (Filename.concat dir "members.c") driver;
    Fmt.kstr run
      "cd %s && cc %s -I . $(ls *.c | grep -v Wrapper) -o spelled_test 2>&1" dir
      Wire_3d.Private.strict_cc_flags;
    Alcotest.(check (option string))
      "ip.src and ip_src, as the codec decodes them" (Some expected)
      (capture (Filename.concat dir "spelled_test"))
  end

(* A byte span after a field of variable size, at the top of the record and one
   codec down, reaches the default visitor as the position the validator read
   it at: the C reads the bytes the codec decodes there, in a buffer whose
   record starts past two bytes of another one. *)
let test_e2e_bytes_after_variable () =
  if not has_3d then ()
  else begin
    let f_len = Field.make "len" uint16be in
    let inner =
      Codec.make "VarIn"
        (fun len key -> (len, key))
        Codec.
          [
            f_len $ fst;
            Field.make "key" (byte_array ~size:(Field.ref f_len)) $ snd;
          ]
    in
    let f_n = Field.make "n" uint8 in
    let codec =
      Codec.make "VarTop"
        (fun n pre i tail -> (n, pre, i, tail))
        Codec.
          [
            (f_n $ fun (n, _, _, _) -> n);
            ( Field.make "pre" (byte_array ~size:(Field.ref f_n))
            $ fun (_, p, _, _) -> p );
            (Field.make "i" (codec inner) $ fun (_, _, i, _) -> i);
            ( Field.make "tail" (byte_array ~size:(int 2)) $ fun (_, _, _, t) ->
              t );
          ]
    in
    let buf =
      Bytes.of_string "\xee\xee\003\xaa\xbb\xcc\000\002\x11\x22\x33\x44"
    in
    let expected =
      match Codec.decode codec buf ~off:2 with
      | Ok (_, _, (_, key), tail) ->
          hex (String.to_seq key) ^ " " ^ hex (String.to_seq tail)
      | Error e -> Alcotest.failf "decode: %a" Error.pp e
    in
    let dir = Filename.temp_dir "wire_e2e_var" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.run_everparse ~outdir:dir [ schema ];
    Wire_3d.Private.write_external_typedefs ~outdir:dir [ schema ];
    Wire_3d.Private.write_fields ~outdir:dir [ schema ];
    let driver =
      Fmt.str
        {c|#include "VarTop.h"
#include "VarTop_Fields.h"
#include <string.h>
#include <stdio.h>

static void eh(EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,
               uint64_t c, uint8_t *ct, uint8_t *in, uint64_t p) {
  (void)t; (void)f; (void)r; (void)c; (void)ct; (void)in; (void)p;
}

static void span(const uint8_t *buf, uint64_t size, uint64_t at, uint64_t n) {
  if (at + n > size) { printf("out of bounds"); return; }
  for (uint64_t k = 0; k < n; k++) printf("%%02x", buf[at + k]);
}

int main(void) {
  uint8_t buf[] = {%a};
  %s f; memset(&f, 0, sizeof f);
  if (!EverParseIsSuccess(%s((WIRECTX *) &f, NULL, eh, buf, sizeof buf, 2)))
    return 1;
  span(buf, sizeof buf, f.i_key, f.i_len);
  printf(" ");
  span(buf, sizeof buf, f.tail, 2);
  printf("\n");
  return 0;
}
|c}
        Fmt.(list ~sep:comma int)
        (List.init (Bytes.length buf) (Bytes.get_uint8 buf))
        (Wire_3d.Private.everparse_name "VarTop" ^ "Fields")
        (Wire_3d.Private.validator_name "VarTop")
    in
    write_file (Filename.concat dir "var.c") driver;
    Fmt.kstr run
      "cd %s && cc %s -I . $(ls *.c | grep -v Wrapper) -o var_test 2>&1" dir
      Wire_3d.Private.strict_cc_flags;
    Alcotest.(check (option string))
      "i_key and tail, as the codec decodes them" (Some expected)
      (capture (Filename.concat dir "var_test"))
  end

(* Suite *)

let suite =
  ( "wire_stubs",
    [
      (* ML stubs, no params *)
      Alcotest.test_case "no params" `Quick test_no_params;
      Alcotest.test_case "single field" `Quick test_single_field;
      Alcotest.test_case "bitfield struct" `Quick test_bitfield_struct;
      Alcotest.test_case "many fields" `Quick test_many_fields;
      (* ML stubs, input params *)
      Alcotest.test_case "one input" `Quick test_one_input;
      Alcotest.test_case "two inputs" `Quick test_two_inputs;
      (* ML stubs, output params *)
      Alcotest.test_case "one output" `Quick test_one_output;
      Alcotest.test_case "two outputs" `Quick test_two_outputs;
      (* ML stubs, mixed *)
      Alcotest.test_case "mixed input+output" `Quick test_mixed;
      Alcotest.test_case "mixed many" `Quick test_mixed_many;
      (* ML stubs, bytecode threshold *)
      Alcotest.test_case "many params (bytecode)" `Quick
        test_many_params_bytecode;
      Alcotest.test_case "exactly 5 args (no bytecode)" `Quick
        test_exactly_five_args;
      Alcotest.test_case "6 args" `Quick test_six_args;
      (* ML stubs, other *)
      Alcotest.test_case "bitfield param" `Quick test_bitfield_param;
      Alcotest.test_case "multiple structs" `Quick test_multiple_structs;
      (* C stubs *)
      Alcotest.test_case "c stubs: no params" `Quick test_c_stubs_no_params;
      Alcotest.test_case "c stubs: with params" `Quick test_c_stubs_with_params;
      Alcotest.test_case "c stubs: many params" `Quick test_c_stubs_many_params;
      Alcotest.test_case "c stubs: <Name>Fields uses EverParse-normalised name"
        `Quick test_normalised_fields_name;
      Alcotest.test_case "c stubs: offset bounds check" `Quick
        test_c_stubs_bounds_check;
      Alcotest.test_case "c stubs: callback args are GC roots" `Quick
        test_c_stubs_callback_args_rooted;
      Alcotest.test_case "archive: a unit that fails leaves no object" `Quick
        test_archive_failed_unit;
      (* stub name *)
      Alcotest.test_case "name: camelCase" `Quick test_name_camel;
      Alcotest.test_case "name: ALLCAPS" `Quick test_name_allcaps;
      Alcotest.test_case "name: single word" `Quick test_name_single;
      Alcotest.test_case "field names: labels named apart" `Quick
        test_ml_labels_apart;
      Alcotest.test_case "field names: a path spells a field's name" `Quick
        test_spelled_member;
      Alcotest.test_case "field names: keywords" `Quick test_keyword_fields;
      Alcotest.test_case "codec name: keyword" `Quick test_keyword_codec_name;
      Alcotest.test_case "codec names: clash" `Quick test_codec_names_clash;
      (* end-to-end: generate -> EverParse -> compile -> call *)
      Alcotest.test_case "e2e: no params" `Slow test_e2e_no_params;
      Alcotest.test_case "e2e: field names that fold alike" `Slow
        test_e2e_folded;
      Alcotest.test_case "e2e: a path that spells a field's name" `Slow
        test_e2e_spelled;
      Alcotest.test_case "e2e: offset bounds" `Slow test_e2e_offset_bounds;
      Alcotest.test_case "e2e: constraint" `Slow test_e2e_with_constraint;
      Alcotest.test_case "e2e: a refused record is an error" `Slow
        test_e2e_refused_is_error;
      Alcotest.test_case "e2e: bitfields" `Slow test_e2e_bitfields;
      Alcotest.test_case "e2e: output parse" `Slow test_e2e_output_parse;
      Alcotest.test_case "e2e: full stack (eth+ipv4+tcp linked)" `Slow
        test_e2e_full_stack;
      Alcotest.test_case "e2e: a nested 64-bit member (visitor vs codec)" `Slow
        test_e2e_nested_wide;
      Alcotest.test_case "e2e: a nested byte span (visitor vs codec)" `Slow
        test_e2e_nested_bytes;
      Alcotest.test_case "e2e: members named apart (visitor vs codec)" `Slow
        test_e2e_spelled_members;
      Alcotest.test_case "e2e: byte spans after a variable-size field" `Slow
        test_e2e_bytes_after_variable;
      Alcotest.test_case "e2e: GC stress under the debug runtime" `Slow
        test_e2e_gc_stress;
      Alcotest.test_case "e2e: float fields answer their value" `Slow
        test_e2e_floats;
      Alcotest.test_case "e2e: byte spans answer their offset" `Slow
        test_e2e_spans;
      Alcotest.test_case "e2e: a window bounds the record" `Slow test_e2e_window;
      Alcotest.test_case "e2e: a uint n answers its offset" `Slow
        test_e2e_uint_offset;
      Alcotest.test_case "e2e: a field absent in every record" `Slow
        test_e2e_absent_optional;
      Alcotest.test_case "e2e: a stub answers the codec's error" `Slow
        test_e2e_differential;
      (* output pattern invariants *)
      Alcotest.test_case "action forms: scalars" `Quick
        test_action_forms_scalars;
      Alcotest.test_case "action forms: bitfields" `Quick
        test_action_forms_bitfields;
      Alcotest.test_case "action forms: mixed" `Quick test_action_forms_mixed;
      Alcotest.test_case "action forms: bytes" `Quick test_action_forms_bytes;
      Alcotest.test_case "action forms: constrained" `Quick
        test_action_forms_constrained;
      Alcotest.test_case "action forms: with user action" `Quick
        test_action_forms_with_action;
      Alcotest.test_case "visitor completeness: scalars" `Quick
        test_visitor_completeness_scalars;
      Alcotest.test_case "visitor completeness: mixed" `Quick
        test_visitor_completeness_mixed;
      Alcotest.test_case "visitor completeness: bytes" `Quick
        test_visitor_completeness_bytes;
      Alcotest.test_case "setter scoping: disjoint across schemas" `Quick
        test_setter_scoping;
      Alcotest.test_case "setter declarations: scalars" `Quick
        test_setter_declarations_scalars;
      Alcotest.test_case "setter declarations: mixed" `Quick
        test_setter_declarations_mixed;
      Alcotest.test_case "setter declarations: bytes" `Quick
        test_setter_declarations_bytes;
      Alcotest.test_case "field kinds: what the visitor member holds" `Quick
        test_kinds_follow_visitor;
    ] )
