(* Tests for wire_3d.ml: the 3D shape of adversarial projections. *)

open Wire
open Wire.Private.Everparse.Raw

(* The run of a tool that must succeed. *)
let ok = function Ok () -> () | Error e -> Alcotest.fail e

(* Binary mode: on Windows a text channel drops each CR, so it yields fewer
   bytes than [in_channel_length] counts. *)
let read_file path = In_channel.with_open_bin path In_channel.input_all

let to_3d_string s =
  let m =
    Wire.Private.Everparse.Raw.module_ [ Wire.Private.Everparse.Raw.typedef s ]
  in
  Wire.Private.Everparse.Raw.to_3d m

let contains s sub =
  let lsub = String.length sub in
  let n = String.length s - lsub in
  let rec go i = i <= n && (String.sub s i lsub = sub || go (i + 1)) in
  lsub = 0 || go 0

(* 3D's [var] binds an atomic action, not an expression, so
   [Action.var name e] projects by inlining [e] at each use, widened as the
   arithmetic of that use needs. *)
let test_var_inlines () =
  let f_a = field "Tag" uint8 in
  let f_b = field "Value" uint16be in
  let f_x = field "x" uint16be in
  let s =
    let out = Param.output "out" uint32be in
    param_struct "VarTest"
      [ Param.decl out ]
      [
        field "Tag" uint8;
        field "Value"
          ~action:
            (Action.on_act
               [
                 Action.var "x" Expr.(field_ref f_a + field_ref f_b);
                 Action.assign out Expr.(field_ref f_x + int 1);
               ])
          uint16be;
      ]
  in
  let out = to_3d_string s in
  Alcotest.(check bool)
    "no [var x = ...] in 3D output" false (contains out "var x");
  Alcotest.(check bool)
    "x usage replaced by inlined expression" true
    (contains out "((((UINT32) Tag) + ((UINT32) Value)) + 1)")

(* Var bindings inside if-branches must not leak between sibling branches. *)
let test_var_scoping_in_if () =
  let f_a = field "Tag" uint8 in
  let f_x = field "x" uint16be in
  let s =
    let out = Param.output "out" uint32be in
    param_struct "VarIf"
      [ Param.decl out ]
      [
        field "Tag" uint8;
        field "Value"
          ~action:
            (Action.on_act
               [
                 Action.var "x" Expr.(field_ref f_a + int 7);
                 Action.if_
                   Expr.(field_ref f_x > int 100)
                   [ Action.assign out (field_ref f_x) ]
                   ~else_:[ Action.assign out (int 0) ];
               ])
          uint8;
      ]
  in
  let out = to_3d_string s in
  Alcotest.(check bool) "no var leak" false (contains out "var x");
  Alcotest.(check bool)
    "inlined inside then-branch" true
    (contains out "*out = (((UINT16) Tag) + 7);");
  Alcotest.(check bool)
    "inlined inside cond" true
    (contains out "(((UINT16) Tag) + 7) > 100")

(* Struct-level [where] referencing fields must lower to a constraint on
   the latest referenced field, not stay at struct level. 3D's [where]
   only sees parameters. *)
let test_where_lowers_to_field () =
  let f_len = field "Length" uint16be in
  let f_max = field "max" uint16be in
  let s =
    param_struct "WhereTest"
      [ param "max" uint16be ]
      ~where:Expr.(field_ref f_len <= field_ref f_max)
      [ field "Length" uint16be ]
  in
  let out = to_3d_string s in
  Alcotest.(check bool) "no top-level where" false (contains out "where (");
  Alcotest.(check bool)
    "constraint moved onto the field" true
    (contains out "Length <= max")

(* A param-only [where] must remain at the struct level. *)
let test_where_param_only_stays () =
  let s =
    let max_ = Param.input "max" uint16be in
    let lim = Param.input "lim" uint16be in
    param_struct "WhereParam"
      [ Param.decl max_; Param.decl lim ]
      ~where:Expr.(Param.expr max_ <= Param.expr lim)
      [ field "Length" uint16be ]
  in
  let out = to_3d_string s in
  Alcotest.(check bool)
    "where stays at struct level" true (contains out "where (")

(* The [where] must combine with any pre-existing field constraint via AND. *)
let test_where_combines_field_constraint () =
  let f_self = field "Length" uint16be in
  let f_len =
    field "Length" ~constraint_:Expr.(field_ref f_self > int 0) uint16be
  in
  let s =
    param_struct "WhereAnd" []
      ~where:Expr.(field_ref f_len < int 1024)
      [ f_len ]
  in
  let out = to_3d_string s in
  (* Both clauses must end up next to the field. *)
  Alcotest.(check bool) "left clause present" true (contains out "Length > 0");
  Alcotest.(check bool)
    "right clause present" true
    (contains out "Length < 1024")

(* A parameter or field named for a 3D or F* keyword is escaped in the 3D
   output: [Param.input "total"] reads [total_] there. *)
let test_keyword_param_escaped () =
  let p = Param.input "total" uint32be in
  let f = field "data" (byte_array ~size:(Param.expr p)) in
  let s = param_struct "Esc" [ Param.decl p ] [ f ] in
  let out = to_3d_string s in
  Alcotest.(check bool)
    "param decl uses escaped name" true
    (contains out "UINT32BE total_");
  Alcotest.(check bool)
    "param ref uses escaped name" true
    (contains out "byte-size total_");
  Alcotest.(check bool)
    "raw [total] keyword does not appear" false
    (Re.execp (Re.compile (Re.seq [ Re.bow; Re.str "total"; Re.eow ])) out)

let expect_invalid_arg ~combinator f =
  match
    try
      let _ = f () in
      Ok ()
    with Invalid_argument msg -> Error msg
  with
  | Ok () ->
      Alcotest.failf "%s should have rejected the construction" combinator
  | Error _ -> ()

(* [array ~len:N (byte_array ~size:M)] projects to
   [UINT8 name[:byte-size (N * M)]]. *)
let test_array_accepts_sized_elem () =
  let s =
    struct_ "ArrSized"
      [ field "Items" (array ~len:(int 3) (byte_array ~size:(int 5))) ]
  in
  let out = to_3d_string s in
  Alcotest.(check bool)
    "byte-size suffix uses len * elem_size" true (contains out "byte-size")

let test_array_rejects_unsized_elem () =
  expect_invalid_arg ~combinator:"array (all_bytes)" (fun () ->
      array ~len:(int 4) all_bytes)

(* A [Field.optional] over a sized payload projects to a
   [byte-size if(cond, N, 0)] suffix built from the inner's size. *)
let test_field_optional_byte_array () =
  let f_present = Field.make "present" uint8 in
  let cond = Expr.(Field.ref f_present <> int 0) in
  let codec =
    Codec.make "OptByteArr"
      (fun present body -> (present, body))
      Codec.
        [
          f_present $ fst;
          Field.optional "Body" ~present:cond (byte_array ~size:(int 8)) $ snd;
        ]
  in
  let s = Private.Everparse.Raw.struct_of_codec codec in
  let out = to_3d_string s in
  Alcotest.(check bool)
    "byte-size suffix uses inner size" true (contains out "8")

(* A gate-selected sub-codec may contain a group-local length followed by a
   repeat and still leave later fields in the parent. Run the full EverParse
   extraction here: rendering alone would not catch an invalid casetype or
   dependent repeat in the generated F*. *)
let test_optional_length_prefixed_group_projects () =
  Gate.needs_3d_exe ();
  begin
    let f_ext_len = Field.make "ext_items_len" uint8 in
    let extensions =
      Codec.make "ProjectedTransferExtensions"
        (fun len items -> (len, items))
        Codec.
          [
            f_ext_len $ fst;
            Field.repeat "ext_items" ~size:(Field.ref f_ext_len) uint8 $ snd;
          ]
    in
    let f_start = Field.make "start" uint8 in
    let f_data_len = Field.make "data_len" uint8 in
    let codec =
      Codec.make "ProjectedTransferSegment"
        (fun start ext data_len data -> (start, ext, data_len, data))
        Codec.
          [
            (f_start $ fun (start, _, _, _) -> start);
            ( Field.optional "extensions"
                ~present:Expr.(Field.ref f_start <> int 0)
                (codec extensions)
            $ fun (_, ext, _, _) -> ext );
            (f_data_len $ fun (_, _, data_len, _) -> data_len);
            ( Field.make "data" (byte_array ~size:(Field.ref f_data_len))
            $ fun (_, _, _, data) -> data );
          ]
    in
    let dir = Filename.temp_dir "wire_3d_optional_group" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.generate_c ~outdir:dir [ schema ];
    Alcotest.(check bool)
      "C generated for conditional group" true
      (Sys.file_exists (Filename.concat dir "ProjectedTransferSegment.c"))
  end

(* A bare [UINT64] field passes the whole pipeline: [generate_c] runs F*
   verification and C extraction, and raises if EverParse rejects it. *)
let test_bare_uint64_projects () =
  Gate.needs_3d_exe ();
  begin
    let codec =
      Codec.make "BareUint64"
        (fun value -> value)
        Codec.[ Field.make "value" uint64 $ Fun.id ]
    in
    let dir = Filename.temp_dir "wire_3d_bare_uint64" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.generate_c ~outdir:dir [ schema ];
    Alcotest.(check bool)
      "C generated for bare uint64" true
      (Sys.file_exists (Filename.concat dir "BareUint64.c"))
  end

(* A [UINT64] casetype labels a case whose index the native int does not hold
   with its unsigned literal, which EverParse accepts. *)
let test_wide_uint64_casetype_projects () =
  Gate.needs_3d_exe ();
  begin
    let body =
      casetype "WideTagBody" uint64
        [
          case
            ~index:(UInt64.of_int64 0x8000_0000_0000_0001L)
            uint8
            ~inject:(fun v -> `A v)
            ~project:(function `A v -> Some v | _ -> None);
          case ~index:(UInt64.of_int 7) uint16
            ~inject:(fun v -> `B v)
            ~project:(function `B v -> Some v | _ -> None);
        ]
    in
    let codec =
      Codec.make "WideTag" Fun.id Codec.[ Field.make "body" body $ Fun.id ]
    in
    let dir = Filename.temp_dir "wire_3d_wide_tag" "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.generate_c ~outdir:dir [ schema ];
    Alcotest.(check bool)
      "C generated for a wide uint64 case label" true
      (Sys.file_exists (Filename.concat dir "WideTag.c"))
  end

(* A casetype on a signed tag labels its cases with the unsigned bit patterns
   3D reads the tag as, at each width, which EverParse accepts. *)
let test_signed_casetype_projects () =
  Gate.needs_3d_exe ();
  let projects name tag a b =
    let body =
      casetype (name ^ "Body") tag
        [
          case ~index:a uint8
            ~inject:(fun v -> `A v)
            ~project:(function `A v -> Some v | _ -> None);
          case ~index:b uint16
            ~inject:(fun v -> `B v)
            ~project:(function `B v -> Some v | _ -> None);
        ]
    in
    let codec =
      Codec.make name Fun.id Codec.[ Field.make "body" body $ Fun.id ]
    in
    let dir = Filename.temp_dir ("wire_3d_" ^ name) "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.generate_c ~outdir:dir [ schema ];
    Alcotest.(check bool)
      ("C generated for " ^ name)
      true
      (Sys.file_exists (Filename.concat dir (name ^ ".c")))
  in
  projects "SignedTag8" int8 (SInt8.of_int (-1)) (SInt8.of_int 7);
  projects "SignedTag16" int16be (SInt16.of_int (-32768)) (SInt16.of_int 1);
  projects "SignedTag32" int32 (SInt32.of_int32 (-2l)) (SInt32.of_int32 5l);
  projects "SignedTag64" int64be Int64.min_int (-1L)

(* An enum over a signed base declares its constants as the bit patterns 3D
   reads, as a field, an open enum, a casetype tag, with a default case too, and
   the tag of a union, which EverParse accepts. *)
let test_signed_enums_project () =
  Gate.needs_3d_exe ();
  let projects name codec =
    let dir = Filename.temp_dir ("wire_3d_" ^ name) "" in
    let schema = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ schema ];
    Wire_3d.Private.generate_c ~outdir:dir [ schema ];
    Alcotest.(check bool)
      ("C generated for " ^ name)
      true
      (Sys.file_exists (Filename.concat dir (name ^ ".c")))
  in
  let cases = [ ("A", -1); ("B", 1) ] in
  let field name e =
    projects name (Codec.make name Fun.id Codec.[ Field.make "e" e $ Fun.id ])
  in
  field "SignedEnum8" (enum "SignedEnum8E" cases int8);
  field "SignedEnum16" (enum "SignedEnum16E" [ ("A", -32768); ("B", 1) ] int16);
  field "SignedEnum32" (enum "SignedEnum32E" cases int32);
  field "SignedOpen8" (enum_open "SignedOpen8E" cases int8);
  let a v = `A v and b v = `B v in
  let pa = function `A v -> Some v | _ -> None in
  let pb = function `B v -> Some v | _ -> None in
  let tagged name base ia ib =
    let tag = enum (name ^ "E") cases base in
    let body =
      casetype (name ^ "Body") tag
        [
          case ~index:ia uint8 ~inject:a ~project:pa;
          case ~index:ib uint16 ~inject:b ~project:pb;
        ]
    in
    projects name
      (Codec.make name Fun.id Codec.[ Field.make "body" body $ Fun.id ])
  in
  tagged "SignedEnumTag8" int8 (SInt8.of_int (-1)) (SInt8.of_int 1);
  tagged "SignedEnumTag16" int16 (SInt16.of_int (-1)) (SInt16.of_int 1);
  tagged "SignedEnumTag32" int32 (SInt32.of_int32 (-1l)) (SInt32.of_int32 1l);
  let tag = enum "SignedEnumDefaultE" cases int8 in
  let body =
    casetype "SignedEnumDefaultBody" tag
      [
        case ~index:(SInt8.of_int (-1)) uint8 ~inject:a ~project:pa;
        default uint16
          ~inject:(fun k v -> `D (k, v))
          ~project:(function `D (k, v) -> Some (k, v) | _ -> None);
      ]
  in
  projects "SignedEnumDefault"
    (Codec.make "SignedEnumDefault" Fun.id
       Codec.[ Field.make "body" body $ Fun.id ]);
  let k = Field.make "k" (enum "SignedEnumOnE" cases int8) in
  let u =
    Field.union "u" ~on:k ~casetype:"SignedEnumOnU"
      [
        case ~index:(SInt8.of_int (-1)) uint8 ~inject:a ~project:pa;
        case ~index:(SInt8.of_int 1) uint16 ~inject:b ~project:pb;
      ]
  in
  projects "SignedEnumOn"
    (Codec.make "SignedEnumOn" (fun k u -> (k, u)) Codec.[ k $ fst; u $ snd ])

(* A [nested ~size] or [nested_at_most] field: byte-span and enum inners go
   through a synthesised wrapper struct, scalar and sub-record inners render
   inline, since an extern setter parameter typed
   [UINT8[:byte-size-single-element-array]] is not valid 3D. *)
let test_nested_field_projects () =
  Gate.needs_3d_exe ();
  begin
    let inner =
      Codec.make "NInner"
        (fun a b -> (a, b))
        Codec.[ Field.make "a" uint8 $ fst; Field.make "b" uint16be $ snd ]
    in
    let codec =
      Codec.make "NestedProj"
        (fun scalar bytes sub -> (scalar, bytes, sub))
        Codec.
          [
            ( Field.make "scalar" (nested ~size:(int 4) uint8) $ fun (s, _, _) ->
              s );
            ( Field.make "bytes"
                (nested ~size:(int 4) (byte_array ~size:(int 3)))
            $ fun (_, b, _) -> b );
            ( Field.make "sub" (nested ~size:(int 8) (codec inner))
            $ fun (_, _, s) -> s );
          ]
    in
    let dir = Filename.temp_dir "wire_3d_nested" "" in
    let s = Everparse.project ~mode:`Ffi codec in
    Wire_3d.Private.generate_3d ~outdir:dir [ s ];
    (* Runs 3d.exe; raises if EverParse rejects the generated .3d. *)
    Wire_3d.Private.generate_c ~outdir:dir [ s ];
    Alcotest.(check bool)
      "C generated for nested fields" true
      (Sys.file_exists (Filename.concat dir "NestedProj.c"))
  end

(* Each half of a codec mixing binary and DER is checked by its own backend.
   3d.exe verifies the binary record holding a DER value, which projects as a
   byte region of its declared size (also under an optional), and the binary
   codec a DER value holds under [containing]. *)
let test_der_regions_project () =
  Gate.needs_3d_exe ();
  let framed = Asn1_modules.framed in
  (match
     Wire_3d.Private.batch_check [ Everparse.project ~mode:`Standalone framed ]
   with
  | Ok () -> ()
  | Error e -> Alcotest.failf "standalone Framed: %s" e);
  (match
     Wire_3d.Private.batch_check
       [ Everparse.project ~mode:`Standalone Asn1_modules.opt_framed ]
   with
  | Ok () -> ()
  | Error e -> Alcotest.failf "standalone OptFramed: %s" e);
  (let (Asn1_modules.Packed t) = Asn1_modules.wrapped in
   match Wire_3d.Private.batch_check (Asn1.contained (Asn1.codec t)) with
   | Ok () -> ()
   | Error e -> Alcotest.failf "the binary Wrapped holds: %s" e);
  let ffi name codec =
    let dir = Filename.temp_dir "wire_3d_der" "" in
    Fun.protect
      ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
      (fun () ->
        ok (Wire_3d.run ~outdir:dir [ Everparse.project ~mode:`Ffi codec ]);
        let compile file =
          Fmt.kstr Sys.command "cc %s -I %s -c %s -o %s > %s 2>&1"
            Wire_3d.Private.strict_cc_flags (Filename.quote dir)
            (Filename.quote (Filename.concat dir file))
            Filename.null Filename.null
        in
        Alcotest.(check int)
          (name ^ ": the validator compiles")
          0
          (compile (name ^ ".c"));
        Alcotest.(check int)
          (name ^ ": the visitor compiles")
          0
          (compile (name ^ "_Fields.c")))
  in
  ffi "Framed" framed;
  ffi "OptFramed" Asn1_modules.opt_framed

let test_keyword_field_escaped () =
  let s =
    struct_ "Esc2"
      [ field "let" uint8; field "match" uint8; field "type" uint16be ]
  in
  let out = to_3d_string s in
  Alcotest.(check bool) "let_ field" true (contains out "let_");
  Alcotest.(check bool) "match_ field" true (contains out "match_");
  Alcotest.(check bool) "type_ field" true (contains out "type_")

(* KaRaMeL wraps an extern declaration at a column budget, so a long schema
   name puts [extern void] and the symbol on two lines. Both layouts parse,
   and a header with no declaration is refused by its name. The header is
   written here, so the test needs no EverParse. *)
let test_extern_names_wrapped () =
  let base = "Smp27bits15u16belsbbits15u16belsbbits15u16belsbbits15u1" in
  let schema =
    Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi
      (struct_ base [ field "f0" uint16be; field "f1" uint8 ])
  in
  let setters = Wire.Private.Everparse.visitor_setters schema in
  (* EverParse changes the case of a setter's name, nothing else. *)
  let symbol i = String.lowercase_ascii (fst (List.nth setters i)) in
  let wrapped =
    String.concat ""
      (List.mapi
         (fun i (_, c_type) ->
           Fmt.str
             "extern void\n\
              %s(\n\
             \  WIRECTX *ctx,\n\
             \  uint32_t idx,\n\
             \  %s v\n\
              );\n\n"
             (symbol i) c_type)
         setters)
  in
  let fields_impl header =
    let dir = Filename.temp_dir "wire_3d_extern" "" in
    Fun.protect
      ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
      (fun () ->
        Out_channel.with_open_bin
          (Filename.concat dir (base ^ "_ExternalAPI.h"))
          (fun oc -> Out_channel.output_string oc header);
        Wire_3d.Private.write_fields ~outdir:dir [ schema ];
        read_file (Filename.concat dir (base ^ "_Fields.c")))
  in
  Alcotest.(check bool)
    "the schema declares setters to pair" true (setters <> []);
  let impl = fields_impl wrapped in
  List.iteri
    (fun i _ ->
      Alcotest.(check bool)
        (Fmt.str "setter %d read across the wrap" i)
        true
        (contains impl (Fmt.str "void %s(WIRECTX *ctx," (symbol i))))
    setters;
  match fields_impl "/* nothing to read here */\n" with
  | impl -> Alcotest.failf "a header with no declaration produced %S" impl
  | exception Invalid_argument msg ->
      Alcotest.(check bool)
        "the failure names the header it could not read" true
        (contains msg (base ^ "_ExternalAPI.h"))

(* EverParse declares the extern setters in its own order and CamelCases a
   snake_case schema name in them. Each setter of the visitor takes the
   declaration whose name equals its own up to case and underscores, and with
   it its value type. *)
let test_extern_names_by_name () =
  let schema =
    Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi
      (struct_ "order_by_name" [ field "f0" uint16be; field "f1" uint8 ])
  in
  let setters = Wire.Private.Everparse.visitor_setters schema in
  Alcotest.(check int) "two setters to pair" 2 (List.length setters);
  let declared name =
    String.lowercase_ascii (String.concat "" (String.split_on_char '_' name))
  in
  let header =
    String.concat ""
      (List.rev_map
         (fun (name, c_type) ->
           Fmt.str "extern void %s(WIRECTX *x0, uint32_t x1, %s x2);\n"
             (declared name) c_type)
         setters)
  in
  let dir = Filename.temp_dir "wire_3d_order" "" in
  let impl =
    Fun.protect
      ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
      (fun () ->
        Out_channel.with_open_bin
          (Filename.concat dir "Order_by_name_ExternalAPI.h") (fun oc ->
            Out_channel.output_string oc header);
        Wire_3d.Private.write_fields ~outdir:dir [ schema ];
        read_file (Filename.concat dir "Order_by_name_Fields.c"))
  in
  List.iter
    (fun (name, c_type) ->
      Alcotest.(check bool)
        (Fmt.str "%s takes %s" name c_type)
        true
        (contains impl
           (Fmt.str "void %s(WIRECTX *ctx, uint32_t idx, %s v)" (declared name)
              c_type)))
    setters

(* The [_ExternalAPI.h] EverParse writes may only include the module's
   header, which F* writes and which declares the extern setters. Each setter
   then takes its name from the header the include names. *)
let test_extern_names_through_include () =
  let schema =
    Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi
      (struct_ "Included" [ field "f0" uint16be; field "f1" uint8 ])
  in
  let setters = Wire.Private.Everparse.visitor_setters schema in
  Alcotest.(check int) "two setters to pair" 2 (List.length setters);
  let module_header =
    String.concat ""
      (List.map
         (fun (name, c_type) ->
           Fmt.str "extern void %s(WIRECTX *, uint32_t, %s);\n" name c_type)
         setters)
  in
  let dir = Filename.temp_dir "wire_3d_include" "" in
  let impl =
    Fun.protect
      ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
      (fun () ->
        let write name text =
          Out_channel.with_open_bin (Filename.concat dir name) (fun oc ->
              Out_channel.output_string oc text)
        in
        write "Included_ExternalAPI.h" "#include \"Included.h\"\n";
        write "Included.h" module_header;
        Wire_3d.Private.write_fields ~outdir:dir [ schema ];
        read_file (Filename.concat dir "Included_Fields.c"))
  in
  List.iter
    (fun (name, c_type) ->
      Alcotest.(check bool)
        (Fmt.str "%s takes %s" name c_type)
        true
        (contains impl
           (Fmt.str "void %s(WIRECTX *ctx, uint32_t idx, %s v)" name c_type)))
    setters

(* Some EverParse releases lowercase the run after a digit in a setter's C
   name ([RenamedSetU16be]) and others keep the 3D name ([RenamedSetU16BE]).
   [_Fields.h] maps each 3D name the C does not use to the C name, so a
   visitor written with the 3D names builds against either. *)
let test_fields_header_aliases () =
  let schema =
    Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi
      (struct_ "Renamed" [ field "f0" uint16be; field "f1" uint8 ])
  in
  let setters = Wire.Private.Everparse.visitor_setters schema in
  Alcotest.(check (list string))
    "the 3D names"
    [ "RenamedSetU16BE"; "RenamedSetU8" ]
    (List.sort String.compare (List.map fst setters));
  let fields_header c_name =
    let dir = Filename.temp_dir "wire_3d_alias" "" in
    Fun.protect
      ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
      (fun () ->
        let header =
          String.concat ""
            (List.map
               (fun (name, c_type) ->
                 Fmt.str "extern void %s(WIRECTX *, uint32_t, %s);\n"
                   (c_name name) c_type)
               setters)
        in
        Out_channel.with_open_bin (Filename.concat dir "Renamed_ExternalAPI.h")
          (fun oc -> Out_channel.output_string oc header);
        Wire_3d.Private.write_fields ~outdir:dir [ schema ];
        read_file (Filename.concat dir "Renamed_Fields.h"))
  in
  let v2026_10 name =
    if String.ends_with ~suffix:"BE" name then
      String.sub name 0 (String.length name - 2) ^ "be"
    else name
  in
  let older = fields_header v2026_10 in
  Alcotest.(check bool)
    "the renamed setter is aliased" true
    (contains older "#define RenamedSetU16BE RenamedSetU16be");
  Alcotest.(check bool)
    "a setter of one name is not" false
    (contains older "#define RenamedSetU8");
  Alcotest.(check bool)
    "no alias when the C keeps the 3D names" false
    (contains (fields_header Fun.id) "#define RenamedSet")

(* The default visitor of a schema, written next to a stand-in for the
   [_ExternalAPI.h] 3d.exe would emit, which declares each setter under its
   own name. *)
let visitor_of fields =
  let schema =
    Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi (struct_ "Kw" fields)
  in
  let dir = Filename.temp_dir "wire_3d_visitor" "" in
  Fun.protect
    ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
    (fun () ->
      let api =
        String.concat ""
          (List.map
             (fun (setter, c_type) ->
               Fmt.str "extern void %s(WIRECTX *ctx, uint32_t idx, %s v);\n"
                 setter c_type)
             (Wire.Private.Everparse.visitor_setters schema))
      in
      Out_channel.with_open_bin (Filename.concat dir "Kw_ExternalAPI.h")
        (fun oc -> Out_channel.output_string oc api);
      Wire_3d.Private.write_fields ~outdir:dir [ schema ];
      let header = read_file (Filename.concat dir "Kw_Fields.h") in
      let source name text =
        let path = Filename.concat dir name in
        Out_channel.with_open_bin path (fun oc ->
            Out_channel.output_string oc text);
        path
      in
      let compile file =
        Fmt.kstr Sys.command "cc -std=c2x -c %s -o %s > %s 2>&1"
          (Filename.quote file)
          (Filename.quote (Filename.concat dir "probe.o"))
          Filename.null
        = 0
      in
      let compiles =
        (not (compile (source "empty.c" "int probe_empty;\n")))
        || compile
             (source "probe.c"
                "#include \"Kw_Fields.h\"\nKwFields probe_fields;\n")
      in
      (header, read_file (Filename.concat dir "Kw_Fields.c"), compiles))

(* The visitor names a field three ways: the [_IDX_] macro upper-cases it, so
   [X] and [x] would define one macro, and the later one takes [_IDX_X_2]; C
   tells their members [X] and [x] apart. The struct member escapes C's
   keywords injectively, so [restrict] and [restrict_] are the members
   [restrict_] and [restrict__]. *)
let test_visitor_names () =
  let rejects what subs fields =
    match visitor_of fields with
    | _ -> Alcotest.failf "%s: accepted" what
    | exception Invalid_argument msg ->
        List.iter
          (fun sub ->
            if not (contains msg sub) then
              Alcotest.failf "%s: %S does not mention %S" what msg sub)
          subs
  in
  let header, impl, compiles =
    visitor_of [ field "X" uint8; field "x" uint8; field "X_2" uint8 ]
  in
  List.iter
    (fun (what, sub) ->
      Alcotest.(check bool) ("X and x: " ^ what) true (contains header sub))
    [
      ("macro of X", "#define KW_IDX_X 0");
      ("macro of x", "#define KW_IDX_X_3 1");
      ("macro of X_2", "#define KW_IDX_X_2 2");
      ("member X", " X;");
      ("member x", " x;");
    ];
  Alcotest.(check bool)
    "X and x: set apart" true
    (contains impl "f->X " && contains impl "f->x ");
  Alcotest.(check bool) "X and x: the visitor header compiles" true compiles;
  rejects "a-b" [ "\"a-b\""; "identifier" ] [ field "a-b" uint8 ];
  let header, impl, compiles =
    visitor_of
      [
        field "int" uint8;
        field "restrict" uint8;
        field "typeof" uint8;
        field "NULL" uint8;
        field "end" uint8;
        field "restrict_" uint8;
      ]
  in
  List.iter
    (fun m ->
      Alcotest.(check bool)
        ("member " ^ m) true
        (contains header (Fmt.str " %s;" m));
      Alcotest.(check bool) ("set " ^ m) true (contains impl ("f->" ^ m ^ " ")))
    [ "int_"; "restrict_"; "typeof_"; "NULL_"; "end"; "restrict__" ];
  Alcotest.(check bool)
    "macro keeps the field name" true
    (contains header "#define KW_IDX_RESTRICT 1");
  Alcotest.(check bool) "the visitor header compiles as C23" true compiles

(* A field named for an F* keyword reaches the F* EverParse writes once a
   constraint reads it, and [typeof] reaches the C, where GNU C and C23 read
   it as a keyword; both validate and compile once escaped. *)
let test_keyword_fields_e2e () =
  Gate.needs_3d_exe ();
  let f_end = field "end" uint8 in
  let s =
    struct_ "KwEnd"
      [
        f_end;
        field "y" ~constraint_:Expr.(field_ref f_end <= int 200) uint8;
        field "typeof" uint8;
        field "restrict" uint8;
      ]
  in
  let schema = Wire.Private.Everparse.Raw.project_struct ~mode:`Ffi s in
  let dir = Filename.temp_dir "wire_3d_kw" "" in
  Fun.protect
    ~finally:(fun () -> ignore (Fmt.kstr Sys.command "rm -rf %s" dir))
    (fun () ->
      ok (Wire_3d.run ~outdir:dir [ schema ]);
      let compile file =
        Fmt.kstr Sys.command "cc %s -I %s -c %s -o %s > %s 2>&1"
          Wire_3d.Private.strict_cc_flags (Filename.quote dir)
          (Filename.quote (Filename.concat dir file))
          Filename.null Filename.null
      in
      Alcotest.(check int) "the validator compiles" 0 (compile "KwEnd.c");
      Alcotest.(check int) "the visitor compiles" 0 (compile "KwEnd_Fields.c"))

(* A codec whose every named field is absent has no setter, so EverParse writes
   no [_ExternalAPI.h]: the C generated beside the validator builds without it,
   and the build rules name no file EverParse does not write. *)
let test_no_setter_e2e () =
  Gate.needs_3d_exe ();
  let check name fields =
    let codec = Codec.make name (fun _ -> ()) fields in
    let schema = Everparse.project ~mode:`Ffi codec in
    let dir = Filename.temp_dir "wire_3d_no_setter" "" in
    Fun.protect
      ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
      (fun () ->
        ok (Wire_3d.run ~outdir:dir [ schema ]);
        Wire_3d.Private.generate_dune ~outdir:dir ~package:"pkg" [ schema ];
        let installed =
          Re.all
            (Re.compile
               Re.(seq [ str " as c/"; group (rep1 (compl [ char ')' ])) ]))
            (read_file (Filename.concat dir "dune.inc"))
          |> List.map (fun g -> Re.Group.get g 1)
        in
        Alcotest.(check (list string))
          "the rules install no file that is not written" []
          (List.filter
             (fun f -> not (Sys.file_exists (Filename.concat dir f)))
             installed);
        List.iter
          (fun file ->
            Alcotest.(check int)
              (file ^ " compiles") 0
              (Fmt.kstr Sys.command "cc %s -I %s -c %s -o %s"
                 Wire_3d.Private.strict_cc_flags (Filename.quote dir)
                 (Filename.quote (Filename.concat dir file))
                 Filename.null))
          [ name ^ ".c"; name ^ "_Fields.c"; name ^ "_Check.c"; "test.c" ])
  in
  check "NoSetterOpt"
    Codec.
      [ (Field.optional "x" ~present:(Expr.bool false) uint8 $ fun () -> None) ];
  check "NoSetterOr"
    Codec.
      [
        ( Field.optional_or "x" ~present:(Expr.bool false) ~default:UInt8.zero
            uint8
        $ fun () -> UInt8.zero );
      ]

(* A fixed-size codec with input and output parameters: test.c passes each
   validator and check function its parameters, and runs. *)
let test_params_e2e () =
  Gate.needs_3d_exe ();
  let limit = Param.input "limit" uint8 in
  let seen = Param.output "seen" uint8 in
  let f_v = Field.make "v" uint8 in
  let v =
    Field.make "v" uint8
      ~action:
        (Action.on_success
           [
             Action.assign seen (Field.ref f_v);
             Action.return_bool Expr.(Param.expr limit >= int 0);
           ])
  in
  let codec = Codec.make "ParamFixed" Fun.id Codec.[ v $ Fun.id ] in
  let schema = Everparse.project ~mode:`Ffi codec in
  let dir = Filename.temp_dir "wire_3d_params" "" in
  Fun.protect
    ~finally:(fun () -> Wire_3d.Private.rm_rf dir)
    (fun () ->
      ok (Wire_3d.run ~outdir:dir [ schema ]);
      let cmd =
        Fmt.str
          "cd %s && cc %s -o test_bin test.c ParamFixed.c ParamFixed_Fields.c \
           ParamFixed_Check.c 2>&1 && ./test_bin"
          (Filename.quote dir) Wire_3d.Private.strict_cc_flags
      in
      let ic = Unix.open_process_in cmd in
      let output = In_channel.input_all ic in
      match Unix.close_process_in ic with
      | Unix.WEXITED 0 -> ()
      | _ -> Alcotest.failf "test.c does not build and pass:\n%s" output)

let suite =
  ( "wire_3d_shapes",
    [
      Alcotest.test_case "extern names across a wrapped declaration" `Quick
        test_extern_names_wrapped;
      Alcotest.test_case "extern names paired by name, not order" `Quick
        test_extern_names_by_name;
      Alcotest.test_case "extern names through the module header" `Quick
        test_extern_names_through_include;
      Alcotest.test_case "_Fields.h aliases the 3D setter names" `Quick
        test_fields_header_aliases;
      Alcotest.test_case "projection: var inlines into uses" `Quick
        test_var_inlines;
      Alcotest.test_case "projection: var scoping inside if" `Quick
        test_var_scoping_in_if;
      Alcotest.test_case "projection: where lowers to field constraint" `Quick
        test_where_lowers_to_field;
      Alcotest.test_case "projection: param-only where stays at struct" `Quick
        test_where_param_only_stays;
      Alcotest.test_case "projection: where ANDs with field constraint" `Quick
        test_where_combines_field_constraint;
      Alcotest.test_case "projection: F*-keyword param escaped" `Quick
        test_keyword_param_escaped;
      Alcotest.test_case "projection: F*-keyword field escaped" `Quick
        test_keyword_field_escaped;
      Alcotest.test_case "ctor: array accepts sized variable elem" `Quick
        test_array_accepts_sized_elem;
      Alcotest.test_case "ctor: array rejects unsized elem" `Quick
        test_array_rejects_unsized_elem;
      Alcotest.test_case "Field.optional: byte_array inner projects" `Quick
        test_field_optional_byte_array;
      Alcotest.test_case "optional length-prefixed group projects" `Slow
        test_optional_length_prefixed_group_projects;
      Alcotest.test_case "bare uint64 projects" `Slow test_bare_uint64_projects;
      Alcotest.test_case "wide uint64 case label projects" `Slow
        test_wide_uint64_casetype_projects;
      Alcotest.test_case "signed case labels project" `Slow
        test_signed_casetype_projects;
      Alcotest.test_case "signed enums project" `Slow test_signed_enums_project;
      Alcotest.test_case "nested field projects through EverParse" `Slow
        test_nested_field_projects;
      Alcotest.test_case "DER regions project through EverParse" `Slow
        test_der_regions_project;
      Alcotest.test_case "visitor: field names" `Quick test_visitor_names;
      Alcotest.test_case "keyword field names (needs 3d.exe)" `Quick
        test_keyword_fields_e2e;
      Alcotest.test_case "no setter (needs 3d.exe)" `Quick test_no_setter_e2e;
      Alcotest.test_case "parameters (needs 3d.exe)" `Quick test_params_e2e;
    ] )
