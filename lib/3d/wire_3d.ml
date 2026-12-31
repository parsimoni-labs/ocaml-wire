(** Generate verified C libraries from Wire codecs via EverParse. *)

open Wire.Private.Everparse
open Proc

(* EverParse's identifier mangling, [pascal_case] in [src/3d/Target.fst]. A
   digit counts as uppercase ([uppercase '2' = '2']), so the characters after
   one are lowercased too: [TPM2B] becomes [Tpm2b]. EverParse names the
   validator [pascal_case (module ^ "_validate_" ^ codec)], so a check function
   links only if this matches it exactly. *)
let pascal_case name =
  if not (String.contains name '_') then String.capitalize_ascii name
  else begin
    let keep = 0 and up = 1 and low = 2 in
    let what_next = ref up in
    let b = Buffer.create (String.length name) in
    String.iter
      (fun c ->
        if c = '_' then what_next := up
        else begin
          if !what_next = keep then Buffer.add_char b c
          else if !what_next = up then
            Buffer.add_char b (Char.uppercase_ascii c)
          else Buffer.add_char b (Char.lowercase_ascii c);
          if Char.uppercase_ascii c = c then what_next := low
          else if Char.lowercase_ascii c = c then what_next := keep
        end)
      name;
    Buffer.contents b
  end

(* EverParse mangles a declaration's name as one component of an
   underscore-separated C identifier. The trailing [_] puts [pascal_case] in
   that mode even for a name with no underscore of its own. *)
let everparse_name name = pascal_case (String.capitalize_ascii name ^ "_")

(* EverParse names the validator of the struct [name] of the 3D module
   [module_name] [pascal_case (module_name ^ "_validate_" ^ tag)]. *)
let validator_of ~module_name name =
  pascal_case
    (module_name ^ "_validate_" ^ Wire.Private.Types.struct_tag_name name)

let validator_name name =
  validator_of ~module_name:(String.capitalize_ascii name) name

(* The check function of the struct [name] of the 3D module [module_name]
   takes the name EverParse gives its own wrapper of that validator. *)
let check_of ~module_name name =
  pascal_case (module_name ^ "_check_" ^ Wire.Private.Types.struct_tag_name name)

(* EverParse names its C files after the [.3d] file, which
   [Wire.Everparse.filename] capitalizes, so every file name goes through
   [file_base] for the dune targets to match. Identifiers in the C go through
   [c_ident], which also drops underscores: [rpmsg_endpoint_info] is
   [RpmsgEndpointInfo]. *)
let file_base (s : t) =
  Wire.Private.Everparse.validate_output_name (Wire.Everparse.name s);
  String.capitalize_ascii (Wire.Everparse.name s)

let c_ident (s : t) = everparse_name (Wire.Everparse.name s)

(* Both mangles are many-to-one, and two codecs that share a generated file
   overwrite each other in silence. File names collide up to case, which macOS
   and Windows fold ([header] and [Header] both write [Header.3d]); C
   identifiers collide up to underscores and uppercase runs ([TMFrame] and
   [Tmframe] share the [TmframeFields] struct and its include guard). *)
let check_name_collisions schemas =
  let check what ?(fold = Fun.id) key =
    let seen = Hashtbl.create 16 in
    List.iter
      (fun (s : t) ->
        let k = key s in
        match Hashtbl.find_opt seen (fold k) with
        | Some first ->
            Fmt.invalid_arg
              "Wire_3d: codecs %S and %S both generate %s %S; rename one of \
               them"
              first (Wire.Everparse.name s) what k
        | None -> Hashtbl.add seen (fold k) (Wire.Everparse.name s))
      schemas
  in
  check "the file" ~fold:String.lowercase_ascii (fun s -> file_base s ^ ".3d");
  check "the C identifier" c_ident

let extern_api_file s = file_base s ^ "_ExternalAPI.h"
let extern_api_path ~outdir s = Filename.concat outdir (extern_api_file s)

(* EverParse writes [_ExternalAPI.h] only for a module with an extern
   function, so for none where no field has a setter. *)
let has_extern_api s = Wire.Private.Everparse.visitor_setters s <> []

let quoted_includes text =
  List.filter_map
    (fun line ->
      match String.split_on_char '"' (String.trim line) with
      | [ directive; name; _ ]
        when String.equal
               (String.concat ""
                  (String.split_on_char ' ' (String.trim directive)))
               "#include" ->
          Some name
      | _ -> None)
    (String.split_on_char '\n' text)

(* The text of the header [path], followed by that of every header it
   includes, in turn, by a quoted name that is a file in [outdir]. *)
let header_text ~outdir path =
  let seen = Hashtbl.create 4 in
  let rec read path =
    if Hashtbl.mem seen path || not (Sys.file_exists path) then ""
    else begin
      Hashtbl.add seen path ();
      let text = In_channel.with_open_text path In_channel.input_all in
      String.concat "\n"
        (text
        :: List.map
             (fun name -> read (Filename.concat outdir name))
             (quoted_includes text))
    end
  in
  read path

(* The extern callback names are read straight out of the [_ExternalAPI.h]
   file EverParse has just generated rather than predicted with [pascal_case],
   so the visitor defines exactly what that header declares.

   Since v2026.11, [_ExternalAPI.h] declares nothing itself: it includes the
   module's header, which F* writes and which holds the declarations, so the
   headers it includes are read with it.

   KaRaMeL pretty-prints the declaration to a column budget, so a long enough
   schema name puts [extern void] and the name it introduces on separate lines.
   Scanning the file as one string rather than line by line reads both layouts. *)
let read_extern_names ~outdir s =
  let text = header_text ~outdir (extern_api_path ~outdir s) in
  let len = String.length text in
  let prefix = "extern void" in
  let plen = String.length prefix in
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let is_ident c =
    (c >= 'A' && c <= 'Z')
    || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9')
    || c = '_'
  in
  let starts_prefix i =
    i + plen <= len
    &&
    let rec same k = k = plen || (text.[i + k] = prefix.[k] && same (k + 1)) in
    same 0
  in
  let skip pred i =
    let j = ref i in
    while !j < len && pred text.[!j] do
      incr j
    done;
    !j
  in
  let rec scan i acc =
    if i >= len then List.rev acc
    else if starts_prefix i && i + plen < len && is_space text.[i + plen] then
      let start = skip is_space (i + plen) in
      let stop = skip is_ident start in
      if stop > start && stop < len && text.[stop] = '(' then
        scan stop (String.sub text start (stop - start) :: acc)
      else scan (i + plen) acc
    else scan (i + 1) acc
  in
  scan 0 []

let write_3d ~outdir schemas =
  check_name_collisions schemas;
  Wire.Everparse.write ~layout:`Separate ~outdir schemas

let three_d_exe = "everparse-3d.exe"
let tool () = Proc.tool three_d_exe

let everparse_version exe =
  match run exe [ "--version" ] with
  | 0, output -> (
      match String.split_on_char '\n' output with
      | version :: _ when version <> "" -> version
      | _ -> Fmt.failwith "%s --version returned no version" exe)
  | n, _ -> Fmt.failwith "%s --version exited with code %d" exe n

let provenance_file three_d =
  Filename.remove_extension (Filename.basename three_d) ^ ".provenance"

let schema_digest ~outdir three_d =
  Digest.BLAKE256.(to_hex (file (Filename.concat outdir three_d)))

let write_provenance ~outdir ~version three_d =
  let digest = schema_digest ~outdir three_d in
  let path = Filename.concat outdir (provenance_file three_d) in
  Out_channel.with_open_bin path (fun oc ->
      Fmt.pf
        (Format.formatter_of_out_channel oc)
        "schema-blake2b-256: %s\neverparse: %s\n%!" digest version)

let recorded_digest path =
  let prefix = "schema-blake2b-256: " in
  In_channel.with_open_bin path In_channel.input_lines
  |> List.find_map (fun line ->
      if String.starts_with ~prefix line then
        Some
          (String.sub line (String.length prefix)
             (String.length line - String.length prefix))
      else None)
  |> function
  | Some digest -> digest
  | None -> Fmt.failwith "%s: missing schema-blake2b-256" path

(* A stamp is only ever written beside the C that EverParse produced from that
   exact [.3d], so a recorded hash that no longer matches means the committed C
   is stale. Fail instead of emitting a promotable diff: promoting a recomputed
   stamp would relabel the stale C as current and hide the drift for good. *)
let check_provenance ~outdir three_d_files =
  List.iter
    (fun three_d ->
      let stamp = Filename.concat outdir (provenance_file three_d) in
      let recorded = recorded_digest stamp in
      let actual = schema_digest ~outdir three_d in
      if recorded <> actual then
        Fmt.failwith
          "stale generated C: %s records schema-blake2b-256 %s but %s hashes \
           to %s; regenerate with BUILD_EVERPARSE=1 dune build @3d"
          stamp recorded three_d actual)
    three_d_files

let everparse_dir () =
  Filename.dirname (Filename.dirname (get_tool three_d_exe))

(* A freestanding endianness branch for EverParseEndianness.h. The shipped
   header keys byte order off an OS (<endian.h> on Linux, OSSwap on macOS, ...)
   and [#error]s when none matches, so it does not compile for a no-OS target
   like a unikernel (which defines neither [__linux__] nor [__APPLE__]). Any GCC
   or Clang exposes byte order as [__BYTE_ORDER__] and byte-swaps with
   [__builtin_bswap*] without an OS, so this branch, spliced in before the
   [#error], makes the header portable to a cross target. *)
let endianness_freestanding_branch =
  {|#elif (defined(__GNUC__) || defined(__clang__)) && defined(__BYTE_ORDER__)
/* Freestanding target with no OS <endian.h> (e.g. a unikernel): take byte
   order from the compiler and byte-swap with its builtins. */
#  if __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
#    define htobe16(x) __builtin_bswap16(x)
#    define htole16(x) (x)
#    define be16toh(x) __builtin_bswap16(x)
#    define le16toh(x) (x)
#    define htobe32(x) __builtin_bswap32(x)
#    define htole32(x) (x)
#    define be32toh(x) __builtin_bswap32(x)
#    define le32toh(x) (x)
#    define htobe64(x) __builtin_bswap64(x)
#    define htole64(x) (x)
#    define be64toh(x) __builtin_bswap64(x)
#    define le64toh(x) (x)
#  else
#    define htobe16(x) (x)
#    define htole16(x) __builtin_bswap16(x)
#    define be16toh(x) (x)
#    define le16toh(x) __builtin_bswap16(x)
#    define htobe32(x) (x)
#    define htole32(x) __builtin_bswap32(x)
#    define be32toh(x) (x)
#    define le32toh(x) __builtin_bswap32(x)
#    define htobe64(x) (x)
#    define htole64(x) __builtin_bswap64(x)
#    define be64toh(x) (x)
#    define le64toh(x) __builtin_bswap64(x)
#  endif

|}

(* The EverParse anchor the freestanding branch is spliced before: the
   fallthrough that rejects an unrecognized platform. EverParse ships this
   header with CRLF line endings, so the blank line between the two directives
   is matched as a run of newline characters rather than pinned to [\n]. *)
let endianness_unsupported_anchor =
  Re.compile
    (Re.seq
       [
         Re.str "#else";
         Re.rep1 (Re.set "\r\n");
         Re.str "#error \"Unsupported platform\"";
       ])

(* Present once the freestanding branch is spliced in, so a second pass over
   the file does not add it twice. *)
let endianness_freestanding_marker =
  Re.compile (Re.str "defined(__BYTE_ORDER__)")

let with_freestanding_endianness content =
  if Re.execp endianness_freestanding_marker content then content
  else if not (Re.execp endianness_unsupported_anchor content) then
    failwith
      "EverParseEndianness.h: no \"Unsupported platform\" fallthrough to \
       splice the freestanding byte-order branch before; EverParse's header \
       layout changed"
  else
    Re.replace ~all:false endianness_unsupported_anchor
      ~f:(fun g -> endianness_freestanding_branch ^ Re.Group.get g 0)
      content

(* Patch the [EverParseEndianness.h] in [outdir], else the EverParse
   release's copy, so it compiles for a target with no <endian.h>. 3d.exe
   overwrites this header on every run, so the patch runs after it. *)
let patch_everparse_endianness ~outdir =
  let dst = Filename.concat outdir "EverParseEndianness.h" in
  let src =
    if Sys.file_exists dst then dst
    else begin
      let src =
        List.fold_left Filename.concat (everparse_dir ())
          [ "lib"; "everparse"; "3d"; "EverParseEndianness.h" ]
      in
      if not (Sys.file_exists src) then
        Fmt.failwith "Cannot find EverParseEndianness.h at %s" src;
      src
    end
  in
  let content = In_channel.with_open_bin src In_channel.input_all in
  let patched = with_freestanding_endianness content in
  Out_channel.with_open_bin dst (fun oc -> Out_channel.output_string oc patched)

(* The [_ExternalTypedefs.h] the validator and the check functions include:
   [WIRECTX] is the [<Name>Fields] struct of the default visitor. A custom
   visitor, such as {!Wire_stubs}', replaces this file and leaves
   [<Name>_Fields.c] out of its link. *)
let write_external_typedefs ~outdir schemas =
  check_name_collisions schemas;
  List.iter
    (fun s ->
      if Wire.Private.Everparse.uses_wire_ctx s then begin
        let path =
          Filename.concat outdir (file_base s ^ "_ExternalTypedefs.h")
        in
        let oc = open_out path in
        Fmt.pf
          (Format.formatter_of_out_channel oc)
          "#ifndef WIRECTX_DEFINED@\n\
           #define WIRECTX_DEFINED@\n\
           typedef struct %sFields WIRECTX;@\n\
           #endif@\n"
          (c_ident s);
        close_out oc
      end)
    schemas

let visitor_prefix s =
  String.uppercase_ascii (c_ident s) |> fun p ->
  String.map (fun c -> if c = '-' then '_' else c) p

(* The [_IDX_] macro of each of [fields]: the name upper-cased, and named
   apart where two names upper-case alike ([_IDX_X] and [_IDX_X_2]). *)
let index_macros s fields =
  let names =
    Wire.Private.Names.apart String.uppercase_ascii
      (List.map (fun f -> Some f.Wire.Private.Everparse.name) fields)
  in
  List.map
    (fun n -> visitor_prefix s ^ "_IDX_" ^ n)
    (List.filter_map Fun.id names)

(* A field names a member and a macro of the visitor, so it must be a C
   identifier. *)
let check_visitor_names s =
  List.iter
    (fun (f : Wire.Private.Everparse.visitor_field) ->
      if not (Wire.Private.Names.is_identifier f.name) then
        Fmt.invalid_arg
          "Wire_3d: in %S, field %S is not an identifier \
           ([A-Za-z_][A-Za-z0-9_]*) and cannot name a visitor member; rename \
           it"
          (Wire.Everparse.name s) f.name)
    (Wire.Private.Everparse.visitor_fields s)

(* The [_Fields.h] of the default visitor: the [_IDX_] macros and a struct
   with a member per named field. [names] pairs each setter's 3D name with its
   C name. *)
let write_fields_header ~outdir s names =
  let fields = Wire.Private.Everparse.visitor_fields s in
  let base = file_base s in
  let ident = c_ident s in
  let path = Filename.concat outdir (base ^ "_Fields.h") in
  let oc = open_out path in
  let ppf = Format.formatter_of_out_channel oc in
  let pr fmt = Fmt.pf ppf fmt in
  let guard =
    String.uppercase_ascii ident ^ "_FIELDS_H" |> fun g ->
    String.map (fun c -> if c = '-' then '_' else c) g
  in
  pr "#ifndef %s@\n" guard;
  pr "#define %s@\n" guard;
  pr "#include <stdint.h>@\n@\n";
  pr "/* Field indices, the [idx] the validator passes to each setter:@\n";
  pr "   a custom visitor switches on them to keep a subset. */@\n";
  List.iter2
    (fun f macro -> pr "#define %s %d@\n" macro f.Wire.Private.Everparse.idx)
    fields (index_macros s fields);
  if fields <> [] then pr "@\n";
  pr
    "/* Default visitor: one typed member per named field. Pass a pointer to@\n";
  pr "   [%sFields] as [WIRECTX *] when you want every field populated. */@\n"
    ident;
  pr "typedef struct %sFields {@\n" ident;
  List.iter
    (fun f ->
      pr "  %s %s;@\n" f.Wire.Private.Everparse.c_type
        (Wire.Private.Everparse.visitor_member f.name))
    fields;
  if fields = [] then pr "  int _unused;@\n";
  pr "} %sFields;@\n" ident;
  let renamed = List.filter (fun (logical, c) -> logical <> c) names in
  if renamed <> [] then begin
    pr "@\n/* The 3D name of each setter the C spells otherwise, so that a@\n";
    pr "   visitor defining its setters under the 3D names builds against@\n";
    pr "   the C of any EverParse release. */@\n";
    List.iter (fun (logical, c) -> pr "#define %s %s@\n" logical c) renamed
  end;
  pr "#endif@\n";
  Format.pp_print_flush ppf ();
  close_out oc

(* One [case N:] of a setter. A member has the integer type its setter is
   passed (a float field holds its bit pattern), so the value is cast to it. *)
let emit_setter_case ppf logical f =
  if String.equal f.Wire.Private.Everparse.setter logical then
    let member = Wire.Private.Everparse.visitor_member f.name in
    Fmt.pf ppf "    case %d: f->%s = (%s) v; break;@\n" f.idx member f.c_type

(* The setter names are read from the generated [_ExternalAPI.h]: each setter
   takes the declared name equal to its own up to case and underscores, the
   only changes EverParse makes to a symbol. *)
let setter_key name =
  String.lowercase_ascii (String.concat "" (String.split_on_char '_' name))

let physical_setter_names ~outdir s setters =
  let declared = read_extern_names ~outdir s in
  List.map
    (fun (logical, _) ->
      let key = setter_key logical in
      match List.find_opt (fun p -> setter_key p = key) declared with
      | Some p -> p
      | None ->
          Fmt.invalid_arg
            "Wire_3d: codec %S declares the extern setter %s but %s does not; \
             the generated header is not in a layout this understands"
            (Wire.Everparse.name s) logical
            (extern_api_path ~outdir s))
    setters

let write_fields_impl ~outdir s physical_names =
  let fields = Wire.Private.Everparse.visitor_fields s in
  let setters = Wire.Private.Everparse.visitor_setters s in
  let base = file_base s in
  let ident = c_ident s in
  let path = Filename.concat outdir (base ^ "_Fields.c") in
  let oc = open_out path in
  let ppf = Format.formatter_of_out_channel oc in
  let pr fmt = Fmt.pf ppf fmt in
  pr "#include <stdint.h>@\n";
  pr "#include <string.h>@\n";
  pr "#include \"%s_Fields.h\"@\n" base;
  pr "#include \"%s_ExternalTypedefs.h\"@\n" base;
  if has_extern_api s then pr "#include \"%s\"@\n" (extern_api_file s);
  pr "@\n";
  (* In a translation unit including several [_Fields.c], only the first
     [_ExternalTypedefs.h] defines [WIRECTX], so each setter casts it to its
     own struct. *)
  List.iter2
    (fun (logical, val_c_type) physical ->
      pr "void %s(WIRECTX *ctx, uint32_t idx, %s v) {@\n" physical val_c_type;
      pr "  %sFields *f = (%sFields *) ctx;@\n" ident ident;
      pr "  switch (idx) {@\n";
      List.iter (fun f -> emit_setter_case ppf logical f) fields;
      pr "    default: (void) f; (void) v; break;@\n";
      pr "  }@\n";
      pr "}@\n@\n")
    setters physical_names;
  Format.pp_print_flush ppf ();
  close_out oc

let write_fields ~outdir schemas =
  check_name_collisions schemas;
  List.iter check_visitor_names schemas;
  List.iter
    (fun s ->
      if Wire.Private.Everparse.uses_wire_ctx s then begin
        let setters = Wire.Private.Everparse.visitor_setters s in
        let physical = physical_setter_names ~outdir s setters in
        write_fields_header ~outdir s
          (List.map2 (fun (logical, _) c -> (logical, c)) setters physical);
        write_fields_impl ~outdir s physical
      end)
    schemas

(* The files of a schema whose validator takes a [WIRECTX]: its typedefs,
   EverParse's extern API and the default visitor. *)
let wire_ctx_files schemas =
  List.concat_map
    (fun s ->
      if Wire.Private.Everparse.uses_wire_ctx s then
        let base = file_base s in
        [ base ^ "_ExternalTypedefs.h" ]
        @ (if has_extern_api s then [ extern_api_file s ] else [])
        @ [ base ^ "_Fields.h"; base ^ "_Fields.c" ]
      else [])
    schemas

let fields_c_files schemas =
  List.filter_map
    (fun s ->
      if Wire.Private.Everparse.uses_wire_ctx s then
        Some (file_base s ^ "_Fields.c")
      else None)
    schemas

(* The check function of the entrypoint of [s] in the 3D module
   [module_name], with the parameters of its validator. The [WIRECTX] of a
   schema that takes one is its output parameter [ctx]. *)
let check_entry ~module_name s =
  let ctx = Wire.Private.Everparse.uses_wire_ctx s in
  let param p =
    let c_type = Wire.Private.param_c_type p in
    if not (Wire.Private.param_is_mutable p) then Check_wrapper.Input c_type
    else if ctx && Wire.Private.param_name p = "ctx" then Ctx
    else Output c_type
  in
  Option.map
    (fun st ->
      let name = Raw.struct_name st in
      {
        Check_wrapper.check = check_of ~module_name name;
        validator = validator_of ~module_name name;
        params = List.map param (Raw.struct_params st);
      })
    (Wire.Private.Everparse.entrypoint_struct s)

(* [<Name>_Check.c] and [<Name>_Check.h] of each schema with an
   entrypoint. *)
let check_files schemas =
  List.concat_map
    (fun s ->
      match Wire.Private.Everparse.entrypoint_struct s with
      | Some _ ->
          let base = file_base s in
          [ Check_wrapper.source_file base; Check_wrapper.header_file base ]
      | None -> [])
    schemas

let write_checks ~outdir schemas =
  List.iter
    (fun s ->
      let base = file_base s in
      Option.iter
        (fun e -> Check_wrapper.write ~outdir ~base [ e ])
        (check_entry ~module_name:base s))
    schemas

(* EverParse releases from v2026.10 extract the validators through Custard,
   whose default [--custard_norm_budget] fails on a flat record of 16 fields
   (Error 365). 3d.exe passes F* no flag of ours, so it runs F* through a
   script that adds this budget. *)
let custard_norm_budget = 50_000_000

(* Whether [version], as [3d.exe --version] prints it ("EverParse/3d
   v2026.10.27"), names a release that extracts through Custard. *)
let has_custard version =
  let release word =
    match String.split_on_char '.' word with
    | year :: month :: _ when String.length year > 1 && year.[0] = 'v' -> (
        let year = String.sub year 1 (String.length year - 1) in
        match (int_of_string_opt year, int_of_string_opt month) with
        | Some y, Some m -> Some (y, m)
        | _ -> None)
    | _ -> None
  in
  match List.find_map release (String.split_on_char ' ' version) with
  | Some r -> r >= (2026, 10)
  | None -> false

(* The script that runs [fstar] with the larger budget, in the temporary
   directory under a name derived from its contents, so every job shares one
   copy, written once by rename. *)
let fstar_wrapper fstar =
  let script =
    Fmt.str "#!/bin/sh\nexec %s \"$@\" --custard_norm_budget %d\n"
      (Filename.quote fstar) custard_norm_budget
  in
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      ("wire-fstar-" ^ Digest.to_hex (Digest.string script) ^ ".sh")
  in
  if not (Sys.file_exists path) then begin
    let tmp =
      Filename.temp_file ~temp_dir:(Filename.dirname path) "wire-fstar" ".sh"
    in
    Out_channel.with_open_bin tmp (fun oc -> output_string oc script);
    Unix.chmod tmp 0o755;
    Sys.rename tmp path
  end;
  path

(* The F* 3d.exe runs: the one beside [exe], else the one in PATH. *)
let everparse_fstar exe =
  let own = Filename.concat (Filename.dirname exe) "fstar.exe" in
  if executable own then own else "fstar.exe"

(* The flags that make an EverParse tool run [fstar] with the larger budget:
   none on Windows, where the script cannot run. *)
let custard_flags fstar =
  if Sys.win32 then [] else [ "--fstar"; fstar_wrapper fstar ]

(* The flags that make 3d.exe [exe] run F* with the larger budget: none for a
   release without Custard or a version that does not parse. *)
let fstar_flags exe =
  match everparse_version exe with
  | version when has_custard version -> custard_flags (everparse_fstar exe)
  | _ -> []
  | exception (Failure _ | Unix.Unix_error _) -> []

(* Run 3d.exe with [fstar], then [flags], on [file] in [outdir], writing
   there. Paths are absolute since the working directory is shared by every
   domain and never changes. *)
let run_3d ?output ~fstar ~outdir exe flags file =
  let outdir = absolute_path outdir in
  let output =
    match output with
    | Some (File log) -> Some (File (absolute_path log))
    | (Some (Inherit | Dev_null) | None) as o -> o
  in
  spawn ?output exe
    (fstar @ flags @ [ "--odir"; outdir; Filename.concat outdir file ])

let everparse_headers = [ "EverParse.h"; "EverParseEndianness.h" ]

(* Copy into [outdir] the files a 3d.exe run on [three_d] wrote in [dir].
   Each lands under a temporary name and is renamed into place, so a header
   two concurrent runs publish is never seen half written. *)
let publish ~dir ~outdir three_d =
  let base = Filename.remove_extension three_d in
  Array.iter
    (fun f ->
      if
        f <> three_d
        && (String.starts_with ~prefix:base f || List.mem f everparse_headers)
      then begin
        let tmp = Filename.temp_file ~temp_dir:outdir f ".part" in
        copy_file ~src:(Filename.concat dir f) ~dst:tmp;
        Sys.rename tmp (Filename.concat outdir f)
      end)
    (Sys.readdir dir)

(* Each file runs through 3d.exe in a directory of its own, since concurrent
   runs race on the intermediate files EverParse writes beside its output. *)
let run_everparse_files ?quiet ~outdir files =
  let exe = get_tool three_d_exe in
  let version = everparse_version exe in
  let fstar = fstar_flags exe in
  let job f dir =
    let three_d = Filename.basename f in
    copy_file ~src:(Filename.concat outdir f) ~dst:(Filename.concat dir three_d);
    run_3d ~fstar ~outdir:dir exe [ "--batch" ] three_d
    |> check_exit exe ~input:f;
    write_provenance ~outdir:dir ~version three_d;
    publish ~dir ~outdir three_d
  in
  run_pool ?quiet (List.map (fun f -> (f, job f)) files);
  (* Last, because every 3d.exe run above writes this header. *)
  patch_everparse_endianness ~outdir

let run_everparse ?(quiet = true) ~outdir schemas =
  run_everparse_files ~quiet ~outdir (List.map Wire.Everparse.filename schemas)

let parse_3d ?(batch = false) ~outdir file =
  let exe = get_tool three_d_exe in
  let log_path = Filename.temp_file "wire_parse_3d" ".log" in
  (* 3d.exe emits diagnostics to stdout, so capture both streams. *)
  let flags = if batch then [ "--batch" ] else [] in
  let ret, captured =
    Fun.protect
      ~finally:(fun () -> try Sys.remove log_path with Sys_error _ -> ())
      (fun () ->
        let status =
          run_3d ~output:(File log_path) ~fstar:(fstar_flags exe) ~outdir exe
            flags file
        in
        (process_status_code status, read_file log_path))
  in
  if ret = 0 then Ok ()
  else
    let msg =
      String.split_on_char '\n' captured
      |> List.filter (fun l ->
          let l = String.trim l in
          l <> ""
          && not (String.length l >= 11 && String.sub l 0 11 = "Processing "))
      |> String.concat "\n"
    in
    Error (if msg = "" then Fmt.str "exit %d" ret else msg)

let emit_sanity_check ppf ~name ~validator ~ctx_arg wire_size =
  let pr fmt = Fmt.pf ppf fmt in
  (* Every later check assumes the validator consumes the codec's fixed size,
     so a mismatch aborts the test binary. *)
  pr "    r = %s(%sNULL, counting_error_handler, buf, %d, 0);\n" validator
    ctx_arg wire_size;
  pr "    if (!EverParseIsSuccess(r) || r != %d) {\n" wire_size;
  pr "      fprintf(stderr,\n";
  pr "        \"FATAL: %s size mismatch -- Codec.fixed_size is %d bytes, \"\n"
    name wire_size;
  pr "        \"EverParse validator returned %%llu. Fix the OCaml codec's \"\n";
  pr "        \"fields or the .3d projection.\\n\",\n";
  pr "        (unsigned long long) r);\n";
  pr "      return 2;\n";
  pr "    }\n"

let emit_truncation_checks ppf ~validator ~ctx_arg wire_size =
  let pr fmt = Fmt.pf ppf fmt in
  pr "    r = %s(%sNULL, counting_error_handler, buf, %d, 0);\n" validator
    ctx_arg (wire_size * 2);
  pr "    CHECK(\"larger buffer validates\", EverParseIsSuccess(r));\n";
  pr "    CHECK(\"position is %d not %d\", r == %d);\n" wire_size
    (wire_size * 2) wire_size;
  pr "\n";
  pr "    for (uint64_t len = 0; len < %d; len++) {\n" wire_size;
  pr "      error_count = 0;\n";
  pr "      r = %s(%sNULL, counting_error_handler, buf, len, 0);\n" validator
    ctx_arg;
  pr "      CHECK(\"truncated to len fails\", EverParseIsError(r));\n";
  pr "    }\n";
  pr "\n";
  pr "    r = %s(%sNULL, counting_error_handler, buf, 0, 0);\n" validator
    ctx_arg;
  pr "    CHECK(\"empty input fails\", EverParseIsError(r));\n"

let emit_random_checks ppf ~validator ~ctx_arg wire_size =
  let pr fmt = Fmt.pf ppf fmt in
  pr "    srand(42);\n";
  pr "    for (int i = 0; i < 1000; i++) {\n";
  pr "      for (int j = 0; j < %d; j++)\n" wire_size;
  pr "        buf[j] = (uint8_t)(rand() & 0xff);\n";
  pr "      r = %s(%sNULL, counting_error_handler, buf, %d, 0);\n" validator
    ctx_arg wire_size;
  pr "      CHECK(\"random buffer validates\", EverParseIsSuccess(r));\n";
  pr "      CHECK(\"random position correct\", r == %d);\n" wire_size;
  pr "    }\n"

(* The check function accepts the zero record and refuses it followed by one
   more byte. *)
let emit_check_test ppf ~check ~ctx_arg wire_size =
  let pr fmt = Fmt.pf ppf fmt in
  pr "    {\n";
  pr "      uint8_t tail[%d] = {0};\n" (wire_size + 1);
  pr "      CHECK(\"check accepts the record\", %s(%stail, %d));\n" check
    ctx_arg wire_size;
  pr "      CHECK(\"check refuses a trailing byte\", !%s(%stail, %d));\n" check
    ctx_arg (wire_size + 1);
  pr "    }\n"

let emit_schema_test ppf s wire_size =
  let pr fmt = Fmt.pf ppf fmt in
  let check =
    match check_entry ~module_name:(file_base s) s with
    | Some e -> e
    | None ->
        Fmt.failwith "%s: the schema has no entrypoint to test"
          (Wire.Everparse.name s)
  in
  let validator = check.validator in
  let lower = String.lowercase_ascii (Wire.Everparse.name s) in
  let uses_ctx = Wire.Private.Everparse.uses_wire_ctx s in
  let ctx_arg = if uses_ctx then "(WIRECTX *) &ctx, " else "" in
  pr "\n  /* %s (%d bytes) */\n" (Wire.Everparse.name s) wire_size;
  pr "  {\n";
  pr "    int pass = 0, fail = 0;\n";
  pr "    uint8_t buf[%d];\n" wire_size;
  pr "    uint64_t r;\n";
  if uses_ctx then pr "    %sFields ctx = {0};\n" (c_ident s);
  pr "\n";
  pr "    memset(buf, 0, %d);\n" wire_size;
  emit_sanity_check ppf ~name:(Wire.Everparse.name s) ~validator ~ctx_arg
    wire_size;
  pr "    CHECK(\"zero buffer validates\", EverParseIsSuccess(r));\n";
  pr "    CHECK(\"position advanced to %d\", r == %d);\n" wire_size wire_size;
  pr "\n";
  emit_check_test ppf ~check:check.check ~ctx_arg wire_size;
  pr "\n";
  emit_truncation_checks ppf ~validator ~ctx_arg wire_size;
  pr "\n";
  emit_random_checks ppf ~validator ~ctx_arg wire_size;
  pr "\n";
  if uses_ctx then pr "    (void) ctx;\n";
  pr "    printf(\"%s: %%d passed, %%d failed\\n\", pass, fail);\n" lower;
  pr "    failures += fail;\n";
  pr "  }\n"

(* The schemas [test.c] runs, each with its size: those of a fixed, non-zero
   size. *)
let tested schemas =
  List.filter_map
    (fun s ->
      match Wire.Private.Everparse.wire_size s with
      | Some ws when ws > 0 -> Some (s, ws)
      | _ -> None)
    schemas

(* Every check function the test links reports a refused record to its
   module's error sink. *)
let emit_error_sinks ppf schemas =
  let pr fmt = Fmt.pf ppf fmt in
  List.iter
    (fun s ->
      if Option.is_some (Wire.Private.Everparse.entrypoint_struct s) then begin
        let sink = file_base s ^ "EverParseError" in
        pr "\nvoid %s(const char *s, const char *f, const char *r);\n" sink;
        pr "void %s(const char *s, const char *f, const char *r)\n" sink;
        pr "{ (void) s; (void) f; (void) r; }\n"
      end)
    schemas

let generate_test ~outdir schemas =
  let oc = open_out (Filename.concat outdir "test.c") in
  let ppf = Format.formatter_of_out_channel oc in
  let pr fmt = Fmt.pf ppf fmt in
  pr "#include <stdio.h>\n";
  pr "#include <stdlib.h>\n";
  pr "#include <stdint.h>\n";
  pr "#include <string.h>\n";
  pr "#include \"EverParse.h\"\n";
  let fixed_schemas = tested schemas in
  List.iter
    (fun (s, _) ->
      let base = file_base s in
      pr "#include \"%s.h\"\n" base;
      pr "#include \"%s\"\n" (Check_wrapper.header_file base);
      if Wire.Private.Everparse.uses_wire_ctx s then
        pr "#include \"%s_Fields.h\"\n" base)
    fixed_schemas;
  emit_error_sinks ppf schemas;
  (* Only the per-schema tests call the handler, and an unused static
     function fails the strict flags. *)
  if fixed_schemas <> [] then begin
    pr "\nstatic int error_count;\n\n";
    pr "static void counting_error_handler(\n";
    pr "  EVERPARSE_STRING t, EVERPARSE_STRING f, EVERPARSE_STRING r,\n";
    pr "  uint64_t c, uint8_t *ctx, uint8_t *i, uint64_t p) {\n";
    pr "  (void)t; (void)f; (void)r; (void)c; (void)ctx; (void)i; (void)p;\n";
    pr "  error_count++;\n";
    pr "}\n\n"
  end;
  pr "#define CHECK(msg, cond) do { \\\n";
  pr "  if (cond) { pass++; } \\\n";
  pr "  else { fail++; fprintf(stderr, \"  FAIL: %%s\\n\", msg); } \\\n";
  pr "} while(0)\n\n";
  pr "int main(void) {\n";
  pr "  int failures = 0;\n";
  List.iter (fun (s, ws) -> emit_schema_test ppf s ws) fixed_schemas;
  pr "\n  if (failures == 0)\n";
  pr "    printf(\"All tests passed.\\n\");\n";
  pr "  else\n";
  pr "    printf(\"%%d test(s) failed.\\n\", failures);\n";
  pr "  return failures ? 1 : 0;\n";
  pr "}\n";
  Format.pp_print_flush ppf ();
  close_out oc

let ensure_dir outdir =
  try Unix.mkdir outdir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()

let generate_3d ~outdir schemas =
  ensure_dir outdir;
  write_3d ~outdir schemas

(* Write each [.3d] to [<file>.gen] in [outdir], for the drift check to diff
   against the committed one. *)
let generate_3d_check ~outdir schemas =
  ensure_dir outdir;
  let tmpdir = Filename.temp_dir "wire_3d_check" "" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmpdir)
    (fun () ->
      write_3d ~outdir:tmpdir schemas;
      List.iter
        (fun s ->
          let file = Wire.Everparse.filename s in
          copy_file
            ~src:(Filename.concat tmpdir file)
            ~dst:(Filename.concat outdir (file ^ ".gen")))
        schemas)

(* Verify every schema through EverParse, one [.3d] module and one job
   each. *)
let batch_check schemas =
  check_name_collisions schemas;
  match get_tool three_d_exe with
  | exception Failure e -> Error e
  | exe ->
      let fstar = fstar_flags exe in
      let job schema dir =
        let file = Wire.Everparse.filename schema in
        generate_3d ~outdir:dir [ schema ];
        run_3d ~fstar ~outdir:dir exe
          [ "--batch"; "--no_copy_everparse_h" ]
          file
        |> check_exit exe ~input:file
      in
      pool (List.map (fun (s : t) -> (Wire.Everparse.name s, job s)) schemas)
      |> Result.map ignore

let generate_c ?(quiet = true) ~outdir schemas =
  check_name_collisions schemas;
  ensure_dir outdir;
  run_everparse ~quiet ~outdir schemas;
  write_external_typedefs ~outdir schemas;
  write_fields ~outdir schemas;
  write_checks ~outdir schemas;
  generate_test ~outdir schemas

let run ?(quiet = true) ~outdir schemas =
  match
    generate_3d ~outdir schemas;
    generate_c ~quiet ~outdir schemas
  with
  | () -> Ok ()
  | exception Failure msg -> Error msg

(* [_DEFAULT_SOURCE] declares glibc's <endian.h> helpers. [-Wextra] stays
   off: its [-Wtype-limits] rejects the [0U <= n] bound EverParse emits for
   the zero-byte case of an optional. *)
let strict_cc_flags =
  "-std=c11 -D_DEFAULT_SOURCE -Wall -Werror -Wpedantic -Wstrict-prototypes \
   -Wmissing-prototypes -Wshadow -Wcast-qual"

let emit_gen_rules ppf three_d_files c_files ctx_files check_files
    provenance_files =
  Fmt.pf ppf
    "(rule\n\
    \ (alias 3d)\n\
    \ (mode promote)\n\
    \ (targets %s)\n\
    \ (action\n\
    \  (run %%{exe:gen.exe} 3d)))\n\n\
     (rule\n\
    \ (alias 3d)\n\
    \ (enabled_if\n\
    \  (= %%{env:BUILD_EVERPARSE=} \"1\"))\n\
    \ (mode promote)\n\
    \ (targets EverParse.h EverParseEndianness.h %s test.c %s)\n\
    \ (deps %s)\n\
    \ (action\n\
    \  (run %%{exe:gen.exe} c)))\n\n"
    (String.concat " " three_d_files)
    (String.concat " " (c_files @ ctx_files @ check_files))
    (String.concat " " provenance_files)
    (String.concat " " three_d_files)

(* One [runtest] rule per file, since a [progn] stops at the first
   mismatch. *)
let emit_drift_check_rules ppf three_d_files =
  let generated = List.map (fun f -> f ^ ".gen") three_d_files in
  let pr fmt = Fmt.pf ppf fmt in
  pr "(rule\n (targets %s)\n (action\n  (run %%{exe:gen.exe} 3d-gen)))\n\n"
    (String.concat " " generated);
  List.iter
    (fun f ->
      pr "(rule\n (alias runtest)\n (action\n  (diff %s %s.gen)))\n\n" f f)
    three_d_files;
  pr
    "(rule\n\
    \ (targets dune.inc.gen)\n\
    \ (action\n\
    \  (run %%{exe:gen.exe} dune-gen)))\n\n\
     (rule\n\
    \ (alias runtest)\n\
    \ (action\n\
    \  (diff dune.inc dune.inc.gen)))\n\n"

let emit_provenance_check_rules ppf three_d_files =
  let stamps = List.map provenance_file three_d_files in
  Fmt.pf ppf
    "(rule\n\
    \ (alias runtest)\n\
    \ (deps %s %s)\n\
    \ (action\n\
    \  (run %%{exe:gen.exe} provenance-check)))\n\n"
    (String.concat " " three_d_files)
    (String.concat " " stamps)

let emit_runtest_rule ppf ~test_bin ~all_deps ~c_srcs =
  Fmt.pf ppf
    "(rule\n\
    \ (targets %s)\n\
    \ (deps %s)\n\
    \ (action\n\
    \  (run cc %s -o %s test.c %s)))\n\n\
     (rule\n\
    \ (alias runtest)\n\
    \ (deps %s)\n\
    \ (action\n\
    \  (run %%{dep:%s})))\n\n"
    test_bin
    (String.concat " " all_deps)
    strict_cc_flags test_bin (String.concat " " c_srcs) test_bin test_bin

let emit_install_stanza ppf ~package ~three_d_files ~c_files ~ctx_files
    ~check_files ~provenance_files =
  let pr fmt = Fmt.pf ppf fmt in
  pr "(install\n (package %s)\n (section lib)\n (files\n" package;
  List.iter (fun f -> pr "  (%s as c/%s)\n" f f) three_d_files;
  List.iter (fun f -> pr "  (%s as c/%s)\n" f f) c_files;
  List.iter (fun f -> pr "  (%s as c/%s)\n" f f) ctx_files;
  List.iter (fun f -> pr "  (%s as c/%s)\n" f f) check_files;
  List.iter (fun f -> pr "  (%s as c/%s)\n" f f) provenance_files;
  pr "  (EverParse.h as c/EverParse.h)\n";
  pr "  (EverParseEndianness.h as c/EverParseEndianness.h)))\n"

let generate_dune_file ~filename ~outdir ~package schemas =
  check_name_collisions schemas;
  let oc = open_out (Filename.concat outdir filename) in
  let ppf = Format.formatter_of_out_channel oc in
  let names = List.map file_base schemas in
  let c_files = List.concat_map (fun n -> [ n ^ ".h"; n ^ ".c" ]) names in
  let ctx_files = wire_ctx_files schemas in
  let check_files = check_files schemas in
  let fields_srcs = fields_c_files schemas in
  let three_d_files = List.map (fun n -> n ^ ".3d") names in
  let provenance_files = List.map provenance_file three_d_files in
  let test_bin =
    "test_" ^ String.map (fun c -> if c = '-' then '_' else c) package
  in
  let all_deps =
    [ "test.c"; "EverParse.h"; "EverParseEndianness.h" ]
    @ c_files @ ctx_files @ check_files
  in
  let c_srcs =
    List.map (fun n -> n ^ ".c") names
    @ fields_srcs
    @ List.filter (fun f -> Filename.check_suffix f ".c") check_files
  in
  emit_gen_rules ppf three_d_files c_files ctx_files check_files
    provenance_files;
  emit_drift_check_rules ppf three_d_files;
  emit_provenance_check_rules ppf three_d_files;
  emit_runtest_rule ppf ~test_bin ~all_deps ~c_srcs;
  emit_install_stanza ppf ~package ~three_d_files ~c_files ~ctx_files
    ~check_files ~provenance_files;
  Format.pp_print_flush ppf ();
  close_out oc

let generate_dune ~outdir ~package schemas =
  generate_dune_file ~filename:"dune.inc" ~outdir ~package schemas

type packed = Pack : 'a Wire.Codec.t -> packed

let pack c = Pack c

(* The standalone pipeline merges the codecs into one [<Base>.3d] and
   compiles it to one [<Base>.c]. [package] names the 3D module, so it becomes
   an identifier: "my-pkg" is "MyPkg". *)
let doc_module_name package =
  let alnum c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  in
  package
  |> String.map (fun c -> if alnum c then c else '_')
  |> String.split_on_char '_'
  |> List.filter (fun s -> s <> "")
  |> List.map String.capitalize_ascii
  |> String.concat ""

(* The 3D module of the standalone pipeline: [name], else [package]. *)
let standalone_base ?name ~package () =
  let base =
    doc_module_name (match name with Some n -> n | None -> package)
  in
  Wire.Private.Everparse.validate_output_name base;
  base

let generate_corpus ?(count = 256) ppf codecs =
  if count < 2 then
    Fmt.invalid_arg "Wire_3d.Private.generate_corpus: count must be at least 2";
  List.iter (fun (Pack c) -> Corpus.pp ~count ppf c) codecs;
  Format.pp_print_flush ppf ()

let emit_agree_preamble ppf base ~has_params =
  let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
  pr "/* Differential check: the EverParse validator must accept exactly the";
  pr "   inputs the OCaml codec accepts. Reads `<codec> <params> <hex>";
  pr "   <verdict>` lines from gen.exe's corpus, passing each codec's";
  pr "   parameters to its validator, and exits nonzero on any disagreement. */";
  pr "#include <stdio.h>";
  pr "#include <stdlib.h>";
  pr "#include <string.h>";
  pr "#include <stdint.h>";
  pr "#include \"%s.h\"" base;
  pr "#include \"%s\"" (Check_wrapper.header_file base);
  pr "";
  (* The check functions declare this error sink only in their .c, so it is
     declared here for -Wmissing-prototypes. *)
  pr "void %sEverParseError(const char *s, const char *f, const char *r);" base;
  pr "void %sEverParseError(const char *s, const char *f, const char *r)" base;
  pr "{ (void) s; (void) f; (void) r; }";
  (* An unused static function fails the strict flags. *)
  if has_params then begin
    pr "";
    pr "/* Parse the corpus's comma-separated parameter values. */";
    pr "static void parse_params(const char *s, unsigned long *out, int n) {";
    pr "  const char *p = s;";
    pr "  for (int i = 0; i < n; i++) {";
    pr "    out[i] = strtoul(p, NULL, 10);";
    pr "    const char *c = strchr(p, ',');";
    pr "    if (c == NULL) break;";
    pr "    p = c + 1;";
    pr "  }";
    pr "}"
  end

(* The call of a codec with parameters: an input takes the corpus's next
   value; an output points at a cell of its own type, printed after an
   accepted input as [out <codec> <hex> <value>,...]. *)
let emit_agree_call ppf cname check ptypes =
  let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
  let args, outputs, inputs, _ =
    List.fold_left
      (fun (args, outputs, i, o) -> function
        | `Input t -> (Fmt.str "(%s) p[%d]" t i :: args, outputs, i + 1, o)
        | `Output t -> (Fmt.str "&o%d" o :: args, (o, t) :: outputs, i, o + 1))
      ([], [], 0, 0) ptypes
  in
  let outputs = List.rev outputs in
  pr "  if (strcmp(name, \"%s\") == 0) {" cname;
  if inputs > 0 then begin
    pr "    unsigned long p[%d];" inputs;
    pr "    parse_params(params, p, %d);" inputs
  end;
  List.iter (fun (o, t) -> pr "    %s o%d = 0;" t o) outputs;
  pr "    int ok = %s(%s, base, len) ? 1 : 0;" check
    (String.concat ", " (List.rev args));
  if outputs <> [] then begin
    pr "    if (ok) {";
    pr "      printf(\"out %%s %%s\", name, hex);";
    List.iteri
      (fun k (o, _) ->
        pr "      printf(\"%s%%llu\", (unsigned long long) o%d);"
          (if k = 0 then " " else ",")
          o)
      outputs;
    pr "      printf(\"\\n\");";
    pr "    }"
  end;
  pr "    return ok;";
  pr "  }"

let emit_agree_run ppf triples =
  let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
  pr "";
  pr
    "static int run(const char *name, const char *params, const char *hex, \
     uint8_t *base, uint32_t len) {";
  pr "  (void) params;";
  pr "  (void) hex;";
  List.iter
    (fun (cname, check, ptypes) ->
      if ptypes = [] then
        pr "  if (strcmp(name, \"%s\") == 0) return %s(base, len) ? 1 : 0;"
          cname check
      else emit_agree_call ppf cname check ptypes)
    triples;
  pr "  fprintf(stderr, \"agree: unknown codec '%%s'\\n\", name);";
  pr "  exit(3);";
  pr "}"

let hex_nibble = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
  | _ -> -1

(* The C table [hex_nibble]: the digit value of each character, -1 for a
   non-hex one. *)
let emit_agree_nibbles ppf =
  let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
  pr "";
  pr "static const signed char hex_nibble[256] = {";
  for row = 0 to 15 do
    List.init 16 (fun col ->
        string_of_int (hex_nibble (Char.chr ((16 * row) + col))))
    |> String.concat ", " |> pr "  %s,"
  done;
  pr "};"

(* The loop body up to the validator call: [hex] decoded into [buf]. *)
let emit_agree_decode ppf =
  let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
  pr "    uint32_t len = 0;";
  pr "    if (strcmp(hex, \"-\") != 0) {";
  pr "      size_t hl = strlen(hex);";
  pr
    "      if (hl %% 2 != 0) { fprintf(stderr, \"bad hex\\n\"); fclose(fp); \
     return 2; }";
  pr "      len = (uint32_t) (hl / 2);";
  pr
    "      if (len > sizeof(buf)) { fprintf(stderr, \"input too long\\n\"); \
     fclose(fp); return 2; }";
  pr "      for (uint32_t i = 0; i < len; i++) {";
  pr "        int hi = hex_nibble[(unsigned char) hex[2 * i]];";
  pr "        int lo = hex_nibble[(unsigned char) hex[2 * i + 1]];";
  pr
    "        if (hi < 0 || lo < 0) { fprintf(stderr, \"bad hex\\n\"); \
     fclose(fp); return 2; }";
  pr "        buf[i] = (uint8_t) ((hi << 4) | lo);";
  pr "      }";
  pr "    }"

let emit_agree_main ppf =
  let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
  emit_agree_nibbles ppf;
  pr "";
  pr "int main(int argc, char **argv) {";
  pr
    "  if (argc < 2) { fprintf(stderr, \"usage: %%s <corpus>\\n\", argv[0]); \
     return 2; }";
  pr "  FILE *fp = fopen(argv[1], \"r\");";
  pr "  if (!fp) { perror(\"fopen\"); return 2; }";
  pr "  char name[256];";
  pr "  char params[4096];";
  (* Two hex digits per [buf] byte, and the NUL. *)
  pr "  uint8_t buf[65536];";
  pr "  char hex[2 * sizeof(buf) + 1];";
  pr "  long verdict, total = 0, mismatch = 0;";
  pr
    "  while (fscanf(fp, \"%%255s %%4095s %%131072s %%ld\", name, params, hex, \
     &verdict) == 4) {";
  emit_agree_decode ppf;
  pr "    int accept = run(name, params, hex, buf, len);";
  pr "    total++;";
  pr "    if (accept != (int) verdict) {";
  pr "      mismatch++;";
  pr "      if (mismatch <= 20)";
  pr
    "        fprintf(stderr, \"MISMATCH codec=%%s len=%%u validator=%%d \
     oracle=%%ld\\n\", name, len, accept, verdict);";
  pr "    }";
  pr "  }";
  pr "  fclose(fp);";
  pr
    "  fprintf(stdout, \"agree: %%ld inputs, %%ld mismatches\\n\", total, \
     mismatch);";
  pr "  return mismatch == 0 ? 0 : 1;";
  pr "}"

(* Each codec of the standalone module [base], with its check function. *)
let standalone_checks base codecs =
  List.map
    (fun (Pack c) ->
      let s = Wire.Everparse.project ~mode:`Standalone c in
      match check_entry ~module_name:base s with
      | Some e -> (Wire.Everparse.name s, e)
      | None ->
          Fmt.failwith "%s: the schema has no entrypoint"
            (Wire.Everparse.name s))
    codecs

(* A check function takes its parameters before [base, len], so [agree.c]
   follows from the codecs alone. *)
let generate_agree ?name ~outdir ~package codecs =
  let base = standalone_base ?name ~package () in
  let triples =
    List.map
      (fun (name, (e : Check_wrapper.entry)) ->
        let ptypes =
          List.map
            (function
              | Check_wrapper.Input t -> `Input t
              | Output t -> `Output t
              | Ctx ->
                  Fmt.failwith "%s: a standalone check takes no WIRECTX" name)
            e.params
        in
        (name, e.check, ptypes))
      (standalone_checks base codecs)
  in
  let has_params =
    List.exists
      (fun (_, _, ptypes) ->
        List.exists (function `Input _ -> true | `Output _ -> false) ptypes)
      triples
  in
  let oc = open_out (Filename.concat outdir "agree.c") in
  let ppf = Format.formatter_of_out_channel oc in
  emit_agree_preamble ppf base ~has_params;
  emit_agree_run ppf triples;
  emit_agree_main ppf;
  Format.pp_print_flush ppf ();
  close_out oc

let generate_3d_standalone ?name ~outdir ~package codecs =
  ensure_dir outdir;
  Wire.Everparse.write
    ~layout:(`Merged (standalone_base ?name ~package ()))
    ~outdir
    (List.map
       (fun (Pack c) -> Wire.Everparse.project ~mode:`Standalone c)
       codecs)

let generate_3d_standalone_check ?name ~outdir ~package codecs =
  let tmpdir = Filename.temp_dir "wire_3d_check" "" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmpdir)
    (fun () ->
      generate_3d_standalone ?name ~outdir:tmpdir ~package codecs;
      let file = standalone_base ?name ~package () ^ ".3d" in
      copy_file
        ~src:(Filename.concat tmpdir file)
        ~dst:(Filename.concat outdir (file ^ ".gen")))

let generate_c_standalone ?(quiet = true) ?name ~outdir ~package codecs =
  ensure_dir outdir;
  let base = standalone_base ?name ~package () in
  run_everparse_files ~quiet ~outdir [ base ^ ".3d" ];
  Check_wrapper.write ~outdir ~base
    (List.map snd (standalone_checks base codecs))

let generate_standalone ?(quiet = true) ?name ~outdir ~package codecs =
  generate_3d_standalone ?name ~outdir ~package codecs;
  generate_c_standalone ~quiet ?name ~outdir ~package codecs;
  generate_agree ?name ~outdir ~package codecs

(* The host context, the one called [default]: a cross context is named
   [default.<target>]. Regenerating the C with 3d.exe and running [agree]
   happen only there, since a cross build compiles for a target it cannot
   run. *)
let host_context = "(= %{context_name} default)"

(* [(and)] of the host-context gate and [cond], laid out as [dune fmt] prints
   it. *)
let host_context_and cond = Fmt.str "(and\n   %s\n   %s)" host_context cond

(* No rule targets the committed [.3d]: the install stanza depends on it, so
   such a rule would promote over it before the drift check diffs it. The C
   needs 3d.exe, so its rule runs only under [BUILD_EVERPARSE=1]; a stale
   committed C fails the [agree] test. *)
let emit_standalone_gen_rules ppf ~three_d ~c_files ~provenance =
  Fmt.pf ppf
    "(rule\n\
    \ (enabled_if\n\
    \  %s)\n\
    \ (targets agree.c)\n\
    \ (action\n\
    \  (run %%{exe:gen.exe} agree)))\n\n\
     (rule\n\
    \ (alias 3d)\n\
    \ (enabled_if\n\
    \  %s)\n\
    \ (mode promote)\n\
    \ (targets EverParse.h EverParseEndianness.h %s %s)\n\
    \ (deps %s)\n\
    \ (action\n\
    \  (run %%{exe:gen.exe} c)))\n\n"
    host_context
    (host_context_and "(= %{env:BUILD_EVERPARSE=} \"1\")")
    (String.concat " " c_files)
    provenance three_d

(* The C symbols a standalone archive exports: the check function of each
   codec. *)
let wrapper_symbols base codecs =
  List.map
    (fun (_, (e : Check_wrapper.entry)) -> e.check)
    (standalone_checks base codecs)

(* The commands that link the objects into one archive member exporting only
   [wrappers], so the raw [<Base>Validate*] entry points are not reachable.
   macOS hides the rest during the partial link; GNU [ld] cannot, so [objcopy]
   does it after. *)
let archive_link_steps ~macos ~pack_linker ~objcopy ~ar ~archive ~base ~wrappers
    =
  let libo = base ^ "_lib.o" in
  let objs =
    Fmt.str "%s.o %s.o" base
      (Filename.remove_extension (Check_wrapper.source_file base))
  in
  if macos then
    [
      Fmt.str "%s %s %s%s" pack_linker libo objs
        (List.fold_left (fun a w -> a ^ " -exported_symbol _" ^ w) "" wrappers);
      Fmt.str "%s rcs %s %s" ar archive libo;
    ]
  else
    [
      Fmt.str "%s %s %s" pack_linker libo objs;
      Fmt.str "%s%s %s" objcopy
        (List.fold_left
           (fun a w -> a ^ " --keep-global-symbol " ^ w)
           "" wrappers)
        libo;
      Fmt.str "%s rcs %s %s" ar archive libo;
    ]

(* The [agree] test: the committed C validator must give the OCaml codec's
   verdict on every input of a generated corpus. *)
let emit_standalone_check_rules ppf ~base ~archive =
  Fmt.pf ppf
    "(rule\n\
    \ (enabled_if\n\
    \  %s)\n\
    \ (targets corpus)\n\
    \ (action\n\
    \  (with-stdout-to corpus (run %%{exe:gen.exe} corpus))))\n\n\
     (rule\n\
    \ (enabled_if\n\
    \  %s)\n\
    \ (targets agree)\n\
    \ (deps agree.c %s EverParse.h EverParseEndianness.h %s.h %s)\n\
    \ (action\n\
    \  (run cc %s agree.c %s -o agree)))\n\n\
     (rule\n\
    \ (alias runtest)\n\
    \ (enabled_if\n\
    \  %s)\n\
    \ (deps corpus agree)\n\
    \ (action\n\
    \  (run %%{dep:agree} corpus)))\n\n"
    host_context host_context archive base
    (Check_wrapper.header_file base)
    strict_cc_flags archive host_context

(* Build the validator into the installed archive with the context's own
   toolchain, so a cross build makes a target archive. The rule runs in a
   shell because dune has no variable for [objcopy] or [ar]: the C compiler
   finds them with [-print-prog-name]. *)
let emit_standalone_build_rules ppf ~base ~archive ~c_files ~wrappers =
  let compile cc =
    Fmt.str "%s %s -c %s.c %s" cc strict_cc_flags base
      (Check_wrapper.source_file base)
  in
  let emit_rule ~cond ~macos =
    let steps =
      compile "\"$CC\""
      :: archive_link_steps ~macos
           ~pack_linker:"%{ocaml-config:native_pack_linker}"
           ~objcopy:"\"$(\"$CC\" -print-prog-name=objcopy)\""
           ~ar:"\"$(\"$CC\" -print-prog-name=ar)\"" ~archive ~base ~wrappers
    in
    let script =
      "set -e; CC=%{ocaml-config:c_compiler}; " ^ String.concat "; " steps
    in
    (* The script is one dune string, so its own double quotes are escaped. *)
    let quoted = String.concat "\\\"" (String.split_on_char '"' script) in
    Fmt.pf ppf
      "(rule\n\
      \ (targets %s)\n\
      \ (enabled_if\n\
      \  %s)\n\
      \ (deps EverParse.h EverParseEndianness.h %s)\n\
      \ (action\n\
      \  (run sh -c \"%s\")))\n\n"
      archive cond
      (String.concat " " c_files)
      quoted
  in
  emit_rule ~cond:"(= %{ocaml-config:system} macosx)" ~macos:true;
  emit_rule ~cond:"(<> %{ocaml-config:system} macosx)" ~macos:false;
  emit_standalone_check_rules ppf ~base ~archive

(* Install the header of the check functions only. The raw [<Base>Validate*]
   entry points bound a read by [InputLength - StartPosition] without checking
   [StartPosition <= InputLength], so a caller passing a larger position reads
   out of bounds; a check function always starts at 0. *)
let emit_standalone_install ppf ~package ~three_d ~archive ~public_header
    ~provenance =
  (* Unconditional, as dune adds the files of a disabled install stanza to the
     [all] alias (https://github.com/ocaml/dune/issues/15825). *)
  let pr fmt = Fmt.pf ppf fmt in
  pr "(install\n (package %s)\n (section lib)\n (files\n" package;
  List.iter
    (fun f -> pr "  (%s as c/%s)\n" f f)
    [ three_d; archive; public_header; provenance ];
  pr "  (EverParse.h as c/EverParse.h)\n";
  pr "  (EverParseEndianness.h as c/EverParseEndianness.h)))\n"

let generate_dune_standalone_file ~filename ?name ~outdir ~package codecs =
  let base = standalone_base ?name ~package () in
  let three_d = base ^ ".3d" in
  let c_files =
    [
      base ^ ".c";
      base ^ ".h";
      Check_wrapper.source_file base;
      Check_wrapper.header_file base;
    ]
  in
  let archive = "lib" ^ String.lowercase_ascii base ^ ".a" in
  let wrappers = wrapper_symbols base codecs in
  let provenance = provenance_file three_d in
  let oc = open_out (Filename.concat outdir filename) in
  let ppf = Format.formatter_of_out_channel oc in
  emit_standalone_gen_rules ppf ~three_d ~c_files ~provenance;
  emit_drift_check_rules ppf [ three_d ];
  emit_provenance_check_rules ppf [ three_d ];
  emit_standalone_build_rules ppf ~base ~archive ~c_files ~wrappers;
  emit_standalone_install ppf ~package ~three_d ~archive
    ~public_header:(Check_wrapper.header_file base)
    ~provenance;
  Format.pp_print_flush ppf ();
  close_out oc

let generate_dune_standalone ?name ~outdir ~package codecs =
  generate_dune_standalone_file ~filename:"dune.inc" ?name ~outdir ~package
    codecs

let main ?name ~mode ~package codecs =
  let argv = Array.to_list Sys.argv in
  match mode with
  | `Ffi -> (
      let schemas =
        List.map (fun (Pack c) -> Wire.Everparse.project ~mode:`Ffi c) codecs
      in
      match argv with
      | [ _; "3d" ] -> generate_3d ~outdir:"." schemas
      | [ _; "3d-gen" ] -> generate_3d_check ~outdir:"." schemas
      | [ _; "c" ] -> generate_c ~outdir:"." schemas
      | [ _; "dune" ] -> generate_dune ~outdir:"." ~package schemas
      | [ _; "dune-gen" ] ->
          generate_dune_file ~filename:"dune.inc.gen" ~outdir:"." ~package
            schemas
      | [ _; "provenance-check" ] ->
          check_provenance ~outdir:"."
            (List.map Wire.Everparse.filename schemas)
      | _ -> (
          match run ~outdir:"." schemas with
          | Ok () -> ()
          | Error msg ->
              Fmt.epr "%s@." msg;
              exit 1))
  | `Standalone -> (
      match argv with
      | [ _; "3d" ] -> generate_3d_standalone ?name ~outdir:"." ~package codecs
      | [ _; "3d-gen" ] ->
          generate_3d_standalone_check ?name ~outdir:"." ~package codecs
      | [ _; "c" ] -> generate_c_standalone ?name ~outdir:"." ~package codecs
      | [ _; "agree" ] -> generate_agree ?name ~outdir:"." ~package codecs
      | [ _; "dune" ] ->
          generate_dune_standalone ?name ~outdir:"." ~package codecs
      | [ _; "dune-gen" ] ->
          generate_dune_standalone_file ~filename:"dune.inc.gen" ?name
            ~outdir:"." ~package codecs
      | [ _; "provenance-check" ] ->
          check_provenance ~outdir:"."
            [ standalone_base ?name ~package () ^ ".3d" ]
      | [ _; "corpus" ] -> generate_corpus Format.std_formatter codecs
      | _ -> generate_standalone ?name ~outdir:"." ~package codecs)

module Private = struct
  type unpacked = packed = Pack : 'a Wire.Codec.t -> unpacked

  let unpack p = p
  let everparse_name = everparse_name
  let pascal_case = pascal_case
  let validator_name = validator_name
  let generate_3d = generate_3d
  let generate_dune = generate_dune
  let run_everparse = run_everparse
  let check_provenance = check_provenance
  let max_jobs = max_jobs
  let pool = pool
  let rm_rf = rm_rf
  let run_command exe args = Proc.run exe args
  let batch_check = batch_check
  let write_external_typedefs = write_external_typedefs
  let check_visitor_names = check_visitor_names
  let write_fields = write_fields
  let generate_c = generate_c
  let generate_standalone = generate_standalone
  let generate_dune_standalone = generate_dune_standalone
  let wrapper_symbols = wrapper_symbols
  let archive_link_steps = archive_link_steps
  let generate_corpus = generate_corpus
  let generate_agree = generate_agree
  let tool = Proc.tool
  let get_tool = get_tool
  let everparse_fstar = everparse_fstar
  let custard_flags = custard_flags
  let copy_file = copy_file
  let absolute_path = absolute_path
  let run_pool = run_pool
  let verify = verify
  let ensure_dir = ensure_dir
  let strict_cc_flags = strict_cc_flags
  let pool_in_process = pool_in_process
  let has_custard = has_custard
end
