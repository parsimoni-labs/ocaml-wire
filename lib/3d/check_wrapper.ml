type param = Input of string | Output of string | Ctx
type entry = { check : string; validator : string; params : param list }

let header_file base = base ^ "_Check.h"
let source_file base = base ^ "_Check.c"

(* The validator's own parameters are numbered, so no name in the schema can
   meet [base], [len] or a C keyword. *)
let formals params =
  List.mapi
    (fun i -> function
      | Input t -> Fmt.str "%s p%d" t i
      | Output t -> Fmt.str "%s *p%d" t i
      | Ctx -> "WIRECTX *ctx")
    params
  @ [ "uint8_t *base"; "uint32_t len" ]

let actuals params =
  List.mapi
    (fun i -> function Input _ | Output _ -> Fmt.str "p%d" i | Ctx -> "ctx")
    params

let prototype e =
  Fmt.str "BOOLEAN %s(%s)" e.check (String.concat ", " (formals e.params))

let with_file path f =
  Out_channel.with_open_bin path (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      f ppf;
      Format.pp_print_flush ppf ())

let write_header ~outdir ~base entries =
  let has_ctx = List.exists (fun e -> List.mem Ctx e.params) entries in
  with_file
    (Filename.concat outdir (header_file base))
    (fun ppf ->
      let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
      let guard = String.uppercase_ascii base ^ "_CHECK_H" in
      pr "#ifndef %s" guard;
      pr "#define %s" guard;
      pr "";
      pr "#include <stdint.h>";
      pr "#include \"EverParseEndianness.h\"";
      if has_ctx then pr "#include \"%s_ExternalTypedefs.h\"" base;
      pr "";
      pr "#ifdef __cplusplus";
      pr "extern \"C\" {";
      pr "#endif";
      pr "";
      pr
        "/* Each check is TRUE iff the record spans all [len] bytes at [base]. \
         */";
      List.iter (fun e -> pr "%s;" (prototype e)) entries;
      pr "";
      pr "#ifdef __cplusplus";
      pr "}";
      pr "#endif";
      pr "";
      pr "#endif")

let write_source ~outdir ~base entries =
  with_file
    (Filename.concat outdir (source_file base))
    (fun ppf ->
      let pr fmt = Fmt.pf ppf (fmt ^^ "@\n") in
      pr "#include \"%s\"" (header_file base);
      pr "#include \"EverParse.h\"";
      pr "#include \"%s.h\"" base;
      pr "";
      pr "void %sEverParseError(const char *StructName, const char *FieldName,"
        base;
      pr "  const char *Reason);";
      pr "";
      pr
        "static void ErrorHandler(const char *typename_s, const char \
         *fieldname,";
      pr "  const char *reason, uint64_t error_code, uint8_t *context,";
      pr "  EVERPARSE_INPUT_BUFFER input, uint64_t start_pos)";
      pr "{";
      pr
        "  EverParseDefaultErrorHandler(typename_s, fieldname, reason, \
         error_code,";
      pr "    (EVERPARSE_ERROR_FRAME *) context, input, start_pos);";
      pr "}";
      List.iter
        (fun e ->
          pr "";
          pr "%s" (prototype e);
          pr "{";
          pr "  EVERPARSE_ERROR_FRAME frame;";
          pr "  frame.filled = FALSE;";
          pr "  uint64_t position = %s(%s);" e.validator
            (String.concat ", "
               (actuals e.params
               @ [ "(uint8_t *) &frame"; "&ErrorHandler"; "base"; "len"; "0" ]));
          pr "  if (EverParseIsError(position))";
          pr "  {";
          pr "    if (frame.filled)";
          pr "      %sEverParseError(frame.typename_s, frame.fieldname," base;
          pr "        frame.reason);";
          pr "    return FALSE;";
          pr "  }";
          pr "  return position == (uint64_t) len;";
          pr "}")
        entries)

let write ~outdir ~base entries =
  write_header ~outdir ~base entries;
  write_source ~outdir ~base entries
