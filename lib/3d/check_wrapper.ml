(* The success tail of EverParse's wrapper ([print_c_entry] in
   [src/3d/Target.fst]), which returns TRUE on any success, trailing bytes
   included (https://github.com/project-everest/everparse/issues/312). It is
   rewritten to also require that the whole buffer was consumed. *)
let wrapper_success_tail = "\t\treturn FALSE;\n\t}\n\treturn TRUE;\n}"

(* The local holding the validator's result, whose name differs between
   EverParse releases ([result], [ep_status]), so it is read from the
   wrapper. *)
let wrapper_status_binding =
  Re.compile
    (Re.seq
       [
         Re.str "uint64_t";
         Re.rep1 Re.space;
         Re.group
           (Re.seq
              [
                Re.alt [ Re.alpha; Re.char '_' ];
                Re.rep (Re.alt [ Re.alnum; Re.char '_' ]);
              ]);
         Re.rep Re.space;
         Re.char '=';
         Re.rep (Re.compl [ Re.char '\n' ]);
         Re.str "Validate";
       ])

let wrapper_status_var src =
  Option.map
    (fun g -> Re.Group.get g 1)
    (Re.exec_opt wrapper_status_binding src)

let wrapper_consumption_check var = var ^ " != (uint64_t) len"

let wrapper_hardened_tail var =
  Fmt.str
    "\t\treturn FALSE;\n\
     \t}\n\
     \tif (%s)\n\
     \t{\n\
     \t\treturn FALSE;\n\
     \t}\n\
     \treturn TRUE;\n\
     }"
    (wrapper_consumption_check var)

let harden_wrapper_source src =
  let var =
    match wrapper_status_var src with
    | Some v -> v
    | None ->
        failwith
          "unrecognized EverParse wrapper shape: no validator status binding"
  in
  (* Tested first, since the hardened form still ends with the success
     tail. *)
  if Re.execp (Re.compile (Re.str (wrapper_consumption_check var))) src then src
  else
    let tail = Re.compile (Re.str wrapper_success_tail) in
    if Re.execp tail src then
      Re.replace_string tail ~by:(wrapper_hardened_tail var) src
    else
      failwith
        "unrecognized EverParse wrapper shape; cannot insert the \
         full-consumption check"

let harden_wrapper ~outdir base =
  let path = Filename.concat outdir (base ^ "Wrapper.c") in
  if Sys.file_exists path then begin
    let src = In_channel.with_open_text path In_channel.input_all in
    match harden_wrapper_source src with
    | hardened ->
        Out_channel.with_open_text path (fun oc ->
            Out_channel.output_string oc hardened)
    | exception Failure msg -> Fmt.failwith "%s: %s" path msg
  end
