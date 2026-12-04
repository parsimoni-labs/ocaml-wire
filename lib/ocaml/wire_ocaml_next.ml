type target = [ `OCaml | `OxCaml ]

let target = function
  | Some `OxCaml -> Wire_gen.Target.oxcaml
  | Some `OCaml -> Wire_gen.Target.ocaml
  | None -> (
      match Sys.ocaml_release.extra with
      | Some (_, "ox") -> Wire_gen.Target.oxcaml
      | _ -> Wire_gen.Target.ocaml)

let to_ml ?target:t m =
  let target = target t in
  Print_ocaml.ml target (Wire_gen.closed (Wire_gen.ir target m))

let to_mli ?target:t m =
  let target = target t in
  Print_ocaml.mli target (Wire_gen.closed (Wire_gen.ir target m))

(* {1 The generator's command line} *)

let usage =
  "usage: gen.exe FILE...\n\
   Writes each FILE, <name>.ml or <name>.mli, the module or the interface of \
   the module <name>."

(* Exits with status 2 after [msg] and the usage. *)
let fail msg =
  prerr_endline (Sys.executable_name ^ ": " ^ msg);
  prerr_endline usage;
  exit 2

(* The module a file is written from and which of its texts it holds:
   [stack.mli] is the interface of [stack]. *)
let target_of file =
  let base = Filename.basename file in
  match String.split_on_char '.' base with
  | stem :: "ml" :: _ -> (stem, `Ml)
  | stem :: "mli" :: _ -> (stem, `Mli)
  | _ -> fail (file ^ ": not a .ml or .mli file")

let write file text =
  Out_channel.with_open_bin file (fun oc -> output_string oc text)

let main ?target ms =
  let files = List.tl (Array.to_list Sys.argv) in
  if files = [] then fail "no file to write";
  let named =
    List.map
      (fun file ->
        let stem, kind = target_of file in
        match List.find_opt (fun m -> Wire_gen.name m = stem) ms with
        | None ->
            fail
              (file ^ ": no module " ^ stem ^ " among "
              ^ String.concat ", " (List.map Wire_gen.name ms))
        | Some m -> (file, kind, m))
      files
  in
  List.iter
    (fun (file, kind, m) ->
      write file
        (match kind with `Ml -> to_ml ?target m | `Mli -> to_mli ?target m))
    named

module type RECORD = sig
  type t
  type record

  val size : record -> int
  val pp : Format.formatter -> record -> unit
end

module type S = sig
  include RECORD

  val min_size : int
  val validate : bytes -> off:int -> (unit, Wire.Error.t) result
  val decode : bytes -> off:int -> (record, Wire.Error.t) result
  val encode : record -> bytes -> off:int -> unit
end

module type FIXED = sig
  include S

  val check : bytes -> off:int -> (t, Wire.Error.t) result
end

module type VARIABLE = sig
  include S

  val check : ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
end

module type FOLD = sig
  type 'r visitor

  val fold :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('acc -> 'acc) ->
    bytes ->
    init:'acc ->
    f:('acc -> 'acc visitor) ->
    ('acc, Wire.Error.t * 'acc) result

  val iter :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    bytes ->
    f:unit visitor ->
    (unit, Wire.Error.t) result
end
