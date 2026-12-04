type 'a op = 'a Diff_backend.op

type members = {
  present : string list;
  validate : (bytes -> int -> (unit, Wire.Error.t) result) op;
  decode : (bytes -> int -> (string, Wire.Error.t) result) op;
  encode : (string -> bytes -> int -> unit) op;
  check : (string list * (bytes -> int -> bool * string list)) op;
  view : (bytes -> int -> (unit -> unit) option) op;
  set : (string list * (string -> bytes -> int -> unit)) op;
  scans : Diff_ocaml.scan_ops list;
}

module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  val structured : (string * (unit -> members)) list
  val refused : (string * string) list
  val rust : (string * (string * string) list) list
end

let lacks ?(dropped = []) ms =
  let some what = function
    | [] -> None
    | l -> Some (what ^ String.concat ", " l)
  in
  String.concat "; "
    (List.filter_map Fun.id
       [
         some "Wire_gen.ir lowers no " ms;
         some "Wire_gen.closed drops, as they call a member it lacks, " dropped;
       ])

let not_indexed = "not in the index"
let no_raw = "a generated module reads a record only through its check"

module Ocaml (I : INDEX) = struct
  type t = { label : string; members : members option }

  let name = "next-ocaml"
  let offsets = `Signed
  let refused = I.refused
  let scan_refused = I.refused
  let scope = [ ("raw", no_raw); ("set", Diff_backend.no_setter) ]

  let find label p =
    let members =
      match (p, List.assoc_opt label I.sampled) with
      | Some p, Some make -> Some (make p)
      | _ ->
          Option.map (fun make -> make ()) (List.assoc_opt label I.structured)
    in
    { label; members }

  let with_members t f =
    match t.members with
    | Some m -> f m
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))

  let validate t = with_members t (fun m -> m.validate)
  let decode t = with_members t (fun m -> m.decode)

  let encode t =
    with_members t (fun m -> Result.map Diff_backend.encoder m.encode)

  let check t =
    with_members t (fun m ->
        Result.map
          (fun (reads, checked) -> Diff_backend.checker reads checked)
          m.check)

  let view t = with_members t (fun m -> m.view)

  let set t =
    with_members t (fun m ->
        Result.map (fun (names, set) -> (names, Diff_backend.setter set)) m.set)

  let raw _ = Error no_raw

  let scans t =
    with_members t (fun m ->
        match m.scans with
        | [] -> Error (lacks [ "fold_step"; "check'" ])
        | ops -> Ok ops)
end

module Rust (I : INDEX) = struct
  type t = { label : string; refusals : (string * string) list option }

  let name = "next-rust"
  let offsets = `Unsigned
  let refused = I.refused
  let scan_refused = I.refused
  let scope = [ ("set", Diff_backend.no_setter) ]
  let find label _ = { label; refusals = List.assoc_opt label I.rust }

  let refuse what t =
    match t.refusals with
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))
    | Some refusals -> (
        match List.assoc_opt what refusals with
        | Some why -> Error why
        | None -> Error ("no glue drives the Rust " ^ what ^ " yet"))

  let validate t = refuse "validate" t
  let decode t = refuse "decode" t
  let encode t = refuse "encode" t
  let check t = refuse "check" t
  let view t = refuse "view" t
  let set t = refuse "set" t
  let raw t = refuse "raw" t
  let scans t = refuse "scans" t
end
