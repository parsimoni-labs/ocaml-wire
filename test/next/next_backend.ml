type 'a op = 'a Diff_backend.op

type members = {
  present : string list;
  validate : (bytes -> int -> (unit, Wire.Error.t) result) op;
  decode : (bytes -> int -> (string, Wire.Error.t) result) op;
  encode : (string -> bytes -> int -> unit) op;
  check : (string list * (bytes -> int -> bool * string list)) op;
  view : (bytes -> int -> (unit -> unit) option) op;
  set : (string list * (string -> bytes -> int -> unit)) op;
  scans : Diff_ocaml.scan_ops list op;
}

type rust = {
  id : int;
  outputs : string list;
  names : (string * string) list;
  setters : string list;
  fold : string list;
  refusals : (string * string) list;
}

module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  val structured : (string * (unit -> members)) list
  val refused : (string * string) list
  val rust : (string * rust) list
end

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
  let scans t = with_members t (fun m -> m.scans)
end

let linked = Next_bridge.linked

(* Why the Rust form refuses an operation the crate would drive. *)
let no_view = "a Rust view borrows its bytes: none changes while it lives"
let no_crate = "the Rust crate links only with BUILD_RUST=1"

module Rust (I : INDEX) = struct
  type t = { label : string; case : rust option }

  let name = "next-rust"
  let offsets = `Unsigned
  let refused = I.refused
  let scan_refused = I.refused
  let scope = [ ("set", Diff_backend.no_setter); ("view", no_view) ]
  let find label _ = { label; case = List.assoc_opt label I.rust }

  let op what f t =
    match t.case with
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))
    | Some c -> (
        match List.assoc_opt what c.refusals with
        | Some why -> Error why
        | None -> if Next_bridge.linked then f c else Error no_crate)

  let validate = op "validate" (fun c -> Ok (Next_bridge.validate ~id:c.id))
  let decode = op "decode" (fun c -> Ok (Next_bridge.decode ~id:c.id))
  let encode = op "encode" (fun c -> Ok (Next_bridge.encode ~id:c.id))

  let check =
    op "check" (fun c ->
        Ok (Next_bridge.check ~id:c.id ~outputs:c.outputs ~names:c.names))

  let view _ = Error no_view
  let set = op "set" (fun c -> Ok (c.setters, Next_bridge.set ~id:c.id))
  let raw = op "raw" (fun _ -> Error not_indexed)

  let scans =
    op "scans" (fun c -> Ok (Next_bridge.scans ~id:c.id ~outputs:c.fold))
end
