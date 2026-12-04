type members = {
  present : string list;
  validate : (bytes -> int -> (unit, Wire.Error.t) result) option;
  scans : Diff_ocaml.scan_ops list;
}

module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  val structured : (string * (unit -> members)) list
  val refused : (string * string) list
  val rust : (string * string list) list
end

let lacks ms = "Wire_gen.ir lowers no " ^ String.concat ", " ms
let not_indexed = "not in the index"
let no_raw = "a generated module reads a record only through its check"

(* The members each operation of {!Diff_backend.S} calls. *)
let needs =
  [
    ("decode", [ "decode"; "encode"; "size" ]);
    ("encode", [ "decode"; "encode" ]);
    ("check", [ "check"; "accessors" ]);
    ("view", [ "check"; "accessors" ]);
    ("set", [ "check"; "setters" ]);
  ]

(* Why [what] is refused where the tree holds [present]: the members it
   lacks, or, where it holds them all, the glue that does not drive them. *)
let refusal ~glue present what =
  match
    List.filter (fun m -> not (List.mem m present)) (List.assoc what needs)
  with
  | [] -> glue what
  | ms -> lacks ms

module Ocaml (I : INDEX) = struct
  type t = { label : string; members : members option }

  let name = "next-ocaml"
  let offsets = `Signed
  let refused = I.refused
  let scan_refused = I.refused
  let scope = [ ("raw", no_raw) ]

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

  let glue what = "the glue does not drive " ^ what ^ " yet"

  let lacking what t =
    with_members t (fun m -> Error (refusal ~glue m.present what))

  let validate t =
    with_members t (fun m ->
        match m.validate with
        | Some f -> Ok f
        | None -> Error (lacks [ "validate" ]))

  let decode t = lacking "decode" t
  let encode t = lacking "encode" t
  let check t = lacking "check" t
  let view t = lacking "view" t
  let set t = lacking "set" t
  let raw _ = Error no_raw

  let scans t =
    with_members t (fun m ->
        match m.scans with
        | [] -> Error (lacks [ "fold_step"; "check'" ])
        | ops -> Ok ops)
end

module Rust (I : INDEX) = struct
  type t = { label : string; present : string list option }

  let name = "next-rust"
  let offsets = `Unsigned
  let refused = I.refused
  let scan_refused = I.refused
  let scope = []
  let find label _ = { label; present = List.assoc_opt label I.rust }
  let glue what = "no glue drives the Rust " ^ what ^ " yet"

  let refuse what members t =
    match t.present with
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))
    | Some present -> (
        match List.filter (fun m -> not (List.mem m present)) members with
        | [] -> Error (glue what)
        | ms -> Error (lacks ms))

  let validate t = refuse "validate" [ "validate" ] t
  let decode t = refuse "decode" (List.assoc "decode" needs) t
  let encode t = refuse "encode" (List.assoc "encode" needs) t
  let check t = refuse "check" (List.assoc "check" needs) t
  let view t = refuse "view" (List.assoc "view" needs) t
  let set t = refuse "set" (List.assoc "set" needs) t
  let raw t = refuse "raw" [ "check" ] t
  let scans t = refuse "scans" [ "fold_step" ] t
end
