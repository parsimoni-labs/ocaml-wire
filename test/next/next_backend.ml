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

type proof = Refuse of string | Prove of string list

type fstar = {
  prefix : string;
  ocaml : (string * proof) list;
  oxcaml : (string * proof) list;
}

module type INDEX = sig
  val sampled : (string * (Fuzz_gen.packed -> members)) list
  val structured : (string * (unit -> members)) list
  val refused : (string * string) list
  val rust : (string * rust) list
  val fstar : (string * fstar) list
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
let proved = Next_proofs.run

(* Why the Rust form refuses an operation the crate would drive. *)
let no_view = "a Rust view borrows its bytes: none changes while it lives"
let no_crate = "the Rust crate links only with BUILD_RUST=1"

module Rust (I : INDEX) = struct
  type t = { label : string; case : rust option }

  let name = "next-rust"
  let offsets = `Unsigned
  let refused = I.refused
  let scan_refused = I.refused

  let scope =
    [ ("raw", no_raw); ("set", Diff_backend.no_setter); ("view", no_view) ]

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
  let raw _ = Error no_raw

  let scans =
    op "scans" (fun c -> Ok (Next_bridge.scans ~id:c.id ~outputs:c.fold))
end

(* Why the F* form refuses an operation it would prove. *)
let no_prover = "the F* proofs run only with BUILD_EVERPARSE=1"

module Fstar
    (I : INDEX)
    (X : sig
      val ox : bool
    end) =
struct
  module O = Ocaml (I)

  type t = { o : O.t; case : fstar option }

  let name = if X.ox then "next-fstar-ox" else "next-fstar"
  let offsets = `Signed
  let ops c = if X.ox then c.oxcaml else c.ocaml
  let refused = I.refused
  let scan_refused = I.refused

  (* The printer documents each operation it refuses, with the node F* has
     no model of, as the generator documents what it leaves out. *)
  let scope =
    O.scope
    @ List.sort_uniq compare
        (List.concat_map
           (fun (_, c) ->
             List.filter_map
               (function op, Refuse why -> Some (op, why) | _ -> None)
               (ops c))
           I.fstar)

  let find label p = { o = O.find label p; case = List.assoc_opt label I.fstar }

  (* [op] of the OCaml form where F* proved it, [failing why] of it where
     a proof fails, or the refusal. *)
  let gate what failing op t =
    match t.case with
    | None ->
        Error
          (Option.value ~default:not_indexed
             (List.assoc_opt t.o.label I.refused))
    | Some c -> (
        match List.assoc_opt what (ops c) with
        | None -> Error not_indexed
        | Some (Refuse why) -> Error why
        | Some (Prove _) when not Next_proofs.run -> Error no_prover
        | Some (Prove ms) -> (
            let failed m =
              Option.map
                (fun e -> Fmt.str "%s.%s: %s" c.prefix m e)
                (Next_proofs.failed (c.prefix ^ "." ^ m))
            in
            match List.filter_map failed ms with
            | [] -> op t.o
            | errs ->
                let why =
                  Fmt.str "%s: F* fails to prove %s: %s" name what
                    (String.concat "; " errs)
                in
                Result.map (failing why) (op t.o)))

  let validate = gate "validate" (fun why _ _ _ -> failwith why) O.validate
  let decode = gate "decode" (fun why _ _ _ -> failwith why) O.decode
  let encode = gate "encode" (fun why _ _ _ _ -> failwith why) O.encode
  let check = gate "check" (fun why _ _ _ -> failwith why) O.check
  let view = gate "view" (fun why _ _ _ -> failwith why) O.view

  let set =
    gate "set" (fun why (names, _) -> (names, fun _ _ _ -> failwith why)) O.set

  let raw = O.raw
  let scans = gate "scans" (fun why _ -> failwith why) O.scans
end
