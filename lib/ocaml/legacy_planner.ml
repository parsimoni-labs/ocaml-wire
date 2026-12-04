open Wire.Private
module T = Types
open Wire_gen.Plan

type plan = t

(* The plan's types again, so that a label read with this module open is the
   one the generator reads, not that of [Wire_gen.Records.record]. *)
type output = Wire_gen.Plan.output = {
  id : string;
  name : string;
  is_bool : bool;
  wire_width : int;
  signed : bool;
  num : Wire.Private.Layout.num option;
}

type field = Wire_gen.Plan.field = {
  id : string;
  name : string;
  label : string;
  path : string list;
  offset : int;
  store : Wire.Private.Layout.store;
  checks : Wire_gen.Plan.check list;
  enum : (string * int list) option;
  map : string option;
  bit : bool;
  default : int64 option;
  chosen : (bool T.expr * output) option;
  output : output option;
}

type sub = Wire_gen.Plan.sub = {
  var : string;
  path : string list option;
  codec_id : int;
  codec_name : string;
  fixed_size : int option;
  codec : T.struct_;
}

exception Unsupported = Unsupported

let fail_unsupported = fail_unsupported
let planned f = try f () with Invalid_argument why -> raise (Unsupported why)

type target = [ `OCaml | `OxCaml ]

let pp_list = Fmt.(list ~sep:(any " ") string)

(* The generated code is compiled for its target, whose [int] may have 31 bits
   (wasm_of_ocaml) or 32 (js_of_ocaml), so no literal it holds needs more than
   31 bits: a wider integer is written through [int64], and the mask of 32 bits
   is [mask32], bound by the module. *)
let max31 = (1 lsl 30) - 1

let int_lit n =
  if n > max31 || n < -max31 - 1 then
    Fmt.str "(Int64.to_int %LdL)" (Int64.of_int n)
  else if n < 0 then Fmt.str "(%d)" n
  else string_of_int n

(* The mask of the [width] low bits, [width] at most 32. *)
let mask width =
  if width <= 30 then Fmt.str "0x%x" ((1 lsl width) - 1)
  else Fmt.str "(mask32 lsr %d)" (32 - width)

(* {1 Actions}

   An action is written as expressions, which need no local function and
   bind no variable: one that holds where the action succeeds, and one for
   the value each output it sets has where it ends. Each copies the
   statements after a [Cond] into both branches, and reads a variable the
   action binds as the expression it was last bound to on that path. *)

type syntax = {
  test : bool T.expr -> string;
  value : int T.expr -> string;
  ite : string -> string -> string -> string;
}

let act_text sx ~leaf stmts =
  let refs e = Sset.of_list (T.collect_refs e) in
  let branch c (a, ua) (b, ub) =
    if String.equal a b then (a, Sset.union ua ub)
    else (sx.ite (sx.test c) a b, Sset.union (Sset.union ua ub) (refs c))
  in
  let rec go env = function
    | [] -> leaf env true
    | Bind (v, e) :: rest -> go ((v, T.subst_expr env e) :: env) rest
    | Return (T.Bool b) :: _ -> leaf env b
    | Return c :: _ ->
        branch (T.subst_expr env c) (leaf env true) (leaf env false)
    | Abort :: _ -> leaf env false
    | Cond (c, t, e) :: rest -> (
        match T.subst_expr env c with
        | T.Bool b -> go env ((if b then t else e) @ rest)
        | c -> branch c (go env (t @ rest)) (go env (e @ rest)))
  in
  go [] stmts

let act_ok sx stmts =
  fst (act_text sx ~leaf:(fun _ ok -> (string_of_bool ok, Sset.empty)) stmts)

let act_value sx v stmts =
  act_text sx
    ~leaf:(fun env _ ->
      let e =
        match List.assoc_opt v env with Some e -> e | None -> T.Ref (T.I, v)
      in
      (sx.value e, Sset.of_list (T.collect_refs e)))
    stmts
