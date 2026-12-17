type t = Types.action
type stmt = Types.action_stmt

let on_success = Types.on_success
let on_act = Types.on_act

(* An action cannot read {!Types.Previous}: no backend projects it. *)
let assign p e =
  Reduce.outside e;
  Types.assign p e

let return_bool e =
  Reduce.outside e;
  Types.return_bool e

let abort = Types.abort

let if_ ?else_ c t =
  Reduce.outside c;
  Types.action_if c t else_

let var n e =
  Reduce.outside e;
  Types.var n e

let pp = Types.pp_action
