(** The reductions of a Rust module ({!Wire.Reduce}). Internal to {!Wire_rust}.
*)

val pp :
  Format.formatter ->
  codec:string ->
  size:int option ->
  Wire_ocaml.Plan.t ->
  string * Wire_ocaml.reduction ->
  unit
(** [pp ppf ~codec ~size plan (name, r)] writes the function [name] of the
    reduction [r] over records of [plan], of [size] bytes when constant, and the
    frame function it checks each record with. It calls [window_error], and
    [end_at] where [size] is [None]. *)
