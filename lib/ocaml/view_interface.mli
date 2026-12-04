(** The interface of the views generated beside a scanner. Internal to
    {!Wire_ocaml}. *)

open Wire_gen.Records

val inputs_types : record -> string list
(** [inputs_types r] is ["l:ty"] for the label [l] and the carrier [ty] of each
    input of [r]. *)

val inputs_doc : record -> string
(** [inputs_doc r] is what a function's documentation says of the inputs of [r],
    [""] when it has none. *)

val mli :
  ?values:(Format.formatter -> record -> unit) ->
  Format.formatter ->
  target:Legacy_planner.target ->
  Wire_gen.Records.t ->
  unit
(** [mli ?values ppf ~target t] prints the interface of the views of [t], with
    [values ppf r] after the members of [r]. *)
