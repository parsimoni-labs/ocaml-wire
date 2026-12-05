(** The values of a record of variable size as code: the record it decodes to,
    [of_view], which reads it through the views' accessors, the walks that
    measure and write it, [size], and the root's [decode] and [encode]. Internal
    to {!Wire_gen}. *)

val values :
  Target.t ->
  Decl.t ->
  accessors:(Records.t -> Records.record -> Ir.fn list) ->
  (string option * (Ir.item * Ir.item list)) list option
(** [values target d ~accessors] is, for a codec of variable size, the type of
    the values of each of its records and their members, [of_view], [size_at],
    [encode_at] and [size], by the record's module, the root's under [None];
    [None] for a codec of constant size or with no walk. [accessors all r] is
    the accessors of the views of [r]. Raises {!Plan.Unsupported} for values it
    does not write: a codec with parameters or actions, a value the walk cannot
    bind. *)

val decode : Target.t -> Plan.t -> size:int option -> Ir.item
(** [decode target plan ~size] is [decode buf ~off], with the parameters of
    [plan], of records of [size]: the view {!Lower_check.check} gives, read
    whole by [of_view]. *)

val encode :
  Target.t ->
  codec:string ->
  min_size:int ->
  size:int option ->
  Plan.t ->
  Ir.item
(** [encode target ~codec ~min_size ~size plan] is [encode r buf ~off], with the
    parameters of [plan]: [r] measured first, so that nothing is written where
    it does not fit, then written, then checked by [check'], over [size] bytes
    where the record has a constant size. A record with actions is checked by
    [check_written'], its checks without its actions, since [encode] runs none
    of them, as [Codec.encode] does not. *)
