(** The Rust text every module of a codec holds, whatever the codec. Internal to
    {!Wire_rust}. *)

val error : string
(** [error] is the error of a module, its [Predicate], [Kind], [Path] and
    [Error], and the helpers its code calls: [pos], [fail], [eof_if], [sat],
    [refused], and the reads and writes that never leave a buffer, [get], [rd],
    [span], [put] and [zeros]. It reads [DEPTH], the most names a path holds,
    which the module defines. *)

val header :
  codec:string -> min:int -> vec:bool -> slots:bool -> words:bool -> string list
(** [header ~codec ~min ~vec ~slots ~words] is the lines a module starts with:
    that it is generated from [codec], the lints it allows, those of a walk with
    mutable outputs with [slots] and of a comparison of a field of 64 bits with
    [words], [alloc]'s [Vec] with [vec], for the lists of arrays and repeats,
    and [MIN_SIZE], the [min] bytes a record takes at least. *)

val check : string
(** [check] is [Check], the answer of a check, with its [is_ok] and [get]. *)

val first_error : string
(** [first_error] is the function of that name of a codec's own module: the
    error of the record a check refused, the first the codec finds. *)
