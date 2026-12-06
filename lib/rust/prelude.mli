(** The Rust text every module of a codec holds, whatever the codec. Internal to
    {!Wire_rust}. *)

val error : string
(** [error] is the error of a module, its [Predicate], [Kind], [Path] and
    [Error], and the helpers its code calls: [pos], [fail], [eof_if], [sat],
    [refused], and the reads and writes that never leave a buffer, [get], [rd],
    [span], [put] and [zeros]. It reads [DEPTH], the most names a path holds,
    which the module defines. *)

val header : codec:string -> vec:bool -> slots:bool -> words:bool -> string list
(** [header ~codec ~vec ~slots ~words] is the lines a module starts with: that
    it is generated from [codec], the lints it allows, those of a walk with
    mutable outputs with [slots] and of a comparison of a field of 64 bits with
    [words], and [alloc]'s [Vec] with [vec], for the lists of arrays and
    repeats. *)

val min_size : int -> string list
(** [min_size n] is the lines of [MIN_SIZE], the [n] bytes a record takes at
    least. *)

val shifts : string
(** [shifts] defines [lsl] and [lsr], OCaml's shifts on the 63-bit int, which a
    walk calls where Rust's shifts do not agree with them. *)

val held : string
(** [held] is [is_eof], [within] and [framed], which the walk that finds the
    error of a record calls on the error found in a record a field holds. *)

val records : string
(** [records] is [Records], where the records of a fold or a reduction lie in
    its buffer: back to back, in slots, or in frames. *)

val check : string
(** [check] is [Check], the answer of a check, with its [is_ok] and [get]. *)

val arrays : string
(** [arrays] is [arr] and [fix], the bytes of a field of constant size as an
    array and as a borrowed array, from a slice. *)
