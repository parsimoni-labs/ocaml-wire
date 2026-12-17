(** The fields of a record as code: their loads, stores and carriers, the maps
    they go through, and the functions of a view that read them. Internal to
    {!Wire_gen}. *)

open Plan

val fail : ('a, Format.formatter, unit, 'b) format4 -> 'a
(** [fail fmt] raises {!Plan.Unsupported} of a reason naming this lowering. *)

val int : int -> Ir.t
(** [int n] is the [int] [n]. *)

val plus : Ir.t -> int -> Ir.t
(** [plus a k] is [a + k]. *)

val mask : int -> int
(** [mask w] is the [w] low bits set. *)

val width : int -> Ir.width
(** [width n] is the width of a word of [n] bytes. *)

val bit_endian : T.bitfield_base -> T.endian
(** [bit_endian b] is the byte order of a bitfield's word. *)

val load :
  ?sign:Ir.sign -> ?into:Ir.rep -> Ir.var -> int -> int -> T.endian -> Ir.t
(** [load win at bytes e] is the load of the [bytes] bytes at [at] of [win]. *)

val store : Ir.var -> int -> int -> T.endian -> Ir.t -> Ir.t
(** [store win at bytes e v] is the store of [v] there. *)

val ors : Ir.rep -> Ir.t list -> Ir.t
(** [ors rep xs] is the [lor] of [xs]. *)

val shl : Ir.rep -> Ir.t -> int -> Ir.t
(** [shl rep x k] is [x lsl k]. *)

val rep : field -> Ir.rep
(** [rep f] is how the plain value of [f] is held: an [int], the [int64] of a
    word of 8 bytes, the [int32] of a 32-bit float's bits. *)

val carrier : Target.t -> field -> Ir.ty
(** [carrier t f] is the type of [f]'s value as the codec decodes it: its
    carrier, [bool] for a bit, and for a bitfield an [int] in OCaml, the
    unsigned integer of its word in Rust. *)

val value_ty : Target.t -> maps:(string * string) list -> field -> Ir.ty
(** [value_ty t ~maps f] is {!carrier}, or the OCaml type of the map [maps]
    names for [f]. *)

val raw : Ir.var -> field -> Ir.t
(** [raw win f] is the plain value of [f] at its offset in [win]. *)

val raw_in :
  wide:bool -> words:Ir.rep option -> known:int -> Ir.var -> field -> Ir.t
(** [raw_in ~wide ~words ~known win f] is [raw win f], but with [wide] a word of
    16 bits is read through the 32-bit load that ends or starts on it inside the
    [known] bytes of [win], and with [words] [Some r] a word of 32 bits through
    the 64-bit load that starts or ends on it there, held as [r]. *)

val typed : Target.t -> field -> Ir.t -> Ir.t
(** [typed t f x] is the plain value [x] of [f] in its carrier. *)

val plain : Target.t -> field -> Ir.t -> Ir.t
(** [plain t f x] is the plain value of [x], [f]'s value in its carrier. *)

val map_of : field -> Ir.t
(** [map_of f] is the map of [f], bound once by {!map_binding}. *)

val map_binding :
  Target.t -> maps:(string * string) list -> field -> Ir.item option
(** [map_binding t ~maps f] binds the map of [f], if any. *)

val map_raw : target:Target.t -> Ir.var -> field -> Ir.t
(** [map_raw ~target win f] is the plain value a map of [f] decodes. *)

val map_dec : target:Target.t -> field -> at:Ir.t -> Ir.t -> Ir.t
(** [map_dec ~target f ~at x] is the value the map of [f] decodes from [x], the
    plain value of the field at [at] held as an [int]. *)

val map_enc : target:Target.t -> field -> Ir.t -> Ir.t
(** [map_enc ~target f x] is the plain value the map of [f] encodes [x] to. *)

val map_plain : target:Target.t -> field -> Ir.t -> Ir.t
(** [map_plain ~target f x] is {!map_enc} as an [int], as the walks hold a
    field's value: a 32-bit field's [int32] extended by its sign. *)

val view_type :
  target:Target.t -> head:int -> stop:bool -> inputs:field list -> Ir.item
(** [view_type ~target ~head ~stop ~inputs] is the type of the views of a
    record: its buffer and offset, the [head] bytes from that offset its check
    proved where [head > 0], the end of its window with [stop], and its
    [inputs], documented for [target]. *)

val of_view :
  known:int ->
  ?params:(Ir.label * Ir.var) list ->
  attrs:Ir.attr list ->
  ret:Ir.ty ->
  doc:string ->
  string ->
  (view:Ir.t -> off:Ir.t -> Ir.var -> Ir.t) ->
  Ir.item
(** [of_view ~known ~attrs ~ret ~doc name body] is the function [name] of a view
    whose body reads the window of the [known] bytes its check proved. *)

val boxed : field -> bool
(** [boxed f] is [true] when an accessor returns [f]'s value boxed. *)

val absent : Target.t -> field -> Ir.t
(** [absent t f] is the value of [f] where it is absent: its default, or 0. *)

(** {1 Stores} *)

val store_field : ?target:Target.t -> Ir.var -> at:int -> field -> Ir.t -> Ir.t
(** [store_field ~target w ~at f x] stores the plain value [x] of [f] at [at] in
    [w], the bits of a bitfield into its word, which keeps its other bits. *)

val too_wide : field -> Ir.t -> (int * Ir.t) option
(** [too_wide f x] is the bits [f] has and the test that [x] does not fit them,
    for a bitfield or a [uint]. *)

val out_of_range_error : at:Ir.t -> field -> Ir.t -> Ir.t
(** [out_of_range_error ~at f x] is the codec's error at [at] of [f] for the
    value [x] it does not hold. *)

type value = Plain of Ir.t | Bits of (Ir.t * int) list
type part = { at : int; size : int; endian : T.endian option; value : value }

val parts : (field * Ir.t) list -> part list
(** [parts fields] is the stores of a write, in offset order: each integer field
    and each bitfield word. *)

val stores : Target.t -> Ir.var -> part list -> Ir.t list
(** [stores target w ps] is the stores of [ps] into [w], adjacent ones merged
    into one of 8 bytes, or of 4. *)

val fn :
  ?attrs:Ir.attr list ->
  ?doc:string ->
  string ->
  (Ir.label * Ir.var) list ->
  Ir.ty ->
  Ir.t ->
  Ir.item
(** [fn ~attrs ~doc name params ret body] is the function [name]. *)
