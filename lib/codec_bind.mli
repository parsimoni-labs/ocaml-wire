(** Types sized by the record they sit in.

    A case body, an array or a nested element may be sized by the fields before
    it, or by a parameter. The element handlers that read them take literal
    sizes, so each size, count or length of such a type is compiled once against
    the record, and its value in the record at hand is put in its place before
    the type is read. *)

type runtime = Codec_repr.runtime

type eval = runtime -> Input_end.t -> bytes -> int -> int
(** An integer expression of the record, compiled: its value in the record at
    the base offset. *)

type 'a t = runtime -> Input_end.t -> bytes -> int -> at:int -> 'a Types.typ
(** A body as the record at the base offset sizes it, its sizes literals. [at]
    is where a size below zero, or a count of more elements than a buffer holds,
    is reported, an [Unexpected_eof] at the start of the field; with [at]
    negative, when the body is written, such a size raises [Invalid_argument].
*)

val v : (int Types.expr -> eval) -> 'a Types.typ -> 'a t option
(** [v compile t] binds [t] to the record, each of its sizes compiled by
    [compile], or is [None] when its sizes are literals. A sub-codec reads its
    parameters through the runtime and is left as it is. *)

(** A case of a casetype or a union, its body bound when it reads the record. *)
type ('a, 'k) case =
  | Case : {
      tag : 'k option;
      label : Types.case_label;
      body : 'w Types.typ;
      bind : 'w t option;
      inject : 'k -> 'w -> 'a;
      project : 'a -> ('k * 'w) option;
    }
      -> ('a, 'k) case

val case :
  (int Types.expr -> eval) -> ('a, 'k) Types.case_branch -> ('a, 'k) case
(** [case compile b] is the case of the branch [b]. *)

val sized_by_record : 'a Types.typ -> bool
(** [sized_by_record t] is [true] when [t] has a size that is not a literal. *)

val binds : ('a, 'k) Types.case_branch list -> bool
(** [binds cases] is [true] when a body of [cases] has a size that is not a
    literal, which the element handlers read once it is bound: one that reads
    the record, or a [sizeof]. *)

val select : at:int -> int -> ('a, 'k) case list -> ('a, 'k) case
(** [select ~at w cases] is the first of [cases] labelled [w], else the default
    before it. Raises the codec's [Invalid_tag] of [w] at [at] when none is. *)

val select_wide : at:int -> int64 -> ('a, 'k) case list -> ('a, 'k) case
(** [select_wide ~at w cases] is the first of [cases] labelled [Wide w], else
    the default before it. Raises the codec's [Invalid_tag] [w] at [at] when
    none is. *)

val default : at:int -> ('a, 'k) case list -> ('a, 'k) case
(** [default ~at cases] is the default of [cases]. Raises the codec's
    [Invalid_tag] at [at] when there is none. *)
