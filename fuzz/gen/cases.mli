(** Alcobar cases built from a gen's streams and the properties in
    {!Properties}. *)

open Gen

val test_cases : ?check_view:bool -> string -> 'a t -> Alcobar.test_case list
(** [test_cases label g] batches [g]'s four streams into one case: positives
    check round-trip, size and validation, random and adversarial bytes check
    crash-safety, hostile values check encode safety, and every stream is also
    checked field by field, at an offset, for framing and for read purity.
    [check_view] (defaults to [true]) adds the {!Wire.View.check} properties. *)

val sized_cases : string -> Alcobar.test_case list
(** [sized_cases group] round-trips a length/data codec whose data span is sized
    by a cross-field reference, for several length-source field types, and one
    whose data is a region ({!Wire.nested}, {!Wire.nested_at_most},
    {!Wire.zeroterm_at_most}) sized by the length field. *)

val span_fault_cases : string -> Alcobar.test_case list
(** [span_fault_cases label] requires a check refusing a field after a
    variable-size one to report the field's offset, for each kind of check. *)

val nested_cases : string -> int -> Alcobar.test_case list
(** [nested_cases label depth] runs the checks of {!test_cases} over an
    arbitrary nested codec per sample, composed up to [depth] levels. *)

val check_agrees_cases : string -> int -> Alcobar.test_case list
(** [check_agrees_cases label depth] requires {!Wire.View.check} to answer
    [Error] exactly when {!Wire.Codec.decode} returns [Error], with the same
    error, over an arbitrary nested codec per sample. *)

val view_check_cases : string -> 'a t -> Alcobar.test_case list
(** [view_check_cases label g] requires {!Wire.View.check} to pass positives and
    not to crash on random and adversarial inputs. *)

val reject_cases : string -> 'a t -> Alcobar.test_case list
(** [reject_cases label g] requires decode to reject every random and
    adversarial input. *)
