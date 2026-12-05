(** The nodes of a plan that hold no other: prefixes, spans, tails, actions and
    the walk of an element. Internal to {!Lower_walk}. *)

open Plan
open Lower_walk_terms

(** {1 Prefixes} *)

val ahead : node list -> int
(** [ahead nodes] is the bytes a run of prefixes and tests at the start of
    [nodes] needs, checked at once. *)

val checks : w -> field -> (w -> Ir.t) -> Ir.t
(** [checks w f k] is [k] past the checks of [f], none in a placing walk: the
    check that gave the view made them, and the bytes may have been written
    since. *)

val sinks : field list -> node list -> bool
(** [sinks fields after] is [true] iff a field of [fields] the gates of [after]
    test has checks, which {!sink} moves into them. *)

val sink : field list -> node list -> field list * node list
(** [sink fields after] is [fields] without the checks of the tags the gates of
    [after] test, and [after] with those checks after its gates. *)

val prefix :
  w ->
  field list ->
  int ->
  pos ->
  need:int ->
  after:node list ->
  (w -> pos -> Ir.t) ->
  Ir.t
(** [prefix w fields size p ~need ~after k] reads the live [fields] of a prefix
    of [size] bytes at [p] and makes their checks, in one guard of [need] bytes
    or, in a short walk, a guard each; then [k] past it. [after] are the nodes
    that follow, whose leading fields its shared words may cover. *)

(** {1 Spans} *)

val span_key : w -> 'a T.expr -> pos -> string
(** [span_key w size p] names the span of [size] bytes at [p] in [w]'s window.
*)

val span :
  ?implied:bool ->
  ?field:string list ->
  w ->
  int T.expr ->
  pos ->
  (w -> string -> pos -> Ir.t) ->
  Ir.t
(** [span w size p k] is [k w' n e] past the span of [size] bytes at [p], [n]
    the variable of its size and [e] its end, where it lies in the window; its
    test left to the next node with [implied]. A span short of its bytes names
    [field], its record by default. *)

val finds_error : w -> bool
(** [finds_error w] is [true] iff [w] is a walk that answers the error where a
    check fails: its failures say only where the window ends and which field
    fails. *)

(** {1 Tails} *)

val while_all :
  rep:Ir.rep ->
  first:Ir.t ->
  n:Ir.t ->
  step:int ->
  (Ir.t -> next:Ir.t -> stop:Ir.t -> Ir.t) ->
  ok:Ir.t ->
  bad:(Ir.t -> Ir.t) ->
  Ir.t
(** [while_all ~rep ~first ~n ~step body ~ok ~bad] loops over [n] from [first]
    by [step] while [body i] holds, then answers [ok] where every one held,
    [bad i] at the first [i] that did not otherwise. The body answers [stop]
    where it does not hold, and [next] otherwise. *)

val each_byte :
  w -> Ir.var -> string -> bool T.expr -> n:Ir.t -> ok:Ir.t -> bad:Ir.t -> Ir.t
(** [each_byte w tw byte cond ~n ~ok ~bad] is the loop that tests [cond] of each
    of the [n] bytes of [tw], the byte bound to [byte]. *)

val tail : w -> tail -> string -> pos -> (w -> pos -> Ir.t) -> Ir.t
(** [tail w kind v p k] is [k] past the field at [p] that takes the rest of its
    window, its size bound to [v], once [kind] accepts its bytes. *)

(** {1 Actions} *)

val act : w -> act -> pos -> (w -> Ir.t) -> Ir.t
(** [act w a p k] is [k] past the action [a] after the prefix that ends at [p]:
    [w]'s failure where it fails, and each output it sets bound to its value. *)

val element : w -> Ir.var -> elems -> bad:Ir.t -> w
(** [element w ew e ~bad] is the walk of an element of [e] in the window [ew] of
    its bytes, which knows nothing of the walk around it, hands out no output
    and answers [bad] at a failed check. *)
