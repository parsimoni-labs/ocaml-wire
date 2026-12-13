(** The Wire DSL: the definitions of {!Dsl} and the functions over them. *)

include module type of struct
  include Dsl
end

(** {1:projection 3D projection} *)

val claim_name :
  (string, string) Hashtbl.t -> kind:string -> string -> string -> bool
(** See {!Lower_3d.claim_name}. *)

val split_string_casetype_fields : struct_ -> struct_
(** See {!Lower_3d.split_string_casetype_fields}. *)

val module_ : ?doc:string -> decl list -> module_
(** See {!Lower_3d.module_}. *)

val case_args : ('a, 'k) case_branch list -> packed_expr list
(** See {!Lower_3d.case_args}. *)

val collect_refs : 'a expr -> string list
(** See {!Lower_3d.collect_refs}. *)

val field_wire_size : 'a typ -> int option
(** See {!Lower_3d.field_wire_size}. *)

val backend : struct_ -> [ `Der | `Cbor ] option
(** See {!Lower_3d.backend}. *)

val backend_value : 'a typ -> [ `Der | `Cbor ] option
(** See {!Lower_3d.backend_value}. *)

val check_per_byte : string -> bool expr -> unit
(** [check_per_byte] is {!Arith_3d.per_byte}. *)

val wide_expr : (string -> packed_typ option) -> int expr -> bool
(** [wide_expr] is {!Arith_3d.wide}. *)

include module type of struct
  include Pp_3d
end

(** {1:guards Encode guards, sizes and seeds} *)

include module type of struct
  include Encode_guard
end

include module type of struct
  include Layout
end

include module type of struct
  include Seed
end
