(** The order of a module's members as a reader takes them, in the steps of the
    API: the record, its check, the fields of its view, the copies of whole
    records, the folds over many. *)

(** A part of a module, in reading order. *)
type part =
  | Heading of { anchor : string; title : string }
      (** The heading of a section. *)
  | Item of Ir.item
      (** A member; a record's printer is a {!constructor-Printer} of its own.
      *)
  | Printer of { name : string; record : string; doc : string }
      (** The printer [name] of the record type [record], which OCaml declares
          apart from it. *)
  | Module of { name : string; items : Ir.item list; parts : part list }
      (** A submodule: its members and their parts. *)

val of_items : Target.t -> Ir.item list -> part list
(** [of_items t items] is [items] in reading order: the submodules (last in
    Rust, which needs no declaration before use, first otherwise), the record
    and its least size, the type of the views and the check, the accessors and
    setters, [decode], [encode], [size] and the printers, the folds and
    reductions, each under its heading where two or more of these sections are
    not empty. The members of no section follow in their order: those the
    interface hides, and those of a module of no section, such as the lanes of
    [X4]. *)

val items : part list -> Ir.item list
(** [items ps] is the members of [ps], in their order. *)
