type section = Modules | Records | Checks | Fields | Values | Folds

type part =
  | Heading of { anchor : string; title : string }
  | Item of Ir.item
  | Printer of { name : string; record : string; doc : string }
  | Module of { name : string; items : Ir.item list; parts : part list }

let heading = function
  | Modules -> Heading { anchor = "modules"; title = "Modules" }
  | Records -> Heading { anchor = "records"; title = "Records" }
  | Checks -> Heading { anchor = "checks"; title = "Checks" }
  | Fields -> Heading { anchor = "fields"; title = "Fields" }
  | Values -> Heading { anchor = "values"; title = "Values" }
  | Folds -> Heading { anchor = "folds"; title = "Folds" }

(* A function over the records of a buffer: a fold, an iteration or a
   reduction, which places them with [~stride], or Rust's [Records]. *)
let frames (f : Ir.fn) =
  List.exists
    (fun ((l : Ir.label), (v : Ir.var)) ->
      l = Opt "stride"
      || match v.ty with Named n -> n = "Records" | _ -> false)
    f.params

(* A function of a view: an accessor or a setter. *)
let of_view (f : Ir.fn) =
  String.starts_with ~prefix:"set_" f.name
  ||
  match f.params with
  | (_, { ty = Named "t"; _ }) :: _ -> true
  | _ -> List.mem Ir.Method f.attrs

let of_fn (f : Ir.fn) =
  match f.name with
  | "min_size" | "fixed_size" -> Some Records
  | "check" | "validate" -> Some Checks
  | "decode" | "encode" | "size" -> Some Values
  | _ when frames f -> Some Folds
  | _ when of_view f -> Some Fields
  | _ -> None

(* The section of [i], [None] for an item the interface hides or one of no
   section, such as the lanes of [X4]. *)
let section : Ir.item -> section option = function
  | Fn { doc = None; _ } | Rec [] | Rec ({ doc = None; _ } :: _) -> None
  | Fn f | Rec (f :: _) -> of_fn f
  | Sub _ -> Some Modules
  | Record { name = "record"; _ } | Variant { name = "record"; _ } ->
      Some Records
  | Record { name = "t"; _ } | Variant { name = "t"; _ } -> Some Checks
  | Type _ | Record _ | Variant _ -> None

(* The rank of [i] in its section: a record's type before its size, and the
   copies in the order a reader uses them. *)
let rank : Ir.item -> int = function
  | Fn { name = "min_size" | "fixed_size"; _ } -> 1
  | Fn { name = "decode"; _ } -> 0
  | Fn { name = "encode"; _ } -> 1
  | Fn { name = "size"; _ } -> 2
  | _ -> 0

let pp_doc = "[pp ppf r] prints an unspecified representation of [r] on [ppf]."
let pp_name name = if name = "record" then "pp" else "pp_" ^ name

let order (t : Target.t) =
  (* A signature declares a module before its values name it; Rust does
     not. *)
  if t.rustdoc then [ Records; Checks; Fields; Values; Folds; Modules ]
  else [ Modules; Records; Checks; Fields; Values; Folds ]

let rec of_items (t : Target.t) items =
  let in_ s =
    List.stable_sort
      (fun a b -> compare (rank a) (rank b))
      (List.filter (fun i -> section i = Some s) items)
  in
  let printers =
    List.filter_map
      (function
        | Ir.Record { name; pp = true; _ } when not t.rustdoc ->
            Some (Printer { name = pp_name name; record = name; doc = pp_doc })
        | _ -> None)
      items
  in
  let part = function
    | Ir.Sub (name, l) -> Module { name; items = l; parts = of_items t l }
    | i -> Item i
  in
  let parts s = List.map part (in_ s) @ if s = Values then printers else [] in
  let sections =
    List.filter_map
      (fun s -> match parts s with [] -> None | ps -> Some (s, ps))
      (order t)
  in
  let headed = List.length sections > 1 in
  List.concat_map
    (fun (s, ps) -> if headed then heading s :: ps else ps)
    sections
  @ List.filter_map
      (fun i -> if section i = None then Some (Item i) else None)
      items

let rec items = function
  | [] -> []
  | (Heading _ | Printer _) :: rest -> items rest
  | Item i :: rest -> i :: items rest
  | Module { name; parts; _ } :: rest ->
      Ir.Sub (name, items parts) :: items rest
