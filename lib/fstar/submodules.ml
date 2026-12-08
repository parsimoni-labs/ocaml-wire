module Ir = Wire_gen.Ir

let sub_fn sub f = String.uncapitalize_ascii sub ^ "__" ^ f

let rec mentions names (t : Ir.ty) =
  match t with
  | Named n -> List.mem n names
  | Array t | Ref t | Option t | List t -> mentions names t
  | Tuple ts -> List.exists (mentions names) ts
  | Result (a, b) -> mentions names a || mentions names b
  | Fun (ps, r) ->
      List.exists (fun (_, t) -> mentions names t) ps || mentions names r
  | _ -> false

let rec exists_node p (e : Ir.t) =
  p e
  ||
  let found = ref false in
  ignore
    (Ir.map
       (fun c ->
         if (not !found) && exists_node p c then found := true;
         c)
       e);
  !found

let rec rename_calls rn (e : Ir.t) : Ir.t =
  match e with
  | Call (g, args) ->
      let g = Option.value ~default:g (rn g) in
      Call (g, List.map (fun (l, a) -> (l, rename_calls rn a)) args)
  | e -> Ir.map (rename_calls rn) e

(* The records and types of the submodule [n], by their paths, and the
   functions F* can print, by their names in the module: none of their
   types is a variant the submodule defines. *)
let sub_items n items =
  let types =
    List.filter_map
      (function Ir.Variant { name; _ } -> Some name | _ -> None)
      items
  in
  let own =
    List.filter_map
      (function Ir.Fn (f : Ir.fn) -> Some f.name | _ -> None)
      items
  in
  let local g = if List.mem g own then Some (sub_fn n g) else None in
  let printable (f : Ir.fn) =
    (not (mentions types f.ret))
    && List.for_all
         (fun (_, (v : Ir.var)) -> not (mentions types v.ty))
         f.params
    && not
         (exists_node
            (function
              | Ir.Var v | Let (v, _, _) | Mut (v, _, _) -> mentions types v.ty
              | Make (c, _) -> List.mem c types
              | _ -> false)
            f.body)
  in
  List.filter_map
    (function
      | Ir.Record r -> Some (Ir.Record { r with name = n ^ "." ^ r.name })
      | Type t -> Some (Type { t with name = n ^ "." ^ t.name })
      | Ir.Fn f when printable f ->
          Some
            (Ir.Fn
               {
                 f with
                 name = sub_fn n f.name;
                 body = rename_calls local f.body;
               })
      | _ -> None)
    items

(* The name in the module of [Sub.f], a function of one of [subs]. *)
let qualified subs g =
  match String.index_opt g '.' with
  | None -> None
  | Some i ->
      let n = String.sub g 0 i in
      let f = String.sub g (i + 1) (String.length g - i - 1) in
      List.find_map
        (fun (n', items) ->
          if
            n' = n
            && List.exists
                 (function Ir.Fn (x : Ir.fn) -> x.name = f | _ -> false)
                 items
          then Some (sub_fn n f)
          else None)
        subs

(* [m] with the functions of its submodules F* can print among its own. *)
let flatten (m : Ir.modl) =
  let subs =
    List.filter_map
      (function Ir.Sub (n, items) -> Some (n, items) | _ -> None)
      m.items
  in
  let items =
    List.concat_map
      (function
        | Ir.Sub (n, items) as sub -> sub_items n items @ [ sub ]
        | Ir.Fn f ->
            [ Ir.Fn { f with body = rename_calls (qualified subs) f.body } ]
        | item -> [ item ])
      m.items
  in
  { m with items }
