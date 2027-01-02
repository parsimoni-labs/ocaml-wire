type leaf = {
  path : string;
  label : string;
  output : string;
  conv : string;
  own : string option;
  layered : bool;
}

let leaves c =
  let rec go steps (view : Wire_ocaml.Views.t) =
    List.concat_map
      (function
        | Wire_ocaml.Views.Int { name; output; carrier; presence } ->
            let steps = steps @ [ name ] in
            [
              {
                path = String.concat "." steps;
                label = String.concat "_" steps;
                output;
                conv =
                  (match carrier with
                  | Some m -> m ^ ".to_int"
                  | None -> "Fun.id");
                own = presence;
                layered = List.length steps > 1;
              };
            ]
        | Num { name; output; bits; presence } ->
            let steps = steps @ [ name ] in
            [
              {
                path = String.concat "." steps;
                label = String.concat "_" steps;
                output;
                conv = "(fun x -> Int64.to_int (" ^ bits ^ " x))";
                own = presence;
                layered = List.length steps > 1;
              };
            ]
        | Record { name; view; _ } -> go (steps @ [ name ]) view
        | Cases { name; arms; _ } ->
            (* The scalar body of a case, an option whose presence is the
               case's. *)
            List.filter_map
              (fun (a : Wire_ocaml.Views.case) ->
                let leaf output conv =
                  let path = steps @ [ name; String.lowercase_ascii a.ctor ] in
                  {
                    path = String.concat "." path;
                    label = String.concat "_" path;
                    output;
                    conv;
                    own = Some a.present;
                    layered = steps <> [];
                  }
                in
                match a.body with
                | Some (Wire_ocaml.Views.Int { output; carrier; _ }) ->
                    Some
                      (leaf output
                         (match carrier with
                         | Some m -> m ^ ".to_int"
                         | None -> "Fun.id"))
                | Some (Num { output; bits; _ }) ->
                    Some
                      (leaf output ("(fun x -> Int64.to_int (" ^ bits ^ " x))"))
                | _ -> None)
              arms
        | Bytes _ | Uint _ | Elements _ -> [])
      view.members
  in
  go [] (Wire_ocaml.Views.make c)

let paths ls = List.map (fun l -> l.path) ls

let accepted make ls =
  match make (paths ls) with
  | _ -> ls
  | exception Invalid_argument _ ->
      List.rev
        (List.fold_left
           (fun acc l ->
             match make (paths (List.rev (l :: acc))) with
             | _ -> l :: acc
             | exception Invalid_argument _ -> acc)
           [] ls)

let every_other l = List.filteri (fun i _ -> i mod 2 = 0) l
let outputs ls = List.concat_map (fun l -> l.output :: Option.to_list l.own) ls
