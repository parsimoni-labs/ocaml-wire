(* Fstar_results.lines holds one line per module: its name, then [ok],
   [elsewhere] where another shard checks it, or [failed:] and F*'s first
   error. *)
let results =
  List.filter_map
    (fun line ->
      match String.index_opt line ' ' with
      | None -> None
      | Some i ->
          let m = String.sub line 0 i in
          let rest = String.sub line (i + 1) (String.length line - i - 1) in
          Some (m, if rest = "ok" then None else Some rest))
    (String.split_on_char '\n' Fstar_results.lines)

let run = true
let elsewhere m = List.assoc_opt m results = Some (Some "elsewhere")

let failures =
  List.filter_map
    (fun (m, r) ->
      match r with None | Some "elsewhere" -> None | Some e -> Some (m, e))
    results

let failed m =
  match List.assoc_opt m results with
  | Some r -> r
  | None -> Some "not checked: a module it needs failed first"
