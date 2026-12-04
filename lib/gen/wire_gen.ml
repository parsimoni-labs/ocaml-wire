type 'r fold = 'r Decl.fold

let fold = Decl.fold
let fold_paths = Decl.fold_paths

type reduce = Decl.reduce

let reduce = Decl.reduce

type map = Decl.map

let map = Decl.map

type t = Decl.t

let v = Decl.v
let name = Decl.name

module Plan = Plan
module Records = Records
module Parts = Parts
module Target = Target
module Ir = Ir
module Dispatch_tree = Dispatch_tree
module Wide_loads = Wide_loads
module Bit_tests = Bit_tests

let plan _ = invalid_arg "Wire_gen.plan: not written"
let struct_ _ = invalid_arg "Wire_gen.struct_: not written"
let ir = Lower.modl

(* [m] without the functions that call one it does not hold, and each of
   those with the first callee it lacks. *)
let close (m : Ir.modl) =
  let fns = function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> [] in
  let names prefix l =
    List.concat_map
      (fun i -> List.map (fun (f : Ir.fn) -> prefix ^ f.name) (fns i))
      l
  in
  let rec go dropped items =
    let held =
      names "" items
      @ List.concat_map
          (function Ir.Sub (s, l) -> names (s ^ ".") l | _ -> [])
          items
    in
    let lacking (f : Ir.fn) =
      List.find_opt (fun n -> not (List.mem n held)) (Lower_walk.callees f.body)
      |> Option.map (fun n -> (f.name, "it calls " ^ n ^ ", which is left out"))
    in
    match List.concat_map (fun i -> List.filter_map lacking (fns i)) items with
    | [] -> (items, dropped)
    | ls ->
        let kept =
          List.filter
            (fun i -> List.for_all (fun f -> lacking f = None) (fns i))
            items
        in
        go (dropped @ ls) kept
  in
  let items, dropped = go [] m.items in
  ({ m with items }, dropped)

let closed m = fst (close m)

let left_out target m =
  let tree, left = Lower.lowered target m in
  left @ snd (close tree)
