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

let closed (m : Ir.modl) =
  let fns = function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> [] in
  let names prefix l =
    List.concat_map
      (fun i -> List.map (fun (f : Ir.fn) -> prefix ^ f.name) (fns i))
      l
  in
  let rec go items =
    let held =
      names "" items
      @ List.concat_map
          (function Ir.Sub (s, l) -> names (s ^ ".") l | _ -> [])
          items
    in
    let lacks i =
      List.exists
        (fun (f : Ir.fn) ->
          List.exists
            (fun n -> not (List.mem n held))
            (Lower_walk.callees f.body))
        (fns i)
    in
    match List.partition lacks items with [], _ -> items | _, kept -> go kept
  in
  { m with items = go m.items }
