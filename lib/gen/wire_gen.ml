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
let close = Lower.close
let closed m = fst (close m)

let left_out target m =
  let tree, left = Lower.lowered target m in
  left @ snd (close tree)
