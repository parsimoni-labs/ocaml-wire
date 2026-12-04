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

let plan _ = invalid_arg "Wire_gen.plan: not written"
let struct_ _ = invalid_arg "Wire_gen.struct_: not written"
let ir = Lower.modl
