type 'r fold = 'r Decl.fold

let fold = Decl.fold
let fold_paths = Decl.fold_paths

type reduce = Decl.reduce

let reduce = Decl.reduce

type map = Decl.map

let map = Decl.map
let map_path (m : map) = m.path

type t = Decl.t

let v = Decl.v
let name = Decl.name

module Plan = Plan
module Doc = Doc
module Records = Records
module Parts = Parts
module Target = Target
module Ir = Ir
module Sections = Sections
module Dispatch_tree = Dispatch_tree
module Wide_loads = Wide_loads
module Bit_tests = Bit_tests

let plan _ = invalid_arg "Wire_gen.plan: not written"
let struct_ (Decl.T { codec; _ }) = Wire.Private.Gen.to_struct codec
let ir = Lower.modl
