type sink = Loads | Values

type t = {
  pos : Ir.rep;
  wide : Ir.rep;
  mutable_locals : bool;
  local : bool;
  labels : bool;
  simd : bool;
  slices : bool;
  fused : bool;
  copies : bool;
  cuts : bool;
  inlines_closures : bool;
  rustdoc : bool;
  sinks : sink option;
}

let ocaml =
  {
    pos = Int;
    wide = I64;
    mutable_locals = false;
    local = false;
    labels = true;
    simd = false;
    slices = false;
    fused = true;
    copies = true;
    cuts = true;
    inlines_closures = false;
    rustdoc = false;
    sinks = Some Values;
  }

let oxcaml =
  {
    ocaml with
    pos = U64;
    wide = U64;
    mutable_locals = true;
    local = true;
    simd = true;
    inlines_closures = true;
    sinks = Some Loads;
  }

let pp ppf t =
  let sinks =
    match t.sinks with
    | None -> "none"
    | Some Loads -> "loads"
    | Some Values -> "values"
  in
  Fmt.pf ppf
    "@[<hov 1>{slices=%b;@ fused=%b;@ copies=%b;@ mutable_locals=%b;@ \
     local=%b;@ labels=%b;@ simd=%b;@ cuts=%b;@ inlines_closures=%b;@ \
     sinks=%s}@]"
    t.slices t.fused t.copies t.mutable_locals t.local t.labels t.simd t.cuts
    t.inlines_closures sinks

let rust =
  {
    pos = Int;
    wide = I64;
    mutable_locals = true;
    local = false;
    labels = false;
    simd = false;
    slices = true;
    fused = false;
    copies = false;
    cuts = false;
    inlines_closures = true;
    rustdoc = true;
    sinks = None;
  }
