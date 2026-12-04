type mode = Lower_walk.mode =
  | Check
  | Refused
  | Decode
  | Fold of Plan.output list
  | Place of Lower_walk.target

module C = Lower_check

(* The walk of [p] in [mode] over a window of its own, for a test that reads
   its tree: it accepts with [()] and fails with [false]. *)
let walk target p mode =
  let r = Ir.var "r" Window in
  Lower_walk.run target p mode ~win:r
    ~limit:(Lower_walk.int target.Target.pos 0)
    ~known:0
    ~fail:(fun _ _ -> Ir.Bool false)
    ~accept:(fun _ _ -> Ir.Bool true)

let size = Lower_walk.size

(* The records the items so far define: a member that builds one is left
   out until the lane that writes the types defines it. *)
let defines name items =
  List.exists
    (function Ir.Record { name = n; _ } -> n = name | _ -> false)
    items

let calls name (f : Ir.fn) = Lower_walk.calls name f.body

(* The members of [d] that check its records, [readers] the other members of
   the module. [check'] and [refused] are written only where a member reads
   them. *)
let items (target : Target.t) (Decl.T d) ~types ~readers ~left =
  (* The entries of a target whose windows are slices take a slice and an
     offset of their own (Rust's [check(buf, off) -> Check]): not written. *)
  if target.slices then begin
    left "check'" "the walk's members of a target whose windows are slices";
    []
  end
  else
    let parts = d.parts in
    let codec = parts.codec in
    let walk_plan, size =
      match (parts.walk, parts.record) with
      | Some w, _ -> (Some w.plan, w.views.size)
      | None, Some (plan, size) -> (Some plan, Some size)
      | None, None -> (None, None)
    in
    let record_plan = Option.map fst parts.record in
    let opt name f = C.lowered ~left:(left name) f in
    let check' =
      Option.bind walk_plan (fun plan ->
          opt "check'" (fun () -> C.check' target plan ~size))
    in
    let error_plan =
      match record_plan with Some p -> Some p | None -> walk_plan
    in
    let refused =
      match (error_plan, size) with
      | Some plan, Some size ->
          opt "refused" (fun () -> C.refused target ~codec plan ~size)
      | _ -> None
    in
    let validate =
      match (walk_plan, check', refused) with
      | Some plan, Some _, Some _ -> Some (C.validate plan)
      | _ -> None
    in
    let check =
      match (walk_plan, size, refused) with
      | Some plan, Some size, Some _ when defines "t" types ->
          Some (C.check plan ~size)
      | Some plan, Some size, None when defines "t" types && C.frame_only plan
        ->
          Some (C.check plan ~size)
      | _ -> None
    in
    let decode =
      match (record_plan, size, refused) with
      | Some plan, Some size, Some _ when defines "record" types ->
          opt "decode" (fun () -> C.decode target plan ~size)
      | _ -> None
    in
    let folds =
      match parts.walk with
      | None -> []
      | Some w ->
          List.concat_map
            (fun f ->
              Option.value ~default:[]
                (opt (Parts.step_of f.Parts.name) (fun () ->
                     C.fold_steps target w.plan f)))
            w.folds
    in
    let fns l = List.filter_map (function Ir.Fn f -> Some f | _ -> None) l in
    let readers =
      List.filter_map Fun.id [ check; validate; decode ] @ folds @ fns readers
    in
    let read name = function
      | Some f when List.exists (calls name) readers -> Some f
      | _ -> None
    in
    List.map
      (fun f -> Ir.Fn f)
      (List.filter_map Fun.id
         [
           read "check'" check'; read "refused" refused; validate; decode; check;
         ]
      @ folds)

(* One concatenation, in this order: the types, these members, the members of
   the records, the loops, the reductions. Each lane adds its own line. The
   records' types and members are left out together where either is not
   lowered. A member whose callee no lane writes yet, a reduction's loops or a
   walk member the walk refuses, stays: {!Wire_gen.closed} leaves it out of a
   module printed alone. *)
let lowered target (Decl.T d as decl) =
  let out = ref [] in
  let left name why = out := (name, why) :: !out in
  let types, records =
    match
      C.lowered ~left:(left "records") (fun () ->
          (Lower_records.types target decl, Lower_records.members target decl))
    with
    | Some (types, members) -> (types, members)
    | None -> ([], [])
  in
  (* Lower_loops.items: not written yet. *)
  let loops = [] in
  let reductions = Lower_reduce.items target decl in
  let others = records @ loops @ reductions in
  let items = types @ items target decl ~types ~readers:others ~left @ others in
  let wide =
    (match d.parts.record with Some (p, _) -> p.wide | None -> false)
    || match d.parts.walk with Some w -> w.plan.wide | None -> false
  in
  ({ Ir.name = d.parts.codec; doc = ""; wide; items }, List.rev !out)

let modl target d = fst (lowered target d)
