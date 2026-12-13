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
  Lower_walk_cuts.strip
    (Lower_walk.run target p mode ~win:r
       ~limit:(Lower_walk.int target.Target.pos 0)
       ~known:0
       ~fail:(fun _ _ -> Ir.Bool false)
       ~accept:(fun _ _ -> Ir.Bool true))

let size = Lower_walk.size

(* The records the items so far define: a member that builds one is left
   out until the lane that writes the types defines it. *)
let defines name items =
  List.exists
    (function Ir.Record { name = n; _ } -> n = name | _ -> false)
    items

let calls name (f : Ir.fn) = Lower_walk.calls name f.body

(* The steps of each fold of [parts], on a target whose walk calls [f]: on
   any other the step of a record is [<name>_frame], which answers its
   outputs, of {!Lower_loops_rust}. *)
let fold_steps (target : Target.t) (parts : Parts.t) ~opt =
  match parts.walk with
  | Some _ when not target.fused -> []
  | None -> []
  | Some w ->
      List.concat_map
        (fun f ->
          Option.value ~default:[]
            (opt (Parts.step_of f.Parts.name) (fun () ->
                 C.fold_steps target w.plan f)))
        w.folds

(* The members [built], with each of [callees] where one of them, of the
   steps [folds] or of [readers] calls it; and the steps [folds]. *)
let members ~readers ~callees built folds =
  let fns l = List.filter_map (function Ir.Fn f -> Some f | _ -> None) l in
  let readers = List.filter_map Fun.id built @ folds @ fns readers in
  let read = function
    | Some (f : Ir.fn) when List.exists (calls f.name) readers -> Some f
    | _ -> None
  in
  ( List.map
      (fun f -> Ir.Fn f)
      (List.filter_map Fun.id (List.map read callees @ built)),
    List.map (fun f -> Ir.Fn f) folds )

(* The fewest bytes a record of [codec] takes. *)
let min_size codec =
  Wire.Private.struct_min_size
    (Wire.Private.validator_of_struct (Wire.Private.Gen.to_struct codec))

(* The plan the walk follows and the size of its record, where constant. *)
let walked (parts : Parts.t) =
  match (parts.walk, parts.record) with
  | Some w, _ -> (Some w.plan, w.views.size)
  | None, Some (plan, size) -> (Some plan, Some size)
  | None, None -> (None, None)

(* Whether only its frame refuses a record of [plan] of constant [size]. *)
let frame_only plan ~size =
  Option.is_some size && Option.fold ~none:false ~some:C.frame_only plan

(* Whether the view of the walk holds its end. *)
let views_stop (parts : Parts.t) =
  match parts.walk with
  | Some w -> Records.carries_stop w.views w.views.root
  | None -> false

(* [f ()] where each part [needs] names is held, else [name] left out with
   the reason of the first that is not. *)
let built ~left ~why name needs f =
  match List.find_opt (fun (_, held) -> not held) needs with
  | None -> f ()
  | Some (part, _) ->
      left name (why part);
      None

(* [check'] of the walk's plan, and [check_written'], its checks without
   its actions, which [encode] checks what it wrote with, as [Codec.encode]
   runs no action. *)
let checks target walk_plan ~size ~opt =
  let check' =
    Option.bind walk_plan (fun plan ->
        opt "check'" (fun () -> C.check' target plan ~size))
  in
  let check_written' =
    Option.bind walk_plan (fun (plan : Plan.t) ->
        let plain = Plan.without_acts plan.nodes in
        if plain == plan.nodes then None
        else
          opt "check_written'" (fun () ->
              {
                (C.check' target { plan with nodes = plain } ~size) with
                name = "check_written'";
              }))
  in
  (check', check_written')

(* [refused] of the records of [parts], by the plan of its record, else of
   its walk, and the members [refused] of the modules of the records it
   holds. *)
let refused target (parts : Parts.t) ~min_size ~opt ~size =
  let plan =
    match (parts.record, walked parts) with
    | Some (p, _), _ -> p
    | None, (p, _) -> Option.get p
  in
  let views = Option.map (fun (w : Parts.walk) -> w.views) parts.walk in
  match
    opt "refused" (fun () ->
        C.refused target ~codec:parts.codec ?views plan ~size ~min_size)
  with
  | Some (f, held) -> (Some f, held)
  | None -> (None, [])

(* The members a module checks with and the folds' steps. OCaml's
   [validate] is the loops' own, which find the error of a refused window
   with it: it sits with the steps, after the views, and goes where nothing
   calls it. *)
let placed (target : Target.t) ~validate ~decode ~check folds =
  if target.slices then ([ validate; decode; check ], folds)
  else ([ decode; check ], Option.to_list validate @ folds)

(* The members of [d] that check its records, [readers] the other members of
   the module. [check'], [check_written'] and [refused] are written only
   where a member reads them. A member built from a part Lower does not
   write is left out with the reason of that part, which [why] gives. *)
let items (target : Target.t) (Decl.T d) ~types ~readers ~left ~why =
  let parts = d.parts in
  let walk_plan, size = walked parts in
  let min_size = min_size d.codec in
  let record_plan = Option.map fst parts.record in
  let opt name f = C.lowered ~left:(left name) f in
  let built = built ~left ~why in
  let check', check_written' = checks target walk_plan ~size ~opt in
  let stop = views_stop parts in
  let refused, held = refused target parts ~min_size ~opt ~size in
  let validate =
    built "validate"
      [ ("check'", Option.is_some check'); ("refused", Option.is_some refused) ]
      (fun () ->
        Some (C.validate target (Option.get walk_plan) ~size ~min_size))
  in
  let check =
    built "check"
      [
        ("records", defines "t" types);
        ("refused", Option.is_some refused || frame_only walk_plan ~size);
      ]
      (fun () ->
        Some (C.check target (Option.get walk_plan) ~min_size ~size ~stop))
  in
  (* A record of variable size decodes through its values, which
     {!Lower_records} writes. *)
  let decode =
    if Option.is_none record_plan && Option.is_some parts.walk then None
    else
      built "decode"
        [
          ("record", Option.is_some record_plan);
          ("records", defines "record" types);
          ("refused", Option.is_some refused);
        ]
        (fun () ->
          opt "decode" (fun () ->
              C.decode target (Option.get record_plan) ~size:(Option.get size)))
  in
  let own, steps =
    placed target ~validate ~decode ~check (fold_steps target parts ~opt)
  in
  let members, steps =
    members ~readers ~callees:[ check'; check_written'; refused ] own steps
  in
  (members, steps, held)

(* [types] with each function of [held] at the end of the module it names. *)
let with_held held types =
  List.map
    (function
      | Ir.Sub (m, l) ->
          Ir.Sub
            ( m,
              l
              @ List.filter_map
                  (fun (n, f) -> if n = m then Some (Ir.Fn f) else None)
                  held )
      | i -> i)
    types

(* The names of the functions of [items], a submodule's by its path. *)
let fns_named items =
  let fns = function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> [] in
  let names prefix l =
    List.concat_map
      (fun i -> List.map (fun (f : Ir.fn) -> prefix ^ f.name) (fns i))
      l
  in
  names "" items
  @ List.concat_map
      (function Ir.Sub (s, l) -> names (s ^ ".") l | _ -> [])
      items

(* [m] without the functions that call one it does not hold, and each of
   those with the first callee it lacks. *)
let close (m : Ir.modl) =
  let fns = function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> [] in
  let rec go dropped items =
    let held = fns_named items in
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

(* [items] without the functions no member calls and no interface states,
   a submodule's by its path or from inside it: an [end_at] no accessor
   places a record with, which would be an unused value. *)
let rec live items =
  let fns = function Ir.Fn f -> [ f ] | Rec fs -> fs | _ -> [] in
  let calls prefix l =
    List.concat_map
      (fun i ->
        List.concat_map
          (fun (f : Ir.fn) ->
            List.concat_map
              (fun n -> [ n; prefix ^ n ])
              (Lower_walk.callees f.body))
          (fns i))
      l
  in
  let called =
    calls "" items
    @ List.concat_map
        (function Ir.Sub (s, l) -> calls (s ^ ".") l | _ -> [])
        items
  in
  let keep prefix = function
    | Ir.Fn { doc = None; name; _ } -> List.mem (prefix ^ name) called
    | _ -> true
  in
  let pruned =
    List.filter_map
      (function
        | Ir.Sub (s, l) -> Some (Ir.Sub (s, List.filter (keep (s ^ ".")) l))
        | i -> if keep "" i then Some i else None)
      items
  in
  let count l =
    List.length l
    + List.fold_left
        (fun n -> function Ir.Sub (_, l) -> n + List.length l | _ -> n)
        0 l
  in
  if count pruned = count items then items else live pruned

(* {1 Conversions}

   A function takes its positions as [int] and a load answers one, which a
   walk widens where it holds values as [int64] or [int64_u]. A constant
   widened or narrowed is the constant, an [int] widened and narrowed back
   is the [int], and a signed comparison of [int]s widened, or of one and a
   constant, compares the [int]s: sign extension keeps their order. The
   tree says each once, so every printer writes the shorter code. The
   fold's walks keep their comparisons as they hold them: compared as
   [int]s, the OxCaml fold of the stack counts 0.3 more instructions a
   packet. *)

(* A constant every rep holds alike, where an [int] has 31 bits too. *)
let small n =
  Int64.compare n (-0x4000_0000L) >= 0 && Int64.compare n 0x4000_0000L < 0

(* [e], held as [r], as the [int] it widens, where it is one. *)
let widened (r : Ir.rep) : Ir.t -> Ir.t option = function
  | Conv { from = Int; into; e; _ } when into = r -> Some e
  | Int (_, n) when small n -> Some (Ir.Int (Int, n))
  | _ -> None

let rec narrow ~cmp (e : Ir.t) : Ir.t =
  match Ir.map (narrow ~cmp) e with
  | Conv { into; sign; e = Int (_, n); _ }
    when small n && (sign = Signed || Int64.compare n 0L >= 0) ->
      Int (into, n)
  | Conv
      {
        from = (I64 | U64) as w;
        into = Int;
        e = Conv { from = Int; into; e; _ };
        _;
      }
    when into = w ->
      e
  | Cmp (((I64 | U64) as r), Signed, c, a, b) as e when cmp -> (
      match (a, b, widened r a, widened r b) with
      | Int _, Int _, _, _ -> e
      | _, _, Some x, Some y -> Cmp (Int, Signed, c, x, y)
      | _ -> e)
  | e -> e

let narrow_fn ~cmp (f : Ir.fn) =
  let req : Ir.req -> Ir.req = function
    | Is (x, e) -> Is (x, narrow ~cmp e)
    | Decreases (x, e) -> Decreases (x, narrow ~cmp e)
    | Ensures (lo, hi) -> Ensures (narrow ~cmp lo, narrow ~cmp hi)
    | r -> r
  in
  { f with body = narrow ~cmp f.body; requires = List.map req f.requires }

let rec narrow_item ~cmp : Ir.item -> Ir.item = function
  | Fn f -> Fn (narrow_fn ~cmp f)
  | Rec fs -> Rec (List.map (narrow_fn ~cmp) fs)
  | Sub (m, l) -> Sub (m, List.map (narrow_item ~cmp) l)
  | i -> i

let doc target (Decl.T d) =
  let walk = Option.map (fun (w : Parts.walk) -> w.plan) d.parts.walk in
  let record =
    match (d.parts.record, walk) with
    | Some (p, _), _ -> p.record
    | None, Some w -> w.record
    | None, None -> d.parts.codec
  in
  let maps =
    List.map
      (fun (m : Decl.map) -> (m.path, m.typ))
      (Option.value ~default:[] d.maps)
  in
  Doc.modl target ~codec:d.parts.codec ~record ~maps ~walk d.parts.record

(* One concatenation, in this order: the types, these members, the members of
   the records, the steps of the folds, the loops, the reductions: a fold's
   steps sit with the loops that call them, after the views. Each lane adds
   its own line. The
   records' types and members are left out together where either is not
   lowered. A member whose callee no lane writes, and the members that call
   it, are each left out with the reason, which {!modl} refuses. *)
let lowered target (Decl.T d as decl) =
  let out = ref [] in
  let left name why = out := (name, why) :: !out in
  (* Why a part is not written: a member's reason, or the codec's for a
     part it has not. *)
  let why part =
    match List.assoc_opt part (!out @ d.parts.absent) with
    | Some why -> why
    | None -> part ^ " is not written"
  in
  let types, records =
    match
      C.lowered ~left:(left "records") (fun () ->
          ( Lower_records.types ~left target decl,
            Lower_records.members target decl ))
    with
    | Some (types, members) -> (types, members)
    | None -> ([], [])
  in
  let loops =
    Lower_loops.items ~left target decl
    @ Lower_loops_rust.items ~left target decl
  in
  let reductions = Lower_reduce.items target decl in
  let others = records @ loops @ reductions in
  let checks, steps, held =
    items target decl ~types ~readers:others ~left ~why
  in
  let types = with_held held types in
  let items =
    List.map (narrow_item ~cmp:true) (types @ checks @ records)
    @ List.map (narrow_item ~cmp:false) (steps @ loops @ reductions)
  in
  (* The functions the module keeps are cut; those {!close} leaves out keep
     their walk whole, so that no function cut out of one is left behind. *)
  let kept =
    let m, _ = close { Ir.name = ""; doc = ""; wide = false; items } in
    fns_named m.items
  in
  let items =
    live
      (Lower_walk_cuts.items target ~cut:(fun name -> List.mem name kept) items)
  in
  (* Rust declares an item anywhere, so the module reads in the order of its
     interface; OCaml declares each before its use. *)
  let items =
    if target.rustdoc then Sections.items (Sections.v target items) else items
  in
  let wide =
    (match d.parts.record with Some (p, _) -> p.wide | None -> false)
    || match d.parts.walk with Some w -> w.plan.wide | None -> false
  in
  ( { Ir.name = d.parts.codec; doc = doc target decl; wide; items },
    List.rev !out )

let modl target (Decl.T d as decl) =
  let tree, left = lowered target decl in
  match left @ snd (close tree) with
  | [] -> tree
  | (member, why) :: _ ->
      Fmt.kstr
        (Parts.refuse ~by:"Wire_gen" ~codec:d.parts.codec)
        "%s is not written: %s" member why
