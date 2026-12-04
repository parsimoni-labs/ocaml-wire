open Wire.Private
module T = Types
open Wire_gen.Plan
module Iset = Set.Make (Int)

(* Whether a subtree of [tree] is reached more than once, and a case; and
   how many leaves are written, a shared case once. *)
let reach tree =
  let rec leaves t =
    match t.node with
    | Leaf None -> 1
    | Leaf (Some _) -> 0
    | Branch (_, a, b) -> leaves a + leaves b
  in
  let rec cases acc t =
    match t.node with
    | Leaf None -> acc
    | Leaf (Some i) -> Iset.add i acc
    | Branch (_, a, b) -> cases (cases acc a) b
  in
  let shared, case_shared = shared tree in
  (shared, case_shared, leaves tree + Iset.cardinal (cases Iset.empty tree))

(* The conditions a path through [tree] opens, a shared subtree as one
   call. *)
let rec tree_depth shared t =
  match t.node with
  | Leaf _ -> 0
  | Branch (_, a, b) ->
      let sub t = if shared t then 0 else tree_depth shared t in
      1 + max (sub a) (sub b)

(* Whether some path through [tree] runs no case. *)
let rec runs_none t =
  match t.node with
  | Leaf None -> true
  | Leaf (Some _) -> false
  | Branch (_, a, b) -> runs_none a || runs_none b

(* The size of the span every case of [gates] starts with, when a case
   always runs: its bound is then checked once before the dispatch. *)
let hoisted gates tree =
  let first (_, _, _, body) =
    match body with
    | (Region (size, _, _) | Span size) :: _ -> Some size
    | _ -> None
  in
  match List.map first gates with
  | Some size :: rest
    when List.for_all (( = ) (Some (key size))) (List.map (Option.map key) rest)
         && not (runs_none tree) ->
      Some size
  | _ -> None

(* [tree] as a decision. *)
let rec choice t =
  match t.node with
  | Leaf i -> Decision.Run i
  | Branch (atom, yes, no) -> Decision.If (atom, choice yes, choice no)
