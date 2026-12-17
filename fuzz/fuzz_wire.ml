(** Fuzz tests for the Wire library: the cases {!Fuzz_gen} builds over
    {!Fuzz_gen.registry} and over nested compositions of its codecs. *)

open Fuzz_gen

let registry_tests () =
  List.concat_map (fun (name, Pack g) -> test_cases name g) registry

let nested_tests () =
  nested_cases "nested(d2)" 2
  @ nested_cases "nested(d3)" 3
  @ nested_cases "nested(d4)" 4

(* [View.check] and [Codec.decode] must accept the same bytes, or a caller
   reads fields that were never checked; the differential tests run only
   [Codec.decode]. *)
let check_agrees_tests () =
  check_agrees_cases "check_agrees(d2)" 2
  @ check_agrees_cases "check_agrees(d3)" 3

let entry_point_tests () = entry_point_cases "entry"
let api_tests () = api_cases "api"

let suite =
  if afl_mode () then ("wire", afl_cases "wire")
  else
    ( "wire",
      registry_tests ()
      @ reject_cases "action_abort" action_abort
      @ sized_cases "sized"
      @ span_fault_cases "span_fault"
      @ nested_tests () @ check_agrees_tests () @ entry_point_tests ()
      @ api_tests ()
      @ semantic_invariant_cases "semantic"
      @ construction_guard_cases "construction"
      @ invariant_cases "invariants" )
