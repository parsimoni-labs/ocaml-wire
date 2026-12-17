(** Fuzz tests for parameterised descriptions: [View.check] on the registry
    codecs that bind an env. *)

open Fuzz_gen

let env_registry () = List.filter (fun (_, p) -> binds_env p) registry

let suite =
  if afl_mode () then ("param", afl_env_cases "param")
  else
    ( "param",
      List.concat_map
        (fun (name, Pack g) -> view_check_cases name g)
        (env_registry ()) )
