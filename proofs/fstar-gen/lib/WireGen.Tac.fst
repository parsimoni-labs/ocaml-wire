module WireGen.Tac

(* Written once: unfold a 3d.exe parser denotation (as_parser of the typ
   3d.exe wrote) to the LowParse combinators it denotes, then hand the goal
   to Z3 with the equations of WireGen.Lib and WireGen.Lib3d. *)

module T = FStar.Tactics
open FStar.List.Tot

(* The combinators that only retype a LowParse parser at a 3D kind stay
   folded (parse_nlist, parse_t_exact, parse_t_at_most): unfolded, Z3 would
   lose the kind their type gives the parser. Each reading states them. *)
let interp : list string = [
  `%EverParse3d.Interpreter.as_parser;
  `%EverParse3d.Interpreter.dtyp_as_parser;
  `%EverParse3d.Interpreter.itype_as_parser;
  `%EverParse3d.Interpreter.coerce;
  `%EverParse3d.Interpreter.as_type;
  `%EverParse3d.Interpreter.dtyp_as_type;
  `%EverParse3d.Interpreter.itype_as_type;
  `%EverParse3d.Interpreter.parser_kind_of_itype;
  `%EverParse3d.Interpreter.parser_kind_nz_of_itype;
  `%EverParse3d.Interpreter.parser_weak_kind_of_itype;
  `%EverParse3d.Interpreter.allow_reader_of_itype;
  `%EverParse3d.Interpreter.mk_dtyp_app;
  `%EverParse3d.Interpreter.parser_of_binding;
  `%EverParse3d.Interpreter.type_of_binding;
  `%FStar.Pervasives.coerce_eq;
  `%EverParse3d.Prelude.parse_pair;
  `%EverParse3d.Prelude.parse_filter;
  `%EverParse3d.Prelude.parse_dep_pair;
  `%EverParse3d.Prelude.parse_weaken_left;
  `%EverParse3d.Prelude.parse_weaken_right;
  `%EverParse3d.Prelude.parse_ite;
  `%EverParse3d.Prelude.parse____UINT8;
  `%EverParse3d.Prelude.parse____UINT8BE;
  `%EverParse3d.Prelude.parse____UINT16BE;
  `%EverParse3d.Prelude.parse____UINT32BE;
  `%EverParse3d.Prelude.parse____UINT64BE;
  `%EverParse3d.Prelude.parse____UINT16;
  `%EverParse3d.Prelude.parse____UINT32;
  `%EverParse3d.Prelude.parse____UINT64;
]

(* For a Flat lemma: the 3D parser against the field-by-field reading.
   [ns] are the codec's modules: the one 3d.exe wrote, whose definitions
   denote each type of the codec's 3D, and its reading. The interpreter is
   unfolded in full (zeta_full): a casetype's cases are under a test of a
   value the bytes give, which zeta leaves folded. *)
let unfold_flat (ns:list string) : T.Tac unit =
  T.norm [delta_only interp; delta_namespace ns; zeta_full; iota; primops];
  T.smt ()

(* A query of one path of a walk whose values are [int64]: no fuel, since
   the walk and the reading are unfolded already, and linear arithmetic,
   since its values are bytes and bits at constant offsets. *)
let smt_path () : T.Tac unit =
  T.set_options "--fuel 0 --ifuel 0 --z3smtopt '(set-option :smt.arith.nl false)'";
  T.smt ()

(* [f x == g y] from [f == g] and [x == y]. *)
let congr (#a:Type0) (#b:Type) (f g:a -> b) (x y:a)
    (_:squash (f == g)) (_:squash (x == y))
  : Lemma (f x == g y)
  = ()

(* Whether [l] and [r] apply one function to as many arguments, at least
   one. *)
let same_head (l r:T.term) : T.Tac bool =
  let hl, al = T.collect_app l in
  let hr, ar = T.collect_app r in
  Cons? al && length al = length ar && T.term_eq hl hr

(* Whether [l] and [r] are values of one constructor of an option or a
   tuple, which are equal exactly when their fields are. *)
let same_constructor (l r:T.term) : T.Tac bool =
  same_head l r &&
  (match T.inspect (fst (T.collect_app l)) with
   | T.Tv_FVar fv | T.Tv_UInst fv _ ->
       let n = T.implode_qn (T.inspect_fv fv) in
       let tuple = "FStar.Pervasives.Native.Mktuple" in
       let k = FStar.String.length tuple in
       if n = `%Some then true
       else if FStar.String.length n <= k then false
       else FStar.String.sub n 0 k = tuple
   | _ -> false)

(* An equation of two applications of one function, one query per pair of
   arguments that differ, an argument a tuple or an option split again
   field by field; a goal of another shape goes to Z3 whole. *)
let rec congruence () : T.Tac unit =
  match T.cur_formula () with
  | T.Comp (T.Eq _) l r ->
      if T.term_eq l r then T.trefl ()
      else if same_head l r then begin
        T.apply_lemma (`congr);
        T.iseq [ congruence; argument ]
      end
      else smt_path ()
  | _ -> smt_path ()

and argument () : T.Tac unit =
  match T.cur_formula () with
  | T.Comp (T.Eq _) l r ->
      if T.term_eq l r then T.trefl ()
      else if same_constructor l r then congruence ()
      else smt_path ()
  | _ -> smt_path ()

(* A test of type [bool] inside the arguments of an application, outside
   any binder, so that its value can be rewritten where it stands. *)
let rec inner_test (t:T.term) : T.Tac (option T.term) =
  match T.inspect t with
  | T.Tv_Match c _ _ ->
      if T.term_eq (T.tc (T.cur_env ()) c) (`bool) then Some c else None
  | T.Tv_App h (a, _) -> (
      match inner_test a with
      | Some c -> Some c
      | None -> inner_test h)
  | T.Tv_AscribedT e _ _ _ | T.Tv_AscribedC e _ _ _ -> inner_test e
  | _ -> None

(* The walk's tests and the reading's, each split into its two branches down
   to the answers, the test rewritten to its value in each, so that a query
   holds one path through both, not the whole walk. Where the two answer alike, each
   output is a query of its own; where they do not, Z3 refutes the path. No
   query holds all the outputs of a record at once, which Z3 proves only by
   the luck of its search when the record has many (IPv4's thirteen). The
   reading is unfolded again on each branch: the normaliser leaves it folded
   under the test of the window's bounds. *)
let rec split (nested:bool) (names:list string) : T.Tac unit =
  match T.cur_formula () with
  | T.Comp (T.Eq _) l r -> (
      match (T.inspect l, T.inspect r) with
      | T.Tv_Match c _ _, _ | _, T.Tv_Match c _ _ -> (
          (* A match on a value a walk answers, as a decoder's [Ok] or
             [Error], is split at the first test inside that value. *)
          let c =
            if T.term_eq (T.tc (T.cur_env ()) c) (`bool) then Some c
            else inner_test c
          in
          match c with
          | Some c ->
              T.cases_bool c;
              T.iseq [ path nested names; path nested names ]
          | None -> congruence ())
      | _ -> (
          match (if nested then inner_test l else None) with
          | Some c ->
              T.cases_bool c;
              T.iseq [ path nested names; path nested names ]
          | None -> congruence ()))
  | _ -> smt_path ()

and path (nested:bool) (names:list string) () : T.Tac unit =
  T.or_else
    (fun () -> let h = T.implies_intro () in T.grewrite_eq h)
    T.idtac;
  T.norm [delta_only names; zeta; iota; primops];
  split nested names

let split_paths (names:list string) : T.Tac unit = split false names

(* As [split_paths], also on a test inside the arguments of an application:
   a writer's test of the value it takes, under the buffer it writes, which
   its precondition decides. *)
let split_writes (names:list string) : T.Tac unit = split true names

(* Each read of a conjunction its own goal, split as [split_writes]. *)
let rec reads (names:list string) () : T.Tac unit =
  match T.cur_formula () with
  | T.And _ _ -> T.split (); T.iseq [ reads names; reads names ]
  | _ -> split true names

(* For the bytes a writer leaves, each read back: [names] unfolded and
   each read a goal of its own, split through its tests. *)
let split_stores (names:list string) : T.Tac unit =
  T.norm [delta_only names; zeta; iota; primops];
  reads names ()

(* For a proof of a walk, whose values are [int64] or [int64_u] (the step
   walk, on OCaml or OxCaml, the walks of a frame), against the Flat reading:
   with the rules of WireGen.OCaml at the emitter's literals and of its
   masks, and each path split through the reading. *)
let unfold_step (names:list string) : T.Tac unit =
  ignore (T.pose_lemma (`WireGen.Tables.tables64 ()));
  T.norm [delta_only names; zeta; iota; primops];
  split_paths names

(* As [unfold_step], with [k], which the theorem requires, rewritten to
   [true] first: a frame's theorem requires that its loop knows the frame,
   and the split would otherwise also take the path where it does not, each
   of whose leaves Z3 refutes from that hypothesis only after a search of
   the whole context (one of IPv4's OxCaml frame: past rlimit 200, 78 s). *)
let unfold_step_known (k:T.term) (names:list string) : T.Tac unit =
  T.grewrite k (`true);
  T.iseq [ (fun () -> unfold_step names); (fun () -> T.smt ()) ]
