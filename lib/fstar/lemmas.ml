(* The combinators of 3D a reading needs and WireGen.Lib does not state,
   which name the 3D parsers at their own kind: only a friend of
   [EverParse3d.Prelude] may, so each reading states them. A byte array of
   [n] bytes is [parse_nlist] of UINT8, which holds exactly when there are
   [n] bytes, and takes them; a region of at most [n] bytes parses its
   contents on its first [n] bytes, and takes them; a struct's precondition
   is a unit, which takes no byte. [Tac.unfold_flat] unfolds
   [parse____UINT8] to [parse_u8], and a pair hands its second parser the
   rest of the bytes as a bare parser, so a byte array is stated at each. *)
let combinators =
  "let nlist_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   EP.parse____UINT8) s in\n\
  \           (Some? r <==> Seq.length s >= U32.v n) /\\\n\
  \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
  \          [SMTPat (LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   EP.parse____UINT8) s)]\n\
  \  = fldata_u8_list (U32.v n) s\n\n\
   let nlist_parse_u8 (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (let r = LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8) s in\n\
  \           (Some? r <==> Seq.length s >= U32.v n) /\\\n\
  \           (match r with Some (_, k) -> k == U32.v n | None -> True))\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ \
   #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];\n\
  \                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) \
   s)]]]\n\
  \  = fldata_u8_list (U32.v n) s\n\n\
   let at_most_eq (n:U32.t) #nz #wk (#k:EP.parser_kind nz wk) #t (p:EP.parser \
   k t) (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most n t)) s ==\n\
  \           (if Seq.length s < U32.v n then None\n\
  \            else match (p <: LP.bare_parser t) (Seq.slice s 0 (U32.v n)) with\n\
  \              | None -> None\n\
  \              | Some (v, c) ->\n\
  \                Some ((v, Seq.slice (Seq.slice s 0 (U32.v n)) c (U32.v n)), \
   U32.v n)))\n\
  \          [SMTPat ((EP.parse_t_at_most n p <: LP.bare_parser (EP.t_at_most \
   n t)) s)]\n\
  \  = if Seq.length s >= U32.v n then\n\
  \      LowParse.Spec.Combinators.nondep_then_eq p EP.parse_all_bytes \
   (Seq.slice s 0 (U32.v n))\n\n\
   let unit_eq (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_unit <: LP.bare_parser unit) s == Some ((), 0))\n\
  \          [SMTPat ((EP.parse_unit <: LP.bare_parser unit) s)]\n\
  \  = ()\n"

(* [all_bytes], which takes every byte left, for a reading that reads it. *)
let all_bytes =
  "\n\
   let all_bytes_eq (s:LP.bytes)\n\
  \  : Lemma ((EP.parse_all_bytes <: LP.bare_parser EP.all_bytes) s == Some \
   (s, Seq.length s))\n\
  \          [SMTPat ((EP.parse_all_bytes <: LP.bare_parser EP.all_bytes) s)]\n\
  \  = ()\n"

(* [all_zeros], every byte left where each is zero, for a reading that
   reads it: by induction on the bytes, as LowParse's list of bytes each
   filtered. *)
let all_zeros =
  "\n\
   let zero_u8 = LowParse.Spec.Combinators.parse_filter \
   LowParse.Spec.Int.parse_u8 EP.is_zero\n\n\
   #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
   let rec zeros_parse (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (LowParse.Spec.List.parse_list zero_u8) \
   s with\n\
  \                    | None -> R.zeros_in s 0 (Seq.length s) == false\n\
  \                    | Some (_, k) -> R.zeros_in s 0 (Seq.length s) == true \
   /\\ k == Seq.length s))\n\
  \          (decreases (Seq.length s))\n\
  \  = LowParse.Spec.List.parse_list_eq zero_u8 s;\n\
  \    if Seq.length s > 0 then begin\n\
  \      LowParse.Spec.Combinators.parse_filter_eq LowParse.Spec.Int.parse_u8 \
   EP.is_zero s;\n\
  \      LowParse.Spec.Int.parse_u8_spec' s;\n\
  \      zeros_parse (Seq.slice s 1 (Seq.length s))\n\
  \    end\n\
   #pop-options\n\n\
   let zeros_eq (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse EP.parse_all_zeros s with\n\
  \                    | None -> R.zeros_in s 0 (Seq.length s) == false\n\
  \                    | Some (_, k) -> R.zeros_in s 0 (Seq.length s) == true \
   /\\ k == Seq.length s))\n\
  \          [SMTPatOr [[SMTPat (LP.parse EP.parse_all_zeros s)];\n\
  \                     [SMTPat ((EP.parse_all_zeros <: LP.bare_parser \
   EP.all_zeros) s)]]]\n\
  \  = zeros_parse s\n"

(* [zeroterm], the bytes up to the first zero, that one included, for a
   reading that reads it: by induction on the bytes, as LowParse's list up
   to a terminator, which [string_prf] names once for Z3. *)
let nul_terminated =
  "\n\
   let string_prf\n\
  \  : LowParse.Spec.ListUpTo.consumes_if_not_cond (EP.cond_string_up_to 0uy)\n\
  \      LowParse.Spec.Int.parse_u8\n\
  \  = fun _ _ _ -> ()\n\n\
   let string_up_to (s:LP.bytes)\n\
  \  : Lemma (LP.parse (EP.parse_string #EverParse3d.Kinds.kind____UINT8 \
   #EP.___UINT8 LowParse.Spec.Int.parse_u8 0uy) s ==\n\
  \           LP.parse (LowParse.Spec.ListUpTo.parse_list_up_to \
   (EP.cond_string_up_to 0uy)\n\
  \             LowParse.Spec.Int.parse_u8 string_prf) s)\n\
  \  = assert (EP.parse_string #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 \
   LowParse.Spec.Int.parse_u8 0uy ==\n\
  \            LP.weaken EverParse3d.Kinds.parse_string_kind\n\
  \              (LowParse.Spec.ListUpTo.parse_list_up_to \
   (EP.cond_string_up_to 0uy)\n\
  \                 LowParse.Spec.Int.parse_u8 string_prf))\n\
  \      by (FStar.Tactics.norm [delta_only [`%EP.parse_string; `%string_prf]];\n\
  \          FStar.Tactics.trefl ())\n\n\
   #push-options \"--fuel 1 --ifuel 2 --z3rlimit 50\"\n\
   let rec string_parse (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s with\n\
  \                    | None -> R.nul_in s 0 (Seq.length s) < 0\n\
  \                    | Some (_, k) -> k == R.nul_in s 0 (Seq.length s)))\n\
  \          (decreases (Seq.length s))\n\
  \  = string_up_to s;\n\
  \    LowParse.Spec.ListUpTo.parse_list_up_to_eq (EP.cond_string_up_to 0uy)\n\
  \      LowParse.Spec.Int.parse_u8 string_prf s;\n\
  \    if Seq.length s > 0 then begin\n\
  \      LowParse.Spec.Int.parse_u8_spec' s;\n\
  \      string_parse (Seq.slice s 1 (Seq.length s));\n\
  \      string_up_to (Seq.slice s 1 (Seq.length s))\n\
  \    end\n\
   #pop-options\n\n\
   let string_eq (s:LP.bytes)\n\
  \  : Lemma (ensures (match LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s with\n\
  \                    | None -> R.nul_in s 0 (Seq.length s) < 0\n\
  \                    | Some (_, k) -> k == R.nul_in s 0 (Seq.length s)))\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy) s)];\n\
  \                     [SMTPat ((EP.parse_string \
   #EverParse3d.Kinds.kind____UINT8 #EP.___UINT8 LowParse.Spec.Int.parse_u8 \
   0uy <: LP.bare_parser (EP.cstring EP.___UINT8 0uy)) s)]]]\n\
  \  = string_parse s\n"

(* The value of a byte array, which a reading of an integer of a computed
   width reads. *)
let byte_values =
  "\n\
   let nlist_u8_value (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n}) \
   (s:LP.bytes)\n\
  \  : Lemma (match LP.parse (EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8) s with\n\
  \           | Some (l, _) -> be (Seq.seq_of_list l) 0 (U32.v n) == be s 0 \
   (U32.v n) /\\\n\
  \                            le (Seq.seq_of_list l) 0 (U32.v n) == le s 0 \
   (U32.v n)\n\
  \           | None -> True)\n\
  \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c #_ \
   #EP.kind____UINT8 LowParse.Spec.Int.parse_u8) s)];\n\
  \                     [SMTPat ((EP.parse_nlist n c #_ #EP.kind____UINT8 \
   LowParse.Spec.Int.parse_u8 <: LP.bare_parser (EP.nlist n FStar.UInt8.t)) \
   s)]]]\n\
  \  = WireGen.Ints.fldata_u8_value (U32.v n) s\n"

(* A list of [n] bytes of the elements of any parser that any [w] bytes
   fill, a struct of words 3D reads with no condition. The lemma names [w],
   which the reading's test of [n] names: Z3 takes [n % w] for the same
   remainder by the parser's size only where that size is [w] itself. *)
let nlist_total w =
  Fmt.str
    "\n\
     let nlist_total_%d (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n})\n\
    \  #wk (#k:EP.parser_kind true wk) #t (p:EP.parser k t) (s:LP.bytes)\n\
    \  : Lemma (requires LowParse.Spec.List.serialize_list_precond k /\\\n\
    \                    k.LP.parser_kind_low == %d /\\\n\
    \                    k.LP.parser_kind_high == Some k.LP.parser_kind_low /\\\n\
    \                    k.LP.parser_kind_metadata == Some \
     LP.ParserKindMetadataTotal)\n\
    \          (ensures (let r = LP.parse (EP.parse_nlist n c p) s in\n\
    \                    (Some? r <==> Seq.length s >= U32.v n /\\ U32.v n %% \
     %d == 0) /\\\n\
    \                    (match r with Some (_, l) -> l == U32.v n | None -> \
     True)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c p) s)];\n\
    \                     [SMTPat ((EP.parse_nlist n c p <: LP.bare_parser \
     (EP.nlist n t)) s)]]]\n\
    \  = fldata_list_total p (U32.v n) s\n"
    w w w

(* A list of [n] bytes of the elements of [w] bytes of any parser of a
   constant size, which holds where each element does, named by [w] as
   [nlist_total] is. *)
let nlist_all w =
  Fmt.str
    "\n\
     let nlist_all_%d (n:U32.t) (c:option nat{EP.memoizes_n_as_const c n})\n\
    \  #wk (#k:EP.parser_kind true wk) #t (p:EP.parser k t) (s:LP.bytes)\n\
    \  : Lemma (requires WireGen.Loop.const_size k /\\ k.LP.parser_kind_low == \
     %d)\n\
    \          (ensures (let r = LP.parse (EP.parse_nlist n c p) s in\n\
    \                    (Some? r <==>\n\
    \                     (U32.v n <= Seq.length s && U32.v n %% %d = 0 &&\n\
    \                      WireGen.Loop.holds 0 (U32.v n) %d ()\n\
    \                        (WireGen.Loop.parsed p s 0 (U32.v n) %d) 0)) /\\\n\
    \                    (match r with Some (_, l) -> l == U32.v n | None -> \
     True)))\n\
    \          [SMTPatOr [[SMTPat (LP.parse (EP.parse_nlist n c p) s)];\n\
    \                     [SMTPat ((EP.parse_nlist n c p <: LP.bare_parser \
     (EP.nlist n t)) s)]]]\n\
    \  = WireGen.Loop.fldata_all p (U32.v n) s\n"
    w w w w w

(* [value] normalised once, here where [friend] shows 3d.exe's definitions:
   [value] itself is the normalisation of the 3D type, done again at each
   use. Its rlimit is for the arithmetic of 3D's types, checked again in
   their normal form. *)
let value_nf =
  "#push-options \"--z3rlimit 50 --fuel 0 --ifuel 0\"\n\
   let value_nf : Type0 =\n\
  \  FStar.Tactics.synth_by_tactic (fun () ->\n\
  \    FStar.Tactics.exact\n\
  \      (FStar.Tactics.norm_term [delta_only [`%value]] (`value)))\n\
   #pop-options\n"
