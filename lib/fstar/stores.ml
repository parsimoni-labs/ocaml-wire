module Ir = Wire_gen.Ir

(* A store of a writer's body, its lets inlined: the tests of the path to
   it, the position of its window in the buffer, its offset there, its
   bytes and the value it writes. *)
type store = {
  path : (Ir.t * bool) list;
  pos : Ir.t;
  at : int;
  width : Ir.width;
  value : Ir.t;
}

let rec inline s (e : Ir.t) : Ir.t =
  match e with
  | Var v -> Option.value ~default:e (List.assoc_opt v.id s)
  | e -> Ir.map (inline s) e

(* The stores of [body], or nothing where one is little-endian, in a loop,
   in a window not bound by a guard of the body, or on a path of its own:
   the proof reads back the stores of one path. *)
let collect (body : Ir.t) =
  let out = ref [] and ok = ref true in
  let wins = Hashtbl.create 7 in
  let rec go s path (e : Ir.t) =
    match e with
    | Let (v, x, b) ->
        go s path x;
        go ((v.id, inline s x) :: s) path b
    | If (c, a, b) ->
        let c = inline s c in
        go s ((c, true) :: path) a;
        go s ((c, false) :: path) b
    | Guard { win; of_; at; fails; ok = k; fail; _ } ->
        let at = inline s at in
        let pos =
          match of_ with
          | Var v -> (
              match Hashtbl.find_opt wins v.id with
              | Some p -> Ir.Op (Int, Add, p, at)
              | None -> at)
          | _ ->
              ok := false;
              at
        in
        Hashtbl.replace wins win.id pos;
        let f = inline s fails in
        go s ((f, true) :: path) fail;
        go s ((f, false) :: path) k
    | Store { win; at; width; endian = Big; value } -> (
        match Hashtbl.find_opt wins win.id with
        | Some pos ->
            out :=
              { path = List.rev path; pos; at; width; value = inline s value }
              :: !out
        | None -> ok := false)
    | Store _ | Mut _ | While _ | Each _ | Join _ -> ok := false
    | e -> List.iter (go s path) (Code.children e)
  in
  go [] [] body;
  match List.rev !out with
  | [] -> None
  | st :: _ as sts when !ok && List.for_all (fun x -> x.path = st.path) sts ->
      Some sts
  | _ -> None

(* A value or'ed into a word: the term the word holds, the value, and the
   bit it starts at. *)
type piece = { term : Ir.t; c : Ir.t; k : int }

(* The pieces of [e] at [rep], the highest first, as the writer builds a
   word: the first shifted to its place and each next one or'ed in. *)
let rec chain (rep : Ir.rep) ~value (e : Ir.t) =
  let one (e : Ir.t) =
    match e with
    | Op (r, Shl, x, Int (_, k)) when r = rep -> (
        match value x with
        | Some c -> Some [ { term = x; c; k = Int64.to_int k } ]
        | None -> None)
    | x -> Option.map (fun c -> [ { term = x; c; k = 0 } ]) (value x)
  in
  match e with
  | Op (r, Or, a, b) when r = rep -> (
      match (chain rep ~value a, one b) with
      | Some l, Some p -> Some (l @ p)
      | _ -> None)
  | e -> one e

(* Each piece below the one before, from [top]. *)
let rec below top = function
  | [] -> true
  | p :: ps -> 0 <= p.k && p.k < top && below p.k ps

let of_int (e : Ir.t) =
  match e with Conv { from = Int; e = c; _ } -> Some c | _ -> None

(* The bitfields of a value of [top] bits the writer packs with [lor] and
   [lsl], as [P.bits] reads them: the call that states them, the facts,
   and the range of each value packed, which the call requires. *)
type bits = { by : string; facts : string list; ranges : string list }

let bits (tm : Ir.t -> string) top (c : Ir.t) =
  match chain Int ~value:Option.some c with
  | Some (p :: (_ :: _ as ps)) when top < 62 && below top (p :: ps) ->
      let call =
        Fmt.str "Pk.word_fields %d %s %d [%s];\n    " top (tm p.term) p.k
          (String.concat "; "
             (List.map (fun q -> Fmt.str "(| %s, %d |)" (tm q.term) q.k) ps))
      in
      let facts, _ =
        List.fold_left
          (fun (acc, top) q ->
            ( Fmt.str "P.bits %s %d %d == %s" (tm c) q.k (top - q.k) (tm q.term)
              :: acc,
              q.k ))
          ([], top) (p :: ps)
      in
      let ranges, _ =
        List.fold_left
          (fun (acc, top) q ->
            ( Fmt.str "0 <= %s /\\ %s < %d" (tm q.term) (tm q.term)
                (1 lsl (top - q.k))
              :: acc,
              q.k ))
          ([], top) (p :: ps)
      in
      Some { by = call; facts = List.rev facts; ranges = List.rev ranges }
  | _ -> None

(* What one store is read back as: each read [(j, m, c)], the [m] bytes at
   [j] of the store holding [c] of [bits] bits, and the calls that prove
   it of the bytes [s] the store leaves at [o]. *)
let reads (tm : Ir.t -> string) v st =
  let n = Code.bytes_of st.width in
  let whole () =
    let c = Option.value ~default:st.value (of_int st.value) in
    Some
      ([ (0, n, c, 8 * n) ], Fmt.str "Pk.be_set_be_whole s o %d %s;\n    " n v)
  in
  let rep = match st.value with Op (r, _, _, _) -> r | _ -> Int in
  (* A word of several values a byte apart, each shifted to its place and
     or'ed in, on [int64] or on [int32]: the bytes of each are its own. *)
  let bits = 8 * n in
  let word p ps =
    let rs, _ =
      List.fold_left
        (fun (acc, top) q ->
          (((bits - top) / 8, (top - q.k) / 8, q.c, top - q.k) :: acc, q.k))
        ([], bits) (p :: ps)
    in
    let rs = List.rev rs in
    (* An [int64] word's lemma takes its pieces as [int64] values, an
       [int32] one's as the [int] values the writer converts. *)
    let piece q = tm (if bits = 32 then q.c else q.term) in
    let call =
      Fmt.str "Pk.word%d_fields %s %d [%s];\n    %s" bits (piece p) p.k
        (String.concat "; "
           (List.map (fun q -> Fmt.str "(%s, %d)" (piece q) q.k) ps))
        (String.concat ""
           (List.map
              (fun (j, m, _, _) ->
                Fmt.str "Pk.be_set_be_field s o %d %s %d %d;\n    " n v j m)
              rs))
    in
    Some (rs, call)
  in
  let bytewise ps = below bits ps && List.for_all (fun q -> q.k mod 8 = 0) ps in
  match (st.width, chain rep ~value:of_int st.value) with
  | (W32 | W64), Some (p :: (_ :: _ as ps)) when bytewise (p :: ps) -> word p ps
  | W64, Some (_ :: _ :: _) -> None
  | _ -> whole ()

type writer = {
  name : string;  (** The writer, as F* names it. *)
  bs : string;
  args : string;
  call : string;
  req : string;  (** What its theorems require. *)
  unfold : string;  (** The writer, quoted. *)
  fits : string;  (** The facts {!Print_fstar.fits} states. *)
  shifted : (Ir.t * bool) list -> string list;
      (** That each value shifted on a path fits shifted. *)
  buf : string;  (** Its buffer. *)
  tm : Ir.t -> string;
  stored : width:Ir.width -> Ir.t -> string;
  put : buf:string -> pos:string -> at:int -> width:Ir.width -> Ir.t -> string;
}

let test w (c, b) = Fmt.str "%s == %b" (w.tm c) b
let conj = function [] -> "True" | l -> String.concat " /\\\n            " l

(* The tests on the path to the stores, which the precondition decides. *)
let path w sts = List.map (test w) (List.hd sts).path

(* What the lemmas of the bytes the writer leaves require: its theorems'
   requirement, the tests on the path to its stores, and that each value
   it shifts fits shifted, which the type of each shift in their
   statements asks. Derived from the precondition in each statement, those
   took 30 to 46 s each on OxCaml IPv4; {!path_lemma} derives them once. *)
let requires w sts subs =
  conj
    ((w.req :: path w sts)
    @ w.shifted (List.hd sts).path
    @ List.concat_map (fun b -> b.ranges) subs)

let at_ pos k = if k = 0 then pos else Fmt.str "(%s + %d)" pos k

(* The lemmas of one store [i]: at any bytes and offset, then for all of
   them, with the store as the pattern, so that the reads of the writer's
   stores need no instance but the store. *)
let store_lemmas w i st (rs, call) subs =
  let calls = String.concat "" (List.map (fun b -> b.by) subs) in
  let n = Code.bytes_of st.width in
  let v = w.stored ~width:st.width st.value in
  let set = Fmt.str "(R.set_be s o %d %s)" n v in
  let ens =
    conj
      (List.map
         (fun (j, m, c, _) ->
           Fmt.str "be %s %s %d == %s" set (at_ "o" j) m (w.tm c))
         rs)
  in
  let req =
    conj
      (List.map (test w) st.path
      @ w.shifted st.path
      @ List.concat_map (fun b -> b.ranges) subs)
  in
  let so = Fmt.str "(s:bytes) (o:nat{o + %d <= Seq.length s})" n in
  Fmt.str
    "let %s_store%d_at %s %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s)\n\
    \  = %s%s%s()\n\n\
     let %s_store%d %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures forall %s. {:pattern %s}\n\
    \            %s)\n\
    \  = FStar.Classical.forall_intro_2\n\
    \      (fun %s -> %s_store%d_at s o %s)\n\n"
    w.name i so w.bs req ens w.fits calls call w.name i w.bs req so set ens so
    w.name i w.args

(* The tests on the path to the writer's stores and the shifts there,
   from its theorems' requirement. *)
let path_lemma w sts subs =
  Fmt.str
    "(* The path of %s to its stores. *)\n\
     let %s_path %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s)\n\
    \  = %s()\n\n"
    w.name w.name w.bs w.req
    (conj
       (path w sts
       @ w.shifted (List.hd sts).path
       @ List.concat_map (fun b -> b.ranges) subs))
    w.fits

(* The bytes the writer leaves are those of its stores, in order. *)
let bytes_lemma w sts subs chain =
  Fmt.str
    "(* The bytes %s leaves. *)\n\
     let %s_bytes %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s == %s)\n\
    \  = assert (%s == %s)\n\
    \      by (T.norm [delta_only [%s]; zeta; iota; primops];\n\
    \          WireGen.Tac.split_writes [%s])\n\n"
    w.name w.name w.bs (requires w sts subs) w.call chain w.call chain w.unfold
    w.unfold

(* Each read of a store [i] through each store after it, which writes
   other bytes: [chains] are the bytes after each store. *)
let apart w sts chains reads =
  let sts = Array.of_list sts and chains = Array.of_list chains in
  let calls = ref [] in
  List.iteri
    (fun i (rs, _) ->
      List.iter
        (fun (j, m, _, _) ->
          for k = i + 1 to Array.length sts - 1 do
            let sk = sts.(k) in
            calls :=
              Fmt.str "R.be_set_be_apart %s %s %d %s %s %d;\n    "
                chains.(k - 1)
                (at_ (w.tm sk.pos) sk.at)
                (Code.bytes_of sk.width)
                (w.stored ~width:sk.width sk.value)
                (at_ (w.tm sts.(i).pos) (sts.(i).at + j))
                m
              :: !calls
          done)
        rs)
    reads;
  String.concat "" (List.rev !calls)

(* The lemma of the bytes the writer leaves: each read [back] of its
   [sts], those of [chain] first, through the stores after each ([apart]),
   and the bitfields [subs] states. *)
let stored_lemma w sts chain apart back subs =
  Fmt.str
    "(* What %s stores, read back. *)\n\
     let %s_stored %s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s)\n\
    \  = %s%s%s_bytes %s;\n\
    \    %sassert (%s)\n\
    \      by (WireGen.Tac.split_stores [])\n\n"
    w.name w.name w.bs (requires w sts subs)
    (conj (back w.call @ List.concat_map (fun b -> b.facts) subs))
    (String.concat "" (List.map (fun b -> b.by) subs))
    (String.concat ""
       (List.mapi
          (fun i _ -> Fmt.str "%s_store%d %s;\n    " w.name i w.args)
          sts))
    w.name w.args apart
    (conj (back chain))

(* The bytes after each store of [sts], from the writer's buffer. *)
let chains w sts =
  List.rev
    (List.fold_left
       (fun acc st ->
         let buf = match acc with [] -> w.buf | b :: _ -> b in
         w.put ~buf ~pos:(w.tm st.pos) ~at:st.at ~width:st.width st.value :: acc)
       [] sts)

(* Each read of [sts] in the bytes [b]: its [reads]' values. *)
let back w sts reads b =
  List.concat
    (List.map2
       (fun st (rs, _) ->
         List.map
           (fun (j, m, c, _) ->
             Fmt.str "be %s %s %d == %s" b
               (at_ (w.tm st.pos) (st.at + j))
               m (w.tm c))
           rs)
       sts reads)

(* The lemmas that read back what a writer stores, once per store, and the
   call its theorem makes: the bytes of each value of each word it stores,
   and the bitfields of each value it packs, as its reading reads them.
   Nothing where it stores a word of values whose bytes are not its own:
   the split reads those back in the context of the walk, as before. *)
let lemmas w body =
  let ( let* ) = Option.bind in
  let* sts = collect body in
  let* reads =
    List.fold_right
      (fun st acc ->
        let* acc = acc in
        let* r = reads w.tm (w.stored ~width:st.width st.value) st in
        Some (r :: acc))
      sts (Some [])
  in
  if not (List.exists (function _ :: _ :: _, _ -> true | _ -> false) reads)
  then None
  else
    let subs =
      List.concat_map
        (fun (rs, _) ->
          List.filter_map (fun (_, _, c, top) -> bits w.tm top c) rs)
        reads
    in
    let stores =
      String.concat ""
        (List.mapi
           (fun i (st, r) -> store_lemmas w i st r subs)
           (List.combine sts reads))
    in
    let chains = chains w sts in
    let chain = List.nth chains (List.length chains - 1) in
    (* No fuel: [be] unrolled on every read of a word took Z3 past
       rlimit 100 to type a read's offset. *)
    Some
      ( "#push-options \"--fuel 0 --ifuel 0\"\n" ^ stores ^ path_lemma w sts subs
        ^ bytes_lemma w sts subs chain
        ^ stored_lemma w sts chain (apart w sts chains reads) (back w sts reads)
            subs
        ^ "#pop-options\n\n",
        Fmt.str "%s_path %s;\n    %s_stored %s;\n    " w.name w.args w.name
          w.args )
