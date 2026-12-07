module Ir = Wire_gen.Ir

(* A store of a writer's body, its lets inlined: the tests of the path to
   it, the position of its window in the buffer, its offset there, its
   bytes, their order and the value it writes. *)
type store = {
  path : (Ir.t * bool) list;
  pos : Ir.t;
  at : int;
  width : Ir.width;
  endian : Ir.endian;
  value : Ir.t;
}

(* The order [R.set_be] or [R.set_le] writes the bytes of [st] in: a byte
   is stored as [R.set_be]. *)
let order st : Ir.endian = match st.width with W8 -> Big | _ -> st.endian
let set_fn st = match order st with Big -> "R.set_be" | Little -> "R.set_le"

(* How a reading reads [m] bytes of a store in [order]: a byte as [be]. *)
let read_fn (order : Ir.endian) m =
  match order with Little when m > 1 -> "le" | _ -> "be"

let rec inline s (e : Ir.t) : Ir.t =
  match e with
  | Var v -> Option.value ~default:e (List.assoc_opt v.id s)
  | e -> Ir.map (inline s) e

(* The stores of [body], or nothing where one is in a loop, in a window
   not bound by a guard of the body, or on a path of its own: the proof
   reads back the stores of one path. *)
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
    | Store { win; at; width; endian; value } -> (
        match Hashtbl.find_opt wins win.id with
        | Some pos ->
            out :=
              {
                path = List.rev path;
                pos;
                at;
                width;
                endian;
                value = inline s value;
              }
              :: !out
        | None -> ok := false)
    | Mut _ | While _ | Each _ | Join _ -> ok := false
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

(* Each piece above the one before, below [top]: as a little-endian
   writer or's them, from the lowest. *)
let above top ps = below top (List.rev ps)

let of_int (e : Ir.t) =
  match e with Conv { from = Int; e = c; _ } -> Some c | _ -> None

(* The bitfields of a value of [top] bits the writer packs with [lor] and
   [lsl], as [P.bits] reads them: the call that states them, the facts,
   and the range of each value packed, which the call requires. *)
type bits = { by : string; facts : string list; ranges : string list }

let bits_of (tm : Ir.t -> string) top (c : Ir.t) =
  match chain Int ~value:Option.some c with
  | Some (p :: ps) when top < 62 && below top (p :: ps) && (ps <> [] || p.k > 0)
    ->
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

(* The pieces of [e] at [rep] in any grouping of its [Or]s, left to right,
   the tree [WireGen.Pack.eval] reads as [e], and the groups the writer
   makes: the bit at which its outer [Or]s split their pieces, as long as
   they split them on a byte boundary. *)
let rec tree (tm : Ir.t -> string) (rep : Ir.rep) (e : Ir.t) =
  let leaf x k =
    Option.map
      (fun c ->
        (Fmt.str "(Pk.Leaf (%s, %d))" (tm x) k, [ { term = x; c; k } ], []))
      (of_int x)
  in
  match e with
  | Op (r, Or, a, b) when r = rep -> (
      match (tree tm rep a, tree tm rep b) with
      | Some (ta, pa, ca), Some (tb, pb, cb) ->
          let at = (List.nth pa (List.length pa - 1)).k in
          let cuts = if at mod 8 = 0 then (at :: ca) @ cb else [] in
          Some (Fmt.str "(Pk.Node %s %s)" ta tb, pa @ pb, cuts)
      | _ -> None)
  | Op (r, Shl, x, Int (_, k)) when r = rep -> leaf x (Int64.to_int k)
  | x -> leaf x 0

(* The spans of a word of [bits] bits, each [(lo, w)]: the whole word and
   each group between the [cuts] of the writer. *)
let spans bits cuts =
  let bounds = List.sort_uniq compare (0 :: bits :: cuts) in
  let rec pairs = function
    | a :: (b :: _ as t) -> (a, b - a) :: pairs t
    | _ -> []
  in
  let fine = pairs bounds in
  (if List.length fine > 1 then [ (0, bits) ] else []) @ List.rev fine

(* Each piece of a word of [bits] bits with its width: up to the one above. *)
let widths bits ps =
  List.rev
    (snd
       (List.fold_left
          (fun (top, acc) q -> (q.k, (q, top - q.k) :: acc))
          (bits, []) ps))

(* The calls that state the bits of each piece of [ws] in each of [spans]
   of the word [x], stored as [v]. *)
let bits_calls ~bits x v spans ws =
  (* The bits [R.set_be] keeps of a value it stores modulo their range are
     the value's. *)
  let wrapped = v <> x && v <> "(" ^ x ^ ")" in
  let field_mod lo w =
    if wrapped then [ Fmt.str "R.field_mod %s %d %d %d;\n    " x bits lo w ]
    else []
  in
  List.sort_uniq compare
    (List.concat_map
       (fun (lo, w) ->
         field_mod lo w
         @ List.concat_map
             (fun (q, qw) ->
               if lo <= q.k && q.k + qw <= lo + w then
                 Fmt.str "Pk.bits_field %s %d %d %d %d;\n    " x lo w (q.k - lo)
                   qw
                 :: field_mod q.k qw
               else [])
             ws)
       spans)

(* The [m] bytes at [j] of a store of [n] bytes of [v], read back. *)
let set_be_field ~n v (j, m) =
  Fmt.str "Pk.be_set_be_field s o %d %s %d %d;\n    " n v j m

let set_le_field ~n v (j, m) =
  Fmt.str "Pk.le_set_le_field s o %d %s %d %d;\n    " n v j m

(* Each read [(j, m, c, top)] with its value printed, and the bitfields
   of each value the writer packs with [lor]. *)
let packed tm rs =
  let subs = List.filter_map (fun (_, _, c, top) -> bits_of tm top c) rs in
  (List.map (fun (j, m, c, _) -> (j, m, tm c)) rs, subs)

(* A word of several values a byte apart, each shifted to its place and
   or'ed in, an [int64] of 8 bytes or an [int32] of 4: the bytes of each
   are its own. An [int64] stored in 4 bytes is a tree ({!read_fields}). *)
let read_word tm ~n ~set_be p ps =
  let bits = 8 * n in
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
      (String.concat "" (List.map (fun (j, m, _, _) -> set_be (j, m)) rs))
  in
  let rs, subs = packed tm rs in
  Some (rs, call, subs)

(* A word of [int] values a byte apart, each converted to an [int32],
   shifted to its place and or'ed in from the lowest, as a little-endian
   writer packs one: the bytes of each are its own, from the byte of its
   bit up to that of the next. *)
let read_word_le tm ~n ~set p ps =
  let bits = 8 * n in
  let rec go = function
    | [] -> []
    | q :: t ->
        let up = match t with [] -> bits | r :: _ -> r.k in
        (q.k / 8, (up - q.k) / 8, q.c, up - q.k) :: go t
  in
  let rs = go (p :: ps) in
  let call =
    Fmt.str "Pk.word32_fields_le %s %d [%s];\n    %s" (tm p.c) p.k
      (String.concat "; "
         (List.map (fun q -> Fmt.str "(%s, %d)" (tm q.c) q.k) ps))
      (String.concat "" (List.map (fun (j, m, _, _) -> set (j, m)) rs))
  in
  let rs, subs = packed tm rs in
  Some (rs, call, subs)

(* A word of [int64] values in any grouping and at any bit, as the OxCaml
   writer packs one: read as the fields of its byte spans, each value as
   the bits of its span. *)
let read_fields tm v st ~n ~set_be (text, ps, cuts) =
  let bits = 8 * n in
  let ws = widths bits ps in
  let spans = spans bits cuts in
  (* A span one value fills is read as the value. *)
  let value (lo, w) =
    match List.find_opt (fun (q, qw) -> q.k = lo && qw = w) ws with
    | Some (q, _) -> tm q.c
    | None -> Fmt.str "(R.field %s %d %d)" v lo w
  in
  let rs =
    List.map (fun (lo, w) -> ((bits - lo - w) / 8, w / 8, value (lo, w))) spans
  in
  let by =
    Fmt.str "Pk.tree_fields %d %s;\n    %s" bits text
      (String.concat "" (bits_calls ~bits (tm st.value) v spans ws))
  in
  let facts =
    List.concat_map
      (fun (lo, w) ->
        List.filter_map
          (fun (q, qw) ->
            if lo <= q.k && q.k + qw <= lo + w then
              Fmt.kstr Option.some "P.bits (R.field %s %d %d) %d %d == %s" v lo
                w (q.k - lo) qw (tm q.c)
            else None)
          ws)
      spans
  in
  let ranges =
    List.map
      (fun (q, qw) ->
        Fmt.str "0 <= %s /\\ %s < %d" (tm q.c) (tm q.c) (1 lsl qw))
      ws
  in
  Some
    ( rs,
      String.concat "" (List.map (fun (j, m, _) -> set_be (j, m)) rs),
      [ { by; facts; ranges } ] )

(* The bytes of a word of [bits] bits a little-endian writer packs from
   the pieces [ps], the lowest first: from the byte of each piece's bit up
   to that of the next. Each piece with its width up to the next piece, up
   to the end of its bytes, and its bytes. *)
let le_spans bits ps =
  let floors = List.sort_uniq compare (List.map (fun q -> 8 * (q.k / 8)) ps) in
  let rec pairs = function
    | a :: (b :: _ as t) -> (a, b - a) :: pairs t
    | _ -> []
  in
  let spans = pairs (floors @ [ bits ]) in
  let span q = List.find (fun (lo, w) -> lo <= q.k && q.k < lo + w) spans in
  let rec widths = function
    | [] -> []
    | q :: t ->
        let up = match t with [] -> bits | r :: _ -> r.k in
        let lo, w = span q in
        (q, up - q.k, min up (lo + w) - q.k, (lo, w)) :: widths t
  in
  (spans, widths ps)

(* Each span of [le_spans] and each width up to the next piece is one a
   [P.int] holds, whatever the width of the word: as of two 32-bit values
   in one 64-bit store. *)
let le_narrow bits ps =
  let spans, ws = le_spans bits ps in
  List.for_all (fun (_, w) -> w <= 62) spans
  && List.for_all (fun (_, full, _, _) -> full <= 62) ws

(* The calls that state each piece of [ws] as the bits of its bytes of the
   word [x], stored as [v]: below its width up to the next piece, the
   value is the field of its bytes'. *)
let le_calls tm ~bits x v ws =
  let wrapped = v <> x && v <> "(" ^ x ^ ")" in
  let field_mod lo w =
    if wrapped then [ Fmt.str "R.field_mod %s %d %d %d;\n    " x bits lo w ]
    else []
  in
  List.sort_uniq compare
    (List.concat_map
       (fun (q, full, qw, (lo, w)) ->
         (if qw < full then
            [
              Fmt.str "Pk.field_narrow %s %d %d %d %s;\n    " x q.k full qw
                (tm q.c);
            ]
          else [])
         @ Fmt.str "Pk.bits_field %s %d %d %d %d;\n    " x lo w (q.k - lo) qw
           :: field_mod lo w
         @ field_mod q.k qw)
       ws)

(* A word of [int64] values in any grouping, or'ed from the lowest, as the
   OxCaml writer of a little-endian store packs one: read as the fields of
   its bytes ({!le_spans}), each value as the bits of its bytes. *)
let read_fields_le tm v st ~n (text, ps) =
  let bits = 8 * n in
  let spans, ws = le_spans bits ps in
  let by =
    Fmt.str "Pk.tree_fields_le %d %s;\n    %s" bits text
      (String.concat "" (le_calls tm ~bits (tm st.value) v ws))
  in
  let facts =
    List.map
      (fun (q, _, qw, (lo, w)) ->
        Fmt.str "P.bits (R.field %s %d %d) %d %d == %s" v lo w (q.k - lo) qw
          (tm q.c))
      ws
  in
  let ranges =
    List.map
      (fun (q, _, qw, _) ->
        Fmt.str "0 <= %s /\\ %s < %d" (tm q.c) (tm q.c) (1 lsl qw))
      ws
  in
  let rs =
    List.map
      (fun (lo, w) -> (lo / 8, w / 8, Fmt.str "(R.field %s %d %d)" v lo w))
      spans
  in
  Some
    ( rs,
      String.concat "" (List.map (fun (j, m, _) -> set_le_field ~n v (j, m)) rs),
      [ { by; facts; ranges } ] )

(* What one store is read back as: each read [(j, m, x)], the [m] bytes at
   [j] of the store holding [x], the calls that prove it of the bytes [s]
   the store leaves at [o], and the bitfields of the values read. *)
let reads (tm : Ir.t -> string) v st =
  let n = Code.bytes_of st.width in
  let bits = 8 * n in
  let set_be = set_be_field ~n v in
  let whole () =
    let c = Option.value ~default:st.value (of_int st.value) in
    let rs, subs = packed tm [ (0, n, c, bits) ] in
    let by =
      match order st with
      | Big -> Fmt.str "Pk.be_set_be_whole s o %d %s;\n    " n v
      | Little -> Fmt.str "R.le_set_le s o %d %s;\n    " n v
    in
    Some (rs, by, subs)
  in
  let rep = match st.value with Op (r, _, _, _) -> r | _ -> Int in
  let bytes ps = List.for_all (fun q -> q.k mod 8 = 0) ps in
  match (order st, st.width, chain rep ~value:of_int st.value) with
  | Big, ((W32 | W64) as w), Some (p :: (_ :: _ as ps))
    when (w = W64 || rep = I32) && below bits (p :: ps) && bytes (p :: ps) ->
      read_word tm ~n ~set_be p ps
  | Little, W32, Some (p :: (_ :: _ as ps))
    when rep = I32 && above bits (p :: ps) && bytes (p :: ps) ->
      read_word_le tm ~n ~set:(set_le_field ~n v) p ps
  | Little, _, _ -> (
      match (rep, tree tm rep st.value) with
      | (I64 | U64), Some (text, (_ :: _ :: _ as ps), _)
        when above bits ps && le_narrow bits ps ->
          read_fields_le tm v st ~n (text, ps)
      | _ -> whole ())
  | Big, _, _ -> (
      match (st.width, rep, tree tm rep st.value) with
      | _, (I64 | U64), Some ((_, (_ :: _ :: _ as ps), _) as t)
        when below bits ps && bits <= 62 ->
          read_fields tm v st ~n ~set_be t
      | W64, _, Some (_, _ :: _ :: _, _) -> None
      | _ -> whole ())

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
  put :
    buf:string ->
    pos:string ->
    at:int ->
    width:Ir.width ->
    endian:Ir.endian ->
    Ir.t ->
    string;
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
let store_lemmas w i st (rs, call, _) subs =
  let calls = String.concat "" (List.map (fun b -> b.by) subs) in
  let n = Code.bytes_of st.width in
  let v = w.stored ~width:st.width st.value in
  let set = Fmt.str "(%s s o %d %s)" (set_fn st) n v in
  let ens =
    conj
      (List.map
         (fun (j, m, x) ->
           Fmt.str "%s %s %s %d == %s"
             (read_fn (order st) m)
             set (at_ "o" j) m x)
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
    (fun i (rs, _, _) ->
      List.iter
        (fun (j, m, _) ->
          for k = i + 1 to Array.length sts - 1 do
            let sk = sts.(k) in
            let e = function Ir.Big -> "be" | Little -> "le" in
            calls :=
              Fmt.str "R.%s_set_%s_apart %s %s %d %s %s %d;\n    "
                (read_fn (order sts.(i)) m)
                (e (order sk))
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
         w.put ~buf ~pos:(w.tm st.pos) ~at:st.at ~width:st.width
           ~endian:(order st) st.value
         :: acc)
       [] sts)

(* Each read of [sts] in the bytes [b]: its [reads]' values. *)
let back w sts reads b =
  List.concat
    (List.map2
       (fun st (rs, _, _) ->
         List.map
           (fun (j, m, x) ->
             Fmt.str "%s %s %s %d == %s"
               (read_fn (order st) m)
               b
               (at_ (w.tm st.pos) (st.at + j))
               m x)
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
  if not (List.exists (function _ :: _ :: _, _, _ -> true | _ -> false) reads)
  then None
  else
    let subs = List.concat_map (fun (_, _, subs) -> subs) reads in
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
