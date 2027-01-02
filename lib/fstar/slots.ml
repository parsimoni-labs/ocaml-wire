(* What the loops over slots answer, stated beside them: the walk of a frame
   folded over the slots in order, which each loop keeps as the answer of
   the slots left. *)

open Wire_gen

type spec = {
  before : string;
  state : string list;
  inv : string;
  final : string option;
  post : string;
  hidden : string option;
}

let chop ~suffix name =
  if String.ends_with ~suffix name then
    Some (String.sub name 0 (String.length name - String.length suffix))
  else None

(* The parameters of [f] that are no function, by name. *)
let names (f : Ir.fn) =
  List.filter_map
    (fun (_, (v : Ir.var)) ->
      match v.ty with Fun _ -> None | _ -> Some v.name)
    f.params

let takes fns name ps =
  match Hashtbl.find_opt fns name with Some f -> names f = ps | None -> false

let short_name step = step ^ "_slots_short"
let long_name step = step ^ "_slots"

(* The walk [step] folded over the slots of [stride] bytes from [cursor] to
   [last], the start of the last one. *)
let short ~ox step =
  let s = short_name step in
  let binder, p =
    if ox then (" (p:int{p == cursor})", "p") else ("", "cursor")
  in
  Fmt.str
    "let rec %s (buf:P.buf) (stride:P.int) (last cursor:int) (acc:S.t)\n\
    \  : Tot S.t (decreases ((if stride >= 1 && cursor <= last then last - \
     cursor + 1 else 0) <: nat)) =\n\
    \  if stride >= 1 && cursor <= last && P.fits cursor && P.fits (cursor + \
     stride)\n\
    \  then %s buf stride last (cursor + stride) (%s buf cursor stride acc)\n\
    \  else acc\n\n\
     #push-options \"--fuel 1 --ifuel 1\"\n\
     let %s_step (buf:P.buf) (stride:P.int{1 <= stride}) (last:int)\n\
    \    (cursor:P.int{cursor <= last /\\ P.fits (cursor + stride)})%s (acc:S.t)\n\
    \  : Lemma (%s buf stride last %s acc ==\n\
    \           %s buf stride last (cursor + stride) (%s buf cursor stride acc))\n\
    \          [SMTPat (%s buf stride last %s acc); SMTPat (%s buf cursor \
     stride acc)]\n\
    \  = ()\n\n\
     let %s_end (buf:P.buf) (stride:P.int) (last cursor:int) (acc:S.t)\n\
    \  : Lemma (requires ~(1 <= stride /\\ cursor <= last /\\ P.fits cursor \
     /\\ P.fits (cursor + stride)))\n\
    \          (ensures %s buf stride last cursor acc == acc)\n\
    \          [SMTPat (%s buf stride last cursor acc)]\n\
    \  = ()\n\
     #pop-options\n\n"
    s s step s binder s p s step s p step s s s

(* The stride as the walk of a frame takes it: an [int64_u] on OxCaml. *)
let stride ~ox = if ox then "(P.int64_of_int stride)" else "stride"

(* The fields read ahead for the frame at [cursor], each by its load. *)
let loads ahead =
  String.concat ""
    (List.map (fun (_, g) -> Fmt.str " (%s buf true cursor)" g) ahead)

(* The walk of a frame of [stride] bytes, at least [need], folded over the
   slots from [cursor] that end by [stop]. *)
let long ~ox step ~need ~ahead ~binders =
  let s = long_name step and frame = step ^ "_index_frame" in
  let stride = stride ~ox in
  let loads = loads ahead and need = max 1 need in
  let xs = String.concat "" (List.map (fun (x, _) -> " " ^ x) ahead) in
  let typed =
    String.concat ""
      (List.map
         (fun (x, _) ->
           " " ^ List.find (String.starts_with ~prefix:("(" ^ x ^ ":")) binders)
         ahead)
  in
  let loaded =
    match ahead with
    | [] -> "True"
    | ahead ->
        String.concat " /\\ "
          (List.map
             (fun (x, g) -> Fmt.str "%s == %s buf true cursor" x g)
             ahead)
  in
  Fmt.str
    "let rec %s (buf:P.buf) (stride:P.int) (stop cursor:int) (acc:S.t)\n\
    \  : Tot S.t (decreases ((if stride >= 1 && cursor + stride <= stop then \
     stop - cursor else 0) <: nat)) =\n\
    \  if stride >= %d && 0 <= cursor && cursor + stride <= stop && stop <= \
     P.length buf\n\
    \  then %s buf stride stop (cursor + stride) (%s buf (P.length buf) true \
     cursor %s acc%s)\n\
    \  else acc\n\n\
     #push-options \"--fuel 1 --ifuel 1\"\n\
     let %s_step (buf:P.buf) (stride:P.int{%d <= stride}) (stop:int{stop <= \
     P.length buf})\n\
    \    (cursor:int{0 <= cursor /\\ cursor + stride <= stop}) (p:int{p == \
     cursor}) (acc:S.t)%s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s buf stride stop p acc ==\n\
    \                   %s buf stride stop (cursor + stride) (%s buf (P.length \
     buf) true cursor %s acc%s))\n\
    \          [SMTPat (%s buf stride stop p acc); SMTPat (%s buf (P.length \
     buf) true cursor %s acc%s)]\n\
    \  = ()\n\n\
     let %s_end (buf:P.buf) (stride:P.int) (stop cursor:int) (acc:S.t)\n\
    \  : Lemma (requires ~(%d <= stride /\\ 0 <= cursor /\\ cursor + stride <= \
     stop /\\ stop <= P.length buf))\n\
    \          (ensures %s buf stride stop cursor acc == acc)\n\
    \          [SMTPat (%s buf stride stop cursor acc)]\n\
    \  = ()\n\
     #pop-options\n\n"
    s need s frame stride loads s need typed loaded s s frame stride xs s frame
    stride xs s need s s

(* The stride below which [<step>_frames] leaves its slots to the loop over
   short frames, [0] where it has none. *)
let need (f : Ir.fn) =
  let body =
    match f.body with
    | Seq [ test; Let (w, _, body) ] when w.name = "stride_word" ->
        Ir.Seq [ test; body ]
    | body -> body
  in
  match body with
  | Seq [ _; Mut (_, _, Mut (_, _, Let (_, _, Seq [ loops; _ ]))) ] -> (
      match loops with
      | If (Cmp (Int, Signed, Lt, Var s, Int (Int, k)), _, _)
        when s.name = "stride" ->
          Some (Int64.to_int k)
      | _ -> Some 0)
  | _ -> None

let frame_params = [ "buf"; "length"; "known"; "base"; "stop"; "current" ]
let frame_known = [ "length"; "base"; "stop" ]

(* That the fields [xs] read ahead are what [load] answers, each field a
   component of it: a tuple of the fields, whose types state their ranges, is
   not of the type the load answers. *)
let ahead_premise xs load =
  match xs with
  | [ x ] -> Fmt.str "%s == %s" x load
  | xs ->
      let n = List.length xs in
      String.concat " /\\ "
        (List.mapi
           (fun i x ->
             Fmt.str "%s == FStar.Pervasives.Native.Mktuple%d?._%d %s" x n
               (i + 1) load)
           xs)

(* The fields read ahead for the frame at [cursor], as the arguments
   [<step>_index_frame] takes after the accumulator: the load of each, a
   function of [fns]. *)
let ahead fns step =
  let load name =
    if takes fns name [ "buf"; "known"; "base" ] then Some name else None
  in
  let rec drop ps xs =
    match (ps, xs) with
    | [], xs -> Some xs
    | p :: ps, x :: xs when p = x -> drop ps xs
    | _ -> None
  in
  let idx = step ^ "_index" in
  match Hashtbl.find_opt fns (idx ^ "_frame") with
  | None -> None
  | Some f -> (
      match drop frame_params (names f) with
      | None -> None
      | Some [] -> Some []
      | Some [ x ] -> Option.map (fun g -> [ (x, g) ]) (load (idx ^ "_ahead"))
      | Some xs ->
          let loads =
            List.mapi (fun k _ -> Fmt.kstr load "%s_ahead_%d" idx k) xs
          in
          if List.for_all Option.is_some loads then
            Some (List.combine xs (List.filter_map Fun.id loads))
          else None)

let of_short fns (f : Ir.fn) =
  match chop ~suffix:"_frames_short" f.name with
  | Some step
    when names f = [ "buf"; "stride"; "last"; "off"; "init" ]
         && takes fns step [ "buf"; "off"; "len"; "init" ] ->
      let s = short_name step in
      let whole = Fmt.str "%s buf stride last off init" s in
      Some
        {
          before = short ~ox:false step;
          state = [ "acc"; "cursor" ];
          final = None;
          inv = Fmt.str "%s buf stride last cursor acc == %s" s whole;
          post = Fmt.str "r == %s" whole;
          hidden = None;
        }
  | _ -> None

(* The loop over slots [f] is, where it has the shape stated here: its walk,
   the stride its frame loops need and the fields read ahead. *)
let shape ~ox fns (f : Ir.fn) =
  let step = chop ~suffix:"_frames" f.name in
  match (step, need f, Option.bind step (ahead fns)) with
  | Some step, Some need, Some ahead
    when names f = [ "buf"; "off"; "len"; "stride"; "init" ]
         && (need = 0 || ox || Hashtbl.mem fns (step ^ "_frames_short")) ->
      Some (step, need, ahead)
  | _ -> None

(* What the loop over short frames keeps where it is a loop of
   [<step>_frames] itself, as on OxCaml: the fold stated before it and its
   invariant. *)
let inline_short ~ox step ~need =
  if ox && need > 0 then
    let s = short_name step in
    ( short ~ox step,
      Fmt.str
        " /\\ (stride < %d ==> %s buf stride (off + len - stride) cursor acc \
         == %s buf stride (off + len - stride) off init)"
        need s s )
  else ("", "")

let of_long ~ox ~binders fns (f : Ir.fn) =
  match shape ~ox fns f with
  | Some (step, need, ahead) ->
      let frame = Hashtbl.find fns (step ^ "_index_frame") in
      let s = long_name step in
      let whole = Fmt.str "%s buf stride (off + len) off init" s in
      let short, short_inv = inline_short ~ox step ~need in
      let post =
        if need = 0 then Fmt.str "r == %s" whole
        else
          Fmt.str
            "r == (if stride < %d then %s buf stride (off + len - stride) off \
             init else %s)"
            need (short_name step) whole
      in
      Some
        {
          before = short ^ long ~ox step ~need ~ahead ~binders:(binders frame);
          state = [ "acc"; "cursor" ];
          final = None;
          inv =
            Fmt.str
              "(%d <= stride ==> %s buf stride (off + len) cursor acc == %s)%s"
              (max 1 need) s whole short_inv;
          post;
          hidden = Some (step ^ "_index_frame");
        }
  | None -> None

(* {1 The loop over an index} *)

let index_name step = step ^ "_indexed"

(* The loop over an index [f] is, where it has the shape stated here: its
   walk and, where it walks each frame with [<step>_index_frame], the fields
   read ahead. *)
let index_shape fns (f : Ir.fn) =
  match chop ~suffix:"_index" f.name with
  | Some step
    when names f = [ "buf"; "offs"; "lens"; "init" ]
         && takes fns (step ^ "_within")
              [ "buf"; "length"; "off"; "len"; "init" ] -> (
      if not (Hashtbl.mem fns (step ^ "_index_frame")) then Some (step, None)
      else
        match ahead fns step with
        | Some ahead when takes fns (f.name ^ "_known") frame_known ->
            Some (step, Some ahead)
        | _ -> None)
  | _ -> None

let count = "(P.array_length offs)"

(* An [int] the walk of a frame takes as a position: an [int64_u] on
   OxCaml, whose pattern F* holds. *)
let pos ~ox x =
  if ox then Fmt.str "(P.int64_of_int (%s))" x else Fmt.str "(%s)" x

(* The frame [i] of the index as its loop walks it: the walk of its window,
   or the walk of a frame given whether its loop knows it and the fields
   read ahead. *)
let walked ~ox step = function
  | None ->
      Fmt.str
        "(%s_within buf (P.length buf) (P.unsafe_get offs i) (P.unsafe_get \
         lens i) acc)"
        step
  | Some ahead ->
      let loads =
        String.concat ""
          (List.map (fun (_, g) -> Fmt.str " (%s buf known base)" g) ahead)
      in
      Fmt.str
        "(let base = %s in\n\
        \             let stop = %s in\n\
        \             let known = %s_index_known %s base stop in\n\
        \             %s_index_frame buf (P.length buf) known base stop acc%s)"
        (pos ~ox "P.unsafe_get offs i")
        (pos ~ox "P.unsafe_get lens i")
        step (pos ~ox "P.length buf") step loads

(* The frame [i] as the lemma of a step of the fold names it: the parameters
   it adds, what it requires of them and the walk of the frame. *)
let stepped ~ox step ~ahead ~binders =
  match ahead with
  | None ->
      ( "",
        "True",
        Fmt.str
          "%s_within buf (P.length buf) (P.unsafe_get offs i) (P.unsafe_get \
           lens i) acc"
          step )
  | Some ahead ->
      let binder x =
        List.find (String.starts_with ~prefix:("(" ^ x ^ ":")) binders
      in
      let xs = List.map fst ahead in
      ( String.concat ""
          (List.map
             (fun x -> " " ^ binder x)
             ("known" :: "base" :: "stop" :: xs)),
        String.concat " /\\ "
          ([
             "base == " ^ pos ~ox "P.unsafe_get offs i";
             "stop == " ^ pos ~ox "P.unsafe_get lens i";
             Fmt.str "known == %s_index_known %s base stop" step
               (pos ~ox "P.length buf");
           ]
          @ List.map (fun (x, g) -> Fmt.str "%s == %s buf known base" x g) ahead
          ),
        Fmt.str "%s_index_frame buf (P.length buf) known base stop acc%s" step
          (String.concat "" (List.map (fun x -> " " ^ x) xs)) )

(* The walk folded over the frames of the index from [i], the [n] frames
   both arrays hold. *)
let indexed ~ox step ~ahead ~binders =
  let s = index_name step in
  let params, premise, call = stepped ~ox step ~ahead ~binders in
  Fmt.str
    "let rec %s (buf:P.buf) (offs lens:P.array) (n i:int) (acc:S.t)\n\
    \  : Tot S.t (decreases ((if 0 <= i && i < n then n - i else 0) <: nat)) =\n\
    \  if 0 <= i && i < n && n <= P.array_length offs && n <= P.array_length \
     lens\n\
    \  then %s buf offs lens n (i + 1)\n\
    \    %s\n\
    \  else acc\n\n\
     #push-options \"--fuel 1 --ifuel 1\"\n\
     let %s_step (buf:P.buf) (offs lens:P.array)\n\
    \    (n:int{n <= P.array_length offs /\\ n <= P.array_length lens}) \
     (i:int{0 <= i /\\ i < n}) (acc:S.t)%s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s buf offs lens n i acc ==\n\
    \                   %s buf offs lens n (i + 1) (%s))\n\
    \          [SMTPat (%s buf offs lens n i acc); SMTPat (%s)]\n\
    \  = ()\n\n\
     let %s_end (buf:P.buf) (offs lens:P.array) (n i:int) (acc:S.t)\n\
    \  : Lemma (requires ~(0 <= i /\\ i < n /\\ n <= P.array_length offs /\\ n \
     <= P.array_length lens))\n\
    \          (ensures %s buf offs lens n i acc == acc)\n\
    \          [SMTPat (%s buf offs lens n i acc)]\n\
    \  = ()\n\
     #pop-options\n\n"
    s s (walked ~ox step ahead) s params premise s s call s call s s s

(* What the loop over an index keeps and answers. Where it walks each frame
   with [<step>_index_frame], it carries the frame before [i] from one
   iteration to the next, with whether it knows it and its fields read
   ahead. *)
let of_index ~ox ~binders fns (f : Ir.fn) =
  match index_shape fns f with
  | None -> None
  | Some (step, ahead) ->
      let s = index_name step in
      let whole = Fmt.str "%s buf offs lens %s 0 init" s count in
      let inv, binders, hidden =
        match ahead with
        | None ->
            ( Fmt.str "%s buf offs lens %s i acc == %s" s count whole,
              [],
              step ^ "_within" )
        | Some ahead ->
            let carried =
              [
                "base_c == " ^ pos ~ox "P.unsafe_get offs (i - 1)";
                "stop_c == " ^ pos ~ox "P.unsafe_get lens (i - 1)";
                Fmt.str "known_c == %s_index_known %s base_c stop_c" step
                  (pos ~ox "P.length buf");
              ]
              @ List.map
                  (fun (x, g) -> Fmt.str "%s_c == %s buf known_c base_c" x g)
                  ahead
            in
            ( Fmt.str
                "%s buf offs lens %s (i - 1) acc == %s /\\ (i <= %s ==> (%s))" s
                count whole count
                (String.concat " /\\ " carried),
              binders (Hashtbl.find fns (step ^ "_index_frame")),
              step ^ "_index_frame" )
      in
      Some
        {
          before = indexed ~ox step ~ahead ~binders;
          state = [ "acc"; "i" ];
          inv;
          final = Some ("acc == " ^ whole);
          post = "r == " ^ whole;
          hidden = Some hidden;
        }

(* {1 The loop over records back to back} *)

let back_name step = step ^ "_records"

(* The loop over records back to back [f] is, where it has the shape stated
   here: the walk of a record every one of its iterations calls, and the
   bytes of a record, by which its last loop moves. *)
let back_shape fns (f : Ir.fn) =
  let calls = ref [] and moves = ref [] in
  let rec go (e : Ir.t) =
    (match e with
    | Call (n, _) -> calls := n :: !calls
    | Set (x, Op (_, Add, Var y, Int (_, k))) when x.id = y.id ->
        moves := Int64.to_int k :: !moves
    | _ -> ());
    ignore
      (Ir.map
         (fun c ->
           go c;
           c)
         e)
  in
  match chop ~suffix:"_back" f.name with
  | Some _ when names f = [ "buf"; "whole"; "init" ] -> (
      go f.body;
      match (List.sort_uniq compare !calls, List.sort compare !moves) with
      | [ walk ], size :: _
        when size > 0 && takes fns walk [ "buf"; "base"; "current" ] ->
          Some (walk, size)
      | _ -> None)
  | _ -> None

(* The walk of a record folded over the records of [size] bytes from
   [cursor] that end by [whole]. *)
let back step ~walk ~size =
  let s = back_name step in
  Fmt.str
    "let rec %s (buf:P.buf) (whole cursor:int) (acc:S.t)\n\
    \  : Tot S.t (decreases ((if cursor + %d <= whole then whole - cursor else \
     0) <: nat)) =\n\
    \  if 0 <= cursor && cursor + %d <= whole && whole <= P.length buf\n\
    \  then %s buf whole (cursor + %d) (%s buf cursor acc)\n\
    \  else acc\n\n\
     #push-options \"--fuel 1 --ifuel 1\"\n\
     let %s_step (buf:P.buf) (whole:int{whole <= P.length buf})\n\
    \    (cursor:int{0 <= cursor /\\ cursor + %d <= whole}) (p:int{p == \
     cursor}) (acc:S.t)\n\
    \  : Lemma (%s buf whole p acc ==\n\
    \           %s buf whole (cursor + %d) (%s buf cursor acc))\n\
    \          [SMTPat (%s buf whole p acc); SMTPat (%s buf cursor acc)]\n\
    \  = ()\n\n\
     let %s_end (buf:P.buf) (whole cursor:int) (acc:S.t)\n\
    \  : Lemma (requires ~(0 <= cursor /\\ cursor + %d <= whole /\\ whole <= \
     P.length buf))\n\
    \          (ensures %s buf whole cursor acc == acc)\n\
    \          [SMTPat (%s buf whole cursor acc)]\n\
    \  = ()\n\
     #pop-options\n\n"
    s size size s size walk s size s s size walk s walk s size s s

let of_back fns (f : Ir.fn) =
  match back_shape fns f with
  | None -> None
  | Some (walk, size) ->
      let s = back_name f.name in
      let whole = Fmt.str "%s buf whole 0 init" s in
      Some
        {
          before = back f.name ~walk ~size;
          state = [ "acc"; "cursor" ];
          final = None;
          inv = Fmt.str "%s buf whole cursor acc == %s" s whole;
          post = Fmt.str "r == %s" whole;
          hidden = Some walk;
        }

(* {1 The searches of a refused window} *)

let first_slot = "first_refused_slot"
let first_frame = "first_refused_frame"
let window = [ "buf"; "off"; "len" ]

(* The search of the first slot [window_ok] refuses is, where it has the
   shape stated here. *)
let slot_search fns (f : Ir.fn) =
  f.name = "refused_slot"
  && names f = [ "buf"; "off"; "stride" ]
  && takes fns "window_ok" window

(* The search of the first frame of an index [window_ok] refuses. *)
let frame_search fns (f : Ir.fn) =
  f.name = "refused_frame"
  && names f = [ "buf"; "offs"; "lens" ]
  && takes fns "window_ok" window

(* The start of the first slot of [stride] bytes from [cursor] that
   [window_ok] refuses, or of the first one the buffer does not hold. *)
let first_slot_text =
  {|let rec first_refused_slot (buf:P.buf) (stride:P.int) (cursor:int)
  : Tot int (decreases ((if stride >= 1 && cursor <= P.length buf - stride then P.length buf - cursor else 0) <: nat)) =
  if stride >= 1 && P.fits cursor && cursor <= P.length buf - stride && window_ok buf cursor stride
  then first_refused_slot buf stride (cursor + stride)
  else cursor

#push-options "--fuel 1 --ifuel 1"
let first_refused_slot_step (buf:P.buf) (stride:P.int{1 <= stride})
    (cursor:P.int{cursor <= P.length buf - stride})
  : Lemma (requires window_ok buf cursor stride)
          (ensures first_refused_slot buf stride cursor ==
                   first_refused_slot buf stride (cursor + stride))
          [SMTPat (first_refused_slot buf stride cursor); SMTPat (window_ok buf cursor stride)]
  = ()

let first_refused_slot_end (buf:P.buf) (stride:P.int) (cursor:P.int)
  : Lemma (requires not (1 <= stride && cursor <= P.length buf - stride && window_ok buf cursor stride))
          (ensures first_refused_slot buf stride cursor == cursor)
          [SMTPat (first_refused_slot buf stride cursor)]
  = ()
#pop-options

|}

(* The first frame from [i] of the [n] of an index that [window_ok] refuses,
   or [n]. *)
let first_frame_text =
  {|let rec first_refused_frame (buf:P.buf) (offs lens:P.array) (n i:int)
  : Tot int (decreases ((if 0 <= i && i < n then n - i else 0) <: nat)) =
  if 0 <= i && i < n && n <= P.array_length offs && n <= P.array_length lens
     && window_ok buf (P.unsafe_get offs i) (P.unsafe_get lens i)
  then first_refused_frame buf offs lens n (i + 1)
  else i

#push-options "--fuel 1 --ifuel 1"
let first_refused_frame_step (buf:P.buf) (offs lens:P.array)
    (n:int{n <= P.array_length offs /\ n <= P.array_length lens}) (i:int{0 <= i /\ i < n})
  : Lemma (requires window_ok buf (P.unsafe_get offs i) (P.unsafe_get lens i))
          (ensures first_refused_frame buf offs lens n i ==
                   first_refused_frame buf offs lens n (i + 1))
          [SMTPat (first_refused_frame buf offs lens n i);
           SMTPat (window_ok buf (P.unsafe_get offs i) (P.unsafe_get lens i))]
  = ()

let first_refused_frame_end (buf:P.buf) (offs lens:P.array) (n i:int)
  : Lemma (requires not (0 <= i && i < n && n <= P.array_length offs && n <= P.array_length lens
                         && window_ok buf (P.unsafe_get offs i) (P.unsafe_get lens i)))
          (ensures first_refused_frame buf offs lens n i == i)
          [SMTPat (first_refused_frame buf offs lens n i)]
  = ()
#pop-options

|}

(* The frames both arrays of an index hold, as the search counts them. *)
let held =
  "(if P.le (P.array_length offs) (P.array_length lens) then (P.array_length \
   offs) else (P.array_length lens))"

let of_search fns (f : Ir.fn) =
  if slot_search fns f then
    let whole = first_slot ^ " buf stride off" in
    Some
      {
        before = first_slot_text;
        state = [ "cursor" ];
        final = None;
        inv = Fmt.str "%s buf stride cursor == %s" first_slot whole;
        post = "r == " ^ whole;
        hidden = None;
      }
  else if frame_search fns f then
    Some
      {
        before = first_frame_text;
        state = [ "i" ];
        final = None;
        inv =
          Fmt.str "%s buf offs lens n i == %s buf offs lens n 0" first_frame
            first_frame;
        post = Fmt.str "r == %s buf offs lens %s 0" first_frame held;
        hidden = None;
      }
  else None

let of_fn ~ox ~binders fns (f : Ir.fn) =
  let first = List.find_map (fun spec -> spec ()) in
  first
    [
      (fun () -> if ox then None else of_short fns f);
      (fun () -> of_long ~ox ~binders fns f);
      (fun () -> of_index ~ox ~binders fns f);
      (fun () -> of_back fns f);
      (fun () -> of_search fns f);
    ]

let proved ~ox fns f =
  Option.is_some (shape ~ox fns f)
  || Option.is_some (index_shape fns f)
  || Option.is_some (back_shape fns f)

(* [inv] where it is of a state that holds [acc] and [cursor]. *)
let kept spec ~names ~after ~loops kept =
  let inv =
    match spec with
    | Some s when List.for_all (fun x -> List.mem x names) s.state -> [ s.inv ]
    | Some { final = Some final; _ } when loops && names = [ "acc" ] ->
        [ final ]
    | _ -> []
  in
  let before, ended = if inv = [] then (None, None) else after in
  let ended = Option.map (fun test -> "not " ^ test) ended in
  match (kept @ inv @ Option.to_list ended, before) with
  | [], None -> None
  | post, before ->
      Some
        (fun ~r ~ty ~names ->
          let post =
            match post with [] -> "True" | post -> String.concat " /\\ " post
          in
          match before with
          | None -> Fmt.str "(%s:%s{let %s = %s in %s})" r ty names r post
          | Some (c, st) ->
              Fmt.str
                "(%s:%s{(%s ==> %s == (%s)) /\\ (not %s ==> (let %s = %s in \
                 %s))})"
                r ty c r st c names r post)

let loop spec ~names ~test ~params ~rty =
  match spec with
  | None -> (params, "", rty)
  | Some { inv; _ } ->
      ( Fmt.str "%s (_:squash (%s))" params inv,
        " ()",
        Fmt.str "(r:%s{let %s = r in %s /\\ not %s})" rty names inv test )

let here = "@STEP@"

(* [text] with the module [m] where it names its own. *)
let at ~m text =
  let n = String.length here and b = Buffer.create (String.length text) in
  let rec go i =
    if i + n > String.length text then
      Buffer.add_substring b text i (String.length text - i)
    else if String.sub text i n = here then (
      Buffer.add_string b m;
      go (i + n))
    else (
      Buffer.add_char b text.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents b

let text spec ~pre body =
  match spec with
  | None -> pre ^ body
  | Some s ->
      let facts =
        match s.hidden with
        | None -> ""
        | Some f -> Fmt.str " --using_facts_from '* -%s.%s'" here f
      in
      Fmt.str "%s%s#push-options \"--fuel 0 --ifuel 1%s\"\n%s#pop-options\n"
        s.before pre facts body

let answer spec ~pre ret =
  match (spec, pre) with
  | None, None -> ret
  | None, Some call ->
      Fmt.str "Pure %s (requires %s) (ensures fun _ -> True)" ret call
  | Some s, None -> Fmt.str "(r:%s{%s})" ret s.post
  | Some s, Some call ->
      Fmt.str "Pure %s (requires %s) (ensures fun r -> %s)" ret call s.post

(* {1 The theorem} *)

let spec_text ~ox ~codec ~step ~framed ~back =
  let ox = if ox then "Ox" else "" in
  Fmt.str
    {|module S = %s.Visitor
module SP = %s.%sStepProof
%s
(* The walk of the [len] bytes at [off], which %s.%sStepProof proves is what
   the parser 3d.exe writes answers on them, handed to the visitor. *)
let frame (buf:P.buf) (acc:S.t) (off len:P.int) : S.t =
  %s_within buf (P.length buf) off len acc

|}
    codec codec ox
    ((if framed then Fmt.str "module FP = %s.%sFramesProof\n" codec ox else "")
    ^ if back then Fmt.str "module BP = %s.%sBackProof\n" codec ox else "")
    codec ox step

let stride_fold =
  {|(* [frame] folded over the slots of [stride] bytes from [cursor] that end
   by [stop], in order. *)
let rec slots (buf:P.buf) (stride:pos) (stop cursor:int) (acc:S.t)
  : Tot S.t (decreases ((if cursor + stride <= stop then stop - cursor else 0) <: nat)) =
  if 0 <= cursor && cursor + stride <= stop && stop <= P.length buf
  then slots buf stride stop (cursor + stride) (frame buf acc cursor stride)
  else acc

|}

let index_fold =
  {|(* [frame] folded over the frames of the index from [i], in order: frame
   [k] is the [lens.(k)] bytes at [offs.(k)]. *)
let rec frames (buf:P.buf) (offs lens:P.array) (i:int) (acc:S.t)
  : Tot S.t (decreases ((if 0 <= i && i < P.array_length offs then P.array_length offs - i else 0) <: nat)) =
  if 0 <= i && i < P.array_length offs && P.array_length offs <= P.array_length lens
  then frames buf offs lens (i + 1) (frame buf acc (P.unsafe_get offs i) (P.unsafe_get lens i))
  else acc

|}

(* That the fold stated beside the loop over an index is [frames]: the walk
   of a frame is the walk of its window ([frame_is_within]). *)
let index_lemma ~ox step ~ahead =
  let s = index_name step in
  let walk =
    match ahead with
    | None -> ""
    | Some ahead ->
        let loads =
          String.concat ""
            (List.map (fun (_, g) -> Fmt.str " (%s buf known base)" g) ahead)
        in
        Fmt.str
          {|      let base = %s in
      let stop = %s in
      let known = %s_index_known %s base stop in
      FP.frame_is_within buf (P.length buf) known base stop acc%s;
%s|}
          (pos ~ox "P.unsafe_get offs i")
          (pos ~ox "P.unsafe_get lens i")
          step (pos ~ox "P.length buf") loads
          (if ox then
             "      assert (P.offset base == P.unsafe_get offs i);\n\
             \      assert (P.offset stop == P.unsafe_get lens i);\n"
           else "")
  in
  Fmt.str
    {|let rec frames_is (buf:P.buf) (offs lens:P.array) (i:int) (acc:S.t)
  : Lemma (ensures %s buf offs lens (P.array_length offs) i acc == frames buf offs lens i acc)
          (decreases ((if 0 <= i && i < P.array_length offs then P.array_length offs - i else 0) <: nat))
  = if 0 <= i && i < P.array_length offs && P.array_length offs <= P.array_length lens then begin
%s      let next = frame buf acc (P.unsafe_get offs i) (P.unsafe_get lens i) in
      frames_is buf offs lens (i + 1) next;
      assert (%s buf offs lens (P.array_length offs) i acc ==
              %s buf offs lens (P.array_length offs) (i + 1) next);
      assert (frames buf offs lens i acc == frames buf offs lens (i + 1) next)
    end
    else begin
      assert (%s buf offs lens (P.array_length offs) i acc == acc);
      assert (frames buf offs lens i acc == acc)
    end

|}
    s walk s s s

let index_theorem ~ox step ~ahead =
  Fmt.str
    "%s#push-options \"--fuel 2 --ifuel 1\"\n\
     %s#pop-options\n\n\
     (* The loop over an index answers the parse of each frame in order, \
     folded. *)\n\
     let %s_index_is_3d (buf:P.buf) (offs lens:P.array) (init:S.t)\n\
    \  : Lemma (requires %s_index_pre buf offs lens init)\n\
    \          (ensures %s_index buf offs lens init == frames buf offs lens 0 \
     init)\n\
    \  = frames_is buf offs lens 0 init\n"
    index_fold
    (index_lemma ~ox step ~ahead)
    step step step

let long_lemma ~ox step ~need ~ahead =
  let sl = long_name step and loads = loads ahead in
  let stride = stride ~ox in
  let offsets =
    if ox then
      "      assert (P.offset cursor == cursor);\n\
      \      assert (P.offset (P.int64_of_int stride) == stride);\n"
    else ""
  in
  Fmt.str
    {|let rec slots_long_is (buf:P.buf) (stride:P.int{stride >= %d}) (stop cursor:int) (acc:S.t)
  : Lemma (ensures %s buf stride stop cursor acc == slots buf stride stop cursor acc)
          (decreases ((if cursor + stride <= stop then stop - cursor else 0) <: nat))
  = if 0 <= cursor && cursor + stride <= stop && stop <= P.length buf then begin
      let next = %s_index_frame buf (P.length buf) true cursor %s acc%s in
      FP.frame_is_within buf (P.length buf) true cursor %s acc%s;
%s      assert (next == frame buf acc cursor stride);
      slots_long_is buf stride stop (cursor + stride) next;
      assert (%s buf stride stop cursor acc == %s buf stride stop (cursor + stride) next);
      assert (slots buf stride stop cursor acc ==
              slots buf stride stop (cursor + stride) (frame buf acc cursor stride))
    end
    else begin
      assert (%s buf stride stop cursor acc == acc);
      assert (slots buf stride stop cursor acc == acc)
    end

|}
    (max 1 need) sl step stride loads stride loads offsets sl sl sl

let short_lemma step =
  let ss = short_name step in
  Fmt.str
    {|let rec slots_short_is (buf:P.buf) (stride:P.int{stride >= 1})
    (last:int{last + stride <= P.length buf}) (cursor:int{0 <= cursor}) (acc:S.t)
  : Lemma (ensures %s buf stride last cursor acc ==
                   slots buf stride (last + stride) cursor acc)
          (decreases ((if cursor <= last then last - cursor + 1 else 0) <: nat))
  = if cursor <= last then begin
      let next = %s buf cursor stride acc in
      assert (next == frame buf acc cursor stride);
      slots_short_is buf stride last (cursor + stride) next;
      assert (%s buf stride last cursor acc == %s buf stride last (cursor + stride) next);
      assert (slots buf stride (last + stride) cursor acc ==
              slots buf stride (last + stride) (cursor + stride) (frame buf acc cursor stride))
    end
    else begin
      assert (%s buf stride last cursor acc == acc);
      assert (slots buf stride (last + stride) cursor acc == acc)
    end

|}
    ss step ss ss ss

let stride_theorem ~ox fns =
  match
    List.filter_map (shape ~ox fns) (List.of_seq (Hashtbl.to_seq_values fns))
  with
  | [ (step, need, ahead) ] ->
      let proof =
        if need = 0 then "slots_long_is buf stride (off + len) off init"
        else
          Fmt.str
            "if stride < %d then slots_short_is buf stride (off + len - \
             stride) off init\n\
            \    else slots_long_is buf stride (off + len) off init"
            need
      in
      Fmt.kstr
        (fun text -> Some (step, text))
        "#push-options \"--fuel 2 --ifuel 1\"\n\
         %s%s#pop-options\n\n\
         (* The loop over slots answers the parse of each slot in order, \
         folded. *)\n\
         let %s_frames_is_3d (buf:P.buf) (off len stride:P.int) (init:S.t)\n\
        \  : Lemma (requires %s_frames_pre buf off len stride init)\n\
        \          (ensures %s_frames buf off len stride init ==\n\
        \                   slots buf stride (off + len) off init)\n\
        \  = %s\n"
        (long_lemma ~ox step ~need ~ahead)
        (if need = 0 then "" else short_lemma step)
        step step step proof
  | _ -> None

(* The theorem of the loop over records back to back [f]: its records are
   the slots of [size] bytes of the first [whole] bytes. *)
let back_theorem ~ox (f : Ir.fn) ~walk ~size =
  let s = back_name f.name in
  Fmt.str
    "#push-options \"--fuel 2 --ifuel 1\"\n\
     let rec records_is (buf:P.buf) (whole cursor:int) (acc:S.t)\n\
    \  : Lemma (ensures %s buf whole cursor acc == slots buf %d whole cursor \
     acc)\n\
    \          (decreases ((if cursor + %d <= whole then whole - cursor else \
     0) <: nat))\n\
    \  = if 0 <= cursor && cursor + %d <= whole && whole <= P.length buf then \
     begin\n\
     %s      BP.record_is_within buf cursor acc;\n\
    \      assert (%s buf cursor acc == frame buf acc cursor %d);\n\
    \      records_is buf whole (cursor + %d) (frame buf acc cursor %d)\n\
    \    end\n\
    \    else ()\n\
     #pop-options\n\n\
     (* The loop over records back to back answers the parse of each record in \
     order,\n\
    \   folded. *)\n\
     let %s_is_3d (buf:P.buf) (whole:P.int{0 <= whole /\\ whole <= P.length \
     buf}) (init:S.t)\n\
    \  : Lemma (%s buf whole init == slots buf %d whole 0 init)\n\
    \  = records_is buf whole 0 init\n"
    s size size size
    (if ox then "      assert (P.offset cursor == cursor);\n" else "")
    walk size size size f.name f.name size

let back_of fns =
  match
    List.filter_map
      (fun f -> Option.map (fun b -> (f, b)) (back_shape fns f))
      (List.of_seq (Hashtbl.to_seq_values fns))
  with
  | [ (f, (walk, size)) ] -> Some (f, walk, size)
  | _ -> None

type loops = {
  stride : string option;
  index : string option;
  back : (string * int) option;
  slot_search : bool;
  frame_search : bool;
}

let loops ~ox fns =
  let all = List.of_seq (Hashtbl.to_seq_values fns) in
  {
    stride =
      (match List.filter_map (shape ~ox fns) all with
      | [ (step, _, _) ] -> Some step
      | _ -> None);
    index =
      (match List.filter_map (index_shape fns) all with
      | [ (step, _) ] -> Some step
      | _ -> None);
    back =
      Option.map (fun ((f : Ir.fn), _, size) -> (f.name, size)) (back_of fns);
    slot_search = List.exists (slot_search fns) all;
    frame_search = List.exists (frame_search fns) all;
  }

let theorem ~ox ~codec fns =
  let index =
    match
      List.filter_map (index_shape fns)
        (List.of_seq (Hashtbl.to_seq_values fns))
    with
    | [ (step, ahead) ] -> Some (step, ahead)
    | _ -> None
  in
  let slots = stride_theorem ~ox fns and back = back_of fns in
  let step =
    match (slots, index, back) with
    | Some (step, _), _, _ | None, Some (step, _), _ -> Some step
    | None, None, Some (f, _, _) -> chop ~suffix:"_back" f.name
    | None, None, None -> None
  in
  Option.map
    (fun step ->
      let framed = Hashtbl.mem fns (step ^ "_index_frame") in
      String.concat "\n"
        (spec_text ~ox ~codec ~step ~framed ~back:(back <> None)
         :: (if slots <> None || back <> None then [ stride_fold ] else [])
        @ Option.to_list (Option.map snd slots)
        @ Option.to_list
            (Option.map
               (fun (step, ahead) -> index_theorem ~ox step ~ahead)
               index)
        @ Option.to_list
            (Option.map
               (fun (f, walk, size) -> back_theorem ~ox f ~walk ~size)
               back)))
    step
