(* What the loops over slots answer, stated beside them: the walk of a frame
   folded over the slots in order, which each loop keeps as the answer of
   the slots left. *)

open Wire_gen

type spec = {
  before : string;
  inv : string;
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
let short step =
  let s = short_name step in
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
    \    (cursor:P.int{cursor <= last /\\ P.fits (cursor + stride)}) (acc:S.t)\n\
    \  : Lemma (%s buf stride last cursor acc ==\n\
    \           %s buf stride last (cursor + stride) (%s buf cursor stride acc))\n\
    \          [SMTPat (%s buf stride last cursor acc); SMTPat (%s buf cursor \
     stride acc)]\n\
    \  = ()\n\n\
     let %s_end (buf:P.buf) (stride:P.int) (last cursor:int) (acc:S.t)\n\
    \  : Lemma (requires ~(1 <= stride /\\ cursor <= last /\\ P.fits cursor \
     /\\ P.fits (cursor + stride)))\n\
    \          (ensures %s buf stride last cursor acc == acc)\n\
    \          [SMTPat (%s buf stride last cursor acc)]\n\
    \  = ()\n\
     #pop-options\n\n"
    s s step s s s step s step s s s

(* The fields read ahead for the frame at [cursor], each by its load. *)
let loads ahead =
  String.concat ""
    (List.map (fun (_, g) -> Fmt.str " (%s buf true cursor)" g) ahead)

(* The walk of a frame of [stride] bytes, at least [need], folded over the
   slots from [cursor] that end by [stop]. *)
let long step ~need ~ahead ~binders =
  let s = long_name step and frame = step ^ "_index_frame" in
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
     cursor stride acc%s)\n\
    \  else acc\n\n\
     #push-options \"--fuel 1 --ifuel 1\"\n\
     let %s_step (buf:P.buf) (stride:P.int{%d <= stride}) (stop:int{stop <= \
     P.length buf})\n\
    \    (cursor:int{0 <= cursor /\\ cursor + stride <= stop}) (p:int{p == \
     cursor}) (acc:S.t)%s\n\
    \  : Lemma (requires %s)\n\
    \          (ensures %s buf stride stop p acc ==\n\
    \                   %s buf stride stop (cursor + stride) (%s buf (P.length \
     buf) true cursor stride acc%s))\n\
    \          [SMTPat (%s buf stride stop p acc); SMTPat (%s buf (P.length \
     buf) true cursor stride acc%s)]\n\
    \  = ()\n\n\
     let %s_end (buf:P.buf) (stride:P.int) (stop cursor:int) (acc:S.t)\n\
    \  : Lemma (requires ~(%d <= stride /\\ 0 <= cursor /\\ cursor + stride <= \
     stop /\\ stop <= P.length buf))\n\
    \          (ensures %s buf stride stop cursor acc == acc)\n\
    \          [SMTPat (%s buf stride stop cursor acc)]\n\
    \  = ()\n\
     #pop-options\n\n"
    s need s frame loads s need typed loaded s s frame xs s frame xs s need s s

(* The stride below which [<step>_frames] leaves its slots to the loop over
   short frames, [0] where it has none. *)
let need (f : Ir.fn) =
  match f.body with
  | Seq [ _; Mut (_, _, Mut (_, _, Let (_, _, Seq [ loops; _ ]))) ] -> (
      match loops with
      | If (Cmp (Int, Signed, Lt, Var s, Int (Int, k)), _, _)
        when s.name = "stride" ->
          Some (Int64.to_int k)
      | _ -> Some 0)
  | _ -> None

let frame_params = [ "buf"; "length"; "known"; "base"; "stop"; "current" ]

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
          before = short step;
          inv = Fmt.str "%s buf stride last cursor acc == %s" s whole;
          post = Fmt.str "r == %s" whole;
          hidden = None;
        }
  | _ -> None

(* The loop over slots [f] is, where it has the shape stated here: its walk,
   the stride its frame loops need and the fields read ahead. *)
let shape fns (f : Ir.fn) =
  let step = chop ~suffix:"_frames" f.name in
  match (step, need f, Option.bind step (ahead fns)) with
  | Some step, Some need, Some ahead
    when names f = [ "buf"; "off"; "len"; "stride"; "init" ]
         && (need = 0 || Hashtbl.mem fns (step ^ "_frames_short")) ->
      Some (step, need, ahead)
  | _ -> None

let of_long ~binders fns (f : Ir.fn) =
  match shape fns f with
  | Some (step, need, ahead) ->
      let frame = Hashtbl.find fns (step ^ "_index_frame") in
      let s = long_name step in
      let whole = Fmt.str "%s buf stride (off + len) off init" s in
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
          before = long step ~need ~ahead ~binders:(binders frame);
          inv =
            Fmt.str
              "(%d <= stride ==> %s buf stride (off + len) cursor acc == %s)"
              (max 1 need) s whole;
          post;
          hidden = Some (step ^ "_index_frame");
        }
  | None -> None

let of_fn ~ox ~binders fns (f : Ir.fn) =
  if ox then None
  else
    match of_short fns f with
    | Some s -> Some s
    | None -> of_long ~binders fns f

let proved fns f = Option.is_some (shape fns f)

(* [inv] where it is of a state that holds [acc] and [cursor]. *)
let kept spec ~names ~after kept =
  let inv =
    match spec with
    | Some inv when List.mem "acc" names && List.mem "cursor" names -> [ inv ]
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
  | Some inv ->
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

let spec_text ~codec ~step =
  Fmt.str
    {|module S = %s.Visitor
module SP = %s.StepProof
module FP = %s.FramesProof

(* The walk of the [len] bytes at [off], which %s.StepProof proves is what
   the parser 3d.exe writes answers on them, handed to the visitor. *)
let frame (buf:P.buf) (acc:S.t) (off len:P.int) : S.t =
  %s_within buf (P.length buf) off len acc

(* [frame] folded over the slots of [stride] bytes from [cursor] that end
   by [stop], in order. *)
let rec slots (buf:P.buf) (stride:pos) (stop cursor:int) (acc:S.t)
  : Tot S.t (decreases ((if cursor + stride <= stop then stop - cursor else 0) <: nat)) =
  if 0 <= cursor && cursor + stride <= stop && stop <= P.length buf
  then slots buf stride stop (cursor + stride) (frame buf acc cursor stride)
  else acc

|}
    codec codec codec codec step

let long_lemma step ~need ~ahead =
  let sl = long_name step and loads = loads ahead in
  Fmt.str
    {|let rec slots_long_is (buf:P.buf) (stride:P.int{stride >= %d}) (stop cursor:int) (acc:S.t)
  : Lemma (ensures %s buf stride stop cursor acc == slots buf stride stop cursor acc)
          (decreases ((if cursor + stride <= stop then stop - cursor else 0) <: nat))
  = if 0 <= cursor && cursor + stride <= stop && stop <= P.length buf then begin
      let next = %s_index_frame buf (P.length buf) true cursor stride acc%s in
      FP.frame_is_within buf (P.length buf) true cursor stride acc%s;
      assert (next == frame buf acc cursor stride);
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
    (max 1 need) sl step loads loads sl sl sl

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

let theorem ~codec fns =
  match
    List.filter_map (shape fns) (List.of_seq (Hashtbl.to_seq_values fns))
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
      Fmt.kstr Option.some
        "%s#push-options \"--fuel 2 --ifuel 1\"\n\
         %s%s#pop-options\n\n\
         (* The loop over slots answers the parse of each slot in order, \
         folded. *)\n\
         let %s_frames_is_3d (buf:P.buf) (off len stride:P.int) (init:S.t)\n\
        \  : Lemma (requires %s_frames_pre buf off len stride init)\n\
        \          (ensures %s_frames buf off len stride init ==\n\
        \                   slots buf stride (off + len) off init)\n\
        \  = %s\n"
        (spec_text ~codec ~step)
        (long_lemma step ~need ~ahead)
        (if need = 0 then "" else short_lemma step)
        step step step proof
  | _ -> None
