open Types

(* As OCaml writes it: 3D has no {!Types.Previous} to print. *)
let pp_expr = Arith_3d.pp

type _ t =
  | Sum : int expr -> int t
  | Min : int expr -> int t
  | Max : int expr -> int t
  | Count : bool expr -> int t
  | Any : bool expr -> bool t
  | All : bool expr -> bool t
  | Pair : 'a t * 'b t -> ('a * 'b) t

let sum e = Sum e
let min e = Min e
let max e = Max e
let count e = Count e
let any e = Any e
let all e = All e
let pair a b = Pair (a, b)

let rec pp : type a. Format.formatter -> a t -> unit =
 fun ppf -> function
  | Sum e -> Fmt.pf ppf "@[sum %a@]" pp_expr e
  | Min e -> Fmt.pf ppf "@[min %a@]" pp_expr e
  | Max e -> Fmt.pf ppf "@[max %a@]" pp_expr e
  | Count e -> Fmt.pf ppf "@[count %a@]" pp_expr e
  | Any e -> Fmt.pf ppf "@[any %a@]" pp_expr e
  | All e -> Fmt.pf ppf "@[all %a@]" pp_expr e
  | Pair (a, b) -> Fmt.pf ppf "@[pair (%a)@ (%a)@]" pp a pp b

(* {1 Ranges}

   Every value a reduction computes stays strictly inside [-2^61, 2^61], so
   OCaml's 63-bit [int] and Rust's [i64] compute it exactly, with the same
   answer. *)

let limit = 1 lsl 61

let as_int : type a. a expr -> int expr option = function
  | Int _ as e -> Some e
  | Ref (I, _) as e -> Some e
  | Param_ref _ as e -> Some e
  | Sizeof _ as e -> Some e
  | Sizeof_this as e -> Some e
  | Field_pos as e -> Some e
  | Add _ as e -> Some e
  | Sub _ as e -> Some e
  | Mul _ as e -> Some e
  | Div _ as e -> Some e
  | Mod _ as e -> Some e
  | Land _ as e -> Some e
  | Lor _ as e -> Some e
  | Lxor _ as e -> Some e
  | Lnot _ as e -> Some e
  | Lsl _ as e -> Some e
  | Lsr _ as e -> Some e
  | Cast _ as e -> Some e
  | If_then_else _ as e -> Some e
  | Previous _ as e -> Some e
  | _ -> None

let as_bool : type a. a expr -> bool expr option = function
  | Bool _ as e -> Some e
  | Eq _ as e -> Some e
  | Ne _ as e -> Some e
  | Lt _ as e -> Some e
  | Le _ as e -> Some e
  | Gt _ as e -> Some e
  | Ge _ as e -> Some e
  | And _ as e -> Some e
  | Or _ as e -> Some e
  | Not _ as e -> Some e
  | _ -> None

let refuse fmt = Fmt.kstr (fun s -> invalid_arg ("Wire.Reduce: " ^ s)) fmt

let rec field_range : type a. a typ -> (int * int) option = function
  | Uint8 -> Some (0, 0xFF)
  | Uint16 _ -> Some (0, 0xFFFF)
  | Uint32 _ when Sys.int_size > 32 -> Some (0, UInt32.mask32)
  | Bits { width; _ } when width < 31 || Sys.int_size > 32 ->
      Some (0, (1 lsl width) - 1)
  | Map { inner; _ } -> field_range inner
  | Where { inner; _ } -> field_range inner
  | Enum { base; _ } -> field_range base
  | _ -> None

let fields (s : struct_) =
  List.filter_map
    (fun (Field f) ->
      match f.field_name with
      | None -> None
      | Some n -> Option.map (fun r -> (n, r)) (field_range f.field_typ))
    s.fields

let inside e (lo, hi) =
  if lo <= -limit || hi >= limit then
    refuse "%a can leave the 63-bit integer" pp_expr e
  else (lo, hi)

let nonnegative e (lo, _) =
  if lo < 0 then refuse "%a reads a value that can be negative" pp_expr e

(* The smallest [2^k - 1] at or above [n >= 0]. *)
let ones n =
  let rec go m = if m >= n then m else go ((2 * m) + 1) in
  go 0

(* [closed] is true for the value of [Previous] for the first record, which
   reads no field. [lagged] is true under a [Previous]. *)
let rec range ~closed ~lagged ~field (e : int expr) : int * int =
  let r = range ~closed ~lagged ~field in
  let both a b f =
    let ra = r a and rb = r b in
    f ra rb
  in
  match e with
  | Int n -> inside e (n, n)
  | Ref (I, n) -> (
      if closed then refuse "the first value of %a reads a field" pp_expr e;
      match field n with
      | Some x -> x
      | None ->
          refuse
            "%S is not an integer field of at most 32 bits at the top of the \
             codec"
            n)
  | Add (a, b) ->
      both a b (fun (l1, h1) (l2, h2) -> inside e (l1 + l2, h1 + h2))
  | Sub (a, b) ->
      both a b (fun (l1, h1) (l2, h2) -> inside e (l1 - h2, h1 - l2))
  | Mul (a, b) ->
      both a b (fun (l1, h1) (l2, h2) ->
          let big x = abs x >= 1 lsl 31 in
          if big l1 || big h1 || big l2 || big h2 then
            refuse "%a can leave the 63-bit integer" pp_expr e;
          let ps = [ l1 * l2; l1 * h2; h1 * l2; h1 * h2 ] in
          inside e
            ( List.fold_left Stdlib.min max_int ps,
              List.fold_left Stdlib.max min_int ps ))
  | Div (a, b) ->
      both a b (fun ra rb ->
          nonnegative e ra;
          nonnegative e rb;
          (0, snd ra))
  | Mod (a, b) ->
      both a b (fun ra rb ->
          nonnegative e ra;
          nonnegative e rb;
          (0, Stdlib.max 0 (Stdlib.min (snd ra) (snd rb - 1))))
  | Land (a, b) ->
      both a b (fun ra rb ->
          nonnegative e ra;
          nonnegative e rb;
          (0, Stdlib.min (snd ra) (snd rb)))
  | Lor (a, b) | Lxor (a, b) ->
      both a b (fun ra rb ->
          nonnegative e ra;
          nonnegative e rb;
          (0, ones (Stdlib.max (snd ra) (snd rb))))
  | Lsl (a, Int k) when k >= 0 && k < 62 ->
      let ra = r a in
      nonnegative e ra;
      if snd ra > (limit - 1) asr k then
        refuse "%a can leave the 63-bit integer" pp_expr e;
      (fst ra lsl k, snd ra lsl k)
  | Lsl _ -> refuse "%a shifts by other than a constant below 62" pp_expr e
  | Lsr (a, b) ->
      both a b (fun ra (lo, hi) ->
          nonnegative e ra;
          if lo < 0 || hi > 62 then
            refuse "%a shifts by a distance outside 0 to 62" pp_expr e;
          (0, snd ra))
  | Cast (w, a) -> (
      let ra = r a in
      match w with
      | `U64 -> ra
      | `U8 | `U16 | `U32 ->
          nonnegative e ra;
          let m =
            match w with `U8 -> 0xFF | `U16 -> 0xFFFF | _ -> UInt32.mask32
          in
          (0, Stdlib.min (snd ra) m))
  | If_then_else (c, a, b) ->
      cond ~closed ~lagged ~field c;
      both a b (fun (l1, h1) (l2, h2) -> (Stdlib.min l1 l2, Stdlib.max h1 h2))
  | Previous (first, a) ->
      if closed || lagged then refuse "%a is a previous under another" pp_expr e;
      let l1, h1 = range ~closed:true ~lagged:true ~field first in
      let l2, h2 = range ~closed ~lagged:true ~field a in
      (Stdlib.min l1 l2, Stdlib.max h1 h2)
  | Lnot _ -> refuse "%a: lnot, whose value is negative" pp_expr e
  | Param_ref _ | Sizeof _ | Sizeof_this | Field_pos ->
      refuse "%a reads what a reduction does not: only fields" pp_expr e

and cond ~closed ~lagged ~field (e : bool expr) =
  let c = cond ~closed ~lagged ~field
  and r e = range ~closed ~lagged ~field e in
  let compare : type a. a expr -> a expr -> unit =
   fun a b ->
    match (as_int a, as_int b, as_bool a, as_bool b) with
    | Some a, Some b, _, _ ->
        ignore (r a);
        ignore (r b)
    | _, _, Some a, Some b ->
        c a;
        c b
    | _ -> refuse "%a compares what is not an integer" pp_expr e
  in
  let order : type a. a expr -> a expr -> unit =
   fun a b ->
    match (as_int a, as_int b) with
    | Some a, Some b ->
        ignore (r a);
        ignore (r b)
    | _ -> refuse "%a orders what is not an integer" pp_expr e
  in
  match e with
  | Bool _ -> ()
  | Eq (a, b) -> compare a b
  | Ne (a, b) -> compare a b
  | Lt (a, b) -> order a b
  | Le (a, b) -> order a b
  | Gt (a, b) -> order a b
  | Ge (a, b) -> order a b
  | And (a, b) | Or (a, b) ->
      c a;
      c b
  | Not a -> c a
  | Ref _ -> .

let int_range ~field e = range ~closed:false ~lagged:false ~field e
let check_int ~field e = ignore (int_range ~field e)
let check_cond ~field e = cond ~closed:false ~lagged:false ~field e

let rec check : type a. field:(string -> (int * int) option) -> a t -> unit =
 fun ~field -> function
  | Sum e | Min e | Max e -> check_int ~field e
  | Count e | Any e | All e -> check_cond ~field e
  | Pair (a, b) ->
      check ~field a;
      check ~field b

(* {1 What a reduction reads} *)

let rec refs : type a. a expr -> string list -> string list =
 fun e acc ->
  match e with
  | Ref (_, n) -> if List.mem n acc then acc else acc @ [ n ]
  | Add (a, b)
  | Sub (a, b)
  | Mul (a, b)
  | Div (a, b)
  | Mod (a, b)
  | Land (a, b)
  | Lor (a, b)
  | Lxor (a, b)
  | Lsl (a, b)
  | Lsr (a, b)
  | Previous (a, b) ->
      refs b (refs a acc)
  | Eq (a, b) -> refs b (refs a acc)
  | Ne (a, b) -> refs b (refs a acc)
  | Lt (a, b) -> refs b (refs a acc)
  | Le (a, b) -> refs b (refs a acc)
  | Gt (a, b) -> refs b (refs a acc)
  | Ge (a, b) -> refs b (refs a acc)
  | And (a, b) | Or (a, b) -> refs b (refs a acc)
  | Not a -> refs a acc
  | Lnot a | Cast (_, a) -> refs a acc
  | If_then_else (c, a, b) -> refs b (refs a (refs c acc))
  | _ -> acc

let rec fields_read : type a. a t -> string list -> string list =
 fun r acc ->
  match r with
  | Sum e | Min e | Max e -> refs e acc
  | Count e | Any e | All e -> refs e acc
  | Pair (a, b) -> fields_read b (fields_read a acc)

let reads r = fields_read r []

(* The [Previous] nodes of [e], in the order {!eval} numbers them. *)
let rec lags : type a.
    a expr -> (int expr * int expr) list -> (int expr * int expr) list =
 fun e acc ->
  match e with
  | Previous (first, a) -> acc @ [ (first, a) ]
  | Add (a, b)
  | Sub (a, b)
  | Mul (a, b)
  | Div (a, b)
  | Mod (a, b)
  | Land (a, b)
  | Lor (a, b)
  | Lxor (a, b)
  | Lsl (a, b)
  | Lsr (a, b) ->
      lags b (lags a acc)
  | Eq (a, b) -> lags b (lags a acc)
  | Ne (a, b) -> lags b (lags a acc)
  | Lt (a, b) -> lags b (lags a acc)
  | Le (a, b) -> lags b (lags a acc)
  | Gt (a, b) -> lags b (lags a acc)
  | Ge (a, b) -> lags b (lags a acc)
  | And (a, b) | Or (a, b) -> lags b (lags a acc)
  | Not a -> lags a acc
  | Lnot a | Cast (_, a) -> lags a acc
  | If_then_else (c, a, b) -> lags b (lags a (lags c acc))
  | _ -> acc

let rec previous : type a.
    a t -> (int expr * int expr) list -> (int expr * int expr) list =
 fun r acc ->
  match r with
  | Sum e | Min e | Max e -> lags e acc
  | Count e | Any e | All e -> lags e acc
  | Pair (a, b) -> previous b (previous a acc)

let previous r = previous r []
let lagged e = lags e [] <> []
let outside e = if lagged e then previous_outside ()

(* {1 Evaluation}

   A reduction is compiled once into closures over the values of the fields
   it reads, [v], and of its [Previous] nodes, [p], each an [int array]. A
   division or a remainder by zero is [0]. *)

let div a b = if b = 0 then 0 else a / b
let rem a b = if b = 0 then 0 else a mod b

type env = { index : string -> int; lag : int ref }

(* [e] as a closure; the [k]-th [Previous] node, numbered in the order of
   {!lags}, reads [p.(k)]. *)
let rec int_c env (e : int expr) : int array -> int array -> int =
  let r = int_c env in
  let bin f a b =
    let a = r a in
    let b = r b in
    fun v p -> f (a v p) (b v p)
  in
  match e with
  | Int n -> fun _ _ -> n
  | Ref (I, n) ->
      let i = env.index n in
      fun v _ -> v.(i)
  | Add (a, b) -> bin ( + ) a b
  | Sub (a, b) -> bin ( - ) a b
  | Mul (a, b) -> bin ( * ) a b
  | Div (a, b) -> bin div a b
  | Mod (a, b) -> bin rem a b
  | Land (a, b) -> bin ( land ) a b
  | Lor (a, b) -> bin ( lor ) a b
  | Lxor (a, b) -> bin ( lxor ) a b
  | Lsl (a, b) -> bin ( lsl ) a b
  | Lsr (a, b) -> bin ( lsr ) a b
  | Cast (`U8, a) ->
      let a = r a in
      fun v p -> a v p land 0xFF
  | Cast (`U16, a) ->
      let a = r a in
      fun v p -> a v p land 0xFFFF
  | Cast (`U32, a) ->
      let a = r a in
      fun v p -> a v p land UInt32.mask32
  | Cast (`U64, a) -> r a
  | If_then_else (c, a, b) ->
      let c = bool_c env c in
      let a = r a in
      let b = r b in
      fun v p -> if c v p then a v p else b v p
  | Previous _ ->
      let k = !(env.lag) in
      incr env.lag;
      fun _ p -> p.(k)
  | _ -> assert false

and bool_c env (e : bool expr) : int array -> int array -> bool =
  let b = bool_c env and r = int_c env in
  let cmp : type a. (int -> int -> bool) -> a expr -> a expr -> _ =
   fun f x y ->
    match (as_int x, as_int y, as_bool x, as_bool y) with
    | Some x, Some y, _, _ ->
        let x = r x in
        let y = r y in
        fun v p -> f (x v p) (y v p)
    | _, _, Some x, Some y ->
        let x = b x in
        let y = b y in
        fun v p -> f (Bool.to_int (x v p)) (Bool.to_int (y v p))
    | _ -> assert false
  in
  match e with
  | Bool c -> fun _ _ -> c
  | Eq (x, y) -> cmp Int.equal x y
  | Ne (x, y) -> cmp (fun a b -> not (Int.equal a b)) x y
  | Lt (x, y) -> cmp ( < ) x y
  | Le (x, y) -> cmp ( <= ) x y
  | Gt (x, y) -> cmp ( > ) x y
  | Ge (x, y) -> cmp ( >= ) x y
  | And (x, y) ->
      let x = b x in
      let y = b y in
      fun v p -> x v p && y v p
  | Or (x, y) ->
      let x = b x in
      let y = b y in
      fun v p -> x v p || y v p
  | Not x ->
      let x = b x in
      fun v p -> not (x v p)
  | Ref _ -> .

let rec combine : type a. env -> a t -> int array -> int array -> a -> a =
 fun env r ->
  match r with
  | Sum e ->
      let e = int_c env e in
      fun v p acc -> acc + e v p
  | Min e ->
      let e = int_c env e in
      fun v p acc -> Stdlib.min acc (e v p)
  | Max e ->
      let e = int_c env e in
      fun v p acc -> Stdlib.max acc (e v p)
  | Count e ->
      let e = bool_c env e in
      fun v p acc -> if e v p then acc + 1 else acc
  | Any e ->
      let e = bool_c env e in
      fun v p acc -> acc || e v p
  | All e ->
      let e = bool_c env e in
      fun v p acc -> acc && e v p
  | Pair (a, b) ->
      let a = combine env a in
      let b = combine env b in
      fun v p (x, y) -> (a v p x, b v p y)

let rec init : type a. a t -> a = function
  | Sum _ -> 0
  | Count _ -> 0
  | Min _ -> max_int
  | Max _ -> min_int
  | Any _ -> false
  | All _ -> true
  | Pair (a, b) -> (init a, init b)

let window_end buf off len =
  if off < 0 || len < 0 || len > Bytes.length buf - off then -1 else off + len

let check_places ~op stride offs lens =
  match (stride, offs, lens) with
  | Some s, _, _ when s <= 0 ->
      Fmt.invalid_arg "%s: stride %d is not positive" op s
  | Some _, Some _, _ | Some _, _, Some _ ->
      Fmt.invalid_arg "%s: stride is given with offs" op
  | _, Some o, Some l when Array.length o <> Array.length l ->
      Fmt.invalid_arg "%s: offs and lens differ in length" op
  | _, Some _, None | _, None, Some _ ->
      Fmt.invalid_arg "%s: offs and lens are given together" op
  | _ -> ()

(* The records of [buf] where [stride], [offs] and [lens] place them, each
   accepted by [accept] and folded by [step] from [init], or the first
   refused. *)
let walk ~accept ~refuse ~step ~init buf stride offs lens =
  let length = Bytes.length buf in
  match (stride, offs, lens) with
  | Some stride, _, _ ->
      let n = length / stride in
      let rec go acc i =
        if i = n then Ok acc
        else
          let off = i * stride in
          if accept buf off (off + stride) >= 0 then
            go (step acc off (off + stride)) (i + 1)
          else Error (refuse buf off stride, acc)
      in
      go init 0
  | None, Some offs, Some lens ->
      let rec go acc i =
        if i = Array.length offs then Ok acc
        else
          let off = offs.(i) and len = lens.(i) in
          let stop = window_end buf off len in
          if stop >= 0 && accept buf off stop >= 0 then
            go (step acc off stop) (i + 1)
          else Error (refuse buf off len, acc)
      in
      go init 0
  | _ ->
      let rec go acc off =
        if off >= length then Ok acc
        else
          let e = accept buf off length in
          if e <= off then Error (refuse buf off (length - off), acc)
          else go (step acc off length) e
      in
      go init 0

let over ?stride ?offs ?lens r ~op ~struct_ ~accept ~refuse ~read =
  let fields = fields struct_ in
  check ~field:(fun n -> List.assoc_opt n fields) r;
  check_places ~op stride offs lens;
  let names = Array.of_list (reads r) in
  let index n =
    let rec go i = if names.(i) = n then i else go (i + 1) in
    go 0
  in
  let readers = Array.map read names in
  let combine = combine { index; lag = Stdlib.ref 0 } r in
  let lagged = Array.of_list (previous r) in
  let firsts =
    Array.map
      (fun (first, _) -> int_c { index; lag = Stdlib.ref 0 } first [||] [||])
      lagged
  in
  let lags =
    Array.map (fun (_, e) -> int_c { index; lag = Stdlib.ref 0 } e) lagged
  in
  fun buf ->
    let v = Array.make (Array.length names) 0 in
    let p = Array.copy firsts in
    let step acc off stop =
      Array.iteri (fun i rd -> v.(i) <- rd buf off stop) readers;
      let acc = combine v p acc in
      Array.iteri (fun k e -> p.(k) <- e v p) lags;
      acc
    in
    walk ~accept ~refuse ~step ~init:(init r) buf stride offs lens
