(* CLCW polling: the word stream and the anomaly check, the words folded by
   Wire's [View.fold], or one word checked by [View.check] and its fields read
   from the view with [View.get]. *)

module C = Wire.Codec
module V = Wire.View

let word_size = Wire.Codec.min_size Space.clcw_codec
let cf_report = Space.bf_cw_report
let cf_lockout = Space.bf_cw_lockout
let cf_wait = Space.bf_cw_wait
let cf_retransmit = Space.bf_cw_retransmit

(* The anomalies the check counts, each kind on words of its own: wait on
   every 61st word, retransmit on every 97th, lockout on every 211th, and a
   report value that skips one on every 127th, so that each test of the check
   meets words that fail it. *)
let generate_stream n =
  let buf = Bytes.create (n * word_size) in
  let report = ref 0 in
  let flag b = if b then 1 else 0 in
  for i = 0 to n - 1 do
    let off = i * word_size in
    if i mod 127 = 126 then incr report;
    C.encode Space.clcw_codec
      {
        Space.clcw_default with
        Space.wait = flag (i mod 61 = 60);
        retransmit = flag (i mod 97 = 96);
        lockout = flag (i mod 211 = 210);
        report = !report land 0xFF;
      }
      buf ~off;
    incr report
  done;
  buf

let detect_anomaly ~lockout ~wait ~retransmit ~report anomalies expected_seq =
  let expected_report = !expected_seq land 0xFF in
  if lockout <> 0 || wait <> 0 || retransmit <> 0 || report <> expected_report
  then incr anomalies;
  expected_seq := (report + 1) land 0xFF

type state = {
  buf : bytes;
  anomalies : int ref;
  expected_seq : int ref;
  step_once : unit -> unit;
  reset_cycle : unit -> unit;
}

let state buf =
  let n_words = Bytes.length buf / word_size in
  let anomalies = ref 0 in
  let expected_seq = ref 0 in
  let process_word buf off =
    match V.check Space.clcw_codec buf ~off with
    | Ok v ->
        detect_anomaly ~lockout:(V.get v cf_lockout) ~wait:(V.get v cf_wait)
          ~retransmit:(V.get v cf_retransmit) ~report:(V.get v cf_report)
          anomalies expected_seq
    | Error _ -> incr anomalies
  in
  let step_once, reset_cycle =
    Bench_lib.cycling ~data:buf ~n_items:n_words ~size:word_size process_word
  in
  { buf; anomalies; expected_seq; step_once; reset_cycle }

let reset state =
  state.reset_cycle ();
  state.anomalies := 0;
  state.expected_seq := 0

let step state () = state.step_once ()

(* The fold of the four fields the poll reads, the fields found in the codec
   once. *)
let poll =
  V.fold Space.clcw_codec C.[ cf_lockout; cf_wait; cf_retransmit; cf_report ]

let run_all state =
  let f (anomalies, expected) lockout wait retransmit report =
    let anomalies =
      if lockout <> 0 || wait <> 0 || retransmit <> 0 || report <> expected then
        anomalies + 1
      else anomalies
    in
    (anomalies, (report + 1) land 0xFF)
  in
  match poll state.buf ~init:(0, 0) ~f with
  | Ok (anomalies, _) | Error (_, (anomalies, _)) -> anomalies

(* The word {!Space.clcw_default} encodes, COP-1 in effect on virtual channel
   7, every flag clear, with the four fields a FARM reports. *)
let report ~out n =
  for i = 0 to n - 1 do
    let off = i * word_size in
    C.encode Space.clcw_codec
      {
        Space.clcw_default with
        Space.lockout = ((i land 0xFFF) + 1) lsr 12;
        wait = ((i land 0x3F) + 1) lsr 6;
        retransmit = (i lsr 13) land 1;
        report = i land 0xFF;
      }
      out ~off
  done
