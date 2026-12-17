(* prove.exe, the process side of proofs/fstar-gen/prove.sh:

     prove.exe 3d EVERPARSE            print EverParse's 3D compiler in
                                       EVERPARSE/bin, found as Wire_3d finds it
     prove.exe share JOBS              print the megabytes each of JOBS
                                       commands at a time may hold
     prove.exe run SECONDS MB LABEL CMD
                                       run CMD in a process group of its own
     prove.exe prune ROOT USED...      remove from ROOT every entry no USED
                                       file lists

   [share] is three quarters of the physical memory, split between JOBS: the
   rest is left to the build around the proofs.

   [run] prints LABEL, CMD's wall and user time and the peak resident memory
   of the children (F* and the Z3 it runs) on stderr, and exits with CMD's
   code. The group's memory and CPU are read each second. Once it has spent
   more than SECONDS of CPU, which a loaded machine does not stretch as it
   does the wall time, it is killed and the run fails with "timeout" and code
   124; once it holds more than MB megabytes (0: no bound), it is killed and
   the run fails with "memory" and code 125, so one module that grows past
   its share fails on its own instead of taking the machine down. A group
   whose memory and CPU cannot be read fails the same way at once.

   [prune] reads the USED files, one path relative to ROOT per line, keeps
   each listed entry and the directories on the way to it, and removes the
   rest of ROOT. *)

external children_maxrss : unit -> float = "wire_fstar_children_maxrss"
external physical_memory : unit -> float = "wire_fstar_physical_memory"
external page_size : unit -> int = "wire_fstar_page_size"
external clock_ticks : unit -> int = "wire_fstar_clock_ticks"

let executable path =
  try
    Unix.access path [ Unix.X_OK ];
    not (Sys.is_directory path)
  with Unix.Unix_error _ | Sys_error _ -> false

let three_d everparse =
  let bin = Filename.concat everparse "bin" in
  let getenv = function "PATH" -> Some bin | _ -> None in
  match
    Wire_3d.Private.tool ~win32:false ~getenv ~executable "everparse-3d.exe"
  with
  | Some exe -> print_endline exe
  | None ->
      Fmt.epr "prove.exe: no 3D compiler in %s@." bin;
      exit 1

let code = function
  | Unix.WEXITED n -> n
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> 128 + n

let share jobs =
  let jobs = max 1 jobs in
  Fmt.pr "%.0f@." (physical_memory () *. 0.75 /. float jobs)

let words s = String.split_on_char ' ' s |> List.filter (( <> ) "")
let err fmt = Fmt.kstr (fun s -> Error s) fmt
let map2 f a b = match (a, b) with Some a, Some b -> Some (f a b) | _ -> None

(* What the processes of a group hold: resident megabytes, and seconds of
   CPU. *)
type usage = { mb : float; cpu : float }

let none = { mb = 0.; cpu = 0. }
let add a b = { mb = a.mb +. b.mb; cpu = a.cpu +. b.cpu }

(* The group, resident pages and CPU ticks of process [pid], from
   /proc/PID/stat: [None] once the process has gone. The fields after the
   command name, which may hold spaces, start at the state: the group is the
   3rd, the user and system ticks of the process the 12th and 13th, those of
   the children it has waited for the 14th and 15th, the resident pages the
   22nd. *)
let proc_stat pid =
  let file = Fmt.str "/proc/%s/stat" pid in
  match In_channel.with_open_bin file In_channel.input_all with
  | exception Sys_error _ -> Ok None
  | stat -> (
      let fields =
        match String.rindex_opt stat ')' with
        | Some i -> words (String.sub stat (i + 1) (String.length stat - i - 1))
        | None -> []
      in
      let field n = Option.bind (List.nth_opt fields n) int_of_string_opt in
      match
        ( field 2,
          field 21,
          List.map field [ 11; 12; 13; 14 ]
          |> List.fold_left (map2 ( + )) (Some 0) )
      with
      | Some group, Some pages, Some ticks -> Ok (Some (group, pages, ticks))
      | _ -> err "%s: %S" file stat)

let proc_usage pgid =
  let page = page_size () and tick = clock_ticks () in
  if page <= 0 then Error "no page size"
  else if tick <= 0 then Error "no clock ticks"
  else
    Array.fold_left
      (fun acc pid ->
        match acc with
        | Error _ -> acc
        | Ok usage -> (
            match int_of_string_opt pid with
            | None -> acc
            | Some _ -> (
                match proc_stat pid with
                | Ok (Some (group, pages, ticks)) when group = pgid ->
                    Ok
                      (add usage
                         {
                           mb = float (pages * page) /. 1048576.;
                           cpu = float ticks /. float tick;
                         })
                | Ok _ -> acc
                | Error _ as e -> e)))
      (Ok none) (Sys.readdir "/proc")

(* ps's CPU time, [[DD-]HH:]MM:SS[.FF], in seconds. *)
let cpu_seconds s =
  let days, clock =
    match String.index_opt s '-' with
    | Some i ->
        ( int_of_string_opt (String.sub s 0 i),
          String.sub s (i + 1) (String.length s - i - 1) )
    | None -> (Some 0, s)
  in
  let clock =
    List.fold_left
      (fun acc part ->
        map2 (fun acc x -> (acc *. 60.) +. x) acc (float_of_string_opt part))
      (Some 0.)
      (String.split_on_char ':' clock)
  in
  map2 (fun days clock -> (float days *. 86400.) +. clock) days clock

let ps_usage pgid =
  match
    Unix.open_process_args_in "ps"
      [| "ps"; "-A"; "-o"; "pgid="; "-o"; "rss="; "-o"; "time=" |]
  with
  | exception Unix.Unix_error (e, _, _) -> err "ps: %s" (Unix.error_message e)
  | ic -> (
      let usage =
        List.fold_left
          (fun acc line ->
            match (acc, words line) with
            | Error _, _ | _, [] -> acc
            | Ok usage, [ g; rss; time ] -> (
                match
                  (int_of_string_opt g, int_of_string_opt rss, cpu_seconds time)
                with
                | Some g, Some rss, Some cpu ->
                    Ok
                      (if g = pgid then
                         add usage { mb = float rss /. 1024.; cpu }
                       else usage)
                | _ -> err "ps printed %S" line)
            | Ok _, _ -> err "ps printed %S" line)
          (Ok none)
          (In_channel.input_lines ic)
      in
      match (Unix.close_process_in ic, usage) with
      | WEXITED 0, usage -> usage
      | _ -> Error "ps failed")

(* What the processes of group [pgid] hold: from /proc where the system has
   it, else as ps prints it. A reading that cannot be had is an error, never
   a group of no memory or no CPU. *)
let group_usage pgid =
  if Sys.file_exists "/proc/self/stat" then proc_usage pgid else ps_usage pgid

let rec waitpid flags pid =
  try Unix.waitpid flags pid
  with Unix.Unix_error (EINTR, _, _) -> waitpid flags pid

let rec sleep s =
  try Unix.sleepf s with Unix.Unix_error (EINTR, _, _) -> sleep s

type ended =
  | Exited of Unix.process_status
  | Timeout
  | Memory of float
  | Unmeasured of string

(* Wait for [pid], every 50 ms, and read its group's memory and CPU every
   second. *)
let watch ~limit ~bound pid =
  let kill () =
    try Unix.kill (-pid) Sys.sigkill with Unix.Unix_error _ -> ()
  in
  let rec loop next =
    match waitpid [ WNOHANG ] pid with
    | 0, _ -> (
        let now = Unix.gettimeofday () in
        let over =
          if now >= next then
            match group_usage pid with
            | Ok { cpu; _ } when cpu > limit -> Some Timeout
            | Ok { mb; _ } when bound > 0. && mb > bound -> Some (Memory mb)
            | Ok _ -> None
            | Error e -> Some (Unmeasured e)
          else None
        in
        match over with
        | Some ended ->
            kill ();
            ignore (waitpid [] pid);
            ended
        | None ->
            sleep 0.05;
            loop (if now >= next then now +. 1. else next))
    | _, status -> Exited status
  in
  loop (Unix.gettimeofday ())

let run limit bound label cmd =
  let start = Unix.gettimeofday () in
  let pid =
    match Unix.fork () with
    | 0 -> (
        try
          ignore (Unix.setsid ());
          Unix.execvp (List.hd cmd) (Array.of_list cmd)
        with Unix.Unix_error (e, _, _) ->
          Fmt.epr "%s: %s@." (List.hd cmd) (Unix.error_message e);
          Unix._exit 127)
    | pid -> pid
  in
  let ended = watch ~limit ~bound pid in
  let wall = Unix.gettimeofday () -. start in
  let rc, status =
    match ended with
    | Timeout -> (124, "timeout")
    | Memory mb -> (125, Fmt.str "memory: %.0fMB, over %.0fMB" mb bound)
    | Unmeasured e -> (125, Fmt.str "memory: unread, %s" e)
    | Exited status ->
        let rc = code status in
        (rc, Fmt.str "rc %d" rc)
  in
  Fmt.epr "%s: wall %.1fs user %.1fs maxrss %.0fMB %s@." label wall
    (Unix.times ()).tms_cutime (children_maxrss ()) status;
  exit rc

let rec remove path =
  match (Unix.lstat path).st_kind with
  | S_DIR ->
      Array.iter (fun e -> remove (Filename.concat path e)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path

let read_lines file =
  In_channel.with_open_text file In_channel.input_lines
  |> List.filter (fun l -> l <> "")

let prune root used =
  let keep = List.concat_map read_lines used in
  let under dir p = String.starts_with ~prefix:(dir ^ "/") p in
  let rec walk rel =
    let path = if rel = "" then root else Filename.concat root rel in
    Array.iter
      (fun e ->
        let rel = if rel = "" then e else rel ^ "/" ^ e in
        if List.mem rel keep then ()
        else if List.exists (under rel) keep then walk rel
        else remove (Filename.concat root rel))
      (Sys.readdir path)
  in
  if Sys.file_exists root then walk ""

let () =
  match Array.to_list Sys.argv with
  | [ _; "3d"; everparse ] -> three_d everparse
  | [ _; "share"; jobs ] -> share (int_of_string jobs)
  | _ :: "run" :: limit :: bound :: label :: (_ :: _ as cmd) ->
      run (float_of_string limit) (float_of_string bound) label cmd
  | _ :: "prune" :: root :: used -> prune root used
  | _ ->
      Fmt.epr
        "usage: prove.exe 3d EVERPARSE | prove.exe share JOBS | prove.exe run \
         SECONDS MB LABEL CMD... | prove.exe prune ROOT USED...@.";
      exit 2
