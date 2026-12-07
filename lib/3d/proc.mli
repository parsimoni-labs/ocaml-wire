(** Processes for the EverParse pipeline.

    Running a program without a shell, and a bounded pool of isolated jobs.
    Internal to {!Wire_3d}. *)

val absolute_path : string -> string
(** [absolute_path path] is [path], made absolute against the current directory
    when it is relative. *)

val executable : string -> bool
(** [executable path] is [true] when [path] is a file the process may execute.
*)

val tool :
  ?win32:bool ->
  ?getenv:(string -> string option) ->
  ?executable:(string -> bool) ->
  string ->
  string option
(** [tool ?win32 ?getenv ?executable name] is the first file [name] that
    [executable] accepts: in a directory of [PATH], split on [';'] when [win32]
    and on [':'] otherwise, then in [.local/everparse/bin] under [HOME] and
    under [USERPROFILE]. A variable [getenv] does not know is skipped. [win32],
    [getenv] and [executable] default to those of this process. *)

val get_tool : string -> string
(** [get_tool name] is [tool name]. Raises [Failure] naming [name] and where it
    was looked for when it is nowhere. *)

(** Where a child's standard output and error go. *)
type process_output = Inherit | Dev_null | File of string

val process_status_code : Unix.process_status -> int
(** [process_status_code s] is the exit code of [s], or [128] plus the signal
    number as a shell reports it. *)

val run_process :
  ?output:process_output ->
  cwd:string ->
  string ->
  string list ->
  Unix.process_status
(** [run_process ?output ~cwd exe args] runs [exe] with [args] in [cwd], without
    a shell, and waits for it. The directory changes in the child only. Needs
    [Unix.fork]. *)

val spawn :
  ?env:string array ->
  ?output:process_output ->
  string ->
  string list ->
  Unix.process_status
(** [spawn ?env ?output exe args] runs [exe] with [args] in the current
    directory, without a shell and without [Unix.fork], and waits for it. [env]
    is its environment, by default this process's. *)

val run : ?env:string array -> string -> string list -> int * string
(** [run ?env exe args] is the exit code of {!spawn}[ ?env exe args] and what it
    wrote on its standard output and error. *)

val check_exit : string -> input:string -> Unix.process_status -> unit
(** [check_exit exe ~input status] raises [Failure] naming [exe], [input] and
    the exit code unless [status] is an exit with code 0. *)

val read_file : string -> string
(** [read_file path] is the contents of [path], or [""] when it cannot be read.
*)

val copy_file : src:string -> dst:string -> unit
(** [copy_file ~src ~dst] writes the contents of [src] to [dst]. *)

val rm_rf : string -> unit
(** [rm_rf dir] removes [dir] and the files in it, ignoring errors. *)

val max_jobs : unit -> int
(** [max_jobs ()] is how many jobs {!pool} runs at once: [WIRE_3D_JOBS] when it
    is set, else the smaller of 4 and the number of cores. Raises [Failure] when
    [WIRE_3D_JOBS] is not a positive integer. *)

val pool : (string * (string -> unit)) list -> (string list, string) result
(** [pool jobs] runs each named job of [jobs] in a process of its own and a
    fresh directory of its own, at most {!max_jobs} at once. It is [Ok] of the
    jobs' logs when every job returned, else [Error] naming each job that did
    not, with its log. *)

val pool_in_process :
  (string * (string -> unit)) list -> (string list, string) result
(** [pool_in_process jobs] is {!pool} where there is no [fork]: the jobs run one
    after the other in this process, with the same results. *)

val run_pool : ?quiet:bool -> (string * (string -> unit)) list -> unit
(** [run_pool ?quiet jobs] runs {!pool}[ jobs] and prints every job's log unless
    [quiet] (the default). Raises [Failure] with the error of {!pool}. *)

val verify :
  ?env:string array ->
  outdir:string ->
  name:string ->
  input:string ->
  missing:(string -> string option) ->
  string ->
  string list ->
  unit
(** [verify ?env ~outdir ~name ~input ~missing exe args] runs
    {!run}[ ?env exe args] in a {!pool} job and prints its output, then
    [<name>: <verdict>]: [refused with code <n>] when it exits with [n <> 0],
    [why] when [missing output] is [Some why], else [verified in <s>s]. The
    output and the verdict are also written to [<name>.log] in [outdir], which
    outlives a failed run. Raises [Failure] naming [exe], [input] and the
    verdict unless it is [verified]. *)
