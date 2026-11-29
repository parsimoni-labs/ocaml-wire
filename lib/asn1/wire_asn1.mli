(** The everparse-asn1 pipeline.

    [Wire_asn1] is to [everparse-asn1.exe] what [Wire_3d] is to
    [everparse-3d.exe]: it writes the [.asn] modules {!Wire.Asn1.project} gives,
    runs everparse-asn1 on them to produce verified C validators, parsers and
    DER writers. See docs/asn1.md. *)

val tool : unit -> string option
(** [tool ()] is the path of [everparse-asn1.exe], found as [everparse-3d.exe]
    is ({!Wire_3d.locate_3d_exe}): the first one in the directories of [PATH],
    else the one in [.local/everparse/bin] under [HOME], then under
    [USERPROFILE]. [None] when it is in none of them. *)

val run_everparse :
  ?quiet:bool -> outdir:string -> Wire.Asn1.schema list -> unit
(** [run_everparse ?quiet ~outdir ss] runs everparse-asn1 on the [.asn] file of
    each schema of [ss] in [outdir], with its [--root] types, each in a job of
    the pool {!Wire_3d.run} runs EverParse in, and copies into [outdir] the F*
    modules it writes and the C it extracts from them, [<M>.c] and [<M>.h],
    uncompiled. F* verifies both modules of each schema, with the F*, Z3 and
    verified libraries under [EVERPARSE_HOME], which defaults to the prefix the
    tool is installed in. Each job's output, its last line
    [<name>: verified in <n>s], is shown as {!Wire_3d.run} shows it: only for a
    failed job if [quiet] (the default), else for every job once all have
    succeeded.

    Raises [Failure] if the tool is missing, or naming each schema it refuses or
    F* does not verify, with its output. *)

val run : ?quiet:bool -> outdir:string -> Wire.Asn1.schema list -> unit
(** [run ?quiet ~outdir ss] writes the [.asn] files of [ss] in [outdir], then
    runs {!run_everparse}. *)
