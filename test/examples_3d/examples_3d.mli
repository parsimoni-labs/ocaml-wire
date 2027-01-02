(** The 3D descriptions of the example codecs, and the structs and modules with
    no codec, which project to 3D only. *)

type struct_ := Wire.Private.Everparse.Raw.struct_
type module_ := Wire.Private.Everparse.Raw.module_

(** {1 Codecs} *)

val minimal_struct : struct_
(** [minimal_struct] is the struct of [Demo.minimal_codec]. *)

val all_ints_struct : struct_
(** [all_ints_struct] is the struct of [Demo.all_ints_codec]. *)

val bf8_struct : struct_
(** [bf8_struct] is the struct of [Demo.bf8_codec]. *)

val bf16_struct : struct_
(** [bf16_struct] is the struct of [Demo.bf16_codec]. *)

val bf32_struct : struct_
(** [bf32_struct] is the struct of [Demo.bf32_codec]. *)

val bool_fields_struct : struct_
(** [bool_fields_struct] is the struct of [Demo.bool_fields_codec]. *)

val large_mixed_struct : struct_
(** [large_mixed_struct] is the struct of [Demo.large_mixed_codec]. *)

val mapped_struct : struct_
(** [mapped_struct] is the struct of [Demo.mapped_codec]. *)

val cases_demo_struct : struct_
(** [cases_demo_struct] is the struct of [Demo.cases_demo_codec]. *)

val enum_demo_struct : struct_
(** [enum_demo_struct] is the struct of [Demo.enum_demo_codec]. *)

val constrained_struct : struct_
(** [constrained_struct] is the struct of [Demo.constrained_codec]. *)

val clcw_struct : struct_
(** [clcw_struct] is the struct of [Space.clcw_codec]. *)

val packet_struct : struct_
(** [packet_struct] is the struct of [Space.packet_codec]. *)

val tm_frame_struct : struct_
(** [tm_frame_struct] is the struct of [Space.tm_frame_codec]. *)

val ethernet_struct : struct_
(** [ethernet_struct] is the struct of [Net.ethernet_codec]. *)

val ipv4_struct : struct_
(** [ipv4_struct] is the struct of [Net.ipv4_codec]. *)

val tcp_struct : struct_
(** [tcp_struct] is the struct of [Net.tcp_codec]. *)

val udp_struct : struct_
(** [udp_struct] is the struct of [Net.udp_codec]. *)

(** {1 3D only} *)

val array_struct : struct_
(** [array_struct] is a counted array. *)

val byte_array_struct : struct_
(** [byte_array_struct] is a byte array its length field sizes. *)

val all_bytes_struct : struct_
(** [all_bytes_struct] is a header and the bytes after it, up to the size the
    parameter [total] gives. *)

val all_zeros_struct : struct_
(** [all_zeros_struct] is a value and the padding after it, up to the size the
    parameter [total] gives. *)

val single_elem_struct : struct_
(** [single_elem_struct] is one element in a region its size field gives. *)

val single_elem_at_most_struct : struct_
(** [single_elem_at_most_struct] is one element in at most the bytes its size
    field gives. *)

val anon_field_struct : struct_
(** [anon_field_struct] is an anonymous padding field. *)

val action_struct : struct_
(** [action_struct] is a field whose action tests an earlier one. *)

val action_full_struct : struct_
(** [action_full_struct] is actions that write a mutable parameter. *)

val param_demo_struct : struct_
(** [param_demo_struct] is a struct whose parameters bound a field. *)

val param_payload_struct : struct_
(** [param_payload_struct] is a payload sized by an input parameter. *)

val casetype_module : module_
(** [casetype_module] is a message whose body a casetype on its kind selects. *)

val extern_module : module_
(** [extern_module] declares a constant, an extern function and probes. *)

val type_ref_module : module_
(** [type_ref_module] is a struct whose field refers to another by name. *)
