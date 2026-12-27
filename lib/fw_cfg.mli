(** This module allows interacting with QEMU [fw_cfg] devices *)

(** The type of [fw_cfg] devices *)
type t

(** The type of [fw_cfg] features *)
type feature = [`DMA]

(** Fetch the current [fw_cfg] *)
val init : unit -> t

(** Check whether a [fw_cfg] supports a feature *)
val supports : t -> feature -> bool

(** This module represents [fw_cfg] files *)
module File : sig
  (** The type of files *)
  type t

  (** Get the name of a file *)
  val name : t -> string

  (** Get the size of a file *)
  val size : t -> int32

  (** Read a file into a buffer *)
  val read : t -> Caravan_io.Buffer.t -> unit

  (** Write a buffer into a file. The caller must check DMA support. *)
  val write : t -> Caravan_io.Buffer.t -> unit
end

(** Find a [fw_cfg] file, raise an exception if not found *)
val find_file : t -> string -> File.t

(** Find a [fw_cfg] file, return None if not found *)
val find_file_opt : t -> string -> File.t option
