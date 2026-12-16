open! Import

(* FIXME: this type should be split into several types and renamed *)
type sample = {
  id : int;
  responses : Merlin.Response.t list;
  cmd : Merlin.Cmd.t;
  file : File.t;
  loc : Location.t;
  query_type : Merlin.Query_type.t;
}

type t
(** The streaming channels and configuration used to collect and write analysis
    data. *)

val files : Mode.t -> Fpath.t list
(** The files written by the given mode, relative to the data directory. *)

val with_channels :
  Mode.t ->
  data_dir:Fpath.t ->
  merlin:Merlin.t ->
  proj_paths:Fpath.t list ->
  (t -> 'a) ->
  'a
(** [with_channels mode ~data_dir ~merlin ~proj_paths f] returns the result of
    running [f] with a data instance and initialized streaming channels.
    Streaming channels are guaranteed to be closed after [f] finishes.
    [data_dir] must exist. *)

val write : t -> sample -> unit
(** Write analysis data of one sample to the streaming channels. *)

val persist_logs : log:Logs.t -> t -> unit
(** Append the log to the logs output stream. *)
