open! Import

type t
(** The streaming channels and configuration used to collect and write analysis
    data. *)

val files : Mode.t -> Fpath.t list
(** The files written in the given mode, relative to the data directory. *)

val with_channels :
  Mode.t ->
  data_dir:Fpath.t ->
  merlin:Merlin.t ->
  cache_workflow:Merlin.Cache_workflow.t ->
  proj_paths:Fpath.t list ->
  (t -> 'a) ->
  'a
(** [with_channels mode ~data_dir ~merlin ~cache_workflow ~proj_paths f] returns
    the result of running [f] with initialized streaming channels, which are
    guaranteed to be closed after [f] finishes. [data_dir] must exist. *)

val write_command : t -> id:int -> cmd:Merlin.Cmd.t -> unit
(** Write a command to the streaming channels. *)

val write_result : t -> Runner.result -> unit
(** Write the command and the analysis data of one result to the streaming
    channels. *)

val persist_logs : log:Logs.t -> t -> unit
(** Append the log to the logs output stream. *)
