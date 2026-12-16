open! Import

type t
(** The streaming channels and configuration used to collect and write analysis
    data. *)

(* TODO: this shouldn't be only exactly merlin and data_dir, but all configuration data. and the data should be stored in Data.t as well*)
val with_data :
  mode:Mode.t ->
  force_yes:bool ->
  merlin:Merlin.t ->
  data_dir:Fpath.t ->
  proj_paths:Fpath.t list ->
  (t -> ('a, ([> Rresult.R.msg ] as 'b)) result) ->
  ('a, 'b) result
(** [with_data ~mode ~force_yes ~merlin ~data_dir ~proj_paths f] returns the
    result of running [f] with a data instance and initialized streaming
    channels. Streaming channels are guaranteed to be closed after [f] finishes.
    Returns an error if [data_dir] already exists and the user decides to abort.
*)

val write_command : t -> id:int -> cmd:Merlin.Cmd.t -> unit
(** Write a command to the streaming channels. *)

val write_result : t -> Runner.result -> unit
(** Write the command and the analysis data of one result to the streaming
    channels. *)

val persist_logs : log:Logs.t -> t -> unit
(** Append the log to the logs output stream. *)
