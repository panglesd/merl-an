open! Import

type result = {
  sample : Samples.sample;
  cmd : Merlin.Cmd.t;  (** The command that has been run. *)
  responses : Merlin.Response.t list;  (** One response per repeat. *)
}
(** The result of running the query of a sample. *)

val run :
  merlin:Merlin.t ->
  cache_workflow:Merlin.Cache_workflow.t ->
  init_cache:bool ->
  measurement:Mode.measurement ->
  verbose:bool ->
  on_result:(result -> unit) ->
  Samples.sample list ->
  (unit, Logs.t) Result.t
(** Runs the query of each sample in order, as many times as [measurement] says,
    and calls [on_result] on each result as soon as it is available. Stops at
    the first query that fails.

    The samples are expected to share the same file and query type: if
    [init_cache] is true, the cache is warmed up only once, on the file of the
    first sample.

    Global queries are run without cache warm-up, and their outliers are never
    filtered. *)
