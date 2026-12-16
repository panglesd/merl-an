val analyze :
  run_queries:bool ->
  init_cache:bool ->
  merlin:Merlin.t ->
  repeats:int ->
  stream:(Data.sample -> unit) ->
  filter_outliers:bool ->
  verbose:bool ->
  Samples.t ->
  (unit, Logs.t) result
(** [analyze ~merlin ~repeats data samples] appends new analysis data to [data].
    The data results from running [merlin] on the [samples] (notice that
    [samples] also contains info on the file and on the query type the samples
    are for); it runs the query [repeats] times. The new data is appended to
    [data] as a side-effect. *)
