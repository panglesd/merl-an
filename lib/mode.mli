type behavior_config = { full : bool; distilled_data : bool }

(** The kind of analysis to run. *)
type t =
  | Performance
      (** measures latency, query execution times, and cache hit/miss rates
          across queries. *)
  | Behavior of behavior_config
      (** tests whether changes to merlin modify its responses. *)
  | Benchmark  (** runs queries and aggregates the results into a benchmark*)
  | Commands  (** dumps the generated merlin commands without running them. *)

val run_queries : t -> bool
(** Whether Merlin queries should be executed. *)

val warm_up_cache : t -> bool
(** Whether the cache should be warmed up before running queries, when using the
    merlin server. *)

val absolute_paths : t -> bool
(** Whether the project paths should be made absolute. *)
