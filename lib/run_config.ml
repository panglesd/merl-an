type t = {
  mode : Mode.t;
  merlin_path : string;
  cache_workflow : Merlin.Cache_workflow.t;
      (** The state of the merlin cache to simulate. *)
  proj_dirs : string list;  (** The projects or files to analyze. *)
  extensions : string list;
  data_dir : string option;
      (** Where to write the output files. If [None], a name is generated from
          [proj_dirs] and the current time. *)
  query_types : Merlin.Query_type.t list;
  per_file_samples : int;
  total_samples : int option;
  force_yes : bool;
  verbose : bool;
}
(** Configuration of a merl-an run. *)
