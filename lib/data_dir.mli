(** The directory in which the output files are stored. *)

val exists : Fpath.t -> bool

val prepare : Fpath.t -> Fpath.t list -> (unit, [ `Not_writable ]) result
(** [prepare dir files] creates [dir] if needed, and creates or empties [files]
    inside it. *)
