open! Import

type sample = { id : int; file : File.t; query : Merlin.Query.t }
(** A query to run on a file. *)

val generate :
  per_file_samples:int ->
  id_counter:int ->
  File.t ->
  Merlin.Query_type.t ->
  (sample list * int) option
(** Given a source code file [f] and a merlin query type [qt], we consider all
    locations in the file that the given query type can act on. Let's call the
    set of all those locations [population]. Then,
    [generate ~per_file_samples ~id_counter f qt] generates a sample set of size
    [min per_file_samples <popultion size>] of that population with integer IDs
    starting at [id_counter]. In case of success, it returns the generated
    sample set together with an updated [id_counter]. Returns [None] if the file
    can't be parsed.

    If [qt] acts on the whole file, the sample set is that single query, and the
    file isn't parsed. *)
