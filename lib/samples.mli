open! Import

type sample = { id : int; sample : Location.t * Ppxlib.Longident.t option }

type t = {
  samples : sample list;
  file : File.t;
  query_type : Merlin.Query_type.t;
}
(** Represents a sample set on a fixed file for a fixed merlin query type. *)

val generate :
  per_file_samples:int ->
  id_counter:int ->
  File.t ->
  Merlin.Query_type.t ->
  (t * int) option
(** Given a source code file [f] and a merlin query type [qt], we consider all
    locations in the file that the given query type can act on. Let's call the
    set of all those locations [population]. Then,
    [generate ~per_file_samples ~id_counter f qt] generates a sample set of size
    [min per_file_samples <popultion size>] of that population with integer IDs
    starting at [id_counter]. In case of success, it returns the generated
    sample set together with an updated [id_counter]. *)
