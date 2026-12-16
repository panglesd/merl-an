open! Import

module Cache_workflow : sig
  (** Kind of [ocamlmerlin] cache population to be simulated when running
      [ocamlmerlin]. *)
  type t =
    | Full_cache
    (* | File_hash_diff *)
    | Cmis_cached
    | No_cache

  val yojson_of_t : t -> Yojson.Safe.t
  val to_string : t -> string
  val description : t -> string

  val uses_server : t -> bool
  (** Whether the server frontend is used, as opposed to the single one. *)

  val all : t list
  (** Contains all supported cache workflows. *)
end

type t = private {
  path : Fpath.t;
  version : Yojson.Safe.t;
  comment : string option;
}
(** Metadata about the [ocamlmerlin] to be used *)

val make : ?comment:string -> Fpath.t -> Cache_workflow.t -> t
(** Create a [t] value by providing the path of where your [ocamlmerlin]
    executable lives, the cache workflow whose frontend is asked for the
    version, and the id you want to attach to it. *)

module Query_type : sig
  (** The [ocamlmerlin] queries that this tool can create analysis data for *)
  type t =
    | Case_analysis
    | Type_enclosing
    | Occurrences
    | Complete_prefix
    | Expand_prefix
    | Locate
    | Errors

  val yojson_of_t : t -> Yojson.Safe.t
  val to_string : t -> string

  val all : t list
  (** Returns a list of all [ocamlmerlin] queries that this tool creates
      benchmark data for*)

  val is_global : t -> bool
  (** Returns [true] if the query is run globally on a file; returns [false], if
      it needs a location speficied. *)
end

module Query : sig
  type prefix = { longident : Longident.t; loc : Location.t }

  (** A query together with its arguments. *)
  type t =
    | Case_analysis of Location.t
    | Type_enclosing of Location.t
    | Occurrences of Location.t
    | Complete_prefix of prefix
    | Expand_prefix of prefix
    | Locate of Location.t
    | Errors

  val query_type : t -> Query_type.t

  val loc : t -> Location.t
  (** The location the query acts on, or [Location.none] if it acts on the whole
      file. *)

  val whole_file : Query_type.t -> t option
  (** The query of the given type that acts on the whole file. Returns [None] if
      that type of query needs a location. *)

  (** The AST nodes that (s)ome of the queries can act on. *)
  type node =
    | Longident of Longident.t Location.loc
    | Expression of Location.t
    | Var_pattern of Location.t
    | Module_expr of Location.t
    | Module_decl of Location.t
    | Module_type_decl of Location.t

  val of_node : Query_type.t -> node -> t option
  (** The query of the given type that acts on the given node. Returns [None] if
      that type of query can't act on that node. *)
end

module Response : sig
  type t
  (** Represents the response of an [ocamlmerlin] command *)

  val yojson_of_t : t -> Yojson.Safe.t

  type value_class = Msg of string | Empty | Other
  type return_class = Return of value_class | Failure | Error | Exception

  val yojson_of_return_class : return_class -> Yojson.Safe.t

  val get_timing : t -> int
  (** Extracts the information about time consumption from an [ocamlmerlin]
      response *)

  val crop_arbitrary_keys : string list -> t -> t
  (** [crop_arbitrary_keys keys x] Removes the various [keys] passed from the
      result. *)

  val strip_file : t -> t
  (** In a Merlin response of the form [{"value":{"file":file_dir, ...}, ...}],
      where [file_dir] is a qualified file name, this strips off the directory
      from [file_dir], keeping only its file base name.*)

  val strip_location : t -> t
  (** Strip the location in a Merlin response of class [Exception]. *)

  val get_return_class : t -> (return_class, Logs.t) result
  val get_query_num : t -> (int, Logs.t) result
  val get_error_message : t -> string
end

module Cmd : sig
  type merlin

  type t
  (** Represents a concrete [ocamlmerlin] command including location and
      everything *)

  val yojson_of_t : t -> Yojson.Safe.t
  val to_string : t -> string

  val make :
    cache_workflow:Cache_workflow.t ->
    file:File.t ->
    query:Query.t ->
    merlin ->
    t
  (** [make ~cache_workflow ~file ~query merlin] creates the concrete
      [ocamlmerlin] command that runs [query] on the source code [file], using
      [merlin]. *)

  val run :
    ?verbose:bool -> repeats:int -> t -> (Response.t list, Logs.t) Result.t
  (** [run ~repeats cmd] runs the concrete [ocamlmerlin] command [cmd]. It runs
      that command [repeat] times in a row and returns the [repeats] responses.
      If [verbose] is true, the command is printed on stdout before it is run.
  *)
end
with type merlin := t

val init_cache :
  ?verbose:bool ->
  cache_workflow:Cache_workflow.t ->
  File.t ->
  t ->
  (unit, Logs.t) Result.t
(** [init_cache ~cache_workflow file merlin] inits the [merlin] cache on [file].
    This should be called if one of the frontends is [Server]. It inits the
    cache by running a global command on the file. If [verbose] is true, the
    command is printed on stdout before it is run. *)

val stop_server : t -> unit
(** Stops the [ocamlmerlin] server. This should be called at the end of the
    whole process, if one of the frontends is [Server]; does nothing if the
    frontend is [Single] *)

val check_setup : ?verbose:bool -> File.t -> t -> (unit, string) result
(** [check_setup file merlin] runs a global errors query on [file]. Returns
    [Ok ()] if Merlin reports no errors, or [Error msg] containing the error
    message(s) returned by Merlin. *)
