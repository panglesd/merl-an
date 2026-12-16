open! Import

module Cache_workflow = struct
  type t =
    | Full_cache
    (* | File_hash_diff  *)
    | Cmis_cached
    | No_cache
  [@@deriving yojson_of, enumerate]

  let to_string = function
    | Full_cache -> "full-cache"
    (* | File_hash_diff -> "file-hash-diff"  *)
    | Cmis_cached -> "cmis-cached"
    | No_cache -> "no-cache"

  let description = function
    | Full_cache -> "Full cache: buffer is typed; cmis are cached"
    (* | File_hash_diff -> "Buffer is typed; file contents changed but AST did not" *)
    | Cmis_cached -> "Buffer is not typed; cmis are cached"
    | No_cache -> "Buffer is not typed; cmis are not cached"

  let uses_server cache =
    match cache with
    (* | File_hash_diff  *)
    | Full_cache | Cmis_cached -> true
    | No_cache -> false

  let print path = function
    (* | Cmis_cached  *)
    (* | File_hash_diff *)
    | Full_cache | Cmis_cached ->
        Format.sprintf "%s server" (Fpath.to_string path)
    | No_cache -> Format.sprintf "%s single" (Fpath.to_string path)

  let disable_typing_cache = function
    | Full_cache | No_cache -> false
    (* | File_hash_diff  *)
    | Cmis_cached -> true
end

module Path = struct
  type t = Fpath.t

  let yojson_of_t path = `String (Fpath.to_string path)
end

type t = {
  path : Path.t;
  cache_workflow : Cache_workflow.t;
  version : Yojson.Safe.t;
  comment : string option;
}
[@@deriving yojson_of]

let pp ppf merlin =
  Format.fprintf ppf "%s%!" (Yojson.Safe.to_string (yojson_of_t merlin))

let is_server merlin = Cache_workflow.uses_server merlin.cache_workflow

let basic_cmd ppf { path; cache_workflow; _ } =
  Format.fprintf ppf "%s" (Cache_workflow.print path cache_workflow)

let untimed_query_generic ~f cmd =
  let ic = Unix.open_process_in cmd in
  match f ic with
  | res -> (
      match Unix.close_process_in ic with
      | Unix.WEXITED 0 -> res
      | Unix.WEXITED code ->
          Format.eprintf "merlin exited with code %s\n%!" (string_of_int code);
          exit 1
      | _ ->
          Format.eprintf "merlin closed unexpectedly\n%!";
          exit 2)
  | exception e ->
      ignore (Unix.close_process_in ic);
      let s =
        Format.sprintf "exception while running [%s]: %s\n%!" cmd
          (Printexc.to_string e)
      in
      failwith s

let untimed_query_json cmd =
  let f = Yojson.Safe.from_channel in
  untimed_query_generic ~f cmd

let untimed_query_str cmd =
  let f = input_line in
  untimed_query_generic ~f cmd

let make ?comment path cache_workflow =
  let cmd =
    Printf.sprintf "%s -version" (Cache_workflow.print path cache_workflow)
  in
  let version = `String (untimed_query_str cmd) in
  { path; cache_workflow; version; comment }

module Query_type = struct
  type t =
    | Case_analysis
    | Type_enclosing
    | Occurrences
    | Complete_prefix
    | Expand_prefix
    | Locate
    | Errors
  [@@deriving yojson_of, enumerate]

  let to_string = function
    | Locate -> "locate"
    | Case_analysis -> "case-analysis"
    | Type_enclosing -> "type-enclosing"
    | Occurrences -> "occurrences"
    | Complete_prefix -> "complete-prefix"
    | Expand_prefix -> "expand-prefix"
    | Errors -> "errors"

  let is_global = function
    | Locate | Case_analysis | Type_enclosing | Occurrences | Complete_prefix
    | Expand_prefix ->
        false
    | Errors -> true
end

module Query = struct
  type prefix = { longident : Longident.t; loc : Location.t }

  type t =
    | Case_analysis of Location.t
    | Type_enclosing of Location.t
    | Occurrences of Location.t
    | Complete_prefix of prefix
    | Expand_prefix of prefix
    | Locate of Location.t
    | Errors

  type node =
    | Longident of Longident.t Location.loc
    | Expression of Location.t
    | Var_pattern of Location.t
    | Module_expr of Location.t
    | Module_decl of Location.t
    | Module_type_decl of Location.t

  let query_type : t -> Query_type.t = function
    | Case_analysis _ -> Case_analysis
    | Type_enclosing _ -> Type_enclosing
    | Occurrences _ -> Occurrences
    | Complete_prefix _ -> Complete_prefix
    | Expand_prefix _ -> Expand_prefix
    | Locate _ -> Locate
    | Errors -> Errors

  let loc = function
    | Case_analysis loc | Type_enclosing loc | Occurrences loc | Locate loc ->
        loc
    | Complete_prefix { loc; _ } | Expand_prefix { loc; _ } -> loc
    | Errors -> Location.none

  let whole_file : Query_type.t -> t option = function
    | Errors -> Some Errors
    | Case_analysis | Type_enclosing | Occurrences | Complete_prefix
    | Expand_prefix | Locate ->
        None

  let of_node (query_type : Query_type.t) node =
    match (query_type, node) with
    | Case_analysis, (Expression loc | Var_pattern loc) ->
        Some (Case_analysis loc)
    | ( Type_enclosing,
        ( Expression loc
        | Module_expr loc
        | Module_decl loc
        | Module_type_decl loc ) ) ->
        Some (Type_enclosing loc)
    | Occurrences, Longident { loc; _ } -> Some (Occurrences loc)
    | Complete_prefix, Longident { txt; loc } ->
        Some (Complete_prefix { longident = txt; loc })
    | Expand_prefix, Longident { txt; loc } ->
        Some (Expand_prefix { longident = txt; loc })
    | Locate, Longident { loc; _ } -> Some (Locate loc)
    | ( ( Case_analysis | Type_enclosing | Occurrences | Complete_prefix
        | Expand_prefix | Locate | Errors ),
        _ ) ->
        None
end

module Response = struct
  type t = Yojson.Safe.t
  type value_class = Msg of string | Empty | Other [@@deriving yojson_of]

  type return_class = Return of value_class | Failure | Error | Exception
  [@@deriving yojson_of]

  let yojson_of_t x = x

  let crop_arbitrary_keys keys = function
    | `Assoc answer ->
        let cropped_answer =
          List.fold_left
            (fun answer key -> List.remove_assoc key answer)
            answer keys
        in
        `Assoc cropped_answer
    | _ ->
        (* Fixme *)
        failwith
          "Error while cropping merlin response: reponse should be an \
           association list."

  let get_timing = function
    | `Assoc answer -> (
        match List.assoc "timing" answer with
        | `Assoc timing -> (
            match List.assoc "clock" timing with
            | `Int time -> time
            | _ -> failwith "merlin gave bad output")
        | _ -> failwith "merlin gave bad output")
    | _ -> failwith "merlin gave bad output"

  let strip_file = function
    | `Assoc l ->
        let map_filename = function
          | "file", `String f ->
              let base = Stdlib.Filename.basename f in
              ("file", `String base)
          | other -> other
        in
        let map_value_assoc = function
          | "value", `Assoc v -> ("value", `Assoc (List.map map_filename v))
          | other -> other
        in
        `Assoc (List.map map_value_assoc l)
    | other -> other

  let get_return_class = function
    | `Assoc answer -> (
        match List.assoc "class" answer with
        | `String "return" -> (
            match List.assoc "value" answer with
            | `List [] -> Ok (Return Empty)
            | `String msg -> Ok (Return (Msg msg))
            | _ -> Ok (Return Other))
        | `String "failure" -> Ok Failure
        | `String "error" -> Ok Error
        | `String "exception" -> Ok Exception
        | _ -> Error (Logs.Error "Unknown return class"))
    | _ ->
        Error
          (Logs.Error
             "Error while extracting return classe: Response should have key \
              called class")

  let obfuscate_location subject =
    let pattern = Str.regexp "line [0-9]+, characters [0-9]+-[0-9]+" in
    Str.global_replace pattern "line **, characters **-**" subject

  let strip_location = function
    | `Assoc answer -> (
        match List.assoc "class" answer with
        | `String "exception" ->
            let new_answer =
              List.map
                (function
                  | "value", `String stacktrace ->
                      ("value", `String (obfuscate_location stacktrace))
                  | x -> x)
                answer
            in
            `Assoc new_answer
        | _ -> `Assoc answer)
    | _ ->
        (* Fixme *)
        failwith
          "Error while cropping merlin response: reponse should be an \
           association list."

  let get_query_num = function
    | `Assoc answer -> (
        match List.assoc_opt "query_num" answer with
        | Some (`Int num) -> Ok num
        | _ -> Error (Logs.Error "Unknown query_num type"))
    | _ ->
        Error
          (Logs.Error
             "Error while extracting query num: Response should have key \
              called query_num")

  let get_error_message resp =
    let (`Assoc fields) = strip_location resp in
    let msg =
      match List.assoc_opt "value" fields with
      | None -> "Unknown Merlin error"
      | Some (`String s) -> s
      | Some (`List items) ->
          List.filter_map
            (function
              | `Assoc f -> (
                  match List.assoc_opt "message" f with
                  | Some (`String s) -> Some s
                  | _ -> None)
              | `String s -> Some s
              | _ -> None)
            items
          |> String.concat "\n"
      | Some json -> Yojson.Safe.to_string json
    in
    let pattern =
      Str.regexp
        "No config found for file .*/\\([^/]+\\)\\. Try calling 'dune build'\\."
    in
    Str.global_replace pattern
      "No config found for file \\1. Try calling 'dune build'." msg
end

module Cmd = struct
  type t = string

  let yojson_of_t cmd = `String cmd
  let to_string cmd = cmd

  let make ~file ~(query : Query.t) merlin =
    let typing_cache =
      if Cache_workflow.disable_typing_cache merlin.cache_workflow then
        "-use-typer-cache=no"
      else ""
    in
    let name = Query_type.to_string (Query.query_type query) in
    let start = Location.print_edge Left in
    let end_ = Location.print_edge Right in
    let query_cmd =
      match query with
      | Locate loc ->
          Format.asprintf
            " %a %s -look-for ml -position '%a' %s -filename %a < %a" basic_cmd
            merlin name end_ loc typing_cache File.pp file File.pp file
      | Case_analysis loc ->
          Format.asprintf "%a %s -start '%a' -end '%a' %s -filename %a < %a"
            basic_cmd merlin name start loc end_ loc typing_cache File.pp file
            File.pp file
      | Type_enclosing loc ->
          Format.asprintf "%a %s -position '%a' -index 0 %s -filename %a < %a"
            basic_cmd merlin name end_ loc typing_cache File.pp file File.pp
            file
      | Occurrences loc ->
          Format.asprintf "%a %s -identifier-at '%a' %s -filename %a < %a"
            basic_cmd merlin name end_ loc typing_cache File.pp file File.pp
            file
      | Complete_prefix { longident; loc } | Expand_prefix { longident; loc } ->
          (* TODO: for expand-prefix, it might be interesting to modify the source code to introduce an error *)
          let first_half s = String.(sub s 0 ((length s / 2) + 1)) in
          Format.asprintf
            "%a %s -prefix '%s' -position '%a' %s -filename %a < %a" basic_cmd
            merlin name
            (first_half @@ Longident.name longident)
            end_ loc typing_cache File.pp file File.pp file
      | Errors ->
          Format.asprintf "%a %s %s -filename %a < %a" basic_cmd merlin name
            typing_cache File.pp file File.pp file
    in
    match merlin.cache_workflow with
    (* | Cache.File_hash_diff -> *)
    (* TODO: clean up afterwards! *)
    (* Format.asprintf "echo '' >> %a && %s" File.pp file query_cmd *)
    (* | Cmis_cached ->  *)
    (* Format.asprintf "sed -i '1s/^/let () = ()\n/' %a " File.pp file *)
    (* Format.asprintf "echo -e 'let () = ()\n$(cat %a)' > %a " File.pp file File.pp file *)

    (* query_cmd FIXME!!! *)
    | Full_cache | No_cache | Cmis_cached -> query_cmd

  let some_global_cmd file merlin =
    Format.asprintf "%a errors -filename %a < %a" basic_cmd merlin File.pp file
      File.pp file

  let run_once cmd =
    (* FIXME: it would be better to catch the exception here. *)
    let repl = untimed_query_json cmd in
    repl

  let run ?(verbose = false) ~repeats cmd =
    if verbose then Format.printf "%s\n%!" cmd;
    try
      let rec loop responses = function
        | 0 -> responses
        | n ->
            let new_resp = run_once cmd in
            loop (new_resp :: responses) (n - 1)
      in
      Ok (loop [] repeats)
    with exc -> Error (Logs.Error (Printexc.to_string exc))
end

let init_cache ?(verbose = false) file merlin =
  let cmd = Cmd.some_global_cmd file merlin in
  if verbose then Format.printf "cache warmup: %s\n%!" cmd;
  try
    let _ = Cmd.run_once cmd in
    Ok ()
  with exc -> Error (Logs.Error (Printexc.to_string exc))

let stop_server { path; _ } =
  let command = Fpath.to_string path ^ " server stop-server" in
  match Sys.command command with
  | 255 -> ()
  | code -> failwith ("merlin exited with code " ^ string_of_int code)

let check_setup ?(verbose = false) file merlin =
  let cmd =
    Format.asprintf "%s single errors -filename %a < %a"
      (Fpath.to_string merlin.path)
      File.pp file File.pp file
  in
  if verbose then Format.printf "check setup: %s\n%!" cmd;
  match Cmd.run_once cmd with
  | exception exc -> Error (Printexc.to_string exc)
  | resp -> (
      match Response.get_return_class resp with
      | Ok (Return Empty) -> Ok ()
      | _ -> Error (Response.get_error_message resp))
