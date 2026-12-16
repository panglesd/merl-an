open! Import

(* FIXME: this type should be split into several types and renamed *)
type sample = {
  id : int;
  responses : Merlin.Response.t list;
  cmd : Merlin.Cmd.t;
  file : File.t;
  loc : Location.t;
  query_type : Merlin.Query_type.t;
}

type behavior_config = { full : bool; distilled_data : bool }

type backend =
  | Performance
  | Behavior of behavior_config
  | Benchmark
  | Commands

let performances_file = Fpath.v "performances.json"
let query_responses_file = Fpath.v "query_responses.json"
let commands_file = Fpath.v "commands.json"
let cmd_file = Fpath.v "commands.txt"
let logs_file = Fpath.v "logs.json"
let merlin_file = Fpath.v "merlin.json"
let full_responses_file = Fpath.v "full_responses.json"
let distilled_data_file = Fpath.v "distilled_data.json"
let bench_file = Fpath.v "bench.json"
let metadata_file = Fpath.v "metadata.json"

let write_json_line oc pp data =
  let ppf = Format.formatter_of_out_channel oc in
  Format.fprintf ppf "%a\n%!" pp data

let open_channel data_dir file_name =
  let file_path = Fpath.(to_string @@ append data_dir file_name) in
  open_out file_path

let close_channels channels = List.iter close_out_noerr channels

let with_open_channels f =
  let opened = ref [] in
  let open_safe data_dir file_name =
    let oc = open_channel data_dir file_name in
    opened := oc :: !opened;
    oc
  in
  Fun.protect
    ~finally:(fun () -> close_channels !opened)
    (fun () -> f open_safe)

let write_single pp data_dir file_name data =
  let oc = open_channel data_dir file_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> write_json_line oc pp data)

let persist_logs ~log logs_channel = write_json_line logs_channel Logs.pp log

let write_query_response oc ~id ~cmd ~responses =
  let responses =
    List.map
      (fun resp ->
        Merlin.Response.(
          crop_arbitrary_keys [ "value" ] @@ strip_location @@ resp))
      responses
  in
  write_json_line oc Schema.Query_response.pp { sample_id = id; cmd; responses }

let write_json_command oc ~id ~cmd =
  write_json_line oc Schema.Command.pp { sample_id = id; cmd }

let write_plain_command oc cmd =
  let ppf = Format.formatter_of_out_channel oc in
  Format.fprintf ppf "%s\n%!" (Merlin.Cmd.to_string cmd)

let get_date () =
  let epoch = Unix.time () |> Ptime.of_float_s |> Option.get in
  let (year, month, day), _ = Ptime.to_date_time epoch in
  Printf.sprintf "%i/%i/%i" day month year

let write_metadata ~data_dir ~proj_paths ~merlin =
  write_single Schema.Metadata.pp data_dir metadata_file
    {
      total_time = Sys.time ();
      date = Some (get_date ());
      proj = List.map Fpath.to_string proj_paths;
      merlin;
    }

let extract_timings responses =
  let rec loop ~max_timing ~responses ~timings = function
    | [] -> (max_timing, timings, responses)
    | resp :: rest ->
        let timing = Merlin.Response.get_timing resp in
        let timings = timing :: timings in
        let responses = resp :: responses in
        let max_timing = Int.max timing max_timing in
        loop ~max_timing ~timings ~responses rest
  in
  loop ~max_timing:Int.min_int ~responses:[] ~timings:[] responses

module Performance = struct
  (* TODO: add more data/restructure data, such as:
     - add a files "table" containing things like
        - the length of the file (size of AST)
        - in-file max functor depth
        - number of first-class modules shipped around in the file
        - number of cmi/cmt dependencies
        - commit sha of that file
     - have a finer-grained level than sample_id to allow dedicated fields for the repeats of one query
     - possibly: add a query_types "table":
        - all query types used in that `merl-an` run
        - the AST node type(s) corresponding to that query
        - the way the cache is being initialized for that query
        - the way the query is run
  *)
  type t = {
    performances : out_channel;
    query_responses : out_channel;
    merlin : Merlin.t;
  }

  let all_files =
    [
      metadata_file;
      performances_file;
      query_responses_file;
      commands_file;
      logs_file;
      merlin_file;
    ]

  let write_analysis_data t { id; responses; cmd; file; loc; query_type } =
    let max_timing, timings, responses = extract_timings responses in
    let perf_data =
      {
        Schema.Performance.sample_id = id;
        timings;
        max_timing;
        file;
        query_type;
        loc;
      }
    in
    write_json_line t.performances Schema.Performance.pp perf_data;
    write_query_response t.query_responses ~id ~cmd ~responses

  let with_channels ~data_dir ~merlin ~proj_paths f =
    with_open_channels (fun open_channel ->
        let performances = open_channel data_dir performances_file in
        let query_responses = open_channel data_dir query_responses_file in
        let t = { performances; query_responses; merlin } in
        Fun.protect
          ~finally:(fun () ->
            write_single Merlin.pp data_dir merlin_file merlin;
            write_metadata ~data_dir ~proj_paths ~merlin)
          (fun () -> f t))
end

module Behavior = struct
  type t = {
    full_responses : out_channel option;
    distilled_data : out_channel option;
  }

  let all_files =
    [ full_responses_file; distilled_data_file; commands_file; logs_file ]

  let write_analysis_data t { id; responses; cmd; _ } logs_channel =
    t.full_responses
    |> Option.iter (fun oc ->
        let responses =
          List.map
            (fun resp ->
              Merlin.Response.(
                strip_file
                @@ crop_arbitrary_keys [ "timing"; "cache"; "heap_mbytes" ]
                @@ strip_location @@ resp))
            responses
        in
        let resp = { Schema.Query_response.sample_id = id; cmd; responses } in
        write_json_line oc Schema.Query_response.pp resp);
    t.distilled_data
    |> Option.iter (fun oc ->
        match responses with
        | [ resp ] ->
            let opt_and_log res =
              Result.fold ~ok:Option.some
                ~error:(fun log ->
                  persist_logs ~log logs_channel;
                  None)
                res
            in
            let return = opt_and_log (Merlin.Response.get_return_class resp) in
            let query_num = opt_and_log (Merlin.Response.get_query_num resp) in
            if Option.is_some return || Option.is_some query_num then
              let new_entry =
                { Schema.Distilled_data.sample_id = id; return; query_num; cmd }
              in
              write_json_line oc Schema.Distilled_data.pp new_entry
        | _ -> (*FIXME*) ())

  let with_channels config ~data_dir f =
    with_open_channels (fun open_channel ->
        let full_responses =
          if config.full then Some (open_channel data_dir full_responses_file)
          else None
        in
        let distilled_data =
          if config.distilled_data then
            Some (open_channel data_dir distilled_data_file)
          else None
        in
        let t = { full_responses; distilled_data } in
        f t)
end

module Benchmark = struct
  type t = {
    bench : Schema.Benchmark_summary.t;
    query_responses : out_channel;
    merlin : Merlin.t;
  }

  let all_files =
    [ bench_file; query_responses_file; commands_file; logs_file; merlin_file ]

  let write_analysis_data t { id; responses; cmd; query_type; _ } =
    let _max_timing, timings, responses = extract_timings responses in
    let metric =
      {
        Schema.Benchmark_metric.name = Merlin.Query_type.to_string query_type;
        value = timings;
        units = "ms";
      }
    in
    (* TODO: Pass it instead of hardcoding *)
    let cache_workflow = Merlin.Cache_workflow.Full_cache in
    let upd = function
      | Some x -> Some (Schema.Benchmark_result.update x metric)
      | None ->
          Some
            (Schema.Benchmark_result.create
               (Merlin.Cache_workflow.to_string cache_workflow)
               metric)
    in
    let result =
      Schema.StringMap.update
        (Merlin.Cache_workflow.to_string cache_workflow)
        upd t.bench.results
    in
    t.bench.results <- result;
    write_query_response t.query_responses ~id ~cmd ~responses

  let with_channels ~data_dir ~merlin f =
    with_open_channels (fun open_channel ->
        let query_responses = open_channel data_dir query_responses_file in
        let t =
          {
            bench = { results = Schema.StringMap.empty };
            query_responses;
            merlin;
          }
        in
        Fun.protect
          ~finally:(fun () ->
            write_single Schema.Benchmark_summary.pp data_dir bench_file t.bench;
            write_single Merlin.pp data_dir merlin_file merlin)
          (fun () -> f t))
end

type b =
  | Perf of Performance.t
  | Behav of Behavior.t
  | Bench of Benchmark.t
  | Cmds

(* TODO: should probably also contain `repeats` and all the other means of configuration  *)
type t = { commands : out_channel; logs : out_channel; backend : b }

let init_cache t =
  match t.backend with
  | Perf p -> Merlin.is_server p.merlin
  | Behav _ | Cmds -> false
  | Bench b -> Merlin.is_server b.merlin

let run_queries t =
  match t.backend with Perf _ | Behav _ | Bench _ -> true | Cmds -> false

let write t sample =
  match t.backend with
  | Cmds -> write_plain_command t.commands sample.cmd
  | _ -> (
      write_json_command t.commands ~id:sample.id ~cmd:sample.cmd;
      match t.backend with
      | Perf p -> Performance.write_analysis_data p sample
      | Behav b -> Behavior.write_analysis_data b sample t.logs
      | Bench b -> Benchmark.write_analysis_data b sample
      | Cmds -> ())

let persist_logs ~log t = persist_logs ~log t.logs

let files = function
  | Performance -> Performance.all_files
  | Behavior _ -> Behavior.all_files
  | Benchmark -> Benchmark.all_files
  | Commands -> [ cmd_file; logs_file ]

let with_channels backend ~data_dir ~merlin ~proj_paths f =
  with_open_channels (fun open_channel ->
      let commands =
        match backend with
        | Commands -> open_channel data_dir cmd_file
        | _ -> open_channel data_dir commands_file
      in
      let logs = open_channel data_dir logs_file in
      let run backend = f { commands; logs; backend } in
      match backend with
      | Performance ->
          Performance.with_channels ~data_dir ~merlin ~proj_paths (fun p ->
              run (Perf p))
      | Behavior config ->
          Behavior.with_channels config ~data_dir (fun b -> run (Behav b))
      | Benchmark ->
          Benchmark.with_channels ~data_dir ~merlin (fun b -> run (Bench b))
      | Commands -> run Cmds)
