open! Import
open Result.Syntax

let check_merlin_setup files verbose merlin force_yes output =
  match files with
  | [] -> Ok ()
  | sample_file :: _ -> (
      match Merlin.check_setup ~verbose sample_file merlin with
      | Ok () -> Ok ()
      | Error err ->
          let warning_msg =
            Format.asprintf "Merlin reported an error on %a:\n%s" File.pp
              sample_file err
          in
          Format.eprintf "[WARNING] %s\n%!" warning_msg;
          Output.persist_logs ~log:(Logs.Warning warning_msg) output;
          if (not force_yes) && Unix.(isatty stdin) then
            let question =
              "Do you want to proceed with running merl-an anyway?"
            in
            if not (Prompt.ask_yn ~question ~default:No ~force_yes) then
              Error (`Msg "Operation cancelled.\n")
            else Ok ()
          else Ok ())

let data_dir_of_config proj_dirs proj_path data_dir =
  match data_dir with
  | Some dir -> Ok (Fpath.v dir)
  | None ->
      let+ proj_name =
        match proj_dirs with
        | [] -> Error (`Msg "Expected at least one file or project to analyze")
        | [ proj_dir ] -> Ok (Fpath.basename @@ proj_path proj_dir)
        | proj_dir :: l ->
            let num = List.length l in
            let base = Fpath.basename @@ proj_path proj_dir in
            Ok (Format.sprintf "%s+%iothers" base num)
      in
      let ts = Int.to_string @@ Int.of_float @@ Unix.time () in
      Fpath.v ("data/" ^ proj_name ^ "+" ^ ts)

let files_to_sample_from total_samples all_files per_file_samples =
  match total_samples with
  | None -> all_files
  | Some total ->
      let num_files = total / per_file_samples in
      let random_state = Reservoir.Random_state.make "chocolate" in
      let reservoir =
        Reservoir.init ~placeholder:(List.hd all_files) ~random_state num_files
      in
      let () = List.iter (Reservoir.update ~random_state reservoir) all_files in
      let make_sample ~id:_ file = file in
      Reservoir.get_samples ~make_sample ~id_counter:1 reservoir

let prepare_data_dir ~force_yes data_dir files =
  let question =
    Format.asprintf
      "Your data directory %a already exists, so the data in there will be \
       overridden. Sure you want to proceed?"
      Fpath.pp data_dir
  in
  if
    Data_dir.exists data_dir
    && not (Prompt.ask_yn ~question ~default:Yes ~force_yes)
  then Error (`Msg "Operation cancelled.\n")
  else
    match Data_dir.prepare data_dir files with
    | Ok () -> Ok ()
    | Error `Not_writable ->
        Format.eprintf "It's not possible to write to the data files\n%!";
        exit 20

let process_samples ~per_file_samples ~id_counter ~run ~output file query_type =
  match Samples.generate ~per_file_samples ~id_counter file query_type with
  | None ->
      let log =
        Logs.Warning
          (Format.sprintf "File %s couldn't be parsed and was ignored.\n"
             (Yojson.Safe.to_string @@ File.yojson_of_t file))
      in
      Output.persist_logs ~log output;
      id_counter
  | Some ([], new_id_counter) ->
      let log =
        Logs.Log
          (Format.sprintf "File %s: there are no samples for query [%s]."
             (Yojson.Safe.to_string @@ File.yojson_of_t file)
             (Merlin.Query_type.to_string query_type))
      in
      Output.persist_logs ~log output;
      new_id_counter
  | Some (samples, new_id_counter) ->
      run samples
      |> Result.iter_error (fun log -> Output.persist_logs ~log output);
      new_id_counter

let analyze
    {
      Run_config.mode;
      merlin_path;
      cache_workflow;
      proj_dirs;
      extensions;
      data_dir;
      query_types;
      per_file_samples;
      total_samples;
      force_yes;
      verbose;
    } =
  let merlin_path = Fpath.v merlin_path in
  let merlin = Merlin.make merlin_path cache_workflow in
  let uses_server = Merlin.Cache_workflow.uses_server cache_workflow in
  let proj_path dir =
    let path = Fpath.v dir in
    if Mode.absolute_paths mode then
      Fpath.(normalize (v (Sys.getcwd ()) // path))
    else path
  in
  let* data_dir = data_dir_of_config proj_dirs proj_path data_dir in
  let proj_paths = List.map proj_path proj_dirs in
  let* all_files = File.get_files ~extensions proj_paths in
  let files = files_to_sample_from total_samples all_files per_file_samples in
  let total_files = List.length files in
  let progress = Progress.create ~total_files () in
  Fun.protect ~finally:(fun () ->
      if uses_server then Merlin.stop_server merlin else ())
  @@ fun () ->
  let* () = prepare_data_dir ~force_yes data_dir (Output.files mode) in
  Output.with_channels mode ~data_dir ~merlin ~cache_workflow ~proj_paths
  @@ fun output ->
  let* () = check_merlin_setup files verbose merlin force_yes output in
  let run samples =
    if Mode.run_queries mode then
      let init_cache = Mode.warm_up_cache mode && uses_server in
      let on_result =
        Progress.wrap_write progress (Output.write_result output)
      in
      Runner.run ~merlin ~cache_workflow ~init_cache
        ~measurement:(Mode.measurement mode) ~verbose ~on_result samples
    else
      let dump { Samples.id; file; query } =
        let cmd = Merlin.Cmd.make ~cache_workflow ~file ~query merlin in
        if verbose then Format.printf "%s\n%!" (Merlin.Cmd.to_string cmd);
        Output.write_command output ~id ~cmd;
        Progress.query_completed progress
      in
      Ok (List.iter dump samples)
  in
  let _last_sample_id =
    (* The traversal is done in files -> query_types order. *)
    List.fold_left
      (fun id_counter file ->
        Progress.start_file progress file;
        let new_id_counter =
          List.fold_left
            (fun id_counter query_type ->
              process_samples ~per_file_samples ~id_counter ~run ~output file
                query_type)
            id_counter query_types
        in
        Progress.finish_file progress;
        new_id_counter)
      0 files
  in
  Ok ()
