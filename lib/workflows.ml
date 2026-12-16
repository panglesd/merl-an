open! Import
open Result.Syntax

let check_merlin_setup files verbose merlin force_yes data =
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
          Data.persist_logs ~log:(Logs.Warning warning_msg) data;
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

let process_samples ~per_file_samples ~id_counter ~run ~data file query_type =
  match Samples.generate ~per_file_samples ~id_counter file query_type with
  | None ->
      let log =
        Logs.Warning
          (Format.sprintf "File %s couldn't be parsed and was ignored.\n"
             (Yojson.Safe.to_string @@ File.yojson_of_t file))
      in
      Data.persist_logs ~log data;
      id_counter
  | Some ([], new_id_counter) ->
      let log =
        Logs.Log
          (Format.sprintf "File %s: there are no samples for query [%s]."
             (Yojson.Safe.to_string @@ File.yojson_of_t file)
             (Merlin.Query_type.to_string query_type))
      in
      Data.persist_logs ~log data;
      new_id_counter
  | Some (samples, new_id_counter) ->
      run samples |> Result.iter_error (fun log -> Data.persist_logs ~log data);
      new_id_counter

let analyze ~mode ~repeats ~cache_workflow ~merlin_path ~proj_dirs ~data_dir
    ~per_file_samples ~total_samples ~query_types ~filter_outliers ~extensions
    ~force_yes ~verbose =
  let merlin_path = Fpath.v merlin_path in
  let merlin = Merlin.make merlin_path cache_workflow in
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
      if Merlin.is_server merlin then Merlin.stop_server merlin else ())
  @@ fun () ->
  Data.with_data ~mode ~force_yes ~merlin ~data_dir ~proj_paths @@ fun data ->
  let* () = check_merlin_setup files verbose merlin force_yes data in
  let run samples =
    if Mode.run_queries mode then
      let init_cache = Mode.warm_up_cache mode && Merlin.is_server merlin in
      let on_result = Progress.wrap_write progress (Data.write_result data) in
      Runner.run ~merlin ~init_cache ~repeats ~filter_outliers ~verbose
        ~on_result samples
    else
      let dump { Samples.id; file; query } =
        let cmd = Merlin.Cmd.make ~file ~query merlin in
        if verbose then Format.printf "%s\n%!" (Merlin.Cmd.to_string cmd);
        Data.write_command data ~id ~cmd;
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
              process_samples ~per_file_samples ~id_counter ~run ~data file
                query_type)
            id_counter query_types
        in
        Progress.finish_file progress;
        new_id_counter)
      0 files
  in
  Ok ()
