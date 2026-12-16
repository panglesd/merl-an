let analyze ~run_queries ~init_cache ~merlin ~repeats ~stream ~filter_outliers
    ~verbose { Samples.samples; file; query_type } =
  let open Result.Syntax in
  if List.is_empty samples then
    Error
      (Logs.Log
         (Format.sprintf "File %s: there are no samples for query [%s]."
            (Yojson.Safe.to_string @@ File.yojson_of_t file)
            (Merlin.Query_type.to_string query_type)))
  else
    let* () =
      if init_cache then Merlin.init_cache ~verbose file merlin else Ok ()
    in
    let rec loop samples =
      match samples with
      | [] -> Ok ()
      | { Samples.id; sample = loc, li } :: rest ->
          let* cmd = Merlin.Cmd.make ~query_type ~file ?li ~loc merlin in
          let fltr_outliers responses =
            let open Merlin.Response in
            (* If init_cache is false, then we don't want to filter the first response as it
               will be ran on cold cache. We don't count it as an outlier. *)
            let dropped_init =
              if init_cache then responses else List.tl responses
            in
            let sorted =
              List.sort (fun x y -> get_timing x - get_timing y) dropped_init
            in
            let filter responses =
              match responses with
              | [] -> []
              | x :: [] -> [ x ]
              | x :: y :: tl as lst ->
                  if get_timing x > 5 * get_timing y then y :: tl else lst
            in

            if init_cache then filter sorted
              (* We bring back dropped init response *)
            else List.hd responses :: filter sorted
          in
          let* responses =
            if run_queries then
              let+ responses = Merlin.Cmd.run ~verbose ~repeats cmd in
              if filter_outliers then fltr_outliers responses else responses
            else (
              if verbose then Format.printf "%s\n%!" (Merlin.Cmd.to_string cmd);
              Ok [])
          in
          stream { Data.id; responses; cmd; file; loc; query_type };
          loop rest
    in
    loop samples
