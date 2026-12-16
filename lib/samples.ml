open! Import

type sample = { id : int; query : Merlin.Query.t }

type t = {
  samples : sample list;
  file : File.t;
  query_type : Merlin.Query_type.t;
}

let file_traversal visit =
  object
    inherit [bool] Ast_traverse.fold as super

    (* Possible FIXME: a longident such as [M.f] is only taken into account once all together as opposed to splitting it into [M] and [f]. to fix that, the parsing of the longident would have to be done manually (as opposed to further recursing it) in order to remember their individual location, which isn't reflected in the AST node*)
    method! longident_loc longident in_vb =
      visit (Merlin.Query.Longident longident);
      in_vb

    method! expression e in_vb =
      visit (Expression e.pexp_loc);
      super#expression e in_vb

    method! module_expr e in_vb =
      visit (Module_expr e.pmod_loc);
      super#module_expr e in_vb

    method! module_type_declaration d in_vb =
      visit (Module_type_decl d.pmtd_loc);
      super#module_type_declaration d in_vb

    method! module_declaration d in_vb =
      visit (Module_decl d.pmd_loc);
      super#module_declaration d in_vb

    method! value_binding vb _ = super#value_binding vb true

    method! pattern p in_vb =
      (match p.ppat_desc with
      | Ppat_var { txt = _; loc } when not in_vb -> visit (Var_pattern loc)
      | _ -> ());
      super#pattern p false
  end

let generate ~per_file_samples ~id_counter file query_type =
  match File.parse_impl file with
  | exception _ -> None
  | ast ->
      (* FIXME: filter out locations that would return an error anyways (possibly similar to how patterns are filtered out for [case-analysis] if they belong to a value binding) *)
      (* TODO: add info to each sample about what kind of node it corresponds to (interesting for queries with more than one possible type of node) *)
      let str = File.filename file in
      let random_state = Reservoir.Random_state.make str in
      let reservoir =
        Reservoir.init ~placeholder:Merlin.Query.Errors ~random_state
          per_file_samples
      in
      let visit node =
        Merlin.Query.of_node query_type node
        |> Option.iter (Reservoir.update ~random_state reservoir)
      in
      let traverser = file_traversal visit in
      let _ =
        let is_in_value_binding = false in
        traverser#structure ast is_in_value_binding
      in
      let samples =
        let make_sample ~id query = { id; query } in
        Reservoir.get_samples ~make_sample ~id_counter reservoir
      in
      Some ({ samples; file; query_type }, id_counter + per_file_samples)

let analyze ~run_queries ~init_cache ~merlin ~repeats ~stream ~filter_outliers
    ~verbose { samples; file; query_type } =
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
      | { id; query } :: rest ->
          let cmd = Merlin.Cmd.make ~file ~query merlin in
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
          let loc = Merlin.Query.loc query in
          stream { Data.id; responses; cmd; file; loc; query_type };
          loop rest
    in
    loop samples
