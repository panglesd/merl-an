open! Import

type sample = { id : int; file : File.t; query : Merlin.Query.t }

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

let generate_located ~per_file_samples ~id_counter file query_type =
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
        let make_sample ~id query = { id; file; query } in
        Reservoir.get_samples ~make_sample ~id_counter reservoir
      in
      Some (samples, id_counter + per_file_samples)

let generate ~per_file_samples ~id_counter file query_type =
  match Merlin.Query.whole_file query_type with
  | Some query -> Some ([ { id = id_counter; file; query } ], id_counter + 1)
  | None -> generate_located ~per_file_samples ~id_counter file query_type
