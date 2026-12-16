open! Import

(* FIXME: make a type out of this tuple. for that, refactor the samples-reservoir interaction. *)
type sample = { id : int; sample : Location.t * Ppxlib.Longident.t option }

type t = {
  samples : sample list;
  file : File.t;
  query_type : Merlin.Query_type.t;
}

let file_traversal ~update_reservoir query_type =
  object
    inherit [bool] Ast_traverse.fold as super

    (* Possible FIXME: a longident such as [M.f] is only taken into account once all together as opposed to splitting it into [M] and [f]. to fix that, the parsing of the longident would have to be done manually (as opposed to further recursing it) in order to remember their individual location, which isn't reflected in the AST node*)
    method! longident_loc { loc = new_loc; txt = new_longident } in_vb =
      if Merlin.Query_type.(has_target query_type Longident) then
        update_reservoir (new_loc, Some new_longident);
      in_vb

    method! expression e in_vb =
      if Merlin.Query_type.(has_target query_type Expression) then
        update_reservoir (e.pexp_loc, None);
      super#expression e in_vb

    method! module_expr e in_vb =
      if Merlin.Query_type.(has_target query_type Module_expr) then
        update_reservoir (e.pmod_loc, None);
      super#module_expr e in_vb

    method! module_type_declaration d in_vb =
      if Merlin.Query_type.(has_target query_type Module_type_decl) then
        update_reservoir (d.pmtd_loc, None);
      super#module_type_declaration d in_vb

    method! module_declaration d in_vb =
      if Merlin.Query_type.(has_target query_type Module_decl) then
        update_reservoir (d.pmd_loc, None);
      super#module_declaration d in_vb

    method! value_binding vb _ = super#value_binding vb true

    method! pattern p in_vb =
      match
        ( Merlin.Query_type.(has_target query_type Var_pattern),
          in_vb,
          p.ppat_desc )
      with
      | true, false, Ppat_var { txt = _; loc } ->
          update_reservoir (loc, None);
          super#pattern p false
      | _ -> super#pattern p false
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
        Reservoir.init ~placeholder:(Location.none, None) ~random_state
          per_file_samples
      in
      let update_reservoir = Reservoir.update ~random_state reservoir in
      let traverser = file_traversal ~update_reservoir query_type in
      let _ =
        let is_in_value_binding = false in
        traverser#structure ast is_in_value_binding
      in
      let samples =
        let make_sample ~id sample = { id; sample } in
        Reservoir.get_samples ~make_sample ~id_counter reservoir
      in
      Some ({ samples; file; query_type }, id_counter + per_file_samples)
