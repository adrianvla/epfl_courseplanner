(* Pure state transitions for the unified Constraints list and Constraint Editor popup. *)

type draft = {
  index : int option;  (** None = new constraint; Some i = editing existing rule i *)
  hard : bool;
  editor : Filter_editor.t;
}

let open_new () = { index = None; hard = false; editor = Filter_editor.start_text "" }

let open_edit (rules : Plan_constraint.t list) cur =
  match List.nth_opt rules cur with
  | None -> open_new ()
  | Some r ->
      { index = Some cur; hard = r.hard; editor = Filter_editor.start_text r.source }

let map_rules (rules : Plan_constraint.t list) f =
  let rules' = f rules in
  if rules' = rules then None else Some (Edit.Set_constraints rules')

let toggle rules cur =
  map_rules rules
    (List.mapi (fun i (r : Plan_constraint.t) ->
         if i = cur then { r with enabled = not r.enabled } else r))

let toggle_hard rules cur =
  map_rules rules
    (List.mapi (fun i (r : Plan_constraint.t) ->
         if i = cur then { r with hard = not r.hard } else r))

let delete rules cur =
  map_rules rules (List.filteri (fun i _ -> i <> cur))

let violator_query (w : World.t) (st : Edit.state) cs proj cur =
  let evals = World.evaluate_constraints w st cs proj in
  match List.nth_opt evals cur with
  | None -> None
  | Some ev ->
      let source, predicate = Plan_constraint.violator_filter ev in
      if source = "" then None else Some Filter_editor.{ source; predicate }

let update_editor (w : World.t) (p : Profile.t) d action =
  let editor = Filter_editor.update ~profile:p ~constraints:true w d.editor action in
  { d with editor }

let apply_editor (w : World.t) (st : Edit.state) (p : Profile.t) d =
  match Filter_format.parse_constraint ~profile:p w.categories d.editor.text with
  | Error _ -> None
  | Ok spec ->
      let source = String.trim d.editor.text in
      let rule : Plan_constraint.t =
        { label = None; source; spec; hard = d.hard; enabled = true }
      in
      let rules' =
        match d.index with
        | None -> st.constraints @ [ rule ]
        | Some idx ->
            List.mapi
              (fun i (r : Plan_constraint.t) ->
                if i = idx then { rule with label = r.label; enabled = r.enabled } else r)
              st.constraints
      in
      let edit =
        if rules' = st.constraints then None else Some (Edit.Set_constraints rules')
      in
      let next_cursor =
        match d.index with
        | Some idx -> idx
        | None -> max 0 (List.length rules' - 1)
      in
      Some (edit, next_cursor)
