(* Writing back: the edit log and the layout, as s-expressions a person can read and edit. *)

let choice = function
  | Course.Out -> "out"
  | Want { sure = true; pin = None } -> "want"
  | Want { sure = false; pin = None } -> "maybe"
  | Want { sure = true; pin = Some t } -> "(want-at " ^ Sem.to_string t ^ ")"
  | Want { sure = false; pin = Some t } -> "(maybe-at " ^ Sem.to_string t ^ ")"
  | Took t -> Printf.sprintf "(took %s)" (Sem.to_string t)

let plan_constraint (r : Plan_constraint.t) =
  let lbl =
    match r.label with
    | None -> ""
    | Some s -> Printf.sprintf " %S" s
  in
  Printf.sprintf "(constraint %s %s %S%s)"
    (if r.hard then "hard" else "soft")
    (if r.enabled then "on" else "off")
    r.source lbl

let equiv (e : Equiv.t) =
  let g =
    match e.gpa with
    | None -> ""
    | Some v -> Printf.sprintf " (gpa %s)" (Grade.show_gpa v)
  in
  Printf.sprintf "(equiv (code %s) (name %S) (sem %s) (ects %d)%s (counts %s) (satisfies %S))"
    (Code.to_string e.code) e.name (Sem.to_string e.sem) e.ects g
    (Category.name e.counts) e.satisfies_source

let edit_lines = function
  | Edit.Set (c, ch) -> [ Printf.sprintf "(set %s %s)" (Code.to_string c) (choice ch) ]
  | Rate (c, None) -> [ Printf.sprintf "(rate %s none)" (Code.to_string c) ]
  | Rate (c, Some r) -> [ Printf.sprintf "(rate %s %s)" (Code.to_string c) (Rating.show r) ]
  | Grade (c, None) -> [ Printf.sprintf "(grade %s none)" (Code.to_string c) ]
  | Grade (c, Some (Grade.Exam g)) ->
      [ Printf.sprintf "(grade %s %s)" (Code.to_string c) (Grade.show_exam g) ]
  | Grade (c, Some (Grade.Gpa g)) ->
      [ Printf.sprintf "(gpa %s %s)" (Code.to_string c) (Grade.show_gpa g) ]
  | Set_category (c, None) -> [ Printf.sprintf "(counts %s auto)" (Code.to_string c) ]
  | Set_category (c, Some id) ->
      [ Printf.sprintf "(counts %s %s)" (Code.to_string c) (Category.name id) ]
  | Note (c, None) -> [ Printf.sprintf "(note %s clear)" (Code.to_string c) ]
  | Note (c, Some text) -> [ Printf.sprintf "(note %s %S)" (Code.to_string c) text ]
  | Record_attempt (c, a) ->
      [
        Printf.sprintf "(attempt %s %s %s)" (Code.to_string c) (Sem.to_string a.sem)
          (Grade.show a.grade);
      ]
  | Set_equivs [] -> [ "(no-equivs)" ]
  | Set_equivs eqs -> List.map equiv eqs
  | Batch pairs ->
      List.map (fun (c, ch) -> Printf.sprintf "(set %s %s)" (Code.to_string c) (choice ch)) pairs
  | Set_constraints rs -> List.map plan_constraint rs
  | Set_program p ->
      [
        Printf.sprintf "(program %s %s %s)" p.bachelor p.master
          (Option.value ~default:"none" p.minor);
      ]
  | Set_timeline tl ->
      let merge_str =
        tl.merges
        |> List.map (fun (m : Profile.merge) ->
            Printf.sprintf " (merge %s %s)"
              (Profile.stage_to_string m.into_stage)
              (Profile.stage_to_string m.from_stage))
        |> String.concat ""
      in
      [
        Printf.sprintf "(timeline %s %s %s %s%s)"
          (Sem.to_string tl.bachelor_start)
          (Sem.to_string tl.master_start)
          (Sem.to_string tl.now)
          (Sem.to_string tl.horizon)
          merge_str;
      ]

let edits initial es =
  String.concat ""
    ("; your changes on top of plan.sexp, saved by the tui (s); hand edits are fine\n"
    :: (Edit.compact initial es
       |> List.concat_map edit_lines
       |> List.map (fun s -> s ^ "\n")))

let rec layout ?(indent = 0) = function
  | Layout_spec.Widget w -> w
  | (Row cs | Column cs) as l ->
      let pad = String.make (indent + 1) ' ' in
      let child (size, c) =
        let s =
          match size with
          | Layout_spec.Weight n -> "weight " ^ string_of_int n
          | Fixed n -> "fixed " ^ string_of_int n
        in
        Printf.sprintf "\n%s(%s %s)" pad s (layout ~indent:(indent + 1) c)
      in
      Printf.sprintf "(%s%s)"
        (match l with
        | Row _ -> "row"
        | _ -> "column")
        (String.concat "" (List.map child cs))

let layouts ls =
  String.concat "\n\n"
    ("; screen layouts: w cycles through them; Tab moves focus, [ ] move a widget, < > \
      resize, f flips its split"
    :: List.map
         (fun (name, l) -> Printf.sprintf "(layout %s\n %s)" name (layout ~indent:1 l))
         ls)
  ^ "\n"

let save path text = Out_channel.with_open_bin path (fun oc -> output_string oc text)
