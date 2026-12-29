(* Pure state transitions for the Section Picker (`S`) and Timeline & Merge Editor (`T`). *)

let step_program d row = Cursor.cycle ~len:3 d row

let cycle_program (w : World.t) (st : Edit.state) row d =
  let cur = st.program in
  let avail = w.available in
  let ids = List.map (fun (s : Program.section_info) -> s.id) in
  let next_p =
    match row with
    | 0 -> { cur with bachelor = Cursor.cycle_in d cur.bachelor (ids avail.bachelors) }
    | 1 -> { cur with master = Cursor.cycle_in d cur.master (ids avail.masters) }
    | _ ->
        let opts = List.map Option.some (ids avail.minors) @ [ None ] in
        { cur with minor = Cursor.cycle_in d cur.minor opts }
  in
  if next_p = cur then None else Some (Edit.Set_program next_p)

let clamp_timeline_idx (p : Profile.t) idx =
  Cursor.clamp ~len:(max 1 (List.length (Profile.span p))) idx

let step_timeline (p : Profile.t) d idx =
  Cursor.step ~len:(max 1 (List.length (Profile.span p))) d idx

let merge_timeline (w : World.t) (st : Edit.state) idx ~same_season =
  let p = World.effective_profile w st in
  match List.nth_opt (Profile.span p) idx with
  | None -> None
  | Some t -> (
      match Profile.merge_with_offset p t ~same_season with
      | None -> None
      | Some merges ->
          let tl' = { st.timeline with merges } in
          let p' = World.effective_profile w { st with timeline = tl' } in
          Some (Edit.Set_timeline tl', clamp_timeline_idx p' idx))

let unmerge_timeline (w : World.t) (st : Edit.state) idx =
  let p = World.effective_profile w st in
  match List.nth_opt (Profile.span p) idx with
  | None -> None
  | Some t ->
      let merges = Profile.unmerge_sem p t in
      if merges = st.timeline.merges then None
      else Some (Edit.Set_timeline { st.timeline with merges })

let set_timeline_start (w : World.t) (st : Edit.state) idx =
  let p = World.effective_profile w st in
  match List.nth_opt (Profile.span p) idx with
  | None -> None
  | Some t ->
      let now' = Profile.shift_sem t (-1) in
      let min_now = Profile.shift_sem st.timeline.bachelor_start (-1) in
      if
        Sem.index now' >= Sem.index min_now
        && Sem.index now' < Sem.index st.timeline.horizon
        && now' <> st.timeline.now
      then Some (Edit.Set_timeline { st.timeline with now = now' })
      else None

let shift_bachelor (st : Edit.state) d =
  let tl = st.timeline in
  let ba1' = Profile.shift_sem tl.bachelor_start d in
  if Sem.index ba1' < Sem.index tl.master_start then
    Some (Edit.Set_timeline { tl with bachelor_start = ba1' })
  else None

let shift_master (st : Edit.state) d =
  let tl = st.timeline in
  let ma1' = Profile.shift_sem tl.master_start d in
  if Sem.index ma1' > Sem.index tl.bachelor_start && Sem.index ma1' <= Sem.index tl.horizon
  then Some (Edit.Set_timeline { tl with master_start = ma1' })
  else None

let shift_horizon (w : World.t) (st : Edit.state) idx_opt d =
  let tl = st.timeline in
  let hor' = Profile.shift_sem tl.horizon d in
  if Sem.index hor' > Sem.index tl.now then
    let tl' = { tl with horizon = hor' } in
    let p' = World.effective_profile w { st with timeline = tl' } in
    let idx_opt' = Option.map (clamp_timeline_idx p') idx_opt in
    Some (Edit.Set_timeline tl', idx_opt')
  else None

let reset_timeline (w : World.t) (st : Edit.state) =
  let tl0 = w.initial.timeline in
  if st.timeline = tl0 then None else Some (Edit.Set_timeline tl0)
