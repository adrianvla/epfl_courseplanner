open Notty
open Course

(* ══ projection: your choices onto semesters, with clear prerequisite tracks
   (continuous colored vertical chains with arrows) and explicit red-constraint notes ══ *)
let track_title sinks =
  match sinks with
  | [] -> "track"
  | [ s ] -> Paint.code_name s
  | s :: rest -> Printf.sprintf "%s+%d" (Paint.code_name s) (List.length rest)

type track_cell =
  | Courses of Code.t list
  | Pass_through of { arrow : bool; attr : A.t }
  | Empty

let content (f : Frame.t) w =
  let t_plan = Tracks.of_plan f.w.prereqs f.idx f.cs in
  let rows = Profile.span f.p in
  let track_column (tr : Tracks.track) =
    let per_row = List.map (fun t -> Tracks.at_semester f.idx t tr.courses) rows in
    let occupied = List.mapi (fun i l -> if l = [] then None else Some i) per_row in
    let first =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(min a) o) max_int occupied
    in
    let last =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(max a) o) (-1) occupied
    in
    let has_selected = List.exists (Frame.is_selected f) tr.courses in
    let base_attr = Theme.of_prereq_kind tr.kind in
    let line_attr = if has_selected then Theme.emph base_attr else base_attr in
    let cells =
      List.mapi
        (fun i codes ->
          if codes <> [] then Courses codes
          else if i > first && i < last then
            let next_occupied =
              match List.nth_opt per_row (i + 1) with
              | Some (_ :: _) -> true
              | _ -> false
            in
            Pass_through { arrow = next_occupied; attr = line_attr }
          else Empty)
        per_row
    in
    let col_w =
      List.fold_left
        (fun a c ->
          match c with
          | Courses cs ->
              List.fold_left (fun m x -> max m (Canvas.text_width (Paint.code_name x))) a cs
          | Pass_through _ -> max a 4
          | Empty -> a)
        (Canvas.text_width (track_title tr.sinks))
        cells
    in
    (track_title tr.sinks, col_w, cells)
  in
  let load_img t =
    let n = Plan.sem_ects f.cs t in
    if Frame.is_focused_semester f t then
      Canvas.text (Theme.rule_flash_code f.m.flash_on) (Paint.cap_load_text f.p n)
    else Paint.sem_load ~show_cap:true ~quiet_ok:true f.p t n
  in
  let ects_imgs = List.map load_img rows in
  let ects_w =
    List.fold_left (fun a i -> max a (I.width i)) (Canvas.text_width "ECTS") ects_imgs
  in
  let label t = Paint.sem_text ~form:`Tag f.p t in
  let label_w = List.fold_left (fun a t -> max a (Canvas.text_width (label t))) 0 rows in
  let tracks_cols = List.map track_column t_plan.tracks in
  let tracks_w = List.fold_left (fun a (_, cw, _) -> a + 2 + cw) 0 tracks_cols in
  let other_budget = max 2 (w - label_w - tracks_w - 4 - ects_w) in
  let other_imgs =
    List.map
      (fun t ->
        let here = Tracks.others t_plan f.cs t in
        if (not (List.mem t (Profile.future f.p))) || other_budget < 12 then
          if here = [] then I.empty
          else Canvas.text Theme.dim (Printf.sprintf "+%d" (List.length here))
        else Canvas.flow other_budget (List.map (fun x -> Paint.code f (code x)) here))
      rows
  in
  let other_hdr = if other_budget >= 5 then "other" else "+" in
  let other_col_w =
    min other_budget
      (List.fold_left (fun a i -> max a (I.width i)) (Canvas.text_width other_hdr) other_imgs)
  in
  let heights =
    List.mapi
      (fun r _ ->
        let th =
          List.fold_left
            (fun a (_, _, cells) ->
              match List.nth cells r with
              | Courses cs -> max a (List.length cs)
              | Pass_through _ | Empty -> a)
            1 tracks_cols
        in
        max th (I.height (List.nth other_imgs r)))
      rows
  in
  let render_track_cell ht cw = function
    | Empty -> I.void cw ht
    | Courses cs ->
        let img = I.vcat (List.map (Paint.code f) cs) in
        I.vsnap ~align:`Top ht (I.hsnap ~align:`Left cw img)
    | Pass_through { arrow; attr } ->
        (* continuous vertical connector across the entire row height, ending in ↓ *)
        let lines =
          List.init ht (fun k ->
              let glyph = if arrow && k = ht - 1 then "  ↓" else "  │" in
              I.hsnap ~align:`Left cw (Canvas.text attr glyph))
        in
        I.vcat lines
  in
  let header =
    I.hcat
      ((I.void label_w 1
       :: List.map
            (fun (nm, cw, _) ->
              I.(void 2 1 <|> hsnap ~align:`Left cw (Canvas.text Theme.bold nm)))
            tracks_cols)
      @ [
          I.(void 2 1 <|> hsnap ~align:`Left other_col_w (Canvas.text Theme.bold other_hdr));
          I.(void 2 1 <|> hsnap ~align:`Right ects_w (Canvas.text Theme.bold "ECTS"));
        ])
  in
  let body =
    List.mapi
      (fun r t ->
        let ht = List.nth heights r in
        let cell ~align img cw = I.vsnap ~align:`Top ht (I.hsnap ~align cw img) in
        I.hcat
          ((cell ~align:`Left (Paint.sem ~form:`Tag f.p t) label_w
           :: List.map
                (fun (_, cw, cells) ->
                  I.(void 2 ht <|> render_track_cell ht cw (List.nth cells r)))
                tracks_cols)
          @ [
              I.(void 2 ht <|> cell ~align:`Left (List.nth other_imgs r) other_col_w);
              I.(void 2 ht <|> cell ~align:`Right (List.nth ects_imgs r) ects_w);
            ]))
      rows
  in
  (* explicit explanation whenever anything in the projection is red *)
  let cap_alerts =
    match f.p.max_load with
    | None -> []
    | Some cap ->
        Profile.future f.p
        |> List.filter_map (fun t ->
            let n = Plan.sem_ects f.cs t in
            if n > cap then
              Some
                (Canvas.text Theme.bad
                   (Printf.sprintf "✗ %s over cap: %d/%d ECTS (+%d)"
                      (Paint.sem_text ~form:`Short f.p t) n cap (n - cap)))
            else None)
  in
  let blocking_alerts =
    Check.blocking_only f.problems
    |> List.map (fun (pr : Check.problem) ->
        I.(
          Canvas.text Theme.bad "✗ "
          <|> Paint.code f pr.code
          <|> Canvas.text Theme.bad (": " ^ pr.text)))
  in
  let legend = Canvas.line_bg Theme.surface w (Paint.code_legend ()) in
  let alerts = cap_alerts @ blocking_alerts in
  I.vcat ((legend :: header :: body) @ alerts)

let natural_height (f : Frame.t) w = Notty.I.height (content f w)
let projection (f : Frame.t) w h = Canvas.fit w h (content f w)
