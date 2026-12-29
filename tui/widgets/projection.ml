open Notty
open Course

(* ══ projection: your choices onto semesters, one compact column per prerequisite track ══ *)
let track_title sinks =
  match sinks with
  | [] -> "track"
  | [ s ] -> Paint.code_name s
  | s :: rest -> Printf.sprintf "%s+%d" (Paint.code_name s) (List.length rest)

let projection (f : Frame.t) w h =
  let t_plan = Tracks.of_plan f.w.prereqs f.idx f.cs in
  let rows = Profile.span f.p in
  let codes_img codes = I.vcat (List.map (Paint.code f) codes) in
  let track_column (tr : Tracks.track) =
    let cells = List.map (fun t -> Tracks.at_semester f.idx t tr.courses) rows in
    let occupied = List.mapi (fun i l -> if l = [] then None else Some i) cells in
    let first =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(min a) o) max_int occupied
    in
    let last =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(max a) o) (-1) occupied
    in
    let draw i codes =
      if codes <> [] then codes_img codes
      else if i > first && i < last then Canvas.text Theme.dim "│"
      else I.empty
    in
    (track_title tr.sinks, List.mapi draw cells)
  in
  let load_img t = Paint.load ~show_cap:false ~quiet_ok:true f.p (Plan.sem_ects f.cs t) in
  let label t = Paint.sem_text ~form:`Tag f.p t in
  let label_w = List.fold_left (fun a t -> max a (Canvas.text_width (label t))) 0 rows in
  let tracks_cols = List.map track_column t_plan.tracks in
  let col_w (nm, imgs) =
    List.fold_left (fun a i -> max a (I.width i)) (Canvas.text_width nm) imgs
  in
  let ects_w = 4 in
  let core_w =
    label_w + List.fold_left (fun a c -> a + 2 + col_w c) 0 tracks_cols + 2 + ects_w + 2
  in
  let other_w = max 0 (w - core_w) in
  let other_col =
    ( "other",
      List.map
        (fun t ->
          let here = Tracks.others t_plan f.cs t in
          if (not (List.mem t (Profile.future f.p))) || other_w < 12 then
            if here = [] then I.empty
            else Canvas.text Theme.dim (Printf.sprintf "+%d" (List.length here))
          else Canvas.flow other_w (List.map (fun x -> Paint.code f (code x)) here))
        rows )
  in
  let columns = tracks_cols @ [ other_col ] in
  let ects_imgs = List.map load_img rows in
  let heights =
    List.mapi
      (fun r _ ->
        List.fold_left (fun a (_, imgs) -> max a (I.height (List.nth imgs r))) 1 columns)
      rows
  in
  let header =
    I.hcat
      ((I.void label_w 1
       :: List.map
            (fun ((nm, _) as c) ->
              I.(void 2 1 <|> hsnap ~align:`Left (col_w c) (Canvas.text Theme.bold nm)))
            columns)
      @ [ I.(void 2 1 <|> hsnap ~align:`Right ects_w (Canvas.text Theme.bold "ECTS")) ])
  in
  let body =
    List.mapi
      (fun r t ->
        let ht = List.nth heights r in
        let cell ~align img cw = I.vsnap ~align:`Top ht (I.hsnap ~align cw img) in
        I.hcat
          ((cell ~align:`Left (Paint.sem ~form:`Tag f.p t) label_w
           :: List.map
                (fun ((_, imgs) as c) ->
                  I.(void 2 ht <|> cell ~align:`Left (List.nth imgs r) (col_w c)))
                columns)
          @ [ I.(void 2 ht <|> cell ~align:`Right (List.nth ects_imgs r) ects_w) ]))
      rows
  in
  let unplaced =
    match f.projection.unplaced with
    | [] -> []
    | l ->
        [
          I.hcat
            [
              Canvas.text Theme.bad "nowhere ahead: ";
              Canvas.hjoin ~sep:(Canvas.text Theme.dim ", ") (List.map (Paint.code f) l);
            ];
        ]
  in
  Canvas.fit w h (I.vcat ((header :: body) @ unplaced))
