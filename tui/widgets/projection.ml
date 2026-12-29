open Notty
open Course
open Widget_base

(* ══ projection: your choices onto BA semesters, one column per track ══ *)
let earliest f codes =
  codes
  |> List.filter_map (fun c ->
      Option.bind (Code.Map.find_opt c f.idx) (fun x -> Option.map Sem.index (slot x)))
  |> List.fold_left min max_int

let projection f w h =
  let g = f.w.prereqs in
  (* tracks among the courses you chose or took *)
  let mine = List.filter (fun x -> x.choice <> Out) f.cs in
  let mine_g =
    List.filter
      (fun (e : Prereq.edge) ->
        List.exists (fun x -> Code.equal (code x) e.after) mine
        && List.exists
             (fun b -> List.exists (fun x -> Code.equal (code x) b) mine)
             e.before)
      g
  in
  let tracks =
    Prereq.components mine_g
    |> List.map (List.filter (fun c -> List.exists (fun x -> Code.equal (code x) c) mine))
    |> List.filter (fun grp -> List.length grp > 1 && earliest f grp < max_int)
    |> List.sort (fun a b -> compare (earliest f a) (earliest f b))
  in
  let in_tracks = List.concat tracks in
  let rows = Profile.span f.p in
  let at t c =
    Option.fold ~none:false ~some:(fun x -> slot x = Some t) (Code.Map.find_opt c f.idx)
  in
  let codes_img codes =
    I.vcat (List.map (fun c -> I.string (code_attr f c) (name c)) codes)
  in
  let track_column grp =
    let cells = List.map (fun t -> List.filter (at t) grp) rows in
    let occupied = List.mapi (fun i l -> if l = [] then None else Some i) cells in
    let first =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(min a) o) max_int occupied
    in
    let last =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(max a) o) (-1) occupied
    in
    let draw i codes =
      if codes <> [] then codes_img codes
      else if i > first && i < last then I.string dim "│"
      else I.empty
    in
    (String.concat "/" (List.map name (Prereq.sinks mine_g grp)), List.mapi draw cells)
  in
  let others t =
    List.filter (fun x -> slot x = Some t && not (Prereq.mem (code x) in_tracks)) f.cs
  in
  let load t =
    let n = Plan.sem_ects f.cs t in
    I.string (if n > f.p.max_load then bad else A.empty) (string_of_int n)
  in
  let label t = Profile.tag f.p t in
  let label_w = List.fold_left (fun a t -> max a (text_width (label t))) 0 rows in
  let tracks_cols = List.map track_column tracks in
  let col_w (nm, imgs) =
    List.fold_left (fun a i -> max a (I.width i)) (text_width nm) imgs
  in
  let core_w =
    label_w + List.fold_left (fun a c -> a + 2 + col_w c) 0 tracks_cols + 2 + 4 + 2
  in
  let other_w = w - core_w - 1 in
  let other_col =
    ( "other",
      List.map
        (fun t ->
          let here = others t in
          if (not (List.mem t (Profile.future f.p))) || other_w < 14 then
            if here = [] then I.empty
            else I.string dim (Printf.sprintf "+%d" (List.length here))
          else
            flow other_w
              (List.map (fun x -> I.string (code_attr f (code x)) (name (code x))) here))
        rows )
  in
  let columns = tracks_cols @ [ other_col; ("ECTS", List.map load rows) ] in
  let heights =
    List.mapi
      (fun r _ ->
        List.fold_left (fun a (_, imgs) -> max a (I.height (List.nth imgs r))) 1 columns)
      rows
  in
  let header =
    I.hcat
      (I.void label_w 1
      :: List.map
           (fun ((nm, _) as c) ->
             I.(void 2 1 <|> hsnap ~align:`Left (col_w c) (string bold nm)))
           columns)
  in
  let body =
    List.mapi
      (fun r t ->
        let ht = List.nth heights r in
        let cell img cw = I.vsnap ~align:`Top ht (I.hsnap ~align:`Left cw img) in
        I.hcat
          (cell (I.string dim (label t)) label_w
          :: List.map
               (fun ((_, imgs) as c) ->
                 I.(void 2 ht <|> cell (List.nth imgs r) (col_w c)))
               columns))
      rows
  in
  let unplaced =
    match f.projection.unplaced with
    | [] -> []
    | l -> [ I.string bad ("nowhere ahead: " ^ String.concat ", " (List.map name l)) ]
  in
  fit w h (I.vcat ((header :: body) @ unplaced))
