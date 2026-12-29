open Notty
open Course
open Widget_base

(* ══ weeks: every semester's week on one page; rows autumn/spring, columns academic years ══ *)
let mini_week f t w h =
  let here = Week.of_semester f.cs t in
  let hours = Week.hours ~until:18 here in
  let col_w = max 3 ((w - 3) / 5) in
  let cell d hr =
    let es = Week.cell here d hr in
    if Week.clash es then
      let more = Printf.sprintf "+%d" (List.length es - 1) in
      let s = truncate (col_w - 1 - String.length more) (name (List.hd es).code) ^ more in
      I.hsnap ~align:`Left col_w (I.string A.(fg white ++ bg red) s)
    else
      match es with
      | [] -> I.void col_w 1
      | e :: _ ->
          let attr = if e.counted then code_attr f e.code else A.(dim ++ st italic) in
          let s = if Week.continues here d hr e then "│" else name e.code in
          I.hsnap ~align:`Left col_w (I.string attr (truncate (col_w - 1) s))
  in
  let ba, ma = Plan.split f.cs t in
  let title =
    I.hcat
      [
        I.string bold (Profile.tag f.p t ^ " " ^ Sem.to_string t);
        I.string dim (Printf.sprintf "  %d ECTS" (ba + ma));
      ]
  in
  let days =
    I.hcat
      (I.void 3 1
      :: List.map
           (fun d -> I.hsnap ~align:`Left col_w (I.string dim (Slot.day_name d)))
           Slot.days)
  in
  let rows =
    List.map
      (fun hr ->
        I.hcat
          (I.hsnap ~align:`Right 2 (I.string dim (string_of_int hr))
          :: I.void 1 1
          :: List.map (fun d -> cell d hr) Slot.days))
      hours
  in
  (* below the grid, as many clashes as fit, merged over consecutive hours *)
  let clashes = Week.clashes here in
  let merged =
    List.fold_left
      (fun acc (d, hr, codes) ->
        match acc with
        | (d', a, b, cs) :: rest when d' = d && b = hr && cs = codes ->
            (d, a, hr + 1, cs) :: rest
        | _ -> (d, hr, hr + 1, codes) :: acc)
      [] clashes
    |> List.rev
  in
  let clash_line (d, a, b, cs) =
    I.string bad
      (truncate w
         (Printf.sprintf "%s %d–%d  %s" (Slot.day_name d) a b
            (String.concat " × " (List.map name cs))))
  in
  let untimed = List.filter (fun (x : Course.t) -> counted x && x.info.slots = []) here in
  let foot =
    (if merged = [] then [ I.string good "no clashes" ] else List.map clash_line merged)
    @
    match untimed with
    | [] -> []
    | l ->
        [
          I.string dim
            (truncate w
               ("no timetable: "
               ^ String.concat ", " (List.map (fun x -> name (code x)) l)));
        ]
  in
  fit w h (I.vcat ((title :: days :: rows) @ foot))

let weeks f w h =
  let span = Profile.span f.p in
  let years = List.sort_uniq compare (List.map Sem.academic_year span) in
  let cols = max 1 (List.length years) in
  let cw = w / cols and rh = h / 2 in
  let at year season =
    List.find_opt
      (fun (t : Sem.t) -> Sem.academic_year t = year && t.season = season)
      span
  in
  let pane year season =
    match at year season with
    | Some t -> I.(mini_week f t (cw - 3) rh <|> void 3 rh)
    | None -> I.void cw rh
  in
  fit w h
    (I.vcat
       [
         I.hcat (List.map (fun y -> pane y Sem.Autumn) years);
         I.hcat (List.map (fun y -> pane y Sem.Spring) years);
       ])
