open Notty
open Course

(* ══ weeks: every semester's timetable on one page; rows autumn/spring, cols academic years ══ *)
let mini_week (f : Frame.t) t w h =
  let here = Week.of_semester f.cs t in
  let hours = Week.hours ~until:18 here in
  let col_w = max 3 ((w - 3) / 5) in
  let cell d hr =
    let es = Week.cell here d hr in
    if Week.clash es then
      let more = Printf.sprintf "+%d" (List.length es - 1) in
      let s =
        Canvas.truncate (col_w - 1 - String.length more) (Paint.code_name (List.hd es).code)
        ^ more
      in
      I.hsnap ~align:`Left col_w (Canvas.text Theme.clash s)
    else
      match es with
      | [] -> I.void col_w 1
      | e :: _ ->
          let label = if Week.continues here d hr e then "│" else Paint.code_name e.code in
          I.hsnap ~align:`Left col_w (Paint.code ~width:(col_w - 1) ~label f e.code)
  in
  let total_ects = Plan.sem_ects f.cs t in
  let title =
    I.hcat
      [
        Paint.sem ~form:`Full ~attr:Theme.bold f.p t;
        Canvas.space 2;
        Paint.load ~show_cap:false ~quiet_ok:true f.p total_ects;
        Canvas.text Theme.dim " ECTS";
      ]
  in
  let days =
    I.hcat
      (I.void 3 1
      :: List.map
           (fun d -> I.hsnap ~align:`Left col_w (Canvas.text Theme.dim (Slot.day_name d)))
           Slot.days)
  in
  let rows =
    List.map
      (fun hr ->
        I.hcat
          (I.hsnap ~align:`Right 2 (Canvas.text Theme.dim (string_of_int hr))
          :: I.void 1 1
          :: List.map (fun d -> cell d hr) Slot.days))
      hours
  in
  let clash_line (sp : Week.clash_span) =
    I.hcat
      [
        Canvas.text Theme.bad
          (Printf.sprintf "%s %d–%d  " (Slot.day_name sp.day) sp.start sp.stop);
        Canvas.hjoin ~sep:(Canvas.text Theme.bad " × ") (List.map (Paint.code f) sp.codes);
      ]
  in
  let spans = Week.clash_spans here in
  let untimed = Week.untimed here in
  let foot =
    (if spans = [] then [ Canvas.text Theme.good "no clashes" ]
     else List.map clash_line spans)
    @
    match untimed with
    | [] -> []
    | l ->
        [
          I.hcat
            [
              Canvas.text Theme.dim "no timetable: ";
              Canvas.hjoin ~sep:(Canvas.text Theme.dim ", ")
                (List.map (fun x -> Paint.code f (code x)) l);
            ];
        ]
  in
  Canvas.fit w h (I.vcat ((title :: days :: rows) @ foot))

let weeks (f : Frame.t) w h =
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
  Canvas.fit w h
    (I.vcat
       [
         I.hcat (List.map (fun y -> pane y Sem.Autumn) years);
         I.hcat (List.map (fun y -> pane y Sem.Spring) years);
       ])
