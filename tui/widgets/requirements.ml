open Notty

(* ══ rules: degree requirement progress ══ *)
let content (f : Frame.t) w =
  let cells (r : Rules.t) =
    let have = Rules.have f.p f.cs r in
    let bound =
      match r.bound with
      | At_most _ -> "≤"
      | At_least _ -> ""
    in
    [
      Canvas.Table.text r.what;
      Canvas.Table.text ~right:true
        ~attr:(if Rules.ok f.p f.cs r then Theme.good else Theme.bad)
        (Printf.sprintf "%d/%s%d" have bound (Rules.need r));
    ]
  in
  let ws = Canvas.Table.widths (List.map cells f.w.rules) in
  let section s =
    I.vcat
      (Canvas.text Theme.bold s
      :: List.map
           (fun r -> Canvas.Table.row ws (cells r))
           (List.filter (fun (r : Rules.t) -> r.section = s) f.w.rules))
  in
  let secs = List.map section (Rules.sections f.w.rules) in
  let beside = List.fold_left (fun a i -> a + I.width i + 3) 0 secs <= w in
  if beside then Canvas.hjoin ~sep:(I.void 3 1) secs
  else Canvas.vjoin ~sep:(I.void 0 1) secs

let natural_height (f : Frame.t) w = Notty.I.height (content f w)
let rules (f : Frame.t) w h = Canvas.fit w h (content f w)
