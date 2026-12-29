open Notty
open Widget_base

(* ══ rules ══ *)
let rules f w h =
  let cells (r : Rules.t) =
    let have = Rules.have f.p f.cs r in
    let bound =
      match r.bound with
      | At_most _ -> "≤"
      | At_least _ -> ""
    in
    [
      cell r.what;
      cell ~right:true
        ~attr:(if Rules.ok f.p f.cs r then good else bad)
        (Printf.sprintf "%d/%s%d" have bound (Rules.need r));
    ]
  in
  let ws = widths (List.map cells f.w.rules) in
  let section s =
    I.vcat
      (I.string bold s
      :: List.map
           (fun r -> row ws (cells r))
           (List.filter (fun (r : Rules.t) -> r.section = s) f.w.rules))
  in
  let secs = List.map section (Rules.sections f.w.rules) in
  let beside = List.fold_left (fun a i -> a + I.width i + 3) 0 secs <= w in
  fit w h
    (if beside then I.hcat (List.concat_map (fun s -> [ s; I.void 3 1 ]) secs)
     else I.vcat (List.concat_map (fun s -> [ s; I.void 0 1 ]) secs))
