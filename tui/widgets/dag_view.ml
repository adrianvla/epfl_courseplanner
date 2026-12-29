open Notty
open Course

(* ══ dag: visual prerequisite DAG with Unicode box-drawing merges & forks,
   powered by engine/domain/dag.ml (Data -> Dag.blocks -> 2D terminal graph). ══ *)

let node_image (f : Frame.t) c =
  let code_i = Paint.code ~arrows:false f c in
  let sem_i =
    match Code.Map.find_opt c f.idx with
    | None -> Canvas.text Theme.dim " (ext)"
    | Some x -> (
        match (x.choice, slot x) with
        | Out, _ -> Canvas.text Theme.dim " (out)"
        | _, Some t -> I.(Canvas.space 1 <|> Paint.sem ~form:`Short ~attr:Theme.dim f.p t)
        | _, None -> Canvas.text Theme.bad " (?)" )
  in
  I.(code_i <|> sem_i)

let edge_attr ~emph ~met kind =
  let base =
    if not met then Theme.bad
    else match kind with Prereq.Required -> Theme.required | Prereq.Recommended -> Theme.recommended
  in
  if emph then Theme.emph base else base

let arrow_str ~met kind =
  match (met, kind) with
  | false, Prereq.Required -> "──✗ "
  | false, Prereq.Recommended -> "┄┄✗ "
  | true, Prereq.Required -> "──→ "
  | true, Prereq.Recommended -> "┄┄⇢ "

let edge_emph (f : Frame.t) a b =
  Frame.is_selected f a || Frame.is_selected f b

(* Render a Dag.tree as a list of lines + its attachment row index (0-based). *)
let rec render_tree (f : Frame.t) (Dag.Node { code = u; children }) : image list * int =
  let label = node_image f u in
  match children with
  | [] -> ([ label ], 0)
  | [ (kind, met, (Dag.Node { code = v; _ } as child)) ] ->
      let child_lines, attach = render_tree f child in
      let attr = edge_attr ~emph:(edge_emph f u v) ~met kind in
      let conn = Canvas.text attr (" " ^ arrow_str ~met kind) in
      let indent = I.void (I.width label + I.width conn) 1 in
      let lines =
        List.mapi
          (fun i line ->
            if i = attach then I.(label <|> conn <|> line) else I.(indent <|> line))
          child_lines
      in
      (lines, attach)
  | many ->
      let rendered =
        List.map
          (fun (kind, met, (Dag.Node { code = v; _ } as ch)) ->
            let ls, att = render_tree f ch in
            (kind, met, v, ls, att))
          many
      in
      let total = List.fold_left (fun a (_, _, _, ls, _) -> a + List.length ls) 0 rendered in
      let n = List.length rendered in
      let indent = I.void (I.width label + 1) 1 in
      let rec assemble idx row_acc = function
        | [] -> []
        | (kind, met, v, ls, att) :: rest ->
            let is_first = idx = 0 in
            let is_last = idx = n - 1 in
            let attr = edge_attr ~emph:(edge_emph f u v) ~met kind in
            let rail_attr = Theme.dim in
            let arm = arrow_str ~met kind in
            let piece =
              List.mapi
                (fun j line ->
                  let left_prefix =
                    if is_first && j = att then I.(label <|> Canvas.space 1) else indent
                  in
                  let branch =
                    if j = att then
                      let joint =
                        if is_first then "─┬"
                        else if is_last then " └"
                        else " ├"
                      in
                      I.(Canvas.text attr joint <|> Canvas.text attr arm)
                    else if (not is_last) && (not is_first || j > att) then
                      I.(Canvas.text rail_attr " │" <|> I.void (Canvas.text_width arm) 1)
                    else I.void (2 + Canvas.text_width arm) 1
                  in
                  I.(left_prefix <|> branch <|> line))
                ls
            in
            ignore (total, row_acc);
            piece @ assemble (idx + 1) (row_acc + List.length ls) rest
      in
      let lines = assemble 0 0 rendered in
      let first_att = match rendered with (_, _, _, _, att) :: _ -> att | [] -> 0 in
      (lines, first_att)

let render_block (f : Frame.t) = function
  | Dag.Tree t -> I.vcat (fst (render_tree f t))
  | Dag.Merge { sources; target = (Dag.Node { code = v; _ } as target) } ->
      let src_imgs = List.map (fun (c, k, met) -> (c, k, met, node_image f c)) sources in
      let src_w =
        List.fold_left (fun a (_, _, _, img) -> max a (I.width img)) 0 src_imgs
      in
      let n_src = List.length src_imgs in
      let mid = n_src / 2 in
      let any_req =
        List.exists (fun (_, k, _) -> k = Prereq.Required) sources
      in
      let all_met = List.for_all (fun (_, _, m) -> m) sources in
      let any_emph =
        Frame.is_selected f v
        || List.exists (fun (c, _, _) -> Frame.is_selected f c) sources
      in
      let merge_kind = if any_req then Prereq.Required else Prereq.Recommended in
      let merge_attr = edge_attr ~emph:any_emph ~met:all_met merge_kind in
      let out_arrow = arrow_str ~met:all_met merge_kind in
      let target_lines, target_att = render_tree f target in
      let total_h = max n_src (mid + List.length target_lines - target_att) in
      let src_row i =
        match List.nth_opt src_imgs i with
        | Some (c, k, met, img) ->
            let eattr = edge_attr ~emph:(edge_emph f c v) ~met k in
            let padded = I.hsnap ~align:`Left src_w img in
            let cap =
              if i = 0 && i = mid then "─┬"
              else if i = 0 then "─┐"
              else if i = n_src - 1 && i = mid then "─┴"
              else if i = n_src - 1 then "─┘"
              else if i = mid then "─┼"
              else "─┤"
            in
            I.(padded <|> Canvas.space 1 <|> Canvas.text eattr cap)
        | None -> I.void (src_w + 3) 1
      in
      let right_row i =
        let t_idx = i - mid + target_att in
        let conn =
          if i = mid then Canvas.text merge_attr out_arrow
          else I.void (Canvas.text_width out_arrow) 1
        in
        let tgt =
          if t_idx < 0 then I.empty
          else Option.value ~default:I.empty (List.nth_opt target_lines t_idx)
        in
        I.(conn <|> tgt)
      in
      I.vcat (List.init total_h (fun i -> I.(src_row i <|> right_row i)))

(* First-Fit Decreasing shelf packing: groups same-height DAG blocks side-by-side
   within width [w] to minimize total vertical height with zero wasted whitespace. *)
let pack_blocks ~gap w (imgs : image list) =
  let sorted =
    List.stable_sort
      (fun a b ->
        let c = compare (I.height b) (I.height a) in
        if c <> 0 then c else compare (I.width b) (I.width a))
      imgs
  in
  let rec place img = function
    | [] -> [ (I.width img, [ img ]) ]
    | (sw, row) :: rest when sw + gap + I.width img <= w ->
        (sw + gap + I.width img, row @ [ img ]) :: rest
    | shelf :: rest -> shelf :: place img rest
  in
  let shelves = List.fold_left (fun acc img -> place img acc) [] sorted in
  List.map
    (fun (_, row) ->
      let rh = List.fold_left (fun a i -> max a (I.height i)) 0 row in
      Canvas.hjoin ~sep:(I.void gap rh)
        (List.map (fun i -> I.vsnap ~align:`Top rh i) row))
    shelves

let selected_extra_row (f : Frame.t) (plan_edges : Dag.edge list) =
  match f.selected with
  | None -> None
  | Some sel ->
      let sc = code sel in
      let already_shown =
        List.exists
          (fun (e : Dag.edge) -> Code.equal e.from_c sc || Code.equal e.to_c sc)
          plan_edges
      in
      if already_shown then None
      else
        let inc, out = Dag.for_course ~equivs:f.equivs f.w.prereqs f.w.assumed f.idx sc in
        if inc = [] && out = [] then None
        else
          let fmt_side ~is_in es =
            if es = [] then I.empty
            else
              let has_req = List.exists (fun (e : Dag.edge) -> e.kind = Prereq.Required) es in
              let all_met = List.for_all (fun (e : Dag.edge) -> e.met) es in
              let kind = if has_req then Prereq.Required else Prereq.Recommended in
              let attr = edge_attr ~emph:true ~met:all_met kind in
              let arrow = Canvas.text attr (" " ^ arrow_str ~met:all_met kind) in
              let nodes =
                es
                |> List.map (fun (e : Dag.edge) ->
                    node_image f (if is_in then e.from_c else e.to_c))
                |> Canvas.hjoin ~sep:(Canvas.text Theme.dim ", ")
              in
              if is_in then I.(nodes <|> arrow) else I.(arrow <|> nodes)
          in
          Some
            I.(
              Canvas.text Theme.dim "focus  "
              <|> fmt_side ~is_in:true inc
              <|> node_image f sc
              <|> fmt_side ~is_in:false out)

let content (f : Frame.t) w =
  let legend =
    Canvas.line_bg Theme.surface w
      (Canvas.split_lr w (Paint.code_legend ())
         (Canvas.text Theme.dim "T: timeline/merges"))
  in
  let plan_edges = Dag.edges_of_plan ~equivs:f.equivs f.w.prereqs f.w.assumed f.idx in
  let blocks = Dag.blocks ~equivs:f.equivs f.w.prereqs f.w.assumed f.idx in
  let graph_rows =
    match blocks with
    | [] -> [ Canvas.text Theme.dim "No prerequisite chains among chosen courses" ]
    | bs ->
        let imgs = List.map (render_block f) bs in
        pack_blocks ~gap:4 w imgs
  in
  let focus_row = Option.to_list (selected_extra_row f plan_edges) in
  I.vcat (legend :: focus_row @ graph_rows)

let natural_height (f : Frame.t) w = I.height (content f w)
let widget (f : Frame.t) w h = Canvas.fit w h (content f w)
