(* Pure catalogue filtering, grouping, sorting, and quick block-filter cycling. *)
open Course

type season_group = Autumn_only | Spring_only | Either | History
type grouping = By_block | By_season | By_semester

type section_key =
  | Block of Category.t
  | Season of season_group
  | Term of Sem.t option

let grouping_name = function
  | By_block -> "block"
  | By_season -> "season"
  | By_semester -> "semester"

let next_grouping = function
  | By_block -> By_season
  | By_season -> By_semester
  | By_semester -> By_block

let season_group p x =
  match x.choice with
  | Took _ -> History
  | _ -> (
      let offered season =
        List.exists
          (fun (t : Sem.t) -> t.season = season && Offer.eval x.info.offer t <> Offer.No)
          (Profile.future p)
      in
      match (offered Sem.Autumn, offered Sem.Spring) with
      | true, false -> Autumn_only
      | false, true -> Spring_only
      | _ -> Either)

let season_groups = [ Autumn_only; Spring_only; Either; History ]

let grouped ~(world : World.t) ~(st : Edit.state) ~grouping ~(query : Filter_editor.query) cs
    =
  let p = World.effective_profile world st in
  let idx = Plan.index cs in
  let visible = List.filter (Filter.matches ~idx ~grades:st.grades p query.predicate) cs in
  let rank x =
    match x.choice with
    | Want { sure = true; _ } | Took _ -> 0
    | Want { sure = false; _ } -> 1
    | Out -> 2
  in
  let key x = (rank x, -.World.priority world st x, Code.to_string (code x)) in
  let sort xs = List.stable_sort (fun a b -> compare (key a) (key b)) xs in
  match grouping with
  | By_block ->
      world.categories
      |> List.filter_map (fun (cat : Category.t) ->
          match List.filter (fun x -> Category.equal x.counts cat) visible |> sort with
          | [] -> None
          | xs -> Some (Block cat, xs))
  | By_season ->
      season_groups
      |> List.filter_map (fun gr ->
          match List.filter (fun x -> season_group p x = gr) visible |> sort with
          | [] -> None
          | xs -> Some (Season gr, xs))
  | By_semester ->
      let terms = List.map Option.some (Profile.span p) @ [ None ] in
      terms
      |> List.filter_map (fun t ->
          match List.filter (fun x -> slot x = t) visible |> sort with
          | [] -> None
          | xs -> Some (Term t, xs))

let ordered ~world ~st ~grouping ~query cs =
  grouped ~world ~st ~grouping ~query cs |> List.concat_map snd

let block_filters (w : World.t) =
  let seen = ref [] in
  let add src pred =
    if not (List.mem src !seen) then (
      seen := src :: !seen;
      Some Filter_editor.{ source = src; predicate = pred })
    else None
  in
  w.categories
  |> List.filter_map (fun (c : Category.t) ->
      let path = Category.name c.id in
      if String.starts_with ~prefix:"ma/core/" path then add "ma/core/*" (Filter.Cat "ma/core/*")
      else if String.starts_with ~prefix:"ba/proped/" path then
        add "ba/proped/*" (Filter.Cat "ba/proped/*")
      else add path (Filter.Cat path))

let next_block_filter (w : World.t) (cur : Filter_editor.query) =
  let cycle = block_filters w @ [ Filter_editor.empty ] in
  let rec after = function
    | a :: b :: _ when a.Filter_editor.source = cur.source -> b
    | _ :: rest -> after rest
    | [] -> List.hd cycle
  in
  if cur.source = "" then List.hd cycle else after cycle
