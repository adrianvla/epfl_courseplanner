(* Pure course-choice transitions: sliding pins, cycling status, bulk edits, ratings, URLs. *)
open Course

let slid (p : Profile.t) x d =
  match (x.choice, slot x) with
  | Want w, Some t -> (
      let window = Schedule.window p x in
      let rec pos i = function
        | [] -> None
        | y :: r -> if y = t then Some i else pos (i + 1) r
      in
      match pos 0 window with
      | Some i when i + d >= 0 && i + d < List.length window ->
          Some (Want { w with pin = Some (List.nth window (i + d)) })
      | _ -> None)
  | _ -> None

let unpinned x =
  match x.choice with
  | Want ({ pin = Some _; _ } as w) -> Some (Want { w with pin = None })
  | _ -> None

let cycled x =
  match x.choice with
  | Want { sure = true; pin } -> Want { sure = false; pin }
  | Want { sure = false; _ } -> Out
  | Out -> Want { sure = true; pin = None }
  | Took (t, Pending) -> Took (t, Passed)
  | Took (t, Passed) -> Took (t, Failed)
  | Took (t, Failed) -> Took (t, Pending)

let cycle_label x =
  match x.choice with
  | Want { sure = true; _ } -> "maybe"
  | Want { sure = false; _ } -> "remove"
  | Out -> "choose"
  | Took (_, Pending) -> "passed"
  | Took (_, Passed) -> "failed"
  | Took (_, Failed) -> "pending"

let page_url x =
  match x.info.page with
  | Some slug -> Some ("https://edu.epfl.ch/coursebook/fr/" ^ slug)
  | None -> None

let nudge_rating (st : Edit.state) d x =
  let own = Option.value ~default:2. (Code.Map.find_opt (code x) st.ratings) in
  Edit.Rate (code x, Some (Rating.clamp (own +. d)))

let bulk_edit visible f =
  let pairs =
    visible
    |> List.filter_map (fun x ->
        match f x with
        | Some ch when ch <> x.choice -> Some (code x, ch)
        | _ -> None)
  in
  match pairs with
  | [] -> None
  | ps -> Some (Edit.Batch ps)
