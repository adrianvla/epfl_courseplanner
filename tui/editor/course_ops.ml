(* Pure course-choice transitions: sliding pins, cycling status, retakes, bulk edits, ratings, URLs. *)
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

(* Cycle course status. On a failed uncompensated taken course, records the failed attempt
   in Edit.attempts and re-queues the course as Want (retake). *)
let cycle_edits (st : Edit.state) cs x =
  match x.choice with
  | Want { sure = true; pin } -> [ Edit.Set (code x, Want { sure = false; pin }) ]
  | Want { sure = false; _ } -> [ Edit.Set (code x, Out) ]
  | Out -> [ Edit.Set (code x, Want { sure = true; pin = None }) ]
  | Took t -> (
      match (Code.Map.find_opt (code x) st.grades, Grade.outcome st.grades cs x) with
      | Some g, Grade.Failed ->
          [
            Edit.Record_attempt (code x, { sem = t; grade = g });
            Edit.Grade (code x, None);
            Edit.Set (code x, Want { sure = true; pin = None });
          ]
      | _ -> [ Edit.Set (code x, Out) ])

let cycle_label ?(failed = false) x =
  match x.choice with
  | Want { sure = true; _ } -> "maybe"
  | Want { sure = false; _ } -> "remove"
  | Out -> "choose"
  | Took _ -> if failed then "retake" else "remove"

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
