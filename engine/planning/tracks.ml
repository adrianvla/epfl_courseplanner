(* Prerequisite tracks among chosen/taken courses, projected as pure data.
   Each track is a connected component of prerequisite edges within the user's plan,
   named by its sink courses, carrying its strongest edge kind, and ordered by earliest semester. *)
open Course

type track = { sinks : Code.t list; courses : Code.t list; kind : Prereq.kind }
type t = { tracks : track list; in_tracks : Code.t list }

let earliest idx codes =
  codes
  |> List.filter_map (fun c ->
      Option.bind (Code.Map.find_opt c idx) (fun x -> Option.map Sem.index (slot x)))
  |> List.fold_left min max_int

let of_plan (g : Prereq.t) (idx : Course.t Code.Map.t) (cs : Course.t list) =
  let mine = List.filter (fun x -> x.choice <> Out) cs in
  let is_mine c = List.exists (fun x -> Code.equal (code x) c) mine in
  let mine_g =
    List.filter (fun (e : Prereq.edge) -> is_mine e.after && List.exists is_mine e.before) g
  in
  let groups =
    Prereq.components mine_g
    |> List.map (List.filter is_mine)
    |> List.filter (fun grp -> List.length grp > 1 && earliest idx grp < max_int)
    |> List.sort (fun a b -> compare (earliest idx a) (earliest idx b))
  in
  let track_kind grp =
    let has_req =
      List.exists
        (fun (e : Prereq.edge) ->
          e.kind = Required && Prereq.mem e.after grp
          && List.exists (fun b -> Prereq.mem b grp) e.before)
        mine_g
    in
    if has_req then Prereq.Required else Prereq.Recommended
  in
  let tracks =
    List.map
      (fun courses ->
        { sinks = Prereq.sinks mine_g courses; courses; kind = track_kind courses })
      groups
  in
  { tracks; in_tracks = List.concat groups }

let at_semester idx t codes =
  List.filter
    (fun c -> Option.fold ~none:false ~some:(fun x -> slot x = Some t) (Code.Map.find_opt c idx))
    codes

let others t_plan cs sem =
  List.filter (fun x -> slot x = Some sem && not (Prereq.mem (code x) t_plan.in_tracks)) cs
