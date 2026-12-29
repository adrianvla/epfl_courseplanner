(* Interest ratings, 1 to 3 in half steps, and the lift: a course is worth at least
   as much as the best thing it unlocks. Health flows down the graph; interest flows up. *)

let clamp r = Float.max 1. (Float.min 3. r)

let show r =
  if Float.is_integer r then Printf.sprintf "%.0f" r else Printf.sprintf "%.1f" r

let rec effective (g : Prereq.t) ratings ?(seen = []) c =
  if Prereq.mem c seen then None
  else
    let unlocked =
      Prereq.out_of g c
      |> List.filter_map (fun (e : Prereq.edge) ->
          effective g ratings ~seen:(c :: seen) e.after)
    in
    List.fold_left
      (fun acc r -> Some (Option.fold ~none:r ~some:(Float.max r) acc))
      (Code.Map.find_opt c ratings) unlocked

(* which unlocked course lifts it, if any *)
let lifted_by g ratings c =
  let own = Code.Map.find_opt c ratings in
  Prereq.out_of g c
  |> List.find_map (fun (e : Prereq.edge) ->
      match (effective g ratings e.after, own) with
      | Some r, None -> Some (e.after, r)
      | Some r, Some o when r > o -> Some (e.after, r)
      | _ -> None)
