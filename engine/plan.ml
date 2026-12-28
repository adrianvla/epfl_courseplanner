(* Queries on a plan (a course list). *)
open Course

let ects l = List.fold_left (fun acc x -> acc + x.ects) 0 l
let placed cs = List.filter (fun x -> x.slot <> None && counted x) cs
let where p cs = ects (List.filter p (placed cs))
let in_sem cs t = List.filter (fun x -> x.slot = Some t) cs
let on_bench cs = List.filter (fun x -> x.slot = None) cs
let sem_ects cs t = ects (List.filter counted (in_sem cs t))

(* (bachelor, master) ECTS in a semester *)
let split cs t =
  let l = List.filter counted (in_sem cs t) in
  (ects (List.filter (fun x -> not (is_ma x)) l), ects (List.filter is_ma l))

let checks cs =
  List.filter
    (fun x ->
      x.slot <> None
      &&
      match x.status with
      | Check _ -> true
      | _ -> false)
    cs

(* placed where they can't be *)
let misplaced cs =
  List.filter
    (fun x ->
      match current_issue x with
      | Some (Not_given | Too_early) -> true
      | _ -> false)
    cs
