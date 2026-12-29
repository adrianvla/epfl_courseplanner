(* Queries on a plan (a course list). *)
open Course

let index cs = List.fold_left (fun m x -> Code.Map.add (code x) x m) Code.Map.empty cs
let ects l = List.fold_left (fun acc x -> acc + Course.ects x) 0 l
let placed cs = List.filter (fun x -> slot x <> None && counted x) cs
let in_sem cs t = List.filter (fun x -> slot x = Some t) cs
let candidates cs = List.filter (fun x -> x.choice = Out) cs
let sem_ects cs t = ects (List.filter counted (in_sem cs t))

(* (bachelor, master) ECTS in a semester *)
let split cs t =
  let l = List.filter counted (in_sem cs t) in
  (ects (List.filter (fun x -> not (is_master x)) l), ects (List.filter is_master l))

let with_notes notes cs =
  List.filter (fun x -> slot x <> None && Code.Map.mem (code x) notes) cs
