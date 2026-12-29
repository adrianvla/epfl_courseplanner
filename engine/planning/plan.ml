(* Queries on a plan (a course list), optionally grade-aware for earned ECTS. *)
open Course

let index cs = List.fold_left (fun m x -> Code.Map.add (code x) x m) Code.Map.empty cs
let ects l = List.fold_left (fun acc x -> acc + Course.ects x) 0 l

let earned ?(grades = Code.Map.empty) cs x = Grade.earns_ects grades cs x

let placed ?(grades = Code.Map.empty) cs =
  List.filter (fun x -> slot x <> None && earned ~grades cs x) cs

let in_sem cs t = List.filter (fun x -> slot x = Some t) cs
let candidates cs = List.filter (fun x -> x.choice = Out) cs

let sem_ects ?(grades = Code.Map.empty) cs t =
  ects (List.filter (earned ~grades cs) (in_sem cs t))

(* (bachelor, master) ECTS in a semester *)
let split ?(grades = Code.Map.empty) cs t =
  let l = List.filter (earned ~grades cs) (in_sem cs t) in
  (ects (List.filter (fun x -> not (is_master x)) l), ects (List.filter is_master l))

let with_notes notes cs =
  List.filter (fun x -> slot x <> None && Code.Map.mem (code x) notes) cs
