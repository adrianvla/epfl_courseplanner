(* How healthy each course is, propagated along the prerequisite graph.
   Levels form a lattice, Ok < Shaky < Broken, joined by taking the worse one. A course's
   health = its own problems joined with what flows in through its edges: a required edge
   passes health on unchanged (through its best alternative), a recommended one caps it at Shaky. *)

type level = Ok | Shaky | Broken

type t = {
  level : level;
  via : Code.t list;  (** [] = its own problem; else the path to the cause *)
}

let ok = { level = Ok; via = [] }
let join a b = if compare b.level a.level > 0 then b else a
let best a b = if compare b.level a.level < 0 then b else a

let through (kind : Prereq.kind) h =
  match (kind, h.level) with
  | Recommended, Broken -> { h with level = Shaky }
  | _ -> h

let own problems c =
  match Check.worst (Check.of_course problems c) with
  | Some Blocking -> { level = Broken; via = [] }
  | Some Advisory -> { level = Shaky; via = [] }
  | None -> ok

(* computed for every course at once with pure map memoisation; [seen] guards against cycles *)
let all (g : Prereq.t) problems (cs : Course.t list) =
  let rec of_course seen memo c =
    match Code.Map.find_opt c memo with
    | Some h -> (h, memo)
    | None ->
        if Prereq.mem c seen then ({ level = Broken; via = [] }, memo)
        else
          let inherited memo (e : Prereq.edge) =
            (* an edge is only as bad as its best alternative *)
            let up, memo =
              List.fold_left
                (fun (acc, memo) b ->
                  let h, memo = of_course (c :: seen) memo b in
                  let h = if h.level = Ok then ok else { h with via = b :: h.via } in
                  let acc =
                    match acc with
                    | None -> Some h
                    | Some a -> Some (best a h)
                  in
                  (acc, memo))
                (None, memo) e.before
            in
            (Option.fold ~none:ok ~some:(through e.kind) up, memo)
          in
          let h, memo =
            List.fold_left
              (fun (acc, memo) e ->
                let h', memo = inherited memo e in
                (join acc h', memo))
              (own problems c, memo)
              (Prereq.into g c)
          in
          (h, Code.Map.add c h memo)
  in
  List.fold_left
    (fun memo x -> snd (of_course [] memo (Course.code x)))
    Code.Map.empty cs

let explain h =
  match h.via with
  | [] -> None
  | path ->
      let chain = String.concat " ← " (List.map Code.to_string path) in
      Some ((if h.level = Broken then "blocked via " else "at risk via ") ^ chain)
