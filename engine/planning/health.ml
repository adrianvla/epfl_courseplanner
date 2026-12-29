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

(* computed for every course at once, memoised in a map; [seen] guards against cycles *)
let all (g : Prereq.t) problems (cs : Course.t list) =
  let memo = Hashtbl.create 64 in
  let rec of_course seen c =
    match Hashtbl.find_opt memo c with
    | Some h -> h
    | None ->
        if Prereq.mem c seen then { level = Broken; via = [] }
        else
          let inherited (e : Prereq.edge) =
            (* an edge is only as bad as its best alternative *)
            let up =
              List.fold_left
                (fun acc b ->
                  let h = of_course (c :: seen) b in
                  let h = if h.level = Ok then ok else { h with via = b :: h.via } in
                  match acc with
                  | None -> Some h
                  | Some a -> Some (best a h))
                None e.before
            in
            Option.fold ~none:ok ~some:(through e.kind) up
          in
          let h =
            List.fold_left join (own problems c) (List.map inherited (Prereq.into g c))
          in
          Hashtbl.replace memo c h;
          h
  in
  List.fold_left
    (fun m x -> Code.Map.add (Course.code x) (of_course [] (Course.code x)) m)
    Code.Map.empty cs

let explain h =
  match h.via with
  | [] -> None
  | path -> Some ("blocked via " ^ String.concat " ← " (List.map Code.to_string path))
