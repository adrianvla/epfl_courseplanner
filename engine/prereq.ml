(* Prerequisites as a graph. An edge says: before [after], take one of [before]
   (usually exactly one course; several when the course book lists alternatives). *)

type kind = Required | Recommended
type edge = { before : Code.t list; after : Code.t; kind : kind }
type t = edge list

let mem c = List.exists (Code.equal c)
let codes_of e = e.after :: e.before
let into (g : t) c = List.filter (fun e -> Code.equal e.after c) g (* what c needs *)
let out_of (g : t) c = List.filter (fun e -> mem c e.before) g (* what needs c *)

(* a course's strongest role, at either end of an edge *)
let role (g : t) c =
  let touching = List.filter (fun e -> mem c (codes_of e)) g in
  if List.exists (fun e -> e.kind = Required) touching then Some Required
  else if touching = [] then None
  else Some Recommended

(* everything that transitively requires c: what falls if it does *)
let downstream (g : t) c =
  let rec go seen = function
    | [] -> List.rev seen
    | x :: rest ->
        let next =
          out_of g x
          |> List.filter (fun e -> e.kind = Required && not (mem e.after seen))
          |> List.map (fun e -> e.after)
        in
        go (List.rev_append next seen) (rest @ next)
  in
  go [] [ c ]

(* tracks: the connected components, ignoring direction; each edge merges what it touches *)
let components (g : t) =
  List.fold_left
    (fun groups e ->
      let cs = codes_of e in
      let touching, rest =
        List.partition (fun grp -> List.exists (fun c -> mem c grp) cs) groups
      in
      List.sort_uniq Code.compare (cs @ List.concat touching) :: rest)
    [] g

(* a track is named by its sinks: the courses in it that nothing else needs *)
let sinks (g : t) codes = List.filter (fun c -> out_of g c = []) codes
