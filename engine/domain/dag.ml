(* Pure prerequisite DAG extraction and visual tree/merge decomposition.
   Data (Prereq.t + Course plan) -> Funnel (Dag.blocks) -> Projection (Dag widget). *)
open Course

type edge = { from_c : Code.t; to_c : Code.t; kind : Prereq.kind; met : bool }

type tree = Node of { code : Code.t; children : (Prereq.kind * bool * tree) list }

type block =
  | Merge of {
      sources : (Code.t * Prereq.kind * bool) list;
      target : tree;
    }
  | Tree of tree

let in_plan (idx : Course.t Code.Map.t) c =
  match Code.Map.find_opt c idx with
  | Some x -> x.choice <> Out
  | None -> false

let sem_rank (idx : Course.t Code.Map.t) c =
  match Option.bind (Code.Map.find_opt c idx) slot with
  | Some t -> (0, Sem.index t, Code.to_string c)
  | None -> (1, max_int, Code.to_string c)

let better_kind a b =
  match (a, b) with
  | Prereq.Required, _ | _, Prereq.Required -> Prereq.Required
  | Prereq.Recommended, Prereq.Recommended -> Prereq.Recommended

let dedup_edges (es : edge list) =
  let tbl = Hashtbl.create (max 8 (List.length es)) in
  List.iter
    (fun (e : edge) ->
      let key = (e.from_c, e.to_c) in
      match Hashtbl.find_opt tbl key with
      | None -> Hashtbl.add tbl key e
      | Some prev ->
          Hashtbl.replace tbl key
            {
              e with
              kind = better_kind prev.kind e.kind;
              met = prev.met && e.met;
            })
    es;
  Hashtbl.fold (fun _ v acc -> v :: acc) tbl []

(* Active prerequisite edges among courses in the plan, plus any unmet required
   prerequisites in the catalog so broken requirements always surface in the DAG. *)
let edges_of_plan ?(equivs = Code.Map.empty) (g : Prereq.t) (assumed : Code.Set.t)
    (idx : Course.t Code.Map.t) =
  let raw =
    List.concat_map
      (fun (e : Prereq.edge) ->
        if not (in_plan idx e.after) then []
        else
          let met = Check.met ~equivs idx assumed e in
          let planned_before = List.filter (in_plan idx) e.before in
          match planned_before with
          | _ :: _ ->
              List.map
                (fun b -> { from_c = b; to_c = e.after; kind = e.kind; met })
                planned_before
          | [] when e.kind = Prereq.Required && not met -> (
              match List.find_opt (fun b -> Code.Map.mem b idx) e.before with
              | Some b -> [ { from_c = b; to_c = e.after; kind = e.kind; met = false } ]
              | None -> [])
          | [] -> [])
      g
  in
  dedup_edges raw

(* Immediate catalog edges touching [c] (including unchosen candidates / unmet prereqs)
   for focused inspection when [c] is not part of the active in-plan DAG. *)
let for_course ?(equivs = Code.Map.empty) (g : Prereq.t) (assumed : Code.Set.t)
    (idx : Course.t Code.Map.t) c =
  let inc =
    Prereq.into g c
    |> List.concat_map (fun (e : Prereq.edge) ->
        let met = Check.met ~equivs idx assumed e in
        let relevant = List.filter (fun b -> Code.Map.mem b idx) e.before in
        List.map (fun b -> { from_c = b; to_c = e.after; kind = e.kind; met }) relevant)
    |> dedup_edges
    |> List.sort (fun a b -> compare (sem_rank idx a.from_c) (sem_rank idx b.from_c))
  in
  let out =
    Prereq.out_of g c
    |> List.filter_map (fun (e : Prereq.edge) ->
        if not (Code.Map.mem e.after idx) then None
        else
          Some
            {
              from_c = c;
              to_c = e.after;
              kind = e.kind;
              met = Check.met ~equivs idx assumed e;
            })
    |> dedup_edges
    |> List.sort (fun a b -> compare (sem_rank idx a.to_c) (sem_rank idx b.to_c))
  in
  (inc, out)

(* Decompose the active DAG into visual Merge (fan-in) and Tree (chain/fork) blocks. *)
let blocks ?(equivs = Code.Map.empty) (g : Prereq.t) (assumed : Code.Set.t)
    (idx : Course.t Code.Map.t) =
  let es = edges_of_plan ~equivs g assumed idx in
  if es = [] then []
  else
    let nodes =
      es
      |> List.concat_map (fun e -> [ e.from_c; e.to_c ])
      |> List.sort_uniq Code.compare
    in
    let out_of u =
      es
      |> List.filter (fun e -> Code.equal e.from_c u)
      |> List.sort (fun a b -> compare (sem_rank idx a.to_c) (sem_rank idx b.to_c))
    in
    let has_in v = List.exists (fun e -> Code.equal e.to_c v) es in
    let roots =
      nodes
      |> List.filter (fun u -> (not (has_in u)) && out_of u <> [])
      |> List.sort (fun a b -> compare (sem_rank idx a) (sem_rank idx b))
    in
    let expanded = ref Code.Set.empty in
    let rec expand visited u =
      let children =
        if Code.Set.mem u !expanded then []
        else (
          expanded := Code.Set.add u !expanded;
          out_of u
          |> List.map (fun e ->
              let child =
                if List.exists (Code.equal e.to_c) visited then
                  Node { code = e.to_c; children = [] }
                else expand (e.to_c :: visited) e.to_c
              in
              (e.kind, e.met, child)))
      in
      Node { code = u; children }
    in
    (* Partition roots: pure single-target roots that share a target collapse into a Merge. *)
    let single_roots, multi_roots =
      List.partition (fun r -> List.length (out_of r) = 1) roots
    in
    let by_target : (Code.t * edge list) list =
      List.fold_left
        (fun acc r ->
          let e = List.hd (out_of r) in
          let rec insert = function
            | [] -> [ (e.to_c, [ e ]) ]
            | (t, list) :: rest when Code.equal t e.to_c -> (t, list @ [ e ]) :: rest
            | hd :: rest -> hd :: insert rest
          in
          insert acc)
        [] single_roots
    in
    let single_blocks =
      List.map
        (fun (t, edges) ->
          match edges with
          | [ e ] -> Tree (expand [ e.from_c ] e.from_c)
          | _ ->
              let sources =
                edges
                |> List.sort (fun a b -> compare (sem_rank idx a.from_c) (sem_rank idx b.from_c))
                |> List.map (fun e -> (e.from_c, e.kind, e.met))
              in
              Merge { sources; target = expand [ t ] t })
        by_target
    in
    let multi_blocks = List.map (fun r -> Tree (expand [ r ] r)) multi_roots in
    let block_rank = function
      | Merge { sources = (c, _, _) :: _; _ } -> (0, sem_rank idx c)
      | Merge { sources = []; target = Node { code = c; _ } } -> (1, sem_rank idx c)
      | Tree (Node { code = c; children }) ->
          let size_bucket = if List.length children > 1 then 0 else 1 in
          (size_bucket, sem_rank idx c)
    in
    List.sort (fun a b -> compare (block_rank a) (block_rank b)) (single_blocks @ multi_blocks)
