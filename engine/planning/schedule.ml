(* The projection: where each chosen course lands.
   Pure: your intents + the graph + the calendar -> a plan.
   Courses are placed in prerequisite order (a topological sort); each goes into the earliest
   semester where it can be, after its required prerequisites, under the load cap, and never
   next to another course of a one-per-semester category. Compulsory categories claim space
   first, then the rest by interest. A pinned course stays where you pinned it. *)
open Course

(* counts toward a semester's load *)
let counts x =
  match x.choice with
  | Want { sure; _ } -> sure
  | Took (_, (Passed | Pending)) -> true
  | Took (_, Failed) | Out -> false

(* who claims space first: compulsory courses, then by interest (lifted by what they unlock) *)
let priority g ratings x =
  if x.counts.compulsory then 10.
  else Option.value ~default:0. (Rating.effective g ratings (code x))

(* Kahn's algorithm, always taking the highest-priority course that is ready *)
let topo_order (g : Prereq.t) ~priority xs =
  let codes = List.map code xs in
  let deps x =
    Prereq.into g (code x)
    |> List.filter (fun (e : Prereq.edge) -> e.kind = Required)
    |> List.filter_map (fun (e : Prereq.edge) ->
        List.find_opt (fun b -> Prereq.mem b codes) e.before)
  in
  let rec go done_ acc = function
    | [] -> List.rev acc
    | remaining -> (
        let ready =
          List.filter
            (fun x -> List.for_all (fun d -> Prereq.mem d done_) (deps x))
            remaining
        in
        match List.stable_sort (fun a b -> compare (priority b) (priority a)) ready with
        | [] -> List.rev_append acc remaining (* a cycle: no order exists *)
        | best :: _ ->
            go (code best :: done_) (best :: acc)
              (List.filter (fun x -> not (Code.equal (code x) (code best))) remaining))
  in
  go [] [] xs

type result = {
  at : Sem.t Code.Map.t;  (** where each chosen or taken course lands *)
  unplaced : Code.t list;  (** chosen, but no semester ahead can take it *)
}

let category_conflict cs at x t =
  if not x.counts.one_per_semester then None
  else
    List.find_opt
      (fun y ->
        (not (Code.equal (code y) (code x)))
        && Category.equal y.counts x.counts
        && Code.Map.find_opt (code y) at = Some t)
      cs

let project (p : Profile.t) (g : Prereq.t) ~priority cs =
  let fixed =
    List.fold_left
      (fun m x ->
        match x.choice with
        | Took (t, (Passed | Pending)) | Want { pin = Some t; _ } ->
            Code.Map.add (code x) t m
        | _ -> m)
      Code.Map.empty cs
  in
  let free =
    List.filter
      (fun x ->
        match x.choice with
        | Want { pin = None; _ } -> true
        | _ -> false)
      cs
  in
  let load at t =
    Plan.ects
      (List.filter (fun x -> counts x && Code.Map.find_opt (code x) at = Some t) cs)
  in
  (* the earliest semester index its placed required prerequisites allow; with alternatives,
     the earliest any of them allows *)
  let after at x =
    Prereq.into g (code x)
    |> List.filter (fun (e : Prereq.edge) -> e.kind = Required)
    |> List.filter_map (fun (e : Prereq.edge) ->
        List.filter_map
          (fun b -> Option.map (fun t -> Sem.index t + 1) (Code.Map.find_opt b at))
          e.before
        |> List.fold_left (fun acc i -> Some (Option.fold ~none:i ~some:(min i) acc)) None)
    |> List.fold_left max min_int
  in
  let place (at, unplaced) x =
    let allowed =
      List.filter
        (fun t ->
          possible p x t
          && Sem.index t >= after at x
          && category_conflict cs at x t = None)
        (Profile.future p)
    in
    let fits t = (not (counts x)) || not (Profile.over_cap p (load at t + Course.ects x)) in
    match (List.find_opt fits allowed, allowed) with
    | Some t, _ | None, t :: _ ->
        (Code.Map.add (code x) t at, unplaced) (* over the cap if it must *)
    | None, [] -> (at, code x :: unplaced)
  in
  let at, unplaced = List.fold_left place (fixed, []) (topo_order g ~priority free) in
  { at; unplaced = List.rev unplaced }

let realize r cs =
  List.map
    (fun x ->
      let place =
        match x.choice with
        | Took (t, e) -> Taken (t, e)
        | Out -> Candidate
        | Want { sure; _ } -> (
            match Code.Map.find_opt (code x) r.at with
            | Some t -> if sure then Planned t else Tentative t
            | None -> Candidate)
      in
      { x with place })
    cs

(* the semesters a chosen course could slide to *)
let window p x = List.filter (possible p x) (Profile.future p)

let unplaced_problems r =
  List.map (fun c -> Check.blocking c "nowhere ahead can take it") r.unplaced
