(* Whose plan this is: the timeline (including season-preserving semester merges)
   and the planner's limits. Comes from config.sexp + optional TUI edits. *)

type stage = BA of int | MA of int

type merge = {
  into_stage : stage;  (** destination stage, e.g. BA 6 or BA 3 *)
  from_stage : stage;  (** merged stage, e.g. MA 1 or BA 5 *)
}

type timeline = {
  bachelor_start : Sem.t;  (** BA1 *)
  master_start : Sem.t;  (** standard MA1 = BA1 + 6 *)
  now : Sem.t;  (** last completed/history semester; planning starts at next(now) *)
  horizon : Sem.t;  (** last semester before merges *)
  merges : merge list;  (** season-preserving semester merges (e.g. BA6+MA1, BA3+BA5) *)
}

type t = {
  bachelor_start : Sem.t;
  master_start : Sem.t;
  now : Sem.t;
  horizon : Sem.t;
  merges : merge list;
  max_load : int option;  (** most ECTS per future semester, or None when uncapped *)
  program : Program.t;  (** active bachelor/master/minor sections *)
}

let stage_to_string = function
  | BA n -> Printf.sprintf "BA%d" n
  | MA n -> Printf.sprintf "MA%d" n

let stage_short = function
  | BA n -> Printf.sprintf "B%d" n
  | MA n -> Printf.sprintf "M%d" n

let stage_of_string s =
  let s = String.uppercase_ascii (String.trim s) in
  let num () = int_of_string_opt (String.sub s 2 (String.length s - 2)) in
  if String.length s > 2 && String.sub s 0 2 = "BA" then
    Option.map (fun n -> BA n) (num ())
  else if String.length s > 2 && String.sub s 0 2 = "MA" then
    Option.map (fun n -> MA n) (num ())
  else None

let merge_to_string m =
  stage_to_string m.into_stage ^ "+" ^ stage_to_string m.from_stage

let timeline_of p =
  {
    bachelor_start = p.bachelor_start;
    master_start = p.master_start;
    now = p.now;
    horizon = p.horizon;
    merges = p.merges;
  }

let with_timeline p (tl : timeline) =
  {
    p with
    bachelor_start = tl.bachelor_start;
    master_start = tl.master_start;
    now = tl.now;
    horizon = tl.horizon;
    merges = tl.merges;
  }

let shift_sem t d = Sem.of_index (Sem.index t + d)

let over_cap p n =
  match p.max_load with
  | Some cap -> n > cap
  | None -> false

(* ── single canonical timeline projection: physical semesters -> curriculum stages ──
   Every physical Sem.t keeps its immutable Autumn/Spring season.
   - Adjacent merge (e.g. MA1 into BA6): later stages shift left by 1 physical semester.
   - Same-season accelerated merges (e.g. BA5->BA3 + BA6->BA4): once a full 2-semester
     academic year becomes empty, later stages shift left by 2 (Autumn stays Autumn,
     Spring stays Spring!).
   - Single non-adjacent merge (e.g. BA5->BA3 alone): leaves the vacated slot open so
     remaining stages never flip seasons.
   - Retake merge (earlier stage into later semester, e.g. BA3 into BA5): copies the
     stage into the later semester without removing history. *)
let find_stage_idx stg slots =
  let rec go i = function
    | [] -> None
    | (_, stgs) :: rest -> if List.mem stg stgs then Some i else go (i + 1) rest
  in
  go 0 slots

let shift_stages_left ~from_idx ~by slots =
  let arr = Array.of_list slots in
  let n = Array.length arr in
  let len = max 0 (n - by) in
  List.init len (fun k ->
      let sem, stgs = arr.(k) in
      if k < from_idx then (sem, stgs)
      else
        let _, moved = arr.(k + by) in
        (sem, moved))

let rec collapse_empty_years slots =
  let rec find_pair i = function
    | (_, []) :: (_, []) :: _ -> Some i
    | _ :: rest -> find_pair (i + 1) rest
    | [] -> None
  in
  match find_pair 0 slots with
  | None -> slots
  | Some k -> collapse_empty_years (shift_stages_left ~from_idx:k ~by:2 slots)

let trim_trailing_empty slots =
  let rec drop = function
    | (_, []) :: rest -> drop rest
    | xs -> List.rev xs
  in
  drop (List.rev slots)

let apply_merge slots (m : merge) =
  match (find_stage_idx m.into_stage slots, find_stage_idx m.from_stage slots) with
  | Some i, Some j when i <> j ->
      let slots =
        List.mapi
          (fun k (sem, stgs) ->
            let stgs =
              if k = i && not (List.mem m.from_stage stgs) then stgs @ [ m.from_stage ]
              else stgs
            in
            let stgs =
              if j > i && k = j then List.filter (( <> ) m.from_stage) stgs else stgs
            in
            (sem, stgs))
          slots
      in
      let slots =
        if j = i + 1 && snd (List.nth slots j) = [] then
          shift_stages_left ~from_idx:j ~by:1 slots
        else collapse_empty_years slots
      in
      trim_trailing_empty slots
  | _ -> slots

let slots p =
  let base =
    Sem.range p.bachelor_start p.horizon
    |> List.map (fun t ->
        let ba = Sem.index t - Sem.index p.bachelor_start + 1
        and ma = Sem.index t - Sem.index p.master_start + 1 in
        let stgs =
          (if ba >= 1 && ba <= 6 then [ BA ba ] else [])
          @ (if ma >= 1 then [ MA ma ] else [])
        in
        let stgs = if stgs = [] then [ BA ba ] else stgs in
        (t, stgs))
  in
  List.fold_left apply_merge base p.merges

let stages_of p t =
  match List.assoc_opt t (slots p) with
  | Some stgs -> stgs
  | None ->
      let ba = Sem.index t - Sem.index p.bachelor_start + 1
      and ma = Sem.index t - Sem.index p.master_start + 1 in
      let stgs =
        (if ba >= 1 && ba <= 6 then [ BA ba ] else [])
        @ (if ma >= 1 then [ MA ma ] else [])
      in
      if stgs = [] then [ BA ba ] else stgs

let effective_master_start p =
  let has_ma (_, stgs) =
    List.exists
      (function
        | MA _ -> true
        | BA _ -> false)
      stgs
  in
  match List.find_opt has_ma (slots p) with
  | Some (t, _) -> t
  | None -> p.master_start

let ba3_sem p = Sem.of_index (Sem.index p.bachelor_start + 2)

(* Displayed semesters: starts at BA3 when planning from post-propédeutique (now < BA3),
   never cluttering the planner with propédeutique BA1/BA2. *)
let span p =
  let first =
    if Sem.index p.now < Sem.index (ba3_sem p) then Sem.next p.now else p.now
  in
  slots p
  |> List.filter_map (fun (t, _) ->
      if Sem.index t >= Sem.index first then Some t else None)

let future p =
  slots p
  |> List.filter_map (fun (t, _) ->
      if Sem.index t > Sem.index p.now then Some t else None)

let is_future p t = Sem.index t > Sem.index p.now
let is_master p t = Sem.index t >= Sem.index (effective_master_start p)

(* BA3, BA6/MA1, BA3/BA5, MA1, MA2 ... *)
let tag p t =
  match stages_of p t with
  | [] -> Sem.to_string t
  | stgs -> String.concat "/" (List.map stage_to_string stgs)

(* compact <=4-char tag for narrow strips/tiles; preserves merged stages *)
let short_tag p t =
  match stages_of p t with
  | [] -> Sem.to_string t
  | [ s ] -> stage_to_string s
  | a :: b :: _ -> stage_short a ^ stage_short b

let label p t = Printf.sprintf "%-7s %s %d" (tag p t) (Sem.season_name t) t.year

(* Pure interactive timeline operations used by the `T` Timeline & Merge editor.
   Every operation preserves each physical Sem.t's immutable Autumn/Spring season. *)
let merge_with_offset (p : t) (target_sem : Sem.t) ~same_season =
  let sl = slots p in
  let rec find_idx i = function
    | [] -> None
    | (t, _) :: rest -> if t = target_sem then Some i else find_idx (i + 1) rest
  in
  match find_idx 0 sl with
  | None -> None
  | Some i -> (
      let _, into_stgs = List.nth sl i in
      match into_stgs with
      | [] -> None
      | into_stage :: _ ->
          let candidate =
            sl
            |> List.mapi (fun j (t, stgs) -> (j, t, stgs))
            |> List.find_opt (fun (j, t, stgs) ->
                j > i
                && stgs <> []
                && ((not same_season) || t.Sem.season = target_sem.season))
          in
          match candidate with
          | Some (_, _, from_stage :: _) ->
              let m = { into_stage; from_stage } in
              if List.mem m p.merges then None else Some (p.merges @ [ m ])
          | _ -> None)

let unmerge_sem (p : t) (target_sem : Sem.t) =
  let stgs = stages_of p target_sem in
  List.filter
    (fun (m : merge) ->
      not (List.mem m.into_stage stgs || List.mem m.from_stage stgs))
    p.merges

(* "BA5" / "MA1" -> the physical semester carrying that stage in this timeline *)
let of_tag p s =
  match stage_of_string s with
  | None -> None
  | Some stg -> (
      match List.find_opt (fun (_, stgs) -> List.mem stg stgs) (slots p) with
      | Some (t, _) -> Some t
      | None -> (
          match stg with
          | BA n -> Some (Sem.of_index (Sem.index p.bachelor_start + n - 1))
          | MA n -> Some (Sem.of_index (Sem.index (effective_master_start p) + n - 1))))
