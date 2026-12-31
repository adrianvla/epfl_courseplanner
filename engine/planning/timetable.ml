(* A semester's timetable as it will be lived: only the courses that count (no maybes),
   every weekly meeting a block, and overlapping blocks put side by side in lanes the way
   a paper calendar draws them. Pure; the TUI and the printable page both read it. *)

type block = {
  code : Code.t;
  name : string;
  kind : Slot.kind;
  day : Slot.day;
  start : int;
  stop : int;  (** exclusive *)
  lane : int;  (** 0-based column inside its group of overlapping blocks *)
  lanes : int;  (** how many columns that group needs *)
}

type course = { c_code : Code.t; c_name : string; c_ects : int; timed : bool }

type t = {
  sem : Sem.t;
  first : int;  (** first hour shown *)
  last : int;  (** hour the grid ends at (exclusive) *)
  blocks : block list;
  courses : course list;  (** every counted course, code order *)
  total : int;  (** the semester's ECTS as the plan counts them (equivalences included) *)
}

let overlaps a b = a.start < b.stop && b.start < a.stop

(* one day's blocks: split into groups that overlap transitively, then give each block the
   first lane free at its start; a group is as wide as its busiest moment needs *)
let lay_out_day (bs : block list) =
  let sorted = List.sort (fun a b -> compare (a.start, a.stop, a.code) (b.start, b.stop, b.code)) bs in
  let groups =
    List.fold_left
      (fun acc b ->
        match acc with
        | (g, stop) :: rest when b.start < stop -> (b :: g, max stop b.stop) :: rest
        | _ -> ([ b ], b.stop) :: acc)
      [] sorted
    |> List.rev_map (fun (g, _) -> List.rev g)
  in
  let place group =
    let placed =
      List.fold_left
        (fun placed b ->
          let busy l = List.exists (fun p -> p.lane = l && overlaps p b) placed in
          let rec free l = if busy l then free (l + 1) else l in
          { b with lane = free 0 } :: placed)
        [] group
    in
    let lanes = 1 + List.fold_left (fun m p -> max m p.lane) 0 placed in
    List.rev_map (fun p -> { p with lanes }) placed
  in
  List.concat_map place groups

let of_semester ?(first = 8) ?(until = 18) ?total (cs : Course.t list) (t : Sem.t) =
  let here =
    cs
    |> List.filter (fun x -> Course.slot x = Some t && Course.counted x)
    |> List.sort (fun a b -> Code.compare (Course.code a) (Course.code b))
  in
  let raw =
    List.concat_map
      (fun (x : Course.t) ->
        List.map
          (fun (s : Slot.t) ->
            {
              code = Course.code x;
              name = x.info.name;
              kind = s.kind;
              day = s.day;
              start = s.start;
              stop = s.stop;
              lane = 0;
              lanes = 1;
            })
          x.info.slots)
      here
  in
  let blocks = List.concat_map (fun d -> lay_out_day (List.filter (fun b -> b.day = d) raw)) Slot.days in
  let first = List.fold_left (fun m b -> min m b.start) first blocks in
  let last = List.fold_left (fun m b -> max m b.stop) until blocks in
  let courses =
    List.map
      (fun (x : Course.t) ->
        { c_code = Course.code x; c_name = x.info.name; c_ects = Course.ects x; timed = x.info.slots <> [] })
      here
  in
  let total = match total with Some n -> n | None -> List.fold_left (fun s c -> s + c.c_ects) 0 courses in
  { sem = t; first; last; blocks; courses; total }

let ects tt = tt.total

(* hours where two blocks meet at once: the overlaps worth knowing before you print *)
let overlapping tt = List.filter (fun b -> b.lanes > 1) tt.blocks

(* "BA4 · Spring 2027", and a file name made from it: "BA4-S27" (BA6/MA1 -> BA6-MA1) *)
let title (p : Profile.t) (t : Sem.t) =
  Printf.sprintf "%s · %s %d" (Profile.tag p t) (String.capitalize_ascii (Sem.season_name t)) t.year

let file_stem (p : Profile.t) (t : Sem.t) =
  String.map (function '/' | ' ' -> '-' | c -> c) (Profile.tag p t) ^ "-" ^ Sem.to_string t
