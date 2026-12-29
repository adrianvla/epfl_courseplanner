(* Everything derived from App.model once per frame, shared by all widgets and overlays. *)
open Course

type t = {
  m : App.model;
  w : World.t;
  p : Profile.t;
  st : Edit.state;
  cs : Course.t list;  (** projected *)
  idx : Course.t Code.Map.t;
  projection : Schedule.result;
  problems : Check.problem list;
  health : Health.t Code.Map.t;
  grouped : (App.group * Course.t list) list;
  visible : Course.t list;
  selected : Course.t option;
  neighbours : Code.t list;  (** prerequisites and dependents of the selected course *)
  latest_moves : Placement.move list;  (** courses displaced by the latest pin edit *)
}

let of_model (m : App.model) =
  let w = m.world in
  let st = App.state m in
  let cs, projection = App.project m st in
  let idx = Plan.index cs in
  let selected = Option.bind m.cursor (fun c -> Code.Map.find_opt c idx) in
  let problems = World.problems w cs projection in
  let neighbours =
    match selected with
    | None -> []
    | Some s ->
        List.concat_map
          (fun (e : Prereq.edge) -> e.before)
          (Prereq.into w.prereqs (code s))
        @ List.map (fun (e : Prereq.edge) -> e.after) (Prereq.out_of w.prereqs (code s))
  in
  let grouped = App.grouped m st cs in
  let latest_moves =
    match selected with
    | None -> []
    | Some s -> Placement.latest_moves w m.edits projection (code s)
  in
  {
    m;
    w;
    p = w.profile;
    st;
    cs;
    idx;
    projection;
    problems;
    health = Health.all w.prereqs problems cs;
    grouped;
    visible = List.concat_map snd grouped;
    selected;
    neighbours;
    latest_moves;
  }

let health_of f c = Option.value ~default:Health.ok (Code.Map.find_opt c f.health)
let is_selected f c = Some c = f.m.cursor
let is_neighbour f c = Prereq.mem c f.neighbours
