(* Universal course/cycle equivalence & GPA/credit transfer:
   handles section transfers (e.g. first-year equivalence), exchange semesters,
   and prior-credit equivalences through the exact same Course, Grade, and Filter funnels. *)
open Course

type t = {
  code : Code.t;
  name : string;
  sem : Sem.t;
  ects : int;
  gpa : float option;  (** continuous forwarded GPA (unrounded, e.g. 4.83) *)
  counts : Category.id;  (** category where its ECTS & GPA count, e.g. ba/proped/1 *)
  satisfies : Filter.t;  (** courses whose prerequisites this equivalence fulfills *)
  satisfies_source : string;  (** original infix text for display & persistence *)
}

let to_course (categories : Category.t list) (e : t) =
  let cat =
    match List.find_opt (fun (c : Category.t) -> c.id = e.counts) categories with
    | Some c -> c
    | None -> List.hd categories
  in
  let listed =
    match cat.level with
    | Category.Bachelor | Category.Extra -> [ In_bachelor ]
    | Category.Master -> [ In_master ]
  in
  let info : Course.info =
    {
      code = e.code;
      name = e.name;
      ects = e.ects;
      listed;
      plans = [];
      offer = { Offer.any with seasons = [ e.sem.season ] };
      slots = [];
      page = None;
      about = Course.no_about;
    }
  in
  Course.make info cat (Took e.sem)

(* All catalog course codes whose prerequisite requirement is fulfilled by [equivs],
   mapped to (equiv_code, equiv_sem) so Check.met and Check.where explain "via EQ-PROPED". *)
let satisfied_map (p : Profile.t) (cs : Course.t list) (equivs : t list) =
  List.fold_left
    (fun acc (e : t) ->
      List.fold_left
        (fun m x ->
          if Filter.matches p e.satisfies x then
            Code.Map.add (code x) (e.code, e.sem) m
          else m)
        acc cs)
    Code.Map.empty equivs

let satisfied_codes (p : Profile.t) (cs : Course.t list) (equivs : t list) =
  Code.Map.fold (fun c _ s -> Code.Set.add c s) (satisfied_map p cs equivs) Code.Set.empty

let merged_grades (grades : Grade.t Code.Map.t) (equivs : t list) =
  List.fold_left
    (fun m (e : t) ->
      if Code.Map.mem e.code m then m
      else match e.gpa with Some g -> Code.Map.add e.code (Grade.gpa g) m | None -> m)
    grades equivs
