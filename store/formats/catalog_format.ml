open Sexplib0
open Decode

(* ── catalog.sexp ── *)
let level = enum [ ("bachelor", Category.Bachelor); ("master", Category.Master) ]

let listed =
  enum Course.[ ("bachelor", In_bachelor); ("master", In_master); ("minor", In_minor) ]

let season = enum [ ("autumn", Sem.Autumn); ("spring", Sem.Spring) ]

let slot s =
  match s with
  | Sexp.List [ d; a; b; k ] ->
      let* day =
        enum
          Slot.[ ("mon", Mon); ("tue", Tue); ("wed", Wed); ("thu", Thu); ("fri", Fri) ]
          d
      in
      let* start = int a in
      let* stop = int b in
      let* kind =
        enum Slot.[ ("lecture", Lecture); ("exercises", Exercises); ("lab", Lab) ] k
      in
      if start < 7 || stop > 23 || start >= stop then
        fail s "a slot runs between 7 and 23, start before stop"
      else Ok Slot.{ day; start; stop; kind }
  | _ -> fail s "expected (day start stop kind), e.g. (tue 10 12 lecture)"

(* (requires (A) (B C)) : each group is one requirement; codes in a group are alternatives *)
let groups s =
  match s with
  | Sexp.List (_ :: _ as cs) -> all code cs
  | _ -> fail s "expected a group of codes, e.g. (CS-200) or (COM-202 EE-205)"

let years fs s =
  let* biennial =
    match find fs "biennial" with
    | None -> Ok None
    | Some (_, []) -> Ok (Some (Offer.Biennial None))
    | Some (_, [ Sexp.List [ Sexp.Atom "given-in"; y ] ]) ->
        map (fun y -> Some (Offer.Biennial (Some y))) int y
    | Some (_, [ Sexp.List [ Sexp.Atom "not-given-in"; y ] ]) ->
        map (fun y -> Some (Offer.Biennial (Some (y + 1)))) int y
    | Some (item, _) ->
        fail item
          "expected (biennial), (biennial (given-in YEAR)) or (biennial (not-given-in \
           YEAR))"
  in
  let* skipped = field_list fs "not-given-in" int in
  ignore s;
  Ok
    (match (biennial, skipped) with
    | Some b, _ -> b
    | None, [] -> Offer.Every
    | None, ys -> Offer.Not_given_in ys)

(* (exam written winter) · (exam semester summer) *)
let exam s =
  match s with
  | Sexp.List [ f ] ->
      map (fun form -> Assessment.{ form; session = None }) (enum Assessment.forms) f
  | Sexp.List [ f; se ] ->
      let* form = enum Assessment.forms f in
      let* session = enum Assessment.sessions se in
      Ok Assessment.{ form; session = Some session }
  | _ -> fail s "expected (written|oral|semester [winter|summer])"

(* one graded part: (final 60) or (project) when the weight isn't stated *)
let part s =
  match s with
  | Sexp.List [ k ] -> map (fun kind -> Assessment.{ kind; weight = None }) (enum Assessment.kinds) k
  | Sexp.List [ k; w ] ->
      let* kind = enum Assessment.kinds k in
      let* w = int w in
      if w < 0 || w > 100 then fail s "a weight is a percentage, 0 to 100"
      else Ok Assessment.{ kind; weight = Some w }
  | _ -> fail s "expected (KIND [PERCENT]), e.g. (final 60) or (project)"

type entry = {
  info : Course.info;
  requires : Code.t list list;
  recommends : Code.t list list;
}

let plan_ref s =
  match s with
  | Sexp.List [ k; sec; blk ] ->
      let* kind = listed k in
      let* section = atom sec in
      let* block = atom blk in
      Ok Course.{ kind; section; block }
  | _ -> fail s "expected (bachelor|master|minor SECTION \"BLOCK\")"

let course_info ~known s =
  let* head, args = form s in
  if head <> known then fail s "expected (%s ...)" known
  else
    let* fs =
      fields s args
        ~known:
          [
            "code";
            "name";
            "ects";
            "levels";
            "plans";
            "seasons";
            "biennial";
            "not-given-in";
            "requires";
            "recommends";
            "slots";
            "page";
            "summary";
            "content";
            "exam";
            "assessment";
            "assessment-text";
          ]
    in
    let* c = field fs "code" code in
    let* name = field fs "name" atom in
    let* ects = field fs "ects" int in
    let* listed = field_list fs "levels" listed in
    let* plans = field_list fs "plans" plan_ref in
    let* seasons = field_list fs "seasons" season in
    let* years = years fs s in
    let* requires = field_list fs "requires" groups in
    let* recommends = field_list fs "recommends" groups in
    let* slots = field_list fs "slots" slot in
    let* page = field_opt fs "page" atom in
    let* summary = field_opt fs "summary" atom in
    let* content = field_opt fs "content" atom in
    let* exam_v =
      match find fs "exam" with
      | None -> Ok None
      | Some (_, args) -> map Option.some exam (Sexp.List args)
    in
    let* parts = field_list fs "assessment" part in
    let* text = field_opt fs "assessment-text" atom in
    let assessment =
      match (exam_v, parts, text) with
      | None, [], None -> None
      | exam, parts, text ->
          Some Assessment.{ exam; parts; text = Option.value ~default:"" text }
    in
    let about =
      Course.
        {
          summary = Option.value ~default:"" summary;
          content = Option.value ~default:"" content;
          assessment;
        }
    in
    if ects < 0 then fail s "ECTS can't be negative"
    else if seasons = [] then
      fail s "%s: no season, so it could never be taken" (Code.to_string c)
    else
      let offer = Offer.{ seasons; years; not_before = None } in
      let info : Course.info =
        { code = c; name; ects; listed; plans; offer; slots; page; about }
      in
      Ok { info; requires; recommends }
