open Sexplib0
open Decode
open Document
open Catalog_format

(* ── plan.sexp ── *)
type mine = {
  c : Code.t;
  at : Sexp.t;
  counts : string option;
  ch : Course.choice option;
  rating : float option;
  grade : Grade.t option;
  not_before : (Sem.t * Sexp.t) option;
}

type plan_item =
  | Local of entry
  | Entry of mine
  | Equiv_item of Equiv.t
  | Note of Code.t * string
  | Edge of Prereq.edge * Sexp.t
  | Assume of Code.t list
  | Question of string * string

let choice s =
  match s with
  | Sexp.Atom "want" -> Ok (Course.Want { sure = true; pin = None })
  | Sexp.Atom "maybe" -> Ok (Course.Want { sure = false; pin = None })
  | Sexp.Atom "out" -> Ok Course.Out
  | Sexp.List [ Sexp.Atom "want-at"; t ] ->
      map (fun t -> Course.Want { sure = true; pin = Some t }) sem t
  | Sexp.List [ Sexp.Atom "maybe-at"; t ] ->
      map (fun t -> Course.Want { sure = false; pin = Some t }) sem t
  | Sexp.List [ Sexp.Atom "took"; t ] -> map (fun t -> Course.Took t) sem t
  | Sexp.List [ Sexp.Atom "took"; t; _legacy_exam ] ->
      map (fun t -> Course.Took t) sem t
  | _ ->
      fail s
        "expected want, maybe, out, (want-at A28), (maybe-at A28) or (took A26)"

let decode_equiv ~profile ~categories s args =
  let* fs =
    fields ~known:[ "code"; "name"; "sem"; "ects"; "gpa"; "grade"; "counts"; "satisfies" ] s
      args
  in
  let* c = field fs "code" code in
  let* name = field fs "name" atom in
  let* sem_val =
    field fs "sem" (fun t ->
        match sem t with
        | Ok v -> Ok v
        | Error _ -> (
            let* tag = atom t in
            match Profile.of_tag profile tag with
            | Some v -> Ok v
            | None -> fail t "expected a semester like S26 or BA2"))
  in
  let* ects = field fs "ects" int in
  let parse_gpa g =
    let* v = float g in
    if v < 1. || v > 6. then fail g "GPAs go from 1.00 to 6.00"
    else Ok (Grade.clamp_gpa v)
  in
  let* gpa_field = field_opt fs "gpa" parse_gpa in
  let* grade_compat = field_opt fs "grade" parse_gpa in
  let gpa = match gpa_field with Some _ -> gpa_field | None -> grade_compat in
  let* sat_src = field fs "satisfies" atom in
  let* satisfies =
    match Filter_format.parse_expr ~profile categories sat_src with
    | Ok f -> Ok f
    | Error msg -> fail s "invalid satisfies filter %S: %s" sat_src msg
  in
  let* counts_opt = field_opt fs "counts" atom in
  let counts =
    match counts_opt with
    | Some id -> Category.Id (Filter_sexp.cat_pat id)
    | None -> (
        match Category.matching categories (Filter_sexp.cat_pat sat_src) with
        | cat :: _ -> cat.id
        | [] -> (List.hd categories).id)
  in
  Ok
    Equiv.
      {
        code = c;
        name;
        sem = sem_val;
        ects;
        gpa;
        counts;
        satisfies;
        satisfies_source = sat_src;
      }

let plan_doc ~profile ~categories doc =
  let edge kind args s =
    match args with
    | after :: (_ :: _ as befores) ->
        let* after = code after in
        let* groups =
          all
            (function
              | Sexp.List cs -> all code cs
              | c -> map (fun c -> [ c ]) code c)
            befores
        in
        Ok (List.map (fun before -> Edge (Prereq.{ before; after; kind }, s)) groups)
    | _ -> fail s "expected (requires COURSE PREREQUISITE ...)"
  in
  let decode s =
    let* head, args = form s in
    match head with
    | "local" -> map (fun e -> [ Local e ]) (course_info ~known:"local") s
    | "course" -> (
        match args with
        | c :: items ->
            let* c = code c in
            let counts = ref None
            and ch = ref None
            and rating = ref None
            and grade = ref None
            and not_before = ref None in
            let* () =
              all
                (fun item ->
                  match item with
                  | Sexp.List [ Sexp.Atom "counts"; cat ] ->
                      let* cat = atom cat in
                      Ok (counts := Some (Filter_sexp.cat_pat cat))
                  | Sexp.List [ Sexp.Atom "rating"; r ] ->
                      let* r = float r in
                      if r < 1. || r > 3. then fail item "ratings go from 1 to 3"
                      else Ok (rating := Some r)
                  | Sexp.List [ Sexp.Atom "grade"; g ] ->
                      let* g = float g in
                      if g < 1. || g > 6. then fail item "grades go from 1.0 to 6.0"
                      else Ok (grade := Some (Grade.exam g))
                  | Sexp.List [ Sexp.Atom "gpa"; g ] ->
                      let* g = float g in
                      if g < 1. || g > 6. then fail item "GPAs go from 1.00 to 6.00"
                      else Ok (grade := Some (Grade.gpa g))
                  | Sexp.List [ Sexp.Atom "not-before"; tag ] -> (
                      let* name = atom tag in
                      match Profile.of_tag profile name with
                      | Some sem -> Ok (not_before := Some (sem, item))
                      | None -> fail tag "expected a semester like BA5 or MA2")
                  | Sexp.List (Sexp.Atom f :: _)
                    when not (List.mem f [ "want-at"; "maybe-at"; "took" ]) ->
                      fail item
                        "unknown field %s (expected counts, rating, grade, not-before, or \
                         a choice)"
                        f
                  | _ ->
                      let* v = choice item in
                      Ok (ch := Some v))
                items
              |> Result.map ignore
            in
            Ok
              [
                Entry
                  {
                    c;
                    at = s;
                    counts = !counts;
                    ch = !ch;
                    rating = !rating;
                    grade = !grade;
                    not_before = !not_before;
                  };
              ]
        | [] -> fail s "expected (course CODE ...)")
    | "equiv" -> map (fun e -> [ Equiv_item e ]) (decode_equiv ~profile ~categories s) args
    | "note" -> (
        match args with
        | [ c; text ] ->
            let* c = code c in
            let* text = atom text in
            Ok [ Note (c, text) ]
        | _ -> fail s "expected (note COURSE \"text\")")
    | "requires" -> edge Prereq.Required args s
    | "recommends" -> edge Prereq.Recommended args s
    | "assume-taken" -> map (fun cs -> [ Assume cs ]) (fun _ -> all code args) s
    | "question" -> (
        match args with
        | [ k; v ] ->
            let* k = atom k in
            let* v = atom v in
            Ok [ Question (k, v) ]
        | _ -> fail s "expected (question \"topic\" \"text\")")
    | h ->
        fail s
          "unknown section %s (expected course, local, note, requires, recommends, \
           assume-taken or question)"
          h
  in
  List.concat (forms doc decode)

(* ── edits.sexp ── *)
let edits_doc ~profile ~categories ~shared ~known doc =
  let rules_acc = ref [] in
  let equivs_acc = ref [] in
  let has_equivs = ref false in
  let decode s =
    let* head, args = form s in
    match (head, args) with
    | "equiv", _ ->
        let* e = decode_equiv ~profile ~categories s args in
        has_equivs := true;
        equivs_acc := !equivs_acc @ [ e ];
        Ok None
    | "no-equivs", [] ->
        has_equivs := true;
        Ok None
    | "set", [ c; ch ] ->
        let* c = code c in
        if not (known c) then
          fail s "%s isn't in the catalogue or your plan any more; delete this line"
            (Code.to_string c)
        else map (fun ch -> Some (Edit.Set (c, ch))) choice ch
    | "rate", [ c; Sexp.Atom "none" ] ->
        let* c = code c in
        if not (known c) then
          fail s "%s isn't in the catalogue or your plan any more; delete this line"
            (Code.to_string c)
        else Ok (Some (Edit.Rate (c, None)))
    | "rate", [ c; r ] ->
        let* c = code c in
        if not (known c) then
          fail s "%s isn't in the catalogue or your plan any more; delete this line"
            (Code.to_string c)
        else map (fun r -> Some (Edit.Rate (c, Some r))) float r
    | "grade", [ c; Sexp.Atom "none" ] ->
        let* c = code c in
        if not (known c) then
          fail s "%s isn't in the catalogue or your plan any more; delete this line"
            (Code.to_string c)
        else Ok (Some (Edit.Grade (c, None)))
    | "grade", [ c; g ] ->
        let* c = code c in
        if not (known c) then
          fail s "%s isn't in the catalogue or your plan any more; delete this line"
            (Code.to_string c)
        else
          let* g = float g in
          if g < 1. || g > 6. then fail s "grades go from 1.0 to 6.0"
          else Ok (Some (Edit.Grade (c, Some (Grade.exam g))))
    | "gpa", [ c; g ] ->
        let* c = code c in
        let* g = float g in
        if g < 1. || g > 6. then fail s "GPAs go from 1.00 to 6.00"
        else Ok (Some (Edit.Grade (c, Some (Grade.gpa g))))
    | "counts", [ c; Sexp.Atom "auto" ] ->
        let* c = code c in
        Ok (Some (Edit.Set_category (c, None)))
    | "counts", [ c; cat ] ->
        let* c = code c in
        let* cat_s = atom cat in
        let id = Category.Id (Filter_sexp.cat_pat cat_s) in
        if not (List.exists (fun (k : Category.t) -> k.id = id) categories) then
          fail cat "unknown category %s" cat_s
        else Ok (Some (Edit.Set_category (c, Some id)))
    | "note", [ c; Sexp.Atom "clear" ] ->
        let* c = code c in
        Ok (Some (Edit.Note (c, None)))
    | "note", [ c; text ] ->
        let* c = code c in
        let* text = atom text in
        let t = String.trim text in
        Ok (Some (Edit.Note (c, if t = "" then None else Some t)))
    | "attempt", [ c; t; g ] ->
        let* c = code c in
        let* t = sem t in
        let* g = float g in
        if not (known c) then
          fail s "%s isn't in the catalogue or your plan any more; delete this line"
            (Code.to_string c)
        else Ok (Some (Edit.Record_attempt (c, { sem = t; grade = Grade.exam g })))
    | "program", [ ba; ma; min_s ] ->
        let* bachelor = atom ba in
        let* master = atom ma in
        let* min_str = atom min_s in
        let minor = if min_str = "none" then None else Some min_str in
        Ok (Some (Edit.Set_program Program.{ bachelor; master; minor; shared }))
    | "timeline", ba1 :: ma1 :: now_s :: hor_s :: merge_sexps ->
        let* bachelor_start = sem ba1 in
        let* master_start = sem ma1 in
        let* now = sem now_s in
        let* horizon = sem hor_s in
        let decode_merge ms =
          let* h, margs = form ms in
          match (h, margs) with
          | "merge", [ into_s; from_s ] -> (
              let* into_a = atom into_s in
              let* from_a = atom from_s in
              match (Profile.stage_of_string into_a, Profile.stage_of_string from_a) with
              | Some into_stage, Some from_stage -> Ok Profile.{ into_stage; from_stage }
              | _ -> fail ms "expected (merge BA6 MA1) with BA/MA stage names")
          | _ -> fail ms "expected (merge INTO FROM)"
        in
        let* merges = all decode_merge merge_sexps in
        Ok
          (Some
             (Edit.Set_timeline
                Profile.{ bachelor_start; master_start; now; horizon; merges }))
    | "constraint", k :: en :: expr :: rest when List.length rest <= 1 -> (
        let* hard = enum [ ("hard", true); ("soft", false) ] k in
        let* enabled = enum [ ("on", true); ("off", false) ] en in
        let* source = atom expr in
        let* label =
          match rest with
          | [] -> Ok None
          | [ l ] -> map Option.some atom l
          | _ -> Ok None
        in
        match Filter_format.parse_constraint ~profile categories source with
        | Ok spec ->
            rules_acc :=
              !rules_acc @ [ Plan_constraint.{ label; source; spec; hard; enabled } ];
            Ok None
        | Error msg -> fail expr "invalid constraint %S: %s" source msg)
    | _ ->
        fail s
          "expected (set ...), (rate ...), (grade ...), (attempt ...), (program ...), \
           (timeline ...), or (constraint ...)"
  in
  let edits = List.filter_map Fun.id (forms doc decode) in
  let edits =
    if !has_equivs then edits @ [ Edit.Set_equivs !equivs_acc ] else edits
  in
  match !rules_acc with
  | [] -> edits
  | rs -> edits @ [ Edit.Set_constraints rs ]
