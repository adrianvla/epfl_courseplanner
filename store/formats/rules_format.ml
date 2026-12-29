open Sexplib0
open Decode
open Document
open Catalog_format

(* ── rules.sexp ── *)
type plan_map_spec = {
  kind : Course.listed;
  section : string;
  block : string;
  category : Category.id;
}

type rules_doc = {
  categories : Category.t list;
  plan_maps : plan_map_spec list;
  defaults : (Course.listed * Category.id) list;
  rules : Rules.t list;
}

let rules_doc ~profile doc =
  let decode s =
    let* head, args = form s in
    match head with
    | "category" ->
        let* fs =
          fields
            ~known:
              [
                "id";
                "level";
                "target-ects";
                "compensated";
                "compulsory";
                "one-per-semester";
                "not-before";
              ]
            s args
        in
        let* id = field fs "id" atom in
        let* explicit_level = field_opt fs "level" level in
        let level = Option.value ~default:(Category.level_of_path id) explicit_level in
        let* target_ects = field_opt fs "target-ects" int in
        let* not_before =
          field_opt fs "not-before" (fun t ->
              let* tag = atom t in
              match Profile.of_tag profile tag with
              | Some _ -> Ok tag
              | None -> fail t "expected a semester like BA5 or MA2")
        in
        Ok
          (`Category
             Category.
               {
                 id = Id id;
                 level;
                 target_ects;
                 compensated = flag fs "compensated";
                 compulsory = flag fs "compulsory";
                 one_per_semester = flag fs "one-per-semester";
                 not_before;
               })
    | "plan-map" -> (
        match args with
        | [ Sexp.List [ k; sec; blk ]; cat ] ->
            let* kind = listed k in
            let* section = atom sec in
            let* block = atom blk in
            let* cat_name = atom cat in
            Ok (`Plan_map ({ kind; section; block; category = Category.Id cat_name }, cat))
        | _ -> fail s "expected (plan-map (bachelor|master|minor SECTION BLOCK) CATEGORY)")
    | "defaults" ->
        let* pairs =
          all
            (fun p ->
              match p with
              | Sexp.List [ l; c ] ->
                  let* l = listed l in
                  let* c = atom c in
                  Ok (l, Category.Id c, p)
              | _ ->
                  fail p
                    "expected (plan-kind category), e.g. (bachelor ba/option) or (minor \
                     ma/minor)")
            args
        in
        Ok (`Defaults pairs)
    | "rule" ->
        let* fs = fields ~known:[ "section"; "what"; "check" ] s args in
        let* section = field fs "section" atom in
        let* what = field fs "what" atom in
        let* check_expr = field fs "check" atom in
        Ok (`Rule (section, what, check_expr, s))
    | h -> fail s "unknown section %s (expected category, plan-map, defaults or rule)" h
  in
  let items = forms doc decode in
  let categories =
    List.filter_map (function `Category c -> Some c | _ -> None) items
  in
  let ids = List.map (fun (c : Category.t) -> c.id) categories in
  let dup = List.filter (fun id -> List.length (List.filter (( = ) id) ids) > 1) ids in
  let errs =
    ref
      (List.map
         (fun id ->
           Printf.sprintf "%s: category %s is defined twice" doc.file (Category.name id))
         (List.sort_uniq compare dup))
  in
  let rules =
    List.filter_map
      (function
        | `Rule (section, what, check_expr, s) -> (
            match Filter_format.parse_rule_spec ~profile categories check_expr with
            | Ok spec -> Some Rules.{ what; section; spec }
            | Error msg ->
                errs := (where doc s ^ ": " ^ msg) :: !errs;
                None)
        | _ -> None)
      items
  in
  let plan_maps =
    List.filter_map
      (function
        | `Plan_map (pm, s) ->
            if not (List.mem pm.category ids) then (
              errs :=
                (where doc s ^ ": unknown category " ^ Category.name pm.category) :: !errs;
              None)
            else Some pm
        | _ -> None)
      items
  in
  let defaults =
    List.concat_map
      (function
        | `Defaults ps ->
            List.map
              (fun (l, id, s) ->
                if not (List.mem id ids) then
                  errs :=
                    (where doc s ^ ": unknown category " ^ Category.name id) :: !errs;
                (l, id))
              ps
        | _ -> [])
      items
  in
  if !errs <> [] then raise (Invalid (List.rev !errs));
  { categories; plan_maps; defaults; rules }
