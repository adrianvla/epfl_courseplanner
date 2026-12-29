(* Loading the data files into a World, with the contracts checked at the boundary:
   anything that would make the planner lie is rejected here, with file:line:col. *)
open Sexplib0
open Decode

type document = { file : string; sexps : Sexp.t list; positions : Parsexp.Positions.t }

exception Invalid of string list

let read_file path = In_channel.with_open_bin path In_channel.input_all

let parse file =
  match Parsexp.Many_and_positions.parse_string (read_file file) with
  | Ok (sexps, positions) -> { file; sexps; positions }
  | Error e ->
      let pos = Parsexp.Parse_error.position e in
      raise
        (Invalid
           [
             Printf.sprintf "%s:%d:%d: %s" file pos.line pos.col
               (Parsexp.Parse_error.message e);
           ])

let where doc (s : Sexp.t) =
  match Parsexp.Positions.find_sub_sexp_in_list_phys doc.positions doc.sexps ~sub:s with
  | Some r -> Printf.sprintf "%s:%d:%d" doc.file r.start_pos.line (r.start_pos.col + 1)
  | None -> doc.file

let explain doc (e : error) = Printf.sprintf "%s: %s" (where doc e.at) e.msg

(* decode every top-level form of a document with [d]; collect all errors, not just the first *)
let forms doc d =
  let oks, errs =
    List.partition_map
      (fun s ->
        match d s with
        | Ok v -> Left v
        | Error e -> Right (explain doc e))
      doc.sexps
  in
  if errs = [] then oks else raise (Invalid errs)

(* ── config.sexp ── *)
let profile doc =
  let decode s =
    let* head, args = form s in
    match head with
    | "profile" ->
        let* fs =
          fields
            ~known:[ "bachelor-start"; "master-start"; "now"; "horizon"; "max-load" ]
            s args
        in
        let* bachelor_start = field fs "bachelor-start" sem in
        let* master_start = field fs "master-start" sem in
        let* now = field fs "now" sem in
        let* horizon = field fs "horizon" sem in
        let* max_load = field fs "max-load" int in
        if Sem.index horizon <= Sem.index now then
          fail s "the horizon must come after now"
        else if Sem.index master_start <= Sem.index bachelor_start then
          fail s "the master must start after BA1"
        else Ok (Some Profile.{ bachelor_start; master_start; now; horizon; max_load })
    | "study-plans" -> Ok None (* read by tools/fetch_catalog.py *)
    | h -> fail s "unknown section %s" h
  in
  match List.filter_map Fun.id (forms doc decode) with
  | [ p ] -> p
  | _ -> raise (Invalid [ doc.file ^ ": expected exactly one (profile ...)" ])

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

type entry = {
  info : Course.info;
  requires : Code.t list list;
  recommends : Code.t list list;
}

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
            "seasons";
            "biennial";
            "not-given-in";
            "requires";
            "recommends";
            "slots";
            "page";
          ]
    in
    let* c = field fs "code" code in
    let* name = field fs "name" atom in
    let* ects = field fs "ects" int in
    let* listed = field_list fs "levels" listed in
    let* seasons = field_list fs "seasons" season in
    let* years = years fs s in
    let* requires = field_list fs "requires" groups in
    let* recommends = field_list fs "recommends" groups in
    let* slots = field_list fs "slots" slot in
    let* page = field_opt fs "page" atom in
    if ects < 0 then fail s "ECTS can't be negative"
    else if seasons = [] then
      fail s "%s: no season, so it could never be taken" (Code.to_string c)
    else
      let offer = Offer.{ seasons; years; not_before = None } in
      let info : Course.info = { code = c; name; ects; listed; offer; slots; page } in
      Ok { info; requires; recommends }

(* ── rules.sexp ── *)
type rules_doc = {
  categories : Category.t list;
  defaults : (Course.listed * Category.id) list;
  rules : Rules.t list;
}

let rec filter s =
  match s with
  | Sexp.Atom "in-master" -> Ok Rules.In_master
  | _ -> (
      let* head, args = form s in
      match (head, args) with
      | "is", [ c ] -> map (fun c -> Rules.Is (Category.Id c)) atom c
      | "group", [ g ] -> map (fun g -> Rules.Group g) atom g
      | "level", [ l ] -> map (fun l -> Rules.Level l) level l
      | "all", fs -> map (fun fs -> Rules.All fs) (fun _ -> all filter fs) s
      | "any", fs -> map (fun fs -> Rules.Any fs) (fun _ -> all filter fs) s
      | "not", [ f ] -> map (fun f -> Rules.Not f) filter f
      | _ ->
          fail s
            "expected (is CAT), (group G), (level L), in-master, (all ...), (any ...) or \
             (not ...)")

let rules_doc ~profile doc =
  let decode s =
    let* head, args = form s in
    match head with
    | "category" ->
        let* fs =
          fields
            ~known:
              [ "id"; "level"; "group"; "compulsory"; "one-per-semester"; "not-before" ]
            s args
        in
        let* id = field fs "id" atom in
        let* level = field fs "level" level in
        let* group = field_opt fs "group" atom in
        let* not_before =
          field_opt fs "not-before" (fun t ->
              let* tag = atom t in
              match Profile.of_tag profile tag with
              | Some sem -> Ok sem
              | None -> fail t "expected a semester like BA5 or MA2")
        in
        Ok
          (`Category
             Category.
               {
                 id = Id id;
                 level;
                 group;
                 compulsory = flag fs "compulsory";
                 one_per_semester = flag fs "one-per-semester";
                 not_before;
               })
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
                    "expected (plan-kind category), e.g. (bachelor option) or (minor \
                     minor)")
            args
        in
        Ok (`Defaults pairs)
    | "rule" ->
        let* fs =
          fields
            ~known:[ "section"; "what"; "at-least"; "at-most"; "ects"; "distinct" ]
            s args
        in
        let* section = field fs "section" atom in
        let* what = field fs "what" atom in
        let* bound =
          match (find fs "at-least", find fs "at-most") with
          | Some (_, [ n ]), None -> map (fun n -> Rules.At_least n) int n
          | None, Some (_, [ n ]) -> map (fun n -> Rules.At_most n) int n
          | _ -> fail s "a rule needs exactly one of (at-least N) or (at-most N)"
        in
        let* measure =
          match (find fs "ects", find fs "distinct") with
          | Some (_, [ f ]), None -> map (fun f -> Rules.Ects f) filter f
          | None, Some (_, [ f ]) -> map (fun f -> Rules.Distinct f) filter f
          | _ ->
              fail s "a rule measures exactly one of (ects FILTER) or (distinct FILTER)"
        in
        Ok (`Rule (Rules.{ what; section; bound; measure }, s))
    | h -> fail s "unknown section %s (expected category, defaults or rule)" h
  in
  let items = forms doc decode in
  let categories =
    List.filter_map
      (function
        | `Category c -> Some c
        | _ -> None)
      items
  in
  (* contracts: ids unique; every id a rule or default mentions exists *)
  let ids = List.map (fun (c : Category.t) -> c.id) categories in
  let groups = List.filter_map (fun (c : Category.t) -> c.group) categories in
  let dup = List.filter (fun id -> List.length (List.filter (( = ) id) ids) > 1) ids in
  let errs =
    ref
      (List.map
         (fun id ->
           Printf.sprintf "%s: category %s is defined twice" doc.file (Category.name id))
         (List.sort_uniq compare dup))
  in
  let rec check_filter s = function
    | Rules.Is id ->
        if not (List.mem id ids) then
          errs := (where doc s ^ ": unknown category " ^ Category.name id) :: !errs
    | Group g ->
        if not (List.mem g groups) then
          errs := (where doc s ^ ": no category is in group " ^ g) :: !errs
    | All fs | Any fs -> List.iter (check_filter s) fs
    | Not f -> check_filter s f
    | Level _ | In_master -> ()
  in
  let rules =
    List.filter_map
      (function
        | `Rule ((r : Rules.t), s) ->
            (match r.measure with
            | Ects f | Distinct f -> check_filter s f);
            Some r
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
  { categories; defaults; rules }

(* ── plan.sexp ── *)
type mine = {
  c : Code.t;
  at : Sexp.t;
  counts : string option;
  ch : Course.choice option;
  rating : float option;
  not_before : (Sem.t * Sexp.t) option;
}

type plan_item =
  | Local of entry
  | Entry of mine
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
  | Sexp.List [ Sexp.Atom "took"; t; e ] ->
      let* t = sem t in
      let* e =
        enum Course.[ ("passed", Passed); ("pending", Pending); ("failed", Failed) ] e
      in
      Ok (Course.Took (t, e))
  | _ ->
      fail s
        "expected want, maybe, out, (want-at A28), (maybe-at A28) or (took A26 \
         passed|pending|failed)"

let plan_doc ~profile doc =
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
            and not_before = ref None in
            let* () =
              all
                (fun item ->
                  match item with
                  | Sexp.List [ Sexp.Atom "counts"; cat ] ->
                      let* cat = atom cat in
                      Ok (counts := Some cat)
                  | Sexp.List [ Sexp.Atom "rating"; r ] ->
                      let* r = float r in
                      if r < 1. || r > 3. then fail item "ratings go from 1 to 3"
                      else Ok (rating := Some r)
                  | Sexp.List [ Sexp.Atom "not-before"; tag ] -> (
                      let* name = atom tag in
                      match Profile.of_tag profile name with
                      | Some sem -> Ok (not_before := Some (sem, item))
                      | None -> fail tag "expected a semester like BA5 or MA2")
                  | Sexp.List (Sexp.Atom f :: _)
                    when not (List.mem f [ "want-at"; "maybe-at"; "took" ]) ->
                      fail item
                        "unknown field %s (expected counts, rating, not-before, or a \
                         choice)"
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
                    not_before = !not_before;
                  };
              ]
        | [] -> fail s "expected (course CODE ...)")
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
let edits_doc ~known doc =
  let decode s =
    let* head, args = form s in
    let* edit =
      match (head, args) with
      | "set", [ c; ch ] ->
          let* c = code c in
          let* ch = choice ch in
          Ok (Edit.Set (c, ch))
      | "rate", [ c; Sexp.Atom "none" ] -> map (fun c -> Edit.Rate (c, None)) code c
      | "rate", [ c; r ] ->
          let* c = code c in
          let* r = float r in
          Ok (Edit.Rate (c, Some r))
      | _ -> fail s "expected (set COURSE CHOICE) or (rate COURSE N|none)"
    in
    let c =
      match edit with
      | Edit.Set (c, _) | Edit.Rate (c, _) -> c
    in
    if known c then Ok edit
    else
      fail s "%s isn't in the catalogue or your plan any more; delete this line"
        (Code.to_string c)
  in
  forms doc decode

(* ── layout.sexp: (layout NAME TREE) ... ; w cycles through them ── *)
let layout_doc ~widgets doc =
  let rec node s =
    match s with
    | Sexp.Atom w ->
        if List.mem w widgets then Ok (Layout_spec.Widget w)
        else fail s "unknown widget %s (there are: %s)" w (String.concat " " widgets)
    | _ -> (
        let* head, args = form s in
        let child c =
          match c with
          | Sexp.List [ Sexp.Atom "weight"; n; x ] ->
              let* n = int n in
              let* x = node x in
              Ok (Layout_spec.Weight n, x)
          | Sexp.List [ Sexp.Atom "fixed"; n; x ] ->
              let* n = int n in
              let* x = node x in
              Ok (Layout_spec.Fixed n, x)
          | _ -> fail c "expected (weight N widget) or (fixed N widget)"
        in
        match head with
        | "row" -> map (fun cs -> Layout_spec.Row cs) (fun _ -> all child args) s
        | "column" -> map (fun cs -> Layout_spec.Column cs) (fun _ -> all child args) s
        | h -> fail s "expected (row ...) or (column ...), got %s" h)
  in
  let decode s =
    match s with
    | Sexp.List [ Sexp.Atom "layout"; name; tree ] ->
        let* name = atom name in
        let* tree = node tree in
        Ok (name, tree)
    | _ -> fail s "expected (layout NAME TREE)"
  in
  match forms doc decode with
  | [] -> raise (Invalid [ doc.file ^ ": no layout" ])
  | ls -> ls

(* ── putting it together ── *)
let cycle (g : Prereq.t) =
  (* a required cycle where every alternative loops back can never be satisfied *)
  let required =
    List.filter (fun (e : Prereq.edge) -> e.kind = Required && List.length e.before = 1) g
  in
  let succ c =
    List.filter_map
      (fun (e : Prereq.edge) ->
        if Code.equal (List.hd e.before) c then Some e.after else None)
      required
  in
  let rec visit path c =
    if List.exists (Code.equal c) path then Some (List.rev (c :: path))
    else List.find_map (visit (c :: path)) (succ c)
  in
  List.find_map (fun (e : Prereq.edge) -> visit [] e.after) required

let world ~config ~catalog ~rules ~plan =
  let profile = profile config in
  let rd = rules_doc ~profile rules in
  let entries = forms catalog (course_info ~known:"course") in
  let items = plan_doc ~profile plan in
  let locals =
    List.filter_map
      (function
        | Local e -> Some e
        | _ -> None)
      items
  in
  let errs = ref [] in
  let err s = errs := s :: !errs in
  let by_code =
    List.fold_left
      (fun m (e : entry) -> Code.Map.add e.info.code e m)
      Code.Map.empty entries
  in
  List.iter
    (fun (e : entry) ->
      if Code.Map.mem e.info.code by_code then
        err
          (Printf.sprintf "%s: local course %s is also in the catalogue; drop one"
             plan.file (Code.to_string e.info.code)))
    locals;
  let all_entries = entries @ locals in
  let known c = List.exists (fun (e : entry) -> Code.equal e.info.code c) all_entries in
  let category id =
    List.find_opt (fun (c : Category.t) -> c.id = Category.Id id) rd.categories
  in
  let plan_entries =
    List.filter_map
      (function
        | Entry m -> Some m
        | _ -> None)
      items
  in
  List.iter
    (fun m ->
      if not (known m.c) then
        err
          (where plan m.at ^ ": " ^ Code.to_string m.c
         ^ " is neither in the catalogue nor a (local ...) course"))
    plan_entries;
  let courses, ratings =
    List.fold_left
      (fun (cs, rs) (e : entry) ->
        let mine = List.find_opt (fun m -> Code.equal m.c e.info.code) plan_entries in
        let default_category () =
          List.find_map
            (fun l ->
              Option.bind (List.assoc_opt l rd.defaults) (fun (Category.Id id) ->
                  category id))
            e.info.listed
        in
        let counts =
          match mine with
          | Some { counts = Some id; at; _ } -> (
              match category id with
              | Some c -> Some c
              | None ->
                  err (where plan at ^ ": unknown category " ^ id);
                  None)
          | _ -> default_category ()
        in
        match counts with
        | None ->
            err
              (Printf.sprintf
                 "%s: no category for %s (give it (counts ...) or add a default for its \
                  level)"
                 plan.file (Code.to_string e.info.code));
            (cs, rs)
        | Some counts ->
            let choice =
              match mine with
              | Some { ch = Some ch; _ } -> ch
              | _ -> Course.Out
            in
            let rs =
              match mine with
              | Some { rating = Some r; _ } -> Code.Map.add e.info.code r rs
              | _ -> rs
            in
            (* a per-course earliest semester, e.g. COM-307 not in BA4 *)
            let info =
              match mine with
              | Some { not_before = Some (t, _); _ } ->
                  { e.info with offer = { e.info.offer with not_before = Some t } }
              | _ -> e.info
            in
            (Course.make info counts choice :: cs, rs))
      ([], Code.Map.empty) all_entries
  in
  let courses = List.rev courses in
  let catalogue_edges =
    List.concat_map
      (fun (e : entry) ->
        List.map
          (fun before -> Prereq.{ before; after = e.info.code; kind = Required })
          e.requires
        @ List.map
            (fun before -> Prereq.{ before; after = e.info.code; kind = Recommended })
            e.recommends)
      all_entries
  in
  let plan_edges =
    List.filter_map
      (function
        | Edge (e, s) ->
            List.iter
              (fun c ->
                if not (known c) then
                  err (where plan s ^ ": unknown course " ^ Code.to_string c))
              (Prereq.codes_of e);
            Some e
        | _ -> None)
      items
  in
  (* teachers write EE-202 for EE-202b: a bare code means its single variant, if there is one *)
  let canonical c =
    if known c then c
    else
      let s = Code.to_string c in
      match
        List.filter
          (fun (e : entry) ->
            let k = Code.to_string e.info.code in
            String.length k = String.length s + 1 && String.sub k 0 (String.length s) = s)
          all_entries
      with
      | [ e ] -> e.info.code
      | _ -> c
  in
  let canon (e : Prereq.edge) = { e with before = List.map canonical e.before } in
  let plan_edges = List.map canon plan_edges in
  (* a required cycle in the course book means "take them together": downgrade it to
     recommended and warn; a cycle you wrote yourself is an error *)
  let rec untangle edges warnings =
    match cycle (edges @ plan_edges) with
    | None -> (edges, warnings)
    | Some path ->
        let on_path (e : Prereq.edge) =
          e.kind = Required
          && List.length e.before = 1
          && List.exists2
               (fun a b -> Code.equal (List.hd e.before) a && Code.equal e.after b)
               (List.rev (List.tl (List.rev path)))
               (List.tl path)
        in
        if not (List.exists on_path edges) then (
          (* point at the first of your (requires ...) forms on the cycle *)
          let at =
            List.find_map
              (function
                | Edge (e, s) when on_path (canon e) -> Some (where plan s)
                | _ -> None)
              items
            |> Option.value ~default:plan.file
          in
          err
            (at ^ ": your prerequisites form a cycle: "
            ^ String.concat " → " (List.map Code.to_string path));
          (edges, warnings))
        else
          untangle
            (List.map
               (fun (e : Prereq.edge) ->
                 if on_path e then { e with kind = Recommended } else e)
               edges)
            (Printf.sprintf
               "the course book has %s requiring each other; treated as recommended"
               (String.concat " → " (List.map Code.to_string path))
            :: warnings)
  in
  let catalogue_edges, warnings = untangle (List.map canon catalogue_edges) [] in
  let prereqs = List.sort_uniq compare (catalogue_edges @ plan_edges) in
  let notes =
    List.fold_left
      (fun m -> function
        | Note (c, t) -> Code.Map.add c t m
        | _ -> m)
      Code.Map.empty items
  in
  let assumed =
    List.fold_left
      (fun s -> function
        | Assume cs -> List.fold_right Code.Set.add cs s
        | _ -> s)
      Code.Set.empty items
  in
  let questions =
    List.filter_map
      (function
        | Question (k, v) -> Some (k, v)
        | _ -> None)
      items
  in
  if !errs <> [] then raise (Invalid (List.rev !errs));
  World.
    {
      profile;
      categories = rd.categories;
      rules = rd.rules;
      prereqs;
      notes;
      assumed;
      questions;
      initial = Edit.{ courses; ratings };
      warnings = List.rev warnings;
    }

let known_in (w : World.t) c =
  List.exists (fun x -> Code.equal (Course.code x) c) w.initial.courses

(* load a data folder: the world, the saved edits, and the layout *)
let folder ~widgets dir =
  let file name = Filename.concat dir name in
  let w =
    world
      ~config:(parse (file "config.sexp"))
      ~catalog:(parse (file "catalog.sexp"))
      ~rules:(parse (file "rules.sexp"))
      ~plan:(parse (file "plan.sexp"))
  in
  let edits =
    if Sys.file_exists (file "edits.sexp") then
      edits_doc ~known:(known_in w) (parse (file "edits.sexp"))
    else []
  in
  let layout = layout_doc ~widgets (parse (file "layout.sexp")) in
  (w, edits, layout)
