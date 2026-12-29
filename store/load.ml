open Document
open Catalog_format
open Rules_format
open Plan_format
open Layout_format
open Decode

exception Invalid = Document.Invalid

(* ── config.sexp ── *)
let parse_config doc =
  let profile_ref = ref None in
  let bachelors = ref [] and masters = ref [] and minors = ref [] and shared = ref [] in
  let add_sec r (info : Program.section_info) =
    if not (List.exists (fun (s : Program.section_info) -> s.id = info.id) !r) then
      r := !r @ [ info ]
  in
  let add_shared s = if not (List.mem s !shared) then shared := !shared @ [ s ] in
  let decode s =
    let* head, args = form s in
    match head with
    | "profile" ->
        let* fs =
          fields
            ~known:
              [
                "bachelor-start";
                "master-start";
                "now";
                "horizon";
                "max-load";
                "bachelor-section";
                "master-section";
                "minor-section";
              ]
            s args
        in
        let* bachelor_start = field fs "bachelor-start" sem in
        let* master_start = field fs "master-start" sem in
        let* now = field fs "now" sem in
        let* horizon = field fs "horizon" sem in
        let* max_load = field fs "max-load" int in
        let* ba_sec = field_opt fs "bachelor-section" atom in
        let* ma_sec = field_opt fs "master-section" atom in
        let* min_sec = field_opt fs "minor-section" atom in
        if Sem.index horizon <= Sem.index now then
          fail s "the horizon must come after now"
        else if Sem.index master_start <= Sem.index bachelor_start then
          fail s "the master must start after BA1"
        else (
          profile_ref :=
            Some
              ( bachelor_start,
                master_start,
                now,
                horizon,
                max_load,
                ba_sec,
                ma_sec,
                min_sec );
          Ok ())
    | "study-plans" ->
        let* _ =
          all
            (fun item ->
              let record kind id label is_shared =
                if is_shared then add_shared id
                else
                  let info : Program.section_info = { id; label } in
                  match kind with
                  | Course.In_bachelor -> add_sec bachelors info
                  | Course.In_master -> add_sec masters info
                  | Course.In_minor -> add_sec minors info
              in
              match item with
              | Sexplib0.Sexp.List [ k; sec; lbl; _url; Sexplib0.Sexp.Atom "shared" ] ->
                  let* kind = listed k in
                  let* id = atom sec in
                  let* label = atom lbl in
                  record kind id label true;
                  Ok ()
              | Sexplib0.Sexp.List [ k; sec; lbl; _url ] ->
                  let* kind = listed k in
                  let* id = atom sec in
                  let* label = atom lbl in
                  record kind id label false;
                  Ok ()
              | Sexplib0.Sexp.List [ k; sec; _url ] ->
                  let* kind = listed k in
                  let* id = atom sec in
                  record kind id id false;
                  Ok ()
              | Sexplib0.Sexp.List [ _k; _url ] -> Ok () (* legacy 2-arg form *)
              | _ ->
                  fail item
                    "expected (bachelor|master|minor SECTION \"LABEL\" \"URL\" [shared])")
            args
        in
        Ok ()
    | h -> fail s "unknown section %s" h
  in
  ignore (forms doc decode);
  match !profile_ref with
  | None -> raise (Invalid [ doc.file ^ ": expected exactly one (profile ...)" ])
  | Some (bachelor_start, master_start, now, horizon, max_load, ba_sec, ma_sec, min_sec)
    ->
      let avail : Program.available =
        { bachelors = !bachelors; masters = !masters; minors = !minors; shared = !shared }
      in
      let first_id (xs : Program.section_info list) =
        match xs with
        | x :: _ -> x.id
        | [] -> ""
      in
      let bachelor = Option.value ~default:(first_id avail.bachelors) ba_sec in
      let master = Option.value ~default:(first_id avail.masters) ma_sec in
      let minor =
        match min_sec with
        | Some "none" -> None
        | Some m -> Some m
        | None -> Option.map (fun (s : Program.section_info) -> s.id) (List.nth_opt avail.minors 0)
      in
      let program : Program.t = { bachelor; master; minor; shared = avail.shared } in
      ( Profile.
          {
            bachelor_start;
            master_start;
            now;
            horizon;
            merges = [];
            max_load = Some max_load;
            program;
          },
        avail )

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
  let profile, available = parse_config config in
  let rd = rules_doc ~profile rules in
  let entries = forms catalog (course_info ~known:"course") in
  let items = plan_doc ~profile ~categories:rd.categories plan in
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
  let courses, ratings, grades =
    List.fold_left
      (fun (cs, rs, gs) (e : entry) ->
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
            (cs, rs, gs)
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
            let gs =
              match mine with
              | Some { grade = Some g; _ } -> Code.Map.add e.info.code g gs
              | _ -> gs
            in
            let info =
              match mine with
              | Some { not_before = Some (t, _); _ } ->
                  { e.info with offer = { e.info.offer with not_before = Some t } }
              | _ -> e.info
            in
            (Course.make info counts choice :: cs, rs, gs))
      ([], Code.Map.empty, Code.Map.empty)
      all_entries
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
  let equivs =
    List.filter_map
      (function
        | Equiv_item e -> Some e
        | _ -> None)
      items
  in
  let questions =
    List.filter_map
      (function
        | Question (k, v) -> Some (k, v)
        | _ -> None)
      items
  in
  let plan_maps =
    List.filter_map
      (fun (pm : Rules_format.plan_map_spec) ->
        Option.map
          (fun category ->
            World.{ kind = pm.kind; section = pm.section; block = pm.block; category })
          (category (Category.name pm.category)))
      rd.plan_maps
  in
  let defaults =
    List.filter_map
      (fun (l, id) -> Option.map (fun c -> (l, c)) (category (Category.name id)))
      rd.defaults
  in
  if !errs <> [] then raise (Invalid (List.rev !errs));
  World.
    {
      profile;
      available;
      categories = rd.categories;
      plan_maps;
      defaults;
      rules = rd.rules;
      prereqs;
      assumed;
      questions;
      initial =
        Edit.
          {
            courses;
            categories = Code.Map.empty;
            ratings;
            grades;
            notes;
            attempts = Code.Map.empty;
            equivs;
            constraints = Plan_constraint.default_rules ~degree_rules:rd.rules profile;
            program = profile.program;
            timeline = Profile.timeline_of profile;
          };
      warnings = List.rev warnings;
    }

let known_in (w : World.t) c =
  List.exists (fun x -> Code.equal (Course.code x) c) w.initial.courses

let default_personal_dir dir =
  let d = Filename.concat dir "local" in
  if Sys.file_exists d && Sys.is_directory d then Some d else None

(* load a data folder with an optional gitignored personal overlay directory:
   catalog.sexp and rules.sexp come from [dir] (unless overridden); config.sexp,
   plan.sexp, edits.sexp, and layout.sexp overlay from [personal_dir] when present. *)
let folder ?personal_dir ~widgets dir =
  let pick name =
    match personal_dir with
    | Some pd ->
        let p = Filename.concat pd name in
        if Sys.file_exists p then p else Filename.concat dir name
    | None -> Filename.concat dir name
  in
  let w =
    world
      ~config:(parse (pick "config.sexp"))
      ~catalog:(parse (pick "catalog.sexp"))
      ~rules:(parse (pick "rules.sexp"))
      ~plan:(parse (pick "plan.sexp"))
  in
  let edits_file =
    Filename.concat (Option.value ~default:dir personal_dir) "edits.sexp"
  in
  let edits =
    if Sys.file_exists edits_file then
      edits_doc ~profile:w.profile ~categories:w.categories ~shared:w.available.shared
        ~known:(known_in w) (parse edits_file)
    else []
  in
  let layout = layout_doc ~widgets (parse (pick "layout.sexp")) in
  (w, edits, layout)
