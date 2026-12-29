(* Pure parser & state operations for the `E` Equivalences & Transfers overlay.
   Format: CODE SEM ECTS GRADE|- SATISFIES [NAME...]
   Example: EQ-PROPED BA2 60 5.25 ba/proped/* First-year equivalence *)
open Course

type draft = {
  cursor : int;
  adding : Text_input.t option;
}

let open_draft (eqs : Equiv.t list) =
  { cursor = 0; adding = (if eqs = [] then Some Text_input.empty else None) }

let resolve_sem (p : Profile.t) s =
  let u = String.uppercase_ascii s in
  match Sem.of_string u with
  | Ok t -> Ok t
  | Error _ -> (
      match Profile.of_tag p u with
      | Some t -> Ok t
      | None -> Error ("expected a semester (BA2, S26, ...), got " ^ s))

let parse_gpa s =
  match String.lowercase_ascii s with
  | "-" | "none" | "ungraded" -> Ok None
  | _ -> (
      match float_of_string_opt s with
      | Some g when g >= 1.0 && g <= 6.0 -> Ok (Some (Grade.clamp_gpa g))
      | _ -> Error ("expected GPA 1.00–6.00 or '-', got " ^ s))

let parse_satisfies ~profile categories cs sat_raw =
  match Filter_format.parse_expr ~profile categories sat_raw with
  | Ok f ->
      let counts =
        match Category.matching categories (Filter_sexp.cat_pat sat_raw) with
        | cat :: _ -> cat.id
        | [] -> (
            match
              List.find_opt (Filter.matches profile f) cs
            with
            | Some x -> x.counts.id
            | None -> (List.hd categories).id)
      in
      Ok (f, counts)
  | Error _ -> (
      (* Allow a bare course code, e.g. MATH-203d *)
      match
        List.find_opt
          (fun x ->
            String.lowercase_ascii (Code.to_string (code x))
            = String.lowercase_ascii sat_raw)
          cs
      with
      | Some x ->
          let cs_str = Code.to_string (code x) in
          Ok (Filter.Search (Code, cs_str), x.counts.id)
      | None -> Error ("unknown category/filter or course " ^ sat_raw))

let parse_line ~profile categories cs text =
  let words =
    String.trim text |> String.split_on_char ' ' |> List.filter (fun w -> w <> "")
  in
  match words with
  | code_s :: sem_s :: ects_s :: grade_s :: sat_s :: rest -> (
      match Code.of_string (String.uppercase_ascii code_s) with
      | Error msg -> Error ("code: " ^ msg)
      | Ok c -> (
          match resolve_sem profile sem_s with
          | Error e -> Error e
          | Ok sem -> (
              match int_of_string_opt ects_s with
              | None -> Error ("expected integer ECTS, got " ^ ects_s)
              | Some ects when ects < 0 -> Error "ECTS must be >= 0"
              | Some ects -> (
                  match parse_gpa grade_s with
                  | Error e -> Error e
                  | Ok gpa -> (
                      match parse_satisfies ~profile categories cs sat_s with
                      | Error e -> Error e
                      | Ok (satisfies, counts) ->
                          let name =
                            match rest with
                            | [] -> "Equivalence (" ^ sat_s ^ ")"
                            | xs -> String.concat " " xs
                          in
                          Ok
                            Equiv.
                              {
                                code = c;
                                name;
                                sem;
                                ects;
                                gpa;
                                counts;
                                satisfies;
                                satisfies_source = sat_s;
                              })))))
  | _ ->
      Error
        "Format: CODE SEM ECTS GRADE|- SATISFIES [NAME]   e.g. EQ-PROPED BA2 60 5.25 ba/proped/* First-year equivalence"

let add_or_replace (eqs : Equiv.t list) (e : Equiv.t) =
  let others = List.filter (fun (x : Equiv.t) -> not (Code.equal x.code e.code)) eqs in
  others @ [ e ]

let delete (eqs : Equiv.t list) cur =
  List.filteri (fun i _ -> i <> cur) eqs
