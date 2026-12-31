(* Pure grade-input parser and course-name matcher for the `G` Grade Popup. *)
open Course

type parsed_grade = Grade_clear | Grade_set of Grade.t
type parsed = { course : Course.t; action : parsed_grade }

let match_course (cs : Course.t list) query =
  let q = String.trim query in
  if q = "" then []
  else
    let ql = String.lowercase_ascii q in
    let exact_code =
      List.filter (fun x -> String.lowercase_ascii (Code.to_string (code x)) = ql) cs
    in
    if exact_code <> [] then exact_code
    else
      let prefix_code =
        List.filter
          (fun x ->
            String.starts_with ~prefix:ql (String.lowercase_ascii (Code.to_string (code x))))
          cs
      in
      let name_match =
        List.filter
          (fun x ->
            (not (List.mem x prefix_code))
            && (Filter.contains_ci q x.info.name
               || Filter.contains_ci q (Code.to_string (code x))))
          cs
      in
      prefix_code @ name_match

let parse_grade_token ~as_gpa s =
  match String.lowercase_ascii s with
  | "clear" | "none" | "-" | "x" -> Some Grade_clear
  | _ -> (
      match float_of_string_opt s with
      | Some g when g >= 1.0 && g <= 6.0 ->
          Some (Grade_set (if as_gpa then Grade.gpa g else Grade.exam g))
      | _ -> None)

let parse_input ?(equiv_codes = []) ~selected (cs : Course.t list) text =
  let is_equiv course = List.exists (Code.equal (code course)) equiv_codes in
  let s = String.trim text in
  if s = "" then Error "Type: COURSE GRADE (e.g. EE-202b 5.25, Signal 4.75, or 5.25)"
  else
    let words = String.split_on_char ' ' s |> List.filter (fun w -> w <> "") in
    match words with
    | [ single ] -> (
        match selected with
        | Some course -> (
            match parse_grade_token ~as_gpa:(is_equiv course) single with
            | Some action -> Ok { course; action }
            | None -> (
                match match_course cs single with
                | c :: _ ->
                    Error
                      (Printf.sprintf "Matched %s (%s) — now type a grade (1.0–6.0) or clear"
                         (Code.to_string (code c)) c.info.name)
                | [] -> Error ("No course matches " ^ single)))
        | None -> (
            match parse_grade_token ~as_gpa:false single with
            | Some _ -> Error "No course selected — prefix with a course code or name"
            | None -> (
                match match_course cs single with
                | c :: _ ->
                    Error
                      (Printf.sprintf "Matched %s (%s) — now type a grade (1.0–6.0) or clear"
                         (Code.to_string (code c)) c.info.name)
                | [] -> Error ("No course matches " ^ single))))
    | _ -> (
        let rev = List.rev words in
        let last = List.hd rev in
        let query = String.concat " " (List.rev (List.tl rev)) in
        match parse_grade_token ~as_gpa:true last with
        | None -> (
            match match_course cs s with
            | c :: _ ->
                Error
                  (Printf.sprintf "Matched %s (%s) — append grade (1.0–6.0) or clear"
                     (Code.to_string (code c)) c.info.name)
            | [] -> Error ("No course matches \"" ^ s ^ "\""))
        | Some _ -> (
            match match_course cs query with
            | course :: _ ->
                let action = Option.get (parse_grade_token ~as_gpa:(is_equiv course) last) in
                Ok { course; action }
            | [] -> Error ("No course matches \"" ^ query ^ "\"")))

let complete_course (cs : Course.t list) (e : Text_input.t) =
  match match_course cs (String.trim e.text) with
  | c :: _ -> Text_input.of_string (Code.to_string (code c) ^ " ")
  | [] -> e

(* the line a grade editor opens with: "CODE grade" when graded, "CODE " to type one *)
let render (c, g) =
  match g with
  | Some g -> Code.to_string c ^ " " ^ Grade.show g
  | None -> Code.to_string c ^ " "

(* context: equivalence codes (graded as GPAs) and the courses; law:
   parse ctx (render (c, Some g)) = Ok (c, Some g) *)
let codec : (Code.t list * Course.t list, Code.t * Grade.t option) Line_codec.t =
  {
    render;
    parse =
      (fun (equiv_codes, cs) text ->
        match parse_input ~equiv_codes ~selected:None cs text with
        | Ok { course; action = Grade_set g } -> Ok (code course, Some g)
        | Ok { course; action = Grade_clear } -> Ok (code course, None)
        | Error e -> Error e);
  }
