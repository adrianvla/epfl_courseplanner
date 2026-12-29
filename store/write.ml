(* Writing back: the edit log and the layout, as s-expressions a person can read and edit. *)

let choice = function
  | Course.Out -> "out"
  | Want { sure = true; pin = None } -> "want"
  | Want { sure = false; pin = None } -> "maybe"
  | Want { sure = true; pin = Some t } -> "(want-at " ^ Sem.to_string t ^ ")"
  | Want { sure = false; pin = Some t } -> "(maybe-at " ^ Sem.to_string t ^ ")"
  | Took (t, e) ->
      Printf.sprintf "(took %s %s)" (Sem.to_string t)
        (match e with
        | Passed -> "passed"
        | Pending -> "pending"
        | Failed -> "failed")

let edit = function
  | Edit.Set (c, ch) -> Printf.sprintf "(set %s %s)" (Code.to_string c) (choice ch)
  | Rate (c, None) -> Printf.sprintf "(rate %s none)" (Code.to_string c)
  | Rate (c, Some r) -> Printf.sprintf "(rate %s %s)" (Code.to_string c) (Rating.show r)

let edits initial es =
  String.concat ""
    ("; your changes on top of plan.sexp, saved by the tui (s); hand edits are fine\n"
    :: List.map (fun e -> edit e ^ "\n") (Edit.compact initial es))

let rec layout ?(indent = 0) = function
  | Layout_spec.Widget w -> w
  | (Row cs | Column cs) as l ->
      let pad = String.make (indent + 1) ' ' in
      let child (size, c) =
        let s =
          match size with
          | Layout_spec.Weight n -> "weight " ^ string_of_int n
          | Fixed n -> "fixed " ^ string_of_int n
        in
        Printf.sprintf "\n%s(%s %s)" pad s (layout ~indent:(indent + 1) c)
      in
      Printf.sprintf "(%s%s)"
        (match l with
        | Row _ -> "row"
        | _ -> "column")
        (String.concat "" (List.map child cs))

let layouts ls =
  String.concat "\n\n"
    ("; screen layouts: w cycles through them; Tab moves focus, [ ] move a widget, < > \
      resize, f flips its split"
    :: List.map
         (fun (name, l) -> Printf.sprintf "(layout %s\n %s)" name (layout ~indent:1 l))
         ls)
  ^ "\n"

let save path text = Out_channel.with_open_bin path (fun oc -> output_string oc text)
