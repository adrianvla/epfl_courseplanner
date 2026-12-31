(* A value edited as one line of text. [render] and [parse] are inverses:

     parse ctx (render x) = Ok x          (checked in test/ui_test.ml)

   so every editor opens on what is there. Editing an existing value prefills the line
   with [render] of it; a new value starts empty. Where the parsed value goes in its list
   is a [target], and [place] is the one function that puts it there. *)

type ('ctx, 'a) t = {
  render : 'a -> string;
  parse : 'ctx -> string -> ('a, string) result;
}

type target = New | At of int

let target_of_cursor xs i = if i >= 0 && i < List.length xs then At i else New

(* the text an editor opens with *)
let start codec target xs =
  match target with
  | At i -> (
      match List.nth_opt xs i with
      | Some x -> Text_input.of_string (codec.render x)
      | None -> Text_input.empty)
  | New -> Text_input.empty

(* put [x] where [target] says; with [same], drop any other element it replaces
   (e.g. an equivalence renamed onto an existing code), and return x's final index *)
let place ?(same = fun _ _ -> false) target xs x =
  let placed, at =
    match target with
    | At i when i < List.length xs -> (List.mapi (fun j y -> if j = i then x else y) xs, i)
    | _ -> (xs @ [ x ], List.length xs)
  in
  let kept = List.filteri (fun j y -> j = at || not (same x y)) placed in
  let at' = List.length (List.filteri (fun j y -> j < at && not (same x y)) placed) in
  (kept, at')

let round_trips codec ctx x = codec.parse ctx (codec.render x) = Ok x
