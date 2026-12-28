(* Plain-text tables: rows of cells in, aligned coloured lines out. *)

type tone = Plain | Dim | Good | Warn | Bad
type cell = { text : string; tone : tone; right : bool }

let cell ?(tone = Plain) ?(right = false) text = { text; tone; right }

let paint tone s =
  let code =
    match tone with
    | Plain -> ""
    | Dim -> "2"
    | Good -> "32"
    | Warn -> "33"
    | Bad -> "31"
  in
  if code = "" then s else "\027[" ^ code ^ "m" ^ s ^ "\027[0m"

let widths rows =
  let n = List.fold_left (fun k r -> max k (List.length r)) 0 rows in
  List.init n (fun i ->
      List.fold_left
        (fun w r ->
          match List.nth_opt r i with
          | Some c -> max w (String.length c.text)
          | None -> w)
        0 rows)

(* pad to the column width; the last column isn't padded, so lines don't trail spaces *)
let render ws row =
  let last = List.length row - 1 in
  row
  |> List.mapi (fun i c ->
      let pad = String.make (List.nth ws i - String.length c.text) ' ' in
      let text =
        if c.right then pad ^ c.text else if i = last then c.text else c.text ^ pad
      in
      paint c.tone text)
  |> String.concat "  "

let print rows =
  let ws = widths rows in
  List.iter (fun row -> print_endline ("  " ^ render ws row)) rows

let title s = Printf.printf "\n\027[1m%s\027[0m\n" s
