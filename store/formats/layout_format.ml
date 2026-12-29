open Sexplib0
open Decode
open Document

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
