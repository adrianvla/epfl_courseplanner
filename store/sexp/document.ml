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
