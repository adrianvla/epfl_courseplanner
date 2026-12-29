(* Active EPFL section selection (bachelor, master, optional minor),
   derived purely from the study plans configured in config.sexp. *)

type t = {
  bachelor : string;
  master : string;
  minor : string option;
  shared : string list;  (** shared cross-section plans declared in config.sexp *)
}

type section_info = { id : string; label : string }

type available = {
  bachelors : section_info list;
  masters : section_info list;
  minors : section_info list;
  shared : string list;
}

let all_ids (a : available) =
  (List.map (fun s -> s.id) a.bachelors
  @ List.map (fun s -> s.id) a.masters
  @ List.map (fun s -> s.id) a.minors
  @ a.shared)
  |> List.sort_uniq String.compare

let show (p : t) =
  let base = Printf.sprintf "BA:%s · MA:%s" p.bachelor p.master in
  match p.minor with
  | Some m -> Printf.sprintf "%s · Min:%s" base m
  | None -> base
