(* Hierarchical degree categories as a path tree:
     ba/proped/1, ba/proped/2, ba/proped/3
     ba/block/a,  ba/block/b,  ba/block/c
     ba/option,   ba/project,  ba/shs
     ma/core/cais, ma/core/cg, ..., ma/minor, ma/option, ma/research, ma/shs, ma/thesis
   Supports wildcard matching (`*` = single segment, `**` = any depth; bare `*` = all). *)

type level = Bachelor | Master | Extra
type id = Id of string [@@unboxed]

type t = {
  id : id;
  level : level;
  target_ects : int option;  (** self-declared ECTS target for `at-least all ects (PAT)` *)
  compensated : bool;  (** EPFL compensated block: passes when block avg >= 4.0 *)
  compulsory : bool;  (** claims semester space first in the scheduler *)
  one_per_semester : bool;  (** e.g. ba/shs, ma/shs *)
  not_before : string option;  (** e.g. "BA5", resolved dynamically on Profile *)
}

let name (Id s) = s
let equal a b = a.id = b.id
let segments (Id s) = String.split_on_char '/' s

let level_of_path s =
  let l = String.lowercase_ascii s in
  if String.starts_with ~prefix:"ma/" l || l = "ma" then Master
  else if String.starts_with ~prefix:"ba/" l || l = "ba" then Bachelor
  else Extra

let parent (Id s) =
  match String.rindex_opt s '/' with
  | Some i -> Some (String.sub s 0 i)
  | None -> None

let leaf (Id s) =
  match String.rindex_opt s '/' with
  | Some i -> String.sub s (i + 1) (String.length s - i - 1)
  | None -> s

let has_wildcard pat = String.contains pat '*'

(* Segment-aware glob matching:
   - Bare "*" or "**" matches every category path.
   - "*" matches any single path segment (e.g. "ba/block/*" -> ba/block/a, b, c).
   - "**" matches zero or more path segments (e.g. "ba/**" -> all bachelor categories). *)
let matches_pattern pat (Id s) =
  let pat = String.lowercase_ascii (String.trim pat) in
  let s = String.lowercase_ascii s in
  if pat = "*" || pat = "**" then true
  else
    let rec go ps ss =
      match (ps, ss) with
      | [], [] -> true
      | "**" :: prest, _ ->
          go prest ss || (match ss with _ :: srest -> go ps srest | [] -> false)
      | "*" :: prest, _ :: srest -> go prest srest
      | p :: prest, seg :: srest when p = seg -> go prest srest
      | _ -> false
    in
    go (String.split_on_char '/' pat) (String.split_on_char '/' s)

let matching categories pat =
  List.filter (fun (c : t) -> matches_pattern pat c.id) categories

(* Backward-compatible normalization for legacy flat category names. *)
let normalize_legacy s =
  let l = String.lowercase_ascii s in
  if String.starts_with ~prefix:"block-" l then
    "ba/block/" ^ String.sub l 6 (String.length l - 6)
  else if String.starts_with ~prefix:"core-" l then
    "ma/core/" ^ String.sub l 5 (String.length l - 5)
  else if String.starts_with ~prefix:"proped-" l then
    "ba/proped/" ^ String.sub l 7 (String.length l - 7)
  else
    match l with
    | "option" -> "ba/option"
    | "project" -> "ba/project"
    | "shs" -> "ba/shs"
    | "minor" -> "ma/minor"
    | "ma-option" -> "ma/option"
    | "research" -> "ma/research"
    | "shs-ma" -> "ma/shs"
    | "thesis" -> "ma/thesis"
    | _ -> l
