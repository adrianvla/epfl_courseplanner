(* The layout tree: pure operations on it, and rendering it by dividing space.
   Supports content-aware height redistribution in Columns so compact widgets
   don't waste empty space while taller widgets (like the calendar) stay compressed. *)
open Layout_spec

(* split [total] among children: fixed sizes first, the rest by weight *)
let sizes total children =
  let fixed =
    List.fold_left
      (fun a (s, _) ->
        match s with
        | Fixed n -> a + n
        | Weight _ -> a)
      0 children
  in
  let weights =
    List.fold_left
      (fun a (s, _) ->
        match s with
        | Weight n -> a + n
        | Fixed _ -> a)
      0 children
  in
  let free = max 0 (total - fixed) in
  let n = List.length children in
  let raw =
    List.map
      (fun (s, _) ->
        match s with
        | Fixed k -> k
        | Weight w -> if weights = 0 then 0 else free * w / weights)
      children
  in
  (* give rounding leftovers to the last weighted child *)
  let used = List.fold_left ( + ) 0 raw in
  let last_weighted =
    List.fold_left
      (fun (i, acc) (s, _) ->
        ( i + 1,
          match s with
          | Weight _ -> i
          | Fixed _ -> acc ))
      (0, n - 1)
      children
    |> snd
  in
  List.mapi (fun i k -> if i = last_weighted then k + (total - used) else k) raw
  |> List.map (max 0)

let row_gap = 1

(* widths for a Row: reserve a clean gutter between adjacent panes so highlights never bleed *)
let row_sizes total cs =
  let gutters = row_gap * max 0 (List.length cs - 1) in
  sizes (max 0 (total - gutters)) cs

(* desired natural height of a subtree at width [w], if bounded *)
let rec desired_height measure w = function
  | Widget name -> measure name w
  | Row cs ->
      let ws = row_sizes w cs in
      let hs = List.map2 (fun (_, c) cw -> desired_height measure cw c) cs ws in
      if List.exists Option.is_none hs then None
      else Some (List.fold_left (fun a o -> max a (Option.get o)) 0 hs)
  | Column cs ->
      let hs =
        List.map
          (fun (s, c) ->
            match s with
            | Fixed k -> Some k
            | Weight _ -> desired_height measure w c)
          cs
      in
      if List.exists Option.is_none hs then None
      else Some (List.fold_left (fun a o -> a + Option.get o) 0 hs)

(* actual rendered height of a subtree when constrained to [avail] rows *)
let rec actual_height fit w avail = function
  | Widget name -> fit name w avail
  | Row cs ->
      let ws = row_sizes w cs in
      let hs = List.map2 (fun (_, c) cw -> actual_height fit cw avail c) cs ws in
      if List.exists Option.is_none hs then None
      else Some (List.fold_left (fun a o -> max a (Option.get o)) 0 hs)
  | Column _ -> None

(* distribute [pool] proportionally across [deficits], returning (updated hs, remaining pool) *)
let distribute_deficits hs deficits pool =
  let total_def = List.fold_left ( + ) 0 deficits in
  if pool = 0 || total_def = 0 then (hs, pool)
  else
    let give = min pool total_def in
    let added =
      List.map (fun d -> if d = 0 then 0 else give * d / total_def) deficits
    in
    let used = List.fold_left ( + ) 0 added in
    let rec fix_rem r = function
      | [], [] -> []
      | a :: ar, d :: dr ->
          let extra = min r (d - a) in
          (a + extra) :: fix_rem (r - extra) (ar, dr)
      | _ -> []
    in
    let added = fix_rem (give - used) (added, deficits) in
    (List.map2 ( + ) hs added, pool - give)

(* redistribute surplus height from widgets that fit in less than their weight share
   to siblings that want more height (e.g. letting calendar expand to 1-hour resolution),
   and reclaim quantized slack from stepped widgets (like 2h-binned calendar) *)
let column_sizes ?(measure = fun _ _ -> None) ?(fit = fun _ _ _ -> None) total w children =
  let base = sizes total children in
  let wants =
    List.map
      (fun (s, c) ->
        match s with
        | Fixed k -> Some k
        | Weight _ -> desired_height measure w c)
      children
  in
  (* 1. Reclaim unused height from weighted children whose content fits in less *)
  let clamped, surplus =
    List.fold_left2
      (fun (acc, pool) ((s, _), h) want ->
        match (s, want) with
        | Weight _, Some want_h when h > want_h ->
            (want_h :: acc, pool + (h - want_h))
        | _ -> (h :: acc, pool))
      ([], 0)
      (List.combine children base)
      wants
  in
  let hs = List.rev clamped in
  let deficits_of hs =
    List.map2
      (fun ((s, _), h) want ->
        match (s, want) with
        | Weight _, Some want_h when want_h > h -> want_h - h
        | _ -> 0)
      (List.combine children hs)
      wants
  in
  (* 2. Give reclaimed height to weighted children that want more than their base share *)
  let hs, rem = distribute_deficits hs (deficits_of hs) surplus in
  (* 2b. Reclaim quantized slack from stepped widgets that can't use intermediate heights
     (e.g. calendar dropping from 1h to 2h bins) and redirect it to remaining deficits *)
  let tight, slack =
    List.fold_left2
      (fun (acc, pool) (s, c) h ->
        match s with
        | Weight _ -> (
            match actual_height fit w h c with
            | Some used when used < h -> (used :: acc, pool + (h - used))
            | _ -> (h :: acc, pool))
        | Fixed _ -> (h :: acc, pool))
      ([], 0) children hs
  in
  let hs = List.rev tight in
  let hs, rem =
    if slack = 0 then (hs, rem)
    else
      (* exclude widgets that just yielded slack from re-absorbing it uselessly *)
      let defs =
        List.map2
          (fun ((s, c), h) want ->
            match (s, want) with
            | Weight _, Some want_h when want_h > h -> (
                match actual_height fit w h c with
                | Some used when used = h && h + slack < want_h -> 0
                | _ -> want_h - h)
            | _ -> 0)
          (List.combine children hs)
          wants
      in
      distribute_deficits hs defs (rem + slack)
  in
  if rem = 0 then hs
  else
      (* 3. Any remaining surplus goes to unbounded weighted children; when every
         weighted child already fits its exact content, grant at most 1 breathing
         line to each non-last weighted child and leave any excess at the bottom
         so empty terminal space never opens gaps between tight panes. *)
      let unbounded =
        List.map2
          (fun (s, _) want ->
            match (s, want) with
            | Weight _, None -> true
            | _ -> false)
          children wants
      in
      if List.exists Fun.id unbounded then
        let count = List.length (List.filter Fun.id unbounded) in
        let each = rem / count in
        let extra = ref (rem mod count) in
        List.map2
          (fun h ok ->
            if not ok then h
            else
              let bump = if !extra > 0 then (decr extra; 1) else 0 in
              h + each + bump)
          hs unbounded
      else
        let last_weighted =
          List.fold_left
            (fun (i, acc) (s, _) ->
              ( i + 1,
                match s with
                | Weight _ -> Some i
                | Fixed _ -> acc ))
            (0, None) children
          |> snd
        in
        match last_weighted with
        | None -> hs
        | Some last_i ->
            let rem = ref rem in
            let hs =
              List.mapi
                (fun i h ->
                  match (fst (List.nth children i), i < last_i) with
                  | Weight _, true when !rem > 0 ->
                      decr rem;
                      h + 1
                  | _ -> h)
                hs
            in
            List.mapi (fun i h -> if i = last_i then h + !rem else h) hs

(* render: each widget name -> a function of its size *)
let rec render ?measure ?fit draw tree w h =
  match tree with
  | Widget name -> draw name w h
  | Row cs ->
      let panes =
        List.map2 (fun (_, c) cw -> render ?measure ?fit draw c cw h) cs (row_sizes w cs)
      in
      let rec join = function
        | [] -> Notty.I.empty
        | [ p ] -> p
        | p :: rest -> Notty.I.(p <|> void row_gap h <|> join rest)
      in
      join panes
  | Column cs ->
      List.map2 (fun (_, c) ch -> render ?measure ?fit draw c w ch) cs
        (column_sizes ?measure ?fit h w cs)
      |> Notty.I.vcat

(* ── editing the tree ── *)

(* apply [f] to the children list of the split that directly contains widget [name] *)
let rec in_parent name f tree =
  let has c =
    match c with
    | Widget n -> n = name
    | _ -> false
  in
  match tree with
  | Widget _ -> tree
  | Row cs when List.exists (fun (_, c) -> has c) cs -> Row (f cs)
  | Column cs when List.exists (fun (_, c) -> has c) cs -> Column (f cs)
  | Row cs -> Row (List.map (fun (s, c) -> (s, in_parent name f c)) cs)
  | Column cs -> Column (List.map (fun (s, c) -> (s, in_parent name f c)) cs)

let index_of name cs =
  let rec go i = function
    | [] -> None
    | (_, Widget n) :: _ when n = name -> Some i
    | _ :: rest -> go (i + 1) rest
  in
  go 0 cs

(* move a widget one place earlier (d = -1) or later (d = 1) among its siblings *)
let swap name d tree =
  in_parent name
    (fun cs ->
      match index_of name cs with
      | Some i when i + d >= 0 && i + d < List.length cs ->
          let a = List.nth cs i and b = List.nth cs (i + d) in
          List.mapi (fun k c -> if k = i then b else if k = i + d then a else c) cs
      | _ -> cs)
    tree

(* grow or shrink a widget's share *)
let resize name d tree =
  in_parent name
    (List.map (fun ((s, c) as child) ->
         match (c, s) with
         | Widget n, Weight k when n = name -> (Weight (max 1 (k + d)), c)
         | Widget n, Fixed k when n = name -> (Fixed (max 1 (k + d)), c)
         | _ -> child))
    tree

(* turn the split around the widget from a row into a column, or back *)
let rec flip name tree =
  let has cs = List.exists (fun (_, c) -> c = Widget name) cs in
  match tree with
  | Widget _ -> tree
  | Row cs when has cs -> Column cs
  | Column cs when has cs -> Row cs
  | Row cs -> Row (List.map (fun (s, c) -> (s, flip name c)) cs)
  | Column cs -> Column (List.map (fun (s, c) -> (s, flip name c)) cs)

(* the size a widget gets in a [w]×[h] screen, if it is on it *)
let rec size_of ?measure ?fit name tree w h =
  match tree with
  | Widget n -> if n = name then Some (w, h) else None
  | Row cs ->
      List.find_map Fun.id
        (List.map2 (fun (_, c) cw -> size_of ?measure ?fit name c cw h) cs (row_sizes w cs))
  | Column cs ->
      List.find_map Fun.id
        (List.map2
           (fun (_, c) ch -> size_of ?measure ?fit name c w ch)
           cs (column_sizes ?measure ?fit h w cs))
