(* The layout tree: pure operations on it, and rendering it by dividing space.
   Like a tiling window manager: widgets are leaves; rows and columns split space by weight. *)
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

(* render: each widget name -> a function of its size *)
let rec render draw tree w h =
  match tree with
  | Widget name -> draw name w h
  | Row cs ->
      let panes = List.map2 (fun (_, c) cw -> render draw c cw h) cs (row_sizes w cs) in
      let rec join = function
        | [] -> Notty.I.empty
        | [ p ] -> p
        | p :: rest -> Notty.I.(p <|> void row_gap h <|> join rest)
      in
      join panes
  | Column cs ->
      List.map2 (fun (_, c) ch -> render draw c w ch) cs (sizes h cs) |> Notty.I.vcat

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
let rec size_of name tree w h =
  match tree with
  | Widget n -> if n = name then Some (w, h) else None
  | Row cs ->
      List.find_map Fun.id
        (List.map2 (fun (_, c) cw -> size_of name c cw h) cs (row_sizes w cs))
  | Column cs ->
      List.find_map Fun.id
        (List.map2 (fun (_, c) ch -> size_of name c w ch) cs (sizes h cs))
