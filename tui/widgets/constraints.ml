open Notty
open Course
open Widget_base

let term f = Profile.short_tag f.p
let semester f = Option.fold ~none:"unplaced" ~some:(term f)

let moves f changes =
  List.map
    (fun (m : Placement.move) ->
      I.string
        (if m.next = None then bad else warn)
        (Printf.sprintf "  %s %s→%s" (name m.course) (semester f m.previous)
           (semester f m.next)))
    changes

let load f n =
  I.string
    (if n > f.p.max_load then bad else if n = f.p.max_load then warn else good)
    (Printf.sprintf "%d/%d" n f.p.max_load)

let impact f x t =
  let r = Placement.inspect f.w f.st f.cs f.projection x t in
  let pressure =
    if r.demand = r.before then []
    else [ I.string dim (Printf.sprintf "%d+%d=" r.before (r.demand - r.before)) ]
  in
  let final = if r.after = r.demand then [] else [ I.string dim " → "; load f r.after ] in
  let problems =
    (if r.uncertain then [ I.string warn "  offering uncertain" ] else [])
    @ List.map
        (fun e -> I.string bad ("  needs " ^ Check.alternatives e ^ " first"))
        r.missing
    @
    match r.conflict with
    | None -> []
    | Some c -> [ I.string bad ("  one per semester with " ^ name c) ]
  in
  I.hcat (pressure @ [ load f r.demand ] @ final @ problems @ moves f r.moves)

let reason f x = function
  | Not_offered -> "not offered"
  | Before_category first -> Category.name x.counts.id ^ " starts " ^ term f first
  | Before_master -> "master starts " ^ term f f.p.master_start

let row f x t =
  let current = slot x = Some t in
  let label =
    Printf.sprintf "%s %-7s %s  "
      (if current then "●" else " ")
      (Profile.tag f.p t) (Sem.to_string t)
  in
  let detail =
    match restriction f.p x t with
    | Some r -> I.string dim (reason f x r)
    | None -> impact f x t
  in
  I.(string (if current then strong else dim) label <|> detail)

let latest f x =
  match List.rev f.m.edits with
  | Edit.Set (c, Want { pin = Some _; _ }) :: rest when Code.equal c (code x) ->
      let st = Edit.replay f.w.initial (List.rev rest) in
      let _, previous = World.project f.w st in
      moves f (Placement.changes ~except:c previous f.projection)
  | _ -> []

let summary f w x =
  let mode =
    match x.choice with
    | Want { pin = Some _; _ } -> "pinned"
    | Want _ -> "auto"
    | Out -> "candidate"
    | Took _ -> "history"
  in
  let mode =
    match x.choice with
    | Want { sure = false; _ } -> mode ^ ", maybe (+0)"
    | _ -> mode
  in
  let title = I.string strong (Printf.sprintf "%s  %s  " (name (code x)) mode) in
  let current =
    match slot x with
    | Some t when chosen x ->
        [ I.string dim (term f t ^ " "); load f (Plan.sem_ects f.cs t) ]
    | _ -> []
  in
  let alternatives =
    if f.m.constraints then []
    else
      match x.choice with
      | Want _ ->
          [ (-1, "←"); (1, "→") ]
          |> List.filter_map (fun (d, arrow) ->
              match App.slid f.m x d with
              | Some (Want { pin = Some t; _ }) ->
                  Some
                    I.(
                      string strong ("   " ^ arrow ^ " " ^ term f t ^ " ")
                      <|> impact f x t)
              | _ -> None)
      | Out -> (
          match Schedule.window f.p x with
          | [] -> [ I.string warn "no eligible semester" ]
          | t :: _ -> [ I.string dim ("pin in " ^ term f t ^ " "); impact f x t ])
      | Took _ -> []
  in
  let changed =
    match latest f x with
    | [] -> []
    | xs -> I.string warn "   moved" :: xs
  in
  let prefix = I.string A.(fg cyan) (if w < 95 then "c  " else "c constraints   ") in
  let info = I.hcat ([ prefix; title ] @ current @ changed) in
  let rec append img = function
    | [] -> img
    | next :: rest when I.width img + I.width next <= w -> append I.(img <|> next) rest
    | _ -> I.(img <|> string dim "   c for more")
  in
  append info alternatives

let draw f w h =
  let lines =
    match f.selected with
    | None -> [ I.string dim "No course selected" ]
    | Some x ->
        let rows =
          if not f.m.constraints then []
          else
            match x.choice with
            | Took _ -> [ I.string dim "History is fixed" ]
            | _ ->
                I.string dim
                  "  Semester       ECTS with course / cap → after scheduling   ·   \
                   other moves"
                :: List.map (row f x) (Profile.future f.p)
        in
        summary f w x :: rows
  in
  fit w h (I.vcat lines)
