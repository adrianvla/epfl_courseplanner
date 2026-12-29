(* A semester projected onto Monday–Friday: (courses, their slots) -> who is where, and clashes. *)

type entry = { code : Code.t; kind : Slot.kind; slot : Slot.t; counted : bool }

let of_semester (cs : Course.t list) t = List.filter (fun x -> Course.slot x = Some t) cs

let cell (cs : Course.t list) d h =
  cs
  |> List.concat_map (fun (x : Course.t) ->
      x.info.slots
      |> List.filter (fun (s : Slot.t) -> Slot.covers s d h)
      |> List.map (fun (s : Slot.t) ->
          { code = Course.code x; kind = s.kind; slot = s; counted = Course.counted x }))

(* a course meeting in this hour that started earlier: drawn as a continuation *)
let continues (cs : Course.t list) d h (e : entry) =
  List.exists
    (fun (x : Course.t) ->
      Code.equal (Course.code x) e.code
      && List.exists
           (fun (s : Slot.t) -> Slot.covers s d h && s.start < h && s.kind = e.kind)
           x.info.slots)
    cs

let clash ?(relevant = fun e -> e.counted) entries =
  List.length (List.filter (fun e -> e.counted && relevant e) entries) > 1

let hours ?(until = 13) (cs : Course.t list) =
  let last =
    List.fold_left
      (fun m (x : Course.t) ->
        List.fold_left (fun m (s : Slot.t) -> max m s.stop) m x.info.slots)
      until cs
  in
  List.init (last - 8) (fun i -> 8 + i)

type clash_span = { day : Slot.day; start : int; stop : int; codes : Code.t list }

let clashes ?(relevant = fun e -> e.counted) cs =
  List.concat_map
    (fun d ->
      List.filter_map
        (fun h ->
          let es = cell cs d h |> List.filter (fun e -> e.counted && relevant e) in
          if List.length es > 1 then
            Some (d, h, List.sort_uniq Code.compare (List.map (fun e -> e.code) es))
          else None)
        (hours cs))
    Slot.days

(* consecutive clash hours with the same courses merged into spans *)
let clash_spans ?(relevant = fun e -> e.counted) cs =
  clashes ~relevant cs
  |> List.fold_left
       (fun acc (day, hr, codes) ->
         match acc with
         | s :: rest when s.day = day && s.stop = hr && s.codes = codes ->
             { s with stop = hr + 1 } :: rest
         | _ -> { day; start = hr; stop = hr + 1; codes } :: acc)
       []
  |> List.rev

let untimed cs = List.filter (fun (x : Course.t) -> Course.counted x && x.info.slots = []) cs
