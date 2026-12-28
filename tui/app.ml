(* The editor's state and how keys change it. Pure: no terminal, no files. *)
open Course

type model = {
  edits : Edit.t list;
  cursor : string;  (** a course code, so the cursor follows a course when it moves *)
  top : int;  (** first visible line; see [View.scroll] *)
}

type msg = Up | Down | Left | Right | Toggle | Undo

let courses m = Edit.replay Data.courses m.edits
let slots = List.map Option.some Sem.span @ [ None ] (* screen order; None = bench *)
let targets = List.map Option.some Sem.future @ [ None ] (* where ←→ can send a course *)

let ordered cs =
  List.concat_map (fun slot -> List.filter (fun x -> x.slot = slot) cs) slots

let selected m = List.find (fun x -> x.code = m.cursor) (courses m)

let init edits =
  let first =
    List.find (fun x -> not (locked x)) (ordered (Edit.replay Data.courses edits))
  in
  { edits; cursor = first.code; top = 0 }

(* the element [d] steps away from [x] in [l], clamped to the ends *)
let step l x d =
  let rec index i = function
    | [] -> 0
    | y :: r -> if y = x then i else index (i + 1) r
  in
  List.nth l (max 0 (min (List.length l - 1) (index 0 l + d)))

let update m msg =
  let x = selected m in
  let push e = { m with edits = m.edits @ [ e ] } in
  let move d =
    let slot = step targets x.slot d in
    if locked x || slot = x.slot then m else push (Move (x.code, slot))
  in
  let toggle () =
    let original = (List.find (fun y -> y.code = x.code) Data.courses).status in
    match x.status with
    | Maybe -> push (Status (x.code, if original = Maybe then In else original))
    | In | Check _ -> push (Status (x.code, Maybe))
    | Done | Jan -> m
  in
  let codes = List.map (fun x -> x.code) (ordered (courses m)) in
  match msg with
  | Up -> { m with cursor = step codes m.cursor (-1) }
  | Down -> { m with cursor = step codes m.cursor 1 }
  | Left -> move (-1)
  | Right -> move 1
  | Toggle -> toggle ()
  | Undo -> (
      match List.rev m.edits with
      | [] -> m
      | _ :: rest -> { m with edits = List.rev rest })
