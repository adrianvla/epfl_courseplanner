(* A single-line UTF-8 buffer. The caret is always at a code point boundary. *)
type query = { source : string; predicate : Filter.t }

let empty = { source = ""; predicate = Filter.All [] }

type t = {
  completion : Completion.t option;
  help : bool;
  text : string;
  caret : int;
  parsed : (query, string) result;
}

type action =
  | Insert of Uchar.t
  | Left
  | Right
  | Home
  | End
  | Delete
  | Backspace
  | Clear
  | Complete of int
  | Help

let start query =
  {
    completion = None;
    help = false;
    text = query.source;
    caret = String.length query.source;
    parsed = Ok query;
  }

let suggestions world e =
  match e.completion with
  | Some t -> t
  | None -> Completion.suggest world e.text e.caret

let update world e action =
  let old = e in
  let e = { e with completion = None } in
  let n = String.length e.text in
  let rec boundary i =
    if i <= 0 then 0
    else if Char.code e.text.[i] land 0xc0 = 0x80 then boundary (i - 1)
    else i
  in
  let prev () = boundary (e.caret - 1) in
  let next () =
    if e.caret = n then n
    else e.caret + Uchar.utf_decode_length (String.get_utf_8_uchar e.text e.caret)
  in
  let replace i j s =
    let text = String.sub e.text 0 i ^ s ^ String.sub e.text j (n - j) in
    let parsed =
      Result.map
        (fun predicate -> { source = text; predicate })
        (Filter_format.parse world.World.categories text)
    in
    { completion = None; help = e.help; text; caret = i + String.length s; parsed }
  in
  match action with
  | Complete direction -> (
      let t = suggestions world old in
      match Completion.advance e.text e.caret direction t with
      | None -> e
      | Some (insert, completion) ->
          { (replace t.first t.last insert) with completion; help = false })
  | Left -> { e with caret = prev () }
  | Right -> { e with caret = next () }
  | Home -> { e with caret = 0 }
  | End -> { e with caret = n }
  | Help -> { e with help = not e.help }
  | Clear -> { (start empty) with help = e.help }
  | Delete -> replace e.caret (next ()) ""
  | Backspace -> replace (prev ()) e.caret ""
  | Insert u ->
      let buf = Buffer.create 4 in
      Buffer.add_utf_8_uchar buf u;
      replace e.caret e.caret (Buffer.contents buf)
