(* Pure universal cursor, cyclic navigation, and viewport slicing primitives. *)

let clamp ~len i = max 0 (min (max 0 (len - 1)) i)

let step ~len d i = clamp ~len (i + d)

let cycle ~len d i =
  if len <= 0 then 0
  else
    let r = (i + d) mod len in
    if r < 0 then r + len else r

let cycle_in d cur = function
  | [] -> cur
  | xs ->
      let idx =
        xs
        |> List.mapi (fun i x -> (i, x))
        |> List.find_opt (fun (_, x) -> x = cur)
        |> Option.fold ~none:0 ~some:fst
      in
      List.nth xs (cycle ~len:(List.length xs) d idx)

let scroll_to ~margin ~height ~len ~cur top =
  let max_top = max 0 (len - height) in
  let top =
    if cur < top + margin then cur - margin
    else if cur > top + height - 1 - margin then cur - height + 1 + margin
    else top
  in
  max 0 (min max_top top)

let window ~height ~cursor xs =
  let total = List.length xs in
  if height <= 0 || total <= height then xs
  else
    let top = max 0 (min (total - height) (cursor - (height / 2))) in
    xs |> List.filteri (fun i _ -> i >= top && i < top + height)
