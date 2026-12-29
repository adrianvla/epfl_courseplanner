open Notty

(* ══ help overlay: generated directly from Keys.sections ══ *)
let bg = Theme.popup_bg

let section_image (s : Keys.section) =
  let rows =
    List.map
      (fun (b : Keys.binding) ->
        [
          Canvas.Table.text ~back:bg ~attr:Theme.strong b.keys;
          Canvas.Table.text ~back:bg ~attr:Theme.dim b.desc;
        ])
      s.bindings
  in
  Canvas.text ~back:bg Theme.accent_bold s.title :: [ Canvas.Table.render ~back:bg rows ]
  |> I.vcat

let overlay size screen =
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [ Paint.key_hint ~back:bg "F1 / ? / Esc" "close"; Paint.key_hint ~back:bg "q" "quit" ]
  in
  let blocks = List.map section_image Keys.sections in
  let rows =
    match blocks with
    | [ a; b; c; d ] ->
        let inner = Popup.inner_width ~max_width:96 size in
        let col1_w = max (I.width a) (I.width c) in
        let col2_w = max (I.width b) (I.width d) in
        if col1_w + 4 + col2_w <= inner then
          let pair l r =
            let h = max (I.height l) (I.height r) in
            I.(
              Canvas.pad_bg bg col1_w h l
              <|> Canvas.pad_bg bg 4 h I.empty
              <|> Canvas.pad_bg bg col2_w h r)
          in
          [ pair a b; I.void 0 1; pair c d ]
        else
          List.concat_map (fun blk -> [ blk; I.void 0 1 ]) blocks
          |> List.rev |> List.tl |> List.rev
    | _ -> blocks
  in
  Popup.overlay ~title:"Keybindings" ~footer ~max_width:96 size rows screen
