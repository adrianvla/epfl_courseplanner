open Notty
open Course
open Widget_base

(* ══ detail: the selected course ══ *)
let detail f w h =
  match f.selected with
  | None -> fit w h (I.string dim "No course selected")
  | Some x ->
      let g = f.w.prereqs in
      let where =
        match (x.choice, slot x) with
        | Out, _ -> "not chosen"
        | Took (t, Passed), _ -> "passed in " ^ Sem.to_string t
        | Took (t, Pending), _ -> "exam pending, " ^ Sem.to_string t
        | Took (t, Failed), _ -> "failed in " ^ Sem.to_string t ^ " (what-if)"
        | Want { pin = Some _; sure }, Some t ->
            Printf.sprintf "%s, pinned to %s %s"
              (if sure then "in" else "maybe")
              (Profile.tag f.p t) (Sem.to_string t)
        | Want { sure; _ }, Some t ->
            Printf.sprintf "%s, lands in %s %s"
              (if sure then "in" else "maybe")
              (Profile.tag f.p t) (Sem.to_string t)
        | Want _, None -> "chosen, but nowhere ahead can take it"
      in
      let title =
        I.hcat
          [
            I.string bold (name (code x) ^ "  " ^ x.info.name);
            I.string dim
              (Printf.sprintf "   %s · %d ECTS · counts as %s" where (ects x)
                 (Category.name x.counts.id));
          ]
      in
      let interest =
        match
          ( Code.Map.find_opt (code x) f.st.ratings,
            Rating.lifted_by g f.st.ratings (code x) )
        with
        | Some o, Some (by, r) ->
            [
              I.string dim
                (Printf.sprintf "interest %s, lifted to %s by %s" (Rating.show o)
                   (Rating.show r) (name by));
            ]
        | None, Some (by, r) ->
            [
              I.string dim (Printf.sprintf "interest %s via %s" (Rating.show r) (name by));
            ]
        | Some o, None -> [ I.string dim ("interest " ^ Rating.show o) ]
        | None, None -> []
      in
      (* prerequisites: the ones in the catalogue one by one, the rest (first year, other plans) as one item *)
      let inside (e : Prereq.edge) =
        List.exists (fun c -> Code.Map.mem c f.idx) e.before
      in
      let into = Prereq.into g (code x) in
      (* for a course that isn't placed, "met" would be vacuous: say whether something could satisfy it *)
      let available c =
        Code.Set.mem c f.w.assumed
        || (not (Code.Map.mem c f.idx))
        || Check.taken_at f.idx c <> None
      in
      let mark (e : Prereq.edge) =
        match Check.taken_at f.idx (code x) with
        | Some _ ->
            if Check.met f.idx f.w.assumed e then I.string good " ✓"
            else I.string bad " ✗"
        | None ->
            if List.exists available e.before then I.string good " ✓"
            else I.string warn " ✗"
      in
      let one (e : Prereq.edge) =
        let alt c =
          match Code.Map.find_opt c f.idx with
          | Some y ->
              I.hcat
                [
                  I.string (code_attr f c) (name c);
                  (match slot y with
                  | Some t -> I.string dim (" " ^ Profile.short_tag f.p t)
                  | None -> I.empty);
                ]
          | None -> I.string dim (name c)
        in
        let alts =
          List.map alt e.before
          |> List.concat_map (fun i -> [ I.string dim " or "; i ])
          |> List.tl
        in
        I.hcat ((I.string (kind_attr e.kind) "← " :: alts) @ [ mark e ])
      and earlier =
        match List.filter (fun e -> not (inside e)) into with
        | [] -> []
        | es ->
            [
              I.hcat
                (I.string dim
                   ("← earlier: " ^ String.concat ", " (List.map Check.alternatives es))
                :: List.map mark (List.filteri (fun i _ -> i = 0) es));
            ]
      in
      let edges =
        List.map one (List.filter inside into)
        @ earlier
        @ List.map
            (fun (e : Prereq.edge) -> I.string (kind_attr e.kind) ("→ " ^ name e.after))
            (Prereq.out_of g (code x))
      in
      let h_ = health_of f (code x) in
      let issues =
        List.map
          (fun (pr : Check.problem) ->
            I.string (if pr.severity = Blocking then bad else warn) pr.text)
          (Check.of_course f.problems (code x))
        @ (match Health.explain h_ with
          | Some why -> [ I.string (if h_.level = Broken then bad else warn) why ]
          | None -> [])
        @
        match Code.Map.find_opt (code x) f.w.notes with
        | Some n -> [ I.string warn ("? " ^ n) ]
        | None -> []
      in
      let spaced = List.map (fun i -> I.(i <|> void 2 1)) in
      fit w h (I.vcat [ title; flow w (spaced (issues @ interest @ edges)) ])
