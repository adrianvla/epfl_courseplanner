open Notty
open Course

(* ══ detail: the selected course — identity, diagnostics, and prerequisites ══ *)
let placement_summary (f : Frame.t) (x : Course.t) =
  match (x.choice, slot x) with
  | Out, _ -> "not chosen"
  | Took (t, Passed), _ -> "passed in " ^ Sem.to_string t
  | Took (t, Pending), _ -> "exam pending, " ^ Sem.to_string t
  | Took (t, Failed), _ -> "failed in " ^ Sem.to_string t ^ " (what-if)"
  | Want { pin = Some _; sure }, Some t ->
      Printf.sprintf "%s, pinned to %s"
        (if sure then "in" else "maybe")
        (Paint.sem_text ~form:`Full f.p t)
  | Want { sure; _ }, Some t ->
      Printf.sprintf "%s, lands in %s"
        (if sure then "in" else "maybe")
        (Paint.sem_text ~form:`Full f.p t)
  | Want _, None -> "chosen, nowhere ahead can take it"

let interest_summary (f : Frame.t) (x : Course.t) =
  let g = f.w.prereqs in
  match (Code.Map.find_opt (code x) f.st.ratings, Rating.lifted_by g f.st.ratings (code x)) with
  | Some o, Some (by, r) ->
      Some
        (I.hcat
           [
             Canvas.text Theme.dim
               (Printf.sprintf "interest %s→%s via " (Rating.show o) (Rating.show r));
             Paint.code f by;
           ])
  | None, Some (by, r) ->
      Some
        (I.hcat
           [
             Canvas.text Theme.dim (Printf.sprintf "interest %s via " (Rating.show r));
             Paint.code f by;
           ])
  | Some o, None -> Some (Canvas.text Theme.dim ("interest " ^ Rating.show o))
  | None, None -> None

let detail (f : Frame.t) w h =
  match f.selected with
  | None -> Canvas.fit w h (Canvas.text Theme.dim "No course selected")
  | Some x ->
      let g = f.w.prereqs in
      let sep = Canvas.text Theme.dim " · " in
      let header =
        Canvas.hjoin ~sep:(Canvas.space 2)
          [
            I.(Paint.code f (code x) <|> Canvas.space 2 <|> Canvas.text Theme.bold x.info.name);
            Canvas.hjoin ~sep
              ([
                 Canvas.text Theme.dim (placement_summary f x);
                 Canvas.text Theme.dim (Printf.sprintf "%d ECTS" (ects x));
                 Canvas.text Theme.dim (Category.name x.counts.id);
               ]
              @ Option.to_list (interest_summary f x));
          ]
      in
      let inside (e : Prereq.edge) =
        List.exists (fun c -> Code.Map.mem c f.idx) e.before
      in
      let into = Prereq.into g (code x) in
      let earlier =
        match List.filter (fun e -> not (inside e)) into with
        | [] -> []
        | es ->
            [
              I.hcat
                [
                  Canvas.text Theme.dim
                    ("← earlier: " ^ String.concat ", " (List.map Check.alternatives es));
                  Paint.prereq_mark f x (List.hd es);
                ];
            ]
      in
      let edges =
        List.map (Paint.prereq_incoming f x) (List.filter inside into)
        @ earlier
        @ List.map (Paint.prereq_outgoing f) (Prereq.out_of g (code x))
      in
      let h_ = Frame.health_of f (code x) in
      let moves =
        match f.latest_moves with
        | [] -> []
        | ms ->
            [
              I.hcat
                [
                  Canvas.text Theme.warn "moved ";
                  Canvas.hjoin ~sep:(Canvas.space 2) (List.map (Paint.move f) ms);
                ];
            ]
      in
      let diagnostics =
        List.map Paint.problem (Check.of_course f.problems (code x))
        @ (match Health.explain h_ with
          | Some why -> [ Canvas.text (Theme.of_health h_.level) why ]
          | None -> [])
        @ (match Code.Map.find_opt (code x) f.w.notes with
          | Some n -> [ Canvas.text Theme.warn ("? " ^ n) ]
          | None -> [])
        @ moves
      in
      let body =
        if h <= 1 then [ header ]
        else if h = 2 then [ header; Canvas.flow ~gap:2 w (diagnostics @ edges) ]
        else
          let diag_lines =
            if diagnostics = [] then [] else [ Canvas.flow ~gap:2 w diagnostics ]
          in
          let edge_lines =
            if edges = [] then [] else [ Canvas.flow ~gap:2 w edges ]
          in
          (header :: diag_lines) @ edge_lines
      in
      Canvas.fit w h (I.vcat body)
