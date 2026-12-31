(* Timetable.t -> a self-contained printable page (A4 landscape). Pure: a string out,
   no files; the TUI and `report print` decide where it goes. *)

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let kind_class = function Slot.Lecture -> "lecture" | Exercises -> "exercises" | Lab -> "lab"
let kind_word = function Slot.Lecture -> "lecture" | Exercises -> "exercises" | Lab -> "lab"

let day_full = function
  | Slot.Mon -> "Monday"
  | Tue -> "Tuesday"
  | Wed -> "Wednesday"
  | Thu -> "Thursday"
  | Fri -> "Friday"

let style =
  {|
:root { --hour: 12.5mm; --line: #d4d4d4; --ink: #1d1d1f; --dim: #6e6e73;
        --lecture: #b9cdee; --exercises: #dfe3a8; --lab: #dccbe6; }
* { box-sizing: border-box; }
body { margin: 0; padding: 12mm; font: 9pt/1.25 -apple-system, "Helvetica Neue", Arial, sans-serif; color: var(--ink); }
header { display: flex; align-items: baseline; gap: 4mm; margin-bottom: 4mm; }
h1 { font-size: 15pt; margin: 0; }
header .meta { color: var(--dim); }
.grid { display: grid; grid-template-columns: 11mm repeat(5, 1fr); }
.day-head { text-align: left; font-weight: 600; padding: 0 0 1.5mm 1.5mm; }
.hours { position: relative; }
.hours span { position: absolute; right: 2mm; transform: translateY(-50%); color: var(--dim); font-size: 8pt; }
.col { position: relative; border-left: 0.3mm solid var(--line); border-top: 0.3mm solid var(--line);
       border-bottom: 0.3mm solid var(--line); }
.col .hr { position: absolute; left: 0; right: 0; border-top: 0.3mm solid var(--line); }
.col:last-child { border-right: 0.3mm solid var(--line); }
.block { position: absolute; padding: 1mm 1.4mm; border-radius: 1.2mm; overflow: hidden;
         border: 0.3mm solid rgba(0,0,0,.18); }
.block b, .block .kind { display: inline-block; white-space: nowrap; }
.block b { margin-right: 1mm; }
.block .kind { color: rgba(0,0,0,.6); font-size: 7.5pt; }
.block.short .name { white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.block .name { display: block; font-size: 8pt; }
.lecture { background: var(--lecture); } .exercises { background: var(--exercises); } .lab { background: var(--lab); }
.legend { display: flex; gap: 5mm; margin-top: 4mm; color: var(--dim); }
.legend i { display: inline-block; width: 3.5mm; height: 3.5mm; border-radius: 0.8mm; margin-right: 1.5mm; vertical-align: -0.6mm; border: 0.3mm solid rgba(0,0,0,.18); }
.foot { display: flex; align-items: flex-start; gap: 10mm; margin-top: 4mm; }
.foot .legend { margin-top: 0; flex-direction: column; gap: 1mm; }
.courses { columns: 2; column-gap: 10mm; flex: 1; }
.course { display: flex; gap: 3mm; break-inside: avoid; padding: 0.4mm 0; }
.course .code { width: 18mm; font-weight: 600; }
.course .name { flex: 1; }
.course .n { width: 8mm; text-align: right; color: var(--dim); }
.course.untimed { color: var(--dim); }
@page { size: A4 landscape; margin: 0; }
@media print { body { -webkit-print-color-adjust: exact; print-color-adjust: exact; } }
|}

let render ~title (tt : Timetable.t) =
  let b = Buffer.create 8192 in
  let add = Buffer.add_string b in
  let hours = tt.last - tt.first in
  add "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">\n";
  add (Printf.sprintf "<title>%s</title>\n<style>%s</style></head><body>\n" (esc title) style);
  add
    (Printf.sprintf "<header><h1>%s</h1><span class=\"meta\">%d ECTS</span></header>\n" (esc title)
       (Timetable.ects tt));
  add "<div class=\"grid\">\n<div></div>";
  List.iter (fun d -> add (Printf.sprintf "<div class=\"day-head\">%s</div>" (day_full d))) Slot.days;
  add (Printf.sprintf "\n<div class=\"hours\" style=\"height:calc(var(--hour) * %d)\">" hours);
  List.iter
    (fun i ->
      add
        (Printf.sprintf "<span style=\"top:calc(var(--hour) * %d)\">%d:00</span>" i (tt.first + i)))
    (List.init hours Fun.id);
  add "</div>\n";
  List.iter
    (fun d ->
      add (Printf.sprintf "<div class=\"col\" style=\"height:calc(var(--hour) * %d)\">" hours);
      (* hour lines as plain borders: gradients print as odd fills in some PDF viewers *)
      List.iter
        (fun i -> add (Printf.sprintf "<div class=\"hr\" style=\"top:calc(var(--hour) * %d)\"></div>" i))
        (List.init (max 0 (hours - 1)) (fun i -> i + 1));
      List.iter
        (fun (bl : Timetable.block) ->
          if bl.day = d then
            add
              (Printf.sprintf
                 "<div class=\"block %s%s\" style=\"top:calc(var(--hour) * %d + 0.4mm);\
                  height:calc(var(--hour) * %d - 0.8mm);left:calc(%.4f%% + 0.4mm);\
                  width:calc(%.4f%% - 0.8mm)\"><b>%s</b><span class=\"kind\">%s %d–%d</span>\
                  <span class=\"name\">%s</span></div>"
                 (kind_class bl.kind)
                 (if bl.stop - bl.start <= 1 then " short" else "")
                 (bl.start - tt.first) (bl.stop - bl.start)
                 (100. *. float bl.lane /. float bl.lanes)
                 (100. /. float bl.lanes)
                 (esc (Code.to_string bl.code))
                 (kind_word bl.kind) bl.start bl.stop (esc bl.name)))
        tt.blocks;
      add "</div>")
    Slot.days;
  add "\n</div>\n<div class=\"foot\"><div class=\"legend\">";
  List.iter
    (fun k -> add (Printf.sprintf "<span><i class=\"%s\"></i>%s</span>" (kind_class k) (kind_word k)))
    [ Slot.Lecture; Exercises; Lab ];
  add "</div>\n<div class=\"courses\">\n";
  List.iter
    (fun (c : Timetable.course) ->
      add
        (Printf.sprintf
           "<div class=\"course%s\"><span class=\"code\">%s</span><span class=\"name\">%s%s</span><span class=\"n\">%d</span></div>\n"
           (if c.timed then "" else " untimed")
           (esc (Code.to_string c.c_code))
           (esc c.c_name)
           (if c.timed then "" else " (no timetable)")
           c.c_ects))
    tt.courses;
  add "</div></div>\n";
  add "</body></html>\n";
  Buffer.contents b
