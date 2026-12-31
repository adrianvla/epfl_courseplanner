# course_planning

EPFL degree & timetable planner in OCaml + Notty.

```sh
opam install . --deps-only   # dune, notty-community, parsexp, sexplib0
dune exec tui                # interactive TUI
dune exec report -- [sem | constraints | prereqs | check | candidates | all | s27]
dune test                    # loader, placement, filter, completion, UI suites
```

## Data (`data/` + gitignored `data/local/`)

All degree knowledge is data, checked with `file:line:col` errors on load:

| File | Contents |
|---|---|
| `data/config.sexp` | Timeline (`bachelor-start`, `master-start`, `now`, `horizon`, `max-load`) and EPFL study-plan URLs |
| `data/catalog.sexp` | Scraped courses: ECTS, seasons, biennial years, prerequisites, weekly slots (`python3 tools/fetch_catalog.py`) |
| `data/rules.sexp` | Hierarchical categories (`ba/proped/*`, `ba/block/*`, `ma/core/*`, `hors-plan`), `plan-map`, wildcard degree rules |
| `data/plan.sexp` | Sample plan: choices (`want`, `maybe`, `out`, `want-at`, `took`), grades, equivalences, local courses |
| `data/layout.sexp` | Saved pane layouts (`planner`, `weeks`, `week`, `constraints`) |
| `data/local/` | Gitignored personal overlay (`plan.sexp`, `config.sexp`, `edits.sexp`, `layout.sexp`), loaded automatically when present; printed timetables go to `data/local/print/` |

Set `COURSE_PLANNING_DATA=/path/to/dir` to load a different data folder.

## TUI Keys (`F1` / `?` for live help)

| Context | Keys | Action |
|---|---|---|
| Course | `↑↓` / `j k` · `Space` · `←→` / `h l` · `a` | Select · cycle `in → maybe → out` (or retake failed) · slide/pin semester · unpin |
| Course | `G` · `C` · `n` · `1-3`/`+`/`-`/`0` · `i` · `o` | Enter/clear grade (1.0–6.0) · switch where it counts (incl. `hors-plan`) · your notes (several lines) · rate · preview grading & summary · open EPFL page |
| Bulk & View | `I` / `M` / `X` · `g` · `b` · `/` · `Esc` · `N` | Bulk in/maybe/out visible · group (block/season/sem) · quick block filter · filter expression · clear · marquee names/codes |
| Degree | `S` · `T` · `E` | Switch BA/MA/Minor sections · edit BA/MA timeline & merge semesters · equivalences & transfers (forwarded GPA; `e` edits the selected one) |
| Constraints | `c` · `n` / `e` / `d` · `Space` · `t` · `f` | Focus constraints list · add/edit/delete rule · enable/disable · hard/soft · filter violating courses |
| Week pane | `←→` · `a` · `p` · `P` | Other semester · follow the selection · clean view (only what counts, no marks) · print it |
| Layout & Session | `w` · `Tab` · `[ ]` · `< >` · `f` · `s` · `u` · `q` | Switch layout · focus pane · swap · resize · flip split · save · undo · quit |

## Filter & Constraint DSL

Shared infix language across `/` filtering, `rules.sexp`, and the `c` constraints pane (with `Tab` completion and `F1` syntax help).

**Operators:** `and`, `or`, `not`, `->` (`implies`), parentheses.
**Typed literals:** time `10h` (`13:00`), credits `6cr` (`32ects`), grade `4.0`, count `4`, stage/sem `MA1`/`S27`.

| Predicate | Examples |
|---|---|
| Category / level | `ba/block/*`, `ma/core/*`, `cat ba/option`, `hors-plan`, `BA`, `MA`, `compulsory`, `compensated` |
| Course metadata | `dept CS`, `section SC`, `in-section`, `listed minor`, `ects >= 6cr`, `autumn`, `spring`, `search "machine"` |
| Status & grades | `in`, `maybe`, `out`, `taken`, `graded`, `grade >= 4.0` |
| Grading (course book) | `exam written`, `exam oral`, `exam semester`, `share final >= 80%`, `share essay > 0%`, `share project <= 50%` |
| Timetable & order | `mon`..`fri`, `lecture`, `exercises`, `lab`, `untimed`, `start >= 10h`, `end <= 18h`, `sem >= MA1`, `before MA1`, `after COM-202` |

**Constraint forms (`n` / `e` in constraints pane & `data/rules.sexp`):**

```text
max-load 42cr
no-clash
no-clash (lecture or lab)
no-clash (not taken)
prefer lecture > lab > exercises
exercises or start >= 10h
not fri
ba/block/c -> before MA1
ects (*) >= target
ects (BA and sem >= MA1) <= 10cr
not (share essay > 0%)
not (share final > 80%)
avg (ba/block/*) >= 4.0
distinct (ma/core/*) >= 4
```

## Grading data

`tools/fetch_catalog.py` reads each course page's exam form and assessment method. The exam form becomes `(exam written winter)`; the free text is kept as `(assessment-text ...)`, and the weighted parts extracted from it become `(assessment (essay 50) (midterm 25) (final 25))`. A part whose weight the page doesn't state is written without a number, `(project)`. Part kinds: final, midterm, oral, essay, project, presentation, lab, homework, quiz, participation, other.

`share KIND OP N%` is false when the share is unknown. So write constraints negatively, as `not (share essay > 0%)`: unknown courses pass instead of being flagged. Press `i` on a course to see its grading, the raw text it came from, and its summary.

## Notes

`n` opens your notes on the selected course: free text, as many lines as you like (`Enter` starts a line, `Esc` keeps what you wrote, `u` undoes it, an empty note is removed). They are stored as `(note CODE "...")` in `edits.sexp`, show in full at the top of the preview (`i`, where `n` edits them too), and as their first line with `?` in the detail pane and `report check`.

## Printing a semester

In the `week` layout, `p` switches to the clean view: only the courses that count (no maybes), no clash or rule marks. `P` writes that semester as a printable A4 landscape page to `data/local/print/BA4-S27.html` and opens it; print it from the browser. Overlapping meetings sit side by side. The same page from the command line: `dune exec report -- print s27 > ba4.html`.

## Editing a value

Every editor opens on what is there: equivalences (`E`, then `e`), grades (`G`), notes (`n`), constraints (`e`) and the filter (`/`). Each kind of value has a line codec (`tui/editor/line_codec.ml`): `render` and `parse` are inverses, checked in `test/ui_test.ml`, and `Line_codec.place` decides whether the parsed value is new or replaces the one you opened.

## Architecture

Pure functional pipeline (`data -> model -> projections`):

```text
data/*.sexp (+ data/local/)
  -> Store (Decode / Formats / Load)
  -> Engine.Domain   (Sem, Slot, Category, Grade, Course, Prereq, Profile, Dag)
  -> Engine.Planning (Edit.replay -> World.project -> Schedule -> Check -> Health -> Week, Timetable)
  -> Engine.Reqs     (Filter.Make_eval -> Rules -> Equiv -> Plan_constraint)
  -> TUI             (App -> Frame -> Paint -> Widgets / Overlays -> View)
```
