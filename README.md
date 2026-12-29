# course_planning

Plan an EPFL degree: choose the courses you want, see in which semester each one lands, check the study-plan rules, and see every semester's week.

```sh
opam install . --deps-only     # dune, notty-community, parsexp, sexplib0
dune exec tui                  # the editor
dune exec report -- rules      # text views: overview, sem, s27, rules, check, prereqs, candidates, all
dune test                      # loader contracts and projection properties
```

## Data, not code

Everything the program knows lives in `data/` (or `$COURSE_PLANNING_DATA`):

| file | what | written by |
|---|---|---|
| `config.sexp` | your profile (first semester, master start, load cap) and the study plans to fetch | you |
| `catalog.sexp` | every course of those plans: name, ECTS, seasons, biennial years, prerequisites, weekly slots | `tools/fetch_catalog.py` |
| `rules.sexp` | categories and the degree rules, as a small language (`ects`, `distinct`, `at-least`, `all`/`any`/`not`) | you |
| `plan.sexp` | sample choices, local courses, extra prerequisites | you |
| `data/local/` | gitignored personal overlay (`plan.sexp`, `config.sexp`, `edits.sexp`, `layout.sexp`) | you / the tui (`s`) |
| `edits.sexp` | changes made in the tui, replayed on top of `plan.sexp` | the tui (`s`) |
| `layout.sexp` | screen layouts: trees of rows and columns of widgets | the tui (`s`) or you |

Every file is checked on load. Errors point at `file:line:col`. An unknown field, an unknown course code, a category that doesn't exist or a cycle in your own prerequisites stops the program. A cycle in the course book only gives a warning.

To use it for another degree, list your plans in `config.sexp`, run `python3 tools/fetch_catalog.py`, then write your own `rules.sexp` and `plan.sexp`.

## Keys

Press `F1` (or `?`) at any time inside the TUI for the full command help overlay.

`↑↓` course · `Space` cycle in → maybe → out · `←→` slide a course to another semester (this pins it) · `a` unpin · `I / M / X` bulk in / maybe / out visible · `G` enter/clear grade · `C` switch where course counts (incl. `hors-plan`) · `E` equivalences & transfers · `S` choose BA / MA / Minor section · `T` timeline & semester merges · `N` toggle marquee course names / codes · `g` group by block / season / semester · `b` cycle block filter · `1 2 3 + -` rate · `0` unrate · `o` course page · `/` filter · `c` focus editable constraints list · `w` next layout (`planner` / `weeks` / `constraints`) · `Tab` focus a widget · `[ ]` move it · `< >` resize it · `f` flip its split · `s` save · `u` undo · `q` quit · `F1` / `?` help

## Filtering the catalogue

Press `/` and type a course code, part of a name, or an expression. For example,
to see bachelor courses with a CS code, enter

```scheme
(all (level BA) (department CS))
```

The catalogue previews matches as you type. **Tab** completes the word at
the cursor. It expands a shared prefix first, then cycles through matches.
**Shift-Tab** cycles backwards. Try typing `(dep`, pressing **Tab**, then typing
`CS)`. Suggestions include departments, course names and codes from the catalogue.
**F1** shows the available filters
and the category and group names from your rules. **Enter** applies the filter.
Press **/** again to edit it, **← →** to move within it, or **Ctrl-U** to empty
the input. **Esc** cancels an edit. Outside the editor, **Esc** clears the filter.
Filtering leaves the plan, calendar and degree totals alone.

Combine predicates with `(all ...)`, `(any ...)` and `(not ...)`, just as in
`rules.sexp`. Quote text that contains spaces.

| Expression | Matches |
|---|---|
| `(level BA)`, `(level MA)` | Assigned category level, also written `bachelor` or `master` |
| `(department CS)` | Codes starting with `CS-` |
| `(block a)`, `(core cg)`, `(is option)`, `(group core)`, `compulsory` | Bachelor block, Master core area, other category ID, category group, or compulsory flag |
| `(listed minor)` | Study plan listing the course, one of `bachelor`, `master`, `minor` |
| `(search "machine learning")` | Substring of code or name, ignoring ASCII case. Use `(code CS-3)` or `(name data)` for one field |
| `(ects >= 4)` | Credits compared with `=`, `<`, `<=`, `>` or `>=` |
| `(season spring)` | Catalogue season, `autumn` or `spring` |
| `(status out)` | Current choice, one of `in`, `maybe`, `out`, `taken` |
| `in-master` | Placed in a master semester in the projected plan |
| `(section SC)`, `in-section` | Listed in section `SC`, or in your active BA/MA/Minor sections |
| `(day fri)`, `(slot lecture)`, `untimed` | Weekly day (`mon`..`fri`), slot kind (`lecture`/`exercises`/`lab`), or no timetable |
| `(start >= 9)`, `(end <= 18)` | Slot start/end hour comparisons (`=`, `<`, `<=`, `>`, `>=`) |
| `(sem < MA2)`, `(before BA6\|COM-300)`, `(after BA4\|CS-202)` | Scheduled semester compared to a semester tag or another course |
| `(implies A B)` | Logical implication `(any (not A) B)` |

For example, find unchosen courses worth at least four credits in either of two departments with
`(all (status out) (ects >= 4) (any (department CS) (department MATH)))`.

## Sections & study-plan blocks

Study plans in `data/config.sexp` carry explicit section IDs (e.g. `SC`, `IN`,
`NX`), and `tools/fetch_catalog.py` preserves every course's real EPFL study-plan
blocks in `data/catalog.sexp`. Press **S** in the TUI to switch your active
Bachelor, Master, or Minor section; every course's block assignment updates
automatically from `plan-map` rules in `data/rules.sexp`.

## Editable constraints list & solver

All constraints (`(max-load 42)`, `prereqs-met`, `offered`, `recommended-met`,
and any expression you add) live directly in the editable **constraints** pane
(on `planner`, and full-height alongside the course pin `inspector` in the
dedicated `constraints` layout via **w**). Press **c** (or **Tab**) to focus the
constraints list and edit any row in place: **n** to add a new constraint (e.g.
`(start >= 9)`, `(not (day fri))`, `(implies (block c) (before MA2))`,
`(max-load 36)`), **e** / **Enter** to edit, **Space** to toggle on/off, **t**
to toggle hard/soft, **d** to delete, or **f** to filter the catalogue to
violating courses. Constraints and section selections are saved in `edits.sexp`
on **s**.

For example, `37+8=45/42 → 39/42  NX-422 MA2→MA4` means the proposed pin
would put 45 credits in a 42-credit semester. The scheduler moves NX-422 to
MA4, leaving 39 credits. A red final total means the cap is still exceeded.
Pins take priority and the scheduler may exceed the cap if no eligible term fits.
The preview leaves your plan untouched.

## Code layout

- `engine/domain` defines course and calendar types. `engine/planning` projects and checks the plan. `engine/requirements` evaluates predicates and degree rules.
- `store/sexp` reads positioned expressions. `store/formats` decodes the data formats and the shared filter grammar. `store/load.ml` joins the data.
- `tui/editor` owns state transitions, layout operations, and the unified keymap. `tui/ui` provides semantic theming (`Theme`), layout combinators (`Canvas`), per-frame snapshots (`Frame`), canonical domain rendering (`Paint`), and shared modal chrome (`Popup`). `tui/filter` handles tokenization, completion, and the filter overlay. `tui/widgets` contains the individual views, overlays, and status bar.
