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
| `plan.sexp` | your choices, ratings, local courses, extra prerequisites, notes | you |
| `edits.sexp` | changes made in the tui, replayed on top of `plan.sexp` | the tui (`s`) |
| `layout.sexp` | screen layouts: trees of rows and columns of widgets | the tui (`s`) or you |

Every file is checked on load. Errors point at `file:line:col`. An unknown field, an unknown course code, a category that doesn't exist or a cycle in your own prerequisites stops the program. A cycle in the course book only gives a warning.

To use it for another degree, list your plans in `config.sexp`, run `python3 tools/fetch_catalog.py`, then write your own `rules.sexp` and `plan.sexp`.

## Keys

Press `F1` (or `?`) at any time inside the TUI for the full command help overlay.

`↑↓` course · `Space` cycle in → maybe → out · `←→` slide a course to another semester (this pins it) · `a` unpin · `1 2 3 + -` rate · `0` unrate · `o` course page · `/` filter · `c` solver & constraints · `w` next layout · `Tab` focus a widget · `[ ]` move it · `< >` resize it · `f` flip its split · `s` save · `u` undo · `q` quit · `F1` / `?` help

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
| `(is block-a)`, `(group core)`, `compulsory` | Category ID, category group or compulsory flag |
| `(listed minor)` | Study plan listing the course, one of `bachelor`, `master`, `minor` |
| `(search "machine learning")` | Substring of code or name, ignoring ASCII case. Use `(code CS-3)` or `(name data)` for one field |
| `(ects >= 4)` | Credits compared with `=`, `<`, `<=`, `>` or `>=` |
| `(season spring)` | Catalogue season, `autumn` or `spring` |
| `(status out)` | Current choice, one of `in`, `maybe`, `out`, `taken` |
| `in-master` | Placed in a master semester in the projected plan |

For example, find unchosen courses worth at least four credits in either of two departments with
`(all (status out) (ects >= 4) (any (department CS) (department MATH)))`.

## Solver & constraints

Press **c** to open the **Solver & Constraints** overlay for the selected course
(press **c** or **Esc** to close it). It lists the formal constraint formulas
for the selected course (offering, level/category start, prerequisites, credit
cap), simulates pinning the course into every future semester with plain-English
outcomes (`fits`, `shifts`, `over cap`, `invalid`, `blocked`), and shows the
global solver invariants across the whole plan. While it is open, you can still
move with **↑↓**, pin with **←→**, cycle with **Space**, or unpin with **a** to
inspect impacts live.

For example, `37+8=45/42 → 39/42  NX-422 MA2→MA4` means the proposed pin
would put 45 credits in a 42-credit semester. The scheduler moves NX-422 to
MA4, leaving 39 credits. A red final total means the cap is still exceeded.
Pins take priority and the scheduler may exceed the cap if no eligible term fits.
The preview leaves your plan untouched.

## Code layout

- `engine/domain` defines course and calendar types. `engine/planning` projects and checks the plan. `engine/requirements` evaluates predicates and degree rules.
- `store/sexp` reads positioned expressions. `store/formats` decodes the data formats and the shared filter grammar. `store/load.ml` joins the data.
- `tui/editor` owns state transitions, layout operations, and the unified keymap. `tui/ui` provides semantic theming (`Theme`), layout combinators (`Canvas`), per-frame snapshots (`Frame`), canonical domain rendering (`Paint`), and shared modal chrome (`Popup`). `tui/filter` handles tokenization, completion, and the filter overlay. `tui/widgets` contains the individual views, overlays, and status bar.
