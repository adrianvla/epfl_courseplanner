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

`↑↓` course · `Space` cycle in → maybe → out · `←→` slide a course to another semester (this pins it) · `a` unpin · `1 2 3 + -` rate · `0` unrate · `o` course page · `/` search ·
`Tab` focus a widget · `[ ]` move it · `< >` resize it · `f` flip its split · `w` next layout · `s` save · `u` undo · `q` quit
