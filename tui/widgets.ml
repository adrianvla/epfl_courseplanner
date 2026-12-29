(* ══ the registry: widget names -> drawing functions ══ *)
let all =
  [
    ("catalogue", Catalogue.catalogue);
    ("projection", Projection.projection);
    ("calendar", Weeks.overview);
    ("rules", Requirements.rules);
    ("detail", Detail.detail);
    ("weeks", Weeks.weeks);
  ]

let names = List.map fst all
