; screen layouts: w cycles through them; Tab moves focus, [ ] move a widget, < > resize, f flips its split

(layout planner
 (column
  (weight 1 (row
   (weight 1 catalogue)
   (weight 1 (column
    (weight 5 projection)
    (weight 3 calendar)
    (weight 3 constraints)
    (weight 3 rules)))))
  (fixed 4 detail)))

(layout weeks
 (column
  (weight 1 weeks)
  (fixed 4 detail)))

(layout constraints
 (column
  (weight 1 (row
   (weight 5 constraints)
   (weight 5 inspector)))
  (fixed 4 detail)))
