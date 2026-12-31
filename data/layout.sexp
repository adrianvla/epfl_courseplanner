; screen layouts: w cycles through them; Tab moves focus, [ ] move a widget, < > resize, f flips its split

(layout planner
 (column
  (weight 1 (row
   (weight 5 catalogue)
   (weight 6 (column
    (weight 4 dag)
    (weight 6 calendar)
    (weight 6 constraints)))))
  (fixed 4 detail)))

(layout weeks
 (column
  (weight 1 weeks)
  (fixed 4 detail)))

(layout week
 (column
  (weight 1 week)
  (fixed 4 detail)))

(layout constraints
 (column
  (weight 1 (row
   (weight 5 constraints)
   (weight 5 inspector)))
  (fixed 4 detail)))
