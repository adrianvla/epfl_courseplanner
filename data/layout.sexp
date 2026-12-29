; screen layouts: w cycles through them; Tab moves focus, Shift-arrows swap, < > resize
; (layout NAME TREE)   TREE: a widget, or (row|column (weight N TREE) (fixed N TREE) ...)
; widgets: catalogue projection rules detail weeks

(layout planner
 (column
  (weight 1 (row
   (weight 5 catalogue)
   (weight 4 (column
    (weight 3 projection)
    (weight 2 rules)))))
  (fixed 4 detail)))

(layout weeks
 (column
  (weight 1 weeks)
  (fixed 4 detail)))
