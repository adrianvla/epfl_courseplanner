; screen layouts: w cycles through them; Tab moves focus, Shift-arrows swap, < > resize
; (layout NAME TREE)   TREE: a widget, or (row|column (weight N TREE) (fixed N TREE) ...)
; widgets: catalogue projection calendar rules detail weeks

(layout planner
 (column
  (weight 1 (row
   (weight 6 catalogue)
   (weight 5 (column
    (weight 5 projection)
    (weight 3 calendar)
    (weight 3 rules)))))
  (fixed 4 detail)))

(layout weeks
 (column
  (weight 1 weeks)
  (fixed 4 detail)))
