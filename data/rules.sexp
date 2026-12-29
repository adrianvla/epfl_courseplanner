;; Degree requirements as data: the categories a course can count as, and the rules
;; that measure the plan. This file encodes an accelerated SC bachelor followed by the
;; CS master with the Neuro-X minor; another student writes their own.
;;
;; (category (id ID) (level bachelor|master) [(group G)] [(compulsory)]
;;           [(one-per-semester)] [(not-before BA5)])
;;   compulsory: claims semester space first when the plan is projected
;; (defaults (bachelor CAT) (master CAT) (minor CAT)): what an unlisted course counts as,
;;   by the kind of study plan it comes from
;; (rule (section S) (what "name") (at-least N)|(at-most N) (ects FILTER)|(distinct FILTER))
;;   FILTER: (is CAT) (group G) (level L) in-master (all F...) (any F...) (not F)

;; bachelor
(category (id block-a) (level bachelor) (compulsory))
(category (id block-b) (level bachelor) (compulsory))
(category (id block-c) (level bachelor) (compulsory) (not-before BA5))
(category (id option) (level bachelor))
(category (id project) (level bachelor) (compulsory) (not-before BA5))
(category (id shs) (level bachelor) (compulsory) (one-per-semester))

;; master
(category (id core-cais) (level master) (group core) (compulsory))
(category (id core-cg) (level master) (group core) (compulsory))
(category (id core-theory) (level master) (group core) (compulsory))
(category (id core-plfm) (level master) (group core) (compulsory))
(category (id core-dc) (level master) (group core) (compulsory))
(category (id minor) (level master))
(category (id ma-option) (level master))
(category (id research) (level master) (compulsory))
(category (id shs-ma) (level master) (compulsory) (one-per-semester))
(category (id thesis) (level master) (compulsory))

(defaults (bachelor option) (master ma-option) (minor minor))

(rule (section Bachelor) (what "Block A") (at-least 22) (ects (is block-a)))
(rule (section Bachelor) (what "Block B") (at-least 24) (ects (is block-b)))
(rule (section Bachelor) (what "Block C") (at-least 22) (ects (is block-c)))
(rule (section Bachelor) (what "Options") (at-least 36) (ects (is option)))
(rule (section Bachelor) (what "Project") (at-least 8) (ects (is project)))
(rule (section Bachelor) (what "SHS") (at-least 8) (ects (is shs)))
(rule (section Bachelor) (what "Missing at entry") (at-most 10)
      (ects (all (level bachelor) in-master)))

(rule (section Master) (what "Core") (at-least 32) (ects (group core)))
(rule (section Master) (what "Core areas") (at-least 4) (distinct (group core)))
(rule (section Master) (what "Minor") (at-least 30) (ects (is minor)))
(rule (section Master) (what "Minor + options") (at-least 40) (ects (any (is minor) (is ma-option))))
(rule (section Master) (what "Research") (at-least 12) (ects (is research)))
(rule (section Master) (what "SHS") (at-least 6) (ects (is shs-ma)))
(rule (section Master) (what "Thesis") (at-least 30) (ects (is thesis)))
(rule (section Master) (what "Total") (at-least 120) (ects (level master)))
