; Configuration: your timeline, active degree sections, and which study plans the
; catalogue is built from. Semesters are written A26 (autumn 2026), S27 (spring 2027).
(profile
 (bachelor-start A25)   ; BA1
 (master-start A28)     ; MA1 (standard entry after BA6; adjustable in tui with S)
 (now A26)              ; current semester: earlier ones are history
 (horizon S30)          ; last semester to plan (MA4)
 (max-load 42)          ; default ECTS cap for future semesters (editable in constraints)
 (bachelor-section SC)  ; active bachelor section (switchable in tui with S)
 (master-section IN)    ; active master section
 (minor-section NX))    ; active minor (or none)

; study plans the course catalogue is fetched from (tools/fetch_catalog.py)
; format: (bachelor|master|minor SECTION "Display Name" "URL" [shared])
(study-plans
 (bachelor SC "Communication Systems" "https://edu.epfl.ch/studyplan/fr/propedeutique/systemes-de-communication/")
 (bachelor SC "Communication Systems" "https://edu.epfl.ch/studyplan/fr/bachelor/systemes-de-communication/")
 (bachelor IN "Computer Science" "https://edu.epfl.ch/studyplan/fr/propedeutique/informatique/")
 (bachelor IN "Computer Science" "https://edu.epfl.ch/studyplan/fr/bachelor/informatique/")
 (bachelor SHS "SHS" "https://edu.epfl.ch/studyplan/fr/bachelor/programme-sciences-humaines-et-sociales/" shared)
 (master IN "Computer Science" "https://edu.epfl.ch/studyplan/fr/master/informatique/")
 (master SC "Communication Systems" "https://edu.epfl.ch/studyplan/fr/master/systemes-de-communication-master/")
 (master NX "Neuro-X" "https://edu.epfl.ch/studyplan/fr/master/neuro-x/")
 (minor NX "Neuro-X" "https://edu.epfl.ch/studyplan/fr/mineur/mineur-en-neuro-x/"))
