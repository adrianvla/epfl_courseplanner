; Configuration: your timeline, the planner's limits, and which study plans the
; catalogue is built from. Semesters are written A26 (autumn 2026), S27 (spring 2027).
(profile
 (bachelor-start A25)   ; your BA1
 (master-start S28)     ; the semester you enter the master (BA6 = MA1 for you)
 (now A26)              ; the current semester: earlier ones are history
 (horizon A29)          ; the last semester to plan
 (max-load 42))         ; the most ECTS the projection puts in one semester

; study plans the course catalogue is fetched from (tools/fetch_catalog.py)
(study-plans
 (bachelor "https://edu.epfl.ch/studyplan/fr/bachelor/systemes-de-communication/")
 (bachelor "https://edu.epfl.ch/studyplan/fr/bachelor/informatique/")
 (bachelor "https://edu.epfl.ch/studyplan/fr/bachelor/programme-sciences-humaines-et-sociales/")
 (master "https://edu.epfl.ch/studyplan/fr/master/informatique/")
 (master "https://edu.epfl.ch/studyplan/fr/master/systemes-de-communication-master/")
 (master "https://edu.epfl.ch/studyplan/fr/master/neuro-x/")
 (minor "https://edu.epfl.ch/studyplan/fr/mineur/mineur-en-neuro-x/"))
