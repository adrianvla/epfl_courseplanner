#!/usr/bin/env python3
"""Build data/catalog.sexp from EPFL's course book.

Reads the study plans listed in data/config.sexp:
    (bachelor|master|minor SECTION "URL")
Records for every course which study plan(s) and EPFL block/group list it,
then reads each course page: name, ECTS, seasons, "cours biennal", required
and recommended prerequisites, the reference week, the summary and content,
the exam form, and the assessment method (raw text plus its weighted parts).

    python3 tools/fetch_catalog.py            # from the project folder
"""
import hashlib, html, os, re, sys, time, urllib.request

BOOK = "https://edu.epfl.ch/coursebook/fr/"
DAYS = {"Lundi": "mon", "Mardi": "tue", "Mercredi": "wed", "Jeudi": "thu", "Vendredi": "fri"}
KINDS = {"cours": "lecture", "exercice, tp": "exercises", "projet, labo, autre": "lab"}
CODE = r"[A-Z]{2,7}-\d{3}[a-z]?"

CACHE = os.path.join(os.path.expanduser("~"), ".cache", "course_planning")

def get(url, tries=3):
    """Fetch a page, cached on disk for a day, so an interrupted run resumes quickly."""
    os.makedirs(CACHE, exist_ok=True)
    path = os.path.join(CACHE, hashlib.sha1(url.encode()).hexdigest())
    if os.path.exists(path) and time.time() - os.path.getmtime(path) < 86400:
        return open(path, encoding="utf8").read()
    page = fetch(url, tries)
    open(path, "w", encoding="utf8").write(page)
    return page

def fetch(url, tries):
    for i in range(tries):
        try:
            with urllib.request.urlopen(url, timeout=30) as r:
                return r.read().decode("utf8", "replace")
        except Exception as e:
            if i == tries - 1 or "404" in str(e):
                raise
            time.sleep(2)

def q(s):  # an s-expression string
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'

def text_of(page):
    t = html.unescape(re.sub(r"<[^>]+>", "\n", page)).replace("\xa0", " ")
    return re.sub(r"\n\s*\n+", "\n", t)

def code_of_slug(slug):  # ...-MATH-203-D -> MATH-203d
    m = re.search(r"([A-Z]{2,7}-\d{3})(?:-([A-Z]))?$", slug)
    return m.group(1) + (m.group(2) or "").lower()

def codes_in(line):
    """Course codes in free text, as written by teachers: COM-202, MATH 111,
    MATH 101, 106, 203(d), MICRO310a/b. Returns them normalised."""
    out, prefix = [], None
    for m in re.finditer(r"([A-Z]{2,7})?[\s-]?(\d{3})(?:\((\w)\)|([a-z](?:/[a-z])?))?", line):
        p, num, paren, suffix = m.groups()
        if p: prefix = p
        if not prefix: continue
        variants = (paren or suffix or "").split("/")
        out += [f"{prefix}-{num}{v}" for v in variants]
    return list(dict.fromkeys(out))

def section(t, starts, ends):
    """The lines between a heading in [starts] and the next heading in [ends]."""
    for s in starts:
        i = t.find("\n" + s + "\n")
        if i >= 0:
            rest = t[i + len(s) + 1:]  # keep the newline, so an empty section ends at once
            j = min([rest.find("\n" + e + "\n") for e in ends if rest.find("\n" + e + "\n") >= 0] + [len(rest)])
            return rest[:j].split("\n")
    return []

def study_plan_courses(page):
    """Return [(code, slug, block_heading)] in order from an EPFL study plan page."""
    tokens = re.findall(
        r"<h[234][^>]*>(.*?)</h[234]>|coursebook/([a-z0-9-]+-[A-Z]{2,7}-\d{3}(?:-[A-Z])?)\"",
        page, re.S)
    cur, out = "Other", []
    for heading, slug in tokens:
        if heading:
            cur = re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", heading))).strip()
        elif slug:
            out.append((code_of_slug(slug), slug, cur))
    return out

HEADINGS = ["Required courses", "Cours prérequis obligatoires", "Recommended courses",
            "Cours prérequis indicatifs", "Important concepts to start the course",
            "Concepts importants à maîtriser", "Learning Outcomes", "Acquis de formation", "Résumé",
            "Summary", "Transversal skills", "Compétences transversales", "Teaching methods",
            "Méthode d'enseignement", "Assessment methods", "Méthode d'évaluation", "Resources",
            "Ressources", "In the programs", "Dans les plans d'études", "Reference week",
            "Semaine de référence", "Content", "Contenu", "Keywords", "Mots-clés", "Supervision",
            "Encadrement", "Bibliography", "Bibliographie", "Notes/Handbook", "Polycopiés",
            "Moodle Link", "Lien Moodle", "Videos", "Vidéos", "Prerequisite for", "Préparation pour",
            "Learning Prerequisites", "Prérequis", "Expected student activities",
            "Activités attendues de la part de l'étudiant", "Office hours", "Assistant.e.s", "Forum",
            "Dans les plans d'études", "In the programs"]

def prose(lines):
    """Section lines as one paragraph per line, without the page's buttons."""
    keep = [l.strip() for l in lines if l.strip() and l.strip() not in ("Show more", "Afficher plus", "Voir plus", "Show less", "Lire la suite", "Read more")]
    # the page breaks lines inside sentences (links, inline tags): rejoin those
    out = []
    for l in keep:
        # only a long line was wrapped by the page; short ones are list items ("final exam")
        if out and len(out[-1]) >= 50 and not re.search(r"[.:;!?)]$", out[-1]) and re.match(r"[a-zà-ÿ(,]", l):
            out[-1] += " " + l
        else:
            out.append(l)
    return "\n".join(out)

# ── assessment: exam form + weighted parts, extracted from the free text ──
# the first kind whose pattern matches a fragment names it, so specific kinds come first
KINDS_RE = [
    ("essay", r"essay|writing assignment|written assignment|report|paper|dissertation|rapport|mémoire|rédaction|literature review"),
    ("midterm", r"mid-?term|mi-semestre|intermédiaire"),
    ("presentation", r"presentation|présentation|exposé|poster"),
    ("oral", r"\boral"),
    ("project", r"project|projet"),
    ("final", r"final|exam|examen|écrit|session"),
    ("lab", r"\blabs?\b|laborato|\btps?\b|travaux pratiques|practical"),
    ("homework", r"homework|assignment|exercise|exercice|problem set|\bséries?\b|devoir"),
    ("quiz", r"quiz"),
    ("participation", r"participation|attendance|présence"),
]
PERCENT = r"(\d{1,3})\s*(?:%|percent|pour ?cent)"

def kind_of(fragment):
    f = fragment.lower()
    return next((k for k, rx in KINDS_RE if re.search(rx, f)), None)

def exam_form(t):
    m = re.search(r"Forme de l'examen:\s*\n?\s*(Ecrit|Écrit|Oral|Pendant le semestre)\s*(?:\(session d'(hiver|été)\))?", t)
    if not m: return None
    form = {"Ecrit": "written", "Écrit": "written", "Oral": "oral", "Pendant le semestre": "semester"}[m.group(1)]
    session = {"hiver": "winter", "été": "summer"}.get(m.group(2) or "")
    return (form, session)

def parts_of(text, exam):
    """[(kind, weight or None)] from free text such as
    'two writing assignments (50%), midterm exam (25%), final exam (25%)'."""
    frags = []
    for frag in re.split(r"[;\n]|,(?![^()]*\))|\s\+\s", text):
        # "intermediate (50%) and final (50%)" is two parts
        many = len(re.findall(PERCENT, frag, re.I)) > 1
        frags += re.split(r"\s(?:and|et|&)\s", frag) if many else [frag]
    weighted, mentioned, total = [], [], 0
    for frag in frags:
        k = kind_of(frag)
        ws = [int(w) for w in re.findall(PERCENT, frag, re.I) if int(w) <= 100]
        if ws:
            # texts often restate the split ("Rendu final (50%): travail écrit"):
            # once the parts reach 100%, the rest is commentary
            if total + sum(ws) > 100: continue
            weighted.append((k or "other", sum(ws))); total += sum(ws)
        else:  # no weight: every kind named in it, e.g. "rapport écrit et présentation orale"
            for sub in re.split(r"\s(?:and|et|&)\s", frag):
                if kind_of(sub): mentioned.append(kind_of(sub))
    merged = {}
    for k, w in weighted: merged[k] = merged.get(k, 0) + w
    parts = list(merged.items())
    if total < 100:
        parts += [(k, None) for k in dict.fromkeys(mentioned) if k not in merged]
    if not weighted and exam and exam[0] in ("written", "oral"):
        # "Written exam" in the session and nothing else graded: the exam is the grade
        rest = [k for k in dict.fromkeys(mentioned) if k not in ("final", "oral")]
        if not rest:
            return [("oral" if exam[0] == "oral" else "final", 100)]
    return parts

def prereqs(t, starts):
    """Each line is one requirement; codes on the same line separated by 'ou'/'or' are alternatives."""
    groups = []
    for line in section(t, starts, HEADINGS):
        if not line.strip(): continue
        alts = codes_in(line)
        if not alts: continue
        if re.search(r"\b(ou|or)\b", line):
            groups.append(alts)
        else:
            groups += [[c] for c in alts]
    return groups

def main():
    config = open("data/config.sexp").read()
    plans = re.findall(r'\((bachelor|master|minor)\s+([A-Za-z0-9_-]+)\s+(?:"[^"]*"\s+)?"(https?://[^"]+)"', config)
    levels, memberships, slugs = {}, {}, {}
    for level, sec, url in plans:
        prefix = "Proped " if "/propedeutique/" in url else ""
        for code, slug, block in study_plan_courses(get(url)):
            slugs.setdefault(code, slug)
            levels.setdefault(code, [])
            if level not in levels[code]: levels[code].append(level)
            entry = (level, sec, prefix + block)
            memberships.setdefault(code, [])
            if entry not in memberships[code]: memberships[code].append(entry)
        print(f"{len(slugs)} courses after {level} {sec} ({url})", file=sys.stderr)

    out = [";; generated by tools/fetch_catalog.py from EPFL's course book; don't edit by hand",
           ";; rerun the script when EPFL publishes a new year", ""]
    failed = []
    for n, (code, slug) in enumerate(sorted(slugs.items())):
        try:
            page = get(BOOK + slug)
        except Exception as e:
            failed.append(code); continue
        t = text_of(page)
        title = re.search(r"<title>(.*?) - [A-Z]{2,7}-\d{3}", page)  # "Name - CODE - EPFL"
        name = html.unescape(title.group(1)).strip() if title else slug.rsplit("-", 2)[0].replace("-", " ")
        ects_m = re.search(r"(\d+)\s*crédits?|coefficient\s+(\d+)", t, re.I)
        ects_val = (ects_m.group(1) or ects_m.group(2)) if ects_m else "0"
        seasons = sorted({"autumn" if s == "Automne" else "spring" for s in re.findall(r"Semestre:\s*\n?\s*(Automne|Printemps)", t)})
        year = re.search(r"(20\d\d)-(20\d\d)", t)
        sr = re.search(r'coursebook-week-caption sr-only">(.*?)</div>', page, re.S)
        slots = []
        for p in re.findall(r"<p>(.*?)</p>", sr.group(1) if sr else "", re.S):
            s = html.unescape(re.sub(r"<[^>]+>", " ", p)).replace("\xa0", " ")
            m = re.match(r"\s*(\w+), (\d+)h\s*-\s*(\d+)h:\s*(cours|exercice, tp|projet, labo, autre)", s, re.I)
            if m and m.group(1) in DAYS:
                slots.append(f"({DAYS[m.group(1)]} {m.group(2)} {m.group(3)} {KINDS[m.group(4).lower()]})")
        req = prereqs(t, ["Required courses", "Cours prérequis obligatoires"])
        rec = prereqs(t, ["Recommended courses", "Cours prérequis indicatifs"])
        drop_self = lambda gs: [g for g in ([c for c in g if c != code] for g in gs) if g]
        dedup = lambda gs: [list(g) for g in dict.fromkeys(tuple(g) for g in gs)]
        req, rec = dedup(drop_self(req)), dedup(drop_self(rec))
        lines = [f"(course (code {code}) (name {q(name)}) (ects {ects_val})",
                 f"  (levels {' '.join(levels[code])}) (seasons {' '.join(seasons)})"]
        if memberships.get(code):
            ps = " ".join(f"({lvl} {sec} {q(blk)})" for lvl, sec, blk in memberships[code])
            lines.append(f"  (plans {ps})")
        not_given = re.search(r"(?:Pas donné|Not given) en (20\d\d)-\d\d", t)
        if not_given:
            lines.append(f"  (not-given-in {not_given.group(1)})")
        if re.search(r"biennal|biennial", t, re.I):
            lines.append(f"  (biennial (given-in {year.group(1)}) )" if slots and year else
                         f"  (biennial (not-given-in {year.group(1)}))" if year else "  (biennial)")
        if req: lines.append("  (requires " + " ".join("(" + " ".join(g) + ")" for g in req) + ")")
        if rec: lines.append("  (recommends " + " ".join("(" + " ".join(g) + ")" for g in rec) + ")")
        if slots: lines.append("  (slots " + " ".join(slots) + ")")
        exam = exam_form(t)
        assess = prose(section(t, ["Assessment methods", "Méthode d'évaluation"], HEADINGS))
        if exam:
            lines.append(f"  (exam {exam[0]}{' ' + exam[1] if exam[1] else ''})")
        parts = parts_of(assess, exam)
        if parts:
            lines.append("  (assessment " + " ".join(f"({k} {w})" if w is not None else f"({k})" for k, w in parts) + ")")
        if assess: lines.append(f"  (assessment-text {q(assess)})")
        summary = prose(section(t, ["Summary", "Résumé"], HEADINGS))
        content = prose(section(t, ["Content", "Contenu"], HEADINGS))
        if summary: lines.append(f"  (summary {q(summary)})")
        if content: lines.append(f"  (content {q(content)})")
        lines[-1] += f"\n  (page {slug}))"
        out.append("\n".join(lines))
        if n % 25 == 0: print(f"{n}/{len(slugs)} {code}", file=sys.stderr)
    open("data/catalog.sexp", "w").write("\n".join(out) + "\n")
    print(f"wrote data/catalog.sexp: {len(slugs) - len(failed)} courses; failed: {' '.join(failed) or 'none'}", file=sys.stderr)

if __name__ == "__main__":
    main()
