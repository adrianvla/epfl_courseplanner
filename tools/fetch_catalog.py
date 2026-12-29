#!/usr/bin/env python3
"""Build data/catalog.sexp from EPFL's course book.

Reads the study plans listed in data/config.sexp:
    (bachelor|master|minor SECTION "URL")
Records for every course which study plan(s) and EPFL block/group list it,
then reads each course page: name, ECTS, seasons, "cours biennal", required
and recommended prerequisites, and the reference week.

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
            rest = t[i + len(s) + 2:]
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
            "Moodle Link", "Lien Moodle", "Videos", "Vidéos", "Prerequisite for", "Préparation pour"]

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
        lines[-1] += f"\n  (page {slug}))"
        out.append("\n".join(lines))
        if n % 25 == 0: print(f"{n}/{len(slugs)} {code}", file=sys.stderr)
    open("data/catalog.sexp", "w").write("\n".join(out) + "\n")
    print(f"wrote data/catalog.sexp: {len(slugs) - len(failed)} courses; failed: {' '.join(failed) or 'none'}", file=sys.stderr)

if __name__ == "__main__":
    main()
