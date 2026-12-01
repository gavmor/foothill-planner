#!/usr/bin/env python3
"""Regenerate the fictional student fixtures in this directory.

Not part of the cabal build and not run by the test suite: it exists so the
column-aligned `pdftotext -layout` audits, the web-copied audits, the PESC
transcripts and the expected plans cannot drift apart.  Every number printed in
an audit (unit totals, class counts, Area 1 GPA, units applied) is computed from
the same course model that writes the transcript, so `Ingest.Audit.reconcile`
has something true to check against.

Run from the repository root:

    python3 tabulate/test/fixtures/students/generate.py

It reads data/schedule-*.json to look up each course's units and prerequisite
text, and refuses to write anything if a fixture is internally inconsistent
(a witness plan over the unit cap, a prerequisite edge the schedule does not
state, a course planned in a quarter that does not offer it, and so on).

NO REAL STUDENT APPEARS IN ANY FILE THIS SCRIPT WRITES.  Names, student ids,
grades and dates are invented.
"""

import json
import os
import re
import sys
from fractions import Fraction

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, "..", "..", "..", ".."))
DATA = os.path.join(REPO, "data")

# ---------------------------------------------------------------------------
# The planning horizon, exactly as PlanReport.horizonTermsFor builds it:
# Winter, Spring, Fall from 2027, each standing in for a published snapshot.

SNAPSHOTS = [("Winter", "2027W"), ("Spring", "2027S"), ("Fall", "2025F")]


def horizon(n):
    out = []
    for i in range(n):
        season, snap = SNAPSHOTS[i % 3]
        out.append(("%s %d" % (season, 2027 + i // 3), snap))
    return out


HORIZON = horizon(8)

_schedules = {}


def schedule(snap):
    if snap not in _schedules:
        with open(os.path.join(DATA, "schedule-%s.json" % snap)) as fh:
            doc = json.load(fh)
        _schedules[snap] = {c["id"]: c for c in doc["courses"]}
    return _schedules[snap]


def offered(code, snap):
    return code in schedule(snap)


def sched_units(code):
    """Units the schedule prints for a course, as a Fraction. Raises if unlisted."""
    for _, snap in SNAPSHOTS:
        c = schedule(snap).get(code)
        if c is not None:
            txt = c.get("units", "")
            num = ""
            for ch in txt:
                if ch.isdigit() or (ch == "." and num):
                    num += ch
                elif num:
                    break
            if not num:
                raise SystemExit("no unit figure for %s: %r" % (code, txt))
            return Fraction(num)
    raise SystemExit("%s is in no schedule snapshot" % code)


def prereq_text(code):
    for _, snap in SNAPSHOTS:
        c = schedule(snap).get(code)
        if c is not None and c.get("prerequisite"):
            return c["prerequisite"]
    return ""


# ---------------------------------------------------------------------------
# Cal-GETC slots as Ingest.Audit reads them off a Foothill Degree Works audit.
# (id, label, group, count, distinct_subjects, audit course list, codes)
# `audit` is the prose the audit prints; `codes` is what the parser normalises
# it to, sorted and deduplicated the way Ingest.Audit.requirementSlots does.

GE = {
    "1A": dict(
        label="Area 1A: English Composition",
        group="writing",
        count=1,
        distinct=False,
        audit="4 to 5 Units and 1 Class in ENGL C1000 or C1000H or ESLL F026.",
        codes=["ENGL C1000", "ENGL C1000H", "ESLL 26"],
    ),
    "1B": dict(
        label="Area 1B: Critical Thinking-English Composition",
        group="writing",
        count=1,
        distinct=False,
        audit="4 to 5 Units in ENGL C1003 or C1003H or C1001 or C1001H or PHIL F001.",
        codes=["ENGL C1001", "ENGL C1001H", "ENGL C1003", "ENGL C1003H", "PHIL 1"],
    ),
    "2": dict(
        label="Area 2: Math Concepts & Quantitative Reasoning",
        group="math",
        count=1,
        distinct=False,
        audit="1 Class in C_S F018. or MATH F001A or F01AH or F048C or PSYC F007. or STAT C1000",
        codes=["C S 18", "MATH 1A", "MATH 1AH", "MATH 48C", "PSYC 7", "STAT C1000"],
    ),
    "3-arts": dict(
        label="Area 3: Arts",
        group="ge",
        count=1,
        distinct=False,
        audit="4 Units in ART F001. or F002A or DANC F010. or MDIA F001. or F001H",
        codes=["ART 1", "ART 2A", "DANC 10", "MDIA 1", "MDIA 1H"],
    ),
    "3-hum": dict(
        label="Area 3: Humanities",
        group="ge",
        count=1,
        distinct=False,
        audit="4 Units in ENGL F034C or HUMN F010. or PHIL F001. or F004.",
        codes=["ENGL 34C", "HUMN 10", "PHIL 1", "PHIL 4"],
    ),
    "4": dict(
        label="Area 4: Social & Behavioral Sciences (2 disciplines)",
        group="ge",
        count=2,
        distinct=True,
        audit="2 Classes in ANTH F002A or ECON F001A or POLS C1000 or PSYC C1000 or SOC F001.",
        codes=["ANTH 2A", "ECON 1A", "POLS C1000", "PSYC C1000", "SOC 1"],
    ),
    "5-phys": dict(
        label="Area 5: Physical Sciences",
        group="ge",
        count=1,
        distinct=False,
        audit="1 Class in ASTR F010A or CHEM F001A or GEOG F001. or PHYS F002A",
        codes=["ASTR 10A", "CHEM 1A", "GEOG 1", "PHYS 2A"],
    ),
    "5-bio": dict(
        label="Area 5: Biological Sciences",
        group="ge",
        count=1,
        distinct=False,
        audit="1 Class in ANTH F001. or BIOL F001A or F010. or F014.",
        codes=["ANTH 1", "BIOL 1A", "BIOL 10", "BIOL 14"],
    ),
    "5-lab": dict(
        label="Area 5: Science Laboratory",
        group="ge",
        count=1,
        distinct=False,
        audit="1 Class in ANTH F001L or BIOL F001A or CHEM F001A",
        codes=["ANTH 1L", "BIOL 1A", "CHEM 1A"],
    ),
    "6": dict(
        label="Area 6: Ethnic Studies",
        group="ge",
        count=1,
        distinct=False,
        audit="1 Class in ETHN F001. or F002. or F003. or F004. or F005.",
        codes=["ETHN 1", "ETHN 2", "ETHN 3", "ETHN 4", "ETHN 5"],
    ),
}

# The order the audit prints its GE blocks in.
GE_ORDER = ["1A", "1B", "2", "3-arts", "3-hum", "4", "5-phys", "5-bio", "5-lab", "6"]

# Which audit block each GE slot sits in, and how the block is headed.
AREA_BLOCKS = [
    ("AREA 1 - ENGLISH COMMUNICATION", 12, ["1A", "1B"]),
    ("AREA 2 - MATH CONCEPTS & QUANTITATIVE REASONING", 4, ["2"]),
    ("AREA 3 - ARTS & HUMANITIES", 8, ["3-arts", "3-hum"]),
    ("AREA 4 - SOCIAL & BEHAVIORAL SCIENCES", 8, ["4"]),
    ("AREA 5 - PHYSICAL & BIOLOGICAL SCIENCES", 9, ["5-phys", "5-bio", "5-lab"]),
    ("AREA 6 - ETHNIC STUDIES", 4, ["6"]),
]

# The label the audit prints to the left of each slot's "Still needed" list, and
# its indent. These are what Ingest.Audit.slotTable's regexes look for.
GE_AUDIT_LABEL = {
    "1A": (5, "Area 1A: English Composition"),
    "1B": (5, "Area 1B: Critical Thinking-English Composition"),
    "2": (2, "AREA 2 - MATHEMATICAL CONCEPTS &\nQUANTITATIVE REASONING"),
    "3-arts": (3, "Arts"),
    "3-hum": (3, "Humanities"),
    "4": (3, "AREA 4 - SOCIAL & BEHAVIORAL SCIENCES"),
    "5-phys": (5, "Physical Sciences"),
    "5-bio": (5, "Biological Sciences"),
    "5-lab": (5, "Science Laboratory Courses"),
    "6": (3, "Area 6- Ethnic Studies"),
}

GRADE_POINTS = {
    "A": Fraction(4), "A-": Fraction(37, 10), "B+": Fraction(33, 10), "B": Fraction(3),
    "B-": Fraction(27, 10), "C+": Fraction(23, 10), "C": Fraction(2), "C-": Fraction(17, 10),
    "D": Fraction(1), "F": Fraction(0),
}
PASSING = ["A", "A-", "B+", "B", "B-", "C+", "C"]

# How a course code is printed in a Degree Works audit: "MATH 48C" -> "MATH F048C",
# "ENGL C1000" -> "ENGL C1000", "ANTH 1" -> "ANTH F001.".
#
# The part after `F` is always four characters, which is what makes the three
# shapes a Foothill audit prints exhaustive:
#
#   three digits and a letter   MATH 48C  -> MATH F048C
#   three digits and `.`        ANTH 1    -> ANTH F001.
#   two digits and two letters  MATH 1AH  -> MATH F01AH
#
# The trailing `.` is a sentinel for "this code has no letter suffix", never
# punctuation: it sits mid-line in front of " or " all through a Still needed
# list, so nothing may treat it as the end of a sentence.
def audit_code(code):
    parts = code.split()
    subject, number = " ".join(parts[:-1]), parts[-1]
    subject = subject.replace(" ", "_")
    if number.startswith("C") and number[1:2].isdigit():
        return "%s %s" % (subject, number)
    digits = ""
    rest = number
    while rest and rest[0].isdigit():
        digits += rest[0]
        rest = rest[1:]
    if not rest:
        rest = "."
    width = 4 - len(rest)
    if width < 1 or len(digits) > width:
        raise SystemExit("no Degree Works form for %r" % code)
    return "%s F%s%s" % (subject, digits.rjust(width, "0"), rest)


# ---------------------------------------------------------------------------
# Course titles used in the audits and transcripts (fictional students, real
# Foothill catalog course titles so the text reads like an audit).

TITLES = {
    "ANTH 1": "PHYSICAL ANTHROPOLOGY",
    "ANTH 1L": "PHYSICAL ANTHROPOLOGY LAB",
    "ANTH 2A": "CULTURAL ANTHROPOLOGY",
    "ART 1": "INTRODUCTION TO ART",
    "BIOL 10": "INTRODUCTION TO BIOLOGY",
    "CHEM 1A": "GENERAL CHEMISTRY",
    "COMM 4": "GROUP DISCUSSION",
    "COMM 5": "MASS COMMUNICATION",
    "COMM C1000": "PUBLIC SPEAKING",
    "ENGL C1000": "COLLEGE COMPOSITION",
    "ENGL C1001": "CRITICAL THINKING & WRITING",
    "ETHN 1": "INTRODUCTION TO ETHNIC STUDIES",
    "ETHN 2": "AFRICAN AMERICAN STUDIES",
    "ETHN 3": "CHICANX LATINX STUDIES",
    "ETHN 5": "ASIAN AMERICAN STUDIES",
    "GEOG 1": "PHYSICAL GEOGRAPHY",
    "HUMN 10": "WORLD MYTHOLOGY",
    "MATH 1A": "CALCULUS",
    "MATH 48A": "PRECALCULUS I",
    "MATH 48B": "PRECALCULUS II",
    "MATH 48C": "PRECALCULUS III",
    "ART 4A": "ART HISTORY: PREHISTORIC TO GOTHIC",
    "ART 4B": "ART HISTORY: RENAISSANCE TO MODERN",
    "ART 4D": "ART HISTORY: ARTS OF ASIA",
    "STAT C1000": "INTRODUCTION TO STATISTICS",
    "THTR 20A": "ACTING I",
    "THTR 20B": "ACTING II",
    "THTR 21A": "VOICE AND DICTION",
    "THTR 25": "STAGE MAKEUP",
    "THTR 40A": "PLAY DIRECTION",
    "MDIA 1": "INTRODUCTION TO FILM STUDIES",
    "MDIA 2A": "FILM HISTORY I",
    "MDIA 20": "DIGITAL VIDEO PRODUCTION",
    "MDIA 52": "SCREENWRITING FOR NARRATIVE MEDIA",
    "MDIA 81B": "MEDIA FIELD PRODUCTION",
    # Invented titles, for courses only the web-paste fixtures put on a record.
    # Nothing here was taken from any real audit.
    "MDIA 2B": "SCREEN GENRES AND AUDIENCES",
    "MDIA 11": "SOUND DESIGN FOR SCREEN MEDIA",
    "BIOL 14": "LIFE IN THE COASTAL ZONE",
    "PHIL 4": "INTRODUCTION TO ETHICS",
    "PHYS 4A": "GENERAL PHYSICS: MECHANICS",
    "PSYC C1000": "GENERAL PSYCHOLOGY",
    "SOC 1": "INTRODUCTION TO SOCIOLOGY",
    "THTR 1": "INTRODUCTION TO THEATRE",
    "THTR 20A": "ACTING I",
    "THTR 45A": "TECHNICAL THEATRE PRODUCTION I",
    "MATH 1B": "CALCULUS II",
    # UCSC courses, printed as that campus prints them
    "WRIT 2": "RHETORIC AND INQUIRY",
    "PHIL 9": "INTRODUCTION TO LOGIC",
    "MATH 19A": "CALCULUS FOR SCIENCE ENGINEERING AND MATHEMATICS",
    "KRSG 80A": "WRITING AND RHETORIC",
}


def title(code):
    if code not in TITLES:
        raise SystemExit("no title for %s" % code)
    return TITLES[code]


# ---------------------------------------------------------------------------
# Fixture model.


class Course(object):
    def __init__(self, code, grade, units=None, attempted=None):
        self.code = code
        self.grade = grade
        self.units = Fraction(units) if units is not None else sched_units(code)
        # attempted defaults to units; a W attempts nothing, an IP earns nothing
        self.attempted = Fraction(attempted) if attempted is not None else self.units

    @property
    def earned(self):
        if self.grade in ("W", "IP", "NP", "F"):
            return Fraction(0)
        return self.units

    @property
    def passing(self):
        return self.grade in PASSING and self.earned > 0


class Term(object):
    def __init__(self, name, courses):
        self.name = name
        self.courses = courses

    # Capacity.loads: a W is not attempted; IP counts as attempted, earns nothing
    @property
    def attempted(self):
        return sum((c.attempted for c in self.courses if c.grade != "W"), Fraction(0))

    @property
    def earned(self):
        return sum((c.earned for c in self.courses if c.grade != "W"), Fraction(0))

    @property
    def withdrawn(self):
        return len([c for c in self.courses if c.grade == "W"])

    @property
    def gpa(self):
        """Capacity.gradedGpa: over courses with non-zero gpaUnits."""
        graded = [c for c in self.courses if c.grade not in ("W", "NP", "P", "IP")]
        if not graded:
            return None  # NoGradedUnits
        pts = sum((GRADE_POINTS[c.grade] * c.attempted for c in graded), Fraction(0))
        return pts / sum((c.attempted for c in graded), Fraction(0))

    @property
    def went_well(self):
        if self.attempted <= 0 or self.withdrawn:
            return False
        if self.earned < Fraction(9, 10) * self.attempted:
            return False
        g = self.gpa
        return g is None or g >= 3


def capacity(terms):
    """Capacity.estimateCapacity with defaultRules, over the Foothill record."""
    years = [int(t.name.split()[-1]) for t in terms]
    newest = max(years) if years else None
    recent = [t for t in terms if newest is None or int(t.name.split()[-1]) >= newest - 4]
    well = [t for t in recent if t.went_well]
    if len(well) < 2:
        return None, well
    return max(t.attempted for t in well), well


class Fixture(object):
    def __init__(self, slug, last, first, sid, degree, major_title, program,
                 program_kind, terms, ucsc_terms, assumptions, open_ge,
                 satisfied, witness, edge_cases, notes, theatre_slots=None,
                 web_shape="cells", paste_truncate_after=None):
        self.slug = slug
        self.last = last
        self.first = first
        self.sid = sid
        self.degree = degree
        self.major_title = major_title
        self.program = program
        self.program_kind = program_kind
        self.terms = terms
        self.ucsc_terms = ucsc_terms
        self.assumptions = assumptions
        self.open_ge = open_ge              # [(slot id, remaining count)]
        self.satisfied = satisfied          # {slot id: [course codes already held]}
        self.witness = witness              # [(term index, [course codes])]
        self.edge_cases = edge_cases
        self.notes = notes
        self.theatre_slots = theatre_slots or []
        self.web_shape = web_shape                      # "cells" | "paste"
        self.paste_truncate_after = paste_truncate_after

    # -- derived figures -------------------------------------------------

    @property
    def all_courses(self):
        return [c for t in self.terms for c in t.courses]

    @property
    def earned(self):
        return sum((c.earned for c in self.all_courses), Fraction(0))

    @property
    def held(self):
        return sorted({c.code for c in self.all_courses if c.passing})

    @property
    def cap(self):
        return capacity(self.terms)[0]

    @property
    def well_terms(self):
        return [t.name for t in capacity(self.terms)[1]]

    # Rows shown inside the AREA 1 blocks: every held writing/oral course.
    @property
    def area1_rows(self):
        rows = []
        for t in self.terms:
            for c in t.courses:
                if c.code in ("ENGL C1000", "ENGL C1001", "COMM 4", "COMM C1000") and c.passing:
                    rows.append((t, c))
        return rows

    @property
    def elective_rows(self):
        area1 = {id(c) for _, c in self.area1_rows}
        rows = []
        for t in self.terms:
            for c in t.courses:
                if id(c) in area1 or c.grade in ("W", "IP"):
                    continue
                rows.append((t, c))
        return rows

    @property
    def not_counted_rows(self):
        return [(t, c) for t in self.terms for c in t.courses if c.grade == "W"]

    @property
    def in_progress_rows(self):
        return [(t, c) for t in self.terms for c in t.courses if c.grade == "IP"]

    @property
    def area1_units(self):
        return sum((c.units for _, c in self.area1_rows), Fraction(0))

    @property
    def area1_gpa(self):
        rows = self.area1_rows
        if not rows:
            raise SystemExit(
                "%s: Ingest.Audit.reconcile cannot check an audit with no Area 1 rows" % self.slug)
        pts = sum((GRADE_POINTS[c.grade] * c.units for _, c in rows), Fraction(0))
        units = sum((c.units for _, c in rows), Fraction(0))
        return (pts / units).limit_denominator(10000)

    @property
    def elective_units(self):
        return sum((c.units for _, c in self.elective_rows), Fraction(0))

    @property
    def applied(self):
        """The degree block's "Units applied": the rows the parser can see."""
        return self.area1_units + self.elective_units

    @property
    def overall_gpa(self):
        graded = [c for c in self.all_courses if c.grade in GRADE_POINTS and c.earned > 0]
        pts = sum((GRADE_POINTS[c.grade] * c.units for c in graded), Fraction(0))
        units = sum((c.units for c in graded), Fraction(0))
        return pts / units


def f2(x):
    """A Fraction as the audit prints a GPA: two decimals."""
    return "%.2f" % (float(x) + 1e-9)


def units_str(x):
    if x.denominator != 1:
        raise SystemExit("audits can only print whole units (Ingest.Audit.unitsField): %s" % x)
    return str(x.numerator)


# ---------------------------------------------------------------------------
# Layout (pdftotext -layout) rendering.

STILL_COL = 54
LIST_COL = 73
MET_CODE_COL = 54
MET_TITLE_COL = 71
MET_GRADE_COL = 118
MET_UNITS_COL = 128
MET_YEAR_COL = 134
MET_QUARTER_COL = 146

ELEC_TITLE_COL = 27
ELEC_GRADE_COL = 95
ELEC_UNITS_COL = 108
ELEC_TERM_COL = 123


def at(pairs):
    """Place (column, text) pairs on one line, never letting two fields touch."""
    line = ""
    for col, text in pairs:
        if len(line) > col - 2 and line:
            line += "  "
        else:
            line += " " * (col - len(line))
        line += text
    return line.rstrip()


def wrap_list(text, first_col, cont_col, width=150):
    """The 'Still needed' course list, wrapped onto continuation lines indented
    past Ingest.Audit.rightColumn (40) so the parser reads them from the right
    column only. A subject never parts from its number across a line break."""
    words = text.split()
    atoms, i = [], 0
    while i < len(words):
        w = words[i]
        nxt = words[i + 1] if i + 1 < len(words) else ""
        is_subject = w.replace("_", "").isalpha() and w.isupper()
        number_like = nxt[:1] in ("F", "C") and nxt[1:2].isdigit()
        if is_subject and number_like:
            atoms.append(w + " " + nxt)
            i += 2
        else:
            atoms.append(w)
            i += 1
    lines, cur, col = [], [], first_col
    for a in atoms:
        extra = (1 if cur else 0) + len(a)
        if cur and col + extra > width:
            lines.append(" ".join(cur))
            cur, col = [a], cont_col + len(a)
        else:
            cur.append(a)
            col += extra
    if cur:
        lines.append(" ".join(cur))
    return lines


def still_needed(indent, label, listing):
    """A requirement the student has not met yet."""
    label_lines = label.split("\n")
    body = wrap_list(listing, LIST_COL, LIST_COL)
    out = [at([(indent, label_lines[0]), (STILL_COL, "Still needed:"), (LIST_COL, body[0])])]
    for extra in label_lines[1:]:
        out.append(" " * indent + extra)
    for cont in body[1:]:
        out.append(" " * LIST_COL + cont)
    return out


def met_row(indent, label, term, course):
    """A requirement met by a course, printed the way Degree Works prints it."""
    season, year = term.name.split()
    return [
        at([(indent, label),
            (MET_CODE_COL, audit_code(course.code)),
            (MET_TITLE_COL, title(course.code)),
            (MET_GRADE_COL, course.grade),
            (MET_UNITS_COL, units_str(course.units)),
            (MET_YEAR_COL, year),
            (MET_QUARTER_COL, season)]),
        " " * 132 + "Foothill",
    ]


def history_row(term, course):
    season, year = term.name.split()
    return at([(0, audit_code(course.code)),
               (ELEC_TITLE_COL, title(course.code)),
               (ELEC_GRADE_COL, course.grade),
               (ELEC_UNITS_COL, units_str(course.earned if course.grade != "IP" else course.units)),
               (ELEC_TERM_COL, "%s %s Foothill" % (year, season))])


HISTORY_HEADER = at([(0, "Course"), (ELEC_TITLE_COL, "Title"), (ELEC_GRADE_COL, "Grade"),
                     (ELEC_UNITS_COL, "Units"), (ELEC_TERM_COL, "Term"), (170, "Repeated")])


def layout_audit(fx):
    L = []
    a = L.append
    a("Fictional Degree Works audit for %s %s (no real student appears in this file)." % (fx.first, fx.last))
    a("Shape: `pdftotext -layout` output of the printed PDF worksheet, i.e. a two-column page where the")
    a('requirement label sits at the left and its "Still needed" list at the right, and a wrapped list')
    a("continues on lines indented past column 40.  Ingest.Audit is written against exactly this shape.")
    a("")
    a(at([(9, "Foothill - De Anza District"), (101, "%s, %s - %s" % (fx.last, fx.first, fx.sid))]))
    a("")
    a("")
    a("Foothill - De Anza District")
    a("")
    a(at([(81, "Degree progress")]))
    a(at([(0, "Student name"), (29, "%s, %s" % (fx.last, fx.first))]))
    a(at([(124, "Overall GPA")]))
    a(at([(0, "Student ID"), (29, fx.sid)]))
    a("")
    a(at([(0, "Degree"), (29, fx.degree)]))
    pct_req = int(round(100.0 * len(fx.satisfied) / max(1, len(fx.satisfied) + len(fx.open_ge))))
    pct_units = int(round(100.0 * float(fx.earned) / 90.0))
    a(at([(88, "%d%%" % pct_req), (114, "%d%%" % pct_units), (140, f2(fx.overall_gpa))]))
    a(at([(0, "Audit date"), (29, "10/24/2026 10:34 PM")]))
    a(at([(85, "Requirements"), (115, "Units")]))
    a("")
    a("")
    a("")
    a("")
    a("Level Foothill Undergraduate Major %s FH College Foothill College" % fx.major_title)
    a("")
    a("")
    a("")
    a("")
    a(at([(0, "Degree - %s" % ("Associate in Science Transfer" if fx.degree.startswith("AS") else "Associate in Arts Transfer")),
          (71, "INCOMPLETE")]))
    a("")
    a(at([(0, "Units required: 90"), (24, "Units applied: %s" % units_str(fx.applied)),
          (45, "Catalog year: 2026-2027"), (78, "GPA: %s" % f2(fx.overall_gpa))]))
    a("")
    a("")
    a("")
    L.extend(still_needed(3, "Cal-GETC", "See California GE Transfer Curriculum, FH section"))
    a("")
    a("")
    L.extend(still_needed(3, "Major Requirements", "See %s section" % fx.major_title))
    a("")
    a("")
    a("")
    a("")

    open_counts = dict(fx.open_ge)
    for header, required, slot_ids in AREA_BLOCKS:
        is_area1 = header.startswith("AREA 1")
        open_here = [s for s in slot_ids if s in open_counts]
        # A block all of whose requirements are met prints nothing but its own line;
        # the courses that met it are in Electives below. Area 1 always prints,
        # because its rows are what Ingest.Audit.reconcile checks the GPA against.
        if not open_here and not is_area1:
            continue
        a(at([(0, header), (79, "INCOMPLETE" if open_here else "COMPLETE")]))
        a("")
        if is_area1:
            applied, gpa = fx.area1_units, f2(fx.area1_gpa)
        else:
            applied, gpa = Fraction(0), "0.00"
        a(at([(0, "Units required: %d" % required), (24, "Units applied: %s" % units_str(applied)),
              (45, "Catalog year: 2026-2027"), (78, "GPA: %s" % gpa)]))
        a("")
        if is_area1:
            short = required - int(applied)
            if open_here:
                a(at([(0, "Unmet conditions for this set of requirements:"),
                      (55, "12-15 credits are required. You currently have %s, you still need %d more credits."
                       % (units_str(applied), short))]))
                a("")
                a("")
            a("   English Communication")
        a("")
        for sid in open_here:
            indent, label = GE_AUDIT_LABEL[sid]
            a("")
            listing = GE[sid]["audit"]
            if open_counts[sid] != GE[sid]["count"]:
                listing = listing.replace("2 Classes in", "1 Class in", 1)
            L.extend(still_needed(indent, label, listing))
            if sid == "4" and open_counts[sid] > 1:
                a(at([(54, "NOTE: Two academic disciplines are required.")]))
        # Area 1 is where the met writing / oral courses are printed
        if is_area1:
            for term, course in fx.area1_rows:
                a("")
                lbl = {"ENGL C1000": "Area 1A: English Composition",
                       "ENGL C1001": "Area 1B: Critical Thinking-English Composition",
                       "COMM 4": "Area 1C: Oral Communication",
                       "COMM C1000": "Area 1C: Oral Communication"}[course.code]
                L.extend(met_row(5, lbl, term, course))
        a("")
        a("")
        a("")
        a("")

    # major block
    prog_slots = PROGRAM_SLOTS.get(fx.program, {}).get("slots", [])
    major_open = [s for s in prog_slots if s["id"] not in fx.satisfied]
    major_units = sum(s["units"] for s in prog_slots)
    major_applied = sum(s["units"] for s in prog_slots if s["id"] in fx.satisfied)
    a(at([(0, fx.major_title), (53, "INCOMPLETE" if major_open else "COMPLETE")]))
    a("")
    a(at([(0, "Units required: %d" % major_units), (24, "Units applied: %d" % major_applied),
          (45, "Catalog year: 2026-2027"), (78, "GPA: 0.00")]))
    a("")
    a("")
    a("")
    for slot in major_open:
        a("")
        L.extend(still_needed(5, slot["audit_label"], slot["audit"]))
    a("")
    a("")
    a("")
    a("")

    for name, rows in (("Electives", fx.elective_rows),
                       ("Not Counted", fx.not_counted_rows),
                       ("In-progress", fx.in_progress_rows)):
        units = sum((c.earned if c.grade != "IP" else c.units for _, c in rows), Fraction(0))
        a(at([(0, name), (23, "Units applied: %s" % units_str(units)),
              (51, "Classes applied: %d" % len(rows))]))
        a("")
        a(HISTORY_HEADER)
        a("")
        a("")
        for term, course in sorted(rows, key=lambda tc: tc[1].code):
            a(history_row(term, course))
            a("")
        a("")
        a("")
        a("")

    a("Legend")
    a(at([(11, "Complete"), (111, "Not complete")]))
    a("")
    a("Disclaimer")
    a("This fictional audit exists only so the parser has something to read in the test suite.")
    return "\n".join(L) + "\n"


# ---------------------------------------------------------------------------
# Web-copied rendering: the same cells, one per line, no page geometry.


def web_audit(fx):
    L = []
    a = L.append
    a("Fictional Degree Works audit for %s %s (no real student appears in this file)." % (fx.first, fx.last))
    a("Shape: the same audit as audit-layout.txt, but as the text comes out when the Degree Works *web*")
    a("worksheet is selected and pasted rather than printed to PDF: the wording is the same, each cell")
    a('lands on its own line, and the two-column page geometry (label left, "Still needed" list right,')
    a("continuations indented past column 40) is gone.")
    a("")
    a("This file models the web shape; it was not captured from a live Degree Works dashboard, so treat")
    a("the exact line breaks as illustrative.  What it pins is only this: with no fixed-width gutter and")
    a("no label and status sharing a line, Ingest.Audit's layout-anchored regexes have nothing to match.")
    a("")
    a("Student name")
    a("%s, %s" % (fx.last, fx.first))
    a("Student ID")
    a(fx.sid)
    a("Degree")
    a(fx.degree)
    a("Audit date")
    a("10/24/2026 10:34 PM")
    a("Overall GPA")
    a(f2(fx.overall_gpa))
    a("")
    a("Degree - %s" % ("Associate in Science Transfer" if fx.degree.startswith("AS")
                       else "Associate in Arts Transfer"))
    a("INCOMPLETE")
    a("Units required: 90")
    a("Units applied: %s" % units_str(fx.applied))
    a("Catalog year: 2026-2027")
    a("GPA: %s" % f2(fx.overall_gpa))
    a("")
    a("Cal-GETC")
    a("Still needed:")
    a("See California GE Transfer Curriculum, FH section")
    a("")
    a("Major Requirements")
    a("Still needed:")
    a("See %s section" % fx.major_title)
    a("")

    open_counts = dict(fx.open_ge)
    for header, required, slot_ids in AREA_BLOCKS:
        is_area1 = header.startswith("AREA 1")
        open_here = [s for s in slot_ids if s in open_counts]
        if not open_here and not is_area1:
            continue
        a(header)
        a("INCOMPLETE" if open_here else "COMPLETE")
        a("Units required: %d" % required)
        if is_area1:
            a("Units applied: %s" % units_str(fx.area1_units))
            a("Catalog year: 2026-2027")
            a("GPA: %s" % f2(fx.area1_gpa))
        else:
            a("Units applied: 0")
            a("Catalog year: 2026-2027")
            a("GPA: 0.00")
        a("")
        for sid in open_here:
            _, label = GE_AUDIT_LABEL[sid]
            a(label.replace("\n", " "))
            a("Still needed:")
            listing = GE[sid]["audit"]
            if open_counts[sid] != GE[sid]["count"]:
                listing = listing.replace("2 Classes in", "1 Class in", 1)
            a(listing)
            if sid == "4" and open_counts[sid] > 1:
                a("NOTE: Two academic disciplines are required.")
            a("")
        if is_area1:
            for term, course in fx.area1_rows:
                lbl = {"ENGL C1000": "Area 1A: English Composition",
                       "ENGL C1001": "Area 1B: Critical Thinking-English Composition",
                       "COMM 4": "Area 1C: Oral Communication",
                       "COMM C1000": "Area 1C: Oral Communication"}[course.code]
                season, year = term.name.split()
                a(lbl)
                a(audit_code(course.code))
                a(title(course.code))
                a(course.grade)
                a(units_str(course.units))
                a("%s %s" % (year, season))
                a("Foothill")
                a("")

    prog_slots = PROGRAM_SLOTS.get(fx.program, {}).get("slots", [])
    major_open = [s for s in prog_slots if s["id"] not in fx.satisfied]
    a(fx.major_title)
    a("INCOMPLETE" if major_open else "COMPLETE")
    a("Units required: %d" % sum(s["units"] for s in prog_slots))
    a("Units applied: %d" % sum(s["units"] for s in prog_slots if s["id"] in fx.satisfied))
    a("Catalog year: 2026-2027")
    a("GPA: 0.00")
    a("")
    for slot in major_open:
        a(slot["audit_label"].replace("\n", " "))
        a("Still needed:")
        a(slot["audit"])
        a("")

    for name, rows in (("Electives", fx.elective_rows),
                       ("Not Counted", fx.not_counted_rows),
                       ("In-progress", fx.in_progress_rows)):
        units = sum((c.earned if c.grade != "IP" else c.units for _, c in rows), Fraction(0))
        a(name)
        a("Units applied: %s" % units_str(units))
        a("Classes applied: %d" % len(rows))
        a("")
        a("Course")
        a("Title")
        a("Grade")
        a("Units")
        a("Term")
        a("")
        for term, course in sorted(rows, key=lambda tc: tc[1].code):
            season, year = term.name.split()
            a(audit_code(course.code))
            a(title(course.code))
            a(course.grade)
            a(units_str(course.earned if course.grade != "IP" else course.units))
            a("%s %s" % (year, season))
            a("Foothill")
            a("")
    return "\n".join(L) + "\n"


# ---------------------------------------------------------------------------
# Web-paste rendering: the shape the text actually arrives in when a student
# selects the Degree Works *web* worksheet in a browser and pastes it into a
# chat box.  This is a different animal from `web_audit` above, which models a
# tidy one-cell-per-line export; the browser paste keeps the worksheet's words
# and loses every scrap of its structure.  Reproduced here, quirk for quirk:
#
#   * a bracketed preamble on line 0, then the fixed "Grade of 'C'" sentence;
#   * every requirement heading printed TWICE -- either glued to the end of its
#     own status line with no separator at all, or repeated alone on the next
#     line;
#   * three exact status phrases, the in-progress one using "should", not
#     "will";
#   * ALL-CAPS area headings with inconsistent hyphen spacing (" - " and "- ");
#   * Title-case sub-block headings, one with a colon and no space after it and
#     one containing " or " (which collides with the " or " of an alternation
#     list -- the only way to tell them apart is whether the line holds a code);
#   * "Still needed:" alone on its line, one blank, then exactly one payload;
#   * alternation lists with sticky departments, where a bare code inherits the
#     last department seen, and codes in all three shapes including the
#     two-letter short form (F01AH) and the trailing-period sentinel, which
#     appears mid-line in front of " or " and must never be read as a full stop;
#   * the tab-separated column header, which survives the copy while the table
#     body does not: no tab-separated data row ever follows it;
#   * course records flattened to one field per line -- code, title, grade,
#     units, term -- with a blank line between each, and parenthesised units
#     exactly when the grade is IP;
#   * a term line of "<YYYY> <Season> <Institution>", three tokens, where the
#     third is the campus and not a term-type word;
#   * "Unmet conditions" blocks in both the credits-range and the units form,
#     and the GPA sentence with its semicolon and no full stop;
#   * long runs of blank lines where the page had a collapsed table;
#   * and, for a truncated fixture, an end partway through a course record with
#     no trailing newline and no major block at all.
#
# Everything printed is computed from the same course model as the transcript,
# so the figures are true of the fixture.  Nothing here was copied from any real
# audit: the shape comes from a written description, the content is invented.

PASTE_OPEN = "Not complete"
PASTE_DONE = "Requirement is complete"
PASTE_IP = "When the in-progress classes are completed this requirement should be complete"
PASTE_STATUSES = [PASTE_IP, PASTE_DONE, PASTE_OPEN]

TAB_HEADER = "Course\tTitle\tGrade\tUnits\tTerm\tRepeated"

PASTE_PREAMBLE = "[Guide] All Courses must be completed with a Grade of 'C' or better"

# The Title-case sub-block heading each Cal-GETC slot prints in the web paste.
# "Critical Thinking:Composition" has no space after its colon and
# "Laboratory Activity or Field Study" contains " or " but no course code:
# both are quirks a heading test has to survive.
PASTE_SUBBLOCK = {
    "1A": "English Composition",
    "1B": "Critical Thinking:Composition",
    "2": "Quantitative Reasoning",
    "3-arts": "Arts",
    "3-hum": "Humanities",
    "4": "Two courses from two disciplines",
    "5-phys": "Physical Sciences",
    "5-bio": "Biological Sciences",
    "5-lab": "Laboratory Activity or Field Study",
    "6": "Ethnic Studies",
}

# The one area heading printed with no space in front of its hyphen.
PASTE_TIGHT_HYPHEN = "AREA 6 - ETHNIC STUDIES"


def paste_area_heading(header):
    return header.replace(" - ", "- ") if header == PASTE_TIGHT_HYPHEN else header


def paste_listing(count, codes):
    """An alternation list as the paste prints it, with sticky departments.

    The first alternative always carries its department; a following code in the
    same department is printed bare and inherits it.
    """
    parts, last = [], None
    for code in codes:
        printed = audit_code(code)
        dept, number = printed.split(" ", 1)
        if dept == last:
            parts.append(number)
        else:
            parts.append(printed)
            last = dept
    return "%d %s in %s" % (count, "Class" if count == 1 else "Classes", " or ".join(parts))


def paste_glued(L, heading, status):
    """Heading, status, then the heading again with no separator whatsoever."""
    L.append("%s %s%s" % (heading, status, heading))


def paste_split(L, heading, status):
    """Heading and status, then the heading alone on the very next line."""
    L.append("%s %s" % (heading, status))
    L.append(heading)


def paste_record(L, term, course):
    """A course record: nine lines, one field per line, blanks between."""
    season, year = term.name.split()
    ip = course.grade == "IP"
    printed_units = units_str(course.units)
    L.extend([
        audit_code(course.code), "",
        title(course.code), "",
        course.grade, "",
        "(%s)" % printed_units if ip else printed_units, "",
        "%s %s Foothill" % (year, season),
    ])


def paste_audit(fx):
    held_rows = {c.code: (t, c) for t in fx.terms for c in t.courses}
    open_counts = dict(fx.open_ge)
    ip_home = fx.notes.get("paste_in_progress", {})      # {slot id: course code}
    cut = fx.paste_truncate_after

    L = []
    a = L.append
    truncation_point = [None]

    def sub_block(heading, status, glue):
        (paste_glued if glue else paste_split)(L, heading, status)

    def still(payload):
        a("Still needed:")
        a("")
        a(payload)

    applied = int(fx.applied)
    a(PASTE_PREAMBLE)
    a("")

    degree_heading = "Degree in %s" % ("Associate in Science Transfer"
                                       if fx.degree.startswith("AS")
                                       else "Associate in Arts Transfer")
    paste_glued(L, degree_heading, PASTE_OPEN)
    a("")
    a("Unmet conditions for this set of requirements:")
    a("")
    a("60-90 credits are required. You currently have %d, you still need %d more credits."
      % (applied, 90 - applied))
    a("")
    a("Your GPA is %s; a GPA of 2.0 is required" % f2(fx.overall_gpa))
    L.extend(["", "", "", ""])                                   # a four-blank run

    arts_heading = paste_area_heading(AREA_BLOCKS[2][0])
    paste_split(L, "Cal-GETC Certification", PASTE_OPEN)
    a("")
    still("See %s section" % arts_heading)
    L.extend(["", "", "", "", "", ""])                           # a six-blank run
    a("Two courses are required from two different disciplines, and a course that counts "
      "here may count for one other area as well.")
    a("")

    glue = True
    for header, required, slot_ids in AREA_BLOCKS:
        is_area1 = header.startswith("AREA 1")
        open_here = [s for s in slot_ids if s in open_counts]
        area_status = PASTE_OPEN if open_here else PASTE_DONE
        paste_split(L, paste_area_heading(header), area_status)
        a("")
        if is_area1:
            short = required - int(fx.area1_units)
            a("Unmet conditions for this set of requirements:")
            a("")
            a("%d quarter units are required. You currently have %s, you still need %d more units."
              % (required, units_str(fx.area1_units), short))
            a("")
        for sid in slot_ids:
            heading = PASTE_SUBBLOCK[sid]
            glue = not glue
            if sid in open_counts:
                in_progress = ip_home.get(sid)
                sub_block(heading, PASTE_IP if in_progress else PASTE_OPEN, glue)
                a("")
                still(paste_listing(open_counts[sid], GE[sid]["codes"]))
                a("")
                if in_progress:
                    term, course = held_rows[in_progress]
                    before = len(L)
                    paste_record(L, term, course)
                    # Where a truncated paste stops: partway through this
                    # record, right after its grade line, with nothing closing
                    # the block and no trailing newline.
                    truncation_point[0] = before + 5
                    a("")
            elif sid in fx.satisfied:
                sub_block(heading, PASTE_DONE, glue)
                a("")
                for code in fx.satisfied[sid]:
                    if code not in held_rows:
                        continue
                    term, course = held_rows[code]
                    paste_record(L, term, course)
                    a("")
        if is_area1:
            # The one place a tab header is followed immediately by a status
            # line. Oral communication is not a Cal-GETC slot of its own here,
            # but the audit still prints the course that met it.
            oral = [(t, c) for t, c in (held_rows.get(k, (None, None))
                                        for k in ("COMM C1000", "COMM 4")) if c is not None]
            if oral:
                a(TAB_HEADER)
                paste_glued(L, "Oral Communication", PASTE_DONE)
                a("")
                for term, course in oral:
                    paste_record(L, term, course)
                    a("")

    prog_slots = PROGRAM_SLOTS.get(fx.program, {}).get("slots", [])
    paste_glued(L, fx.major_title, PASTE_OPEN)
    a("")
    for slot in prog_slots:
        glue = not glue
        heading = slot["audit_label"]
        if slot["id"] in fx.satisfied:
            sub_block(heading, PASTE_DONE, glue)
            a("")
            for code in fx.satisfied[slot["id"]]:
                if code not in held_rows:
                    continue
                term, course = held_rows[code]
                paste_record(L, term, course)
                a("")
        else:
            sub_block(heading, PASTE_OPEN, glue)
            a("")
            still(paste_listing(slot["count"], slot["codes"]))
            a("")

    # The elective cluster, and the second tab header -- this one followed
    # immediately by a sub-heading rather than by a status line.
    elective = int(fx.elective_units)
    paste_glued(L, "Other Coursework", PASTE_OPEN)
    a("")
    a("Unmet conditions for this set of requirements:")
    a("")
    a("%d quarter units are required. You currently have %d, you still need %d more units."
      % (elective + 8, elective, 8))
    a("")
    a(TAB_HEADER)
    a("Total Units")
    a("")
    for term, course in fx.in_progress_rows + fx.elective_rows:
        paste_record(L, term, course)
        a("")

    if cut == "mid-record":
        if truncation_point[0] is None:
            raise SystemExit("%s: nothing to truncate: no in-progress record was printed" % fx.slug)
        return "\n".join(L[:truncation_point[0]])        # no trailing newline
    while L and L[-1] == "":
        L.pop()
    return "\n".join(L) + "\n"


# ---------------------------------------------------------------------------
# Checking a web paste against the shape it is supposed to have.
#
# The same four-phase recognition the parser will need: context-free line kinds
# first, then the positional slots of a course record, then the heading repeat,
# then a catch-all.  A fixture that leaves a line unaccounted for, or that drops
# one of the quirks, is a fixture that has stopped being a test.

PASTE_CODE = r"(?:F\d{2,3}(?:[A-Z]{1,2}|\.)|C\d{4}[A-Z]?)"
PASTE_DEPT = r"[A-Z_]{3,4}"

PASTE_LINE_KINDS = [
    ("TAB_HEADER", re.compile(r"^Course\tTitle\tGrade\tUnits\tTerm\tRepeated$")),
    ("PREAMBLE", re.compile(r"^\[[^\]]+\] All Courses must be completed with a Grade of 'C' or better$")),
    ("STILL_NEEDED", re.compile(r"^Still needed:$")),
    ("UNMET", re.compile(r"^Unmet conditions for this set of requirements:$")),
    ("CREDIT_SHORTFALL", re.compile(
        r"^\d+-\d+ credits are required\. You currently have \d+, you still need \d+ more credits\.$")),
    ("UNIT_SHORTFALL", re.compile(
        r"^\d+ \w+ units are required\. You currently have \d+, you still need \d+ more units\.$")),
    ("GPA", re.compile(r"^Your GPA is \d+\.\d+; a GPA of \d+\.\d+ is required$")),
    ("STATUS", re.compile(r"^(?P<heading>.*?)\s*(?P<status>%s)(?P<dup>.*)$"
                          % "|".join(re.escape(s) for s in PASTE_STATUSES))),
    ("NEEDED_CLASSES", re.compile(r"^\d+ Class(?:es)? in (?P<alts>.+)$")),
    ("NEEDED_SEE", re.compile(r"^See (?P<heading>.+) section$")),
    ("CODE_LINE", re.compile(r"^%s %s$" % (PASTE_DEPT, PASTE_CODE))),
]

PASTE_SLOT_KINDS = {
    2: ("TITLE_LINE", re.compile(r"^[A-Z0-9 &/,.:()\-]{2,}$")),
    4: ("GRADE_LINE", re.compile(r"^(?:[A-F][+-]?|IP)$")),
    6: ("UNITS_LINE", re.compile(r"^\(?\d+(?:\.\d+)?\)?$")),
    8: ("TERM_LINE", re.compile(r"^(?:19|20)\d{2} [A-Z][a-z]+ [A-Z][a-z]+$")),
}

PASTE_ALT = re.compile(r"^(?:(?P<dept>%s) )?(?P<code>%s)$" % (PASTE_DEPT, PASTE_CODE))

PASTE_RX = dict(PASTE_LINE_KINDS)
RECORD_SLOTS = ("TITLE_LINE", "GRADE_LINE", "UNITS_LINE", "TERM_LINE")
UNKNOWN = "?"


def classify_paste(text):
    """Every line's kind, by the four phases. Unrecognised lines come back as UNKNOWN."""
    lines = text.split("\n")
    if text.endswith("\n"):
        lines = lines[:-1]
    kinds = [UNKNOWN] * len(lines)

    # phase 2 first, so a record's slots are reserved before anything else can
    # claim them: an ALL-CAPS course title is indistinguishable from an ALL-CAPS
    # area heading out of context.
    i = 0
    while i < len(lines):
        if PASTE_RX["CODE_LINE"].match(lines[i]):
            kinds[i] = "CODE_LINE"
            for off in range(1, 9):
                if i + off >= len(lines):
                    break
                kinds[i + off] = "RECORD_BLANK" if off % 2 else PASTE_SLOT_KINDS[off][0]
            i += 9
            continue
        i += 1

    for n, line in enumerate(lines):
        if kinds[n] != UNKNOWN:
            continue
        if line == "":
            kinds[n] = "BLANK"
            continue
        for name, rx in PASTE_LINE_KINDS:
            if rx.match(line):
                kinds[n] = name
                break
        if kinds[n] != UNKNOWN:
            continue
        # phase 3: the heading of a split-form status line, repeated
        if n and kinds[n - 1] == "STATUS":
            m = PASTE_RX["STATUS"].match(lines[n - 1])
            if m and not m.group("dup") and m.group("heading") == line:
                kinds[n] = "HEADING_REPEAT"
                continue
        # phase 4
        kinds[n] = "SUBHEADING" if len(line) < 40 and " " in line else "PROSE"
    return lines, kinds


def paste_problems(slug, text, truncated):
    """Everything this paste must get right, checked rather than asserted."""
    bad = []
    say = lambda m: bad.append("%s: %s" % (slug, m))

    if truncated and text.endswith("\n"):
        say("a truncated paste must not end with a newline")
    if not truncated and not text.endswith("\n"):
        say("a complete paste must end with a newline")

    lines, kinds = classify_paste(text)
    counts = {}
    for k in kinds:
        counts[k] = counts.get(k, 0) + 1
    for n, (line, kind) in enumerate(zip(lines, kinds)):
        if kind == UNKNOWN:
            say("line %d is unaccounted for: %r" % (n, line))
        elif kind in RECORD_SLOTS:
            off = [2, 4, 6, 8][RECORD_SLOTS.index(kind)]
            if not PASTE_SLOT_KINDS[off][1].match(line):
                say("line %d sits in a record's %s slot but does not look like one: %r"
                    % (n, kind, line))

    if not lines or kinds[0] != "PREAMBLE":
        say("line 0 must be the bracketed preamble")

    # every status line repeats its heading, one way or the other
    glued = split = 0
    phrases = set()
    status_rx = PASTE_RX["STATUS"]
    for n, (line, kind) in enumerate(zip(lines, kinds)):
        if kind != "STATUS":
            continue
        m = status_rx.match(line)
        if m is None:
            say("line %d was classified as a status line but no longer matches" % n)
            continue
        phrases.add(m.group("status"))
        heading, dup = m.group("heading"), m.group("dup")
        if dup:
            if dup != heading:
                say("line %d glues %r after the status but the heading is %r" % (n, dup, heading))
            glued += 1
        elif n + 1 < len(lines) and lines[n + 1] == heading:
            split += 1
        elif n + 1 < len(lines):
            say("line %d is a split status line but line %d is %r, not the heading %r"
                % (n, n + 1, lines[n + 1], heading))
    if not glued:
        say("no status line glues its heading back on with no separator")
    if not split:
        say("no status line repeats its heading on the following line")
    for phrase in PASTE_STATUSES:
        if phrase not in phrases:
            say("the status phrase %r never appears" % phrase)

    # the tab header survives the copy; the table body does not
    if not counts.get("TAB_HEADER"):
        say("the tab-separated column header never appears")
    for n, kind in enumerate(kinds):
        if kind == "TAB_HEADER":
            if n and lines[n - 1] != "":
                say("line %d: the tab header must be preceded by a blank line" % n)
            if n + 1 < len(lines) and (lines[n + 1] == "" or "\t" in lines[n + 1]):
                say("line %d: the tab header must be followed by a non-blank, non-tabbed line" % n)

    # Still needed: alone, one blank, exactly one payload
    for n, kind in enumerate(kinds):
        if kind != "STILL_NEEDED":
            continue
        if n + 2 >= len(lines) or lines[n + 1] != "" or lines[n + 2] == "":
            say("line %d: 'Still needed:' must be followed by one blank line and one payload" % n)
        elif kinds[n + 2] not in ("NEEDED_CLASSES", "NEEDED_SEE", "UNIT_SHORTFALL", "CREDIT_SHORTFALL"):
            say("line %d: the payload under 'Still needed:' is a %s" % (n + 2, kinds[n + 2]))
    for name in ("STILL_NEEDED", "NEEDED_SEE", "NEEDED_CLASSES", "UNMET",
                 "CREDIT_SHORTFALL", "UNIT_SHORTFALL", "GPA", "CODE_LINE", "HEADING_REPEAT"):
        if not counts.get(name):
            say("no %s line" % name)

    # alternation lists: sticky departments, and all three code shapes
    sticky = short_form = period_mid_line = 0
    for line, kind in zip(lines, kinds):
        if kind != "NEEDED_CLASSES":
            continue
        listed = PASTE_RX["NEEDED_CLASSES"].match(line)
        if listed is None:
            say("line %r was classified as a Still needed list but no longer matches" % line)
            continue
        alts = listed.group("alts").split(" or ")
        for pos, alt in enumerate(alts):
            m = PASTE_ALT.match(alt)
            if not m:
                say("%r is not a (DEPT )?CODE alternative" % alt)
                continue
            if pos == 0 and not m.group("dept"):
                say("the first alternative of %r carries no department" % line)
            if pos and not m.group("dept"):
                sticky += 1
            code = m.group("code")
            if re.match(r"^F\d{2}[A-Z]{2}$", code):
                short_form += 1
            if code.endswith(".") and pos < len(alts) - 1:
                period_mid_line += 1
    if not sticky:
        say("no bare alternative inherits the department before it")
    if not short_form:
        say("no two-digit, two-letter short form (F01AH) in any list")
    if not period_mid_line:
        say("no trailing-period code sits mid-line in front of ' or '")

    # course records: parenthesised units exactly when the grade is IP
    grades = set()
    for n, kind in enumerate(kinds):
        if kind != "CODE_LINE":
            continue
        grade = lines[n + 4] if n + 4 < len(lines) else None
        units = lines[n + 6] if n + 6 < len(lines) else None
        if grade is None or units is None:
            continue                      # a record the truncation cut short
        grades.add(grade)
        if (grade == "IP") != units.startswith("("):
            say("record at line %d: grade %r and units %r disagree about being in progress"
                % (n, grade, units))
    if "B+" not in grades:
        say("no course record carries a B+")
    if "IP" not in grades and not truncated:
        say("no course record is in progress")

    # the long blank runs the collapsed tables leave behind
    runs, run = [], 0
    for line in lines:
        if line == "":
            run += 1
        else:
            runs.append(run)
            run = 0
    runs.append(run)
    if max(runs) < 6:
        say("no run of six blank lines (the longest is %d)" % max(runs))
    if 4 not in runs:
        say("no run of exactly four blank lines")

    if truncated:
        last = [n for n, k in enumerate(kinds) if k == "CODE_LINE"]
        if not last or len(lines) - last[-1] >= 9:
            say("a truncated paste must stop partway through a course record")
        if any(k == "TAB_HEADER" and n > last[-1] for n, k in enumerate(kinds)):
            say("the truncated paste prints something after the record it was cut in")
    return bad


# ---------------------------------------------------------------------------
# PESC transcripts.


def pesc(institution, who, terms):
    L = ["<?xml version='1.0' ?>",
         '<ColTrn:CollegeTranscript xmlns:ColTrn="urn:org:pesc:message:CollegeTranscript:v1.8.0">',
         "  <TransmissionData>",
         "    <Source><Organization><OrganizationName>%s (fictional student %s)</OrganizationName></Organization></Source>"
         % (institution, who),
         "  </TransmissionData>",
         "  <Student>",
         "    <AcademicRecord>"]
    for t in terms:
        L.append("      <AcademicSession>")
        L.append("        <AcademicSessionDetail><SessionName>%s</SessionName></AcademicSessionDetail>" % t.name)
        for c in t.courses:
            parts = c.code.split()
            subject, number = " ".join(parts[:-1]), parts[-1]
            L.append("        <Course><CourseCreditValue>%s</CourseCreditValue>"
                     "<CourseCreditEarned>%s</CourseCreditEarned>"
                     "<CourseAcademicGrade>%s</CourseAcademicGrade>"
                     "<CourseSubjectAbbreviation>%s</CourseSubjectAbbreviation>"
                     "<CourseNumber>%s</CourseNumber>"
                     "<CourseTitle>%s</CourseTitle></Course>"
                     % (c.attempted, c.earned, c.grade, subject, number, title(c.code)))
        L.append("      </AcademicSession>")
    L += ["    </AcademicRecord>", "  </Student>", "</ColTrn:CollegeTranscript>"]
    return "\n".join(L) + "\n"


# ---------------------------------------------------------------------------
# Programs added as data (data/programs/*.json), in Ingest.Catalog's own shape.
# `audit`/`audit_label`/`units` are extra keys this generator uses to print the
# audit's major block; Requirements.FromJSON ignores unknown keys, so the files
# stay loadable.

PROGRAM_SLOTS = {}


def load_program(slug):
    with open(os.path.join(DATA, "programs", "%s.json" % slug)) as fh:
        return json.load(fh)


THEATRE_AST = {
    "program": "theatre-arts-ast",
    "source": "hand-authored test fixture, modelled on https://catalog.foothill.edu/degrees-certificates/theatre-arts-ast/",
    "fetched": "fixture",
    "declared_units": "Major 28",
    "parsed_units": 28,
    "unit_check": "parsed units 28 = declared 28",
    "slots": [
        {"id": "thtr1", "label": "Required: THTR 1", "group": "major", "count": 1,
         "distinct_subjects": False, "codes": ["THTR 1", "THTR 2A"], "units": 4,
         "audit_label": "Intro to Theatre/Dramatic Lit",
         "audit": "1 Class in THTR F001. or F002A"},
        {"id": "thtr20a", "label": "Required: THTR 20A", "group": "major", "count": 1,
         "distinct_subjects": False, "codes": ["THTR 20A"], "units": 4,
         "audit_label": "Acting I",
         "audit": "1 Class in THTR F020A"},
        {"id": "select-1", "label": "Select one performance or production course:", "group": "major",
         "count": 1, "distinct_subjects": False,
         "codes": ["THTR 45A", "THTR 47A", "THTR 49A"], "units": 4,
         "audit_label": "Performance/Technical Theatre Production",
         "audit": "1 Class in THTR F049A or F045A or F047A"},
        {"id": "select-2", "label": "Select 16-18 units from the following:", "group": "major",
         "count": 4, "distinct_subjects": False,
         "codes": ["THTR 20B", "THTR 21A", "THTR 25", "THTR 27", "THTR 40A"], "units": 16,
         "audit_label": "Support Courses: 16-18 units",
         "audit": "4 Classes in THTR F020B or F021A or F025. or F027. or F040A"},
    ],
}

UNDECLARED = {
    "program": "undeclared-ge-only",
    "source": "hand-authored test fixture: a student with no declared major, so the program contributes no slots",
    "fetched": "fixture",
    "declared_units": "Major 0",
    "parsed_units": 0,
    "unit_check": "parsed units 0 = declared 0 (no major: only the Cal-GETC pattern and the degree's 90 units apply)",
    "slots": [],
}

# Audit prose for the two programs that already exist as data.
PROGRAM_AUDIT = {
    "engineering": {
        "chem1a": ("General Chemistry I", "1 Class in CHEM F001A", 5),
        "chem1b": ("General Chemistry II", "1 Class in CHEM F001B", 5),
        "engr10": ("Introduction to Engineering", "1 Class in ENGR F010.", 5),
        "math1a": ("Calculus I", "1 Class in MATH F001A or F01AH", 5),
        "math1b": ("Calculus II", "1 Class in MATH F001B or F01BH", 5),
        "math1c": ("Calculus III", "1 Class in MATH F001C", 5),
        "math1d": ("Calculus IV", "1 Class in MATH F001D", 5),
        "math2a": ("Differential Equations", "1 Class in MATH F002A", 5),
        "phys4a": ("Physics for Scientists & Engineers I", "1 Class in PHYS F004A", 6),
        "phys4b": ("Physics for Scientists & Engineers II", "1 Class in PHYS F004B", 6),
        "phys4c": ("Physics for Scientists & Engineers III", "1 Class in PHYS F004C", 6),
        "select-1": ("Select 15 units from the following",
                     "3 Classes in BIOL F028. or C_S F010. or C_S F001A or C_S F002A or C_S F003A or "
                     "ENGR F011. or F028. or F035. or F037. or F045. or F047. or F006. or F061A or F061B or "
                     "MATH F002B or PHYS F004D", 15),
    },
    "film-television-electronic-media-ast": {
        "comm5": ("Mass Communication", "1 Class in COMM F005.", 5),
        "mdia1": ("Introduction to Film Studies", "1 Class in MDIA F001. or F001H", 4),
        "mdia52": ("Screenwriting for Narrative Media", "1 Class in MDIA F052.", 4),
        "select-1": ("List A: one course from each area", "2 Classes in MDIA F081B or F020.", 8),
        "select-2": ("List B: one course", "1 Class in MDIA F002A or F003.", 4),
        "select-3": ("List C: one course",
                     "1 Class in MDIA F002B or F002C or F005. or F008A or F008B or F011. or F011H or "
                     "F012. or F013. or F030. or F031.", 4),
    },
}


def program_slots(slug):
    """Slot records plus the audit prose for each, for the fixture generator."""
    if slug == "theatre-arts-ast":
        return THEATRE_AST
    if slug == "undeclared-ge-only":
        return UNDECLARED
    doc = load_program(slug)
    prose = PROGRAM_AUDIT[slug]
    for s in doc["slots"]:
        label, audit, units = prose[s["id"]]
        s["audit_label"] = label
        s["audit"] = audit
        s["units"] = units
    return doc


# ---------------------------------------------------------------------------
# Verification of a witness plan against the rules.


def verify_witness(fx, problems):
    cap = fx.cap
    if cap is None:
        problems.append("%s: the record cannot state a unit cap" % fx.slug)
        return
    held = set(fx.held)
    seen_by_term = {}
    for idx, codes in fx.witness:
        term_name, snap = HORIZON[idx]
        total = Fraction(0)
        for code in codes:
            if not offered(code, snap):
                problems.append("%s: %s is not in schedule-%s.json, so it cannot be planned for %s"
                                % (fx.slug, code, snap, term_name))
                continue
            total += sched_units(code)
        if total > cap:
            problems.append("%s: %s is %s units, over the %s-unit cap"
                            % (fx.slug, term_name, total, cap))
        seen_by_term[idx] = set(codes)
    # prerequisites: every declared edge must be stated by the schedule, and the
    # prerequisite must be held or planned in a strictly earlier term
    for later, earlier in fx.notes.get("prerequisite_edges", []):
        text = prereq_text(later)
        number = earlier.split()[-1]
        if earlier not in text and number not in text:
            problems.append("%s: the schedule does not state %s as a prerequisite of %s (%r)"
                            % (fx.slug, earlier, later, text))
        li = [i for i, cs in fx.witness if later in cs]
        ei = [i for i, cs in fx.witness if earlier in cs]
        if not li:
            continue
        if earlier in held:
            continue
        if not ei or min(ei) >= min(li):
            problems.append("%s: %s is planned no earlier than %s, which needs it"
                            % (fx.slug, earlier, later))
    # no course is planned twice, and nothing already held is planned again
    flat = [c for _, cs in fx.witness for c in cs]
    if len(flat) != len(set(flat)):
        problems.append("%s: a course is planned twice" % fx.slug)
    for c in flat:
        if c in held:
            problems.append("%s: %s is already held but appears in the plan" % (fx.slug, c))


def expected_plan(fx):
    cap = fx.cap
    open_slots = []
    for sid, count in fx.open_ge:
        s = GE[sid]
        codes = s["codes"]
        avail = {code: [HORIZON[i][0] for i in range(len(HORIZON))
                        if offered(code, HORIZON[i][1]) and sched_units(code) > 0]
                 for code in codes}
        open_slots.append({
            "id": sid, "label": s["label"], "group": s["group"], "count": count,
            "distinct_subjects": s["distinct"], "codes": codes,
            "offered_in_horizon": sorted(c for c in codes if avail[c]),
            "never_offered_in_horizon": sorted(c for c in codes if not avail[c]),
        })
    prog = program_slots(fx.program)
    for s in prog["slots"]:
        if s["id"] in fx.satisfied:
            continue
        codes = s["codes"]
        avail = {code: [HORIZON[i][0] for i in range(len(HORIZON))
                        if offered(code, HORIZON[i][1]) and sched_units(code) > 0]
                 for code in codes}
        open_slots.append({
            "id": s["id"], "label": s["label"], "group": "major", "count": s["count"],
            "distinct_subjects": s.get("distinct_subjects", False), "codes": codes,
            "offered_in_horizon": sorted(c for c in codes if avail[c]),
            "never_offered_in_horizon": sorted(c for c in codes if not avail[c]),
        })
    for s in fx.theatre_slots:
        codes = s["codes"]
        avail = {code: [HORIZON[i][0] for i in range(len(HORIZON))
                        if offered(code, HORIZON[i][1]) and sched_units(code) > 0]
                 for code in codes}
        open_slots.append({
            "id": s["id"], "label": s["label"], "group": s["group"], "count": s["count"],
            "distinct_subjects": s["distinct_subjects"], "codes": codes,
            "offered_in_horizon": sorted(c for c in codes if avail[c]),
            "never_offered_in_horizon": sorted(c for c in codes if not avail[c]),
            "note": "the same requirement as the program slot above, but read off the audit "
                    "instead of the catalog; PlanReport.programSlots takes this path when the "
                    "target is named \"theatre\"",
        })

    unfillable = [s["id"] for s in open_slots if not s["offered_in_horizon"]]
    forced = {s["id"]: s["offered_in_horizon"][0]
              for s in open_slots if len(s["offered_in_horizon"]) == 1 and s["count"] == 1}

    terms = []
    for idx, codes in fx.witness:
        term_name, snap = HORIZON[idx]
        rows = [{"code": c, "units": float(sched_units(c))} for c in codes]
        terms.append({
            "term": term_name,
            "schedule": "data/schedule-%s.json" % snap,
            "courses": rows,
            "units": float(sum(sched_units(c) for c in codes)),
        })
    planned_units = float(sum(sched_units(c) for _, cs in fx.witness for c in cs))
    remaining = Fraction(90) - fx.earned

    return {
        "fixture": fx.slug,
        "program": fx.program,
        "program_file": "data/programs/%s.json" % fx.program,
        "derived_from": [
            "data/programs/%s.json (the major's slots and counts)" % fx.program,
            "the Cal-GETC slots in requirements.json (what the audit still lists as needed)",
            "data/schedule-*.json (which of a slot's courses are offered, their units and prerequisites)",
            "Capacity.estimateCapacity over foothill.pesc.xml (the per-term unit cap)",
        ],
        "not_derived_from": "the planner's current output; nothing here was read back off a run",
        "units": {
            "degree_units": 90,
            "earned": float(fx.earned),
            "remaining": float(remaining),
            "cap_per_term": float(cap) if cap is not None else None,
            "cap_basis": "heaviest quarter that went well: %s" % ", ".join(fx.well_terms),
            "min_terms_by_units": int(-(-remaining // Fraction(cap))) if cap else None,
        },
        "held": fx.held,
        "slots_already_satisfied": fx.satisfied,
        "slots_open": open_slots,
        "slots_unfillable_in_horizon": unfillable,
        "courses_that_must_appear": forced,
        "prerequisite_order_required": [
            {"before": e, "after": l} for l, e in fx.notes.get("prerequisite_edges", [])
        ],
        "witness_plan": {
            "what_it_is": "one assignment of courses to quarters that satisfies every rule above: "
                          "each course offered that quarter, no quarter over the cap, every "
                          "prerequisite held or taken strictly earlier. The planner may choose a "
                          "different assignment; the invariants above are what must hold.",
            "terms": terms,
            "total_planned_units": planned_units,
            "slots_still_open_after": unfillable + fx.notes.get("still_open_after_witness", []),
        },
        "edge_cases": fx.edge_cases,
        "notes": fx.notes.get("prose", []),
    }


def requirements_json(fx):
    slots = []
    for sid, count in fx.open_ge:
        s = GE[sid]
        slots.append({"codes": s["codes"], "count": count, "distinct_subjects": s["distinct"],
                      "group": s["group"], "id": sid, "label": s["label"]})
    for s in fx.theatre_slots:
        slots.append(s)
    return {"audit_date": "10/24/2026", "slots": slots}


def assumptions_toml(fx):
    L = ["# Fictional student: UCSC courses Foothill's equivalency list might match.",
         "# Nothing here is a ruling; buildRiverAccepting shows what would follow if it were."]
    if not fx.assumptions:
        # Requirements.AssFile reads `assumptions` with reqKey, so the key must be
        # present even when the student transferred nothing.
        L += ["", "assumptions = []"]
        return "\n".join(L) + "\n"
    for a in fx.assumptions:
        L += ["", "[[assumptions]]",
              'ucsc = "%s"' % a["ucsc"],
              'tes = "%s"' % a["tes"],
              "grants_slots = [%s]" % ", ".join('"%s"' % s for s in a["grants_slots"]),
              "equivalent_to = [%s]" % ", ".join('"%s"' % s for s in a["equivalent_to"]),
              'note = "fixture"']
    return "\n".join(L) + "\n"


PREFERENCES = """# A fictional student's planning preferences, for the tests.
# No max_units_per_term: the cap comes from the record (Capacity.estimateCapacity).
unit_cost = 0.01
course_cost = 0.01
double_count_ge_and_major = true

[weights]
writing = 20
math = 20
major = 6
theatre = 6
ge = 2
"""


def area1_complete(fx):
    """Does the audit print the AREA 1 block as COMPLETE? (Both of its slots are met.)"""
    open_ids = {sid for sid, _ in fx.open_ge}
    return not ({"1A", "1B"} & open_ids)


SLOT_TABLE_ORDER = ["1A", "1B", "2", "3-arts", "3-hum", "4", "5-phys", "5-bio", "5-lab", "6",
                    "major-intro", "major-acting", "major-prod", "major-support"]

# Which Ingest.Audit.slotTable label a theatre-arts-ast program slot prints.
THEATRE_LABEL_OF = {"thtr1": "major-intro", "thtr20a": "major-acting",
                    "select-1": "major-prod", "select-2": "major-support"}


def ingest_audit_today(fx):
    """What the Ingest.Audit in this commit does with these two files.

    Recorded so the refactor has an explicit before-picture rather than a
    surprise: every "refused" line below is a hardcoded assumption the planner
    is meant to lose, not a defect in the fixture.
    """
    rows = (len(fx.area1_rows) + len(fx.elective_rows)
            + len(fx.not_counted_rows) + len(fx.in_progress_rows))
    # Labels the audit actually prints, in slotTable's terms.
    printed = {sid for sid, _ in fx.open_ge}
    printed |= {sid for sid in ("1A", "1B") if sid in fx.satisfied}   # met rows carry the label too
    if fx.program == "theatre-arts-ast":
        printed |= {label for pid, label in THEATRE_LABEL_OF.items() if pid not in fx.satisfied}
    missing = [sid for sid in SLOT_TABLE_ORDER if sid not in printed]

    if area1_complete(fx):
        slots = ("refused: no 'AREA 1 - ENGLISH COMMUNICATION  INCOMPLETE' header "
                 "(this student has finished Area 1, so the block prints COMPLETE)")
        rec = ("Area 1 GPA not checkable: Ingest.Audit.reconcile's regex is anchored on an "
               "INCOMPLETE Area 1 header, and this block is COMPLETE. The block unit totals, "
               "class counts and total units applied all reconcile.")
    elif not missing:
        slots = "ok: 14 slots, the whole of Ingest.Audit.slotTable"
        rec = "clean: block unit totals, class counts, total units applied and Area 1 GPA all match"
    else:
        why = ("slotTable names Theatre Arts requirements, and this audit is for a different major"
               if missing[0].startswith("major")
               else "this student has already met that requirement, so the audit does not print its label")
        slots = "refused: slot %s: label not found (%s)" % (missing[0], why)
        rec = "clean: block unit totals, class counts, total units applied and Area 1 GPA all match"
    if fx.web_shape == "paste":
        web = {
            "requirementSlots": "refused: the web paste has no line where a block header and its "
                                "status sit apart, and no fixed-width gutter at all",
            "parseRows": "0 rows: one field per line, so there are no two-space field separators",
            "reconcile": "nothing to reconcile",
            "see": "the fixture's own `web_paste` block says what a parser that could read this "
                   "shape would have to find",
        }
    else:
        web = {
            "requirementSlots": "refused: no 'AREA 1 - ENGLISH COMMUNICATION  INCOMPLETE' header "
                                "(no block header and status share a line in the web shape)",
            "parseRows": "0 rows: one cell per line, so there are no two-space field separators",
            "reconcile": "nothing to reconcile",
        }
    return {
        "note": "observed by running this commit's Ingest.Audit over these files; "
                "'refused' records a limitation of the parser, not of the fixture",
        "audit-layout.txt": {
            "requirementSlots": slots,
            "parseRows": "%d rows" % rows,
            "reconcile": rec,
            "foothillDoc": "builds a PESC document, one session per quarter",
        },
        "audit-web.txt": web,
    }


def paste_expectations(fx):
    """What Ingest.Audit must read out of a web-paste audit once it can read one.

    Derived from the rendered paste itself, so the two cannot drift: everything
    below was recovered from `audit-web.txt` by the same four-phase recognition
    the parser needs (`classify_paste`), not written by hand.

    `parser_reads_it` is the handoff between this fixture and the parser work.
    It is false while `Ingest.Audit` still refuses the web-paste shape, and
    `tabulate/test/InvariantSpec.hs` asserts that refusal -- which is how these
    fixtures are known to fail against today's parser. The task that teaches
    `tabulate/src/Ingest/Audit.hs` the paste shape flips this to true, and the
    same test then holds the parser to every figure below.
    """
    text = paste_audit(fx)
    lines, kinds = classify_paste(text)
    records, partial = [], 0
    for n, kind in enumerate(kinds):
        if kind != "CODE_LINE":
            continue
        if n + 8 >= len(lines):
            partial += 1                      # a record the truncation cut short
            continue
        records.append({"code": lines[n], "title": lines[n + 2], "grade": lines[n + 4],
                        "units": lines[n + 6], "term": lines[n + 8]})
    pick = lambda want: [lines[n] for n, k in enumerate(kinds) if k == want]
    return {
        "note": "what the paste says, recovered from audit-web.txt by the generator's own "
                "four-phase classifier; the parser must agree with it",
        "parser_reads_it": False,
        "why_not": "Ingest.Audit anchors on the printed worksheet's geometry: a block header "
                   "and its status never share a line there, and a course row is one line with "
                   "two-space field separators. A web paste has neither.",
        "lines": len(lines),
        "truncated": bool(fx.paste_truncate_after),
        "trailing_newline": text.endswith("\n"),
        "requirement_blocks": kinds.count("STATUS"),
        "heading_repeats": kinds.count("HEADING_REPEAT"),
        "tab_headers": kinds.count("TAB_HEADER"),
        "course_records": records,
        "records_cut_short": partial,
        "still_needed_lists": pick("NEEDED_CLASSES"),
        "cross_references": pick("NEEDED_SEE"),
        "unparsed_prose": kinds.count("PROSE"),
    }


def fixture_manifest(fx):
    manifest = {
        "fixture": fx.slug,
        "student": "%s %s (fictional)" % (fx.first, fx.last),
        "student_id": fx.sid,
        "degree": fx.degree,
        "major_title": fx.major_title,
        "program": fx.program,
        "program_file": "data/programs/%s.json" % fx.program,
        "program_source": fx.program_kind,
        "files": {
            "audit_layout": "audit-layout.txt",
            "audit_web": "audit-web.txt",
            "requirements": "requirements.json",
            "preferences": "preferences.toml",
            "assumptions": "ucsc-assumptions.toml",
            "foothill_transcript": "foothill.pesc.xml",
            "ucsc_transcript": "ucsc.pesc.xml",
            "expected_plan": "expected-plan.json",
        },
        "horizon": [name for name, _ in HORIZON],
        "edge_cases": fx.edge_cases,
        "web_audit_shape": fx.web_shape,
        "ingest_audit_today": ingest_audit_today(fx),
        "fictional": True,
    }
    if fx.web_shape == "paste":
        manifest["web_paste"] = paste_expectations(fx)
    return manifest


# ---------------------------------------------------------------------------
# The fixtures themselves.


def build():
    fixtures = []

    # -- 1. STEM transfer -------------------------------------------------
    sam = Fixture(
        slug="sam-ortega-stem",
        last="Ortega", first="Sam", sid="99000101",
        degree="AS Transfer Degree - FH",
        major_title="Engineering",
        program="engineering",
        program_kind="data/programs/engineering.json, ingested from the catalog (unchanged by this fixture)",
        terms=[
            Term("Fall 2024", [Course("MATH 48B", "A"), Course("ENGL C1000", "B+"), Course("ETHN 1", "A")]),
            Term("Winter 2025", [Course("MATH 48C", "B"), Course("PHIL 4", "A-"), Course("ANTH 1", "B+")]),
            Term("Spring 2025", [Course("COMM C1000", "A"), Course("BIOL 10", "B")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[("1B", 1), ("3-arts", 1), ("4", 2), ("5-phys", 1), ("5-lab", 1)],
        satisfied={"1A": ["ENGL C1000"], "2": ["MATH 48C"], "3-hum": ["PHIL 4"],
                   "5-bio": ["ANTH 1", "BIOL 10"], "6": ["ETHN 1"]},
        witness=[
            (0, ["MATH 1A", "PHYS 4A"]),            # Winter 2027: 5 + 6 = 11
            (1, ["MATH 1B", "ENGL C1001"]),         # Spring 2027: 5 + 5 = 10
            (2, ["MATH 1C", "CHEM 1A"]),            # Fall 2027:   5 + 5 = 10
            (3, ["MATH 1D", "PHYS 4B"]),            # Winter 2028: 5 + 6 = 11
            (4, ["MATH 2A", "PHYS 4C"]),            # Spring 2028: 5 + 6 = 11
            (5, ["CHEM 1B", "ENGR 10", "MDIA 1"]),  # Fall 2028:   5 + 5 + 4 = 14
            (6, ["ENGR 11", "SOC 1", "ANTH 1L"]),   # Winter 2029: 5 + 5 + 1 = 11
            (7, ["ENGR 35", "ANTH 2A", "ENGR 6"]),  # Spring 2029: 5 + 4 + 4 = 13
        ],
        edge_cases=[
            "a long prerequisite chain: MATH 1A -> 1B -> 1C -> 1D and 2A, with PHYS 4C gated on MATH 1C",
            "6-unit physics classes against a 14-unit cap, so at most two major classes a quarter",
            "the degree's 90 units are not the binding constraint: the slots and the chain are",
            "CHEM 1A's prerequisite is a placement test, which is Prereq.PrCheck, not PrOK",
        ],
        notes={
            "prerequisite_edges": [
                ("MATH 1A", "MATH 48C"), ("MATH 1B", "MATH 1A"), ("MATH 1C", "MATH 1B"),
                ("MATH 1D", "MATH 1C"), ("MATH 2A", "MATH 1C"),
                ("PHYS 4B", "PHYS 4A"), ("PHYS 4C", "PHYS 4A"), ("PHYS 4C", "MATH 1C"),
                ("CHEM 1B", "CHEM 1A"), ("ENGR 11", "MATH 1B"), ("ENGR 35", "PHYS 4A"),
                ("ENGR 6", "MATH 48C"),
            ],
            "prose": [
                "MATH 48C is already held, so the calculus chain can start in the first planned quarter.",
                "MDIA 1 fills Area 3 Arts; it is the only 4-unit option offered in every snapshot.",
                "SOC 1 and ANTH 2A fill Area 4, which needs two different subjects.",
                "ANTH 1L fills the Area 5 lab for 1 unit; CHEM 1A would fill both 5-phys and 5-lab, "
                "which Planner.allowed permits because a lab slot is exempt from the one-slot-per-class rule.",
            ],
        },
    )
    fixtures.append(sam)

    # -- 2. Media / film --------------------------------------------------
    mina = Fixture(
        slug="mina-okafor-media",
        last="Okafor", first="Mina", sid="99000102",
        degree="AS Transfer Degree - FH",
        major_title="Film, Television & Electronic Media for Transfer",
        program="film-television-electronic-media-ast",
        program_kind="data/programs/film-television-electronic-media-ast.json, ingested from the catalog",
        terms=[
            Term("Winter 2025", [Course("MDIA 1", "A"), Course("ENGL C1000", "A-"), Course("PSYC C1000", "B+")]),
            Term("Spring 2025", [Course("COMM 5", "B"), Course("SOC 1", "B+"), Course("COMM C1000", "B+")]),
            Term("Fall 2025", [Course("MATH 48A", "C"), Course("ETHN 2", "B")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[("1B", 1), ("2", 1), ("3-hum", 1), ("5-phys", 1), ("5-bio", 1), ("5-lab", 1)],
        satisfied={"1A": ["ENGL C1000"], "3-arts": ["MDIA 1"], "4": ["PSYC C1000", "SOC 1"],
                   "6": ["ETHN 2"], "comm5": ["COMM 5"], "mdia1": ["MDIA 1"]},
        witness=[
            (0, ["MATH 48B", "ENGL C1001", "MDIA 2A"]),   # Winter 2027: 5 + 5 + 4 = 14
            (1, ["MATH 48C", "MDIA 20", "MDIA 81B"]),     # Spring 2027: 5 + 4 + 4 = 13
            (2, ["CHEM 1A", "BIOL 10", "HUMN 10"]),       # Fall 2027:   5 + 5 + 4 = 14
            (3, ["MDIA 2C"]),                             # Winter 2028: 4
        ],
        edge_cases=[
            "MDIA 52 is a required major slot (mdia52) that NO schedule snapshot offers, "
            "so the slot is provably unfillable inside the horizon and must be reported open, not silently dropped",
            "List A needs two classes from a two-course list, and only one of them (MDIA 81B) is offered in a single quarter",
            "one course fills a GE slot and a major slot at once: MDIA 1 covers Area 3 Arts and the mdia1 slot",
            "a quarter that did not go well (Fall 2025, GPA below 3.0) must not set the unit cap",
            "CHEM 1A fills both Area 5 Physical Sciences and the Area 5 lab",
        ],
        notes={
            "prerequisite_edges": [("MATH 48B", "MATH 48A"), ("MATH 48C", "MATH 48B")],
            "still_open_after_witness": [],
            "prose": [
                "Area 2 is reachable only through the precalculus chain: MATH 48A is held, so 48B then 48C.",
                "mdia52 stays open after every quarter in the horizon. Any plan that reports the major complete "
                "is wrong; any plan that omits the slot from its open list is wrong too.",
                "Fall 2025 earned 9 of 9 units but averaged 2.44, so Capacity.wentWell rejects it and the cap "
                "comes from Spring 2025 (15 units), the heaviest quarter that did go well.",
            ],
        },
    )
    fixtures.append(mina)

    # -- 3. Theatre -------------------------------------------------------
    theatre_audit_slots = [
        {"codes": ["THTR 1", "THTR 2A"], "count": 1, "distinct_subjects": False, "group": "theatre",
         "id": "major-intro", "label": "Major: Intro to Theatre/Dramatic Lit"},
        {"codes": ["THTR 20A"], "count": 1, "distinct_subjects": False, "group": "theatre",
         "id": "major-acting", "label": "Major: Acting I"},
        {"codes": ["THTR 45A", "THTR 47A", "THTR 49A"], "count": 1, "distinct_subjects": False,
         "group": "theatre", "id": "major-prod", "label": "Major: Performance/Technical Theatre Production"},
        {"codes": ["THTR 20B", "THTR 21A", "THTR 25", "THTR 27", "THTR 40A"], "count": 4,
         "distinct_subjects": False, "group": "theatre", "id": "major-support",
         "label": "Major: Support Courses (16-18 units)"},
    ]
    rafa = Fixture(
        slug="rafa-delacroix-theatre",
        last="Delacroix", first="Rafa", sid="99000103",
        degree="AA Transfer Degree - FH",
        major_title="Theatre Arts for Transfer",
        program="theatre-arts-ast",
        program_kind="data/programs/theatre-arts-ast.json, hand-authored for this fixture; the same major "
                     "also appears as group=\"theatre\" slots in requirements.json, so the two paths can be "
                     "compared",
        terms=[
            Term("Fall 2024", [Course("COMM 4", "A-"), Course("MATH 48A", "B+"), Course("ART 4A", "A")]),
            Term("Winter 2025", [Course("MATH 48B", "A"), Course("ART 4B", "B+")]),
            Term("Spring 2025", [Course("THTR 1", "W"), Course("ART 4D", "B")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[(sid, GE[sid]["count"]) for sid in GE_ORDER],
        satisfied={},
        theatre_slots=theatre_audit_slots,
        witness=[
            (0, ["ENGL C1000", "THTR 1", "THTR 20A"]),          # Winter 2027: 5 + 4 + 4 = 13
            (1, ["ENGL C1001", "THTR 20B", "THTR 45A"]),        # Spring 2027: 5 + 4 + 4 = 13
            (2, ["THTR 21A", "THTR 25", "STAT C1000"]),         # Fall 2027:   4 + 4 + 5 = 13
            (3, ["THTR 40A", "CHEM 1A", "ETHN 1"]),             # Winter 2028: 4 + 5 + 4 = 13
            (4, ["MDIA 1", "PHIL 4", "ANTH 1"]),                # Spring 2028: 4 + 4 + 4 = 12
            (5, ["SOC 1", "PSYC C1000"]),                       # Fall 2028:   5 + 5 = 10
        ],
        edge_cases=[
            "the only fixture whose audit today's Ingest.Audit.requirementSlots parses in full: every "
            "one of the fourteen labels in Ingest.Audit.slotTable is still needed, and the slot table "
            "names Theatre Arts requirements and nothing else. This is the regression anchor the "
            "refactor must keep passing",
            "a withdrawal: Spring 2025 earned its units but has a W, so Capacity.wentWell rejects the quarter, "
            "and the course withdrawn from (THTR 1) is the major's first requirement, still open",
            "the same major expressed twice - as audit slots (group \"theatre\") in requirements.json and as "
            "data/programs/theatre-arts-ast.json - must produce the same requirement set",
            "THTR 27 is in the support-course list and is in no schedule snapshot, so the slot's four classes "
            "must come from the four codes that are offered",
            "THTR 47A and THTR 49A need a pre-arranged audition, which Prereq reports as PrCheck: "
            "allowed, but penalised against THTR 45A, which has no prerequisite",
            "THTR 21A is offered in Winter and Fall only and THTR 40A in Winter only, so the four support "
            "courses cannot all be taken in one quarter",
            "courses on the record that satisfy nothing: ART 4A, 4B and 4D are art history, not the "
            "ART 1 or ART 2A the Area 3 Arts list names, and MATH 48A and 48B are below the Area 2 line",
        ],
        notes={
            "prerequisite_edges": [("THTR 20B", "THTR 20A"), ("ENGL C1001", "ENGL C1000")],
            "prose": [
                "THTR 1 was withdrawn from, not passed, so major-intro is still open and THTR 1 may be planned again.",
                "Nothing on the record fills a Cal-GETC slot, so all ten are open and the audit prints all ten.",
                "Area 4 needs two classes from two different subjects: SOC 1 and PSYC C1000.",
                "THTR 21A has no prerequisite; THTR 21B and 21C do, but neither is in the support list.",
                "Area 2 is filled by STAT C1000, whose prerequisite is a placement process rather than a named "
                "course: Prereq reports PrCheck, so the planner may use it but flags it.",
                "CHEM 1A fills Area 5 Physical Sciences and the Area 5 lab at once.",
            ],
        },
    )
    fixtures.append(rafa)

    # -- 4. Undeclared, GE only -------------------------------------------
    jules = Fixture(
        slug="jules-nakamura-undeclared",
        last="Nakamura", first="Jules", sid="99000104",
        degree="AA Transfer Degree - FH",
        major_title="Undeclared",
        program="undeclared-ge-only",
        program_kind="data/programs/undeclared-ge-only.json, hand-authored: a program with no slots at all",
        terms=[
            Term("Winter 2026", [Course("ENGL C1000", "B"), Course("COMM C1000", "B")]),
            Term("Spring 2026", [Course("MATH 48A", "B"), Course("ETHN 5", "A-")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[("1B", 1), ("2", 1), ("3-arts", 1), ("3-hum", 1), ("4", 2),
                 ("5-phys", 1), ("5-bio", 1), ("5-lab", 1)],
        satisfied={"1A": ["ENGL C1000"], "6": ["ETHN 5"]},
        witness=[
            (0, ["ENGL C1001", "MATH 48B"]),      # Winter 2027: 5 + 5 = 10
            (1, ["MATH 48C", "MDIA 1"]),          # Spring 2027: 5 + 4 = 9
            (2, ["CHEM 1A", "HUMN 10"]),          # Fall 2027:   5 + 4 = 9
            (3, ["SOC 1", "ANTH 1"]),             # Winter 2028: 5 + 4 = 9
            (4, ["PSYC C1000"]),                  # Spring 2028: 5
        ],
        edge_cases=[
            "no major at all: the program contributes zero slots, so only the Cal-GETC pattern and the "
            "degree's 90 units remain. Nothing in the planner may assume a major exists",
            "a 10-unit cap, the lowest of any fixture, because the record's best quarter was 10 units",
            "exactly two quarters went well, the minimum Capacity.defaultRules will state a cap from",
            "Area 4 needs two classes from two different subjects, with none held yet",
            "CHEM 1A fills Area 5 Physical Sciences and the Area 5 lab at once",
        ],
        notes={
            "prerequisite_edges": [("ENGL C1001", "ENGL C1000"), ("MATH 48B", "MATH 48A"),
                                   ("MATH 48C", "MATH 48B")],
            "prose": [
                "Every slot here is GE, so the planner's GE beam (Planner.options keeps six options per "
                "GE slot) is the only search path: a fixture that exercises it on its own.",
                "The witness plan leaves no slot open, but 90 degree units are still a long way off: "
                "19 earned plus 42 planned is 61, so River reports the rest as free electives.",
            ],
        },
    )
    fixtures.append(jules)

    # -- 5. In-progress plus transfer credit -------------------------------
    priya = Fixture(
        slug="priya-raman-inprogress",
        last="Raman", first="Priya", sid="99000105",
        degree="AS Transfer Degree - FH",
        major_title="Engineering",
        program="engineering",
        program_kind="data/programs/engineering.json, ingested from the catalog",
        terms=[
            Term("Fall 2025", [Course("MATH 48C", "A"), Course("ENGL C1000", "B+"), Course("ETHN 1", "A-")]),
            Term("Winter 2026", [Course("MATH 1A", "B+"), Course("CHEM 1A", "B"), Course("ANTH 1", "A")]),
            Term("Spring 2026", [Course("COMM C1000", "B+"), Course("MATH 1B", "IP"), Course("PHYS 4A", "IP")]),
        ],
        ucsc_terms=[
            Term("Fall 2023", [Course("WRIT 2", "A", units=5), Course("PHIL 9", "B+", units=5)]),
            Term("Winter 2024", [Course("MATH 19A", "B", units=5)]),
        ],
        assumptions=[
            {"ucsc": "WRIT 2", "tes": "WRITING PROGRAM 2", "grants_slots": ["1B"],
             "equivalent_to": ["ENGL C1001"]},
            {"ucsc": "PHIL 9", "tes": "PHILOSOPHY 9", "grants_slots": ["3-hum"],
             "equivalent_to": ["PHIL 4"]},
            {"ucsc": "MATH 19A", "tes": "MATHEMATICS 19A", "grants_slots": [],
             "equivalent_to": ["MATH 1A"]},
        ],
        open_ge=[("1B", 1), ("3-arts", 1), ("3-hum", 1), ("4", 2)],
        satisfied={"1A": ["ENGL C1000"], "2": ["MATH 48C"], "5-bio": ["ANTH 1"], "6": ["ETHN 1"],
                   "5-phys": ["CHEM 1A"], "5-lab": ["CHEM 1A"],
                   "math1a": ["MATH 1A"], "chem1a": ["CHEM 1A"]},
        witness=[
            (0, ["MATH 1B", "PHYS 4A"]),                  # Winter 2027: 5 + 6 = 11
            (1, ["MATH 1C", "PHYS 4B"]),                  # Spring 2027: 5 + 6 = 11
            (2, ["MATH 1D", "CHEM 1B", "MDIA 1"]),        # Fall 2027:   5 + 5 + 4 = 14
            (3, ["MATH 2A", "PHYS 4C"]),                  # Winter 2028: 5 + 6 = 11
            (4, ["ENGR 10", "ENGR 11", "ANTH 2A"]),       # Spring 2028: 5 + 5 + 4 = 14
            (5, ["ENGR 6", "HUMN 10", "SOC 1"]),          # Fall 2028:   4 + 4 + 5 = 13
            (6, ["ENGR 35", "ENGL C1001"]),               # Winter 2029: 5 + 5 = 10
        ],
        edge_cases=[
            "a non-empty In-progress block in the audit: MATH 1B and PHYS 4A carry grade IP",
            "in-progress work is NOT held (PlanReport.passingCodes takes C or better), so the plan "
            "schedules MATH 1B and PHYS 4A again. That is what the rules say today; a fixture that "
            "pins it so any change to the rule is a visible change, not a silent one",
            "the in-progress quarter attempts 16 units and earns 5, so Capacity.wentWell rejects it "
            "and the cap stays at 14",
            "transfer credit: a populated UCSC transcript plus assumptions, so buildRiver and "
            "buildRiverAccepting differ by 15 units and by the 1B and 3-hum slots",
            "MATH 19A at UCSC is assumed equivalent to MATH 1A, which is already held at Foothill: "
            "an assumption that grants no slot and changes nothing",
        ],
        notes={
            "prerequisite_edges": [
                ("MATH 1B", "MATH 1A"), ("MATH 1C", "MATH 1B"), ("MATH 1D", "MATH 1C"),
                ("MATH 2A", "MATH 1C"), ("PHYS 4B", "PHYS 4A"), ("PHYS 4C", "PHYS 4A"),
                ("PHYS 4C", "MATH 1C"), ("CHEM 1B", "CHEM 1A"), ("ENGR 11", "MATH 1B"),
                ("ENGR 35", "PHYS 4A"), ("ENGR 6", "MATH 48C"), ("ENGL C1001", "ENGL C1000"),
            ],
            "prose": [
                "With the UCSC assumptions applied, slots 1B and 3-hum are granted and ENGL C1001 and "
                "HUMN 10 drop out of the plan; without them the witness plan above is the one to expect.",
                "Earned units are 28 at Foothill: the in-progress quarter contributes only COMM C1000's 5.",
            ],
        },
    )
    fixtures.append(priya)

    # -- 6. Nearly complete ------------------------------------------------
    terrence = Fixture(
        slug="terrence-ngo-nearly-done",
        last="Ngo", first="Terrence", sid="99000106",
        degree="AS Transfer Degree - FH",
        major_title="Film, Television & Electronic Media for Transfer",
        program="film-television-electronic-media-ast",
        program_kind="data/programs/film-television-electronic-media-ast.json, ingested from the catalog",
        terms=[
            Term("Fall 2024", [Course("ENGL C1000", "A"), Course("MDIA 1", "A-"), Course("ETHN 1", "B+")]),
            Term("Winter 2025", [Course("ENGL C1001", "A-"), Course("COMM 5", "B+"), Course("COMM C1000", "A-")]),
            Term("Spring 2025", [Course("MATH 48C", "B+"), Course("PSYC C1000", "A"), Course("SOC 1", "B")]),
            Term("Fall 2025", [Course("MDIA 52", "A", units=4), Course("MDIA 20", "B+"), Course("GEOG 1", "A-")]),
            Term("Winter 2026", [Course("MDIA 81B", "A"), Course("MDIA 2A", "B+"), Course("BIOL 10", "A-")]),
            Term("Spring 2026", [Course("HUMN 10", "A"), Course("ANTH 1L", "A"), Course("CHEM 1A", "B")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[],
        satisfied={"1A": ["ENGL C1000"], "1B": ["ENGL C1001"], "2": ["MATH 48C"],
                   "3-arts": ["MDIA 1"], "3-hum": ["HUMN 10"], "4": ["PSYC C1000", "SOC 1"],
                   "5-phys": ["GEOG 1", "CHEM 1A"], "5-bio": ["BIOL 10"],
                   "5-lab": ["ANTH 1L", "CHEM 1A"], "6": ["ETHN 1"],
                   "comm5": ["COMM 5"], "mdia1": ["MDIA 1"], "mdia52": ["MDIA 52"],
                   "select-1": ["MDIA 20", "MDIA 81B"], "select-2": ["MDIA 2A"]},
        witness=[
            (0, ["MDIA 2C"]),   # Winter 2027: the one remaining List C class
        ],
        edge_cases=[
            "one slot left: the plan is a single class in the first planned quarter, and every later "
            "quarter is empty - River must not pad them with filler",
            "requirements met but the degree's 90 units not: 79 earned plus 4 planned is 83, so the "
            "remaining 7 units are free electives (River.scOther), not a named class",
            "MDIA 52 is on the record but in no schedule snapshot: a held course the schedule cannot "
            "confirm, which must still count as held",
            "every Cal-GETC slot is already satisfied, so requirements.json carries no GE slots at all",
            "two courses satisfy Area 5 Physical Sciences and two satisfy the lab: a slot can be "
            "over-satisfied without becoming an error",
        ],
        notes={
            "prerequisite_edges": [],
            "prose": [
                "MDIA 2C is offered in Winter only, which is why the witness plan uses it; MDIA 2B, 5, "
                "11, 12, 13, 30 and 31 would do as well in the quarters that list them.",
                "The audit prints no Cal-GETC block as still needed, so requirements.json has an empty "
                "slot list. Loading it must not fail.",
            ],
        },
    )
    fixtures.append(terrence)

    # -- 7. The web paste, in full -----------------------------------------
    noor = Fixture(
        slug="noor-velasco-webpaste",
        last="Velasco", first="Noor", sid="99000107",
        degree="AS Transfer Degree - FH",
        major_title="Film, Television & Electronic Media for Transfer",
        program="film-television-electronic-media-ast",
        program_kind="data/programs/film-television-electronic-media-ast.json, ingested from the catalog",
        web_shape="paste",
        terms=[
            Term("Fall 2024", [Course("ENGL C1000", "B+"), Course("MDIA 1", "A"), Course("ETHN 3", "A-")]),
            Term("Winter 2025", [Course("COMM C1000", "A"), Course("MDIA 2A", "B+"), Course("PHIL 4", "B")]),
            Term("Spring 2025", [Course("MDIA 11", "IP"), Course("BIOL 14", "IP")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[("1B", 1), ("2", 1), ("4", 2), ("5-phys", 1), ("5-bio", 1), ("5-lab", 1)],
        satisfied={"1A": ["ENGL C1000"], "3-arts": ["MDIA 1"], "3-hum": ["PHIL 4"],
                   "6": ["ETHN 3"], "mdia1": ["MDIA 1"], "select-2": ["MDIA 2A"]},
        witness=[
            (0, ["ENGL C1001", "CHEM 1A"]),              # Winter 2027: 5 + 5 = 10
            (1, ["STAT C1000", "MDIA 81B", "MDIA 20"]),  # Spring 2027: 5 + 4 + 4 = 13
            (2, ["BIOL 10", "ANTH 2A", "MDIA 2B"]),      # Fall 2027:   5 + 4 + 4 = 13
            (3, ["COMM 5", "PSYC C1000"]),               # Winter 2028: 5 + 5 = 10
        ],
        edge_cases=[
            "audit-web.txt is the shape a Degree Works worksheet arrives in when a student "
            "selects it in a browser and pastes it: every heading printed twice, one field per "
            "line, a tab-separated column header with no table under it, and no geometry at all",
            "both ways a status line repeats its heading: glued straight back on with no "
            "separator, and repeated alone on the following line",
            "all three status phrases, including the in-progress one, whose modal is 'should'",
            "an in-progress requirement: BIOL 14 carries grade IP and its units are "
            "parenthesised, which is the only other signal that it is in progress",
            "a sub-block heading with a colon and no space after it, and another containing "
            "' or ' - which is also what separates the alternatives of a Still needed list",
            "an area heading printed with no space in front of its hyphen, next to five printed "
            "with one",
            "Still needed lists with sticky departments, a two-digit two-letter short form "
            "(MATH F01AH) and trailing-period codes sitting mid-line in front of ' or '",
            "in-progress work is not held, so MDIA 11 leaves the List C slot open and BIOL 14 "
            "leaves Area 5 Biological Sciences open",
        ],
        notes={
            "paste_in_progress": {"5-bio": "BIOL 14"},
            "prerequisite_edges": [("ENGL C1001", "ENGL C1000")],
            "prose": [
                "The audit this fixture models was never printed to PDF, so audit-layout.txt is "
                "the same record rendered the old way, for comparison; audit-web.txt is the one "
                "that matters.",
                "MDIA 52 is offered in no snapshot, so the mdia52 slot stays open after every "
                "quarter in the horizon, as in the other media fixtures.",
                "Spring 2025 is entirely in progress: it attempts 9 units and earns none, so "
                "Capacity.wentWell rejects it and the cap comes from the two 13-unit quarters.",
            ],
        },
    )
    fixtures.append(noor)

    # -- 8. The web paste, cut off partway ---------------------------------
    wren = Fixture(
        slug="wren-castellanos-truncated",
        last="Castellanos", first="Wren", sid="99000108",
        degree="AS Transfer Degree - FH",
        major_title="Film, Television & Electronic Media for Transfer",
        program="film-television-electronic-media-ast",
        program_kind="data/programs/film-television-electronic-media-ast.json, ingested from the catalog",
        web_shape="paste",
        paste_truncate_after="mid-record",
        terms=[
            Term("Winter 2026", [Course("ENGL C1000", "B+"), Course("ETHN 5", "A"), Course("PSYC C1000", "B+")]),
            Term("Spring 2026", [Course("COMM C1000", "A-"), Course("SOC 1", "B+")]),
            Term("Fall 2026", [Course("ANTH 1", "IP"), Course("MDIA 2A", "IP")]),
        ],
        ucsc_terms=[],
        assumptions=[],
        open_ge=[("1B", 1), ("2", 1), ("3-arts", 1), ("3-hum", 1),
                 ("5-phys", 1), ("5-bio", 1), ("5-lab", 1)],
        satisfied={"1A": ["ENGL C1000"], "4": ["PSYC C1000", "SOC 1"], "6": ["ETHN 5"]},
        witness=[
            (0, ["ENGL C1001", "STAT C1000", "MDIA 1"]),  # Winter 2027: 5 + 5 + 4 = 14
            (1, ["MDIA 81B", "MDIA 20", "CHEM 1A"]),      # Spring 2027: 4 + 4 + 5 = 13
            (2, ["COMM 5", "HUMN 10", "BIOL 10"]),        # Fall 2027:   5 + 4 + 5 = 14
            (3, ["MDIA 2A", "MDIA 2B"]),                  # Winter 2028: 4 + 4 = 8
        ],
        edge_cases=[
            "audit-web.txt stops partway through a course record: no trailing newline, nothing "
            "closing the block it was cut in, and no major block at all. A chat paste can end "
            "anywhere, and a parser must emit the half-record as a partial rather than drop it "
            "or refuse the document",
            "the audit therefore shows General Education only, while the fixture's programme "
            "still contributes its six major slots: what the paste does not say is not evidence "
            "that the requirement is gone",
            "an in-progress record is where the cut falls - the grade line survives, the units "
            "and term lines do not",
            "ANTH 1 and MDIA 2A are in progress and so are not held: Area 5 Biological Sciences "
            "and List B are both still open, and the plan takes MDIA 2A again",
        ],
        notes={
            "paste_in_progress": {"5-bio": "ANTH 1"},
            "prerequisite_edges": [("ENGL C1001", "ENGL C1000")],
            "prose": [
                "Two quarters went well, at 14 and 10 units, so the cap is 14.",
                "Everything the audit would have printed after the cut is still true of the "
                "fixture; audit-layout.txt prints the whole of it, which is what makes the pair "
                "useful for testing how much a parser recovers from a partial document.",
            ],
        },
    )
    fixtures.append(wren)

    return fixtures


# ---------------------------------------------------------------------------


def write(path, text):
    with open(path, "w") as fh:
        fh.write(text)
    return path


def main():
    problems = []
    written = []

    # programs added as data
    progdir = os.path.join(DATA, "programs")
    for doc in (THEATRE_AST, UNDECLARED):
        out = json.loads(json.dumps(doc))
        for s in out["slots"]:
            s.pop("audit", None)
            s.pop("audit_label", None)
            s.pop("units", None)
        written.append(write(os.path.join(progdir, "%s.json" % doc["program"]),
                             json.dumps(out, sort_keys=True, separators=(",", ":")) + "\n"))

    for slug in ("engineering", "film-television-electronic-media-ast",
                 "theatre-arts-ast", "undeclared-ge-only"):
        PROGRAM_SLOTS[slug] = program_slots(slug)

    for fx in build():
        verify_witness(fx, problems)
        if fx.cap is None:
            problems.append("%s: no unit cap from the record" % fx.slug)
        d = os.path.join(HERE, fx.slug)
        os.makedirs(d, exist_ok=True)
        write(os.path.join(d, "fixture.json"),
              json.dumps(fixture_manifest(fx), indent=2, sort_keys=True) + "\n")
        write(os.path.join(d, "audit-layout.txt"), layout_audit(fx))
        if fx.web_shape == "paste":
            paste = paste_audit(fx)
            problems.extend(paste_problems(fx.slug, paste, bool(fx.paste_truncate_after)))
            write(os.path.join(d, "audit-web.txt"), paste)
        else:
            write(os.path.join(d, "audit-web.txt"), web_audit(fx))
        write(os.path.join(d, "requirements.json"),
              json.dumps(requirements_json(fx), indent=1, sort_keys=True) + "\n")
        write(os.path.join(d, "preferences.toml"), PREFERENCES)
        write(os.path.join(d, "ucsc-assumptions.toml"), assumptions_toml(fx))
        write(os.path.join(d, "foothill.pesc.xml"),
              pesc("Foothill College", "%s %s" % (fx.first, fx.last), fx.terms))
        write(os.path.join(d, "ucsc.pesc.xml"),
              pesc("University of California, Santa Cruz", "%s %s" % (fx.first, fx.last), fx.ucsc_terms))
        write(os.path.join(d, "expected-plan.json"),
              json.dumps(expected_plan(fx), indent=2, sort_keys=True) + "\n")
        written.append(d)
        print("%-28s cap=%-5s earned=%-5s applied=%-5s area1 GPA=%s"
              % (fx.slug, fx.cap, fx.earned, fx.applied, f2(fx.area1_gpa)))

    if problems:
        print("\nFIXTURES ARE INCONSISTENT:", file=sys.stderr)
        for p in problems:
            print("  " + p, file=sys.stderr)
        return 1
    print("\n%d fixture directories and 2 program files written." % (len(written) - 2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
