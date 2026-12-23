# ============================================================================
# NCA Assistant - regenerate the IQ/OQ/PQ protocol tables
# ============================================================================
# Rebuilds the test tables, the traceability matrix and the summary counts of
# validation/NCA_Assistant_IQOQPQ.docx from validation_results.csv of a passing
# run, so the protocol lists exactly the tests validation.R defines.
#
# Run from the project root, after a green run of validation/validation.R:
#   /usr/bin/python3 validation/make_iqoqpq.py
# Requires python-docx. Section 3 is rebuilt between the "Execute:" paragraph
# and the "4. Manual Tests" heading; everything else in the document is kept.
# ============================================================================
import copy, csv, re, docx
P = "validation/NCA_Assistant_IQOQPQ.docx"
d = docx.Document(P)
rows = list(csv.DictReader(open("validation/validation_results.csv", encoding="utf-8")))
auto = [r for r in rows if r["Result"] != "SKIP"]
man  = [r for r in rows if r["Section"] == "MAN"]
# DOC-05 checks that the counts in this protocol equal the run, so it cannot pass before
# the protocol has been regenerated; IQ-REL-02 compares local package versions to renv.lock
assert all(r["Result"] == "PASS" for r in auto if r["ID"] not in ("DOC-05", "IQ-REL-02")), "reference run must pass"
V = re.search(r'^APP_VERSION <- "([^"]+)"', open("app.R", encoding="utf-8").read(), re.M).group(1)

def set_text(par, text):
    if not par.runs: par.add_run(text); return
    par.runs[0].text = text
    for r in par.runs[1:]: r.text = ""
def set_cell(c, text): set_text(c.paragraphs[0], text)
def para(start):
    h = [p for p in d.paragraphs if p.text.startswith(start)]; assert len(h) == 1, start; return h[0]
def table_after(par):
    """The first table after a paragraph; tables are found by heading, not by position"""
    el = par._p.getnext()
    while not el.tag.endswith("}tbl"): el = el.getnext()
    return [t for t in d.tables if t._tbl is el][0]

def fill(table, data):
    """Keep header + first data row as template; one row per item."""
    tpl = copy.deepcopy(table.rows[1]._tr)
    for r in list(table.rows)[1:]: table._tbl.remove(r._tr)
    for vals in data:
        tr = copy.deepcopy(tpl); table._tbl.append(tr)
        row = table.rows[-1]
        for c, v in zip(row.cells, vals): set_cell(c, v)

cls = {"CRITICAL": "CRIT", "SUPPORTIVE": "SUPP"}
def test_rows(sec): return [[r["ID"], r["Test"], r["Method"], r["Expected"], r["URS_Ref"], cls.get(r["Class"], r["Class"]), ""]
                            for r in auto if r["Section"] == sec]

# --- Front matter ---------------------------------------------------------------
set_text(para("NCA Assistant v"), f"NCA Assistant v{V}")
for p in d.paragraphs[:6]:
    if "adapt for local use" in p.text:
        set_text(p, f"Approved Baseline (v{V}) - adapt for local use")
# the running header carries the version too, and drifted to v1.2 once
for sec in d.sections:
    for hp in sec.header.paragraphs:
        if "IQ/OQ/PQ Protocol" in hp.text:
            set_text(hp, f"NCA Assistant v{V} - IQ/OQ/PQ Protocol")
set_text(para("This protocol defines"),
  f"This protocol defines the IQ, OQ, and PQ procedures for NCA Assistant v{V}. Execute: Rscript validation/validation.R "
  "from the project root. The test tables below list every automated test with the method, expected result, URS "
  f"reference and classification exactly as defined in validation.R ({len(auto)} automated, {len(man)} manual). "
  "Record the outcome of your own run in the Result column, or attach validation_results.csv.")
for r in d.tables[0].rows:
    if r.cells[0].text == "Status": set_cell(r.cells[1], f"Approved Baseline (v{V})")
    if r.cells[0].text == "Date": set_cell(r.cells[1], "December 2026")

set_text(para("Release v"),
  f"Release v{V} corrects the findings of a review of v2.0.1 and adds validation section AUD3 (AUD3-01 to AUD3-14: 11 CRITICAL, "
  "3 SUPPORTIVE). Results change in three cases: bioequivalence runs that are now refused (a subject ID with data for both "
  "treatments under a parallel design, a blank Period, Treatment or Sequence cell, and under FDA RSABE a sequence label that does "
  "not fit the treatments), dose proportionality when subjects have several profiles (random subject effect), and AUCtau when "
  "values below the LLOQ follow the last measurable concentration before the end of the dosing interval. All other NCA, "
  "bioequivalence and sample-size results are those of v2.0.1, as the unchanged reference tests show. No URS requirement IDs were "
  "added or removed (96 requirements, all 96 covered by automated tests). Earlier change assessments remain in git history and the "
  "app's Version History.")
set_text(para("What changed in v"),
  f"What changed in v{V}: R/pipeline.R (design detection, blank design cells, AUCtau), R/designs.R (refusals), R/be_analysis.R "
  "(dose and sequence checks), R/data_quality.R, R/utils.R (dose proportionality, dose panel), R/export_record.R (reserved file "
  "names, single-subject checks and exclusions, figure caption, settings schema 1.5.0), R/gxp_audit.R and R/gxp_sign.R (reading "
  "the audit trail), R/mod_data_upload.R, R/mod_path_multi_nca.R and R/mod_path_single_nca.R, R/mod_methods.R and "
  "R/mod_data_guide.R (text), app.R (page title and language, APP_VERSION, Version History), CLAUDE.md, READMEs, manual, URS, "
  "validation.R, release manifest and protocol.")
set_text(para("Existing tests touched in v"),
  f"Existing tests touched in v{V}: EXP-VR-02 checks APP_VERSION {V}, EXC-05 expects settings schema 1.5.0, DOC-05 reads the "
  "renamed manual, and IQ-REL-01 checks the new release manifest. The 14 new tests were also run on the code of v2.0.1, where each "
  "of them fails. No test was removed and no stored reference result was changed.")
set_text(para("3. Operational/Performance Qualification"), "3. Operational/Performance Qualification - Automated Tests")

env = table_after(para("1.1 Test Environment"))
names = [r.cells[0].text for r in env.rows]
tpl = env.rows[names.index("digest")]._tr
for extra in [e for e in ["replicateBE (validation only)", "shiny", "Validation script SHA-256",
                          "shinymanager (controlled mode)", "DBI, RSQLite (controlled mode)",
                          "Controlled-mode test server and directory"] if e not in names]:
    new = copy.deepcopy(tpl); env.rows[names.index("Executed by")]._tr.addprevious(new)
    set_cell([x for x in env.rows if x._tr is new][0].cells[0], extra)

set_text([p for p in d.paragraphs if " tests: R version" in p.text][0], f"{sum(r['Section']=='IQ' for r in auto)} tests: R version, required packages, that every source file parses, and that the installed files and package versions match the release manifest and lockfile.")
fill(table_after(para("2. Installation Qualification")), test_rows("IQ"))

# --- Section 3: rebuild subsections ---------------------------------------------------
sections = [("DAT", "Data Handling (OQ)"), ("NCA", "NCA (OQ/PQ)"), ("BE", "Bioequivalence (OQ/PQ)"),
            ("OQ-NEW", "Half-Life Overrides (OQ)"), ("PWR", "Power and Sample Size (OQ)"),
            ("EXP", "Export and Reproducibility (OQ)"), ("UI", "Usability and Code Quality (OQ)"),
            ("VIZ", "Visualization (OQ)"), ("REG", "Correctness Regressions (OQ/PQ)"),
            ("REP", "Replicate Designs (OQ/PQ)"), ("REC", "Analysis Records (PQ)"),
            ("CONV", "ADNCA Conversion (OQ)"), ("REV", "First Adversarial Review (OQ)"),
            ("REV2", "Second Review, Part 1 (OQ)"), ("REV3", "Second Review, Part 2 (OQ)"), ("REV4", "Statistical Audit (OQ/PQ)"),
            ("PAUC", "Partial AUC (OQ/PQ)"), ("REL", "Release Review v1.5.0 (OQ/PQ)"),
            ("MRV", "Manual Review 1.7 (OQ/PQ)"), ("GXP", "Controlled Mode (OQ/PQ)"),
            ("ADV", "Adversarial Audit v1.8.0 (OQ/PQ)"),
            ("DSR", "Data and Statistics Review (OQ/PQ)"),
            ("EXM", "Example Datasets (OQ)"), ("HLF", "Half-Life Quality Flags (OQ/PQ)"),
            ("EXC", "Exclusions with a Reason (OQ/PQ)"), ("ARV", "Adversarial Review of the App (OQ/PQ)"),
            ("XO2", "2x2x2 Crossover Bioequivalence (OQ/PQ)"),
            ("PAR", "Parallel-Group Bioequivalence (OQ/PQ)"), ("COV", "Covariate Adjustment (OQ/PQ)"),
            ("RSA", "FDA Reference-Scaled Bioequivalence (OQ/PQ)"), ("ABL", "EMA Expanding Limits (OQ/PQ)"),
            ("GLD", "BE Run and Record (OQ/PQ)"), ("AUD", "Statistical, Code and Stability Audit v1.9.1 (OQ/PQ)"),
            ("AUD2", "Multi-Perspective Regulatory, Statistical and Code Audit v2.0.0 (OQ/PQ)"),
            ("AUD3", "Review of v2.0.1 (OQ/PQ)"),
            ("DOC", "Text Matches the Code (OQ)")]
known = {s for s, _ in sections} | {"IQ", "MAN"}
assert {r["Section"] for r in rows} <= known, {r["Section"] for r in rows} - known

body = d.element.body
start = para("Execute: Rscript validation/validation.R")._p
end = para("4. Manual Tests")._p
heading_tpl = copy.deepcopy(para("3.1 ")._p)
table_tpl = copy.deepcopy(table_after(para("3.1 "))._tbl)
blank_tpl = copy.deepcopy(start.getnext()) if start.getnext().tag.endswith("}p") and not "".join(start.getnext().itertext()).strip() else None
el = start.getnext()
while el is not end:
    nxt = el.getnext(); body.remove(el); el = nxt
for k, (sec, title) in enumerate(sections, 1):
    data = test_rows(sec)
    h = copy.deepcopy(heading_tpl); end.addprevious(h)
    hp = [p for p in d.paragraphs if p._p is h][0]
    set_text(hp, f"3.{k} {title} ({len(data)} tests)")
    t = copy.deepcopy(table_tpl); end.addprevious(t)
    fill([x for x in d.tables if x._tbl is t][0], data)
    if blank_tpl is not None: end.addprevious(copy.deepcopy(blank_tpl))

# --- Manual tests, traceability, summary --------------------------------------------
tables = d.tables
man_t = [t for t in tables if len(t.columns) > 2 and t.rows[0].cells[2].text == "Procedure"][0]
fill(man_t, [[r["ID"], r["Test"], r["Method"], r["Expected"], r["URS_Ref"], "", ""] for r in man])

src = open("validation/validation.R", encoding="utf-8").read()
urs_all = (["URS-GEN-01"] + [f"URS-GEN-0{i}" for i in range(3,10)] + [f"URS-DAT-0{i}" for i in range(1,10)] +
           [f"URS-NCA-{i:02d}" for i in range(1,16)] + [f"URS-BE-{i:02d}" for i in range(1,16)] +
           [f"URS-PWR-0{i}" for i in range(1,7)] + [f"URS-EXP-0{i}" for i in range(1,10)] +
           [f"URS-UI-0{i}" for i in range(1,6)] + [f"URS-VIZ-0{i}" for i in range(1,10)] +
           [f"URS-GXP-{i:02d}" for i in range(1,21)])
def refs(r): return [x.strip() for x in r["URS_Ref"].split(",")]
tr_rows = []
for u in urs_all:
    a = [r["ID"] for r in auto if u in refs(r)]; m = [r["ID"] for r in man if u in refs(r)]
    assert a or m, u
    tr_rows.append([u, ", ".join(a) if a else "-", ", ".join(m) if m else "-", str(len(a) + len(m))])
trace = [t for t in tables if t.rows[0].cells[0].text == "URS ID"][0]
fill(trace, tr_rows)

summ = [t for t in tables if t.rows[0].cells[0].text == "Metric"][0]
fill(summ, [["Total tests", str(len(rows))], ["Automated", str(len(auto))],
            ["  of which CRITICAL", str(sum(r["Class"] == "CRITICAL" for r in auto))],
            ["  of which SUPPORTIVE", str(sum(r["Class"] == "SUPPORTIVE" for r in auto))],
            ["Manual", str(len(man))], ["URS requirements covered", f"{len(urs_all)}/{len(urs_all)}"]])
d.save(P)
print("saved", len(rows), len(auto), len(man))
