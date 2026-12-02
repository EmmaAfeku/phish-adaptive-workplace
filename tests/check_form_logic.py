# check_form_logic.py: evaluates the form's error-profile calculations in Python and compares them
# with the profile written by R (recompute_profile in 04_analysis/functions.R).
# Use: python3 tests/check_form_logic.py FORM.xlsx PROFILES.csv CODEBOOK.csv
# PROFILES.csv needs form_order, resp_e01..resp_e24 and profile_key (see tests/make_profile_cases.R).
# Every row must match before the form goes to the field.
import re, sys, csv, random, openpyxl
form, export, codebook = sys.argv[1], sys.argv[2], sys.argv[3]
ws = openpyxl.load_workbook(form)["survey"]
hdr = [c.value for c in ws[1]]
rows = [dict(zip(hdr, [c.value for c in r])) for r in ws.iter_rows(min_row=2)]
calcs = [(r["name"], r["calculation"]) for r in rows if r["type"] == "calculate"]
targets = {"m_", "fa", "sc_", "rk_", "sel_", "cat_str", "cat_part", "profile_key"}
calcs = [(n, c) for n, c in calcs if any(n.startswith(t) or n == t for t in targets)]
def py(expr):
    e = re.sub(r"\$\{(\w+)\}", r"v['\1']", expr)
    e = e.replace("string-length(", "strlen(").replace("if(", "IF(")
    e = re.sub(r"(?<![!<>=])=(?!=)", "==", e)
    return e
IF = lambda c, a, b: a if c else b
strlen = len
substr = lambda s, a, b: s[int(a):int(b)]
concat = lambda *a: "".join(str(x) for x in a)
code = [(n, compile(py(c), n, "eval")) for n, c in calcs]
FORM = {r['email_id']: r['form'] for r in csv.DictReader(open(codebook))}
X = list(csv.DictReader(open(export)))
bad = 0
for r in X:
    pre = "A" if r["form_order"] == "A_first" else "B"
    v = {}
    for k, val in r.items():
        if k.startswith("resp_"):
            e = k[5:]
            v["pre_" + e] = val if FORM[e] == pre else ""
    for n, c in code: v[n] = eval(c)
    if v["profile_key"] != r["profile_key"]: bad += 1; print("MISMATCH R:", r["profile_key"], "form:", v["profile_key"])
print(f"{len(X)} answer patterns: {len(X)-bad} match, {bad} mismatch")
sys.exit(1 if bad else 0)
