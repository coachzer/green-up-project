"""Recompute gnr_* and coll_* from the raw workbooks in exact arithmetic and compare every cell.
usage: check_collection.py [--data DIR] [--verbose] [--write-baseline]
Exits 1 if the differences are not exactly those listed in baseline_collection.txt.
"""

import argparse
import collections
import csv
import re
import sys
from decimal import Decimal
from fractions import Fraction as F
from pathlib import Path

from workbooks import CSV_DIR, load

BASELINE = Path(__file__).with_name("baseline_collection.txt")
ISSUES = []
ap = argparse.ArgumentParser()
ap.add_argument("--data", default=str(CSV_DIR))
ap.add_argument("--verbose", action="store_true")
ap.add_argument("--write-baseline", action="store_true")
A = ap.parse_args() if __name__ == "__main__" else ap.parse_args([])
TOL = F(1, 10**6)
CODES = {
    "02 01 07",
    "03 01 01",
    "03 01 05",
    "03 01 99",
    "03 03 01",
    "03 03 08",
    "15 01 01",
    "15 01 03",
    "17 02 01",
    "19 12 01",
    "19 12 07",
    "20 01 01",
    "20 01 37*",
    "20 01 38",
    "20 03 07",
}


def norm_code(v):
    return re.sub(r"\s+", " ", str(v).replace("\xa0", " ")).strip() if v is not None else ""


def inscope(c):
    return c in CODES or (re.match(r"03 01 \d", c) and not c.startswith("03 01 04"))


RN = {
    1: "POMURSKA",
    2: "PODRAVSKA",
    3: "KOROŠKA",
    4: "SAVINJSKA",
    5: "ZASAVSKA",
    6: "POSAVSKA",
    7: "JUGOVZHODNA SLOVENIJA",
    8: "OSREDNJESLOVENSKA",
    9: "GORENJSKA",
    10: "PRIMORSKO-NOTRANJSKA",
    11: "GORIŠKA",
    12: "OBALNO-KRAŠKA",
}
ODD = collections.Counter()  # non numeric cells / odd regions / categories


def norm_region(v):
    s = norm_code(v).upper()
    if s == "":
        return "NA"
    if re.fullmatch(r"\d+(\.0)?", s):
        return RN.get(int(float(s)), "?" + s)
    s = re.sub(r"^\d+\s+", "", s)
    s = {
        "OBALNOKRAŠKA": "OBALNO-KRAŠKA",
        "PRIMORSKONOTRANJSKA": "PRIMORSKO-NOTRANJSKA",
        "JUGOVZHODNASLOVENIJA": "JUGOVZHODNA SLOVENIJA",
    }.get(s, s)
    if s not in RN.values():
        ODD["region " + s] += 1
    return s


def num(v, ctx):
    if v is None or (isinstance(v, str) and v.strip() == ""):
        return F(0)
    try:
        return F(Decimal(str(v).strip()))
    except Exception:
        ODD[f"nonnumeric {ctx} {v!r}"] += 1
        return F(0)


_c = {}


def book(p):
    if p not in _c:
        _c[p] = list(load(p).items())
    return _c[p]


def table(p, i, prefix_rows=True):
    """-> header strings (merged headers filled), data rows, sheet name. Header row = one with SKD/Leto first cells"""
    n, rows = book(p)[i]
    h = next(k for k, r in enumerate(rows) if norm_code(r[0]).upper() in ("LETO", "MATIČNA ŠTEVILKA"))
    e = h + 1
    while rows[e][0] is None:
        e += 1
    H = []
    last = ""
    for j in range(len(rows[h])):
        if rows[h][j] is not None:
            last = norm_code(rows[h][j])
        H.append(
            re.sub(
                r"\s+",
                " ",
                " ".join([last] + [norm_code(rows[k][j]) for k in range(h + 1, e) if rows[k][j] is not None]),
            ).strip()
        )
    return H, rows[e:], n


def col(H, pat):
    m = [j for j, x in enumerate(H) if re.search(pat, x, re.IGNORECASE)]
    assert len(m) == 1, (pat, m, H)
    return m[0]


G = {
    2016: "2016 data/2016_generation.xls",
    2017: "2017 data/2017_generation.xlsx",
    2018: "2018 data/ODP_2018_objava21122020.xlsx",
    **{y: f"{y} data/podatki LP ODP-nastajanje {y}.xlsx" for y in range(2019, 2024)},
    2024: "2024 data/podatki ODP-nastajanje 2024.xlsx",
}
C = {
    2016: "2016 data/2016_collection.xls",
    2017: "2017 data/2017_collection.xlsx",
    2018: "2018 data/ODP_Z_2018_objava21122020.xlsx",
    2019: "2019 data/ODP_Z_2019_objava_21122020.xlsx",
    **{y: f"{y} data/podatki LP ODP-zbiranje {y}.xlsx" for y in range(2020, 2024)},
    2024: "2024 data/podatki ODP-zbiranje 2024.xlsx",
}
YEAR_BAD = collections.Counter()


def rows_of(p, i, y, report=None):
    H, D, n = table(p, i)
    cc = col(H, r"^(ŠT\. ODPADKA|Številka odpadka)")
    rc = [j for j, x in enumerate(H) if re.search(r"REGIJA", x, re.IGNORECASE)]
    out = []
    for r in D:
        if all(v is None for v in r):
            continue
        if H[0].upper() == "LETO":
            if str(r[0]).strip() != str(y):
                YEAR_BAD[(p, n, "year " + str(r[0]))] += 1
            if report and norm_code(r[1]) != report:
                YEAR_BAD[(p, n, "report " + str(r[1]))] += 1
                continue
        c = norm_code(r[cc])
        if not inscope(c):
            continue
        out.append((c, norm_region(r[rc[0]]) if rc else None, r))
    return H, out


def add(d, k, **kw):
    e = d.setdefault(k, collections.defaultdict(F))
    for a, b in kw.items():
        e[a] += b / 1000


CATS = collections.Counter()


def expected(strict_report=True):
    X = {
        f: {}
        for f in (
            "gnr",
            "coll_storage",
            "coll_received",
            "coll_management",
            "coll_municipal_collected",
            "coll_municipal",
        )
    }
    # ---------- generation
    for y, p in G.items():
        d = X["gnr"]
        if y <= 2018:
            H, T = rows_of(p, 0, y)
            s, g, e = (
                col(H, r"^SKLADIŠČENA.*01\.01\."),
                col(H, r"^KOLIČINA ODPADKOV, NASTALIH"),
                col(H, r"^SKLADIŠČENA.*31\.12\."),
            )
            tot = [j for j, x in enumerate(H) if x.startswith("SKUPAJ")]
            name_col = col(H, r"^NAZIV( IN NASLOV)?$")
            home = collections.defaultdict(set)
            for c, r, v in T:
                home[norm_code(v[name_col]), c].add(r)
                S, Gn, E = num(v[s], "g"), num(v[g], "g"), num(v[e], "g")
                add(
                    d,
                    (y, r, c),
                    total_waste_generated_stored=num(v[tot[0]], "g") if tot else S + Gn,
                    temporarily_stored_start_year=S,
                    generated_in_the_year=Gn,
                    temporarily_stored_end_year=E,
                )
            H, T = rows_of(p, 1, y)
            q, k = col(H, r"^KOLIČINA ODPADKOV ODDANA"), col(H, r"RAVNANJ[EA]\b(?!.*POSTOPEK)")
            name_col = col(H, r"^NAZIV( IN NASLOV)?$")
            for c, r, v in T:
                # a company's management row follows its generation row when the two tables name different regions
                known = home.get((norm_code(v[name_col]), c), set())
                if y == 2016 and r not in known:
                    if len(known) != 1:
                        ODD[f"{y} no single generation region"] += 1
                    else:
                        r = next(iter(known))
                cat = str(v[k]).strip()
                CATS[("gen", y, cat)] += 1
                Q = num(v[q], "g")
                a = cat[:1]
                name = {
                    "1": "waste_treated_by_original_generator",
                    "2": "waste_transferred_for_treatment_in_RS",
                    "3": "waste_sent_for_treatment_EU",
                    "4": "waste_sent_for_treatment_outside_EU",
                }[a]
                add(d, (y, r, c), **{name: Q})
                if a != "1":
                    add(d, (y, r, c), total_waste_given_away=Q)
        else:
            H, T = rows_of(p, 0, y, "ODP-nastajanje")
            m = dict(
                total_waste_generated_stored=r"^Odpadki skupaj",
                temporarily_stored_start_year=r"skladiščeni.*1\. ?1\.\d{4}",
                generated_in_the_year=r"^Odpadki,? nastali",
                temporarily_stored_end_year=r"31\.12\.",
                waste_treated_by_original_generator=r"obdelal sam",
                waste_transferred_for_treatment_in_RS=r"drugim osebam",
                waste_sent_for_treatment_EU=r"članice EU",
                waste_sent_for_treatment_outside_EU="izven EU",
            )
            m["temporarily_stored_start_year"] = r"na dan 1\.1\."
            J = {a: col(H, b) for a, b in m.items()}
            for c, r, v in T:
                z = {a: num(v[j], "g") for a, j in J.items()}
                z["total_waste_given_away"] = (
                    z["waste_transferred_for_treatment_in_RS"]
                    + z["waste_sent_for_treatment_EU"]
                    + z["waste_sent_for_treatment_outside_EU"]
                )
                add(d, (y, r, c), **z)
    # ---------- collection
    for y, p in C.items():
        rep = "ODP-zbiranje" if strict_report else None
        if y <= 2022:
            H, T = rows_of(p, 0, y, rep)
            s, e = col(H, r"na dan 1\.1\."), col(H, r"na dan 31\.12\.")
            for c, r, v in T:
                S, E = num(v[s], "s"), num(v[e], "s")
                add(
                    X["coll_storage"],
                    (y, r, c),
                    waste_stored_start_year=S,
                    waste_stored_end_year=E,
                    waste_stored_change=E - S,
                )
        i = 0 if y >= 2023 else 1
        H, T = rows_of(p, i, y, rep)
        N = [
            "waste_from_producers_no_record",
            "waste_from_producers_with_record",
            "waste_from_collectors_RS",
            "waste_from_processors_RS",
        ]
        if y <= 2019:
            q, k = col(H, "^KOLIČINA ZBRANIH"), col(H, "^ZBRANO OD")
            smp = [v for _, _, v in T][:200]
            if sum(isinstance(v[q], str) and not re.fullmatch(r"[\d.]*", v[q].strip()) for v in smp) > 100:
                ODD[f"{y} received: headers of qty/source swapped in raw"] += 1
                q, k = k, q
            for c, r, v in T:
                cat = str(v[k]).strip()
                CATS[("recv", y, cat)] += 1
                Q = num(v[q], "r")
                a = cat.lower()
                n = (
                    N[0]
                    if "prepu" in a
                    else N[1]
                    if "oddano" in a
                    else N[2]
                    if "zbiralc" in a or "zbiralec" in a
                    else N[3]
                    if "obdelave" in a
                    else None
                )
                assert n, cat
                add(X["coll_received"], (y, r, c), total_waste_collected=Q, **{n: Q})
        else:
            J = dict(
                zip(N, [col(H, "brez evid"), col(H, r"\bz evid"), col(H, "od zbiralcev"), col(H, "od izvajalcev")])
            )
            for c, r, v in T:
                z = {a: num(v[j], "r") for a, j in J.items()}
                add(X["coll_received"], (y, r, c), total_waste_collected=sum(z.values()), **z)
        M = [
            "waste_handed_to_collectors_RS",
            "waste_delivered_to_operators_RS",
            "waste_sent_to_EU",
            "waste_sent_to_non_EU",
        ]
        i = {2016: 2, 2017: 2}.get(y, 4)
        H, T = rows_of(p, i, y, rep)
        if y <= 2019:
            q, k = col(H, "^ODDANA KOL"), col(H, "^ODDANO KOMU")
            for c, r, v in T:
                cat = str(v[k]).strip()
                CATS[("mgmt", y, cat)] += 1
                Q = num(v[q], "m")
                a = cat.lower()
                n = (
                    M[0]
                    if "zbiralec" in a
                    else M[1]
                    if "obdelave" in a
                    else M[3]
                    if "izven" in a or "zunaj" in a or "ni član" in a
                    else M[2]
                    if "članica eu" in a
                    else None
                )
                assert n, (y, cat)
                add(X["coll_management"], (y, r, c), total_waste_given_away=Q, **{n: Q})
        else:
            J = dict(zip(M, [col(H, "zbiralcem v RS"), col(H, "izvajalcem"), col(H, "članice EU"), col(H, "izven EU")]))
            w = [j for j, x in enumerate(H) if "skladišče zbiralca" in x]
            for c, r, v in T:
                z = {a: num(v[j], "m") for a, j in J.items()}
                add(
                    X["coll_management"],
                    (y, r, c),
                    total_waste_given_away=sum(z.values()),
                    _warehouse=num(v[w[0]], "m") if w else F(0),
                    **z,
                )
        if y >= 2018:
            i = {2018: 3, 2019: 3, 2020: 3, 2021: 3, 2022: 3, 2023: 3, 2024: 3}[y]
            H, T = rows_of(p, i, y, rep)
            q, k = col(H, r"^SKUPNA KOL|po občini izvora"), col(H, "naziv občine")
            for c, _, v in T:
                m = norm_code(v[k]).upper() or "NA"
                add(X["coll_municipal_collected"], (y, m, c), waste_by_municipality=num(v[q], "mc"))
                add(X["coll_municipal"], (y, m, c), total_waste_collected=num(v[q], "mc"))
    return X


def readcsv(f):
    rows = list(csv.DictReader(open(f"{A.data}/{f}_combined.csv", encoding="utf-8-sig")))
    meas = [
        c
        for c in rows[0]
        if c
        not in ("year", "statistical_region", "waste_code", "type_of_waste", "waste_category", "name_of_municipality")
    ]
    d = {}
    dup = collections.Counter()
    lab = []
    for r in rows:
        tail = re.search(r"\((\d\d \d\d \d\d\*?)\)$", r["type_of_waste"])
        c = r.get("waste_code") or (tail and tail[1])
        if not tail or tail[1] != c:
            lab.append((r["year"], c, r["type_of_waste"]))
        k = (int(r["year"]), r.get("name_of_municipality") or r["statistical_region"], c)
        dup[k] += 1
        e = d.setdefault(k, {m: F(0) for m in meas})
        for m in meas:
            e[m] += F(Decimal(r[m])) if r[m] not in ("NA", "") else F(0)
    return meas, d, {k: n for k, n in dup.items() if n > 1}, lab, rows


def compare(f, X, V):
    meas, d, dup, lab, _ = V
    bad = 0
    res = []
    for y in sorted({k[0] for k in d} | {k[0] for k in X}):
        a = {k: v for k, v in X.items() if k[0] == y}
        b = {k: v for k, v in d.items() if k[0] == y}
        miss = set(a) - set(b)
        extra = set(b) - set(a)
        n = ok = 0
        mx = F(0)
        mm = collections.Counter()
        ex = []
        for k in set(a) & set(b):
            for m in meas:
                n += 1
                df = b[k][m] - a[k][m]
                if abs(df) <= TOL:
                    ok += 1
                else:
                    mm[m] += 1
                    ex.append((abs(df), k, m, float(a[k][m]), float(b[k][m])))
                    mx = max(mx, abs(df))
        sraw = {m: sum(v[m] for v in a.values()) for m in meas}
        scsv = {m: sum(v[m] for v in b.values()) for m in meas}
        dt = {m: round(float(scsv[m] - sraw[m]), 3) for m in meas if abs(scsv[m] - sraw[m]) > TOL}
        nz = [k for k in miss if any(a[k][m] for m in meas)]
        nd = sum(1 for k in dup if k[0] == y)
        fail = bool(ex or nz or extra or nd)
        bad += fail
        ISSUES.extend(("DIFF", f) + x[1:] for x in ex)
        ISSUES.extend(("MISSING", f, k) for k in nz)
        ISSUES.extend(("EXTRA", f, k) for k in extra)
        ISSUES.extend(("DUPKEY", f, k, n) for k, n in dup.items() if k[0] == y)
        print(
            f"{f:26} {y} cells={n} ok={ok} maxdiff={float(mx):.3f} missing={len(miss)}(nonzero {len(nz)}) extra={len(extra)} dupkeys={nd} {'FAIL' if fail else 'ok'}"
        )
        if fail and A.verbose:
            print("     by col", dict(mm), "| csv-raw t:", dt)
            for x in sorted(ex, reverse=True)[:4]:
                print("     ", x[1:])
            if nz:
                print("      missing:", [(k, round(float(a[k][meas[0]]), 3)) for k in sorted(nz)][:14])
            if extra:
                print("      extra:", [(k, round(float(b[k][meas[0]]), 3)) for k in sorted(extra)][:8])
    if lab:
        print("  label/code mismatch", lab[:3])
        ISSUES.extend(("LABEL", f) + x for x in lab)
    return bad


if __name__ == "__main__":
    X = expected()
    bad = 0
    for f in X:
        bad += compare(f, X[f], readcsv(f))
    if A.verbose:
        print("ODD", dict(ODD))
        print("ROWS EXCLUDED/WRONG YEAR", dict(YEAR_BAD))
        for k in sorted(CATS, key=str):
            print("  cat", k, CATS[k])
    ISSUES.extend(("RAW", k, n) for k, n in ODD.items())
    current = sorted(map(repr, ISSUES))
    if A.write_baseline:
        BASELINE.write_text("\n".join(current) + "\n", encoding="utf-8")
    known = BASELINE.read_text(encoding="utf-8").splitlines() if BASELINE.exists() else []
    new = [x for x in current if x not in known]
    gone = [x for x in known if x not in current]
    for x in new[:10]:
        print("NEW ", x)
    for x in gone[:10]:
        print("GONE", x)
    print(f"{len(current)} known differences, {len(new)} new, {len(gone)} gone:", "FAIL" if new or gone else "PASS")
    sys.exit(bool(new or gone))
