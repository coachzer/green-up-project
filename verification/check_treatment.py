"""Recompute trt_* from the raw workbooks in exact arithmetic and compare every cell.
usage: check_treatment.py [csv_dir] [--write-baseline]
Exits 1 if the differences are not exactly those listed in baseline_treatment.txt.
"""

import csv
import re
import sys
from collections import Counter, defaultdict
from decimal import Decimal
from fractions import Fraction as F
from pathlib import Path

from workbooks import CSV_DIR, REPO, load

BOOKS = {2016: "2016_recovery*", 2017: "2017_recovery*", 2018: "ODP_P*", 2019: "ODP_P*"}
args = [a for a in sys.argv[1:] if not a.startswith("-")]
DIR = Path(args[0]) if args else CSV_DIR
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


def scope(c):
    c = c and c.removesuffix(" (output)")
    return c in CODES or bool(c and re.match(r"03 01 \d", c) and not c.startswith("03 01 04"))


TOL = F(1, 10**6)
ODD = Counter()


def num(v, where):
    if v is None or v == "":
        return None
    if isinstance(v, bool):
        raise ValueError
    if isinstance(v, (int,)):
        return F(v)
    if isinstance(v, float):
        return F(Decimal(repr(v)))
    try:
        ODD[where + " text-number"] += 1
        return F(Decimal(str(v).strip().replace(",", ".")))
    except Exception:
        ODD[where + f" NONNUMERIC {v!r}"] += 1
        return None


def s(v):
    if v is None:
        return None
    v = re.sub(r"\s+", " ", str(v)).strip()
    return v or None


RAW = {}
for y in range(2016, 2025):
    d = load(next((REPO / f"{y} data").glob(BOOKS.get(y, "*obdelava*"))))
    RAW[y] = (
        {f"{i + 1}": r for i, r in enumerate(d.values())}
        if y == 2016
        else {re.sub(r".*(tab|Tabela )", "", k): v for k, v in d.items()}
    )


def table(y, t):
    """returns (list of combined headers, data rows, first data excel row)"""
    rows = RAW[y][t]
    h0 = next(
        i
        for i, r in enumerate(rows)
        if any(isinstance(v, str) and re.match(r"MATIČNA ŠTEVILKA|Leto$", v.strip()) for v in r)
    )
    if y < 2020:
        hs = [rows[h0]]
        n = 1
    else:
        n = 1
        while rows[h0 + n][0] in (None, ""):
            n += 1
        hs = rows[h0 : h0 + n]
    W = max(len(r) for r in hs)
    H = []
    last = ""
    for j in range(W):
        top = s(hs[0][j]) if j < len(hs[0]) else None
        sub = [s(h[j]) for h in hs[1:] if j < len(h)]
        if top:
            last = top
        H.append(" | ".join([last] + [x for x in sub if x]))
    return H, rows[h0 + n :], h0 + n + 1


def col(H, rx):
    m = [i for i, h in enumerate(H) if re.search(rx, h, re.IGNORECASE)]
    assert len(m) == 1, (rx, m, H)
    return m[0]


def region(v):
    v = s(v)
    if not v:
        return None
    v = re.sub(r"^\d+\s*[-.]?\s*", "", v).upper()
    return re.sub(r"\s*-\s*", "-", v)


def op(v):
    v = s(v)
    return re.sub(r"\b([A-Z])(\d{2,})", r"\1_\2", v) if v else None


def code(v):
    return s(v)


# ---------------- extraction: list of (key..., measures) ------------
def ext(y, t, keys, vals):
    H, rows, off = table(y, t)
    kc = [(col(H, rx), f) for rx, f in keys]
    vc = [col(H, rx) for rx in vals]
    out = []
    for i, r in enumerate(rows):
        if all(v in (None, "") for v in r):
            continue
        out.append((tuple(f(r[j]) for j, f in kc), [num(r[j], f'{y} T{t} "{H[j][-40:]}"') for j in vc], off + i))
    return out


REG = (r"^statistična regija$|^Leto.*Statistična|Statistična regija$", region)


def cd(y):
    return (r"^ŠT\. ODPADKA$" if y < 2020 else r"^Številka odpadka$|^Številka odpadka na vhodu", code)


SRC = {
    1: "waste_received_own_waste",
    2: "waste_received_from_generators",
    3: "waste_received_from_collectors",
    4: "waste_received_from_treatment",
    5: "waste_received_from_EU",
    6: "waste_received_from_non_EU",
}


def src(v):
    v = (s(v) or "").lower()
    for k, rx in {
        1: "lastni",
        4: "izvajalec obdelave",
        2: "povzro",
        3: "zbiralec",
        5: "članica eu",
        6: "izven eu|zunaj eu|tretj|ni članica|nečlanica|drug[ae] držav",
    }.items():
        if re.search(rx, v):
            return SRC[k]
    ODD[f"unknown source {v!r}"] += 1
    return "UNK:" + v


def agg(rows, keyf, n):
    d = defaultdict(lambda: [F(0)] * n)
    for k, v, _ in rows:
        kk = keyf(k)
        d[kk] = [a + (b or 0) for a, b in zip(d[kk], v)]
    return {k: [x / 1000 for x in v] for k, v in d.items()}


MAP = None


def raw_storage(y):
    if y <= 2021:
        r = ext(y, "1", [REG, cd(y)], [r"1\.1\.20\d\d", r"31\.12\.20\d\d( \(kg\))?( \| kg)?$"])
        return agg(r, lambda k: (str(y),) + k, 2)
    r = ext(y, "1", [REG, cd(y)], [r"dan 1\.1\."])
    a = agg(r, lambda k: (str(y),) + k, 1)
    return a


def raw_collected(y):
    if y < 2020:
        d = defaultdict(lambda: defaultdict(F))
        for (rg, c, f), (v,), _ in ext(y, "2", [REG, cd(y), (r"^PREVZETO OD", src)], [r"PREVZETA KOLIČINA"]):
            k = (str(y), rg, c)
            d[k][f] += v or 0
            d[k]["total_waste_received"] += v or 0
        cols = ["total_waste_received", "untreated_waste_from_storage_start_year"] + list(SRC.values())
        return {k: [v[c] / 1000 for c in cols] for k, v in d.items()}
    vals = (
        [r"SKUPAJ"]
        + ([r"iz skladišča"] if y >= 2022 else [])
        + [r"lastni odpadki", "povzročiteljev", "od zbiralcev", "od izvajalcev", "članic EU", "izven EU"]
    )
    a = agg(ext(y, "2", [REG, cd(y)], vals), lambda k: (str(y),) + k, len(vals))
    if y < 2022:
        a = {k: [v[0], None] + v[1:] for k, v in a.items()}
    return a


COLL = ["total_waste_received", "untreated_waste_from_storage_start_year"] + list(SRC.values())


def raw_treatment(y):
    v = r"DANIH V OBDELAVO" if y < 2020 else r"vstopajo v postopek|na vhod v postopek"
    return agg(ext(y, "3", [REG, cd(y), (r"^POSTOPEK OBDELAVE", op)], [v]), lambda k: (str(y),) + k, 1)


IN = (r"na vhodu.*številka", code)
OUT = (r"na izhodu.*številka", code)
M4 = ["zbiralcu", "izvajalcu obdelave", "članice EU", "izven EU"]


def raw_mgmt(y):
    return ext(y, "4", [REG, IN, OUT], M4)


def raw_mgmtfull(y):
    return ext(
        y,
        "4",
        [REG, IN, (r"^Postopek obdelave", op), OUT, (r"^Predviden", op)],
        ["sami sebi"] + M4 + ["ni nadaljnjega"],
    )


def raw_muni(y):
    if y < 2020:
        r = ext(y, "5", [(r"^NAZIV OBČINE", lambda v: (s(v) or "").upper() or None), cd(y)], ["SKUPNA KOLIČINA"])
    else:
        r = ext(y, "5", [(r"^Naziv občine", lambda v: (s(v) or "").upper() or None), cd(y)], ["Prevzeti odpadki glede"])
    return agg(r, lambda k: (str(y),) + k, 1)


def raw_mass(y):
    c = (r"^ŠT\. ODPADKA$" if y < 2020 else r"na vhodu.*številka", code)
    v = "IZGUBLJENA" if y < 2020 else "Zmanjšanje ali"
    ks = [c] + ([(r"^Postopek obdelave", op)] if y >= 2022 else [])
    return agg(ext(y, "6", ks, [v]), lambda k: (str(y), k[0], k[1] if len(k) > 1 else None), 1)


def rd(f):
    with open(DIR / f, encoding="utf-8-sig", newline="") as fh:
        return list(csv.DictReader(fh))


def cv(x):
    return None if x in ("", "NA") else F(Decimal(x))


def lab(x):
    m = re.search(r"\((\d\d \d\d \d\d\*?)\)$", x)
    return m.group(1) if m else "LABEL:" + x


NA = lambda x: None if x in ("", "NA") else x
FAILS = []
SUMM = []


def compare(name, y, raw, rows, keyf, cols, skip=()):
    """raw:{key:[..]} over ALL codes; key[-?] code extracted by codeidx"""
    csvd = defaultdict(list)
    for r in rows:
        if r["year"] == str(y):
            csvd[keyf(r)].append([cv(r[c]) for c in cols])
    dup = {k: v for k, v in csvd.items() if len(v) > 1}
    ci = 2
    cells = ok = 0
    mx = F(0)
    oos = 0
    oost = F(0)
    extra = []
    lost = F(0)
    gain = F(0)
    diffs = []
    for k, vs in csvd.items():
        if k not in raw:
            if not any(any(v) for v in vs):  # a series present only for its end-of-year stock
                continue
            extra.append(k)
            gain += sum((v[0] or 0) for v in vs)
            continue
        if not scope(k[ci]):
            oos += len(vs)
            oost += sum((v[0] or 0) for v in vs)
        for j, c in enumerate(cols):
            if c in skip:
                continue
            a = sum((v[j] or 0) for v in vs)
            b = raw[k][j]
            cells += 1
            if b is None:
                ok += a == 0
                if a != 0:
                    diffs.append((k, c, None, float(a)))
                continue
            d = abs(a - b)
            mx = max(mx, d)
            if d <= TOL:
                ok += 1
            else:
                diffs.append((k, c, float(b), float(a)))
    miss = [k for k in raw if scope(k[ci]) and k not in csvd]
    missnz = [k for k in miss if any(raw[k])]
    lost = sum((raw[k][0] or 0) for k in missnz)
    tot_raw = sum((v[0] or 0) for k, v in raw.items() if scope(k[ci]))
    tot_csv = sum((v[0] or 0) for vs in csvd.values() for v in vs)
    SUMM.append(
        (
            name,
            y,
            cells,
            ok,
            float(mx),
            len(missnz),
            len(miss) - len(missnz),
            float(lost),
            len(extra),
            float(gain),
            oos,
            float(oost),
            len(dup),
            float(tot_raw),
            float(tot_csv),
        )
    )
    for d in diffs:
        FAILS.append((name, y, "DIFF") + d)
    for k in missnz:
        FAILS.append((name, y, "MISSING", k, "", [float(x or 0) for x in raw[k]], None))
    for k in miss:
        if k not in missnz:
            FAILS.append((name, y, "MISSZERO", k, "", "", ""))
    for k in extra:
        FAILS.append((name, y, "EXTRA", k, "", None, [[float(x or 0) for x in v] for v in csvd[k]]))
    for k, v in dup.items():
        FAILS.append(
            (name, y, "DUPKEY", k, "", [float(x or 0) for x in raw.get(k, [])], [[float(x or 0) for x in q] for q in v])
        )


R = lambda r: NA(r["statistical_region"])
if __name__ == "__main__":
    # code column consistency: code embedded in label == code column
    for f in (
        "trt_collected_combined.csv",
        "trt_municipal_waste_received_combined.csv",
        "trt_input_treatment_combined.csv",
    ):
        for r in rd(f):
            if lab(r["type_of_waste"]) != r["waste_code"]:
                FAILS.append((f, r["year"], "LABELCODE", r["waste_code"], r["type_of_waste"], "", ""))
    st = rd("trt_storage_combined.csv")
    for y in range(2016, 2025):
        raw = raw_storage(y)
        if y <= 2021:
            compare(
                "storage",
                y,
                raw,
                st,
                lambda r: (r["year"], R(r), lab(r["type_of_waste"])),
                ["waste_stored_start_year", "waste_stored_end_year"],
            )
        else:
            compare(
                "storage(start only)",
                y,
                raw,
                st,
                lambda r: (r["year"], R(r), lab(r["type_of_waste"])),
                ["waste_stored_start_year"],
            )
    cl = rd("trt_collected_combined.csv")
    for y in range(2016, 2025):
        compare("collected", y, raw_collected(y), cl, lambda r: (r["year"], R(r), r["waste_code"]), COLL)
    tr = rd("trt_treatment_combined.csv")
    for y in range(2016, 2025):
        compare(
            "treatment",
            y,
            raw_treatment(y),
            tr,
            lambda r: (r["year"], R(r), lab(r["type_of_waste"]), NA(r["treatment_process"])),
            ["waste_for_processing"],
        )
    mu = rd("trt_municipal_waste_received_combined.csv")
    for y in range(2018, 2022):
        compare(
            "municipal",
            y,
            raw_muni(y),
            mu,
            lambda r: (r["year"], NA(r["name_of_municipality"]), r["waste_code"]),
            ["waste_collected_by_municipality"],
        )
    ms = rd("trt_input_treatment_combined.csv")
    for y in range(2018, 2025):
        raw = {(a, o, c): v for (a, c, o), v in raw_mass(y).items()}
        compare(
            "mass_change",
            y,
            raw,
            ms,
            lambda r: (r["year"], op(NA(r["treatment_operation"])), r["waste_code"]),
            ["mass_change"],
        )
    mg = rd("trt_management_combined.csv")
    C = ["waste_handed_to_collectors_RS", "waste_delivered_to_operators_RS", "waste_sent_to_EU", "waste_sent_to_non_EU"]
    for y in range(2020, 2025):
        raw = agg(raw_mgmt(y), lambda k: (str(y), k[0], k[1], k[2]), 4)
        # 2020 leaves most input codes blank; those rows are in scope by output code
        if y == 2020:
            raw = {(a, b, c or f"{o} (output)", o): v for (a, b, c, o), v in raw.items()}
        compare(
            "mgmt_combined",
            y,
            raw,
            mg,
            lambda r: (
                r["year"],
                R(r),
                NA(r["treatment_inlet_delivered_waste_code"])
                or r["treatment_outlet_delivered_waste_code"] + " (output)",
                NA(r["treatment_outlet_delivered_waste_code"]),
            ),
            C,
        )
    C = [
        "waste_sent_to_self_storage_end_year",
        "waste_sent_to_collector_SI",
        "waste_sent_to_treatment_operator",
        "waste_sent_to_EU_member_states",
        "waste_sent_to_non_EU_countries",
        "waste_sent_to_no_further_management",
    ]
    for f in ("trt_management_22_23_24.csv",):
        m2 = rd(f)
        for y in range(2022, 2025):
            raw = agg(raw_mgmtfull(y), lambda k: (str(y), k[0], k[1], k[2], k[3], k[4] or "undefined"), 6)
            compare(
                f[4:-4],
                y,
                raw,
                m2,
                lambda r: (
                    r["year"],
                    R(r),
                    NA(r["treatment_inlet_delivered_waste_code"]),
                    NA(r["treatment_operation"]),
                    NA(r["treatment_outlet_delivered_waste_code"]),
                    NA(r["further_treatment_envisaged"]) or "undefined",
                ),
                C,
            )
    # row-level multisets (rows are finer than the key in these two files)
    C = ["waste_handed_to_collectors_RS", "waste_delivered_to_operators_RS", "waste_sent_to_EU", "waste_sent_to_non_EU"]

    def rowcmp(name, y, exp, got):
        r = lambda x: tuple(str(round(v * 10**6)) if isinstance(v, F) else v for v in x)
        a = Counter(map(r, exp))
        b = Counter(map(r, got))
        for k, n in ((a - b) | (b - a)).items():
            FAILS.append((name, y, "ROWSET", k, "raw/csv", a[k], b[k]))

    for y in range(2020, 2025):
        if y >= 2022:
            e = agg(raw_mgmtfull(y), lambda k: k, 6)
            e = {(k[0], k[1], k[3]) + tuple(v[1:5]) for k, v in e.items() if scope(k[1]) and k[1] in CODES}
        else:
            e = {
                k + tuple(v)
                for k, v in agg(raw_mgmt(y), lambda k: k, 4).items()
                if (k[1] or (k[2] if y == 2020 else None)) in CODES
            }
        rowcmp(
            "mgmt_combined",
            y,
            e,
            [
                (R(r), NA(r["treatment_inlet_delivered_waste_code"]), NA(r["treatment_outlet_delivered_waste_code"]))
                + tuple(cv(r[c]) or F(0) for c in C)
                for r in mg
                if r["year"] == str(y)
            ],
        )
    for y in (2018, 2019):
        e = [
            (k[0], (v[0] or 0) / F(1000))
            for k, v, _ in ext(y, "6", [(r"^ŠT\. ODPADKA$", code)], ["IZGUBLJENA"])
            if scope(k[0])
        ]
        rowcmp(
            "mass_change", y, e, [(r["waste_code"], cv(r["mass_change"]) or F(0)) for r in ms if r["year"] == str(y)]
        )
    # opening stock of the next calendar year, from raw; 0 when that table lacks the series
    opening = {y: raw_storage(y) for y in range(2016, 2025)}
    seen = set()
    for r in st:
        y = int(r["year"])
        k = (R(r), lab(r["type_of_waste"]))
        seen.add((y,) + k)
        want = opening[y + 1].get((str(y + 1),) + k, [F(0)])[0] if y < 2024 else None
        got = cv(r["next_year_start"])
        if (want is None) != (got is None) or (want is not None and abs(want - got) > TOL):
            FAILS.append(
                (
                    "storage",
                    y,
                    "NEXTSTART",
                    k,
                    "next_year_start",
                    None if want is None else float(want),
                    r["next_year_start"],
                )
            )
        if y >= 2022 and r["waste_stored_end_year"] != r["next_year_start"]:
            FAILS.append(("storage", y, "BACKFILL", k, "", "", ""))
    for y in (2022, 2023):
        for (_, a, b), v in opening[y + 1].items():
            if scope(b) and v[0] and (y, a, b) not in seen:
                FAILS.append(("storage", y, "LOSTSERIES", (a, b), "", float(v[0]), None))
    # region of each municipality is unique
    print(
        "%-20s %4s %6s %6s %12s %7s %6s %10s %5s %10s %5s %12s %4s %14s %14s"
        % (
            "file",
            "year",
            "cells",
            "ok",
            "maxdiff",
            "missNZ",
            "miss0",
            "lost_t",
            "extra",
            "extra_t",
            "oosR",
            "oos_t",
            "dup",
            "raw_scope_t",
            "csv_t",
        )
    )
    for x in SUMM:
        print("%-20s %4d %6d %6d %12.6g %7d %6d %10.3f %5d %10.3f %5d %12.3f %4d %14.3f %14.3f" % x)
    print("issue counts", Counter((f[0], f[1], f[2]) for f in FAILS))
    print("non-numeric/text cells:", dict(ODD))
    cur = sorted(map(repr, FAILS))
    B = Path(__file__).with_name("baseline_treatment.txt")
    if "--write-baseline" in sys.argv:
        B.write_text("\n".join(cur) + "\n", encoding="utf-8")
    base = set(B.read_text(encoding="utf-8").splitlines()) if B.exists() else set()
    new = [c for c in cur if c not in base]
    gone = base - set(cur)
    for c in new[:8]:
        print("NEW", c[:300])
    print(
        f"cells {sum(x[2] for x in SUMM)} match {sum(x[3] for x in SUMM)}; issues {len(cur)}; not in accepted baseline: {len(new)}; baseline issues gone: {len(gone)}"
    )
    print("FAIL" if new or gone else "PASS (only the documented baseline issues)")
    sys.exit(1 if new or gone else 0)
