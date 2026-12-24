"""Recompute trt_* from the raw workbooks in exact arithmetic and compare every cell.
Exits 1 if the differences are not exactly those listed in baseline_treatment.txt.
"""

import re
import sys
from collections import Counter, defaultdict
from collections.abc import Callable
from functools import cache
from pathlib import Path
from typing import NamedTuple

from checks import (
    ODD,
    TOLERANCE,
    ZERO,
    amount,
    blank_cells,
    clean,
    code_in_label,
    find_column,
    in_scope,
    matches_baseline,
    not_na,
    number,
    parse_args,
    read_csv,
    wrong_category,
)
from workbooks import REPO, load

BOOKS = {2016: "2016_recovery*", 2017: "2017_recovery*", 2018: "ODP_P*", 2019: "ODP_P*"}
YEARS = range(2016, 2025)
NOT_REPORTED = "Not reported (2020, by output code)"
STOCK_REDEFINED = 2022  # Table 1 covers less from this year, so 2021 has no next-year stock
OUTPUT = " (output)"  # marks a key that uses the output code because the input code is blank

# measure: header of its column from 2020
COLLECTED = {
    "total_waste_received": "SKUPAJ",
    "untreated_waste_from_storage_start_year": "iz skladišča",
    "waste_received_own_waste": "lastni odpadki",
    "waste_received_from_generators": "povzročiteljev",
    "waste_received_from_collectors": "od zbiralcev",
    "waste_received_from_treatment": "od izvajalcev",
    "waste_received_from_EU": "članic EU",
    "waste_received_from_non_EU": "izven EU",
}
TOTAL, OPENING, *RECEIVED = COLLECTED
NEWLY_RECEIVED = "waste_newly_received"
# measure: text in the source column up to 2019; the first match wins
SOURCES = {
    "waste_received_own_waste": "lastni",
    "waste_received_from_treatment": "izvajalec obdelave",
    "waste_received_from_generators": "povzro",
    "waste_received_from_collectors": "zbiralec",
    "waste_received_from_EU": "članica eu",
    "waste_received_from_non_EU": "izven eu|zunaj eu|tretj|ni članica|nečlanica|drug[ae] držav",
}
MANAGEMENT = {
    "waste_handed_to_collectors_RS": "zbiralcu",
    "waste_delivered_to_operators_RS": "izvajalcu obdelave",
    "waste_sent_to_EU": "članice EU",
    "waste_sent_to_non_EU": "izven EU",
}
MANAGEMENT_FULL = {
    "waste_sent_to_self_storage_end_year": "sami sebi",
    "waste_sent_to_collector_SI": "zbiralcu",
    "waste_sent_to_treatment_operator": "izvajalcu obdelave",
    "waste_sent_to_EU_member_states": "članice EU",
    "waste_sent_to_non_EU_countries": "izven EU",
    "waste_sent_to_no_further_management": "ni nadaljnjega",
}

CSV_LABELS = {
    "year",
    "statistical_region",
    "name_of_municipality",
    "waste_code",
    "type_of_waste",
    "waste_category",
    "waste_category_1",
    "treatment_process",
    "treatment_operation",
    "treatment_inlet_delivered_waste_code",
    "treatment_outlet_delivered_waste_code",
    "input_waste_name",
    "output_waste_name",
    "further_treatment_envisaged",
    "scope_basis",
    "next_year_start",  # compared by check_next_year_stock
}


# ---- raw key cells


def code(value):
    return clean(value) or None


def region(value):
    name = re.sub(r"^\d+\s*[-.]?\s*", "", clean(value)).upper()
    return re.sub(r"\s*-\s*", "-", name) or None


def municipality(value):
    return clean(value).upper() or None


def operation(value):
    return re.sub(r"\b([A-Z])(\d{2,})", r"\1_\2", clean(value)) or None


def further_operation(value):
    return operation(value) or "undefined"


def source(value):
    text = clean(value).lower()
    for measure, pattern in SOURCES.items():
        if re.search(pattern, text):
            return measure
    ODD[f"unknown source {text!r}"] += 1
    return None


# (header pattern, reader) of the key columns
REGION = (r"^statistična regija$|^Leto.*Statistična|Statistična regija$", region)
CODE_BEFORE_2020 = (r"^ŠT\. ODPADKA$", code)
INPUT_CODE = (r"na vhodu.*številka", code)
OUTPUT_CODE = (r"na izhodu.*številka", code)
OPERATION = (r"^Postopek obdelave", operation)


def stored_code(year):
    """2023 onward name both the treated input and the stored output; earlier years only what is stored."""
    return (r"^Številka v postopku obdelave nastalih odpadkov$", code) if year >= 2023 else waste_code(year)


def waste_code(year):
    return CODE_BEFORE_2020 if year < 2020 else (r"^Številka odpadka$|^Številka odpadka na vhodu", code)


# ---- raw tables


@cache
def book(year):
    """{table number: rows}"""
    sheets = load(next((REPO / f"{year} data").glob(BOOKS.get(year, "*obdelava*"))))
    if year == 2016:
        return {str(i): rows for i, rows in enumerate(sheets.values(), 1)}
    return {re.sub(r".*(tab|Tabela )", "", name): rows for name, rows in sheets.items()}


def read_table(year, table):
    """Headers, with merged and multi-row cells joined by " | ", and the data rows."""
    rows = book(year)[table]
    top = next(
        i
        for i, row in enumerate(rows)
        if any(isinstance(cell, str) and re.match(r"MATIČNA ŠTEVILKA|Leto$", cell.strip()) for cell in row)
    )
    data = top + 1
    while year >= 2020 and rows[data][0] in (None, ""):
        data += 1
    header = []
    group = ""
    for first, *rest in zip(*rows[top:data]):
        group = clean(first) or group
        header.append(" | ".join([group, *filter(None, map(clean, rest))]))
    return header, rows[data:]


def extract(year, table, keys, values):
    """(key, kilograms) of each data row. A value pattern of None stands for a column the year does not have."""
    header, rows = read_table(year, table)
    key_columns = [(find_column(header, pattern), read) for pattern, read in keys]
    value_columns = [None if pattern is None else find_column(header, pattern) for pattern in values]
    where = f"{year} T{table}"
    return [
        (
            tuple(read(row[j]) for j, read in key_columns),
            [ZERO if j is None else number(row[j], where) for j in value_columns],
        )
        for row in rows
        if any(cell not in (None, "") for cell in row)
    ]


def tonnes(year, rows):
    """{(year, *key): tonnes}, summed over the rows that share a key."""
    totals = {}
    for key, kilograms in rows:
        key = (str(year), *key)
        previous = totals.get(key, [ZERO] * len(kilograms))
        totals[key] = [a + b / 1000 for a, b in zip(previous, kilograms)]
    return totals


def raw_storage(year):
    return tonnes(year, extract(year, "1", [REGION, stored_code(year)], [r"dan 1\.1\."]))


def raw_storage_both(year):
    values = [r"1\.1\.20\d\d", r"31\.12\.20\d\d( \(kg\))?( \| kg)?$"]
    return tonnes(year, extract(year, "1", [REGION, waste_code(year)], values))


def raw_collected(year):
    keys = [REGION, waste_code(year)]
    if year < 2020:
        rows = extract(year, "2", [*keys, (r"^PREVZETO OD", source)], ["PREVZETA KOLIČINA"])
        return tonnes(
            year,
            [
                (
                    (place, waste),
                    [kg if m in (TOTAL, origin) else ZERO for m in COLLECTED] + [kg if origin in RECEIVED else ZERO],
                )
                for (place, waste, origin), (kg,) in rows
            ],
        )
    headers = COLLECTED if year >= 2022 else COLLECTED | {"untreated_waste_from_storage_start_year": None}
    rows = extract(year, "2", keys, headers.values())
    # newly received is recomputed from its six sources, not as total minus opening stock
    return tonnes(year, [(key, [*kg, sum(kg[-len(RECEIVED) :])]) for key, kg in rows])


def raw_treatment(year):
    value = "DANIH V OBDELAVO" if year < 2020 else "vstopajo v postopek|na vhod v postopek"
    return tonnes(year, extract(year, "3", [REGION, waste_code(year), OPERATION], [value]))


def raw_municipal(year):
    value = "SKUPNA KOLIČINA" if year < 2020 else "Prevzeti odpadki glede"
    return tonnes(year, extract(year, "5", [(r"^Naziv občine", municipality), waste_code(year)], [value]))


def raw_mass_change(year):
    if year < 2020:
        rows = extract(year, "6", [CODE_BEFORE_2020], ["IZGUBLJENA"])
    else:
        rows = extract(year, "6", [INPUT_CODE, *([OPERATION] if year >= 2022 else [])], ["Zmanjšanje ali"])
    return tonnes(year, [((process[0] if process else None, waste), kg) for (waste, *process), kg in rows])


def raw_management(year):
    rows = extract(year, "4", [REGION, INPUT_CODE, OUTPUT_CODE], MANAGEMENT.values())
    if year == 2020:  # leaves most input codes blank; those rows are in scope by output code
        rows = [((place, waste or f"{out}{OUTPUT}", out), kg) for (place, waste, out), kg in rows]
    return tonnes(year, rows)


def raw_management_full(year):
    keys = [REGION, INPUT_CODE, OPERATION, OUTPUT_CODE, (r"^Predviden", further_operation)]
    return tonnes(year, extract(year, "4", keys, MANAGEMENT_FULL.values()))


# ---- comparison


class Table(NamedTuple):
    name: str
    file: str
    years: range
    raw: Callable  # year -> {(year, _, code, ...): tonnes}
    key: Callable  # CSV row -> the same key without the year
    measures: list


def csv_region(row):
    return not_na(row["statistical_region"])


def storage_key(row):
    return csv_region(row), code_in_label(row["type_of_waste"])


def management_key(row):
    out = row["treatment_outlet_delivered_waste_code"]
    return csv_region(row), not_na(row["treatment_inlet_delivered_waste_code"]) or out + OUTPUT, not_na(out)


TABLES = [
    Table(
        "storage",
        "trt_storage_combined.csv",
        range(2016, 2022),
        raw_storage_both,
        storage_key,
        ["waste_stored_start_year", "waste_stored_end_year"],
    ),
    Table(
        "storage(start only)",
        "trt_storage_combined.csv",
        range(2022, 2025),
        raw_storage,
        storage_key,
        ["waste_stored_start_year"],
    ),
    Table(
        "collected",
        "trt_collected_combined.csv",
        YEARS,
        raw_collected,
        lambda row: (csv_region(row), row["waste_code"]),
        [*COLLECTED, NEWLY_RECEIVED],
    ),
    Table(
        "treatment",
        "trt_treatment_combined.csv",
        YEARS,
        raw_treatment,
        lambda row: (csv_region(row), code_in_label(row["type_of_waste"]), not_na(row["treatment_process"])),
        ["waste_for_processing"],
    ),
    Table(
        "municipal",
        "trt_municipal_waste_received_combined.csv",
        range(2018, 2022),
        raw_municipal,
        lambda row: (not_na(row["name_of_municipality"]), row["waste_code"]),
        ["waste_collected_by_municipality"],
    ),
    Table(
        "mass_change",
        "trt_input_treatment_combined.csv",
        range(2018, 2025),
        raw_mass_change,
        lambda row: (operation(not_na(row["treatment_operation"])), row["waste_code"]),
        ["mass_change"],
    ),
    Table(
        "mgmt_combined",
        "trt_management_combined.csv",
        range(2020, 2025),
        raw_management,
        management_key,
        list(MANAGEMENT),
    ),
    Table(
        "management_22_23_24",
        "trt_management_22_23_24.csv",
        range(2022, 2025),
        raw_management_full,
        lambda row: (
            csv_region(row),
            not_na(row["treatment_inlet_delivered_waste_code"]),
            not_na(row["treatment_operation"]),
            not_na(row["treatment_outlet_delivered_waste_code"]),
            not_na(row["further_treatment_envisaged"]) or "undefined",
        ),
        list(MANAGEMENT_FULL),
    ),
]


def key_in_scope(key):
    return in_scope((key[2] or "").removesuffix(OUTPUT))


def floats(values):
    return [float(v) for v in values]


def compare(table, year, rows):
    """Print a summary line and return the issues as (table, year, kind, key, measure, raw, CSV)."""
    raw = table.raw(year)
    next_raw = table.raw(year + 1) if table.name == "storage(start only)" and year < YEARS[-1] else {}
    rows = [row for row in rows if row["year"] == str(year)]
    actual = defaultdict(list)
    for row in rows:
        actual[(str(year), *table.key(row))].append([amount(row[m]) for m in table.measures])

    issues = blank_cells(table.name, rows, table.measures)
    cells = outside = 0
    for key, copies in actual.items():
        if key not in raw:
            # all zero is right for a storage series that first has stock in the next year's table
            starts_next_year = key_in_scope(key) and any(next_raw.get((str(year + 1), *key[1:]), []))
            if any(map(any, copies)) or not starts_next_year:
                issues.append((table.name, year, "EXTRA", key, "", None, [floats(c) for c in copies]))
        else:
            if not key_in_scope(key):
                outside += len(copies)
                issues.append((table.name, year, "OUTOFSCOPE", key, len(copies)))
            cells += len(table.measures)
            for measure, want, got in zip(table.measures, raw[key], map(sum, zip(*copies))):
                if abs(got - want) > TOLERANCE:
                    issues.append((table.name, year, "DIFF", key, measure, float(want), float(got)))
        if len(copies) > 1:
            issues.append((table.name, year, "DUPKEY", key, "", floats(raw.get(key, [])), [floats(c) for c in copies]))
    for key, want in raw.items():
        if key_in_scope(key) and key not in actual:
            if any(want):
                issues.append((table.name, year, "MISSING", key, "", floats(want), None))
            else:
                issues.append((table.name, year, "MISSZERO", key, "", "", ""))

    raw_total = float(sum(want[0] for key, want in raw.items() if key_in_scope(key)))
    csv_total = float(sum(copy[0] for copies in actual.values() for copy in copies))
    print(f"{table.name:20} {year} {cells:6} {outside:12} {raw_total:14.3f} {csv_total:14.3f}")
    return issues


def compare_rows(name, year, expected, actual):
    """Compare whole rows as multisets, for files whose rows are finer than the key."""

    def rounded(row):
        *labels, values = row
        return (*labels, *(str(round(v * 10**6)) for v in values))

    want, got = Counter(map(rounded, expected)), Counter(map(rounded, actual))
    return [(name, year, "ROWSET", row, "raw/csv", want[row], got[row]) for row in (want - got) | (got - want)]


def management_rows(year):
    """The distinct in-scope rows expected in trt_management_combined.csv."""
    if year >= 2022:
        rows = {
            (place, waste, out, tuple(v[1:5])) for (_, place, waste, _, out, _), v in raw_management_full(year).items()
        }
    else:
        rows = {(*key[1:], tuple(v)) for key, v in raw_management(year).items()}
    return [row for row in rows if in_scope((row[1] or "").removesuffix(OUTPUT))]


def check_management_labels(data):
    """Labels name the code beside them, and scope_basis is "output" exactly for blank 2020 input codes."""
    issues = []
    for file in ("trt_management_combined.csv", "trt_management_22_23_24.csv"):
        for row in data[file]:
            for side, name in (("inlet", "input_waste_name"), ("outlet", "output_waste_name")):
                waste, label = row[f"treatment_{side}_delivered_waste_code"], row[name]
                if not_na(waste) and code_in_label(label) != waste:
                    issues.append((file, row["year"], "LABELCODE", waste, label))
    for row in data["trt_management_combined.csv"]:
        blank = not not_na(row["treatment_inlet_delivered_waste_code"])
        labels = row["input_waste_name"], row["waste_category"]
        want = ("output", NOT_REPORTED, NOT_REPORTED) if blank and row["year"] == "2020" else ("input", *labels)
        if (row.get("scope_basis"), *labels) != want:
            issues.append(("mgmt_combined", row["year"], "SCOPEBASIS", row.get("scope_basis"), row["input_waste_name"]))
    return sorted(set(issues), key=repr)


def check_columns_and_categories(data):
    """No unexpected columns, and every category is that of the code beside it."""
    issues = []
    for file, rows in data.items():
        measures = {m for table in TABLES if table.file == file for m in table.measures}
        issues += [("COLUMN", file, column) for column in sorted(set(rows[0]) - measures - CSV_LABELS)]
        for row in rows:
            if "waste_category_1" in row:
                inlet = not_na(row["treatment_inlet_delivered_waste_code"])
                if inlet or row["waste_category"] != NOT_REPORTED:
                    issues += wrong_category(file, row, inlet)
                issues += wrong_category(file, row, row["treatment_outlet_delivered_waste_code"], "waste_category_1")
            elif "waste_category" in row:
                issues += wrong_category(file, row, code_in_label(row["type_of_waste"]))
    return issues


def check_next_year_stock(rows):
    """next_year_start is the next calendar year's raw opening stock, 0 when that table lacks the series.
    It is NA in the latest year and in the year before the stock was redefined.
    """
    opening = {year: raw_storage(year) for year in YEARS}
    issues = []
    seen = set()
    for row in rows:
        year = int(row["year"])
        key = storage_key(row)
        seen.add((year, *key))
        text = row["next_year_start"]
        comparable = year < YEARS[-1] and year + 1 != STOCK_REDEFINED
        want = opening[year + 1].get((str(year + 1), *key), [ZERO])[0] if comparable else None
        if (want is None) != (not_na(text) is None) or (want is not None and abs(want - amount(text)) > TOLERANCE):
            issues.append(
                ("storage", year, "NEXTSTART", key, "next_year_start", None if want is None else float(want), text)
            )
        if year >= 2022 and row["waste_stored_end_year"] != text:
            issues.append(("storage", year, "BACKFILL", key, "", "", ""))
    for year in range(2022, YEARS[-1]):
        for (_, *key), (stock,) in opening[year + 1].items():
            if in_scope(key[1] or "") and stock and (year, *key) not in seen:
                issues.append(("storage", year, "LOSTSERIES", tuple(key), "", float(stock), None))
    return issues


def main():
    args = parse_args(__doc__)
    data = {table.file: read_csv(args.data / table.file) for table in TABLES}
    issues = [
        (file, row["year"], "LABELCODE", row["waste_code"], row["type_of_waste"], "", "")
        for file, rows in data.items()
        if "waste_code" in rows[0]
        for row in rows
        if code_in_label(row["type_of_waste"]) != row["waste_code"]
    ]

    print(f"{'file':20} year {'cells':>6} {'out of scope':>12} {'raw t':>14} {'csv t':>14}")
    for table in TABLES:
        for year in table.years:
            issues += compare(table, year, data[table.file])

    issues += check_management_labels(data)
    issues += check_columns_and_categories(data)
    checked = {(table.file, str(year)) for table in TABLES for year in table.years}
    issues += [
        (file, year, "UNCHECKEDYEAR")
        for file, rows in data.items()
        for year in sorted({row["year"] for row in rows})
        if (file, year) not in checked
    ]

    management = data["trt_management_combined.csv"]
    for year in range(2020, 2025):
        actual = [
            (*management_key(row), [amount(row[m]) for m in MANAGEMENT])
            for row in management
            if row["year"] == str(year)
        ]
        issues += compare_rows("mgmt_combined", year, management_rows(year), actual)
    for year in (2018, 2019):
        raw = extract(year, "6", [CODE_BEFORE_2020], ["IZGUBLJENA"])
        expected = [(waste, [kg / 1000]) for (waste,), (kg,) in raw if in_scope(waste or "")]
        actual = [
            (row["waste_code"], [amount(row["mass_change"])])
            for row in data["trt_input_treatment_combined.csv"]
            if row["year"] == str(year)
        ]
        issues += compare_rows("mass_change", year, expected, actual)
    issues += check_next_year_stock(data["trt_storage_combined.csv"])

    issues += [("RAW", what, count) for what, count in ODD.items()]
    baseline = Path(__file__).with_name("baseline_treatment.txt")
    return 0 if matches_baseline(issues, baseline, args.write_baseline) else 1


if __name__ == "__main__":
    sys.exit(main())
