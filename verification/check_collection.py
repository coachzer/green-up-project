"""Recompute gnr_* and coll_* from the raw workbooks in exact arithmetic and compare every cell.
Exits 1 if the differences are not exactly those listed in baseline_collection.txt.
"""

import re
import sys
from collections import Counter, defaultdict
from fractions import Fraction
from functools import cache
from pathlib import Path

from checks import (
    ODD,
    TOLERANCE,
    amount,
    blank_cells,
    clean,
    code_in_label,
    find_column,
    in_scope,
    matches_baseline,
    number,
    parse_args,
    read_csv,
    wrong_category,
)
from workbooks import load

GENERATION = {
    2016: "2016 data/2016_generation.xls",
    2017: "2017 data/2017_generation.xlsx",
    2018: "2018 data/ODP_2018_objava21122020.xlsx",
    **{y: f"{y} data/podatki LP ODP-nastajanje {y}.xlsx" for y in range(2019, 2024)},
    2024: "2024 data/podatki ODP-nastajanje 2024.xlsx",
}
COLLECTION = {
    2016: "2016 data/2016_collection.xls",
    2017: "2017 data/2017_collection.xlsx",
    2018: "2018 data/ODP_Z_2018_objava21122020.xlsx",
    2019: "2019 data/ODP_Z_2019_objava_21122020.xlsx",
    **{y: f"{y} data/podatki LP ODP-zbiranje {y}.xlsx" for y in range(2020, 2024)},
    2024: "2024 data/podatki ODP-zbiranje 2024.xlsx",
}
REGIONS = {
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
REGION_TYPOS = {
    "OBALNOKRAŠKA": "OBALNO-KRAŠKA",
    "PRIMORSKONOTRANJSKA": "PRIMORSKO-NOTRANJSKA",
    "JUGOVZHODNASLOVENIJA": "JUGOVZHODNA SLOVENIJA",
}
GRCA = "5129591000"  # Gozdarstvo Grča, Kočevje: the 2016 generation table names the wrong region
CSV_LABELS = {"year", "statistical_region", "waste_code", "type_of_waste", "waste_category", "name_of_municipality"}

# Up to 2018 generation has one row per destination, numbered 1 to 4
GENERATION_DESTINATIONS = {
    "1": "waste_treated_by_original_generator",
    "2": "waste_transferred_for_treatment_in_RS",
    "3": "waste_sent_for_treatment_EU",
    "4": "waste_sent_for_treatment_outside_EU",
}
# From 2019 it has one column per measure
GENERATION_HEADERS = {
    "total_waste_generated_stored": r"^Odpadki skupaj",
    "temporarily_stored_start_year": r"na dan 1\.1\.",
    "generated_in_the_year": r"^Odpadki,? nastali",
    "temporarily_stored_end_year": r"31\.12\.",
    "waste_treated_by_original_generator": r"obdelal sam",
    "waste_transferred_for_treatment_in_RS": r"drugim osebam",
    "waste_sent_for_treatment_EU": r"članice EU",
    "waste_sent_for_treatment_outside_EU": r"izven EU",
}
# Collection has a category column up to 2019 (first match wins) and one column per measure from 2020
RECEIVED_CATEGORIES = {
    "waste_from_producers_no_record": r"prepu",
    "waste_from_producers_with_record": r"oddano",
    "waste_from_collectors_RS": r"zbiralc|zbiralec",
    "waste_from_processors_RS": r"obdelave",
}
RECEIVED_HEADERS = {
    "waste_from_producers_no_record": r"brez evid",
    "waste_from_producers_with_record": r"\bz evid",
    "waste_from_collectors_RS": r"od zbiralcev",
    "waste_from_processors_RS": r"od izvajalcev",
}
MANAGEMENT_CATEGORIES = {
    "waste_handed_to_collectors_RS": r"zbiralec",
    "waste_delivered_to_operators_RS": r"obdelave",
    "waste_sent_to_non_EU": r"izven|zunaj|ni član",
    "waste_sent_to_EU": r"članica eu",
}
MANAGEMENT_HEADERS = {
    "waste_handed_to_collectors_RS": r"zbiralcem v RS",
    "waste_delivered_to_operators_RS": r"izvajalcem",
    "waste_sent_to_EU": r"članice EU",
    "waste_sent_to_non_EU": r"izven EU",
}

load = cache(load)


def region(value):
    name = clean(value).upper()
    if not name:
        return "NA"
    if re.fullmatch(r"\d+(\.0)?", name):
        return REGIONS.get(int(float(name)), "?" + name)
    name = re.sub(r"^\d+\s+", "", name)
    name = REGION_TYPOS.get(name, name)
    if name not in REGIONS.values():
        ODD["region " + name] += 1
    return name


def category(value, patterns):
    text = clean(value).lower()
    for measure, pattern in patterns.items():
        if re.search(pattern, text):
            return measure
    raise ValueError(f"unknown category {value!r}")


def read_table(path, index):
    """Headers, with merged and multi-row cells joined, and the data rows."""
    rows = list(load(path).values())[index]
    top = next(i for i, row in enumerate(rows) if clean(row[0]).upper() in ("LETO", "MATIČNA ŠTEVILKA"))
    data = top + 1
    while rows[data][0] is None:
        data += 1
    header = []
    group = ""
    for j, cell in enumerate(rows[top]):
        if cell is not None:
            group = clean(cell)
        header.append(clean(" ".join([group, *(clean(row[j]) for row in rows[top + 1 : data])])))
    return header, rows[data:]


def scoped_rows(path, index, report):
    """Headers and (code, region, row) for the rows in scope; `report` applies where the sheet names one."""
    header, data = read_table(path, index)
    code_column = find_column(header, r"^(ŠT\. ODPADKA|Številka odpadka)")
    region_column = next((j for j, name in enumerate(header) if "REGIJA" in name.upper()), None)
    rows = []
    for row in data:
        if header[0].upper() == "LETO" and clean(row[1]) != report:
            continue
        code = clean(row[code_column])
        if in_scope(code):
            rows.append((code, None if region_column is None else region(row[region_column]), row))
    return header, rows


def add(table, key, kilograms):
    totals = table.setdefault(key, defaultdict(Fraction))
    for measure, value in kilograms.items():
        totals[measure] += value / 1000


def read_measures(header, row, patterns):
    return {m: number(row[find_column(header, pattern)], m) for m, pattern in patterns.items()}


def generation_by_company(path, year, table):
    """Up to 2018: one sheet of generated waste and one of where it went, both by company."""
    header, rows = scoped_rows(path, 0, None)
    start = find_column(header, r"^SKLADIŠČENA.*01\.01\.")
    generated = find_column(header, r"^KOLIČINA ODPADKOV, NASTALIH")
    end = find_column(header, r"^SKLADIŠČENA.*31\.12\.")
    total = next((j for j, name in enumerate(header) if name.startswith("SKUPAJ")), None)
    company = find_column(header, r"^NAZIV( IN NASLOV)?$")
    company_regions = defaultdict(set)
    for code, place, row in rows:
        if year == 2016 and clean(row[0]) == GRCA:
            place = "JUGOVZHODNA SLOVENIJA"
        company_regions[clean(row[company]), code].add(place)
        stock, new = number(row[start], year), number(row[generated], year)
        measures = {
            "total_waste_generated_stored": stock + new if total is None else number(row[total], year),
            "temporarily_stored_start_year": stock,
            "generated_in_the_year": new,
            "temporarily_stored_end_year": number(row[end], year),
        }
        add(table, (year, place, code), measures)

    header, rows = scoped_rows(path, 1, None)
    quantity = find_column(header, r"^KOLIČINA ODPADKOV ODDANA")
    destination = find_column(header, r"RAVNANJ[EA]\b(?!.*POSTOPEK)")
    company = find_column(header, r"^NAZIV( IN NASLOV)?$")
    for code, place, row in rows:
        # a company's management row follows its generation row when the two tables name different regions
        known = company_regions[clean(row[company]), code]
        if year == 2016 and place not in known:
            if len(known) == 1:
                (place,) = known
            else:
                ODD[f"{year} no single generation region"] += 1
        measure = GENERATION_DESTINATIONS[clean(row[destination])[0]]
        kilograms = number(row[quantity], year)
        add(table, (year, place, code), {measure: kilograms})
        if measure != "waste_treated_by_original_generator":
            add(table, (year, place, code), {"total_waste_given_away": kilograms})


def add_by_category(table, year, rows, quantity, source, patterns, total):
    for code, place, row in rows:
        kilograms = number(row[quantity], year)
        add(table, (year, place, code), {total: kilograms, category(row[source], patterns): kilograms})


def add_by_header(table, year, header, rows, patterns, total):
    for code, place, row in rows:
        measures = read_measures(header, row, patterns)
        add(table, (year, place, code), {total: sum(measures.values()), **measures})


def expected_tables():
    """{table: {(year, region or municipality, code): {measure: tonnes}}}"""
    generated, storage, received, management, municipal_collected, municipal = ({} for _ in range(6))

    for year, path in GENERATION.items():
        if year <= 2018:
            generation_by_company(path, year, generated)
            continue
        header, rows = scoped_rows(path, 0, "ODP-nastajanje")
        for code, place, row in rows:
            measures = read_measures(header, row, GENERATION_HEADERS)
            given_away = sum(measures[m] for d, m in GENERATION_DESTINATIONS.items() if d != "1")
            add(generated, (year, place, code), {"total_waste_given_away": given_away, **measures})

    for year, path in COLLECTION.items():
        if year <= 2022:
            header, rows = scoped_rows(path, 0, "ODP-zbiranje")
            start, end = find_column(header, r"na dan 1\.1\."), find_column(header, r"na dan 31\.12\.")
            for code, place, row in rows:
                first, last = number(row[start], year), number(row[end], year)
                measures = {
                    "waste_stored_start_year": first,
                    "waste_stored_end_year": last,
                    "waste_stored_change": last - first,
                }
                add(storage, (year, place, code), measures)

        header, rows = scoped_rows(path, 1 if year <= 2022 else 0, "ODP-zbiranje")
        if year <= 2019:
            quantity, source = find_column(header, "^KOLIČINA ZBRANIH"), find_column(header, "^ZBRANO OD")
            sample = [clean(row[quantity]) for _, _, row in rows[:200]]
            if sum(not re.fullmatch(r"[\d.]*", text) for text in sample) > 100:
                ODD[f"{year} received: headers of qty/source swapped in raw"] += 1
                quantity, source = source, quantity
            add_by_category(received, year, rows, quantity, source, RECEIVED_CATEGORIES, "total_waste_collected")
        else:
            add_by_header(received, year, header, rows, RECEIVED_HEADERS, "total_waste_collected")

        header, rows = scoped_rows(path, 2 if year <= 2017 else 4, "ODP-zbiranje")
        if year <= 2019:
            quantity, source = find_column(header, "^ODDANA KOL"), find_column(header, "^ODDANO KOMU")
            add_by_category(management, year, rows, quantity, source, MANAGEMENT_CATEGORIES, "total_waste_given_away")
        else:
            add_by_header(management, year, header, rows, MANAGEMENT_HEADERS, "total_waste_given_away")

        if year >= 2018:
            header, rows = scoped_rows(path, 3, "ODP-zbiranje")
            quantity = find_column(header, r"^SKUPNA KOL|po občini izvora")
            name = find_column(header, "naziv občine")
            for code, _, row in rows:
                key = (year, clean(row[name]).upper() or "NA", code)
                kilograms = number(row[quantity], year)
                add(municipal_collected, key, {"waste_by_municipality": kilograms})
                add(municipal, key, {"total_waste_collected": kilograms})

    return {
        "gnr": generated,
        "coll_storage": storage,
        "coll_received": received,
        "coll_management": management,
        "coll_municipal_collected": municipal_collected,
        "coll_municipal": municipal,
    }


def compare(table, expected, rows):
    """Print a line per year and return the issues."""
    measures = sorted({measure for values in expected.values() for measure in values})
    present = {column for column in rows[0] if column not in CSV_LABELS}
    issues = [("COLUMN", table, column) for column in sorted(present ^ set(measures))]
    measures = [measure for measure in measures if measure in present]
    issues += blank_cells(table, rows, measures)
    actual = {}
    copies = Counter()
    for row in rows:
        label_code = code_in_label(row["type_of_waste"])
        code = row.get("waste_code") or label_code
        if label_code is None or label_code != code:
            issues.append(("LABEL", table, row["year"], code, row["type_of_waste"]))
        if "waste_category" in row:
            issues += wrong_category(table, row, code)
        key = (int(row["year"]), row.get("name_of_municipality") or row["statistical_region"], code)
        copies[key] += 1
        add(actual, key, {m: amount(row[m]) * 1000 for m in measures})

    for year in sorted({key[0] for key in expected.keys() | actual.keys()}):
        raw_keys = {key for key in expected if key[0] == year}
        csv_keys = {key for key in actual if key[0] == year}
        shared = raw_keys & csv_keys
        found = [
            ("DIFF", table, key, m, float(expected[key][m]), float(actual[key][m]))
            for key in shared
            for m in measures
            if abs(actual[key][m] - expected[key][m]) > TOLERANCE
        ]
        found += [("MISSING", table, key) for key in raw_keys - csv_keys if any(expected[key][m] for m in measures)]
        found += [("EXTRA", table, key) for key in csv_keys - raw_keys]
        found += [("DUPKEY", table, key, copies[key]) for key in csv_keys if copies[key] > 1]
        kinds = Counter(issue[0] for issue in found)
        print(f"{table:26} {year} cells={len(shared) * len(measures)}", *(f"{k}={n}" for k, n in kinds.items()))
        issues += found
    return issues


def main():
    args = parse_args(__doc__)
    issues = []
    for table, expected in expected_tables().items():
        issues += compare(table, expected, read_csv(args.data / f"{table}_combined.csv"))
    issues += [("RAW", what, count) for what, count in ODD.items()]
    baseline = Path(__file__).with_name("baseline_collection.txt")
    return 0 if matches_baseline(issues, baseline, args.write_baseline) else 1


if __name__ == "__main__":
    sys.exit(main())
