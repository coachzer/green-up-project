"""Scope, cell parsing, CSV reading and baseline comparison shared by the two checkers."""

import argparse
import csv
import re
from collections import Counter
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

from workbooks import CSV_DIR

TOLERANCE = Fraction(1, 10**6)
ZERO = Fraction(0)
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
CATEGORIES = {
    "02": "Agricultural/Forestry Waste",
    "03": "Wood/Paper Production Waste",
    "07": "Organic Chemical Waste",
    "08": "Surface Treatment Waste",
    "09": "Photographic Industry Waste",
    "10": "Thermal Process Waste",
    "12": "Metal/Plastic Processing Waste",
    "14": "Solvent/Refrigerant Waste",
    "15": "Packaging Waste",
    "16": "Miscellaneous Waste",
    "17": "Construction/Demolition Waste",
    "19": "Waste Treatment Residues",
    "20": "Municipal Waste",
}
ODD = Counter()  # raw cells that could not be read as expected


def in_scope(code):
    return code in CODES or bool(re.match(r"03 01 (?!04)\d", code))


def clean(value):
    """Cell text with whitespace collapsed; "" for an empty cell."""
    return "" if value is None else re.sub(r"\s+", " ", str(value)).strip()


def number(value, where):
    """Exact value of a raw cell; empty and unreadable cells are 0, and unreadable ones are counted in ODD."""
    text = clean(value)
    if not text:
        return ZERO
    try:
        return Fraction(Decimal(text))
    except (ArithmeticError, ValueError):
        ODD[f"nonnumeric {where} {value!r}"] += 1
        return ZERO


def find_column(header, pattern):
    """Index of the only header that matches."""
    matches = [i for i, name in enumerate(header) if re.search(pattern, name, re.IGNORECASE)]
    assert len(matches) == 1, (pattern, matches, header)
    return matches[0]


def read_csv(path):
    with open(path, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def not_na(text):
    return None if text in ("", "NA") else text


def amount(text):
    return Fraction(Decimal(text)) if not_na(text) else ZERO


def code_in_label(label):
    """The waste code that ends a type_of_waste label, or None."""
    match = re.search(r"\((\d\d \d\d \d\d\*?)\)$", label)
    return match and match[1]


def blank_cells(name, rows, measures):
    """An issue per year and measure with blank or NA cells, which amount() would read as 0."""
    counts = Counter((row["year"], m) for row in rows for m in measures if not_na(row[m]) is None)
    return [("BLANK", name, year, measure, count) for (year, measure), count in counts.items()]


def wrong_category(name, row, code, column="waste_category"):
    """An issue if the category is not that of the code's first two digits."""
    want = CATEGORIES.get((code or "")[:2], "Other Waste")
    return [] if row[column] == want else [("CATEGORY", name, row["year"], code, column, row[column])]


def parse_args(description):
    parser = argparse.ArgumentParser(description=description)
    parser.add_argument("--data", type=Path, default=CSV_DIR, help="folder with the combined CSVs")
    parser.add_argument("--write-baseline", action="store_true", help="accept the current differences")
    return parser.parse_args()


def matches_baseline(issues, baseline, write):
    """Print what changed against the baseline file; True if nothing did."""
    current = sorted(map(repr, issues))
    if write:
        baseline.write_text("\n".join(current) + "\n", encoding="utf-8")
    known = baseline.read_text(encoding="utf-8").splitlines() if baseline.exists() else []
    new = sorted(set(current) - set(known))
    gone = sorted(set(known) - set(current))
    for line in new[:10]:
        print("NEW ", line[:300])
    for line in gone[:10]:
        print("GONE", line[:300])
    passed = not new and not gone
    print(f"{len(current)} differences, {len(new)} new, {len(gone)} gone:", "PASS" if passed else "FAIL")
    return passed
