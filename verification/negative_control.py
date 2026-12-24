"""Both checkers must reject a damaged copy of the CSVs. Exits 1 if any damage goes unnoticed."""

import csv
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from checks import read_csv
from workbooks import CSV_DIR

HERE = Path(__file__).resolve().parent


def nudge(rows, column):
    row = next(r for r in rows if r[column] not in ("", "NA", "0"))
    row[column] = str(float(row[column]) + 0.001)


def add_year(rows, year):
    rows.append(rows[-1] | {"year": year})


def drop_column(rows, column):
    for row in rows:
        del row[column]


def zeros_to_na(rows, column):
    for row in rows:
        if row[column] == "0":
            row[column] = "NA"


def add_storage(rows, waste, stock):
    """A 2022 series with no opening stock."""
    rows.append(
        rows[-1]
        | {"year": "2022", "statistical_region": "GORENJSKA", "type_of_waste": waste, "waste_stored_start_year": "0"}
        | {"waste_stored_end_year": stock, "next_year_start": stock}
    )


def swap(rows, a, b):
    for row in rows:
        row[a], row[b] = row[b], row[a]


DAMAGE = [
    ("collection", "gnr_combined.csv", "cell +1 kg", lambda r: nudge(r, "generated_in_the_year")),
    ("collection", "gnr_combined.csv", "column dropped", lambda r: drop_column(r, "generated_in_the_year")),
    ("treatment", "trt_management_combined.csv", "scope_basis changed", lambda r: r[0].update(scope_basis="WRONG")),
    (
        "treatment",
        "trt_collected_combined.csv",
        "out-of-scope row added",
        lambda r: r.append(r[-1] | {"year": "2024", "statistical_region": "GORENJSKA", "waste_code": "07 02 13"}),
    ),
    ("collection", "coll_received_combined.csv", "row dropped", lambda r: r.pop(400)),
    (
        "collection",
        "coll_management_combined.csv",
        "EU and RS swapped",
        lambda r: swap(r, "waste_sent_to_EU", "waste_delivered_to_operators_RS"),
    ),
    ("treatment", "trt_storage_combined.csv", "next-year stock +1 kg", lambda r: nudge(r, "next_year_start")),
    (
        "treatment",
        "trt_municipal_waste_received_combined.csv",
        "unexpected year added",
        lambda r: add_year(r, "2022"),
    ),
    ("treatment", "trt_treatment_combined.csv", "row dropped", lambda r: r.pop(400)),
    (
        "treatment",
        "trt_management_combined.csv",
        "EU and RS swapped",
        lambda r: swap(r, "waste_sent_to_EU", "waste_delivered_to_operators_RS"),
    ),
    (
        "treatment",
        "trt_storage_combined.csv",
        "made-up zero row added",
        lambda r: add_storage(r, "Alien Waste (99 99 99)", "0"),
    ),
    (
        "treatment",
        "trt_storage_combined.csv",
        "out-of-scope year-end stock added",
        lambda r: add_storage(r, "Out of scope (10 03 16)", "340.047"),
    ),
    (
        "treatment",
        "trt_collected_combined.csv",
        "zeros turned into NA",
        lambda r: zeros_to_na(r, "untreated_waste_from_storage_start_year"),
    ),
    (
        "treatment",
        "trt_collected_combined.csv",
        "opening stock counted as newly received",
        lambda r: [row.update(waste_newly_received=row["total_waste_received"]) for row in r],
    ),
    (
        "collection",
        "gnr_combined.csv",
        "zeros turned into NA",
        lambda r: zeros_to_na(r, "waste_sent_for_treatment_outside_EU"),
    ),
    ("treatment", "trt_treatment_combined.csv", "category changed", lambda r: r[0].update(waste_category="WRONG")),
    ("collection", "gnr_combined.csv", "category changed", lambda r: r[0].update(waste_category="WRONG")),
    (
        "treatment",
        "trt_treatment_combined.csv",
        "column added",
        lambda r: [row.update(bogus_tonnes="1") for row in r],
    ),
]


def caught(case):
    checker, name, label, damage = case
    with tempfile.TemporaryDirectory() as tmp:
        for f in CSV_DIR.glob("*.csv"):
            shutil.copy(f, tmp)
        path = Path(tmp) / name
        rows = read_csv(path)
        damage(rows)
        with path.open("w", encoding="utf-8", newline="") as f:
            writer = csv.DictWriter(f, rows[0].keys())
            writer.writeheader()
            writer.writerows(rows)
        command = [sys.executable, HERE / f"check_{checker}.py", "--data", tmp]
        run = subprocess.run(command, capture_output=True, text=True, check=False)
    ok = run.returncode == 1 and "FAIL" in run.stdout.splitlines()[-1]
    return ok, f"{'caught' if ok else 'MISSED'}  {name}: {label}"


with ThreadPoolExecutor(6) as pool:
    results = list(pool.map(caught, DAMAGE))
print("\n".join(line for _, line in results))
sys.exit(not all(ok for ok, _ in results))
