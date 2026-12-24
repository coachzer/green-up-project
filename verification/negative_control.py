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
    ("treatment", "trt_storage_combined.csv", "opening stock +1 kg", lambda r: nudge(r, "next_year_start")),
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


with ThreadPoolExecutor(3) as pool:
    results = list(pool.map(caught, DAMAGE))
print("\n".join(line for _, line in results))
sys.exit(not all(ok for ok, _ in results))
