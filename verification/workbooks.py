"""Read raw workbooks as plain cell values, cached by content hash so an edited workbook is re-read."""

import hashlib
import pickle
import warnings
from pathlib import Path

import openpyxl
import xlrd

REPO = Path(__file__).resolve().parent.parent
CACHE = Path(__file__).resolve().parent / ".cache"
CSV_DIR = REPO / "Interface/Visualization/data"


def load(path):
    """{sheet name: rows}; empty cells are None."""
    path = REPO / path
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    cached = CACHE / f"{digest}.pkl"
    if cached.exists():
        return pickle.loads(cached.read_bytes())
    if path.suffix == ".xls":
        sheets = {
            s.name: [
                [None if c.ctype in (0, 6) or c.value == "" else c.value for c in s.row(i)] for i in range(s.nrows)
            ]
            for s in xlrd.open_workbook(path).sheets()
        }
    else:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            book = openpyxl.load_workbook(path, data_only=True)
        sheets = {s.title: [list(r) for r in s.iter_rows(values_only=True)] for s in book}
    CACHE.mkdir(exist_ok=True)
    cached.write_bytes(pickle.dumps(sheets))
    return sheets
