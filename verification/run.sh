#!/bin/bash
# Check the combined CSVs against the raw workbooks. Render both .qmd files first.
cd "$(dirname "$0")/.." || exit 1
py() { uv run -q --no-project --with openpyxl==3.1.5 --with xlrd==2.0.1 python "$@"; }
status=0
Rscript verification/check_schema.R || status=1
Rscript verification/check_filters.R || status=1
py verification/check_collection.py || status=1
py verification/check_treatment.py || status=1
[ "$1" = "--quick" ] || py verification/negative_control.py || status=1
exit $status
