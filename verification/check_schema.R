#!/usr/bin/env Rscript
# Check that every combined CSV on disk matches the schema shared by the
# pipeline and the Shiny app, and that the validator rejects schema drift.

source("Interface/Visualization/R/dataset_schema.R")

data_dir <- "Interface/Visualization/data"
for (name in names(COMBINED_DATASET_SCHEMA)) {
  read_combined_dataset(name, data_dir = data_dir)
}
cat("PASS: all combined CSVs match the shared dataset schema\n")

expect_schema_error <- function(expr, pattern) {
  msg <- tryCatch({
    force(expr)
    NULL
  }, error = function(e) conditionMessage(e))
  if (is.null(msg) || !grepl(pattern, msg, fixed = TRUE)) {
    stop(
      "expected schema validation error containing '", pattern, "'",
      if (is.null(msg)) "" else paste0(", got: ", msg),
      call. = FALSE
    )
  }
}

name <- "trt_management_22_23_24"
sample <- read_combined_dataset(name, data_dir = data_dir)

missing_col <- sample[, setdiff(names(sample), "year"), drop = FALSE]
expect_schema_error(
  validate_combined_dataset(name, missing_col),
  "missing: year"
)

extra_col <- sample
extra_col$unexpected_column <- 1
expect_schema_error(
  validate_combined_dataset(name, extra_col),
  "unexpected: unexpected_column"
)

wrong_type <- sample
wrong_type$year <- as.character(wrong_type$year)
expect_schema_error(
  validate_combined_dataset(name, wrong_type),
  "year expected numeric"
)

cat("PASS: schema validation rejects missing, extra and wrong-type columns\n")
