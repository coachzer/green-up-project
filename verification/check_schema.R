#!/usr/bin/env Rscript
# Check that every combined CSV on disk matches the schema shared by the
# pipeline and the Shiny app, and that the helpers reject schema drift.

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

duplicate_col <- cbind(sample, year = sample$year)
expect_schema_error(
  validate_combined_dataset(name, duplicate_col),
  "duplicated column name(s)"
)

wrong_type <- sample
wrong_type$year <- as.character(wrong_type$year)
expect_schema_error(
  validate_combined_dataset(name, wrong_type),
  "year expected numeric"
)

wrong_region <- sample
wrong_region$statistical_region[1] <- "OBALNOKRAŠKA"
expect_schema_error(
  validate_combined_dataset(name, wrong_region),
  "unknown statistical_region value(s)"
)

expect_schema_error(
  read_combined_dataset(name, data_dir = tempdir()),
  "Missing combined dataset"
)

# All-NA columns must round-trip with the schema's declared types, not readr guesses.
tmp <- tempfile("schema-check-")
dir.create(tmp)
all_na <- sample
all_na$waste_sent_to_self_storage_end_year <- NA_real_
write_combined_dataset(name, all_na, data_dir = tmp)
roundtrip <- read_combined_dataset(name, data_dir = tmp)
stopifnot(
  is.numeric(roundtrip$waste_sent_to_self_storage_end_year),
  all(is.na(roundtrip$waste_sent_to_self_storage_end_year))
)

bad_cell <- sample
bad_cell$year <- as.character(bad_cell$year)
bad_cell$year[1] <- "not_a_year"
readr::write_csv(bad_cell, file.path(tmp, paste0(name, ".csv")), na = "NA")
expect_schema_error(
  read_combined_dataset(name, data_dir = tmp),
  "unreadable cell(s)"
)
unlink(tmp, recursive = TRUE)

stopifnot(
  identical(normalize_region("OBALNOKRAŠKA"), "OBALNO-KRAŠKA"),
  is_in_scope_code("03 01 05"),
  !is_in_scope_code("03 01 04"),
  !is_in_scope_code("03 01 04*"),
  identical(is_in_scope_code(NA), FALSE),
  isTRUE(is_in_scope_code(factor("03 01 05"))),
  !isTRUE(is_in_scope_code("03 01 foo")),
  !isTRUE(is_in_scope_code("03 01 "))
)

cat("PASS: schema validation rejects drift and round-trips all-NA columns\n")
