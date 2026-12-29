# Runs the real scope filters from green-up-project.qmd on every combination of the sample codes below.
# usage: Rscript verification/check_filters.R   (from the repo root)
suppressPackageStartupMessages(library(tidyverse))
source("Interface/Visualization/R/dataset_schema.R")

chunks <- tempfile(fileext = ".R")
invisible(knitr::purl("green-up-project.qmd", chunks, quiet = TRUE))
wanted <- c("codes", "filter_df_by_codes", "filter_codes")
for (e in parse(chunks, encoding = "UTF-8")) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% wanted) eval(e)
}
stopifnot(all(vapply(wanted, exists, logical(1))))

out_of_scope <- c("03 01 04*", "03 01 04", "03 02 05*", "15 01 06", "17 05 04", "20 01 37", "20 01 39", "103 01 05")
samples <- c(codes, "03 01 02", out_of_scope, NA)

expected_codes <- c(
  "02 01 07", "03 01 01", "03 01 05", "03 01 99", "03 03 01", "03 03 08",
  "15 01 01", "15 01 03", "17 02 01", "19 12 01", "19 12 07",
  "20 01 01", "20 01 37*", "20 01 38", "20 03 07"
)
expected_in_scope <- function(x) {
  x <- as.character(x)
  !is.na(x) & (x %in% expected_codes | (grepl("^03 01 [0-9]", x) & !startsWith(x, "03 01 04")))
}
stopifnot(identical(
  is_in_scope_code(c(samples, "03 01 foo", "03 01 ")),
  expected_in_scope(c(samples, "03 01 foo", "03 01 "))
))

one <- tibble(id = seq_along(samples), waste_code = samples)
stopifnot(identical(filter_codes(one)$id, one$id[expected_in_scope(samples)]))

single <- tibble(id = seq_along(samples), `Številka odpadka` = samples)
stopifnot(identical(as.integer(filter_df_by_codes(single)$id), single$id[expected_in_scope(samples) | is.na(samples)]))

# Two-code tables keep a row when either code is in scope or blank, so callers must filter on the input code
inlet <- "Odpadki na vhodu v obdelavo in prevzeti neobdelani odpadki številka"
outlet <- "Odpadki na izhodu iz postopka obdelave in oddani neobdelani odpadki številka"
pairs <- expand_grid(a = samples, b = samples) |> mutate(id = row_number())
kept <- as.integer(filter_df_by_codes(select(pairs, id, !!inlet := a, !!outlet := b))$id)
expected <- with(pairs, id[expected_in_scope(a) | expected_in_scope(b) | is.na(a) | is.na(b)])
stopifnot(identical(kept, expected))

cat("PASS filters:", 2 * length(samples) + nrow(pairs), "cases\n")
