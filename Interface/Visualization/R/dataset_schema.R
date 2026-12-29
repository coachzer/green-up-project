# Shared data contract for the combined CSVs written by analysis.qmd and read
# by the Shiny app. Loaded by analysis.qmd and auto-sourced by Shiny.

IN_SCOPE_EWC_CODES <- c(
  "02 01 07", "03 01 01", "03 01 05", "03 01 99", "03 03 01", "03 03 08",
  "15 01 01", "15 01 03", "17 02 01", "19 12 01", "19 12 07",
  "20 01 01", "20 01 37*", "20 01 38", "20 03 07"
)

PAPER_EWC_CODES <- c("03 03 08", "15 01 01", "19 12 01", "20 01 01")
BULKY_MUNICIPAL_EWC_CODE <- "20 03 07"
WOOD_EWC_CODES <- setdiff(
  IN_SCOPE_EWC_CODES,
  c(PAPER_EWC_CODES, BULKY_MUNICIPAL_EWC_CODE)
)

is_in_scope_code <- function(code) {
  code <- as.character(code)
  !is.na(code) & (code %in% IN_SCOPE_EWC_CODES |
    (grepl("^03 01 [0-9]", code) & !startsWith(code, "03 01 04")))
}

REGION_NAMES <- c(
  GORENJSKA = "GORENJSKA",
  GORIŠKA = "GORIŠKA",
  JUGOVZHODNA_SLOVENIJA = "JUGOVZHODNA SLOVENIJA",
  KOROŠKA = "KOROŠKA",
  OBALNO_KRAŠKA = "OBALNO-KRAŠKA",
  OSREDNJESLOVENSKA = "OSREDNJESLOVENSKA",
  PODRAVSKA = "PODRAVSKA",
  POMURSKA = "POMURSKA",
  POSAVSKA = "POSAVSKA",
  PRIMORSKO_NOTRANJSKA = "PRIMORSKO-NOTRANJSKA",
  SAVINJSKA = "SAVINJSKA",
  ZASAVSKA = "ZASAVSKA",
  NEOPREDELJENO = "NEOPREDELJENO"
)

REGION_COLORS <- c(
  "GORENJSKA" = "#0173B2",
  "GORIŠKA" = "#DE8F05",
  "JUGOVZHODNA SLOVENIJA" = "#029E73",
  "KOROŠKA" = "#C73E1D",
  "OBALNO-KRAŠKA" = "#483E8C",
  "OSREDNJESLOVENSKA" = "#8B4513",
  "PODRAVSKA" = "#CC78BC",
  "POMURSKA" = "#5C6773",
  "POSAVSKA" = "#8E9B2E",
  "PRIMORSKO-NOTRANJSKA" = "#2B9EB3",
  "SAVINJSKA" = "#E09F5A",
  "ZASAVSKA" = "#66A67B",
  "NEOPREDELJENO" = "#9CA3AF"
)

REGION_ALIASES <- c(
  JUGOVZHODNASLOVENIJA = "JUGOVZHODNA SLOVENIJA",
  OBALNOKRAŠKA = "OBALNO-KRAŠKA",
  PRIMORSKONOTRANJSKA = "PRIMORSKO-NOTRANJSKA"
)

normalize_region <- function(x) {
  x <- as.character(x)
  hit <- match(x, names(REGION_ALIASES))
  x[!is.na(hit)] <- unname(REGION_ALIASES[hit[!is.na(hit)]])
  x
}

region_colors_for <- function(x) {
  x <- unique(as.character(x))
  colors <- unname(REGION_COLORS[normalize_region(x)])
  colors[is.na(colors)] <- REGION_COLORS[["NEOPREDELJENO"]]
  setNames(colors, x)
}

COMBINED_DATASET_SCHEMA <- list(
  gnr_combined = c(
    year = "numeric",
    statistical_region = "character",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    total_waste_generated_stored = "numeric",
    temporarily_stored_start_year = "numeric",
    generated_in_the_year = "numeric",
    temporarily_stored_end_year = "numeric",
    total_waste_given_away = "numeric",
    waste_treated_by_original_generator = "numeric",
    waste_transferred_for_treatment_in_RS = "numeric",
    waste_sent_for_treatment_EU = "numeric",
    waste_sent_for_treatment_outside_EU = "numeric"
  ),
  coll_storage_combined = c(
    year = "numeric",
    statistical_region = "character",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    waste_stored_start_year = "numeric",
    waste_stored_end_year = "numeric",
    waste_stored_change = "numeric"
  ),
  coll_received_combined = c(
    year = "numeric",
    statistical_region = "character",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    total_waste_collected = "numeric",
    waste_from_producers_no_record = "numeric",
    waste_from_producers_with_record = "numeric",
    waste_from_collectors_RS = "numeric",
    waste_from_processors_RS = "numeric"
  ),
  coll_municipal_combined = c(
    year = "numeric",
    statistical_region = "character",
    name_of_municipality = "character",
    type_of_waste = "character",
    total_waste_collected = "numeric"
  ),
  coll_municipal_collected_combined = c(
    year = "numeric",
    statistical_region = "character",
    name_of_municipality = "character",
    type_of_waste = "character",
    waste_category = "character",
    waste_by_municipality = "numeric"
  ),
  coll_management_combined = c(
    year = "numeric",
    statistical_region = "character",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    total_waste_given_away = "numeric",
    waste_handed_to_collectors_RS = "numeric",
    waste_delivered_to_operators_RS = "numeric",
    waste_sent_to_EU = "numeric",
    waste_sent_to_non_EU = "numeric"
  ),
  trt_storage_combined = c(
    year = "numeric",
    statistical_region = "character",
    type_of_waste = "character",
    waste_stored_start_year = "numeric",
    waste_stored_end_year = "numeric",
    next_year_start = "numeric"
  ),
  trt_collected_combined = c(
    year = "numeric",
    statistical_region = "character",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    total_waste_received = "numeric",
    waste_newly_received = "numeric",
    untreated_waste_from_storage_start_year = "numeric",
    waste_received_own_waste = "numeric",
    waste_received_from_generators = "numeric",
    waste_received_from_collectors = "numeric",
    waste_received_from_treatment = "numeric",
    waste_received_from_EU = "numeric",
    waste_received_from_non_EU = "numeric"
  ),
  trt_treatment_combined = c(
    year = "numeric",
    statistical_region = "character",
    type_of_waste = "character",
    waste_category = "character",
    treatment_process = "character",
    waste_for_processing = "numeric"
  ),
  trt_input_treatment_combined = c(
    year = "numeric",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    mass_change = "numeric",
    treatment_operation = "character"
  ),
  trt_management_combined = c(
    year = "numeric",
    statistical_region = "character",
    treatment_inlet_delivered_waste_code = "character",
    input_waste_name = "character",
    waste_category = "character",
    treatment_outlet_delivered_waste_code = "character",
    output_waste_name = "character",
    waste_category_1 = "character",
    waste_handed_to_collectors_RS = "numeric",
    waste_delivered_to_operators_RS = "numeric",
    waste_sent_to_EU = "numeric",
    waste_sent_to_non_EU = "numeric",
    scope_basis = "character"
  ),
  trt_management_22_23_24 = c(
    year = "numeric",
    statistical_region = "character",
    treatment_inlet_delivered_waste_code = "character",
    input_waste_name = "character",
    waste_category = "character",
    treatment_operation = "character",
    treatment_outlet_delivered_waste_code = "character",
    output_waste_name = "character",
    waste_category_1 = "character",
    further_treatment_envisaged = "character",
    waste_sent_to_self_storage_end_year = "numeric",
    waste_sent_to_collector_SI = "numeric",
    waste_sent_to_treatment_operator = "numeric",
    waste_sent_to_EU_member_states = "numeric",
    waste_sent_to_non_EU_countries = "numeric",
    waste_sent_to_no_further_management = "numeric"
  ),
  trt_municipal_waste_received_combined = c(
    year = "numeric",
    statistical_region = "character",
    name_of_municipality = "character",
    waste_code = "character",
    type_of_waste = "character",
    waste_category = "character",
    waste_collected_by_municipality = "numeric"
  )
)

dataset_schema <- function(name) {
  schema <- COMBINED_DATASET_SCHEMA[[name]]
  if (is.null(schema)) {
    stop("Unknown combined dataset '", name, "'.", call. = FALSE)
  }
  schema
}

validate_combined_dataset <- function(name, data, context = "combined CSV") {
  schema <- dataset_schema(name)

  duplicated <- unique(names(data)[duplicated(names(data))])
  if (length(duplicated) > 0L) {
    stop(
      "Dataset '", name, "' has duplicated column name(s) (", context, "): ",
      paste(duplicated, collapse = ", "),
      call. = FALSE
    )
  }

  missing <- setdiff(names(schema), names(data))
  extra <- setdiff(names(data), names(schema))
  if (length(missing) > 0L || length(extra) > 0L) {
    parts <- character(0)
    if (length(missing) > 0L) {
      parts <- c(parts, paste0("missing: ", paste(missing, collapse = ", ")))
    }
    if (length(extra) > 0L) {
      parts <- c(parts, paste0("unexpected: ", paste(extra, collapse = ", ")))
    }
    stop(
      "Dataset '", name, "' does not match the shared schema (", context, "): ",
      paste(parts, collapse = "; "),
      call. = FALSE
    )
  }

  mismatch <- character(0)
  for (col in names(schema)) {
    expected <- schema[[col]]
    value <- data[[col]]
    ok <- switch(
      expected,
      numeric = is.numeric(value),
      character = is.character(value) || is.factor(value),
      logical = is.logical(value),
      FALSE
    )
    if (!ok) {
      mismatch <- c(
        mismatch,
        paste0(col, " expected ", expected, ", got ", paste(class(value), collapse = "/"))
      )
    }
  }
  if (length(mismatch) > 0L) {
    stop(
      "Dataset '", name, "' has column type mismatches (", context, "): ",
      paste(mismatch, collapse = "; "),
      call. = FALSE
    )
  }

  if ("statistical_region" %in% names(schema)) {
    values <- unique(data$statistical_region[!is.na(data$statistical_region)])
    unexpected <- setdiff(as.character(values), unname(REGION_NAMES))
    if (length(unexpected) > 0L) {
      stop(
        "Dataset '", name, "' has unknown statistical_region value(s) (", context, "): ",
        paste(unexpected, collapse = ", "),
        call. = FALSE
      )
    }
  }

  invisible(data)
}

read_combined_dataset <- function(name, data_dir = "data") {
  path <- file.path(data_dir, paste0(name, ".csv"))
  if (!file.exists(path)) {
    stop(
      "Missing combined dataset '", path, "'. Render green-up-project.qmd and ",
      "analysis.qmd before starting the app.",
      call. = FALSE
    )
  }
  schema <- dataset_schema(name)
  col_types <- lapply(schema, function(expected) {
    switch(
      expected,
      numeric = readr::col_double(),
      character = readr::col_character(),
      logical = readr::col_logical(),
      stop("Unsupported schema type '", expected, "' for dataset '", name, "'.", call. = FALSE)
    )
  })
  data <- suppressWarnings(readr::read_csv(
    path,
    col_types = do.call(readr::cols, col_types),
    show_col_types = FALSE
  ))
  problems <- readr::problems(data)
  if (nrow(problems) > 0L) {
    stop(
      "Dataset '", name, "' has ", nrow(problems), " unreadable cell(s) in ", path,
      " (first at row ", problems$row[1], ", column ", problems$col[1], ").",
      call. = FALSE
    )
  }
  validate_combined_dataset(name, data, paste0("read ", path))
}

write_combined_dataset <- function(name, data, data_dir = "Interface/Visualization/data") {
  validate_combined_dataset(name, data, paste0("write ", name, ".csv"))
  if (!dir.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE)
  }
  path <- file.path(data_dir, paste0(name, ".csv"))
  readr::write_csv(data, path)
  invisible(path)
}
