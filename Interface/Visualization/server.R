normalize_name <- function(x) {
  x |>
    stri_trans_general("Latin-ASCII") |>
    toupper() |>
    str_replace_all("[^A-Z0-9]", "")
}

municipal_colors <- PALETTES$municipal

# Short spellings in the ARSO data, mapped to the full names in map.geojson
recode_map <- c(
  "SVETIANDRAZVSLOVGORICAH" = "SVETIANDRAZVSLOVENSKIHGORICAH",
  "SVETIJURIJVSLOVGORICAH"  = "SVETIJURIJVSLOVENSKIHGORICAH",
  "SVTROJICAVSLOVGORICAH"   = "SVETATROJICAVSLOVENSKIHGORICAH"
)

# Sankey label of a treatment operation; BO is untreated waste
operation_node <- function(operation) {
  if_else(operation == "BO", "BO (No treatment)", paste0(operation, " (Treatment)"))
}

require_top_n <- function(n) {
  req(!is.null(n))
  validate(need(is.numeric(n) && is.finite(n) && n >= 1, "Enter a number of 1 or more."))
  min(floor(n), .Machine$integer.max)
}

received_source_spec <- data.frame(
  raw = c(
    "waste_from_producers_no_record",
    "waste_from_producers_with_record",
    "waste_from_collectors_RS",
    "waste_from_processors_RS"
  ),
  label = c(
    "From Producers (No Record)",
    "From Producers (With Record)",
    "From Collectors (RS)",
    "From Processors (RS)"
  ),
  stringsAsFactors = FALSE
)

source_mapping <- setNames(received_source_spec$raw, received_source_spec$label)
received_source_labels <- setNames(received_source_spec$label, received_source_spec$raw)
received_color_mapping <- PALETTES$received_source

management_source_spec <- data.frame(
  raw = c(
    "waste_handed_to_collectors_RS",
    "waste_delivered_to_operators_RS",
    "waste_sent_to_EU",
    "waste_sent_to_non_EU"
  ),
  label = c(
    "Waste Handed to Collectors (RS)",
    "Waste Delivered to Operators (RS)",
    "Waste Sent to EU",
    "Waste Sent to Non-EU"
  ),
  stringsAsFactors = FALSE
)

source_labels <- setNames(management_source_spec$label, management_source_spec$raw)
source_colors <- PALETTES$management_source

trt_received_labels <- c(
  waste_received_own_waste       = "Own Waste",
  waste_received_from_generators = "From Generators",
  waste_received_from_collectors = "From Collectors",
  waste_received_from_treatment  = "From Treatment",
  waste_received_from_EU         = "From EU",
  waste_received_from_non_EU     = "From Non-EU"
)

trt_mgmt_specs <- list(
  data_2020_2024 = list(
    cols = c(
      waste_handed_to_collectors_RS   = "Collectors (Slovenia)",
      waste_delivered_to_operators_RS = "Treatment Operators (Slovenia)",
      waste_sent_to_EU                = "EU Member States",
      waste_sent_to_non_EU            = "Non-EU Countries"
    ),
    stages = c(
      "Input"       = "Input Waste",
      "Output"      = "Output Waste",
      "Destination" = "Destinations"
    )
  ),
  data_2022_2024 = list(
    cols = c(
      waste_sent_to_collector_SI          = "Collectors (Slovenia)",
      waste_sent_to_treatment_operator    = "Treatment Operators (Slovenia)",
      waste_sent_to_EU_member_states      = "EU Member States",
      waste_sent_to_non_EU_countries      = "Non-EU Countries",
      waste_sent_to_self_storage_end_year = "Self Storage",
      waste_sent_to_no_further_management = "No Further Management"
    ),
    stages = c(
      "Input"       = "Input Waste",
      "Treatment"   = "Treatment Operation",
      "Output"      = "Output Waste",
      "Further"     = "Further Treatment",
      "Destination" = "Destinations"
    )
  )
)

all_mgmt_destinations <- unique(unname(unlist(lapply(trt_mgmt_specs, `[[`, "cols"))))

sum_cols <- function(df, cols) {
  rowSums(as.data.frame(df[, cols, drop = FALSE]), na.rm = TRUE)
}

waste_colors <- PALETTES$waste_types
waste_colors_abbr <- setNames(
  PALETTES$waste_types,
  abbreviate_waste_label(names(PALETTES$waste_types))
)
waste_category_colors <- PALETTES$waste_categories
region_colors <- PALETTES$regions

# Shared plot builders ----
plot_single_line <- function(df, x_col, y_col, color, name, y_title, filename = NULL) {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- as.data.frame(df, stringsAsFactors = FALSE)
  d$.x <- d[[x_col]]
  d$.y <- as.numeric(d[[y_col]])
  d <- d[order(d$.x), , drop = FALSE]
  years <- sort(unique(d$.x))

  plotly::plot_ly(
    data = d,
    x = ~.x,
    y = ~.y,
    type = "scatter",
    mode = "lines+markers",
    name = name,
    line = list(color = color, width = 2.5),
    marker = list(color = color, size = 7),
    hovertemplate = paste0("<b>", name, "</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>")
  ) |>
    apply_plot_theme(
      kind = "cartesian",
      legend_position = "none",
      x_title = "Year",
      y_title = y_title,
      filename = filename
    ) |>
    plotly::layout(
      hovermode = "x unified",
      xaxis = list(tickmode = "array", tickvals = years, ticktext = as.character(years)),
      yaxis = list(rangemode = "tozero")
    )
}

plot_top5_other_stacked <- function(df, value_col, y_title, filename = NULL) {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- df |>
    group_by(year, type_of_waste) |>
    summarise(val = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop")

  if (nrow(d) == 0L) {
    return(empty_plot())
  }

  top5_types <- d |>
    group_by(type_of_waste) |>
    summarise(total = sum(val, na.rm = TRUE), .groups = "drop") |>
    arrange(desc(total)) |>
    slice_head(n = 5L) |>
    pull(type_of_waste)

  summarized <- d |>
    mutate(
      group_name = if_else(type_of_waste %in% top5_types, type_of_waste, "Other"),
      group_label = if_else(group_name == "Other", "Other", abbreviate_waste_label(group_name))
    ) |>
    group_by(year, group_name, group_label) |>
    summarise(val = sum(val, na.rm = TRUE), .groups = "drop")

  ordered_labels <- summarized |>
    filter(group_label != "Other") |>
    group_by(group_label) |>
    summarise(total = sum(val, na.rm = TRUE), .groups = "drop") |>
    arrange(desc(total)) |>
    pull(group_label)

  if ("Other" %in% summarized$group_label) {
    ordered_labels <- c(ordered_labels, "Other")
  }

  years <- sort(unique(summarized$year))
  p <- plotly::plot_ly()

  for (idx in seq_along(ordered_labels)) {
    lbl <- ordered_labels[[idx]]
    sub_d <- summarized[summarized$group_label == lbl, , drop = FALSE]
    sub_d <- sub_d[order(sub_d$year), , drop = FALSE]
    col_val <- if (lbl == "Other") {
      "#94a3b8"
    } else if (lbl %in% names(waste_colors_abbr)) {
      unname(waste_colors_abbr[[lbl]])
    } else {
      PALETTES$focus[((idx - 1L) %% length(PALETTES$focus)) + 1L]
    }
    full_name <- if (lbl == "Other") "Other waste types" else sub_d$group_name[1L]

    p <- plotly::add_trace(
      p,
      data = sub_d,
      x = ~year,
      y = ~val,
      type = "bar",
      name = lbl,
      marker = list(color = col_val, line = list(color = "#ffffff", width = 0.6)),
      hovertemplate = paste0("<b>", full_name, "</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>")
    )
  }

  apply_plot_theme(
    p,
    kind = "cartesian",
    legend_position = "right",
    x_title = "Year",
    y_title = y_title,
    filename = filename
  ) |>
    plotly::layout(
      barmode = "stack",
      hovermode = "closest",
      xaxis = list(tickmode = "array", tickvals = years, ticktext = as.character(years)),
      yaxis = list(rangemode = "tozero")
    )
}

plot_multi_lines <- function(df, x_col, y_col, group_col, colors, y_title, filename = NULL, legend_position = "top") {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- as.data.frame(df, stringsAsFactors = FALSE)
  d$.x <- d[[x_col]]
  d$.y <- as.numeric(d[[y_col]])
  d$.g <- as.character(d[[group_col]])
  groups <- unique(d$.g)
  years <- sort(unique(d$.x))

  p <- plotly::plot_ly()
  for (idx in seq_along(groups)) {
    grp <- groups[[idx]]
    sub_d <- d[d$.g == grp, , drop = FALSE]
    sub_d <- sub_d[order(sub_d$.x), , drop = FALSE]
    col_val <- if (!is.null(names(colors)) && grp %in% names(colors)) {
      unname(colors[[grp]])
    } else {
      colors[((idx - 1L) %% length(colors)) + 1L]
    }
    p <- plotly::add_trace(
      p,
      data = sub_d,
      x = ~.x,
      y = ~.y,
      type = "scatter",
      mode = "lines+markers",
      name = grp,
      line = list(color = col_val, width = 2.3),
      marker = list(color = col_val, size = 6),
      hovertemplate = paste0("<b>", grp, "</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>")
    )
  }

  apply_plot_theme(
    p,
    kind = "cartesian",
    legend_position = legend_position,
    x_title = "Year",
    y_title = y_title,
    filename = filename
  ) |>
    plotly::layout(
      hovermode = "x unified",
      xaxis = list(tickmode = "array", tickvals = years, ticktext = as.character(years)),
      yaxis = list(rangemode = "tozero")
    )
}

# data ----
# Fail fast at startup if a regenerated CSV is missing columns the app uses
validate_columns <- function(df, expected, file) {
  missing <- setdiff(expected, names(df))
  if (length(missing) > 0) {
    stop("Data file '", file, "' is missing expected column(s): ",
         paste(missing, collapse = ", "),
         ". Was the data pipeline re-run with a changed schema?",
         call. = FALSE)
  }
  df
}

### ------------ Generation Data ------------
gnr_data <- read_csv("data/gnr_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste", "waste_category",
                     "generated_in_the_year", "waste_treated_by_original_generator",
                     "waste_transferred_for_treatment_in_RS", "waste_sent_for_treatment_EU",
                     "waste_sent_for_treatment_outside_EU", "temporarily_stored_start_year",
                     "temporarily_stored_end_year"),
                   "gnr_combined.csv")

total_treated_by_producer <- sum(gnr_data$waste_treated_by_original_generator, na.rm = TRUE)
total_transferred_RS      <- sum(gnr_data$waste_transferred_for_treatment_in_RS, na.rm = TRUE)
total_sent_EU             <- sum(gnr_data$waste_sent_for_treatment_EU, na.rm = TRUE)
total_sent_outside_EU     <- sum(gnr_data$waste_sent_for_treatment_outside_EU, na.rm = TRUE)

### ------------ Collection Data ------------
coll_storage_data <- read_csv("data/coll_storage_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste",
                     "waste_stored_start_year", "waste_stored_end_year"),
                   "coll_storage_combined.csv")

coll_received_data <- read_csv("data/coll_received_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste", "waste_category",
                     "total_waste_collected", "waste_from_producers_no_record",
                     "waste_from_producers_with_record", "waste_from_collectors_RS",
                     "waste_from_processors_RS"),
                   "coll_received_combined.csv")

waste_from_producers_no_record   <- sum(coll_received_data$waste_from_producers_no_record, na.rm = TRUE)
waste_from_producers_with_record <- sum(coll_received_data$waste_from_producers_with_record, na.rm = TRUE)
waste_from_collectors_RS         <- sum(coll_received_data$waste_from_collectors_RS, na.rm = TRUE)
waste_from_processors_RS         <- sum(coll_received_data$waste_from_processors_RS, na.rm = TRUE)

yearly_data_received <- coll_received_data |>
  group_by(year) |>
  summarize(
    total_collected = sum(total_waste_collected, na.rm = TRUE),
    waste_from_producers_no_record = sum(waste_from_producers_no_record, na.rm = TRUE),
    waste_from_producers_with_record = sum(waste_from_producers_with_record, na.rm = TRUE),
    waste_from_collectors_RS = sum(waste_from_collectors_RS, na.rm = TRUE),
    waste_from_processors_RS = sum(waste_from_processors_RS, na.rm = TRUE),
    .groups = "drop"
  )

yearly_data_received_long <- yearly_data_received |>
  pivot_longer(
    cols = all_of(received_source_spec$raw),
    names_to = "source",
    values_to = "amount"
  ) |>
  mutate(source_label = dplyr::recode(source, !!!received_source_labels))

df_long_received <- coll_received_data |>
  select(statistical_region, type_of_waste, year, all_of(received_source_spec$raw)) |>
  pivot_longer(
    cols = all_of(received_source_spec$raw),
    names_to = "source",
    values_to = "total_collected"
  )

total_collected_per_region <- df_long_received |>
  group_by(statistical_region) |>
  summarize(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(total_collected))

df_long_received$statistical_region <- factor(
  df_long_received$statistical_region,
  levels = total_collected_per_region$statistical_region
)

coll_municipal_data <- read_csv("data/coll_municipal_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "name_of_municipality",
                     "type_of_waste", "total_waste_collected"),
                   "coll_municipal_combined.csv")

df_long_municipal <- coll_municipal_data |>
  select(year, statistical_region, name_of_municipality, type_of_waste, total_waste_collected) |>
  pivot_longer(
    cols = "total_waste_collected",
    names_to = "source",
    values_to = "total_collected"
  )

coll_municipal_collected_data <- read_csv("data/coll_municipal_collected_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "name_of_municipality",
                     "type_of_waste", "waste_by_municipality"),
                   "coll_municipal_collected_combined.csv")

df_long_collected <- coll_municipal_collected_data |>
  select(year, statistical_region, name_of_municipality, type_of_waste, waste_by_municipality) |>
  pivot_longer(
    cols = "waste_by_municipality",
    names_to = "source",
    values_to = "total_collected"
  )

slovenia_map <- st_read("data/map.geojson", quiet = TRUE) |>
  validate_columns("NAME_2", "data/map.geojson") |>
  mutate(NAME_2_CLEAN = normalize_name(NAME_2))

plot_waste_map <- function(data,
                           value_col,
                           tooltip_label,
                           legend_title,
                           export_filename,
                           map_sf       = slovenia_map,
                           palette_cols = PALETTES$sequential_blue) {
  stopifnot(
    is.character(value_col), length(value_col) == 1L,
    all(c("year", "name_of_municipality", value_col) %in% names(data))
  )

  n_years <- n_distinct(data$year)

  # Rows are per waste type, and a year without rows had 0 t of these waste types.
  waste_by_muni <- data |>
    mutate(NAME_2_CLEAN = recode(normalize_name(name_of_municipality), !!!recode_map)) |>
    group_by(NAME_2_CLEAN, year) |>
    summarise(year_total = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop") |>
    group_by(NAME_2_CLEAN) |>
    summarise(avg_value = sum(year_total) / n_years, years_with_waste = n(), .groups = "drop")

  unmatched <- setdiff(waste_by_muni$NAME_2_CLEAN, map_sf$NAME_2_CLEAN)
  if (length(unmatched) > 0L) {
    warning("Municipalities missing from the map: ", paste(unmatched, collapse = ", "))
  }

  map_with_data <- map_sf |>
    left_join(waste_by_muni, by = "NAME_2_CLEAN")

  my_palette <- colorRampPalette(palette_cols)(256)

  p <- ggplot(map_with_data) +
    # Silence ggplot2's unknown `text` aesthetic warning on geom_sf (consumed by ggplotly).
    suppressWarnings(geom_sf(aes(
      fill = avg_value,
      text = paste0(
        "Municipality: ", NAME_2, "<br>",
        ifelse(is.na(avg_value),
               "No wood or paper waste recorded",
               paste0(tooltip_label, ": ", scales::comma(avg_value, accuracy = 0.01), " t<br>",
                      "Years with recorded waste: ", years_with_waste, " of ", n_years))
      )
    ))) +
    scale_fill_gradientn(
      colours  = my_palette,
      name     = legend_title,
      labels   = scales::comma,
      na.value = "grey80"
    ) +
    theme_minimal() +
    theme(
      legend.position = "right",
      axis.text       = element_blank(),
      axis.ticks      = element_blank()
    )

  ggplotly(p, tooltip = "text") |>
    layout(
      xaxis = list(autorange = TRUE),
      yaxis = list(autorange = TRUE),
      annotations = list(list(
        text = paste0(
          "Boundaries: <a href='https://www.geoboundaries.org/'>geoBoundaries</a>, ",
          "<a href='https://www.openstreetmap.org/copyright'>© OpenStreetMap contributors</a> (ODbL)"
        ),
        x = 0, y = 0, xref = "paper", yref = "paper", xanchor = "left", yanchor = "bottom",
        showarrow = FALSE, font = list(size = 11, color = "#6c757d")
      ))
    ) |>
    apply_plot_theme(
      kind = "map",
      legend_position = "none",
      filename = export_filename
    )
}

plot_heatmap_by_region <- function(data) {
  summarized_data <- data |>
    group_by(year, statistical_region) |>
    summarize(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop")

  if (nrow(summarized_data) == 0L) {
    return(empty_plot())
  }

  plot_ly(
    data = summarized_data,
    x = ~as.factor(year),
    y = ~statistical_region,
    z = ~total_collected,
    type = "heatmap",
    colors = colorRamp(PALETTES$sequential_blue),
    hovertemplate = "<b>%{y}</b><br>Year: %{x}<br>%{z:,.1f} tons<extra></extra>",
    showscale = TRUE,
    colorbar = list(title = "Tons"),
    xgap = 1,
    ygap = 1
  ) |>
    apply_plot_theme(
      kind = "cartesian",
      legend_position = "none",
      x_title = "Year",
      y_title = "Statistical Region",
      y_format = NULL,
      filename = "coll_heatmap_region_by_year"
    ) |>
    layout(plot_bgcolor = "white")
}

coll_management_data <- read_csv("data/coll_management_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste",
                     "waste_handed_to_collectors_RS", "waste_delivered_to_operators_RS",
                     "waste_sent_to_EU", "waste_sent_to_non_EU"),
                   "coll_management_combined.csv")

df_long_management <- coll_management_data |>
  select(statistical_region, type_of_waste, year, all_of(management_source_spec$raw)) |>
  pivot_longer(
    cols = all_of(management_source_spec$raw),
    names_to = "source",
    values_to = "total_waste_given_away"
  ) |>
  group_by(year, statistical_region, type_of_waste, source) |>
  summarise(total_waste_given_away = sum(total_waste_given_away, na.rm = TRUE), .groups = "drop")

### ------------ Treatment Data ------------
trt_storage_data <- read_csv("data/trt_storage_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste",
                     "waste_stored_start_year", "waste_stored_end_year"),
                   "trt_storage_combined.csv")

trt_collected_data <- read_csv("data/trt_collected_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste",
                     "waste_newly_received", "untreated_waste_from_storage_start_year",
                     "waste_received_own_waste", "waste_received_from_generators",
                     "waste_received_from_collectors", "waste_received_from_treatment",
                     "waste_received_from_EU", "waste_received_from_non_EU"),
                   "trt_collected_combined.csv") |>
  drop_na()

trt_treatment_data <- read_csv("data/trt_treatment_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "type_of_waste", "waste_category",
                     "treatment_process", "waste_for_processing"),
                   "trt_treatment_combined.csv") |>
  filter(!treatment_process %in% "BO")  # BO: stored or passed on without treatment

trt_municipal_waste_received_data <- read_csv("data/trt_municipal_waste_received_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "name_of_municipality",
                     "type_of_waste", "waste_collected_by_municipality"),
                   "trt_municipal_waste_received_combined.csv")

trt_input_treatment_data <- read_csv("data/trt_input_treatment_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "type_of_waste", "mass_change"),
                   "trt_input_treatment_combined.csv") |>
  group_by(year, type_of_waste) |>
  summarise(mass_change = sum(mass_change, na.rm = TRUE), .groups = "drop")

trt_management_data <- read_csv("data/trt_management_combined.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "input_waste_name",
                     "waste_handed_to_collectors_RS", "waste_delivered_to_operators_RS",
                     "waste_sent_to_EU", "waste_sent_to_non_EU"),
                   "trt_management_combined.csv")

IN_SCOPE_EWC_CODES <- c(
  "02 01 07", "03 01 01", "03 01 05", "03 01 99", "03 03 01", "03 03 08",
  "15 01 01", "15 01 03", "17 02 01", "19 12 01", "19 12 07",
  "20 01 01", "20 01 37*", "20 01 38", "20 03 07"
)

is_in_scope_code <- function(code) {
  !is.na(code) & (code %in% IN_SCOPE_EWC_CODES | (startsWith(code, "03 01 ") & !startsWith(code, "03 01 04")))
}

trt_management_22_23_24 <- read_csv("data/trt_management_22_23_24.csv", show_col_types = FALSE) |>
  validate_columns(c("year", "statistical_region", "treatment_inlet_delivered_waste_code",
                     "input_waste_name", "treatment_operation", "further_treatment_envisaged",
                     "waste_sent_to_self_storage_end_year", "waste_sent_to_collector_SI",
                     "waste_sent_to_treatment_operator", "waste_sent_to_EU_member_states",
                     "waste_sent_to_non_EU_countries", "waste_sent_to_no_further_management"),
                   "trt_management_22_23_24.csv") |>
  filter(is_in_scope_code(treatment_inlet_delivered_waste_code))

# Static startup summaries (treatment received)
yearly_detailed <- trt_collected_data |>
  group_by(year) |>
  summarize(
    total_waste = sum(waste_newly_received, na.rm = TRUE),
    untreated_waste_from_storage_start_year = sum(untreated_waste_from_storage_start_year, na.rm = TRUE),
    waste_received_own_waste = sum(waste_received_own_waste, na.rm = TRUE),
    waste_received_from_generators = sum(waste_received_from_generators, na.rm = TRUE),
    waste_received_from_collectors = sum(waste_received_from_collectors, na.rm = TRUE),
    waste_received_from_treatment = sum(waste_received_from_treatment, na.rm = TRUE),
    waste_received_from_EU = sum(waste_received_from_EU, na.rm = TRUE),
    waste_received_from_non_EU = sum(waste_received_from_non_EU, na.rm = TRUE),
    .groups = "drop"
  ) |>
  # not reported in this table before 2022
  mutate(untreated_waste_from_storage_start_year = if_else(year >= 2022, untreated_waste_from_storage_start_year, NA_real_))

yearly_trt_received_long <- yearly_detailed |>
  select(year, all_of(names(trt_received_labels))) |>
  pivot_longer(
    cols = all_of(names(trt_received_labels)),
    names_to = "source",
    values_to = "amount"
  ) |>
  mutate(source_label = dplyr::recode(source, !!!trt_received_labels))

yearly_trt_opening_stock <- yearly_detailed |>
  select(year, amount = untreated_waste_from_storage_start_year) |>
  filter(!is.na(amount))

region_total <- trt_collected_data |>
  group_by(statistical_region) |>
  summarize(total_waste = sum(waste_newly_received, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(total_waste))

waste_type_total <- trt_collected_data |>
  group_by(type_of_waste) |>
  summarize(total_waste = sum(waste_newly_received, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(total_waste)) |>
  mutate(waste_label = abbreviate_waste_label(type_of_waste))

### ------------ Overview (Combined) ------------
total_waste_generated      <- sum(gnr_data$generated_in_the_year, na.rm = TRUE)
total_waste_collected      <- sum(coll_received_data$total_waste_collected, na.rm = TRUE)
total_waste_for_processing <- sum(trt_treatment_data$waste_for_processing, na.rm = TRUE)

# Coverage-consistent growth rates (P5)
.prod_by_yr <- coll_received_data |>
  group_by(year) |>
  summarise(v = sum(waste_from_producers_no_record + waste_from_producers_with_record, na.rm = TRUE), .groups = "drop") |>
  arrange(year)
cagr_producers_16_24 <- calc_cagr(.prod_by_yr$v[1L], .prod_by_yr$v[nrow(.prod_by_yr)], diff(range(.prod_by_yr$year)))

.muni_20_24 <- coll_municipal_collected_data |>
  filter(year >= 2020) |>
  group_by(year) |>
  summarise(v = sum(waste_by_municipality, na.rm = TRUE), .groups = "drop") |>
  arrange(year)
cagr_municipal_20_24 <- calc_cagr(.muni_20_24$v[1L], .muni_20_24$v[nrow(.muni_20_24)], diff(range(.muni_20_24$year)))

hazardous_wood_gnr_total <- sum(
  gnr_data$generated_in_the_year[grepl("20 01 37\\*", gnr_data$type_of_waste)],
  na.rm = TRUE
)

combined_waste_data <- gnr_data |>
  select(year, statistical_region, type_of_waste, waste_category, value = generated_in_the_year) |>
  mutate(metric = "Generated") |>
  bind_rows(
    coll_received_data |>
      select(year, statistical_region, type_of_waste, waste_category, value = total_waste_collected) |>
      mutate(metric = "Collected"),
    trt_treatment_data |>
      select(year, statistical_region, type_of_waste, waste_category, value = waste_for_processing) |>
      mutate(metric = "For Processing")
  ) |>
  filter(statistical_region != "NEOPREDELJENO") |>
  mutate(material_group = classify_material_group(type_of_waste))

trt_inflow_decomp_data <- trt_collected_data |>
  mutate(
    material_group = classify_material_group(type_of_waste),
    `Own + Generators` = waste_received_own_waste + waste_received_from_generators,
    `From Collectors` = waste_received_from_collectors,
    `Imports (EU + Non-EU)` = waste_received_from_EU + waste_received_from_non_EU,
    `From Treatment (multi-step)` = waste_received_from_treatment
  ) |>
  select(year, material_group, `Own + Generators`, `From Collectors`,
         `Imports (EU + Non-EU)`, `From Treatment (multi-step)`) |>
  pivot_longer(
    cols = c(`Own + Generators`, `From Collectors`, `Imports (EU + Non-EU)`, `From Treatment (multi-step)`),
    names_to = "inflow_source",
    values_to = "amount"
  )

# shinyServer ----
shinyServer(function(input, output, session) {

  observeEvent(input$sidebarItemExpanded, {
    if (identical(input$sidebarItemExpanded, "ANALYSIS")) {
      updateTabItems(session, "sidebar", selected = "hiddenAnalysis")
    }
  })

  ## ------------ OVERVIEW ------------
  overview_filtered <- reactive({
    sel <- input$material_filter_overview
    if (is.null(sel) || identical(sel, "all")) {
      combined_waste_data
    } else {
      combined_waste_data |> filter(as.character(material_group) == sel)
    }
  })

  overview_inflow_filtered <- reactive({
    sel <- input$material_filter_overview
    if (is.null(sel) || identical(sel, "all")) {
      trt_inflow_decomp_data
    } else {
      trt_inflow_decomp_data |> filter(as.character(material_group) == sel)
    }
  })

  overview_totals <- reactive({
    sel <- input$material_filter_overview
    if (is.null(sel) || identical(sel, "all")) {
      list(
        gen      = total_waste_generated,
        coll     = total_waste_collected,
        proc     = total_waste_for_processing,
        sub_gen  = "2016\u20132024",
        sub_coll = "2016\u20132024",
        sub_proc = "2016\u20132024"
      )
    } else {
      g <- sum(gnr_data$generated_in_the_year[as.character(classify_material_group(gnr_data$type_of_waste)) == sel], na.rm = TRUE)
      c_val <- sum(coll_received_data$total_waste_collected[as.character(classify_material_group(coll_received_data$type_of_waste)) == sel], na.rm = TRUE)
      p_val <- sum(trt_treatment_data$waste_for_processing[as.character(classify_material_group(trt_treatment_data$type_of_waste)) == sel], na.rm = TRUE)
      list(
        gen      = g,
        coll     = c_val,
        proc     = p_val,
        sub_gen  = paste0(fmt_pct(g, total_waste_generated), " of all generated"),
        sub_coll = paste0(fmt_pct(c_val, total_waste_collected), " of all collected"),
        sub_proc = paste0(fmt_pct(p_val, total_waste_for_processing), " of all processed")
      )
    }
  })

  output$totalWasteGeneration <- renderInfoBox({
    tots <- overview_totals()
    metric_info_box(
      title = "Total Waste Generated",
      value = fmt_tons(tots$gen, 0, " t"),
      subtitle = tots$sub_gen,
      icon_name = "industry",
      color = "blue",
      width = 4
    )
  })

  output$totalWasteCollected <- renderInfoBox({
    tots <- overview_totals()
    metric_info_box(
      title = "Total Waste Collected",
      value = fmt_tons(tots$coll, 0, " t"),
      subtitle = tots$sub_coll,
      icon_name = "truck",
      color = "orange",
      width = 4
    )
  })

  output$totalWasteForProcessing <- renderInfoBox({
    tots <- overview_totals()
    metric_info_box(
      title = "Total Waste for Processing",
      value = fmt_tons(tots$proc, 0, " t"),
      subtitle = tots$sub_proc,
      icon_name = "recycle",
      color = "green",
      width = 4
    )
  })

  output$overviewGrowthCallout <- renderUI({
    tags$div(
      class = "growth-strip",
      tags$span(tags$strong("Producers 2016\u20132024: "), cagr_producers_16_24),
      tags$span(class = "growth-sep", "\u00b7"),
      tags$span(tags$strong("Municipal origin 2020\u20132024: "), cagr_municipal_20_24),
      tags$span(class = "growth-sep", "\u00b7"),
      tags$span(tags$strong("Hazardous wood (20 01 37*): "), fmt_tons(hazardous_wood_gnr_total, 1, " t"), " generated, 0 t collected or treated")
    )
  })

  output$overviewPlot <- renderPlotly({
    d <- overview_filtered()
    if (nrow(d) == 0L) return(empty_plot())
    d |>
      group_by(year, metric) |>
      summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop") |>
      mutate(metric = factor(metric, levels = c("Generated", "Collected", "For Processing"))) |>
      plot_ly(
        x = ~year,
        y = ~total_value,
        color = ~metric,
        colors = PALETTES$metrics,
        type = "scatter",
        mode = "lines+markers",
        hovertemplate = "<b>%{fullData.name}</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>"
      ) |>
      layout(hovermode = "x unified") |>
      apply_plot_theme(
        kind = "cartesian",
        legend_position = "top",
        x_title = "Year",
        y_title = "Amount (tons)",
        filename = "combined_overview"
      ) |>
      layout(yaxis = list(rangemode = "tozero"))
  })

  output$overviewInflowDecomp <- renderPlotly({
    d <- overview_inflow_filtered() |>
      group_by(year, inflow_source) |>
      summarise(amount = sum(amount, na.rm = TRUE), .groups = "drop")
    if (nrow(d) == 0L) return(empty_plot())
    tot <- d |>
      group_by(year) |>
      summarise(amount = sum(amount, na.rm = TRUE), .groups = "drop")
    plot_stacked_with_total(
      df = d,
      x_col = "year",
      y_col = "amount",
      part_col = "inflow_source",
      palette = PALETTES$inflow_groups,
      total_df = tot,
      total_name = "Total Newly Received",
      x_title = "Year",
      y_title = "Amount Received (tons)",
      filename = "overview_inflow_decomposition"
    )
  })

  output$overviewPlotRegion <- renderPlotly({
    d <- overview_filtered()
    if (nrow(d) == 0L) return(empty_plot())
    d |>
      group_by(statistical_region, metric) |>
      summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop") |>
      mutate(
        statistical_region = fct_reorder(statistical_region, total_value, .fun = sum, .desc = TRUE),
        metric = factor(metric, levels = c("Generated", "Collected", "For Processing"))
      ) |>
      plot_ly(
        x = ~statistical_region,
        y = ~total_value,
        color = ~metric,
        colors = PALETTES$metrics,
        type = "bar",
        orientation = "v",
        hovertemplate = "<b>%{x}</b><br>%{fullData.name}: %{y:,.1f} tons<extra></extra>"
      ) |>
      layout(barmode = "stack") |>
      apply_plot_theme(
        kind = "cartesian",
        legend_position = "top",
        x_title = "Statistical Region",
        y_title = "Amount (tons)",
        filename = "overview_by_region"
      )
  })

  output$overviewPlotType <- renderPlotly({
    d <- overview_filtered()
    if (nrow(d) == 0L) return(empty_plot())
    d |>
      group_by(type_of_waste, metric) |>
      summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop") |>
      group_by(type_of_waste) |>
      mutate(total_waste = sum(total_value)) |>
      ungroup() |>
      arrange(total_waste) |>
      mutate(
        waste_label = abbreviate_waste_label(type_of_waste),
        waste_label = factor(waste_label, levels = unique(waste_label)),
        metric = factor(metric, levels = c("Generated", "Collected", "For Processing"))
      ) |>
      plot_ly(
        y = ~waste_label,
        x = ~total_value,
        color = ~metric,
        colors = PALETTES$metrics,
        customdata = ~type_of_waste,
        hovertemplate = "<b>%{customdata}</b><br>%{fullData.name}: %{x:,.1f} tons<extra></extra>",
        type = "bar",
        orientation = "h"
      ) |>
      layout(barmode = "stack") |>
      apply_plot_theme(
        kind = "cartesian",
        legend_position = "top",
        x_title = "Amount (tons)",
        y_title = "Type of Waste",
        y_format = NULL,
        x_format = ",.0f",
        filename = "overview_by_type"
      )
  })

  ## ------------ GENERATION ------------
  output$totalWasteGenerated <- renderInfoBox({
    metric_info_box(
      title = "Total Waste Generated",
      value = fmt_tons(total_waste_generated, 0, " t"),
      subtitle = "2016-2024",
      icon_name = "trash",
      color = "blue",
      width = 3
    )
  })

  output$totalTransferredRS <- renderInfoBox({
    metric_info_box(
      title = "Transferred for Treatment (RS)",
      value = fmt_tons(total_transferred_RS, 0, " t"),
      subtitle = paste0(fmt_pct(total_transferred_RS, total_waste_generated), " of generated"),
      icon_name = "truck",
      color = "purple",
      width = 3
    )
  })

  output$totalTreatedByProducer <- renderInfoBox({
    metric_info_box(
      title = "Treated by Producer",
      value = fmt_tons(total_treated_by_producer, 0, " t"),
      subtitle = paste0(fmt_pct(total_treated_by_producer, total_waste_generated), " of generated"),
      icon_name = "recycle",
      color = "green",
      width = 3
    )
  })

  output$totalSentEU <- renderInfoBox({
    metric_info_box(
      title = "Sent to EU",
      value = fmt_tons(total_sent_EU, 0, " t"),
      subtitle = paste0(
        fmt_pct(total_sent_EU, total_waste_generated), " of generated | ",
        fmt_tons(total_sent_outside_EU, 0, " t"), " outside EU"
      ),
      icon_name = "plane",
      color = "yellow",
      width = 3
    )
  })

  output$combinedWastePlot <- renderPlotly({
    combined_data <- gnr_data |>
      group_by(year) |>
      summarize(
        `Generated` = sum(generated_in_the_year, na.rm = TRUE),
        `Transferred (RS)` = sum(waste_transferred_for_treatment_in_RS, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(
        cols = c("Generated", "Transferred (RS)"),
        names_to = "series",
        values_to = "amount"
      )

    plot_multi_lines(
      df = combined_data,
      x_col = "year",
      y_col = "amount",
      group_col = "series",
      colors = PALETTES$generation_combined[c("Generated", "Transferred (RS)")],
      y_title = "Amount (tons)",
      filename = "gnr_total_waste_combined_year",
      legend_position = "top"
    )
  })

  output$wasteCategoryPlot <- renderPlotly({
    if (identical(input$plot_selection_waste_category, "Annual Trend")) {
      d <- gnr_data |>
        group_by(waste_category, year) |>
        summarize(total_generated = sum(generated_in_the_year, na.rm = TRUE), .groups = "drop")

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "total_generated",
        group_col = "waste_category",
        colors = waste_category_colors,
        top_n = 6L,
        x_title = "Year",
        y_title = "Generated Waste (tons)",
        filename = "gnr_waste_by_category_trend"
      )
    } else {
      d <- gnr_data |>
        group_by(waste_category) |>
        summarize(total_generated = sum(generated_in_the_year, na.rm = TRUE), .groups = "drop")

      plot_ranked_bar(
        df = d,
        label_col = "waste_category",
        value_col = "total_generated",
        x_title = "Total Generated Waste (tons)",
        accent = unname(PALETTES$generation_combined[["Generated"]]),
        filename = "gnr_waste_by_category_ranked"
      )
    }
  })

  output$generationBreakdownPlot <- renderPlotly({
    if (identical(input$gen_breakdown_dim, "type")) {
      d <- gnr_data |>
        group_by(type_of_waste, year) |>
        summarize(amount = sum(generated_in_the_year, na.rm = TRUE), .groups = "drop") |>
        mutate(waste_label = abbreviate_waste_label(type_of_waste))

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "amount",
        group_col = "waste_label",
        colors = waste_colors_abbr,
        full_label_col = "type_of_waste",
        top_n = 5L,
        x_title = "Year",
        y_title = "Generated Waste (tons)",
        filename = "gnr_waste_by_type_year"
      )
    } else {
      d <- gnr_data |>
        group_by(statistical_region, year) |>
        summarize(amount = sum(generated_in_the_year, na.rm = TRUE), .groups = "drop")

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "amount",
        group_col = "statistical_region",
        colors = region_colors,
        top_n = 5L,
        x_title = "Year",
        y_title = "Generated Waste (tons)",
        filename = "gnr_waste_by_region_year"
      )
    }
  })

  output$transferredExplorerPlot <- renderPlotly({
    dim_choice <- if (is.null(input$gen_transferred_dim)) "total" else input$gen_transferred_dim

    if (dim_choice == "region") {
      d <- gnr_data |>
        group_by(statistical_region, year) |>
        summarize(amount = sum(waste_transferred_for_treatment_in_RS, na.rm = TRUE), .groups = "drop")

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "amount",
        group_col = "statistical_region",
        colors = region_colors,
        top_n = 5L,
        x_title = "Year",
        y_title = "Amount Transferred (tons)",
        filename = "gnr_waste_transferred_by_region_year"
      )
    } else if (dim_choice == "type") {
      d <- gnr_data |>
        group_by(type_of_waste, year) |>
        summarize(amount = sum(waste_transferred_for_treatment_in_RS, na.rm = TRUE), .groups = "drop") |>
        mutate(waste_label = abbreviate_waste_label(type_of_waste))

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "amount",
        group_col = "waste_label",
        colors = waste_colors_abbr,
        full_label_col = "type_of_waste",
        top_n = 5L,
        x_title = "Year",
        y_title = "Amount Transferred (tons)",
        filename = "gnr_waste_transferred_by_type_year"
      )
    } else {
      d <- gnr_data |>
        group_by(year) |>
        summarize(amount = sum(waste_transferred_for_treatment_in_RS, na.rm = TRUE), .groups = "drop")

      plot_single_line(
        df = d,
        x_col = "year",
        y_col = "amount",
        color = unname(PALETTES$generation_combined[["Transferred (RS)"]]),
        name = "Transferred (RS)",
        y_title = "Amount Transferred (tons)",
        filename = "gnr_total_waste_transferred_by_year"
      )
    }
  })

  output$wasteStorage <- renderPlotly({
    waste_start_end <- gnr_data |>
      group_by(year) |>
      summarize(
        start_of_year = sum(temporarily_stored_start_year, na.rm = TRUE),
        end_of_year = sum(temporarily_stored_end_year, na.rm = TRUE),
        .groups = "drop"
      )

    plot_storage_dumbbell(
      df = waste_start_end,
      year_col = "year",
      start_col = "start_of_year",
      end_col = "end_of_year",
      x_title = "Year",
      y_title = "Amount Stored (tons)",
      filename = "gnr_waste_start_end_comparison"
    )
  })

  output$storageBreakdownPlot <- renderPlotly({
    pt <- if (is.null(input$gen_storage_point)) "end" else input$gen_storage_point
    dim_choice <- if (is.null(input$gen_storage_dim)) "region" else input$gen_storage_dim
    val_col <- if (pt == "start") "temporarily_stored_start_year" else "temporarily_stored_end_year"
    pt_lbl <- if (pt == "start") "Start of Year" else "End of Year"

    if (dim_choice == "total") {
      d <- gnr_data |>
        group_by(year) |>
        summarize(amount = sum(.data[[val_col]], na.rm = TRUE), .groups = "drop")

      plot_single_line(
        df = d,
        x_col = "year",
        y_col = "amount",
        color = unname(PALETTES$storage[[pt_lbl]]),
        name = paste0("Stored (", pt_lbl, ")"),
        y_title = "Amount Stored (tons)",
        filename = paste0("gnr_waste_stored_", pt, "_total")
      )
    } else if (dim_choice == "type") {
      d <- gnr_data |>
        group_by(type_of_waste, year) |>
        summarize(amount = sum(.data[[val_col]], na.rm = TRUE), .groups = "drop") |>
        mutate(waste_label = abbreviate_waste_label(type_of_waste))

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "amount",
        group_col = "waste_label",
        colors = waste_colors_abbr,
        full_label_col = "type_of_waste",
        top_n = 5L,
        x_title = "Year",
        y_title = "Amount Stored (tons)",
        filename = paste0("gnr_waste_stored_", pt, "_by_type")
      )
    } else {
      d <- gnr_data |>
        group_by(statistical_region, year) |>
        summarize(amount = sum(.data[[val_col]], na.rm = TRUE), .groups = "drop")

      plot_focus_lines(
        df = d,
        x_col = "year",
        y_col = "amount",
        group_col = "statistical_region",
        colors = region_colors,
        top_n = 5L,
        x_title = "Year",
        y_title = "Amount Stored (tons)",
        filename = paste0("gnr_waste_stored_", pt, "_by_region")
      )
    }
  })

  ## ------------ COLLECTION ------------
  ### Storage ----
  observe({
    yrs <- range(coll_storage_data$year, na.rm = TRUE)
    updateSliderInput(session, "year_selection_coll_storage",
                      min = yrs[1], max = yrs[2], value = yrs)
    updateSelectizeInput(
      session,
      "region_selection_coll_storage",
      choices = sort(unique(na.omit(coll_storage_data$statistical_region))),
      selected = NULL
    )
    updateSelectizeInput(
      session,
      "type_of_waste_selection_coll_storage",
      choices = sort(unique(na.omit(coll_storage_data$type_of_waste))),
      selected = NULL
    )
  })

  output$selectedPlot1 <- renderPlotly({
    yr <- input$year_selection_coll_storage
    if (length(yr) != 2L || any(is.na(yr))) {
      return(empty_plot())
    }

    filtered_data <- coll_storage_data |>
      filter(year >= yr[1], year <= yr[2])

    if (length(input$region_selection_coll_storage) > 0L) {
      filtered_data <- filtered_data |>
        filter(statistical_region %in% input$region_selection_coll_storage)
    }
    if (length(input$type_of_waste_selection_coll_storage) > 0L) {
      filtered_data <- filtered_data |>
        filter(type_of_waste %in% input$type_of_waste_selection_coll_storage)
    }

    if (nrow(filtered_data) == 0L) {
      return(empty_plot())
    }

    yearly_data <- filtered_data |>
      group_by(year) |>
      summarize(
        start_of_year = sum(waste_stored_start_year, na.rm = TRUE),
        end_of_year = sum(waste_stored_end_year, na.rm = TRUE),
        .groups = "drop"
      ) |>
      filter(!is.na(year), is.finite(year)) |>
      arrange(year)

    plot_storage_dumbbell(
      df = yearly_data,
      year_col = "year",
      start_col = "start_of_year",
      end_col = "end_of_year",
      x_title = "Year",
      y_title = "Waste Amount (tons)",
      filename = "coll_storage_year_start_end"
    )
  })

  ### Received ----
  output$totalWasteFromProducersNoRecord <- renderInfoBox({
    metric_info_box(
      title = "From Producers (No Record)",
      value = fmt_tons(waste_from_producers_no_record, 0, " t"),
      subtitle = paste0(fmt_pct(waste_from_producers_no_record, total_waste_collected), " of total received"),
      icon_name = "truck",
      color = "yellow",
      width = 3
    )
  })

  output$totalWasteFromProducers <- renderInfoBox({
    metric_info_box(
      title = "From Producers (With Record)",
      value = fmt_tons(waste_from_producers_with_record, 0, " t"),
      subtitle = paste0(fmt_pct(waste_from_producers_with_record, total_waste_collected), " of total received"),
      icon_name = "truck",
      color = "aqua",
      width = 3
    )
  })

  output$totalWasteFromCollectors <- renderInfoBox({
    metric_info_box(
      title = "From Collectors (RS)",
      value = fmt_tons(waste_from_collectors_RS, 0, " t"),
      subtitle = paste0(fmt_pct(waste_from_collectors_RS, total_waste_collected), " of total received"),
      icon_name = "truck",
      color = "green",
      width = 3
    )
  })

  output$totalWasteFromProcessors <- renderInfoBox({
    metric_info_box(
      title = "From Processors (RS)",
      value = fmt_tons(waste_from_processors_RS, 0, " t"),
      subtitle = paste0(fmt_pct(waste_from_processors_RS, total_waste_collected), " of total received"),
      icon_name = "truck",
      color = "purple",
      width = 3
    )
  })

  output$totalWasteReceivedByYear <- renderPlotly({
    total_df <- yearly_data_received |>
      select(year, amount = total_collected)

    plot_stacked_with_total(
      df = yearly_data_received_long,
      x_col = "year",
      y_col = "amount",
      part_col = "source_label",
      palette = PALETTES$received_source,
      total_df = total_df,
      total_name = "Total Received",
      x_title = "Year",
      y_title = "Waste Received (tons)",
      filename = "coll_waste_received_by_year",
      legend_position = "top"
    )
  })

  observe({
    updateSelectizeInput(
      session,
      "region_filter",
      choices = sort(unique(as.character(na.omit(df_long_received$statistical_region)))),
      selected = NULL
    )
  })

  filtered_received_data <- reactive({
    data <- df_long_received |>
      filter(!is.na(statistical_region))

    if (length(input$region_filter) > 0L) {
      data <- data |>
        filter(as.character(statistical_region) %in% input$region_filter)
    }
    if (length(input$source_filter) > 0L) {
      # Support both raw column names (current ui.R) and display labels
      selected_raw <- ifelse(
        input$source_filter %in% names(source_mapping),
        source_mapping[input$source_filter],
        input$source_filter
      )
      data <- data |>
        filter(source %in% unname(selected_raw))
    }
    data
  })

  output$selectedPlot2 <- renderPlotly({
    data <- filtered_received_data()
    if (nrow(data) == 0L) {
      return(empty_plot())
    }

    data_summarized <- data |>
      mutate(source = factor(source, levels = received_source_spec$raw, labels = received_source_spec$label)) |>
      group_by(statistical_region, source) |>
      summarize(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop")

    if (nrow(data_summarized) == 0L || all(data_summarized$total_collected == 0)) {
      return(empty_plot())
    }

    plot_type <- if (is.null(input$plot_type_coll_received)) "Stacked Bar Chart" else input$plot_type_coll_received

    base_plot <- ggplot(
      data_summarized,
      aes(
        x = statistical_region,
        y = total_collected,
        fill = source,
        text = paste0(
          "<b>", statistical_region, "</b><br>",
          source, "<br>",
          fmt_tons(total_collected, 1, " tons")
        )
      )
    ) +
      labs(x = "Statistical Region", y = "Total Received Waste (tons)") +
      scale_fill_manual(values = received_color_mapping, name = "Source") +
      scale_y_continuous(labels = scales::comma) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))

    gg <- switch(
      plot_type,
      "Stacked Bar Chart" = base_plot + geom_col(color = "#ffffff", linewidth = 0.3),
      "Grouped Bar Chart" = base_plot + geom_col(position = "dodge", color = "#ffffff", linewidth = 0.3),
      "Faceted Bar Chart" = base_plot +
        geom_col(color = "#ffffff", linewidth = 0.3) +
        facet_wrap(~ source, ncol = 1, scales = "free_y"),
      base_plot + geom_col(color = "#ffffff", linewidth = 0.3)
    )

    legend_pos <- if (plot_type == "Faceted Bar Chart") "right" else "top"
    slug <- tolower(gsub("[^A-Za-z0-9]+", "_", plot_type))

    ggplotly(gg, tooltip = "text") |>
      layout(hovermode = "closest") |>
      apply_plot_theme(
        kind = "cartesian",
        legend_position = legend_pos,
        x_title = "Statistical Region",
        y_title = "Total Received Waste (tons)",
        y_format = if (plot_type == "Faceted Bar Chart") NULL else ",.0f",
        filename = paste0("coll_waste_received_", slug)
      )
  })

  ### Municipalities ----
  observe({
    unique_regions <- sort(unique(na.omit(df_long_municipal$statistical_region)))
    unique_types   <- sort(unique(na.omit(df_long_municipal$type_of_waste)))
    unique_years   <- sort(unique(na.omit(df_long_collected$year)))

    updateSelectInput(session, "region1",
                      choices = unique_regions,
                      selected = unique_regions[1L])
    updateSelectInput(session, "waste_type",
                      choices = unique_types,
                      selected = unique_types[1L])
    updateNumericInput(session, "top_n_municipal", min = 1, max = 10, value = 5)
    updateSelectInput(session, "selected_year",
                      choices = unique_years,
                      selected = unique_years[1L])
  })

  filtered_municipal_data <- reactive({
    req(input$region1, input$waste_type)
    top_n <- require_top_n(input$top_n_municipal)

    region_waste_data <- df_long_municipal |>
      filter(
        statistical_region %in% input$region1,
        type_of_waste == input$waste_type
      )

    if (nrow(region_waste_data) == 0L) {
      return(region_waste_data)
    }

    top_municipalities <- region_waste_data |>
      group_by(name_of_municipality) |>
      summarize(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop") |>
      slice_max(order_by = total_collected, n = top_n, with_ties = FALSE)

    region_waste_data |>
      filter(name_of_municipality %in% top_municipalities$name_of_municipality)
  })

  output$maxWasteMunicipality <- renderInfoBox({
    fd <- filtered_municipal_data()
    if (is.null(fd) || nrow(fd) == 0L) {
      return(metric_info_box(
        title = "Top Municipality",
        value = "\u2014",
        subtitle = "No matching data",
        icon_name = "recycle",
        color = "green",
        width = 12
      ))
    }

    max_muni <- fd |>
      group_by(name_of_municipality) |>
      summarize(total_waste = sum(total_collected, na.rm = TRUE), .groups = "drop") |>
      arrange(desc(total_waste)) |>
      slice(1L)

    metric_info_box(
      title = "Top Municipality",
      value = max_muni$name_of_municipality[[1L]],
      subtitle = paste0("Collected: ", fmt_tons(max_muni$total_waste[[1L]], 0, " t")),
      icon_name = "recycle",
      color = "green",
      width = 12
    )
  })

  output$municipalComparison <- renderPlotly({
    fd <- filtered_municipal_data()
    if (is.null(fd) || nrow(fd) == 0L) {
      return(empty_plot())
    }

    muni_summary <- fd |>
      group_by(year, name_of_municipality) |>
      summarise(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop")

    n_munis <- n_distinct(muni_summary$name_of_municipality)

    plot_multi_lines(
      df = muni_summary,
      x_col = "year",
      y_col = "total_collected",
      group_col = "name_of_municipality",
      colors = municipal_colors,
      y_title = "Amount Collected (tons)",
      filename = "coll_municipal_comparison",
      legend_position = if (n_munis <= 5L) "top" else "right"
    )
  })

  output$plot1 <- renderPlotly({
    summarized_data <- df_long_collected |>
      group_by(year) |>
      summarize(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop")

    plot_single_line(
      df = summarized_data,
      x_col = "year",
      y_col = "total_collected",
      color = "#0173B2",
      name = "Total Municipal Waste Collected",
      y_title = "Amount Collected (tons)",
      filename = "coll_total_waste_by_year"
    ) |>
      add_break_annotation(2020, "2020: +25 reporting companies")
  })

  output$plot2 <- renderPlotly({
    req(input$selected_year)
    top_n <- require_top_n(input$top_n)

    summarized_data <- df_long_collected |>
      filter(year == input$selected_year) |>
      group_by(name_of_municipality) |>
      summarize(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop") |>
      slice_max(order_by = total_collected, n = top_n, with_ties = FALSE)

    plot_ranked_bar(
      df = summarized_data,
      label_col = "name_of_municipality",
      value_col = "total_collected",
      x_title = "Amount Collected (tons)",
      accent = "#0173B2",
      filename = "coll_waste_by_municipality"
    )
  })

  output$municipalParetoPlot <- renderPlotly({
    muni_20_24 <- df_long_collected |>
      filter(year >= 2020) |>
      group_by(name_of_municipality) |>
      summarise(total_collected = sum(total_collected, na.rm = TRUE), .groups = "drop")
    plot_pareto_municipalities(
      df = muni_20_24,
      label_col = "name_of_municipality",
      value_col = "total_collected",
      top_n = 25L,
      filename = "coll_municipal_pareto"
    )
  })

  output$plot3 <- renderPlotly({
    plot_waste_map(
      data            = df_long_collected,
      value_col       = "total_collected",
      tooltip_label   = "Average per year",
      legend_title    = "Average per Year\n(tons, 2018\u20132024)",
      export_filename = "coll_waste_map"
    )
  })

  output$plot4 <- renderPlotly({
    plot_top5_other_stacked(
      df = df_long_collected,
      value_col = "total_collected",
      y_title = "Amount Collected (tons)",
      filename = "coll_waste_types_by_year"
    )
  })

  output$plot5 <- renderPlotly({
    plot_heatmap_by_region(df_long_collected)
  })

  ### Management ----
  observe({
    regions <- sort(unique(na.omit(df_long_management$statistical_region)))
    waste_types <- sort(unique(na.omit(df_long_management$type_of_waste)))
    available_years <- df_long_management$year

    updateSelectInput(session, "region",
                      choices = regions,
                      selected = regions[1L])
    updateSelectInput(session, "wasteType",
                      choices = waste_types,
                      selected = waste_types[1L])
    updateSliderInput(session, "yearRange",
                      min = min(available_years, na.rm = TRUE),
                      max = max(available_years, na.rm = TRUE),
                      value = c(min(available_years, na.rm = TRUE), max(available_years, na.rm = TRUE)))
    updateSelectInput(session, "yearFilter",
                      choices = c("All Years", sort(unique(available_years))),
                      selected = "All Years")
  })

  output$totalWasteTrend <- renderPlotly({
    by_source <- df_long_management |>
      group_by(year, source) |>
      summarise(total_waste = sum(total_waste_given_away, na.rm = TRUE), .groups = "drop") |>
      mutate(source_label = dplyr::recode(as.character(source), !!!source_labels))

    total_by_year <- df_long_management |>
      group_by(year) |>
      summarise(total_waste = sum(total_waste_given_away, na.rm = TRUE), .groups = "drop")

    plot_stacked_with_total(
      df = by_source,
      x_col = "year",
      y_col = "total_waste",
      part_col = "source_label",
      palette = PALETTES$management_source,
      total_df = total_by_year,
      total_name = "Total Amount",
      x_title = "Year",
      y_title = "Amount (tons)",
      filename = "coll_waste_management_trend_year",
      legend_position = "top"
    )
  })

  output$wasteByRegion <- renderPlotly({
    d <- df_long_management |>
      group_by(statistical_region) |>
      summarise(total_waste = sum(total_waste_given_away, na.rm = TRUE), .groups = "drop")

    plot_ranked_bar(
      df = d,
      label_col = "statistical_region",
      value_col = "total_waste",
      x_title = "Amount (tons)",
      accent = "#1b76d2",
      filename = "coll_waste_management_by_region"
    )
  })

  output$wasteByTypeAndYear <- renderPlotly({
    yr_filter <- if (is.null(input$yearFilter)) "All Years" else input$yearFilter
    d <- if (identical(yr_filter, "All Years")) {
      df_long_management
    } else {
      df_long_management |> filter(year == yr_filter)
    }

    d <- d |>
      group_by(type_of_waste) |>
      summarise(total_waste = sum(total_waste_given_away, na.rm = TRUE), .groups = "drop") |>
      mutate(waste_label = abbreviate_waste_label(type_of_waste))

    plot_ranked_bar(
      df = d,
      label_col = "waste_label",
      value_col = "total_waste",
      full_label_col = "type_of_waste",
      x_title = "Amount (tons)",
      accent = "#1b76d2",
      filename = "coll_waste_management_by_type"
    )
  })

  filtered_collection_management_data <- reactive({
    yr <- input$yearRange
    if (is.null(input$region) || !nzchar(input$region) ||
        is.null(input$wasteType) || !nzchar(input$wasteType) ||
        length(yr) != 2L || any(is.na(yr))) {
      return(df_long_management[0L, , drop = FALSE])
    }

    df_long_management |>
      filter(
        year >= yr[1L], year <= yr[2L],
        statistical_region == input$region,
        type_of_waste == input$wasteType
      )
  })

  output$detailedPlot <- renderPlotly({
    plot_data <- filtered_collection_management_data()
    if (nrow(plot_data) == 0L) {
      return(empty_plot())
    }

    plot_data <- plot_data |>
      mutate(source_clean = dplyr::recode(as.character(source), !!!source_labels))

    slug <- tolower(gsub("[^A-Za-z0-9]+", "_", paste(input$region, input$wasteType)))

    plot_multi_lines(
      df = plot_data,
      x_col = "year",
      y_col = "total_waste_given_away",
      group_col = "source_clean",
      colors = source_colors,
      y_title = "Amount (tons)",
      filename = paste0("coll_waste_management_", slug),
      legend_position = "top"
    )
  })

  ## ------------ TREATMENT ------------
  ### Storage ----
  observe({
    yrs <- range(trt_storage_data$year, na.rm = TRUE)
    updateSliderInput(session, "year_range_trt_storage",
                      min = yrs[1], max = yrs[2], value = yrs)
    updateSelectizeInput(
      session,
      "waste_type_trt_storage",
      choices = sort(unique(na.omit(trt_storage_data$type_of_waste))),
      selected = NULL
    )
    updateSelectizeInput(
      session,
      "region_trt_storage",
      choices = sort(unique(na.omit(trt_storage_data$statistical_region))),
      selected = NULL
    )
  })

  output$storageTrendsStartEnd <- renderPlotly({
    yr <- input$year_range_trt_storage
    if (length(yr) != 2L || any(is.na(yr))) {
      return(empty_plot())
    }

    filtered <- trt_storage_data |>
      filter(year >= yr[1L], year <= yr[2L])

    if (length(input$waste_type_trt_storage) > 0L) {
      filtered <- filtered |>
        filter(type_of_waste %in% input$waste_type_trt_storage)
    }
    if (length(input$region_trt_storage) > 0L) {
      filtered <- filtered |>
        filter(statistical_region %in% input$region_trt_storage)
    }

    if (nrow(filtered) == 0L) {
      return(empty_plot())
    }

    yearly_data <- filtered |>
      group_by(year) |>
      summarize(
        start_of_year = sum(waste_stored_start_year, na.rm = TRUE),
        end_of_year = if (all(is.na(waste_stored_end_year))) NA_real_ else sum(waste_stored_end_year, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(year)

    p <- plot_storage_dumbbell(
      df = yearly_data,
      year_col = "year",
      start_col = "start_of_year",
      end_col = "end_of_year",
      x_title = "Year",
      y_title = "Waste Amount (tons)",
      filename = "trt_storage_year_start_end"
    )

    if (2022 >= min(yearly_data$year) && 2022 <= max(yearly_data$year)) {
      p <- add_break_annotation(p, 2022, "2022: definition break")
    }
    p
  })

  ### Received ----
  output$plot_yearly <- renderPlotly({
    total_df <- yearly_detailed |>
      select(year, amount = total_waste)

    plot_stacked_with_total(
      df = yearly_trt_received_long,
      x_col = "year",
      y_col = "amount",
      part_col = "source_label",
      palette = PALETTES$trt_received_source,
      total_df = total_df,
      total_name = "Total Newly Received",
      extra_line_df = yearly_trt_opening_stock,
      extra_line_name = "Opening Stock, Untreated (not in total)",
      x_title = "Year",
      y_title = "Amount Received (tons)",
      filename = "trt_waste_received_year",
      legend_position = "top"
    )
  })

  output$regionalPlot <- renderPlotly({
    plot_ranked_bar(
      df = region_total,
      label_col = "statistical_region",
      value_col = "total_waste",
      x_title = "Newly Received Waste (tons)",
      accent = "#1b76d2",
      filename = "trt_waste_received_region_bar"
    )
  })

  output$plot_waste_type <- renderPlotly({
    plot_ranked_bar(
      df = waste_type_total,
      label_col = "waste_label",
      value_col = "total_waste",
      full_label_col = "type_of_waste",
      x_title = "Newly Received Waste (tons)",
      accent = "#1b76d2",
      filename = "trt_waste_received_type_year"
    )
  })

  ### Operations ----
  observe({
    yrs <- range(trt_treatment_data$year, na.rm = TRUE)
    updateSliderInput(session, "year_range_trt_treatment",
                      min = yrs[1], max = yrs[2], value = yrs)
    updateSelectizeInput(
      session,
      "category_trt_treatment",
      choices = sort(unique(na.omit(trt_treatment_data$waste_category))),
      selected = NULL
    )
    updateSelectizeInput(
      session,
      "region_trt_treatment",
      choices = sort(unique(na.omit(trt_treatment_data$statistical_region))),
      selected = NULL
    )
    updateSelectizeInput(
      session,
      "trt_process_trt_treatment",
      choices = sort(unique(na.omit(trt_treatment_data$treatment_process))),
      selected = NULL
    )
    updateSelectizeInput(
      session,
      "waste_type_trt_treatment",
      choices = sort(unique(na.omit(trt_treatment_data$type_of_waste))),
      selected = NULL
    )
  })

  observeEvent(input$category_trt_treatment, {
    if (length(input$category_trt_treatment) > 0L) {
      available_types <- trt_treatment_data |>
        filter(waste_category %in% input$category_trt_treatment) |>
        pull(type_of_waste) |>
        unique() |>
        sort()
      valid_sel <- intersect(input$waste_type_trt_treatment, available_types)
      updateSelectizeInput(
        session,
        "waste_type_trt_treatment",
        choices = available_types,
        selected = if (length(valid_sel) > 0L) valid_sel else NULL
      )
    } else {
      all_types <- sort(unique(na.omit(trt_treatment_data$type_of_waste)))
      valid_sel <- intersect(input$waste_type_trt_treatment, all_types)
      updateSelectizeInput(
        session,
        "waste_type_trt_treatment",
        choices = all_types,
        selected = if (length(valid_sel) > 0L) valid_sel else NULL
      )
    }
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  filtered_treatment_data <- reactive({
    yr <- input$year_range_trt_treatment
    if (length(yr) != 2L || any(is.na(yr))) {
      return(trt_treatment_data[0L, , drop = FALSE])
    }

    data <- trt_treatment_data |>
      filter(
        year >= yr[1L],
        year <= yr[2L],
        statistical_region != "NEOPREDELJENO"
      )

    if (length(input$category_trt_treatment) > 0L) {
      data <- data |> filter(waste_category %in% input$category_trt_treatment)
    }
    if (length(input$region_trt_treatment) > 0L) {
      data <- data |> filter(statistical_region %in% input$region_trt_treatment)
    }
    if (length(input$trt_process_trt_treatment) > 0L) {
      data <- data |> filter(treatment_process %in% input$trt_process_trt_treatment)
    }
    if (length(input$waste_type_trt_treatment) > 0L) {
      data <- data |> filter(type_of_waste %in% input$waste_type_trt_treatment)
    }

    data
  })

  output$plot_waste_treatment <- renderPlotly({
    raw_d <- filtered_treatment_data()
    if (is.null(raw_d) || nrow(raw_d) == 0L) {
      return(empty_plot())
    }
    d <- raw_d |>
      group_by(year, type_of_waste, waste_category) |>
      summarize(waste_for_processing = sum(waste_for_processing, na.rm = TRUE), .groups = "drop") |>
      mutate(waste_label = abbreviate_waste_label(type_of_waste))

    top_n_val <- if (length(input$waste_type_trt_treatment) > 0L) {
      length(unique(d$waste_label))
    } else {
      5L
    }

    plot_focus_lines(
      df = d,
      x_col = "year",
      y_col = "waste_for_processing",
      group_col = "waste_label",
      colors = waste_colors_abbr,
      full_label_col = "type_of_waste",
      top_n = top_n_val,
      x_title = "Year",
      y_title = "Amount Entering Treatment (tons)",
      filename = "trt_waste_treatment_over_time_by_waste_type"
    )
  })

  output$treatmentHierarchyPlot <- renderPlotly({
    raw_d <- filtered_treatment_data()
    if (is.null(raw_d) || nrow(raw_d) == 0L) {
      return(empty_plot())
    }
    d <- raw_d |>
      mutate(
        material_group = classify_material_group(type_of_waste),
        eu_hierarchy   = classify_eu_hierarchy(treatment_process)
      )
    if (identical(input$hierarchy_view_mode, "year")) {
      plot_hierarchy_100pct(
        df = d,
        x_col = "year",
        y_col = "waste_for_processing",
        group_col = "eu_hierarchy",
        palette = PALETTES$eu_hierarchy,
        x_title = "Year",
        filename = "trt_eu_hierarchy_by_year"
      )
    } else {
      plot_hierarchy_100pct(
        df = d,
        x_col = "material_group",
        y_col = "waste_for_processing",
        group_col = "eu_hierarchy",
        palette = PALETTES$eu_hierarchy,
        x_title = "Material Group",
        filename = "trt_eu_hierarchy_by_material"
      )
    }
  })

  ### Municipal Waste Collected ----
  observe({
    yrs <- range(trt_municipal_waste_received_data$year, na.rm = TRUE)
    updateSliderInput(session, "year_range_trt_municipal",
                      min = yrs[1], max = yrs[2], value = yrs)
  })

  output$regionPlot <- renderPlotly({
    region_data <- trt_municipal_waste_received_data |>
      group_by(statistical_region) |>
      summarise(total_waste = sum(waste_collected_by_municipality, na.rm = TRUE), .groups = "drop")

    plot_ranked_bar(
      df = region_data,
      label_col = "statistical_region",
      value_col = "total_waste",
      x_title = "Waste Collected (tons)",
      accent = "#1b76d2",
      filename = "trt_municipal_waste_received_by_region"
    )
  })

  output$wasteTypePlot <- renderPlotly({
    waste_type_data <- trt_municipal_waste_received_data |>
      filter(!is.na(type_of_waste)) |>
      group_by(type_of_waste) |>
      summarise(total_waste = sum(waste_collected_by_municipality, na.rm = TRUE), .groups = "drop") |>
      mutate(waste_label = abbreviate_waste_label(type_of_waste))

    plot_ranked_bar(
      df = waste_type_data,
      label_col = "waste_label",
      value_col = "total_waste",
      full_label_col = "type_of_waste",
      x_title = "Waste Collected (tons)",
      accent = "#1b76d2",
      filename = "trt_waste_type_total_bar"
    )
  })

  output$wasteMap <- renderPlotly({
    plot_waste_map(
      data            = trt_municipal_waste_received_data,
      value_col       = "waste_collected_by_municipality",
      tooltip_label   = "Average per year",
      legend_title    = "Average per Year\n(tons, 2018\u20132021)",
      export_filename = "trt_municipal_waste_received_map"
    )
  })

  trt_municipal_by_year <- reactive({
    yr <- input$year_range_trt_municipal
    if (length(yr) != 2L || any(is.na(yr))) {
      return(trt_municipal_waste_received_data[0L, , drop = FALSE])
    }

    trt_municipal_waste_received_data |>
      filter(year >= yr[1L], year <= yr[2L]) |>
      group_by(year, name_of_municipality) |>
      summarise(total_waste = sum(waste_collected_by_municipality, na.rm = TRUE), .groups = "drop")
  })

  output$trendPlot <- renderPlotly({
    total_waste_by_muni <- trt_municipal_by_year()
    if (is.null(total_waste_by_muni) || nrow(total_waste_by_muni) == 0L) {
      return(empty_plot())
    }
    top_n <- require_top_n(input$top_n_trt_municipal)

    top_municipalities <- total_waste_by_muni |>
      group_by(name_of_municipality) |>
      summarise(total_waste = sum(total_waste, na.rm = TRUE), .groups = "drop") |>
      slice_max(order_by = total_waste, n = top_n, with_ties = FALSE) |>
      pull(name_of_municipality)

    filtered_data <- total_waste_by_muni |>
      filter(name_of_municipality %in% top_municipalities)

    n_munis <- length(top_municipalities)

    plot_multi_lines(
      df = filtered_data,
      x_col = "year",
      y_col = "total_waste",
      group_col = "name_of_municipality",
      colors = municipal_colors,
      y_title = "Waste Collected (tons)",
      filename = "trt_municipal_waste_received_trend",
      legend_position = if (n_munis <= 5L) "top" else "right"
    )
  })

  ### Input Treatment ----
  observe({
    yrs <- range(trt_input_treatment_data$year, na.rm = TRUE)
    updateSliderInput(session, "year_filter",
                      min = yrs[1], max = yrs[2], value = yrs)
    updateSelectizeInput(
      session,
      "waste_type_filter",
      choices = sort(unique(na.omit(trt_input_treatment_data$type_of_waste))),
      selected = NULL
    )
  })

  output$inputTreatmentByYear <- renderPlotly({
    yr <- input$year_filter
    if (length(yr) != 2L || any(is.na(yr))) {
      return(empty_plot())
    }

    df <- trt_input_treatment_data |>
      filter(year >= yr[1L], year <= yr[2L])

    if (length(input$waste_type_filter) > 0L) {
      df <- df |> filter(type_of_waste %in% input$waste_type_filter)
    }

    plot_diverging_mass_change(
      df = df,
      year_col = "year",
      value_col = "mass_change",
      type_col = "type_of_waste",
      filename = "trt_input_treatment_by_year"
    )
  })

  ### Management ----
  current_dataset_key <- reactive({
    if (identical(input$dataset_selector, "data_2022_2024")) "data_2022_2024" else "data_2020_2024"
  })

  current_spec <- reactive({
    trt_mgmt_specs[[current_dataset_key()]]
  })

  current_dataset <- reactive({
    if (current_dataset_key() == "data_2020_2024") trt_management_data else trt_management_22_23_24
  })

  observe({
    data <- current_dataset()
    spec <- current_spec()
    dest_cols <- names(spec$cols)

    yrs <- range(data$year, na.rm = TRUE)
    updateSliderInput(session, "year_filter_mgmt",
                      min = yrs[1], max = yrs[2], value = yrs)

    ranked_wastes <- data |>
      mutate(.total_sent = sum_cols(data, dest_cols)) |>
      group_by(input_waste_name) |>
      summarise(total = sum(.total_sent, na.rm = TRUE), .groups = "drop") |>
      arrange(desc(total)) |>
      pull(input_waste_name)

    default_waste <- if (length(ranked_wastes) > 0L) ranked_wastes[[1L]] else NULL

    updateSelectizeInput(
      session,
      "waste_type_filter_mgmt",
      choices = ranked_wastes,
      selected = default_waste
    )

    regions_ranked <- if (!is.null(default_waste)) {
      sub_w <- data |> filter(input_waste_name == default_waste)
      sub_w |>
        mutate(.total_sent = sum_cols(sub_w, dest_cols)) |>
        group_by(statistical_region) |>
        summarise(total = sum(.total_sent, na.rm = TRUE), .groups = "drop") |>
        arrange(desc(total)) |>
        pull(statistical_region)
    } else {
      character(0)
    }

    default_region <- if (length(regions_ranked) > 0L) regions_ranked[[1L]] else NULL

    updateSelectizeInput(
      session,
      "region_filter_mgmt",
      choices = sort(unique(na.omit(data$statistical_region))),
      selected = default_region
    )

    if (current_dataset_key() == "data_2022_2024") {
      updateSelectizeInput(
        session,
        "treatment_operation_filter",
        choices = sort(unique(na.omit(data$treatment_operation))),
        selected = NULL
      )
      updateSelectizeInput(
        session,
        "further_treatment_filter",
        choices = sort(unique(na.omit(data$further_treatment_envisaged))),
        selected = NULL
      )
    }
  })

  filtered_treatment_management_data <- reactive({
    data <- current_dataset()
    yr <- input$year_filter_mgmt
    if (length(yr) != 2L || any(is.na(yr)) ||
        length(input$waste_type_filter_mgmt) == 0L ||
        length(input$region_filter_mgmt) == 0L) {
      return(data[0L, , drop = FALSE])
    }

    res <- data |>
      filter(
        year >= yr[1L], year <= yr[2L],
        input_waste_name %in% input$waste_type_filter_mgmt,
        statistical_region %in% input$region_filter_mgmt
      )

    if (current_dataset_key() == "data_2022_2024") {
      if (length(input$treatment_operation_filter) > 0L) {
        res <- res |> filter(treatment_operation %in% input$treatment_operation_filter)
      }
      if (length(input$further_treatment_filter) > 0L) {
        res <- res |> filter(further_treatment_envisaged %in% input$further_treatment_filter)
      }
    }
    res
  })

  sankey_data <- reactive({
    data <- filtered_treatment_management_data()
    if (nrow(data) == 0L) {
      return(data.frame(source = character(0), target = character(0), value = numeric(0),
                        stringsAsFactors = FALSE))
    }

    spec <- current_spec()
    dest_cols <- names(spec$cols)
    dest_map <- spec$cols
    data$.total_sent <- sum_cols(data, dest_cols)

    if (current_dataset_key() == "data_2020_2024") {
      input_to_output <- data |>
        group_by(input_waste_name, output_waste_name) |>
        summarise(value = sum(.total_sent, na.rm = TRUE), .groups = "drop") |>
        filter(value > 0) |>
        mutate(
          source = paste0(input_waste_name, " (Input)"),
          target = paste0(output_waste_name, " (Output)")
        ) |>
        select(source, target, value)

      output_to_destination <- data |>
        select(output_waste_name, all_of(dest_cols)) |>
        pivot_longer(cols = all_of(dest_cols), names_to = "destination", values_to = "value") |>
        mutate(
          source = paste0(output_waste_name, " (Output)"),
          target = dplyr::recode(destination, !!!dest_map)
        ) |>
        group_by(source, target) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        filter(value > 0)

      bind_rows(input_to_output, output_to_destination)
    } else {
      input_to_treatment <- data |>
        group_by(input_waste_name, treatment_operation) |>
        summarise(value = sum(.total_sent, na.rm = TRUE), .groups = "drop") |>
        filter(value > 0) |>
        mutate(
          source = paste0(input_waste_name, " (Input)"),
          target = operation_node(treatment_operation)
        ) |>
        select(source, target, value)

      treatment_to_output <- data |>
        group_by(treatment_operation, output_waste_name) |>
        summarise(value = sum(.total_sent, na.rm = TRUE), .groups = "drop") |>
        filter(value > 0) |>
        mutate(
          source = operation_node(treatment_operation),
          target = paste0(output_waste_name, " (Output)")
        ) |>
        select(source, target, value)

      output_to_further <- data |>
        group_by(output_waste_name, further_treatment_envisaged) |>
        summarise(value = sum(.total_sent, na.rm = TRUE), .groups = "drop") |>
        filter(value > 0) |>
        mutate(
          source = paste0(output_waste_name, " (Output)"),
          target = paste0(further_treatment_envisaged, " (Further Treatment)")
        ) |>
        select(source, target, value)

      further_to_destination <- data |>
        select(further_treatment_envisaged, all_of(dest_cols)) |>
        pivot_longer(cols = all_of(dest_cols), names_to = "destination", values_to = "value") |>
        mutate(
          source = paste0(further_treatment_envisaged, " (Further Treatment)"),
          target = dplyr::recode(destination, !!!dest_map)
        ) |>
        group_by(source, target) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        filter(value > 0)

      bind_rows(input_to_treatment, treatment_to_output, output_to_further, further_to_destination)
    }
  })

  output$sankeyMgmtLegend <- renderUI({
    stages <- current_spec()$stages
    pills <- lapply(names(stages), function(key) {
      tags$span(
        class = "sankey-pill",
        tags$span(
          class = "sankey-swatch",
          style = paste0("background-color:", unname(PALETTES$sankey_stages[[key]]), ";")
        ),
        unname(stages[[key]])
      )
    })
    tags$div(class = "sankey-legend", pills)
  })

  output$sankeyManagement <- renderPlotly({
    sankey_df <- sankey_data()
    if (is.null(sankey_df) || nrow(sankey_df) == 0L) {
      return(empty_plot())
    }

    all_nodes <- unique(c(sankey_df$source, sankey_df$target))
    links <- sankey_df |>
      mutate(
        source_idx = match(source, all_nodes) - 1L,
        target_idx = match(target, all_nodes) - 1L
      )

    node_colors <- vapply(all_nodes, function(node) {
      if (grepl("\\(Input\\)$", node)) {
        unname(PALETTES$sankey_stages[["Input"]])
      } else if (grepl("\\(Treatment\\)$", node)) {
        unname(PALETTES$sankey_stages[["Treatment"]])
      } else if (grepl("\\(Output\\)$", node)) {
        unname(PALETTES$sankey_stages[["Output"]])
      } else if (grepl("\\(Further Treatment\\)$", node)) {
        unname(PALETTES$sankey_stages[["Further"]])
      } else if (node %in% all_mgmt_destinations) {
        unname(PALETTES$sankey_stages[["Destination"]])
      } else {
        unname(PALETTES$sankey_stages[["Other"]])
      }
    }, character(1), USE.NAMES = FALSE)

    node_labels <- vapply(all_nodes, function(node) {
      if (node %in% all_mgmt_destinations) {
        return(node)
      }
      base <- sub("\\s*\\((Input|Treatment|Output|Further Treatment)\\)$", "", node)
      abbreviate_waste_label(base, max_chars = 32)
    }, character(1), USE.NAMES = FALSE)

    plot_ly(
      type = "sankey",
      orientation = "h",
      node = list(
        label = node_labels,
        customdata = all_nodes,
        hovertemplate = "%{customdata}<br>%{value:,.1f} tons<extra></extra>",
        color = node_colors,
        pad = 15,
        thickness = 20,
        line = list(color = "#1f2937", width = 0.5)
      ),
      link = list(
        source = links$source_idx,
        target = links$target_idx,
        value = links$value,
        color = "rgba(100, 116, 139, 0.28)",
        hovertemplate = "%{source.customdata} \u2192 %{target.customdata}<br>%{value:,.1f} tons<extra></extra>"
      )
    ) |>
      apply_plot_theme(
        kind = "sankey",
        legend_position = "none",
        filename = paste0("trt_management_sankey_", current_dataset_key())
      )
  })

  output$wasteSummaryTable <- renderTable({
    data <- filtered_treatment_management_data()
    if (is.null(data) || nrow(data) == 0L) {
      return(data.frame(Message = "No data matches the current filters.", stringsAsFactors = FALSE))
    }

    dest_map <- current_spec()$cols
    dest_cols <- names(dest_map)

    summary_df <- data |>
      mutate(`Total (tons)` = sum_cols(data, dest_cols)) |>
      group_by(input_waste_name) |>
      summarise(
        across(all_of(dest_cols), \(x) sum(x, na.rm = TRUE)),
        `Total (tons)` = sum(`Total (tons)`, na.rm = TRUE),
        .groups = "drop"
      ) |>
      rename(!!!setNames(dest_cols, unname(dest_map)), `Input Waste Type` = input_waste_name) |>
      arrange(desc(`Total (tons)`))

    totals_row <- summary_df |>
      summarise(across(where(is.numeric), \(x) sum(x, na.rm = TRUE))) |>
      mutate(`Input Waste Type` = "TOTAL", .before = 1L)

    format_summary_table(bind_rows(summary_df, totals_row))
  }, striped = FALSE, hover = TRUE, bordered = FALSE, spacing = "m")
})
