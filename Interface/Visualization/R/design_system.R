# Design system foundation for the Wood Waste Management Shiny dashboard.
# Centralizes typography, high-contrast palettes, plotly theming, label
# abbreviation, layout helpers, and numeric table formatting.

DASHBOARD_FONT <- "Arial, Helvetica, sans-serif"

.received_source_palette <- c(
  "From Producers (No Record)"   = "#E69F00",
  "From Producers (With Record)" = "#56B4E9",
  "From Collectors (RS)"         = "#009E73",
  "From Processors (RS)"         = "#483e8c"
)

.management_source_palette <- c(
  "Waste Handed to Collectors (RS)"   = "#1b76d2",
  "Waste Delivered to Operators (RS)" = "#483e8c",
  "Waste Sent to EU"                  = "#de8f05",
  "Waste Sent to Non-EU"              = "#dc533d"
)

PALETTES <- list(
  metrics = c(
    "Generated"      = "#0173B2",
    "Collected"      = "#DE8F05",
    "For Processing" = "#029E73"
  ),
  storage = c(
    "Start of Year" = "#1b76d2",
    "End of Year"   = "#dc8969"
  ),
  received_source   = .received_source_palette,
  received_trend    = c("Total Received" = "#111827", .received_source_palette),
  management_source = .management_source_palette,
  management_trend  = c("Total Amount" = "#111827", .management_source_palette),
  waste_types = c(
    "Forestry Waste (02 01 07)"                                        = "#1f5c2e",
    "Bark and Cork Waste (03 01 01)"                                   = "#7a4424",
    "Sawdust/Shavings/Cuttings (03 01 05)"                             = "#c89b5e",
    "Waste from Sorting of Paper and Cardboard for Recycling (03 03 08)" = "#1b76d2",
    "Paper and Cardboard Packaging (15 01 01)"                         = "#56b4e9",
    "Wooden Packaging (15 01 03)"                                      = "#d96b1f",
    "Construction Wood Waste (17 02 01)"                               = "#9c6644",
    "Paper and Cardboard from Waste Treatment (19 12 01)"              = "#483e8c",
    "Wood Waste from Treatment (not 19 12 06) (19 12 07)"              = "#b8860b",
    "Paper and Cardboard from Municipal Waste (20 01 01)"              = "#3b8299",
    "Non-hazardous Wood from Municipal Waste (20 01 38)"               = "#e09f3e",
    "Bulky Municipal Waste (20 03 07)"                                 = "#5c6773",
    "Other Unspecified Wood Waste (03 01 99)"                          = "#9b6b8e",
    "Bark and Wood Waste from Pulp/Paper Production (03 03 01)"        = "#029e73",
    "Wood Containing Hazardous Substances (20 01 37*)"                 = "#c73e1d"
  ),
  waste_categories = c(
    "Agricultural/Forestry Waste"   = "#029E73",
    "Wood/Paper Production Waste"   = "#8B4513",
    "Packaging Waste"               = "#0173B2",
    "Construction/Demolition Waste" = "#5C6773",
    "Waste Treatment Residues"      = "#DE8F05",
    "Municipal Waste"               = "#483E8C"
  ),
  regions = c(
    "GORENJSKA"             = "#0173B2",
    "GORIŠKA"               = "#DE8F05",
    "JUGOVZHODNA SLOVENIJA" = "#029E73",
    "KOROŠKA"               = "#C73E1D",
    "OBALNO-KRAŠKA"         = "#483E8C",
    "OSREDNJESLOVENSKA"     = "#8B4513",
    "PODRAVSKA"             = "#CC78BC",
    "POMURSKA"              = "#5C6773",
    "POSAVSKA"              = "#8E9B2E",
    "PRIMORSKO-NOTRANJSKA"  = "#2B9EB3",
    "SAVINJSKA"             = "#E09F5A",
    "ZASAVSKA"              = "#66A67B",
    "NEOPREDELJENO"         = "#9CA3AF"
  ),
  municipal = RColorBrewer::brewer.pal(10, "Paired"),
  generation_combined = c(
    "Generated"           = "#0173B2",
    "Treated by Producer" = "#029E73",
    "Transferred (RS)"    = "#483e8c",
    "Sent to EU"          = "#DE8F05",
    "Sent Outside EU"     = "#C73E1D"
  )
)

rm(.received_source_palette, .management_source_palette)

.truncate_prefix <- function(text, budget) {
  if (budget <= 0L) {
    return("")
  }
  if (nchar(text) <= budget) {
    return(text)
  }
  cut <- substr(text, 1L, budget)
  next_char <- substr(text, budget + 1L, budget + 1L)
  if (!grepl("^[[:space:],;:/\\-]$", next_char)) {
    space_pos <- gregexpr("\\s", cut)[[1L]]
    last_space <- space_pos[length(space_pos)]
    if (last_space >= floor(budget * 0.6)) {
      cut <- substr(cut, 1L, last_space - 1L)
    }
  }
  sub("[[:space:],;:/\\-]+$", "", cut)
}

abbreviate_waste_label <- function(x, max_chars = 38) {
  if (length(x) == 0L) {
    return(character(0))
  }
  x_chr <- as.character(x)
  ewc_pattern <- "\\s*\\([0-9]{2}\\s+[0-9]{2}\\s+[0-9]{2}\\*?\\)\\s*$"

  vapply(x_chr, function(label) {
    if (is.na(label) || nchar(label) <= max_chars) {
      return(label)
    }

    m <- regexpr(ewc_pattern, label, perl = TRUE)
    if (m[1L] > 0L) {
      code_part <- paste0(" ", trimws(regmatches(label, m)))
      prefix <- trimws(substr(label, 1L, m[1L] - 1L))
      avail <- as.integer(max_chars) - nchar(code_part) - 1L
      if (avail <= 0L) {
        trimmed_code <- trimws(code_part)
        return(substr(trimmed_code, 1L, max_chars))
      }
      short_prefix <- .truncate_prefix(prefix, avail)
      return(paste0(short_prefix, "\u2026", code_part))
    }

    avail <- as.integer(max_chars) - 1L
    if (avail <= 0L) {
      return(substr(label, 1L, max_chars))
    }
    paste0(.truncate_prefix(trimws(label), avail), "\u2026")
  }, character(1), USE.NAMES = FALSE)
}

apply_plot_theme <- function(
  p,
  kind = c("cartesian", "sankey", "pie", "map"),
  legend_position = c("top", "right", "none"),
  x_title = NULL,
  y_title = NULL,
  y_format = ",.0f",
  x_format = NULL
) {
  kind <- match.arg(kind)
  legend_position <- match.arg(legend_position)

  base_font <- list(family = DASHBOARD_FONT, size = 12, color = "#111827")

  layout_args <- list(
    p = p,
    font = base_font,
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    hoverlabel = list(
      bgcolor = "white",
      bordercolor = "#cbd5e1",
      font = base_font
    )
  )

  if (kind == "cartesian") {
    xaxis_cfg <- list(
      automargin = TRUE,
      showgrid = FALSE,
      zeroline = FALSE,
      linecolor = "#cbd5e1",
      tickfont = list(size = 12, color = "#111827"),
      titlefont = list(size = 13, color = "#111827")
    )
    if (!is.null(x_title)) {
      xaxis_cfg$title <- list(text = x_title, standoff = 10)
    }
    if (!is.null(x_format)) {
      xaxis_cfg$tickformat <- x_format
    }

    yaxis_cfg <- list(
      automargin = TRUE,
      showgrid = TRUE,
      gridcolor = "#e5e7eb",
      griddash = "dot",
      zeroline = TRUE,
      zerolinecolor = "#cbd5e1",
      tickfont = list(size = 12, color = "#111827"),
      titlefont = list(size = 13, color = "#111827")
    )
    if (!is.null(y_title)) {
      yaxis_cfg$title <- list(text = y_title, standoff = 10)
    }
    if (!is.null(y_format)) {
      yaxis_cfg$tickformat <- y_format
    }

    layout_args$xaxis <- xaxis_cfg
    layout_args$yaxis <- yaxis_cfg
  } else if (kind == "sankey") {
    layout_args$margin <- list(l = 20, r = 20, t = 50, b = 20)
  } else if (kind == "pie") {
    layout_args$margin <- list(l = 20, r = 20, t = 50, b = 20)
  } else if (kind == "map") {
    layout_args$margin <- list(l = 10, r = 10, t = 40, b = 10)
  }

  if (legend_position == "top") {
    layout_args$showlegend <- TRUE
    layout_args$legend <- list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = 1.04,
      yanchor = "bottom",
      bgcolor = "rgba(255,255,255,0)",
      font = list(family = DASHBOARD_FONT, size = 12, color = "#111827")
    )
    layout_args$margin <- utils::modifyList(
      if (is.null(layout_args$margin)) list(l = 60, r = 20, b = 50) else layout_args$margin,
      list(t = 72)
    )
  } else if (legend_position == "right") {
    layout_args$showlegend <- TRUE
    layout_args$legend <- list(
      orientation = "v",
      x = 1.02,
      xanchor = "left",
      y = 1,
      yanchor = "top",
      bgcolor = "rgba(255,255,255,0)",
      font = list(family = DASHBOARD_FONT, size = 12, color = "#111827")
    )
    if (is.null(layout_args$margin)) {
      layout_args$margin <- list(l = 60, r = 24, t = 50, b = 50)
    }
  } else {
    layout_args$showlegend <- FALSE
  }

  p <- do.call(plotly::layout, layout_args)
  plotly::config(
    p,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c("lasso2d", "select2d")
  )
}

plot_caption <- function(text) {
  shiny::tags$p(class = "figure-caption", text)
}

filter_panel <- function(...) {
  shiny::tags$div(class = "filter-card", ...)
}

filter_group <- function(icon_name, label, input_el) {
  shiny::tags$div(
    class = "filter-group",
    shiny::tags$label(
      class = "filter-label",
      if (!is.null(icon_name) && nzchar(icon_name)) shiny::icon(icon_name),
      label
    ),
    input_el
  )
}

format_summary_table <- function(df) {
  out <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  is_num <- vapply(out, is.numeric, logical(1))
  out[is_num] <- lapply(out[is_num], function(col) {
    formatted <- formatC(col, format = "f", digits = 1, big.mark = ",")
    formatted[is.na(col)] <- ""
    formatted
  })
  out
}
