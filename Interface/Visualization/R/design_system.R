# Design system foundation for the Wood Waste Management Shiny dashboard.
# Centralizes typography, high-contrast palettes, plotly theming, chart
# builders, label abbreviation, layout helpers, and numeric formatting.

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

.trt_received_palette <- c(
  "Own Waste"       = "#029E73",
  "From Generators" = "#0173B2",
  "From Collectors" = "#483E8C",
  "From Treatment"  = "#8B4513",
  "From EU"         = "#DE8F05",
  "From Non-EU"     = "#C73E1D"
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
  received_source     = .received_source_palette,
  received_trend      = c("Total Received" = "#111827", .received_source_palette),
  management_source   = .management_source_palette,
  management_trend    = c("Total Amount" = "#111827", .management_source_palette),
  trt_received_source = .trt_received_palette,
  sequential_blue     = c("#e7f2fe", "#94c1d9", "#1c6baf"),
  sankey_stages = c(
    "Input"       = "#0173B2",
    "Treatment"   = "#DE8F05",
    "Output"      = "#029E73",
    "Further"     = "#483E8C",
    "Destination" = "#C73E1D",
    "Other"       = "#9CA3AF"
  ),
  focus = c("#0173B2", "#DE8F05", "#029E73", "#483E8C", "#C73E1D", "#2B9EB3"),
  waste_types = c(
    "Forestry Waste (02 01 07)"                                        = "#1f5c2e",
    "Bark and Cork Waste (03 01 01)"                                   = "#7a4424",
    "Sawdust/Shavings/Cuttings (03 01 05)"                             = "#2b9eb3",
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
  municipal = c("#0173B2", "#DE8F05", "#029E73", "#483E8C", "#C73E1D",
                "#2B9EB3", "#8B4513", "#CC78BC", "#5C6773", "#8E9B2E"),
  generation_combined = c(
    "Generated"           = "#0173B2",
    "Treated by Producer" = "#029E73",
    "Transferred (RS)"    = "#483e8c",
    "Sent to EU"          = "#DE8F05",
    "Sent Outside EU"     = "#C73E1D"
  )
)

rm(.received_source_palette, .management_source_palette, .trt_received_palette)

fmt_tons <- function(x, digits = 0L, suffix = " t") {
  vapply(as.numeric(x), function(val) {
    if (is.na(val) || !is.finite(val)) {
      return("—")
    }
    paste0(formatC(val, format = "f", digits = digits, big.mark = ","), suffix)
  }, character(1), USE.NAMES = FALSE)
}

fmt_pct <- function(part, total, digits = 1L) {
  if (is.na(part) || is.na(total) || total == 0) {
    return("0%")
  }
  paste0(formatC(100 * part / total, format = "f", digits = digits), "%")
}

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

abbreviate_waste_label <- function(x, max_chars = 48) {
  if (length(x) == 0L) {
    return(character(0))
  }
  x_chr <- as.character(x)
  x_chr <- sub("^Paper and Cardboard from ", "Paper/Cardboard ", x_chr)
  x_chr <- sub("^Paper and Cardboard ", "Paper/Cardboard ", x_chr)
  x_chr <- sub("^Non-hazardous Wood from ", "Non-haz. Wood ", x_chr)
  x_chr <- sub("^Waste from Sorting of Paper and Cardboard for Recycling", "Paper/Cardboard Sorting", x_chr)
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

export_config <- function(p, filename, width = 1080, scale = 2) {
  if (is.null(filename) || !nzchar(filename)) {
    return(p)
  }
  plotly::config(
    p,
    toImageButtonOptions = list(
      format = "svg",
      filename = filename,
      width = width,
      scale = scale
    )
  )
}

apply_plot_theme <- function(
  p,
  kind = c("cartesian", "sankey", "pie", "map"),
  legend_position = c("top", "right", "none"),
  x_title = NULL,
  y_title = NULL,
  y_format = ",.0f",
  x_format = NULL,
  filename = NULL,
  export_width = 1080,
  export_scale = 2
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
  } else if (kind %in% c("sankey", "pie")) {
    layout_args$margin <- list(l = 20, r = 20, t = 28, b = 20)
  } else if (kind == "map") {
    layout_args$margin <- list(l = 10, r = 10, t = 24, b = 10)
  }

  if (legend_position == "top") {
    layout_args$showlegend <- TRUE
    layout_args$legend <- list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = 1.03,
      yanchor = "bottom",
      bgcolor = "rgba(255,255,255,0)",
      font = list(family = DASHBOARD_FONT, size = 12, color = "#111827")
    )
    layout_args$margin <- utils::modifyList(
      if (is.null(layout_args$margin)) list(l = 60, r = 20, b = 46) else layout_args$margin,
      list(t = 52)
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
      layout_args$margin <- list(l = 60, r = 24, t = 28, b = 46)
    }
  } else {
    layout_args$showlegend <- FALSE
    if (is.null(layout_args$margin)) {
      layout_args$margin <- list(l = 60, r = 24, t = 24, b = 46)
    }
  }

  p <- do.call(plotly::layout, layout_args)
  p <- plotly::config(
    p,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c("lasso2d", "select2d")
  )
  export_config(p, filename = filename, width = export_width, scale = export_scale)
}

empty_plot <- function(message = "No data matches the current filters.") {
  p <- plotly::plot_ly(
    x = numeric(0),
    y = numeric(0),
    type = "scatter",
    mode = "markers"
  ) |>
    plotly::add_annotations(
      text = message,
      x = 0.5,
      y = 0.5,
      xref = "paper",
      yref = "paper",
      showarrow = FALSE,
      font = list(family = DASHBOARD_FONT, size = 14, color = "#4b5563")
    ) |>
    plotly::layout(
      paper_bgcolor = "white",
      plot_bgcolor = "white",
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      margin = list(l = 20, r = 20, t = 20, b = 20)
    )
  plotly::config(p, displayModeBar = FALSE, displaylogo = FALSE)
}

add_break_annotation <- function(p, x_pos, label, y_ref = 0.98) {
  plotly::layout(
    p,
    shapes = list(list(
      type = "line",
      x0 = x_pos,
      x1 = x_pos,
      y0 = 0,
      y1 = 1,
      yref = "paper",
      line = list(color = "#64748b", width = 1.5, dash = "dot")
    )),
    annotations = list(list(
      x = x_pos,
      y = y_ref,
      yref = "paper",
      xanchor = "left",
      xshift = 6,
      text = label,
      showarrow = FALSE,
      bgcolor = "rgba(255,255,255,0.88)",
      bordercolor = "#cbd5e1",
      borderwidth = 1,
      borderpad = 4,
      font = list(family = DASHBOARD_FONT, size = 11.5, color = "#334155")
    ))
  )
}

plot_ranked_bar <- function(
  df,
  label_col,
  value_col,
  x_title = "Amount (tons)",
  y_title = NULL,
  accent = "#1b76d2",
  muted = "#94a3b8",
  highlight_top = TRUE,
  full_label_col = NULL,
  show_pct = TRUE,
  filename = NULL
) {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- as.data.frame(df, stringsAsFactors = FALSE)
  d$.val <- as.numeric(d[[value_col]])
  d <- d[!is.na(d$.val) & d$.val > 0, , drop = FALSE]
  if (nrow(d) == 0L) {
    return(empty_plot())
  }
  d <- d[order(d$.val, decreasing = FALSE), , drop = FALSE]
  d$.lbl <- as.character(d[[label_col]])
  d$.full <- if (!is.null(full_label_col) && full_label_col %in% names(d)) {
    as.character(d[[full_label_col]])
  } else {
    d$.lbl
  }
  total_sum <- sum(d$.val, na.rm = TRUE)
  d$.pct <- if (total_sum > 0) 100 * d$.val / total_sum else 0
  d$.text <- if (show_pct) {
    paste0(" ", formatC(d$.val, format = "f", digits = 0, big.mark = ","), " t (",
           formatC(d$.pct, format = "f", digits = 1), "%)")
  } else {
    paste0(" ", formatC(d$.val, format = "f", digits = 0, big.mark = ","), " t")
  }
  d$.hover <- paste0(
    "<b>", d$.full, "</b><br>",
    formatC(d$.val, format = "f", digits = 1, big.mark = ","), " tons (",
    formatC(d$.pct, format = "f", digits = 1), "%)"
  )
  n_rows <- nrow(d)
  bar_colors <- rep(accent, n_rows)
  if (highlight_top && n_rows > 1L) {
    bar_colors <- rep("#64748b", n_rows)
    bar_colors[n_rows] <- accent
  }
  is_unattr <- grepl("NEOPREDELJENO", d$.full, fixed = TRUE)
  bar_colors[is_unattr] <- muted

  d$.lbl_f <- factor(d$.lbl, levels = unique(d$.lbl))
  x_max <- max(d$.val, na.rm = TRUE) * 1.24

  p <- plotly::plot_ly(
    data = d,
    x = ~.val,
    y = ~.lbl_f,
    type = "bar",
    orientation = "h",
    marker = list(color = bar_colors),
    text = ~.text,
    textposition = "outside",
    cliponaxis = FALSE,
    textfont = list(family = DASHBOARD_FONT, size = 11.5, color = "#1f2937"),
    hovertext = ~.hover,
    hoverinfo = "text"
  ) |>
    apply_plot_theme(
      kind = "cartesian",
      legend_position = "none",
      x_title = x_title,
      y_title = y_title,
      x_format = ",.0f",
      y_format = NULL,
      filename = filename
    ) |>
    plotly::layout(
      xaxis = list(range = c(0, x_max), showgrid = TRUE, gridcolor = "#e5e7eb", griddash = "dot"),
      yaxis = list(showgrid = FALSE, zeroline = FALSE),
      margin = list(r = 90)
    )
  p
}

plot_focus_lines <- function(
  df,
  x_col,
  y_col,
  group_col,
  colors = NULL,
  full_label_col = NULL,
  top_n = 5L,
  x_title = "Year",
  y_title = "Amount (tons)",
  filename = NULL,
  export_width = 1080,
  export_scale = 2,
  legend_position = "right"
) {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- as.data.frame(df, stringsAsFactors = FALSE)
  d$.x <- d[[x_col]]
  d$.y <- as.numeric(d[[y_col]])
  d$.g <- as.character(d[[group_col]])
  d$.full <- if (!is.null(full_label_col) && full_label_col %in% names(d)) {
    as.character(d[[full_label_col]])
  } else {
    d$.g
  }

  totals <- stats::aggregate(.y ~ .g, data = d, FUN = function(z) sum(z, na.rm = TRUE))
  totals <- totals[order(totals$.y, decreasing = TRUE), , drop = FALSE]
  groups <- totals$.g
  top_groups <- head(groups, min(as.integer(top_n), length(groups)))
  bg_groups <- setdiff(groups, top_groups)

  p <- plotly::plot_ly()
  # Draw background context lines first so focus lines sit cleanly on top
  for (grp in bg_groups) {
    sub_d <- d[d$.g == grp, , drop = FALSE]
    sub_d <- sub_d[order(sub_d$.x), , drop = FALSE]
    p <- plotly::add_trace(
      p,
      data = sub_d,
      x = ~.x,
      y = ~.y,
      type = "scatter",
      mode = "lines",
      name = grp,
      legendgroup = "other_context",
      showlegend = FALSE,
      line = list(color = "rgba(148, 163, 184, 0.45)", width = 1.3),
      hovertext = paste0("<b>", sub_d$.full, "</b><br>Year: ", sub_d$.x, "<br>", fmt_tons(sub_d$.y, 1, " tons")),
      hoverinfo = "text"
    )
  }

  fallback_pal <- PALETTES$focus
  for (idx in seq_along(top_groups)) {
    grp <- top_groups[[idx]]
    sub_d <- d[d$.g == grp, , drop = FALSE]
    sub_d <- sub_d[order(sub_d$.x), , drop = FALSE]
    col_val <- if (!is.null(colors) && grp %in% names(colors)) {
      unname(colors[[grp]])
    } else {
      fallback_pal[((idx - 1L) %% length(fallback_pal)) + 1L]
    }
    p <- plotly::add_trace(
      p,
      data = sub_d,
      x = ~.x,
      y = ~.y,
      type = "scatter",
      mode = "lines+markers",
      name = grp,
      line = list(color = col_val, width = 2.4),
      marker = list(color = col_val, size = 6),
      hovertext = paste0("<b>", sub_d$.full, "</b><br>Year: ", sub_d$.x, "<br>", fmt_tons(sub_d$.y, 1, " tons")),
      hoverinfo = "text"
    )
  }

  if (length(bg_groups) > 0L) {
    p <- plotly::add_trace(
      p,
      x = d$.x[1],
      y = NA_real_,
      type = "scatter",
      mode = "lines",
      name = paste0("Other (", length(bg_groups), " muted)"),
      line = list(color = "#94a3b8", width = 1.5),
      hoverinfo = "skip"
    )
  }

  years <- sort(unique(d$.x))
  p <- apply_plot_theme(
    p,
    kind = "cartesian",
    legend_position = legend_position,
    x_title = x_title,
    y_title = y_title,
    filename = filename,
    export_width = export_width,
    export_scale = export_scale
  ) |>
    plotly::layout(
      hovermode = "closest",
      xaxis = list(tickmode = "array", tickvals = years, ticktext = as.character(years))
    )
  p
}

plot_storage_dumbbell <- function(
  df,
  year_col = "year",
  start_col = "start_of_year",
  end_col = "end_of_year",
  x_title = "Year",
  y_title = "Amount Stored (tons)",
  filename = NULL
) {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- as.data.frame(df, stringsAsFactors = FALSE)
  d$.yr <- d[[year_col]]
  d$.start <- as.numeric(d[[start_col]])
  d$.end <- as.numeric(d[[end_col]])
  d <- d[order(d$.yr), , drop = FALSE]
  d$.delta <- d$.end - d$.start
  d$.delta_lbl <- ifelse(
    is.na(d$.delta),
    "End of year not reported",
    ifelse(
      d$.delta >= 0,
      paste0("Net change: +", fmt_tons(d$.delta, 1, " t")),
      paste0("Net change: ", fmt_tons(d$.delta, 1, " t"))
    )
  )

  p <- plotly::plot_ly()
  # Connecting vertical segments per year show stock buildup or drawdown directly
  for (i in seq_len(nrow(d))) {
    if (is.na(d$.start[i]) || is.na(d$.end[i])) next
    seg_col <- if (d$.delta[i] >= 0) "rgba(220, 137, 105, 0.65)" else "rgba(27, 118, 210, 0.55)"
    p <- plotly::add_segments(
      p,
      x = d$.yr[i],
      xend = d$.yr[i],
      y = d$.start[i],
      yend = d$.end[i],
      line = list(color = seg_col, width = 3),
      showlegend = FALSE,
      hoverinfo = "skip"
    )
  }

  p <- p |>
    plotly::add_trace(
      data = d,
      x = ~.yr,
      y = ~.start,
      type = "scatter",
      mode = "lines+markers",
      name = "Start of Year",
      line = list(color = PALETTES$storage[["Start of Year"]], width = 2, dash = "dot"),
      marker = list(color = PALETTES$storage[["Start of Year"]], size = 9),
      hovertext = paste0("<b>", d$.yr, " Start of Year</b><br>", fmt_tons(d$.start, 1, " tons"), "<br>", d$.delta_lbl),
      hoverinfo = "text"
    ) |>
    plotly::add_trace(
      data = d,
      x = ~.yr,
      y = ~.end,
      type = "scatter",
      mode = "lines+markers",
      name = "End of Year",
      line = list(color = PALETTES$storage[["End of Year"]], width = 2.4),
      marker = list(color = PALETTES$storage[["End of Year"]], size = 9),
      hovertext = paste0("<b>", d$.yr, " End of Year</b><br>", fmt_tons(d$.end, 1, " tons"), "<br>", d$.delta_lbl),
      hoverinfo = "text"
    ) |>
    apply_plot_theme(
      kind = "cartesian",
      legend_position = "top",
      x_title = x_title,
      y_title = y_title,
      filename = filename
    ) |>
    plotly::layout(
      hovermode = "x unified",
      xaxis = list(tickmode = "array", tickvals = d$.yr, ticktext = as.character(d$.yr)),
      yaxis = list(rangemode = "tozero")
    )
  p
}

plot_stacked_with_total <- function(
  df,
  x_col,
  y_col,
  part_col,
  palette,
  total_df = NULL,
  total_name = "Total",
  extra_line_df = NULL,
  extra_line_name = NULL,
  x_title = "Year",
  y_title = "Amount (tons)",
  filename = NULL,
  legend_position = "top"
) {
  if (is.null(df) || nrow(df) == 0L) {
    return(empty_plot())
  }
  d <- as.data.frame(df, stringsAsFactors = FALSE)
  d$.x <- d[[x_col]]
  d$.y <- as.numeric(d[[y_col]])
  d$.part <- as.character(d[[part_col]])

  parts <- intersect(names(palette), unique(d$.part))
  parts <- c(parts, setdiff(unique(d$.part), parts))
  years <- sort(unique(d$.x))

  p <- plotly::plot_ly()
  for (pt in parts) {
    sub_d <- d[d$.part == pt, , drop = FALSE]
    sub_d <- sub_d[order(sub_d$.x), , drop = FALSE]
    col_val <- if (pt %in% names(palette)) unname(palette[[pt]]) else "#64748b"
    p <- plotly::add_trace(
      p,
      data = sub_d,
      x = ~.x,
      y = ~.y,
      type = "bar",
      name = pt,
      marker = list(color = col_val, line = list(color = "#ffffff", width = 0.6)),
      hovertemplate = paste0("<b>", pt, "</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>")
    )
  }

  if (!is.null(total_df) && nrow(total_df) > 0L) {
    td <- as.data.frame(total_df, stringsAsFactors = FALSE)
    td <- td[order(td[[x_col]]), , drop = FALSE]
    p <- plotly::add_trace(
      p,
      x = td[[x_col]],
      y = as.numeric(td[[y_col]]),
      type = "scatter",
      mode = "lines+markers",
      name = total_name,
      line = list(color = "#111827", width = 2.6),
      marker = list(color = "#111827", size = 7),
      hovertemplate = paste0("<b>", total_name, "</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>")
    )
  }

  if (!is.null(extra_line_df) && nrow(extra_line_df) > 0L && !is.null(extra_line_name)) {
    ed <- as.data.frame(extra_line_df, stringsAsFactors = FALSE)
    ed <- ed[order(ed[[x_col]]), , drop = FALSE]
    p <- plotly::add_trace(
      p,
      x = ed[[x_col]],
      y = as.numeric(ed[[y_col]]),
      type = "scatter",
      mode = "lines+markers",
      name = extra_line_name,
      line = list(color = "#111827", width = 2.2, dash = "dash"),
      marker = list(color = "#111827", size = 7, symbol = "diamond", line = list(color = "#ffffff", width = 1.5)),
      hovertemplate = paste0("<b>", extra_line_name, "</b><br>Year: %{x}<br>%{y:,.1f} tons<extra></extra>")
    )
  }

  apply_plot_theme(
    p,
    kind = "cartesian",
    legend_position = legend_position,
    x_title = x_title,
    y_title = y_title,
    filename = filename
  ) |>
    plotly::layout(
      barmode = "stack",
      hovermode = "x unified",
      xaxis = list(tickmode = "array", tickvals = years, ticktext = as.character(years)),
      yaxis = list(rangemode = "tozero")
    )
}

plot_caption <- function(text) {
  if (is.null(text) || !nzchar(text)) {
    return(NULL)
  }
  shiny::tags$p(class = "figure-caption", text)
}

plot_box <- function(
  title,
  output_id,
  subtitle = NULL,
  caption = NULL,
  height = "440px",
  width = 12,
  collapsible = FALSE,
  extra_top = NULL,
  class = NULL
) {
  body_els <- list(
    if (!is.null(subtitle) && nzchar(subtitle)) shiny::tags$p(class = "card-subtitle", subtitle),
    extra_top,
    plotly::plotlyOutput(output_id, height = height),
    plot_caption(caption)
  )
  body_els <- Filter(Negate(is.null), body_els)
  box_el <- shinydashboard::box(
    title = title,
    width = width,
    solidHeader = TRUE,
    status = "primary",
    collapsible = collapsible,
    collapsed = FALSE,
    body_els
  )
  if (!is.null(class)) {
    box_el <- shiny::tags$div(class = class, box_el)
  }
  box_el
}

filter_panel <- function(...) {
  shiny::tags$div(class = "filter-card", ...)
}

filter_box <- function(title = "Filters", ..., width = 3, collapsible = TRUE) {
  shinydashboard::box(
    title = title,
    width = width,
    solidHeader = TRUE,
    status = "primary",
    collapsible = collapsible,
    collapsed = FALSE,
    filter_panel(...)
  )
}

filter_group <- function(icon_name, label, ..., hint = NULL) {
  shiny::tags$div(
    class = "filter-group",
    shiny::tags$label(
      class = "filter-label",
      if (!is.null(icon_name) && nzchar(icon_name)) shiny::icon(icon_name),
      label
    ),
    ...,
    if (!is.null(hint) && nzchar(hint)) {
      shiny::tags$small(class = "filter-hint", hint)
    }
  )
}

methodology_drawer <- function(..., summary_label = "Data notes & methodology") {
  shiny::tags$details(
    class = "methodology-drawer",
    shiny::tags$summary(summary_label),
    shiny::tags$div(class = "methodology-body", ...)
  )
}

metric_info_box <- function(title, value, subtitle = NULL, icon_name = "chart-bar", color = "blue", width = 4) {
  shinydashboard::infoBox(
    title = title,
    value = value,
    subtitle = subtitle,
    icon = shiny::icon(icon_name),
    color = color,
    width = width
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
