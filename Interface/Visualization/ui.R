ui <- dashboardPage(
  dashboardHeader(
    title = "Wood Waste Management",
    titleWidth = 250
  ),
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "sidebar",
      menuItem(
        "Analysis",
        id = "analysisID",
        tabName = "analysis",
        icon = icon("chart-simple"),
        startExpanded = TRUE,
        expandedName = "ANALYSIS",
        menuSubItem("Overview",   tabName = "overview",   icon = icon("eye")),
        menuSubItem("Generation", tabName = "generation", icon = icon("trash-arrow-up")),
        menuSubItem("Collection", tabName = "collection", icon = icon("truck-arrow-right")),
        menuSubItem("Treatment",  tabName = "treatment",  icon = icon("hand-holding-heart"))
      )
    )
  ),
  dashboardBody(
    tags$head(
      includeCSS("data/styles.css")
    ),
    tabItems(
      # Intentional fallback landing tab when the parent Analysis group is clicked
      tabItem(
        tabName = "hiddenAnalysis",
        h1("Analysis of Wood Waste Management")
      ),

      # =====================================================================
      # 1. OVERVIEW
      # =====================================================================
      tabItem(
        tabName = "overview",
        h1("Wood Waste Management in Slovenia"),
        tags$div(
          class = "filter-inline-bar material-toggle-bar",
          fluidRow(
            column(
              12,
              filter_group(
                "filter",
                "Material scope",
                radioButtons(
                  "material_filter_overview",
                  label = NULL,
                  choices = c(
                    "All Materials (Wood + Paper)" = "all",
                    "Pure Wood"                    = "Pure Wood",
                    "Bulky Municipal (20 03 07)"   = "Bulky Municipal (20 03 07)",
                    "Paper & Cardboard"            = "Paper & Cardboard"
                  ),
                  selected = "all",
                  inline = TRUE
                )
              )
            )
          )
        ),
        fluidRow(
          class = "info-boxes-row",
          infoBoxOutput("totalWasteGeneration", width = 4),
          infoBoxOutput("totalWasteCollected", width = 4),
          infoBoxOutput("totalWasteForProcessing", width = 4)
        ),
        uiOutput("overviewGrowthCallout"),
        fluidRow(
          plot_box(
            title = "Annual volumes across pipeline stages",
            output_id = "overviewPlot",
            subtitle = "2016\u20132024 \u00b7 Metric tons \u00b7 Source: ARSO",
            height = "440px"
          )
        ),
        fluidRow(
          plot_box(
            title = "Where treatment waste comes from",
            output_id = "overviewInflowDecomp",
            subtitle = "2016\u20132024 \u00b7 Newly received tons \u00b7 99.8% of imports are Paper & Cardboard",
            height = "460px"
          )
        ),
        fluidRow(
          plot_box(
            title = "Regional volumes by pipeline stage",
            output_id = "overviewPlotRegion",
            subtitle = "2016\u20132024 \u00b7 Cumulative tons, sorted by combined volume",
            height = "480px"
          )
        ),
        fluidRow(
          plot_box(
            title = "Volumes by waste type and pipeline stage",
            output_id = "overviewPlotType",
            subtitle = "2016\u20132024 \u00b7 Cumulative tons \u00b7 Hover bars for full EWC names",
            height = "540px"
          )
        ),
        methodology_drawer(
          tags$ul(
            tags$li("All quantities are in metric tons from ARSO annual waste records (2016-2024)."),
            tags$li("Processing totals exceed generation and collection because treatment operators receive waste from multiple upstream sources, imports, and secondary sorting streams."),
            tags$li("Unattributed-region rows (NEOPREDELJENO) dropped by the data pipeline are excluded (Generation 2018/2021, Treatment 2016)."),
            tags$li("Treatment volumes exclude untreated or temporarily stored BO rows.")
          )
        )
      ),

      # =====================================================================
      # 2. GENERATION
      # =====================================================================
      tabItem(
        tabName = "generation",
        h1("Generation of Wood Waste"),
        fluidRow(
          class = "info-boxes-row",
          infoBoxOutput("totalWasteGenerated", width = 3),
          infoBoxOutput("totalTransferredRS", width = 3),
          infoBoxOutput("totalTreatedByProducer", width = 3),
          infoBoxOutput("totalSentEU", width = 3)
        ),
        tabsetPanel(
          id = "generation_tabs",

          tabPanel(
            "Overview & Generation",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                plot_box(
                  title = "Generated vs. transferred wood waste",
                  output_id = "combinedWastePlot",
                  subtitle = "2016\u20132024 \u00b7 Metric tons \u00b7 Facility storage is shown in the Storage tab",
                  height = "440px"
                )
              ),
              fluidRow(
                filter_box(
                  title = "Category View",
                  width = 3,
                  collapsible = FALSE,
                  filter_group(
                    "chart-bar",
                    "Display mode",
                    selectInput(
                      "plot_selection_waste_category",
                      label = NULL,
                      choices = c("Ranked Bar", "Annual Trend"),
                      selected = "Ranked Bar",
                      width = "100%"
                    )
                  )
                ),
                plot_box(
                  title = "Wood waste generation by category",
                  output_id = "wasteCategoryPlot",
                  subtitle = "2016\u20132024 \u00b7 Metric tons",
                  height = "460px",
                  width = 9
                )
              ),
              fluidRow(
                filter_box(
                  title = "Breakdown",
                  width = 3,
                  collapsible = FALSE,
                  filter_group(
                    "layer-group",
                    "Group series by",
                    radioButtons(
                      "gen_breakdown_dim",
                      label = NULL,
                      choices = c("Statistical Region" = "region", "Waste Type" = "type"),
                      selected = "region"
                    ),
                    hint = "Top 5 series are highlighted; remaining series stay muted and hoverable."
                  )
                ),
                plot_box(
                  title = "Generation trends by region or waste type",
                  output_id = "generationBreakdownPlot",
                  subtitle = "2016\u20132024 \u00b7 Top 5 series highlighted, remaining muted",
                  height = "460px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Transferred for Treatment",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                filter_box(
                  title = "View",
                  width = 3,
                  collapsible = FALSE,
                  filter_group(
                    "exchange-alt",
                    "Breakdown",
                    radioButtons(
                      "gen_transferred_dim",
                      label = NULL,
                      choices = c(
                        "Annual Total"       = "total",
                        "Statistical Region" = "region",
                        "Waste Type"         = "type"
                      ),
                      selected = "total"
                    )
                  )
                ),
                plot_box(
                  title = "Wood waste transferred for treatment in Slovenia",
                  output_id = "transferredExplorerPlot",
                  subtitle = "Tons, 2016-2024",
                  height = "480px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Storage",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                plot_box(
                  title = "Producer storage: start vs. end of year",
                  output_id = "wasteStorage",
                  subtitle = "2016\u20132024 \u00b7 Vertical segments show annual stock buildup or drawdown",
                  height = "440px"
                )
              ),
              fluidRow(
                filter_box(
                  title = "Storage Breakdown",
                  width = 3,
                  collapsible = FALSE,
                  filter_group(
                    "clock",
                    "Snapshot point",
                    radioButtons(
                      "gen_storage_point",
                      label = NULL,
                      choices = c("End of Year" = "end", "Start of Year" = "start"),
                      selected = "end"
                    )
                  ),
                  filter_group(
                    "layer-group",
                    "Dimension",
                    radioButtons(
                      "gen_storage_dim",
                      label = NULL,
                      choices = c(
                        "Annual Total"       = "total",
                        "Statistical Region" = "region",
                        "Waste Type"         = "type"
                      ),
                      selected = "region"
                    )
                  )
                ),
                plot_box(
                  title = "Stored wood waste breakdown",
                  output_id = "storageBreakdownPlot",
                  subtitle = "2016\u20132024 \u00b7 Top 5 series highlighted for region and waste type views",
                  height = "480px",
                  width = 9
                )
              )
            )
          )
        ),
        methodology_drawer(
          tags$ul(
            tags$li("All generation figures are in metric tons (2016-2024) from ARSO producer reports."),
            tags$li("A reporting break in 2017 affects municipal wood waste codes in generation records."),
            tags$li("From 2018 onward, generator self-reports undercount non-municipal wood waste relative to SURS national totals (12,485 t vs. 68,636 t in 2023)."),
            tags$li("Unattributed-region rows (NEOPREDELJENO) dropped by the pipeline in 2018 and 2021 are excluded."),
            tags$li("Exports outside the EU total 0 tons across 2016-2024 and are folded into the Exports KPI subtitle.")
          )
        )
      ),

      # =====================================================================
      # 3. COLLECTION
      # =====================================================================
      tabItem(
        tabName = "collection",
        h1("Collection of Wood Waste"),
        tabsetPanel(
          id = "collection_tabs",

          tabPanel(
            "Storage",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                filter_box(
                  title = "Filters",
                  width = 3,
                  filter_group(
                    "calendar",
                    "Year range",
                    sliderInput(
                      "year_selection_coll_storage",
                      label = NULL,
                      min = 2016, max = 2022, value = c(2016, 2022),
                      step = 1, sep = "", width = "100%"
                    )
                  ),
                  filter_group(
                    "recycle",
                    "Waste type",
                    selectizeInput(
                      "type_of_waste_selection_coll_storage",
                      label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(placeholder = "All waste types", plugins = list("remove_button")),
                      width = "100%"
                    ),
                    hint = "Leave empty to include all waste types."
                  ),
                  filter_group(
                    "map-marker-alt",
                    "Statistical region",
                    selectizeInput(
                      "region_selection_coll_storage",
                      label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(placeholder = "All regions", plugins = list("remove_button")),
                      width = "100%"
                    )
                  )
                ),
                plot_box(
                  title = "Collector storage: start vs. end of year",
                  output_id = "selectedPlot1",
                  subtitle = "2016\u20132022 \u00b7 Vertical segments show annual stock change",
                  height = "480px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Received",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                class = "info-boxes-row",
                infoBoxOutput("totalWasteFromProducersNoRecord", width = 3),
                infoBoxOutput("totalWasteFromProducers", width = 3),
                infoBoxOutput("totalWasteFromCollectors", width = 3),
                infoBoxOutput("totalWasteFromProcessors", width = 3)
              ),
              fluidRow(
                plot_box(
                  title = "Annual wood waste received by source",
                  output_id = "totalWasteReceivedByYear",
                  subtitle = "2016\u20132024 \u00b7 Metric tons by source with annual total",
                  height = "460px"
                )
              ),
              fluidRow(
                filter_box(
                  title = "Filters",
                  width = 3,
                  filter_group(
                    "chart-bar",
                    "Layout",
                    selectInput(
                      "plot_type_coll_received",
                      label = NULL,
                      choices = c(
                        "Stacked Bar"       = "Stacked Bar Chart",
                        "Grouped Bar"       = "Grouped Bar Chart",
                        "Faceted by Source" = "Faceted Bar Chart"
                      ),
                      selected = "Stacked Bar Chart",
                      width = "100%"
                    )
                  ),
                  filter_group(
                    "map-marker-alt",
                    "Statistical regions",
                    selectizeInput(
                      "region_filter",
                      label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(placeholder = "All regions", plugins = list("remove_button")),
                      width = "100%"
                    )
                  ),
                  filter_group(
                    "truck",
                    "Waste sources",
                    selectizeInput(
                      "source_filter",
                      label = NULL,
                      choices = c(
                        "From Producers (No Record)"   = "waste_from_producers_no_record",
                        "From Producers (With Record)" = "waste_from_producers_with_record",
                        "From Collectors (RS)"         = "waste_from_collectors_RS",
                        "From Processors (RS)"         = "waste_from_processors_RS"
                      ),
                      selected = NULL,
                      multiple = TRUE,
                      options = list(placeholder = "All sources", plugins = list("remove_button")),
                      width = "100%"
                    )
                  )
                ),
                plot_box(
                  title = "Waste received by region and source",
                  output_id = "selectedPlot2",
                  subtitle = "2016\u20132024 \u00b7 Cumulative tons",
                  height = "540px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Municipalities",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                plot_box(
                  title = "Total municipal wood waste collected by year",
                  output_id = "plot1",
                  subtitle = "2018\u20132024 \u00b7 Dashed line marks 2020 collector coverage expansion",
                  height = "420px"
                )
              ),
              fluidRow(
                column(
                  width = 3,
                  filter_box(
                    title = "Municipality Trends",
                    width = 12,
                    filter_group(
                      "map-marker-alt",
                      "Statistical region",
                      selectInput("region1", label = NULL, choices = NULL, width = "100%")
                    ),
                    filter_group(
                      "recycle",
                      "Waste type",
                      selectInput("waste_type", label = NULL, choices = NULL, width = "100%")
                    ),
                    filter_group(
                      "list-ol",
                      "Top municipalities",
                      numericInput("top_n_municipal", label = NULL, value = 5, min = 1, max = 10, width = "100%"),
                      hint = "Displays 1 to 10 municipalities."
                    )
                  ),
                  infoBoxOutput("maxWasteMunicipality", width = 12)
                ),
                plot_box(
                  title = "Waste collected by municipality",
                  output_id = "municipalComparison",
                  subtitle = "2018\u20132024 \u00b7 Metric tons",
                  height = "480px",
                  width = 9
                )
              ),
              fluidRow(
                filter_box(
                  title = "Annual Ranking",
                  width = 3,
                  filter_group(
                    "calendar",
                    "Year",
                    selectInput("selected_year", label = NULL, choices = NULL, width = "100%")
                  ),
                  filter_group(
                    "list-ol",
                    "Top municipalities",
                    numericInput("top_n", label = NULL, value = 10, min = 1, max = 30, width = "100%"),
                    hint = "Displays 1 to 30 municipalities."
                  )
                ),
                plot_box(
                  title = "Top municipalities by collected waste",
                  output_id = "plot2",
                  subtitle = "Metric tons and share of selected year",
                  height = "460px",
                  width = 9
                )
              ),
              fluidRow(
                plot_box(
                  title = "Municipal waste concentration (Pareto)",
                  output_id = "municipalParetoPlot",
                  subtitle = "2020\u20132024 \u00b7 Top 25 municipalities and cumulative share of national total",
                  height = "460px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Average yearly municipal waste collected",
                  output_id = "plot3",
                  subtitle = "2018\u20132024 \u00b7 Tons per year \u00b7 Shaded municipalities have recorded wood or paper waste",
                  height = "520px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Waste types collected by year",
                  output_id = "plot4",
                  subtitle = "2018\u20132024 \u00b7 Top 5 waste types plus Other",
                  height = "460px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Collection intensity by region and year",
                  output_id = "plot5",
                  subtitle = "2018\u20132024 \u00b7 Darker cells indicate higher collection volume",
                  height = "500px"
                )
              )
            )
          ),

          tabPanel(
            "Management",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                plot_box(
                  title = "Annual waste management by destination",
                  output_id = "totalWasteTrend",
                  subtitle = "2016\u20132024 \u00b7 Metric tons by destination with annual total",
                  height = "460px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Waste managed by statistical region",
                  output_id = "wasteByRegion",
                  subtitle = "2016\u20132024 \u00b7 Cumulative tons and regional share",
                  height = "440px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Waste managed by waste type",
                  output_id = "wasteByTypeAndYear",
                  subtitle = "Metric tons and share of selected period",
                  height = "500px",
                  extra_top = tags$div(
                    class = "filter-inline-bar",
                    fluidRow(
                      column(
                        4,
                        filter_group(
                          "calendar",
                          "Year",
                          selectInput("yearFilter", label = NULL, choices = NULL, width = "100%")
                        )
                      )
                    )
                  )
                )
              ),
              fluidRow(
                filter_box(
                  title = "Filters",
                  width = 3,
                  filter_group(
                    "map-marker-alt",
                    "Statistical region",
                    selectInput("region", label = NULL, choices = NULL, width = "100%")
                  ),
                  filter_group(
                    "recycle",
                    "Waste type",
                    selectInput("wasteType", label = NULL, choices = NULL, width = "100%")
                  ),
                  filter_group(
                    "calendar",
                    "Year range",
                    sliderInput(
                      "yearRange",
                      label = NULL,
                      min = 2016, max = 2024, value = c(2016, 2024),
                      step = 1, sep = "", width = "100%"
                    )
                  )
                ),
                plot_box(
                  title = "Destination trends for selected region and waste type",
                  output_id = "detailedPlot",
                  subtitle = "Metric tons per year",
                  height = "460px",
                  width = 9
                )
              )
            )
          )
        ),
        methodology_drawer(
          tags$ul(
            tags$li("Collection records are in metric tons from ARSO (2016-2024). Municipal origin detail begins in 2018."),
            tags$li("In Municipality Trends, 2018\u20132019 quantities reflect the collector's town and 2020 onward reflect municipality of origin; the annual, Pareto, map, and ranking views use municipality of origin for all years."),
            tags$li("The 2019-to-2020 municipal jump (143,212 t to 213,799 t) reflects collector coverage expansion (~65 to ~90 reporting companies), not a real surge in waste."),
            tags$li("Collector storage covers 2016-2022 only (2023-2024 were not reported in comparable format); 1,308 generator paste-in rows from ARSO's 2020 sheet are dropped by the pipeline."),
            tags$li("Management totals sum the four outbound destinations and exclude warehouse stock.")
          )
        )
      ),

      # =====================================================================
      # 4. TREATMENT
      # =====================================================================
      tabItem(
        tabName = "treatment",
        h1("Treatment of Wood Waste"),
        tabsetPanel(
          id = "treatment_tabs",

          tabPanel(
            "Storage",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                filter_box(
                  title = "Filters",
                  width = 3,
                  filter_group(
                    "calendar",
                    "Year range",
                    sliderInput(
                      "year_range_trt_storage",
                      label = NULL,
                      min = 2016, max = 2024, value = c(2016, 2024),
                      step = 1, sep = "", width = "100%"
                    )
                  ),
                  filter_group(
                    "recycle",
                    "Waste type",
                    selectizeInput(
                      "waste_type_trt_storage",
                      label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(placeholder = "All waste types", plugins = list("remove_button")),
                      width = "100%"
                    )
                  ),
                  filter_group(
                    "map-marker-alt",
                    "Statistical region",
                    selectizeInput(
                      "region_trt_storage",
                      label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(placeholder = "All regions", plugins = list("remove_button")),
                      width = "100%"
                    )
                  )
                ),
                plot_box(
                  title = "Treatment facility storage: start vs. end of year",
                  output_id = "storageTrendsStartEnd",
                  subtitle = "Metric tons \u00b7 Dashed line marks the 2022 reporting definition break",
                  height = "480px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Received",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                plot_box(
                  title = "Annual newly received waste by source",
                  output_id = "plot_yearly",
                  subtitle = "2016\u20132024 \u00b7 New receipts with solid total line and dashed opening stock (excluded from total)",
                  height = "480px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Newly received waste by statistical region",
                  output_id = "regionalPlot",
                  subtitle = "2016\u20132024 \u00b7 Cumulative tons and share of national total",
                  height = "460px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Newly received waste by waste type",
                  output_id = "plot_waste_type",
                  subtitle = "2016\u20132024 \u00b7 Cumulative tons and share of national total",
                  height = "520px"
                )
              )
            )
          ),

          tabPanel(
            "Operations",
            div(
              class = "tab-pane-spaced",
              tags$div(
                class = "filter-inline-bar",
                fluidRow(
                  column(
                    4,
                    filter_group(
                      "calendar",
                      "Year range",
                      sliderInput(
                        "year_range_trt_treatment",
                        label = NULL,
                        min = 2016, max = 2024, value = c(2016, 2024),
                        step = 1, sep = "", width = "100%"
                      )
                    )
                  ),
                  column(
                    4,
                    filter_group(
                      "layer-group",
                      "Waste category",
                      selectizeInput(
                        "category_trt_treatment",
                        label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                        options = list(placeholder = "All categories", plugins = list("remove_button")),
                        width = "100%"
                      )
                    )
                  ),
                  column(
                    4,
                    filter_group(
                      "map-marker-alt",
                      "Statistical region",
                      selectizeInput(
                        "region_trt_treatment",
                        label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                        options = list(placeholder = "All regions", plugins = list("remove_button")),
                        width = "100%"
                      )
                    )
                  )
                ),
                fluidRow(
                  column(
                    6,
                    filter_group(
                      "cogs",
                      "Treatment process",
                      selectizeInput(
                        "trt_process_trt_treatment",
                        label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                        options = list(placeholder = "All processes", plugins = list("remove_button")),
                        width = "100%"
                      )
                    )
                  ),
                  column(
                    6,
                    filter_group(
                      "recycle",
                      "Waste type",
                      selectizeInput(
                        "waste_type_trt_treatment",
                        label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                        options = list(placeholder = "All waste types", plugins = list("remove_button")),
                        width = "100%"
                      )
                    )
                  )
                )
              ),
              fluidRow(
                plot_box(
                  title = "Waste entering treatment over time by waste type",
                  output_id = "plot_waste_treatment",
                  subtitle = "Metric tons \u00b7 Top 5 types highlighted when unfiltered",
                  height = "480px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "How treated waste is processed (EU hierarchy)",
                  output_id = "treatmentHierarchyPlot",
                  subtitle = "Share of filtered volume \u00b7 R12/R13 is intermediate pre-treatment, not final fate",
                  height = "460px",
                  extra_top = tags$div(
                    class = "filter-inline-bar",
                    radioButtons(
                      "hierarchy_view_mode",
                      label = NULL,
                      choices = c("By Material Group" = "material", "By Year" = "year"),
                      selected = "material",
                      inline = TRUE
                    )
                  )
                )
              )
            )
          ),

          tabPanel(
            "Municipal Waste Collected",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                plot_box(
                  title = "Municipal waste collected for treatment by region",
                  output_id = "regionPlot",
                  subtitle = "2018\u20132021 \u00b7 Cumulative tons and regional share",
                  height = "440px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Municipal waste collected for treatment by waste type",
                  output_id = "wasteTypePlot",
                  subtitle = "2018\u20132021 \u00b7 Cumulative tons and share of total",
                  height = "500px"
                )
              ),
              fluidRow(
                plot_box(
                  title = "Average yearly municipal waste collected for treatment",
                  output_id = "wasteMap",
                  subtitle = "2018\u20132021 \u00b7 Tons per year \u00b7 Shaded municipalities have recorded treatment collection",
                  height = "520px"
                )
              ),
              fluidRow(
                filter_box(
                  title = "Municipality Trend Filters",
                  width = 3,
                  filter_group(
                    "list-ol",
                    "Top municipalities",
                    sliderInput(
                      "top_n_trt_municipal",
                      label = NULL,
                      min = 1, max = 10, value = 5, step = 1, width = "100%"
                    )
                  ),
                  filter_group(
                    "calendar",
                    "Year range",
                    sliderInput(
                      "year_range_trt_municipal",
                      label = NULL,
                      min = 2018, max = 2021, value = c(2018, 2021),
                      step = 1, sep = "", width = "100%"
                    )
                  )
                ),
                plot_box(
                  title = "Municipal waste collected for treatment over time",
                  output_id = "trendPlot",
                  subtitle = "Tons | Filtered by top municipalities and year range",
                  height = "480px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Input Treatment",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                filter_box(
                  title = "Filters",
                  width = 3,
                  filter_group(
                    "calendar",
                    "Year range",
                    sliderInput(
                      "year_filter",
                      label = NULL,
                      min = 2018, max = 2024, value = c(2018, 2024),
                      step = 1, sep = "", width = "100%"
                    )
                  ),
                  filter_group(
                    "recycle",
                    "Waste type",
                    selectizeInput(
                      "waste_type_filter",
                      label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(placeholder = "All waste types", plugins = list("remove_button")),
                      width = "100%"
                    ),
                    hint = "Leave empty to include all waste types."
                  )
                ),
                plot_box(
                  title = "Mass change during treatment",
                  output_id = "inputTreatmentByYear",
                  subtitle = "2018\u20132024 \u00b7 2023\u20132024 mass gain reflects Osrednjeslovenska paper recycling (R03)",
                  height = "480px",
                  width = 9
                )
              )
            )
          ),

          tabPanel(
            "Management",
            div(
              class = "tab-pane-spaced",
              fluidRow(
                column(
                  width = 3,
                  filter_box(
                    title = "Filters",
                    width = 12,
                    filter_group(
                      "database",
                      "Dataset",
                      radioButtons(
                        "dataset_selector",
                        label = NULL,
                        choices = c(
                          "2020-2024 Data"            = "data_2020_2024",
                          "2022-2024 with Operations" = "data_2022_2024"
                        ),
                        selected = "data_2020_2024"
                      )
                    ),
                    filter_group(
                      "calendar",
                      "Year range",
                      sliderInput(
                        "year_filter_mgmt",
                        label = NULL,
                        min = 2020, max = 2024, value = c(2020, 2024),
                        step = 1, sep = "", width = "100%"
                      )
                    ),
                    filter_group(
                      "recycle",
                      "Input waste type",
                      selectizeInput(
                        "waste_type_filter_mgmt",
                        label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                        options = list(placeholder = "Select input waste types", plugins = list("remove_button")),
                        width = "100%"
                      )
                    ),
                    filter_group(
                      "map-marker-alt",
                      "Statistical region",
                      selectizeInput(
                        "region_filter_mgmt",
                        label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                        options = list(placeholder = "Select regions", plugins = list("remove_button")),
                        width = "100%"
                      )
                    ),
                    conditionalPanel(
                      condition = "input.dataset_selector == 'data_2022_2024'",
                      filter_group(
                        "cogs",
                        "Treatment operation",
                        selectizeInput(
                          "treatment_operation_filter",
                          label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                          options = list(placeholder = "All operations", plugins = list("remove_button")),
                          width = "100%"
                        )
                      ),
                      filter_group(
                        "share-alt",
                        "Further treatment",
                        selectizeInput(
                          "further_treatment_filter",
                          label = NULL, choices = NULL, selected = NULL, multiple = TRUE,
                          options = list(placeholder = "All further treatments", plugins = list("remove_button")),
                          width = "100%"
                        )
                      )
                    )
                  )
                ),
                column(
                  width = 9,
                  plot_box(
                    title = "Waste management flow (Sankey diagram)",
                    output_id = "sankeyManagement",
                    subtitle = "Metric tons \u00b7 Hover nodes and links for exact flow quantities",
                    height = "540px",
                    width = 12,
                    class = "sankey-desktop-box",
                    extra_top = tagList(
                      uiOutput("sankeyMgmtLegend"),
                      tags$div(
                        class = "sankey-mobile-note",
                        "Wide flow diagram: see the summary table below for full numeric values on small screens."
                      )
                    )
                  ),
                  box(
                    title = "Total waste by destination (tons)",
                    width = 12,
                    solidHeader = TRUE,
                    status = "primary",
                    collapsible = FALSE,
                    tableOutput("wasteSummaryTable")
                  )
                )
              )
            )
          )
        ),
        methodology_drawer(
          tags$ul(
            tags$li("Newly received totals exclude 1 January untreated opening stock for cross-year comparability."),
            tags$li("Storage records cover all stored waste through 2021, then only waste produced by treatment in earlier years from 2022 onward (end-of-year imputed from next year's 1 January stock; 2024 end-of-year is not yet reported)."),
            tags$li("Input Treatment shows both positive net mass loss and negative net mass gain from ARSO treatment balance records; 98.6% (2023) and 98.8% (2024) of negative mass change comes from Osrednjeslovenska R03 paper recycling (pulping/co-processing)."),
            tags$li("Operations exclude untreated or stored BO rows and unattributed-region rows."),
            tags$li("Management 2020 records use output-code scope where input codes were blank; 2022-2024 records filter by in-scope input codes before totalling.")
          )
        )
      )
    )
  )
)
