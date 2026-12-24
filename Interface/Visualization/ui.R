shinyUI(
  dashboardPage(
  dashboardHeader(title = "Wood Waste Management"),
  # Dashboard Sidebar -----
  dashboardSidebar(sidebarMenu(
    id = "tabs",
    # Main tabs -----
    ## Analysis -----
    menuItem(
      "Analysis",
      id = "analysisID",
      tabName = "analysis",
      expandedName = "ANALYSIS",
      icon = icon("chart-simple"),
      startExpanded = TRUE,
      ### Sub-items -----
      #### Overview -----
      menuSubItem(
        HTML("&nbsp;&nbsp;Overview"),
        tabName = "overview",
        icon = icon("eye")
      ),
      #### Generation -----
      menuSubItem(
        HTML("&nbsp;&nbsp;Generation"),
        tabName = "generation",
        icon = icon("trash-arrow-up")
      ),
      #### Collection -----
      menuSubItem(
        HTML("&nbsp;&nbsp;Collection"),
        tabName = "collection",
        icon = icon("truck-arrow-right")
      ),
      #### Treatment -----
      menuSubItem(
        HTML("&nbsp;&nbsp;Treatment"),
        tabName = "treatment",
        icon = icon("hand-holding-heart")
      )
    )
  )),
  # # Dashboard Body -----
  dashboardBody(
    includeCSS("data/styles.css"),
    tabItems(
      # Analysis -----
      tabItem(
        tabName = "hiddenAnalysis",
        h1("Analysis of Wood Waste Management")
      ),
      # Overview ----
      tabItem(
        tabName = "overview",
        h1("Overview of Wood Waste Management in Slovenia"),
        # Info Boxes ----
        fluidRow(
          class = "info-boxes-row",
          infoBoxOutput("totalWasteGeneration"),
          infoBoxOutput("totalWasteCollected"),
          infoBoxOutput("totalWasteForProcessing")
        ),
        # Combined plot of generation, collection and treatment ----
        fluidRow(
          box(
            collapsible = TRUE,
            collapsed = FALSE,
            width = 12,
            title = "Combined Waste Management Metrics",
            solidHeader = TRUE,
            status = "primary",
            plotlyOutput("overviewPlot", height = "600px"),
            plot_caption("Units: tons. Unattributed-region rows (NEOPREDELJENO) dropped by the pipeline are excluded (Generation 2018/2021, Treatment 2016); Treatment excludes untreated/stored BO rows.")
          )
        ),
        fluidRow(
          box(
            collapsible = TRUE,
            collapsed = FALSE,
            width = 12,
            title = "Waste Flow Overview by Category",
            solidHeader = TRUE,
            status = "primary",
            plotlyOutput("overviewPlotSankeyCategory", height = "600px"),
            plot_caption("Units: tons. Aggregates all years; unattributed-region rows (NEOPREDELJENO) dropped by the pipeline are excluded, and Treatment excludes untreated/stored BO rows.")
          )
        ),
        fluidRow(
          box(
            collapsible = TRUE,
            collapsed = FALSE,
            width = 12,
            title = "Comparison based on the Statistical Region",
            solidHeader = TRUE,
            status = "primary",
            plotlyOutput("overviewPlotRegion", height = "600px"),
            plot_caption("Units: tons. Excludes unattributed-region rows dropped by the pipeline; Treatment excludes untreated/stored BO rows.")
          )
        ),
        fluidRow(
          box(
            collapsible = TRUE,
            collapsed = FALSE,
            width = 12,
            title = "Comparison based on the Type of Waste",
            solidHeader = TRUE,
            status = "primary",
            plotlyOutput("overviewPlotType", height = "600px"),
            plot_caption("Units: tons. Treatment excludes untreated/stored BO rows.")
          )
        )
      ),
      # Generation ----
      tabItem(
        tabName = "generation",
        h1("Generation of Wood Waste"),
        # Info Boxes ----
        fluidRow(
           class = "info-boxes-row",
           infoBoxOutput("totalWasteGenerated"),
           infoBoxOutput("totalTreatedByProducer"),
           infoBoxOutput("totalTransferredRS")
        ),
        fluidRow(
          class = "info-boxes-row-center",
          infoBoxOutput("totalSentEU"),
          infoBoxOutput("totalSentOutsideEU")
        ),
        # Plots ----
        tabsetPanel(
          id = "generation_tabs",
          tabPanel(
            "Overview & Generation",
            style = "margin-top: 20px;",
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Combined Waste Management Metrics",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("combinedWastePlot", height = "460px"),
                plot_caption("Units: tons. In 2017, municipal codes include utility-collected waste (do not add to Collection for 2017). From 2018, figures reflect generator-reported totals only.")
              )
            ),
            fluidRow(
              box(
                width = 3,
                solidHeader = TRUE, status = "primary",
                title = "Waste Category Plot Selection",
                filter_panel(
                  filter_group(
                    "chart-area",
                    "Choose a Plot:",
                    selectInput(
                      "plot_selection_waste_category", label = NULL,
                      choices = c("Waste by Category Over Time (Line Chart)" = "line",
                                  "Total Waste by Category (Pie Chart)" = "pie"),
                      selected = "line",
                      width = "100%"
                    )
                  )
                )
              ),
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 9,
                title = "Total Wood Waste Generation by Waste Category",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteCategoryPlot", height = "600px"),
                plot_caption("Units: tons. In 2017, municipal codes include utility-collected waste; from 2018, figures reflect generator-reported totals only.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Generation by Region and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteByRegionYear", height = "460px"),
                plot_caption("Units: tons. Unattributed-region rows dropped by the pipeline (2018: 422.3 t; 2021: 98.8 t) are excluded.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Generation by Type and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteByTypeYear", height = "460px"),
                plot_caption("Units: tons. From 2018, figures reflect generator-reported totals only.")
              )
            )
          ),
          tabPanel(
            "Transferred for Treatment",
            style = "margin-top: 20px;",
            fluidRow(
              column(12,
                     h3("Waste Treatment Analysis", class = "section-heading"),
                     p("This section is focused on wood waste that has been transferred for treatment, distinct from overall waste generation patterns.",
                       class = "section-lead")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Transferred for Treatment by Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteTransferred", height = "460px"),
                plot_caption("Units: tons. From 2018, figures reflect generator-reported totals only.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Transferred for Treatment by Region and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteTransferredByRegionYear", height = "460px"),
                plot_caption("Units: tons. Unattributed-region rows dropped by the pipeline are excluded.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Transferred for Treatment by Type and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteTransferredByTypeYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            )
          ),
          tabPanel(
            "Storage",
            style = "margin-top: 20px;",
            fluidRow(
              column(12,
                     h3("Waste Storage Analysis", class = "section-heading"),
                     p("This section compares wood waste inventory levels at the start and end of each year.",
                       class = "section-lead")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Wood Waste Storage Comparison",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStorage", height = "460px"),
                plot_caption("Units: tons. Start- and end-of-year inventories as reported by generators.")
              )
            ),
            fluidRow(
              column(12,
                     h3("Waste End of Year Storage Analysis", class = "section-heading"),
                     p("This section examines wood waste inventory levels stored at facilities at the end of each year.",
                       class = "section-lead")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Stored at the End of the Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStoredEndYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Stored at the End of the Year by Region and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStoredEndYearByRegionYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Stored at the End of the Year by Type and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStoredEndYearByTypeYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            ),
            fluidRow(
              column(12,
                     h3("Waste Start of Year Storage Analysis", class = "section-heading"),
                     p("This section examines wood waste inventory levels stored at facilities at the start of each year.",
                       class = "section-lead")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Stored at the Start of the Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStoredStartYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Stored at the Start of the Year by Region and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStoredStartYearByRegionYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                collapsed = FALSE,
                width = 12,
                title = "Total Wood Waste Stored at the Start of the Year by Type and Year",
                solidHeader = TRUE,
                status = "primary",
                plotlyOutput("wasteStoredStartYearByTypeYear", height = "460px"),
                plot_caption("Units: tons.")
              )
            )
          )
        )
      ),
      # Collection ----
      tabItem(
        tabName = "collection",
        h1("Collection of Wood Waste"),
        
        # Tabset for different collection views
        tabsetPanel(
          id = "collection_tabs",
          
          # Collection Storage ----
          tabPanel(
            "Storage",
            style = "margin-top: 20px;",
            # Waste Storage Plot Selection ----
            fluidRow(
              box(
                collapsible = TRUE,
                width = 3,
                solidHeader = TRUE, 
                status = "primary",
                title = "Select Filters:",
                filter_panel(
                  filter_group(
                    "calendar-alt",
                    "Select a Period:",
                    sliderInput(
                      "year_selection_coll_storage",
                      label = NULL,
                      min = 2016,
                      max = 2030,
                      value = c(2016, 2030),
                      sep = ""
                    )
                  ),
                  filter_group(
                    "recycle",
                    "Select Waste Type:",
                    selectizeInput(
                      "type_of_waste_selection_coll_storage", label = NULL,
                      choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(
                        plugins = list("remove_button"),
                        placeholder = "Select types of waste to compare"
                      ),
                      width = "100%"
                    )
                  ),
                  filter_group(
                    "map-marker-alt",
                    "Select Region:",
                    selectizeInput(
                      "region_selection_coll_storage", label = NULL,
                      choices = NULL, selected = NULL, multiple = TRUE,
                      options = list(
                        plugins = list("remove_button"),
                        placeholder = "Select regions to compare"
                      ),
                      width = "100%"
                    )
                  )
                )
              ),
              box(
                collapsible = TRUE, 
                width = 9,
                solidHeader = TRUE, 
                status = "primary",
                title = "Comparison of Waste Stored at Year's End and Next Year's Start",
                plotlyOutput("selectedPlot1", height = "600px"),
                plot_caption("Units: tons. Excludes 1,308 duplicated generator rows from ARSO's 2020 sheet and 2016 unattributed-region opening stock (12.0 t).")
              )
            )
          ),
          # Collection Received ----
          tabPanel("Received",
                   # Info Boxes ----
                   # add space between
                   fluidRow(
                     class = "info-boxes-row-collection",
                     infoBoxOutput("totalReceivedWaste"),
                     infoBoxOutput("highestWasteProducingRegion")
                   ),
                   fluidRow(
                     class = "info-boxes-row-center",
                     infoBoxOutput("totalWasteFromProducersNoRecord"),
                     infoBoxOutput("totalWasteFromProducers"),
                     infoBoxOutput("totalWasteFromCollectors"),
                     infoBoxOutput("totalWasteFromProcessors")
                   ),
                   # Custom CSS styles ----
                   tags$style(
                     '
                       #totalWasteFromProducersNoRecord .info-box-icon {
                         background-color: #B87800 !important; /* Color for waste from producers no record */
                       }
                       #totalWasteFromProducers .info-box-icon {
                         background-color: #1E78B4 !important; /* Color for waste from producers with record */
                       }
                       #totalWasteFromCollectors .info-box-icon {
                         background-color: #009E73 !important; /* Color for waste from collectors */
                       }
                       #totalWasteFromProcessors .info-box-icon {
                         background-color: #483e8c !important; /* Color for waste from processors */
                       }
                       .info-box-icon {
                         color: white; /* Default text color */
                       }
                     '
                   ),
                   # Waste Received by Year ----
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       width = 12,
                       title = "Total Wood Waste Received by Year by Source",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("totalWasteReceivedByYear", height = "460px"),
                       plot_caption("Units: tons. Includes 6 unattributed-region rows in 2016 (134.1 t, 0.07% of that year's total).")
                     )
                   ),
                   # Waste Received by Region ----
                   fluidRow(
                     # Add a dropdown menu for plot selection
                     box(
                       collapsible = TRUE,
                       title = "Waste Data Plot Selection",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 3,
                       filter_panel(
                         filter_group(
                           "chart-line",
                           "Choose a Plot Type:",
                           tagList(
                             selectInput(
                               inputId = "plot_type_coll_received",
                               label = NULL,
                               choices = c("Stacked Bar Plot" = "stacked",
                                           "Faceted Bar Plot" = "faceted",
                                           "Grouped Bar Plot" = "grouped"),
                               selected = "stacked",
                               width = "100%"
                             ),
                             tags$small(
                               icon("info-circle"),
                               "Select visualization style",
                               style = "color: #6c757d; font-style: italic;"
                             )
                           )
                         ),
                         filter_group(
                           "map-marked-alt",
                           "Select Statistical Regions:",
                           tagList(
                             selectizeInput(
                               inputId = "region_filter",
                               label = NULL,
                               choices = NULL,
                               multiple = TRUE,
                               options = list(plugins = list("remove_button"), placeholder = "Select Statistical Regions"),
                               width = "100%"
                             ),
                             tags$small(
                               icon("info-circle"),
                               "Choose one or more regions to analyze",
                               style = "color: #6c757d; font-style: italic;"
                             )
                           )
                         ),
                         filter_group(
                           "list",
                           "Select Sources:",
                           tagList(
                             selectizeInput(
                               inputId = "source_filter",
                               label = NULL,
                               choices = c("From Producers (No Record)",
                                           "From Producers (With Record)",
                                           "From Collectors (RS)",
                                           "From Processors (RS)"),
                               selected = c("From Producers (No Record)",
                                            "From Producers (With Record)",
                                            "From Collectors (RS)",
                                            "From Processors (RS)"),
                               multiple = TRUE,
                               options = list(plugins = list("remove_button"), placeholder = "Select Sources"),
                               width = "100%"
                             ),
                             tags$small(
                               icon("info-circle"),
                               "Filter by waste source categories",
                               style = "color: #6c757d; font-style: italic;"
                             )
                           )
                         )
                       )
                     ),
                     box(
                       collapsible = TRUE,
                       title = "Waste Data Plot",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 9,
                       plotlyOutput("selectedPlot2", height = "700px"),
                       plot_caption("Units: tons. Breakdown by statistical region and waste source.")
                     )
                   )
          ),
          # Collection Municipal ----
          tabPanel("Municipal",
                   style = "margin-top: 20px;",
                   fluidRow(
                     column(
                       width = 3,  # Left column: Filter options first, then the InfoBox
                       fluidRow(
                         box(
                           collapsible = TRUE,
                           width = 12,
                           title = "Filter Options",
                           solidHeader = TRUE,
                           status = "primary",
                           filter_panel(
                             filter_group(
                               "map-marker-alt",
                               "Statistical Region:",
                               tagList(
                                 selectInput("region1", label = NULL, choices = NULL, width = "100%"),
                                 tags$small(
                                   icon("info-circle"),
                                   "Filter data by geographic area",
                                   style = "color: #6c757d; font-style: italic;"
                                 )
                               )
                             ),
                             filter_group(
                               "recycle",
                               "Select Type of Waste:",
                               tagList(
                                 selectInput("waste_type", label = NULL, choices = NULL, width = "100%"),
                                 tags$small(
                                   icon("info-circle"),
                                   "Choose specific waste type",
                                   style = "color: #6c757d; font-style: italic;"
                                 )
                               )
                             ),
                             filter_group(
                               "list-ol",
                               "Number of Municipalities to Display:",
                               tagList(
                                 numericInput("top_n_municipal", label = NULL, value = 10, min = 1, max = 50, width = "100%"),
                                 tags$small(
                                   icon("info-circle"),
                                   "Limit results to top performers (Max: 50)",
                                   style = "color: #6c757d; font-style: italic;"
                                 )
                               )
                             )
                           )
                         )
                       ),
                       fluidRow(
                         column(
                           width = 12,
                           div(
                             style = "margin-top: 20px; padding: 10px;",
                             infoBoxOutput("maxWasteMunicipality", width = 12)  # InfoBox comes after filtering
                           )
                         )
                       )
                     ),
                     column(
                       width = 9,  # Right column: Plot output
                       fluidRow(
                         box(
                           collapsible = TRUE,
                           width = 12,
                           title = "Waste Collected by Municipality (2018-2024)",
                           solidHeader = TRUE,
                           status = "primary",
                           plotlyOutput("municipalComparison", height = "600px"),
                           plot_caption("Units: tons. 2018–2019 are attributed to the collector's town; from 2020 onward, to the municipality of origin.")
                         )
                       )
                     )
                   )
          ),
          # Collection Municipal Collected ----
          tabPanel("Municipal Collected",
                   style = "margin-top: 20px;",
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       width = 12,
                       title = "Total Waste Collected by Year",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("plot1", height = "460px"),
                       plot_caption("Units: tons. The 2019-to-2020 jump (143,212 t to 213,799 t) reflects collector coverage expansion (~65 to ~90 companies), not an increase in waste.")
                     )
                   ),
                   fluidRow(
                     box(
                       width = 3,
                       title = "Filter Options",
                       solidHeader = TRUE,
                       status = "primary",
                       filter_panel(
                         filter_group(
                           "calendar-alt",
                           "Select Year:",
                           tagList(
                             selectInput(
                               "selected_year",
                               label = NULL,
                               choices = NULL,
                               width = "100%"
                             ),
                             tags$small(
                               icon("info-circle"),
                               "Choose the year for analysis",
                               style = "color: #6c757d; font-style: italic;"
                             )
                           )
                         ),
                         filter_group(
                           "list-ol",
                           "Display Limit:",
                           tagList(
                             numericInput(
                               "top_n",
                               label = NULL,
                               value = 10,
                               min = 1,
                               max = 50,
                               width = "100%"
                             ),
                             tags$small(
                               icon("info-circle"),
                               "Number of top municipalities to show",
                               style = "color: #6c757d; font-style: italic;"
                             )
                           )
                         )
                       )
                     ),
                     box(
                       width = 9,
                       title = "Waste Collected by Top Municipalities per Year",
                       solidHeader = TRUE,
                       status = "primary",
                       collapsible = TRUE,
                       plotlyOutput("plot2", height = "460px"),
                       plot_caption("Units: tons. Municipality of origin is used for all years.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       width = 12,
                       title = "Average Yearly Waste Collected by Municipality (2018-2024)",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("plot3", height = "560px"),
                       plot_caption("Units: average yearly tons across reporting years. Years without rows count as 0 t; grey indicates none recorded in any year.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       width = 12,
                       title = "Waste Types Collected by Year",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("plot4", height = "460px"),
                       plot_caption("Units: tons. 2018–2019 cover ~65 companies vs ~90 from 2020 onward.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       width = 12,
                       title = "Heatmap of Waste Collection by Region and Year",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("plot5", height = "560px"),
                       plot_caption("Units: tons. 2018–2019 cover ~65 companies vs ~90 from 2020 onward.")
                     )
                   )
          ),
          
          # Collection Management ----
          tabPanel(
            "Management",
            style = "margin-top: 20px;",
            fluidRow(
              box(
                collapsible = TRUE,
                solidHeader = TRUE,
                status = "primary",
                title = "Total Waste Management Trend (2016-2024)",
                plotlyOutput("totalWasteTrend", height = "460px"),
                plot_caption("Units: tons. Sum of the four destinations; stock in collector warehouses is excluded."),
                width = 12
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                solidHeader = TRUE,
                status = "primary",
                title = "Total Waste Management by Region",
                plotlyOutput("wasteByRegion", height = "460px"),
                plot_caption("Units: tons. 2016 unattributed-region rows (145.7 t) dropped by the pipeline are excluded."),
                width = 12
              )
            ),
            fluidRow(
              box(
                collapsible = TRUE,
                solidHeader = TRUE,
                status = "primary",
                title = "Total Waste Management by Type and Year",
                filter_panel(
                  fluidRow(
                    column(6,
                           filter_group(
                             "calendar-alt",
                             "Select Year:",
                             selectInput("yearFilter",
                                         label = NULL,
                                         choices = NULL,
                                         selected = NULL,
                                         width = "100%")
                           )
                    ),
                    column(6,
                           tags$div(
                             style = "margin-top: 25px;",
                             tags$small(
                               icon("info-circle"),
                               "Choose 'All Years' to see combined totals",
                               style = "color: #6c757d;"
                             )
                           )
                    )
                  )
                ),
                plotlyOutput("wasteByTypeAndYear", height = "560px"),
                plot_caption("Units: tons."),
                width = 12
              )
            ),
            fluidRow(
              column(
                3,
                box(
                  collapsible = TRUE,
                  width = 12,
                  solidHeader = TRUE,
                  status = "primary",
                  title = "Filter Options",
                  filter_panel(
                    filter_group(
                      "map-marker-alt",
                      "Statistical Region:",
                      tagList(
                        selectInput(
                          "region",
                          label = NULL,
                          choices = NULL,
                          width = "100%"
                        ),
                        tags$small(
                          icon("info-circle"),
                          "Filter data by geographic area",
                          style = "color: #6c757d; font-style: italic;"
                        )
                      )
                    ),
                    filter_group(
                      "recycle",
                      "Waste Category:",
                      tagList(
                        selectInput(
                          "wasteType",
                          label = NULL,
                          choices = NULL,
                          width = "100%"
                        ),
                        tags$small(
                          icon("info-circle"),
                          "Choose specific waste type",
                          style = "color: #6c757d; font-style: italic;"
                        )
                      )
                    ),
                    filter_group(
                      "calendar-alt",
                      "Time Period:",
                      tagList(
                        sliderInput(
                          "yearRange",
                          label = NULL,
                          min = 2016,
                          max = 2030,
                          value = c(2016, 2030),
                          step = 1,
                          sep = ""
                        ),
                        tags$small(
                          icon("info-circle"),
                          "Adjust the analysis timeframe",
                          style = "color: #6c757d; font-style: italic;"
                        )
                      )
                    )
                  )
                )
              ),
              
              column(
                9,
                box(
                  collapsible = TRUE,
                  solidHeader = TRUE,
                  status = "primary",
                  title = "Management of Waste Over Time by Region and Type",
                  width = 12,
                  plotlyOutput("detailedPlot", height = "600px"),
                  plot_caption("Units: tons. Collector warehouse stock is excluded.")
                )
              )
            )
          )
        )
      ),
      # Treatment ----
      tabItem(
        tabName = "treatment",
        h1("Treatment of Wood Waste"),
        
        # Tabset for different treatment views
        tabsetPanel(
          id = "treatment_tabs",
          
          # Treatment Storage ----
          tabPanel("Storage", 
                   style = "margin-top: 20px;", 
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       width = 2,
                       title = "Select Filters:",
                       solidHeader = TRUE,
                       status = "primary",
                       filter_panel(
                         filter_group(
                           "calendar-alt",
                           "Select a Period:",
                           sliderInput(
                             "year_range_trt_storage",
                             label = NULL,
                             min = 2016,
                             max = 2030,
                             value = c(2016, 2030),
                             sep = ""
                           )
                         ),
                         filter_group(
                           "recycle",
                           "Select Waste Type:",
                           selectizeInput(
                             "waste_type_trt_storage", label = NULL,
                             choices = NULL, selected = NULL, multiple = TRUE,
                             options = list(
                               plugins = list("remove_button"),
                               placeholder = "Select types of waste to compare"
                             ),
                             width = "100%"
                           )
                         ),
                         filter_group(
                           "map-marker-alt",
                           "Select Region:",
                           selectizeInput(
                             "region_trt_storage", label = NULL,
                             choices = NULL, selected = NULL, multiple = TRUE,
                             options = list(
                               plugins = list("remove_button"),
                               placeholder = "Select regions to compare"
                             ),
                             width = "100%"
                           )
                         )
                       )
                     ), 
                     
                     box(
                       collapsible = TRUE,
                       width = 10,
                       title = "Wood Waste Storage Trends: Start vs End of Year",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("storageTrendsStartEnd", height = "600px"),
                       plot_caption("Units: tons. Definition break in 2022: through 2021 includes all stored waste; from 2022 includes only waste produced by treatment in earlier years, so 2021 and 2022 are not directly comparable.")
                     )
                   )
          ), 
          
          # Treatment Received ----
          tabPanel("Received",
                   style = "margin-top: 20px;",
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Waste Newly Received Over Years (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       plotlyOutput("plot_yearly", height = "460px"),
                       plot_caption("Units: tons. Uses waste_newly_received (excludes 1 January untreated opening stock) for cross-year comparability.")
                     )
                   ),
                   fluidRow(
                     box(
                       width = 2,
                       solidHeader = TRUE, status = "primary",
                       title = "Regional Waste Plot Selection",
                       filter_panel(
                         filter_group(
                           "chart-area",
                           "Choose a Plot:",
                           selectInput(
                             "plot_selection_region", label = NULL,
                             choices = c("Bar Chart" = "bar",
                                         "Pie Chart" = "pie"),
                             selected = "bar",
                             width = "100%"
                           )
                         )
                       )
                     ),
                     box(
                       collapsible = TRUE,
                       collapsed = FALSE,
                       width = 10,
                       title = "Waste Newly Received by Statistical Region (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       plotlyOutput("regionalPlot", height = "600px"),
                       plot_caption("Units: tons. Uses waste_newly_received; excludes 5 unattributed-region rows in 2016.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Waste Newly Received by Type of Waste (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       plotlyOutput("plot_waste_type", height = "560px"),
                       plot_caption("Units: tons. Uses waste_newly_received (excludes 1 January opening stock).")
                     )
                   )
          ),
          
          # Treatment Treatment ----
          tabPanel("Treatment", 
                   style = "margin-top: 20px;", 
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Filter Data:",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       fluidRow(
                         column(6,
                                sliderInput(
                                  "year_range_trt_treatment",
                                  "Select Year Range:",
                                  min = 2016,
                                  max = 2030,
                                  value = c(2016, 2030),
                                  sep = ""
                                )
                         ),
                         column(6,
                                selectizeInput(
                                  "category_trt_treatment",
                                  "Select Waste Category",
                                  choices = NULL,
                                  multiple = TRUE
                                )
                         )
                       ),
                       fluidRow(
                         column(6,
                                selectizeInput(
                                  "region_trt_treatment",
                                  "Select Region",
                                  choices = NULL,
                                  multiple = TRUE
                                )
                         ),
                         column(6,
                                selectizeInput(
                                  "trt_process_trt_treatment",
                                  "Select Treatment Process",
                                  choices = NULL,
                                  multiple = TRUE
                                )
                         )
                       ),
                       fluidRow(
                         column(12,
                                selectizeInput(
                                  "waste_type_trt_treatment",
                                  "Select Waste Type",
                                  choices = NULL,
                                  multiple = TRUE
                                )
                         )
                       )
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Waste Treatment Over Time by Waste Type (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       plotlyOutput("plot_waste_treatment", height = "500px"),
                       plot_caption("Units: tons. Untreated or stored BO rows are excluded from treatment totals; multi-step batches are counted at each step. 2016 unattributed-region rows (3,759.2 t, ~0.58%) are excluded.")
                     )
                   )
          ), 
          
          
          
          # Treatment Municipal Waste Collected ----
          tabPanel("Municipal Waste Collected",
                   style = "margin-top: 20px;",
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Total Waste Collected by Region (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       plotlyOutput("regionPlot", height = "600px"),
                       plot_caption("Units: tons.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Total Waste Collected by Type (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       plotlyOutput("wasteTypePlot", height = "600px"),
                       plot_caption("Units: tons.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Average Yearly Municipal Waste Collected for Treatment in Slovenia (2018-2021)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 12,
                       plotlyOutput("wasteMap", height = "600px"),
                       plot_caption("Units: average yearly tons across reporting years. Years without rows count as 0 t; grey indicates zero recorded in any year.")
                     )
                   ),
                   fluidRow(
                     box(
                       collapsible = TRUE,
                       title = "Filter Data:",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 3,
                       sliderInput("top_n_trt_municipal", 
                                   "Select Top N Municipalities:",
                                   min = 1, 
                                   max = 10, 
                                   value = 3,
                                   animate = TRUE,
                                   ticks = FALSE
                                   ),
                       sliderInput("year_range_trt_municipal", "Select Year Range:",
                                   min = 2016, max = 2030, value = c(2016, 2030), step = 1, sep = "")
                     ),
                     box(
                       collapsible = TRUE,
                       title = "Waste Collected Over Time by Municipality (in tons)",
                       solidHeader = TRUE,
                       status = "primary",
                       width = 9,
                       plotlyOutput("trendPlot", height = "600px"),
                       plot_caption("Units: tons. Yearly waste collected for the selected top municipalities within the chosen year range.")
                     )
                   )
          ),
          
          # Treatment Input Treatment ----
          tabPanel("Input Treatment", 
                   style = "margin-top: 20px;", fluidRow(
            box(
              collapsible = TRUE,
              title = "Filter Data:",
              solidHeader = TRUE,
              status = "primary",
              width = 3,
              sliderInput(
                "year_filter",
                "Select Year Range:",
                min = 2016,
                max = 2030,
                value = c(2016, 2030),
                sep = ""
              ),
              selectizeInput(
                "waste_type_filter",
                "Select Waste Type:",
                choices = NULL,
                multiple = TRUE
              )
            ),
            box(
              collapsible = TRUE,
              title = "Mass Change During Treatment Over the Years by Waste Type (in tons)",
              solidHeader = TRUE,
              status = "primary",
              width = 9,
              plotlyOutput("inputTreatmentByYear", height = "600px"),
              plot_caption("Units: tons. Difference between input and output mass during treatment.")
            )
          )),
          # Treatment Management ----
          tabPanel("Management",
                   style = "margin-top: 20px;",
                   fluidRow(
                     column(3,
                            # --- Sidebar filter box ---
                            box(
                              title = "Filters", collapsible = TRUE, solidHeader = TRUE,
                              status = "primary", width = NULL,
                              
                              radioButtons("dataset_selector", "Dataset:",
                                           choices = c("2020–2024 Data"              = "data_2020_2024",
                                                       "2022–2024 with Operations"   = "data_2022_2024"),
                                           selected = "data_2020_2024"
                              ),
                              hr(),
                              sliderInput("year_filter_mgmt", "Year range:",
                                          min = 2016, max = 2030, value = c(2016, 2030), sep = ""
                              ),
                              hr(),
                              selectizeInput("waste_type_filter_mgmt", "Input waste type:",
                                             choices = NULL, multiple = TRUE
                              ),
                              selectizeInput("region_filter_mgmt", "Statistical region:",
                                             choices = NULL, multiple = TRUE
                              ),
                              hr(),
                              conditionalPanel(
                                condition = "input.dataset_selector == 'data_2022_2024'",
                                selectizeInput("treatment_operation_filter", "Treatment operation:",
                                               choices = NULL, multiple = TRUE
                                ),
                                selectizeInput("further_treatment_filter", "Further treatment:",
                                               choices = NULL, multiple = TRUE
                                )
                              )
                            )
                     ),
                     
                     column(9,
                            # --- Sankey ---
                            box(
                              title = "Waste management flow (Sankey diagram)",
                              collapsible = TRUE, solidHeader = TRUE,
                              status = "primary", width = NULL,
                              plotlyOutput("sankeyManagement", height = "600px"),
                              plot_caption("Units: tons. 2020 uses output-code scope for blank input codes (570 of 936 rows); 2022–2024 filters by in-scope input codes before totalling.")
                            ),
                            # --- Table ---
                            box(
                              title = "Total waste by destination (tons)",
                              collapsible = TRUE, solidHeader = TRUE,
                              status = "primary", width = NULL,
                              tags$div(class = "clean-table", tableOutput("wasteSummaryTable")),
                              plot_caption("Units: tons. 2020 uses output-code scope for blank input codes; 2022–2024 filters by in-scope input codes (231 out-of-scope input rows excluded).")
                            )
                     )
                   )
          )
        )
      )
    )
  )
))
