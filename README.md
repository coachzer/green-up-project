# Waste Data Analysis in Slovenia

## Project Overview

This project focuses on analyzing statistical data available in Slovenia regarding companies producing specific types of waste and those responsible for the uptake and processing of this waste. The datasets span several years and include information on generated waste, collected waste, and how the waste is utilized. This data is broken down by companies (up to 2019) or regions (from 2019 onwards) within Slovenia.

## How to Run

### Dashboard (Shiny app)

From the repo root in R:

```r
shiny::runApp("Interface/Visualization")
```

or open `Interface/Visualization/server.R` in RStudio and click **Run App**. Required packages are listed in `Interface/Visualization/global.R`.

### Rebuilding the data

Only the **raw ARSO source files** (the `.xls`/`.xlsx` workbooks under each `<year> data/` directory) and the `.qmd` pipeline are tracked in git. Every CSV, plot, and widget below is **generated** and is **not** committed — regenerate it locally by rendering the pipeline.

1. Place the raw ARSO Excel files for the new year in a `<year> data/` directory (follow the structure of `2024 data/`).
2. Render `green-up-project.qmd` → writes per-year filtered CSVs into each `<year> data/<year> filtered/...`.
3. Render `analysis.qmd` → writes the combined CSVs the dashboard reads, plus analysis plots/widgets.
4. Run the dashboard: `shiny::runApp("Interface/Visualization")`.

> The pipeline creates any output directories it needs (`output/`, `Interface/Visualization/data/`, `Interface/Visualization/images/`), so a fresh clone can render from raw source without manual setup.

### Generated outputs (not tracked in git)

The following are produced by rendering and are git-ignored — clone + render to recreate them:

| Output | Produced by | Location |
| --- | --- | --- |
| Per-year filtered CSVs | `green-up-project.qmd` | `<year> data/<year> filtered/**/*.csv` |
| Combined CSVs (read by the app at runtime) | `analysis.qmd` | `Interface/Visualization/data/*.csv` |
| Analysis plots | `analysis.qmd` | `output/*.png` |
| Interactive sankey widgets | `analysis.qmd` | `Interface/Visualization/images/` |

### Deployment

The app is deployed to shinyapps.io via `rsconnect` (app: `WoodWasteVisualization`).

## Project Structure

The data is organized into datasets for each year, categorized as follows:

1. **Generated Waste**
2. **Collected Waste**
3. **Waste Usage**

## Objective

The main objective is to understand the differences in data availability and structure across various years and to extract specific information about companies and regions involved in the production, collection, and processing of wood waste.

## Initial Questions

1. **Companies Producing Wood Waste (Up to 2019)**
   - Identify companies producing wood waste up to 2019.
   - Account for variations during COVID years.
   - Determine the location or municipality where the waste is produced.

2. **Regions Producing Wood Waste (From 2019 onwards)**
   - Identify regions producing wood waste from 2019 to the most recent year.
   - Account for variations during COVID years.
   - Determine the location or municipality where the waste is produced.

3. **Companies Collecting and Processing Waste**
   - Identify companies responsible for the collection and processing of the waste (up to 2019).

4. **Waste Processing and Usage**
   - Analyze how the waste is processed and utilized.

## Waste Codes

The analysis will focus on the following waste codes:

- **03 01 ??** (excluding 03 01 04\*)
- **15 01 03**: Wooden packaging
- **15 01 01**: Paper packaging
- **17 02 01**: Wood (construction waste)
- **20 01 38**: Wood not specified under other categories
- **20 01 37**: Wood containing hazardous substances

## Data Analysis Steps

1. **Data Collection and Cleaning**
   - Gather datasets for each year.
   - Clean the data to ensure consistency and accuracy.

2. **Data Comparison**
   - Compare data structures across different years to identify variations.
   - Normalize data where necessary to facilitate comparison.

3. **Company and Regional Identification**
   - Use waste codes to filter and identify companies producing and processing wood waste (up to 2019).
   - Identify regions producing wood waste (from 2019 onwards).
   - Determine the location of these companies and regions.

4. **Analysis of Waste Processing**
   - Study the methods and processes used by companies to handle and utilize the waste.

## Project Files

### green-up-project.qmd

This file focuses on cleaning the raw data published by ARSO, the Slovenian Environment Agency. It includes steps for data wrangling and preprocessing to ensure that the data is in a consistent and analyzable format.

### analysis.qmd

This file conducts further analysis on the cleaned data from the `green-up-project.qmd` file. It includes various statistical and graphical analyses to extract insights and trends from the data.

### Interface/Visualization (ui.R and server.R)

These files are part of a Shiny app designed for Wood Waste Management Simulation. The app provides an interactive interface for visualizing and simulating wood waste management scenarios, helping stakeholders to make informed decisions.

`Interface/Visualization/R/dataset_schema.R` is the shared contract between `analysis.qmd` and the app: the 13 combined CSVs, their column names and types, in-scope waste codes, and canonical region names. `analysis.qmd` writes through `write_combined_dataset()`; `server.R` reads through `read_combined_dataset()`, which rejects missing, extra, or wrong-type columns at startup.

## Tools and Technologies

- **R and RStudio**: For data analysis and visualization.

Packages are grouped by the component that loads them. Each component installs and loads its own dependencies on first run (the `.qmd` files via an `install_and_load` helper; the dashboard via the `library()` calls in `global.R`).

### Cleaning pipeline (`green-up-project.qmd`)

- **tidyverse**: For data manipulation and analysis.
- **readxl**: For reading the raw ARSO Excel files.
- **openxlsx**: For writing Excel files.
- **gt** / **gtExtras**: For creating and enhancing tables.
- **purrr**: For functional programming and iteration.
- **ggplot2**: For data visualization.
- **scales**: For scaling and formatting data in visualizations.
- **rlang**: For enhanced programming capabilities in R.

### Analysis pipeline (`analysis.qmd`)

- **tidyverse**, **ggplot2**, **scales**, **reshape2**: For data manipulation and plotting.
- **viridis**: For colour scales.
- **gganimate** / **ggridges**: For animated and ridgeline plots.
- **plotly** / **htmlwidgets**: For interactive charts and exporting widgets.
- **echarts4r** / **echarts4r.maps** (GitHub: `JohnCoene/echarts4r.maps`): For interactive maps and charts.
- **networkD3**: For interactive sankey diagrams.
- **skimr**: For quick data summaries.
- **webshot2**: For capturing static images of widgets.

### Simulation prototype (`waste-simulation.qmd`)

- **simmer** / **simmer.bricks** / **simmer.plot**: For discrete-event simulation of waste flows.
- **lpSolve**: For linear-programming optimisation.
- **dplyr**, **ggplot2**, **paletteer**, **parallel**: For wrangling, plotting, palettes, and parallel runs.

### Dashboard (`Interface/Visualization/`)

- **shiny**: For building the interactive web dashboard.
- **shinydashboard**: For the dashboard layout and UI components.
- **plotly**: For interactive plots and charts.
- **sf**: For spatial data handling and map visualizations.
- **conflicted**: For explicit handling of function-name conflicts between packages.
- **dplyr**, **tidyr**, **readr**, **stringr**, **stringi**, **forcats**, **ggplot2**, **scales**: For data wrangling, reading the combined CSVs, and plotting.

Deployment requires the combined CSVs in `Interface/Visualization/data/` (generated by rendering `green-up-project.qmd` and `analysis.qmd`) before running `rsconnect::deployApp("Interface/Visualization")`.

## Data Notes

### Unattributed-region rows (NEOPREDELJENO / NA region)

Some combined CSVs include rows where the statistical region is unattributed (`NEOPREDELJENO` or an empty/`NA` region value); others have these rows dropped by the pipeline:

- **Dropped by the pipeline:** `gnr_combined.csv` (422.3 t in 2018, 98.8 t in 2021), and the 2016 rows of `trt_treatment_combined.csv` (3,759.2 t, about 0.58% of that year's total), `trt_storage_combined.csv` (391.3 t of opening stock), `coll_management_combined.csv` (145.7 t) and `coll_storage_combined.csv` (12.0 t of opening stock).
- **Included in CSV, present at runtime:** `coll_received_combined.csv` carries 6 rows (2016) whose region is the literal string `NA`; `readr::read_csv` parses these as missing values and no filter removes them, so they are included in the collection tab's totals (134.1 t, 0.07% of 2016).
- **Included in CSV, dropped by `drop_na()`:** `trt_collected_combined.csv` carries 5 rows with the literal string `NA` as region for 2016; `readr::read_csv` parses these as `NA` and the `drop_na()` at the end of the read block silently removes them.

The rows exist in the raw workbooks; the pipeline drops them for some tables and keeps them for others. National totals on the Treatment tab undercount 2016 by ~0.58% for this reason, while the Collection tab's 2016 totals include the 6 unattributed rows from `coll_received_combined.csv` (0.07%).

### Definitions to know before reusing a CSV

- **`trt_treatment_combined.csv`**: includes waste that was stored or passed on without treatment (`treatment_process` = `BO`): 21,677 t in 2016, 34,923 t in 2017, 23,365 t in 2022, 34,837 t in 2023 and 17,380 t in 2024, and 0.3% or less in 2018–2021. Leave those rows out of treatment totals, as the dashboard does. A batch treated in several steps is counted at each step.
- **`trt_collected_combined.csv`**: from 2022, `total_waste_received` includes the untreated stock on 1 January (15,823 t in 2022, 16,922 t in 2023, 37,366 t in 2024). `waste_newly_received` leaves it out and is comparable across years, so use it for trends.
- **`trt_storage_combined.csv`**: through 2021, all stored waste. From 2022, only waste produced by treatment in earlier years, by the code of the stored waste, so 2021 and 2022 are not comparable. Untreated stock on 1 January is a further 15,823 t in 2022, in `trt_collected_combined.csv` as `untreated_waste_from_storage_start_year`. Stock on 31 December is in `trt_management_22_23_24.csv` as `waste_sent_to_self_storage_end_year`, best filtered by output code. Products that are no longer waste are left out. `waste_stored_end_year` from 2022 is not a reported figure: it is the next year's 1 January stock, and the latest year is `NA`. `next_year_start` is also `NA` in 2021, because the 2022 stock is defined differently. In 2016–2020, when both were reported, the national figures differed by up to 25%.
- **`trt_management_combined.csv`**: rows are in scope by input code. The 2020 source leaves that code blank on 570 of 936 rows, so those are in scope by output code instead (`scope_basis` = `output`), with "Not reported (2020, by output code)" as their input name and category. 2020 totals are therefore not strictly comparable with later years.
- **`trt_management_22_23_24.csv`**: includes 231 rows whose input code is out of scope, kept because their output code is in scope. Filter on `treatment_inlet_delivered_waste_code` before totalling.
- **`coll_storage_combined.csv`**: the published 2020 sheet has 1,308 generator rows pasted below the collector rows. They are a copy of the 2020 generation workbook, and ARSO never corrected the file. The pipeline drops them.
- **`coll_management_combined.csv`**: `total_waste_given_away` is the sum of the four destinations. Stock in the collector's own warehouse is not included.
- **`gnr_combined.csv`**: in 2016 the two source tables name different regions for 17 company/code pairs (9,994 t). For 15 of them both parts are counted in the region given by the generation table. The other two are Gozdarstvo Grča (9,622 t), counted in JUGOVZHODNA SLOVENIJA: its address, the 2016 management table and its 2017 and 2018 reports all point there. In 2017 the municipal codes (20 01 38, 20 03 07 and part of 20 01 01) include waste that utilities had collected, so do not add generation and collection for that year. From 2018 the table covers only what generators reported, which falls short of the national figure: for non-municipal wood in 2023 it has 12,485 t, against 68,636 t from SURS.
- **`coll_municipal_combined.csv`**: 2018 and 2019 are by the collector's town, later years by municipality of origin. Use `coll_municipal_collected_combined.csv` for origin in every year.
- **`coll_municipal_collected_combined.csv`**: the rise from 143,212 t in 2019 to 213,799 t in 2020 is a change in coverage, not in waste. The 2018 and 2019 tables list about 65 companies, against almost 90 collectors in the main collection table; later years cover all of them. For a national or regional trend, add the two `waste_from_producers` columns of `coll_received_combined.csv` for the same waste codes: 204,974 t in 2019 and 206,193 t in 2020.

### Checking the CSVs against the source

```sh
verification/run.sh
```

This recomputes every combined CSV from the raw workbooks and compares each cell. It needs `uv` and R with `tidyverse` and `knitr`. It passes when the differences are exactly those listed in `verification/baseline_*.txt`.

### Municipal maps

The two municipal maps show each municipality's average yearly total in tons. A year without rows counts as 0 t, because the raw workbooks almost always list the municipality that year with other waste types only. The tooltip shows how many years had recorded waste. Grey means none in any year.

`Interface/Visualization/data/map.geojson` holds the 212 current municipalities. It is the simplified [geoBoundaries](https://www.geoboundaries.org/) `SVN-ADM2-79292919` file (2017, from OpenStreetMap), © OpenStreetMap contributors. The original and this modified copy are both licensed under the [ODbL 1.0](https://opendatacommons.org/licenses/odbl/1-0/). Changes: garbled names corrected against Eurostat's 2024 list of municipalities, a stray fragment of Maribor removed, coordinates rounded to 5 decimals. Koper, Izola, Piran and Ankaran include their sea area.

## Conclusion

This project aims to provide a comprehensive understanding of waste production and management in Slovenia, focusing on specific waste types and how they are handled by various companies and regions over the years. The insights gained from this analysis will help in identifying trends, inefficiencies, and potential areas for improvement in waste management practices.

## Contact Information

For any queries or further information, please contact:

- **Name**: [Nikola Kovačević]
- **Email**: [89232043@student.upr.si]
