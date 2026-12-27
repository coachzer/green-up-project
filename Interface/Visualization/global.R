library(conflicted)

# Resolve all conflicts
conflict_prefer("select",          "dplyr")
conflict_prefer("filter",          "dplyr")
conflict_prefer("lag",             "dplyr")
conflict_prefer("box",             "shinydashboard")
conflict_prefer("layout",          "plotly")

# All libraries (union of server.R + ui.R)
library(shiny)
library(stringr)
library(stringi)
library(forcats)
library(tidyr)
library(ggplot2)
library(readr)
library(plotly)
library(sf)
library(scales)
library(shinydashboard)
library(dplyr)  # last so it wins by default
