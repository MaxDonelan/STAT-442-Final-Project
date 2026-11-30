# ------------------------------------------------------------------------------

# STAT 442 - Exploratory Data Analysis
# Shiny app for exploring Spotify playlists
# By: Max Donelan

# Published online at:

# ------------------------------------------------------------------------------

library(shiny)
library(bslib)
library(readr)
library(ggplot2)
library(htmltools)
library(dplyr)
library(paletteer)
library(visNetwork)
library(igraph)
library(thematic)
library(ggridges)
library(DT)

# global -----------------------------------------------------------------------

source("src/global/home.R")
source("src/global/summary.R")
source("src/global/compare.R")   # uses objects from summary.R
source("src/global/statistics.R")   # uses objects from summary.R
source("src/global/explore.R")
source("src/global/graph.R")

# Default look for every ggplot. thematic recolors it to match light/dark mode,
# so don't add a complete theme (e.g. theme_classic()) to individual plots.
theme_set(theme_classic(base_size = 14))
thematic_shiny()

# Transparent plot background. Add to a plot with + transparent_bg and also use
# renderPlot({...}, bg = "transparent"); both are needed.
transparent_bg <- theme(
  plot.background  = element_rect(fill = "transparent", colour = NA),
  panel.background = element_rect(fill = "transparent", colour = NA),
  legend.background = element_rect(fill = "transparent", colour = NA)
)

# data -------------------------------------------------------------------------

# Playlists loaded when the app starts (name = what is shown in the app)
default_playlists <- list(
  "Omega" = read_playlist("data/Omega.csv"),
  "Billboard Hot 100" = read_playlist("data/Billboard_Hot_100.csv")
)

# ui ---------------------------------------------------------------------------

ui <- page_navbar(
  theme = bs_theme(bootswatch = "flatly"),
  title = HTML("Playlist Wrapped"),
  source("src/ui/home.R", local = TRUE)$value,
  source("src/ui/explore.R", local = TRUE)$value,
  source("src/ui/summary.R", local = TRUE)$value,
  source("src/ui/graph.R", local = TRUE)$value,
  source("src/ui/compare.R", local = TRUE)$value,
  source("src/ui/statistics.R", local = TRUE)$value,
  nav_item(input_dark_mode())
)

# server -----------------------------------------------------------------------

server <- function(input, output, session) {

  # All loaded playlists, shared by every tab: a named list of data frames.
  # Read with playlists(), e.g. names(playlists()) or playlists()[["Omega"]].
  # The Home tab adds uploaded playlists to it.
  playlists <- reactiveVal(default_playlists)

  source("src/server/home.R", local = TRUE)
  source("src/server/explore.R", local = TRUE)
  source("src/server/summary.R", local = TRUE)
  source("src/server/graph.R", local = TRUE)
  source("src/server/compare.R", local = TRUE)
  source("src/server/statistics.R", local = TRUE)
}

shinyApp(ui = ui, server = server)
