
# ------------------------------------------------------------------------------

# STAT 442 - Exploratory Data Analysis
# Shiny app for exploring Spotify playlists
# By: Max Donelan

# Published online at:

# ------------------------------------------------------------------------------

library(shiny)
library(bslib)
library(bsicons)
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

# App-wide CSS.
# .content-column: tinted background for the centered column on the Summary,
# Compare, and Statistics tabs. The color is a Bootstrap variable, so it changes
# with light/dark mode. The padding counts toward the column's width, so each tab
# adds 4rem (2rem per side) to its max-width.
app_styles <- tags$style("
  .content-column {
    background-color: var(--bs-tertiary-bg);
    padding: 2rem;
    border-radius: var(--bs-border-radius);
  }
  /* Less padding on phones, so the content has more room */
  @media (max-width: 575.98px) {
    .content-column { padding: 1rem 0.75rem; }
  }
  /* Dark mode toggle: use the navbar's link colors. By default its light-mode
     icon is near-black, which disappears on flatly's dark navbar.
     input_dark_mode() sets these variables in an inline style, so
     !important is needed to override them. */
  .navbar bslib-input-dark-mode {
    --text-1: var(--bs-navbar-color) !important;
    --text-2: var(--bs-navbar-hover-color) !important;
  }
")

# Stop password managers from treating dropdowns as password fields.
# selectInput() / selectizeInput() use selectize.js, which gives its hidden
# search box autocomplete="new-password". This script switches it to "off" and
# adds each password manager's "ignore this field" attribute (Bitwarden,
# 1Password, LastPass). A MutationObserver is used because selectize builds its
# inputs after page load, and again when tabs render or choices update.
no_password_manager_js <- tags$script(HTML("
  (function() {
    function fix(root) {
      var inputs = root.querySelectorAll
        ? root.querySelectorAll('.selectize-input input') : [];
      inputs.forEach(function(el) {
        if (el.getAttribute('autocomplete') === 'off') return;
        el.setAttribute('autocomplete', 'off');
        el.setAttribute('data-bwignore', 'true');
        el.setAttribute('data-1p-ignore', 'true');
        el.setAttribute('data-lpignore', 'true');
      });
    }
    document.addEventListener('DOMContentLoaded', function() {
      fix(document);
      new MutationObserver(function(mutations) {
        mutations.forEach(function(m) {
          m.addedNodes.forEach(function(n) { if (n.nodeType === 1) fix(n); });
          if (m.type === 'attributes') fix(m.target.parentNode || document);
        });
      }).observe(document.body, {
        childList: true, subtree: true,
        attributes: true, attributeFilter: ['autocomplete']
      });
    });
  })();
"))

ui <- page_navbar(
  theme = bs_theme(bootswatch = "flatly"),
  title = HTML("Playlist Wrapped"),
  header = tags$head(app_styles, no_password_manager_js),
  source("src/ui/home.R", local = TRUE)$value,
  source("src/ui/explore.R", local = TRUE)$value,
  source("src/ui/summary.R", local = TRUE)$value,
  source("src/ui/graph.R", local = TRUE)$value,
  source("src/ui/compare.R", local = TRUE)$value,
  source("src/ui/statistics.R", local = TRUE)$value,
  nav_spacer(),   # pushes the dark mode toggle to the right
  nav_item(input_dark_mode(id = "dark_mode"))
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
