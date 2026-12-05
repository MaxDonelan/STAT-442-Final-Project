# ui for graph panel

nav_panel(
  title = "Graph",
  icon = bs_icon("share"),
  layout_sidebar(
    sidebar = sidebar(
      # Choices start as the default playlists; src/server/graph.R keeps them
      # in sync with playlists() (which only exists inside the server).
      selectInput(
        "graph_selected_playlists",
        label = "Playlists",
        choices = names(default_playlists),
        multiple = TRUE
      ),
      sliderInput(
        "node_connections",
        label = "Connections per node",
        min = 1,
        max = 5,
        value = 3,
        step = 1
      ),
      # Choices (songs in the graph) are filled in by src/server/graph.R
      selectizeInput(
        "graph_search",
        label = "Find a song",
        choices = NULL,
        options = list(placeholder = "Type a title or artist...")
      ),
      # Choices (genres in the graph) are filled in by src/server/graph.R
      selectizeInput(
        "graph_genre",
        label = "Highlight a genre",
        choices = NULL,
        options = list(placeholder = "Type a genre...")
      ),
      # Off: songs stay where igraph placed them. On: they push and pull on
      # each other and can be dragged around.
      input_switch("graph_physics", "Physics", value = FALSE)
    ),
    tags$style("
      /* Hide visNetwork's built-in 'select by' dropdown; the sidebar's genre
         box controls it instead */
      #selectedBygraph { display: none !important; }

      /* Playlist legend in the top right of the graph. pointer-events: none
         so it never blocks dragging or clicking the graph under it. */
      .graph-wrap { position: relative; }
      .graph-legend {
        position: absolute; top: 0.5rem; right: 0.5rem; z-index: 10;
        pointer-events: none;
        background-color: var(--bs-body-bg);
        border: 1px solid var(--bs-border-color);
        border-radius: var(--bs-border-radius);
        padding: 0.4rem 0.6rem;
        font-size: 0.875rem;
      }
      .graph-legend-item { display: flex; align-items: center; gap: 0.4rem; }
      .graph-legend-dot {
        width: 0.75rem; height: 0.75rem; border-radius: 50%; flex: none;
      }
    "),
    card(
      full_screen = TRUE,
      # Fill container/item so the graph still fills the card (and full screen)
      bindFillRole(
        div(
          class = "graph-wrap",
          visNetworkOutput("graph", height = "100%"),
          uiOutput("graph_legend")   # positioned box, built in the server
        ),
        container = TRUE, item = TRUE
      )
    )
  )
)
