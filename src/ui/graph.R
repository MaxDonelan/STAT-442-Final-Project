# ui for graph panel

nav_panel(
  title = "Graph",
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
      )
    ),
    # Hide visNetwork's built-in "select by" dropdown; the sidebar's genre box
    # controls it instead
    tags$style("#selectedBygraph { display: none !important; }"),
    card(
      full_screen = TRUE,
      visNetworkOutput("graph", height = "100%")
    )
  )
)
