# ui for the explore tab

nav_panel(
  title = "Explore",
  icon = bs_icon("search"),
  layout_sidebar(
    sidebar = sidebar(
      # Choices start as the default playlists; src/server/explore.R keeps them
      # in sync with playlists()
      selectInput("explore_playlist",
                  label = "Choose a playlist",
                  choices = names(default_playlists)),
      # Songs have to match every box that is filled in
      textInput("explore_song", "Song", placeholder = "Search songs..."),
      textInput("explore_artist", "Artist", placeholder = "Search artists..."),
      textInput("explore_label", "Record label",
                placeholder = "Search record labels..."),
      textInput("explore_genre", "Genre", placeholder = "Search genres..."),
      actionButton("explore_clear", "Clear search"),
      textOutput("explore_count")
    ),
    card(
      full_screen = TRUE,
      DTOutput("explore_table", height = "100%")
    )
  )
)
