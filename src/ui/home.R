# Home tab UI -------------------------------------------------------------------
# Fixed-width column, centered horizontally, with the title a fixed distance
# from the top of the page.
# The playlist cards (and the upload card) are rendered by src/server/home.R.

nav_panel(
  title = "Home",
  icon = bs_icon("house"),
  div(
    class = "mx-auto pb-5",
    # Fixed top offset (instead of vertical centering) so the title stays in
    # place and new playlist cards push the page down, not the title up.
    # Increase/decrease padding-top to move the title down/up.
    style = "max-width: 640px; width: 100%; padding-top: 24vh;",
    div(
      class = "text-center mb-4",
      h1(class = "display-4", "Playlist Wrapped"),
      p(class = "lead text-muted",
        "Visualize Spotify's publically available playlist metadata")
    ),
    hr(),
    div(
      class = "text-center mb-4",
      p(class = "lead text-muted", "Loaded playlists")
    ),
    uiOutput("playlist_cards")
  )
)
