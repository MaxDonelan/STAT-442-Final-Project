# ui for the compare tab

nav_panel(
  title = "Compare",
  layout_sidebar(
    sidebar = sidebar(
      # Choices start as the default playlists; src/server/compare.R keeps them
      # in sync with playlists() (which only exists inside the server).
      selectInput(
        "cmp_playlist_1",
        label = "Playlist 1",
        choices = names(default_playlists)
      ),
      selectInput(
        "cmp_playlist_2",
        label = "Playlist 2",
        choices = names(default_playlists),
        # The second playlist, or the first if there is only one
        selected = names(default_playlists)[min(2, length(default_playlists))]
      )
    ),
    div(
      class = "mx-auto pb-5",
      # Same width as the Summary tab
      style = "max-width: 820px; width: 100%;",
      div(
        class = "text-center mb-4",
        h1(class = "display-4", "Compare Playlists"),
        p(class = "lead text-muted",
          "See how two playlists differ, whatever their sizes"),

        # Shown instead of the comparison if both playlists are the same, which
        # is always the case if only one is loaded
        conditionalPanel(
          condition = "input.cmp_playlist_1 == input.cmp_playlist_2",
          div(
            class = "alert alert-info",
            "Choose two different playlists to compare. You can add more
            playlists on the Home tab."
          )
        ),

        conditionalPanel(
          condition = "input.cmp_playlist_1 != input.cmp_playlist_2",
          uiOutput("cmp_card", class = "mb-4"),
          h3("Metadata Comparison"),
          p("
            These plots show how each playlist's songs are distributed. Each
            playlist is scaled separately, so a playlist with more songs doesn't
            get bigger curves or bars. In the density plots, the total area
            under each curve is about 1. A taller curve means more of that
            playlist's songs are near that value, but the height itself is not
            a percentage.
          "),
          # One density plot per variable (see src/global/summary.R)
          lapply(names(sum_density_vars), function(var) {
            plotOutput(paste0("cmp_density_", var), height = "300px")
          }),
          p("
            The bars show the percentage of each playlist's songs in each key
            and mode. Songs without a known key or mode are left out of that
            plot. Remember that these are Spotify's guesses, so take them with a
            grain of salt. The percentages are rounded, so they may not add up
            to exactly 100%.
          "),
          # One bar plot per variable (see src/global/summary.R)
          lapply(names(sum_bar_vars), function(var) {
            plotOutput(paste0("cmp_bar_", var), height = "300px")
          }),
          p("
            Finally, these are Spotify's audio features. Within each feature,
            both playlists use the same scale, so you can compare the heights of
            their curves. Each feature has its own scale, so don't compare
            heights between features.
          "),
          plotOutput("cmp_ridge", height = "650px")
        )
      )
    )
  )
)
