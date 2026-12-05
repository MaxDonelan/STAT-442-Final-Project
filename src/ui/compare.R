# ui for the compare tab

nav_panel(
  title = "Compare",
  icon = bs_icon("arrow-left-right"),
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
      class = "content-column mx-auto pb-5",
      # Same width as the Summary tab
      style = "max-width: calc(820px + 4rem); width: 100%;",
      div(
        class = "text-center mb-4",
        h1(class = "display-4", "Compare"),
        p(class = "lead text-muted",
          "How do two playlists differ?"),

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
          hr(),
          h3("Metadata Comparison"),
          p("
            Density plots of five of the metadata categories. Unlike in the 
            summary tab, we now compare two the densities of two playlists. We 
            use densities because they are invariant under differences in the
            size of the playlists.
          "),
          # One tab per density plot (see src/global/summary.R). The tabs use
          # the labels without units, so they fit on one line.
          plot_card("cmp_density", sum_stat_vars[names(sum_density_vars)]),
          hr(),
          h3("Key, Mode, and Explicit"),
          p("
            Bar plots of the key, mode, and explicit distributions for both playlists.
            Songs that don't have a listed key or mode are excluded.
          "),
          # One tab per bar plot
          plot_card("cmp_bar", sum_bar_vars),
          hr(),
          h3("Audio Features"),
          p("
            The audio features are all measured on a scale from 0 to 1, so we can
            plot them on the same scale. Remember that these are determined 
            by a machine learning algorithm, and may not perfectly represent 
            personal intuition on the features. Also recall that liveness is 
            roughly a guess at whether a song was performed for a live audience, 
            and valance is roughly a measure of emotional positivity.
          "),
          # No tabs, since one plot shows all of the audio features
          card(plotOutput("cmp_ridge", height = "650px"))
        )
      )
    )
  )
)
