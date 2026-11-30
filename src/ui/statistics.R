# ui for the statistics tab

nav_panel(
  title = "Statistics",
  layout_sidebar(
    sidebar = sidebar(
      # Choices start as the default playlists; src/server/statistics.R keeps
      # them in sync with playlists() (which only exists inside the server).
      selectInput(
        "stat_playlist_1",
        label = "Playlist 1",
        choices = names(default_playlists)
      ),
      selectInput(
        "stat_playlist_2",
        label = "Playlist 2",
        choices = names(default_playlists),
        # The second playlist, or the first if there is only one
        selected = names(default_playlists)[min(2, length(default_playlists))]
      )
    ),
    div(
      class = "mx-auto pb-5",
      # Same width as the Summary and Compare tabs
      style = "max-width: 820px; width: 100%;",
      div(
        class = "text-center mb-4",
        h1(class = "display-4", "Statistical Tests"),
        p(class = "lead text-muted",
          "Test whether the differences between two playlists are significant"),

        # Shown instead of the tests if both playlists are the same, which is
        # always the case if only one is loaded
        conditionalPanel(
          condition = "input.stat_playlist_1 == input.stat_playlist_2",
          div(
            class = "alert alert-info",
            "Choose two different playlists to test. You can add more
            playlists on the Home tab."
          )
        ),

        # An overview of all the variables, then one card per group of
        # variables, with one tab per variable (see src/global/statistics.R)
        conditionalPanel(
          condition = "input.stat_playlist_1 != input.stat_playlist_2",
          uiOutput("stat_tiles", class = "mb-4"),
          p("
            For each variable, the null hypothesis is that it has the same
            distribution in both playlists. Running many tests makes it more
            likely that at least one will have a small p-value by chance, so
            the Holm-adjusted p-values account for all 14 tests on this page.
            They only account for the two playlists selected, not for any other
            pairs you look at.
          "),
          p("
            The tests also assume that songs are independent, and the
            adjustment doesn't fix this. Be careful when interpreting the
            p-values: songs can be in both playlists, and songs by the same
            artist are often similar.
          "),
          h3("Song Metadata"),
          p("
            These variables are compared with two-sided Wilcoxon–Mann–Whitney
            tests, which are based on the ranks of the songs' values. They are
            not specifically tests of medians.
          "),
          stat_test_card(stat_numeric_vars),
          hr(),
          h3("Key and Mode"),
          p("
            Key and mode are categories, so Spotify's guesses for them are
            compared with chi-square tests. Some categories may only have a few
            songs, so the p-values are estimated with 10,000 simulations. Songs
            without a known key or mode are left out of that test.
          "),
          stat_test_card(stat_category_vars),
          hr(),
          h3("Audio Features"),
          p("
            Spotify's audio features are all measured from 0 to 1. They are
            compared with the same Wilcoxon–Mann–Whitney test as the song
            metadata.
          "),
          stat_test_card(stat_feature_vars)
        )
      )
    )
  )
)
