# ui for the statistics tab

nav_panel(
  title = "Statistics",
  icon = bs_icon("bar-chart-line"),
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
      class = "content-column mx-auto pb-5",
      # Same width as the Summary and Compare tabs
      style = "max-width: calc(820px + 4rem); width: 100%;",
      div(
        class = "text-center mb-4",
        h1(class = "display-4", "Statistical Tests"),
        p(class = "lead text-muted",
          "For which features to two playlists significantly differ?"),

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
            For each feature, the null hypothesis is that songs from both 
            playlists originate from the same statistical distribution. The 
            alternative hypothesis is that the underlying statistical 
            distribution is different for each playlist. By considering fifteen
            p-values at once, it is more likely that one is incorrectly 
            significant by chance. Therefore, we apply the Holm adjustment to 
            the p-vales, which scales larger p-values by the number of tests 
            performed.
          "),
          p("
            The tests employed assume the songs are independent of each other, 
            which is not true in most cases. For example, two songs from the 
            same artist are not indpendent. It is also possible for songs to be 
            shared between playlists, though this would only make the statistical 
            test less significant. In general, we do not see these limitations 
            as too severe to perform the statistical tests. Regardless, some 
            caution should be exercied when interpreting results.
          "),
          hr(),
          h3("Song Metadata"),
          p("
            These features are compared with two-sided Wilcoxon–Mann–Whitney
            tests, which compares the distributions of the ranks of the 
            observations.
          "),
          stat_test_card(stat_numeric_vars),
          hr(),
          h3("Key, Mode, and Explicit"),
          p("
            For the categorical features, we employ chi-square tests. Some
            categories may have few observations, so the p-values are estimated
            via a Monte-Carlo simulation. Songs missing key or mode are excluded.
            For Explicit, the test compares the percentage of explicit songs in
            each playlist.
          "),
          stat_test_card(stat_category_vars),
          hr(),
          h3("Audio Features"),
          p("
            The audio features are compared with the same Wilcoxon–Mann–Whitney 
            test as the song metadata.
          "),
          stat_test_card(stat_feature_vars)
        )
      )
    )
  )
)
