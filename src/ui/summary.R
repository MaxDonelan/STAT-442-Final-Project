# ui for the summary tab

nav_panel(
  title = "Summary",
  icon = bs_icon("file-earmark-bar-graph"),
  layout_sidebar(
    sidebar = sidebar(
      selectInput("sum_playlist",
                  label = "Choose a playlist", 
                  choices = names(default_playlists)
                  )
    ),
    div(
      class = "content-column mx-auto pb-5",
      # Fixed top offset (instead of vertical centering) so the title stays in
      # place and new playlist cards push the page down, not the title up.
      # Increase/decrease padding-top to move the title down/up.
      style = "max-width: calc(820px + 4rem); width: 100%;",
      div(
        class = "text-center mb-4",
        h1(class = "display-4", "Summary"),
        p(class = "lead text-muted",
          "Explore Spotify playlist metadata"),
        uiOutput("sum_card", class = "mb-4"),
        hr(),
        h3("Top Artists"),
        # One tab per way of ranking them (see sum_top_measures)
        plot_card("sum_top_artists", sum_top_measures, height = "400px"),
        hr(),
        h3("Top Genres"),
        plot_card("sum_top_genres", sum_top_measures, height = "400px"),
        hr(),
        h3("Top Record Labels"),
        plot_card("sum_top_record_labels", sum_top_measures, height = "400px"),
        hr(),
        h3("Metadata Breakdown"),
        p("
          Spotify keeps a variety of metadata about songs. This includes the data
          visible to the user like duration and release data, data that is partially 
          available to the user such as popularity, and data that is not available 
          to the user in the Spotify interface, like the loudness and tempo. Note 
          that the tempo is just Spotify's guess at the tempo.
        "),
        # One tab per density plot (see src/global/summary.R). The tabs use the
        # labels without units, so they fit on one line.
        plot_card("sum_density", sum_stat_vars[names(sum_density_vars)]),
        hr(),
        h3("Key, Mode, and Explicit"),
        p("
          Spotify also guesses the key and mode of the song. These guesses appear
          alright, but take them with a grain of salt. As for the mode, anyone with even a little
          music theory knownledge will know that there are eight standard musical modes,
          not just major and minor. Regardless, it is still interesting to view the
          distributions of keys and modes, even if it is not the full picture. The
          Explicit tab shows the share of songs Spotify marks as explicit.
        "),
        # One tab per donut plot. Taller than the other cards so the 12 key
        # labels around the ring have room.
        plot_card("sum_bar", sum_bar_vars, height = "450px"),
        hr(),
        h3("Audio Features"),
        p("
          Finally, Spotify keeps a collection of audio features. These are generated 
          by an unknown machine learning algorithm at Spotify. Many of these features
          are straightforward, but it is worth noting that Liveness is a guess as
          to whether the music was recorded with a live audience, and Valence is a 
          measure of the emotional positivity of the music.
        "),
        # No tabs, since one plot shows all of the audio features
        card(plotOutput("sum_ridge", height = "600px"))
        # Top artists
        # top genres
        # top record labels
        # density plots for
        # - popularity
        # - duration
        # - loudness
        # - tempo
        # - release date
        # bar plots for
        # - key
        # - mode
        # one ridge plot for for
        # - danceability
        # - energy
        # - speechiness
        # - acousticness
        # - instrumentalness
        # - liveness
        # - valence
      )
    )
  )
)