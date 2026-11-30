# ui for the summary tab

nav_panel(
  title = "Summary",
  layout_sidebar(
    sidebar = sidebar(
      selectInput("sum_playlist",
                  label = "Choose a playlist", 
                  choices = names(default_playlists)
                  )
    ),
    div(
      class = "mx-auto pb-5",
      # Fixed top offset (instead of vertical centering) so the title stays in
      # place and new playlist cards push the page down, not the title up.
      # Increase/decrease padding-top to move the title down/up.
      style = "max-width: 820px; width: 100%;",
      div(
        class = "text-center mb-4",
        h1(class = "display-4", "Playlist Summary"),
        p(class = "lead text-muted",
          "test"),
        uiOutput("sum_card", class = "mb-4"),
        h3("Most Common Artists"),
        plotOutput("sum_top_artists"),
        hr(),
        h3("Most Common Record Labels"),
        plotOutput("sum_top_record_labels"),
        hr(),
        h3("Most Common Genres"),
        plotOutput("sum_top_genres"),
        hr(),
        h3("Metadata Breakdown"),
        p("
          Spotify keeps a variety of metadata about songs. This includes the data
          visible to the user like duration and release data, data that is partially 
          available to the user such as popularity, and data that is not available 
          to the user in the Spotify interface, like the loudness and tempo. Note 
          that the tempo is just Spotify's guess at the tempo.
        "),
        # One density plot per variable (see src/global/summary.R)
        lapply(names(sum_density_vars), function(var) {
          plotOutput(paste0("sum_density_", var), height = "300px")
        }),
        p("
          Spotify also guesses the key and mode of the song. These guesses are... 
          alright. Take them with a grain of salt, and to see examples of wrong guesses, 
          search for classical music with the key included in the name of the piece 
          and compare with Spotify's guess. As for the mode, anyone with even a little 
          music theory knownledge will know that there are eight standard musical modes, 
          not just major and minor. Regardless, it is still interesting to view the 
          distributions of keys and modes, even if it is not the full picture.
        "),
        # One bar plot per variable (see src/global/summary.R)
        lapply(names(sum_bar_vars), function(var) {
          plotOutput(paste0("sum_bar_", var), height = "300px")
        }),
        p("
          Finally, Spotify keeps a collection of audio features. These are generated 
          by an unknown machine learning algorithm at Spotify. Many of these features
          are straightforward, but it is worth noting that Liveness is a guess as
          to whether the music was recorded with a live audience, and Valence is a 
          measure of the emotional positivity of the music.
        "),
        plotOutput("sum_ridge", height = "600px")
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