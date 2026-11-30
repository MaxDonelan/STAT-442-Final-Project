# global code for the summary tab

# Variables shown as density plots (column in get_separate_vars() = plot title).
# The Summary and Compare tabs loop over this list, so to add a plot, add it here
# and in get_separate_vars(). Output ids are "sum_density_<name>"
# and "cmp_density_<name>".
sum_density_vars <- c(
  popularity   = "Popularity",
  duration     = "Duration (minutes)",
  loudness     = "Loudness (dB)",
  tempo        = "Tempo (BPM)",
  release_year = "Release Year"
)

# Variables shown as bar plots (column in get_bar_vars() = plot title). Works
# the same way as sum_density_vars. Output ids are "sum_bar_<name>"
# and "cmp_bar_<name>".
sum_bar_vars <- c(
  key  = "Key",
  mode = "Mode"
)

# Names of the keys, in order: Spotify stores them as 0 (C) to 11 (B)
key_names <- c("C", "C#/Db", "D", "D#/Eb", "E", "F",
               "F#/Gb", "G", "G#/Ab", "A", "A#/Bb", "B")

# Variables shown together in the ridge plot, from top to bottom. These are
# column names in the playlist data, and all of them are measured from 0 to 1.
sum_ridge_vars <- c(
  "Danceability", "Energy", "Speechiness", "Acousticness",
  "Instrumentalness", "Liveness", "Valence"
)

# Data preparation -------------------------------------------------------------
# Used by both the Summary and Compare tabs. df is one playlist, or several
# stacked playlists with a Playlist column (which is kept if it is there).

# Variables for the density plots
get_separate_vars <- function(df) {
  # Column names here must match the names in sum_density_vars
  df |>
    transmute(
      across(any_of("Playlist")),
      popularity   = Popularity,
      duration     = `Duration (ms)` / 60000,   # ms -> minutes
      loudness     = Loudness,
      tempo        = Tempo,
      # Some release dates are only a year, so use the year for every song
      release_year = as.numeric(substr(`Release Date`, 1, 4))
    )
}

# Variables for the bar plots, as factors so the bars are labeled and in order.
# Codes that aren't listed in levels (e.g. key -1, meaning no key was detected)
# become NA.
get_bar_vars <- function(df) {
  # Column names here must match the names in sum_bar_vars
  df |>
    transmute(
      across(any_of("Playlist")),
      key  = factor(Key, levels = 0:11, labels = key_names),
      mode = factor(Mode, levels = c(0, 1), labels = c("Minor", "Major"))
    )
}

# Long format for the ridge plots: one row per song and feature
get_ridge_data <- function(df) {
  df |>
    select(any_of("Playlist"), all_of(sum_ridge_vars)) |>
    tidyr::pivot_longer(all_of(sum_ridge_vars),
                        names_to = "Feature", values_to = "Value") |>
    filter(!is.na(Value)) |>
    # ggplot draws the first level at the bottom, so reverse the order
    mutate(Feature = factor(Feature, levels = rev(sum_ridge_vars)))
}

# Numeric matrix (songs x sum_stat_vars) for one playlist, in the same row
# order as df
get_stat_matrix <- function(df) {
  get_separate_vars(df) |>
    bind_cols(select(df, all_of(sum_ridge_vars))) |>
    select(all_of(names(sum_stat_vars))) |>
    as.matrix()
}

# Summary card -----------------------------------------------------------------

# Labels for the numeric variables in the summary card (same variables as the
# density plots and the ridge plot)
sum_stat_vars <- c(
  popularity   = "Popularity",
  duration     = "Duration",
  loudness     = "Loudness",
  tempo        = "Tempo",
  release_year = "Release Year",
  setNames(sum_ridge_vars, sum_ridge_vars)
)

# Format one value of a variable in sum_stat_vars, e.g. 4.25 minutes -> "4:15"
format_stat <- function(var, value) {
  if (is.na(value)) return("N/A")
  switch(
    var,
    popularity   = as.character(round(value)),
    duration     = {
      sec <- round(value * 60)
      sprintf("%d:%02d", as.integer(sec %/% 60), as.integer(sec %% 60))
    },
    loudness     = sprintf("%.1f dB", value),
    tempo        = sprintf("%.0f BPM", value),
    release_year = as.character(round(value)),
    sprintf("%.2f", value)                      # audio features (0 to 1)
  )
}

# Row number of the song closest to the "average" song, a made-up song with
# the median of every variable. x is a numeric matrix (songs x variables).
# Differences from the median are divided by each variable's standard
# deviation, so variables with big numbers (e.g. tempo) don't dominate and
# outliers have less effect than with 0-1 rescaling. The distance is Euclidean.
# Songs with missing values are skipped; returns NA if no song can be used.
most_typical_song <- function(x, medians) {
  spread <- apply(x, 2, sd, na.rm = TRUE)
  # A variable that is the same for every song can't tell songs apart (and
  # would mean dividing by 0)
  keep <- !is.na(spread) & spread > 0
  z <- sweep(x[, keep, drop = FALSE], 2, medians[keep], "-")
  z <- sweep(z, 2, spread[keep], "/")
  distance <- sqrt(rowSums(z^2))
  distance[!complete.cases(x)] <- NA
  if (all(is.na(distance))) return(NA_integer_)
  unname(which.min(distance))
}

# Grid of labelled values, one for each variable in sum_stat_vars
stat_grid <- function(values) {
  div(
    class = "row row-cols-2 row-cols-md-4 g-3 text-center",
    lapply(names(sum_stat_vars), function(var) {
      playlist_stat(sum_stat_vars[[var]], format_stat(var, values[[var]]))
    })
  )
}
