# global code for the explore tab

# Columns in the table, in order (name shown in the table = column in the
# playlist data). explore_table_data() also adds "#" and "Spotify" in front.
explore_cols <- c(
  "Song"             = "Track Name",
  "Artist"           = "Artist Name(s)",
  "Album"            = "Album Name",
  "Genres"           = "Genres",
  "Record Label"     = "Record Label",
  "Release Date"     = "Release Date",
  "Duration (min)"   = "Duration (ms)",   # converted in explore_table_data()
  "Popularity"       = "Popularity",
  "Explicit"         = "Explicit",
  "Tempo"            = "Tempo",
  "Key"              = "Key",
  "Mode"             = "Mode",
  "Time Signature"   = "Time Signature",
  "Loudness"         = "Loudness",
  "Danceability"     = "Danceability",
  "Energy"           = "Energy",
  "Speechiness"      = "Speechiness",
  "Acousticness"     = "Acousticness",
  "Instrumentalness" = "Instrumentalness",
  "Liveness"         = "Liveness",
  "Valence"          = "Valence",
  "Added By"         = "Added By",
  "Added At"         = "Added At",
  "ISRC"             = "ISRC",
  "Track URI"        = "Track URI"
)

# Turn track URIs into links, e.g. "spotify:track:abc123" -> a link to
# https://open.spotify.com/track/abc123. Anything else (e.g. local files, which
# aren't on Spotify) gives "". The table doesn't escape the HTML in this column,
# so only letters and numbers are allowed in the id: uploaded files could
# contain anything.
spotify_link <- function(uri) {
  pattern <- "^spotify:track:([A-Za-z0-9]+)$"
  ifelse(
    grepl(pattern, uri),
    sub(pattern,
        paste0('<a href="https://open.spotify.com/track/\\1" ',
               'target="_blank" rel="noopener">Open</a>'),
        uri),
    ""
  )
}

# Prepare a playlist for the table. Every playlist gives the same columns in the
# same order, which replaceData() in src/server/explore.R needs.
explore_table_data <- function(df) {
  # Uploaded playlists may not have every column (see playlist_required_cols)
  df[setdiff(explore_cols, names(df))] <- NA

  df |>
    select(all_of(explore_cols)) |>
    mutate(
      # Kept as a number so it sorts correctly (as text, "10:05" < "3:52").
      # Release Date stays as text: some dates are only a year, and text like
      # "2003" and "2003-05-01" already sorts by date.
      `Duration (min)` = `Duration (min)` / 60000,
      Explicit = ifelse(Explicit, "Yes", "No"),
      # Codes that aren't listed (e.g. key -1, no key detected) become NA
      Key  = key_names[match(Key, 0:11)],
      Mode = c("Minor", "Major")[match(Mode, c(0, 1))]
    ) |>
    mutate(
      # Original position, so sorting by # goes back to the playlist's order
      `#` = row_number(),
      Spotify = spotify_link(`Track URI`),
      .before = 1
    )
}

# Which values of x contain the search text? Ignores upper/lower case. A blank
# search matches everything, including missing values.
matches_search <- function(x, query) {
  query <- trimws(query)
  if (query == "") return(rep(TRUE, length(x)))
  # fixed = TRUE: treat characters like $ and ( as plain text, not regex
  grepl(tolower(query), tolower(x), fixed = TRUE)
}
