# Home tab helpers --------------------------------------------------------------
# Functions for reading playlists and building the playlist cards on the Home
# tab. Sourced at the top level of app.R so they are available everywhere.

# Columns every playlist CSV must have (Exportify export format)
playlist_required_cols <- c(
  "Track Name", "Album Name", "Artist Name(s)", "Duration (ms)",
  "Popularity", "Explicit", "Genres"
)

# Read a playlist CSV and check that it has the expected columns.
# Stops with an informative error if it does not.
read_playlist <- function(path) {
  # Text columns are always read as text so playlists can be combined with
  # bind_rows(): otherwise readr guesses per file (e.g. "Release Date" is a
  # date in one file but text in another where some dates are just a year)
  text_cols <- c("Track URI", "ISRC", "Track Name", "Album Name",
                 "Artist Name(s)", "Release Date", "Added By", "Added At",
                 "Genres", "Record Label")
  col_types <- do.call(readr::cols,
                       setNames(rep(list(readr::col_character()), length(text_cols)),
                                text_cols))
  df <- readr::read_csv(path, col_types = col_types)
  missing_cols <- setdiff(playlist_required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop("Missing column(s): ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  df
}

# Turn a file name like "Today's_Top_Hits.csv" into "Today's Top Hits"
playlist_name_from_file <- function(file_name) {
  gsub("_", " ", tools::file_path_sans_ext(file_name))
}

# Make `name` unique among `existing` names by appending (2), (3), ...
unique_playlist_name <- function(name, existing) {
  if (!name %in% existing) return(name)
  i <- 2
  while (paste0(name, " (", i, ")") %in% existing) i <- i + 1
  paste0(name, " (", i, ")")
}

# Format a duration in milliseconds as "3 hr 12 min" or "42 min"
format_duration <- function(ms) {
  total_min <- round(sum(ms, na.rm = TRUE) / 60000)
  hrs <- total_min %/% 60
  mins <- total_min %% 60
  if (hrs > 0) paste0(hrs, " hr ", mins, " min") else paste0(mins, " min")
}

# Basic summary statistics for a playlist data frame
playlist_summary <- function(df) {
  artists <- trimws(unlist(strsplit(df$`Artist Name(s)`, ";", fixed = TRUE)))
  list(
    tracks   = nrow(df),
    artists  = length(unique(artists[!is.na(artists) & artists != ""])),
    duration = format_duration(df$`Duration (ms)`)
  )
}

# One labelled statistic inside a playlist card
playlist_stat <- function(label, value) {
  div(
    class = "col",
    div(class = "small text-muted", label),
    div(class = "fs-5 fw-semibold", value)
  )
}

# Card showing a playlist's basic properties
playlist_card <- function(name, df) {
  s <- playlist_summary(df)
  card(
    card_header(class = "fw-bold", name),
    card_body(
      div(
        class = "row row-cols-3 g-2 text-center",
        playlist_stat("Tracks", s$tracks),
        playlist_stat("Artists", s$artists),
        playlist_stat("Length", s$duration)
      )
    )
  )
}

# Last card on the Home tab: upload new playlists
upload_card <- function() {
  card(
    class = "border-primary border-2",
    style = "border-style: dashed !important;",
    card_header(class = "fw-bold", "Add a playlist"),
    card_body(
      p(class = "small text-muted",
        "Upload one or more playlist CSV files exported with ",
        a("Exportify", href = "https://exportify.net", target = "_blank"),
        ". They will show up here and in the other tabs."),
      fileInput(
        "playlist_upload", label = NULL,
        multiple = TRUE, accept = ".csv",
        buttonLabel = "Browse...", placeholder = "No file selected"
      )
    )
  )
}
