# global code for the summary tab

# Variables shown as density plots (column in get_separate_vars() = plot title,
# which is only shown if it isn't the same as the tab label).
# To add a plot to the Summary and Compare tabs, add it here, in sum_stat_vars
# (for its tab label), and in get_separate_vars(). Output ids are
# "sum_density_<name>" and "cmp_density_<name>".
sum_density_vars <- c(
  popularity   = "Popularity",
  duration     = "Duration (minutes)",
  loudness     = "Loudness (dB)",
  tempo        = "Tempo (BPM)",
  release_year = "Release Year"
)

# Variables shown as bar plots (column in get_bar_vars() = tab label). Output ids
# are "sum_bar_<name>" and "cmp_bar_<name>".
sum_bar_vars <- c(
  key      = "Key",
  mode     = "Mode",
  explicit = "Explicit"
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
      key      = factor(Key, levels = 0:11, labels = key_names),
      mode     = factor(Mode, levels = c(0, 1), labels = c("Minor", "Major")),
      # Explicit is TRUE/FALSE; "No"/"Yes" matches the Explore tab
      explicit = factor(Explicit, levels = c(FALSE, TRUE), labels = c("No", "Yes"))
    )
}

# Categories that are counted but not drawn in the bar plots, because they are
# just 100% minus the other bar (e.g. the share of songs that aren't explicit)
sum_bar_hidden <- list(
  explicit = "No"
)

# Proportion of each playlist's songs in each category of var (a column in
# get_bar_vars()), for the bar plots. Works with or without a Playlist column.
# Songs with a missing value aren't counted, so the proportions for each
# playlist add up to 1. Categories with no songs are kept, as 0, so they still
# get a "0%" label. Categories in sum_bar_hidden are removed afterwards, unless
# hide is FALSE (the Summary tab's donut plots show every category).
get_proportions <- function(df, var, hide = TRUE) {
  hidden <- if (hide) sum_bar_hidden[[var]]
  df |>
    filter(!is.na(.data[[var]])) |>
    count(across(any_of("Playlist")), Category = .data[[var]],
          name = "Count", .drop = FALSE) |>
    group_by(across(any_of("Playlist"))) |>
    filter(sum(Count) > 0) |>      # no known values (would mean dividing by 0)
    mutate(Proportion = Count / sum(Count)) |>
    ungroup() |>
    filter(!Category %in% hidden) |>
    # Remove the level too, so scale_x_discrete(drop = FALSE) doesn't show it
    mutate(Category = factor(Category,
                             levels = setdiff(levels(Category), hidden)))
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

# Top artists, genres, and record labels ---------------------------------------

# Ways to rank the top artists, genres, and record labels (name used in the output id = label on
# the card's tab). Output ids are e.g. "sum_top_artists_tracks".
sum_top_measures <- c(
  tracks  = "Tracks",
  minutes = "Minutes"
)

# Top n values of a column, ranked by number of tracks or by total minutes of
# music. sep splits columns with several values per track (e.g. artists); every
# value gets the whole track, so a song by two artists counts for both of them.
top_values <- function(df, col, sep = NULL, measure = "tracks", n = 10) {
  values <- df[[col]]
  parts <- if (is.null(sep)) as.list(values) else strsplit(values, sep, fixed = TRUE)
  minutes <- df$`Duration (ms)` / 60000

  tibble(
    Name    = trimws(unlist(parts)),
    # Repeat each track's minutes once for each of its values
    Minutes = rep(minutes, lengths(parts))
  ) |>
    filter(!is.na(Name), Name != "") |>
    group_by(Name) |>
    summarise(Value = if (measure == "minutes") sum(Minutes, na.rm = TRUE) else n()) |>
    slice_max(Value, n = n, with_ties = FALSE)
}

# Horizontal bar plot of top_values(), with the value next to each bar. Add
# + transparent_bg where it is used: app.R defines it after this file is read.
top_bar_plot <- function(data, measure = "tracks") {
  data |>
    ggplot(aes(x = reorder(Name, Value), y = Value)) +
    geom_col(fill = "#18BC9C") +
    # Value next to each bar (size.unit = "pt" matches axis.text below);
    # minutes are rounded to whole minutes
    geom_text(aes(label = scales::comma(round(Value))),
              hjust = -0.2, size = 16, size.unit = "pt") +
    # Extra space past the longest bar so its label isn't cut off
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    coord_flip() +
    labs(x = NULL, y = sum_top_measures[[measure]]) +
    theme(
      axis.text = element_text(size = 16),
      axis.title.x = element_text(size = 16),
      axis.line.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
}

# Plot cards -------------------------------------------------------------------

# Card with one tab for each variable in vars (name used in the output id = label
# on the tab). Each tab has a plotOutput() with the id "<prefix>_<name>", e.g.
# "sum_density_tempo". Used by both the Summary and Compare tabs, and looks like
# the cards on the Statistics tab.
plot_card <- function(prefix, vars, height = "300px") {
  panels <- lapply(names(vars), function(var) {
    nav_panel(
      title = vars[[var]],
      plotOutput(paste0(prefix, "_", var), height = height)
    )
  })

  # !!! passes each panel in the list as a separate argument
  navset_card_underline(!!!panels)
}

# By default Shiny only draws a plot once its tab is opened, so a tab shows an
# empty card for about a second, and longer when switching through tabs quickly.
# These two functions let the server draw every tab's plot ahead of time.
#
# Size of the plot for var in a plot_card() (pass as renderPlot()'s width and
# height). Shiny only measures plots that are on the screen, so a tab that has
# never been opened has no size and its plot couldn't be drawn. Every tab in a
# card is the same size, so it uses the size of another tab instead.
#
# Also returns wait(), to call first thing in the renderPlot(). Shiny sends all
# the plots drawn in one round together, so the plots on the screen would wait
# for every hidden tab to be drawn too. wait() puts a hidden tab's plot off to
# the next round, so the ones on the screen are sent first.
tab_plot_size <- function(session, prefix, vars, var) {
  own_id <- paste0("output_", prefix, "_", var)
  waited <- FALSE
  wait <- function() {
    # isolate(): showing or hiding the tab shouldn't redraw the plot
    hidden <- isolate(session$clientData[[paste0(own_id, "_hidden")]])
    if (isTRUE(hidden) && !waited) {
      waited <<- TRUE
      invalidateLater(0)                # run this plot again next round
      req(FALSE, cancelOutput = TRUE)   # and keep the old plot until then
    }
    waited <<- FALSE
  }

  # The plot's own size first. The other tabs are only checked (and only
  # redraw this plot when they change size) if it doesn't have one yet.
  ids <- paste0("output_", prefix, "_", c(var, setdiff(vars, var)))
  measured <- function(dim) {
    function() {
      for (id in ids) {
        size <- session$clientData[[paste0(id, "_", dim)]]
        if (!is.null(size)) return(size)
      }
      req(FALSE)   # no tab measured yet (the page isn't open): wait
    }
  }
  list(width = measured("width"), height = measured("height"), wait = wait)
}

# Keep drawing the plots of a plot_card() while their tabs are hidden
draw_hidden_tabs <- function(output, prefix, vars) {
  for (var in vars) {
    outputOptions(output, paste0(prefix, "_", var), suspendWhenHidden = FALSE)
  }
}

# Title for a density plot, e.g. "Tempo (BPM)". NULL (no title) if it would just
# repeat the label on the plot's tab, e.g. "Popularity".
density_title <- function(var) {
  title <- sum_density_vars[[var]]
  if (title == sum_stat_vars[[var]]) NULL else title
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
