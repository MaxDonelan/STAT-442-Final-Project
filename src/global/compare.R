# global code for the compare tab
# Also uses the variable lists and data preparation functions in
# src/global/summary.R, so that file must be sourced first.

# Colors for playlist 1 and playlist 2, in that order
cmp_colors <- c("#18BC9C", "#E67E22")

# Fill and outline colors for the plots. The colors are matched to the levels of
# Playlist, so playlist 1 always gets the first color. Long names are wrapped
# so the legend fits.
cmp_color_scale <- function() {
  scale_discrete_manual(
    aesthetics = c("fill", "colour"),
    values = cmp_colors,
    name   = NULL,
    labels = scales::label_wrap(35)
  )
}

# Proportion of each playlist's songs in each category of var (a column in
# get_bar_vars()). Songs with a missing value aren't counted, so the proportions
# for each playlist add up to 1. Categories with no songs are kept, as 0.
get_proportions <- function(df, var) {
  df |>
    filter(!is.na(.data[[var]])) |>
    count(Playlist, Category = .data[[var]], name = "Count", .drop = FALSE) |>
    group_by(Playlist) |>
    filter(sum(Count) > 0) |>      # no known values (would mean dividing by 0)
    mutate(Proportion = Count / sum(Count)) |>
    ungroup()
}

# Rescale the ridge heights so the tallest curve in each row (feature) has a
# height of 1. Both playlists in a row are divided by the same number, so their
# heights can be compared. This has to be a function: inside aes(), ggplot
# changes max to ymax, which causes an error.
scale_by_row <- function(height, row) {
  height / ave(height, row, FUN = max)
}

# Comparison card --------------------------------------------------------------

# Format a difference between two values of a variable in sum_stat_vars, e.g.
# -0.5 minutes -> "-0:30". The sign is added separately because format_stat()
# doesn't work for negative durations.
format_difference <- function(var, value) {
  if (is.na(value)) return("N/A")
  text <- format_stat(var, abs(value))
  if (text == format_stat(var, 0)) return(text)   # rounds to 0, so no sign
  paste0(if (value > 0) "+" else "-", text)
}

# One row of the comparison table
compare_row <- function(label, value_1, value_2, difference = "") {
  tags$tr(
    tags$th(scope = "row", class = "text-start fw-normal", label),
    tags$td(class = "text-end", value_1),
    tags$td(class = "text-end", value_2),
    tags$td(class = "text-end", difference)
  )
}

# Table comparing two playlists. playlist_names has their names, and summaries
# (from playlist_summary()) and medians are lists with one item per playlist.
compare_table <- function(playlist_names, summaries, medians) {
  s1 <- summaries[[1]]
  s2 <- summaries[[2]]

  div(
    class = "table-responsive",
    tags$table(
      class = "table align-middle mb-0",
      # Equal column widths, even if a playlist has a long name. On small
      # screens, the table scrolls sideways instead of getting too narrow.
      style = "table-layout: fixed; min-width: 480px;",
      tags$thead(
        tags$tr(
          tags$th(scope = "col", class = "text-start", "Statistic"),
          tags$th(scope = "col", class = "text-end text-break", playlist_names[1]),
          tags$th(scope = "col", class = "text-end text-break", playlist_names[2]),
          tags$th(scope = "col", class = "text-end", "Difference")
        )
      ),
      tags$tbody(
        # No differences here, since these depend on the size of the playlist
        compare_row("Tracks", s1$tracks, s2$tracks),
        compare_row("Artists", s1$artists, s2$artists),
        compare_row("Length", s1$duration, s2$duration),
        tags$tr(
          tags$th(colspan = 4, class = "text-start pt-4", "Median values")
        ),
        lapply(names(sum_stat_vars), function(var) {
          m1 <- medians[[1]][[var]]
          m2 <- medians[[2]][[var]]
          compare_row(sum_stat_vars[[var]],
                      format_stat(var, m1),
                      format_stat(var, m2),
                      format_difference(var, m1 - m2))
        })
      )
    )
  )
}
