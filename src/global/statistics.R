# global code for the statistics tab
# Also uses the variable lists and format_stat() in src/global/summary.R, so
# that file must be sourced first.

# The three groups of variables, one card per group. Each is a named vector
# (name used in the output id = label on the tab), like sum_density_vars. The
# first group uses the labels without units, so the tabs fit on one line.
stat_numeric_vars  <- sum_stat_vars[names(sum_density_vars)]
stat_category_vars <- sum_bar_vars
stat_feature_vars  <- setNames(sum_ridge_vars, sum_ridge_vars)

# All of the variables, in the same order as the cards
stat_all_vars <- c(stat_numeric_vars, stat_category_vars, stat_feature_vars)

# A variable is significantly different if its Holm-adjusted p-value is below
# this
stat_alpha <- 0.05

# Card with one tab for each variable in vars. Each tab has a uiOutput() for
# that variable's test, with the id "stat_test_<name>", e.g. "stat_test_tempo".
stat_test_card <- function(vars) {
  panels <- lapply(names(vars), function(var) {
    nav_panel(
      title = vars[[var]],
      uiOutput(paste0("stat_test_", var))
    )
  })

  # !!! passes each panel in the list as a separate argument
  navset_card_underline(!!!panels)
}

# Wilcoxon-Mann-Whitney test ---------------------------------------------------

# Two-sided test comparing one variable between the two playlists. df has a
# Playlist column (a factor with two levels) and a column named var. Songs with
# a missing value aren't used; returns NULL if that leaves a playlist empty.
# n and medians have one value per playlist, in the order of the factor levels.
run_wilcoxon <- function(df, var) {
  values <- split(df[[var]], df$Playlist) |>
    lapply(function(x) x[!is.na(x)])
  n <- lengths(values)
  if (any(n == 0)) return(NULL)

  # exact = FALSE uses the normal approximation, which corrects for ties
  test <- wilcox.test(values[[1]], values[[2]], exact = FALSE)
  w <- unname(test$statistic)

  list(
    n       = n,
    medians = sapply(values, median),
    w       = w,
    p_value = test$p.value,   # NaN if every song has the same value
    # Probability that a random song from playlist 1 has a higher value than
    # one from playlist 2, counting ties as half. 0.5 means neither playlist
    # tends to be higher. (Dividing twice avoids n1 * n2, which can be too big
    # for an integer.)
    effect  = w / n[[1]] / n[[2]]
  )
}

# Chi-square test --------------------------------------------------------------

# Chi-square test comparing the proportions of songs in each category of var
# between the two playlists. df works the same way as in run_wilcoxon(). counts
# is a table with one row per playlist and one column per category.
run_chisq <- function(df, var) {
  counts <- table(df$Playlist, df[[var]])   # leaves out missing values
  # Categories that aren't in either playlist would mean dividing by 0
  counts <- counts[, colSums(counts) > 0, drop = FALSE]
  n <- rowSums(counts)
  if (any(n == 0)) return(NULL)

  result <- list(n = n, counts = counts,
                 chi_sq = NA_real_, p_value = NA_real_, effect = NA_real_)
  # There is nothing to test if every song is in the same category.
  # (chisq.test() would do a different test on a table with one column.)
  if (ncol(counts) < 2) return(result)

  # Some categories can have too few songs for the usual chi-square
  # approximation, so the p-value is simulated. repeatable() uses the same seed
  # every time, so the p-value for a pair of playlists doesn't change, and it
  # doesn't affect random numbers in the rest of the app. The playlists are
  # sorted by name because the simulation depends on the order of the rows;
  # otherwise, swapping the playlists would slightly change the p-value.
  test <- repeatable(chisq.test, seed = 442)(
    counts[order(rownames(counts)), ], simulate.p.value = TRUE, B = 10000
  )
  result$chi_sq  <- unname(test$statistic)
  result$p_value <- test$p.value
  # Cramér's V. Usually this divides by n * (min(rows, columns) - 1), but there
  # are always two rows (playlists), so that is just n.
  result$effect  <- sqrt(result$chi_sq / sum(counts))
  result
}

# P-value adjustment -----------------------------------------------------------

# Add a Holm-adjusted p-value (p_adjusted) to each test. results is a named list
# with the results of every test on the page. n counts all of them, even if some
# couldn't be run (NULL or a missing p-value).
add_adjusted_p <- function(results) {
  p_values <- sapply(results, function(result) {
    if (is.null(result)) NA_real_ else result$p_value
  })
  adjusted <- p.adjust(p_values, method = "holm", n = length(results))

  # Map() keeps the names of the list
  Map(function(result, p) {
    if (!is.null(result)) result$p_adjusted <- p
    result
  }, results, adjusted)
}

# Displaying the results -------------------------------------------------------

# Format a p-value, e.g. 0.0312 -> "0.031"
format_p_value <- function(p) {
  if (is.na(p)) return("N/A")
  if (p < 0.001) return("< 0.001")
  sprintf("%.3f", p)
}

# Format a test statistic or effect size, e.g. 1234.5 -> "1,234.5"
format_number <- function(x, digits) {
  if (is.na(x)) return("N/A")
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

# TRUE if a test is significant after the Holm adjustment. FALSE if it isn't, or
# if it couldn't be run (isTRUE() is FALSE for missing values).
is_significant <- function(result) {
  !is.null(result) && isTRUE(result$p_adjusted < stat_alpha)
}

# "Significant", "Not significant", or "Not tested" (if it couldn't be run)
test_status <- function(result) {
  if (is.null(result) || is.na(result$p_adjusted)) return("Not tested")
  if (is_significant(result)) "Significant" else "Not significant"
}

# Tile that lights up if the test is significant, and has a dashed border if it
# couldn't be run. ... is the contents of the tile. Used for both the tiles at
# the top of the page and the results in each tab.
test_tile <- function(result, ...) {
  status <- test_status(result)

  if (status == "Significant") {
    tile_class <- "fw-bold"
    # Dark text is easier to read on this green than white text, in both light
    # and dark mode
    tile_style <- "background-color: #18BC9C; border-color: #18BC9C !important;
                   color: #10241f; box-shadow: 0 0 10px rgba(24, 188, 156, 0.6);"
  } else {
    tile_class <- "bg-body-tertiary text-body-secondary"
    tile_style <- if (status == "Not tested") "border-style: dashed !important;"
  }

  div(
    class = paste("border rounded px-1 py-2 text-center", tile_class),
    style = tile_style,
    title = status,   # shown when hovering over the tile
    ...
  )
}

# Small tile with a variable's name and Holm-adjusted p-value
variable_tile <- function(label, result) {
  status <- test_status(result)

  p_text <- if (status == "Not tested") {
    status
  } else if (result$p_adjusted < 0.001) {
    "p < 0.001"
  } else {
    paste("p =", format_p_value(result$p_adjusted))
  }

  test_tile(
    result,
    div(style = "font-size: 0.8rem;", label),
    div(style = "font-size: 0.75rem;", p_text),
    # For screen readers, since they can't see the color
    if (status != "Not tested") span(class = "visually-hidden", status)
  )
}

# Grid with one tile for each variable, and a sentence explaining it. results is
# from add_adjusted_p().
variable_tiles <- function(results, playlist_names) {
  n_significant <- sum(sapply(results, is_significant))

  tagList(
    div(
      class = "mb-3",
      # As many equal columns as fit: 7 on most computers, fewer on phones
      style = "display: grid; gap: 0.5rem;
               grid-template-columns: repeat(auto-fill, minmax(106px, 1fr));",
      lapply(names(stat_all_vars), function(var) {
        variable_tile(stat_all_vars[[var]], results[[var]])
      })
    ),
    p(class = "small text-muted",
      paste0(
        n_significant, " of ", length(stat_all_vars), " variables light up. ",
        "For these, there is evidence that ", playlist_names[1], " and ",
        playlist_names[2], " differ in distribution (Holm-adjusted p < ",
        stat_alpha, "). Their results also light up in the tabs below. ",
        "If a variable isn't lit up, that doesn't mean its ",
        "distribution is the same in both playlists. The tiles don't show how ",
        "large the differences are, so check the effect sizes below."
      ))
  )
}

# Table with a label column followed by right-aligned columns. header is a
# vector of column names, and rows is a list with one vector per row.
results_table <- function(header, rows) {
  div(
    class = "table-responsive",
    tags$table(
      class = "table align-middle",
      tags$thead(
        tags$tr(
          tags$th(scope = "col", class = "text-start", header[1]),
          lapply(header[-1], function(name) {
            tags$th(scope = "col", class = "text-end text-break", name)
          })
        )
      ),
      tags$tbody(
        lapply(rows, function(row) {
          tags$tr(
            tags$th(scope = "row", class = "text-start fw-normal text-break",
                    row[1]),
            lapply(row[-1], function(value) tags$td(class = "text-end", value))
          )
        })
      )
    )
  )
}

# One tile with the test statistic, p-values, and effect size. It lights up if
# the Holm-adjusted p-value is significant. statistic and effect are different
# for each test, so they are named values, e.g. c("W" = "287.5").
test_stats <- function(result, statistic, effect) {
  values <- c(
    statistic,
    "Unadjusted p-value"    = format_p_value(result$p_value),
    "Holm-adjusted p-value" = format_p_value(result$p_adjusted),
    effect
  )

  div(
    class = "mb-3",   # space between the tile and the text below it
    test_tile(
      result,
      # For screen readers, since they can't see the color
      span(class = "visually-hidden", test_status(result)),
      div(
        class = "row row-cols-2 row-cols-md-4 g-2",
        lapply(names(values), function(label) {
          div(
            class = "col",
            div(class = "small", label),
            div(class = "fs-4 fw-bold", values[[label]])
          )
        })
      )
    )
  )
}

# Shown instead of the results if a test is NULL
no_results <- function() {
  p(class = "text-muted mb-0",
    "Both playlists need at least one song with a known value.")
}

# Contents of one tab for a Wilcoxon test. result is from run_wilcoxon() and
# add_adjusted_p(), var is a name in sum_stat_vars, and playlist_names has the
# names of playlists 1 and 2.
wilcoxon_results <- function(result, var, playlist_names) {
  if (is.null(result)) return(no_results())

  tagList(
    results_table(
      c("Playlist", "Songs used", "Median"),
      lapply(1:2, function(i) {
        c(playlist_names[i], result$n[[i]],
          format_stat(var, result$medians[[i]]))
      })
    ),
    test_stats(
      result,
      statistic = c("W" = format_number(result$w, 1)),
      effect = c("Effect size" = format_number(result$effect, 3))
    ),
    p(class = "small text-muted mb-0",
      paste0(
        "Effect size = the probability that a random song from ",
        playlist_names[1], " has a higher value than a random song from ",
        playlist_names[2], ", counting ties as half. A value of 0.5 means ",
        "neither playlist tends to have higher values."
      ))
  )
}

# Contents of one tab for a chi-square test. result is from run_chisq() and
# add_adjusted_p(), and label is the name of the variable, e.g. "Key".
chisq_results <- function(result, label, playlist_names) {
  if (is.null(result)) return(no_results())

  # Number and percentage of each playlist's songs, e.g. "63 (63.0%)"
  percents <- 100 * prop.table(result$counts, margin = 1)
  rows <- lapply(colnames(result$counts), function(category) {
    c(category, sprintf("%d (%.1f%%)", result$counts[, category],
                        percents[, category]))
  })

  tagList(
    results_table(
      c(label, playlist_names),
      c(rows, list(c("Songs used", result$n)))
    ),
    test_stats(
      result,
      statistic = c("Chi-square" = format_number(result$chi_sq, 2)),
      effect = c("Cramér's V" = format_number(result$effect, 3))
    ),
    p(class = "small text-muted mb-0",
      "Cramér's V is an effect size from 0 to 1. A value of 0 means both
      playlists have the same percentage of songs in every category, and 1
      means they have no categories in common.")
  )
}
