# server code for the statistics tab

# Keep the playlist choices in sync with playlists() (e.g. after an upload),
# keeping the current selections if they still exist. Works the same way as in
# src/server/compare.R.
observe({
  choices <- names(playlists())

  selected_1 <- intersect(isolate(input$stat_playlist_1), choices)
  if (length(selected_1) == 0) selected_1 <- choices[1]

  # If playlist 2 would be the same as playlist 1, use another playlist. If
  # there isn't one, they stay the same and the ui shows a message.
  others <- setdiff(choices, selected_1)
  selected_2 <- intersect(isolate(input$stat_playlist_2), others)
  if (length(selected_2) == 0) {
    selected_2 <- if (length(others) > 0) others[1] else selected_1
  }

  updateSelectInput(session, "stat_playlist_1",
                    choices = choices, selected = selected_1)
  updateSelectInput(session, "stat_playlist_2",
                    choices = choices, selected = selected_2)
})


# reactives --------------------------------------------------------------------
# The get_...() functions used in this tab are in src/global/summary.R


# Names of the two playlists. Everything below waits until they are different.
stat_names <- reactive({
  req(input$stat_playlist_1, input$stat_playlist_2,
      input$stat_playlist_1 != input$stat_playlist_2)
  c(input$stat_playlist_1, input$stat_playlist_2)
})


# Both playlists stacked into one data frame, with a Playlist column. Playlist 1
# is always the first factor level, so the tests compare playlist 1 to
# playlist 2 in that order.
stat_data <- reactive({
  playlists()[stat_names()] |>
    bind_rows(.id = "Playlist") |>
    mutate(Playlist = factor(Playlist, levels = stat_names()))
})


# Data for each card: one row per song, with a Playlist column and one column
# for each variable. The column names match the names in the variable lists in
# src/global/statistics.R. Missing values are kept, so remove them separately
# for each test.
stat_numeric_data <- reactive(get_separate_vars(stat_data()))

stat_category_data <- reactive(get_bar_vars(stat_data()))

# get_ridge_data() isn't used here because it puts all of the features in one
# column, and the tests need a column for each feature
stat_feature_data <- reactive({
  stat_data() |>
    select(Playlist, all_of(names(stat_feature_vars)))
})


# Results of all 14 tests: a list with one item per variable, named like the
# variable lists. They are all in one reactive because the Holm adjustment needs
# every p-value. simplify = FALSE makes sapply() return a list, which keeps the
# variable names.
stat_results <- reactive({
  c(
    sapply(names(stat_numeric_vars), function(var) {
      run_wilcoxon(stat_numeric_data(), var)
    }, simplify = FALSE),
    sapply(names(stat_category_vars), function(var) {
      run_chisq(stat_category_data(), var)
    }, simplify = FALSE),
    sapply(names(stat_feature_vars), function(var) {
      run_wilcoxon(stat_feature_data(), var)
    }, simplify = FALSE)
  ) |>
    add_adjusted_p()
})


# renders ----------------------------------------------------------------------


# Tiles at the top of the page that light up for the significant variables
output$stat_tiles <- renderUI({
  variable_tiles(stat_results(), stat_names())
})


# Each test goes in output$stat_test_<name>, where <name> is a name in one of
# the variable lists in src/global/statistics.R


# One Wilcoxon-Mann-Whitney test per numeric variable and audio feature. local()
# gives each test its own copy of var (see src/server/summary.R).
for (var in c(names(stat_numeric_vars), names(stat_feature_vars))) {
  local({
    test_var <- var
    output[[paste0("stat_test_", test_var)]] <- renderUI({
      wilcoxon_results(stat_results()[[test_var]], test_var, stat_names())
    })
  })
}


# One chi-square test per variable in stat_category_vars (local() is needed
# here too)
for (var in names(stat_category_vars)) {
  local({
    test_var <- var
    output[[paste0("stat_test_", test_var)]] <- renderUI({
      chisq_results(stat_results()[[test_var]],
                    stat_category_vars[[test_var]], stat_names())
    })
  })
}
