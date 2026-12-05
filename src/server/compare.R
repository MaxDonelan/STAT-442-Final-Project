# server code for the compare tab

# Keep the playlist choices in sync with playlists() (e.g. after an upload),
# keeping the current selections if they still exist
observe({
  choices <- names(playlists())

  selected_1 <- intersect(isolate(input$cmp_playlist_1), choices)
  if (length(selected_1) == 0) selected_1 <- choices[1]

  # If playlist 2 would be the same as playlist 1, use another playlist. If
  # there isn't one, they stay the same and the ui shows a message.
  others <- setdiff(choices, selected_1)
  selected_2 <- intersect(isolate(input$cmp_playlist_2), others)
  if (length(selected_2) == 0) {
    selected_2 <- if (length(others) > 0) others[1] else selected_1
  }

  updateSelectInput(session, "cmp_playlist_1",
                    choices = choices, selected = selected_1)
  updateSelectInput(session, "cmp_playlist_2",
                    choices = choices, selected = selected_2)
})


# reactives --------------------------------------------------------------------
# The get_...() functions used in this tab are in src/global/summary.R and
# src/global/compare.R


# Names of the two playlists. Everything below waits until they are different.
cmp_names <- reactive({
  req(input$cmp_playlist_1, input$cmp_playlist_2,
      input$cmp_playlist_1 != input$cmp_playlist_2)
  c(input$cmp_playlist_1, input$cmp_playlist_2)
})


# Both playlists stacked into one data frame, with a Playlist column. The order
# of the factor levels decides the colors and the order in the legends.
cmp_data <- reactive({
  playlists()[cmp_names()] |>
    bind_rows(.id = "Playlist") |>
    mutate(Playlist = factor(Playlist, levels = cmp_names()))
})


# Median of each variable in sum_stat_vars: a list with one vector per playlist
cmp_medians <- reactive({
  lapply(playlists()[cmp_names()], function(df) {
    apply(get_stat_matrix(df), 2, median, na.rm = TRUE)
  })
})


cmp_separate_vars <- reactive(get_separate_vars(cmp_data()))

cmp_bar_data <- reactive(get_bar_vars(cmp_data()))

cmp_ridge_data <- reactive(get_ridge_data(cmp_data()))


# renders ----------------------------------------------------------------------


output$cmp_card <- renderUI({
  summaries <- lapply(playlists()[cmp_names()], playlist_summary)

  card(
    card_header(class = "fw-bold", "Summary Statistics"),
    card_body(
      compare_table(cmp_names(), summaries, cmp_medians())
    )
  )
})


# One density plot per variable in sum_density_vars. local() gives each plot its
# own copy of var (see src/server/summary.R).
for (var in names(sum_density_vars)) {
  local({
    plot_var <- var
    size <- tab_plot_size(session, "cmp_density", names(sum_density_vars), plot_var)
    output[[paste0("cmp_density_", plot_var)]] <- renderPlot({
      size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      cmp_separate_vars() |>
        filter(!is.na(.data[[plot_var]])) |>
        # Each playlist gets its own curve with an area of about 1, so playlist
        # size doesn't matter
        ggplot(aes(x = .data[[plot_var]], fill = Playlist, color = Playlist)) +
        geom_density(alpha = 0.4, linewidth = 1) +
        cmp_color_scale() +
        scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
        labs(x = NULL, y = "",
             title = density_title(plot_var)) +
        transparent_bg +
        theme(
          axis.text = element_text(size = 16),
          axis.title = element_text(size = 16),
          legend.text = element_text(size = 14),
          legend.position = "top"
        )
    }, bg = "transparent", width = size$width, height = size$height)
  })
}
draw_hidden_tabs(output, "cmp_density", names(sum_density_vars))


# One bar plot per variable in sum_bar_vars (local() is needed here too)
for (var in names(sum_bar_vars)) {
  local({
    plot_var <- var
    size <- tab_plot_size(session, "cmp_bar", names(sum_bar_vars), plot_var)
    output[[paste0("cmp_bar_", plot_var)]] <- renderPlot({
      size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      cmp_bar_data() |>
        get_proportions(plot_var) |>
        ggplot(aes(x = Category, y = Proportion, group = Playlist)) +
        geom_col(aes(fill = Playlist, color = Playlist),
                 position = position_dodge(width = 0.85), width = 0.75,
                 alpha = 0.5, linewidth = 1) +
        # Percentage above each bar. The text is smaller than on the Summary tab
        # so the labels for all 24 key bars fit.
        geom_text(aes(label = scales::percent(Proportion, accuracy = 1)),
                  position = position_dodge(width = 0.85),
                  vjust = -0.6, size = 12, size.unit = "pt") +
        cmp_color_scale() +
        # Keep categories with no songs, so all 12 keys are always shown
        scale_x_discrete(drop = FALSE) +
        # Extra space above the tallest bar so its label isn't cut off
        scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
        labs(x = NULL, y = "") +
        transparent_bg +
        theme(
          axis.text = element_text(size = 16),
          axis.title = element_text(size = 16),
          axis.line.y = element_blank(),
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank(),
          legend.text = element_text(size = 14),
          legend.position = "top"
        )
    }, bg = "transparent", width = size$width, height = size$height)
  })
}
draw_hidden_tabs(output, "cmp_bar", names(sum_bar_vars))


output$cmp_ridge <- renderPlot({
  cmp_ridge_data() |>
    # One curve for each feature and playlist. scale_by_row() gives both curves
    # in a row the same scale; ndensity (used on the Summary tab) would give
    # every curve the same height.
    ggplot(aes(x = Value, y = Feature,
               height = after_stat(scale_by_row(density, y)),
               fill = Playlist, color = Playlist,
               group = interaction(Feature, Playlist))) +
    # from/to stop the curves at 0 and 1, the limits of these variables
    geom_density_ridges(alpha = 0.4, linewidth = 1, scale = 0.9,
                        from = 0, to = 1) +
    cmp_color_scale() +
    # Extra space at the top so the highest ridge isn't cut off
    scale_y_discrete(expand = expansion(add = c(0.2, 1))) +
    labs(x = NULL, y = NULL) +
    transparent_bg +
    theme(
      axis.text = element_text(size = 16),
      legend.text = element_text(size = 14),
      legend.position = "top"
    )
}, bg = "transparent")
