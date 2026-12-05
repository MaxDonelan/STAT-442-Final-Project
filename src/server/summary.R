# server code for summary tab

observe({
  choices <- names(playlists())
  selected <- intersect(isolate(input$sum_playlist), choices)
  if (length(selected) == 0) selected <- choices[1]
  updateSelectInput(session, "sum_playlist",
                    choices = choices, selected = selected)
})


# reactives --------------------------------------------------------------------


# The playlist chosen in the sidebar
sum_df <- reactive({
  req(input$sum_playlist)
  playlists()[[input$sum_playlist]]
})


# The data preparation functions below are in src/global/summary.R
sum_separate_vars <- reactive({
  req(input$sum_playlist)
  get_separate_vars(playlists()[[input$sum_playlist]])
})


sum_bar_data <- reactive({
  req(input$sum_playlist)
  get_bar_vars(playlists()[[input$sum_playlist]])
})


sum_ridge_data <- reactive({
  req(input$sum_playlist)
  get_ridge_data(playlists()[[input$sum_playlist]])
})


# Median of each variable in sum_stat_vars, and the song closest to them
sum_typical <- reactive({
  req(input$sum_playlist)
  df <- playlists()[[input$sum_playlist]]

  x <- get_stat_matrix(df)
  medians <- apply(x, 2, median, na.rm = TRUE)
  row <- most_typical_song(x, medians)

  list(
    medians = medians,
    song    = if (!is.na(row)) df[row, ],       # NULL if there isn't one
    values  = if (!is.na(row)) x[row, ]
  )
})


# renders ----------------------------------------------------------------------


output$sum_card <- renderUI({
  typical <- sum_typical()
  s <- playlist_summary(playlists()[[input$sum_playlist]])

  card(
    card_header(class = "fw-bold", input$sum_playlist),
    card_body(
      div(
        class = "row row-cols-3 g-2 text-center",
        playlist_stat("Tracks", s$tracks),
        playlist_stat("Artists", s$artists),
        playlist_stat("Length", s$duration)
      ),
      hr(),
      h5("The average song (median values)"),
      stat_grid(typical$medians),
      hr(),
      h5("Most typical song"),
      if (is.null(typical$song)) {
        p(class = "text-muted", "No songs have all of the values needed.")
      } else {
        tagList(
          div(
            div(class = "fs-4 fw-bold text-success",
                typical$song$`Track Name`),
            div(gsub(";", ", ", typical$song$`Artist Name(s)`, fixed = TRUE)),
            div(class = "small text-muted", typical$song$`Album Name`)
          ),
          stat_grid(typical$values)
        )
      }
    )
  )
})


# Top artists, genres, and record labels, one plot per tab (see sum_top_measures). top_values()
# and top_bar_plot() are in src/global/summary.R. local() gives each plot its own
# copy of measure (see the density plots below).
for (measure in names(sum_top_measures)) {
  local({
    plot_measure <- measure
    # Sizes for drawing the plots while their tabs are hidden (see
    # tab_plot_size() in src/global/summary.R)
    measures <- names(sum_top_measures)
    artists_size <- tab_plot_size(session, "sum_top_artists", measures, plot_measure)
    genres_size  <- tab_plot_size(session, "sum_top_genres", measures, plot_measure)
    labels_size  <- tab_plot_size(session, "sum_top_record_labels", measures, plot_measure)

    # Tracks can have several artists separated by ";"
    output[[paste0("sum_top_artists_", plot_measure)]] <- renderPlot({
      artists_size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      top_values(sum_df(), "Artist Name(s)", ";", plot_measure) |>
        top_bar_plot(plot_measure) +
        transparent_bg
    }, bg = "transparent", width = artists_size$width, height = artists_size$height)

    # Tracks can have several genres separated by ","
    output[[paste0("sum_top_genres_", plot_measure)]] <- renderPlot({
      genres_size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      top_values(sum_df(), "Genres", ",", plot_measure) |>
        top_bar_plot(plot_measure) +
        transparent_bg
    }, bg = "transparent", width = genres_size$width, height = genres_size$height)

    # Each track has one record label, so no separator
    output[[paste0("sum_top_record_labels_", plot_measure)]] <- renderPlot({
      labels_size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      top_values(sum_df(), "Record Label", measure = plot_measure) |>
        top_bar_plot(plot_measure) +
        transparent_bg
    }, bg = "transparent", width = labels_size$width, height = labels_size$height)
  })
}
draw_hidden_tabs(output, "sum_top_artists", names(sum_top_measures))
draw_hidden_tabs(output, "sum_top_genres", names(sum_top_measures))
draw_hidden_tabs(output, "sum_top_record_labels", names(sum_top_measures))


# One density plot per variable in sum_density_vars. renderPlot() runs after the
# loop has finished, so local() gives each plot its own copy of var; without it,
# every plot would show the last variable.
for (var in names(sum_density_vars)) {
  local({
    plot_var <- var
    size <- tab_plot_size(session, "sum_density", names(sum_density_vars), plot_var)
    output[[paste0("sum_density_", plot_var)]] <- renderPlot({
      size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      sum_separate_vars() |>
        filter(!is.na(.data[[plot_var]])) |>
        ggplot(aes(x = .data[[plot_var]])) +
        geom_density(fill = "#18BC9C", color = "#18BC9C", alpha = 0.5, linewidth = 1) +
        scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
        labs(x = NULL, y = "",
             title = density_title(plot_var)) +
        transparent_bg +
        theme(
          axis.text = element_text(size = 16),
          axis.title = element_text(size = 16)
        )
    }, bg = "transparent", width = size$width, height = size$height)
  })
}
draw_hidden_tabs(output, "sum_density", names(sum_density_vars))


# One bar plot per variable in sum_bar_vars (local() is needed here too)
for (var in names(sum_bar_vars)) {
  local({
    plot_var <- var
    size <- tab_plot_size(session, "sum_bar", names(sum_bar_vars), plot_var)
    output[[paste0("sum_bar_", plot_var)]] <- renderPlot({
      size$wait()   # hidden tabs are drawn after the rest (see tab_plot_size())
      # get_proportions() is in src/global/summary.R. hide = FALSE keeps every
      # category (e.g. both Yes and No for Explicit), since a donut needs the
      # whole.
      data <- get_proportions(sum_bar_data(), plot_var, hide = FALSE)
      # Keys with no songs are left out: their labels would pile up at the
      # same spot. Variables with two categories keep an empty one, so it still
      # gets a "0%" label.
      if (nlevels(data$Category) > 2) data <- filter(data, Count > 0)

      # A donut is a stacked bar chart in polar coordinates. The ring is the
      # bar at x = 2 (from 1.5 to 2.5), the hole is everything below 1.5, and
      # the labels sit just outside the ring at x = 2.9.
      ggplot(data, aes(x = 2, y = Proportion, group = Category)) +
        # reverse = TRUE puts the first category (e.g. C) at the top, with the
        # rest going clockwise
        geom_col(width = 1, fill = "#18BC9C", color = "#18BC9C",
                 alpha = 0.5, linewidth = 1,
                 position = position_stack(reverse = TRUE)) +
        # Category and percentage, e.g. "Major\n63%", next to each slice
        geom_text(aes(x = 2.9, label = paste0(Category, "\n",
                                              scales::percent(Proportion, accuracy = 1))),
                  position = position_stack(vjust = 0.5, reverse = TRUE),
                  size = 14, size.unit = "pt", lineheight = 0.9) +
        coord_polar(theta = "y", clip = "off") +
        scale_x_continuous(limits = c(0.5, 3.2)) +
        labs(x = NULL, y = NULL) +
        transparent_bg +
        # No axes: the labels give the values. (theme_void() isn't used because
        # thematic needs the app's default theme; see app.R.)
        theme(
          axis.line = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank()
        )
    }, bg = "transparent", width = size$width, height = size$height)
  })
}
draw_hidden_tabs(output, "sum_bar", names(sum_bar_vars))


output$sum_ridge <- renderPlot({
  sum_ridge_data() |>
    # ndensity scales every ridge to the same maximum height; otherwise
    # Speechiness's tall peak flattens the others. Compare the shapes and
    # positions of the ridges, not their heights.
    ggplot(aes(x = Value, y = Feature, height = after_stat(ndensity))) +
    # from/to stop the curves at 0 and 1, the limits of these variables
    geom_density_ridges(fill = "#18BC9C", color = "#18BC9C", alpha = 0.5,
                        linewidth = 1, scale = 0.9, from = 0, to = 1) +
    # Extra space at the top so the highest ridge isn't cut off
    scale_y_discrete(expand = expansion(add = c(0.2, 1))) +
    labs(x = NULL, y = NULL) +
    transparent_bg +
    theme(
      axis.text = element_text(size = 16)
    )
}, bg = "transparent")


