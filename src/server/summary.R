# server code for summary tab

observe({
  choices <- names(playlists())
  selected <- intersect(isolate(input$sum_playlist), choices)
  if (length(selected) == 0) selected <- choices[1]
  updateSelectInput(session, "sum_playlist",
                    choices = choices, selected = selected)
})


# reactives --------------------------------------------------------------------


sum_top_artists <- reactive({
  req(input$sum_playlist)
  df <- playlists()[[input$sum_playlist]]

  # Tracks can have several artists separated by ";"
  artists <- trimws(unlist(strsplit(df$`Artist Name(s)`, ";", fixed = TRUE)))
  artists <- artists[!is.na(artists) & artists != ""]

  data.frame(Artist = artists) |>
    count(Artist, name = "Count", sort = TRUE) |>
    slice_head(n = 10)
})


sum_top_record_labels <- reactive({
  req(input$sum_playlist)
  df <- playlists()[[input$sum_playlist]]
  
  record <- df$`Record Label`
  record <- record[!is.na(record) & record != ""]
  
  data.frame(Record = record) |>
    count(Record, name = "Count", sort = TRUE) |>
    slice_head(n = 10)
})


sum_top_genres <- reactive({
  req(input$sum_playlist)
  df <- playlists()[[input$sum_playlist]]
  
  # Tracks can have several genres separated by ";"
  genres <- trimws(unlist(strsplit(df$`Genres`, ",", fixed = TRUE)))
  genres <- genres[!is.na(genres) & genres != ""]
  
  data.frame(Genre = genres) |>
    count(Genre, name = "Count", sort = TRUE) |>
    slice_head(n = 10)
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


output$sum_top_artists <- renderPlot({
  sum_top_artists() |>
    ggplot(aes(x = reorder(Artist, Count), y = Count)) +
    geom_col(fill = "#18BC9C") +
    # Count next to each bar (size.unit = "pt" matches axis.text below)
    geom_text(aes(label = Count), hjust = -0.2, size = 16, size.unit = "pt") +
    # Extra space past the longest bar so its label isn't cut off
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    coord_flip() +
    labs(x = NULL, y = "Tracks") +
    transparent_bg + 
    theme(
      axis.text = element_text(size = 16),
      axis.title.x = element_text(size = 16),
      axis.line.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
}, bg = "transparent")


output$sum_top_record_labels <- renderPlot({
  sum_top_record_labels() |>
    ggplot(aes(x = reorder(Record, Count), y = Count)) +
    geom_col(fill = "#18BC9C") +
    # Count next to each bar (size.unit = "pt" matches axis.text below)
    geom_text(aes(label = Count), hjust = -0.2, size = 16, size.unit = "pt") +
    # Extra space past the longest bar so its label isn't cut off
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    coord_flip() +
    labs(x = NULL, y = "Tracks") +
    transparent_bg + 
    theme(
      axis.text = element_text(size = 16),
      axis.title.x = element_text(size = 16),
      axis.line.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
}, bg = "transparent")


output$sum_top_genres <- renderPlot({
  sum_top_genres() |>
    ggplot(aes(x = reorder(Genre, Count), y = Count)) +
    geom_col(fill = "#18BC9C") +
    # Count next to each bar (size.unit = "pt" matches axis.text below)
    geom_text(aes(label = Count), hjust = -0.2, size = 16, size.unit = "pt") +
    # Extra space past the longest bar so its label isn't cut off
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    coord_flip() +
    labs(x = NULL, y = "Tracks") +
    transparent_bg + 
    theme(
      axis.text = element_text(size = 16),
      axis.title.x = element_text(size = 16),
      axis.line.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
}, bg = "transparent")


# One density plot per variable in sum_density_vars. renderPlot() runs after the
# loop has finished, so local() gives each plot its own copy of var; without it,
# every plot would show the last variable.
for (var in names(sum_density_vars)) {
  local({
    plot_var <- var
    output[[paste0("sum_density_", plot_var)]] <- renderPlot({
      sum_separate_vars() |>
        filter(!is.na(.data[[plot_var]])) |>
        ggplot(aes(x = .data[[plot_var]])) +
        geom_density(fill = "#18BC9C", color = "#18BC9C", alpha = 0.5, linewidth = 1) +
        scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
        labs(x = NULL, y = "Density",
             title = sum_density_vars[[plot_var]]) +
        transparent_bg +
        theme(
          axis.text = element_text(size = 16),
          axis.title = element_text(size = 16)
        )
    }, bg = "transparent")
  })
}


# One bar plot per variable in sum_bar_vars (local() is needed here too)
for (var in names(sum_bar_vars)) {
  local({
    plot_var <- var
    output[[paste0("sum_bar_", plot_var)]] <- renderPlot({
      sum_bar_data() |>
        filter(!is.na(.data[[plot_var]])) |>
        ggplot(aes(x = .data[[plot_var]])) +
        # geom_bar() counts the songs in each category
        geom_bar(fill = "#18BC9C", color = "#18BC9C", alpha = 0.5, linewidth = 1) +
        # Count above each bar (size.unit = "pt" matches axis.text below)
        geom_text(aes(label = after_stat(count)), stat = "count",
                  vjust = -0.5, size = 16, size.unit = "pt") +
        # Keep categories with no songs, so all 12 keys are always shown
        scale_x_discrete(drop = FALSE) +
        # Extra space above the tallest bar so its label isn't cut off
        scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
        labs(x = NULL, y = "Tracks",
             title = sum_bar_vars[[plot_var]]) +
        transparent_bg +
        theme(
          axis.text = element_text(size = 16),
          axis.title = element_text(size = 16),
          axis.line.y = element_blank(),
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank()
        )
    }, bg = "transparent")
  })
}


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
    labs(x = NULL, y = NULL, title = "Audio Features") +
    transparent_bg +
    theme(
      axis.text = element_text(size = 16)
    )
}, bg = "transparent")


