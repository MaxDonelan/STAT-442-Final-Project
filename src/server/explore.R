# server for the explore tab

# Keep the playlist choices in sync with playlists() (e.g. after an upload),
# keeping the current selection if it still exists
observe({
  choices <- names(playlists())
  selected <- intersect(isolate(input$explore_playlist), choices)
  if (length(selected) == 0) selected <- choices[1]
  updateSelectInput(session, "explore_playlist",
                    choices = choices, selected = selected)
})

# Data -------------------------------------------------------------------------

# Selected playlist with the columns shown in the table
explore_data <- reactive({
  req(input$explore_playlist)
  explore_table_data(playlists()[[input$explore_playlist]])
})

# Search text. debounce() waits until the user stops typing for 300 ms, so the
# table isn't updated after every letter.
explore_search <- reactive({
  list(
    song   = input$explore_song,
    artist = input$explore_artist,
    label  = input$explore_label,
    genre  = input$explore_genre
  )
}) |>
  debounce(300)

# Songs that match every search box
explore_filtered <- reactive({
  search <- explore_search()
  explore_data() |>
    filter(
      matches_search(Song, search$song),
      matches_search(Artist, search$artist),
      matches_search(`Record Label`, search$label),
      matches_search(Genres, search$genre)
    )
})

# Table ------------------------------------------------------------------------

# isolate() means the table is only drawn once. The observer below changes its
# rows instead, because redrawing the table would reset how the user sorted it.
output$explore_table <- renderDT({
  df <- isolate(explore_filtered())

  datatable(
    df,
    rownames = FALSE,          # the # column is used instead
    style = "bootstrap5",      # matches the app's theme, including dark mode
    class = "table table-striped table-hover nowrap",
    selection = "none",
    fillContainer = TRUE,
    # Escape HTML in every column except the links (see spotify_link())
    escape = which(names(df) != "Spotify"),
    # The header is a separate table (because of scrollX), so its column
    # widths have to be recalculated whenever the table's size changes. Without
    # this, rows that change while the tab is hidden (e.g. uploading a playlist
    # on Home) are measured at zero width and the header no longer lines up.
    # Switching back to the tab changes the size, so it fixes them.
    callback = JS("
      var container = table.table().container();
      new ResizeObserver(function() {
        if (container.offsetWidth > 0) table.columns.adjust();
      }).observe(container);
    "),
    options = list(
      dom = "tip",             # table, info, and pages (no search box)
      scrollX = TRUE,
      pageLength = 50,
      columnDefs = list(
        # Columns are counted from 0 here. The links all say "Open", so there
        # is nothing to sort by.
        list(targets = which(names(df) == "Spotify") - 1, orderable = FALSE)
      )
    )
  ) |>
    # Only changes how numbers are shown; sorting uses the full values
    formatRound(c("Duration (min)", sum_ridge_vars), digits = 2) |>
    formatRound(c("Tempo", "Loudness"), digits = 1)
})

explore_proxy <- dataTableProxy("explore_table")

# rownames has to match datatable() above
observe({
  replaceData(explore_proxy, explore_filtered(), rownames = FALSE)
})

# Sidebar ----------------------------------------------------------------------

output$explore_count <- renderText({
  paste("Showing", nrow(explore_filtered()), "of", nrow(explore_data()), "songs")
})

observeEvent(input$explore_clear, {
  for (id in c("explore_song", "explore_artist",
               "explore_label", "explore_genre")) {
    updateTextInput(session, id, value = "")
  }
})
