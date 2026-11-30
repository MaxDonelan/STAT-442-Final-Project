# Home tab server ---------------------------------------------------------------
# Sourced inside the server function with local = TRUE, so it can read and
# update `playlists` (a reactiveVal holding a named list of data frames).

# Add uploaded CSVs to the list of loaded playlists
observeEvent(input$playlist_upload, {
  files <- input$playlist_upload
  current <- playlists()

  for (i in seq_len(nrow(files))) {
    df <- tryCatch(
      read_playlist(files$datapath[i]),
      error = function(e) {
        showNotification(
          paste0("Could not load ", files$name[i], ": ", conditionMessage(e)),
          type = "error", duration = 8
        )
        NULL
      }
    )
    if (is.null(df)) next

    name <- unique_playlist_name(playlist_name_from_file(files$name[i]),
                                 names(current))
    current[[name]] <- df
    showNotification(paste0("Loaded ", name, " (", nrow(df), " tracks)"),
                     type = "message")
  }

  playlists(current)
})

# One card per loaded playlist, then the upload card
output$playlist_cards <- renderUI({
  pl <- playlists()
  cards <- Map(playlist_card, names(pl), pl)
  layout_column_wrap(
    width = 1,               # one card per row
    heights_equal = "row",   # each card only as tall as its content
    !!!unname(cards),
    upload_card()
  )
})
