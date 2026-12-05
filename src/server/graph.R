# server for graph panel

# Keep the playlist choices in sync with playlists() (e.g. after an upload),
# keeping the current selection if it still exists
observe({
  choices <- names(playlists())
  selected <- intersect(isolate(input$graph_selected_playlists), choices)
  if (length(selected) == 0) selected <- choices[1]
  updateSelectInput(session, "graph_selected_playlists",
                    choices = choices, selected = selected)
})

# Selected playlists stacked into one data frame, with a Playlist column.
# Songs missing any feature are dropped, since they can't be compared.
graph_data <- reactive({
  req(input$graph_selected_playlists)
  playlists()[input$graph_selected_playlists] |>
    bind_rows(.id = "Playlist") |>
    filter(if_all(all_of(graph_features), ~ !is.na(.x)))
})

# Song x song similarity (only recomputed when the selected songs change)
similarity <- reactive({
  similarity_matrix(feature_matrix(graph_data()))
})

# Keep each song's input$node_connections most similar songs
adj_mat <- reactive({
  req(input$node_connections)
  keep_top_n(similarity(), input$node_connections)
})

output$graph <- renderVisNetwork({
  df <- graph_data()
  validate(need(nrow(df) > 1, "Need at least two songs to draw a graph."))

  nodes <- data.frame(
    id    = seq_len(nrow(df)),
    label = df$`Track Name`,
    group = df$Playlist,                     # color nodes by playlist
    title = paste0(                          # tooltip on hover
      "<b>", htmlEscape(df$`Track Name`), "</b><br>",
      htmlEscape(df$`Artist Name(s)`), "<br>",
      "<i>", htmlEscape(ifelse(is.na(df$Genres), "", df$Genres)), "</i>"
    ),
    # Comma-separated genres, used by the genre highlight (selectedBy below)
    genre = vapply(split_genres(df$Genres), paste, "", collapse = ",")
  )
  edges <- adjacency_to_edges(adj_mat())

  # Keep the chosen genre highlighted when the graph is redrawn (e.g. slider)
  genre <- isolate(input$graph_genre)
  genre_values <- names(genre_counts(df$Genres))
  selected_by <- list(variable = "genre", multiple = TRUE, values = genre_values,
                      hideColor = graph_hide_color)
  if (isTruthy(genre) && genre %in% genre_values) selected_by$selected <- genre

  # One color per playlist. highlight/hover are set too, so a clicked or
  # hovered song keeps its playlist's color instead of turning blue.
  colors <- graph_playlist_colors(unique(df$Playlist))
  net <- visNetwork(nodes, edges)
  for (p in names(colors)) {
    col <- colors[[p]]
    net <- visGroups(net, groupname = p,
                     color = list(background = col, border = col,
                                  highlight = list(background = col, border = col),
                                  hover = list(background = col, border = col)))
  }

  net |>
    visNodes(shape = "dot", size = 6, font = list(size = 0)) |>  # labels hidden; see tooltip
    # Edge width scales with similarity (edges$value); default range 1-15 is
    # far too thick for this many edges
    visEdges(smooth = FALSE, color = list(opacity = 0.4),
             scaling = list(min = 0.2, max = 1)) |>
    visOptions(
      highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE,
                              hideColor = graph_hide_color),
      # Built-in "select by genre": greys out songs not in the chosen genre.
      # Its own dropdown is hidden with CSS (src/ui/graph.R); the sidebar's
      # "Highlight a genre" box controls it instead.
      selectedBy = selected_by
    ) |>
    visInteraction(hover = TRUE, tooltipDelay = 100,
                   tooltipStyle = graph_tooltip_style) |>
    # Layout computed in R by igraph (physics is turned off by visIgraphLayout).
    # The default, layout_nicely, uses DrL for graphs with > 1000 nodes, which
    # packs nodes into tight clumps; Fruchterman-Reingold spreads them evenly.
    # layout_with_kk spreads them even more but takes ~3s for Omega.
    visIgraphLayout(layout = "layout_with_fr", randomSeed = 1) |>
    # visIgraphLayout turns physics off for every node. Turn it back on per
    # node, and let the global setting (the Physics switch) decide whether the
    # simulation runs, including when the graph is redrawn (e.g. slider).
    visNodes(physics = TRUE) |>
    visPhysics(enabled = isTRUE(isolate(input$graph_physics)),
               stabilization = FALSE)
})

# Physics switch: change the graph in place instead of redrawing it.
# stabilization = FALSE so songs start moving from where they are now.
observeEvent(input$graph_physics, ignoreInit = TRUE, {
  visNetworkProxy("graph") |>
    visPhysics(enabled = input$graph_physics, stabilization = FALSE)
})

# Legend in the top right of the graph (styled in src/ui/graph.R). Only shown
# with two or more playlists; with one, every song is the same color.
output$graph_legend <- renderUI({
  playlists <- unique(graph_data()$Playlist)
  if (length(playlists) < 2) return(NULL)
  colors <- graph_playlist_colors(playlists)
  div(class = "graph-legend",
      lapply(names(colors), function(p) {
        div(class = "graph-legend-item",
            span(class = "graph-legend-dot",
                 style = paste0("background:", colors[[p]], ";")),
            p)
      }))
})
# The output's own element takes no space (Shiny styles it display: contents),
# and Shiny skips outputs that look hidden, so it would never fill in
outputOptions(output, "graph_legend", suspendWhenHidden = FALSE)

# Song search ------------------------------------------------------------------

# Fill the search box with the songs in the graph. Values are node ids (row
# numbers of graph_data()); labels include artist and playlist so songs with
# the same title can be told apart. server = TRUE sends matches as the user
# types instead of all songs at once. Clears the search when the songs change,
# since node ids then point to different songs.
observe({
  df <- graph_data()
  choices <- setNames(
    seq_len(nrow(df)),
    paste0(df$`Track Name`, " — ", df$`Artist Name(s)`, " (", df$Playlist, ")")
  )
  updateSelectizeInput(session, "graph_search",
                       choices = choices, selected = character(0), server = TRUE)
})

# Zoom to the chosen song and highlight it and its neighbors.
# clickEvent = TRUE makes it act like a click, so highlightNearest applies.
observeEvent(input$graph_search, {
  req(input$graph_search != "")
  id <- as.integer(input$graph_search)
  visNetworkProxy("graph") |>
    visSelectNodes(id = id, clickEvent = TRUE) |>
    visFocus(id = id, scale = 1.5)
})

# Genre highlight --------------------------------------------------------------

# Fill the genre box with the genres in the graph, most common first, with
# song counts. Clears the choice when the songs change.
observe({
  counts <- genre_counts(graph_data()$Genres)
  choices <- setNames(names(counts), paste0(names(counts), " (", counts, ")"))
  updateSelectizeInput(session, "graph_genre",
                       choices = choices, selected = character(0), server = TRUE)
})

# Highlight the chosen genre's songs (or clear the highlight when emptied) by
# setting the graph's hidden "select by genre" list
observeEvent(input$graph_genre, ignoreNULL = FALSE, ignoreInit = TRUE, {
  genre <- if (isTruthy(input$graph_genre)) input$graph_genre else ""
  # input$graph_selectedBy is the genre the graph is currently showing. If it
  # already matches (e.g. the box was just cleared because a song was clicked),
  # do nothing: re-sending "" would also wipe the clicked song's highlight.
  if (identical(genre, input$graph_selectedBy %||% "")) return()
  visNetworkProxy("graph") |>
    visOptions(selectedBy = list(variable = "genre", multiple = TRUE,
                                 hideColor = graph_hide_color,
                                 values = names(genre_counts(graph_data()$Genres)),
                                 selected = genre))
})

# Clicking a song in the graph (or using the song search) clears visNetwork's
# genre highlight; clear the sidebar box too so it matches what's shown
observeEvent(input$graph_selectedBy, {
  if (identical(input$graph_selectedBy, "") && isTruthy(input$graph_genre)) {
    updateSelectizeInput(session, "graph_genre", selected = character(0))
  }
})
