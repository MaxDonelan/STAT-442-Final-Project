# global for graph panel ---------------------------------------------------------
# Helpers for turning playlists into a network of similar songs.

# Numeric song properties used to measure how similar two songs are
graph_features <- c(
  "Duration (ms)", "Popularity", "Explicit", "Danceability", "Energy",
  "Loudness", "Speechiness", "Acousticness", "Instrumentalness",
  "Liveness", "Valence", "Tempo"
)

# Feature matrix (songs x features), each column rescaled to 0-1 so that no
# single feature (e.g. duration in ms) dominates the distances
feature_matrix <- function(df) {
  df |>
    select(all_of(graph_features)) |>
    mutate(across(everything(), as.numeric)) |>   # Explicit: TRUE/FALSE -> 1/0
    mutate(across(everything(), scales::rescale)) |>
    as.matrix()
}

# Song x song similarity: 1 for identical songs, closer to 0 the farther apart
similarity_matrix <- function(features) {
  1 / (1 + as.matrix(dist(features)))
}

# Keep only the n largest values in each row of a similarity matrix;
# everything else becomes 0. Songs are never connected to themselves.
keep_top_n <- function(sim, n) {
  diag(sim) <- -Inf                         # never pick self
  n <- min(n, ncol(sim) - 1)                # can't keep more than n - 1 others
  top <- t(apply(sim, 1, order, decreasing = TRUE))[, seq_len(n), drop = FALSE]
  idx <- cbind(rep(seq_len(nrow(sim)), times = n), as.vector(top))
  adj <- matrix(0, nrow(sim), ncol(sim))
  adj[idx] <- sim[idx]
  adj
}

# Color of songs that are NOT highlighted (search, click, or genre). The
# visNetwork default is a light grey, which looks brighter than the
# highlighted songs in dark mode; this faint grey works in both themes.
graph_hide_color <- "rgba(128,128,128,0.15)"

# Node colors for the playlists in the graph. The first two match the Compare
# tab (cmp_colors, from src/global/compare.R); the rest are other Flatly colors.
graph_palette <- c(cmp_colors, "#3498DB", "#E74C3C", "#9B59B6", "#F1C40F",
                   "#2C3E50", "#95A5A6")

# Named vector: playlist name -> color, in the order given. Colors repeat if
# there are more playlists than colors.
graph_playlist_colors <- function(playlists) {
  setNames(rep_len(graph_palette, length(playlists)), playlists)
}

# Style of the hover tooltip (visInteraction(tooltipStyle = ...)). visNetwork's
# default has a fixed cream background, which clashes in dark mode; Bootstrap
# variables follow light/dark mode. visNetwork needs the position and
# visibility lines.
graph_tooltip_style <- paste(
  "position: fixed; visibility: hidden;",
  "padding: 6px 10px; white-space: nowrap; font-size: 14px;",
  "font-family: var(--bs-body-font-family);",
  "background-color: var(--bs-body-bg); color: var(--bs-body-color);",
  "border: 1px solid var(--bs-border-color);",
  "border-radius: var(--bs-border-radius);",
  "box-shadow: 0 2px 8px rgba(0, 0, 0, 0.25);"
)

# Genres of each song as a character vector, e.g. "ambient jazz,ambient" ->
# c("ambient jazz", "ambient"). Songs with no genres give character(0).
split_genres <- function(genres) {
  lapply(strsplit(ifelse(is.na(genres), "", genres), ",", fixed = TRUE),
         function(g) { g <- trimws(g); g[g != ""] })
}

# Number of songs in each genre, most common first (named integer vector)
genre_counts <- function(genres) {
  all_genres <- unlist(split_genres(genres))
  if (length(all_genres) == 0) return(integer(0))
  counts <- table(all_genres)
  setNames(as.integer(counts), names(counts))[order(-counts, names(counts))]
}

# Adjacency matrix -> visNetwork edge data frame. The matrix is directed
# (A can be in B's top n without the reverse), so A->B and B->A are merged
# into one undirected edge.
adjacency_to_edges <- function(adj) {
  e <- which(adj > 0, arr.ind = TRUE)
  edges <- data.frame(
    from  = pmin(e[, "row"], e[, "col"]),
    to    = pmax(e[, "row"], e[, "col"]),
    value = adj[e]                            # similarity -> edge width
  )
  edges[!duplicated(edges[c("from", "to")]), ]
}
