# Project colour choices: immutable defaults + applied Graph/Figure-owned colours + imported colours.
# Read-only derivation from each canonical owner; neither GraphState nor FigureState is changed.
project_palette_normalize_colors <- function(colors) {
  chars <- as.character(unlist(colors %||% character(0), use.names = FALSE))
  chars <- toupper(trimws(chars))
  chars <- chars[grepl("^#[0-9A-F]{6}$", chars)]
  unique(chars)
}

project_palette_graph_colors <- function(state) {
  if (!is.list(state)) return(character(0))
  st <- state$style %||% list()
  ap <- st$appearance %||% list()
  cols <- character(0)
  # Display-facing slot spec uses actual mapped levels, not old/unused style branches.
  d <- tryCatch(graph_snapshot_data(state), error = function(e) NULL)
  if (is.data.frame(d) && nrow(d) && ncol(d)) {
    for (pool in c("color_style", "series_style")) {
      if (identical(pool, "series_style") && !isTRUE(ap$series_style_override)) next
      sp <- tryCatch(graph_slot_pool_spec(pool, state, d), error = function(e) NULL)
      if (is.list(sp) && length(sp$entries)) {
        cols <- c(cols, vapply(sp$entries, function(x) as.character(x$value %||% "")[1], character(1)))
      }
    }
    if (isTRUE(ap$show_raw)) {
      mode <- as.character(ap$raw_color_mode %||% "group_light")[1]
      if (identical(mode, "custom_group")) {
        sp <- tryCatch(graph_slot_pool_spec("raw_group_color", state, d), error = function(e) NULL)
        if (is.list(sp) && length(sp$entries)) {
          cols <- c(cols, vapply(sp$entries, function(x) as.character(x$value %||% "")[1], character(1)))
        }
      }
    }
  }
  if (isTRUE(ap$show_raw) && identical(as.character(ap$raw_color_mode %||% "")[1], "custom_fixed")) {
    cols <- c(cols, as.character(ap$raw_fixed_custom %||% character(0)))
  }
  if (isTRUE(ap$scatter_regression) && identical(as.character(ap$scatter_regression_group %||% "")[1], "fixed")) {
    cols <- c(cols, as.character(ap$scatter_regression_color %||% character(0)))
  }
  project_palette_normalize_colors(cols)
}

project_palette_all_colors <- function(states, imported = character(0), figure_states = list()) {
  graph_colors <- unlist(lapply(states %||% list(), project_palette_graph_colors), use.names = FALSE)
  # Figure controls own frozen, editable GraphState snapshots independent of the
  # source Graph.  Reuse the same effective colour extraction, without mutation.
  figure_colors <- unlist(lapply(figure_states %||% list(), project_palette_graph_colors), use.names = FALSE)
  project_palette_normalize_colors(c("#000000", "#FFFFFF", graph_colors, figure_colors, imported))
}

# A strict, versioned portable palette. Does not import style, Graph, or Figure state.
project_palette_read_json <- function(path) {
  parsed <- jsonlite::read_json(path, simplifyVector = TRUE)
  if (!is.list(parsed) || !identical(parsed$format, "ggplot-project-palette") ||
      !identical(as.integer(parsed$version %||% 0L), 1L) ||
      !is.character(parsed$colors)) stop("対応するパレットJSONではありません。")
  values <- as.character(parsed$colors)
  if (length(values) > 512L || any(!grepl("^#[0-9a-fA-F]{6}$", values))) {
    stop("色の形式が正しくないか、色数が多すぎます。")
  }
  project_palette_normalize_colors(values)
}
