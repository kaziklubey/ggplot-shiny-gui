# Legend Policy — Variable × Aesthetic × Layer role
# This file is the single source of truth for guide visibility, merge planning,
# layer legend contribution and final guide rendering. It is deliberately
# independent of Shiny reactives so the same policy is used by live Graphs and
# DIRECT-STATE Figure/Export rendering.

graph_legend_bool <- function(value, default = TRUE) {
  if (is.null(value) || !length(value)) return(isTRUE(default))
  isTRUE(value)
}

graph_legend_aesthetics <- function() c("colour", "fill", "linetype", "shape")

graph_legend_order <- function(value, default) {
  z <- suppressWarnings(as.integer(graph_state_scalar(value, default)))
  if (!length(z) || !is.finite(z[[1]])) return(as.integer(default))
  max(1L, min(4L, z[[1]]))
}

graph_legend_saved_title <- function(appearance, aesthetic) {
  show <- appearance[[paste0("legend_", aesthetic, "_title_show")]]
  value <- appearance[[paste0("legend_", aesthetic, "_title")]]
  if (is.null(show)) {
    show <- if (aesthetic %in% c("colour", "fill")) appearance$legend_title_show else appearance$legend_individual_title_show
    value <- if (aesthetic %in% c("colour", "fill")) appearance$legend_group_title else appearance$legend_individual_title
  }
  if (isTRUE(show)) graph_legend_title_text(value) else NULL
}

# Group title's legacy key remains compatible with older projects.
graph_group_legend_key <- function(state) {
  ap <- state$style$appearance %||% list()
  mp <- state$mapping %||% list()
  key <- graph_state_scalar(mp$color, "")
  if (isTRUE(ap$series_style_override) && nzchar(key) &&
      nzchar(graph_state_scalar(mp$position, ""))) {
    key <- paste0("__combo__::", key, "::", graph_state_scalar(mp$position, ""))
  }
  key
}

# Canonical compatibility migration for legend state. New controls are
# aesthetic-oriented. Legacy group/individual flags are read only as defaults
# when the new fields are absent, so old .ggplotpack projects keep their view.
graph_normalize_legend_state <- function(state) {
  if (!is.list(state)) return(state)
  ap <- state$style$appearance %||% list()
  key <- graph_group_legend_key(state)

  if (is.null(ap$legend_group_title)) {
    ap$legend_group_title <- graph_state_scalar(
      state$style$legend_titles[[key]],
      graph_state_scalar(state$mapping$color, "")
    )
  }
  if (is.null(ap$legend_individual_title)) ap$legend_individual_title <- ""
  if (is.null(ap$legend_title_show)) ap$legend_title_show <- FALSE
  if (is.null(ap$legend_individual_title_show)) ap$legend_individual_title_show <- FALSE

  legacy_group <- graph_legend_bool(ap$legend_group_show, TRUE)
  legacy_shape <- graph_legend_bool(ap$legend_individual_show, TRUE)
  legacy_merge <- graph_legend_bool(ap$legend_merge_group_individual, TRUE)

  if (is.null(ap$legend_colour_show)) ap$legend_colour_show <- legacy_group
  if (is.null(ap$legend_fill_show)) ap$legend_fill_show <- ap$legend_colour_show
  if (is.null(ap$legend_linetype_show)) ap$legend_linetype_show <- legacy_group
  if (is.null(ap$legend_shape_show)) ap$legend_shape_show <- legacy_shape
  if (is.null(ap$legend_merge_linetype_shape)) ap$legend_merge_linetype_shape <- TRUE
  if (is.null(ap$legend_merge_mode)) ap$legend_merge_mode <- "auto"
  if (!ap$legend_merge_mode %in% c("auto", "separate")) ap$legend_merge_mode <- "auto"
  for (aes in graph_legend_aesthetics()) {
    title_show <- paste0("legend_", aes, "_title_show")
    title <- paste0("legend_", aes, "_title")
    if (is.null(ap[[title_show]])) ap[[title_show]] <- if (aes %in% c("colour", "fill")) isTRUE(ap$legend_title_show) else isTRUE(ap$legend_individual_title_show)
    if (is.null(ap[[title]])) ap[[title]] <- if (aes %in% c("colour", "fill")) ap$legend_group_title else ap$legend_individual_title
    order <- paste0("legend_", aes, "_order")
    ap[[order]] <- graph_legend_order(ap[[order]], match(aes, graph_legend_aesthetics()))
  }

  # Compatibility-only state. There is intentionally no visible control for
  # this in the new UI; it preserves the old Color+Shape merge/split choice.
  if (is.null(ap$legend_merge_colour_shape)) {
    ap$legend_merge_colour_shape <- legacy_merge
  }

  state$style$appearance <- ap
  state
}

graph_legend_component_ids <- function(active_names, edges) {
  active_names <- unique(active_names)
  if (!length(active_names)) return(setNames(character(0), character(0)))

  parent <- setNames(active_names, active_names)
  root <- function(x) {
    while (!identical(parent[[x]], x)) x <- parent[[x]]
    x
  }
  unite <- function(a, b) {
    if (!a %in% active_names || !b %in% active_names) return()
    ra <- root(a); rb <- root(b)
    if (!identical(ra, rb)) parent[[rb]] <<- ra
  }

  for (edge in edges) {
    if (length(edge) >= 2L) unite(edge[[1]], edge[[2]])
  }

  out <- vapply(active_names, root, character(1))
  names(out) <- active_names
  out
}

# Pure policy calculation. `mapping` contains the effective variables after
# __color__/fixed resolution; `appearance` contains scalar saved/UI values.
graph_build_legend_policy <- function(mapping, appearance, plot_type,
                                      layer_context = list()) {
  mapping <- mapping %||% list()
  appearance <- appearance %||% list()
  plot_type <- as.character(plot_type %||% "line")[1]

  colour_var <- as.character(mapping$colour %||% "")[1]
  fill_var <- as.character(mapping$fill %||% "")[1]
  linetype_var <- as.character(mapping$linetype %||% "")[1]
  shape_var <- as.character(mapping$shape %||% "")[1]

  colour_active <- nzchar(colour_var)
  fill_active <- nzchar(fill_var)
  linetype_active <- nzchar(linetype_var) && graph_legend_bool(layer_context$uses_linetype, TRUE)
  shape_active <- nzchar(shape_var) && graph_legend_bool(layer_context$uses_shape, TRUE)

  colour_show <- graph_legend_bool(appearance$legend_colour_show,
                                   graph_legend_bool(appearance$legend_group_show, TRUE))
  fill_show <- graph_legend_bool(appearance$legend_fill_show, colour_show)
  linetype_show <- graph_legend_bool(appearance$legend_linetype_show,
                                     graph_legend_bool(appearance$legend_group_show, TRUE))
  shape_show <- graph_legend_bool(appearance$legend_shape_show,
                                  graph_legend_bool(appearance$legend_individual_show, TRUE))

  items <- list(
    colour = list(active = colour_active, variable = colour_var,
                  show = colour_active && colour_show),
    fill = list(active = fill_active, variable = fill_var,
                show = fill_active && fill_show),
    linetype = list(active = linetype_active, variable = linetype_var,
                    show = linetype_active && linetype_show),
    shape = list(active = shape_active, variable = shape_var,
                 show = shape_active && shape_show)
  )

  same <- function(a, b) {
    isTRUE(items[[a]]$show) && isTRUE(items[[b]]$show) &&
      nzchar(items[[a]]$variable) && identical(items[[a]]$variable, items[[b]]$variable) &&
      identical(graph_legend_saved_title(appearance, a), graph_legend_saved_title(appearance, b)) &&
      !identical(appearance$legend_merge_mode, "separate")
  }

  merge_linetype_shape <- same("linetype", "shape") &&
    graph_legend_bool(appearance$legend_merge_linetype_shape, TRUE)
  merge_colour_shape <- same("colour", "shape") &&
    graph_legend_bool(appearance$legend_merge_colour_shape,
                      graph_legend_bool(appearance$legend_merge_group_individual, TRUE))
  merge_fill_shape <- same("fill", "shape") &&
    graph_legend_bool(appearance$legend_merge_colour_shape,
                      graph_legend_bool(appearance$legend_merge_group_individual, TRUE))

  # Color/Fill and Linetype are group-level aesthetics in the legacy UI. When
  # they encode the same variable they remain one guide, preserving prior plots.
  edges <- list()
  if (same("colour", "fill")) edges <- append(edges, list(c("colour", "fill")))
  if (same("colour", "linetype")) edges <- append(edges, list(c("colour", "linetype")))
  if (same("fill", "linetype")) edges <- append(edges, list(c("fill", "linetype")))
  if (merge_colour_shape) edges <- append(edges, list(c("colour", "shape")))
  if (merge_fill_shape) edges <- append(edges, list(c("fill", "shape")))
  if (merge_linetype_shape) edges <- append(edges, list(c("linetype", "shape")))

  shown <- names(items)[vapply(items, function(x) isTRUE(x$show), logical(1))]
  components <- graph_legend_component_ids(shown, edges)

  # Stable ordering is part of the policy. In current ggplot2, distinct order
  # values also keep same-title/same-break guides separate when merge is OFF.
  preferred <- graph_legend_aesthetics()
  preferred <- preferred[order(vapply(preferred, function(aes) graph_legend_order(
    appearance[[paste0("legend_", aes, "_order")]], match(aes, preferred)
  ), integer(1)), seq_along(preferred))]
  component_order <- list()
  next_order <- 1L
  orders <- setNames(rep(NA_integer_, length(items)), names(items))
  for (aes in preferred) {
    if (!aes %in% names(components)) next
    comp <- components[[aes]]
    if (is.null(component_order[[comp]])) {
      component_order[[comp]] <- next_order
      next_order <- next_order + 1L
    }
    orders[[aes]] <- component_order[[comp]]
  }

  list(
    plot_type = plot_type,
    items = items,
    components = components,
    orders = orders,
    merge = list(
      linetype_shape = merge_linetype_shape,
      colour_shape = merge_colour_shape,
      fill_shape = merge_fill_shape
    )
  )
}

graph_legend_merge_plan <- function(policy) {
  policy$components %||% setNames(character(0), character(0))
}

# Named show.legend vectors keep each layer responsible only for the guides it
# semantically explains. This prevents a point mapped to Color+Shape from
# injecting its point glyph into an unrelated Color guide.
graph_legend_layer_flags <- function(policy, layer_role) {
  item <- policy$items %||% list()
  shown <- function(aes) isTRUE(item[[aes]]$active) && isTRUE(item[[aes]]$show)

  out <- switch(
    as.character(layer_role)[1],
    summary_line = c(
      colour = shown("colour"),
      linetype = shown("linetype")
    ),
    line_point = c(
      colour = FALSE,
      shape = shown("shape")
    ),
    scatter_point = c(
      colour = shown("colour"),
      shape = shown("shape")
    ),
    raw_point = c(shape = shown("shape")),
    id_line = c(linetype = shown("linetype")),
    scatter_segment = c(colour = FALSE, linetype = shown("linetype")),
    bar_main = c(fill = shown("fill"), colour = FALSE),
    box_main = c(fill = shown("fill"), colour = FALSE),
    errorbar = c(colour = FALSE),
    regression = FALSE,
    FALSE
  )

  if (!any(out)) return(FALSE)
  # A sole named TRUE is still isTRUE() when ggplot has no matching
  # aesthetic; it contributes to *every* guide. Keep explicit FALSE flags
  # even for inactive aesthetics so each glyph stays in its own guide.
  flags <- setNames(rep(FALSE, length(item)), names(item))
  flags[names(out)] <- out
  flags
}

graph_legend_title_text <- function(value) {
  if (is.null(value) || !length(value)) return(NULL)
  z <- as.character(value)[1]
  if (!nzchar(trimws(z))) NULL else z
}

graph_legend_component_title <- function(policy, aesthetic, titles) {
  components <- policy$components %||% character(0)
  if (!aesthetic %in% names(components)) return(NULL)
  comp <- components[[aesthetic]]
  members <- names(components)[components == comp]

  for (candidate in c("colour", "fill", "linetype", "shape")) {
    if (candidate %in% members) return(graph_legend_title_text(titles[[candidate]]))
  }
  NULL
}

graph_legend_layout_args <- function(layout = list()) {
  wrap_mode <- as.character(layout$wrap_mode %||% "auto")[[1]]
  wrap_count <- suppressWarnings(as.integer(layout$wrap_count %||% 2L))
  if (!is.finite(wrap_count) || wrap_count < 1L) wrap_count <- 2L
  wrap_count <- max(1L, wrap_count)

  if (identical(wrap_mode, "ncol")) return(list(ncol = wrap_count, byrow = TRUE))
  if (identical(wrap_mode, "nrow")) return(list(nrow = wrap_count, byrow = TRUE))
  list()
}

graph_legend_guide_override <- function(policy, aesthetic) {
  items <- policy$items %||% list()
  comp <- policy$components %||% character(0)
  same_component <- function(a, b) {
    a %in% names(comp) && b %in% names(comp) && identical(comp[[a]], comp[[b]])
  }

  if (identical(aesthetic, "colour")) {
    out <- list()

    # For line plots the Colour guide explains the group colour only. Keep it
    # as a line-only key unless Colour+Shape intentionally belong to the same
    # merged variable/guide. This also suppresses the fixed summary-point
    # glyph that ggplot2 may otherwise draw in the Colour key.
    if (identical(policy$plot_type, "line") &&
        !same_component("colour", "shape")) out$shape <- NA

    if (identical(policy$plot_type, "scatter") && isTRUE(items$shape$active) &&
        !same_component("colour", "shape")) out$shape <- 16
    if (identical(policy$plot_type, "line") && isTRUE(items$linetype$active) &&
        !same_component("colour", "linetype")) out$linetype <- "solid"
    if (length(out)) return(out)
    return(NULL)
  }
  if (identical(aesthetic, "fill")) return(NULL)
  if (identical(aesthetic, "linetype")) {
    out <- list()
    if (isTRUE(items$colour$active) && !same_component("linetype", "colour")) out$colour <- "#333333"
    if (isTRUE(items$shape$active) && !same_component("linetype", "shape")) out$shape <- NA
    if (length(out)) return(out)
    return(NULL)
  }
  if (identical(aesthetic, "shape")) {
    out <- list()
    # When Shape and Linetype intentionally share one merged guide, let the
    # Linetype guide own the shared fixed colour override. Supplying the same
    # override.aes name from both guides makes ggplot2 emit
    # "Duplicated override.aes is ignored" every time the plot is rebuilt.
    mapped_colour <- isTRUE(items$colour$active) || isTRUE(items$fill$active)
    independent_shape <- !any(vapply(c("colour", "fill", "linetype"),
      function(aes) same_component("shape", aes), logical(1)))
    if (mapped_colour && independent_shape) {
      # A standalone shape key must not use the first plotted group colour.
      # Neutralise both outline and interior for filled symbols (pch 21–25).
      out$colour <- "#333333"
      out$fill <- "#333333"
      out$alpha <- 1
    }
    if (isTRUE(items$linetype$active) && !same_component("shape", "linetype")) out$linetype <- 0
    if (length(out)) return(out)
    return(NULL)
  }
  NULL
}

# Apply title + guide visibility/order/key overrides to an already-built plot.
# Plot data/layers are intentionally outside this function.
graph_apply_legend_guides <- function(plot, policy, titles = list(), layout = list()) {
  items <- policy$items %||% list()
  guide_args <- list()
  lab_args <- list()

  for (aes in c("fill", "colour", "linetype", "shape")) {
    it <- items[[aes]]
    if (is.null(it) || !isTRUE(it$active)) next

    if (!isTRUE(it$show)) {
      guide_args[[aes]] <- "none"
      next
    }

    title <- graph_legend_component_title(policy, aes, titles)
    # Single-bracket assignment retains an explicit NULL in labs().
    lab_args[aes] <- list(title)

    override <- graph_legend_guide_override(policy, aes)
    gargs <- list(order = as.integer(policy$orders[[aes]] %||% 1L))

    layout_args <- graph_legend_layout_args(layout)
    if (length(layout_args)) gargs <- utils::modifyList(gargs, layout_args)

    if (!is.null(override) && length(override)) gargs$override.aes <- override
    guide_args[[aes]] <- do.call(ggplot2::guide_legend, gargs)
  }

  if (length(lab_args)) plot <- plot + do.call(ggplot2::labs, lab_args)
  if (length(guide_args)) plot <- plot + do.call(ggplot2::guides, guide_args)
  plot
}

# Combined guides describe observed style tuples, not the independent factor
# level lists. A tuple is keyed by raw values; identical display labels don't
# imply that two values (or two variables) are interchangeable.
graph_legend_combined_spec <- function(policy, appearance, data, labels, primary_levels) {
  primary <- if (policy$plot_type %in% c("bar", "box")) "fill" else "colour"
  if (!policy$plot_type %in% c("bar", "box", "line") ||
      identical(appearance$legend_merge_mode, "separate") ||
      !graph_legend_bool(appearance$legend_merge_colour_shape, TRUE)) return(NULL)

  shown <- function(aes) isTRUE(policy$items[[aes]]$show)
  if (!shown(primary) || !shown("shape")) return(NULL)
  include_linetype <- shown("linetype") && graph_legend_bool(appearance$legend_merge_linetype_shape, TRUE)
  members <- c(primary, if (include_linetype) "linetype", "shape")
  vars <- vapply(members, function(aes) policy$items[[aes]]$variable, character(1))
  names(vars) <- members
  if (!all(vars %in% names(data))) return(NULL)

  tuple <- as.data.frame(setNames(lapply(unique(vars), function(var) {
    as.character(data[[var]])
  }), unique(vars)), check.names = FALSE, stringsAsFactors = FALSE)
  tuple <- unique(tuple[stats::complete.cases(tuple), , drop = FALSE])
  if (!nrow(tuple)) return(NULL)

  # A visible bar colour must not vanish merely because no point for that
  # colour has an assigned shape. Keep the original primary-only key.
  unrepresented <- setdiff(primary_levels, tuple[[vars[[primary]]]])
  if (length(unrepresented)) {
    plain <- tuple[rep(NA_integer_, length(unrepresented)), , drop = FALSE]
    plain[[vars[[primary]]]] <- unrepresented
    tuple <- rbind(tuple, plain)
  }

  # Preserve the existing style order for each aesthetic within observed tuples.
  ordered_members <- members[!duplicated(vars)]
  rank <- lapply(ordered_members, function(aes) {
    match(tuple[[vars[[aes]]]], names(labels[[aes]]))
  })
  tuple <- tuple[do.call(order, rank), , drop = FALSE]
  # A unique glyph per colour does not need the same condition repeated in
  # its label. Where colour repeats, Shape is the first discriminator; a
  # separately named Linetype is only added if still needed to identify keys.
  label_for <- function(aes) {
    raw <- tuple[[vars[[aes]]]]
    label <- unname(labels[[aes]][raw])
    label[is.na(label)] <- raw[is.na(label)]
    label
  }
  repeated <- function(cols) {
    x <- tuple[unique(vars[cols])]
    duplicated(x) | duplicated(x, fromLast = TRUE)
  }
  captions <- label_for(primary)
  if (!identical(vars[["shape"]], vars[[primary]])) {
    use_shape <- repeated(primary)
    captions[use_shape] <- paste(captions[use_shape], label_for("shape")[use_shape], sep = " × ")
  }
  if ("linetype" %in% members && !vars[["linetype"]] %in% vars[c(primary, "shape")]) {
    use_linetype <- repeated(c(primary, "shape"))
    captions[use_linetype] <- paste(captions[use_linetype], label_for("linetype")[use_linetype], sep = " × ")
  }
  list(members = members, primary = primary, variables = vars,
       rows = tuple, captions = captions)
}

# A legend-only GeomBlank contributes no marks, axis limits or facet levels.
# Its sole aesthetic indexes observed tuples, and the standard ggplot key
# glyphs render the real fill, stroke, line and point styles together.
graph_add_combined_legend <- function(plot, spec, keys, policy, titles, layout) {
  if (is.null(spec)) return(plot)
  ids <- as.character(seq_along(keys))
  draw_key <- function(data, params, size) {
    key <- keys[[as.integer(data$.ggplot_gui_combined_key)]]
    glyphs <- list()
    if (!is.null(key$fill)) {
      draw_fill <- if (identical(policy$plot_type, "box")) ggplot2::draw_key_boxplot else ggplot2::draw_key_polygon
      glyphs <- c(glyphs, list(draw_fill(key$fill, params, size)))
    }
    if (!is.null(key$line)) {
      glyphs <- c(glyphs, list(ggplot2::draw_key_path(key$line, params, size)))
    }
    if (!is.null(key$point)) {
      glyphs <- c(glyphs, list(ggplot2::draw_key_point(key$point, params, size)))
    }
    do.call(grid::grobTree, glyphs)
  }
  geom <- ggplot2::ggproto(NULL, ggplot2::GeomBlank,
    default_aes = ggplot2::aes(.ggplot_gui_combined_key = NA),
    draw_key = draw_key
  )
  title <- unique(unlist(lapply(spec$members, function(aes) graph_legend_title_text(titles[[aes]]))))
  title <- if (length(title)) paste(title, collapse = " × ") else NULL
  order <- min(unname(policy$orders[spec$members]))
  guide <- do.call(ggplot2::guide_legend, c(list(order = order), graph_legend_layout_args(layout)))
  plot +
    ggplot2::layer(
      geom = geom, stat = "identity", position = "identity",
      data = data.frame(.ggplot_gui_key_id = factor(ids, levels = ids)),
      mapping = ggplot2::aes(.ggplot_gui_combined_key = .ggplot_gui_key_id),
      inherit.aes = FALSE, show.legend = c(.ggplot_gui_combined_key = TRUE, linetype = FALSE)
    ) +
    ggplot2::scale_discrete_manual(
      aesthetics = ".ggplot_gui_combined_key", name = title,
      values = setNames(seq_along(keys), ids), breaks = ids,
      labels = spec$captions, guide = guide
    )
}
