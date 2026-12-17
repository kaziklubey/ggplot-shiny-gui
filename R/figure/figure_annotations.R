# Shared Graph and Figure annotations. Coordinates are display pixels, not data values.
# A single normalized record feeds the browser SVG, vector export and grid export.
figure_annotation_number <- function(x, fallback, lower, upper) {
  z <- suppressWarnings(as.numeric(x)[1])
  if (!is.finite(z)) z <- fallback
  max(lower, min(upper, z))
}

figure_annotation_normalize <- function(item) {
  if (!is.list(item)) return(NULL)
  id <- as.character(item$id %||% "")[1]
  if (is.na(id) || !grepl("^fa_[a-zA-Z0-9_-]{1,55}$", id)) return(NULL)
  typ <- as.character(item$type %||% "")[1]
  if (!typ %in% c("line", "bracket_h", "bracket_v", "text")) return(NULL)
  color <- toupper(as.character(item$color %||% "#222222")[1])
  if (is.na(color) || !grepl("^#[0-9A-F]{6}$", color)) color <- "#222222"
  caption <- as.character(item$text %||% "")[1]
  if (is.na(caption)) caption <- ""
  caption <- substr(caption, 1L, 120L)
  rec <- list(
    id = id, type = typ,
    x = figure_annotation_number(item$x, 100, -10000, 10000),
    y = figure_annotation_number(item$y, 100, -10000, 10000),
    x2 = figure_annotation_number(item$x2, 200, -10000, 10000),
    y2 = figure_annotation_number(item$y2, 100, -10000, 10000),
    color = color,
    stroke = figure_annotation_number(item$stroke, 2, 0.5, 15),
    font_size = figure_annotation_number(item$font_size, 22, 5, 120),
    text = caption
  )
  if (typ %in% c("bracket_h", "bracket_v")) {
    foot <- figure_annotation_geometry_spec$bracketFoot
    rec$foot_length <- figure_annotation_number(item$foot_length, foot$default, foot$min, foot$max)
  }
  owner <- as.character(item$source_graph_id %||% "")[1]
  if (!is.na(owner) && grepl("^g[0-9]+$", owner)) rec$source_graph_id <- owner
  rec
}

graph_annotations_normalize <- function(items) {
  lapply(figure_annotation_normalize_all(items), function(a) {
    a$source_graph_id <- NULL
    a
  })
}

figure_annotation_normalize_all <- function(items) {
  if (!is.list(items)) return(list())
  out <- list()
  for (item in head(items, 200L)) {
    rec <- figure_annotation_normalize(item)
    if (is.null(rec)) next
    # Later matching identity updates the same element; maximum 100 shapes.
    if (!is.null(out[[rec$id]])) out[[rec$id]] <- rec
    else if (length(out) < 100L) out[[rec$id]] <- rec
  }
  unname(out)
}

figure_annotation_svg_escape <- function(x) {
  z <- as.character(x %||% "")[1]
  z <- gsub("&", "&amp;", z, fixed=TRUE)
  z <- gsub("<", "&lt;", z, fixed=TRUE)
  z <- gsub(">", "&gt;", z, fixed=TRUE)
  z <- gsub('"', "&quot;", z, fixed=TRUE)
  z <- gsub("'", "&apos;", z, fixed=TRUE)
  z
}

# The browser receives the same geometry rules and bracket-foot limits.
# Older records without a foot length retain the original default.
figure_annotation_geometry_json <- paste(readLines(
  file.path("www", "figure_annotation_geometry.json"), warn = FALSE), collapse = "\n")
figure_annotation_geometry_spec <- jsonlite::fromJSON(figure_annotation_geometry_json, simplifyVector = FALSE)

figure_annotation_geometry <- function(a) {
  spec <- figure_annotation_geometry_spec[[a$type]]
  v <- c(x=a$x, y=a$y, x2=a$x2, y2=a$y2,
    left=min(a$x,a$x2), right=max(a$x,a$x2),
    top=min(a$y,a$y2), bottom=max(a$y,a$y2),
    midX=(a$x+a$x2)/2, midY=(a$y+a$y2)/2)
  offset <- function(z) if (identical(z, "foot")) a$foot_length else z
  point <- function(rule) {
    c(x=unname(v[[rule[[1L]]]])+offset(rule[[2L]]),
      y=unname(v[[rule[[3L]]]])+offset(rule[[4L]]))
  }
  label <- if (nzchar(a$text) && !is.null(spec$label))
    list(point=point(spec$label$point), anchor=spec$label$anchor)
  list(points=lapply(spec$points, point), label=label)
}

figure_annotation_svg_inner <- function(annotations) {
  anns <- figure_annotation_normalize_all(annotations)
  ans <- vapply(anns, function(a) {
    geom <- figure_annotation_geometry(a)
    style <- sprintf('fill="none" stroke="%s" stroke-width="%.3f" stroke-linecap="square" stroke-linejoin="miter"', a$color, a$stroke)
    n <- length(geom$points)
    shape <- if (n == 2L) {
      p <- geom$points[[1L]]; q <- geom$points[[2L]]
      sprintf('<line x1="%.4f" y1="%.4f" x2="%.4f" y2="%.4f" %s/>', p[[1L]],p[[2L]],q[[1L]],q[[2L]],style)
    } else if (n > 0L) {
      d <- vapply(seq_len(n), function(i) {
        p <- geom$points[[i]]
        sprintf("%s %.4f %.4f", if (i == 1L) "M" else "L", p[[1L]], p[[2L]])
      }, character(1L))
      sprintf('<path d="%s" %s/>', paste(d, collapse=" "), style)
    } else ""
    label <- geom$label
    txt <- if (!is.null(label)) {
      sprintf('<text x="%.4f" y="%.4f" font-size="%.3f" font-family="Arial, sans-serif" text-anchor="%s" dominant-baseline="middle" fill="%s">%s</text>',
        label$point[[1L]], label$point[[2L]], a$font_size, label$anchor,
        a$color, figure_annotation_svg_escape(a$text))
    } else ""
    sprintf('<g class="figure-annotation-item" data-ann-id="%s">%s%s</g>', a$id, shape, txt)
  }, character(1L))
  paste(ans, collapse="\n")
}

figure_annotations_grob <- function(annotations, canvas_w, canvas_h) {
  children <- list()
  for (a in figure_annotation_normalize_all(annotations)) {
    geom <- figure_annotation_geometry(a)
    if (length(geom$points)) {
      pts <- do.call(rbind, geom$points)
      children[[length(children)+1L]] <- grid::linesGrob(
        x=grid::unit(pts[,1L]/canvas_w, "npc"),
        y=grid::unit(1-pts[,2L]/canvas_h, "npc"),
        gp=grid::gpar(col=a$color, lwd=a$stroke, lineend="square", linejoin="mitre"))
    }
    label <- geom$label
    if (is.null(label)) next
    just <- c(if (identical(label$anchor, "end")) "right" else "center", "center")
    children[[length(children)+1L]] <- grid::textGrob(a$text,
      x=grid::unit(label$point[[1L]]/canvas_w, "npc"),
      y=grid::unit(1-label$point[[2L]]/canvas_h, "npc"),
      just=just, gp=grid::gpar(col=a$color, fontsize=a$font_size*72/120, fontfamily="sans"))
  }
  grid::gTree(children=do.call(grid::gList, children))
}

figure_annotations_draw_grid <- function(annotations, canvas_w, canvas_h) {
  if (length(annotations)) grid::grid.draw(figure_annotations_grob(annotations, canvas_w, canvas_h))
  invisible(NULL)
}

annotation_transform <- function(a, dx = 0, dy = 0, scale = 1) {
  for (k in c("x", "x2")) a[[k]] <- a[[k]] * scale + dx
  for (k in c("y", "y2")) a[[k]] <- a[[k]] * scale + dy
  for (k in c("stroke", "font_size", "foot_length")) {
    if (!is.null(a[[k]])) a[[k]] <- a[[k]] * scale
  }
  a
}

figure_annotation_owner_rect <- function(id, rects) {
  if (is.null(id) || !nzchar(id)) return(NULL)
  for (r in rects) if (identical(as.character(r$id %||% ""), id)) return(r)
  NULL
}

figure_annotation_graph_frame <- function(id, rects, source_sizes, overrides) {
  r <- figure_annotation_owner_rect(id, rects)
  if (is.null(r)) return(NULL)
  meta <- source_sizes[[id]]
  if (!is.list(meta)) return(list(x=r$x, y=r$y, scale=1))
  ov <- figure_apply_slot_label_to_override(figure_override_for(id, overrides), r)
  fit <- figure_fit_cached_geometry(meta, r, ov)
  if (is.null(fit)) return(list(x=r$x, y=r$y, scale=1))
  g <- figure_crop_render_geometry(r, fit, ov)
  list(x=r$x + g$shell_left + g$inner_left,
       y=r$y + g$shell_top + g$inner_top, scale=fit$scale)
}

figure_annotations_on_canvas <- function(items, rects, source_sizes = list(), overrides = list()) {
  items <- figure_annotation_normalize_all(items)
  ids <- unique(unlist(lapply(items, `[[`, "source_graph_id"), use.names=FALSE))
  frames <- stats::setNames(lapply(ids, figure_annotation_graph_frame, rects=rects,
    source_sizes=source_sizes, overrides=overrides), ids)
  out <- lapply(items, function(a) {
    if (is.null(a$source_graph_id)) return(a)
    f <- frames[[a$source_graph_id]]
    if (is.null(f)) return(NULL)
    annotation_transform(a, f$x, f$y)
  })
  Filter(Negate(is.null), out)
}

figure_new_graph_annotations <- function(current, formerly_imported) {
  seen <- vapply(graph_annotations_normalize(formerly_imported), `[[`, character(1), "id")
  Filter(function(a) !a$id %in% seen, graph_annotations_normalize(current))
}

figure_annotations_remap <- function(items, id_map) {
  out <- lapply(figure_annotation_normalize_all(items), function(a) {
    old <- a$source_graph_id
    if (is.null(old)) return(a)
    new <- if (old %in% names(id_map)) as.character(id_map[[old]])[1] else ""
    if (!nzchar(new)) return(NULL)
    a$source_graph_id <- new
    a
  })
  Filter(Negate(is.null), out)
}
