# Figure copies of Graph annotations are stored in units relative to the
# Figure-owned source rect. Resolve that translation only for display/output.
# Live edits to the original Graph never affect those copies.
figure_copy_graph_annotations <- function(id, annotations, former) {
  marks <- figure_new_graph_annotations(annotations, former)
  if (!length(marks)) return(invisible(FALSE))
  frame <- figure_annotation_graph_frame(id, isolate(figure_geometry())$rects,
    isolate(figure_source_sizes()), isolate(figure_requested_overrides()))
  if (is.null(frame)) return(invisible(FALSE))
  current <- figure_annotation_normalize_all(isolate(figure_annotations()))
  room <- max(0L, 100L - length(current))
  if (!room) {
    showNotification("Figureの注釈は最大100個です。", type="warning")
    return(invisible(FALSE))
  }
  ids <- vapply(current, `[[`, character(1), "id")
  batch <- paste0("fa_copy_", id, "_", as.integer(isolate(figure_annotation_import_revision()) + 1L), "_")
  for (i in seq_len(min(room, length(marks)))) {
    a <- annotation_transform(marks[[i]], scale=frame$scale)
    a$id <- paste0(batch, i)
    while (a$id %in% ids) a$id <- paste0(a$id, "_")
    a$source_graph_id <- id
    current[[length(current) + 1L]] <- a
    ids <- c(ids, a$id)
  }
  figure_annotations(figure_annotation_normalize_all(current))
  figure_annotation_import_revision(isolate(figure_annotation_import_revision()) + 1L)
  if (length(marks) > room) showNotification("上限のため一部の注釈を取り込めませんでした。", type="warning")
  invisible(TRUE)
}

# Figure-level SVG annotation events. Canonical state belongs to the Figure;
# edits never touch GraphState, Row layout, or detached legends.
observeEvent(input$figure_annotation_event, {
  ev <- input$figure_annotation_event
  if (!is.list(ev)) return(invisible(NULL))
  action <- as.character(ev$action %||% "")[1]
  current <- isolate(figure_annotations())
  if (!is.list(current)) current <- list()
  if (identical(action, "upsert")) {
    rec <- figure_annotation_normalize(ev$item)
    if (is.null(rec)) return(invisible(NULL))
    ids <- vapply(current, function(x) as.character(x$id %||% "")[1], character(1))
    where <- match(rec$id, ids)
    # The browser edits in displayed canvas coordinates. Only the server
    # can assign ownership; keep the existing owner and invert its translation.
    rec$source_graph_id <- NULL
    if (is.na(where)) {
      if (length(current) >= 100L) return(invisible(NULL))
      current[[length(current)+1L]] <- rec
    } else {
      id <- current[[where]]$source_graph_id
      if (!is.null(id)) {
        f <- figure_annotation_graph_frame(id, isolate(figure_geometry())$rects,
          isolate(figure_source_sizes()), isolate(figure_requested_overrides()))
        if (is.null(f)) return(invisible(NULL))
        rec <- annotation_transform(rec, -f$x, -f$y)
        rec$source_graph_id <- id
      }
      current[[where]] <- rec
    }
  } else if (identical(action, "delete")) {
    id <- as.character(ev$id %||% "")[1]
    current <- Filter(function(x) !identical(x$id, id), current)
  } else return(invisible(NULL))
  figure_annotations(figure_annotation_normalize_all(current))
}, ignoreInit=TRUE)
