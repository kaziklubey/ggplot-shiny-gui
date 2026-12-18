# Runtime-only history with bounded independent stacks. A record contains only
# changed authored values; data, selection and renderer caches are never saved.
edit_history <- function(limit = 30L) {
  stacks <- new.env(parent = emptyenv())
  read <- function(key) stacks[[key]] %||% list(undo = list(), redo = list())
  take <- function(key, direction) {
    value <- read(key)
    head <- value[[direction]]
    if (length(head)) head[[length(head)]] else NULL
  }
  list(
    record = function(key, edit) {
      if (!length(edit)) return(invisible(FALSE))
      value <- read(key)
      value$undo <- tail(c(value$undo, list(edit)), limit)
      value$redo <- list()
      stacks[[key]] <- value
      invisible(TRUE)
    },
    has = function(key, direction) !is.null(take(key, direction)),
    peek = take,
    move = function(key, direction) {
      value <- read(key)
      edit <- take(key, direction)
      if (is.null(edit)) return(invisible(FALSE))
      other <- if (identical(direction, "undo")) "redo" else "undo"
      value[[direction]] <- head(value[[direction]], -1L)
      value[[other]] <- c(value[[other]], list(edit))
      stacks[[key]] <- value
      invisible(TRUE)
    },
    discard_future = function(key) {
      value <- read(key)
      if (!length(value$redo)) return(invisible(FALSE))
      value$redo <- list()
      stacks[[key]] <- value
      invisible(TRUE)
    },
    drop = function(key) { stacks[[key]] <- NULL; invisible(NULL) },
    reset = function() { rm(list = ls(stacks, all.names = TRUE), envir = stacks); invisible(NULL) }
  )
}

# Recursion is limited to plain named records, as in canonical state comparison.
# Keep paths as vectors so category names containing dots remain literal.
edit_history_delta <- function(before, after, path = character()) {
  if (app_state_semantically_equal(before, after)) return(list())
  named_record <- function(x) is.list(x) && identical(class(x), "list") &&
    (!length(x) || (!is.null(names(x)) && !anyDuplicated(names(x)) && all(nzchar(names(x)))))
  if (named_record(before) && named_record(after)) {
    keys <- union(names(before), names(after))
    return(unlist(lapply(keys, function(key) {
      if (!(key %in% names(before) && key %in% names(after))) {
        return(list(list(path = c(path, key), before = if (key %in% names(before)) before[key] else list(),
                         after = if (key %in% names(after)) after[key] else list())))
      }
      edit_history_delta(before[[key]], after[[key]], c(path, key))
    }), recursive = FALSE))
  }
  if (!length(path)) return(list())
  key <- tail(path, 1L)
  list(list(path = path, before = setNames(list(before), key),
            after = setNames(list(after), key)))
}

edit_history_apply <- function(state, edit, direction) {
  target <- if (identical(direction, "undo")) "before" else "after"
  source <- if (identical(target, "before")) "after" else "before"
  apply_one <- function(node, path, from, to) {
    key <- path[[1L]]
    if (!is.list(node)) return(node)
    if (length(path) > 1L) {
      if (key %in% names(node)) node[key] <- list(apply_one(node[[key]], path[-1L], from, to))
    } else {
      now <- if (key %in% names(node)) node[key] else list()
      if (app_state_semantically_equal(now, from)) {
        if (length(to)) node[key] <- to else node[key] <- NULL
      }
    }
    node
  }
  for (change in edit) state <- apply_one(state, change$path, change[[source]], change[[target]])
  state
}

graph_history_values <- function(state) {
  list(labels = state$labels, style = state$style, annotations = state$annotations)
}

# Plot evaluation may seed the canonical Style stores after a mapping becomes
# active. A missing value and its displayed default are the same edit state.
# Compare only affected slot branches, reusing the existing display contract
# for the effective defaults instead of recording a renderer-side write.
graph_history_delta <- function(before, after) {
  old <- graph_history_values(before)
  new <- graph_history_values(after)
  pools <- c(color_styles = "color_style", linetype_styles = "linetype_style",
             shape_styles = "shape_style")
  dirty <- names(pools)[!vapply(names(pools), function(k) {
    app_state_semantically_equal(old$style[[k]], new$style[[k]])
  }, logical(1))]
  if (length(dirty) && is.list(old$style) && is.list(new$style)) {
    dat <- tryCatch(graph_snapshot_data(after), error = function(e) NULL)
    if (is.data.frame(dat)) {
      normalize <- function(values, state, key, pool, variable) {
        entries <- graph_slot_pool_spec(pool, state, dat)$entries
        if (!length(entries)) return(values)
        store <- values$style[[key]] %||% list()
        branch <- store[[variable]] %||% list()
        for (entry in entries) {
          if (is.null(branch[[entry$key]])) {
            branch[[entry$key]] <- if (identical(pool, "shape_style")) as.numeric(entry$value) else entry$value
          }
        }
        store[[variable]] <- branch
        values$style[[key]] <- store
        values
      }
      for (key in dirty) {
        pool <- unname(pools[[key]])
        variable <- graph_slot_pool_state_dependencies(pool, after)$variable
        if (!length(variable) || !nzchar(variable) || !variable %in% names(dat)) next
        old <- normalize(old, before, key, pool, variable)
        new <- normalize(new, after, key, pool, variable)
      }
    }
  }
  edit_history_delta(old, new)
}
