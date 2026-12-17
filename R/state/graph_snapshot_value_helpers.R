# Pure value helpers shared by live Graph and direct-state Figure rendering.
manual_y_break_values <- function(ymin, ymax, step, automatic = FALSE) {
  if (isTRUE(automatic)) return(ggplot2::waiver())
  scalar_finite <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
  step <- suppressWarnings(tryCatch(as.numeric(step), error = function(e) NA_real_))
  if (!scalar_finite(step) || step <= 0 || !scalar_finite(ymin) ||
      !scalar_finite(ymax) || ymax <= ymin) return(ggplot2::waiver())
  indices <- graph_tick_grid_indices(c(ymin, ymax), step)
  first <- ceiling(indices[[1L]])
  last <- floor(indices[[2L]])
  if (!is.finite(first) || !is.finite(last)) return(ggplot2::waiver())
  if (first > last) return(numeric(0))
  count <- last - first + 1
  # Check before allocating, including division/count overflow.
  if (!is.finite(count) || count > 5000) return(ggplot2::waiver())
  vals <- (first + (seq_len(as.integer(count)) - 1)) * step
  if (any(!is.finite(vals))) return(ggplot2::waiver())
  # Keep floating-point values on a declared limit from being censored.
  pmax(ymin, pmin(ymax, vals))
}

graph_tick_grid_indices <- function(values, step) {
  q <- values / step
  nearest <- round(q)
  on_grid <- is.finite(q) & abs(q - nearest) <= 16 * .Machine$double.eps * pmax(1, abs(q))
  q[on_grid] <- nearest[on_grid]
  q
}

# One explicit tick plan for upper-bound alignment and scale drawing. A
# broken axis uses its actual visible intervals, not the omitted middle.
graph_y_axis_plan <- function(ymin, ymax, auto, step, align_top, percent,
                              omit = FALSE, from = NA_real_, to = NA_real_) {
  from <- suppressWarnings(as.numeric(from)[1])
  to <- suppressWarnings(as.numeric(to)[1])
  axis <- list(max = ymax, ticks = ggplot2::waiver(), broken = FALSE,
    from = from, to = to, status = "")
  if (isTRUE(percent)) {
    axis$max <- 1
    axis$ticks <- seq(0, 1, by = 0.25)
    return(axis)
  }
  if (!is.finite(ymin) || !is.finite(ymax) || ymax <= ymin) return(axis)
  step <- suppressWarnings(as.numeric(step)[1])
  use_auto <- isTRUE(auto) || !is.finite(step) || step <= 0
  if (isTRUE(align_top)) {
    if (use_auto) {
      ticks <- pretty(c(ymin, ymax), n = 5)
      target <- ticks[is.finite(ticks) & ticks >= ymax]
      if (length(target)) {
        axis$max <- min(target)
        axis$ticks <- ticks[is.finite(ticks) & ticks <= axis$max]
      }
    } else {
      target <- ceiling(graph_tick_grid_indices(ymax, step)) * step
      if (is.finite(target)) axis$max <- max(ymax, target)
    }
  }
  if (!use_auto) axis$ticks <- manual_y_break_values(ymin, axis$max, step, FALSE)
  if (isTRUE(omit)) {
    if (!is.finite(from) || !is.finite(to) || from >= to) {
      axis$status <- "省略できません。省略開始は省略終了より小さくしてください。"
    } else if (from <= ymin || to >= axis$max) {
      axis$status <- paste0("省略できません。開始・終了は実際のY軸範囲（",
        format(ymin, trim = TRUE), "〜", format(axis$max, trim = TRUE), "）の内側に指定してください。")
    } else {
      axis$broken <- TRUE
      if (use_auto) {
        # Match both visible sections to one tick grid. Choose density from
        # the span that will actually be shown, not the omitted interval.
        visible_span <- (from - ymin) + max(0, ymax - to)
        step <- diff(pretty(c(0, visible_span), n = 7))[1]
        if (isTRUE(align_top) && is.finite(step) && step > 0) {
          end_grid <- ceiling(graph_tick_grid_indices(ymax, step))
          first_above_cut <- floor(graph_tick_grid_indices(to, step)) + 1
          target <- max(end_grid, first_above_cut) * step
          if (is.finite(target) && target > to) axis$max <- max(ymax, target)
        }
      }
      # Generate each window from the same origin without allocating ticks
      # for long hidden intervals between narrow visible sections.
      lower <- manual_y_break_values(ymin, from, step)
      upper <- manual_y_break_values(to, axis$max, step)
      if (is.numeric(lower) && is.numeric(upper)) {
        axis$ticks <- c(lower, upper)
      }
    }
  }
  axis
}

# Source IDs belong to the containing registry key. Packaged records need not
# carry GraphState or a render revision; geometry and frozen SVG are sufficient.
valid_graph_preview_record <- function(rec) {
  positive_scalar <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  is.list(rec) && is.character(rec$svg) && length(rec$svg) == 1L &&
    !is.na(rec$svg) && nzchar(rec$svg) && grepl("<svg\\b", rec$svg, perl = TRUE) &&
    is.list(rec$meta) && positive_scalar(rec$meta$width) && positive_scalar(rec$meta$height)
}
