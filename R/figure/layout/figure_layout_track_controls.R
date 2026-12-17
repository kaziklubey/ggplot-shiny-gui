# R/figure/layout/figure_layout_track_controls.R — Figure-wide Fixed track controls
# shared column ratios have one UI owner in the top-level Layout card.

figure_shared_column_ratio_controls <- function(layout, column_scope = "shared", selected_row = 1L) {
  column_scope <- figure_normalize_column_scope(column_scope)
  is_row <- identical(column_scope, "row")
  rr <- suppressWarnings(as.integer(selected_row)[1])
  if (!is.finite(rr) || rr < 1L || rr > length(layout)) rr <- 1L
  ratios <- if (is_row) figure_row_column_ratios(layout, rr) else figure_shared_column_ratios(layout)
  if (!length(ratios)) return(NULL)

  controls <- lapply(seq_along(ratios), function(cc) {
    div(
      class = "figure-column-ratio-item",
      tags$label(class = "figure-mini-label", paste0("Col ", cc)),
      tags$input(
        type = "number",
        class = "form-control input-sm figure-column-ratio-edit",
        `data-col` = cc,
        `data-row` = if (is_row) rr else NULL,
        value = format(ratios[[cc]], trim = TRUE, scientific = FALSE),
        min = "0.1", step = "0.1",
        title = paste0("Fixed Canvasの", if (is_row) paste0("Row ", rr) else "全Row共通", " Col ", cc, " 幅比")
      )
    )
  })

  div(
    class = "figure-shared-column-ratios",
    div(
      class = "figure-shared-column-ratios-heading",
      tags$strong(if (is_row) paste0("Row ", rr, " の列幅比") else "全Row共通の列幅比"),
      tags$span(class = "text-muted", "Fixed / Row")
    ),
    div(class = "figure-shared-column-ratio-items", tagList(controls)),
    tags$span(
      class = "figure-shared-column-ratios-help",
      if (is_row) "選択したRowの比率だけを変更します。ほかのRowの列幅には影響しません。" else "列はFigure全体で共有されます。各Rowには行高さ比だけを設定します。"
    )
  )
}
