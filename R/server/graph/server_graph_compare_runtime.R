# One live Editor and up to two read-only peers. This workspace view neither
# writes GraphState nor consults graph type, mapping, or condition counts.
graph_compare_selection <- reactiveVal(list(owner = "", peers = character()))
graph_compare_preview_cache <- new.env(parent = emptyenv())

observeEvent(list(active_graph(), graph_meta()), {
  if (isTRUE(project_load_locked())) return()
  owner <- active_graph()
  ids <- as.character(graph_meta()$id)
  sel <- graph_compare_selection()
  peers <- sel$peers
  # If a selected peer becomes the Editor through a normal Graph tab switch,
  # swap it with the former owner so the same plots stay visible.
  if (!identical(owner, sel$owner) && owner %in% peers) peers[peers == owner] <- sel$owner
  graph_compare_selection(list(owner = owner, peers = intersect(setdiff(peers, owner), ids)))
}, priority = 100)

observeEvent(input$graph_compare_pick, {
  event <- input$graph_compare_pick
  if (!is.list(event) || isTRUE(project_load_locked())) return()
  sel <- graph_compare_selection()
  if (!identical(event$owner, sel$owner) || !identical(sel$owner, active_graph())) return()
  ids <- intersect(setdiff(as.character(unlist(event$ids, use.names = FALSE)), sel$owner),
                   as.character(graph_meta()$id))
  if (length(ids) <= 2L) graph_compare_selection(list(owner = sel$owner, peers = ids))
}, ignoreInit = TRUE)

observeEvent(project_load_locked(), {
  if (!isTRUE(project_load_locked())) {
    # A newly loaded Project can reuse the same Graph IDs as the old Project.
    # Reattach the owner, never the old Project's comparison selection.
    sel <- graph_compare_selection()
    graph_compare_selection(list(owner = active_graph(), peers = sel$peers))
    return()
  }
  graph_compare_selection(list(owner = "", peers = character()))
  rm(list = ls(graph_compare_preview_cache, all.names = TRUE), envir = graph_compare_preview_cache)
  session$sendCustomMessage("graph-compare-reset", TRUE)
})

output$graph_compare_setup <- renderUI({
  meta <- graph_meta()
  sel <- graph_compare_selection()
  if (!sel$owner %in% meta$id) return(NULL)
  others <- meta[meta$id != sel$owner, , drop = FALSE]
  tagList(
    if (!nrow(others)) tags$p("グラフをもう1枚作成すると比較できます。")
    else tags$div(id = "graph_compare_ids", role = "group",
      `aria-label` = "比較先（最大2枚）", `data-compare-owner` = sel$owner,
      tags$strong("比較先（最大2枚）"),
      tags$div(class = "graph-compare-choices", lapply(seq_len(nrow(others)), function(i) {
        id <- others$id[[i]]
        selected <- id %in% sel$peers
        tags$label(class = "checkbox-inline",
          tags$input(type = "checkbox", value = id,
            checked = if (selected) NA else NULL,
            disabled = if (!selected && length(sel$peers) >= 2L) NA else NULL),
          others$name[[i]])
      }))
    )
  )
})
outputOptions(output, "graph_compare_setup", suspendWhenHidden = FALSE)

output$graph_compare_count <- renderText({
  count <- length(graph_compare_selection()$peers)
  if (count) paste0(count + 1L, "枚") else ""
})
outputOptions(output, "graph_compare_count", suspendWhenHidden = FALSE)

graph_compare_visible <- reactive({
  identical(input$workspace_main_tab, "graph_workspace") &&
    identical(input[["graph_editor_single-graph_main_tab"]] %||% "Plot", "Plot") &&
    !isTRUE(project_load_locked())
})

output$graph_compare_status <- renderUI({
  if (graph_compare_visible() && length(graph_compare_selection()$peers) &&
      isTRUE(input$graph_compare_narrow)) tags$span(role = "status", "横幅不足のため1枚表示")
})
outputOptions(output, "graph_compare_status", suspendWhenHidden = FALSE)

graph_compare_preview <- function(id, st) {
  key <- list(graph_render_state_revisions[[id]], st$annotations)
  rec <- graph_compare_preview_cache[[id]]
  if (identical(key, rec$key)) return(rec$value)
  val <- tryCatch({
    snapshot <- graph_state_export_snapshot(st)
    dims <- snapshot$meta
    svg <- figure_plot_svg_text(snapshot$plot, dims$plot_width_px,
                               dims$plot_height_px, dims$reference_res, standalone = TRUE)
    if (!nzchar(svg %||% "")) return(NULL)
    list(src = paste0("data:image/svg+xml;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(charToRaw(enc2utf8(svg))))),
         width = dims$plot_width_px, height = dims$plot_height_px)
  }, error = function(e) NULL)
  graph_compare_preview_cache[[id]] <- list(key = key, value = val)
  val
}

output$graph_compare_peers <- renderUI({
  if (!graph_compare_visible() || isTRUE(input$graph_compare_narrow)) return(NULL)
  # Keep the columns in place while the existing Editor is replayed.
  shiny::req(!isTRUE(graph_single_editor_loading()), cancelOutput = TRUE)
  sel <- graph_compare_selection()
  meta <- graph_meta()
  shiny::req(identical(sel$owner, active_graph()), cancelOutput = TRUE)
  if (!length(sel$peers) || !sel$owner %in% meta$id) return(NULL)
  registry <- graph_state_cache()
  labels <- setNames(meta$name, meta$id)
  order <- as.character(meta$id[meta$id %in% c(sel$owner, sel$peers)])
  rm(list = setdiff(ls(graph_compare_preview_cache, all.names = TRUE), order), envir = graph_compare_preview_cache)
  tagList(tags$span(hidden = NA, `data-compare-owner-order` = match(sel$owner, order),
                    `data-compare-owner-id` = sel$owner,
                    `data-compare-owner-label` = labels[[sel$owner]]),
    lapply(setdiff(order, sel$owner), function(id) {
      rec <- graph_compare_preview(id, registry[[id]]$state)
      tags$div(class = "graph-compare-peer", style = paste0("order:", match(id, order)),
        `data-compare-graph-id` = id,
        tags$div(class = "graph-compare-peer-label", labels[[id]]),
        if (is.list(rec)) tags$div(class = "graph-compare-peer-scroll",
          tags$button(
            type = "button", class = "graph-compare-activate",
            title = paste0(labels[[id]], " を編集"), `aria-label` = paste0(labels[[id]], " を編集"),
            tags$img(src = rec$src, alt = "", `data-native-width` = rec$width, `data-native-height` = rec$height)
          ))
        else tags$p("このグラフを表示できません。"))
    }))
})
outputOptions(output, "graph_compare_peers", suspendWhenHidden = FALSE)
