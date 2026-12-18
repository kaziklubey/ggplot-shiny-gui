# One session history. Graph keys are registry IDs; v4.30 has one independently
# authored Figure per Project. No object here belongs to the save schema.
history_stacks <- edit_history(30L)
history_revision <- reactiveVal(0L)
figure_history_baseline <- NULL
figure_history_active <- FALSE
figure_history_editor_ids <- character()
figure_history_replay <- FALSE

history_touch <- function() history_revision(isolate(history_revision()) + 1L)
history_graph_key <- function(id) paste0("graph/", id)

history_graph_commit <- function(id, previous, state, source) {
  if (!is.list(previous) || isTRUE(isolate(project_load_locked())) ||
      !source %in% c("browser-working-state", "graph-single-editor", "settings-manager-direct",
                     "settings-manager-batch", "figure-editor-apply")) return(invisible(FALSE))
  # Any data/model change may derive numerous dependent settings. Do not
  # count those secondary effects as an independent appearance edit.
  model <- c("data", "data_document", "reshape", "plot_filter", "mapping", "plot")
  if (!app_state_semantically_equal(previous[intersect(model, names(previous))],
                                    state[intersect(model, names(state))])) {
    # The model is not undoable, but it does branch away from pending Redo.
    # Undo deltas apply only where their expected authored value still matches.
    if (history_stacks$discard_future(history_graph_key(id))) history_touch()
    return(invisible(FALSE))
  }
  edit <- graph_history_delta(previous, state)
  if (history_stacks$record(history_graph_key(id), edit)) history_touch()
}

history_graph_nonundoable_transition <- function(id, source) {
  if (!source %in% c("data-document", "plot-filter")) return(invisible(FALSE))
  if (history_stacks$discard_future(history_graph_key(id))) history_touch()
}

history_clear_figure <- function() {
  history_stacks$drop("figure")
  figure_history_baseline <<- NULL
  figure_history_active <<- FALSE
  figure_history_editor_ids <<- character()
  history_touch()
}

history_clear_project <- function() {
  history_stacks$reset()
  history_clear_figure()
}

history_note_figure_editor <- function(id, reason, previous, state) {
  if (!identical(reason, "figure-single-editor") &&
      !identical(reason, "single-editor-switch") &&
      !startsWith(reason, "figure-common-") &&
      !identical(reason, "settings-manager-figure-value")) return(invisible(NULL))
  if (is.list(previous) && length(graph_history_delta(previous, state))) {
    figure_history_editor_ids <<- union(figure_history_editor_ids, id)
  }
}

figure_history_values <- function() {
  seed <- figure_control_restore_seed()
  controls <- if (is.list(seed)) seed else list(
    width = figure_requested_width(), height = figure_requested_height(),
    gap_x = figure_requested_gap_x(), gap_y = figure_requested_gap_y(),
    mode = figure_requested_size_mode(), basis = figure_requested_size_basis(),
    title_align = figure_requested_title_align(), layout_mode = figure_requested_layout_mode(),
    autofit_policy = figure_requested_autofit_policy(), free_padding = figure_requested_free_padding(),
    column_scope = figure_requested_column_scope(), row_align = figure_requested_row_align()
  )
  overrides <- figure_override_drafts()
  # Creation of a default owner record is derived workspace initialization.
  if (length(overrides)) {
    default <- vapply(names(overrides), function(id) {
      app_state_semantically_equal(overrides[[id]], figure_default_override(id))
    }, logical(1))
    overrides <- overrides[!default]
  }
  list(layout = figure_layout_state(), annotations = figure_annotations(),
       overrides = overrides, controls = controls, assets = figure_external_assets(),
       editors = lapply(figure_edit_states(), graph_history_values))
}

# Observe committed Figure model values after all normal-priority transition
# observers. A batch across multiple panels and its derived label/layout updates
# land as one edit. Browser drag previews do not publish model values.
observe({
  active <- isTRUE(figure_workspace_active()) && !isTRUE(project_load_locked())
  value <- figure_history_values()
  previous <- figure_history_baseline
  if (active && figure_history_active && !figure_history_replay && is.list(previous)) {
    ids <- intersect(figure_history_editor_ids, intersect(names(previous$editors), names(value$editors)))
    old <- previous; new <- value
    old$editors <- previous$editors[ids]; new$editors <- value$editors[ids]
    if (history_stacks$record("figure", edit_history_delta(old, new))) history_touch()
  }
  figure_history_baseline <<- value
  figure_history_active <<- active
  figure_history_editor_ids <<- character()
  figure_history_replay <<- FALSE
}, priority = -900)

history_figure_apply <- function(edit, direction) {
  old <- isolate(figure_history_values())
  state <- edit_history_apply(old, edit, direction)
  if (app_state_semantically_equal(old, state)) return(invisible(FALSE))
  figure_history_replay <<- TRUE
  if (!app_state_semantically_equal(old$assets, state$assets)) figure_external_assets(state$assets)
  if (!app_state_semantically_equal(old$layout, state$layout)) {
    st <- figure_reindex_layout(state$layout)
    figure_layout_state(st)
    selected <- isolate(figure_selected_graph())
    key <- if (nzchar(selected)) figure_layout_key_for_source(st, selected) else ""
    if (!nzchar(key)) selected <- ""
    figure_selected_panel_key(key)
    figure_selected_graph(selected)
    row <- figure_layout_key_position(st, key)$row %||% 1L
    if (is.finite(row)) figure_selected_row(as.integer(row))
    bump_figure_layout_ui()
  }
  if (!app_state_semantically_equal(old$annotations, state$annotations)) figure_annotations(state$annotations)
  if (!app_state_semantically_equal(old$overrides, state$overrides)) figure_override_drafts(state$overrides)
  if (!app_state_semantically_equal(old$controls, state$controls)) {
    figure_control_restore_seed(state$controls)
    for (item in c("canvas_width", "canvas_height", "gap_x", "gap_y")) {
      key <- sub("^canvas_", "", item)
      updateNumericInput(session, paste0("figure_", item), value = state$controls[[key]])
    }
    for (item in c("size_mode", "size_basis", "title_align", "layout_mode",
                   "column_scope", "row_align", "autofit_policy")) {
      key <- sub("^size_", "", item)
      updateSelectInput(session, paste0("figure_", item), selected = state$controls[[key]])
    }
    figure_requested_autofit_policy(state$controls$autofit_policy)
    figure_requested_free_padding(state$controls$free_padding)
  }
  changed_ids <- names(state$editors)[vapply(names(state$editors), function(id) {
    !app_state_semantically_equal(old$editors[[id]], state$editors[[id]])
  }, logical(1))]
  if (length(changed_ids)) {
    states <- isolate(figure_edit_states())
    for (id in intersect(names(states), changed_ids)) {
      for (key in names(state$editors[[id]])) states[[id]][key] <- state$editors[[id]][key]
    }
    # Reuse the existing Figure-only one-operation materialization service.
    figure_common_commit_states(states, changed_ids, "undo-redo")
  }
  sync_figure_inspector()
  figure_geometry_revision(isolate(figure_geometry_revision()) + 1L)
  session$onFlushed(function() {
    send_figure_browser_selection(isolate(figure_selected_panel_key()))
  }, once = TRUE)
  invisible(TRUE)
}

history_current_key <- function() {
  if (isTRUE(project_load_locked())) return("")
  tab <- as.character(input$workspace_main_tab %||% "")[1]
  if (identical(tab, "figure_workspace")) {
    if (!isTRUE(figure_workspace_active()) || isTRUE(figure_single_editor_loading())) return("")
    return("figure")
  }
  if (!identical(tab, "graph_workspace")) return("")
  # Read reactive owners here even when a render is not currently ready.
  id <- editing_graph_id()
  if (!nzchar(id) || !identical(id, active_graph()) || !identical(graph_single_editor_mode(), "READY") ||
      isTRUE(graph_single_editor_loading())) return("")
  history_graph_key(id)
}

observe({
  history_revision()
  key <- history_current_key()
  session$sendCustomMessage("editor-history-state", list(
    undo = nzchar(key) && history_stacks$has(key, "undo"),
    redo = nzchar(key) && history_stacks$has(key, "redo"),
    key = key
  ))
})

observeEvent(input$editor_history_action, {
  req_now <- input$editor_history_action
  direction <- if (is.list(req_now)) req_now$direction %||% "" else req_now
  if (!direction %in% c("undo", "redo")) return()
  key <- isolate(history_current_key())
  if (!nzchar(key) || (is.list(req_now) && !identical(req_now$key, key))) return()
  edit <- history_stacks$peek(key, direction)
  if (is.null(edit)) return()
  if (identical(key, "figure")) {
    history_figure_apply(edit, direction)
  } else {
    id <- sub("^graph/", "", key)
    if (!cache_has(id)) return()
    cur <- cache_get(id)
    state <- edit_history_apply(cur, edit, direction)
    result <- graph_settings_manager_commit_exact(id, state, source = "undo-redo")
    # Even a currently non-rendering value must rehydrate the bound controls.
    if (isTRUE(result$changed)) graph_settings_manager_finalize_graph_changes(id, reason = "undo-redo")
  }
  history_stacks$move(key, direction)
  history_touch()
}, ignoreInit = TRUE)
