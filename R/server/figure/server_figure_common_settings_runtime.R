  # v4.0.1 — Figure Common Settings runtime.
  # Responsibilities:
  # - choose already-imported Figure GraphStates as Figure-only bulk targets;
  # - apply a compact set of frequently used appearance values in one snapshot
  # rebuild per target (rather than one rebuild per property);
  # - edit Figure-owned semantic level bindings and explicitly materialize the
  # current Shared Style Library into those frozen Figure GraphStates.
  # This runtime never seeds FigureState from GraphState and never writes GraphState.

  figure_common_available_ids <- reactive({
    figure_layout_state()
    states <- figure_edit_states()
    meta <- graph_meta()
    graph_ids <- as.character(meta$id %||% character(0))
    main_ids <- tryCatch(figure_main_panel_source_ids(), error = function(e) character(0))
    ids <- intersect(main_ids, graph_ids)
    ids[ids %in% (names(states) %||% character(0))]
  })

  figure_common_selected_ids <- reactive({
    available <- figure_common_available_ids()
    raw <- input$figure_common_target_ids
    if (is.null(raw)) return(available)
    requested <- as.character(raw %||% character(0))
    intersect(requested[nzchar(requested)], available)
  })

  figure_common_target_labels <- function(ids = figure_common_available_ids()) {
    meta <- graph_meta()
    stats::setNames(
      ids,
      vapply(ids, function(id) {
        hit <- which(as.character(meta$id) == id)
        nm <- if (length(hit)) as.character(meta$name[hit[[1]]]) else id
        nm
      }, character(1))
    )
  }

  output$figure_common_target_selector <- renderUI({
    ids <- figure_common_available_ids()
    if (!length(ids)) {
      return(tags$div(
        class = "figure-common-empty",
        "Figureへ読み込み済みのGraphがありません。Graph Sourcesから先に読み込んでください。"
      ))
    }
    labels <- figure_common_target_labels(ids)
    raw_current <- isolate(input$figure_common_target_ids)
    current <- if (is.null(raw_current)) ids else intersect(as.character(raw_current %||% character(0)), ids)
    tagList(
      div(
        class = "figure-common-target-toolbar",
        actionButton("figure_common_targets_all", "すべて選択", class = "btn-sm btn-default"),
        actionButton("figure_common_targets_none", "すべて解除", class = "btn-sm btn-default"),
        tags$span(
          class = "text-muted figure-common-target-count",
          paste0(length(current), " / ", length(ids), " Graph")
        )
      ),
      checkboxGroupInput(
        "figure_common_target_ids", NULL,
        choices = labels, selected = current, inline = TRUE
      )
    )
  })

  observeEvent(input$figure_common_targets_all, {
    ids <- isolate(figure_common_available_ids())
    updateCheckboxGroupInput(session, "figure_common_target_ids", selected = ids)
  }, ignoreInit = TRUE)

  observeEvent(input$figure_common_targets_none, {
    updateCheckboxGroupInput(session, "figure_common_target_ids", selected = character(0))
  }, ignoreInit = TRUE)

  output$figure_common_modal_target_summary <- renderUI({
    ids <- figure_common_selected_ids()
    if (!length(ids)) return(tags$span(class = "text-muted", "対象なし"))
    labels <- figure_common_target_labels(ids)
    div(
      class = "figure-common-modal-target-chips",
      lapply(seq_along(ids), function(i) tags$span(class = "figure-common-target-chip", names(labels)[[i]]))
    )
  })

  observeEvent(input$figure_common_open_color_batch, {
    showModal(figureColorBatchModalUI())
  }, ignoreInit = TRUE)

  observeEvent(input$figure_common_open_advanced, {
    showModal(figureAdvancedSettingsModalUI())
  }, ignoreInit = TRUE)


  figure_common_quick_specs <- function() {
    list(
      theme = list(label = "テーマ", path = "style.appearance.theme", kind = "select"),
      font_family_mode = list(label = "フォント", path = "style.appearance.font_family_mode", kind = "font"),
      base_size = list(label = "基本文字サイズ", path = "style.appearance.base_size", kind = "number"),
      legend_text_size = list(label = "凡例文字サイズ", path = "style.appearance.legend_text_size", kind = "number"),
      point_size = list(label = "Pointサイズ", path = "style.appearance.point_size", kind = "number"),
      line_width = list(label = "Line幅", path = "style.appearance.line_width", kind = "number"),
      bar_width = list(label = "Bar幅", path = "style.appearance.bar_width", kind = "number"),
      plot_width_px = list(label = "幅 (px)", path = "style.appearance.plot_width_px", kind = "number"),
      plot_height_px = list(label = "高さ (px)", path = "style.appearance.plot_height_px", kind = "number")
    )
  }

  figure_common_value_summary <- function(states, ids, path) {
    vals <- lapply(ids, function(id) graph_settings_manager_get(states[[id]], path, NULL))
    if (!length(vals)) return(list(equal = FALSE, value = NULL, display = "—"))
    keys <- vapply(vals, function(value) {
      tryCatch(
        as.character(jsonlite::toJSON(app_json_safe_tree(value), auto_unbox = TRUE, null = "null", na = "string", digits = NA)),
        error = function(e) paste0(typeof(value), ":", paste(as.character(value %||% ""), collapse = "|"))
      )
    }, character(1))
    equal <- length(unique(keys)) == 1L
    value <- if (equal) vals[[1]] else NULL
    list(
      equal = equal,
      value = value,
      display = if (equal) graph_settings_manager_scalar(value) else "Mixed"
    )
  }

  output$figure_common_quick_controls <- renderUI({
    states <- figure_edit_states()
    ids <- figure_common_selected_ids()
    if (!length(ids)) return(tags$div(class = "figure-common-empty", "対象Graphを選択してください。"))
    specs <- figure_common_quick_specs()
    summaries <- lapply(specs, function(spec) figure_common_value_summary(states, ids, spec$path))

    quick_numeric <- function(key, spec) {
      sm <- summaries[[key]]
      value <- if (isTRUE(sm$equal) && !is.null(sm$value) && length(sm$value)) {
        format(as.numeric(sm$value[[1]]), trim = TRUE, scientific = FALSE)
      } else ""
      div(
        class = "figure-common-field",
        textInput(
          paste0("figure_common_quick_", key),
          spec$label,
          value = value,
          placeholder = if (isTRUE(sm$equal)) "" else "Mixed"
        )
      )
    }

    theme_sm <- summaries$theme
    theme_value <- if (isTRUE(theme_sm$equal)) as.character(theme_sm$value %||% "")[1] else ""
    font_sm <- summaries$font_family_mode
    font_value <- if (isTRUE(font_sm$equal)) as.character(font_sm$value %||% "")[1] else ""
    font_custom_sm <- figure_common_value_summary(states, ids, "style.appearance.font_family_custom")
    font_custom_value <- if (isTRUE(font_custom_sm$equal)) as.character(font_custom_sm$value %||% "")[1] else ""

    tagList(
      div(
        class = "figure-common-quick-card-grid",
        div(
          class = "figure-common-quick-card",
          div(class = "figure-common-quick-card-title", "文字"),
          div(
            class = "figure-common-quick-grid",
            div(
              class = "figure-common-field",
              selectInput(
                "figure_common_quick_theme", "テーマ",
                choices = c("— 変更しない —" = "", "classic" = "classic", "bw" = "bw", "minimal" = "minimal", "gray" = "gray"),
                selected = if (theme_value %in% c("classic", "bw", "minimal", "gray")) theme_value else ""
              )
            ),
            div(
              class = "figure-common-field",
              selectizeInput(
                "figure_common_quick_font_family_mode", "フォント",
                choices = c("— 変更しない / Mixed —" = "", app_font_choices(if (nzchar(font_value)) font_value else "sans")),
                selected = font_value,
                options = list(placeholder = "Mixed / 変更しない")
              )
            ),
            quick_numeric("base_size", specs$base_size),
            quick_numeric("legend_text_size", specs$legend_text_size)
          )
        ),
        div(
          class = "figure-common-quick-card",
          div(class = "figure-common-quick-card-title", "線・点・バー"),
          div(
            class = "figure-common-quick-grid",
            quick_numeric("point_size", specs$point_size),
            quick_numeric("line_width", specs$line_width),
            quick_numeric("bar_width", specs$bar_width)
          )
        ),
        div(
          class = "figure-common-quick-card",
          div(class = "figure-common-quick-card-title", "Graphサイズ"),
          div(
            class = "figure-common-quick-grid",
            quick_numeric("plot_width_px", specs$plot_width_px),
            quick_numeric("plot_height_px", specs$plot_height_px)
          )
        )
      ),
      conditionalPanel(
        condition = "input.figure_common_quick_font_family_mode == 'custom'",
        div(
          class = "figure-common-custom-font",
          textInput(
            "figure_common_quick_font_family_custom", "フォント名",
            value = font_custom_value,
            placeholder = if (isTRUE(font_custom_sm$equal)) "例: Calibri, Helvetica, Noto Sans JP" else "Mixed"
          )
        )
      )
    )
  })


  figure_common_collect_quick_patch <- function() {
    specs <- figure_common_quick_specs()
    ids <- isolate(figure_common_selected_ids())
    states <- isolate(figure_edit_states())
    values <- list(
      theme = input$figure_common_quick_theme,
      font_family_mode = input$figure_common_quick_font_family_mode,
      base_size = input$figure_common_quick_base_size,
      legend_text_size = input$figure_common_quick_legend_text_size,
      point_size = input$figure_common_quick_point_size,
      line_width = input$figure_common_quick_line_width,
      bar_width = input$figure_common_quick_bar_width,
      plot_width_px = input$figure_common_quick_plot_width_px,
      plot_height_px = input$figure_common_quick_plot_height_px
    )
    patch <- list()
    errors <- character(0)
    already_equal <- function(path, value) {
      value_equal <- function(current, requested) {
        if (is.numeric(current) && length(current) && is.numeric(requested) && length(requested)) {
          a <- suppressWarnings(as.numeric(current[[1]]))
          b <- suppressWarnings(as.numeric(requested[[1]]))
          return(is.finite(a) && is.finite(b) && identical(a, b))
        }
        identical(current, requested)
      }
      length(ids) > 0L && all(vapply(ids, function(id) {
        st <- states[[id]]
        is.list(st) && value_equal(graph_settings_manager_get(st, path, NULL), value)
      }, logical(1)))
    }

    for (key in names(values)) {
      raw <- values[[key]]
      if (is.null(raw) || !nzchar(trimws(as.character(raw)[1]))) next
      spec <- specs[[key]]
      rec <- graph_settings_manager_row_for_path(spec$path)
      normalized <- graph_settings_manager_normalize_input_value(rec, raw)
      if (!isTRUE(normalized$ok)) {
        errors <- c(errors, paste0(spec$label, ": ", normalized$message %||% "値が不正です。"))
      } else if (!already_equal(spec$path, normalized$value)) {
        patch[[spec$path]] <- normalized$value
      }
    }

    font_mode <- as.character(values$font_family_mode %||% "")[1]
    custom <- trimws(as.character(input$figure_common_quick_font_family_custom %||% "")[1])
    mode_changes_to_custom <- identical(font_mode, "custom") &&
      !already_equal("style.appearance.font_family_mode", "custom")
    if (mode_changes_to_custom && !nzchar(custom)) {
      errors <- c(errors, "フォント名を入力してください。")
    }
    if (nzchar(custom) && !already_equal("style.appearance.font_family_custom", custom)) {
      patch[["style.appearance.font_family_custom"]] <- custom
    }
    list(patch = patch, errors = errors)
  }

  figure_common_commit_states <- function(states, ids, reason) {
    ids <- unique(as.character(ids %||% character(0)))
    ids <- ids[nzchar(ids)]
    changed <- character(0)
    queued <- character(0)
    for (id in ids) {
      new <- states[[id]]
      if (!is.list(new)) next
      old <- isolate(figure_edit_states())[[id]]
      if (identical(old, new)) next
      store_figure_edit_state(id, new, reason = reason)
      changed <- c(changed, id)
      if (exists("cancel_figure_source_snapshot_jobs", mode = "function", inherits = TRUE)) {
        cancel_figure_source_snapshot_jobs(id, reason = paste0(reason, "-replace"))
      }
      rev <- request_figure_source_snapshot(
        id,
        reason = reason,
        import_editor_state = FALSE,
        state_override = new,
        target_type = "main"
      )
      rev_num <- suppressWarnings(as.integer(rev %||% NA_integer_)[1])
      if (!identical(rev, FALSE) && is.finite(rev_num) && rev_num > 0L) queued <- c(queued, id)
    }
    changed <- unique(changed)
    queued <- unique(queued)
    if (length(queued)) graph_settings_manager_reload_visible_figure_editor(queued, reason)
    list(changed = changed, queued = queued)
  }

  observeEvent(input$figure_common_quick_apply, {
    ids <- isolate(figure_common_selected_ids())
    if (!length(ids)) {
      showNotification("対象Graphを選択してください。", type = "warning")
      return()
    }
    collected <- figure_common_collect_quick_patch()
    if (length(collected$errors)) {
      showNotification(paste(collected$errors, collapse = " / "), type = "warning", duration = 6)
      return()
    }
    if (!length(collected$patch)) {
      showNotification("変更する項目を入力してください。", type = "message", duration = 2)
      return()
    }

    states <- isolate(figure_edit_states())
    for (id in ids) {
      st <- states[[id]]
      if (!is.list(st)) next
      for (path in names(collected$patch)) {
        st <- graph_settings_manager_set_path(st, path, collected$patch[[path]])
      }
      states[[id]] <- st
    }
    result <- figure_common_commit_states(states, ids, "figure-common-quick")
    diag_log(
      "FIGURE-COMMON-QUICK",
      paste0(
        "targets={", paste(ids, collapse = ","), "}",
        " paths={", paste(names(collected$patch), collapse = ","), "}",
        " changed={", paste(result$changed, collapse = ","), "}",
        " graph_state_unchanged=TRUE"
      )
    )
    showNotification(
      paste0("見た目をFigure ", length(result$changed), " Graphへ適用しました（元Graphは変更していません）。"),
      type = "message", duration = 4
    )
  }, ignoreInit = TRUE)

  # Figure-only colour operation: never binds to the old Shared Style Library.
  # List actually rendered Color/Fill levels and active combo colours.
  figure_common_color_records <- reactive({
    ids <- figure_common_selected_ids()
    states <- figure_edit_states()
    out <- list()
    for (id in ids) {
      st <- states[[id]]
      if (!is.list(st)) next
      data <- tryCatch(graph_snapshot_data(st), error = function(e) NULL)
      if (!is.data.frame(data) || !nrow(data)) next
      gn <- names(figure_common_target_labels(id))[[1]]
      specs <- list(color_style = tryCatch(graph_slot_pool_spec("color_style", st, data), error = function(e) NULL))
      if (isTRUE((st$style$appearance %||% list())$series_style_override)) {
        specs$series_style <- tryCatch(graph_slot_pool_spec("series_style", st, data), error = function(e) NULL)
      }
      # When combo override is active, show the effective combo values only.
      if (is.list(specs$series_style) && length(specs$series_style$entries)) specs$color_style <- NULL
      for (pool in names(specs)) {
        sp <- specs[[pool]]
        if (!is.list(sp) || !length(sp$entries)) next
        variable <- as.character((st$mapping %||% list())$color %||% "")[1]
        for (ent in sp$entries) {
          out[[length(out) + 1L]] <- list(
            graph_id = id, graph_name = gn, pool = pool,
            variable = variable, key = as.character(ent$key %||% "")[1],
            label = as.character(ent$label %||% ent$key %||% "")[1],
            color = as.character(ent$value %||% "")[1]
          )
        }
      }
    }
    out
  })

  output$figure_common_color_rows <- renderUI({
    recs <- figure_common_color_records()
    if (!length(recs)) return(tags$div(class = "alert alert-info", "対象Graphに色を割り当てた条件がありません。"))
    choice_names <- lapply(recs, function(x) {
      tags$span(
        tags$span(style = paste0("display:inline-block;width:15px;height:15px;vertical-align:middle;",
          "margin-right:8px;border:1px solid #777;background:", x$color, ";")),
        paste0(x$graph_name, " / ", x$label)
      )
    })
    checkboxGroupInput("figure_common_color_selected", "色を変更する群・条件",
      choiceNames = choice_names, choiceValues = as.character(seq_along(recs)), selected = character(0))
  })

  observeEvent(input$figure_common_color_all, {
    updateCheckboxGroupInput(session, "figure_common_color_selected",
      selected = as.character(seq_along(isolate(figure_common_color_records()))))
  }, ignoreInit = TRUE)
  observeEvent(input$figure_common_color_none, {
    updateCheckboxGroupInput(session, "figure_common_color_selected", selected = character(0))
  }, ignoreInit = TRUE)

  observeEvent(input$figure_common_color_apply, {
    records <- isolate(figure_common_color_records())
    chosen <- suppressWarnings(as.integer(input$figure_common_color_selected %||% character(0)))
    chosen <- unique(chosen[is.finite(chosen) & chosen >= 1L & chosen <= length(records)])
    col <- project_palette_normalize_colors(input$figure_common_color_value %||% "")
    if (!length(chosen) || length(col) != 1L) {
      showNotification("対象条件と色を選択してください。", type = "warning")
      return()
    }
    states <- isolate(figure_edit_states())
    touched <- character(0)
    for (i in chosen) {
      row <- records[[i]]
      id <- row$graph_id
      st <- states[[id]]
      if (!is.list(st)) next
      if (!is.list(st$style)) st$style <- list()
      if (identical(row$pool, "series_style")) {
        if (!is.list(st$style$series_styles)) st$style$series_styles <- list()
        if (!is.list(st$style$series_styles[[row$key]])) st$style$series_styles[[row$key]] <- list()
        st$style$series_styles[[row$key]]$color <- col[[1]]
      } else {
        if (!is.list(st$style$color_styles)) st$style$color_styles <- list()
        if (!is.list(st$style$color_styles[[row$variable]])) st$style$color_styles[[row$variable]] <- list()
        st$style$color_styles[[row$variable]][[row$key]] <- col[[1]]
      }
      # Old shared-style bindings must not silently overwrite direct edits.
      if (is.list(st$style$shared_library)) st$style$shared_library <- shared_style_default_binding()
      states[[id]] <- st
      touched <- c(touched, id)
    }
    result <- figure_common_commit_states(states, unique(touched), "figure-common-color-batch")
    showNotification(paste0("Figure内の", length(result$changed), " Graphの色を更新しました。元Graphは変更していません。"),
      type = "message", duration = 4)
  }, ignoreInit = TRUE)
