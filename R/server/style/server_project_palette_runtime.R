  # Read-only, request-time Project colour palette. Colour selection is handled by
  # the existing browser control input paths: no GraphState colour links.
  project_palette_current_colors <- function() {
    meta <- isolate(graph_meta())
    ids <- as.character(meta$id %||% character(0))
    states <- lapply(ids, function(id) if (cache_has(id)) cache_get(id) else NULL)
    # Figure-owned editable snapshots can differ from source GraphState.  Only
    # consider Graphs actually placed in Figure, not dormant/unused snapshots.
    figure_ids <- tryCatch(figure_main_panel_source_ids(), error = function(e) character(0))
    figure_states <- isolate(figure_edit_states())
    figure_ids <- intersect(figure_ids, names(figure_states) %||% character(0))
    project_palette_all_colors(states, isolate(project_palette_imported()),
      figure_states[figure_ids])
  }

  observeEvent(input$project_palette_request, {
    session$sendCustomMessage("project-palette-choices",
      list(colors = project_palette_current_colors()))
  }, ignoreInit = TRUE)

  output$project_palette_summary <- renderUI({
    project_palette_imported()
    graph_state_cache()
    figure_edit_states()
    figure_layout_state()
    cols <- project_palette_current_colors()
    div(class = "project-palette-swatches", lapply(cols, function(hex) {
      tags$span(title = hex, `aria-label` = hex,
        style = paste0("display:inline-block;width:27px;height:27px;border:1px solid #999;border-radius:4px;background:", hex, ";"))
    }))
  })

  observeEvent(input$project_palette_manage, {
    showModal(modalDialog(
      title = "Projectの色",
      size = "m", easyClose = TRUE,
      tags$p("黒・白、GraphとFigureで使っている色、読み込んだパレットを重複なしで表示します。"),
      uiOutput("project_palette_summary"),
      tags$hr(),
      fileInput("project_palette_import_file", "パレットJSONを読み込む", accept = ".json"),
      downloadButton("project_palette_export", "パレットを書き出す"),
      footer = modalButton("閉じる")
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$project_palette_import_file, {
    fi <- input$project_palette_import_file
    if (is.null(fi) || !is.character(fi$datapath) || !file.exists(fi$datapath)) return()
    vals <- tryCatch(project_palette_read_json(fi$datapath), error = function(e) e)
    if (inherits(vals, "error")) {
      showNotification(paste0("パレットを読み込めません: ", conditionMessage(vals)), type = "error")
      return()
    }
    current <- isolate(project_palette_imported())
    project_palette_imported(project_palette_normalize_colors(c(current, vals)))
    showNotification(paste0(length(vals), " 色をパレットに読み込みました。"), type = "message")
  }, ignoreInit = TRUE)

  output$project_palette_export <- downloadHandler(
    filename = function() paste0("ggplot_project_palette_", Sys.Date(), ".json"),
    content = function(file) {
      jsonlite::write_json(list(
        format = "ggplot-project-palette", version = 1L,
        colors = project_palette_current_colors()
      ), file, pretty = TRUE, auto_unbox = TRUE)
    },
    contentType = "application/json"
  )

  # A separate read-only parser; NEVER call read_project_file() here (it owns
  # replacement, Figure preview queues, Project locks and progress state).
  graph_import_read_project <- function(path) {
    if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size > 200 * 1024 * 1024) {
      stop("Projectファイルを読み取れません、または大きすぎます。")
    }
    members <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL)
    if (is.data.frame(members)) {
      member <- as.character(members$Name %||% character(0))
      candidates <- member[basename(member) == "project.rds" &
        !grepl("(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$))", member)]
      if (length(candidates) != 1L) stop("project.rds が一意に見つかりません。")
      entry_size <- suppressWarnings(as.numeric(members$Length[match(candidates[[1]], member)]))
      if (is.finite(entry_size) && entry_size > 200 * 1024 * 1024) {
        stop("project.rds が大きすぎます。")
      }
      # project.rds is written by write_project_package() with gzip compression.
      # readRDS(unz(...)) does not automatically decompress that inner RDS;
      # it fails with "unknown input format" even for valid .ggplotpack files.
      # Extract ONLY project.rds into a private temporary directory and let
      # readRDS(filename) handle the RDS compression as in normal Project load.
      extract_dir <- tempfile("ggplot_graph_import_")
      dir.create(extract_dir, recursive = TRUE, showWarnings = FALSE)
      on.exit(unlink(extract_dir, recursive = TRUE, force = TRUE), add = TRUE)
      extracted <- utils::unzip(path, files = candidates[[1]], exdir = extract_dir)
      project_file <- file.path(extract_dir, candidates[[1]])
      if (!file.exists(project_file) ||
          !length(extracted) ||
          is.na(file.info(project_file)$size) ||
          file.info(project_file)$size > 200 * 1024 * 1024) {
        stop("project.rds を一時展開できませんでした。")
      }
      cfg <- readRDS(project_file)
    } else {
      cfg <- readRDS(path)
    }
    if (!is.list(cfg)) stop("Projectの形式が正しくありません。")
    entries <- cfg$graphs
    if (is.null(entries) || !length(entries)) {
      entries <- list(old_graph_1 = list(name = "Graph 1", state = cfg))
    }
    if (!is.list(entries) || length(entries) > 100L) stop("Graph一覧が不正か、多すぎます。")
    ids <- names(entries)
    if (is.null(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) ids <- paste0("import_", seq_along(entries))
    names(entries) <- ids
    if (!all(vapply(entries, function(e) is.list(e) && is.list(e$state %||% e), logical(1)))) {
      stop("GraphStateを読み取れません。")
    }
    list(entries = entries, shared_style = shared_style_normalize_library((cfg$shared_style %||% list())$library %||% NULL))
  }

  graph_import_pending <- reactiveVal(NULL)
  graph_import_dialog <- function(show_choices = FALSE) {
    pending <- isolate(graph_import_pending())
    modalDialog(
      title = "別ProjectからGraphを取り込む",
      size = "m", easyClose = TRUE,
      tags$p(class = "help-block", "現在のProjectは置き換えません。データ、Mapping、Style、Statisticsの設定を持つGraphStateだけを独立して追加します。"),
      fileInput("graph_import_file", "取り込み元Project (.ggplotpack)", accept = c(".ggplotpack", ".ggplotproj")),
      if (isTRUE(show_choices) && is.list(pending) && length(pending$entries)) {
        entry_labels <- vapply(pending$entries, function(e) as.character(e$name %||% "Graph")[1], character(1))
        checkboxGroupInput("graph_import_graph_ids", "取り込むGraph", choices =
          stats::setNames(names(pending$entries), entry_labels), selected = character(0))
      },
      footer = tagList(
        if (isTRUE(show_choices)) actionButton("graph_import_confirm", "選択したGraphを追加", class = "btn-primary"),
        modalButton("閉じる")
      )
    )
  }

  observeEvent(input$graph_import_open, {
    graph_import_pending(NULL)
    showModal(graph_import_dialog(FALSE))
  }, ignoreInit = TRUE)

  observeEvent(input$graph_import_file, {
    fi <- input$graph_import_file
    if (is.null(fi) || !file.exists(fi$datapath)) return()
    read <- tryCatch(graph_import_read_project(fi$datapath), error = function(e) e)
    if (inherits(read, "error")) {
      graph_import_pending(NULL)
      showNotification(paste0("Graphの取り込み元を読めません: ", conditionMessage(read)), type = "error", duration = 8)
      return()
    }
    graph_import_pending(read)
    showModal(graph_import_dialog(TRUE))
  }, ignoreInit = TRUE)

  observeEvent(input$graph_import_confirm, {
    pending <- isolate(graph_import_pending())
    if (!is.list(pending) || !length(pending$entries)) return()
    ids <- intersect(as.character(input$graph_import_graph_ids %||% character(0)), names(pending$entries))
    if (!length(ids)) {
      showNotification("取り込むGraphを選択してください。", type = "warning")
      return()
    }
    if (isTRUE(isolate(project_load_locked())) || isTRUE(isolate(graph_single_editor_loading()))) {
      showNotification("Graphの切替またはProject読込完了後に取り込んでください。", type = "warning")
      return()
    }
    owner <- graph_single_owner()
    if (nzchar(owner) && graph_single_ready(owner)) graph_single_commit("before-project-graph-import")
    imported <- character(0)
    lib <- pending$shared_style
    for (old_id in ids) {
      ent <- pending$entries[[old_id]]
      st <- ent$state %||% ent
      st <- tryCatch({
        st <- shared_style_normalize_graph_state(st)
        st <- shared_style_apply_to_graph_state(st, lib)
        st$style$shared_library <- shared_style_default_binding()
        graph_state_prepare_replay_snapshot(st)
      }, error = function(e) NULL)
      if (!is.list(st)) next
      name <- as.character(ent$name %||% "Imported Graph")[1]
      if (!nzchar(name)) name <- "Imported Graph"
      occupied <- isolate(graph_meta())$name
      if (name %in% occupied) name <- paste0(name, " (imported)")
      new_id <- create_graph(name, initial_state = st, select = FALSE)
      if (!is.null(new_id)) imported <- c(imported, as.character(new_id))
    }
    if (length(imported)) {
      # Activate through the ordinary persistent Editor path, never an extra UI.
      request_graph_editor(tail(imported, 1), source = "project-graph-import", new_graph = FALSE)
      showNotification(paste0(length(imported), " Graphを追加しました。"), type = "message", duration = 5)
      removeModal()
      graph_import_pending(NULL)
    } else {
      showNotification("Graphを取り込めませんでした。", type = "error", duration = 6)
    }
  }, ignoreInit = TRUE)
