  # Local-only session coordinator. Project packages and the canonical
  # restore transaction remain owned by server_project_io_runtime.R.
  project_recovery_register_manual_payload <- function(file, project) invisible(NULL)
  project_recovery_accept_manual_receipt <- function(receipt) invisible(NULL)
  project_recovery_prepare_project_load <- function(recovering) invisible(NULL)
  project_recovery_close_project <- function() invisible(NULL)

  if (project_recovery_local()) local({
    root <- project_recovery_root()
    diag_log("PROJECT-RECOVERY", "local coordinator enabled")
    session_key <- project_recovery_nonce()
    scope <- new.env(parent = emptyenv())
    scope$project <- NULL
    scope$latest <- NULL
    scope$clean <- NULL
    scope$draft <- NULL
    scope$pending_since <- NULL
    scope$changed_at <- NULL
    scope$receipts <- list()
    scope$offered <- FALSE
    scope$warning <- FALSE
    scope$offer <- list()
    scope$restored <- NULL
    scope$owned_stems <- character()

    current_stem <- function(project_id) {
      if (!is.null(scope$restored) && identical(scope$restored_project, project_id)) {
        return(project_recovery_stem(scope$restored$path))
      }
      paste("draft", session_key, project_id, sep = "_")
    }
    claim_stem <- function(stem) {
      assign(stem, TRUE, envir = project_recovery_live_writers)
      scope$owned_stems <- union(scope$owned_stems, stem)
    }

    content <- function(proj) {
      # Graph selection alone should not start a save. Keep it in the pack
      # so recovery selects the graph the user was editing when it was saved.
      proj$active_graph <- NULL
      proj$project_uuid <- NULL
      for (id in names(proj$graphs)) {
        proj$graphs[[id]]$state$ui_snapshot <- NULL
      }
      proj
    }
    equal <- function(a, b) app_state_semantically_equal(a, b)

    same_saved_edit <- function(draft, saved, renamed) {
      if (is.null(draft)) return(FALSE)
      if (isTRUE(renamed)) draft$project_name <- saved$project_name
      equal(draft, saved)
    }

    # The manual save receiver credits only a confirmed browser write of these
    # exact bytes. Legacy download fallback has no write acknowledgement and
    # intentionally never removes a recovery draft.
    project_recovery_register_manual_payload <<- function(file, project) {
      current <- isolate(project_uuid())
      tryCatch({
        sha <- digest::digest(file = file, algo = "sha256")
        saved_state <- content(project)
        renamed <- !identical(project$project_uuid, current)
        scope$receipts[[sha]] <- list(
          current = current, saved = project$project_uuid, state = saved_state,
          files = if (identical(scope$draft$project, current) &&
                      same_saved_edit(scope$draft$state, saved_state, renamed))
            scope$draft$files else character(),
          restored = if (identical(scope$restored_project, current)) scope$restored else NULL
        )
        scope$receipts <- tail(scope$receipts, 4L)
      }, error = function(e) invisible(NULL))
    }
    project_recovery_accept_manual_receipt <<- function(receipt) {
      receipt <- as.character(receipt %||% "")[1]
      if (!isTRUE(nzchar(receipt))) return(invisible(NULL))
      saved <- scope$receipts[[receipt]]
      scope$receipts[[receipt]] <- NULL
      if (is.null(saved) || !identical(saved$current, isolate(project_uuid()))) return(invisible(NULL))

      # Delete exact, immutable generations only. If a newer generation now
      # exists in the same slot it is untouched. A normal Save As can change
      # the UUID; there is no transfer of a stale file handle.
      if (length(saved$files)) unlink(saved$files)
      live <- content(build_project(settle = FALSE, use_save_overrides = FALSE))
      scope$project <- saved$saved
      scope$latest <- live
      scope$clean <- saved$state
      if (equal(saved$state, live)) {
        if (!is.null(saved$restored)) unlink(saved$restored$files)
        scope$restored <- NULL
        scope$restored_project <- NULL
        scope$pending_since <- NULL
        scope$changed_at <- NULL
      } else if (identical(scope$draft$project, saved$saved) &&
                 equal(scope$draft$state, live) && any(file.exists(scope$draft$files))) {
        # The newer revision already reached disk while the old manual save
        # was in progress. Do not write a redundant generation on this ACK.
        scope$clean <- live
        scope$pending_since <- NULL
        scope$changed_at <- NULL
      } else {
        # Edits made while the browser was writing a Save As belong to the
        # newly saved Project; the UUID change must not mark them clean.
        scope$changed_at <- Sys.time()
        if (is.null(scope$pending_since)) scope$pending_since <- scope$changed_at
      }
      invisible(TRUE)
    }

    project_recovery_prepare_project_load <<- function(recovering) {
      scope$project <- NULL
      scope$latest <- NULL
      scope$clean <- NULL
      scope$draft <- NULL
      scope$pending_since <- NULL
      scope$changed_at <- NULL
      scope$receipts <- list()
      if (!isTRUE(recovering)) {
        scope$restored <- NULL
        scope$restored_project <- NULL
      }
    }

    project_recovery_close_project <<- function() {
      scope$closed <- TRUE
      stem <- current_stem(isolate(project_uuid()))
      unlink(project_recovery_files(root, stem))
      if (!is.null(scope$restored)) unlink(scope$restored$files)
      invisible(NULL)
    }

    tickets <- project_recovery_launch_tickets
    scope$ticket_keys <- character()
    scope$launch_ticket <- NULL
    launch_wait <- reactiveVal(NULL)
    cleanup_tickets <- function() {
      ids <- ls(envir = tickets)
      expired <- Filter(function(id) tickets[[id]]$expires < Sys.time(), ids)
      if (length(expired)) rm(list = expired, envir = tickets)
    }
    issue_ticket <- function(stem) {
      key <- digest::digest(paste(session$token, stem, project_recovery_nonce()), algo = "sha256")
      tickets[[key]] <- list(offer = scope$offer[[stem]], expires = Sys.time() + 900, status = "offered")
      scope$ticket_keys[key] <- stem
      key
    }
    selected_stems <- function() {
      unique(unname(stats::na.omit(scope$ticket_keys[as.character(input$project_recovery_choice)])))
    }
    restore_offer <- function(offer) {
      stem <- project_recovery_stem(offer$path)
      if (exists(stem, envir = project_recovery_live_writers, inherits = FALSE) ||
          !file.exists(offer$path)) {
        showNotification("下書きが見つからないか、別のウィンドウで編集中です。", type = "warning")
        return(invisible(FALSE))
      }
      if (isTRUE(load_project_path(offer$path, recovering = TRUE))) {
        scope$restored <- offer
        claim_stem(stem)
        return(invisible(TRUE))
      }
      invisible(FALSE)
    }
    present_offers <- function() {
      if (!length(scope$offer)) return(invisible(FALSE))
      cleanup_tickets()
      labels <- vapply(scope$offer, function(o) {
        paste0(if (nzchar(o$meta$name)) o$meta$name else "Project",
               "  (", format(as.POSIXct(o$meta$time, origin = "1970-01-01"), "%Y-%m-%d %H:%M:%S"), ")")
      }, character(1))
      scope$ticket_keys <- character()
      issued <- vapply(names(scope$offer), issue_ticket, character(1))
      choices <- setNames(issued, labels)
      showModal(modalDialog(
        title = "未保存の作業を復元",
        p("複数選択すると下書きごとに別ウィンドウで復元します。元のProjectは上書きしません。"),
        selectInput("project_recovery_choice", "下書き", choices = choices,
                    selected = choices[1L], multiple = TRUE),
        tags$p(id = "project_recovery_popup_notice", role = "status"),
        footer = tagList(
          actionButton("project_recovery_later", "あとで"),
          actionButton("project_recovery_discard", "選んだ1件を破棄"),
          tags$button(id = "project_recovery_new_window", type = "button", class = "btn btn-default",
                      "別窓に復元"),
          actionButton("project_recovery_restore", "復元", class = "btn-primary")
        ), easyClose = FALSE
      ))
      invisible(TRUE)
    }
    recovery_notice <- function(text) session$sendCustomMessage("project-recovery-notice", list(text = text))
    observeEvent(input$project_recovery_later, {
      launch_wait(NULL)
      removeModal()
    }, ignoreInit = TRUE)

    observeEvent(input$project_recovery_launched, {
      batch <- input$project_recovery_launched
      if (!is.list(batch)) return()
      keys <- intersect(as.character(batch$keys), names(scope$ticket_keys))
      opened <- intersect(as.character(batch$opened), keys)
      if (!length(opened)) return()
      launch_wait(list(keys = keys, opened = opened, expires = Sys.time() + 60))
    }, ignoreInit = TRUE)

    observe({
      waiting <- launch_wait()
      if (is.null(waiting)) return()
      status <- vapply(waiting$opened, function(k) tickets[[k]]$status %||% "failed", character(1))
      if (any(status %in% c("offered", "opening")) && waiting$expires > Sys.time()) {
        invalidateLater(250, session)
        return()
      }
      ok <- waiting$opened[status == "done"]
      if (length(ok)) {
        stems <- unname(scope$ticket_keys[ok])
        scope$offer[stems] <- NULL
        scope$ticket_keys <- scope$ticket_keys[!scope$ticket_keys %in% stems]
      }
      remaining <- setdiff(waiting$keys, ok)
      launch_wait(NULL)
      if (!length(remaining)) {
        removeModal()
      } else {
        session$sendCustomMessage("project-recovery-partial", list(
          remove = as.list(ok), remaining = as.list(intersect(remaining, names(scope$ticket_keys))),
          text = paste0(length(remaining), "件は復元の完了を確認できませんでした。別ウィンドウを確認し、開いていない下書きだけを選び直してください。")
        ))
      }
    }, priority = -150)

    observeEvent(input$project_recovery_discard, {
      if (!is.null(launch_wait())) {
        recovery_notice("別窓での復元結果を確認しています。完了後に選び直してください。")
        return()
      }
      keys <- selected_stems()
      if (length(keys) != 1L) {
        recovery_notice("破棄する下書きを1件だけ選んでください。")
        return()
      }
      key <- keys[[1]]
      live <- exists(key, envir = project_recovery_live_writers, inherits = FALSE)
      if (!live) {
        files <- intersect(scope$offer[[key]]$files, project_recovery_files(root, key))
        if (length(files)) unlink(files)
        if (length(files) && any(file.exists(files))) {
          recovery_notice("下書きを削除できませんでした。ファイルの書き込み権限をご確認ください。")
          return()
        }
      }
      scope$offer[[key]] <- NULL
      stale <- names(scope$ticket_keys)[scope$ticket_keys == key]
      stale <- intersect(stale, ls(envir = tickets))
      if (length(stale)) rm(list = stale, envir = tickets)
      removeModal()
      present_offers()
      if (live) showNotification("別ウィンドウで編集中の下書きは破棄しませんでした。", type = "warning")
    }, ignoreInit = TRUE)
    observeEvent(input$project_recovery_restore, {
      keys <- selected_stems()
      if (length(keys) != 1L) return()
      removeModal()
      restore_offer(scope$offer[[keys]])
    }, ignoreInit = TRUE)
    observeEvent(input$project_recovery_ticket, {
      key <- input$project_recovery_ticket
      if (!scope$offered && is.character(key) && length(key) == 1L &&
          grepl("^[a-f0-9]{64}$", key)) scope$launch_ticket <- key
    }, ignoreInit = FALSE, priority = 100)

    observeEvent(input$project_recovery_ready, {
      key <- scope$launch_ticket
      if (is.null(key) || scope$offered || !isTRUE(input$project_recovery_ready)) return()
      scope$offered <- TRUE
      cleanup_tickets()
      launch <- tickets[[key]]
      if (!is.null(launch) && identical(launch$status, "offered")) {
        launch$status <- "opening"
        launch$child <- session$token
        tickets[[key]] <- launch
        if (isTRUE(restore_offer(launch$offer))) return()
        launch$status <- "failed"
        tickets[[key]] <- launch
      }
      showNotification("復元リンクが無効または期限切れです。元の画面からやり直してください。", type = "warning")
    }, ignoreInit = FALSE)

    observeEvent(input$project_recovery_displayed, {
      key <- scope$launch_ticket
      if (is.null(key) || !is.logical(input$project_recovery_displayed)) return()
      entry <- tickets[[key]]
      if (is.null(entry) || !identical(entry$status, "opening") ||
          !identical(entry$child, session$token)) return()
      entry$status <- if (isTRUE(input$project_recovery_displayed)) "done" else "failed"
      tickets[[key]] <- entry
    }, ignoreInit = TRUE)

    session$onSessionEnded(function() {
      key <- scope$launch_ticket
      if (!is.null(key)) {
        entry <- tickets[[key]]
        if (!is.null(entry) && identical(entry$status, "opening") && identical(entry$child, session$token)) {
          entry$status <- "failed"
          tickets[[key]] <- entry
        }
      }
      live <- intersect(scope$owned_stems, ls(envir = project_recovery_live_writers))
      if (length(live)) rm(list = live, envir = project_recovery_live_writers)
    })

    # Signal owners are already reactive. No pack generation for pristine
    # sessions, browser-only view changes, or an intermediate replay/drag.
    # A timer is armed only while there is pending work; the maximum is soft
    # because we do not deliberately snapshot a half-finished transaction.
    observe({
      project_load_locked()
      graph_single_default_state_finalized()
      graph_single_editor_loading()
      graph_state_cache()
      graph_meta()
      project_uuid()
      input$project_name
      project_uuid_save_override()
      project_remember_pref()
      project_palette_imported()
      figure_layout_state()
      figure_override_drafts()
      figure_edit_states()
      figure_annotations()
      figure_external_assets()
      figure_control_restore_seed()
      figure_requested_autofit_policy()
      figure_requested_size_mode()
      figure_requested_size_basis()
      figure_requested_title_align()
      figure_requested_layout_mode()
      figure_requested_column_scope()
      figure_requested_row_align()
      figure_requested_free_padding()
      figure_requested_width()
      figure_requested_height()
      figure_requested_gap_x()
      figure_requested_gap_y()
      input$figure_canvas_width
      input$figure_canvas_height
      input$figure_gap_x
      input$figure_gap_y
      figure_drag_syncing()
      figure_single_editor_loading()
      figure_load_pending()
      figure_workspace_active()

      # Recovery reads committed Figure state, never unacknowledged inspector
      # input values. The inspector may not ACK even in the active Figure
      # workspace, e.g. while the annotation tools are open and no panel is
      # selected. Its UI handshake must not block saving committed annotations.
      figure_busy <- isTRUE(figure_workspace_active()) &&
        (isTRUE(figure_drag_syncing()) || isTRUE(figure_single_editor_loading()) ||
         isTRUE(figure_load_pending()))
      if (isTRUE(scope$closed) || isTRUE(project_load_locked()) ||
          !isTRUE(graph_single_default_state_finalized()) ||
          isTRUE(graph_single_editor_loading()) || figure_busy ||
          !is.null(project_uuid_save_override())) return(invisible(NULL))

      if (!isTRUE(scope$offered)) {
        if (!is.null(scope$launch_ticket)) return(invisible(NULL))
        scope$offered <- TRUE
        diag_log("PROJECT-RECOVERY", "ready; checking for previous drafts")
        scope$offer <- project_recovery_candidates(root, ls(envir = project_recovery_live_writers))
        present_offers()
      }

      project <- isolate(build_project(settle = FALSE, use_save_overrides = FALSE))
      fingerprint <- content(project)
      if (is.null(scope$project)) {
        scope$project <- project$project_uuid
        if (!is.null(scope$restored)) scope$restored_project <- project$project_uuid
        scope$latest <- fingerprint
        scope$clean <- fingerprint
        scope$pending_since <- NULL
        scope$changed_at <- NULL
        return(invisible(NULL))
      }
      scope$project <- project$project_uuid
      now <- Sys.time()
      if (!equal(scope$latest, fingerprint)) {
        scope$latest <- fingerprint
        scope$changed_at <- now
        if (is.null(scope$pending_since)) scope$pending_since <- now
      }
      if (equal(scope$clean, fingerprint)) {
        scope$pending_since <- NULL
        scope$changed_at <- NULL
        return(invisible(NULL))
      }
      if (is.null(scope$pending_since)) scope$pending_since <- now
      if (is.null(scope$changed_at)) scope$changed_at <- now
      due <- min(scope$pending_since + 30, scope$changed_at + 3)
      wait_ms <- 1000 * as.numeric(difftime(due, now, units = "secs"))
      if (wait_ms > 0) {
        invalidateLater(max(50, round(wait_ms)), session)
        return(invisible(NULL))
      }
      stem <- current_stem(project$project_uuid)
      claim_stem(stem)
      tryCatch({
        suppressWarnings(project_recovery_write(
          root = root, stem = stem, name = as.character(project$project_name %||% "Project")[1],
          generation = project_recovery_nonce(),
          write_pack = function(path, meta) write_project_package(path, project, recovery_meta = meta)
        ))
        scope$clean <- fingerprint
        scope$draft <- list(project = project$project_uuid, state = fingerprint,
                            files = project_recovery_files(root, stem))
        scope$pending_since <- NULL
        scope$changed_at <- NULL
        diag_log("PROJECT-RECOVERY", "draft committed")
        if (scope$warning) {
          removeNotification("project_recovery_unavailable")
          scope$warning <- FALSE
        }
      }, error = function(e) {
        diag_log("PROJECT-RECOVERY", "draft write failed")
        if (!scope$warning) {
          showNotification(
            "復旧用の下書きを保存できませんでした。手動保存は引き続き使えます。",
            type = "warning", duration = NULL, id = "project_recovery_unavailable"
          )
          scope$warning <- TRUE
        }
        # Retry after another delay without pinning the failed deadline.
        scope$pending_since <- now + 27
        scope$changed_at <- now + 27
        invalidateLater(30000, session)
      })
    }, priority = -200)
  })
