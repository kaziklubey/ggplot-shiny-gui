# Application UI shell.
# top-level UI regions are explicit functions. Each function owns one
# stable UI responsibility; Graph/Figure controls remain in their modules.

app_head_ui <- function() {
tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = paste0("app_styles.css?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE))),
      tags$script(src = paste0("startup_lifecycle.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE))),
      tags$script(src = paste0("project_display_lifecycle.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE))),
      tags$script(src = paste0("app_client.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE), "-pptxstamp1")),
      tags$script(src = paste0("editor_history.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE))),
      tags$script(src = paste0("figure_annotation.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE))),
      tags$script(src = paste0("data_document.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE))),
      tags$script(src = paste0("graph_settings_popout.js?v=", utils::URLencode(APP_ASSET_VERSION, reserved = TRUE)))
    )
}

startup_load_overlay_ui <- function() {
  div(
    id = "startup_load_overlay",
    class = "project-load-overlay visible",
    role = "status", `aria-live` = "polite",
    div(class = "project-load-card",
      div(class = "project-load-spinner", `aria-hidden` = "true"),
      div(class = "project-load-title", "アプリを起動しています"),
      div(class = "project-load-message", "初期グラフを準備しています…"),
      tags$button(type = "button", class = "btn btn-danger project-load-reload",
        onclick = "window.location.reload();", "アプリを再読み込み")
    )
  )
}

project_load_overlay_ui <- function() {
div(
    id = "project_load_overlay",
    class = "project-load-overlay",
    `aria-hidden` = "true",
    div(
      class = "project-load-card",
      div(class = "project-load-spinner", `aria-hidden` = "true"),
      div(class = "project-load-title", "Projectを準備しています"),
      div(class = "project-load-message", "Projectを読み込んでいます…"),
      div(
        class = "project-load-progress-wrap indeterminate",
        div(
          class = "project-load-progress-track",
          role = "progressbar",
          `aria-label` = "Project読み込み進捗",
          `aria-valuemin` = "0",
          `aria-valuemax` = "100",
          div(class = "project-load-progress-bar")
        ),
        div(class = "project-load-progress-text", "Projectファイルを確認しています…")
      ),
      tags$button(
        type = "button",
        class = "btn btn-danger project-load-reload",
        onclick = "window.location.reload();",
        "アプリを再読み込み"
      )
    )
  )
}

project_manager_ui <- function() {
  div(
    class = "project-manager",
    tags$button(
      type = "button",
      class = "btn btn-default btn-sm app-author-comment-launch",
      `data-toggle` = "modal",
      `data-target` = "#app_author_comment_dialog",
      `aria-haspopup` = "dialog",
      "製作者コメント"
    ),

    # Project
    div(
      class = "top-row project-toolbar",
      tags$span(class = "top-label", "Project"),
      div(
        class = "project-name-compact",
        textInput("project_name", NULL, value = "MyProject", width = "180px")
      ),
      div(
        class = "project-action-group",
        div(
          class = "project-open-compact",
          fileInput(
            "upload_project_all",
            NULL,
            accept = c(".ggplotproj", ".ggplotpack"),
            buttonLabel = "開く",
            placeholder = ""
          )
        ),
        actionButton(
          "overwrite_project_all",
          "上書き保存",
          class = "btn-primary",
          title = "保存先が未設定・無効な場合は保存先を選び直します。"
        ),
        actionButton(
          "save_project_as_all",
          "名前を付けて保存",
          title = "保存先を選んで .ggplotpack Projectを作成します。保存先を記憶するがONなら、その保存先も同時に記憶します。"
        ),
        div(
          style = "display:none;",
          downloadButton("download_project_all", ""),
          downloadButton("download_project_overwrite_payload", "")
        )
      ),
      div(
        class = "project-palette-action",
        actionButton("project_palette_manage", "Projectの色", class = "btn-default",
                     title = "Projectの色を確認・読み込み・書き出し")
      ),
      tags$button(
        id = "open_project_window_all", type = "button", class = "btn btn-default",
        title = "今のProjectはそのままに、このアプリを別のウィンドウで開きます。",
        "アプリを別窓で開く ↗"
      ),
      div(
        class = "btn-group project-menu",
        tags$button(type = "button", class = "btn btn-default dropdown-toggle",
                    `data-toggle` = "dropdown", `aria-haspopup` = "true",
                    `aria-expanded` = "false", `aria-label` = "その他のProject操作",
                    "⋯ ", tags$span(class = "caret")),
        tags$ul(class = "dropdown-menu dropdown-menu-right",
          tags$li(actionLink("close_project_all", "閉じる",
                             title = "現在のProjectを閉じます。未保存の変更は失われます。"))
        )
      ),
      div(
        class = "project-save-note",
        tags$small(id = "project-save-destination-status", class = "text-muted", ""),
        if (!project_recovery_local()) tags$small(
          class = "text-muted",
          "Web版では復旧用の下書きは保存されません。",
          tags$a(href = "https://github.com/kaziklubey/ggplot-shiny-gui",
                 target = "_blank", rel = "noopener noreferrer", "ローカル版（GitHub）")
        ),
        tags$details(class = "project-save-options",
          tags$summary("保存先の設定"),
          div(class = "remember-save-destination",
              checkboxInput("remember_project_save_destination", "保存先を記憶する",
                            value = PROJECT_REMEMBER_SAVE_DESTINATION_DEFAULT)),
          tags$p(class = "help-block",
            "対応ブラウザではProjectごとに上書き保存先を記憶します。Project名を変えても保存先は維持されます。ファイルを移動・削除した場合や権限が失われた場合は、次回の保存先を選び直します。")
        )
      )
    ),

    div(class = "top-row editor-history-toolbar", role = "group", `aria-label` = "編集履歴",
      tags$button(id = "history_undo", type = "button", disabled = "disabled",
        class = "btn btn-default btn-sm", title = "元に戻す (Ctrl+Z / ⌘Z)", "元に戻す"),
      tags$button(id = "history_redo", type = "button", disabled = "disabled",
        class = "btn btn-default btn-sm", title = "やり直す (Ctrl+Y / ⌘⇧Z)", "やり直す")
    ),

    # Graph
    div(
      class = "top-row graph-toolbar",
      tags$span(class = "top-label", "Graph"),
      div(
        class = "graph-create-actions",
        actionButton("graph_add", "新規作成", class = "btn-default btn-sm", title = "新規Graph"),
        actionButton("graph_import_open", "別Projectから取り込む", class = "btn-default btn-sm")
      ),
      tags$button(id = "graph_duplicate_current", type = "button",
                  class = "btn btn-default btn-sm graph-duplicate-current",
                  title = "選択中のGraphを複製",
                  onclick = "return window.ggplotGuiGraphAction ? window.ggplotGuiGraphAction('graph_duplicate') : false;",
                  "複製"),
      div(
        class = "btn-group graph-menu",
        tags$button(
          type = "button",
          class = "btn btn-default btn-sm dropdown-toggle",
          `data-toggle` = "dropdown",
          `aria-haspopup` = "true",
          `aria-expanded` = "false",
          `aria-label` = "選択中のGraphのその他の操作",
          "⋯ ",
          tags$span(class = "caret")
        ),
        tags$ul(
          class = "dropdown-menu dropdown-menu-right",
          tags$li(
            tags$a(
              href = "#",
              onclick = "return window.ggplotGuiGraphAction ? window.ggplotGuiGraphAction('graph_rename') : false;",
              "名前変更"
            )
          ),
          tags$li(role = "separator", class = "divider"),
          tags$li(
            tags$a(
              href = "#",
              onclick = "return window.ggplotGuiGraphAction ? window.ggplotGuiGraphAction('graph_delete') : false;",
              "削除"
            )
          )
        )
      ),
      div(
        class = "graph-tabs-wrap",
        uiOutput("graph_tab_bar")
      )
    ),

    # Output controls follow the active workspace. Graph export stays compact
    # on the Graph workspace; Figure export owns the same prominent top slot
    # while the Figure workspace is active. Export state ownership is unchanged.
    conditionalPanel(
      condition = "input.workspace_main_tab == 'graph_workspace'",
      div(
        class = "top-row top-output-row graph-output-row",
        tags$span(class = "top-label", "Graph出力"),
        div(
          class = "inline-select graph-export-target",
          selectInput(
            "top_export_target",
            NULL,
            choices = c(
              "編集中" = "current",
              "選択" = "selected",
              "すべて" = "all"
            ),
            selected = "current",
            width = "120px",
            selectize = FALSE
          )
        ),
        div(
          class = "inline-select graph-export-format",
          selectInput(
            "top_export_format",
            NULL,
            choices = c(
              "SVG" = "svg",
              "PowerPoint (.pptx)" = "pptx",
              "PNG" = "png",
              "PDF" = "pdf"
            ),
            selected = "svg",
            width = "155px",
            selectize = FALSE
          )
        ),
        downloadButton("download_graphs", "書き出す"),
        tags$span(
          class = "export-status",
          textOutput("bulk_export_status", inline = TRUE)
        ),
        tags$small(
          class = "top-export-note",
          "PowerPointは線・点・文字を編集可能"
        )
      )
    ),

    conditionalPanel(
      condition = "input.workspace_main_tab == 'figure_workspace'",
      figureTopExportUI()
    ),

    conditionalPanel(
      condition = "input.workspace_main_tab == 'graph_workspace' && input.top_export_target == 'selected'",
      div(
        class = "bulk-choice-box",
        uiOutput("bulk_export_choices")
      )
    ),


  )
}

app_author_comment_ui <- function() {
  div(
    id = "app_author_comment_dialog",
    class = "modal fade app-author-comment-dialog",
    tabindex = "-1",
    role = "dialog",
    `aria-labelledby` = "app_author_comment_title",
    div(
      class = "modal-dialog modal-lg",
      role = "document",
      div(
        class = "modal-content",
        div(
          class = "modal-header",
          tags$button(
            type = "button", class = "close", `data-dismiss` = "modal",
            `aria-label` = "閉じる", tags$span(`aria-hidden` = "true", HTML("&times;"))
          ),
          h3(id = "app_author_comment_title", class = "modal-title", "本アプリケーションについて")
        ),
        div(
          class = "modal-body",
          p(
            "本アプリケーションは、Rの ", tags$code("ggplot2"),
            " をより簡便に利用し、グラフ作成を支援することを目的として作成したものです。"
          ),
          h4("統計解析について"),
          p(
            "分散分析には井関龍太先生の ",
            tags$a(
              href = "https://riseki.cloudfree.jp/?ANOVA%E5%90%9B",
              target = "_blank", rel = "noopener noreferrer", "ANOVA君"
            ),
            " を使用しています。"
          ),
          p(
            "t検定および相関分析には、Rの標準関数である ",
            tags$code("stats::t.test()"), " および ", tags$code("stats::cor.test()"),
            " を使用しています。"
          ),
          p(
            "本アプリケーションは、入力データおよびユーザーが指定した設定に基づいてグラフを生成しますが、",
            "解析内容、図の妥当性、表示内容の正確性を保証するものではありません。"
          ),
          p("論文、学会発表、報告書等に使用する場合は、必ず元データおよび生成された図の内容を利用者自身で確認してください。"),
          p("本アプリケーションの利用により生じた誤り、損失、不利益、その他いかなる損害についても、製作者は責任を負いません。"),
          p(strong("本アプリケーションは作図作業の補助ツールとしてご利用ください。"))
        ),
        div(
          class = "modal-footer",
          tags$button(type = "button", class = "btn btn-default", `data-dismiss` = "modal", "閉じる")
        )
      )
    )
  )
}

graph_workspace_ui <- function() {
tabsetPanel(
    id = "workspace_main_tab",
    tabPanel(
      "Graph",
      value = "graph_workspace",
      div(
        id = "graph_editor_shell_bar",
        tags$span(id = "graph_editor_shell_label", "Editor"),
        tags$span(id = "graph_editor_shell_name", "Graph 1"),
        tags$span(id = "graph_editor_shell_state", "Graph設定を準備中…"),
        tags$button(
          id = "graph_editor_shell_edit", type = "button", class = "btn btn-primary btn-sm",
          style = "display:none;",
          "編集中"
        )
      ),
      div(
        id = "graph_workspace_section_bar",
        class = "graph-workspace-section-bar",
        role = "tablist",
        tags$button(
          type = "button", class = "btn btn-default btn-sm graph-workspace-section active",
          `data-graph-main-tab` = "Plot", onclick = "return window.ggplotGuiSelectGraphMainTab ? window.ggplotGuiSelectGraphMainTab('Plot') : false;",
          "Plot"
        ),
        tags$button(
          type = "button", class = "btn btn-default btn-sm graph-workspace-section",
          `data-graph-main-tab` = "Statistics", onclick = "return window.ggplotGuiSelectGraphMainTab ? window.ggplotGuiSelectGraphMainTab('Statistics') : false;",
          "Statistics"
        ),
        tags$button(
          type = "button", class = "btn btn-default btn-sm graph-workspace-section",
          `data-graph-main-tab` = "Data View", onclick = "return window.ggplotGuiSelectGraphMainTab ? window.ggplotGuiSelectGraphMainTab('Data View') : false;",
          "Data View"
        )
      ),
      div(
        id = "graph_workspace_body",
        div(
          id = "graph_panels",
          # one persistent Editor DOM and one persistent live plot output.
          # Graph switching changes canonical values in this same Editor; there
          # is no peer preview involved in activating the editor.
          div(
            id = "panel_graph_editor_single",
            class = "graph-module-panel graph-single-editor-panel",
            graphUI("graph_editor_single")
          )
        )
      )
    ),
    tabPanel(
      "Figure",
      value = "figure_workspace",
      figureWorkspaceUI()
    )
  )
}

appUI <- function() {
  fluidPage(
    useShinyjs(),
    app_head_ui(),
    startup_load_overlay_ui(),
    project_load_overlay_ui(),
    div(id = "app_startup_content", inert = "",
      titlePanel("ggplot GUI"),
      project_manager_ui(),
      app_author_comment_ui(),
      graph_workspace_ui()
    )
  )
}
