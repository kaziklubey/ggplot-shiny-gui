# Recovery files use the ordinary .ggplotpack reader/writer. This module owns
# only the private path, immutable generations, discovery, and safe cleanup.
project_recovery_local <- function() {
  identical(Sys.getenv("GGPLOT_GUI_LOCAL_RECOVERY"), "1")
}

project_recovery_root <- function() {
  file.path(tools::R_user_dir("ggplot-shiny-gui", "data"), "recovery")
}

project_recovery_nonce <- function() {
  # Don't consume the application's R RNG stream on periodic background saves.
  substr(digest::digest(tempfile(), algo = "sha256", serialize = FALSE), 1L, 36L)
}

# Suppress prompts in another tab sharing a running R process while the
# owning session is still active. A restarted R process starts with no owners.
project_recovery_live_writers <- new.env(parent = emptyenv())

project_recovery_files <- function(root, stem = NULL) {
  paths <- list.files(
    root, pattern = "^draft_[a-f0-9-]{36}_[a-f0-9-]{36}_[0-9]{16}_[a-f0-9-]{36}\\.ggplotpack$",
    full.names = TRUE, ignore.case = TRUE
  )
  if (!is.null(stem)) paths <- paths[startsWith(basename(paths), paste0(stem, "_"))]
  sort(paths, decreasing = TRUE)
}

project_recovery_stem <- function(path) {
  paste(strsplit(basename(path), "_", fixed = TRUE)[[1]][1:3], collapse = "_")
}

project_recovery_read_metadata <- function(path, verify_payload = FALSE, expected_name = basename(path)) {
  tryCatch({
    suppressWarnings({
      members <- zip::zip_list(path)$filename
      if (!all(c("recovery.rds", "project.rds") %in% members)) return(NULL)
      read_member <- function(member) {
        con <- gzcon(unz(path, member, open = "rb"))
        on.exit(close(con), add = TRUE)
        readRDS(con)
      }
      meta <- read_member("recovery.rds")
      if (!is.list(meta) || !identical(meta$schema, 1L) ||
          !identical(meta$file, expected_name) ||
          length(meta$name) != 1L || !is.character(meta$name) ||
          length(meta$time) != 1L || !is.finite(meta$time)) return(NULL)
      if (isTRUE(verify_payload)) {
        payload <- read_member("project.rds")
        if (!is.list(payload$graphs) || !is.list(payload$figure)) return(NULL)
      }
      meta
    })
  }, error = function(e) NULL)
}

project_recovery_candidates <- function(root, live_writers = character()) {
  paths <- project_recovery_files(root)
  if (!length(paths)) return(list())
  groups <- split(paths, vapply(paths, project_recovery_stem, character(1)))
  groups <- groups[!names(groups) %in% live_writers]
  picks <- lapply(groups, function(generations) {
    # If the newest candidate has been externally damaged, offer the preceding
    # intact generation instead of consuming or deleting either of them.
    for (path in generations) {
      meta <- project_recovery_read_metadata(path, verify_payload = TRUE)
      if (!is.null(meta)) return(list(path = path, meta = meta, files = generations))
    }
    NULL
  })
  picks <- Filter(Negate(is.null), picks)
  if (!length(picks)) return(picks)
  picks[order(vapply(picks, function(x) x$meta$time, numeric(1)), decreasing = TRUE)]
}

project_recovery_write <- function(root, stem, name, generation, write_pack,
                                   now = as.numeric(Sys.time())) {
  if (!dir.exists(root)) dir.create(root, showWarnings = FALSE, recursive = TRUE, mode = "0700")
  if (!dir.exists(root)) stop("復旧用フォルダを作成できません。")
  final <- file.path(root, sprintf("%s_%016.0f_%s.ggplotpack", stem, now * 1e6, generation))
  if (file.exists(final)) stop("復旧用ファイル名が重複しました。")
  temp <- tempfile(pattern = ".draft_", tmpdir = root, fileext = ".tmp")
  on.exit(unlink(temp), add = TRUE)
  # The archive is complete before it acquires a visible draft filename.
  # Never replace or remove the previous target as part of this rename.
  write_pack(temp, list(schema = 1L, file = basename(final), name = name, time = now))
  if (is.null(project_recovery_read_metadata(temp, verify_payload = TRUE,
                                              expected_name = basename(final)))) {
    stop("復旧用ファイルを検証できません。")
  }
  Sys.chmod(temp, mode = "0600", use_umask = FALSE)
  if (!file.rename(temp, final)) stop("復旧用ファイルを書き込めません。")
  generations <- project_recovery_files(root, stem)
  prior <- setdiff(generations, final)
  if (length(prior) > 1L) unlink(prior[-1L])
  invisible(final)
}

# Local server only; URLs carry opaque expiring capabilities, never paths.
project_recovery_launch_tickets <- new.env(parent = emptyenv())
