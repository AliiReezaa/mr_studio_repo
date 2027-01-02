# MR Studio engine: study logic used by the screen. No Shiny code in this file, so it can be tested without a browser.
# Depends on the contracts v1.1 R code (loaded by load_contracts()).

# App version, the same as prototype/shell/tauri.conf.json and Cargo.toml (a test checks they agree).
MRS_VERSION <- "0.9.0"
# Round 101: the build number and commit, written into BUILD_INFO.json by the release workflow; empty when run from the source
mrs_build <- function(dir = getOption("mrgui.engine_dir", "")) {
  f <- file.path(dir, "BUILD_INFO.json"); if (!nzchar(dir) || !file.exists(f)) return("")
  b <- tryCatch(jsonlite::fromJSON(f), error = function(e) NULL); if (is.null(b$build)) return("")
  paste0(b$build, if (length(b$commit) && nzchar(b$commit)) paste0(", commit ", substr(b$commit, 1, 7)) else "")
}
mrs_version_text <- function() { b <- mrs_build(); if (nzchar(b)) sprintf("%s (%s)", MRS_VERSION, b) else MRS_VERSION }

CONTRACT_FILES <- c("canonical.R", "adapter.R", "security.R", "runner.R", file.path("adapters", "reference_adapters.R"),
                    "script.R", file.path("adapters", "reference_adapters_v11.R"), "study.R")

#' Find the contracts folder: MRGUI_CONTRACTS_DIR, the installed app (next to the engine), or the repository.
find_contracts_dir <- function(engine_dir) {
  cands <- c(Sys.getenv("MRGUI_CONTRACTS_DIR", ""), file.path(engine_dir, "..", "contracts"),
             file.path(engine_dir, "..", "..", "contracts"))
  for (d in cands[nzchar(cands)]) if (file.exists(file.path(d, "r", "study.R"))) return(normalizePath(d, winslash = "/"))
  stop("The contracts folder was not found. Looked in: ", paste(cands[nzchar(cands)], collapse = "; "))
}

load_contracts <- function(contracts_dir) {
  for (f in CONTRACT_FILES) source(file.path(contracts_dir, "r", f), local = .GlobalEnv)
  options(mrgui.schema = file.path(contracts_dir, "sql", "schema_v2.sql"))
  invisible(contracts_dir)
}

#' Why instruments clumped on the OpenGWAS server can share a P value (Round 31). OpenGWAS stores P values with a
#' limited number of digits; when the smallest P is itself shared, it is named as the stored floor (for example 0).
p_store_phrase <- function(ties) {
  if (isTRUE(ties$floor_tied) && is.finite(ties$floor %||% NA_real_)) sprintf("OpenGWAS stores P values with a limited number of digits, and the smallest ones as the same value, %s", format(ties$floor))
  else "OpenGWAS stores P values with a limited number of digits"
}

#' Default place for studies (decision D2). MRGUI_STUDIES_DIR overrides it (tests, support).
studies_root <- function() {
  r <- Sys.getenv("MRGUI_STUDIES_DIR", "")
  if (nzchar(r)) return(r)
  s <- settings_read()$studies_root
  if (is.character(s) && length(s) == 1L && nzchar(s)) s else file.path(path.expand("~"), "MR Studio")
}

# ---- user settings (theme, toggles, studies folder): one small JSON file, remembered per user (UI-1) ----------------
settings_dir <- function() {
  d <- Sys.getenv("MRGUI_CONFIG_DIR", "")
  if (nzchar(d)) d else tools::R_user_dir("MRStudio", "config")
}
SETTINGS_DEFAULT <- list(ogw_remember = FALSE, ogw_entered = "", theme = "paper", setup_done = FALSE, offline = FALSE, update = TRUE, awake = TRUE, notify = TRUE,
                         settings_kept = "", studies_root = "")   # Round 134 (A-339): settings_kept names the copy of a damaged settings file until the studies folder has been chosen; Round 119 (I-217): no interface language setting; an old saved "lang" is ignored, so the app opens in English
SETTINGS_THEMES <- c("aurora", "paper", "graphite", "ocean", "rose", "lilac", "sage", "peach")   # Sage and Peach added 2026-11-05
#' Round 134 (A-297): the settings file as a list, or NULL when it cannot be read; it was then taken as empty, so the app went back to the default studies folder without a word.
.settings_file <- function(f = file.path(settings_dir(), "settings.json")) { u <- tryCatch(jsonlite::fromJSON(f, simplifyVector = TRUE), error = function(e) NULL); if (is.list(u)) u else NULL }
settings_read <- function() {
  f <- file.path(settings_dir(), "settings.json")
  s <- SETTINGS_DEFAULT
  if (file.exists(f)) {
    u <- .settings_file(f) %||% list()
    for (k in names(s)) if (!is.null(u[[k]]) && length(u[[k]]) == 1L && identical(class(u[[k]]), class(s[[k]]))) s[[k]] <- u[[k]]
  }
  if (!s$theme %in% SETTINGS_THEMES) s$theme <- "paper"
  s
}
# Round 119 (I-360): the desktop shell gives the window's title bar the app theme's light or dark look; it reads this file
SETTINGS_DARK <- c("aurora", "graphite", "ocean")
window_theme_note <- function(theme = settings_read()$theme) {
  f <- Sys.getenv("MRGUI_WINDOW_THEME_FILE", ""); if (!nzchar(f)) return(invisible(FALSE))
  tryCatch({ writeLines(if (theme %in% SETTINGS_DARK) "dark" else "light", f); invisible(TRUE) }, error = function(e) invisible(FALSE))
}
settings_set <- function(key, value) {
  if (!key %in% names(SETTINGS_DEFAULT)) stop("Unknown setting: ", key)
  if (!identical(class(value), class(SETTINGS_DEFAULT[[key]]))) stop("Wrong type for setting ", key)
  if (identical(key, "theme") && !value %in% SETTINGS_THEMES) stop("Unknown theme.")
  if (identical(key, "studies_root") && nzchar(value)) {
    prob <- study_path_problem(value); if (!is.null(prob)) stop("SYS_STUDY_FOLDER_REFUSED: ", prob, ". Choose a folder on this computer that is not synchronised.")
    check_path_length(value)
    # a folder that is not there is refused, because a typing error would make an empty studies folder; only the default folder may be made later
    full <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
    if (!dir.exists(value) && !identical(full(value), full(file.path(path.expand("~"), "MR Studio")))) stop("SYS_FOLDER_MISSING: There is no folder at this place. Make it first, or press Choose folder.")
    if (dir.exists(value)) { tf <- tempfile(".write_test", value); ok <- suppressWarnings(file.create(tf)); unlink(tf); if (!isTRUE(ok)) stop("SYS_FOLDER_NOT_WRITABLE: MR Studio cannot write in this folder. Choose another folder, or change its permissions.") }
  }
  f <- file.path(settings_dir(), "settings.json"); bad <- function() file.exists(f) && is.null(.settings_file(f))
  for (i in 1:5) if (bad()) Sys.sleep(0.2)   # Round 134 (A-322): another program can hold the file for a moment
  s <- settings_read(); s[[key]] <- value
  dir.create(settings_dir(), recursive = TRUE, showWarnings = FALSE)
  # Round 134 (A-297): a file that could not be read is kept under another name before it is replaced
  if (bad()) { kp <- file.path(settings_dir(), format(Sys.time(), "settings_damaged_%Y%m%d-%H%M%S.json"))
    if (!isTRUE(suppressWarnings(file.copy(f, kp)))) stop("The settings file could not be read and could not be copied, so nothing was changed. Close other programs that may use it and try again: ", f)
    s$settings_kept <- normalizePath(kp, winslash = "/", mustWork = FALSE) }
  if (identical(key, "studies_root")) s$settings_kept <- ""
  atomic_write_text(f, jsonlite::toJSON(s, auto_unbox = TRUE, pretty = TRUE))
  if (identical(key, "theme")) window_theme_note(value)
  invisible(s)
}

# ---- Round 114: how fast each method runs on this computer, for the time estimate. The window's own storage is tied to the engine's
# port, which changes at every start, so the engine keeps it in the settings folder (the same place on macOS and Windows) ----------------
speed_file <- function() file.path(settings_dir(), "method_speed.json")
speed_read <- function() {
  f <- speed_file(); e <- list(r = setNames(list(), character()), seen = character())
  if (!file.exists(f)) return(e)
  u <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(x) NULL)
  if (is.null(u)) return(e)
  speed_tidy(u$r, u$seen)
}
speed_tidy <- function(r, seen) {
  r <- r %||% list(); nm <- names(r) %||% character()
  keep <- list()
  for (i in seq_along(r)) {
    v <- suppressWarnings(as.numeric(r[[i]])[1]); k <- nm[i]
    if (length(v) && !is.na(v) && is.finite(v) && v >= 0.02 && v <= 20 && grepl("^[A-Za-z0-9_.]{1,60}$", k)) keep[[k]] <- v
  }
  if (length(keep) > 500) keep <- keep[seq_len(500)]
  seen <- as.character(unlist(seen %||% character())); seen <- seen[nchar(seen) <= 400]
  if (length(seen) > 300) seen <- utils::tail(seen, 300)
  list(r = if (length(keep)) keep else setNames(list(), character()), seen = seen)
}
speed_write <- function(r, seen) {
  x <- speed_tidy(r, seen)
  dir.create(settings_dir(), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(speed_file(), jsonlite::toJSON(list(r = x$r, seen = I(x$seen)), auto_unbox = TRUE, digits = NA))
  invisible(x)
}

#' Study folder names are what the user sees in the file manager: keep them readable, remove only what a file system refuses.
clean_study_name <- function(x) {
  x <- trimws(gsub("[\\\\/:*?\"<>|[:cntrl:]]", " ", x %||% ""))
  x <- gsub("\\s+", " ", x)
  x <- sub("^\\.+", "", x); x <- sub("[ .]+$", "", x)
  # Round 136 (A-457): the cut can leave a space or full stop at the end, which Windows drops, so the folder was not found again; and CON, NUL,
  # COM1 and the like are names of devices there, so no folder can have them
  x <- sub("[ .]+$", "", substr(x, 1L, 60L))
  ifelse(grepl("^(con|prn|aux|nul|com[0-9]|lpt[0-9])( *[.].*)?$", x, ignore.case = TRUE), substr(paste0("_", x), 1L, 60L), x)
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
#' Round 117 (I-49): singular after a count of 1 in generated sentences ("1 variant was dropped", "1 because its allele frequency"). A decimal
#' such as 0.1 or a count such as 21 is never touched; lists of sentences are handled element by element.
grammar_counts <- function(x) {
  if (is.data.frame(x)) return(x); if (is.list(x)) { x[] <- lapply(x, grammar_counts); return(x) }; if (!is.character(x) || !length(x)) return(x)
  adj <- "(?:(?:palindromic|joint|independent|candidate|weak|robust|exposure-outcome|ambiguous|flagged|outlying|other|more|further|genetic) )*"
  noun <- "(variant|instrument|pair|method|SNP|item|dataset|estimate|exposure|mediator|cluster|row|value|cohort|trait)"
  one <- "(?<![0-9.,])\\b1 "
  verbs <- c(were = "was", are = "is", have = "has", show = "shows", agree = "agrees", differ = "differs", give = "gives", lie = "lies", remain = "remains")
  for (v in names(verbs)) x <- gsub(sprintf("%s(%s)%ss %s\\b", one, adj, noun, v), sprintf("1 \\1\\2 %s", verbs[[v]]), x, perl = TRUE)
  x <- gsub(sprintf("%s(%s)%ss\\b", one, adj, noun), "1 \\1\\2", x, perl = TRUE)
  x <- gsub(sprintf("%s(%s)%s (with P < [^ ]+) were\\b", one, adj, noun), "1 \\1\\2 \\3 was", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])\\b1 were\\b", "1 was", x, perl = TRUE); x <- gsub("(?<![0-9.,])\\b1 are\\b", "1 is", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])\\b1 (because [^;.()]*?)\\btheir\\b", "1 \\1its", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])\\b1 was removed because they are\\b", "1 was removed because it is", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])\\b1 ((?:[a-z-]+ ){0,2})(variant|instrument) had their\\b", "1 \\1\\2 had its", x, perl = TRUE)
  x <- gsub("(?<![0-9.,])\\b1 because the outcome has no allele frequency for them\\b", "1 because the outcome has no allele frequency for it", x, perl = TRUE)
  x <- gsub("\\bof 1 (candidate |independent |)(variant|instrument|pair|method)s\\b", "of 1 \\1\\2", x, perl = TRUE)
  x
}
#' Round 116 (I-38): text saved in a non-UTF-8 locale holds "<U+00F6>" for each character it could not keep; put the characters back.
#' Works on a character vector or, recursively, on a list (a recipe).
fix_uesc <- function(x) {
  if (is.list(x)) { for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- fix_uesc(x[[i]]); return(x) }
  if (!is.character(x) || !length(x)) return(x)
  w <- which(!is.na(x) & grepl("<U+", x, fixed = TRUE)); if (!length(w)) return(x)
  x[w] <- vapply(x[w], function(s) { m <- gregexpr("<U\\+[0-9A-Fa-f]{4,6}>", s)[[1]]; if (m[1] < 0) return(s)
    h <- regmatches(s, list(m))[[1]]; regmatches(s, list(m)) <- list(vapply(h, function(u) intToUtf8(strtoi(substr(u, 4L, nchar(u) - 1L), 16L)), "")); enc2utf8(s) }, "", USE.NAMES = FALSE)
  x
}

#' Round 115: hidden = TRUE lists the studies removed from MR Studio whose folders were kept.
studies_list <- function(root = studies_root(), hidden = FALSE) {
  if (!dir.exists(root)) return(character())
  top <- list.dirs(root, recursive = FALSE, full.names = FALSE)
  d <- top[file.exists(file.path(root, top, ".engine", "project.sqlite"))]
  for (pj in top[file.exists(file.path(root, top, PROJECT_MARK))]) {   # Round 115: studies inside project folders are named "Project/Study"
    s <- list.dirs(file.path(root, pj), recursive = FALSE, full.names = FALSE)
    d <- c(d, file.path(pj, s[file.exists(file.path(root, pj, s, ".engine", "project.sqlite"))]))
  }
  h <- if (exists("hidden_read", mode = "function")) hidden_read("studies", root) else character()
  if (isTRUE(hidden)) d[d %in% setdiff(h, rm_pending_trash("studies"))] else d[!(d %in% h)]
}

#' Round 115: projects are folders in the studies folder, marked by an empty file .mrstudio_project; each holds studies of any kind.
PROJECT_MARK <- ".mrstudio_project"
projects_list <- function(root = studies_root()) {
  if (!dir.exists(root)) return(character())
  d <- list.dirs(root, recursive = FALSE, full.names = FALSE)
  sort(d[file.exists(file.path(root, d, PROJECT_MARK))])
}
#' The folder of study `id` ("Study", or "Project/Study"), checked to be a plain name in the studies folder or in one of its projects.
study_dir_of <- function(id, root = studies_root()) {
  id <- as.character(id %||% ""); seg <- strsplit(id, "/", fixed = TRUE)[[1]]
  bad <- length(id) != 1L || !length(seg) || length(seg) > 2L || any(!nzchar(seg)) || any(seg %in% c(".", "..")) || grepl("\\\\", id)
  if (!bad && length(seg) == 2L) bad <- !file.exists(file.path(root, seg[1], PROJECT_MARK))
  if (bad) stop("This is not a study in the studies folder: ", id, call. = FALSE)
  file.path(root, id)
}
#' The name the screen uses for a study folder: its path inside the studies folder.
study_id <- function(dir, root = studies_root()) {
  d <- normalizePath(dir, winslash = "/", mustWork = FALSE); r <- normalizePath(root, winslash = "/", mustWork = FALSE)
  if (startsWith(d, paste0(r, "/"))) substring(d, nchar(r) + 2L) else basename(d)
}
.no_running <- function(dirs, what) {
  if (!exists("bg_running", mode = "function")) return(invisible(TRUE))
  busy <- dirs[vapply(dirs, function(p) length(bg_running(p)) > 0, logical(1))]
  if (length(busy)) stop("An analysis of \"", basename(busy[1]), "\" is still running. Wait for it to finish, or stop it, then ", what, ".", call. = FALSE)
  invisible(TRUE)
}
project_create <- function(name, root = studies_root()) {
  nm <- clean_study_name(name); if (!nzchar(nm)) stop("Give the project a name.", call. = FALSE)
  if (identical(tolower(nm), tolower(basename(library_dir(root))))) stop("This name is used by the Data library. Choose another name.", call. = FALSE)
  p <- file.path(root, nm)
  if (file.exists(p)) stop("A folder named \"", nm, "\" already exists in ", root, ". Choose another name.", call. = FALSE)
  dir.create(p, recursive = TRUE); file.create(file.path(p, PROJECT_MARK))
  nm
}
project_rename <- function(old, new, root = studies_root()) {
  if (!(old %in% projects_list(root))) stop("There is no project named \"", old, "\" any more.", call. = FALSE)
  nm <- clean_study_name(new); if (!nzchar(nm)) stop("Give the project a name.", call. = FALSE)
  if (identical(nm, old)) return(nm)
  if (identical(tolower(nm), tolower(basename(library_dir(root))))) stop("This name is used by the Data library. Choose another name.", call. = FALSE)
  if (file.exists(file.path(root, nm)) && !identical(tolower(nm), tolower(old))) stop("A folder named \"", nm, "\" already exists in ", root, ". Choose another name.", call. = FALSE)
  .no_running(list.dirs(file.path(root, old), recursive = FALSE), "rename the project")
  if (!file.rename(file.path(root, old), file.path(root, nm))) stop("The project folder could not be renamed. A file in it may be open in another program.", call. = FALSE)
  h <- hidden_read("studies", root); pre <- paste0(old, "/")
  if (any(startsWith(h, pre))) hidden_set("studies", ifelse(startsWith(h, pre), paste0(nm, "/", substring(h, nchar(pre) + 1L)), h), root)
  nm
}
#' A project is deleted only when it holds no study (removed studies whose folders were kept count too); its folder goes to the Trash.
project_delete <- function(name, root = studies_root()) {
  if (!(name %in% projects_list(root))) stop("There is no project named \"", name, "\" any more.", call. = FALSE)
  p <- file.path(root, name); s <- list.dirs(p, recursive = FALSE, full.names = FALSE)
  n <- sum(file.exists(file.path(p, s, ".engine", "project.sqlite")))
  if (n) stop("The project \"", name, "\" still holds ", n, " stud", if (n == 1L) "y" else "ies", ". Move them to another project, or remove them, first.", call. = FALSE)
  move_to_trash(p)
  invisible(TRUE)
}
#' Move study `id` into `project` ("" is the studies folder itself). Returns its new id.
study_move <- function(id, project = "", root = studies_root()) {
  src <- study_dir_of(id, root)
  if (!file.exists(file.path(src, ".engine", "project.sqlite"))) stop("There is no study \"", id, "\" any more.", call. = FALSE)
  project <- as.character(project %||% "")
  if (nzchar(project) && !(project %in% projects_list(root))) stop("There is no project named \"", project, "\" any more.", call. = FALSE)
  nid <- if (nzchar(project)) file.path(project, basename(src)) else basename(src)
  if (identical(nid, id)) return(id)
  dest <- file.path(root, nid)
  if (file.exists(dest)) stop("\"", if (nzchar(project)) project else "The studies folder", "\" already has a folder named \"", basename(src), "\". Rename one of them first.", call. = FALSE)
  .no_running(src, "move the study")
  if (!file.rename(src, dest)) stop("The study folder could not be moved. A file in it may be open in another program.", call. = FALSE)
  nid
}

#' Create a study folder under `root` (in `project` when given) and open its database.
studio_new <- function(name, root = studies_root(), project = "") {
  nm <- clean_study_name(name)
  if (!nzchar(nm)) stop("Give the study a name.")
  if (nzchar(project %||% "")) { if (!(project %in% projects_list(root))) stop("There is no project named \"", project, "\" any more."); root <- file.path(root, project) }
  dir <- file.path(root, nm)
  if (dir.exists(dir)) stop("A folder named \"", nm, "\" already exists in ", root, ". Choose another name, or open that study.")
  study <- study_create(dir)
  try(writeLines(format(floor(as.numeric(Sys.time())), scientific = FALSE), file.path(study, ".engine", "created.txt")), silent = TRUE)
  con <- tryCatch(db_open(file.path(study, ".engine")), error = function(e) { unlink(study, recursive = TRUE); stop(e) })
  list(dir = study, con = con)
}

#' Round 134 (A-317): the studies folder is not there although it should be. Only the standard folder of a first start is made without a word.
root_missing <- function(root = studies_root()) !dir.exists(root) && (!identical(root, file.path(path.expand("~"), "MR Studio")) || isTRUE(settings_read()$setup_done))

#' Round 134 (A-297, A-298, A-309): what MR Studio could not read at the start, as sentences for the Home, Studies and Data library screens.
start_problems <- function(root = studies_root()) {
  out <- character(); f <- file.path(settings_dir(), "settings.json"); kp <- settings_read()$settings_kept
  if (nzchar(kp)) out <- sprintf("The settings of MR Studio could not be read, so the default settings are in use and the studies folder is %s. If your studies are in another folder, choose it in Settings; if this is the right folder, choose it there once, and this message ends.%s", root, if (file.exists(kp)) sprintf(" The damaged file is kept as %s.", kp) else "")
  if (file.exists(f) && is.null(.settings_file(f))) out <- c(out, sprintf("The settings of MR Studio could not be read (%s), so the default settings are in use and the studies folder is %s. If your studies are in another folder, choose it in Settings. The damaged file is kept.", f, root))
  if (root_missing(root)) out <- c(out, sprintf("The studies folder %s was not found. If it is on an external disk, connect the disk and start MR Studio again; if it was moved or renamed, choose it in Settings. Nothing was deleted. A new study or dataset would make an empty folder there.", root))
  bad <- library_damaged(root)
  if (length(bad)) out <- c(out, sprintf("%s of the Data library could not be read and %s left out of the list: %s. The file recipe.json in %s is damaged. The files are still in %s: restore recipe.json from a backup, or import or download the dataset again under the same name (the damaged files are then kept in the folder .damaged there).",
    if (length(bad) == 1L) "One dataset" else paste(length(bad), "datasets"), if (length(bad) == 1L) "is" else "are", paste(bad, collapse = ", "), if (length(bad) == 1L) "its folder" else "their folders", library_dir(root)))
  tf <- list.files(templates_dir(), pattern = "[.]json$", full.names = TRUE); tb <- basename(tf)[!vapply(tf, function(x) tryCatch({ jsonlite::fromJSON(x, simplifyVector = FALSE); TRUE }, error = function(e) FALSE), logical(1))]
  if (length(tb)) out <- c(out, sprintf("These saved column templates could not be read and are left out: %s (in %s).", paste(tb, collapse = ", "), templates_dir()))
  out
}
#' Round 134 (A-299): an empty or damaged project.sqlite got new empty tables, so the study opened as if it had no pairs.
.study_db_ok <- function(f) tryCatch({ con <- DBI::dbConnect(RSQLite::SQLite(), f, synchronous = NULL); on.exit(DBI::dbDisconnect(con)); RSQLite::sqliteSetBusyHandler(con, 15000L); DBI::dbExistsTable(con, "meta") },
  error = function(e) !grepl("not a database|malformed", conditionMessage(e)))
studio_open <- function(name, root = studies_root(), move_screens = TRUE) {
  dir <- study_dir_of(name, root)
  if (!file.exists(file.path(dir, ".engine", "project.sqlite"))) stop("This folder is not a study: ", dir)
  if (!.study_db_ok(file.path(dir, ".engine", "project.sqlite"))) stop("The project file of this study is empty or damaged (", file.path(dir, ".engine", "project.sqlite"), "), so the study was not opened and nothing was changed. The scripts, tables and figures of its pairs are still in the folder 03_pairs. To open the study again, put this file back from a backup.")
  study <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  # Round 136 (A-458): asked before the study is opened for writing; before, its empty folders were removed and its waiting tasks reset first
  nv <- tryCatch({ c0 <- DBI::dbConnect(RSQLite::SQLite(), file.path(study, ".engine", "project.sqlite"), synchronous = NULL); on.exit(try(DBI::dbDisconnect(c0), silent = TRUE), add = TRUE); RSQLite::sqliteSetBusyHandler(c0, 15000L)
    v <- suppressWarnings(as.integer(DBI::dbGetQuery(c0, "SELECT value FROM meta WHERE key = 'screen_store_version'")$value)); DBI::dbDisconnect(c0); v }, error = function(e) integer())
  if (length(nv) && !is.na(nv[1]) && nv[1] > as.integer(SCREEN_STORE_VERSION)) stop("This study was saved by a newer MR Studio. Update MR Studio to open it.")
  con <- db_open(file.path(study, ".engine"))
  for (d in file.path(study, c("02_datasets", "04_across_pairs", "archive"))) if (dir.exists(d) && !length(list.files(d, all.files = TRUE, no.. = TRUE))) unlink(d, recursive = TRUE)   # Round 98: optional folders left empty by earlier versions
  if (!exists("bg_running", mode = "function") || !length(bg_running(study))) db_recover(con)    # a task left "running" by a crash goes back to pending (contracts C8); not while a background job of the study runs (Round 83)
  # Round 119 (I-166): a study whose screens were stored by a newer MR Studio is not opened (its screens would read as empty)
  sv <- tryCatch(suppressWarnings(as.integer(DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = 'screen_store_version'")$value)), error = function(e) integer())
  if (length(sv) && !is.na(sv[1]) && sv[1] > as.integer(SCREEN_STORE_VERSION)) { DBI::dbDisconnect(con); stop("This study was saved by a newer MR Studio. Update MR Studio to open it.") }
  # Round 119 (I-166): screens saved with their hits inside the state move to their own tables (verified, in one transaction).
  # With move_screens = "auto" (the window) a large move is left to a background job (screen_move TRUE); the readers take both forms.
  later_move <- FALSE
  if (!exists("bg_running", mode = "function") || !length(bg_running(study))) {
    if (identical(move_screens, "auto") && screen_store_pending(con) > SCREEN_MOVE_BG_BYTES) later_move <- TRUE else if (!isFALSE(move_screens)) screen_store_migrate(con) }
  list(dir = study, con = con, screen_move = later_move)
}

studio_pair_folders <- function(study) {
  d <- list.dirs(file.path(study, "03_pairs"), recursive = FALSE, full.names = FALSE)
  sort(d[grepl("^P[0-9]+_", d)])
}

#' Round 135 (A-435): the number of a new pair folder, taken for this process before the folder exists, so two tasks that prepare a pair at
#' the same time never get one number (two sensitivity analyses without one variant each even had the same folder name).
next_pair_idx <- function(study) {
  have <- studio_pair_folders(study); used <- as.integer(sub("^P([0-9]+)_.*", "\\1", have)); k <- length(have) + 1L
  d <- file.path(study, ".engine", "pair_numbers"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  free <- function(f) { p <- suppressWarnings(tryCatch(readLines(file.path(f, "pid"), n = 2L), error = function(e) character()))
    if (length(p) < 2L) return(isTRUE(as.numeric(difftime(Sys.time(), file.mtime(f), units = "secs")) > 60))
    identical(p[1], as.character(Sys.getpid())) || (exists(".bg_alive", mode = "function") && !.bg_alive(p[1], p[2])) }
  repeat {
    f <- file.path(d, paste0("P", k))
    if (!(k %in% used)) {
      if (dir.exists(f) && free(f)) unlink(f, recursive = TRUE)
      if (dir.create(f, showWarnings = FALSE)) { writeLines(c(Sys.getpid(), format(Sys.time(), "%Y-%m-%d %H:%M:%S")), file.path(f, "pid")); return(k) }
      if (!dir.exists(f)) return(k)
    }
    k <- k + 1L
  }
}

#' The same exposure and outcome labels always map to the same pair folder (so a second run is a reuse, not a duplicate).
studio_pair_index <- function(study, exposure_label, outcome_label) {
  existing <- studio_pair_folders(study)
  key <- sub("^P[0-9]+_", "", pair_folder_name(1L, exposure_label, outcome_label))
  hit <- which(sub("^P[0-9]+_", "", existing) == key)
  if (length(hit)) return(as.integer(sub("^P([0-9]+)_.*", "\\1", existing[hit[1]])))
  length(existing) + 1L
}

# ---- demo data (SIMULATED; the real public GWAS download is a later milestone) ------------------------------------------
demo_pair <- function(engine_dir) {
  f <- file.path(engine_dir, "demo", "demo_pair_iv.csv")
  if (!file.exists(f)) stop("Demo data file is missing: ", f)
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  d$mr_keep <- as.logical(d$mr_keep)
  list(exposure_label = "Demo exposure", outcome_label = "Demo outcome",
       input = list(kind = "pair_iv", data = d, exposure_id = "demo:simulated-exposure",
                    outcome_id = "demo:simulated-outcome", outcome_scale = "beta", exposure_scale = "beta"))
}

# ---- demo catalogue: SIMULATED traits so every screen can be tested before the real catalogue exists --------------------
DEMO_EXPOSURES <- data.frame(id = c("expA", "expB", "expC", "expD"), name = paste("Simulated exposure", LETTERS[1:4]),
                             n = c(173082, 681275, 757601, 204402), stringsAsFactors = FALSE)
DEMO_OUTCOMES <- data.frame(id = c("outA", "outB", "outC", "outD"), name = paste("Simulated outcome", LETTERS[1:4]),
                            n = c(184305, 392423, 440328, 487511), stringsAsFactors = FALSE)
DEMO_EFFECT <- matrix(c(0.30, 0.00, -0.15, 0.10,
                        0.00, 0.25,  0.00, 0.05,
                        0.20, 0.00,  0.00, 0.35,
                        0.00, 0.10, -0.25, 0.00), nrow = 4, byrow = TRUE, dimnames = list(DEMO_EXPOSURES$id, DEMO_OUTCOMES$id))

demo_catalogue <- function() {
  mk <- function(d) lapply(seq_len(nrow(d)), function(i) list(id = d$id[i], name = d$name[i], src = "Demo, simulated", n = format(d$n[i], big.mark = ","), anc = "EUR"))
  list(exposures = mk(DEMO_EXPOSURES), outcomes = mk(DEMO_OUTCOMES))
}
#' Datasets imported by the user, offered next to the simulated traits. An exposure must be marked as already independent, or set to be clumped on this computer (Round 19).
# Round 89: what a Data library dataset is ready for in a role, as a short label on the Data screen (txt) and its level (ok, note, warn).
.lib_ready <- function(r, role, panel = tryCatch(ld_panel_dir(), error = function(e) "")) {
  st <- r$source$type %||% ""; f <- r$facts %||% list(); fe <- r$source$for_exposure
  if (identical(role, "exposure")) {
    if (identical(f$independent, "clump") || identical(st, "opengwas_vcf")) {
      pop <- f$clump_pop %||% tryCatch(ld_pop_for(f$ancestry), error = function(e) NA); if (is.null(pop) || is.na(pop) || !nzchar(pop)) pop <- "EUR"
      if (!nzchar(panel) || !file.exists(file.path(panel, paste0(pop, ".bed")))) return(list(txt = sprintf("Clumped here at Check: needs the 1000 Genomes %s panel (Settings, LD reference panel)", pop), lvl = "warn"))
      return(list(txt = if (identical(st, "opengwas_vcf")) "Complete GWAS: clumped here at Check; genome-wide methods" else "Clumped here at Check (PLINK, 1000 Genomes)", lvl = "ok"))
    }
    if (identical(st, "opengwas") && identical(r$source$params$where, "list")) return(list(txt = "Instruments listed by you, values from OpenGWAS (not clumped here)", lvl = "ok"))   # Round 123 (I-485)
    if (identical(st, "opengwas") && identical(r$source$params$where, "local")) return(list(txt = sprintf("Instruments, clumped on this computer when downloaded (1000 Genomes %s)", r$source$params$pop %||% "EUR"), lvl = "ok"))
    return(list(txt = if (identical(st, "opengwas")) "Instruments, clumped on OpenGWAS" else "Independent instruments, as imported", lvl = "ok"))
  }
  # I-407: said plainly (it read "Looked up for fxg; looked up again for other OpenGWAS exposures")
  if (!is.null(fe)) return(list(txt = sprintf("Downloaded at the instruments of %s; looked up again at the instruments of any other OpenGWAS exposure it is paired with", fe), lvl = "note"))
  if (identical(st, "opengwas_vcf") || identical(f$scope, "genomewide")) return(list(txt = "Complete GWAS: any exposure; genome-wide methods", lvl = "ok"))
  list(txt = "Selected variants only: an exposure's instruments must be among them", lvl = "note")
}
#' Round 116 (I-28): the unit of a dataset's effects as its source states it ("year", "SD (kg/m^2)", "log odds"), or "" when unknown.
#' Round 117 (I-56): the trait as the GWAS source names it (OpenGWAS trait, complete GWAS), or "" when the source does not say (an import).
# ---- Round 119 (L1: I-120 to I-124, I-126d, I-151): one identity for every dataset ----------------------------------------------
# Every final output names a dataset by the trait its source gives and the source's ID (never the Data library name the analyst
# typed, never the study name). Fields missing from an older recipe are read from the local copy of the OpenGWAS catalogue.
.ds_na <- function(x) { x <- as.character(unlist(x %||% "")); if (!length(x) || is.na(x[1]) || x[1] %in% c("NA", "NULL", "NaN", "")) "" else trimws(x[1]) }
.ds_num <- function(x) { v <- suppressWarnings(as.numeric(.ds_na(x))); if (length(v) && is.finite(v)) v else NA_real_ }
ds_build_text <- function(b) { b <- .ds_na(b); if (!nzchar(b)) return(""); if (grepl("38", b)) "GRCh38 (hg38)" else if (grepl("37|19", b)) "GRCh37 (hg19)" else b }
ds_identity_recipe <- function(r, nm = "") {
  s <- r$source %||% list(); f <- r$facts %||% list(); type <- .ds_na(s$type)
  if (!nzchar(type)) type <- if (!is.null(r$original)) "import" else "library"
  og <- type %in% c("opengwas", "opengwas_vcf"); sid <- .ds_na(s$id)
  crow <- if (og && nzchar(sid)) tryCatch({ cc <- ogw_catalogue_read(); if (is.null(cc) || !any(cc$id == sid)) NULL else as.list(cc[cc$id == sid, , drop = FALSE][1, ]) }, error = function(e) NULL) else NULL
  pick <- function(k, k2 = k) { v <- .ds_na(s[[k]]); if (!nzchar(v) && !is.null(crow)) v <- .ds_na(crow[[k2]]); v }
  file <- .ds_na(r$original$file %||% s$file)
  trait <- if (og) pick("trait") else .ds_na(f[["source_trait"]] %||% s$trait)
  if (!nzchar(trait) && nzchar(file)) trait <- sub("\\.(txt|tsv|csv|vcf)?(\\.(gz|bgz|zip))?$", "", file, ignore.case = TRUE)
  if (!nzchar(trait)) trait <- .ds_na(r$trait %||% nm)
  src <- if (og) sprintf("OpenGWAS %s%s", sid, if (identical(type, "opengwas_vcf")) ", complete GWAS" else "") else if (nzchar(file)) paste("file", file) else "Data library"
  run_id <- if (og && nzchar(sid)) sid else if (nzchar(file)) paste0("file:", file) else paste0("library:", .ds_na(r$trait %||% nm))
  n <- .ds_num(pick("sample_size")); if (!is.finite(n)) n <- .ds_num(f[["n"]]); nc <- .ds_num(pick("ncase")); if (!is.finite(nc)) nc <- .ds_num(f[["ncase"]]); nn <- .ds_num(pick("ncontrol")); if (!is.finite(nn)) nn <- .ds_num(f[["ncontrol"]])
  if (!is.finite(n) && is.finite(nc) && is.finite(nn)) n <- nc + nn
  kind <- .ds_na(f[["kind"]]); if (!nzchar(kind) && is.finite(nc) && nc > 0) kind <- "binary"
  list(lib = .ds_na(r$trait %||% nm), type = type, id = sid, run_id = run_id, trait = trait, source = src, label = sprintf("%s (%s)", trait, src),
       consortium = sub("[ ,;]+$", "", pick("consortium")), author = pick("author"), year = pick("year"), pmid = .ds_na(s$pmid %||% f[["pmid"]] %||% crow$pmid), sex = pick("sex"),
       population = pick("population"), ancestry = .ds_na(f[["ancestry"]]), n = n, ncase = nc, ncontrol = nn, unit = if (nzchar(pick("unit"))) pick("unit") else .ds_na(f[["unit"]]), kind = kind,
       category = pick("category"), subcategory = pick("subcategory"), nsnp = .ds_num(pick("nsnp")), build = ds_build_text(if (nzchar(pick("build"))) pick("build") else f[["build"]]),
       note = pick("gwas_note", "note"), file = file, downloaded = .ds_na(s$downloaded_at %||% s$downloaded %||% r$saved_at))
}
ds_identity <- function(id, root = studies_root()) {
  id <- .ds_na(id)
  if (!startsWith(id, "lib:")) { t0 <- sub("^demo:", "", id); return(list(lib = t0, type = "simulated", id = t0, run_id = id, trait = t0, source = "simulated", label = t0)) }
  nm <- sub("^lib:", "", id); r <- tryCatch(library_recipe(nm, root), error = function(e) NULL)
  if (is.null(r)) return(list(lib = nm, type = "library", id = "", run_id = paste0("library:", nm), trait = nm, source = "Data library", label = nm))
  ds_identity_recipe(r, nm)
}
#' Labels and IDs a run writes into its scripts, tables and folder name: the dataset's trait and source ID for library datasets,
#' with any sensitivity tag (" [without 2]") kept; several exposures joined by " + " (IDs by "|"). Simulated traits keep theirs.
ds_run_side <- function(label, ids, root = studies_root()) {
  ids <- strsplit(.ds_na(ids), "|", fixed = TRUE)[[1]]
  if (!length(ids) || !all(startsWith(ids, "lib:"))) return(list(label = label, id = paste(ids, collapse = "|")))
  tag <- regmatches(label, regexpr(" \\[[^]]+\\]$", label)); tag <- if (length(tag)) tag else ""
  d <- lapply(ids, ds_identity, root = root)
  list(label = paste0(paste(vapply(d, `[[`, "", "label"), collapse = " + "), tag), id = paste(vapply(d, `[[`, "", "run_id"), collapse = "|"))
}
ds_label <- function(id, fallback = "", root = studies_root()) { id <- .ds_na(id); if (!startsWith(id, "lib:")) return(if (nzchar(fallback)) fallback else id); ds_identity(id, root)$label }
#' The Data library id ("lib:<name>") of a dataset named in a run's tables by its source ID; the id itself when it is already one or
#' none matches. Used where older code looks up a dataset's unit or recipe from an estimate table.
ds_lib_id <- function(run_id, root = studies_root()) {
  run_id <- .ds_na(run_id); if (!nzchar(run_id) || startsWith(run_id, "lib:") || startsWith(run_id, "demo:")) return(run_id)
  d <- library_dir(root); if (!dir.exists(d)) return(run_id)
  for (nm in list.files(d)) { r <- tryCatch(library_recipe(nm, root), error = function(e) NULL); if (is.null(r)) next
    if (identical(ds_identity_recipe(r, nm)$run_id, run_id)) return(paste0("lib:", nm)) }
  run_id
}
#' Round 119 (I-126d): a dataset on the Check page: its Data library name with the source trait and ID beside it,
#' "Insom alzh (Sleeplessness / insomnia, ukb-b-3957)"; several exposures joined by " + ". Simulated traits keep their name.
ds_check_name <- function(ids, label) {
  ids <- strsplit(.ds_na(ids), "|", fixed = TRUE)[[1]]; labs <- strsplit(as.character(label %||% ""), " + ", fixed = TRUE)[[1]]
  if (!length(ids) || !all(startsWith(ids, "lib:"))) return(label)
  one <- function(i) { d <- tryCatch(ds_identity(i), error = function(e) NULL); if (is.null(d)) return(sub("^lib:", "", i)); src <- if (nzchar(d$id %||% "")) d$id else d$file %||% ""
    inner <- paste(c(if (!startsWith(d$lib, d$trait)) gsub(")", "]", gsub("(", "[", d$trait, fixed = TRUE), fixed = TRUE), if (nzchar(src) && !grepl(src, d$lib, fixed = TRUE)) src), collapse = ", "); if (nzchar(inner)) sprintf("%s (%s)", d$lib, inner) else d$lib }
  paste(vapply(ids, one, ""), collapse = " + ")
}
dataset_trait <- function(r) { u <- as.character(r$source$trait %||% ""); if (length(u) != 1L || is.na(u) || u %in% c("NA", "NULL")) "" else trimws(u) }
#' A-723: a yes/no trait analysed on the 0/1 (linear) scale and not converted. OpenGWAS calls the unit of some of these GWAS "SD" or gives none; the effect is a difference
#' in probability. A very large dataset is only read for this when it was checked before (quick), so that the Data library opens at once.
UNIT01 <- "0/1 scale, a difference in probability"
.is_01 <- function(r, root = studies_root(), quick = FALSE) identical(r$facts$kind, "binary") && is.null(r$scale_conversion) && length(r$trait) == 1L &&
  (!quick || isTRUE(as.numeric(r$rows_kept %||% 0)[1] <= 2e5) || file.exists(file.path(library_dir(root), basename(r$trait), "validation.json"))) &&
  identical(tryCatch(.eff_scale(r, root = root), error = function(e) ""), "beta")
dataset_unit <- function(r, root = studies_root(), quick = FALSE) { if (.is_01(r, root, quick)) return(UNIT01); u <- as.character(r$source[["unit"]] %||% r$facts[["unit"]] %||% ""); if (length(u) != 1L || is.na(u) || u %in% c("NA", "NULL")) "" else trimws(u) }
#' "per year", "per SD", or "per unit" when the unit is not known.
unit_phrase <- function(u) { u <- trimws(as.character(u %||% "")); if (!nzchar(u)) return("per unit"); if (identical(u, UNIT01)) return("per unit on the 0/1 scale"); if (grepl("^SD\\b|standard deviation", u, ignore.case = TRUE)) return("per SD")
  if (grepl("log ?odds|^log ?OR$", u, ignore.case = TRUE)) return("per unit of log odds")
  if (grepl("^(ln|log|log10|log2|loge)\\b", u, ignore.case = TRUE)) return(paste("per unit of", u))   # Round 122 (I-458): "per unit of ln(mg/dL)", never "per ln"
  paste("per", sub("s$", "", sub("\\s*\\(.*$", "", u))) }
library_catalogue <- function(root = studies_root()) {
  recs <- tryCatch(library_list(root), error = function(e) list())
  mk <- function(r, role) list(id = paste0("lib:", r$trait), name = r$trait, conv = r$scale_conversion$date %||% "", gwas = r$source$id %||% "", src = if (identical(r$source$type, "opengwas")) "OpenGWAS" else if (identical(r$source$type, "opengwas_vcf")) "OpenGWAS, complete GWAS" else "Imported", n = { nt <- dataset_n_text(r, root); if (nzchar(nt)) nt else "unknown" }, anc = .gwas_pop(r) %||% r$facts$ancestry %||% "?", ready = .lib_ready(r, role)$txt, ready_lvl = .lib_ready(r, role)$lvl, pub = sub("^\\((.*)\\)$", "\\1", gwas_cite_rec(r)), unit = { u <- dataset_unit(r, root, quick = TRUE); if (!nzchar(u) && role == "exposure" && identical(r$facts$kind, "binary")) "log odds" else u }, trait = dataset_trait(r), saved = as.character(r$saved_at %||% r$source$downloaded_at %||% ""))   # Round 89: what the dataset is ready for; Round 116: its unit (I-28) and when it was saved (I-25)
  list(exposures = lapply(Filter(function(r) isTRUE(r$usable_as_exposure), recs), mk, role = "exposure"),
       outcomes = lapply(Filter(function(r) isTRUE(r$usable_as_outcome), recs), mk, role = "outcome"))
}
# Round 80: the population OpenGWAS gives for a downloaded GWAS ("European", "Mixed", ...), as a panel code where there is one; NULL otherwise
.gwas_pop <- function(rec) if ((rec$source$type %||% "") %in% c("opengwas", "opengwas_vcf") && length(rec$source$population)) .ogw_ancestry(rec$source$population) else NULL
#' Round 134 (A-160): the 1000 Genomes population for the LD of a dataset: that of its GWAS, else the panel the analyst chose for it (a mixed sample); NA when neither is known.
.ld_pop_rec <- function(rec, own = FALSE) { for (v in c(list(.gwas_pop(rec), rec$facts$ancestry), if (!own) list(rec$facts$clump_pop, rec$source$params$pop))) { p <- if (length(v)) ld_pop_for(as.character(unlist(v))[1]) else NA_character_; if (!is.na(p)) return(p) }; NA_character_ }
#' Round 134 (A-188): the panel of a pair. The ancestry of the exposure, then of the outcome; only when neither has a panel, the panel their variants were clumped with
#' (EUR is also written there by the app itself for a mixed sample). attr "clump" says that the panel is not that of the data.
.ld_pop_pair <- function(recs) { o <- vapply(recs, .ld_pop_rec, "", own = TRUE); o <- o[!is.na(o)]; if (length(o)) return(o[[1]]); a <- vapply(recs, .ld_pop_rec, ""); a <- a[!is.na(a)]; if (length(a)) structure(a[[1]], clump = TRUE) else NA_character_ }
catalogue_all <- function(root = studies_root()) {
  d <- demo_catalogue(); l <- library_catalogue(root)
  list(exposures = c(l$exposures, d$exposures), outcomes = c(l$outcomes, d$outcomes))
}
#' Round 134 (A-097): seed of an analysis across pairs, without the number of the pair (P07_); a script that exists keeps its seed, so a saved result replays.
.across_seed <- function(method, folder, script = NULL) {
  if (!is.null(script) && file.exists(script)) { l <- grep("^seed <- [0-9]+L", readLines(script, warn = FALSE), value = TRUE); if (length(l)) return(as.integer(sub("^seed <- ([0-9]+)L.*", "\\1", l[1]))) }
  .seed_of(paste(method, sub("^[A-Z]+[0-9]+_", "", folder)))
}
.seed_of <- function(x) sum(utf8ToInt(x) * seq_along(utf8ToInt(x))) %% 2147483647

#' One simulated pair of 40 instruments. The instruments belong to the exposure; the outcome noise belongs to the pair.
# Round 45: bidirectional MR on the simulated traits. The reverse direction uses instruments of the outcome trait (other
# variants) and their effects on the exposure trait. True reverse effects: none, except outcome B on exposure B (0.10), so
# the demo shows one pair with an effect in both directions and the rest in one direction only.
DEMO_REVERSE <- matrix(0, 4, 4, dimnames = list(DEMO_OUTCOMES$id, DEMO_EXPOSURES$id)); DEMO_REVERSE["outB", "expB"] <- 0.10
demo_reverse_input <- function(out_as_exp, exp_as_out) {
  oi <- match(out_as_exp, DEMO_OUTCOMES$id); ei <- match(exp_as_out, DEMO_EXPOSURES$id); k <- 40L
  set.seed(.seed_of(paste("rev", out_as_exp)))
  bx <- runif(k, 0.02, 0.12) * sample(c(-1, 1), k, replace = TRUE); sx <- runif(k, 0.005, 0.012); eaf <- round(runif(k, 0.1, 0.9), 3)
  set.seed(.seed_of(paste("rev", out_as_exp, exp_as_out)))
  sy <- runif(k, 0.008, 0.02); by <- DEMO_REVERSE[oi, ei] * bx + rnorm(k, 0.001, 0.006) + rnorm(k, 0, sy)
  d <- data.frame(variant_id = sprintf("demo:%d:C:T", seq_len(k) * 1000 + 500), ea = "C", oa = "T", beta_x = round(bx, 6), se_x = round(sx, 6),
                  eaf_x = eaf, beta_y = round(by, 6), se_y = round(sy, 6), eaf_y = eaf, p_x = signif(2 * pnorm(-abs(bx / sx)), 6),
                  p_y = signif(2 * pnorm(-abs(by / sy)), 6), n_x = DEMO_OUTCOMES$n[oi], n_y = DEMO_EXPOSURES$n[ei],
                  harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  list(exposure_label = DEMO_OUTCOMES$name[oi], outcome_label = DEMO_EXPOSURES$name[ei],
       input = list(kind = "pair_iv", data = d, exposure_id = paste0("demo:", out_as_exp), outcome_id = paste0("demo:", exp_as_out), outcome_scale = "beta", exposure_scale = "beta"))
}

demo_input <- function(exp_id, out_id) {
  if (exp_id %in% DEMO_OUTCOMES$id && out_id %in% DEMO_EXPOSURES$id) return(demo_reverse_input(exp_id, out_id))
  ei <- match(exp_id, DEMO_EXPOSURES$id); oi <- match(out_id, DEMO_OUTCOMES$id)
  if (is.na(ei) || is.na(oi)) stop("Unknown demo trait.")
  k <- 40L
  set.seed(.seed_of(exp_id))
  bx <- runif(k, 0.02, 0.12) * sample(c(-1, 1), k, replace = TRUE); sx <- runif(k, 0.005, 0.012); eaf <- round(runif(k, 0.1, 0.9), 3)
  set.seed(.seed_of(paste(exp_id, out_id)))
  sy <- runif(k, 0.008, 0.02); by <- DEMO_EFFECT[ei, oi] * bx + rnorm(k, 0.001, 0.006) + rnorm(k, 0, sy)
  d <- data.frame(variant_id = sprintf("demo:%d:A:G", seq_len(k) * 1000), ea = "A", oa = "G", beta_x = round(bx, 6), se_x = round(sx, 6),
                  eaf_x = eaf, beta_y = round(by, 6), se_y = round(sy, 6), eaf_y = eaf, p_x = signif(2 * pnorm(-abs(bx / sx)), 6),
                  p_y = signif(2 * pnorm(-abs(by / sy)), 6), n_x = DEMO_EXPOSURES$n[ei], n_y = DEMO_OUTCOMES$n[oi],
                  harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  list(exposure_label = DEMO_EXPOSURES$name[ei], outcome_label = DEMO_OUTCOMES$name[oi],
       input = list(kind = "pair_iv", data = d, exposure_id = paste0("demo:", exp_id), outcome_id = paste0("demo:", out_id), outcome_scale = "beta", exposure_scale = "beta"))
}

.vkey <- function(d) {
  if ("snp" %in% names(d) && any(nzchar(d$snp))) return(list(key = tolower(d$snp), kind = "rsID"))   # Round 134 (A-201): in small letters, as TwoSampleMR returns them; an ID such as 1:752566:G:A was not found again after harmonisation
  if (all(c("chr", "pos") %in% names(d))) return(list(key = paste0(d$chr, ":", if (is.numeric(d$pos)) sprintf("%.0f", d$pos) else d$pos), kind = "position"))   # Round 144 (A-617): a position stored as a decimal number became "5.4e+07" and was not found in a dataset that stores whole numbers
  stop("The dataset has neither variant IDs nor chromosome and position.")
}

#' A pair of imported datasets, made ready for the methods: instruments are the exposure variants with P below the threshold (the file must
#' already hold independent variants), looked up in the outcome and harmonised with TwoSampleMR::harmonise_data (action 2: palindromic
#' variants are aligned by allele frequency or dropped; action 1, keeping them, when both files are declared forward strand). Every instrument that is lost on the way is counted in the `ledger`.
#' Round 28: `ties` = "strongest" builds the tie sensitivity analysis instead: in every region where equal P values decided the lead
#' variant, the variant with the larger |beta/SE| is used. The ledger's `ties` entry says how many regions that changes.
#' Round 113: the instrument P threshold belongs to the dataset, not to the Data screen. An OpenGWAS download keeps the P of its
#' download, a full GWAS clumped on this computer the P set at import (facts$clump_p, 5e-8 when the dataset predates it), and a file
#' declared to hold independent instruments is used as it is (P < 1). A threshold given by the caller (a saved pair, a test) wins.
lib_pthr <- function(recipe, pthr = NULL) {
  v <- suppressWarnings(as.numeric(unlist(pthr))); if (length(v) == 1L && is.finite(v) && v > 0) return(v)
  num <- function(x) { x <- suppressWarnings(as.numeric(unlist(x))); if (length(x) == 1L && is.finite(x) && x > 0 && x <= 1) x else NULL }
  f <- recipe$facts %||% list()
  if (identical(f$independent, "clump")) return(num(f[["clump_p"]]) %||% 5e-8)   # exact name: f$clump_p would match clump_pop
  if (identical(recipe$source$type, "opengwas")) return(num(recipe$source$params$pval) %||% 1)
  1
}
#' Round 125 (I-526): the clumping an exposure dataset was prepared with, from its own recipe. An OpenGWAS download states it in
#' source$params, a file clumped at import in facts. NULL when the dataset does not say, for example a file declared independent.
lib_clump <- function(recipe) {
  num <- function(x) { v <- suppressWarnings(as.numeric(unlist(x))); if (length(v) == 1L && is.finite(v) && v > 0) v else NULL }
  s <- recipe$source %||% list(); f <- recipe$facts %||% list()
  cl <- identical(f$independent, "clump")
  r2 <- num(s$params$r2) %||% (if (cl) num(f$clump_r2) else NULL)
  kb <- num(s$params$kb) %||% (if (cl) num(f$clump_kb) else NULL)
  if (is.null(r2) || is.null(kb)) NULL else list(r2 = r2, kb = kb)
}
#' Round 125 (I-526): the clumping every exposure of a multivariable model was prepared with, when they all state the same one.
#' The joint set then follows it, so a model is never built from instruments clumped more strictly than the exposures a paper
#' describes. NULL when the exposures disagree or do not say, and the study's own setting is used instead.
mv_ex_clump <- function(ex_ids, root = studies_root()) {
  ids <- as.character(unlist(ex_ids)); if (length(ids) < 2L || !all(startsWith(ids, "lib:"))) return(NULL)
  cs <- lapply(ids, function(i) tryCatch(lib_clump(.lib_recipe0(sub("^lib:", "", i), root)), error = function(e) NULL))
  if (any(vapply(cs, is.null, TRUE))) return(NULL)
  r2 <- unique(vapply(cs, function(x) x$r2, 0)); kb <- unique(vapply(cs, function(x) x$kb, 0))
  if (length(r2) != 1L || length(kb) != 1L) NULL else list(r2 = r2, kb = kb)
}
#' Round 119 (I-231): the words for the instrument threshold of a pair, for the narration. With no threshold from the screen each
#' exposure dataset's own is used (lib_pthr), so that one is named, never "P NULL"; a dataset without a threshold keeps its saved variants.
pthr_words <- function(pt, ex_ids, root = studies_root()) {
  v <- if (!is.null(pt)) pt else unique(unlist(lapply(as.character(unlist(ex_ids)), function(id) if (startsWith(id, "lib:")) tryCatch(lib_pthr(.lib_recipe0(sub("^lib:", "", id), root)), error = function(e) NULL) else NULL)))
  v <- v[is.finite(v)]
  if (!length(v)) return("keeping the instruments the exposure dataset provides")
  if (length(v) > 1L) return("keeping the variants below each exposure dataset's own P threshold")
  if (v >= 1) "keeping the variants saved in the exposure dataset (no P threshold)" else paste("keeping the variants below P", format(v)) }
#' The threshold the screen sent: NULL when it sent none, so lib_pthr() uses the dataset's own.
.ui_pthr <- function(x) { v <- suppressWarnings(as.numeric(unlist(x))); if (length(v) == 1L && is.finite(v) && v > 0) v else NULL }
#' Round 109: action, the harmonisation action 1, 2 or 3 chosen by the analyst (NULL: 1 for forward-strand files, else 2).
#' Round 119 (I-127): pal holds cut and nofreq, only for the palindromic sensitivity runs.
#' Round 120 (I-421): the scale of a dataset's effects in the analysis. A binary GWAS gives log odds ratios, unless its effects are on the 0/1
#' (linear) scale (validator row B10, for example BOLT-LMM in UK Biobank) and were not converted: those are differences in risk, so "beta",
#' and no odds ratio is shown for them. A converted dataset (scale_conversion) is on the log odds scale.
.eff_scale <- function(rec, name = rec$trait, root = studies_root()) {
  if (!identical(rec$facts$kind, "binary")) return("beta")
  if (!is.null(rec$scale_conversion)) return("log_or")
  r <- tryCatch(dataset_validate_cached(name, root), error = function(e) NULL)
  if (is.data.frame(r) && nrow(r) && any(r$code %in% "B10" & r$level %in% "REVIEW" & r$what %in% "Effects on the 0/1 scale")) "beta" else "log_or"
}
#' Round 123 (I-504): the instruments below the threshold. OpenGWAS selects P <= threshold and rounds P, so a variant it returned with P exactly
#' at the threshold of the download is an instrument (as in TwoSampleMR and in a joint set); for any other threshold P < threshold.
.below_p <- function(p, thr, rec) { t0 <- suppressWarnings(as.numeric(rec$source$params$pval %||% NA)); own <- identical(rec$source$type, "opengwas") && length(t0) == 1L && is.finite(t0) && isTRUE(all.equal(t0, thr, tolerance = 1e-9))
  is.finite(p) & (p < thr | (own & p <= thr * (1 + 1e-9))) }
library_pair_input <- function(exp_id, out_id, pthr = 5e-8, root = studies_root(), ties = c("server", "strongest"), maf_min = check_opt("maf_min"), action = NULL, pal = NULL, clump = NULL) {
  ties <- match.arg(ties)
  ex <- library_dataset(sub("^lib:", "", exp_id), root); ou <- library_dataset(sub("^lib:", "", out_id), root)
  if (!isTRUE(ex$recipe$usable_as_exposure)) stop("\"", ex$recipe$trait, "\" is neither marked as a set of independent instruments nor set to be clumped on this computer, so it cannot be an exposure. Import it again and answer the question about independent variants. Import a file that holds only clumped, genome-wide significant variants and answer \"Yes\" to the question about independent variants.")
  if (!isTRUE(ou$recipe$usable_as_outcome)) stop("\"", ou$recipe$trait, "\" was imported as an exposure only.")
  fe <- ou$recipe$source$for_exposure
  # Round 116 (I-27): an outcome looked up for another copy of the same instruments (same checksum) pairs with this exposure too
  same_inst <- nzchar(ou$recipe$source$params$exposure_sha256 %||% "") && identical(ou$recipe$source$params$exposure_sha256, ex$recipe$original$sha256)
  if (!is.null(fe) && !identical(fe, ex$recipe$trait) && !same_inst) stop("\"", ou$recipe$trait, "\" was downloaded only for the instruments of \"", fe, "\", so it cannot be paired with \"", ex$recipe$trait, "\". Download this outcome again for the exposure you want (Data library).")
  kx <- .vkey(ex$data); ky <- .vkey(ou$data)
  if (!identical(kx$kind, ky$kind)) stop("One dataset identifies variants by rsID and the other only by chromosome and position, so they cannot be matched. Import both with the same kind of ID.")
  X <- ex$data; X$key <- kx$key; Y <- ou$data; Y$key <- ky$key
  if (!("p" %in% names(X))) X$p <- 2 * stats::pnorm(-abs(X$beta / X$se))
  led <- list(candidates = nrow(X)); pthr <- lib_pthr(ex$recipe, pthr)   # Round 113
  X <- X[.below_p(X$p, pthr, ex$recipe), , drop = FALSE]
  # Round 131 (A-037): a variant whose exposure effect is exactly 0 has no ratio estimate (division by 0) and stopped several methods; only a file without a P threshold can hold one
  z0 <- X$beta %in% 0; led$zero_effect <- sum(z0); X <- X[!z0, , drop = FALSE]; led$instruments <- nrow(X)
  sel <- NULL
  if (identical(ex$recipe$facts$independent, "clump")) {   # Round 19: clump the candidates on this computer (PLINK + 1000 Genomes)
    f <- ex$recipe$facts; num <- function(v, d) { v <- suppressWarnings(as.numeric(v %||% d)); if (length(v) == 1L && is.finite(v)) v else d }
    if (!identical(kx$kind, "rsID")) stop("\"", ex$recipe$trait, "\" identifies variants by position only. Clumping needs rsIDs, so it cannot be clumped on this computer.")
    if (!nrow(X)) stop("No variant in \"", ex$recipe$trait, "\" reaches P < ", format(pthr, scientific = TRUE), ", so there is nothing to clump.")
    cr2 <- num(clump$r2 %||% f$clump_r2, 0.001); ckb <- num(clump$kb %||% f$clump_kb, 10000); cpop <- f$clump_pop %||% ld_pop_for(f$ancestry)
    .say(sprintf("Clumping %s variants of %s below P %s on this computer with PLINK and the 1000 Genomes %s panel", format(nrow(X), big.mark = ","), ex$recipe$trait, format(pthr), cpop), "Clumping keeps the strongest variant of each region and removes those in linkage disequilibrium with it, so the instruments are independent.")
    sel <- ld_clump_cached(ex$dir, X$key, X$p, cr2, ckb, cpop)   # Round 28: PLINK's own order for equal P, as ieugwasr::ld_clump_local
    alt <- if (anyDuplicated(X$p[is.finite(X$p)])) ld_clump_cached(ex$dir, X$key, X$p, cr2, ckb, cpop, z = X$beta / X$se, tie_order = "strongest") else NULL
    led$ties <- ld_tie_summary(sel, alt)
    if (identical(ties, "strongest")) sel <- alt %||% sel
    X <- X[X$key %in% sel$variant_id[sel$status == "index"], , drop = FALSE]
    led$below_threshold <- led$instruments; led$instruments <- nrow(X)
    led$clump <- c(attr(sel, "settings"), list(clumped = sum(sel$status == "clumped"), not_in_panel = sum(sel$status == "not_in_panel"), kept = nrow(X)))
  }
  if (!is.null(ex$recipe$clump) && identical(ex$recipe$source$params$where, "local")) {   # Round 22: an OpenGWAS exposure clumped on this computer at download
    if (lib_table_exists(ex$dir, "instrument_selection")) {
      s0 <- lib_table_read(ex$dir, "instrument_selection")
      # Clumping keeps variants in order of P, so the clumped set of the candidates below a stricter threshold is exactly the
      # clumped set restricted to that threshold: the selection is cut, not clumped again.
      sel <- s0[.below_p(s0$p, pthr, ex$recipe), , drop = FALSE]; rownames(sel) <- NULL
      st0 <- ex$recipe$clump[intersect(c("r2", "kb", "pop", "panel", "plink", "command", "tie_break", "tie_order"), names(ex$recipe$clump))]
      if (lib_table_exists(ex$dir, "instrument_selection_ties")) {   # Round 28: the same candidates with equal P broken by |beta/SE|
        a0 <- lib_table_read(ex$dir, "instrument_selection_ties")
        alt <- a0[.below_p(a0$p, pthr, ex$recipe), , drop = FALSE]; rownames(alt) <- NULL
        led$ties <- ld_tie_summary(sel, alt)
        if (identical(ties, "strongest")) {
          if (!lib_table_exists(ex$dir, "candidates")) stop("The downloaded candidates of \"", ex$recipe$trait, "\" are missing, so the tie sensitivity analysis cannot be built. Download the exposure again.")
          cd <- lib_table_read(ex$dir, "candidates"); cd$key <- cd$snp
          X <- cd[cd$key %in% alt$variant_id[alt$status == "index"], intersect(names(X), names(cd)), drop = FALSE]
          sel <- alt; st0$tie_break <- "equal P ordered by |beta/SE|"; st0$tie_order <- "strongest"
        }
      } else if (identical(ties, "strongest")) stop("\"", ex$recipe$trait, "\" has no tied P values that change a lead variant, so there is no tie sensitivity analysis to run.")
      attr(sel, "settings") <- st0
      led$below_threshold <- nrow(sel); led$instruments <- nrow(X)
      led$clump <- c(attr(sel, "settings"), list(clumped = sum(sel$status == "clumped"), not_in_panel = sum(sel$status == "not_in_panel"), kept = sum(sel$status == "index"), at_download = TRUE))
    }
  }
  if (is.null(sel) && is.null(ex$recipe$source$type) && identical(ex$recipe$facts$independent, "yes")) led$declared_independent <- TRUE
  if (is.null(sel) && identical(ex$recipe$source$type, "opengwas") && !identical(ex$recipe$source$params$where, "list")) {   # Round 28: clumped on the server; the ties cannot be checked here
    pt <- X$p[is.finite(X$p)]   # Round 31: floor_tied says whether the smallest P itself is shared (a storage floor such as 0 or 1e-200)
    led$ties <- list(server = TRUE, tied = .n_tied(pt), floor = if (length(pt)) min(pt) else NA_real_, floor_tied = length(pt) > 0 && sum(pt == min(pt)) > 1L)
  }
  if (identical(ties, "strongest")) {
    if (is.null(led$ties)) stop(if (is.null(sel)) paste0("MR Studio did not clump the instruments of \"", ex$recipe$trait, "\" (", if (identical(ex$recipe$source$params$where, "list")) "they were listed by you" else "the file was declared to hold independent variants", "), so there are no ties to break.") else paste0("No two candidates of \"", ex$recipe$trait, "\" share a P value, so there is no tie sensitivity analysis to run."))
    if (isTRUE(led$ties$server)) stop("The instruments of \"", ex$recipe$trait, "\" were clumped on the OpenGWAS server, so MR Studio cannot see which tied variants were left out. Download the exposure with clumping on this computer to run the tie sensitivity analysis.")
    if (!isTRUE(led$ties$regions > 0)) stop("No tied P value changed an instrument of \"", ex$recipe$trait, "\", so the tie sensitivity analysis would repeat the primary analysis.")
    lk <- ou$recipe$lookup
    if (identical(ou$recipe$source$type, "opengwas") && !is.null(lk) && is.null(lk[["tie_alternatives"]]))
      stop("\"", ou$recipe$trait, "\" was downloaded before MR Studio looked up the tie alternatives. Download the outcome again (under another name) to run the tie sensitivity analysis.")
    led$tie_order <- "strongest"
  }
  if (nrow(X) < 2L) stop(if (pthr >= 1) paste0("\"", ex$recipe$trait, "\" holds fewer than 2 usable variants. At least 2 instruments are needed.") else paste0("Fewer than 2 variants in \"", ex$recipe$trait, "\" reach P < ", format(pthr, scientific = TRUE), ". At least 2 instruments are needed."))
  Y <- Y[Y$key %in% X$key, , drop = FALSE]
  mr_ <- match_repeated(Y, X, ou$dir); Y <- mr_$d; led$other_row <- mr_$n   # Round 128 (A-011)
  px_ <- pal_proxy_check(Y, ou$dir, ou$recipe$facts$ancestry, identical(ou$recipe$facts$eaf_fill, "panel"), rsq = ou$recipe$source$params$rsq %||% 0.8); Y <- px_$d; led$proxy_strand <- px_$out   # Round 128 (A-014)
  led$in_outcome <- nrow(Y); led$missing_in_outcome <- led$instruments - nrow(Y); led$by_proxy <- if ("proxy_snp" %in% names(Y)) sum(!is.na(Y$proxy_snp) & nzchar(Y$proxy_snp)) else 0L
  if (nrow(Y) < 2L) stop("Fewer than 2 instruments of \"", ex$recipe$trait, "\" were found in \"", ou$recipe$trait, "\".")   # Round 136 (A-483): the exposure too, as a study can have several
  if ("proxy_snp" %in% names(Y)) { pk_ <- !is.na(Y$proxy_snp) & nzchar(Y$proxy_snp); led$proxies <- lapply(which(pk_), function(i) list(id = Y$key[i], proxy = Y$proxy_snp[i])) }   # Round 119 (I-116): which instruments entered through a proxy
  if (all(c("chr", "pos") %in% names(X))) led$pos <- stats::setNames(as.list(sprintf("%s:%s", X$chr, format(X$pos, scientific = FALSE, trim = TRUE))), X$key)   # Round 119 (I-128): positions for the variant tables
  fmt <- function(D, type) {
    D2 <- data.frame(SNP = D$key, beta = D$beta, se = D$se, effect_allele = D$ea, other_allele = D$oa, stringsAsFactors = FALSE)
    if ("eaf" %in% names(D) && any(is.finite(D$eaf))) D2$eaf <- D$eaf
    if ("p" %in% names(D)) D2$pval <- D$p
    if ("n" %in% names(D)) D2$samplesize <- D$n
    .no_eaf_warning(TwoSampleMR::format_data(D2, type = type, snp_col = "SNP", beta_col = "beta", se_col = "se", effect_allele_col = "effect_allele", other_allele_col = "other_allele",
      eaf_col = "eaf", pval_col = "pval", samplesize_col = "samplesize"))   # always a name: format_data skips a column that is absent, but fails on NULL (Round 26)
  }
  # Round 26: palindromic variants are kept (action 1) only when the analyst declared, for both files, that alleles are on the forward strand.
  fwd <- identical(ex$recipe$facts$strand, "forward") && identical(ou$recipe$facts$strand, "forward")
  act_used <- if (!is.null(action)) as.integer(action) else if (fwd) 1L else 2L; if (!act_used %in% 1:3) stop("The harmonisation action must be 1, 2 or 3.")
  H <- suppressWarnings(suppressMessages(TwoSampleMR::harmonise_data(fmt(X, "exposure"), fmt(Y, "outcome"), action = act_used)))
  if (!nrow(H)) stop("No instrument could be matched to the outcome.")
  oy <- stats::setNames(Y$ea, Y$key)
  # Round 128 (A-010): "flipped" also when the letters agree and the effect was turned round by the allele frequencies (a palindromic variant on the other strand)
  by0 <- Y$beta[match(H$SNP, Y$key)]; fy0 <- if ("eaf" %in% names(Y)) Y$eaf[match(H$SNP, Y$key)] else rep(NA_real_, nrow(H)); fy1 <- if ("eaf.outcome" %in% names(H)) H$eaf.outcome else rep(NA_real_, nrow(H))
  flipped <- toupper(H$effect_allele.exposure) != toupper(oy[H$SNP]) | (H$beta.outcome * by0 < 0) %in% TRUE | (by0 == 0 & abs(fy1 - fy0) > 1e-6) %in% TRUE
  # Round 128 (A-009): a palindromic variant whose outcome row has other alleles (A/T against A/G) is an allele mismatch, not an unclear strand, so no palindromic rule may bring it back
  pal_h <- H$palindromic %in% TRUE & !(H$remove %in% TRUE)
  act <- ifelse(H$mr_keep, ifelse(flipped, "flipped", "aligned"), ifelse(pal_h, "dropped_palindromic", "dropped_allele_mismatch"))
  col <- function(nm) if (nm %in% names(H)) H[[nm]] else rep(NA_real_, nrow(H))
  d <- data.frame(variant_id = H$SNP, ea = toupper(H$effect_allele.exposure), oa = toupper(H$other_allele.exposure), beta_x = H$beta.exposure, se_x = H$se.exposure,
                  eaf_x = col("eaf.exposure"), beta_y = H$beta.outcome, se_y = H$se.outcome, eaf_y = col("eaf.outcome"), p_x = col("pval.exposure"), p_y = col("pval.outcome"),
                  n_x = col("samplesize.exposure"), n_y = col("samplesize.outcome"), harmonise_action = act, mr_keep = H$mr_keep %in% TRUE, stringsAsFactors = FALSE)
  turned <- (flipped %in% TRUE)[order(d$p_x)]; d <- d[order(d$p_x), , drop = FALSE]; rownames(d) <- NULL
  led$flipped <- sum(d$harmonise_action == "flipped"); led$dropped_palindromic <- sum(d$harmonise_action == "dropped_palindromic")
  led$dropped_mismatch <- sum(d$harmonise_action == "dropped_allele_mismatch"); led$kept <- sum(d$mr_keep); led$threshold <- pthr; led$id_kind <- kx$kind
  led$strand <- if (fwd) "forward" else "unknown"; led$harmonise_action <- act_used; led$action_chosen <- !is.null(action)
  pal_v <- pal_h[match(d$variant_id, H$SNP)] %in% TRUE
  if (!is.null(pal)) d <- pal_rule(d, pal_v, as.numeric(pal$cut %||% PAL_CUT), pal$nofreq %||% "drop", turned)   # Round 119 (I-127): another cut-off, or forward strand for a dataset without frequencies
  led$kept_palindromic <- sum(pal_v & d$mr_keep); led$pal_cut <- as.numeric(pal$cut %||% PAL_CUT); led$pal_nofreq <- pal$nofreq %||% "drop"
  led$pal_table <- pal_table(d, pal_v, led$pal_cut, act_used)
  if (!is.null(pal)) { led$dropped_palindromic <- sum(d$harmonise_action == "dropped_palindromic"); led$flipped <- sum(d$harmonise_action == "flipped"); led$kept <- sum(d$mr_keep) }
  # Round 116 (I-26): why each palindromic variant was dropped. Without an allele frequency in the exposure (or the outcome) the strand cannot
  # be told, so every palindromic variant goes; with both, only those whose frequency is too close to 50% (TwoSampleMR: MAF above 0.42).
  dp <- d$variant_id[d$harmonise_action == "dropped_palindromic"]
  if (length(dp)) { ex_f <- if ("eaf" %in% names(X)) X$eaf[match(dp, X$key)] else rep(NA_real_, length(dp)); ou_f <- if ("eaf" %in% names(Y)) Y$eaf[match(dp, Y$key)] else rep(NA_real_, length(dp))
    led$pal_no_eaf_x <- sum(!is.finite(ex_f)); led$pal_no_eaf_y <- sum(is.finite(ex_f) & !is.finite(ou_f)); led$pal_maf <- sum(is.finite(ex_f) & is.finite(ou_f))
    if (act_used == 3L) led$pal_no_eaf_x <- led$pal_no_eaf_y <- led$pal_maf <- 0L }   # Round 128 (A-015): action 3 drops them all, whatever their frequency
  else { led$pal_no_eaf_x <- 0L; led$pal_no_eaf_y <- 0L; led$pal_maf <- 0L }
  # Round 119 (I-158): every palindromic variant without a frequency in either dataset, dropped or kept as forward strand (for the Methods note on reference panels)
  pk_ <- d$variant_id[pal_v]; led$pal_nofreq_all <- if (length(pk_)) sum(!is.finite(if ("eaf" %in% names(X)) X$eaf[match(pk_, X$key)] else rep(NA_real_, length(pk_))) | !is.finite(if ("eaf" %in% names(Y)) Y$eaf[match(pk_, Y$key)] else rep(NA_real_, length(pk_)))) else 0L
  led$eaf_x_missing <- !("eaf" %in% names(X)) || !any(is.finite(X$eaf)); led$eaf_x_panel <- isTRUE(identical(ex$recipe$facts$eaf_fill, "panel")); led$eaf_y_missing <- !("eaf" %in% names(Y)) || !any(is.finite(Y$eaf)); led$eaf_y_panel <- isTRUE(identical(ou$recipe$facts$eaf_fill, "panel")); led$eaf_x_nopop <- is.na(ld_pop_for(ex$recipe$facts$ancestry)); led$eaf_y_nopop <- is.na(ld_pop_for(ou$recipe$facts$ancestry))
  # Round 109: minimum minor allele frequency (MAF = min(EAF, 1 - EAF)), from the exposure EAF, else the outcome EAF; a variant with neither is kept
  # and counted as not checked. Rare variants give unstable associations and are poorly tagged by the reference panel.
  mf <- maf_filter(d, maf_min); d <- mf$d; led$maf <- mf$led; led$kept <- sum(d$mr_keep)
  led$x_scale <- .f_scale(ex$recipe); led$fstats <- instrument_f_stats(d[d$mr_keep, , drop = FALSE], led$x_scale)   # Round 109: three F statistics of the kept instruments; Round 110: on the exposure's scale
  if (led$kept < 2L) stop("Fewer than 2 instruments remain after harmonisation.")
  # Round 33: allele-frequency check of both datasets against the panel of their ancestry (reported, nothing removed)
  ec <- list(x = tryCatch(eaf_panel_check(d, d$eaf_x, ex$dir, .gwas_pop(ex$recipe) %||% ex$recipe$facts$ancestry, ex$recipe$trait), error = function(e) list(run = FALSE, why = conditionMessage(e), trait = ex$recipe$trait)),
             y = tryCatch(eaf_panel_check(d, d$eaf_y, ou$dir, .gwas_pop(ou$recipe) %||% ou$recipe$facts$ancestry, ou$recipe$trait), error = function(e) list(run = FALSE, why = conditionMessage(e), trait = ou$recipe$trait)))
  eaf_rows <- do.call(rbind, lapply(ec, `[[`, "rows")); led$eaf_check <- lapply(ec, function(z) z[setdiff(names(z), "rows")])
  if (is.data.frame(eaf_rows) && "side" %in% names(eaf_rows)) { mp_ <- c(ds_identity_recipe(ex$recipe)$label, ds_identity_recipe(ou$recipe)$label); names(mp_) <- c(ex$recipe$trait, ou$recipe$trait)   # Round 119 (I-121): the table names datasets by trait and ID
    hit_ <- eaf_rows$side %in% names(mp_); eaf_rows$side[hit_] <- unname(mp_[eaf_rows$side[hit_]]) }
  sc <- .eff_scale(ou$recipe, sub("^lib:", "", out_id), root)   # Round 120 (I-421): beta when a binary dataset is still on the 0/1 scale
  scx <- .eff_scale(ex$recipe, sub("^lib:", "", exp_id), root)
  list(exposure_label = ex$recipe$trait, outcome_label = ou$recipe$trait, simulated = FALSE, ledger = led, selection = sel, eaf_rows = eaf_rows,
       anc_x = ex$recipe$facts$ancestry %||% "?", anc_y = ou$recipe$facts$ancestry %||% "?", gpop_x = .gwas_pop(ex$recipe), gpop_y = .gwas_pop(ou$recipe), ukb_both = isTRUE(ex$recipe$facts$ukb) && isTRUE(ou$recipe$facts$ukb),   # Round 80: gpop_*: the GWAS's own population (OpenGWAS) besides the panel used
       source_x = ex$recipe$source$id %||% NULL, source_y = ou$recipe$source$id %||% NULL,
       binary = list(x = if (identical(scx, "log_or")) .case_counts(ex$recipe) else NULL, y = if (identical(sc, "log_or")) .case_counts(ou$recipe) else NULL),
       input = list(kind = "pair_iv", data = d, exposure_id = exp_id, outcome_id = out_id, outcome_scale = sc, exposure_scale = scx, ld_pop = .ld_pop_pair(list(ex$recipe, ou$recipe))))   # Round 134 (A-160): NA when neither ancestry has a panel
}

#' Round 119 (I-396): save the harmonised data of a pair (every variant, kept or dropped, with its harmonisation action) in its
#' 01_data folder and the manifest, numbers with 17 significant digits.
#' Round 134 (A-112, A-114): files of a pair that were changed or deleted outside MR Studio. The scripts, tables and analysis data are dealt with in
#' run_script_task (moved to archive/, then made again; the app only knew how to refuse, so such a pair could never be run again). The other files
#' (harmonised data, instrument selection, figures) are written over by the next run: a changed one is copied to archive/ first.
.keep_user_versions <- function(study_dir, pair_dir) {
  none <- list(changed = character(), deleted = character(), to = NA_character_); if (!dir.exists(pair_dir)) return(none)
  # methods_chosen.txt is written by MR Studio after each run; up to build 119 its new content was not registered, so the third run with other methods was refused
  mc <- paste0("03_pairs/", basename(pair_dir), "/methods_chosen.txt"); if (mc %in% manifest_read(study_dir)$relative_path && file.exists(file.path(study_dir, mc))) manifest_register(study_dir, mc, role = "methods_chosen")
  m <- manifest_read(study_dir); pre <- paste0("03_pairs/", basename(pair_dir), "/"); own <- sub(pre, "", m$relative_path, fixed = TRUE)
  i <- which(startsWith(m$relative_path, pre) & !grepl("^(02_scripts|03_console|04_tables|07_replay_check)/|^01_data/analysis_data", own)); if (!length(i)) return(none)
  p <- file.path(study_dir, m$relative_path[i]); there <- file.exists(p); new <- rep(NA_character_, length(i)); new[there] <- vapply(p[there], sha256_file, ""); ch <- there & new != m$sha256[i]
  if (!any(ch) && all(there)) return(none)
  dest <- NA_character_
  if (any(ch)) { dest <- .archive_dest(study_dir, pair_dir); for (k in which(ch)) .archive_copy(p[k], file.path(dest, dirname(own[i[k]])), dest); m$sha256[i[ch]] <- new[ch]; m$bytes[i[ch]] <- file.size(p[ch]) }
  if (!all(there)) m <- m[-i[!there], , drop = FALSE]
  manifest_write(study_dir, m); list(changed = own[i[ch]], deleted = own[i[!there]], to = dest)
}
#' One sentence for the run log: which files, and where the analyst's versions are.
.user_files_note <- function(study_dir, mine, r) {
  own <- sub("^03_pairs/[^/]+/", "", as.character(r$user_files)); st <- as.character(r$user_status); ch <- c(mine$changed, own[st %in% "modified"]); del <- c(mine$deleted, own[st %in% "missing"]); if (!length(c(ch, del))) return("")
  fig <- grepl("^05_figures/", ch); figs <- any(fig); ch <- ch[!fig]   # A-515: packages of build 121 and earlier wrote these files without registering them
  few <- function(x) paste0(paste(utils::head(x, 4L), collapse = ", "), if (length(x) > 4L) sprintf(" and %d more", length(x) - 4L) else ""); to <- unique(c(mine$to, if (length(own)) r$archived_to)); to <- to[!is.na(to)]
  paste(c(if (length(ch)) sprintf("Changed outside MR Studio: %s. Your version%s kept in %s.", few(ch), if (length(ch) > 1L) "s are" else " is", paste0("archive/", unique(basename(dirname(to))), collapse = " and ")),
          if (figs) sprintf("The figure files of the pair (05_figures) differed from those of the last run, as after building a package; the earlier ones are kept in %s.", paste0("archive/", unique(basename(dirname(to))), collapse = " and ")),
          if (length(del)) sprintf("Deleted outside MR Studio: %s.", few(del)), if (length(own)) "The scripts and tables of the pair were made again."), collapse = " ")
}
save_harmonised_data <- function(study_dir, pair_folder, input) {
  if (is.null(input$data) || !nrow(input$data)) return(invisible(NULL))
  rel <- file.path("03_pairs", pair_folder, "01_data", "harmonised_data.csv")
  dir.create(dirname(file.path(study_dir, rel)), recursive = TRUE, showWarnings = FALSE)
  write_analysis_csv(input$data, file.path(study_dir, rel))
  manifest_register(study_dir, rel, role = "harmonised_data")
  invisible(rel)
}

#' Save the clumping record of a pair (every candidate, kept or not, with its index variant) in its 01_data folder and the manifest.
save_instrument_selection <- function(study_dir, pair_folder, sel) {
  if (is.null(sel)) return(invisible(NULL))
  rel <- file.path("03_pairs", pair_folder, "01_data", "instrument_selection.csv")
  st <- attr(sel, "settings")
  out <- cbind(sel, clump_r2 = st$r2, clump_kb = st$kb, reference = paste(st$panel, st$pop), plink = st$plink %||% NA_character_)
  utils::write.csv(out, file.path(study_dir, rel), row.names = FALSE, na = "")
  manifest_register(study_dir, rel, role = "instrument_selection")
  invisible(rel)
}

#' Round 33: save the allele-frequency check of a pair (one row per variant and dataset) in its 01_data folder and the manifest.
save_eaf_check <- function(study_dir, pair_folder, rows) {
  if (is.null(rows) || !nrow(rows)) return(invisible(NULL))
  rel <- file.path("03_pairs", pair_folder, "01_data", "allele_frequency_check.csv")
  utils::write.csv(cbind(rows, threshold = EAF_FLIP_THRESHOLD, reference = LD_PANEL$name), file.path(study_dir, rel), row.names = FALSE, na = "")
  manifest_register(study_dir, rel, role = "allele_frequency_check")
  invisible(rel)
}

#' Numbers of cases and controls of a binary dataset: from the import facts, else from the OpenGWAS record (NA when unknown).
.case_counts <- function(rec) {
  num <- function(v) { v <- suppressWarnings(as.numeric(v %||% NA)); if (length(v) == 1L && is.finite(v) && v >= 1) v else NA_real_ }
  list(ncase = num(rec$facts$ncase %||% rec$source$ncase), ncontrol = num(rec$facts$ncontrol %||% rec$source$ncontrol))
}

#' The input the Steiger test reads: the pair input plus, for each binary side, its numbers of cases and controls and the population
#' prevalence entered by the analyst (columns ncase_*, ncontrol_*, prevalence_*). A continuous side gets no extra columns, so the
#' analysis file of a continuous pair is unchanged. `prevalence` is list(x = , y = ) (NULL or NA when not entered).
steiger_input <- function(p, prevalence = list()) {
  inp <- p$input; d <- inp$data
  for (s in c("x", "y")) {
    b <- p$binary[[s]]; if (is.null(b)) next
    pv <- suppressWarnings(as.numeric(prevalence[[s]] %||% NA)); if (length(pv) != 1L) pv <- NA_real_
    d[[paste0("ncase_", s)]] <- b$ncase; d[[paste0("ncontrol_", s)]] <- b$ncontrol; d[[paste0("prevalence_", s)]] <- pv
  }
  inp$data <- d; inp
}

#' Why the Steiger test cannot run for a pair whatever prevalence is entered (NULL when the data allow it), and which sides are binary.
steiger_readiness <- function(p) {
  probe <- steiger_input(p, list(x = 0.5, y = 0.5))   # a placeholder prevalence, only to test everything else
  v <- ADAPTER_STEIGER_V11$check(probe, list())
  list(bin_x = !is.null(p$binary$x), bin_y = !is.null(p$binary$y),
       why = if (identical(v$status, "block")) paste(v$messages, collapse = " ") else "")
}

#' Round 116 (I-26): fill the missing effect allele frequencies of a Data library dataset from the 1000 Genomes panel of its ancestry, matched
#' by rsID and alleles (as for imports, Round 77). Palindromic variants get a panel frequency only when the file is on the forward strand
#' (OpenGWAS harmonises its files to the forward strand of the reference genome, or the analyst declared it). The choice is kept in the recipe.
library_fill_eaf_panel <- function(trait, root = studies_root()) {
  ds <- library_dataset(trait, root); d <- ds$data; rec <- ds$recipe
  if ("eaf" %in% names(d) && any(is.finite(suppressWarnings(as.numeric(d$eaf))))) stop("\"", trait, "\" already has effect allele frequencies.", call. = FALSE)
  pop <- ld_pop_for(rec$facts$ancestry)
  if (is.na(pop)) stop("The ancestry of \"", trait, "\" (", rec$facts$ancestry %||% "not stated", ") is not one of the five 1000 Genomes ancestries, so panel frequencies cannot be used.", call. = FALSE)
  if (is.na(plink_bin()) || !file.exists(file.path(ld_panel_dir(), paste0(pop, ".bed")))) stop("The 1000 Genomes ", pop, " reference panel is not installed. Install it in Settings (LD reference panel), then try again.", call. = FALSE)
  fq <- ld_panel_freq_cached(ds$dir, d$snp, pop); i <- match(d$snp, fq$SNP); ea <- toupper(d$ea); oa <- toupper(d$oa)
  f <- ifelse(!is.na(i) & ea == fq$A1[i] & oa == fq$A2[i], fq$MAF[i], ifelse(!is.na(i) & ea == fq$A2[i] & oa == fq$A1[i], 1 - fq$MAF[i], NA_real_))
  fwd <- identical(rec$facts$strand, "forward") || isTRUE(rec$source$type %in% c("opengwas", "opengwas_vcf"))
  pal <- (ea == "A" & oa == "T") | (ea == "T" & oa == "A") | (ea == "C" & oa == "G") | (ea == "G" & oa == "C")
  if (!fwd) f[pal] <- NA_real_
  d$eaf <- f
  note <- sprintf("Effect allele frequencies taken from the 1000 Genomes %s panel for %s of %s variants (matched by rsID and alleles%s), because the source has none.", pop, format(sum(!is.na(f)), big.mark = ","), format(nrow(d), big.mark = ","), if (fwd) "; palindromic variants included, the file being on the forward strand" else "; palindromic variants left without a frequency")
  rec$facts$eaf_fill <- "panel"; rec$eaf_panel <- list(pop = pop, filled = sum(!is.na(f)), rows = nrow(d), palindromic = fwd); rec$changes <- c(rec$changes, note)
  rf <- file.path(ds$dir, "recipe.json"); was <- paste(readLines(rf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  atomic_write_text(rf, jsonlite::toJSON(rec, auto_unbox = TRUE, pretty = TRUE, null = "null"))
  tryCatch(lib_table_write(d, ds$dir, "standardised"), error = function(e) { atomic_write_text(rf, was); stop(e) })
  list(trait = trait, filled = sum(!is.na(f)), rows = nrow(d), pop = pop, note = note)
}
#' Round 122 (I-436): an OpenGWAS outcome is kept once per exposure it was looked up for, so the choice covers every copy of that GWAS
#' without frequencies. TRUE for an outcome GWAS whose frequencies the user chose to take from the panel.
.eaf_blank <- function(r) identical(r$source$type, "opengwas") && identical(r$source$role, "outcome") && !identical(r$facts$eaf_fill, "panel")
eaf_from_panel <- function(id, root = studies_root()) any(vapply(.lib_recipes(root), function(r) identical(r$source$type, "opengwas") && identical(r$source$role, "outcome") && identical(r$source$id, id) && identical(r$facts$eaf_fill, "panel"), TRUE))
library_fill_eaf_all <- function(trait, root = studies_root()) {
  out <- library_fill_eaf_panel(trait, root); r0 <- library_recipe(trait, root)
  if (identical(r0$source$role, "outcome") && !is.null(r0$source$id)) for (nm in names(Filter(function(r) .eaf_blank(r) && identical(r$source$id, r0$source$id), .lib_recipes(root))))
    tryCatch(library_fill_eaf_panel(nm, root), error = function(e) NULL)
  out
}

#' One pair as the methods need it, from the simulated catalogue or from imported datasets (never a mixture).
pair_input <- function(exp_id, out_id, pthr = 5e-8, ties = "server", action = NULL, pal = NULL, clump = NULL) {   # Round 119 (I-147): clump holds r2 and kb for the robustness grid
  le <- startsWith(exp_id, "lib:"); lo <- startsWith(out_id, "lib:")
  if (le != lo) stop("A simulated trait cannot be paired with an imported one. Choose two simulated traits or two imported datasets.")
  if (le) return(library_pair_input(exp_id, out_id, pthr, ties = ties, action = action, pal = pal, clump = clump))
  if (!is.null(action)) stop("Simulated traits are already aligned, so the harmonisation action does not apply.")
  if (!identical(ties, "server")) stop("Simulated traits have no tied P values, so there is no tie sensitivity analysis to run.")
  p <- demo_input(exp_id, out_id); p$simulated <- TRUE; p$anc_x <- "EUR"; p$anc_y <- "EUR"; p$ledger <- NULL; p
}

#' What the engine can say about a pair before running it (Methods and Check screens). Real numbers from the data table.
#' Round 119 (I-116): the instruments that entered through an outcome proxy and the IVW estimate without them (model: the setting ivw_model of the analysis, Round 134, A-105; before a run the standard model, random effects with a floor).
ivw_quick <- function(bx, by, sy, level = 0.95, model = NULL) { ok <- is.finite(bx) & is.finite(by) & is.finite(sy) & sy > 0 & bx != 0; bx <- bx[ok]; by <- by[ok]; sy <- sy[ok]; k <- length(bx); if (k < 2L) return(NULL)
  w <- bx^2 / sy^2; b <- sum(w * by / bx) / sum(w); q <- sum(((by / bx - b) / abs(sy / bx))^2); se <- sqrt(.ivw_phi(q, k - 1L, model) / sum(w)); z <- stats::qnorm(1 - (1 - level) / 2)
  list(b = b, se = se, lo = b - z * se, hi = b + z * se, n = k) }
proxy_effect <- function(kept, proxies) {
  px <- Filter(function(z) !is.null(z$id) && z$id %in% kept$variant_id, proxies %||% list()); if (!length(px)) return(list(n = 0L, list = list()))
  ids <- vapply(px, function(z) as.character(z$id), ""); a <- ivw_quick(kept$beta_x, kept$beta_y, kept$se_y); keep <- !(kept$variant_id %in% ids)
  w <- ivw_quick(kept$beta_x[keep], kept$beta_y[keep], kept$se_y[keep])
  list(n = length(px), list = lapply(px, function(z) list(id = z$id, proxy = z$proxy)), all = a, without = w,
       change_pct = if (!is.null(a) && !is.null(w) && a$b != 0) 100 * (w$b - a$b) / abs(a$b) else NULL)
}
#' Round 122 (I-446): the download settings of an OpenGWAS exposure (P, r2, window), or NULL.
.og_dl <- function(id) tryCatch({ i <- as.character(unlist(id))[1]; if (!startsWith(i, "lib:")) NULL else { r <- library_recipe(sub("^lib:", "", i)); if (identical(r$source$type, "opengwas")) r$source$params else NULL } }, error = function(e) NULL)
pair_facts <- function(exp_id, out_id, pthr = 5e-8, p = NULL, genes = list()) {   # Round 119 (I-318): genes = the study's nearest genes, for the Manhattan labels   # p: an input already built (Round 57, mediation steps)
  if (is.null(p)) p <- pair_input(exp_id, out_id, pthr); d <- p$input$data; kept <- d[d$mr_keep, ]
  Fs <- (kept$beta_x / kept$se_x)^2
  fq <- if ("eaf_x" %in% names(kept)) kept$eaf_x else rep(NA_real_, nrow(kept)); if ("eaf_y" %in% names(kept)) fq[!is.finite(fq)] <- kept$eaf_y[!is.finite(fq)]   # Round 129 (A-004): as MRMix reads them
  pal <- sum((kept$ea == "A" & kept$oa == "T") | (kept$ea == "T" & kept$oa == "A") | (kept$ea == "C" & kept$oa == "G") | (kept$ea == "G" & kept$oa == "C"))
  list(ex_id = exp_id, out_id = out_id, exposure = p$exposure_label, outcome = p$outcome_label, exposure_ds = ds_check_name(exp_id, p$exposure_label), outcome_ds = ds_check_name(out_id, p$outcome_label), instruments = nrow(kept), mean_f = round(mean(Fs), 1), min_f = round(min(Fs), 1), f_stats = as.list(Fs), n_eaf = sum(is.finite(fq) & fq > 0 & fq < 1),
       n_weak = sum(Fs < 10), palindromic = pal, pal_text = pal_summary(p$ledger$pal_table), pal_table = p$ledger$pal_table %||% list(), proxies = proxy_effect(kept, p$ledger$proxies), variant_ids = as.list(kept$variant_id), variant_pos = .facts_pos(p, kept$variant_id), flow = tryCatch(snp_flow(p$ledger, nrow(kept), og = .og_dl(exp_id)), error = function(e) NULL), flow_svg = tryCatch(fig_svg(flow_fig(snp_flow(p$ledger, nrow(kept), og = .og_dl(exp_id)))), error = function(e) NULL), manh_svg = tryCatch(.facts_manh(d, p, exp_id, pthr, genes), error = function(e) NULL), popm = tryCatch(pop_match(ds_identity(exp_id), ds_identity(out_id), kept), error = function(e) NULL), scale = p$input$outcome_scale,
       has_n = nrow(kept) > 0 && all(c("n_x", "n_y") %in% names(kept)) && all(is.finite(kept$n_x) & is.finite(kept$n_y) & kept$n_x > 2 & kept$n_y > 2),
       simulated = isTRUE(p$simulated), anc_x = p$anc_x, anc_y = p$anc_y, gpop_x = p$gpop_x, gpop_y = p$gpop_y, ledger = p$ledger, ukb_both = isTRUE(p$ukb_both), og_x = !is.null(p$source_x), og_y = !is.null(p$source_y),
       scale_x = p$input$exposure_scale %||% "beta", steiger = steiger_readiness(p),
       i2gx = if (exists("feas_i2gx")) feas_i2gx(kept$beta_x, kept$se_x) else NA_real_, full_gwas = full_gwas_status(exp_id, out_id),
       f_text = f_stats_text(p$ledger$fstats %||% instrument_f_stats(kept, p$ledger$x_scale %||% "unknown")), maf_text = maf_text(p$ledger$maf))   # Round 109: the three F statistics and the MAF filter
}
#' Round 72e: whether both traits of a pair are complete summary statistics (genome-wide, in the Data library), as LD score regression,
#' MRlap, MR-APSS, CAUSE and LHC-MR need. OpenGWAS downloads hold only instruments and their lookups.
#' Round 75d: live narration of the background work for the Check screen. `msg` says what is happening now; `why` explains it in one
#' sentence. The app sets the option to send each line to the screen at once; elsewhere (tests, scripts) it does nothing.
.say <- function(msg, why = "") { msg <- sci_thr_text(grammar_counts(msg)); f <- getOption("mrstudio.say"); if (is.function(f)) tryCatch(f(msg, why), error = function(e) NULL); invisible(NULL) }
full_gwas_status <- function(exp_id, out_id, root = studies_root()) {
  ids <- c(exp_id, out_id); if (!all(startsWith(ids, "lib:"))) return(list(ok = FALSE, why = "simulated"))
  use <- if (exists("full_gwas_ids")) full_gwas_ids(ids, root) else ids   # Round 75: the complete GWAS of an OpenGWAS download, when downloaded
  rs <- lapply(use, function(i) .lib_recipe0(sub("^lib:", "", i), root))
  full <- vapply(rs, function(r) !is.null(r) && !identical(r$source$type, "opengwas") && is.null(r$source$for_exposure) && isTRUE(r$usable_as_outcome) &&
                   as.numeric(r$rows_kept %||% 0) >= 200000, TRUE)
  linked <- lapply(which(use != ids), function(k) list(role = c("exposure", "outcome")[k], uses = sub("^lib:", "", use[k])))
  if (all(full)) return(list(ok = TRUE, why = "", linked = linked))
  og <- vapply(rs, function(r) !is.null(r) && identical(r$source$type, "opengwas"), TRUE)
  # Round 75: what can be downloaded inside the app, per trait: the OpenGWAS dataset behind each instrument download
  need <- lapply(which(!full), function(k) { r <- rs[[k]]; list(role = c("exposure", "outcome")[k], name = sub("^lib:", "", ids[k]),
    id = if (!is.null(r) && identical(r$source$type, "opengwas")) r$source$id else NULL, trait = r$source$trait %||% r$trait %||% "") })
  list(ok = FALSE, why = if (any(og)) "opengwas" else "instruments", need = need, linked = linked)
}
.lib_recipe0 <- function(name, root) { f <- file.path(library_dir(root), basename(name), "recipe.json")
  if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL) else NULL }

METHOD_CHOICES <- c("Inverse-variance weighted, multiplicative random effects" = "ivw_mre", "Debiased IVW (dIVW)" = "divw", "MR-RAPS (robust adjusted profile score)" = "raps", "Contamination mixture" = "conmix", "MR-Lasso" = "lasso", "MR-Egger (SIMEX)" = "egger_simex", "MR-Egger regression" = "egger", "Weighted median" = "wm", "Simple median" = "smed", "Weighted mode" = "mode", "Simple mode" = "smode", "MR-PRESSO" = "presso", "Radial IVW" = "radial", "Radial MR-Egger" = "radegger", "MR Steiger directionality" = "steiger")

param_adapters <- function() list(grapple = ADAPTER_GRAPPLE_V11, mvgrapple = ADAPTER_MVGRAPPLE_V11, ppmr = ADAPTER_PPMR_V11, gsmr = ADAPTER_GSMR_V11, mrclust = ADAPTER_MRCLUST_V11, cook = ADAPTER_COOK_V11, studres = ADAPTER_STUDRES_V11, egger_rob = ADAPTER_EGGER_ROB_V11, hetpen = ADAPTER_HETPEN_V11, clr = ADAPTER_CLR_V11, mvivwme = ADAPTER_MVIVWME_V11, mvgmm = ADAPTER_MVGMM_V11, ivw_steiger = ADAPTER_IVW_STEIGER_V11, mvivw = ADAPTER_MVIVW_V11, mvegger = ADAPTER_MVEGGER_V11, mvmedian = ADAPTER_MVMEDIAN_V11, mvlasso = ADAPTER_MVLASSO_V11, mvqhet = ADAPTER_MVQHET_V11, mvcml = ADAPTER_MVCML_V11, mrmix = ADAPTER_MRMIX_V11, grip = ADAPTER_GRIP_V11, bwmr = ADAPTER_BWMR_V11, egger_boot = ADAPTER_EGGER_BOOT_V11, pwm = ADAPTER_PWM_V11, smode_nome = ADAPTER_SMODE_NOME_V11, wmode_nome = ADAPTER_WMODE_NOME_V11, rucker = ADAPTER_RUCKER_V11, sign = ADAPTER_SIGN_V11, maxlik = ADAPTER_MAXLIK_V11, mbe = ADAPTER_MBE_V11, cml = ADAPTER_CML_V11, robust_ivw = ADAPTER_ROBUST_V11, pivw = ADAPTER_PIVW_V11, ivw_mre = ADAPTER_IVW_MRE_V11, divw = ADAPTER_DIVW_V11, raps = ADAPTER_RAPS_V11, conmix = ADAPTER_CONMIX_V11, lasso = ADAPTER_LASSO_V11, egger_simex = ADAPTER_EGGER_SIMEX_V11, egger = ADAPTER_EGGER_V11, wm = ADAPTER_WM_V11, smed = ADAPTER_SMED_V11, mode = ADAPTER_MODE_V11, smode = ADAPTER_SMODE_V11, presso = ADAPTER_PRESSO_V11, radial = ADAPTER_RADIAL_V11, radegger = ADAPTER_RADEGGER_V11, steiger = ADAPTER_STEIGER_V11, loo = ADAPTER_LOO_V11)

#' Packages (by name) that are not installed in this runtime.
.pkg_missing <- function(pk) pk[!nzchar(vapply(pk, function(p) system.file(package = p), ""))]
#' Methods that cannot run on this input are left out before the scripts are written, with the reason, instead of failing the pair:
#' multivariable methods on a one-exposure pair (and the reverse), and methods whose package is not in this runtime (Round 70b).
runnable_methods <- function(methods, input, ad = param_adapters()) {
  mvin <- any(grepl("^beta_x_[0-9]+$", names(input$data))); why <- character()
  for (m in methods) { if (is.null(ad[[m]])) next
    if (startsWith(m, "mv") != mvin) why[[m]] <- if (mvin) "left out, a one-exposure method on a multivariable pair" else "left out, a multivariable method needs two or more exposures"
    else { miss <- .pkg_missing(names(ad[[m]]$packages %||% list())); if (length(miss)) why[[m]] <- sprintf("left out, package %s is not installed in this copy of MR Studio", paste(miss, collapse = ", ")) } }
  list(methods = setdiff(methods, names(why)), left_out = why)
}

#' Round 129 (A-004): every chosen method's own check() on the input and the settings it would run with, before any script is written.
#' Until now only the two Steiger methods were checked, so a limit declared in an adapter (HetPen: at most 16 variants; MR-cML: sample
#' sizes) was never applied in the app. Returns the reasons of the methods that cannot run, by method. No variant is ever dropped to
#' make a method fit.
method_blocks <- function(methods, params, input_of, ad = param_adapters()) {
  why <- character()
  for (m in methods) { if (is.null(ad[[m]])) next
    x <- input_of(m); p <- resolve_params(ad[[m]], params[intersect(names(params), names(ad[[m]]$params))])
    v <- tryCatch(ad[[m]]$check(x, p), error = function(e) verdict("block", "FEAS_CHECK_FAILED", paste0("its data check stopped (", conditionMessage(e), ").")))
    # Round 134 (A-428): with exposures that cannot be told apart some multivariable methods stopped and others gave an estimate with a very small P value
    if (!identical(v$status, "block") && startsWith(m, "mv")) { dr <- .degenerate_reason(x$data); if (grepl("of the exposures", dr, fixed = TRUE)) why[[m]] <- paste0("left out, ", dr, ". Keep only one of them, or choose another exposure.") }
    if (!identical(v$status, "block")) next
    mf <- p$min_f %||% 0; n0 <- if (mf > 0 && any(c("FEAS_TOO_FEW_IVS", "FEAS_TOO_MANY_IVS") %in% v$codes)) nrow(.usable(x$data)) - nrow(.usable_f(x$data, p)) else 0L
    why[[m]] <- paste0("left out, ", paste(v$messages, collapse = " "), if (n0 > 0) sprintf(" The count is after the minimum F of %s, which leaves out %d variant%s.", format(mf), n0, if (n0 == 1L) "" else "s") else "") }
  why
}
#' "None of the chosen methods can run on this pair: MR-cML (reason); ..." for a run in which no method is left.
.none_can_run <- function(left) paste0("None of the chosen methods can run on this pair: ", paste(sprintf("%s (%s)", unname(ifelse(is.na(METHOD_NAMES[names(left)]), names(left), METHOD_NAMES[names(left)])), sub("\\.$", "", sub("^left out, ", "", left))), collapse = "; "), ".")
#' The methods left out of a pair with their reasons, kept in the pair folder so Results and the report still name them after the study
#' is opened again. An empty table replaces an earlier one when nothing is left out any more.
.left_out_save <- function(study, pd, left) {
  f <- file.path(pd, "03_console", "methods_left_out.csv"); if (!length(left) && !file.exists(f)) return(invisible(NULL))
  d <- data.frame(method = as.character(names(left)), reason = as.character(sub("^left out, ", "", unlist(left))), stringsAsFactors = FALSE)
  if (file.exists(f) && isTRUE(all.equal(d, tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character"), error = function(e) NULL), check.attributes = FALSE))) return(invisible(NULL))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); utils::write.csv(d, f, row.names = FALSE)
  manifest_register(study, file.path("03_pairs", basename(pd), "03_console", "methods_left_out.csv"), role = "methods_left_out"); invisible(f)
}
.left_out_read <- function(pd) {
  f <- file.path(pd, "03_console", "methods_left_out.csv"); if (!file.exists(f)) return(list())
  d <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  lapply(seq_len(nrow(d)), function(i) list(method = d$method[i], method_name = unname(if (d$method[i] %in% names(METHOD_NAMES)) METHOD_NAMES[[d$method[i]]] else d$method[i]), reason = d$reason[i]))
}

studio_run <- function(h, exposure_label, outcome_label, input, methods = c("ivw_mre", "egger"), ci_level = 0.95, idx = NULL, params = NULL, steiger_in = NULL) {
  params <- c(params[setdiff(names(params), "ci_level")], list(ci_level = if (!is.null(params$ci_level)) params$ci_level else ci_level))
  if (!length(methods)) stop("Choose at least one method.")
  exposure_label <- trimws(exposure_label); outcome_label <- trimws(outcome_label)
  if (!nzchar(exposure_label) || !nzchar(outcome_label)) stop("Give the exposure and the outcome a name.")
  # Round 119 (I-121): scripts, tables and the folder name carry the datasets' source IDs and traits, never the Data library names
  rx <- ds_run_side(exposure_label, input$exposure_id); ry <- ds_run_side(outcome_label, input$outcome_id)
  exposure_label <- rx$label; outcome_label <- ry$label; relab <- function(x) { if (is.null(x)) return(x); x$exposure_id <- rx$id; x$outcome_id <- ry$id; x }
  input <- relab(input); steiger_in <- relab(steiger_in)
  ad <- param_adapters()
  rm_ <- runnable_methods(methods, input, ad); methods <- rm_$methods
  if (!length(methods)) stop(.none_can_run(rm_$left_out))
  if (is.null(steiger_in)) steiger_in <- input   # a continuous pair needs nothing extra; a binary one gets steiger_input()
  gsmr_in <- NULL; if (any(c("gsmr", "ppmr") %in% methods)) { gsmr_in <- tryCatch({ k <- input$data[input$data$mr_keep %in% TRUE, ]; x <- input; x$ld <- ld_matrix_here(k$variant_id, k$ea, k$oa, gsmr_pop(input)); x$ld_label <- ld_label(input); x }, error = function(e) e)   # Round 109: GSMR needs the LD matrix
    if (inherits(gsmr_in, "error")) { for (lm_ in intersect(c("gsmr", "ppmr"), methods)) rm_$left_out[[lm_]] <- paste("left out,", conditionMessage(gsmr_in)); methods <- setdiff(methods, c("gsmr", "ppmr")) } }
  input_of <- function(m) if (m %in% c("steiger", "ivw_steiger")) steiger_in else if (m %in% c("gsmr", "ppmr")) gsmr_in else input
  why <- method_blocks(methods, params, input_of, ad); rm_$left_out[names(why)] <- why; methods <- setdiff(methods, names(why))
  if (!length(methods)) stop(.none_can_run(rm_$left_out))
  spec <- lapply(methods, function(m) list(adapter = ad[[m]], input = input_of(m),
                                           params = params[intersect(names(params), names(ad[[m]]$params))]))
  # Round 134 (A-160): the size of the reference panel follows the panel, unless the analyst set another number than the default (the European 503)
  if (!is.null(gsmr_in) && !inherits(gsmr_in, "error")) for (i_ in which(methods == "gsmr")) if (as.integer(spec[[i_]]$params$gsmr_n_ref %||% 503L) == 503L) spec[[i_]]$params$gsmr_n_ref <- as.integer(LD_PEOPLE[[gsmr_pop(input)]])
  if (is.null(idx)) idx <- studio_pair_index(h$dir, exposure_label, outcome_label)
  keep <- grep(sprintf("^P%02d_", as.integer(idx)), studio_pair_folders(h$dir), value = TRUE)   # Round 119 (I-121): a pair saved before keeps its folder
  mine <- .keep_user_versions(h$dir, file.path(h$dir, "03_pairs", if (length(keep)) basename(keep[1]) else pair_folder_name(idx, exposure_label, outcome_label)))   # Round 134 (A-114): before the next line writes over them
  # Round 119 (I-396): the harmonised data is saved in the pair's 01_data as soon as harmonisation is done, before any method runs
  tryCatch(save_harmonised_data(h$dir, if (length(keep)) basename(keep[1]) else pair_folder_name(idx, exposure_label, outcome_label), input), error = function(e) NULL)
  r <- run_script_task(h$con, h$dir, idx, exposure_label, outcome_label, spec, folder = if (length(keep)) keep[1] else NULL, on_modified = "archive")
  r$pair_folder <- basename(r$pair_dir); r$left_out <- rm_$left_out
  r$user_note <- .user_files_note(h$dir, mine, r); if (nzchar(r$user_note)) try(.say(r$user_note), silent = TRUE)
  tryCatch(.left_out_save(h$dir, r$pair_dir, rm_$left_out), error = function(e) NULL)   # Round 129 (A-004)
  if (!isTRUE(r$reused)) tryCatch(.pair_timing_save(r$pair_dir, h$dir), error = function(e) NULL)   # Round 113: the method times, recorded once after the run
  r
}

METHOD_NAMES <- c(ivw_mre = "IVW (multiplicative random effects)", grapple = "GRAPPLE", mvgrapple = "MVMR GRAPPLE", ppmr = "PPMR (correlated instruments, pleiotropy)", gsmr = "GSMR (with HEIDI-outlier)", mrclust = "MR-Clust", cook = "Cook's distance (IVW)", studres = "Studentized residuals (IVW)", egger_rob = "MR-Egger (robust / penalised)", hetpen = "Heterogeneity-penalised model averaging", clr = "Conditional likelihood ratio", mvivwme = "MVMR-IVW (measurement error)", mvgmm = "MVMR GMM", ivw_steiger = "IVW after Steiger filtering", mvivw = "MVMR-IVW", mvegger = "MVMR-Egger", mvmedian = "MVMR median", mvlasso = "MVMR-Lasso", mvqhet = "MVMR Q-minimisation", mvcml = "MVMR-cML", mrmix = "MRMix", grip = "MR-GRIP", bwmr = "BWMR", egger_boot = "MR-Egger (bootstrap)", pwm = "Penalised weighted median", smode_nome = "Simple mode (NOME)", wmode_nome = "Weighted mode (NOME)", rucker = "Rucker model selection", sign = "Sign concordance test", maxlik = "Maximum likelihood", mbe = "Mode-based estimate (MBE)", cml = "MR-cML", robust_ivw = "MR-Robust", pivw = "Penalised IVW", divw = "Debiased IVW", raps = "MR-RAPS", conmix = "Contamination mixture", lasso = "MR-Lasso", egger_simex = "MR-Egger (SIMEX)", egger = "MR-Egger", wm = "Weighted median", smed = "Simple median", mode = "Weighted mode", smode = "Simple mode", presso = "MR-PRESSO", radial = "Radial IVW", radegger = "Radial MR-Egger", steiger = "MR Steiger directionality", loo = "Leave-one-out and single-variant analyses")
IVW_MODEL_NAMES <- c(mre_floor = "IVW (multiplicative random effects)", mre = "IVW (multiplicative random effects, no fixed-effect floor)", fixed = "IVW (fixed effect)")

#' Round 134 (A-116): what one run of a pair used, read from its folder: the settings lines and the version of every method, and the variants
#' of the analysis data. Kept in memory by the time stamps of the files.
.run_facts_env <- new.env()
.run_facts <- function(h, folder) {
  pd <- file.path(h$dir, "03_pairs", folder); sf <- Sys.glob(file.path(pd, "02_scripts", "[0-9]*_*.R")); sf <- sf[basename(sf) != "00_run_all.R"]
  if (!length(sf)) return(NULL)
  fs <- c(sf, Sys.glob(file.path(pd, "01_data", "analysis_data*"))); key <- paste(fs, as.numeric(file.mtime(fs)), file.size(fs), collapse = "|"); hit <- .run_facts_env[[pd]]; if (identical(hit$key, key)) return(hit$v)
  ad <- param_adapters(); m <- sub("^[0-9]+_(.*)[.]R$", "\\1", basename(sf))
  st <- stats::setNames(lapply(seq_along(sf), function(i) { l <- readLines(sf[i], warn = FALSE); k <- names(ad[[m[i]]]$params); c(sub("^.*\\[(.*)\\]$", "\\1", grep("^# Method   : ", l, value = TRUE)[1]), sort(l[sub(" <- .*$", "", l) %in% k & grepl(" <- ", l, fixed = TRUE)])) }), m)
  dm <- setdiff(m, c("steiger", "ivw_steiger", "gsmr", "ppmr")); d <- read_analysis_data(pd, if (length(dm)) dm[1] else m[1])
  if (!is.null(d)) { if ("mr_keep" %in% names(d)) d <- d[as.logical(d$mr_keep) %in% TRUE, , drop = FALSE]; id <- intersect(c("variant_id", "SNP", "snp"), names(d))[1]; b <- grep("^(beta|se)_", names(d), value = TRUE)
    d <- data.frame(id = as.character(d[[id]]), lapply(d[b], function(x) signif(as.numeric(x), 10)), stringsAsFactors = FALSE); d <- d[order(d$id), , drop = FALSE]; row.names(d) <- NULL }
  v <- list(settings = st, data = d, md5 = digest::digest(d, algo = "md5")); .run_facts_env[[pd]] <- list(key = key, v = v); v
}
#' TRUE when a sensitivity set was run beside an earlier run of its pair: other settings of a shared method, or other data than the present main run.
.set_is_old <- function(h, rec) isTRUE(tryCatch({
  a <- .run_facts(h, rec$parent); b <- .run_facts(h, rec$folder)
  if (is.null(a) || is.null(b)) FALSE else {
    m <- intersect(names(a$settings), names(b$settings)); k <- as.character(rec$kind %||% ""); ids <- a$data$id
    if (!all(vapply(m, function(x) identical(a$settings[[x]], b$settings[[x]]), NA))) TRUE
    else if (!is.null(rec$main_data)) !identical(rec$main_data, a$md5)
    else if (is.null(a$data) || is.null(b$data)) FALSE
    else { want <- if (k == "ties") union(setdiff(ids, unlist(rec$swaps$out)), unlist(rec$swaps[["in"]])) else if (grepl("^harm|^palcut", k)) b$data$id else setdiff(ids, unlist(rec$remove))
      both <- intersect(ids, b$data$id); cl <- intersect(names(a$data), names(b$data)); cl <- if (grepl("^harm|^palcut", k)) grep("^se_", cl, value = TRUE) else setdiff(cl, "id")
      !setequal(want, b$data$id) || !isTRUE(all.equal(a$data[match(both, ids), cl], b$data[match(both, b$data$id), cl], check.attributes = FALSE, tolerance = 1e-8)) } }
}, error = function(e) FALSE))
#' The saved sets of a study (or of one pair), each with old = TRUE when it belongs to an earlier run; sens_now keeps only those of the present run.
sens_marked <- function(h, folder = NULL) lapply(Filter(function(x) is.null(folder) || identical(x$parent, folder), ui_state_get(h$con, "sens") %||% list()), function(x) { x$old <- NULL; if (.set_is_old(h, x)) x$old <- TRUE; x })
sens_now <- function(h, folder = NULL) Filter(function(x) !isTRUE(x$old), sens_marked(h, folder))
#' What the outlier analysis of a pair rests on: the data, and the detectors and estimators it reads, with their settings.
.OUTLIER_READS <- c("ivw_mre", "egger", "wm", "presso", "radial", "radegger", "cook", "studres", "lasso")
.outlier_basis <- function(h, folder) { a <- .run_facts(h, folder); if (is.null(a)) return(NULL); m <- sort(intersect(names(a$settings), .OUTLIER_READS)); digest::digest(list(a$md5, a$settings[m]), algo = "md5") }
outliers_marked <- function(h, folder = NULL) lapply(Filter(function(x) is.null(folder) || identical(x$parent, folder), ui_state_get(h$con, "outliers") %||% list()), function(x) { x$old <- NULL
  if (isTRUE(tryCatch(if (!is.null(x$basis)) !identical(x$basis, .outlier_basis(h, x$parent)) else any(vapply(Filter(function(s) identical(s$kind, "outlier"), sens_marked(h, x$parent)), function(s) isTRUE(s$old), NA)), error = function(e) FALSE))) x$old <- TRUE; x })
outliers_now <- function(h, folder = NULL) Filter(function(x) !isTRUE(x$old), outliers_marked(h, folder))

#' The settings a pair was run with, read back from the settings lines of its scripts (the scripts are the record).
pair_settings <- function(study, pair_folder) {
  out <- list(ci_level = 0.95, min_f = 0, ivw_model = "mre", nboot = 1000, phi = 1, nbdist = 1000, signif = 0.05, alpha = 0.05, alpha_correction = "bonferroni", lso_fraction = 0.3, lso_repeats = 200, mv_model = "default", mv_orient = 1, mv_iter = 10000, mv_qhet_ci = "jackknife", mv_qhet_iter = 1000, mv_cml_dp = "dp", mv_cml_pert = 200, mv_cml_starts = 0, ml_model = "default", ml_psi = 0, mbe_weighting = "weighted", mbe_stderror = "delta", mbe_phi = 1, mbe_iter = 10000, cml_dp = "dp", cml_pert = 200, cml_starts = 0, cml_pert_starts = 0, rob_variant = "robust", egr_variant = "both", gr_loss = "tukey", gr_rho_xy = 0, ppmr_max_iter = 1000, ppmr_eps = 1e-5, gsmr_std = "no", gsmr_dir = "forward", gsmr_heidi = "on", gsmr_gwas_p = 5e-8, gsmr_heidi_single = 0.01, gsmr_heidi_multi = 0.01, gsmr_nsnps = 10, gsmr_ld_r2 = 0.05, gsmr_ld_fdr = 0.05, gsmr_n_ref = 503, mc_prob = 0.8, mc_min = 4, cook_mult = 4, stud_cut = "2", hp_prior = 0.5, hp_grid = 2000, clr_grid = 2000, mv_gmm_robust = "robust", piv_lambda = 1, piv_disp = "balanced", piv_ci = "fieller", eb_nboot = 1000, pwm_nboot = 1000, pwm_penk = 20, smn_nboot = 1000, smn_phi = 1, wmn_nboot = 1000, wmn_phi = 1, grip_variant = "standard", rk_variant = "point", rk_stat = "median", rk_nboot = 1000, mv_r_1_2 = 0, mv_r_1_3 = 0, mv_r_1_4 = 0, mv_r_1_5 = 0, mv_r_1_6 = 0, mv_r_2_3 = 0, mv_r_2_4 = 0, mv_r_2_5 = 0, mv_r_2_6 = 0, mv_r_3_4 = 0, mv_r_3_5 = 0, mv_r_3_6 = 0, mv_r_4_5 = 0, mv_r_4_6 = 0, mv_r_5_6 = 0, weights = "1", tol = 1e-4, r_xxo = 1, r_yyo = 1, dispersion = "balanced", raps_function = param_adapters()$raps$params$raps_function$default, raps_dispersion = "balanced", loss = "huber", psi = 0, ci_step = 0, lasso_dist = "normal", simex_b = 100)
  if (!length(Sys.glob(file.path(study, "03_pairs", pair_folder, "02_scripts", "[0-9]*_ivw_mre.R")))) out$ivw_model <- "mre_floor"   # Round 134 (A-198): only an old IVW script without the line means "mre"; a pair without IVW has the model of the app
  if (length(Sys.glob(file.path(study, "03_pairs", pair_folder, "02_scripts", "[0-9]*_raps.R")))) out$raps_function <- "mr.raps"   # Round 136 (A-478): a script without the line was written before the function could be chosen
  # Round 136 (A-486): the values above are those of old scripts without the line; a setting whose methods did not run in this pair was not changed
  fs <- Sys.glob(file.path(study, "03_pairs", pair_folder, "02_scripts", "[0-9]*_*.R")); ran <- sub("^[0-9]+_(.*)[.]R$", "\\1", basename(fs)); ad <- param_adapters()
  for (k in names(out)) { own <- names(ad)[vapply(ad, function(x) k %in% names(x$params), NA)]; if (!length(own) || any(own %in% ran)) next
    dv <- unique(lapply(ad[own], function(x) x$params[[k]]$default)); if (length(dv) == 1L && length(dv[[1]]) == 1L) out[[k]] <- if (is.numeric(dv[[1]])) as.numeric(dv[[1]]) else dv[[1]] }
  for (f in fs) {
    lns <- readLines(f, warn = FALSE)   # Round 84: once per script (it was read again for every setting, about 775 reads for 31 methods)
    for (k in names(out)) {
      ln <- grep(paste0("^", k, " <- "), lns, value = TRUE)
      if (length(ln)) { v <- sub(paste0("^", k, " <- "), "", ln[1]); out[[k]] <- if (k %in% c("ivw_model", "mv_model", "mv_qhet_ci", "mv_cml_dp", "ml_model", "mbe_weighting", "mbe_stderror", "cml_dp", "rob_variant", "egr_variant", "mv_gmm_robust", "stud_cut", "gr_loss", "gsmr_std", "gsmr_dir", "gsmr_heidi", "piv_disp", "piv_ci", "rk_variant", "rk_stat", "grip_variant", "alpha_correction", "weights", "dispersion", "raps_function", "raps_dispersion", "loss", "lasso_dist")) gsub("\"", "", v) else as.numeric(v) }
    }
  }
  out
}

#' Round 136 (A-478): the function of the package mr.raps that gave the saved estimate, from the diagnostics of the run (older results: from
#' their note, else mr.raps); NA when MR-RAPS has no result.
raps_used <- function(study, pair_folder) { f <- file.path(study, "03_pairs", pair_folder, "04_tables", "raps_diagnostics.csv"); if (!file.exists(f)) return(NA_character_)
  d <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL); if (is.null(d$name)) return(NA_character_)
  u <- d$value[d$name %in% "raps_used"]; if (length(u)) return(c("mr.raps.mle", "mr.raps")[as.integer(u[1])])
  if (any(d$name %in% "raps_function")) "mr.raps.mle" else "mr.raps" }
#' The name of a method as it was actually run, read from the settings line of its script (so a reopened study is labelled correctly).
method_label <- function(study, pair_folder, m) {
  if (identical(m, "raps")) { u <- raps_used(study, pair_folder); return(if (is.na(u)) METHOD_NAMES[[m]] else sprintf("%s (%s, %s loss)", METHOD_NAMES[[m]], u, c(huber = "Huber", tukey = "Tukey", l2 = "squared-error")[[pair_settings(study, pair_folder)$loss %||% "huber"]])) }   # Round 136 (A-478): function and loss
  if (!identical(m, "ivw_mre")) return(METHOD_NAMES[[m]])
  f <- Sys.glob(file.path(study, "03_pairs", pair_folder, "02_scripts", "*_ivw_mre.R"))
  if (!length(f)) return(METHOD_NAMES[[m]])
  ln <- grep("^ivw_model <- ", readLines(f[1], warn = FALSE), value = TRUE)
  k <- if (length(ln)) gsub("^ivw_model <- \"|\".*$", "", ln[1]) else "mre"
  if (k %in% names(IVW_MODEL_NAMES)) IVW_MODEL_NAMES[[k]] else METHOD_NAMES[[m]]
}

#' Estimates of a pair as one table, read from the delivered CSV files (works for a reopened study too).
pair_results <- function(study, pair_folder) {
  tdir <- file.path(study, "03_pairs", pair_folder, "04_tables")
  out <- list()
  for (m in names(METHOD_NAMES)) {
    f <- file.path(tdir, paste0(m, "_estimates.csv"))
    if (!file.exists(f)) next
    d <- utils::read.csv(f, stringsAsFactors = FALSE)
    if (!nrow(d)) next   # a diagnostic-only method (Steiger) has a header-only estimates file
    keep <- intersect(c("estimand", "estimate", "se", "ci_lower", "ci_upper", "ci_level", "p", "n_ivs_used"), names(d))
    out[[m]] <- cbind(Method = method_label(study, pair_folder, m), d[, keep, drop = FALSE])
  }
  if (!length(out)) return(NULL)
  res <- do.call(rbind, out); rownames(res) <- NULL
  res
}

fmt_num <- function(x) ifelse(is.na(x), "", formatC(x, digits = 3, format = "fg", flag = "#"))
#' Round 135 (A-440): a number with d decimals, rounded by its exact value on every system. Windows rounds a value that ends in 5 to the even
#' digit although the stored number lies just above the half (0.00205 read 0.0020 there and 0.0021 on a Mac and on the screen). The digits
#' after the last shown one are read from the exact expansion, and such a value is moved off the half by a quarter of the last shown digit.
#' form "e" is the scientific form (7.25e-07 as 7.3e-07).
fixed_dec <- function(v, d, form = "f") {
  k <- which(is.finite(v) & (form == "e" | abs(v) * 10^d < 1e12))
  if (length(k)) { e <- sprintf(paste0("%.*", form), as.integer(d) + 25L, abs(v[k])); u <- if (form == "e") 10^(as.numeric(sub(".*e", "", e)) - d) else 10^-d
    e <- substring(sub("^[0-9]*[.]", "", e), as.integer(d) + 1L); v[k] <- v[k] + sign(v[k]) * u / 4 * (grepl("^50{8}0*[1-9]", e) - grepl("^49{8}", e)) }
  formatC(v, digits = d, format = form)
}
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 1e-4, fixed_dec(p, 2, "e"), fixed_dec(p, 3)))
fmt_bytes <- function(b) ifelse(b < 1024, paste0(b, " B"), ifelse(b < 1024^2, sprintf("%.1f KB", b / 1024), sprintf("%.1f MB", b / 1024^2)))

#' The results table as the screen shows it: readable headers, interval in one column, P values that never print as 0.
format_results <- function(res) {
  est <- c(causal_effect = "Causal effect", pleiotropy_intercept = "Pleiotropy intercept")
  lvl <- if ("ci_level" %in% names(res)) res$ci_level else rep(0.95, nrow(res))
  data.frame(Method = res$Method, Estimate = fmt_num(res$estimate), `Std. error` = fmt_num(res$se),
             Interval = ifelse(is.na(res$ci_lower), "", sprintf("%s to %s (%g%%)", fmt_num(res$ci_lower), fmt_num(res$ci_upper), 100 * lvl)),
             `P value` = fmt_p(res$p), Variants = as.character(res$n_ivs_used),
             Estimand = unname(ifelse(res$estimand %in% names(est), est[res$estimand], res$estimand)),
             check.names = FALSE, stringsAsFactors = FALSE)
}

pair_replay <- function(study, pair_folder) {
  f <- file.path(study, "03_pairs", pair_folder, "07_replay_check", "replay_check.json")
  if (!file.exists(f)) return(NULL)
  jsonlite::fromJSON(f)
}

study_files <- function(study) {
  m <- manifest_read(study)
  if (!nrow(m)) return(m)
  m <- m[!duplicated(m$relative_path, fromLast = TRUE), c("relative_path", "role", "bytes"), drop = FALSE]
  rownames(m) <- NULL
  m
}

#' Run a program that belongs to the user (an editor, RStudio) without the engine's own R settings. The bundled R sets R_HOME and
#' library paths; a program started from here would otherwise inherit them and could pick up the bundled R instead of its own.
GUIDE_URL <- "https://github.com/AliiReezaa/mr_studio_repo/blob/main/docs/USER_GUIDE.md"   # Round 72: user guide and tutorial (docs/)
#' Round 119 (I-142): the user guide offline. docs/USER_GUIDE.md ships with the app (tauri resources) and is turned into an HTML page and a
#' PDF in the settings folder the first time the guide is opened, and again whenever the guide file changes. The "?" of each step opens the
#' matching section through a small redirect page, because browsers opened from the system drop the #section of a file address.
GUIDE_STEP_ANCHORS <- c(question = "1-question", data = "2-data", check = "3-check", methods = "4-methods", run = "5-run", results = "6-results", export = "7-publish")
find_guide_md <- function(engine_dir = get0("args_dir", ifnotfound = ".")) {
  cands <- c(Sys.getenv("MRGUI_DOCS_DIR", ""), file.path(engine_dir, "..", "docs"), file.path(engine_dir, "..", "..", "docs"))
  for (d in cands[nzchar(cands)]) { f <- file.path(d, "USER_GUIDE.md"); if (file.exists(f)) return(normalizePath(f, winslash = "/")) }
  NULL
}
.guide_inline <- function(s) {
  s <- gsub("!\\[([^]]*)\\]\\([^)]*\\)", "\\1", s)
  s <- gsub("\\[([^]]+)\\]\\((#[^)]*)\\)", "\\1", s)
  s <- gsub("\\[([^]]+)\\]\\(([^)]+)\\)", "\\1 (\\2)", s)
  s <- gsub("<[^>]+>", "", s); s <- gsub("\\*\\*([^*]+)\\*\\*", "\\1", s); s <- gsub("(^|[^*])\\*([^* ][^*]*)\\*", "\\1\\2", s)
  s <- gsub("`([^`]*)`", "\\1", s); s <- gsub("\\\\([][_*`#|\\\\])", "\\1", s); trimws(s)
}
#' The guide as blocks for pdf_write: headings, paragraphs, list items (one paragraph each), tables and code (as notes).
guide_blocks <- function(txt) {
  out <- list(); para <- character(); i <- 1L; n <- length(txt)
  flush <- function() { if (length(para)) out[[length(out) + 1L]] <<- list(type = "p", text = .guide_inline(paste(para, collapse = " "))); para <<- character() }
  while (i <= n) { l <- txt[i]
    if (grepl("^```", l)) { flush(); j <- i + 1L; while (j <= n && !grepl("^```", txt[j])) j <- j + 1L
      if (j > i + 1L) out[[length(out) + 1L]] <- list(type = "note", text = paste(txt[(i + 1L):(j - 1L)], collapse = "\n")); i <- j + 1L; next }
    if (grepl("^#{1,6} ", l)) { flush(); lv <- nchar(sub(" .*$", "", l)); out[[length(out) + 1L]] <- list(type = c("title", "h1", "h2", "h2", "h2", "h2")[lv], text = .guide_inline(sub("^#+ +", "", l))); i <- i + 1L; next }
    if (grepl("^\\s*\\|", l)) { flush(); j <- i; while (j <= n && grepl("^\\s*\\|", txt[j])) j <- j + 1L
      rows <- lapply(txt[i:(j - 1L)], function(r) .guide_inline(trimws(strsplit(sub("^\\s*\\|", "", sub("\\|\\s*$", "", r)), "|", fixed = TRUE)[[1]])))
      rows <- rows[!vapply(rows, function(r) all(grepl("^:?-+:?$", r)), TRUE)]; k <- max(lengths(rows)); rows <- lapply(rows, function(r) c(r, rep("", k - length(r)))[seq_len(k)])
      if (length(rows) > 1L) { df <- as.data.frame(do.call(rbind, rows[-1]), stringsAsFactors = FALSE); names(df) <- make.unique(rows[[1]]); out[[length(out) + 1L]] <- list(type = "table", data = df) }
      i <- j; next }
    if (!nzchar(trimws(l))) { flush(); i <- i + 1L; next }
    if (grepl("^\\s*([-*+]|[0-9]+\\.) ", l)) { flush(); para <- sub("^\\s*[-*+] ", "- ", l); i <- i + 1L; next }
    para <- c(para, trimws(l)); i <- i + 1L }
  flush(); out
}
.file_url <- function(p) {   # each path segment percent-encoded in UTF-8 (#, ?, & and spaces included); a Windows drive letter is kept
  # Round 119 (I-182): an absolute path is kept as given (on Windows normalizePath put the current drive before a path that starts with /)
  p <- enc2utf8(if (grepl("^(/|\\\\|[A-Za-z]:[/\\])", p)) gsub("\\", "/", p, fixed = TRUE) else normalizePath(p, winslash = "/", mustWork = FALSE)); seg <- strsplit(p, "/", fixed = TRUE)[[1]]
  seg <- vapply(seq_along(seg), function(i) if (i <= 2L && grepl("^[A-Za-z]:$", seg[i])) seg[i] else utils::URLencode(seg[i], reserved = TRUE), "")
  paste0("file://", if (!startsWith(p, "/")) "/" else "", paste(seg, collapse = "/"))
}
#' Round 119 (I-219): the offline guide is generated, so it lives with the app's data (macOS: ~/Library/Application Support, Windows: the
#' local app data folder), not with the settings (macOS: ~/Library/Preferences). It follows MRGUI_CONFIG_DIR when that is set (tests,
#' support), so a test never writes into the real folders.
guide_dir <- function() {
  d <- Sys.getenv("MRGUI_CONFIG_DIR", "")
  if (nzchar(d)) file.path(d, "guide") else file.path(tools::R_user_dir("MRStudio", "data"), "guide")
}
#' Build (or reuse) the offline guide. Returns the HTML and PDF paths and the folder; the PDF entry is NA when it could not be written.
guide_offline <- function(md, out_dir = guide_dir()) {
  old <- file.path(tools::R_user_dir("MRStudio", "config"), "guide")   # Round 119 (I-219): the copy earlier versions kept with the settings
  if (!nzchar(Sys.getenv("MRGUI_CONFIG_DIR", "")) && dir.exists(old) && !identical(normalizePath(old, mustWork = FALSE), normalizePath(out_dir, mustWork = FALSE))) unlink(old, recursive = TRUE)
  txt <- readLines(md, encoding = "UTF-8", warn = FALSE); key <- digest::digest(paste(txt, collapse = "\n"), algo = "md5", serialize = FALSE)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  html <- file.path(out_dir, "user_guide.html"); pdf <- file.path(out_dir, "user_guide.pdf"); stamp <- file.path(out_dir, "source.md5")
  steps <- file.path(out_dir, paste0("step_", names(GUIDE_STEP_ANCHORS), ".html"))
  put <- function(lines, f) { tmp <- paste0(f, ".", Sys.getpid(), ".tmp"); writeLines(enc2utf8(lines), tmp, useBytes = TRUE)   # written whole, then renamed: a browser never reads half a page
    if (!file.rename(tmp, f)) { unlink(tmp); stop("The offline guide could not be written to ", out_dir) } }
  st <- if (file.exists(stamp)) readLines(stamp, warn = FALSE) else character()
  if (all(file.exists(c(html, steps))) && length(st) == 2L && identical(st[1], key) && (identical(st[2], "pdf failed") || file.exists(pdf)))
    return(list(dir = out_dir, html = html, pdf = if (file.exists(pdf)) pdf else NA_character_, built = FALSE))
  tp <- paste0(pdf, ".", Sys.getpid(), ".tmp"); pok <- tryCatch({ pdf_write(tp, guide_blocks(txt)); file.exists(tp) && file.rename(tp, pdf) }, error = function(e) FALSE); unlink(tp)
  if (!isTRUE(pok)) unlink(pdf)
  body <- litedown::mark(txt, options = "-smartypants"); body <- gsub("id=\"(sec|chp):", "id=\"", body)
  body <- gsub("href=\"(?!#|[a-z]+:)([^\"]+)\"", paste0("href=\"", dirname(GUIDE_URL), "/\\1\""), body, perl = TRUE)   # other files of docs/ (the tutorial): their online copy
  css <- "body{font-family:-apple-system,'Segoe UI',Helvetica,Arial,sans-serif;max-width:860px;margin:32px auto;padding:0 20px;line-height:1.55;color:#1d1d1f}code,pre{font-family:Menlo,Consolas,monospace;font-size:90%}pre{background:#f5f5f7;padding:12px;border-radius:8px;overflow:auto}table{border-collapse:collapse;margin:12px 0}th,td{border:1px solid #d2d2d7;padding:6px 10px;text-align:left;vertical-align:top}.banner{background:#eef4ff;border:1px solid #c7d7f5;border-radius:8px;padding:10px 14px;font-size:14px}"
  put(c("<!DOCTYPE html>", "<html lang=\"en\"><head><meta charset=\"utf-8\"><title>MR Studio user guide</title>", paste0("<style>", css, "</style></head><body>"),
    sprintf("<p class=\"banner\">This copy of the user guide came with MR Studio and opens without internet. The latest version is online: <a href=\"%s\">%s</a>.%s</p>", GUIDE_URL, GUIDE_URL,
      if (isTRUE(pok)) " A PDF copy of this guide: <a href=\"user_guide.pdf\">user_guide.pdf</a>." else ""),
    body, "</body></html>"), html)
  for (k in seq_along(GUIDE_STEP_ANCHORS)) { a <- GUIDE_STEP_ANCHORS[[k]]
    put(sprintf("<!DOCTYPE html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta http-equiv=\"refresh\" content=\"0; url=user_guide.html%s\"><title>MR Studio user guide</title></head><body><p><a href=\"user_guide.html%s\">Open the user guide at this step</a></p></body></html>", paste0("#", a), paste0("#", a)), steps[k]) }
  put(c(key, if (isTRUE(pok)) "pdf ok" else "pdf failed"), stamp)
  list(dir = out_dir, html = html, pdf = if (isTRUE(pok)) pdf else NA_character_, built = TRUE)
}

#' Round 119 (I-141): the built-in sample study, insomnia (UK Biobank, OpenGWAS ukb-b-3957) on Alzheimer disease (FinnGen R5,
#' finn-b-G6_ALZHEIMER), with the instruments and outcome associations shipped in engine/sample (proxies off), so it runs without a token.
#' On finishing, its numbers are compared with TwoSampleMR on the same 38 variants, as an installation check.
SAMPLE_SETS <- c(exposure = "Sample insomnia", outcome = "Sample Alzheimer disease")
SAMPLE_METHODS <- c("ivw_mre", "egger", "presso", "radial", "radegger", "cook", "studres", "wmode_nome", "wm", "mode", "steiger", "loo")
SAMPLE_REF <- list(source = "TwoSampleMR on the same 38 variants and FinnGen R5 data (validated 13 Dec 2026)", tol = 1e-4,
  rows = list(list(what = "IVW estimate", method = "IVW (multiplicative random effects)", field = "estimate", ref = 0.97318),
              list(what = "IVW standard error", method = "IVW (multiplicative random effects)", field = "se", ref = 0.43649),
              list(what = "Variants used", method = "IVW (multiplicative random effects)", field = "n_ivs_used", ref = 38),
              list(what = "MR-Egger estimate", method = "MR-Egger", field = "estimate", ref = 1.3017),
              list(what = "Weighted median estimate", method = "Weighted median", field = "estimate", ref = 0.9040)))
sample_dir <- function(engine_dir = get0("args_dir", ifnotfound = ".")) file.path(engine_dir, "sample")
#' Copy the two sample datasets into the Data library (kept when the same data are already there) and create a study with the
#' question, data, sample overlap and methods of the validated study set. Returns the study handle.
sample_study_create <- function(root = studies_root(), project = "", src = sample_dir()) {
  if (!all(file.exists(file.path(src, SAMPLE_SETS, "recipe.json")))) stop("The sample data are not in this installation of MR Studio.")
  lib <- library_dir(root); dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  for (tok in ls(.RM_PENDING)) { x <- get(tok, envir = .RM_PENDING)   # a removal of a sample dataset still waiting to be committed is cancelled for that dataset
    if (!identical(x$kind, "library") || !identical(x$root, root) || !any(x$names %in% SAMPLE_SETS)) next
    keep <- !x$names %in% SAMPLE_SETS; if (any(keep)) { x$names <- x$names[keep]; x$paths <- x$paths[keep]; assign(tok, x, envir = .RM_PENDING) } else rm(list = tok, envir = .RM_PENDING) }
  hidden_drop("library", SAMPLE_SETS, root)   # a sample dataset removed earlier is shown again, since the study uses it
  for (nm in SAMPLE_SETS) { s <- file.path(src, nm); d <- file.path(lib, nm); pq <- "standardised.parquet"
    if (dir.exists(d)) { if (!identical(unname(tools::md5sum(file.path(d, pq))), unname(tools::md5sum(file.path(s, pq)))))
      stop(sprintf("The Data library already has a dataset named \"%s\" that is not the sample data. Rename or remove it there, then open the sample study again.", nm)); next }
    tmp <- file.path(lib, paste0(".", nm, ".", Sys.getpid(), ".tmp")); unlink(tmp, recursive = TRUE); dir.create(tmp)
    ok <- all(file.copy(list.files(s, full.names = TRUE), tmp, recursive = TRUE)) && file.rename(tmp, d)
    if (!ok) { unlink(tmp, recursive = TRUE); stop(sprintf("The sample dataset \"%s\" could not be copied into the Data library.", nm)) } }
  base <- "Sample study insomnia on Alzheimer disease"; nm <- base; i <- 1L
  while (file.exists(file.path(root, project, nm))) { i <- i + 1L; nm <- paste(base, i) }
  h <- studio_new(nm, root = root, project = project)
  study_plan_save(h, list(kind = "basic", aim = "Sample study: does genetically predicted insomnia raise the risk of Alzheimer disease? It also checks this installation against TwoSampleMR.", prereg = FALSE, question_kind = "basic", sample = TRUE))
  ex <- paste0("lib:", SAMPLE_SETS[["exposure"]]); out <- paste0("lib:", SAMPLE_SETS[["outcome"]])
  ui_state_set(h$con, "design", list(list(ex = ex, out = out, rev = FALSE, mv = FALSE, exName = SAMPLE_SETS[["exposure"]], outName = SAMPLE_SETS[["outcome"]],
    methods = SAMPLE_METHODS, params = list(ci_level = 0.95, min_f = 0, ivw_model = "mre_floor"))))
  overlap_set(h, ex, out, "none", note = "UK Biobank (insomnia) and FinnGen (Alzheimer disease) do not share participants.")
  h
}
#' The installation check: the sample pair's results against the TwoSampleMR reference (4 decimals). state is "passed", "differs"
#' "changed" (the analyst changed a setting or the variants, so the comparison does not apply) or "not_run"; a method left out by the
#' analyst shows as not run and does not fail the check.
sample_check <- function(h) {
  ex <- paste0("lib:", SAMPLE_SETS[["exposure"]]); out <- paste0("lib:", SAMPLE_SETS[["outcome"]])
  p <- Filter(function(p) identical(as.character(unlist(p$ex)), ex) && identical(as.character(unlist(p$out)), out) && !isTRUE(p$rev) && !is.null(p$folder), ui_state_get(h$con, "pairs") %||% list())
  r <- if (length(p)) tryCatch(pair_results(h$dir, p[[1]]$folder), error = function(e) NULL) else NULL
  if (is.null(r) || !nrow(r)) return(list(state = "not_run", source = SAMPLE_REF$source))
  rows <- lapply(SAMPLE_REF$rows, function(x) { v <- r[r$Method == x$method & r$estimand == "causal_effect", x$field]; v <- if (length(v)) as.numeric(v[1]) else NA_real_
    list(what = x$what, value = v, ref = x$ref, ok = if (is.na(v)) NA else abs(v - x$ref) <= SAMPLE_REF$tol) })
  ok <- vapply(rows, function(x) x$ok, NA); pr <- p[[1]]$params %||% list()
  same <- isTRUE(all.equal(as.numeric(pr$ci_level %||% 0.95), 0.95)) && identical(as.character(pr$ivw_model %||% "mre_floor"), "mre_floor") && isTRUE(all.equal(as.numeric(pr$min_f %||% 0), 0)) &&
    !isTRUE(p[[1]]$rev) && identical(rows[[3]]$value, 38)
  st <- if (!same || all(is.na(ok[1:3]))) "changed" else if (isTRUE(all(ok[1:3])) && !any(ok %in% FALSE)) "passed" else "differs"
  list(state = st, rows = rows, source = SAMPLE_REF$source, folder = p[[1]]$folder)
}
#' Round 106: the system's own folder picker for the studies folder (macOS choose folder, Windows choose.dir). Returns the chosen
#' path, or "" when the user cancels; stops with a message where no picker is available (then the path is typed as before).
pick_folder <- function(start = "", purpose = "") {
  prompt <- if (identical(purpose, "verify")) "Choose the MR Studio package folder to check (or the folder a capsule was unpacked to)" else "Choose the folder for your MR Studio studies"
  if (.Platform$OS.type == "windows") { st <- if (nzchar(start) && dir.exists(start)) normalizePath(start, winslash = "\\") else ""
    r <- tryCatch(.pick_folder_win(st, prompt), error = function(e) e)
    if (!inherits(r, "error")) return(r)
    p <- tryCatch(utils::choose.dir(default = st, caption = prompt), error = function(e) NA_character_)   # the earlier picker, kept as a fallback
    if (length(p) == 1L && !is.na(p)) return(normalizePath(p, winslash = "/", mustWork = FALSE))
    stop("The folder picker could not be opened (", conditionMessage(r), "); type the path instead.", call. = FALSE) }
  if (identical(Sys.info()[["sysname"]], "Darwin")) {
    loc <- if (nzchar(start) && dir.exists(start)) sprintf(" default location (POSIX file \"%s\")", gsub("[\"\\\\]", "", start)) else ""
    out <- suppressWarnings(system2("/usr/bin/osascript", c("-e", shQuote("activate"), "-e", shQuote(sprintf("POSIX path of (choose folder with prompt \"%s\"%s)", prompt, loc))), stdout = TRUE, stderr = TRUE, timeout = 600))
    st <- attr(out, "status") %||% 0L
    if (identical(as.integer(st), 124L)) stop("The folder picker had no answer for 10 minutes (it may be behind other windows); type the path instead.", call. = FALSE)   # Round 119 (I-239): the engine waited for it with no limit
    if (st != 0L) { if (any(grepl("-128", out))) return(""); stop("The folder picker could not be opened: ", paste(out, collapse = " ")) }
    return(sub("/$", "", out[length(out)])) }
  stop("This system has no folder picker; type the path instead.")
}
#' Round 119 (I-374, Windows tester 21 Dec): Settings > Choose folder did nothing on Windows. The engine runs without a window
#' (CREATE_NO_WINDOW), and utils::choose.dir from that process showed no dialog or showed it behind MR Studio. The Windows folder dialog
#' is now opened by Windows PowerShell in its own STA process, owned by a hidden top-most form so it comes to the front; the start folder
#' and the prompt go in environment variables (never into the command text) and the script is passed encoded. Returns "" on Cancel.
.PICK_FOLDER_PS <- paste(
  "$ErrorActionPreference = 'Stop'; $ProgressPreference = 'SilentlyContinue'",
  "[Console]::OutputEncoding = [System.Text.Encoding]::UTF8",
  "Add-Type -AssemblyName System.Windows.Forms",
  "[System.Windows.Forms.Application]::EnableVisualStyles()",
  "$owner = New-Object System.Windows.Forms.Form",
  "$owner.TopMost = $true; $owner.ShowInTaskbar = $false",
  "$d = New-Object System.Windows.Forms.FolderBrowserDialog",
  "$d.Description = $env:MRS_PICK_PROMPT; $d.ShowNewFolderButton = $true",
  "if ($env:MRS_PICK_START -and (Test-Path -LiteralPath $env:MRS_PICK_START -PathType Container)) { $d.SelectedPath = $env:MRS_PICK_START }",
  "$res = $d.ShowDialog($owner)",
  "if ($res -eq [System.Windows.Forms.DialogResult]::OK) { [Console]::Out.Write('MRS_OK:' + $d.SelectedPath) } else { [Console]::Out.Write('MRS_CANCEL') }",
  "$owner.Dispose()", sep = "\n")
.pick_folder_win <- function(start, prompt) {
  ps <- file.path(Sys.getenv("SystemRoot", "C:/Windows"), "System32", "WindowsPowerShell", "v1.0", "powershell.exe")
  if (!file.exists(ps)) stop("Windows PowerShell was not found", call. = FALSE)
  enc <- gsub("[\r\n]", "", jsonlite::base64_enc(iconv(.PICK_FOLDER_PS, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]]))   # one line: base64_enc wraps at 76
  old <- Sys.getenv(c("MRS_PICK_START", "MRS_PICK_PROMPT"), unset = NA)
  on.exit(for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, stats::setNames(list(old[[n]]), n)), add = TRUE)
  Sys.setenv(MRS_PICK_START = start, MRS_PICK_PROMPT = prompt)
  out <- suppressWarnings(system2(ps, c("-NoProfile", "-NonInteractive", "-STA", "-ExecutionPolicy", "Bypass", "-WindowStyle", "Hidden", "-EncodedCommand", enc),
                                  stdout = TRUE, stderr = FALSE, timeout = 600))
  st <- attr(out, "status") %||% 0L; Encoding(out) <- "UTF-8"; out <- sub("^\ufeff", "", paste(out, collapse = ""))
  if (identical(as.integer(st), 124L)) stop("the folder picker had no answer for 10 minutes", call. = FALSE)
  if (grepl("MRS_CANCEL", out, fixed = TRUE)) return("")
  if (!grepl("MRS_OK:", out, fixed = TRUE)) stop(sprintf("PowerShell ended with status %s", st), call. = FALSE)
  p <- trimws(sub("^.*MRS_OK:", "", out)); if (!nzchar(p)) return("")
  normalizePath(p, winslash = "/", mustWork = FALSE)
}
.with_user_env <- function(expr) {
  nm <- c("R_HOME", "R_SHARE_DIR", "R_INCLUDE_DIR", "R_DOC_DIR", "R_LIBS", "R_LIBS_SITE", "R_LIBS_USER", "R_ARCH", "R_PLATFORM", "R_PAPERSIZE", "R_ENVIRON", "R_PROFILE")
  old <- Sys.getenv(nm, unset = NA); on.exit({ for (n in nm) if (!is.na(old[[n]])) do.call(Sys.setenv, stats::setNames(list(old[[n]]), n)) }, add = TRUE)
  Sys.unsetenv(nm); force(expr)
}

#' Round 119 (I-387): whether a package is installed, without loading it. requireNamespace loads it into the engine, and on Windows a
#' compiled package that fails to load ends the process (as in I-375), so the screen lost its engine when MR-APSS, CAUSE, MRlap, LHC-MR or
#' LD score regression was started; the package itself is loaded only in the separate process that runs the method.
.pkg_here <- function(p) nzchar(system.file(package = p))
#' Open a folder in Finder or Explorer. Only paths inside the studies root are opened.
open_in_file_manager <- function(path, root = studies_root()) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  r <- normalizePath(root, winslash = "/", mustWork = FALSE)
  if (!startsWith(p, paste0(r, "/")) && !identical(p, r)) stop("Only study folders can be opened from here.")
  # Round 119 (I-378): shell.exec lives in base on Windows, not utils, so "utils::shell.exec" stopped with an error and the folder never opened
  if (.Platform$OS.type == "windows") {
    r <- tryCatch(.with_user_env(get("shell.exec", envir = baseenv())(normalizePath(p, winslash = "\\"))), error = function(e) e)
    if (inherits(r, "error")) stop(sprintf("The folder could not be opened (%s). Open it yourself from the file manager.", conditionMessage(r)), call. = FALSE)
  } else .open_or_stop(if (Sys.info()[["sysname"]] == "Darwin") "open" else "xdg-open", shQuote(p), "The folder")
  invisible(TRUE)
}
#' Round 119 (I-239): open a file or folder with the system's opener and say so when it fails (it was started without waiting and its
#' result ignored, so a missing xdg-open or a refused open did nothing, silently). open and xdg-open return at once.
.open_or_stop <- function(cmd, args, what) {
  r <- tryCatch(suppressWarnings(.with_user_env(system2(cmd, args, stdout = FALSE, stderr = FALSE, timeout = 20))), error = function(e) e)
  if (inherits(r, "error") || !identical(as.integer(r), 0L))
    stop(sprintf("%s could not be opened (%s). Open it yourself from the file manager.", what, if (inherits(r, "error")) conditionMessage(r) else paste(cmd, "ended with status", r)), call. = FALSE)
  invisible(TRUE) }

#' Open a script in the computer's plain text editor (TextEdit, Notepad). Used when RStudio is not installed. The script is not
#' handed to whatever program is registered for .R files, because on many computers that is R itself, which cannot edit it well.
open_in_text_editor <- function(path, root = studies_root()) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  r <- normalizePath(root, winslash = "/", mustWork = FALSE)
  if (!startsWith(p, paste0(r, "/"))) stop("Only scripts inside the studies folder can be opened from here.")
  sys <- Sys.info()[["sysname"]]
  .with_user_env(
    if (sys == "Darwin") .open_or_stop("open", c("-t", shQuote(p)), "The script")
    else if (.Platform$OS.type == "windows") system2("notepad.exe", shQuote(normalizePath(p, winslash = "\\")), wait = FALSE)
    else .open_or_stop("xdg-open", shQuote(p), "The script"))
  invisible(p)
}


# ---- UI state kept in the study database (plan, pairs) --------------------------------------------------------------------
ui_state_get <- function(con, key, attach = TRUE) {   # Round 119 (I-166): attach = FALSE leaves the screens' hits as markers (for a writer that keeps them)
  r <- DBI::dbGetQuery(con, "SELECT value_json FROM ui_state WHERE key = ?", params = list(key))
  if (!nrow(r)) NULL else { v <- jsonlite::fromJSON(r$value_json, simplifyVector = FALSE); if (identical(key, "screen") && isTRUE(attach)) screen_hits_attach(con, v) else v }
}
# ---- Round 119 (I-166): the hits of each saved instrument screen live in their own tables of the study database ----
# screen_hits keeps each screen's hits as the JSON text the saved state held before (so every reader gets exactly what it got before),
# screen_hit_cols the columns a choice and the PheWAS filters read, one row per hit, filled by SQLite from that text (the values the
# old path took out of the state). The saved state keeps a marker in place of the hits: {"stored": "screen_hits", "n": N}.
SCREEN_STORE_VERSION <- "1"
screen_store_init <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS screen_hits (skey TEXT PRIMARY KEY, n INTEGER NOT NULL, hits_json TEXT NOT NULL, updated_at TEXT NOT NULL)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS screen_hit_cols (skey TEXT NOT NULL, i INTEGER NOT NULL, query_snp, trait, category, catalogue, proxy_snp, dataset_id, p, beta, se, n, related, PRIMARY KEY (skey, i))")
  if (DBI::dbExistsTable(con, "meta")) DBI::dbExecute(con, "INSERT OR REPLACE INTO meta(key, value) VALUES ('screen_store_version', ?)", params = list(SCREEN_STORE_VERSION))
  invisible(TRUE) }
.screen_marker <- function(h) is.list(h) && !is.null(names(h)) && identical(h$stored, "screen_hits")
# Puts each screen's stored hits back in the place of its marker (a marker without stored hits reads as no hits).
screen_hits_attach <- function(con, v) {
  ks <- Filter(function(k) is.list(v[[k]]) && is.list(v[[k]]$res) && .screen_marker(v[[k]]$res$hits), names(v) %||% character()); if (!length(ks)) return(v)
  st <- if (DBI::dbExistsTable(con, "screen_hits")) DBI::dbGetQuery(con, sprintf("SELECT skey, hits_json FROM screen_hits WHERE skey IN (%s)", paste(rep("?", length(ks)), collapse = ", ")), params = as.list(ks)) else data.frame(skey = character(), hits_json = character())
  for (k in ks) { j <- st$hits_json[match(k, st$skey)]; v[[k]]$res["hits"] <- list(if (is.na(j)) list() else jsonlite::fromJSON(j, simplifyVector = FALSE)) }
  v }
# The columns of one stored screen, kept in memory (the last 2 screens read) while its stored hits are unchanged (same row, time and count).
.SCREEN_COLS <- new.env()
.screen_cols_cached <- function(con, key, cols) {
  s <- DBI::dbGetQuery(con, "SELECT rowid AS r, updated_at, n FROM screen_hits WHERE skey = ?", params = list(as.character(key))); id <- paste(con@dbname, key, sep = "\r")
  stamp <- if (nrow(s)) paste(s$r, s$updated_at, s$n) else ""; hit <- .SCREEN_COLS[[id]]
  if (!is.null(hit) && identical(hit$stamp, stamp) && nzchar(stamp)) return(hit$d)
  d <- DBI::dbGetQuery(con, paste0("SELECT ", paste(cols, collapse = ", "), " FROM screen_hit_cols WHERE skey = ? ORDER BY i"), params = list(as.character(key)))
  old <- setdiff(ls(.SCREEN_COLS), id); if (length(old) >= 2L) rm(list = old, envir = .SCREEN_COLS)
  assign(id, list(stamp = stamp, d = d), envir = .SCREEN_COLS); d }
.screen_cols_forget <- function(con, key) { id <- paste(con@dbname, key, sep = "\r"); if (exists(id, envir = .SCREEN_COLS, inherits = FALSE)) rm(list = id, envir = .SCREEN_COLS) }
SCREEN_COL_SQL <- paste(sprintf("json_extract(h.value, '$.%s')", c("query_snp", "trait", "category", "catalogue", "proxy_snp", "dataset_id", "p", "beta", "se", "n", "related")), collapse = ", ")
# Writes the saved screens: the hits of each screen into the tables, the rest (with a marker) into the saved state; one transaction.
# A write that meets the other process's lock (the background move of the screens, a long screen run) is tried again, up to 3 times.
screen_state_store <- function(con, value, at) { screen_store_init(con)
  for (i in 1:3) { r <- tryCatch({ DBI::dbWithTransaction(con, .screen_state_store_tx(con, value, at)); TRUE }, error = function(e) e)
    if (isTRUE(r)) return(invisible(TRUE)); if (i == 3L || !grepl("locked|busy", conditionMessage(r), ignore.case = TRUE)) stop(r); Sys.sleep(1) } }
.screen_state_store_tx <- function(con, value, at) {
    keep <- character()
    for (k in names(value) %||% character()) { if (!is.list(value[[k]])) next; r <- value[[k]]$res; if (!is.list(r) || !("hits" %in% names(r))) next
      if (.screen_marker(r$hits)) { if (nrow(DBI::dbGetQuery(con, "SELECT 1 FROM screen_hits WHERE skey = ?", params = list(k)))) { keep <- c(keep, k); next }
        value[[k]]$res["hits"] <- list(list()); r$hits <- list() }
      hj <- as.character(jsonlite::toJSON(r$hits, auto_unbox = TRUE, null = "null", na = "null", digits = NA)); n <- if (is.data.frame(r$hits)) nrow(r$hits) else length(r$hits)
      DBI::dbExecute(con, "INSERT OR REPLACE INTO screen_hits(skey, n, hits_json, updated_at) VALUES (?, ?, ?, ?)", params = list(k, as.integer(n), hj, at))
      DBI::dbExecute(con, "DELETE FROM screen_hit_cols WHERE skey = ?", params = list(k))
      DBI::dbExecute(con, paste0("INSERT INTO screen_hit_cols SELECT ?, h.key, ", SCREEN_COL_SQL, " FROM json_each(?) h"), params = list(k, hj))
      value[[k]]$res["hits"] <- list(list(stored = "screen_hits", n = as.integer(n))); keep <- c(keep, k); .screen_cols_forget(con, k) }
    gone <- setdiff(DBI::dbGetQuery(con, "SELECT skey FROM screen_hits")$skey, keep)
    for (k in gone) { .screen_cols_forget(con, k); DBI::dbExecute(con, "DELETE FROM screen_hits WHERE skey = ?", params = list(k)); DBI::dbExecute(con, "DELETE FROM screen_hit_cols WHERE skey = ?", params = list(k)) }
    DBI::dbExecute(con, "INSERT OR REPLACE INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, ?)", params = list(ui_state_json("screen", value), at))
    invisible(TRUE) }
# On opening a study: screens saved with their hits inside the state (before I-166) move to the tables. SQLite copies each screen's hits
# text out of the state as stored (nothing is converted), and the state is replaced only when the hits put back give the same JSON as
# before, all in one transaction; otherwise the study keeps the old form, which every reader still reads.
# Bytes of saved screen state still in the old form (0 when nothing is left to move).
SCREEN_MOVE_BG_BYTES <- 5e6
screen_store_pending <- function(con) {
  v <- tryCatch(DBI::dbGetQuery(con, "SELECT length(CAST(value_json AS BLOB)) AS b FROM ui_state u WHERE key = 'screen' AND json_type(value_json) = 'object' AND EXISTS (SELECT 1 FROM json_each(u.value_json) j WHERE json_type(j.value, '$.res.hits') = 'array')")$b, error = function(e) numeric())
  if (length(v)) as.numeric(v[1]) else 0 }
screen_store_migrate <- function(con) {
  SQL_KS <- "SELECT j.key AS k FROM ui_state u, json_each(u.value_json) j WHERE u.key = 'screen' AND json_type(u.value_json) = 'object' AND json_type(j.value, '$.res.hits') = 'array'"
  if (!length(tryCatch(DBI::dbGetQuery(con, SQL_KS)$k, error = function(e) character()))) return(invisible(FALSE))
  ok <- tryCatch({ screen_store_init(con); DBI::dbWithTransaction(con, {
    # the screens are listed again inside the transaction, so a state written meanwhile (markers) is never copied as hits
    ks <- DBI::dbGetQuery(con, SQL_KS)$k; if (!length(ks)) DBI::dbBreak()
    DBI::dbExecute(con, "DROP TABLE IF EXISTS temp.screen_mig"); DBI::dbExecute(con, "CREATE TEMP TABLE screen_mig AS SELECT json(value_json) AS before, NULL AS back FROM ui_state WHERE key = 'screen'")
    for (k in ks) {
      DBI::dbExecute(con, "INSERT OR REPLACE INTO screen_hits(skey, n, hits_json, updated_at) SELECT ?1, json_array_length(value_json, '$.' || json_quote(?1) || '.res.hits'), json_extract(value_json, '$.' || json_quote(?1) || '.res.hits'), updated_at FROM ui_state WHERE key = 'screen' AND json_type(value_json, '$.' || json_quote(?1) || '.res.hits') = 'array'", params = list(k))
      DBI::dbExecute(con, "DELETE FROM screen_hit_cols WHERE skey = ?", params = list(k)); .screen_cols_forget(con, k)
      DBI::dbExecute(con, paste0("INSERT INTO screen_hit_cols SELECT ?1, h.key, ", SCREEN_COL_SQL, " FROM screen_hits s, json_each(s.hits_json) h WHERE s.skey = ?1"), params = list(k))
      DBI::dbExecute(con, "UPDATE ui_state SET value_json = json_set(value_json, '$.' || json_quote(?1) || '.res.hits', json_object('stored', 'screen_hits', 'n', (SELECT n FROM screen_hits WHERE skey = ?1))) WHERE key = 'screen'", params = list(k)) }
    DBI::dbExecute(con, "UPDATE temp.screen_mig SET back = (SELECT value_json FROM ui_state WHERE key = 'screen')")
    for (k in ks) DBI::dbExecute(con, "UPDATE temp.screen_mig SET back = json_set(back, '$.' || json_quote(?1) || '.res.hits', json((SELECT hits_json FROM screen_hits WHERE skey = ?1)))", params = list(k))
    if (!identical(DBI::dbGetQuery(con, "SELECT json(back) IS before AS same FROM temp.screen_mig")$same, 1L)) DBI::dbBreak()
    TRUE }) }, error = function(e) FALSE)
  tryCatch(DBI::dbExecute(con, "DROP TABLE IF EXISTS temp.screen_mig"), error = function(e) NULL)
  invisible(isTRUE(ok)) }
# Round 101: a run of the whole design is the study's list of pairs. A pair left out of it (an outcome replaced on the Data step)
# kept its record, so the package still reported it; its folder stays on disk, but it leaves the list that the package and Results use.
.pair_key <- function(p) paste(paste(unlist(p$ex), collapse = "+"), paste(unlist(p$out), collapse = "+"), isTRUE(p$rev), sep = "|")
prune_pairs <- function(con, specs) {
  pl <- ui_state_get(con, "pairs") %||% list(); if (!length(pl) || !length(specs)) return(invisible(pl))
  keep <- vapply(specs, .pair_key, ""); pl <- Filter(function(p) .pair_key(p) %in% keep, pl)
  ui_state_set(con, "pairs", pl); invisible(pl)
}
# Round 119 (full speed check): the saved instrument screens for opening a study, without their association rows (hits_n says how
# many; the screen card asks for them with ui_state_screen_one when it is shown). SQLite cuts them out of the stored text without
# parsing it in R (a 150,000-hit screen is 56 MB of JSON: 3.5 s to parse, and the study took over a minute to open). Returned as
# JSON text that Shiny sends as it is; "[]" when the study has no screen, as before.
ui_state_screen_light <- function(con) {
  if (!nrow(DBI::dbGetQuery(con, "SELECT 1 FROM ui_state WHERE key = 'screen'"))) return(structure("[]", class = "json"))
  v <- tryCatch(DBI::dbGetQuery(con, "SELECT json_group_object(j.key, json_set(json_remove(j.value, '$.res.hits'), '$.res.hits_n', CASE json_type(j.value, '$.res.hits') WHEN 'object' THEN json_extract(j.value, '$.res.hits.n') ELSE json_array_length(j.value, '$.res.hits') END)) AS v FROM ui_state u, json_each(u.value_json) j WHERE u.key = 'screen' AND json_type(u.value_json) = 'object'")$v, error = function(e) NULL)
  if (length(v) == 1L && !is.na(v)) structure(v, class = "json") else ui_state_get(con, "screen") %||% list() }
ui_state_screen_one <- function(con, key) {
  v <- tryCatch(if (!DBI::dbExistsTable(con, "screen_hits")) DBI::dbGetQuery(con, "SELECT json_extract(value_json, '$.' || json_quote(?)) AS v FROM ui_state WHERE key = 'screen' AND json_type(value_json) = 'object'", params = list(as.character(key)))$v else DBI::dbGetQuery(con, "SELECT CASE json_type(value_json, '$.' || json_quote(?1) || '.res.hits') WHEN 'object' THEN json_set(json_extract(value_json, '$.' || json_quote(?1)), '$.res.hits', json(COALESCE((SELECT hits_json FROM screen_hits WHERE skey = ?1), '[]'))) ELSE json_extract(value_json, '$.' || json_quote(?1)) END AS v FROM ui_state WHERE key = 'screen' AND json_type(value_json) = 'object'", params = list(as.character(key)))$v, error = function(e) NULL)
  if (length(v) == 1L && !is.na(v)) structure(v, class = "json") else (ui_state_get(con, "screen") %||% list())[[as.character(key)]] }
# Round 119 (bug found in the full speed check): the instrument screen keeps empty fields as null, so a column that is empty in every
# row (proxy_snp without proxies) is still there when the screen is read back.
ui_state_json <- function(key, value) as.character(if (identical(key, "screen")) jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", na = "null", digits = NA) else jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", digits = NA))
# Round 119 (full speed check): one saved screen for a choice or the PheWAS filters, with only the hit columns they read (taken
# out by SQLite; a 150,000-hit screen took 9 s to read whole), typed as screen_state_df types them. NULL when there is none.
SCREEN_LIGHT_CHR <- c("query_snp", "trait", "category", "catalogue", "proxy_snp", "dataset_id"); SCREEN_LIGHT_NUM <- c("p", "beta", "se", "n")
screen_state_light <- function(con, key) tryCatch(.screen_state_light(con, key), error = function(e) NULL)   # Round 119 (watcher): an unreadable state reads as no screen
.screen_state_light <- function(con, key) {
  m <- DBI::dbGetQuery(con, "SELECT json_remove(json_extract(value_json, '$.' || json_quote(?)), '$.res.hits', '$.res.annot', '$.res.proxies', '$.filters.table') AS v FROM ui_state WHERE key = 'screen' AND json_type(value_json) = 'object'", params = list(as.character(key)))$v
  if (length(m) != 1L || is.na(m)) return(NULL); X <- jsonlite::fromJSON(m, simplifyVector = FALSE); if (is.null(X$res)) return(X)
  cols <- c(SCREEN_LIGHT_CHR, SCREEN_LIGHT_NUM, "related"); sel <- paste(sprintf("json_extract(h.value, '$.%s') AS %s", cols, cols), collapse = ", ")
  ty <- DBI::dbGetQuery(con, "SELECT json_type(value_json, '$.' || json_quote(?) || '.res.hits') AS t FROM ui_state WHERE key = 'screen'", params = list(as.character(key)))$t
  d <- if (identical(ty, "object")) .screen_cols_cached(con, key, cols) else DBI::dbGetQuery(con, paste0("SELECT ", sel, " FROM ui_state u, json_each(u.value_json, '$.' || json_quote(?) || '.res.hits') h WHERE u.key = 'screen' AND json_type(u.value_json) = 'object' AND json_type(u.value_json, '$.' || json_quote(?) || '.res.hits') = 'array' ORDER BY h.key"), params = list(as.character(key), as.character(key)))
  if (nrow(d)) { for (k in SCREEN_LIGHT_CHR) d[[k]] <- as.character(d[[k]]); for (k in SCREEN_LIGHT_NUM) d[[k]] <- suppressWarnings(as.numeric(d[[k]])); d$related <- as.logical(d$related) } else d <- data.frame()
  X$res$hits <- d; X$res$variants <- as.character(unlist(X$res$variants)); X$res$p_used <- as.numeric(X$res$p_used); X }
# Writes parts of one saved screen (its choices, filters) into the stored text, leaving the rest as it is.
screen_state_patch <- function(con, key, parts) { for (nm in names(parts))
  DBI::dbExecute(con, "UPDATE ui_state SET value_json = json_set(value_json, '$.' || json_quote(?) || '.' || json_quote(?), json(?)), updated_at = ? WHERE key = 'screen'",
                 params = list(as.character(key), nm, ui_state_json("screen", parts[[nm]]), format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
  invisible(TRUE) }
ui_state_set <- function(con, key, value) {
  if (identical(key, "screen")) return(screen_state_store(con, value, format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))   # Round 119 (I-166): hits in their own tables
  DBI::dbExecute(con, "INSERT OR REPLACE INTO ui_state(key, value_json, updated_at) VALUES (?, ?, ?)",
                 params = list(key, ui_state_json(key, value), format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
  invisible(TRUE)
}

#' Round 135 (A-435): saves the records of finished sensitivity analyses. The list is read again inside the write, so a record that another
#' task of the study saved in the meantime stays; before, each task wrote back the list it had read at its start and erased that record.
sens_add <- function(con, recs) {
  ids <- function(x) sort(as.character(unlist(x$remove)))
  by_kind <- function(x) isTRUE(x$kind == "ties") || isTRUE(grepl("^(harm|palcut)", x$kind %||% ""))
  same <- function(x, r) identical(x$parent, r$parent) && (if (by_kind(r)) identical(x$kind, r$kind) else !by_kind(x) && identical(ids(x), ids(r)))
  DBI::dbExecute(con, "BEGIN IMMEDIATE"); ok <- FALSE
  on.exit(if (!ok) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE))
  sens <- ui_state_get(con, "sens") %||% list()
  for (r in recs) sens <- c(Filter(function(x) !same(x, r), sens), list(r))
  ui_state_set(con, "sens", sens); DBI::dbExecute(con, "COMMIT"); ok <- TRUE
  invisible(sens)
}

# ---- Sample overlap: the analyst's own statement about the two cohorts (not a calculation) -------------------------------------
# Overlap between the exposure and outcome studies cannot be calculated from the summary statistics the app reads, so the Check screen
# asks the analyst and records the answer in the study, where the reports read it. The answer is a declaration and is reported as one.
OVERLAP_ANSWERS <- c("none", "some", "unknown")
overlap_key <- function(exp_id, out_id) paste(exp_id, out_id, sep = " | ")
overlap_get <- function(h) { ov <- ui_state_get(h$con, "overlap"); if (is.null(ov) || !is.list(ov)) list() else ov }
overlap_set <- function(h, exp_id, out_id, answer, pct = NULL, note = "") {
  if (!nzchar(exp_id) || !nzchar(out_id)) stop("The pair is missing.")
  if (!(answer %in% OVERLAP_ANSWERS)) stop("Choose one of: the studies do not share people, they share some people, or I do not know.")
  pct <- suppressWarnings(as.numeric(pct)); if (length(pct) != 1L || !is.finite(pct) || answer != "some") pct <- NA_real_
  if (!is.na(pct) && (pct < 0 || pct > 100)) stop("The share of overlapping people must be between 0 and 100 percent.")
  note <- trimws(substr(gsub("[[:cntrl:]]+", " ", as.character(note %||% "")), 1, 500))
  ov <- overlap_get(h)
  ov[[overlap_key(exp_id, out_id)]] <- list(exposure = exp_id, outcome = out_id, answer = answer, pct = if (is.na(pct)) NULL else pct, note = note,
                                           saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  rel <- "01_study_plan/sample_overlap.json"
  atomic_write_text(file.path(h$dir, rel), jsonlite::toJSON(unname(ov), auto_unbox = TRUE, pretty = TRUE, null = "null"))
  manifest_register(h$dir, rel, role = "sample_overlap")
  ui_state_set(h$con, "overlap", ov)
  invisible(ov)
}

#' Save the question page of a new study (what the user typed) as a readable file and in the database.
study_plan_save <- function(h, plan) {
  plan$saved_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  rel <- "01_study_plan/study_plan.json"
  atomic_write_text(file.path(h$dir, rel), jsonlite::toJSON(plan, auto_unbox = TRUE, pretty = TRUE))
  manifest_register(h$dir, rel, role = "study_plan")
  ui_state_set(h$con, "plan", plan)
  invisible(plan)
}

age_label <- function(t) {
  d <- as.numeric(difftime(Sys.time(), t, units = "days"))
  if (d < 1) "today" else if (d < 2) "yesterday" else if (d < 14) paste(floor(d), "days ago") else if (d < 60) paste(floor(d / 7), "weeks ago") else format(t, "%b %Y")
}

#' Round 118 (I-100): methods counted as the Methods screen counts them: what the analyst chose, without the options inside a card
#' (Steiger, leave-one-out) and without methods the app added by itself (MR-Egger with SIMEX). Studies run before this round have no
#' methods_chosen.txt, so their result files are counted without those.
METHOD_OPTIONS <- c("steiger", "loo")
study_method_count <- function(dir, pf) {
  ch <- unlist(lapply(pf, function(p) { f <- file.path(dir, "03_pairs", p, "methods_chosen.txt"); if (file.exists(f)) readLines(f, warn = FALSE) else NULL }))
  if (length(ch)) return(length(unique(ch[nzchar(ch)])))
  m <- unique(unlist(lapply(pf, function(p) sub("_estimates\\.csv$", "", basename(Sys.glob(file.path(dir, "03_pairs", p, "04_tables", "*_estimates.csv")))))))
  length(setdiff(m, c(METHOD_OPTIONS, "egger_simex")))
}
#' Recent studies for Home and Studies: status comes from the files (results present means complete).
studies_overview <- function(root = studies_root(), hidden = FALSE) {
  nm <- studies_list(root, hidden)
  out <- lapply(nm, function(n) {
    dir <- file.path(root, n)
    pf <- list.dirs(file.path(dir, "03_pairs"), recursive = FALSE, full.names = FALSE); pf <- pf[grepl("^P[0-9]+_", pf)]
    has_res <- any(vapply(pf, function(p) length(Sys.glob(file.path(dir, "03_pairs", p, "04_tables", "*_estimates.csv"))) > 0, logical(1)))
    # Round 119 (I-245): sensitivity sets have pair folders too; the card counted them as pairs ("4 pairs" for 1 pair and 3 sets)
    fx <- study_facts(dir); sf <- intersect(pf, unlist(fx$sens)); pf <- setdiff(pf, sf)
    nmeth <- study_method_count(dir, pf)
    mt <- file.mtime(file.path(dir, ".engine", "project.sqlite"))
    # Round 83: RUNNING while an analysis of the study runs in the background
    list(name = n, status = if (exists("bg_running", mode = "function") && length(bg_running(file.path(root, n)))) "RUNNING" else if (has_res) "COMPLETE" else "DRAFT", pairs = length(pf), planned = as.integer(fx$planned %||% 0L), sens = length(sf), methods = nmeth, when = age_label(mt), mtime = as.numeric(mt),
         created = study_created(dir), facts = fx, project = if (grepl("/", n, fixed = TRUE)) sub("/.*$", "", n) else "", title = basename(n))   # Round 115: date made, kind, exposures and outcomes for the cards and filters
  })
  out[order(-vapply(out, function(x) x$mtime, 0))]
}

# ---- Round 115: removing studies and Data library datasets -------------------------------------------------------------------
# "Remove from MR Studio" keeps the folder and lists its name in hidden_items.json in the settings folder, for each studies folder.
# "Also move the folders to the Trash" moves them to the Trash (macOS) or the Recycle Bin (Windows) once the 10 seconds for Undo
# are over. Nothing is erased for good by MR Studio, and only a study folder or a Data library dataset folder can be moved.
RM_UNDO_S <- 10   # seconds the Undo notice stays; the folders are moved after it closes
hidden_file <- function() file.path(settings_dir(), "hidden_items.json")
.root_key <- function(root = studies_root()) normalizePath(root, winslash = "/", mustWork = FALSE)
.hidden_all <- function() {
  f <- hidden_file(); if (!file.exists(f)) return(list())
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
  if (is.list(x)) x else list()
}
hidden_read <- function(kind, root = studies_root()) {
  v <- as.character(unlist(.hidden_all()[[kind]][[.root_key(root)]]))
  unique(v[nzchar(v) & nchar(v) <= 200])
}
hidden_set <- function(kind, names, root = studies_root()) {
  x <- .hidden_all(); k <- .root_key(root)
  names <- unique(as.character(unlist(names))); names <- names[nzchar(names) & nchar(names) <= 200]
  if (!is.list(x[[kind]])) x[[kind]] <- list()
  x[[kind]][[k]] <- NULL
  if (length(names)) x[[kind]][[k]] <- I(names)
  if (!length(x[[kind]])) x[[kind]] <- NULL
  dir.create(settings_dir(), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(hidden_file(), jsonlite::toJSON(if (length(x)) x else setNames(list(), character()), auto_unbox = TRUE, pretty = TRUE))
  invisible(names)
}
hidden_add <- function(kind, names, root = studies_root()) hidden_set(kind, union(hidden_read(kind, root), unlist(names)), root)
hidden_drop <- function(kind, names, root = studies_root()) hidden_set(kind, setdiff(hidden_read(kind, root), unlist(names)), root)
#' Names waiting to be moved to the Trash: hidden now, but not "removed with the folders kept".
rm_pending_trash <- function(kind) {
  if (!exists(".RM_PENDING", inherits = TRUE)) return(character())
  unlist(lapply(ls(.RM_PENDING), function(t) { x <- get(t, envir = .RM_PENDING); if (identical(x$kind, kind) && isTRUE(x$delete)) x$names }))
}
hidden_counts <- function(root = studies_root()) {
  s <- setdiff(hidden_read("studies", root), rm_pending_trash("studies")); l <- setdiff(hidden_read("library", root), rm_pending_trash("library"))
  list(studies = sum(file.exists(file.path(root, s, ".engine", "project.sqlite"))), library = sum(file.exists(file.path(library_dir(root), l, "recipe.json"))))
}

#' The folder of one study or one Data library dataset, checked: a plain name, a real folder of that kind directly inside its parent.
rm_path <- function(kind, name, root = studies_root()) {
  n <- as.character(name %||% "")
  if (length(n) != 1L || !nzchar(n) || n %in% c(".", "..") || (identical(kind, "library") && (!identical(basename(n), n) || grepl("[/\\\\]", n)))) stop("This name cannot be removed: ", n, call. = FALSE)
  base <- if (identical(kind, "studies")) dirname(study_dir_of(n, root)) else if (identical(kind, "library")) library_dir(root) else stop("Unknown list: ", kind, call. = FALSE)
  p <- file.path(base, basename(n))
  ok <- if (identical(kind, "studies")) file.exists(file.path(p, ".engine", "project.sqlite")) else file.exists(file.path(p, "recipe.json"))
  if (!ok) stop(if (identical(kind, "studies")) "There is no study folder named \"" else "There is no Data library dataset named \"", n, "\" any more.", call. = FALSE)
  np <- normalizePath(p, winslash = "/", mustWork = TRUE)
  if (!identical(dirname(np), normalizePath(base, winslash = "/", mustWork = TRUE))) stop("This folder is a link to somewhere else, so MR Studio does not remove it: ", p, call. = FALSE)
  np
}

#' When a study was made: kept in .engine/created.txt. For a study made before Round 115, the oldest file in it, written once.
study_created <- function(dir) {
  f <- file.path(dir, ".engine", "created.txt")
  v <- if (file.exists(f)) suppressWarnings(as.numeric(readLines(f, n = 1L, warn = FALSE))) else NA_real_
  if (length(v) == 1L && is.finite(v)) return(v)
  fl <- list.files(dir, recursive = TRUE, full.names = TRUE)
  m <- suppressWarnings(min(as.numeric(file.mtime(c(file.path(dir, ".engine", "project.sqlite"), fl))), na.rm = TRUE))
  if (!is.finite(m)) m <- as.numeric(Sys.time())
  try(writeLines(format(floor(m), scientific = FALSE), f), silent = TRUE)
  m
}

#' The study kind, exposures and outcomes of a study for the Studies list, read from its database (kept while the files stay the same).
.FACTS_CACHE <- new.env(parent = emptyenv())
study_facts <- function(dir) {
  db <- file.path(dir, ".engine", "project.sqlite"); fs <- c(db, paste0(db, "-wal"))
  sig <- paste(vapply(fs, function(f) if (file.exists(f)) paste(file.size(f), format(as.numeric(file.mtime(f)), digits = 17)) else "-", ""), collapse = "|")
  hit <- .FACTS_CACHE[[dir]]; if (!is.null(hit) && identical(hit$sig, sig)) return(hit$facts)
  facts <- tryCatch({
    con <- DBI::dbConnect(RSQLite::SQLite(), db); on.exit(DBI::dbDisconnect(con), add = TRUE)
    des <- ui_state_get(con, "design") %||% list(); plan <- ui_state_get(con, "plan") %||% list()
    # Round 136 (A-518): other datasets chosen in a finished study replaced the names of its analysed pairs in this list
    kp <- function(p) paste(paste(sort(as.character(unlist(p$ex))), collapse = "+"), as.character(unlist(p$out))[1], isTRUE(p$rev))
    ran <- Filter(function(p) length(p$folder) == 1L && nzchar(as.character(p$folder)), ui_state_get(con, "pairs") %||% list())
    if (!length(des) && !length(ran)) des <- ui_state_get(con, "pairs") %||% list()
    des <- c(ran, des[!(vapply(des, kp, "") %in% vapply(ran, kp, ""))])
    so <- if (length(des)) NULL else ui_state_get(con, "sel_open")   # Round 138 (A-583): datasets ticked on Data before any pair was made
    sn <- function(v) { v <- as.character(unlist(v)); i <- match(v, c(DEMO_EXPOSURES$id, DEMO_OUTCOMES$id)); ifelse(is.na(i), sub("^lib:", "", v), c(DEMO_EXPOSURES$name, DEMO_OUTCOMES$name)[i]) }
    nm <- function(p, k1, k2) { v <- unlist(p[[k2]]); if (!length(v)) v <- unlist(p[[k1]]); as.character(v) }
    ex <- unique(unlist(lapply(des, function(p) if (isTRUE(p$rev)) nm(p, "outName", "outNames") else nm(p, "exName", "exNames"))))
    out <- unique(unlist(lapply(des, function(p) if (isTRUE(p$rev)) nm(p, "exName", "exNames") else nm(p, "outName", "outNames"))))
    if (length(so)) { ex <- sn(so$ex); out <- sn(so$out) }
    list(kind = as.character(plan$kind %||% "basic"), planned = length(des), exposures = as.list(ex), outcomes = as.list(out), ids = as.list(unique(as.character(unlist(lapply(des, function(p) c(p$ex, p$out)))))),
         sens = as.list(unique(as.character(unlist(lapply(ui_state_get(con, "sens") %||% list(), function(s) s$folder))))))   # Round 119 (I-245)
  }, error = function(e) list(kind = "basic", exposures = list(), outcomes = list(), ids = list(), sens = list()))
  assign(dir, list(sig = sig, facts = facts), envir = .FACTS_CACHE)
  facts
}

#' What removing these items would take with it, for the confirmation window: folder, size, files, and what depends on it.
remove_preview <- function(kind, names, root = studies_root()) {
  all_st <- if (identical(kind, "library")) c(studies_list(root), studies_list(root, hidden = TRUE)) else character()
  lapply(unlist(names), function(n) {
    p <- rm_path(kind, n, root)
    f <- list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE, no.. = TRUE)
    x <- list(name = n, path = p, bytes = sum(as.numeric(file.size(f)), na.rm = TRUE), files = length(f))
    if (identical(kind, "studies")) {
      x$pairs <- length(setdiff(studio_pair_folders(p), unlist(study_facts(p)$sens))); x$packages <- length(list.dirs(file.path(p, "05_publication"), recursive = FALSE))
      x$running <- exists("bg_running", mode = "function") && length(bg_running(p)) > 0
    } else {
      id <- paste0("lib:", n)
      x$used_by <- as.list(all_st[vapply(all_st, function(s) id %in% unlist(study_facts(file.path(root, s))$ids), logical(1))])
    }
    x
  })
}

#' Start a removal: the items leave the lists at once; remove_commit() finishes it (moves the folders when asked), remove_undo() cancels it.
.RM_PENDING <- new.env(parent = emptyenv())
remove_start <- function(kind, names, delete = FALSE, root = studies_root()) {
  names <- unique(as.character(unlist(names))); if (!length(names)) stop("Nothing is selected.", call. = FALSE)
  paths <- vapply(names, function(n) rm_path(kind, n, root), "")
  if (identical(kind, "studies") && exists("bg_running", mode = "function")) {
    busy <- names[vapply(paths, function(p) length(bg_running(p)) > 0, logical(1))]
    if (length(busy)) stop("An analysis of ", paste0("\"", busy, "\"", collapse = ", "), " is still running. Wait for it to finish, or stop it, then remove the study.", call. = FALSE)
  }
  hidden_add(kind, names, root)
  tok <- paste0("rm", format(floor(as.numeric(Sys.time()) * 1000), scientific = FALSE), "_", sample.int(899999L, 1L) + 100000L)
  assign(tok, list(kind = kind, names = names, paths = unname(paths), delete = isTRUE(delete), root = root), envir = .RM_PENDING)
  tok
}
remove_undo <- function(tok) {
  x <- if (is.character(tok) && length(tok) == 1L && exists(tok, envir = .RM_PENDING, inherits = FALSE)) get(tok, envir = .RM_PENDING) else NULL
  if (is.null(x)) return(FALSE)
  rm(list = tok, envir = .RM_PENDING); hidden_drop(x$kind, x$names, x$root); TRUE
}
remove_commit <- function(tok) {
  x <- if (is.character(tok) && length(tok) == 1L && exists(tok, envir = .RM_PENDING, inherits = FALSE)) get(tok, envir = .RM_PENDING) else NULL
  if (is.null(x)) return(NULL)
  rm(list = tok, envir = .RM_PENDING)
  if (!x$delete) return(list(token = tok, kind = x$kind, names = as.list(x$names), delete = FALSE, done = as.list(x$names), failed = list(), msg = list()))
  msg <- lapply(x$paths, function(p) tryCatch({ if (dir.exists(p)) move_to_trash(p); NULL }, error = function(e) conditionMessage(e)))
  bad <- !vapply(msg, is.null, logical(1))
  hidden_drop(x$kind, x$names[!bad], x$root)
  list(token = tok, kind = x$kind, names = as.list(x$names), delete = TRUE, done = as.list(x$names[!bad]), failed = as.list(x$names[bad]), msg = as.list(unlist(msg[bad])))
}
remove_commit_all <- function() for (t in ls(.RM_PENDING)) try(remove_commit(t), silent = TRUE)

#' Move one folder to the Trash (macOS), the Recycle Bin (Windows) or the desktop's trash (Linux). Stops, leaving it in place, when it cannot.
move_to_trash <- function(path) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (.Platform$OS.type == "windows") {
    bin <- "Recycle Bin"
    ps <- file.path(Sys.getenv("SystemRoot", "C:/Windows"), "System32", "WindowsPowerShell", "v1.0", "powershell.exe"); if (!file.exists(ps)) ps <- "powershell"
    cmd <- "Add-Type -AssemblyName Microsoft.VisualBasic; [Microsoft.VisualBasic.FileIO.FileSystem]::DeleteDirectory($env:MRS_TRASH_PATH, 'OnlyErrorDialogs', 'SendToRecycleBin')"
    enc <- jsonlite::base64_enc(iconv(cmd, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]])
    old <- Sys.getenv("MRS_TRASH_PATH", unset = NA); Sys.setenv(MRS_TRASH_PATH = normalizePath(p, winslash = "\\"))
    on.exit(if (is.na(old)) Sys.unsetenv("MRS_TRASH_PATH") else Sys.setenv(MRS_TRASH_PATH = old), add = TRUE)
    suppressWarnings(system2(ps, c("-NoProfile", "-NonInteractive", "-EncodedCommand", enc), stdout = TRUE, stderr = TRUE))
  } else if (Sys.info()[["sysname"]] == "Darwin") {
    bin <- "Trash"
    if (file.exists("/usr/bin/trash")) suppressWarnings(system2("/usr/bin/trash", shQuote(p), stdout = TRUE, stderr = TRUE))
    if (dir.exists(p)) {
      tr <- file.path(Sys.getenv("HOME"), ".Trash"); dest <- file.path(tr, basename(p)); i <- 1L
      while (file.exists(dest)) { i <- i + 1L; dest <- file.path(tr, paste(basename(p), i)) }
      if (dir.exists(tr)) suppressWarnings(file.rename(p, dest))
    }
  } else {
    bin <- "trash"
    if (nzchar(Sys.which("gio"))) suppressWarnings(system2("gio", c("trash", shQuote(p)), stdout = TRUE, stderr = TRUE))
  }
  if (dir.exists(p)) stop("The folder could not be moved to the ", bin, ", so it was left where it is: ", p, call. = FALSE)
  invisible(TRUE)
}

#' Everything the Results screen needs for one pair, read back from the delivered files.
# Round 84: a pair's results are built once per session and kept while its files stay the same (names, sizes, modification times of
# the four folders the build reads). Opening a study rebuilt every pair from its files each time (0.1 to 0.3 s a pair).
.PAY_CACHE <- new.env(parent = emptyenv())
.pay_sig <- function(pd) { f <- list.files(file.path(pd, c("01_data", "02_scripts", "03_console", "04_tables", "07_replay_check")), full.names = TRUE, recursive = TRUE)
  if (!length(f)) return("")
  i <- file.info(f, extra_cols = FALSE); paste(f, i$size, format(as.numeric(i$mtime), digits = 17), sep = "\t", collapse = "\n") }
#' Round 119 (I-291, option 3): the scale each Data library dataset of a pair had when the pair ran ("" as reported, else the date of its
#' conversion to log odds ratios), kept with the pair; Results compare it with the library, so results from values since converted
#' (or whose conversion was undone) are marked until the pair runs again. Pairs saved before have no record: they ran on the values as reported.
pair_scale_record <- function(study, folder, ids, root = studies_root()) {
  ids <- unique(as.character(unlist(ids))); ids <- ids[startsWith(ids, "lib:")]
  v <- lapply(stats::setNames(ids, ids), function(i) tryCatch(library_recipe(sub("^lib:", "", i), root)$scale_conversion$date %||% "", error = function(e) ""))
  rel <- file.path("03_pairs", folder, "01_data", "dataset_scale.json")
  atomic_write_text(file.path(study, rel), jsonlite::toJSON(if (length(v)) v else structure(list(), names = character()), auto_unbox = TRUE))
  tryCatch(manifest_register(study, rel, role = "dataset_scale"), error = function(e) NULL)
  invisible(v)
}
#' Round 119 (I-296): for an analysis across pairs (mediation, bidirectional MR-cML), the Data library datasets the pairs ran on at
#' different scales (mixed: a conversion to log odds ratios, or its undoing, fell between their runs) and those whose scale changed after
#' all of them ran (stale). Names of the datasets; pairs saved before the record existed ran on the values as reported.
pairs_scale_state <- function(study, folders, root = studies_root()) {
  recs <- lapply(folders, function(f) pair_scale_read(study, f) %||% list()); ids <- unique(unlist(lapply(recs, names)))
  nm <- function(i) tryCatch(library_recipe(sub("^lib:", "", i), root)$trait %||% sub("^lib:", "", i), error = function(e) sub("^lib:", "", i))
  mixed <- character(); stale <- character()
  for (i in ids) { v <- unique(vapply(recs, function(r) if (i %in% names(r)) as.character(r[[i]] %||% "") else NA_character_, "")); v <- v[!is.na(v)]
    now <- tryCatch(library_recipe(sub("^lib:", "", i), root)$scale_conversion$date %||% "", error = function(e) NA_character_)
    if (length(v) > 1L) mixed <- c(mixed, nm(i)) else if (length(v) == 1L && !is.na(now) && !identical(v, now)) stale <- c(stale, nm(i)) }
  list(mixed = mixed, stale = stale, key = paste(vapply(sort(ids), function(i) paste0(i, "=", paste(unique(vapply(recs, function(r) as.character(r[[i]] %||% ""), "")), collapse = "/")), ""), collapse = "; "))
}
pair_scale_read <- function(study, folder) { f <- file.path(study, "03_pairs", folder, "01_data", "dataset_scale.json"); if (!file.exists(f)) return(NULL); tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL) }
pair_payload <- function(study, pair_folder) {
  pd <- file.path(study, "03_pairs", pair_folder); sig <- .pay_sig(pd); hit <- .PAY_CACHE[[pd]]
  if (!is.null(hit) && identical(hit$sig, sig)) return(hit$pay)
  pay <- .pair_payload_build(study, pair_folder); assign(pd, list(sig = sig, pay = pay), envir = .PAY_CACHE); pay
}
#' The same results as JSON, made once and kept with them (embedded as is in the message that opens a study; converting the results
#' took 0.3 to 0.7 s on every opening).
pair_payload_json <- function(study, pair_folder) {
  pay <- pair_payload(study, pair_folder); pd <- file.path(study, "03_pairs", pair_folder); hit <- .PAY_CACHE[[pd]]
  if (is.null(hit)) return(shiny:::toJSON(pay))
  if (is.null(hit$json)) { hit$json <- shiny:::toJSON(pay); assign(pd, hit, envir = .PAY_CACHE) }
  hit$json
}
#' Round 103: bootstrap MR-Egger and pIVW (bootstrap Fieller) give P as the share of bootstrap draws, so a P of 0 means only
#' "below 1 / number of draws". Each such estimate gets p_resolution = 1 / draws, and every display shows "< 0.001" there,
#' never "< 1e-300". The numbers in the tables are unchanged.
#' Round 127 (A-008): bootstrap MR-Egger now gives a two-sided P, twice that share, so its resolution is 2 / draws. A result saved
#' before (its diagnostic does not say "two-sided") keeps the one-sided P and 1 / draws until the pair is run again.
p_resolution_mark <- function(est, dg) {
  nb <- function(m, name, dflt) { d <- Filter(function(x) identical(x$name, name), dg[[m]] %||% list()); v <- if (length(d)) suppressWarnings(as.numeric(d[[1]]$value)) else NA_real_; if (is.finite(v) && v > 0) v else dflt }
  for (m in intersect(names(est), c("egger_boot", "pivw"))) {
    draws <- if (m == "egger_boot") nb(m, "egger_boot_nboot", 1000) else 1000
    sides <- if (m == "egger_boot" && any(vapply(dg[[m]] %||% list(), function(x) identical(x$name, "egger_boot_nboot") && grepl("two-sided", x$note %||% "", fixed = TRUE), TRUE))) 2 else 1
    est[[m]] <- lapply(est[[m]], function(e) { if (m == "egger_boot" || identical(e$ci_method, "bootstrap")) e$p_resolution <- sides / draws; e })
  }
  est
}
#' Round 131 (A-037): the variants left out because their exposure effect is exactly 0
zero_effect_text <- function(n) { n <- suppressWarnings(as.integer(n %||% 0L)); if (!isTRUE(n > 0L)) "" else sprintf("%d variant%s with an exposure effect of exactly 0 %s left out, because the ratio of the outcome effect to the exposure effect does not exist for %s.", n, if (n == 1L) "" else "s", if (n == 1L) "was" else "were", if (n == 1L) "it" else "them") }
#' Round 131 (A-036, A-038): what a finished method's own output says against reading its number as it stands: no interval, limits at the
#' end of the range searched, the package's warnings. Shown with the results of the pair and written in the report.
#' Round 131 (A-044): what the packages warned about while a pair ran, by method, read from the saved console of the run. R prints the
#' warnings of a script after it, before the header of the next one. Notes about package versions are left out.
.console_warnings <- function(con) {
  h <- grep("^=== [0-9]+_[a-z_0-9]+\\.R ===$", con); out <- list(); if (!length(h)) return(out)
  for (i in seq_along(h)) { b <- con[seq(h[i] + 1L, length.out = max(0L, (if (i < length(h)) h[i + 1L] - 1L else length(con)) - h[i]))]
    m <- sub("^=== [0-9]+_([a-z_0-9]+)\\.R ===$", "\\1", con[h[i]]); many <- grep("^There were [0-9]+( or more)? warnings", b, value = TRUE); w <- grep("^Warning messages?:", b); tx <- character()
    for (j in w) { r <- b[-seq_len(j)]; e <- which(!nzchar(trimws(r)) | grepl("^(Warning messages?:|FAILED |Error|===)", r))[1]; if (!is.na(e)) r <- r[seq_len(e - 1L)]
      if (length(r)) { st <- grepl("^[0-9]+: ", r); g <- if (any(st)) cumsum(st) else rep(1L, length(r)); one <- vapply(split(r, g), function(x) paste(trimws(sub("^[0-9]+: ", "", x)), collapse = " "), "")
        tx <- c(tx, sub("^In .*? : *", "", one, perl = TRUE)) } }
    tx <- unique(tx[nzchar(tx) & !grepl("was built under R version|closing unused connection", tx)]); if (length(many)) tx <- c(tx, sub(" \\(use warnings.*$", "", many[1]))
    if (length(tx)) out[[m]] <- if (length(tx) > 3L) c(tx[1:3], sprintf("and %d more", length(tx) - 3L)) else tx }
  out
}
MODE_PHI <- c(mode = "phi", smode = "phi", smode_nome = "smn_phi", wmode_nome = "wmn_phi", mbe = "mbe_phi")
NO_INTERVAL_METHODS <- c("ppmr", "sign", "clr", "loo", "mrclust", "steiger", "cook", "studres")
method_notes <- function(est, dg, v = NULL, st = list(), con = character()) {
  est <- est[lengths(est) > 0L]   # Round 140 (A-607): a method that failed has no estimate; with a warning of its package it ended this function, and every note of the pair was lost
  # Round 131 (A-041): the mode methods take the highest of 512 points spread over all ratio estimates, so far outliers make the step coarse
  mode_step <- function(phi) { r <- suppressWarnings(as.numeric(v$beta_y) / as.numeric(v$beta_x)); if (!is.null(v$mr_keep)) r <- r[v$mr_keep %in% c(TRUE, "TRUE")]; r <- r[is.finite(r)]; if (length(r) < 3L) return(NA_real_)
    (diff(range(r)) + 6 * phi * 0.9 * min(stats::sd(r), stats::mad(r)) / length(r)^0.2) / 511 }
  num <- function(x) suppressWarnings(as.numeric(x %||% NA))[1]; out <- list()
  add <- function(m, nm, txt) out[[length(out) + 1L]] <<- list(method = m, method_name = nm, text = txt)
  dn <- function(m, name) { d <- Filter(function(x) identical(x$name, name), dg[[m]] %||% list()); if (length(d)) d[[1]] else NULL }
  for (m in setdiff(names(est), NO_INTERVAL_METHODS)) {
    ce <- Filter(function(e) !grepl("intercept", e$estimand %||% ""), est[[m]]); if (!length(ce)) next
    nm <- ce[[1]]$method_name %||% m; b <- vapply(ce, function(e) num(e$estimate), 0); lo <- vapply(ce, function(e) num(e$ci_lower), 0); se <- vapply(ce, function(e) num(e$se), 0)
    if (all(is.na(b))) add(m, nm, "it ran but gave no estimate. The data of this pair do not allow it to be computed.")
    else if (all(is.na(lo) & is.na(se)) && grepl("did not converge", dn(m, "robust_convergence")$note %||% "", fixed = TRUE)) NULL   # its own note below gives the true reason
    else if (all(is.na(lo) & is.na(se))) add(m, nm, "it gave an estimate but no standard error, confidence interval or P value, so nothing can be said about its precision and it should not be used as evidence. This happens when very few variants are left for it, when their ratio estimates are the same or nearly so, or when the calculation of the standard error fails.")
    else if (any(is.finite(se) & se <= 1e-10 * abs(b), na.rm = TRUE)) add(m, nm, "its standard error is 0 to the precision of the computer, because the variants agree exactly or have no effect. Real data do not behave so; check the data.")
  }
  cw <- .console_warnings(con); for (m in setdiff(intersect(names(cw), names(est)), c("raps", "presso"))) add(m, est[[m]][[1]]$method_name %||% m, paste0("its R package warned: ", paste(sub("[. ]+$", "", cw[[m]]), collapse = "; "), "."))
  # Round 143 (A-613): with equal exposure effects the slope of Radial MR-Egger comes from the standard errors of the outcome alone
  if ("radegger" %in% names(est) && !is.null(v)) { z <- est$radegger[[1]]; w <- v; if (!is.null(w$mr_keep)) w <- w[w$mr_keep %in% c(TRUE, "TRUE"), , drop = FALSE]; x <- abs(suppressWarnings(as.numeric(w$beta_x))); x <- x[is.finite(x)]
    if (is.finite(num(z$estimate)) && length(x) > 2L && diff(range(x)) <= 1e-8 * max(x)) add("radegger", z$method_name %||% "Radial MR-Egger", "every variant has the same exposure effect, so its slope comes only from the differences between the standard errors of the outcome and not from the exposure; do not use this estimate as evidence. MR-Egger itself cannot be computed for such data.") }
  # Round 143 (I-547, I-548): said in the report or nowhere, but not beside the result
  if (length(est$mrmix)) { z <- est$mrmix[[1]]; k <- num(z$n_ivs_used); if (is.finite(num(z$estimate)) && is.finite(k) && k < 100) add("mrmix", z$method_name %||% "MRMix", sprintf("it was developed for about 100 or more variants and had %d here, so its estimate may be unstable.", as.integer(k))) }
  eb <- Filter(function(e) !grepl("intercept", e$estimand %||% ""), est$egger_boot %||% list())
  if (length(eb)) { z <- eb[[1]]; a <- 1 - num(z$ci_level %||% .95); zero <- num(z$ci_lower) <= 0 && num(z$ci_upper) >= 0
    if (is.finite(num(z$p)) && !is.na(zero) && (num(z$p) < a) == zero) add("egger_boot", z$method_name %||% "MR-Egger (bootstrap)", "its P value and its interval point to different conclusions. The interval comes from the bootstrap standard error, the P value from the share of bootstrap samples beyond 0; near the limit the two can differ, so call the result borderline.") }
  # Round 140 (A-605): these packages do not keep the residual standard error at 1 or above, so with very little scatter the interval becomes narrower than a fixed-effect one
  nk <- list(); for (m in intersect(c("presso", "radial", "radegger"), names(est))) { z <- est[[m]][[1]]; if (isTRUE(num(z$se) <= 1e-10 * abs(num(z$estimate)))) next
    k <- if (identical(m, "presso")) { if (is.null(v)) NA_real_ else { w <- v[!as.character(v$variant_id) %in% strsplit(dn(m, "presso_outliers")$note %||% "", ";", fixed = TRUE)[[1]], , drop = FALSE]; if (!is.null(w$mr_keep)) w <- w[w$mr_keep %in% c(TRUE, "TRUE"), , drop = FALSE]
      if (nrow(w) != num(z$n_ivs_used)) NA_real_ else num(z$se) * sqrt(sum((suppressWarnings(as.numeric(w$beta_x)) / suppressWarnings(as.numeric(w$se_y)))^2)) } } else { q <- dn(m, "radial_q"); sqrt(num(q$value) / num(q$df)) }
    if (isTRUE(k < 0.8)) nk[[length(nk) + 1L]] <- list(m = m, nm = z$method_name %||% m, k = if (k < 0.01) "less than 1%" else sprintf("%.0f%%", 100 * k)) }
  if (length(nk)) { n <- length(nk); g <- function(x) { x <- vapply(nk, `[[`, "", x); if (n == 1L) x else paste0(paste(x[-n], collapse = ", "), " and ", x[n]) }; one <- length(unique(vapply(nk, `[[`, "", "k"))) == 1L
    add(nk[[1]]$m, g("nm"), sprintf("the variants agree more closely than their standard errors lead one to expect, and the R package%s then %s the interval narrower than that of a fixed-effect analysis; here the standard error is %s of the fixed-effect one%s. Do not take such an interval or its P value as a sign of higher precision.",
      if (n == 1L) "" else "s", if (n == 1L) "makes" else "make", if (one) nk[[1]]$k else g("k"), if (one) "" else ", in this order")) }
  e <- dn("maxlik", "ml_maximum"); if (!is.null(e) && grepl("did not converge", e$note %||% "")) add("maxlik", est$maxlik[[1]]$method_name %||% "Maximum likelihood", paste0(e$note, "."))   # Round 134 (A-162)
  for (m in intersect(c("robust_ivw", "egger_rob"), names(est))) { e <- dn(m, "robust_convergence"); if (!is.null(e) && !identical(e$note, "the robust regression converged")) add(m, est[[m]][[1]]$method_name %||% m, paste0(e$note, if (grepl("did not converge", e$note, fixed = TRUE)) ". It should not be used as evidence." else ".")) }   # Round 134 (A-418)
  e <- dn("grip", "grip_adjustment"); if (!is.null(e)) add("grip", est$grip[[1]]$method_name %||% "MR-GRIP", paste0(e$note, ". Do not use this estimate; use the version without the adjustment, or stronger instruments."))   # Round 134 (A-419)
  e <- dn("bwmr", "bwmr_starts"); if (isTRUE(abs(num(e$value)) >= 0.1)) add("bwmr", est$bwmr[[1]]$method_name %||% "BWMR", paste0(e$note, "."))   # Round 134 (A-165)
  e <- dn("mvcml", "mv_cml_starts_gap"); if (grepl("wrong one", e$note %||% "", fixed = TRUE)) add("mvcml", est$mvcml[[1]]$method_name %||% "MVMR-cML", paste0(e$note, "."))   # Round 134 (A-192)
  e <- dn("egger_simex", "simex_mc_error"); s <- num(est$egger_simex[[1]]$se); if (isTRUE(num(e$value) > 0.05 * s)) add("egger_simex", est$egger_simex[[1]]$method_name %||% "MR-Egger (SIMEX)", sprintf("the estimate depends on random simulations; with the number used here it would change by about %s (one standard error) if the simulations were repeated with other random numbers. More simulations per step make it steadier.", format(signif(num(e$value), 2), scientific = FALSE)))   # Round 136 (A-563)
  e <- dn("pivw", "pivw_ranges"); if (!is.null(e)) add("pivw", est$pivw[[1]]$method_name %||% "Penalised IVW", paste0(e$note, "."))   # Round 134 (A-203)
  rw <- dn("raps", "raps_warning"); rw <- if (is.null(rw)) "" else paste0("its package warned: ", rw$note, if (grepl("abnormaly large", rw$note, fixed = TRUE)) " The estimate can then be far from the other methods; look for an outlying variant." else "")
  e <- dn("raps", "raps_function"); if (!is.null(e) || nzchar(rw)) add("raps", est$raps[[1]]$method_name %||% "MR-RAPS", paste0(if (!is.null(e)) paste0(e$note, "."), if (!is.null(e) && nzchar(rw)) " Also, ", rw))   # Round 134 (A-193), Round 136 (A-501): both are told
  e <- dn("presso", "presso_raw_estimate"); if (grepl("every variant was called|too few variants are left", e$note %||% "")) add("presso", est$presso[[1]]$method_name %||% "MR-PRESSO", paste0(e$note, ". Such strong heterogeneity cannot be solved by leaving out variants; do not use this estimate as one that is robust to outliers."))   # Round 134 (A-196)
  e <- dn("mvcml", "mv_cml_edge"); if (isTRUE(num(e$value) > 0)) add("mvcml", est$mvcml[[1]]$method_name %||% "MVMR-cML", paste0(e$note, "."))
  e <- dn("conmix", "conmix_ci_ranges"); if (isTRUE(num(e$value) > 1)) { z <- e$note %||% ""; rg <- gregexpr("-?[0-9]+[.][0-9]+", z); regmatches(z, rg) <- lapply(regmatches(z, rg), function(x) formatC(as.numeric(x), format = "f", digits = 3)); add("conmix", est$conmix[[1]]$method_name %||% "Contamination mixture", sprintf("its confidence interval is not one range but %d separate ranges (%s, on the scale of beta). The limits given with the estimate are the outer ends of these ranges; the values between the ranges are not compatible with this method. This happens when groups of variants support different effects.", as.integer(num(e$value)), z)) }   # Round 136 (A-521)
  g1 <- num(dn("cml", "cml_gof1")$p); g2 <- num(dn("cml", "cml_gof2")$p); if (isTRUE(min(g1, g2, na.rm = FALSE) < 0.05) && length(est$cml)) add("cml", est$cml[[1]]$method_name %||% "MR-cML", sprintf("its goodness-of-fit tests reject its model (P = %s and P = %s), so its estimate and interval should not be used as support on their own.", format(signif(g1, 2)), format(signif(g2, 2))))   # Round 136 (A-523)
  e <- dn("conmix", "conmix_ci_edge"); if (isTRUE(num(e$value) > 0)) add("conmix", est$conmix[[1]]$method_name %||% "Contamination mixture", paste0(e$note, "."))
  mg <- dn("mrmix", "mrmix_grid_step"); if (!is.null(mg) && grepl("may lie beyond|only precise", mg$note %||% "")) add("mrmix", est$mrmix[[1]]$method_name %||% "MRMix", mg$note)
  for (m in intersect(names(MODE_PHI), names(est))) { ce <- est[[m]][[1]]; ms <- if (is.null(v)) NA_real_ else mode_step(num(st[[MODE_PHI[[m]]]] %||% 1))
    if (isTRUE(ms > num(ce$se) / 2)) add(m, ce$method_name %||% m, sprintf("the package takes the highest of 512 points spread over all ratio estimates; here one step is %s, which is large next to its standard error (%s), because one or more ratio estimates lie far from the others. The estimate is only precise to that step.", signif(ms, 2), signif(num(ce$se), 2))) }
  pb <- dn("presso", "presso_borderline"); if (!is.null(pb)) add("presso", est$presso[[1]]$method_name %||% "MR-PRESSO", pb$note)   # Round 134 (A-175)
  pp <- dn("presso", "presso_precision"); if (!is.null(pp)) add("presso", est$presso[[1]]$method_name %||% "MR-PRESSO", if (isTRUE(num(dn("presso", "presso_outliers")$value) > 0)) paste0(sub("[.]$", "", pp$note), ". MR-PRESSO still flags every variant that lies further out than all simulated datasets, so its outliers and its corrected estimate are uncertain here.") else pp$note)   # Round 136 (A-536)
  out
}
.method_notes_txt <- function(pay) { n <- pay$method_notes %||% list(); if (!length(n)) "" else paste0(" ", paste(vapply(n, function(x) sprintf("%s: %s", x$method_name, sub("([^.])$", "\\1.", x$text)), ""), collapse = " ")) }
#' Round 113: why a method stopped, in plain words, and what the analyst can do about it. msg: the error message of its script;
#' n: the number of variants it was given. Used by the Run log, the pair's results, Results and the sensitivity analyses.
method_failure_text <- function(method, msg = "", n = NA_integer_) {
  msg <- trimws(paste(msg %||% "", collapse = " ")); has <- function(x) grepl(x, msg, fixed = TRUE)
  nn <- if (length(n) == 1L && is.finite(n)) sprintf("; this pair has %d", as.integer(n)) else ""
  more <- "get more instruments (a less strict P-value threshold when you download or import the exposure)"
  if (has("sample size must be greater than 7")) return(list(reason = paste0("it needs 8 or more variants", nn), remedy = paste0("To run it, ", more, ", or lower the minimum F if you set one on the Methods screen. The other methods are not affected.")))
  k <- regmatches(msg, regexec("Too few variants remain after the F filter \\(([0-9]+) needed\\)", msg))[[1]]
  if (length(k) == 2L) return(list(reason = paste0("it needs ", k[2], " or more variants", nn), remedy = paste0("If you set a minimum F on the Methods screen, lower it; otherwise ", more, ".")))
  if (identical(method, "lasso") && has("(non-NA) cases")) return(list(reason = "its R function (MendelianRandomization::mr_lasso) stopped because, for one of the penalty values it tries, no variant was left to fit, which happens with few variants or when most of them disagree",
    remedy = paste0("With more instruments it usually runs, so ", more, ", or lower the minimum F if you set one on the Methods screen. The other robust methods are not affected.")))
  if (identical(method, "mvlasso") && has("(non-NA) cases")) return(list(reason = "its R function (MendelianRandomization::mr_mvlasso) stopped because, for one of the penalty values it tries, no variant was left to fit",
    remedy = "This depends on the data and is rare; a different set of instruments or exposures may avoid it. The other multivariable methods are not affected."))   # Round 127 (A-005)
  k <- regmatches(msg, regexec("At least ([0-9]+) SNPs are required", msg))[[1]]   # Round 131 (A-031): the package names its own option (nsnps_thresh) here
  if (identical(method, "gsmr") && length(k) == 2L) return(list(reason = paste0("fewer than ", k[2], " variants were left after its own filters (instrument P threshold, LD r2 threshold and HEIDI-outlier test)", nn, " before them"),
    remedy = "To run it, lower its minimum number of variants or make those filters less strict (settings of GSMR on the Methods screen), or get more instruments. The other methods are not affected."))
  # Round 136 (A-447): these three showed only the words of their packages
  if (identical(method, "gsmr") && has("top SNP for the HEIDI-outlier analysis is missing")) return(list(reason = paste0("its HEIDI-outlier test found no variant to start from (none lies in the middle fifth of the ratio estimates), which happens with few variants", nn),
    remedy = "To run it, switch its HEIDI-outlier test off (settings of GSMR on the Methods screen; outliers are then not removed), or get more instruments. The other methods are not affected."))
  if (identical(method, "ppmr") && has("chol()")) return(list(reason = "the effects, their standard errors, the sample size and the LD between the variants do not fit together, usually because the variants together would explain more than all of the variance of the exposure",
    remedy = "Check the sample size of the exposure, the unit of its effects and the LD panel. The other methods are not affected."))
  if (identical(method, "egger_rob") && (has("'dimnames'") || has("subscript out of bounds"))) return(list(reason = paste0("its robust regression found that most of the variants lie almost exactly on one line, so no spread was left for the standard error; with 3 or 4 variants this happens easily", nn),
    remedy = paste0("To run it, ", more, ", or choose its variant with penalised weights only. The other methods are not affected.")))
  if (identical(method, "mvcml") && grepl("BIC_theta|Mat::init", msg)) return(list(reason = paste0("its fit did not converge for any number of invalid variants, so its package had nothing to return (", msg, ")"),
    remedy = "This happens when the variants differ extremely from each other, or when two exposures have nearly the same variant effects. Check the data for outliers and the conditional F statistics; the other methods are not affected."))
  if (identical(method, "pivw") && has("missing value where TRUE/FALSE needed")) return(list(reason = paste0("its interval could not be computed: with so few or so weak instruments its formula has no solution in some of the resampled data sets", nn),
    remedy = paste0("Its setting for the interval has a Wald version that often still runs. Otherwise ", more, ". The other methods are not affected.")))   # Round 134 (A-425)
  if (grepl("there is no package called|is not installed", msg)) return(list(reason = paste0("an R package it needs is missing (", msg, ")"), remedy = "Install MR Studio again; the installer brings every package it needs."))
  list(reason = paste0("it stopped with an error: ", if (nzchar(msg)) sub("[[:space:].]+$", "", msg) else "no message was written"), remedy = "The other methods are not affected. The full message is in 03_console/run_all_console.txt of the pair folder.")
}
#' Round 131 (A-038): what in the data of a pair makes methods stop with a technical message; read from the data themselves, "" when nothing stands out.
.degenerate_reason <- function(d) {
  if (is.null(d) || !nrow(d)) return(""); if ("mr_keep" %in% names(d)) d <- d[as.logical(d$mr_keep) %in% TRUE, , drop = FALSE]
  bx <- grep("^beta_x(_[0-9]+)?$", names(d), value = TRUE); if (!length(bx) || !"beta_y" %in% names(d) || nrow(d) < 2L) return("")
  if (all(d$beta_y == 0, na.rm = TRUE)) return("every variant has an outcome effect of exactly 0")
  if (length(bx) > 1L) { X <- as.matrix(d[bx]); X <- X[stats::complete.cases(X), , drop = FALSE]
    if (nrow(X) && any(colSums(X != 0) == 0)) return("one of the exposures has an effect of exactly 0 for every variant")
    if (nrow(X) > length(bx) && qr(scale(X, center = FALSE), tol = 1e-6)$rank < length(bx)) return("two or more of the exposures have the same (or proportional) variant effects, so their direct effects cannot be told apart")
    return("") }
  r <- d$beta_y / d$beta_x; r <- r[is.finite(r)]; if (length(r) > 1L && diff(range(r)) <= 1e-8 * max(abs(r))) return("all variants give the same ratio estimate, so there is no spread for it to work with")
  if (length(r) > 1L && diff(range(r)) <= .002 * max(abs(r))) return("all variants give almost the same ratio estimate (they differ by less than 0.2%), so there is no spread for it to work with. Real data do not behave so; check the data")   # Round 134 (A-426)
  # Round 134 (A-065): these two showed only the package's words, such as "subscript out of bounds"
  x <- abs(d$beta_x[is.finite(d$beta_x)]); if (length(x) > 2L && diff(range(x)) <= 1e-8 * max(x)) return("every variant has the same exposure effect, so a slope cannot be told apart from an intercept")
  ok <- is.finite(d$beta_x) & is.finite(d$beta_y) & is.finite(d$se_y) & d$se_y > 0; h <- if (sum(ok) > 2L) { w <- 1 / d$se_y[ok]^2; b <- sum(w * d$beta_x[ok] * d$beta_y[ok]) / sum(w * d$beta_x[ok]^2); sum(w * (d$beta_y[ok] - b * d$beta_x[ok])^2) / (sum(ok) - 1) } else NA_real_
  if (is.finite(h) && h > 100) return(sprintf("the variants differ extremely from each other (Cochran's Q is %s times its value under no heterogeneity); check the data for outliers and the standard errors for a wrong scale", format(signif(h, 2), big.mark = ",", scientific = FALSE)))
  f <- mean((d$beta_x / d$se_x)^2, na.rm = TRUE); if (is.finite(f) && f < 3) return(sprintf("the instruments are too weak for it (mean F statistic %.1f)", f))
  ""
}
.pair_console <- function(pd) { cf <- file.path(pd, "03_console", "run_all_console.txt"); if (file.exists(cf)) readLines(cf, warn = FALSE) else character() }
#' The error message, variant count, reason and remedy of method m in pair folder pd (con: the console lines, read when NULL).
.fail_info <- function(pd, m, con = NULL) {
  if (is.null(con)) con <- .pair_console(pd)
  own <- grep(paste0("FAILED [0-9]+_", m, "\\.R: "), con, value = TRUE)
  msg <- if (length(own)) trimws(sub(paste0("^.*FAILED [0-9]+_", m, "\\.R: "), "", own[1])) else ""
  fm <- file.path(pd, "03_console", "failed_messages.txt")   # Round 113: written by the run script at once, so the live log can give the reason
  if (!nzchar(msg) && file.exists(fm)) { l <- grep(paste0("^[0-9]+_", m, "\\.R\t"), readLines(fm, warn = FALSE), value = TRUE); if (length(l)) msg <- trimws(sub("^[^\t]*\t", "", l[1])) }
  n <- tryCatch({ d <- read_analysis_data(pd, m); if (is.null(d)) NA_integer_ else if ("mr_keep" %in% names(d)) nrow(.used_data(d, pair_settings(dirname(dirname(pd)), basename(pd))$min_f)) else nrow(d) }, error = function(e) NA_integer_)   # Round 119 (I-397): the workbook sheet, or the CSV of an older pair
  ft <- method_failure_text(m, msg, n)
  # Round 143 (A-612): equal exposure effects also end in "subscript out of bounds"; the reason of variants on one line was given for them
  flat <- "every variant has the same exposure effect"; if (identical(m, "egger_rob") && grepl("on one line", ft$reason, fixed = TRUE)) { w <- tryCatch(.degenerate_reason(read_analysis_data(pd, m)), error = function(e) "")
    if (startsWith(w, flat)) ft <- list(reason = w, remedy = "No setting changes this; methods without an intercept, such as IVW, are not affected.") }
  if (startsWith(ft$reason, "it stopped with an error")) { w <- tryCatch(.degenerate_reason(read_analysis_data(pd, m)), error = function(e) ""); if (nzchar(w)) ft$reason <- paste0(w, " (", ft$reason, ")") }   # Round 131 (A-038)
  c(list(msg = msg), ft)
}
#' Round 112: the methods of a pair whose script stopped with an error, with the error message. Read from the pair folder, so they are
#' still named after the study is opened again or the saved results are reused (until now only the Run log named them).
.pair_failed <- function(study, pair_folder) {
  pd <- file.path(study, "03_pairs", pair_folder); ff <- file.path(pd, "03_console", "failed_scripts.txt")
  if (!file.exists(ff)) return(list())
  sc <- trimws(readLines(ff, warn = FALSE)); sc <- sc[nzchar(sc)]
  cf <- file.path(pd, "03_console", "run_all_console.txt"); con <- if (file.exists(cf)) readLines(cf, warn = FALSE) else character()
  lapply(sc, function(s) {
    m <- sub("^[0-9]+_", "", sub("\\.R$", "", s))
    c(list(method = m, method_name = tryCatch(method_label(study, pair_folder, m), error = function(e) m)), .fail_info(pd, m, con))
  })
}
#' One sentence per failed method: "GRAPPLE did not finish: <reason>. <remedy>"
.failed_text <- function(fl) paste(vapply(fl, function(f) sprintf("%s did not finish: %s. %s", f$method_name %||% f$method, f$reason, f$remedy), ""), collapse = " ")
#' Round 113: how long each method of a pair took on this computer, measured from the times its result files were written (the
#' scripts run one after another, so a method's time is the gap after the previous one; the first counts from the run script; a
#' method after one that failed has none). Measured once, right after the run, and kept in 03_console/method_times.csv, so the
#' results do not change when a file is touched later. k: the variants used. The screen learns this computer's speed from these.
.pair_timing_save <- function(pd, study = NULL) {
  sc <- setdiff(sort(list.files(file.path(pd, "02_scripts"), pattern = "^[0-9]+_.*\\.R$")), "00_run_all.R"); if (!length(sc)) return(invisible(NULL))
  ids <- sub("^[0-9]+_(.*)\\.R$", "\\1", sc); t0 <- as.numeric(file.info(file.path(pd, "02_scripts", "00_run_all.R"))$mtime)
  ft <- as.numeric(file.info(file.path(pd, "04_tables", paste0(ids, "_estimates.csv")))$mtime); secs <- ft - c(t0, ft[-length(ft)])
  secs[!is.finite(secs) | secs < 0 | secs > 86400] <- NA_real_
  k <- tryCatch({ d <- read_analysis_data(pd); if (is.null(d)) NA_integer_ else if ("mr_keep" %in% names(d)) nrow(.used_data(d, pair_settings(dirname(dirname(pd)), basename(pd))$min_f)) else nrow(d) }, error = function(e) NA_integer_)   # Round 119 (I-397)
  dir.create(file.path(pd, "03_console"), showWarnings = FALSE)
  utils::write.csv(data.frame(method = ids, secs = round(secs, 2), k = k), file.path(pd, "03_console", "method_times.csv"), row.names = FALSE)
  if (!is.null(study)) manifest_register(study, file.path("03_pairs", basename(pd), "03_console", "method_times.csv"), role = "method_times")
  invisible(NULL)
}
.pair_timing <- function(pd) {
  f <- file.path(pd, "03_console", "method_times.csv"); if (!file.exists(f)) return(NULL)
  d <- utils::read.csv(f, stringsAsFactors = FALSE); d <- d[is.finite(d$secs), , drop = FALSE]; if (!nrow(d)) return(NULL)
  list(k = suppressWarnings(as.integer(d$k[1])), secs = as.list(stats::setNames(as.numeric(d$secs), d$method)))
}
#' Round 134 (A-084): the kept variants that the minimum-F setting left out of the analysis (the rule of the scripts).
.low_f <- function(v, min_f) { mf <- suppressWarnings(as.numeric(min_f %||% 0))[1]
  if (is.null(v) || !nrow(v) || !all(c("beta_x", "se_x") %in% names(v)) || !is.finite(mf) || mf <= 0) return(rep(FALSE, if (is.null(v)) 0L else nrow(v)))
  f <- (suppressWarnings(as.numeric(v$beta_x)) / suppressWarnings(as.numeric(v$se_x)))^2; (v$mr_keep %in% c(TRUE, "TRUE")) & is.finite(f) & f < mf }
#' Round 134 (A-120): the variants of harmonised data that an analysis with this minimum F uses.
.used_data <- function(d, min_f = 0) d[(d$mr_keep %in% c(TRUE, "TRUE")) & !.low_f(d, min_f), , drop = FALSE]
#' Round 134 (A-163): methods whose saved numbers can be wrong because of a fault of MR Studio that was corrected later. The script of the
#' method names the version that made the result. `pop`: only wrong when the data are not European. `when`: only wrong when the script says so.
#' Round 134 (A-182): the faults corrected in Rounds 128 to 131 were missing here, so their old numbers stood beside new ones without a word.
.rob_open <- function(m) function(l, pd) any(grepl("converge", .console_warnings(.pair_console(pd))[[m]], fixed = TRUE))   # Round 134 (A-427): the saved run had the warning of the package
.flat_bx <- function(l, pd) { m <- sub("^# Method +: .*\\[([a-z_]+) .*$", "\\1", grep("^# Method +:", l, value = TRUE)[1]); d <- tryCatch(read_analysis_data(pd, m), error = function(e) NULL); x <- suppressWarnings(abs(as.numeric(d$beta_x[d$mr_keep %in% c(TRUE, "TRUE")]))); length(x) > 2L && all(is.finite(x)) && diff(range(x)) <= 1e-8 * max(x) }   # Round 136 (A-562)
.odd_unit <- function(rule) function(l, pd) { m <- sub("^# Method +: .*\\[([a-z_]+) .*$", "\\1", grep("^# Method +:", l, value = TRUE)[1]); d <- tryCatch(read_analysis_data(pd, m), error = function(e) NULL); if (is.null(d)) return(FALSE)   # Round 137 (A-579)
  d <- d[d$mr_keep %in% c(TRUE, "TRUE"), , drop = FALSE]; n <- function(k) suppressWarnings(as.numeric(d[[k]])); s <- vapply(grep("^se_(x|y)", names(d), value = TRUE), function(k) stats::median(n(k), na.rm = TRUE), 0)
  if (is.numeric(rule)) return(any(is.finite(s) & s < rule)); q <- stats::median((n("se_y") / n("beta_x"))^2, na.rm = TRUE); isTRUE(q < 1e-4) || isTRUE(min(s, na.rm = TRUE) < 1e-6) }
.small_ratio <- function(f, lim) function(l, pd) { m <- sub("^# Method +: .*\\[([a-z_]+) .*$", "\\1", grep("^# Method +:", l, value = TRUE)[1]); d <- tryCatch(read_analysis_data(pd, m), error = function(e) NULL); if (is.null(d)) return(FALSE)   # Round 137 (A-581, A-582)
  d <- d[d$mr_keep %in% c(TRUE, "TRUE"), , drop = FALSE]; isTRUE(f(suppressWarnings(as.numeric(d$se_y)) / abs(suppressWarnings(as.numeric(d$beta_x)))) < lim) }
# Round 139 (A-603): the saved P is more than 1 % away from the P of its own estimate and standard error
.tail_p <- function(m) function(l, pd) { f <- file.path(pd, "04_tables", paste0(m, "_estimates.csv")); d <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
  q <- 2 * stats::pnorm(-abs(suppressWarnings(as.numeric(d$estimate) / as.numeric(d$se)))); p <- suppressWarnings(as.numeric(d$p)); any(is.finite(q) & q > 1e-300 & is.finite(p) & abs(p - q) > 0.01 * q) }
# Round 140 (A-606): the saved counts of MR-Clust add up to more variants than it was given
.clust_twice <- function(l, pd) { f <- file.path(pd, "04_tables", "mrclust_diagnostics.csv"); d <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL; a <- tryCatch(read_analysis_data(pd, "mrclust"), error = function(e) NULL)
  if (is.null(d) || is.null(a)) return(FALSE); g <- function(n) sum(suppressWarnings(as.numeric(d$value[d$name %in% n])), na.rm = TRUE)
  n <- sum(suppressWarnings(as.numeric(d$df[grepl("^mrclust_cluster_", d$name)])), na.rm = TRUE) + g(c("mrclust_null", "mrclust_junk", "mrclust_unassigned")); n > sum(a$mr_keep %in% c(TRUE, "TRUE")) }
RESULT_FAULTS <- list(
  mrclust = list(before = "1.1.2", when = .small_ratio(stats::median, 0.005), why = "the mean of every cluster was rounded to 3 decimals, which is too coarse for the small effects of this pair, so a mean can be given as 0 although it is not"),
  mrclust = list(before = "1.1.3", when = .clust_twice, why = "variants of the group without an effect that are not clear enough to be assigned were also counted among those not assigned, so these two counts add up to too many variants, as they do here; the clusters and their means are right"),
  clr = list(before = "1.1.5", when = .small_ratio(function(s) 1 / sqrt(sum(1 / s^2)), 2.5e-4), why = "the steps of the search were wide next to the very small effects of this pair, so an interval could be missed and be called empty"),
  egger_simex = list(before = "1.1.2", when = .flat_bx, why = "an estimate was given although every variant has the same exposure effect, so that a slope cannot be told apart from an intercept; such an estimate is only noise"),
  robust_ivw = list(before = "1.2.2", when = .rob_open("robust_ivw"), why = "a robust regression that had not converged after the 500 steps of its R package was used as it was, and that happened here, so the standard error, interval and P value can be far from the right ones"),
  egger_rob = list(before = "1.1.2", when = .rob_open("egger_rob"), why = "a robust regression that had not converged after the 500 steps of its R package was used as it was, and that happened here, so the standard error, interval and P value can be far from the right ones"),
  egger_rob = list(before = "1.1.3", when = .tail_p("egger_rob"), why = "the R package rounds a very small P value off, down to 0, and that happened here; the estimate, standard error and interval are right, the P value is not"),
  grip = list(before = "1.1.3", when = function(l, pd) { f <- file.path(pd, "04_tables", "grip_estimates.csv"); d <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL; any(suppressWarnings(as.numeric(d$se)) < 0, na.rm = TRUE) }, why = "the adjustment for weak instruments could fail and give a negative standard error, as it did here"),
  cml = list(before = "1.1.2", why = "the likelihood was searched from one starting point only, so a wrong maximum could be reported"),
  mvcml = list(before = "1.1.2", why = "the likelihood was searched from one starting point only, so a wrong maximum could be reported"),
  bwmr = list(before = "1.1.2", why = "only one starting point was used, so a second-best solution could be reported when many variants are invalid"),
  maxlik = list(before = "1.1.2", why = "the optimiser could stop before the maximum of the likelihood, above all with many or weak variants"),
  gsmr = list(before = "1.1.3", pop = TRUE, why = "the LD between the variants was taken from the European panel, although the data are not known to be European"),
  ppmr = list(before = "1.1.3", pop = TRUE, why = "the LD between the variants was taken from the European panel, although the data are not known to be European"),
  raps = list(before = "1.1.4", when = function(l, pd) { f <- file.path(pd, "04_tables", "raps_diagnostics.csv"); d <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
    any(grepl("^raps_dispersion <- \"balanced\"", l)) && isTRUE(suppressWarnings(as.numeric(d$value[d$name %in% "raps_overdispersion"][1])) == 0) }, why = "the R package can miss the overdispersion and go on with a variance of 0, as it did here, so the interval can be too narrow and the P value too small"),
  raps = list(before = "1.1.5", when = function(l, pd) any(grepl("^loss <- \"tukey\"", l)), why = "with the Tukey loss the R package can return a wrong solution of its equations, far from the right one"),
  raps = list(before = "1.2.0", why = "a result that does not solve the equations of the method could be reported without a word, above all with the Tukey loss, a large overdispersion or an outcome in very small or large units (the interval could be far too wide or too narrow), and the function of the package was not named"),
  gsmr = list(before = "1.1.4", when = .odd_unit("gsmr"), why = "a fixed small number that the R package adds to every variance was not small for these data, whose effects are in a very small unit, so the standard error and P value can be too large and the estimate can differ"),
  mvgmm = list(before = "1.1.3", why = "the R package could stop before the best solution, so the estimate could be off, by a standard error or more when the instruments are weak, and the conditional F could be wrong"),   # Round 139 (A-590)
  mode = list(before = "1.1.2", when = .odd_unit(1e-7), why = "the smallest smoothing width of the R package was too wide for the very small unit of these effects, so the estimate can be far from the right one"),
  smode = list(before = "1.1.2", when = .odd_unit(1e-7), why = "the smallest smoothing width of the R package was too wide for the very small unit of these effects, so the estimate can be far from the right one"),
  smode_nome = list(before = "1.1.2", when = .odd_unit(1e-7), why = "the smallest smoothing width of the R package was too wide for the very small unit of these effects, so the estimate can be far from the right one"),
  wmode_nome = list(before = "1.1.2", when = .odd_unit(1e-7), why = "the smallest smoothing width of the R package was too wide for the very small unit of these effects, so the estimate can be far from the right one"),
  cml = list(before = "1.1.3", when = .odd_unit(1e-7), why = "the R package could stop before the best solution when the effects of a trait are in a very small unit, as they are here"),
  gsmr = list(before = "1.1.2", when = function(l, ...) any(grepl("^gsmr_std <- \"yes\"", l)), why = "GSMR with standardised exposure effects gave the effect per SD of the exposure, described as the effect per unit"),
  egger_boot = list(before = "1.1.3", why = "the bootstrapped MR-Egger did not weight the variants correctly when the standard errors of the outcome differ, so with directional pleiotropy its estimate, interval and P value could be wrong; before version 1.1.2 its P values were also one-sided"),
  egger_boot = list(before = "1.1.4", when = .flat_bx, why = "an estimate was given although every variant has the same exposure effect, so that a slope cannot be told apart from an intercept; such an estimate is only noise"),
  rucker = list(before = "1.1.2", when = function(l, ...) any(grepl("^ci_level <- ", l)) && !any(grepl("^ci_level <- 0\\.95$", l)), why = "the interval of the Rucker model selection was always the 95% interval, whatever confidence level was chosen"),
  conmix = list(before = "1.1.3", why = "the P value of the contamination mixture was far too small when the valid variants scatter more than their standard errors explain, and a narrow interval was slightly too short"),
  hetpen = list(before = "1.1.4", why = "the interval could be cut at the end of the range that was searched"),
  clr = list(before = "1.1.2", why = "the ends of the range that was searched could be given as the limits of the interval, although no limit was found (weak instruments)"),
  clr = list(before = "1.1.3", why = "each limit of the three intervals could be up to one search step too narrow, and a second range accepted by the K test could be missing"),
  ivw_steiger = list(before = "1.1.2", when = function(l, pd) { f <- Sys.glob(file.path(pd, "02_scripts", "[0-9]*_ivw_mre.R")); length(f) > 0L && any(grepl("^ivw_model <- \"(mre|fixed)\"", readLines(f[1], n = 200L, warn = FALSE))) }, why = "IVW after Steiger filtering always used multiplicative random effects with the fixed-effect floor, whatever IVW model was chosen for the main analysis"),
  presso = list(before = "1.1.3", when = function(l, pd) { f <- file.path(pd, "04_tables", "presso_diagnostics.csv"); d <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL; g <- function(n, k) suppressWarnings(as.numeric(d[[k]][d$name %in% n][1])); isTRUE(g("presso_outliers", "value") == 0) && isTRUE(g("presso_global_test", "p") < 0.05) }, why = "MR-PRESSO could say that no outlier was found although it had called every variant an outlier"),
  pivw = list(before = "1.1.2", when = function(l, pd) { f <- file.path(pd, "04_tables", "pivw_diagnostics.csv"); d <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL; any(grepl("^piv_ci <- \"fieller\"", l)) && isTRUE(suppressWarnings(as.numeric(d$value[d$name %in% "pivw_condition"][1])) < 10) }, why = "a Fieller interval of two separate ranges was given as one interval without saying so (this pair has weak instruments, where that can happen)"),
  grip = list(before = "1.1.2", why = "the interval came from the normal distribution and was too narrow with few variants, while the P value came from the t distribution"))
.script_version <- function(lines, m) { v <- regmatches(lines, regexec(sprintf("^# Method +: .*\\[%s ([0-9.]+)\\]", m), lines)); v <- v[lengths(v) == 2L]; if (length(v)) v[[1]][2] else NA_character_ }
.script_pop <- function(lines, root = studies_root()) { g <- unlist(regmatches(lines, gregexpr("(EXPOSURE_ID|OUTCOME_ID) <- \"[^\"]*\"", lines))); id <- sub("\"$", "", sub("^[A-Z_]+ <- \"", "", g))
  id <- unique(id); if (length(id) && all(startsWith(id, "demo:"))) return("EUR")
  r <- Filter(Negate(is.null), lapply(id, function(i) if (startsWith(i, "lib:")) tryCatch(library_recipe(sub("^lib:", "", i), root), error = function(e) NULL))); if (length(r)) as.character(.ld_pop_pair(r)) else NA_character_ }
#' Round 134 (A-171): results that used a proxy with a low r2 in the panel of the dataset's own ancestry (OpenGWAS uses European LD); NULL when there are none.
.outdated_proxies <- function(pd, v, root = studies_root(), r2 = proxy_r2_here) {
  ids <- names(tryCatch(jsonlite::fromJSON(file.path(pd, "01_data", "dataset_scale.json"), simplifyVector = FALSE), error = function(e) NULL))
  if (!length(ids)) { f <- Sys.glob(file.path(pd, "02_scripts", "[0-9]*_*.R")); if (!length(f)) return(NULL); l <- readLines(f[1], n = 200L, warn = FALSE)
    ids <- sub("\"$", "", sub("^[A-Z_]+ <- \"", "", unlist(regmatches(l, gregexpr("(EXPOSURE_ID|OUTCOME_ID) <- \"[^\"]*\"", l))))) }
  ids <- sub("^lib:", "", unique(ids[startsWith(ids, "lib:")])); if (!length(ids) || is.null(v) || !nrow(v)) return(NULL)
  used <- v$variant_id[v$mr_keep %in% c(TRUE, "TRUE")]; own <- function(n) { p <- ld_pop_for(tryCatch(library_recipe(n, root)$facts$ancestry, error = function(e) NA)); length(p) == 1L && !is.na(p) && p != "EUR" }
  nat <- ids[vapply(ids, own, TRUE)]; if (!length(nat)) return(NULL); b <- character()
  if (length(ids) > 2L) {   # a multivariable set keeps no record of its proxies: one built before the check, and no later one before this run
    t <- file.mtime(file.path(pd, "02_scripts")); s <- lapply(list.dirs(library_dir(root), recursive = FALSE, full.names = FALSE), function(n) { r <- tryCatch(library_recipe(n, root), error = function(e) NULL); if (identical(r$source$type, "opengwas_mv") && all(unlist(r$source$exposure_names) %in% ids) && prx_used(r)) list(new = !is.null(r$source$proxy_ld), at = as.POSIXct(r$saved_at %||% NA)) })
    s <- Filter(Negate(is.null), s); if (!length(s) || any(vapply(s, function(x) x$new && isTRUE(x$at <= t), TRUE))) return(NULL)
    return(sprintf("the instruments found through a proxy were not checked in the 1000 Genomes panel of the ancestry of %s, and OpenGWAS finds proxies with European LD only", paste(nat, collapse = ", "))) }
  for (n in nat) { d <- tryCatch(library_dataset(n, root), error = function(e) NULL); px <- as.character(d$data$proxy_snp); if (!length(px)) next
    dd <- d$data; dd$key <- as.character(if (is.null(dd$snp)) dd$key else dd$snp); i <- which(!is.na(px) & nzchar(px) & dd$key %in% used)
    L <- .proxy_ld(dd, px, i, d$recipe$facts$ancestry, suppressWarnings(as.numeric(d$recipe$source$params$rsq %||% 0.8)), r2)$ld
    if (isTRUE(L$checked) && L$n > 0L) b <- c(b, sprintf("%s through %s (r2 %s, %s panel)", unlist(L$ids), unlist(L$proxies), unlist(L$r2), L$pop)) }
  if (length(b)) sprintf("%d instrument%s found through a proxy chosen with European LD, although the dataset is not European: %s", length(b), if (length(b) == 1L) " was" else "s were", paste(b, collapse = "; ")) else NULL
}
outdated_results <- function(pd, ran, root = studies_root(), v = NULL) {
  n <- list(); px <- tryCatch(.outdated_proxies(pd, v, root), error = function(e) NULL)   # Round 134 (A-171)
  if (!is.null(px) && length(ran)) n[[1L]] <- list(method = "all", method_name = "All methods", text = sprintf("OUTDATED. These results were saved before MR Studio had checked the proxies in the panel of the ancestry of the data: %s. Run the pair again and do not use these numbers before.", px))
  for (i in which(names(RESULT_FAULTS) %in% ran)) { m <- names(RESULT_FAULTS)[i]; if (m %in% vapply(n, `[[`, "", "method")) next; f <- Sys.glob(file.path(pd, "02_scripts", paste0("[0-9]*_", m, ".R"))); if (!length(f)) next
    x <- RESULT_FAULTS[[i]]; l <- readLines(f[1], n = 200L, warn = FALSE); v <- .script_version(l, m); if (is.na(v) || utils::compareVersion(v, x$before) >= 0) next
    if (isTRUE(x$pop) && identical(.script_pop(l, root), "EUR")) next
    if (is.function(x$when) && !isTRUE(x$when(l, pd))) next
    n[[length(n) + 1L]] <- list(method = m, method_name = METHOD_NAMES[[m]] %||% m, text = sprintf("OUTDATED. This result was saved by an earlier version of MR Studio in which %s. Run the pair again and do not use this number before.", x$why)) }
  if (!length(n)) return(NULL)
  list(methods = as.list(vapply(n, function(z) z$method_name, "")), notes = n)
}
.pair_payload_build <- function(study, pair_folder) {
  pd <- file.path(study, "03_pairs", pair_folder)
  rd <- function(f) if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
  est <- list(); dg <- list()
  for (m in names(METHOD_NAMES)) {
    e <- rd(file.path(pd, "04_tables", paste0(m, "_estimates.csv")))
    if (!is.null(e)) est[[m]] <- lapply(seq_len(nrow(e)), function(i) c(list(method = m, method_name = method_label(study, pair_folder, m)), as.list(e[i, , drop = FALSE])))
    g <- rd(file.path(pd, "04_tables", paste0(m, "_diagnostics.csv")))
    if (!is.null(g)) dg[[m]] <- lapply(seq_len(nrow(g)), function(i) c(list(method = m), as.list(g[i, , drop = FALSE])))
  }
  est <- p_resolution_mark(est, dg)
  v <- tryCatch(read_analysis_data(pd), error = function(e) NULL)   # Round 119 (I-397): the workbook, or the CSV of an older pair
  # Round 134 (A-084): the scripts leave out variants with F below min_f; the payload still marked them as used, so the figures, the report and
  # the checks of a study with a minimum F worked with variants the results do not have (an MR-Egger line with the opposite sign)
  st_ <- pair_settings(study, pair_folder); lowf <- .low_f(v, st_$min_f); if (any(lowf)) v$mr_keep[lowf] <- FALSE
  g_ <- function(k, i) if (k %in% names(v)) { z <- v[[k]][i]; if (length(z) && !is.na(z)) z else NULL } else NULL   # Round 119 (I-127, I-128): alleles, frequencies and P values for the variant tables
  vars <- if (!is.null(v)) lapply(seq_len(nrow(v)), function(i) list(id = v$variant_id[i], bx = v$beta_x[i], by = v$beta_y[i], sx = v$se_x[i], sy = v$se_y[i], keep = isTRUE(as.logical(v$mr_keep[i])),
    ea = g_("ea", i), oa = g_("oa", i), eafx = g_("eaf_x", i), eafy = g_("eaf_y", i), px = g_("p_x", i), py = g_("p_y", i), nx = g_("n_x", i), ny = g_("n_y", i), lowf = if (isTRUE(lowf[i])) TRUE else NULL)) else list()
  out <- list(folder = pair_folder, estimates = unname(unlist(est, recursive = FALSE)), diagnostics = unname(unlist(dg, recursive = FALSE)), variants = vars, settings = st_,
       replay = pair_replay(study, pair_folder))
  out$failed <- .pair_failed(study, pair_folder)   # Round 112
  out$method_notes <- tryCatch(method_notes(est, dg, v, out$settings, .pair_console(pd)), error = function(e) list(list(method = "all", method_name = "All methods", text = sprintf("the remarks on these results could not be made (%s), so a method that needs care may not be named here. Look at the diagnostics of each method before you use its result.", sub("[. ]+$", "", conditionMessage(e))))))   # Round 131 (A-036, A-038)
  out$outdated <- tryCatch(outdated_results(pd, union(names(est), names(dg)), v = v), error = function(e) NULL)   # Round 134 (A-163)
  if (!is.null(out$outdated)) out$method_notes <- c(out$outdated$notes, out$method_notes); if (!is.null(out$outdated)) out$outdated$notes <- NULL
  out$left_out <- tryCatch(.left_out_read(pd), error = function(e) list())   # Round 129 (A-004)
  out$data_check <- tryCatch(pair_data_check(pd, est), error = function(e) NULL)   # Round 118 (I-93)
  # Round 136 (A-481): a saved row without an estimate, interval and P value (MR-cML of an older version without sample sizes) was shown as
  # 0.000, counted as a method that disagrees with IVW, and stopped the package; the method is named in the notes (it ran but gave no estimate)
  out$estimates <- Filter(function(e) any(is.finite(suppressWarnings(as.numeric(unlist(e[c("estimate", "ci_lower", "ci_upper", "p")]))))), out$estimates)
  out$methods_run <- union(names(est), names(dg)); out$earlier <- tryCatch(pair_earlier_methods(study, pair_folder, out$methods_run), error = function(e) NULL)   # Round 118 (I-76)
  out$ds_scale <- pair_scale_read(study, pair_folder)   # Round 119 (I-291, option 3)
  out$timing <- tryCatch(.pair_timing(file.path(study, "03_pairs", pair_folder)), error = function(e) NULL)   # Round 113: for the run time estimate
  if (exists("feasibility_results")) out$advice <- feasibility_results(out)   # rules that need results (R25 to R27)
  out
}

folder_size_bytes <- function(path) {
  f <- list.files(path, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  if (!length(f)) 0 else sum(file.size(f), na.rm = TRUE)
}

#' Self-check for Settings > Run diagnostics. Each item: name, ok, detail.
# Round 119 (full speed check): fast = TRUE (the start of the app) tells whether a package is installed and its version from its
# files, without loading it (loading the six genome-wide packages and TwoSampleMR took 2.3 s before the first screen); the
# Diagnostics button in Settings keeps the full check, which loads each package.
# Round 119 (I-197): TwoSampleMR::format_data warns that eaf is missing; allele frequencies are not used by these methods, so only that
# warning is muffled (with its messages); any other warning still shows.
.no_eaf_warning <- function(expr) withCallingHandlers(suppressMessages(expr), warning = function(w) {
  m <- conditionMessage(w)
  if (grepl("helpful for harmonisation", m, fixed = TRUE) && identical(trimws(sub("^.*helpful for harmonisation", "", m)), "eaf")) invokeRestart("muffleWarning")
})
# Round 119 (I-375, Windows tester 21 Dec): Settings > Run diagnostics stopped the whole engine and the app restarted it. The check loaded
# every method package (GenomicSEM, MRlap, MRAPSS, cause, lhcMR, TwoSampleMR) and drew a Cairo PDF inside the engine, and on Windows a
# compiled library that cannot be loaded ends the process (Mingw-w64 runtime failure), which no tryCatch can catch. Both now run in a
# separate R process; when it stops while loading a package, that package is reported as the cause and the rest are checked in a new one.
.diag_child_check <- function(pkgs, font = FALSE, timeout = 300) {
  res <- list(pk = list(), font = NULL); left <- pkgs; tries <- 0L
  repeat { tries <- tries + 1L
    # Round 119 (I-393): the child writes its TRY/PKG/FONT lines to a file of their own, opened and closed at each line, so a crash cannot lose them
    # and the Windows console streams play no part; its output and errors go to two other files (only for the reason shown)
    scr <- tempfile("mrs-diag-", fileext = ".R"); outf <- tempfile("mrs-diag-", fileext = ".txt"); errf <- tempfile("mrs-diag-", fileext = ".txt"); mf <- tempfile("mrs-diag-", fileext = ".txt")
    on.exit(unlink(c(scr, outf, errf, mf)), add = TRUE)
    txt <- c(sprintf(".libPaths(c(%s))", paste(sprintf("\"%s\"", gsub("\\\\", "/", .libPaths())), collapse = ", ")),
      sprintf("mk <- function(...) cat(..., \"\\n\", file = \"%s\", append = TRUE)", gsub("\\\\", "/", mf)),
      sprintf("pk <- c(%s)", paste(sprintf("\"%s\"", left), collapse = ", ")),
      "for (p in pk) { mk(\"TRY\", p); ok <- tryCatch(suppressWarnings(suppressMessages(requireNamespace(p, quietly = TRUE))), error = function(e) FALSE)",
      "  mk(\"PKG\", p, if (isTRUE(ok)) \"1\" else \"0\") }",
      if (isTRUE(font) && !length(res$font)) c(paste0("diag_font_check <- ", paste(deparse(diag_font_check), collapse = "\n")),
        "mk(\"TRY font\"); fr <- tryCatch(diag_font_check(), error = function(e) list(ok = FALSE, detail = conditionMessage(e)))",
        "mk(\"FONT\", if (isTRUE(fr$ok)) \"1\" else \"0\", gsub(\"[\\r\\n]+\", \" \", fr$detail))"))
    writeLines(txt, scr)
    old <- Sys.getenv("RHOME", unset = NA); Sys.setenv(RHOME = R.home()); on.exit(if (is.na(old)) Sys.unsetenv("RHOME") else Sys.setenv(RHOME = old), add = TRUE)
    st <- suppressWarnings(system2(default_rscript(), c("--vanilla", shQuote(scr)), stdout = outf, stderr = errf, timeout = timeout))
    out <- if (file.exists(mf)) readLines(mf, warn = FALSE) else character()
    oth <- unlist(lapply(c(errf, outf), function(x) if (file.exists(x)) readLines(x, warn = FALSE) else character()))
    for (l in grep("^PKG ", out, value = TRUE)) { w <- strsplit(l, " ", fixed = TRUE)[[1]]; res$pk[[w[2]]] <- list(ok = identical(w[3], "1")) }
    fl <- grep("^FONT ", out, value = TRUE); if (length(fl)) res$font <- list(ok = startsWith(fl[1], "FONT 1"), detail = trimws(sub("^FONT [01] ", "", fl[1])))
    done <- names(res$pk); tr <- sub("^TRY ", "", trimws(grep("^TRY ", out, value = TRUE)))
    last <- if (length(tr)) tr[length(tr)] else NA_character_
    stopped <- !is.na(last) && !(last %in% done) && !(identical(last, "font") && length(res$font))
    if (!stopped) break
    why <- paste(utils::tail(trimws(oth[nzchar(trimws(oth))]), 3), collapse = " ")
    msg <- sprintf("loading it stopped R%s", if (nzchar(why)) paste0(" (", why, ")") else if (identical(as.integer(st), 124L)) " (no answer for 5 minutes)" else sprintf(" (exit status %s)", st))
    if (identical(last, "font")) { res$font <- list(ok = FALSE, detail = paste("drawing the test PDF", sub("^loading it ", "", msg))); break }
    res$pk[[last]] <- list(ok = FALSE, crash = msg); left <- setdiff(left, names(res$pk))
    if (!length(left) && (!isTRUE(font) || length(res$font))) break
    if (tries >= 6L) break }
  res }
run_diagnostics <- function(root = studies_root(), net = FALSE, fast = FALSE, deep = FALSE) {   # Round 119 (I-272): deep = Settings, proves each part works
  # Round 119 (I-190): loading a namespace can print upstream warnings (GenomicSEM: 23 "replacing previous import"); they are not a fault here
  allp <- c("GenomicSEM", "MRlap", "MRAPSS", "mvtnorm", "cause", "lhcMR", "TwoSampleMR")
  kid <- if (isTRUE(fast)) NULL else tryCatch(.diag_child_check(allp, font = isTRUE(deep)), error = function(e) e)
  has <- function(p) if (isTRUE(fast)) nzchar(system.file(package = p)) else if (is.list(kid) && !inherits(kid, "error") && !is.null(kid$pk[[p]])) isTRUE(kid$pk[[p]]$ok) else nzchar(system.file(package = p))
  crash <- function(p) if (is.list(kid) && !inherits(kid, "error")) kid$pk[[p]]$crash else NULL
  chk <- function(name, expr) { r <- tryCatch(expr, error = function(e) list(ok = FALSE, detail = conditionMessage(e))); c(list(name = name), r) }
  Filter(Negate(is.null), list(
    chk("MR Studio", list(ok = TRUE, detail = paste("version", mrs_version_text()))),   # Round 101: with the build number
    chk("Genome-wide method packages", { pk <- c("GenomicSEM", "MRlap", "MRAPSS", "mvtnorm", "cause", "lhcMR"); have <- vapply(pk, has, TRUE)   # Round 101
      list(ok = all(have), detail = paste(vapply(pk, function(p) if (have[[p]]) paste(p, as.character(utils::packageVersion(p))) else if (!is.null(crash(p))) paste(p, crash(p)) else paste(p, "missing"), ""), collapse = "; ")) }),
    chk("R engine", list(ok = TRUE, detail = R.version.string)),
    chk("TwoSampleMR package", list(ok = has("TwoSampleMR"), detail = if (has("TwoSampleMR")) paste("version", as.character(utils::packageVersion("TwoSampleMR"))) else crash("TwoSampleMR") %||% "not installed")),
    chk("Script runner (Rscript)", { r <- default_rscript(); list(ok = file.exists(r), detail = if (file.exists(r)) "found" else paste("missing:", r)) }),
    if (isTRUE(deep)) chk("Background tasks start", diag_job_check()),
    if (isTRUE(deep)) chk("Figure fonts", if (is.list(kid) && !inherits(kid, "error") && length(kid$font)) kid$font else list(ok = FALSE, detail = paste("the test R process did not run:", if (inherits(kid, "error")) conditionMessage(kid) else "no result"))),
    chk("Studies folder is writable", if (root_missing(root)) list(ok = FALSE, detail = paste("not found:", root)) else { dir.create(root, recursive = TRUE, showWarnings = FALSE); f <- tempfile(".mrstudio-check-", root); ok <- tryCatch({ writeLines("x", f); TRUE }, error = function(e) FALSE, warning = function(w) FALSE); unlink(f); list(ok = ok, detail = root) }),
    chk("Studies folder is not synchronised", { p <- study_path_problem(root); list(ok = is.null(p), detail = if (is.null(p)) "local folder" else p) }),
    chk("PLINK (clumping on this computer)", { v <- if (exists("plink_version")) plink_version() else NA_character_; list(ok = !is.na(v), detail = if (is.na(v)) "not found in this installation" else v) }),
    if (isTRUE(net)) chk("Internet access to OpenGWAS", ogw_ping())
  ))
}

#' Run diagnostics (I-272): draw a one-line PDF with the device and family the figures use, and fail on any font message.
diag_font_check <- function() {
  f <- tempfile(fileext = ".pdf"); on.exit(unlink(f)); msgs <- character(); cairo <- isTRUE(unname(capabilities("cairo")))
  withCallingHandlers({
    if (cairo) grDevices::cairo_pdf(f, width = 3, height = 1, family = "sans") else grDevices::pdf(f, width = 3, height = 1, useDingbats = FALSE)
    dv <- grDevices::dev.cur(); tryCatch({ graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new(); graphics::text(0.5, 0.5, "MR Studio 0.1 \u03b2 \u00b2") }, finally = grDevices::dev.off(dv))
  }, warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") }, message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  fm <- grep("font|Fontconfig|glyph|metric", msgs, value = TRUE, ignore.case = TRUE)
  ok <- file.exists(f) && file.size(f) > 500 && !length(fm)
  list(ok = ok, detail = if (ok) paste0("a test PDF was drawn", if (cairo) " with Cairo" else " (without Cairo: SVG and PNG figures are not available)") else
    paste("the test PDF", if (!file.exists(f) || file.size(f) <= 500) "was not written" else "was drawn with font problems", if (length(fm)) paste0(": ", paste(unique(fm), collapse = " | ")) else ""))
}

# ---- Open in RStudio (FR-86) and Compare with default (FR-66) ------------------------------------------------------------
#' Where RStudio is installed, or NA. Checked in the usual places only.
rstudio_path <- function() {
  sys <- Sys.info()[["sysname"]]
  cand <- if (sys == "Darwin") c("/Applications/RStudio.app", "/Applications/Posit/RStudio.app", file.path(Sys.getenv("HOME"), "Applications", "RStudio.app"))
          else if (sys == "Windows") c(file.path(Sys.getenv("ProgramFiles"), "RStudio", "rstudio.exe"), file.path(Sys.getenv("ProgramFiles"), "Posit", "RStudio", "rstudio.exe"), file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "RStudio", "rstudio.exe"))
          else unname(Sys.which("rstudio"))
  hit <- cand[nzchar(cand) & file.exists(cand)]
  if (length(hit)) hit[[1]] else NA_character_
}

#' Path of the verification script of a pair (VERIFY_IN_R.R). The files are written when missing, so pair folders made by older builds work too.
verify_script_path <- function(study, pair_folder, root = studies_root()) {
  pd <- file.path(study, "03_pairs", pair_folder)
  if (!file.exists(file.path(pd, "02_scripts", "00_run_all.R"))) stop("This pair has no script yet. Run the analysis first.")
  p <- normalizePath(pd, winslash = "/", mustWork = TRUE); r <- normalizePath(root, winslash = "/", mustWork = FALSE)
  if (!startsWith(p, paste0(r, "/"))) stop("Only scripts inside the studies folder can be opened from here.")
  ensure_verify_files(p)
  list(script = file.path(p, "VERIFY_IN_R.R"), pair = p)
}

#' Open the check script of a pair (VERIFY_IN_R.R) in RStudio. It finds its own folder and runs on a copy, so nothing is set, copied or changed by the user.
open_in_rstudio <- function(study, pair_folder, root = studies_root()) {
  v <- verify_script_path(study, pair_folder, root)
  rs <- rstudio_path()
  if (is.na(rs)) return(list(opened = FALSE, script = v$script, pair = v$pair))
  # Round 119 (I-239): on macOS "open -a" waits only until RStudio is asked to open the file, so its result tells whether that worked
  ok <- if (Sys.info()[["sysname"]] == "Darwin") !inherits(tryCatch(.open_or_stop("open", c("-a", shQuote(rs), shQuote(v$script)), "RStudio"), error = function(e) e), "error")
        else { r <- tryCatch(.with_user_env(system2(rs, shQuote(v$script), wait = FALSE)), error = function(e) e); !inherits(r, "error") && !identical(as.integer(r), 127L) }
  list(opened = ok, script = v$script, pair = v$pair)
}

#' The interval a result would have had at the default level (95%), recomputed from the saved estimate and standard error with the
#' same interval rule the method used. Only used for the Compare with default panel; the saved results are never changed.
ci_default_rows <- function(estimates, level = 0.95) {
  out <- list()
  for (e in estimates) {
    if (!identical(e$estimand, "causal_effect") || is.na(e$se)) next
    k <- if (e$method %in% c("radial", "presso")) 1 else 2   # degrees of freedom: variants used minus 2 (Egger types) or minus 1 (radial IVW, MR-PRESSO)
    q <- if (identical(e$ci_method, "wald_t")) stats::qt(1 - (1 - level) / 2, df = max(1, e$n_ivs_used - k)) else stats::qnorm(1 - (1 - level) / 2)
    out[[length(out) + 1L]] <- list(method = e$method, lo = e$estimate - q * e$se, hi = e$estimate + q * e$se, level = level)
  }
  out
}

#' Descriptive table of the instruments of a pair for the outlier review. Nothing here is an estimator: the single-variant ratio is
#' beta_y / beta_x, the weight share is the first-order inverse-variance weight (beta_x^2 / se_y^2) as a share of the total, and F is
#' (beta_x / se_x)^2. Detection of outliers is left to the packages named in the spec (not built yet).
instrument_table <- function(exp_id, out_id, pthr = 5e-8, inp = NULL, min_f = 0) {   # inp: the pair's own input (Round 75g: a mediation step has its own datasets)
  d <- .used_data((inp %||% pair_input(exp_id, out_id, pthr))$input$data, min_f)
  w <- d$beta_x^2 / d$se_y^2
  # Round 119 (I-355, Windows tester 21 Dec): rse, the first-order standard error of the ratio (se_y / |beta_x|), was shown as a column but never sent
  data.frame(id = d$variant_id, bx = d$beta_x, by = d$beta_y, ratio = d$beta_y / d$beta_x, rse = d$se_y / abs(d$beta_x), share = w / sum(w), f = (d$beta_x / d$se_x)^2, stringsAsFactors = FALSE)
}

# Round 119 (I-119, L2): one rule for the methods a sensitivity set reruns, with the reason for each method left out, so the screen, the
# done message, the Comparison table and the report all name them. Detectors are not repeated (they are what suggests the set);
# Steiger and leave-one-out belong to the primary instruments; methods that need 3 or more variants are left out below that.
SENS_FEW3 <- c("egger", "wm", "smed", "mode", "smode", "raps", "conmix", "lasso", "egger_simex", "egger_boot")
SENS_WHY <- c(detector = "outlier detector, which suggests the sensitivity analysis", steiger = "direction test, reported for the primary instruments",
              loo = "leave-one-out, reported for the primary instruments", few = "needs at least 3 variants")
sens_method_plan <- function(methods, kept, keep_presso = FALSE, keep_loo = FALSE, detectors = TRUE) {
  methods <- unique(as.character(unlist(methods))); left <- list(); run <- methods
  drop <- function(ids, why) { ids <- intersect(ids, run); for (m in ids) left[[length(left) + 1L]] <<- list(method = m, name = unname(METHOD_NAMES[m] %||% m), why = why); run <<- setdiff(run, ids) }
  if (detectors) drop(setdiff(c("presso", "radial", "radegger"), if (keep_presso && kept > 3L) "presso"), "detector")
  drop("steiger", "steiger"); if (!(keep_loo && kept >= 3L)) drop("loo", "loo")
  if (kept < 3L) drop(SENS_FEW3, "few")
  if (keep_loo && kept >= 3L) run <- union(run, "loo"); if (keep_presso && kept > 3L) run <- union(run, "presso")
  if (!length(run)) run <- "ivw_mre"
  list(run = run, left = left)
}
#' Plain sentence naming the methods a set did not rerun, grouped by reason ("" when none).
sens_left_text <- function(left) {
  if (!length(left)) return("")
  why <- vapply(left, `[[`, "", "why"); nm <- vapply(left, `[[`, "", "name")
  parts <- vapply(unique(why), function(w) sprintf("%s (%s)", paste(nm[why == w], collapse = ", "), if (w %in% names(SENS_WHY)) SENS_WHY[[w]] else w), "")
  paste0("Not rerun in this set: ", paste(parts, collapse = "; "), ".")
}

#' Round 129 (A-004): the methods a set did not rerun: those the plan leaves out, and those whose own check() refused the set's data.
.sens_not_run <- function(plan_left, run_left) c(plan_left, lapply(names(run_left), function(m) list(method = m, name = unname(if (m %in% names(METHOD_NAMES)) METHOD_NAMES[[m]] else m), why = sub("\\.$", "", sub("^left out, ", "", run_left[[m]])))))
#' Round 129 (A-016): the input with the case and control counts and the prevalence the analyst entered, for IVW after Steiger filtering in a set.
.sens_steiger_in <- function(methods, inp, prev) if ("ivw_steiger" %in% methods) steiger_input(inp, prev %||% list()) else NULL

#' Sensitivity branch: the same pair analysed again without the chosen variants, as its own pair folder (the primary results stay as they are).
studio_run_without <- function(h, exp_id, out_id, remove, methods = c("ivw_mre", "egger"), ci_level = 0.95, idx, params = NULL, pthr = 5e-8, keep_presso = FALSE, keep_loo = FALSE, inp = NULL, prev = NULL)
  studio_run_reduced(h, if (!is.null(inp)) inp else if (length(unlist(exp_id)) > 1) { x <- mv_pair_input(unlist(exp_id), out_id, pthr); x$input <- mv_with_cov(h, unlist(exp_id), x$input); x } else pair_input(exp_id, out_id, pthr), remove, methods, ci_level, idx, params, keep_presso, keep_loo, prev)   # Round 72e: MVMR pairs too

#' The same, for a prepared pair input (list with input, exposure_label, outcome_label); used by the outlier module and its tests.
studio_run_reduced <- function(h, inp, remove, methods = c("ivw_mre", "egger"), ci_level = 0.95, idx, params = NULL, keep_presso = FALSE, keep_loo = FALSE, prev = NULL) {
  d <- inp$input$data; hit <- d$variant_id %in% remove
  if (!all(remove %in% d$variant_id)) stop("Some of the chosen variants are not instruments of this pair.")
  d$mr_keep[hit] <- FALSE; inp$input$data <- d
  kept <- nrow(.used_data(d, params$min_f))   # Round 134 (A-120)
  if (kept < 2L) stop("At least 2 instruments must remain.")
  # detectors are not repeated on a reduced set (they suggest it); Round 47: leave-one-out kept before and after outlier removal (FR-98);
  # Round 42: the global test kept after removal when MR-PRESSO started the outlier module (FR-96); Round 119: one rule, reasons kept
  pl <- sens_method_plan(methods, kept, keep_presso, keep_loo)
  lab <- sprintf("%s [without %d]", inp$exposure_label, length(remove))
  r <- studio_run(h, lab, inp$outcome_label, inp$input, pl$run, ci_level, idx = idx, params = params, steiger_in = .sens_steiger_in(pl$run, inp, prev))
  r$kept <- kept; r$label <- lab; r$not_run <- .sens_not_run(pl$left, r$left_out); r
}


#' Tie sensitivity analysis (Round 28): the same pair analysed again with the variant of larger |beta/SE| as the lead of every region
#' where equal P values decided it, as its own pair folder (the primary results stay as they are). Detectors are not repeated.
studio_run_ties <- function(h, exp_id, out_id, methods = c("ivw_mre", "egger"), ci_level = 0.95, idx, params = NULL, pthr = 5e-8, prev = NULL) {
  inp <- pair_input(exp_id, out_id, pthr, ties = "strongest")
  kept <- nrow(.used_data(inp$input$data, params$min_f)); pl <- sens_method_plan(methods, kept)
  lab <- sprintf("%s [ties: strongest]", inp$exposure_label)
  r <- studio_run(h, lab, inp$outcome_label, inp$input, pl$run, ci_level, idx = idx, params = params, steiger_in = .sens_steiger_in(pl$run, inp, prev))
  r$kept <- kept; r$label <- lab; r$not_run <- .sens_not_run(pl$left, r$left_out); r$ties <- inp$ledger$ties; r$selection <- inp$selection; r$ledger <- inp$ledger; r
}

#' Compare with default settings, for every setting (FR-66). The same pair is analysed again with the default of each setting a method
#' offers, in a throw-away study folder, and set beside the saved result. A method whose only changed setting is the confidence level is
#' not run again: its estimate and standard error cannot change, so its default interval is recomputed from them.
#' The saved results are never touched.
compare_defaults <- function(study, pair_folder, exp_id, out_id, methods, pthr = 5e-8, prev = NULL) {
  methods <- setdiff(methods, "steiger")   # no estimate to compare
  st <- pair_settings(study, pair_folder); ads <- param_adapters()
  dflt <- function(m, k) ads[[m]]$params[[k]]$default
  same <- function(a, b) if (is.character(b)) identical(as.character(a), b) else isTRUE(all.equal(as.numeric(a), as.numeric(b)))
  shown <- function(m, k, v) { sp <- ads[[m]]$params[[k]]; if (identical(sp$type, "enum") && !is.null(sp$value_labels)) unname(sp$value_labels[[as.character(v)]]) else format(v) }
  pay <- pair_payload(study, pair_folder); rows <- list(); rerun <- character(); diffs <- list(); left <- list()
  for (m in methods) {
    if (is.null(ads[[m]])) next
    d <- Filter(function(k) !identical(k, "ci_level") && !is.null(st[[k]]) && !same(st[[k]], dflt(m, k)), names(ads[[m]]$params))
    diffs[[m]] <- vapply(d, function(k) sprintf("%s: %s (default %s)", ads[[m]]$params[[k]]$label, shown(m, k, st[[k]]), shown(m, k, dflt(m, k))), "")
    if (length(d)) rerun <- c(rerun, m)
  }
  ci_changed <- !same(st$ci_level, 0.95)
  if (length(rerun)) {
    root <- tempfile("compare-"); dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    hs <- studio_new("compare", root); on.exit(try(DBI::dbDisconnect(hs$con), silent = TRUE), add = TRUE, after = FALSE)
    inp <- pair_input(exp_id, out_id, pthr)
    r <- studio_run(hs, inp$exposure_label, inp$outcome_label, inp$input, rerun, ci_level = 0.95, idx = 1L, params = list(ci_level = 0.95), steiger_in = .sens_steiger_in(rerun, inp, prev)); left <- .sens_not_run(list(), r$left_out)
    dp <- pair_payload(hs$dir, r$pair_folder)
  }
  for (e in pay$estimates) {
    if (!identical(e$estimand, "causal_effect")) next
    m <- e$method
    if (m %in% rerun) { f <- Filter(function(x) identical(x$method, m) && identical(x$estimand, "causal_effect"), dp$estimates)
      if (!length(f)) next; f <- f[[1]]
      rows[[length(rows) + 1L]] <- list(method = m, ran = TRUE, estimate = f$estimate, se = f$se, lo = f$ci_lower, hi = f$ci_upper, p = f$p, n = f$n_ivs_used, what = as.list(unname(diffs[[m]])))
    } else {
      cd <- ci_default_rows(list(e))
      rows[[length(rows) + 1L]] <- list(method = m, ran = FALSE, estimate = e$estimate, se = e$se, lo = if (length(cd)) cd[[1]]$lo else e$ci_lower, hi = if (length(cd)) cd[[1]]$hi else e$ci_upper, p = e$p, n = e$n_ivs_used,
                                        what = if (ci_changed) list(sprintf("Confidence level: %s%% (default 95%%)", format(round(st$ci_level * 100, 3)))) else list())
    }
  }
  list(rows = rows, rerun = as.list(rerun), left_out = left)   # Round 129 (A-004): a method its default settings do not allow on this pair
}

# ---- Round 109: P cut points in scientific form ----
#' A P cut point as people write it: 5e-8, 5e-6, 1e-5 (never 0.000005 or 5e-06); 0.05 and 0.001 stay as they are.
fmt_thr <- function(x) { x <- suppressWarnings(as.numeric(x)); vapply(x, function(v) { if (!is.finite(v)) return("")
  if (v > 0 && v < 1e-3) { e <- floor(log10(v) + 1e-9); m <- signif(v / 10^e, 3); if (m >= 10) { m <- m / 10; e <- e + 1 }; paste0(format(m), "e", e) } else format(v) }, "") }
#' Rewrite the cut points in a text ("P < 0.000005", "P below 5e-06", "P 1e-05") the same way. Only numbers after "P <", "P below" and
#' "P " followed by a digit change, and only below 0.001, so results such as "P = 0.003" or "P < 0.001" are untouched.
sci_thr_text <- function(s) {
  if (is.list(s)) return(lapply(s, sci_thr_text)); if (!is.character(s)) return(s)
  rx <- "(?<=P < |P &lt; |P below |P under |P )[0-9]*\\.?[0-9]+(?:[eE]-?[0-9]+)?"
  m <- gregexpr(rx, s, perl = TRUE)
  regmatches(s, m) <- lapply(regmatches(s, m), function(v) vapply(v, function(t) { x <- as.numeric(t); if (is.finite(x) && x > 0 && x < 1e-3) fmt_thr(x) else t }, ""))
  s
}

# ---- Round 109: minimum minor allele frequency and the three F statistics of the instruments ----
MAF_MIN <- 0.01   # instruments with MAF below 1% are removed at Check
# Round 121 (I-428, I-430): instrument settings of a study, chosen at Check: the MAF cut-off (0 = no filter) and the joint clumping of the
# instruments of a multivariable model. They are kept in the study and used by every reading of its data through check_opt(); the defaults
# are the values that were fixed before. A saved pair is always rebuilt with the settings it was run with (check_opts_for).
# Round 122 (I-439): mv_inst "all" pools the instruments of every exposure; the id of one exposure ("lib:name") uses its instruments only.
CHECK_OPTS <- list(maf_min = MAF_MIN, mv_r2 = 0.001, mv_kb = 10000, mv_inst = "all")
check_opts_clean <- function(x) {
  x <- as.list(x); num <- function(k) { v <- suppressWarnings(as.numeric(unlist(x[[k]] %||% CHECK_OPTS[[k]]))); if (length(v) == 1L) v else NA_real_ }
  o <- list(maf_min = num("maf_min"), mv_r2 = num("mv_r2"), mv_kb = num("mv_kb"), mv_inst = as.character(unlist(x$mv_inst %||% CHECK_OPTS$mv_inst))[1])
  if (is.na(o$mv_inst) || !(identical(o$mv_inst, "all") || grepl("^lib:.", o$mv_inst))) stop("The instruments of a multivariable model are those of all exposures or of one of its exposures.", call. = FALSE)
  if (!is.finite(o$maf_min) || o$maf_min < 0 || o$maf_min >= 0.5) stop("The MAF cut-off must be 0 (no filter) or a number below 0.5, for example 0.01.", call. = FALSE)
  if (!is.finite(o$mv_r2) || o$mv_r2 <= 0 || o$mv_r2 > 0.5) stop("The joint clumping r\u00b2 must be above 0 and at most 0.5.", call. = FALSE)
  if (!is.finite(o$mv_kb) || o$mv_kb < 10 || o$mv_kb > 100000) stop("The joint clumping window must be between 10 and 100,000 kb.", call. = FALSE)
  o
}
check_opts_use <- function(x = NULL) options(mrgui.check = if (is.null(x)) NULL else check_opts_clean(x))
check_opt <- function(k) (getOption("mrgui.check") %||% CHECK_OPTS)[[k]] %||% CHECK_OPTS[[k]]
check_opts_get <- function(h) { x <- if (is.null(h)) NULL else tryCatch(ui_state_get(h$con, "check_opts"), error = function(e) NULL)
  tryCatch(check_opts_clean(x %||% list()), error = function(e) CHECK_OPTS) }
check_opts_set <- function(h, x) { o <- check_opts_clean(x); ui_state_set(h$con, "check_opts", o); o }
#' The settings a saved pair was run with, from its own ledger. Pairs saved before the settings existed had the fixed values.
check_opts_pair <- function(led) { m <- led$mv
  list(maf_min = as.numeric((if (is.null(m)) led$maf$min else m$maf_min) %||% CHECK_OPTS$maf_min), mv_r2 = as.numeric(m$clump_r2 %||% CHECK_OPTS$mv_r2), mv_kb = as.numeric(m$clump_kb %||% CHECK_OPTS$mv_kb), mv_inst = m$main_id %||% CHECK_OPTS$mv_inst) }
#' Whether this study has instrument settings of its own, which means the person chose them on the Check step. Round 125 (I-526).
check_opts_saved <- function(h) !is.null(h) && !is.null(tryCatch(ui_state_get(h$con, "check_opts"), error = function(e) NULL))
#' The exposures of the multivariable or mediation pair of a study, from its saved design. Round 125 (I-526).
study_mv_ex <- function(h) {
  if (is.null(h)) return(NULL)
  # Round 125 (I-527): the saved pairs are read as well as the design, because a run writes the design only after it has already
  # asked for these settings. On 30 December B06 was checked at r2 0.01 (133 instruments) and run at the default 0.001 (104), since
  # at the moment the run was queued the study had pairs but no design yet, and the exposures could not be found to follow.
  for (k in c("design", "pairs")) {
    d <- tryCatch(ui_state_get(h$con, k), error = function(e) NULL)
    for (p in d %||% list()) { e <- as.character(unlist(p$ex)); if (length(e) > 1L) return(e) } }
  NULL
}
#' The exposures of the multivariable pair an action is about: those it names, those of the pairs it was sent with (a new study has no
#' saved design or pairs yet when Check reads it), or those of the study. Round 146 (A-730).
action_mv_ex <- function(h, a = list()) {
  if (length(unlist(a$ex))) return(a$ex)
  for (p in a$pairs %||% list()) { e <- tryCatch(as.character(unlist(if (is.null(names(p))) p[[1]] else p$ex)), error = function(e) character(0)); if (length(e) > 1L) return(e) }
  study_mv_ex(h)
}
#' The settings for one action: the ones sent with it (a queued run keeps those it was started with), those of the saved pair it names, or the study's.
#' Round 125 (I-526): a study whose own settings were never chosen clumps the joint set as its exposures were clumped, instead of the
#' fixed 0.001 that silently overrode them. The exposures of B06 were downloaded at 0.01 and the joint set was built at 0.001, which
#' cost the study 29 of its 133 instruments without a word anywhere.
check_opts_for <- function(h, a = list()) {
  if (!is.null(a$check)) return(check_opts_clean(a$check))
  if (!is.null(h) && length(a$folder) == 1L && is.character(a$folder)) {
    p <- Find(function(q) identical(q$folder, a$folder), tryCatch(ui_state_get(h$con, "pairs"), error = function(e) NULL) %||% list())
    if (!is.null(p)) return(check_opts_clean(check_opts_pair(p$ledger))) }
  o <- check_opts_get(h)
  if (!check_opts_saved(h)) { ex <- action_mv_ex(h, a)
    j <- tryCatch(mv_ex_clump(ex), error = function(e) NULL)
    if (!is.null(j)) { o$mv_r2 <- j$r2; o$mv_kb <- j$kb } }
  o
}
#' Which exposure's instruments a multivariable model uses alone: its position, or 0 when the instruments of all exposures are pooled
#' (also when the chosen exposure is not in this model). Round 122 (I-439).
mv_main_k <- function(exp_ids, opt = check_opt("mv_inst")) {
  if (is.null(opt) || identical(opt, "all")) return(0L)
  k <- match(sub("^lib:", "", opt), sub("^lib:", "", as.character(unlist(exp_ids)))); if (is.na(k)) 0L else as.integer(k)
}
MV_MAIN_LIMIT <- "The multivariable model used the instruments of %s only. They were not chosen for the other exposures, so the direct effects of the other exposures can be weakly identified and should not be read as their main estimates; the conditional F statistics show how strongly each exposure is predicted."
#' "r2 < 0.001 within 10,000 kb", from the ledger of a multivariable pair.
mv_clump_words <- function(m) sprintf("r2 < %s within %s kb", format(as.numeric(m$clump_r2 %||% CHECK_OPTS$mv_r2), scientific = FALSE), format(as.numeric(m$clump_kb %||% CHECK_OPTS$mv_kb), big.mark = ",", scientific = FALSE))
mv_clump_note <- function(m, f = " (%s)") if (is.null(m$clump_r2)) "" else sprintf(f, mv_clump_words(m))   # nothing for simulated traits, which are not clumped, and for sets saved before
#' Remove kept instruments whose MAF is below maf_min. MAF comes from the exposure EAF, else the outcome EAF.
maf_filter <- function(d, maf_min = MAF_MIN) {
  e <- if ("eaf_x" %in% names(d)) suppressWarnings(as.numeric(d$eaf_x)) else rep(NA_real_, nrow(d))
  ey <- if ("eaf_y" %in% names(d)) suppressWarnings(as.numeric(d$eaf_y)) else rep(NA_real_, nrow(d))
  src <- ifelse(is.finite(e), "exposure", ifelse(is.finite(ey), "outcome", NA_character_)); e[!is.finite(e)] <- ey[!is.finite(e)]
  e[is.finite(e) & (e < 0 | e > 1)] <- NA_real_
  d$maf <- ifelse(is.finite(e), pmin(e, 1 - e), NA_real_)
  low <- d$mr_keep & is.finite(d$maf) & d$maf < maf_min
  d$harmonise_action[low] <- "dropped_low_maf"; d$mr_keep[low] <- FALSE
  led <- list(min = maf_min, removed = sum(low), removed_ids = d$variant_id[low], not_checked = sum(d$mr_keep & !is.finite(d$maf)),
              from_outcome = sum(d$mr_keep & src %in% "outcome"), checked = sum(d$mr_keep & is.finite(d$maf)))
  list(d = d, led = led)
}
#' Three F statistics of the instruments (each with its formula):
#'   1. per variant (beta / SE)^2, mean and minimum;
#'   2. per variant from the variance explained, R2 = 2 beta^2 EAF (1 - EAF) (needs EAF; otherwise R2 = beta^2 / (beta^2 + N SE^2), needs N),
#'      F = R2 (N - 2) / (1 - R2), mean and minimum;
#'   3. overall F of all k instruments, F = R2 (N - k - 1) / (k (1 - R2)), R2 the sum over instruments.
#' N is the exposure sample size of each variant (n_x). What cannot be computed says why.
#' Round 110: 2 beta^2 EAF (1 - EAF) is the variance explained only when the exposure is in SD units. scale (from .f_scale) is "sd", "unknown"
#' (as "sd", and the text says it is assumed), "other" (a stated unit that is not SD: R2 from beta, SE and N only, which does not depend on the
#' unit) or "binary" (log odds: no variance explained on the observed scale, so 2 and 3 are not given; F = (beta / SE)^2 is used).
.f_scale <- function(recipe) {
  if (identical(recipe$facts$kind, "binary")) return("binary")
  # Round 110a: OpenGWAS writes units in many forms (49 in its catalogue): "SD", "SD (mg/dL)" (SD units, original scale in brackets),
  # "1 SD = 0.780 litres", "Standardised rank-transformed ...", "log odds", "logOR", and placeholders ("NA", "beta and SE", a stray "\n").
  u <- tolower(trimws(gsub("\\\\+n", " ", as.character(recipe$source[["unit"]] %||% recipe$facts[["unit"]] %||% "")[1])))
  if (is.na(u) || !nzchar(u) || u %in% c("na", "n/a", "null", "?", "none", "unknown", "beta", "beta and se", "beta_bolt")) return("unknown")
  if (grepl("^(1 )?(sd|s\\.d\\.?|sds)\\b|^standard deviations?\\b|standardi[sz]ed|^z\\b|z-?scores?|inverse[- ]normal|rank-?based inverse|^ivnt\\b", u)) return("sd")
  if (grepl("^(log ?odds( ratios?)?|logor|log\\(or\\)|log\\(odds( ratio)?\\))$", u)) return("binary")
  "other"
}
instrument_f_stats <- function(d, scale = "unknown") {
  k <- nrow(d); out <- list(k = k, scale = scale)
  if (!k) return(out)
  f1 <- (d$beta_x / d$se_x)^2; out$f_z <- list(mean = mean(f1), min = min(f1), formula = "F = (beta / SE)^2")
  N <- if ("n_x" %in% names(d)) suppressWarnings(as.numeric(d$n_x)) else rep(NA_real_, k)
  e <- if ("eaf_x" %in% names(d)) suppressWarnings(as.numeric(d$eaf_x)) else rep(NA_real_, k)
  r2_eaf <- ifelse(is.finite(e) & e > 0 & e < 1, 2 * d$beta_x^2 * e * (1 - e), NA_real_)
  r2_n <- ifelse(is.finite(N) & N > 0, d$beta_x^2 / (d$beta_x^2 + N * d$se_x^2), NA_real_)
  # Round 123 (I-486): without a recorded unit, beta, SE, N and EAF give the variance of the exposure, 2 EAF (1 - EAF) (N SE^2 + beta^2).
  # It is 1 in SD units. Outside 0.5 to 2 (median over the variants) the exposure is not in SD units, and R2 must not come from EAF.
  if (identical(scale, "unknown")) { v <- 2 * e * (1 - e) * (N * d$se_x^2 + d$beta_x^2); v <- v[is.finite(v) & v > 0]
    if (length(v)) { v <- stats::median(v); if (v < 0.5 || v > 2) { out$scale <- scale <- "implied"; out$implied_sd <- sqrt(v) } } }
  if (scale %in% c("other", "implied")) r2_eaf <- rep(NA_real_, k)
  r2 <- ifelse(is.finite(r2_eaf), r2_eaf, r2_n); src <- if (all(is.finite(r2_eaf))) "EAF" else if (any(is.finite(r2_eaf))) "EAF, else beta, SE and N" else "beta, SE and N"
  if (identical(scale, "binary")) { w <- "the exposure is binary (log odds), so it has no variance explained on the observed scale; F = (beta / SE)^2 above is the measure of strength"
    out$f_r2 <- list(why = w, formula = "F = R2 (N - 2) / (1 - R2)"); out$f_all <- list(why = w, formula = "F = R2 (N - k - 1) / (k (1 - R2))"); return(out) }
  if (!all(is.finite(N) & N > 2)) out$f_r2 <- list(why = "the exposure sample size (N) of every instrument is needed", formula = "F = R2 (N - 2) / (1 - R2)")
  else if (!all(is.finite(r2))) out$f_r2 <- list(why = "the exposure EAF, or the sample size, of every instrument is needed", formula = "F = R2 (N - 2) / (1 - R2)")
  else { f2 <- r2 * (N - 2) / (1 - r2); out$f_r2 <- list(mean = mean(f2), min = min(f2), r2_from = src, formula = "R2 = 2 beta^2 EAF (1 - EAF); F = R2 (N - 2) / (1 - R2)") }
  if (is.null(out$f_r2$why)) { R2 <- sum(r2); Nm <- stats::median(N)
    out$f_all <- if (Nm - k - 1 > 0 && R2 < 1) list(value = R2 * (Nm - k - 1) / (k * (1 - R2)), r2 = R2, n = Nm, formula = "F = R2 (N - k - 1) / (k (1 - R2)), R2 summed over the k instruments, N the median exposure sample size")
                   else list(why = "the sample size is too small for the number of instruments", formula = "F = R2 (N - k - 1) / (k (1 - R2))") }
  else out$f_all <- list(why = out$f_r2$why, formula = "F = R2 (N - k - 1) / (k (1 - R2))")
  out
}
#' Round 123 (I-486): the sentence for an exposure without a recorded unit whose numbers show that it is not in SD units.
.implied_unit_text <- function(fs, verb = "is") sprintf("The units of the exposure are not recorded, but its beta, SE, N and EAF imply a standard deviation of about %s rather than 1, so it is not in SD units; R2 %s computed from beta, SE and N, which does not depend on the unit.",
  format(signif(fs$implied_sd %||% NA_real_, 2), scientific = FALSE, big.mark = ","), verb)   # Round 134 (A-094): formatC() padded some values with blanks
#' One sentence for Check, the report and STROBE-MR item 10 (instrument strength).
f_stats_text <- function(fs) {
  if (is.null(fs) || !isTRUE(fs$k > 0)) return("")
  r <- function(x) formatC(x, digits = 1, format = "f", big.mark = ",")
  a <- sprintf("Per variant, F = (beta / SE)^2: mean %s, minimum %s.", r(fs$f_z$mean), r(fs$f_z$min))
  sc <- fs$scale %||% "unknown"; r2f <- if (identical(fs$f_r2$r2_from, "beta, SE and N")) "R2 = beta^2 / (beta^2 + N SE^2)" else sprintf("R2 = 2 beta^2 EAF (1 - EAF)%s", if (identical(fs$f_r2$r2_from, "EAF")) "" else ", or from beta, SE and N where EAF is missing")
  b <- if (!is.null(fs$f_r2$why)) sprintf("F from the variance explained %s: %s.", if (identical(sc, "binary")) "is not given" else "could not be computed", fs$f_r2$why) else sprintf("Per variant from the variance explained (%s; F = R2 (N - 2) / (1 - R2)): mean %s, minimum %s.", r2f, r(fs$f_r2$mean), r(fs$f_r2$min))
  if (is.null(fs$f_r2$why) && !identical(fs$f_r2$r2_from, "beta, SE and N") && identical(sc, "unknown")) b <- paste(b, "The units of the exposure are not recorded; this R2 assumes the exposure is in standard deviation (SD) units, and is not the variance explained otherwise.")
  if (is.null(fs$f_r2$why) && identical(sc, "other")) b <- paste(b, "The exposure is not in SD units, so R2 is computed from beta, SE and N, which does not depend on the unit, and not from EAF.")
  if (is.null(fs$f_r2$why) && identical(sc, "implied")) b <- paste(b, .implied_unit_text(fs, "is"))
  c <- if (identical(sc, "binary")) "" else if (!is.null(fs$f_all$why)) sprintf("The overall F of all instruments could not be computed: %s.", fs$f_all$why) else sprintf("Overall F of the %d instruments together (F = R2 (N - k - 1) / (k (1 - R2)), R2 = %s summed over them, N = %s): %s.", fs$k, trimws(formatC(fs$f_all$r2, digits = 3, format = "g")), format(round(fs$f_all$n), big.mark = ",", scientific = FALSE), r(fs$f_all$value))
  trimws(paste(a, b, c))
}
#' I-64: the three F statistics as one plain paragraph for the report Methods (no label followed by a colon). n_weak and n_all count
#' the variants with F below 10; min_f is the F filter of the study (0 for none).
f_stats_prose <- function(fs, n_weak = NA, n_all = NA, min_f = 0, n_out = NA) {
  if (is.null(fs) || !isTRUE(fs$k > 0)) return("")
  r <- function(x) formatC(x, digits = 1, format = "f", big.mark = ",")
  nv <- if (is.finite(n_all)) n_all else fs$k; nw <- if (is.finite(n_weak)) n_weak else NA
  n3 <- !identical(fs$scale, "binary") && is.null(fs$f_r2$why) && is.null(fs$f_all$why)
  a <- sprintf("Instrument strength was assessed with %s. Per variant, F = (beta_x / se_x)^2 had a mean of %s and a minimum of %s", if (n3) "three F statistics" else "the F statistic", r(fs$f_z$mean), r(fs$f_z$min))
  a <- paste0(a, if (is.finite(nw)) sprintf(", with %d of %d %s below 10.", as.integer(nw), as.integer(nv), if (nv == 1) "variant" else "variants") else ".")
  if (isTRUE(min_f > 0)) a <- paste(a, if (isTRUE(n_out > 0)) sprintf("%d variant%s with a per-variant F below %s %s left out before the analysis; these F statistics are those of the %d %s used.", as.integer(n_out), if (n_out == 1) "" else "s", format(min_f), if (n_out == 1) "was" else "were", as.integer(nv), if (nv == 1) "variant" else "variants")
    else if (is.finite(n_out)) sprintf("Variants with a per-variant F below %s are left out; there was none.", format(min_f)) else sprintf("Variants with a per-variant F below %s were left out.", format(min_f)))
  sc <- fs$scale %||% "unknown"
  r2f <- if (identical(fs$f_r2$r2_from, "beta, SE and N")) "R2 = beta^2 / (beta^2 + N SE^2)" else sprintf("R2 = 2 beta^2 EAF (1 - EAF)%s", if (identical(fs$f_r2$r2_from, "EAF")) "" else ", or from beta, SE and N where EAF is missing")
  b <- if (identical(sc, "binary")) "The F statistic from the variance explained is not given, because the exposure is binary (log odds) and has no variance explained on the observed scale; the per-variant F above is the measure of strength."
       else if (!is.null(fs$f_r2$why)) sprintf("The F statistic from the variance explained could not be computed, because %s.", fs$f_r2$why)
       else sprintf("From the variance explained by each variant (%s, and F = R2 (N - 2) / (1 - R2)), the mean F was %s and the minimum %s.", r2f, r(fs$f_r2$mean), r(fs$f_r2$min))
  if (is.null(fs$f_r2$why) && !identical(fs$f_r2$r2_from, "beta, SE and N") && identical(sc, "unknown")) b <- paste(b, "The units of the exposure are not recorded, so this R2 assumes the exposure is in standard deviation (SD) units.")
  if (is.null(fs$f_r2$why) && identical(sc, "other")) b <- paste(b, "The exposure is not in SD units, so R2 was computed from beta, SE and N, which does not depend on the unit.")
  if (is.null(fs$f_r2$why) && identical(sc, "implied")) b <- paste(b, .implied_unit_text(fs, "was"))
  c <- if (identical(sc, "binary") || !is.null(fs$f_r2$why)) "" else if (!is.null(fs$f_all$why)) sprintf("The overall F of all instruments could not be computed, because %s.", fs$f_all$why)
       else sprintf("The overall F of the %d instruments together (F = R2 (N - k - 1) / (k (1 - R2)), with R2 = %s summed over them and N = %s, the median exposure sample size) was %s.", fs$k, trimws(formatC(fs$f_all$r2, digits = 3, format = "g")), format(round(fs$f_all$n), big.mark = ",", scientific = FALSE), r(fs$f_all$value))
  trimws(paste(a, b, c))
}
#' One sentence on the MAF filter for Check, the report and STROBE-MR.
maf_text <- function(m) {
  if (is.null(m)) return("")
  if (isTRUE(as.numeric(m$min) == 0)) return("No filter on the minor allele frequency was applied.")   # Round 121 (I-430)
  k <- as.integer(m$removed); s <- sprintf("%s with a minor allele frequency (MAF = min(EAF, 1 - EAF)) below %s %s removed.", if (k == 0L) "No instrument" else if (k == 1L) "One instrument" else sprintf("%d instruments", k), format(m$min), if (k > 1L) "were" else "was")   # Round 119 (I-125c): a full sentence
  if (isTRUE(m$not_checked > 0)) s <- paste(s, sprintf("%d %s no allele frequency in either dataset, so %s MAF could not be checked (kept).", as.integer(m$not_checked), if (m$not_checked == 1) "instrument has" else "instruments have", if (m$not_checked == 1) "its" else "their"))
  if (isTRUE(m$from_outcome > 0)) s <- paste(s, sprintf("For %d, the outcome EAF was used because the exposure has none.", as.integer(m$from_outcome)))
  s
}

# ---- Round 109: SIMEX added by itself when I2GX is below 0.9 ----
SIMEX_I2GX <- 0.9   # Bowden et al. 2016: below 0.9, MR-Egger is diluted by uncertainty in the variant-exposure associations (NOME violation)
#' When MR-Egger or radial MR-Egger is chosen for a pair whose I2GX is below 0.9, add MR-Egger with SIMEX correction for that pair.
#' Returns the methods and the reason (NULL when nothing was added). Multivariable pairs are left as they are.
simex_auto <- function(methods, d, min_f = 0) {
  if (any(grepl("^beta_x_[0-9]+$", names(d))) || !any(c("egger", "radegger") %in% methods) || "egger_simex" %in% methods) return(list(methods = methods, added = NULL))
  k <- .used_data(d, min_f); i2 <- tryCatch(feas_i2gx(k$beta_x, k$se_x), error = function(e) NA_real_)
  if (!is.finite(i2) || i2 >= SIMEX_I2GX) return(list(methods = methods, added = NULL, i2gx = i2))
  list(methods = c(methods, "egger_simex"), added = "egger_simex", i2gx = i2)
}
#' Round 109: author, year and PMID of a library dataset, "(Willer, 2013; PMID 24097068)" (empty when none is known).
gwas_cite_rec <- function(r) if (exists("gwas_cite")) gwas_cite(list(author = r$source$author %||% r$facts$author, year = r$source$year %||% r$facts$year, pmid = r$source$pmid %||% r$facts$pmid)) else ""

# ---- Round 109: power and sample size for MR (Brion, Shakhbazov and Visscher 2013, Int J Epidemiol; the three mRnd calculators) ----
# MR Studio's own code from the published formulas. Every sample size is rounded up. Each function returns power, NCP, the F statistic
# (where the calculator gives one) and, when power_target is given, the sample size that reaches it.
.mr_pw_check <- function(alpha, R2xz, N = NULL, power_target = NULL) {
  if (!is.finite(alpha) || alpha <= 0 || alpha >= 1) stop("alpha must be between 0 and 1, for example 0.05.", call. = FALSE)
  if (!is.finite(R2xz) || R2xz <= 0 || R2xz >= 1) stop("R2xz (variance of the exposure explained by the instruments) must be between 0 and 1.", call. = FALSE)
  if (!is.null(N) && (!is.finite(N) || N < 3)) stop("The sample size must be at least 3.", call. = FALSE)
  if (!is.null(power_target) && (!is.finite(power_target) || power_target <= 0 || power_target >= 1)) stop("The target power must be between 0 and 1, for example 0.8.", call. = FALSE)
}
#' Continuous outcome, two-stage least squares (mRnd calculator 1).
mr_power_2sls <- function(N = NULL, alpha = 0.05, byx, bOLS, R2xz, varx = 1, vary = 1, power_target = NULL) {
  .mr_pw_check(alpha, R2xz, N, power_target)
  if (!is.finite(varx) || varx <= 0 || !is.finite(vary) || vary <= 0) stop("The variances of the exposure and the outcome must be positive.", call. = FALSE)
  con <- (bOLS - byx) * varx; vey <- vary - byx * varx * (2 * bOLS - byx)
  if (vey < 0) stop("These values imply a negative residual variance of the outcome: check beta_OLS, the causal effect and the variances.", call. = FALSE)
  out <- list(calculator = "continuous, two-stage least squares")
  if (!is.null(N)) { b <- byx + con / (N * R2xz); v <- vey / (N * R2xz * varx); ncp <- b^2 / v
    out <- c(out, list(N = N, ncp = ncp, power = 1 - stats::pchisq(stats::qchisq(1 - alpha, 1), 1, ncp), f = 1 + N * R2xz / (1 - R2xz))) }
  if (!is.null(power_target)) { Z <- (stats::qnorm(1 - alpha / 2) + stats::qnorm(power_target))^2
    a <- (byx * R2xz)^2; bq <- R2xz * (2 * byx * con - Z * vey / varx); cq <- con^2
    out$n_needed <- if (a > 0 && bq^2 - 4 * a * cq >= 0) ceiling((-bq + sqrt(bq^2 - 4 * a * cq)) / (2 * a)) else NA_real_ }
  out
}
#' Continuous outcome, from the variance of the outcome explained by the instruments (mRnd calculator 2).
mr_power_yz <- function(N = NULL, alpha = 0.05, byx, R2xz, varx = 1, vary = 1, power_target = NULL) {
  .mr_pw_check(alpha, R2xz, N, power_target)
  r2yz <- byx^2 * (varx / vary) * R2xz; if (!is.finite(r2yz) || r2yz <= 0 || r2yz >= 1) stop("These values imply that the instruments explain none or all of the outcome.", call. = FALSE)
  out <- list(calculator = "continuous, variance of the outcome explained", r2yz = r2yz)
  if (!is.null(N)) { ncp <- N * r2yz / (1 - r2yz); out <- c(out, list(N = N, ncp = ncp, power = 1 - stats::pchisq(stats::qchisq(1 - alpha, 1), 1, ncp))) }
  if (!is.null(power_target)) out$n_needed <- ceiling((stats::qnorm(1 - alpha / 2) + stats::qnorm(power_target))^2 * (1 - r2yz) / r2yz)
  out
}
#' Binary outcome (mRnd calculator 3). K is the share of cases in the study sample (not the population prevalence); OR is per SD of the exposure.
mr_power_binary <- function(N = NULL, alpha = 0.05, K, OR, R2xz, power_target = NULL) {
  .mr_pw_check(alpha, R2xz, N, power_target)
  if (!is.finite(K) || K <= 0 || K >= 1) stop("K, the share of cases in the study (cases / all participants), must be between 0 and 1.", call. = FALSE)
  if (!is.finite(OR) || OR <= 0 || OR == 1) stop("The odds ratio must be positive and not 1.", call. = FALSE)
  b <- K * (OR / (1 + K * (OR - 1)) - 1); f0 <- K * (1 - K) - b^2
  # Round 119 (I-361, Windows package 21 Dec): an odds ratio of 10 with 1.8% cases gave a negative variance, and the report said "power was
  # NaN%" and "-205 participants". The mRnd formula holds only while the variance K(1 - K) - b^2 is positive; outside it the reason is given.
  if (!is.finite(f0) || f0 <= 0) { s <- sqrt(K * (1 - K)); hi <- if (s > K) 1 + 1 / (s - K) else Inf; lo <- max(0, 1 - 1 / (s + K))
    stop(sprintf("An odds ratio of %s is too large for this power calculation when %s of the outcome GWAS are cases: the formula of Brion et al. holds for odds ratios %sbelow %s. Enter an odds ratio in that range (for example 1.2 to 2).",
                 format(OR), paste0(trimws(formatC(100 * K, digits = 3, format = "g")), "%"), if (lo > 0) sprintf("above %s and ", trimws(formatC(lo, digits = 3, format = "g"))) else "", trimws(formatC(hi, digits = 3, format = "g"))), call. = FALSE) }
  out <- list(calculator = "binary outcome")
  if (!is.null(N)) { ncp <- b^2 / (f0 / (N * R2xz)); out <- c(out, list(N = N, ncp = ncp, power = 1 - stats::pchisq(stats::qchisq(1 - alpha, 1), 1, ncp), f = 1 + N * R2xz / (1 - R2xz))) }
  if (!is.null(power_target)) out$n_needed <- ceiling((stats::qnorm(1 - alpha / 2) + stats::qnorm(power_target))^2 * f0 / (b^2 * R2xz))
  out
}
#' R2xz of a pair's instruments: the sum over the kept instruments of R2 = 2 beta^2 EAF (1 - EAF), else beta^2 / (beta^2 + N SE^2).
#' Round 123 (I-486): on the exposure's scale, as the F statistics (from beta, SE and N when the exposure is not in SD units).
pair_r2xz <- function(d, scale = "unknown") { fs <- instrument_f_stats(d, scale); if (!is.null(fs$f_all$r2)) fs$f_all$r2 else NA_real_ }
#' The Methods sentence and STROBE-MR item for a power calculation (pw from one of the three functions).
# Round 119 (I-361): a power that is not a number (saved before the check above) is never written as "NaN%"
#' Round 134 (A-170): binary outcome, logistic regression (Burgess 2014, Int J Epidemiol 43:922, PMID 24608958): NCP = N R2 K(1 - K) log(OR)^2.
#' The mRnd formula puts the risk one SD above the mean in place of the slope, so away from OR 1 and with few cases its power is too high
#' (OR > 1) or too low (OR < 1): N 20,000, 2 % cases, OR 1.8, R2 0.03 gives 0.78, and 2,500 simulated studies gave 0.51 (this formula 0.52).
.power_saved <- function(p) { if (!is.null(p$text) && grepl("(mRnd; binary outcome)", p$text, fixed = TRUE)) p$text <- paste(p$text, "OUTDATED: this value was calculated by an earlier version of MR Studio with the mRnd formula only, which can be far from the real power of a binary outcome; calculate the power again on the Check screen.")
  b <- suppressWarnings(as.numeric(sub("^.*observational estimate (-?[0-9.]+(e-?[0-9]+)?) \\(variances of both traits 1.*$", "\\1", p$text %||% ""))); if (isTRUE(abs(b) > 1)) p$text <- paste(p$text, "OUTDATED: an observational estimate outside -1 to 1 is not possible when both variances are 1; calculate the power again on the Check screen."); p }   # Round 136 (A-527)
mr_power_logistic <- function(N = NULL, alpha = 0.05, K, OR, R2xz, power_target = NULL) {
  .mr_pw_check(alpha, R2xz, N, power_target)
  if (!is.finite(K) || K <= 0 || K >= 1) stop("K, the share of cases in the study (cases / all participants), must be between 0 and 1.", call. = FALSE)
  if (!is.finite(OR) || OR <= 0 || OR == 1) stop("The odds ratio must be positive and not 1.", call. = FALSE)
  one <- R2xz * K * (1 - K) * log(OR)^2; out <- list(calculator = "binary outcome, logistic regression")
  if (!is.null(N)) { ncp <- N * one; out <- c(out, list(N = N, ncp = ncp, power = 1 - stats::pchisq(stats::qchisq(1 - alpha, 1), 1, ncp), f = 1 + N * R2xz / (1 - R2xz))) }
  if (!is.null(power_target)) out$n_needed <- ceiling((stats::qnorm(1 - alpha / 2) + stats::qnorm(power_target))^2 / one)
  out
}
# Round 138 (A-589): an error text can hold a path or, from a package, a request with its token; people send pictures of such messages
# Round 146 (A-751): when a file cannot be opened, R says "cannot open the connection" and gives the file and the reason only as a warning.
# io_watch() keeps the last such warning of a task, and msg_clean() puts the file, its folder and the reason into the message.
.IO <- new.env(parent = emptyenv())
io_watch <- function(expr) { .IO$last <- NULL
  withCallingHandlers(expr, warning = function(w) { m <- conditionMessage(w); if (grepl("^cannot open (compressed |bzip2-ed |URL )?file '", m)) .IO$last <- m }) }
.io_up <- function(d) { for (i in 1:60) { if (dir.exists(d)) return(d); u <- dirname(d); if (identical(u, d)) break; d <- u }; NA_character_ }   # the nearest folder above that exists
.io_why <- function(x) { m <- .IO$last; if (is.null(m) || !any(grepl("cannot open the connection", x, fixed = TRUE))) return(x)
  g <- regmatches(m, regexec("^cannot open [^']*'(.*)'(?:, probable reason '(.*)'|: (.*))$", m, perl = TRUE))[[1]]; if (length(g) != 4L) return(x)
  f <- g[2]; r <- paste0(g[3], g[4]); nm <- sub("\\.tmp-[0-9]+$", "", basename(f)); d <- dirname(f)
  say <- if (grepl("No space left", r, fixed = TRUE)) sprintf("the file %s could not be written, because the disk is full. Free some space on the disk and try again.", nm)
    else if (!dir.exists(d) && !is.na(up <- .io_up(d)) && file.access(up, 2L) != 0L) sprintf("the file %s could not be written, because this folder does not allow changes: %s", nm, up)
    else if (!dir.exists(d)) sprintf("the file %s could not be opened, because its folder is not there any more. Check that the disk is connected and that the folder was not moved: %s", nm, d)
    else if (!file.exists(f) && grepl("No such file", r, fixed = TRUE)) sprintf("the file %s is missing. It should be in this folder: %s", nm, d)
    else sprintf("the file %s could not be opened (%s). Close it if it is open in another program, and check that this folder allows changes: %s", nm, r, d)
  gsub("cannot open the connection", say, x, fixed = TRUE) }
msg_clean <- function(x) {
  x <- .io_why(as.character(x)); lt <- if (exists("ldlink_token_get", mode = "function")) ldlink_token_get() else NULL; x <- redact(x, c(lt, character()))
  for (h in unique(c(path.expand("~"), suppressWarnings(normalizePath("~", winslash = "/", mustWork = FALSE)), Sys.getenv("HOME"), Sys.getenv("USERPROFILE")))) { h <- sub("[/\\\\]+$", "", h); if (nchar(h) > 4L) for (v in unique(c(h, gsub("\\", "/", h, fixed = TRUE)))) x <- gsub(v, "~", x, fixed = TRUE) }
  x }
# Round 138 (A-577): a power is never exactly 100 % or 0 %, so the rounding does not say so
.power_pct <- function(x) if (x > .995) "above 99%" else if (x < .005) "below 1%" else sprintf("%.0f%%", 100 * x)
power_text <- function(pw, alpha, effect_txt) if (!is.finite(pw$power %||% NA_real_) || !is.finite(pw$ncp %||% NA_real_)) sprintf("Statistical power was not reported: the calculation for %s did not give a valid result (the hypothesised effect is outside the range the formula of Brion et al. allows).", effect_txt) else sprintf("Statistical power was calculated as by %s (%s) for %s at alpha %s: with N = %s and the variance of the exposure explained by the instruments R2 = %s, power was %s (non-centrality parameter %s)%s.",
  if (isTRUE(pw$logistic)) "Burgess (Int J Epidemiol 2014;43:922-929)" else "Brion et al.", if (isTRUE(pw$logistic)) pw$calculator else paste0("mRnd; ", pw$calculator), effect_txt, format(alpha), format(pw$N, big.mark = ",", scientific = FALSE), trimws(formatC(pw$r2xz %||% NA_real_, digits = 3, format = "g")), .power_pct(pw$power), trimws(formatC(pw$ncp, digits = 3, format = "g")),
  paste0(if (!is.null(pw$n_needed)) sprintf("; %s participants would give the target power%s", format(pw$n_needed, big.mark = ",", scientific = FALSE), if (isTRUE(is.finite(pw$power_target))) sprintf(" of %s%%", format(100 * pw$power_target)) else "") else "", if (isTRUE(is.finite(pw$power_mrnd))) sprintf("; the mRnd formula of Brion et al., which uses the difference in risk one SD above the mean, gives %s", .power_pct(pw$power_mrnd)) else ""))
#' Power of one pair, with N, R2xz and K filled from the pair; only the hypothesised effect (and for 2SLS beta_OLS) is asked.
#' effect: beta per SD of the exposure (continuous outcome) or the odds ratio per SD (binary outcome).
pair_power <- function(exp_id, out_id, effect, alpha = 0.05, power_target = 0.8, bOLS = NA_real_, pthr = 5e-8, p = NULL) {
  if (is.null(p)) p <- pair_input(exp_id, out_id, pthr)
  d <- p$input$data; d <- d[d$mr_keep %in% TRUE, , drop = FALSE]; sx <- p$ledger$x_scale %||% "unknown"
  if (identical(sx, "binary")) stop("Power is not calculated for a binary exposure: its effects are log odds, which have no variance explained on the observed scale, and the formula needs one.", call. = FALSE)
  r2 <- pair_r2xz(d, sx); effect <- suppressWarnings(as.numeric(effect))
  if (!is.finite(r2)) stop("The variance of the exposure explained by the instruments cannot be computed: the exposure needs EAF or sample sizes.", call. = FALSE)
  if (!is.finite(effect)) stop("Enter the effect you want to detect.", call. = FALSE)
  if (identical(p$input$outcome_scale, "log_or")) {
    cc <- p$binary$y %||% list(); nc <- cc$ncase; nn <- cc$ncontrol
    if (!is.finite(nc %||% NA) || !is.finite(nn %||% NA)) stop("The numbers of cases and controls of the outcome GWAS are needed for a binary outcome.", call. = FALSE)
    N <- nc + nn; K <- nc / N; pw <- mr_power_logistic(N, alpha, K, effect, r2, power_target); pw$logistic <- TRUE; pw$K <- K; pw$power_mrnd <- tryCatch(mr_power_binary(N, alpha, K, effect, r2)$power, error = function(e) NA_real_)
    eff <- sprintf("an odds ratio of %s per SD of the exposure (K, the share of cases in the outcome GWAS, %s; not the population prevalence)", format(effect), trimws(formatC(K, digits = 3, format = "g")))
  } else {
    N <- stats::median(d$n_y); if (!is.finite(N)) stop("The sample size of the outcome GWAS is needed.", call. = FALSE)
    bO <- suppressWarnings(as.numeric(bOLS))
    if (isTRUE(abs(bO) > 1)) stop(sprintf("The observational estimate must be in SD of the outcome per SD of the exposure, so it lies between -1 and 1; %s is not possible. Convert it to SD units, or leave the field empty.", format(bO)), call. = FALSE)   # Round 136 (A-527)
    pw <- if (is.finite(bO)) mr_power_2sls(N, alpha, effect, bO, r2, 1, 1, power_target) else mr_power_yz(N, alpha, effect, r2, 1, 1, power_target)
    eff <- sprintf("a causal effect of %s SD of the outcome per SD of the exposure%s (variances of both traits 1, as for standardised traits)", format(effect), if (is.finite(bO)) sprintf(", observational estimate %s", format(bO)) else "")
  }
  pw$r2xz <- r2; pw$alpha <- alpha; pw$power_target <- power_target; pw$effect <- effect; pw$text <- power_text(pw, alpha, eff)
  pw$exposure <- p$exposure_label; pw$outcome <- p$outcome_label
  pw
}
#' Round 109: the 1000 Genomes population for GSMR's LD matrix: the population the pair carries (gsmr_pop), else European.
gsmr_pop <- function(input) { p <- input$ld_pop %||% "EUR"; if (is.na(ld_pop_for(p))) "EUR" else ld_pop_for(p) }
ld_label <- function(input) { p <- gsmr_pop(input); paste0(LD_POP_NAMES[[p]], " (", p, ")", if (!is.null(input$ld_pop) && (is.na(ld_pop_for(input$ld_pop)) || isTRUE(attr(input$ld_pop, "clump")))) "; no panel matches the ancestry of the data, so the LD may not fit it" else "") }

# ---- Round 128: one row per variant, on the right alleles ----------------------------------------------------------------------
#' TRUE when two allele pairs are the same variant, on either strand.
same_alleles <- function(a1, a2, b1, b2) {
  u <- function(x) toupper(as.character(x)); cp <- function(x) chartr("ACGT", "TGCA", x); st <- function(x, y) paste(pmin(x, y), pmax(x, y))
  a <- st(u(a1), u(a2)); (a == st(u(b1), u(b2)) | a == st(cp(u(b1)), cp(u(b2)))) %in% TRUE
}
#' A-011: a file can hold a variant ID twice (a variant with three alleles is two rows). The first row is the standard one and the others
#' are kept in the table repeated_rows. Where the first row has other alleles than the variant in `ref` and another row has the same, that row is used.
match_repeated <- function(d, ref, dir) {
  if (!nrow(d) || !lib_table_exists(dir, "repeated_rows")) return(list(d = d, n = 0L))
  a <- lib_table_read(dir, "repeated_rows"); a$key <- .vkey(a)$key; r <- match(a$key, ref$key)
  a <- a[!is.na(r) & same_alleles(a$ea, a$oa, ref$ea[r], ref$oa[r]), , drop = FALSE]; a <- a[!duplicated(a$key), , drop = FALSE]
  r <- match(d$key, ref$key); i <- which(!is.na(r) & !same_alleles(d$ea, d$oa, ref$ea[r], ref$oa[r]) & d$key %in% a$key)
  for (cn in intersect(names(d), names(a))) d[[cn]][i] <- a[[cn]][match(d$key[i], a$key)]
  list(d = d, n = length(i))
}
#' A-014: OpenGWAS gives the effect of a proxy on the alleles of the instrument. It matches them by letters, so for a proxy that is
#' itself palindromic (A/T or C/G) on the other strand the effect is on the wrong allele. Such a proxy is used only when the frequency
#' given for the instrument's allele and the panel's frequency of that allele are on the same side of 0.5, both with a minor allele
#' frequency of at most 0.42. `fq` is the panel table (SNP, A1, A2, MAF) of the instruments and their proxies. TRUE: left out.
pal_proxy_bad <- function(d, fq, panel_eaf = FALSE) {
  px <- if ("proxy_snp" %in% names(d)) as.character(d$proxy_snp) else rep("", nrow(d)); px[is.na(px)] <- ""
  j <- match(px, fq$SNP); pal <- nzchar(px) & paste0(fq$A1[j], fq$A2[j]) %in% c("AT", "TA", "CG", "GC")
  k <- match(d$key, fq$SNP); ea <- toupper(as.character(d$ea)); oa <- toupper(as.character(d$oa))
  pan <- ifelse(ea == fq$A1[k] & oa == fq$A2[k], fq$MAF[k], ifelse(ea == fq$A2[k] & oa == fq$A1[k], 1 - fq$MAF[k], NA_real_))
  e <- if ("eaf" %in% names(d) && !panel_eaf) suppressWarnings(as.numeric(d$eaf)) else rep(NA_real_, nrow(d))
  clear <- function(f) is.finite(f) & pmin(f, 1 - f) <= PAL_CUT + 1e-9
  pal & !(clear(e) & clear(pan) & (e < 0.5) == (pan < 0.5)) %in% TRUE
}
#' Round 134 (A-171): OpenGWAS finds proxies with European LD only (help page of ieugwasr::associations). For a dataset of another ancestry
#' the r2 of every proxy with its instrument is therefore looked up in the 1000 Genomes panel of that ancestry; NA when it cannot be known there.
.PROXY_R2 <- new.env(parent = emptyenv())
proxy_r2_here <- function(key, proxy, pop, dir = ld_panel_dir(), bin = plink_bin(), kb = 2000) {
  id <- paste(pop, paste(key, proxy, collapse = ";")); if (!is.null(.PROXY_R2[[id]])) return(.PROXY_R2[[id]])
  tmp <- tempfile("pxr2-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE); f <- function(x) file.path(tmp, x)
  writeLines(unique(key), f("k.txt")); writeLines(unique(c(key, proxy)), f("a.txt"))
  o <- suppressWarnings(system2(bin, c("--bfile", shQuote(file.path(dir, pop)), "--extract", shQuote(f("a.txt")), "--r2", "--ld-snp-list", shQuote(f("k.txt")), "--ld-window-kb", kb, "--ld-window", "999999", "--ld-window-r2", "0",
                                  "--threads", "1", "--memory", "1500", "--out", shQuote(f("ld"))), stdout = TRUE, stderr = TRUE))
  none <- any(grepl("No variants remaining|No valid entries|No valid variants specified by --ld-snp", o))
  if (!file.exists(f("ld.ld"))) { if (none) return(rep(NA_real_, length(key))); stop("PLINK could not compute the LD of the proxies.", call. = FALSE) }
  x <- utils::read.table(f("ld.ld"), header = TRUE, stringsAsFactors = FALSE); r <- suppressWarnings(as.numeric(x$R2[match(paste(key, proxy), paste(x$SNP_A, x$SNP_B))]))
  assign(id, r, envir = .PROXY_R2); r
}
#' The proxies of a dataset that is not European, checked in the panel of its ancestry: list(d, ld), ld NULL when there is nothing to say.
.proxy_ld <- function(d, px, i, ancestry, rsq, r2) {
  pop <- ld_pop_for(ancestry); if (length(pop) != 1L || identical(pop, "EUR") || !length(i)) return(list(d = d, ld = NULL))
  if (is.na(pop)) return(list(d = d, ld = list(checked = FALSE, pop = "", n = 0L, of = length(i))))   # mixed, other or not stated: no panel of its own
  rdy <- .panel_ready(pop); v <- if (rdy) tryCatch(r2(d$key[i], px[i], pop), error = function(e) NULL) else NULL
  if (is.null(v)) return(list(d = d, ld = list(checked = FALSE, failed = rdy, pop = pop, n = 0L, of = length(i))))   # Round 134 (A-189): an installed panel that could not be read is not called "not installed"
  bad <- !(is.finite(v) & v >= rsq - 1e-9)
  list(d = if (any(bad)) d[-i[bad], , drop = FALSE] else d, ld = list(checked = TRUE, pop = pop, rsq = rsq, n = sum(bad), of = length(i), ids = as.list(as.character(d$key[i[bad]])), proxies = as.list(px[i[bad]]), r2 = as.list(ifelse(is.finite(v[bad]), formatC(v[bad], digits = 2, format = "f"), "unknown"))))
}
proxy_ld_text <- function(o) { L <- o$ld; if (is.null(L)) return(""); none <- !nzchar(L$pop %||% ""); p <- if (none) "" else sprintf("1000 Genomes %s panel", LD_POP_NAMES[[L$pop]])
  if (none) return(sprintf(" OpenGWAS finds proxies with European LD only; the %d prox%s used here could not be checked, because the ancestry of the dataset is mixed, not stated or without a 1000 Genomes panel of its own, so %s may be poorly correlated with the instrument in this dataset.", as.integer(L$of), if (L$of == 1L) "y" else "ies", if (L$of == 1L) "it" else "they"))
  if (!isTRUE(L$checked)) return(sprintf(" OpenGWAS finds proxies with European LD only; the %d prox%s used here could not be checked, because %s, so %s may be poorly correlated with the instrument in this ancestry.", as.integer(L$of), if (L$of == 1L) "y" else "ies", if (isTRUE(L$failed)) sprintf("PLINK could not read the %s", p) else sprintf("the %s is not installed", p), if (L$of == 1L) "it" else "they"))
  n <- as.integer(L$n); if (n < 1L) return(sprintf(" OpenGWAS finds proxies with European LD only; the r2 of every proxy with its instrument was at least %s in the %s too.", format(L$rsq), p))
  sprintf(" OpenGWAS finds proxies with European LD only; %d instrument%s (%s) %s left out and counted as absent, because the r2 between the instrument and its proxy is below %s, or not known, in the %s.", n, if (n == 1L) "" else "s",
    paste(sprintf("%s through %s, r2 %s", unlist(L$ids), unlist(L$proxies), unlist(L$r2)), collapse = "; "), if (n == 1L) "was" else "were", format(L$rsq), p) }
pal_proxy_check <- function(d, dir, ancestry, panel_eaf = FALSE, freq = ld_panel_freq_cached, rsq = 0.8, r2 = proxy_r2_here) {
  rsq <- suppressWarnings(as.numeric(rsq)); if (length(rsq) != 1L || !is.finite(rsq)) rsq <- 0.8
  p0 <- if ("proxy_snp" %in% names(d)) as.character(d$proxy_snp) else character(); L <- .proxy_ld(d, p0, which(!is.na(p0) & nzchar(p0)), ancestry, rsq, r2)
  z <- .pal_proxy_check(L$d, dir, ancestry, panel_eaf, freq); if (!is.null(L$ld)) { if (is.null(z$out)) z$out <- list(checked = TRUE, n = 0L, unchecked = 0L); z$out$ld <- L$ld }; z
}
.pal_proxy_check <- function(d, dir, ancestry, panel_eaf = FALSE, freq = ld_panel_freq_cached) {
  px <- if ("proxy_snp" %in% names(d)) as.character(d$proxy_snp) else character(); i <- which(!is.na(px) & nzchar(px))
  if (!length(i)) return(list(d = d, out = NULL))
  pop <- ld_pop_for(ancestry); fb <- length(pop) != 1L || is.na(pop); if (fb) pop <- "EUR"   # Round 134 (A-168): fb, no panel for this ancestry: said in the text
  fq <- if (identical(freq, ld_panel_freq_cached) && !.panel_ready(pop)) NULL else tryCatch(freq(dir, c(d$key[i], px[i]), pop), error = function(e) NULL)
  # without the panel, or for a proxy that is not in it, the alleles of the proxy are not known: it is used, and named as not checked
  if (is.null(fq)) return(list(d = d, out = list(checked = FALSE, pop = pop, fallback = fb, n = 0L, unchecked = length(i), unchecked_ids = as.list(as.character(d$key[i])))))
  b <- pal_proxy_bad(d, fq, panel_eaf); u <- i[!(px[i] %in% fq$SNP)]
  list(d = d[!b, , drop = FALSE], out = list(checked = TRUE, pop = pop, fallback = fb, n = sum(b), ids = as.list(as.character(d$key[b])), proxies = as.list(px[b]), unchecked = length(u), unchecked_ids = as.list(as.character(d$key[u]))))
}
#' The sentences about them, for the Methods; "" when none was left out and all were checked.
proxy_unchecked_text <- function(o) { u <- as.integer(o$unchecked %||% 0L); if (!length(u) || u < 1L) return("")
  sprintf(" For %d instrument%s found through a proxy (%s) it was not checked whether the proxy is itself palindromic, because %s; if one is, its effect may belong to the other allele.", u, if (u == 1L) "" else "s",
    paste(unlist(o$unchecked_ids), collapse = ", "), if (isTRUE(o$checked)) "the proxy is not in the LD reference panel" else "the LD reference panel was not installed") }
proxy_fallback_text <- function(o) if (isTRUE(o$fallback)) " The ancestry of the outcome GWAS has no 1000 Genomes panel of its own, so the proxies were checked with the frequencies of the European panel, which may not fit it." else ""
proxy_strand_text <- function(o) paste0(.pal_text(o), proxy_ld_text(o))
.pal_text <- function(o) { n <- as.integer(o$n %||% 0L); if (!length(n) || n < 1L) return(paste0(proxy_unchecked_text(o), proxy_fallback_text(o)))
  paste0(sprintf(" %d instrument%s found only through a proxy that is itself palindromic (%s) %s left out and counted as absent, because allele frequencies did not confirm which allele the effect belongs to.", n, if (n == 1L) "" else "s",
    paste(sprintf("%s through %s", unlist(o$ids), unlist(o$proxies)), collapse = ", "), if (n == 1L) "was" else "were"), proxy_unchecked_text(o), proxy_fallback_text(o)) }

# ---- Round 119 (I-127): palindromic variants, before and after ----------------------------------------------------------------
PAL_CUT <- 0.42   # TwoSampleMR::harmonise_data: a palindromic variant with minor allele frequency above 0.42 cannot be aligned by frequency
PAL_WHAT <- c(kept_aligned = "kept, aligned by allele frequency", kept_flipped = "kept, strand flipped by allele frequency", kept_forward = "kept, both datasets taken as forward strand",
              drop_maf = "dropped: minor allele frequency above the cut-off", drop_nofreq_x = "dropped: the exposure has no allele frequency", drop_nofreq_y = "dropped: the outcome has no allele frequency",
              drop_disagree = "dropped: allele frequencies disagree", drop_all = "dropped: every palindromic variant was left out")
#' Apply another cut-off to palindromic variants after harmonisation with action 2 (sensitivity runs only). Below 0.42 more variants are
#' dropped; above it, variants TwoSampleMR left out are aligned by the same rule (frequencies on opposite sides of 0.5 mean the other strand).
#' nofreq = "forward": a palindromic variant of a dataset without frequencies is kept as if both datasets were on the forward strand.
#' Round 128: the cut-off holds for both datasets, as in TwoSampleMR (A-012); a frequency exactly at the cut-off is kept, as there.
#' `turned` says which variants were swapped or turned round by the harmonisation, for the label of those brought back (A-010).
pal_rule <- function(d, pal_v, cut, nofreq = "drop", turned = rep(FALSE, nrow(d))) {
  if (!is.finite(cut) || cut < 0.30 || cut > 0.49) stop("The cut-off for ambiguous palindromic variants must be between 0.30 and 0.49.", call. = FALSE)
  maf <- pmax(pmin(d$eaf_x, 1 - d$eaf_x), pmin(d$eaf_y, 1 - d$eaf_y)); both <- is.finite(d$eaf_x) & is.finite(d$eaf_y)
  tight <- pal_v & d$mr_keep & both & is.finite(maf) & maf > cut + 1e-9; d$mr_keep[tight] <- FALSE; d$harmonise_action[tight] <- "dropped_palindromic"
  loose <- pal_v & !d$mr_keep & d$harmonise_action == "dropped_palindromic" & both & maf <= cut + 1e-9
  if (any(loose)) { fl <- loose & (d$eaf_x - 0.5) * (d$eaf_y - 0.5) < 0; d$beta_y[fl] <- -d$beta_y[fl]; d$eaf_y[fl] <- 1 - d$eaf_y[fl]; d$mr_keep[loose] <- TRUE; d$harmonise_action[loose] <- ifelse(fl[loose] | turned[loose], "flipped", "aligned") }
  if (identical(nofreq, "forward")) { nf <- pal_v & !d$mr_keep & d$harmonise_action == "dropped_palindromic" & !both; d$mr_keep[nf] <- TRUE; d$harmonise_action[nf] <- ifelse(turned[nf], "flipped", "aligned") }
  d
}
#' One row per palindromic variant, kept or dropped, with what happened to it (Check card, Instrument review table, supplement sheet).
pal_table <- function(d, pal_v, cut = PAL_CUT, action = 2L) {
  if (!any(pal_v)) return(list()); k <- which(pal_v); maf <- pmin(d$eaf_x, 1 - d$eaf_x); mafy <- pmin(d$eaf_y, 1 - d$eaf_y)
  what <- vapply(k, function(i) { if (d$mr_keep[i]) { if (!is.finite(d$eaf_x[i]) || !is.finite(d$eaf_y[i])) "kept_forward" else if (identical(d$harmonise_action[i], "flipped")) "kept_flipped" else "kept_aligned" }
    else if (identical(as.integer(action), 3L)) "drop_all" else if (!is.finite(d$eaf_x[i])) "drop_nofreq_x" else if (!is.finite(d$eaf_y[i])) "drop_nofreq_y" else if (max(maf[i], mafy[i]) > cut + 1e-9) "drop_maf" else "drop_disagree" }, "")
  lapply(seq_along(k), function(j) { i <- k[j]; list(id = d$variant_id[i], ea = d$ea[i], oa = d$oa[i], eaf_x = d$eaf_x[i], eaf_y = d$eaf_y[i], maf = maf[i], what = what[j], why = unname(PAL_WHAT[what[j]]), keep = isTRUE(d$mr_keep[i]), bx = d$beta_x[i], sx = d$se_x[i], by = d$beta_y[i], sy = d$se_y[i], w_share = { w <- d$beta_x^2 / d$se_y^2; wk <- sum(w[d$mr_keep], na.rm = TRUE); w[i] / (wk + if (d$mr_keep[i]) 0 else w[i]) }) })
}
pal_summary <- function(tab) { if (!length(tab)) return("No palindromic (A/T or C/G) variant among the instruments.")
  w <- vapply(tab, `[[`, "", "what"); n <- length(w); kp <- sum(startsWith(w, "kept")); dr <- n - kp
  sprintf("%d palindromic (A/T or C/G): %s%s.", n, if (kp) sprintf("%d kept (%s)", kp, paste(sprintf("%d %s", as.integer(table(w[startsWith(w, "kept")])), sub("^kept, ", "", PAL_WHAT[names(table(w[startsWith(w, "kept")]))])), collapse = ", ")) else "none kept",
    if (dr) sprintf(", %d dropped (%s)", dr, paste(sprintf("%d %s", as.integer(table(w[startsWith(w, "drop")])), sub("^dropped: ", "", PAL_WHAT[names(table(w[startsWith(w, "drop")]))])), collapse = ", ")) else "") }

# ---- Round 109: harmonisation action as a sensitivity setting (TwoSampleMR::harmonise_data action 1, 2 or 3) ----
HARM_ACTIONS <- c("1" = "all alleles assumed on the forward strand", "2" = "palindromic variants aligned by allele frequency (those too close to 0.5 dropped)", "3" = "every palindromic variant dropped")
#' The same pair with another harmonisation action, run as its own labelled pair (the primary stays as it is).
studio_run_harm <- function(h, exp_id, out_id, action, methods = c("ivw_mre", "egger"), ci_level = 0.95, idx, params = NULL, pthr = 5e-8, pal = NULL, prev = NULL) {
  action <- as.integer(action); inp <- pair_input(exp_id, out_id, pthr, action = if (!is.null(pal)) 2L else action, pal = pal)   # Round 119 (I-127): pal, another cut-off or forward strand without frequencies
  kept <- nrow(.used_data(inp$input$data, params$min_f)); pl <- sens_method_plan(methods, kept, detectors = FALSE)   # a different variant set: the detectors run again
  lab <- if (!is.null(pal)) sprintf("%s [palindromic: MAF cut-off %s%s]", inp$exposure_label, format(as.numeric(pal$cut %||% PAL_CUT)), if (identical(pal$nofreq, "forward")) ", no-frequency forward" else "") else sprintf("%s [harmonisation: action %d]", inp$exposure_label, action)
  r <- studio_run(h, lab, inp$outcome_label, inp$input, pl$run, ci_level, idx = idx, params = params, steiger_in = .sens_steiger_in(pl$run, inp, prev))
  L <- inp$ledger; r$kept <- kept; r$label <- lab; r$not_run <- .sens_not_run(pl$left, r$left_out); r$counts <- list(flipped = L$flipped, dropped_palindromic = L$dropped_palindromic, dropped_mismatch = L$dropped_mismatch, kept = kept); r
}

# ---- Round 116 (I-23): validation of a study before it runs ------------------------------------------------------------------
# The datasets of the study (dataset_validate, cached next to each dataset until its data file changes) and the study-level checks:
# the same GWAS as exposure and outcome, sex and ancestry of the datasets, sample overlap answered (exposure-outcome for every pair,
# every pair of exposures of a multivariable model), a valid correlation matrix, near-collinear exposures, mediator roles.
dataset_validate_cached <- function(name, root = studies_root()) {
  dir <- file.path(library_dir(root), basename(name)); fs <- c(lib_table_path(dir, "standardised"), file.path(dir, "standardised.csv"), file.path(dir, "recipe.json"))
  fs <- fs[file.exists(fs)]; sig <- paste(vapply(fs, function(f) paste(file.size(f), format(file.mtime(f), "%Y%m%d%H%M%OS3")), ""), collapse = ";")
  sig <- paste0("rules-7;", sig)   # Round 117 (I-47, I-48): results saved under the earlier P value and sex rules are checked again
  cf <- file.path(dir, "validation.json"); c0 <- if (file.exists(cf)) tryCatch(jsonlite::fromJSON(cf), error = function(e) NULL) else NULL
  if (!is.null(c0) && identical(c0$sig, sig)) { r <- as.data.frame(c0$rows, stringsAsFactors = FALSE); if (!nrow(r)) r <- data.frame(level = character(), code = character(), what = character(), found = character(), action = character(), stringsAsFactors = FALSE); return(r) }
  ds <- library_dataset(name, root); f <- ds$recipe$facts %||% list(); f$unit <- ds$recipe$source$unit %||% f$unit
  f$ncase <- f$ncase %||% ds$recipe$source$ncase; f$ncontrol <- f$ncontrol %||% ds$recipe$source$ncontrol   # Round 119 (I-291): OpenGWAS case counts sit in the source
  f$scale_conv <- ds$recipe$scale_conversion   # Round 119 (I-291, option 3): a converted dataset says so
  r <- dataset_validate(ds$data, f, ogw = identical(ds$recipe$source$type, "opengwas")); rm(ds)
  tryCatch(atomic_write_text(cf, jsonlite::toJSON(list(sig = sig, checked_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), rows = r), auto_unbox = TRUE, dataframe = "rows")), error = function(e) NULL)
  r
}
.v_sex <- function(rec) { s <- tolower(rec$source$sex %||% rec$facts$sex %||% "")   # Round 118 (I-109): the import answer when there is no source
  if (!nzchar(s) && identical(rec$source$type, "opengwas")) s <- tolower(tryCatch({ ct <- ogw_catalogue_read(); x <- if (is.null(ct)) "" else ct$sex[ct$id == rec$source$id][1]; if (is.na(x)) "" else x }, error = function(e) ""))   # the saved catalogue only, never a network call
  .sex_class(s) }
#' Round 117 (I-48): "Males and Females", "both", "combined" are sex-combined; female or male words alone are sex-specific; "NA", "not reported"
#' and "unknown" are unknown (no rule fires). Words are matched whole, so "males" inside "females" does not count.
.sex_class <- function(s) { s <- trimws(tolower(paste(s, collapse = " "))); if (is.na(s)) s <- ""
  w <- strsplit(gsub("[^a-z]+", " ", s), " ")[[1]]; w <- w[nzchar(w)]
  if (!length(w) || all(w %in% c("na", "n", "a", "not", "reported", "unknown", "unspecified", "missing", "none"))) return("")
  fem <- any(w %in% c("female", "females", "women", "woman", "girls")); mal <- any(w %in% c("male", "males", "men", "man", "boys"))
  if (any(w %in% c("both", "combined", "mixed", "all")) || (fem && mal) || grepl("sex combined|sex-combined", s)) "both" else if (fem) "female" else if (mal) "male" else "" }
#' Round 134 (A-174): two datasets of one trait, by the trait of the source or the library name; IDs, brackets, years and names of consortia do not count.
.trait_core <- function(rec) { s <- rec$source$trait; if (is.null(s) || !nzchar(s)) s <- rec$facts$name %||% rec$trait %||% ""
  s <- sub(" *[|][|] *id:.*$", "", s); s <- tolower(gsub("\\([^)]*\\)|\\[[^]]*\\]", " ", s)); s <- gsub("[^a-z0-9]+", " ", s)
  s <- gsub("\\b(giant|ukb|ukbb|uk biobank|finngen|glgc|cardiogramplusc4d|cardiogram|diagram|magic|pgc|mvp|bbj|biobank japan|biobank|gwas|exposure|outcome|consortium|meta analysis|(19|20)[0-9][0-9])\\b", " ", s); trimws(gsub(" +", " ", s)) }
.same_trait <- function(a, b) { x <- .trait_core(a); y <- .trait_core(b); nchar(x) > 2L && identical(x, y) }
study_validate <- function(h, pairs = NULL, root = studies_root()) {
  pairs <- pairs %||% (ui_state_get(h$con, "pairs") %||% list()); rows <- list()
  add <- function(..., dataset = "") { r <- .vrow(...); r$dataset <- dataset; rows[[length(rows) + 1L]] <<- r }
  ids <- unique(unlist(lapply(pairs, function(p) c(unlist(p$ex), unlist(p$out))))); lib <- ids[startsWith(ids, "lib:")]
  rec <- lapply(stats::setNames(lib, lib), function(i) tryCatch(library_recipe(sub("^lib:", "", i), root), error = function(e) NULL))
  nm <- function(i) ds_check_name(i, sub("^lib:", "", i))   # Round 119 (I-126d): library name with the source trait and ID
  for (i in lib) { v <- tryCatch(dataset_validate_cached(sub("^lib:", "", i), root), error = function(e) .vrow("BLOCK", "A1", "Dataset", conditionMessage(e), "Import or download it again."))
    if (nrow(v)) { v$dataset <- nm(i); rows[[length(rows) + 1L]] <- v[, c(VALID_COLS, "dataset")] } }
  if (length(setdiff(ids, lib))) add("INFO", "H32", "Simulated traits", "The simulated traits are built without errors; their checks pass by construction.")
  same_gwas <- function(a, b) { ra <- rec[[a]]; rb <- rec[[b]]; if (identical(a, b)) return(TRUE); if (is.null(ra) || is.null(rb)) return(FALSE)
    (identical(ra$source$type, "opengwas") && identical(ra$source$id, rb$source$id) && !is.null(ra$source$id)) || (!is.null(ra$original$sha256) && identical(ra$original$sha256, rb$original$sha256)) }
  ov <- tryCatch(overlap_get(h), error = function(e) list()); mvo <- tryCatch(mv_overlap_get(h), error = function(e) list())
  for (p in pairs) { ex <- unlist(p$ex); out <- unlist(p$out); lab <- sprintf("%s -> %s", paste(vapply(ex, nm, ""), collapse = " + "), nm(out))
    if (!all(c(ex, out) %in% lib)) next
    for (e in ex) if (same_gwas(e, out)) add("BLOCK", "G27", "Same GWAS on both sides", sprintf("%s: the exposure %s and the outcome are the same GWAS.", lab, nm(e)), "Choose a different GWAS for the outcome.", dataset = lab)
    for (pr in mv_overlap_pairs(ex)) if (same_gwas(pr[1], pr[2])) add("BLOCK", "G27", "Same GWAS twice among the exposures", sprintf("%s: the exposures %s and %s are the same GWAS.", lab, nm(pr[1]), nm(pr[2])), "Their direct effects cannot be told apart. Keep only one of them.", dataset = lab)   # Round 134 (A-428)
    for (e in ex) if (!same_gwas(e, out) && .same_trait(rec[[e]], rec[[out]])) add("REVIEW", "G27", "Same trait on both sides", sprintf("%s: the exposure %s and the outcome are two GWAS of the same trait.", lab, nm(e)), "The estimate then only shows how well the two GWAS agree (near 1 is expected). Choose another outcome unless this is a planned check.", dataset = lab)   # Round 134 (A-174)
    sx <- vapply(c(ex, out), function(i) .v_sex(rec[[i]]), "")
    if (any(sx == "female") && any(sx == "male")) add("BLOCK", "G29", "Sex of the samples", sprintf("%s mixes a female-only and a male-only GWAS.", lab), "Use GWAS of the same sex, or sex-combined ones.", dataset = lab)
    else if (any(sx %in% c("female", "male")) && any(sx == "both")) add("REVIEW", "G29", "Sex of the samples", "A sex-specific GWAS combined with a sex-combined one.", "Effects may differ by sex; say so in the limitations.", dataset = lab)
    an <- unique(stats::na.omit(vapply(c(ex, out), function(i) toupper(rec[[i]]$facts$ancestry %||% NA_character_), "")))
    an <- an[!vapply(an, .is_placeholder, TRUE)]   # Round 119 (I-238): an unstated ancestry is not a second ancestry
    if (length(an) > 1) add("REVIEW", "G28", "Ancestry", sprintf("GWAS of different ancestries (%s).", paste(an, collapse = ", ")), "Two-sample MR assumes one population; report it as a limitation.", dataset = lab)
    if (!isTRUE(p$noovl) && is.null(ov[[overlap_key(paste(ex, collapse = "|"), out)]])) add("REVIEW", "G30", "Sample overlap (exposure and outcome)", "The sample overlap question is not answered.", "Answer the sample overlap question on the Check screen.", dataset = lab)
    if (length(ex) > 1) {
      miss <- Filter(function(pr) is.null(mvo[[.mvo_key(pr[1], pr[2])]]), mv_overlap_pairs(ex))
      if (length(miss)) add("BLOCK", "G30", "Sample overlap between exposures", sprintf("%d pair%s of exposures with the overlap question not answered (%s).", length(miss), if (length(miss) == 1) "" else "s", paste(vapply(miss, function(pr) paste(nm(pr[1]), "and", nm(pr[2])), ""), collapse = "; ")), "Answer for every pair of exposures on the Check screen.", dataset = lab)
      for (pr in mv_overlap_pairs(ex)) { w <- mvo[[.mvo_key(pr[1], pr[2])]]$r_warn; if (length(w) && nzchar(w)) add("REVIEW", "H33", "Correlation between the exposures", sprintf("%s and %s: %s", nm(pr[1]), nm(pr[2]), w), "Check the value and its sign on the Check screen.", dataset = lab) }   # Round 134 (A-246)
      e <- tryCatch({ mv_corr_params(h, ex, list()); "" }, error = function(err) conditionMessage(err)); if (nzchar(e)) add("BLOCK", "H33", "Correlation matrix", e, "Check the overlap answers.", dataset = lab)
      inp <- tryCatch(mv_pair_input(ex, out), error = function(err) NULL)
      if (!is.null(inp)) { d <- inp$input$data; d <- d[d$mr_keep %in% TRUE, , drop = FALSE]; bx <- as.matrix(d[, grep("^beta_x_[0-9]+$", names(d)), drop = FALSE])
        dr <- .degenerate_reason(d); if (grepl("of the exposures", dr, fixed = TRUE)) add("BLOCK", "H33", "Exposures that cannot be told apart", sprintf("%s: %s.", lab, dr), "Keep only one of them, or choose another exposure.", dataset = lab)   # Round 134 (A-428)
        else if (ncol(bx) > 1 && nrow(bx) > 3) { cm <- suppressWarnings(stats::cor(bx)); hi <- which(abs(cm) > 0.9 & upper.tri(cm), arr.ind = TRUE)
          if (nrow(hi)) add("REVIEW", "H33", "Near-collinear exposures", sprintf("%s: the genetic associations of %s are correlated above 0.9.", lab, paste(sprintf("%s and %s (r = %.2f)", nm(ex[hi[, 1]]), nm(ex[hi[, 2]]), cm[hi]), collapse = "; ")), "Direct effects of near-collinear exposures are imprecise; consider dropping one.", dataset = lab) } } }
    if (!is.null(p$med)) { m <- p$med; if (any(c(m$m, unlist(m$ms)) %in% c(m$x, m$y))) add("BLOCK", "H34", "Mediator", sprintf("%s: a mediator is also the exposure or the outcome.", lab), "Choose a different mediator.", dataset = lab) }
  }
  r <- if (length(rows)) do.call(rbind, rows) else data.frame(level = character(), code = character(), what = character(), found = character(), action = character(), dataset = character(), stringsAsFactors = FALSE)
  if (nrow(r)) { r$found <- grammar_counts(r$found); r$action <- grammar_counts(r$action) }   # Round 117 (I-49)
  r <- r[!duplicated(r[, c("level", "code", "found", "dataset")]), , drop = FALSE]; r <- r[order(match(r$level, c("BLOCK", "REVIEW", "INFO"))), , drop = FALSE]; rownames(r) <- NULL
  if (!is.null(h$dir)) tryCatch({ rel <- "02_datasets/validation_summary.csv"; dir.create(file.path(h$dir, "02_datasets"), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(r, file.path(h$dir, rel), row.names = FALSE); manifest_register(h$dir, rel, role = "validation_summary") }, error = function(e) NULL)
  attr(r, "scale") <- scale_offers(lib, rec, rows, nm)
  r
}
#' Round 119 (I-291, option 3): the datasets of the study whose effects are on the 0/1 scale (with whether they can be converted, and why
#' not) or that are converted, for the Convert and Undo buttons of the Check step.
scale_offers <- function(lib, rec, rows, nm) {
  b10 <- unlist(lapply(rows, function(v) if (is.data.frame(v) && nrow(v)) v$dataset[v$code == "B10" & v$level == "REVIEW" & v$what == "Effects on the 0/1 scale"]))
  out <- list()
  for (i in lib) { rc <- rec[[i]]; if (is.null(rc)) next
    if (!is.null(rc$scale_conversion)) out[[length(out) + 1L]] <- list(id = i, name = nm(i), state = "converted", date = rc$scale_conversion$date %||% "", k = rc$scale_conversion$k)
    else if (nm(i) %in% b10) { kk <- scale_counts(rc)
      out[[length(out) + 1L]] <- list(id = i, name = nm(i), state = "flagged", can = !is.null(kk), k = if (is.null(kk)) NULL else kk$k,
        ncase = kk$ncase, ncontrol = kk$ncontrol, src = kk$src %||% "", pmid = kk$pmid %||% "",   # Round 119 (I-291 tick)
        src_key = kk$src_key %||% "", warn = as.list(scale_warnings(rc, kk)), manual = rc$manual_counts,   # Round 119 (I-294, I-295)
        why = if (is.null(kk)) "The numbers of cases and controls are not recorded in OpenGWAS or in the file. Enter them with their source to convert." else "") } }
  out
}

#' Round 118 (I-76): the methods of the run before the current one of a pair (archive/run_<time>/<pair>/04_tables), and those of them the
#' current run no longer has. NULL when there is no earlier run or nothing was dropped. The app offers to run the pair again with them;
#' the archived files themselves are left as they are.
# Round 136 (A-520): the IVW estimate of every earlier run kept in the archive, so the report can say that results were known before the last run
pair_run_history <- function(study, pair_folder) {
  fs <- sort(Sys.glob(file.path(study, "archive", "run_*", pair_folder, "04_tables", "ivw_mre_estimates.csv")))
  one <- function(f) tryCatch({ d <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character"); d <- d[d$estimand == "causal_effect", , drop = FALSE][1, , drop = FALSE]; g <- function(k) suppressWarnings(as.numeric(d[[k]] %||% NA))
    data.frame(run = basename(dirname(dirname(dirname(f)))), scale = as.character(d$scale %||% ""), estimate = g("estimate"), se = g("se"), ci_lower = g("ci_lower"), ci_upper = g("ci_upper"), ci_level = g("ci_level"), p = g("p"), n_ivs = g("n_ivs_used"), stringsAsFactors = FALSE) }, error = function(e) NULL)
  r <- do.call(rbind, lapply(fs, one)); if (is.null(r)) return(NULL); r <- r[is.finite(r$estimate), , drop = FALSE]; if (nrow(r)) r else NULL
}
pair_earlier_methods <- function(study, pair_folder, now = NULL) {
  runs <- sort(Sys.glob(file.path(study, "archive", "run_*", pair_folder, "04_tables")), decreasing = TRUE)
  if (!length(runs)) return(NULL)
  ids <- function(d) unique(sub("_(estimates|diagnostics)\\.csv$", "", basename(Sys.glob(file.path(d, "*_estimates.csv")) |> c(Sys.glob(file.path(d, "*_diagnostics.csv"))))))
  if (is.null(now)) now <- ids(file.path(study, "03_pairs", pair_folder, "04_tables"))
  old <- intersect(ids(runs[1]), names(METHOD_NAMES)); gone <- setdiff(old, c(now, "steiger", "loo"))
  if (!length(gone)) return(NULL)
  list(run = basename(dirname(dirname(runs[1]))), methods = as.list(old), dropped = as.list(gone), names = as.list(unname(METHOD_NAMES[gone])))
}

#' Round 118 (I-93): the saved analysis data of a pair checked again with the dataset validator (values_check), so results built on
#' data that fail it (odds ratios stored as beta, P or frequencies out of range) are never shown as valid, even when the dataset has
#' left the Data library. NULL when the data pass; else the problems, side by side.
pair_data_check <- function(pd, est = NULL) {
  d <- tryCatch(read_analysis_data(pd), error = function(e) NULL); if (is.null(d) || !all(c("beta_y", "se_y") %in% names(d))) return(NULL)   # Round 119 (I-397)
  sc <- unique(unlist(lapply(est %||% list(), function(m) vapply(m, function(e) as.character(e$scale %||% ""), ""))))
  side <- function(b, s, p, f, bin) { x <- data.frame(beta = b, se = s); if (!is.null(p)) x$p <- p; if (!is.null(f)) x$eaf <- f; values_check(x, bin)$block }
  g <- function(k) if (k %in% names(d)) d[[k]] else NULL
  by <- side(d$beta_y, d$se_y, g("p_y"), g("eaf_y"), "log_or" %in% sc); bx <- if (all(c("beta_x", "se_x") %in% names(d))) side(d$beta_x, d$se_x, g("p_x"), g("eaf_x"), FALSE) else character()
  if (!length(by) && !length(bx)) return(NULL)
  list(outcome = as.list(by), exposure = as.list(bx), text = paste(c(if (length(bx)) paste("Exposure data:", paste(bx, collapse = " ")), if (length(by)) paste("Outcome data:", paste(by, collapse = " "))), collapse = " "))
}

# ---- Round 119 (L4): external lookups with a dated cache, kept in the study so a replay never queries again ----
# One JSON map per source and build under 01_study_plan/lookups/: item key -> answer, each with its access date and the source version.
# Only missing keys are fetched; when the source cannot be reached the cached answers are still used and the rest are marked "not looked up".
LOOKUP_DIR <- file.path("01_study_plan", "lookups")
lookup_file <- function(study_dir, source) file.path(study_dir, LOOKUP_DIR, paste0(gsub("[^A-Za-z0-9_.-]", "_", source), ".json"))
lookup_read <- function(study_dir, source) { f <- lookup_file(study_dir, source); if (!file.exists(f)) return(list(source = source, items = list())); tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list(source = source, items = list())) }
# Round 119 (full speed check): a list of records that all have the same fields, each one value of one type, is handed to jsonlite as a
# table, which writes the same bytes (checked byte for byte) about ten times faster (150,000 PheWAS answers took about 90 s to save).
# Anything else (nested values, missing or mixed fields) is written as it is.
.lookup_recs_df <- function(L) { if (!is.list(L) || !length(L) || !is.null(names(L))) return(L); nm <- names(L[[1]])
  if (is.null(nm) || anyDuplicated(nm) || !all(nzchar(nm))) return(L)
  if (!all(vapply(L, function(r) is.list(r) && identical(names(r), nm) && all(vapply(r, function(v) is.atomic(v) && length(v) == 1L && is.null(attributes(v)), TRUE)), TRUE))) return(L)
  cols <- lapply(nm, function(k) { cl <- unique(vapply(L, function(r) typeof(r[[k]]), "")); if (length(cl) != 1L) NULL else unlist(lapply(L, `[[`, k), use.names = FALSE) })
  if (any(vapply(cols, is.null, TRUE))) return(L)
  structure(stats::setNames(cols, nm), class = "data.frame", row.names = .set_row_names(length(L))) }
.lookup_json_ready <- function(m) { for (k in names(m$items)) { it <- m$items[[k]]; if (!is.list(it)) next
    for (f in names(it)) if (is.list(it[[f]]) && is.null(names(it[[f]])) && length(it[[f]])) it[f] <- list(.lookup_recs_df(it[[f]]))
    m$items[[k]] <- it }
  m }
#' Round 119 (I-320): run f over ids in batches; a batch that fails (a timeout on a slow connection) is split into smaller batches
#' (200, then 50, 10 and one by one) and tried again. Returns the answers of the batches that worked and the ids that still failed alone.
# I-398: stop_after failures in a row (the source is down or refuses) mark every id not yet asked as failed, instead of asking
# again batch by batch for minutes.
ens_batched <- function(ids, f, sizes = c(200L, 50L, 10L, 1L), say = NULL, stop_after = Inf) {
  parts <- list(); failed <- character(); errs <- character(); run_err <- 0L
  run <- function(x, lvl) { ch <- split(x, ceiling(seq_along(x) / sizes[lvl]))
    for (j in seq_along(ch)) { if (run_err >= stop_after) { failed <<- c(failed, ch[[j]]); next }
      if (!is.null(say) && lvl == 1L) say(j, length(ch)); r <- tryCatch(f(ch[[j]]), error = function(e) e)
      if (inherits(r, "error")) { errs <<- c(errs, conditionMessage(r)); run_err <<- run_err + 1L; if (lvl < length(sizes) && run_err < stop_after) run(ch[[j]], lvl + 1L) else failed <<- c(failed, ch[[j]]) }
      else { run_err <<- 0L; parts[[length(parts) + 1L]] <<- r } } }
  if (length(ids)) run(as.character(ids), 1L)
  list(parts = parts, failed = failed, err = if (length(errs)) errs[1] else NULL) }
# I-403 (the Windows tester is in Iran on a weak, unstable connection): how long a request waits for a connection. httr gives up after
# 10 s by default, which failed the GWAS Catalog there; every web request of the app (OpenGWAS too, see .ogw_ca_apply) waits 60 s.
NET_CONNECT_S <- 60
# I-398, I-405: a network error in plain words. curl's connection timeout, a total timeout and the long OpenGWAS timeout text (with its list
# of "Potential reasons", which names the allowance even when the connection is the cause) are said in one sentence each; others are kept.
.net_err_text <- function(m) { m <- gsub("\\s+", " ", trimws(paste(m %||% "", collapse = " ")))
  if (grepl("exceeded [0-9]+ seconds and timed out", m)) return("OpenGWAS did not answer in time. The connection may be slow or unstable, the server busy, or the hourly allowance of the token used up (see https://api.opengwas.io/api/#allowance).")
  h <- regmatches(m, regexpr("\\[[^]]+\\]", m)); ms <- regmatches(m, regexpr("after [0-9]+ milliseconds", m))
  if (grepl("Timeout was reached|timed out", m, ignore.case = TRUE)) return(sprintf("No answer from %s%s. The internet connection may be slow or unstable, or a proxy or firewall may block it.", if (length(h)) gsub("^\\[|\\]$", "", h) else "the server", if (length(ms)) sprintf(" within %.0f seconds", as.numeric(gsub("[^0-9]", "", ms)) / 1000) else ""))
  if (grepl("Could not resolve host", m, ignore.case = TRUE)) return(sprintf("%s could not be found. Check the internet connection.", trimws(sub("^.*Could not resolve host:? *", "", m))))
  m }
# I-405: f() tried again once after a pause when it fails (an unstable connection drops single requests)
.net_retry <- function(f, pause = 3) { r <- tryCatch(f(), error = function(e) e); if (!inherits(r, "error")) return(r); Sys.sleep(pause); f() }
lookup_map <- function(study_dir, source, keys, fetch, version = "", offline = FALSE, refresh = FALSE) {   # refresh: query again ("Query again" button)
  keys <- unique(as.character(keys)); m <- lookup_read(study_dir, source); have <- names(m$items %||% list()); miss <- if (refresh && !offline) keys else setdiff(keys, have); err <- NULL
  if (length(miss) && !offline) { got <- tryCatch(fetch(miss), error = function(e) { err <<- conditionMessage(e); NULL })
    # Round 119 (I-320): items a fetch could not get (attribute "failed", for example batches that timed out even when split) are not
    # stored as not found, so the next run asks only for them; what did arrive is kept
    failed <- intersect(as.character(attr(got, "failed") %||% character()), miss)
    if (length(failed)) err <- sprintf("%d of %d could not be fetched (%s): %s%s. Run it again to fetch only these; the answers already received are kept.", length(failed), length(miss),
      substr(attr(got, "err") %||% "no answer", 1, 120), paste(head(failed, 10), collapse = ", "), if (length(failed) > 10) sprintf(" and %d more", length(failed) - 10) else "")
    if (!is.null(got) && length(got)) { day <- format(Sys.Date()); for (k in names(got)) m$items[[k]] <- c(got[[k]], list(accessed = day, version = version))
      for (k in setdiff(miss, c(names(got), failed))) m$items[[k]] <- list(found = FALSE, accessed = day, version = version)
      f <- lookup_file(study_dir, source); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); m$source <- source
      jsonlite::write_json(.lookup_json_ready(m), f, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
      tryCatch(manifest_register(study_dir, file.path(LOOKUP_DIR, basename(f)), role = "external_lookup"), error = function(e) NULL) } }
  list(items = (m$items %||% list())[intersect(keys, names(m$items %||% list()))], missing = setdiff(keys, names(m$items %||% list())),
       error = if (!is.null(err)) paste("Could not reach the source:", substr(err, 1, 400)) else if (offline && length(miss)) "Offline: the items not in the cache were not looked up." else NULL)
}

# ---- Round 119 (I-140): nearest gene, distance and biotype of every instrument (Ensembl VEP, cached per study and build) ----
GENE_SRC <- function(build) paste0("ensembl_vep_genes_", if (grepl("38", build %||% "")) "GRCh38" else "GRCh37")
genes_lookup <- function(study_dir, rsids, build = "GRCh37", backend = ogw_backend(), offline = FALSE, refresh = FALSE) {
  rs <- unique(rsids[grepl("^rs[0-9]+$", rsids)])
  fetch <- function(ids) { d <- backend$annot(ids, build); fl <- attr(d, "failed"); fe <- attr(d, "err"); if (is.null(d) || !nrow(d)) return(structure(list(), failed = fl, err = fe)); structure(stats::setNames(lapply(seq_len(nrow(d)), function(i) list(found = TRUE, gene = d$gene[i], chr = d$chr[i], pos = d$pos[i], distance_kb = d$distance_kb[i], biotype = d$biotype[i], consequence = d$consequence[i], protein_change = if ("protein_change" %in% names(d)) d$protein_change[i] else NA)), d$rsid), failed = fl, err = fe) }
  r <- lookup_map(study_dir, GENE_SRC(build), rs, fetch, version = paste("Ensembl VEP REST", if (grepl("38", build %||% "")) "GRCh38" else "GRCh37"), offline = offline, refresh = refresh)
  c(r, list(build = if (grepl("38", build %||% "")) "GRCh38" else "GRCh37", skipped = setdiff(unique(rsids), rs)))
}
#' The cached genes of a study for the screen (no network): rsID -> "GENE" or "GENE (12 kb)", over every build cached.
genes_cached <- function(study_dir) { out <- list(); for (b in c("GRCh37", "GRCh38")) { m <- lookup_read(study_dir, GENE_SRC(b))$items %||% list()
  for (k in names(m)) if (isTRUE(m[[k]]$found) && !is.null(m[[k]]$gene)) out[[k]] <- list(gene = m[[k]]$gene, kb = m[[k]]$distance_kb %||% NA, biotype = m[[k]]$biotype %||% NA, accessed = m[[k]]$accessed %||% NA, build = b) }
  out }

# ---- Round 119 (I-130): population match between the exposure and outcome samples (Li and Morrison, Am J Hum Genet 2026) ----
# (a) a grade from each dataset's population, ancestry and cohort; (b) a quantitative clue from the instruments: Hudson's Fst between the
# exposure and outcome allele frequencies, and the 1000 Genomes subpopulation closest to each dataset (frequencies from Ensembl, cached).
fst_hudson <- function(p1, p2, n1 = Inf, n2 = Inf) { ok <- is.finite(p1) & is.finite(p2) & p1 > 0 & p1 < 1 & p2 > 0 & p2 < 1; if (sum(ok) < 3) return(NA_real_)
  p1 <- p1[ok]; p2 <- p2[ok]; n1 <- rep_len(n1, length(ok))[ok]; n2 <- rep_len(n2, length(ok))[ok]
  num <- (p1 - p2)^2 - ifelse(is.finite(n1) & n1 > 1, p1 * (1 - p1) / (n1 - 1), 0) - ifelse(is.finite(n2) & n2 > 1, p2 * (1 - p2) / (n2 - 1), 0); den <- p1 * (1 - p2) + p2 * (1 - p1)
  max(0, sum(num) / sum(den)) }
#' Round 119 (I-238): placeholder text for a missing value ("NA", "Not reported", "unknown", "-", "?"), never a real value to compare or show.
.is_placeholder <- function(v) { v <- tolower(trimws(as.character(unlist(v))[1])); !length(v) || is.na(v) || v %in% c("", "na", "n/a", "nan", "null", "none", "not stated", "not reported", "unknown", "-", "?") }
.cohort_of <- function(d) { id <- d$id %||% ""; c <- tolower(paste(d$consortium %||% "", d$author %||% ""))
  if (grepl("^ukb-|^ubm-", id) || grepl("uk biobank", c)) "UK Biobank" else if (grepl("^finn-", id) || grepl("finngen", c)) "FinnGen" else if (grepl("^bbj-", id) || grepl("biobank japan", c)) "BioBank Japan" else if (!.is_placeholder(d$consortium %||% "")) (if (exists(".cons_txt")) .cons_txt(trimws(d$consortium)) else trimws(d$consortium)) else NA_character_ }
.anc_of <- function(d) { a <- toupper(paste(d$ancestry %||% "", d$population %||% ""))
  # Round 119 (I-238): whole words, so "Middle Eastern" is not read as EAS
  pats <- c(EUR = "EUROPEAN|\\bEUR\\b", EAS = "EAST ASIAN|\\bEAS\\b|JAPAN|CHINESE", AFR = "AFRICAN|\\bAFR\\b", SAS = "SOUTH ASIAN|\\bSAS\\b", AMR = "HISPANIC|LATIN|\\bAMR\\b")
  for (k in names(pats)) if (grepl(pats[[k]], a)) return(k)
  NA_character_ }
pop_match <- function(dx, dy, kept = NULL) {
  cx <- .cohort_of(dx); cy <- .cohort_of(dy); ax <- .anc_of(dx); ay <- .anc_of(dy)
  grade <- if (!is.na(cx) && identical(cx, cy)) "same" else if (!is.na(ax) && !is.na(ay) && ax != ay) "continent" else if (!is.na(ax) && identical(ax, ay)) "population" else "unknown"
  fst <- if (!is.null(kept) && all(c("eaf_x", "eaf_y") %in% names(kept))) fst_hudson(kept$eaf_x, kept$eaf_y, if ("n_x" %in% names(kept)) 2 * kept$n_x else Inf, if ("n_y" %in% names(kept)) 2 * kept$n_y else Inf) else NA_real_
  text <- switch(grade, same = sprintf("Both samples come from %s.", cx), population = if (is.na(cx) || is.na(cy)) sprintf("Same continental ancestry (%s); whether the cohorts overlap is not stated%s.", ax, if (is.na(cx) && is.na(cy)) "" else sprintf(" (one is %s)", if (is.na(cx)) cy else cx))
                   else sprintf("Same continental ancestry (%s) but different cohorts (%s and %s).", ax, cx, cy),
                 continent = sprintf("Different continental ancestries (%s and %s).", ax, ay), unknown = "The populations could not be compared from the dataset descriptions.")
  list(grade = grade, cohort_x = cx, cohort_y = cy, anc_x = ax, anc_y = ay, fst = fst, n_snps = if (is.null(kept)) 0L else sum(is.finite(kept$eaf_x) & is.finite(kept$eaf_y)), text = text)
}
KG_SUBPOPS <- c("ACB", "ASW", "BEB", "CDX", "CEU", "CHB", "CHS", "CLM", "ESN", "FIN", "GBR", "GIH", "GWD", "IBS", "ITU", "JPT", "KHV", "LWK", "MSL", "MXL", "PEL", "PJL", "PUR", "STU", "TSI", "YRI")
#' Closest 1000 Genomes subpopulation to each dataset by Fst over the instruments (effect-allele frequencies; Ensembl variation, cached).
pop_closest <- function(study_dir, kept, fetch = NULL, offline = FALSE) {
  rs <- kept$variant_id[grepl("^rs[0-9]+$", kept$variant_id)]; if (length(rs) < 3) return(NULL)
  fetch <- fetch %||% function(ids) { o <- list(); for (ch in split(ids, ceiling(seq_along(ids) / 200))) { r <- httr::POST("https://rest.ensembl.org/variation/homo_sapiens", body = list(ids = as.list(ch)), encode = "json", query = list(pops = 1), httr::add_headers(Accept = "application/json"), httr::timeout(90)); httr::stop_for_status(r)
    x <- httr::content(r, as = "parsed", simplifyVector = FALSE); for (k in names(x)) { pp <- Filter(function(y) grepl("^1000GENOMES:phase_3:[A-Z]{3}$", y$population %||% ""), x[[k]]$populations %||% list()); f <- list()
      for (y in pp) { s <- sub("^.*:", "", y$population); f[[s]] <- c(f[[s]], stats::setNames(as.numeric(y$frequency), y$allele)) }; o[[k]] <- list(freqs = lapply(f, as.list)) } }; o }
  r <- lookup_map(study_dir, "kg_subpop_freqs", rs, fetch, version = "Ensembl REST variation, 1000 Genomes phase 3 subpopulations", offline = offline)
  fq <- function(id, sp, a) { v <- r$items[[id]]$freqs[[sp]][[a]]; if (is.null(v)) NA_real_ else as.numeric(v) }
  k <- kept[kept$variant_id %in% names(r$items), , drop = FALSE]; if (nrow(k) < 3) return(list(error = r$error))
  side <- function(e) { d <- vapply(KG_SUBPOPS, function(sp) fst_hudson(k[[e]], vapply(seq_len(nrow(k)), function(i) fq(k$variant_id[i], sp, k$ea[i]), 0)), 0); d <- d[is.finite(d)]; if (!length(d)) return(NULL); o <- sort(d)[1:min(3, length(d))]; list(best = names(o)[1], fst = unname(o[1]), top = as.list(o)) }
  list(x = side("eaf_x"), y = side("eaf_y"), n = nrow(k), error = r$error, accessed = unique(vapply(r$items, function(z) z$accessed %||% "", "")))
}
pop_match_text <- function(pm, ex = "the exposure", out = "the outcome") {
  if (is.null(pm) || identical(pm$grade, "same")) return("")
  sprintf("The exposure and outcome samples %s (%s%s). Population mismatch between the two samples of a two-sample MR biases the estimate, on average toward the null, and the bias grows with genetic distance even within one continental ancestry [Li 2026]; a null result may therefore be attenuated.",
    if (identical(pm$grade, "continent")) "differ in population" else "may differ in population", sub("\\.$", "", pm$text), if (is.finite(pm$fst %||% NA)) sprintf("; Fst between the instrument allele frequencies of %s and %s %s over %d variants", ex, out, formatC(pm$fst, format = "f", digits = 4), pm$n_snps) else "")
}

# Round 119 (I-134): instrument Manhattan plot for the Check screen (instruments present in the outcome; removed ones in grey)
# Round 119 (I-319): the position (chr:pos) of each instrument as the Manhattan draws it, for the locus view of datasets without chr and pos columns
.facts_pos <- function(p, ids) { ps <- p$ledger$pos; if (is.null(ps) || !length(ids)) return(NULL); ids <- as.character(ids); v <- vapply(ids, function(k) as.character(ps[[k]] %||% NA)[1], ""); v <- v[!is.na(v) & nzchar(v)]; if (length(v)) as.list(v) else NULL }
.facts_manh <- function(d, p, exp_id, pthr, genes = list()) { if (isTRUE(p$simulated) || is.null(p$ledger$pos) || !nrow(d)) return(NULL)
  v <- lapply(seq_len(nrow(d)), function(i) list(id = d$variant_id[i], bx = d$beta_x[i], sx = d$se_x[i], px = if ("p_x" %in% names(d)) d$p_x[i] else NULL, keep = isTRUE(d$mr_keep[i]), by = if ("beta_y" %in% names(d)) d$beta_y[i] else NULL, sy = if ("se_y" %in% names(d)) d$se_y[i] else NULL))
  b <- tryCatch(ds_identity(exp_id)$build %||% "GRCh37", error = function(e) "GRCh37"); fig_svg(manhattan_fig(manhattan_data(v, p$ledger$pos, genes), if (isTRUE(grepl("38", b))) "GRCh38" else "GRCh37", p$ledger$threshold %||% pthr, hover = TRUE)) }

# ---- Round 119 (I-138): earlier evidence on the same question: EpiGraphDB MR-EvE (precomputed MR between OpenGWAS datasets) and a PubMed
# search for MR studies naming both traits. Nothing is interpreted: the results are listed with their source, link and the date checked.
# Cached per study (01_study_plan/lookups, with the access date) through lookup_map, so it works offline from the cache.
# Round 119 (I-336): every PubMed hit is kept (up to PRIOR_MAX), not the newest 20; answers saved under the old name held 20 at most, so
# they are not reused (the check runs again by itself when the traits are known)
PRIOR_SRC <- list(mreve = "epigraphdb_mr_eve", pubmed = "pubmed_mr_search_all")
PRIOR_MAX <- 500L
# I-405: EpiGraphDB and PubMed waited 15 s (30 s for the summaries) in all, too short on a weak connection; now 90 and 120 s, 60 s to connect
prior_backend <- function() getOption("mrgui.prior_backend", list(
  mreve = function(ex, out) { r <- httr::GET("https://api.epigraphdb.org/mr", query = list(exposure_trait = ex, outcome_trait = out, pval_threshold = 1), httr::timeout(90), httr::config(connecttimeout = NET_CONNECT_S))
    if (httr::status_code(r) != 200L) stop("EpiGraphDB answered HTTP ", httr::status_code(r), call. = FALSE); x <- httr::content(r, as = "parsed", simplifyVector = FALSE)
    if (!is.list(x) || !("results" %in% names(x))) stop("EpiGraphDB gave no results field (an error page or a changed format).", call. = FALSE); x$results %||% list() },
  esearch = function(term) { Sys.sleep(0.4); r <- httr::GET("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi", query = list(db = "pubmed", term = term, retmode = "json", retmax = PRIOR_MAX, sort = "pub_date"), httr::timeout(90), httr::config(connecttimeout = NET_CONNECT_S))
    if (httr::status_code(r) != 200L) stop("PubMed answered HTTP ", httr::status_code(r), call. = FALSE); x <- httr::content(r, as = "parsed", simplifyVector = FALSE)$esearchresult
    if (!is.list(x) || !is.null(x$ERROR) || is.null(x$count)) stop("PubMed gave no search result (", substr(as.character(x$ERROR %||% "an error page"), 1, 120), ").", call. = FALSE)
    list(count = as.integer(x$count %||% 0), ids = as.character(unlist(x$idlist))) },
  esummary = function(ids) { if (!length(ids)) return(list()); out <- list(); for (ch in split(ids, ceiling(seq_along(ids) / 200))) { Sys.sleep(0.4); r <- httr::GET("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi", query = list(db = "pubmed", id = paste(ch, collapse = ","), retmode = "json"), httr::timeout(120), httr::config(connecttimeout = NET_CONNECT_S))
    if (httr::status_code(r) != 200L) stop("PubMed answered HTTP ", httr::status_code(r), call. = FALSE); x <- httr::content(r, as = "parsed", simplifyVector = FALSE)
    if (!is.list(x) || !is.list(x$result)) stop("PubMed gave no summaries (an error page or a changed format).", call. = FALSE); out <- c(out, x$result[setdiff(names(x$result), "uids")]) }; out }))
#' The PubMed query for a pair of traits: both trait names in the title or abstract, and Mendelian randomization (either spelling).
#' Round 122 (I-472): the words of a trait to search for: no bracketed definition, release tag or imaging prefix, underscores as spaces.
#' "COVID-19 (very severe ... vs population) RELEASE 5" as an exact phrase found nothing in PubMed.
prior_words <- function(x) { x <- trimws(as.character(x)); y <- sub("^IDP_[A-Za-z0-9]+_[A-Z]+_", "", x); y <- gsub("_", " ", y, fixed = TRUE); y <- gsub("\\s*\\([^()]*\\)|\\s*\\[[^][]*\\]", "", y); y <- gsub("\\bRELEASE\\s+[0-9]+\\b", "", y, ignore.case = TRUE); y <- trimws(gsub("\\s+", " ", y)); if (nzchar(y)) y else x }
prior_pubmed_term <- function(ex, out) { q <- function(x) paste0("\"", gsub("\"", "", prior_words(x)), "\"[tiab]")
  paste(q(ex), "AND", q(out), "AND (\"mendelian randomization\"[tiab] OR \"mendelian randomisation\"[tiab])") }
.prior_key <- function(ex, out) paste(trimws(ex), "->", trimws(out))
#' The traits to look up for a library dataset: the trait as the GWAS names it, and its OpenGWAS ID; NULL for simulated data.
prior_trait <- function(rec) { if (is.null(rec)) return(NULL); s <- rec$source %||% list(); f <- rec$facts %||% list()
  og <- (s$type %||% "") %in% c("opengwas", "opengwas_vcf"); if (isTRUE(rec$simulated)) return(NULL)
  tr <- if (og) s$trait %||% rec$trait else f$source_trait %||% s$trait %||% ""
  tr <- trimws(as.character(tr %||% "")); if (!nzchar(tr)) return(NULL); list(trait = tr, id = if (og) s$id %||% "" else "") }
#' Look up earlier evidence for one exposure-outcome pair (traits as the GWAS name them; IDs to mark the same datasets).
# I-405: a source that could not be reached is said in plain words with what to press; when checking again fails, the answers saved
# before are still shown and a warning says the new check did not get through (before, the old answers showed with no word of it)
.prior_fail <- function(err) { e <- .net_err_text(sub("^Could not reach the source: *", "", err %||% "")); if (!grepl("[.!?]$", e)) e <- paste0(e, ".")
  paste(e, "Nothing was saved for this source; press \"Check the pairs not checked yet\" to try again.") }
.prior_stale <- function(err, day) sprintf("Checking again did not get through (%s). The answers saved on %s are shown; press \"Check again\" to retry.", sub("[.]?\\s*$", "", .net_err_text(sub("^Could not reach the source: *", "", err))), day)
prior_evidence <- function(study_dir, ex, out, ex_id = "", out_id = "", offline = FALSE, refresh = FALSE, backend = prior_backend(), cache_only = FALSE, pause = 3) {
  key <- .prior_key(ex, out)
  m <- lookup_map(study_dir, PRIOR_SRC$mreve, key, function(k) { res <- .net_retry(function() backend$mreve(ex, out), pause)
    rows <- lapply(res, function(x) list(exposure_id = x$exposure$id %||% "", exposure_trait = x$exposure$trait %||% "", outcome_id = x$outcome$id %||% "", outcome_trait = x$outcome$trait %||% "",
      b = as.numeric(x$mr$b %||% NA), se = as.numeric(x$mr$se %||% NA), pval = as.numeric(x$mr$pval %||% NA), method = x$mr$method %||% "", selection = x$mr$selection %||% "", moescore = as.numeric(x$mr$moescore %||% NA)))
    stats::setNames(list(list(found = length(rows) > 0, rows = rows)), k) }, version = "EpiGraphDB MR-EvE (api.epigraphdb.org/mr)", offline = offline, refresh = refresh)
  keyp <- .prior_key(prior_words(ex), prior_words(out))   # Round 122 (I-472): an answer saved for the old search phrase is not reused for a changed one
  p <- lookup_map(study_dir, PRIOR_SRC$pubmed, keyp, function(k) { term <- prior_pubmed_term(ex, out); s <- .net_retry(function() backend$esearch(term), pause); sm <- .net_retry(function() backend$esummary(s$ids), pause)
    rows <- lapply(s$ids, function(id) { x <- sm[[id]] %||% list(); au <- vapply(x$authors %||% list(), function(a) as.character(a$name %||% ""), "")
      list(pmid = id, year = substr(as.character(x$pubdate %||% ""), 1, 4), journal = as.character(x$source %||% ""), first_author = if (length(au)) au[1] else "", n_authors = length(au), title = sub("\\.\\s*$", "", as.character(x$title %||% ""))) })
    stats::setNames(list(list(found = length(rows) > 0, term = term, count = s$count, rows = rows)), k) }, version = "PubMed E-utilities esearch and esummary", offline = offline, refresh = refresh)
  me <- m$items[[key]]; pm <- p$items[[keyp]]
  mrows <- lapply(me$rows %||% list(), function(r) c(r, list(same = (nzchar(ex_id) && identical(r$exposure_id, ex_id)) || (nzchar(out_id) && identical(r$outcome_id, out_id)),
                                                          direction = if (is.finite(r$b %||% NA)) (if (r$b > 0) "positive" else if (r$b < 0) "negative" else "none") else "not given")))
  if (length(mrows)) mrows <- mrows[order(!vapply(mrows, function(r) isTRUE(r$same), TRUE), vapply(mrows, function(r) r$pval %||% 1, 0))]
  list(exposure = ex, outcome = out, key = key, mreve = mrows, mreve_checked = me$accessed %||% "", mreve_note = if (is.null(me)) (if (cache_only) "Not checked yet." else if (!is.null(m$error) && !offline) .prior_fail(m$error) else m$error %||% "Not checked.") else "",
       mreve_warn = if (!is.null(me) && refresh && !offline && !is.null(m$error)) .prior_stale(m$error, me$accessed %||% "") else "",
       pubmed = lapply(pm$rows %||% list(), function(r) c(r, list(link = paste0("https://pubmed.ncbi.nlm.nih.gov/", r$pmid, "/")))), pubmed_count = as.integer(pm$count %||% 0L), pubmed_term = pm$term %||% prior_pubmed_term(ex, out),
       pubmed_checked = pm$accessed %||% "", pubmed_note = if (is.null(pm)) (if (cache_only) "Not checked yet." else if (!is.null(p$error) && !offline) .prior_fail(p$error) else p$error %||% "Not checked.") else "",
       pubmed_warn = if (!is.null(pm) && refresh && !offline && !is.null(p$error)) .prior_stale(p$error, pm$accessed %||% "") else "")
}
#' A-724: two names that are searched with the same words ("Body mass index" and "Body mass index (BMI)") are one trait: the search would list every MR paper on it.
#' The pairs of a study to check: every exposure with every outcome (and each mediator both ways in a mediation study), named by trait as the GWAS names it.
prior_pairs <- function(exs, outs, meds = list(), cap = 12L) {
  ok <- function(l) Filter(Negate(is.null), l); exs <- ok(exs); outs <- ok(outs); meds <- ok(meds)
  pr <- c(unlist(lapply(exs, function(e) lapply(outs, function(o) list(ex = e, out = o))), recursive = FALSE),
          unlist(lapply(meds, function(m) c(lapply(exs, function(e) list(ex = e, out = m)), lapply(outs, function(o) list(ex = m, out = o)))), recursive = FALSE))
  pr <- Filter(function(p) !identical(tolower(prior_words(p$ex$trait)), tolower(prior_words(p$out$trait))), pr); pr <- pr[!duplicated(vapply(pr, function(p) tolower(.prior_key(p$ex$trait, p$out$trait)), ""))]
  list(pairs = utils::head(pr, cap), more = max(0L, length(pr) - cap)) }
#' Earlier evidence for the datasets chosen in a study (library names); simulated datasets are skipped and named.
prior_study <- function(study_dir, ex, out, med = character(), offline = FALSE, refresh = FALSE, root = studies_root(), backend = prior_backend(), cache_only = FALSE) {
  lib <- tryCatch(library_list(root), error = function(e) list()); byn <- stats::setNames(lib, vapply(lib, function(r) as.character(r$trait %||% ""), ""))
  rs <- function(nm) lapply(as.character(unlist(nm)), function(n) { t <- prior_trait(byn[[n]]); if (is.null(t)) NULL else c(t, list(name = n)) })
  sk <- function(nm) as.character(unlist(nm))[vapply(as.character(unlist(nm)), function(n) is.null(prior_trait(byn[[n]])), TRUE)]
  pp <- prior_pairs(rs(ex), rs(out), rs(med)); skipped <- unique(c(sk(ex), sk(out), sk(med)))
  # Round 119 (I-267): why each was not checked; an imported file without a GWAS trait name is real data, never called simulated
  why <- vapply(skipped, function(n) { r <- byn[[n]]; if (is.null(r)) "not in the Data library" else if (isTRUE(r$simulated)) "simulated" else "no GWAS trait name recorded; add it on Data to check it" }, "")
  skipped <- if (length(skipped)) sprintf("%s (%s)", skipped, why) else skipped
  res <- lapply(pp$pairs, function(p) prior_evidence(study_dir, p$ex$trait, p$out$trait, p$ex$id, p$out$id, offline = offline || cache_only, refresh = refresh, backend = backend, cache_only = cache_only))
  list(pairs = res, more = pp$more, skipped = as.list(skipped), offline = isTRUE(offline)) }
# ---- Round 119 (I-146): the earlier studies found by I-138, listed in the package for the Discussion (a sheet and a report section).
# Only the saved answers are used (no network while building); the text lists them as the sources give them and draws no conclusion.
prior_fmt <- function(x) if (is.finite(x %||% NA)) trimws(formatC(x, digits = 3, format = "g")) else "NA"
prior_p <- function(x) if (is.finite(x %||% NA)) (if (x < 1e-300) "below 1e-300" else prior_fmt(x)) else "NA"   # Round 122 (I-469): never "P 0"
prior_package <- function(study_dir, pairs, root = studies_root(), show = Inf) {   # Round 119 (I-336): every hit listed, none cut
  nm <- function(k) unique(sub("^lib:", "", as.character(unlist(lapply(pairs, function(p) p[[k]])))))   # library names as in the Data step (an MVMR pair's ex holds every exposure)
  ps <- tryCatch(prior_study(study_dir, nm("ex"), nm("out"), nm("med"), root = root, cache_only = TRUE), error = function(e) NULL)
  got <- Filter(function(r) nzchar(r$mreve_checked) || nzchar(r$pubmed_checked), ps$pairs %||% list())
  if (!length(got)) return(list(lines = character(), sheet = NULL, checked = FALSE))
  rows <- list(); lines <- "Earlier evidence found by MR Studio's check of EpiGraphDB MR-EvE (precomputed MR between OpenGWAS datasets) and PubMed (papers that name both traits and Mendelian randomization in the title or abstract), listed as the sources give them for the Discussion. Both sources were asked for the exact trait names: papers that use another name or a short form of a trait are not in the list, and some of the papers only mention the method, so this is not a complete search of the literature. MR Studio draws no conclusion from them; read each source before citing it."
  for (r in got) {
    pr <- paste(r$exposure, "and", r$outcome)
    if (nzchar(r$pubmed_checked)) {
      lines <- c(lines, sprintf("%s, PubMed (searched %s for %s): %d %s found%s.", pr, r$pubmed_checked, r$pubmed_term, r$pubmed_count, if (r$pubmed_count == 1) "paper" else "papers",
                                if (length(r$pubmed) && r$pubmed_count > length(r$pubmed)) (if (length(r$pubmed) == 1L) "; the newest one is listed" else sprintf("; the newest %d are listed", length(r$pubmed))) else ""))
      for (x in r$pubmed) { lines <- c(lines, sprintf("%s%s (%s). %s%s %s. PMID %s.", if (nzchar(x$first_author)) x$first_author else "Unknown author", if ((x$n_authors %||% 1) > 1) " et al." else "", if (nzchar(x$year)) x$year else "n.d.", x$title, if (grepl("[.?!]$", x$title)) "" else ".", x$journal, x$pmid))
        rows[[length(rows) + 1L]] <- data.frame(pair = pr, source = "PubMed", first_author = x$first_author, year = x$year, journal = x$journal, title = x$title, pmid = x$pmid, link = x$link,
          exposure_dataset = "", outcome_dataset = "", direction = "not given", estimate = NA_real_, se = NA_real_, p = NA_real_, method = "", same_datasets_as_study = NA, checked = r$pubmed_checked, search = r$pubmed_term, stringsAsFactors = FALSE) } } else lines <- c(lines, sprintf("%s, PubMed: not checked.", pr))
    if (nzchar(r$mreve_checked)) {
      lines <- c(lines, if (length(r$mreve)) sprintf("%s, EpiGraphDB MR-EvE (checked %s): %d dataset pair%s%s.", pr, r$mreve_checked, length(r$mreve), if (length(r$mreve) == 1) "" else "s", if (length(r$mreve) > show) sprintf("; %d listed here, all in the Earlier studies sheet", show) else "")
                        else sprintf("%s, EpiGraphDB MR-EvE (checked %s): no precomputed MR for these trait names.", pr, r$mreve_checked))
      for (i in seq_along(r$mreve)) { x <- r$mreve[[i]]
        if (i <= show) lines <- c(lines, sprintf("%s (%s) on %s (%s): estimate %s (SE %s), P %s, %s%s; direction %s%s.", x$exposure_trait, x$exposure_id, x$outcome_trait, x$outcome_id, prior_fmt(x$b), prior_fmt(x$se), prior_p(x$pval), x$method,
                                                 if (nzchar(x$selection)) paste0(", ", x$selection) else "", x$direction, if (isTRUE(x$same)) "; a dataset of this study" else ""))
        rows[[length(rows) + 1L]] <- data.frame(pair = pr, source = "EpiGraphDB MR-EvE", first_author = "", year = "", journal = "", title = "", pmid = "", link = "",
          exposure_dataset = paste0(x$exposure_trait, " (", x$exposure_id, ")"), outcome_dataset = paste0(x$outcome_trait, " (", x$outcome_id, ")"), direction = x$direction, estimate = x$b %||% NA_real_, se = x$se %||% NA_real_, p = x$pval %||% NA_real_,
          method = paste0(x$method, if (nzchar(x$selection)) paste0(", ", x$selection) else ""), same_datasets_as_study = isTRUE(x$same), checked = r$mreve_checked, search = "", stringsAsFactors = FALSE) } } else lines <- c(lines, sprintf("%s, EpiGraphDB MR-EvE: not checked.", pr)) }
  no <- Filter(function(r) !nzchar(r$mreve_checked) && !nzchar(r$pubmed_checked), ps$pairs)   # A-513: what was not checked is said
  if (length(no)) lines <- c(lines, sprintf("Not checked in either source: %s.", paste(vapply(no, function(r) paste(r$exposure, "and", r$outcome), ""), collapse = "; ")))
  if ((ps$more %||% 0) > 0) lines <- c(lines, sprintf("%d more pair%s of the study %s not checked.", as.integer(ps$more), if (ps$more == 1) "" else "s", if (ps$more == 1) "was" else "were"))
  if (length(ps$skipped)) lines <- c(lines, sprintf("Datasets not checked: %s.", paste(unlist(ps$skipped), collapse = "; ")))
  list(lines = lines, sheet = if (length(rows)) do.call(rbind, rows) else NULL, checked = TRUE) }
