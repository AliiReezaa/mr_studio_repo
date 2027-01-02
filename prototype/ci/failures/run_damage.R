# UNTESTED draft, never run. Group I and the cut-off conversion (F15): damaged settings, library and study files, each on its own copy.
# It also holds the small checks that need no window: a study of a newer version, names that Windows cannot have, the number of a package.
#   Rscript --vanilla run_damage.R ENGINE_DIR TRAITS_DIR WORK BUILD      (TRAITS_DIR = OUT of make_many_traits.py, WORK = a new folder, BUILD = 121 or 122)
# Expected number of comparisons: 50, for both builds. Eight of them have two expected results: a known fault of build-121, and the right behaviour of
# build-122. One is marked CLAIM: one changed byte in a table, no checksum was seen in either build.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(4L, "run_damage.R ENGINE_DIR TRAITS_DIR WORK BUILD"); src <- file.path(a[2], "many_traits"); E <- p8_engine(a[1], a[3], more = "bg_core.R"); p8_build(a[4])
invisible(p8_import(file.path(src, "E01.csv"), p8_facts("E01", "exposure", "yes"), E$root))
invisible(p8_import(file.path(src, "O01.csv"), p8_facts("O01", "outcome", "no", kind = "binary", ncase = 30000, ncontrol = 50000), E$root))
pin <- pair_input("lib:E01", "lib:O01"); h <- studio_new("Base"); invisible(studio_run(h, pin$exposure_label, pin$outcome_label, pin$input, "ivw_mre", idx = 1L)); DBI::dbDisconnect(h$con)
ref <- library_dataset("E01", E$root)$data; base <- E$root; nr <- 0L
copy <- function() { nr <<- nr + 1L; d <- file.path(a[3], sprintf("copy%02d", nr)); dir.create(d); if (!all(file.copy(list.files(base, full.names = TRUE, all.files = TRUE, no.. = TRUE), d, recursive = TRUE))) p8_stop("copy failed"); Sys.setenv(MRGUI_STUDIES_DIR = d); d }
hurt <- function(f, kind) { b <- readBin(f, "raw", file.size(f)); m <- length(b) %/% 2L; set.seed(20270101)
  b <- switch(kind, cut = b[seq_len(m)], cut90 = , cut20 = , cut05 = b[seq_len(floor(length(b) * as.numeric(sub("cut", "", kind)) / 100))], empty = raw(0), text = charToRaw("This is not the file you expect.\n"), random = { b[m + 0:99] <- as.raw(sample(0:255, 100, TRUE)); b }, byte = { b[m] <- xor(b[m], as.raw(1)); b }); writeBin(b, f) }
tabs <- function(d) p8_sha(sort(list.files(file.path(d, "Base", "03_pairs"), recursive = TRUE, full.names = TRUE)))
K4 <- c("cut", "empty", "random", "text")
for (k in c(K4, "cut90", "cut20", "cut05")) { d <- copy(); f <- file.path(d, "Base", ".engine", "project.sqlite"); unlink(paste0(f, c("-wal", "-shm"))); hurt(f, k); before <- tabs(d); o <- NULL; m <- err_of(o <- studio_open("Base", d))   # 14; cut keeps 50%, the others 90, 20 and 5%
  ok(paste("project.sqlite", k, "is refused with the reason (random: or opens whole)"), if (k == "random" && !nzchar(m)) TRUE else grepl("empty or damaged|could not be opened|malformed|not a database", m), m); if (!is.null(o)) DBI::dbDisconnect(o$con)
  ok(paste("project.sqlite", k, ": the files of the pairs did not change"), identical(before, tabs(d))) }
for (k in K4) { d <- copy(); hurt(file.path(library_dir(d), "E01", "recipe.json"), k)   # 12; 100 random bytes in a text are not valid JSON
  ok(paste("recipe.json", k, ": the dataset is named as damaged"), "E01" %in% library_damaged(d)); ok(paste("recipe.json", k, ": the start message names it"), any(grepl("E01", start_problems(d)))); ok(paste("recipe.json", k, ": the other dataset stays usable"), !nzchar(err_of(library_dataset("O01", d)))) }
for (k in c(K4, "byte")) { d <- copy(); hurt(file.path(library_dir(d), "E01", "standardised.parquet"), k); x <- NULL; m <- err_of(x <- library_dataset("E01", d)$data)   # 5; byte is a CLAIM: no checksum of this file was seen
  ok(paste0(if (k == "byte") "CLAIM ", "standardised.parquet ", k, ": an error, or exactly the old numbers"), nzchar(m) || isTRUE(all.equal(x, ref, tolerance = 0)), if (nzchar(m)) m else "other numbers without a message") }
d <- copy(); lib_table_write(ref[1:30, ], file.path(library_dir(d), "E01"), "standardised"); p <- NULL; m <- err_of(p <- pair_input("lib:E01", "lib:O01"))   # 1
by_build("a table with 30 of its 40 rows is refused, with both numbers", grepl("has 30 variants, but its description says 40", m), !nzchar(m) && !is.null(p) && nrow(p$input$data) == 30L, paste(m, if (is.null(p)) 0 else nrow(p$input$data), "rows"))
d <- copy(); f <- Filter(function(x) file.size(x) > 200, sort(list.files(file.path(d, "Base", ".engine", "blobs"), recursive = TRUE, full.names = TRUE)))[1]; hurt(f, "byte")   # 1
ok("a changed blob is refused", grepl("failed its integrity check", err_of(blob_get_text(file.path(d, "Base", ".engine"), basename(f)))), err_of(blob_get_text(file.path(d, "Base", ".engine"), basename(f))))
for (k in K4) { copy(); s <- file.path(E$cfg, "settings.json"); unlink(list.files(E$cfg, pattern = "^settings", full.names = TRUE)); writeLines(jsonlite::toJSON(list(studies_root = base, theme = "paper", offline = FALSE, note = strrep("x", 400)), auto_unbox = TRUE), s); hurt(s, k); m <- err_of(w <- start_problems(studies_root()))   # 4
  ok(paste("settings.json", k, ": the start says so"), !nzchar(m) && any(grepl("could not be read", w)), paste(c(m, unlist(w)), collapse = " | ")) }
unlink(list.files(E$cfg, pattern = "^settings", full.names = TRUE))
d <- copy(); invisible(library_scale_convert("O01", d, confirmed = TRUE)); full <- library_dataset("O01", d)$data
ok("the conversion changes the numbers (so the next checks mean something)", !isTRUE(all.equal(full$beta, library_dataset("O01", base)$data$beta)))   # 1
real <- .scale_recipe_write; for (w in c("before", "after")) { d <- copy()   # 4: cut off before and after the recipe was written
  .scale_recipe_write <- function(...) { if (w == "after") real(...); stop("cut off here") }; invisible(err_of(library_scale_convert("O01", d, confirmed = TRUE))); .scale_recipe_write <- real
  mark <- file.exists(.scale_mark(file.path(library_dir(d), "O01"))); x <- library_dataset("O01", d); conv <- !is.null(x$recipe$scale_conversion)
  ok(paste("conversion cut off", w, "the recipe was written: the numbers fit the recipe"), mark && isTRUE(all.equal(x$data$beta, if (conv) full$beta else library_dataset("O01", base)$data$beta)))
  ok(paste("conversion cut off", w, "the recipe was written: the mark is gone"), !file.exists(.scale_mark(file.path(library_dir(d), "O01")))) }
d <- copy(); k <- .scale_mark(file.path(library_dir(d), "O01")); invisible(file.create(k)); x <- NULL; m <- err_of(x <- library_dataset("O01", d)$data)   # 1; waits 60 s in build-121, 5 s in build-122
by_build("a mark of 0 bytes (power loss) does not block the dataset: the old numbers, and the mark is gone", !nzchar(m) && isTRUE(all.equal(x, library_dataset("O01", base)$data)) && !file.exists(k), grepl("is being converted", m) && file.exists(k), m)
# a study of a newer version (J6, J8): refused, and nothing in its folder is changed   # 2
d <- copy(); s <- file.path(d, "Base"); con <- DBI::dbConnect(RSQLite::SQLite(), file.path(s, ".engine", "project.sqlite")); invisible(DBI::dbExecute(con, "INSERT OR REPLACE INTO meta(key, value) VALUES ('screen_store_version', '2')")); DBI::dbDisconnect(con)
for (q in c("02_datasets", "archive")) dir.create(file.path(s, q), showWarnings = FALSE); there <- function() { f <- sort(list.files(s, recursive = TRUE, all.files = TRUE, include.dirs = TRUE)); f <- f[!grepl("-(wal|shm)$", f)]; g <- file.path(s, f); paste(f, ifelse(dir.exists(g), "folder", vapply(g, function(z) if (dir.exists(z)) "" else p8_sha(z), ""))) }
if (length(list.files(file.path(s, "archive"), all.files = TRUE, no.. = TRUE))) p8_stop("the folder archive of the test study is not empty"); before <- there(); m <- err_of(studio_open("Base", d)); now <- there()
ok("a study of a newer version is refused", grepl("^This study was saved by a newer MR Studio", m), m); by_build("and nothing in its folder is changed", identical(before, now), !identical(before, now), paste(c(setdiff(before, now), setdiff(now, before)), collapse = " | "))
# names (D4)   # 2
n <- clean_study_name("CON"); u <- clean_study_name("aux.txt"); by_build("a study name that is a device of Windows is changed", !any(grepl("^(con|aux)([.].*)?$", c(n, u), ignore.case = TRUE)), identical(c(n, u), c("CON", "aux.txt")), paste(n, u))
n <- clean_study_name(paste0(strrep("a", 59), " bcd")); by_build("a name cut at 60 characters does not end with a space", nchar(n) == 59L, endsWith(n, " "), paste0("[", n, "]"))
# packages (F18, F9)   # 2
s <- file.path(a[3], "package_numbers"); dir.create(s); q <- vapply(1:3, function(i) { z <- package_dir(list(dir = s)); writeLines(as.character(i), file.path(z, "mine.txt")); z }, ""); unlink(q[1], recursive = TRUE); z <- suppressWarnings(package_dir(list(dir = s)))
by_build("after package_001 was deleted the next package gets a new folder", basename(z) == "package_004" && !file.exists(file.path(z, "mine.txt")), basename(z) == "package_003" && file.exists(file.path(z, "mine.txt")), basename(z))
by_build("a package that has just been started says that it is not complete", file.exists(file.path(z, "NOT_COMPLETE.txt")), !file.exists(file.path(z, "NOT_COMPLETE.txt")), paste(list.files(z), collapse = " "))
# a cut file of the LHC-MR authors (I22); the file here is invented, 30 bytes   # 1
s <- file.path(a[3], "cut_reference"); dir.create(s); writeLines("invented, not the real file", file.path(s, LHCMR_REF$ld$file)); r <- lhcmr_ref_status(s)$ld; by_build("a file with the wrong size does not count as installed", isFALSE(r), isTRUE(r), r)
p8_end(50L)
