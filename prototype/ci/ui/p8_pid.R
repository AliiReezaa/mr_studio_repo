# Phase 8, F14 and claim 2: after a stop of MRlap, CAUSE, MR-APSS, LHC-MR or a complete GWAS the number in the status file can belong to another program
# (a restart of the computer gives the numbers again). The task must be shown as stopped. Linux and macOS.
#   Rscript --vanilla p8_pid.R ENGINE_DIR WORK          (WORK = a new folder; P8FILES = the folder that holds p8common.R)
# Expected number of comparisons: 26. Time below one minute.
source(file.path(Sys.getenv("P8FILES", "."), "p8common.R")); a <- p8_args(2L, "p8_pid.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2])
h <- studio_new("Stopped tasks"); p <- list(folder = "P01_x_y", ex = "lib:X", out = "lib:Y", exName = "X", outName = "Y"); key <- "sim-exp-1"
now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); long_ago <- "2001-01-01 00:00:00"
other <- as.integer(system2("sh", c("-c", shQuote("sleep 600 > /dev/null 2>&1 & echo $!")), stdout = TRUE)); me <- Sys.getpid()      # a program that is not R, started here; and this R itself
if (is.na(other) || system2("kill", c("-0", other)) != 0L) p8_stop("the other program did not start")
T <- list(MRlap = list(f = .mrlap_status_file(h$dir, p$folder), read = function() mrlap_job_read(h, p), start = function() mrlap_pair_start(h, p, E$root)),
          CAUSE = list(f = .cause_status_file(h$dir, p$folder), read = function() cause_job_read(h, p), start = function() cause_pair_start(h, p, E$root)),
          `MR-APSS` = list(f = .mrapss_status_file(h$dir, p$folder), read = function() mrapss_job_read(h, p), start = function() mrapss_pair_start(h, p, E$root)),
          `LHC-MR` = list(f = .lhcmr_status_file(h$dir, p$folder), read = function() lhcmr_job_read(h, p)),
          `complete GWAS` = list(f = .fg_status_file(.fg_dl_dir(key, E$root)), read = function() fullgwas_job_read(key, E$root)))
put <- function(f, pid, time) { dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeLines(jsonlite::toJSON(list(state = "running", step = "downloading", msg = "", key = key, mode = "opengwas", name = "X", pid = pid, time = time), auto_unbox = TRUE), f) }
for (n in names(T)) { x <- T[[n]]; gone <- if (n == "complete GWAS") "cancelled" else "stopped"
  text <- if (n == "complete GWAS") "Stopped when MR Studio or the computer was closed. Resume continues where it stopped." else paste0("The run stopped (the app or the computer was closed). Run it again", if (n == "LHC-MR") " to continue from the fits already saved." else ".")
  put(x$f, other, now); j <- x$read(); ok(paste0(n, ": the number belongs to a program that is not R: the task is stopped"), identical(j$state, gone), j$state); ok(paste0(n, ": and the text says how to go on"), identical(j$msg, text), j$msg)
  if (!is.null(x$start)) { m <- err_of(x$start()); ok(paste0(n, ": it can be started again, nothing is said to be running"), !grepl("already running", m), m) }
  put(x$f, me, long_ago); j <- x$read(); ok(paste0(n, ": the number belongs to an R process, but the task began before the last restart: stopped"), identical(j$state, gone), j$state)
  put(x$f, me, now); j <- x$read(); ok(paste0(n, ": the number belongs to a living R process of today: the task is running (so this test can tell them apart)"), identical(j$state, "running"), j$state)
  if (!is.null(x$start)) { m <- err_of(x$start()); ok(paste0(n, ": a second start is refused while it runs"), identical(m, paste(n, "is already running for this pair.")), m) } }
tools::pskill(other)
p8_end(26L)
