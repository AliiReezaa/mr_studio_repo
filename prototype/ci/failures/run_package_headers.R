# UNTESTED draft, never run. Every one of the 49 methods: does the script it exports name the packages it uses, with the pinned version or commit?
#   Rscript --vanilla run_package_headers.R ENGINE_DIR WORK
# For each method one script is written (nothing is calculated) and read as text:
#   49  the line "# Package  :" names every package of the method with its pin (or says that there is none beyond base R)
#   49  every package that the script calls with "::" stands in that line, or belongs to base R, is the reader of the workbook, or helps to
#       install or open the script (remotes, rstudioapi)
#    4  the four packages pinned by version are installed in that version (MendelianRandomization, simex, boot, PPMR)
#    1  there are 49 methods
# A commit cannot be checked in the installed packages: the R of the app does not keep it. The table that is printed at the end (method, line)
# is the one to compare with the package table of the plan.
# Expected number of comparisons: 103
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(2L, "run_package_headers.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2]); source(file.path(here, "p8pairs.R")); set.seed(20270101); k <- 20L; bx <- stats::runif(k, .05, .1); by <- .2 * bx + stats::rnorm(k, 0, .006); ld <- diag(k)
I1 <- p8_pair(bx, .005, by, .006); I2 <- p8_pair(bx, .005, by, .006, ld = ld); I3 <- p8_multi(cbind(bx, stats::runif(k, -.1, .1)), matrix(.005, k, 2), by, .006); BASE <- c(rownames(utils::installed.packages(priority = "base")), "readxl", "remotes", "rstudioapi"); TAB <- character(); ok("there are 49 methods", length(AD) == 49L, length(AD))
for (id in names(AD)) { d <- tempfile("pair"); dir.create(d); I <- switch(AD[[id]]$input_kind, pair_iv = I1, pair_iv_ld = I2, multi_iv = I3, NULL); L <- tryCatch({ info <- materialise_pair(d, list(list(adapter = AD[[id]], input = I, params = list())), 1L); readLines(file.path(d, "02_scripts", info[[id]]$script_file)) }, error = function(e) character())
  h <- grep("^# Package  :", L, value = TRUE); pins <- unlist(AD[[id]]$packages); ok(paste(id, "names its packages with their pins"), length(h) == 1L && if (length(pins)) all(vapply(names(pins), function(p) grepl(p, h, fixed = TRUE) && grepl(pins[[p]], h, fixed = TRUE), TRUE)) else grepl("none beyond base R", h), paste(h, collapse = " "))
  code <- sub("^\\s*#.*$|\\s{2,}#.*$", "", L); code <- code[!grepl("requireNamespace(", code, fixed = TRUE)]   # a line that first asks whether the package is there does not need it
  deps <- unique(unlist(lapply(names(pins), function(p) tryCatch(trimws(sub("[(].*", "", unlist(strsplit(unlist(utils::packageDescription(p)[c("Depends", "Imports")]), ",")))), error = function(e) character(), warning = function(w) character()))))   # installed together with a named package
  used <- unique(sub(":::?$", "", unlist(regmatches(code, gregexpr("[A-Za-z][A-Za-z0-9.]*:::?", code))))); extra <- used[!(used %in% c(BASE, deps)) & !vapply(used, function(p) any(grepl(p, h, fixed = TRUE)), TRUE)]; ok(paste(id, "uses no package that the line does not name"), length(L) > 20L && !length(extra), paste(extra, collapse = " ")); TAB <- c(TAB, paste(id, paste(h, collapse = " "))); unlink(d, recursive = TRUE) }
for (p in c("MendelianRandomization", "simex", "boot", "PPMR")) { pin <- unique(unlist(lapply(AD, function(x) x$packages[[p]]))); v <- tryCatch(utils::packageDescription(p)$Version, error = function(e) "", warning = function(e) ""); ok(paste(p, "is installed in the pinned version"), length(pin) == 1L && identical(pin, v), paste(v, "pin", paste(pin, collapse = " "))) }
cat(TAB, sep = "\n"); p8_end(103L)
