# Phase 8, C4, C5 (files of the LHC-MR authors) and C13 (description of a complete GWAS) on a small test disk that is really filled. Linux.
#   Rscript --vanilla p8_space.R ENGINE_DIR DISK          (DISK = the mount point of an image of 400 MB to 2 GB that the user may write; P8FILES = the folder with p8common.R and fill_disk.py)
# No LD file of the authors is used: the cut files hold zeros. Expected number of comparisons: 14. Time below two minutes.
F <- Sys.getenv("P8FILES", "."); source(file.path(F, "p8common.R")); a <- p8_args(2L, "p8_space.R ENGINE_DIR DISK"); D <- normalizePath(a[2])
fill <- function(...) { if (system2(Sys.getenv("PYTHON", "python3"), c("-I", file.path(F, "fill_disk.py"), shQuote(D), ...)) != 0L) p8_stop("the test disk could not be filled or emptied") }
fill("--release"); W <- tempfile("space_", tmpdir = D); E <- p8_engine(a[1], W); free <- function() disk_free_bytes(E$root)
df <- as.numeric(strsplit(trimws(system2("df", c("-P", "-k", shQuote(D)), stdout = TRUE)[2]), "\\s+")[[1]][4]) * 1024; near("the free space the app measures is the one of this disk", free(), df, 2e6)
# C4: the plan of a download, asked on this disk
B <- list(info = function(jwt, id = NULL) data.frame(id = "sim-exp-1", trait = "X", population = "European", sex = "Males and Females", build = "HG19/GRCh37", author = "X", consortium = "", category = "Risk factor", subcategory = "", unit = "SD", note = "", pmid = "1", ncase = NA, ncontrol = NA, sample_size = 1000, nsnp = 1e5, year = 2020, mr = 1), files = function(id, jwt) list("http://127.0.0.1:9/sim-exp-1.vcf.gz"))
b64 <- function(x) sub("=+$", "", chartr("+/", "-_", jsonlite::base64_enc(charToRaw(x)))); jwt <- paste(b64('{"alg":"none","typ":"JWT"}'), b64(sprintf('{"iss":"stand-in","sub":"nobody","iat":1,"exp":%d}', as.integer(Sys.time()) + 86400L)), b64("not a signature"), sep = ".")      # no credential: it opens nothing
plan <- function(bytes) fullgwas_plan("sim-exp-1", jwt, root = E$root, backend = B, size_fun = function(u) bytes)
p1 <- plan(50e6); ok("a file of 50 MB fits with less than 2 GB to spare: the level is warn", identical(p1$level, "warn") && p1$free_bytes - p1$need_bytes < 2 * 1024^3, p1$level); ok("and the text says it", grepl("^It fits, but only about .+ would stay free afterwards", p1$msg), p1$msg)
near("the space it needs is the file and 2.2 times the file", p1$need_bytes, 50e6 * 3.2, 1)
fill("--leave-kb", "102400"); p2 <- plan(50e6); ok("with 100 MB free the same file is blocked", identical(p2$level, "block"), p2$level); ok("and the text says it", grepl("^Not enough free space: this needs about .+ is free on the disk that holds the Data library", p2$msg), p2$msg)
m <- err_of(fullgwas_download_start("sim-exp-1", "X", jwt, root = E$root, backend = B, plan = p2)); ok("the download is refused with this text", grepl("^Not enough free space: this needs about", m), m); ok("and no task is made", !length(list.files(file.path(.fg_lib(E$root), ".downloads"), all.files = TRUE, no.. = TRUE)))
fill("--release")
# C13: the disk becomes full after the table of a complete GWAS and before its description
n <- 20000L; d <- data.frame(snp = paste0("rs", seq_len(n)), chr = "1", pos = seq_len(n), ea = "A", oa = "G", eaf = 0.3, beta = 0.01, se = 0.01, p = 0.3, n = 1000)
res <- list(data = d, repeated = NULL, peek = list(kind = "continuous", ncase = "", ncontrol = "", meta = list()), stats = list(rsids = n, rows_kept = n, rows_read = n, samples = 1L, sample = "sim", header_variants = n, dropped = list()))
spec <- list(library = .fg_lib(E$root), name = "Full", key = "k", facts = list(ancestry = "EUR", n = 1000)); dir.create(spec$library, recursive = TRUE, showWarnings = FALSE)
pq0 <- pq_save; pq_save <- function(...) { r <- pq0(...); fill("--leave-kb", "0"); r }; m <- err_of(fullgwas_save(res, spec, "0", 1)); pq_save <- pq0
ok("full before the description: the reason", identical(m, "The description of the dataset could not be written, so nothing was saved. Free some space on the disk and try again."), m); ok("no dataset is left in the Data library", !dir.exists(file.path(spec$library, "Full")), paste(list.files(spec$library, all.files = TRUE), collapse = ", "))
fill("--release"); m <- err_of(fullgwas_save(res, spec, "0", 1)); ok("with free space it is saved", !nzchar(m) && nrow(nanoparquet::read_parquet(file.path(spec$library, "Full", "standardised.parquet"))) == n && length(jsonlite::fromJSON(file.path(spec$library, "Full", "recipe.json"))) > 0, m)
# C5: a file of the LHC-MR authors that was cut by a full disk
L <- lhcmr_ref_dir(); dir.create(L, recursive = TRUE, showWarnings = FALSE); for (w in names(LHCMR_REF)) writeBin(raw(1e6), file.path(L, LHCMR_REF[[w]]$file)); s <- lhcmr_ref_status(); ok("cut files of the LHC-MR authors are not counted as installed", identical(c(s$ld, s$rho), c(FALSE, FALSE)))
h <- studio_new("Cut files"); for (w in c("X", "Y")) { x <- spec; x$name <- w; fullgwas_save(res, x, "0", 1) }; m <- err_of(lhcmr_pair_run(h, list(folder = "P01_x_y", ex = "lib:X", out = "lib:Y", exName = "X", outName = "Y"), E$root)); ok("LHC-MR says so", identical(m, "The LD files of the LHC-MR authors are not installed yet, or one of them is not complete. Press Download to fetch them."), m)
g <- file.path(L, LHCMR_REF$rho$file); con <- file(g, "r+b"); seek(con, LHCMR_REF$rho$bytes - 1, rw = "write"); writeBin(raw(1), con); close(con); ok("a file with the right size only (its MD5 differs) does not make the pair complete", isTRUE(lhcmr_ref_status()$rho) && isFALSE(lhcmr_ref_status()$ld))
unlink(W, recursive = TRUE); fill("--release")
p8_end(14L)
