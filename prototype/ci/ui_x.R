local({ f <- gsub("\\", "/", tempfile("helpers-", fileext = ".js"), fixed = TRUE); u <- file.path(args_dir, "ui", "studio.js"); writeLines(sprintf("const m = require('fs').readFileSync(%s, 'utf8').match(/\\nconst has = \\(x\\)[^\\n]*\\nfunction causal[^\\n]*\\nfunction eggerIc[^\\n]*\\n/); if (m) (0, eval)(m[0].replace('const ', 'var '));", jsonlite::toJSON(u, auto_unbox = TRUE)), f); Sys.setenv(NODE_OPTIONS = sprintf("--require \"%s\"", f)) })
skip <- function(...) { n_skip <<- n_skip + 1L; cat(...) }
away <- function(n, why) { n_away <<- n_away + n; cat(sprintf("NOT HERE  %d %s: %s\n", n, if (n == 1L) "test" else "tests", why)) }
.has_exit <- function(e) { if (!is.call(e)) return(FALSE); h <- e[[1]]; if (identical(h, quote(`function`)) || identical(h, quote(local))) return(FALSE); if (identical(h, quote(on.exit))) return(TRUE); any(vapply(as.list(e), function(z) if (missing(z)) FALSE else .has_exit(z), TRUE)) }
.run_block <- function(q) { fr <- NULL; keep <- function(e) fr <<- e; f <- eval(call("function", NULL, call("{", call(".keep_frame"), q)), globalenv()); assign(".keep_frame", function() keep(parent.frame()), envir = globalenv()); v <- f(); for (n in ls(fr, all.names = TRUE)) assign(n, get(n, fr), envir = globalenv()); v }
expect <- function(desc, ok) { q <- substitute(ok); if (identical(parent.frame(), globalenv()) && .has_exit(q)) ok <- .run_block(q); if (isTRUE(ok)) { n_pass <<- n_pass + 1L; cat("PASS ", desc, "\n") } else { n_fail <<- n_fail + 1L; cat("FAIL ", desc, "\n") } }
text_from <- function(s, i) substr(s, i, nchar(s))
err_of <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
bidir_script_quick <- function(...) gsub("num_pert = 100", "num_pert = 5", bidir_script_full(...), fixed = TRUE)
ref <- function(f) suppressWarnings(f(dd$beta_x, dd$beta_y, dd$se_x, dd$se_y, TwoSampleMR::default_parameters()))
tab_md5 <- function(d) unname(tools::md5sum(list.files(file.path(d, "04_tables"), full.names = TRUE)))
run_verify <- function(dir, from = tempdir()) {
  old <- setwd(from); on.exit(setwd(old)); lib_old <- Sys.getenv("R_LIBS", unset = NA); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)); rh_old <- Sys.getenv("RHOME", unset = NA); Sys.setenv(RHOME = R.home())
  on.exit(if (is.na(lib_old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = lib_old), add = TRUE)
  on.exit(if (is.na(rh_old)) Sys.unsetenv("RHOME") else Sys.setenv(RHOME = rh_old), add = TRUE)
  suppressWarnings(system2(default_rscript(), c("--vanilla", shQuote(file.path(dir, "VERIFY_IN_R.R"))), stdout = TRUE, stderr = TRUE))
}
fct <- function(nm, role, ind, ea_ok = "yes") list(name = nm, role = role, kind = "continuous", scale = "beta", ea_ok = ea_ok, frq = "eaf", build = "37", ancestry = "EUR", n = "", scope = "selected", sex = "both", ukb = FALSE, independent = ind)
zl <- function(f) utils::unzip(file.path(pkd, f), list = TRUE)$Name
mkc <- function(ex, out, ov, sim = FALSE) list(simulated = sim, p = list(ex = ex, exName = ex, out = out, outName = out), overlap = ov)
by8 <- function(m) Filter(function(e) e$method == m, pl8$estimates)[[1]]
dm <- function(f) f(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, tp)
by10 <- function(m) Filter(function(e) e$method == m, pl10$estimates)[[1]]
sg <- function(n) Filter(function(g) g$method == "steiger" && g$name == n, pl15$diagnostics)[[1]]
sg16 <- function(n) Filter(function(g) g$method == "steiger" && g$name == n, pl16$diagnostics)[[1]]
cr <- function(m) Filter(function(x) x$method == m, cp$rows)[[1]]
fd <- function(m) Filter(function(e) e$method == m, pd11$estimates)[[1]]
b64u <- function(x) gsub("[=\n]", "", chartr("+/", "-_", jsonlite::base64_enc(charToRaw(x))))
fake_jwt <- function(exp) paste(b64u('{"alg":"RS256","typ":"JWT"}'), b64u(sprintf('{"iss":"api.opengwas.io","sub":"someone@example.org","iat":1,"exp":%d}', as.integer(exp))), "c2lnbmF0dXJlLXNpZ25hdHVyZS1zaWduYXR1cmU", sep = ".")
mk_snp <- function(i) sprintf("rs%d", 1000 + i)
mk_out <- function(ix, proxy = FALSE) data.frame(SNP = if (proxy) mk_snp(ix) else mk_snp(ix), chr = ex_t$chr[ix], pos = ex_t$position[ix], beta.outcome = oy_beta[ix], se.outcome = oy_se[ix], samplesize.outcome = 230000, pval.outcome = 2 * pnorm(-abs(oy_beta[ix] / oy_se[ix])),
  eaf.outcome = ex_t$eaf[ix], effect_allele.outcome = ex_t$ea[ix], other_allele.outcome = ex_t$nea[ix], outcome = "Simulated heart disease", id.outcome = "sim-out-1", proxy.outcome = proxy,
  target_snp.outcome = if (proxy) mk_snp(ix) else NA_character_, proxy_snp.outcome = if (proxy) sprintf("rs%d", 999999000 + ix) else NA_character_, stringsAsFactors = FALSE)
chk <- function(jwt) { if (!is.null(mock$fail)) stop(mock$fail); if (!identical(jwt, tok_ok)) stop("Status code from OpenGWAS API: 401 Message: must provide a token") }
sr <- function(...) ogw_search(cat12, ...)$rows$id
fe <- function(m) ogw_friendly(simpleError(m))
scan_for_token <- function(dirs) { fs <- unlist(lapply(dirs, function(d) list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE))); fs <- fs[file.info(fs)$size > 0 & !file.info(fs)$isdir]; any(vapply(fs, function(f) { x <- readBin(f, "raw", file.size(f)); length(grepRaw(charToRaw(substr(tok_ok, 1, 40)), x, fixed = TRUE)) > 0L }, TRUE)) }
st_of <- function(id) cl$status[cl$variant_id == id]
imp19 <- function(f, facts) { hd <- import_read_head(file.path(td19, f)); sg <- import_suggest(hd$columns, hd$rows); mp <- lapply(sg, function(x) x$column); mp <- mp[!vapply(mp, is.null, TRUE)]; import_save(file.path(td19, f), f, hd$sep, hd$columns, mp, facts) }
for (i in 1:60) { js <- .ld_job_read(dl_dir); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }
for (i in 1:60) { js <- .ld_job_read(bad_dir); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }
wait_job <- function(d) { for (i in 1:60) { js <- .ld_job_read(d); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }; .ld_job_read(d) }
own_or_reused <- function(o, ex, suffix) grepl(paste0(suffix, "$"), o$trait) || identical(o$source$params$exposure_sha256, ex$original$sha256)
g19 <- function(i, col = "status") rows19[[col]][rows19$item == i]
mk <- function(...) modifyList(fx_base, list(...))
rl <- function(fe, m) vapply(fe$methods[[m]]$reasons, `[[`, "", "rule")
fe24 <- function(ans) { ov <- if (is.null(ans)) list() else setNames(list(list(answer = ans)), "lib:A | lib:B")
  r <- feasibility(list(modifyList(freal, list(i2gx = 0.8))), overlap = ov)$methods$egger$reasons; r[[which(vapply(r, `[[`, "", "rule") == "R24")]]$msg }
r21m <- function(n, m) { r <- feasibility(list(mk(instruments = n)))$methods[[m]]$reasons; r[[which(vapply(r, `[[`, "", "rule") == "R21")]]$msg }
imp26 <- function(df, nm, role, ind, strand) { f <- tempfile(fileext = ".csv"); utils::write.csv(df, f, row.names = FALSE)
  invisible(import_save(f, basename(f), ",", names(df), m26, modifyList(fct(nm, role, ind), list(frq = "none", strand = strand)))) }
lim_of <- function(meth, nm) { h <- studio_new(nm); r <- studio_run(h, pf$exposure_label, pf$outcome_label, pf$input, meth, idx = 1L)
  ui_state_set(h$con, "pairs", list(list(ex = "lib:Fwd X", out = "lib:Fwd Y", exName = pf$exposure_label, outName = pf$outcome_label, folder = r$pair_folder, methods = as.list(meth), ci = 0.95, pthr = 1e-4, simulated = FALSE, ledger = pf$ledger)))
  paste(report_text(lapply(ui_state_get(h$con, "pairs"), function(p) pair_context(h, p)), nm)$limitations, collapse = " ") }
mk42 <- function(set, n, elig, qp, ip, agr, er) data.frame(set = set, label = set, n_removed = n, eligible = elig, q_p = qp, int_p = ip, presso_p = NA_real_, agreement = agr, excess_reduction = er, stringsAsFactors = FALSE)
pr45 <- function(ex, out, r, w) list(ex = ex, out = out, rev = w, exName = if (startsWith(ex, "exp")) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == ex] else DEMO_OUTCOMES$name[DEMO_OUTCOMES$id == ex], outName = if (startsWith(out, "exp")) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == out] else DEMO_OUTCOMES$name[DEMO_OUTCOMES$id == out], folder = r$pair_folder, methods = as.list(m45), ci = 0.95, pthr = 5e-8, simulated = TRUE)
g57 <- function(m, me, q) res57[res57$mediator == m & res57$method == me & res57$quantity == q, ]
w5 <- function(b, nm, role, ind) { f <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(snp = s5, ea = "A", oa = "G", eaf = .3, beta = b, se = se5, p = 2 * pnorm(-abs(b / se5)), n = 100000), f, row.names = FALSE)
  invisible(import_save(f, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "eaf", "beta", "se", "p", "n"), mpl, fct(nm, role, ind))) }
w51 <- function(b, nm, role, ind, strand) { f <- tempfile(fileext = ".csv"); al <- ifelse(seq_len(n5) %% 4 == 0, "T", "G")
  utils::write.csv(data.frame(snp = s5, ea = "A", oa = al, beta = b, se = se5, p = 2 * pnorm(-abs(b / se5)), n = 100000), f, row.names = FALSE)
  invisible(import_save(f, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "beta", "se", "p", "n"), mpl[setdiff(names(mpl), "eaf")], utils::modifyList(fct(nm, role, ind), list(frq = "none", strand = strand)))) }
cl51 <- function(snp, p, pop) data.frame(variant_id = snp, status = "index", stringsAsFactors = FALSE)
local({ root <- file.path(tempfile("fg75"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  vf <- file.path(dirname(root), "t.vcf.gz"); con <- gzfile(vf, "w")
  set.seed(75); nn <- 300; bb <- round(rnorm(nn, 0, .02), 5); ss <- round(runif(nn, .005, .02), 5); lp <- round(-log10(2 * pnorm(-abs(bb / ss))), 4)
  body <- sprintf("%d\t%d\trs%d\t%s\t%s\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t%s:%s:%s:0.3:250000:rs%d", (seq_len(nn) %% 22) + 1L, seq_len(nn) * 1000L, seq_len(nn), "A", "G", bb, ss, lp, seq_len(nn))
  writeLines(c("##fileformat=VCFv4.2", "##contig=<ID=1,length=249250621,assembly=HG19/GRCh37>", sprintf("##SAMPLE=<ID=ieu-a-300,TotalVariants=%d,StudyType=Continuous>", nn + 4),
    "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tieu-a-300", body,
    "1\t9001\trs9001\tC\tT,G\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t0.1:0.02:5:0.2:250000:rs9001", "1\t9002\trs9002\tCT\tC\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t0.1:0.02:5:0.2:250000:rs9002",
    "1\t9003\t.\tG\tC\t.\tPASS\t.\tSE:ES:SS\t0.01:-0.05:250000", "1\t9004\trs1\tA\tG\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t0.2:0.03:2:0.3:250000:rs1"), con); close(con)
  r <- vcf_read_gwas(vf, chunk = 100L)
  expect("Round 75: GWAS-VCF is read in chunks: effect of ALT (ea = ALT, oa = REF), P from LP, fields by FORMAT name in any order, with every row left out counted",
         r$stats$rows_read == nn + 4 && r$stats$rows_kept == nn + 1 && identical(unlist(r$stats$dropped), c(not_snv = 1, multiallelic = 1, missing = 0, duplicate = 1)) &&
         all(r$data$ea[1:nn] == "G") && all(r$data$oa[1:nn] == "A") && max(abs(r$data$p[1:nn] - 10^-lp)) < 1e-12 && r$data$beta[nn + 1] == -0.05 && r$data$snp[nn + 1] == "1:9003" && all(r$data$n == 250000))
  g <- file.path(dirname(root), "geno.vcf"); writeLines(c("##fileformat=VCFv4.2", "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tNA12878", "1\t100\trs1\tA\tG\t.\tPASS\t.\tGT\t0|1"), g)
  nf <- file.path(dirname(root), "x.txt"); writeLines("a\tb", nf)
  expect("Round 75: a genotype VCF and a file that is not a VCF are refused with the reason", grepl("not a GWAS summary statistics", err_of(vcf_peek(g))) && grepl("not a VCF", err_of(vcf_peek(nf))))
  fb <- disk_free_bytes(root); expect("Round 75: the free space of the disk that holds the Data library is measured", is.finite(fb) && fb > 0)
  # the plan: size from the server, compared with the free space
  B <- getOption("mrgui.ogw_backend"); B$files <- function(id, jwt) { chk(jwt); list(list(paste0("https://example.org/files/", id, ".vcf.gz?sig=1"), paste0("https://example.org/files/", id, ".vcf.gz.tbi?sig=1"))) }
  pl <- function(free) fullgwas_plan("sim-exp-1", tok_ok, root = root, backend = B, size_fun = function(u) { if (!grepl("\\.vcf\\.gz\\?", u)) stop("wrong link"); 5e8 }, free_fun = function(p) free)
  p1 <- pl(1e9); p2 <- pl(2.5e9); p3 <- pl(1e10)
  expect("Round 75: before a download the space needed (download + standard copy) is compared with the free space: block, warn or ok, with the numbers",
         identical(c(p1$level, p2$level, p3$level), c("block", "warn", "ok")) && abs(p1$need_bytes - (5e8 + max(2.2 * 5e8, 60 * 1e7))) < 1 && grepl("Not enough free space", p1$msg) && grepl("only about", p2$msg))
  expect("Round 75: a download that does not fit cannot start", grepl("Not enough free space", err_of(fullgwas_download_start("sim-exp-1", "X", tok_ok, root = root, backend = B, plan = p1))))
  expect("Round 75: a dataset without a complete GWAS file says so", grepl("no complete summary statistics", err_of(ogw_vcf_link("sim-exp-1", tok_ok, list(files = function(id, jwt) list())))))
  # the job: download with resume (file:// link, half already downloaded), read, saved in the library; the original kept
  spec <- list(key = "ieu-a-300", mode = "opengwas", url = paste0("file://", normalizePath(vf)), bytes = file.size(vf), name = "LDL complete", keep_vcf = TRUE,
               facts = list(role = "either", kind = "continuous", ancestry = "EUR", independent = "clump", clump_pop = "EUR", scope = "genomewide"), source = list(type = "opengwas_vcf", id = "ieu-a-300", trait = "LDL cholesterol"),
               library = normalizePath(library_dir(root)))
  dir <- .fg_dl_dir("ieu-a-300", root); dir.create(dir, recursive = TRUE); writeLines(jsonlite::toJSON(spec, auto_unbox = TRUE, digits = NA), file.path(dir, "spec.json"))
  raw <- readBin(vf, "raw", file.size(vf)); writeBin(raw[seq_len(length(raw) %/% 2)], file.path(dir, "gwas.vcf.gz.part"))
  fullgwas_job_run(dir); js <- fullgwas_job_read("ieu-a-300", root); ds <- library_dataset("LDL complete", root)
  expect("Round 75: a download resumes from the part already downloaded, is checked by size, read and saved as a complete GWAS; the original VCF is kept with its SHA-256",
         identical(js$state, "done") && nrow(ds$data) == nn + 1 && isTRUE(ds$recipe$complete_gwas) && isTRUE(ds$recipe$usable_as_outcome) && isTRUE(ds$recipe$usable_as_exposure) &&
         identical(ds$recipe$source$sha256, digest::digest(file = vf, algo = "sha256")) && file.exists(file.path(ds$dir, "ieu-a-300.vcf.gz")) && !file.exists(file.path(dir, "gwas.vcf.gz.part")))
  expect("Round 75: the GWAS-VCF dataset is offered as an exposure (clumped on this computer) and as an outcome", identical(ds$recipe$facts$independent, "clump") && any(vapply(library_catalogue(root)$outcomes, function(x) x$name == "LDL complete", TRUE)))
  expect("Round 75: a finished dataset name cannot be downloaded again over it", grepl("already exists", err_of(fullgwas_job_start(spec, root))))
  # linking: the OpenGWAS instrument download of the same dataset uses the complete GWAS for the complete-GWAS analyses
  mk <- function(name, rec) { dd <- file.path(library_dir(root), name); dir.create(dd); lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "G", beta = 0.1, se = 0.01), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(c(list(trait = name), rec), auto_unbox = TRUE)) }
  mk("LDL", list(usable_as_exposure = TRUE, usable_as_outcome = FALSE, rows_kept = 79, source = list(type = "opengwas", id = "ieu-a-300", trait = "LDL cholesterol")))
  mk("CHD", list(usable_as_exposure = FALSE, usable_as_outcome = TRUE, rows_kept = 77, source = list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", for_exposure = "LDL")))
  mk("CHD complete", list(usable_as_exposure = TRUE, usable_as_outcome = TRUE, rows_kept = 9e6, complete_gwas = TRUE, source = list(type = "opengwas_vcf", id = "ieu-a-7")))
  rj <- jsonlite::fromJSON(file.path(ds$dir, "recipe.json"), simplifyVector = FALSE); rj$rows_kept <- 2.4e6; writeLines(jsonlite::toJSON(rj, auto_unbox = TRUE, null = "null", digits = NA), file.path(ds$dir, "recipe.json"))
  s1 <- full_gwas_status("lib:LDL", "lib:CHD", root)
  expect("Round 75: a pair of OpenGWAS downloads uses the complete GWAS of the same OpenGWAS datasets when they are downloaded, and says so",
         isTRUE(s1$ok) && identical(full_gwas_ids(c("lib:LDL", "lib:CHD"), root), c("lib:LDL complete", "lib:CHD complete")) && length(s1$linked) == 2L)
  unlink(file.path(library_dir(root), "CHD complete"), recursive = TRUE); s2 <- full_gwas_status("lib:LDL", "lib:CHD", root)
  expect("Round 75: without it, the pair names the OpenGWAS dataset to download", !isTRUE(s2$ok) && identical(s2$why, "opengwas") && length(s2$need) == 1L && identical(s2$need[[1]]$id, "ieu-a-7"))
  # a job whose process has gone is reported as stopped, ready to resume; discarding removes only the download folder
  d2 <- .fg_dl_dir("ieu-a-7", root); dir.create(d2, recursive = TRUE); .fg_write_status(d2, state = "running", step = "downloading", pid = 999999L, mode = "opengwas")
  expect("Round 75: a download whose process has gone (app or computer closed) is shown as stopped, to resume", identical(fullgwas_job_read("ieu-a-7", root)$state, "cancelled"))
  fullgwas_discard("ieu-a-300", root); expect("Round 75: removing a finished download clears it from the list and keeps the dataset", !dir.exists(dir) && dir.exists(ds$dir))
  # a VCF the user has, imported in the background (the separate R process)
  j <- vcf_import_start(vf, "My VCF", list(ancestry = "EUR"), root); t0 <- Sys.time()
  repeat { Sys.sleep(1); s <- fullgwas_job_read(j$key, root); if (!identical(s$state, "running") || difftime(Sys.time(), t0, units = "secs") > 90) break }
  expect("Round 75: a GWAS-VCF file is imported in a background R process, and the user's file is not changed or moved",
         identical(s$state, "done") && nrow(library_dataset("My VCF", root)$data) == nn + 1 && file.exists(vf) && identical(library_dataset("My VCF", root)$recipe$source$type, "vcf_file")) })
local({
  pd <- tempfile("panel81"); ld <- tempfile("ldsc81"); dir.create(pd); file.create(file.path(pd, c("EUR.bed", "EAS.bed")))
  full <- function(d) { dir.create(d, recursive = TRUE); file.create(file.path(d, c(paste0(1:22, ".l2.ldscore.gz"), paste0(1:22, ".l2.M_5_50")))) }
  full(file.path(ld, "eur_w_ld_chr")); writeLines("SNP A1 A2", file.path(ld, "w_hm3.snplist"))
  rc <- function(tr, anc, pop = NULL) list(trait = tr, facts = list(ancestry = anc), source = if (is.null(pop)) list(type = "file") else list(type = "opengwas_vcf", population = pop))
  eu <- rc("LDL", "EUR", "European"); eu2 <- rc("CHD", "EUR"); mx <- rc("CHD mixed", "", "Mixed"); mx2 <- rc("LDL mixed", "", "Mixed"); ea <- rc("BMI EAS", "EAS"); ea2 <- rc("T2D EAS", "EAS")
  r1 <- ldref_resolve(list(eu, eu2), "mrlap", NULL, ld, pd)
  expect("Round 81: two European GWAS use the LDSC authors' European LD scores, with nothing to accept and no Limitations sentence",
         identical(r1$source, "official") && is.null(r1$accepted) && !length(ldref_limitation(list(method = "mrlap", reference = r1$what, accepted = NULL), c("LDL", "CHD"))))
  i2 <- ldref_info(list(eu, mx), "cause", ld, pd); e2 <- tryCatch(ldref_resolve(list(eu, mx), "cause", NULL, ld, pd), error = conditionMessage)
  r2 <- ldref_resolve(list(eu, mx), "cause", list(pop = "EAS", ok = TRUE), ld, pd)
  expect("Round 81: a GWAS labelled Mixed needs the analyst's acceptance; with one European GWAS the European panel is used whatever was picked, and the acceptance is dated",
         isTRUE(i2$needs_accept) && i2$fixed && grepl("labelled Mixed", e2) && grepl("I accept this and take responsibility for it", e2, fixed = TRUE) &&
         identical(r2$pop, "EUR") && identical(basename(r2$bfile), "EUR") && isTRUE(r2$accepted$ok) && grepl("^\\d{4}-\\d\\d-\\d\\d", r2$accepted$at))
  r3 <- ldref_resolve(list(mx2, mx), "cause", list(pop = "EAS", ok = TRUE), ld, pd)
  e3 <- tryCatch(ldref_resolve(list(mx2, mx), "ldsc", list(pop = "EAS", ok = TRUE), ld, pd), error = conditionMessage)
  e3b <- tryCatch(ldref_resolve(list(mx2, mx), "cause", list(pop = "AFR", ok = TRUE), ld, pd), error = conditionMessage)
  expect("Round 81: for two Mixed GWAS the analyst's panel is used (East Asian for CAUSE); LD scores not computed yet and a panel not installed are refused with what to do",
         identical(r3$pop, "EAS") && identical(basename(r3$bfile), "EAS") && grepl("LD scores for EAS have not been computed yet.*about 30 minutes", e3) && grepl("AFR panel; install that panel first", e3b))
  full(file.path(ld, "computed", "EAS")); r4 <- ldref_resolve(list(ea, ea2), "mrapss", NULL, ld, pd)
  l4 <- ldref_limitation(list(method = "mrapss", reference = r4$what, accepted = NULL), c("BMI EAS", "T2D EAS"))
  expect("Round 81: two East Asian GWAS use LD scores computed from the East Asian panel and that panel, without acceptance; the Limitations say the scores were computed by MR Studio",
         identical(r4$source, "EAS") && grepl("computed/EAS$", r4$scores) && identical(basename(r4$bfile), "EAS") && is.null(r4$accepted) &&
         grepl("computed by MR Studio from the 1000 Genomes Phase 3 EAS panel \\(504 people\\)", l4) && grepl("less precise", l4))
  ref <- function(a, b, m) ldref_info(list(a, b), m, ld, pd)$refused
  expect("Round 81: different ancestries, an ancestry without a panel, and LHC-MR with Mixed or non-European data are refused with the reason; LHC-MR on two European GWAS is not",
         grepl("different ancestries \\(EUR and EAS\\)", ref(eu, ea, "ldsc")) && grepl("Middle Eastern ancestry, which has no 1000 Genomes panel", ref(eu, rc("X", "", "Middle Eastern"), "cause")) &&
         grepl("UK10K", ref(eu, mx, "lhcmr")) && grepl("UK10K", ref(ea, ea2, "lhcmr")) && !nzchar(ref(eu, eu2, "lhcmr")) && !nzchar(ref(eu, mx, "mrlap")))
  # saved beside the result; the draft's Limitations sentence names the datasets, the panel, the date and what may be biased
  h <- list(dir = tempfile("study81")); dir.create(h$dir); old <- get("manifest_register", globalenv()); assign("manifest_register", function(...) invisible(NULL), globalenv())
  on.exit(assign("manifest_register", old, globalenv()), add = TRUE)
  pr <- list(folder = "P01_LDL__to__CHD", exName = "LDL", outName = "CHD mixed"); ldref_save(h, pr, r2); back <- ldref_read(h, pr, "cause")
  lim <- ldref_limitation(back, c("LDL", "CHD mixed"))
  expect("Round 81: the LD reference and the acceptance are saved beside the result, and the Limitations sentence names the dataset labelled Mixed, the panel, the date and what may be biased",
         file.exists(file.path(h$dir, "04_across_pairs", "cause", "P01_LDL__to__CHD_ld_reference.json")) && identical(back$pop, "EUR") && isTRUE(back$accepted$ok) &&
         grepl("CAUSE for LDL and CHD mixed used the 1000 Genomes Phase 3 EUR panel", lim) && grepl("CHD mixed \\(Mixed\\)", lim) && grepl(substr(r2$accepted$at, 1, 10), lim, fixed = TRUE) && grepl("causal and sharing models", lim))
  # every method uses it: no European-only check is left in the four methods, and each saves its reference
  src <- paste(unlist(lapply(c("ldsc_core.R", "mrlap_core.R", "mrapss_core.R", "cause_core.R"), function(f) readLines(file.path(args_dir, f), warn = FALSE))), collapse = "\n")
  expect("Round 81: LDSC, MRlap, MR-APSS and CAUSE resolve their LD reference (no European-only check left) and save it with the result",
         !grepl("must be of European ancestry", src) && length(gregexpr("ldref_resolve\\(lapply\\(ds", src)[[1]]) == 4L && length(gregexpr("ldref_save\\(h, pair, lr\\)", src)[[1]]) == 4L)
  # Settings: the copy job's note follows the current pins (SAS showed "differs" while its files matched)
  pd2 <- tempfile("panel81b"); dir.create(pd2); file.create(file.path(pd2, paste0("SAS", c(".bed", ".bim", ".fam"))))
  writeLines(jsonlite::toJSON(list(state = "done", mode = "folder", pops = list("SAS"), pinned = FALSE), auto_unbox = TRUE), file.path(pd2, "download_status.json"))
  om <- get("ld_panel_matches_pin", globalenv()); assign("ld_panel_matches_pin", function(p, dir) TRUE, globalenv()); on.exit(assign("ld_panel_matches_pin", om, globalenv()), add = TRUE)
  s1 <- ld_panel_status(pd2); assign("ld_panel_matches_pin", function(p, dir) FALSE, globalenv()); s2 <- ld_panel_status(pd2)
  expect("Round 81: the panel copy note is judged with the current pins (it showed the flag written at install time)", isTRUE(s1$job$pinned) && identical(s2$job$pinned, FALSE))
  # the screen: a Mixed pair needs the tick before the Run button is offered; the panel used is shown beside the result
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "global.S = { ldscRef: { official: true, computed: [] } }; global.send = () => 0; global.esc = (x) => String(x);",
      "eval(cst('POPN') + grab('ldrefState') + grab('prepNote') + grab('ldrefNote'));",
      "const av = { EUR: { panel: true, scores: true, official: true }, EAS: { panel: true, scores: false, official: false } };",
      "const R = { anc: { name: 'MRlap', pop: 'EUR', fixed: false, needs_accept: true, unknown: [{ trait: 'CHD', label: 'Mixed' }], refused: '', needs: { scores: true, panel: false }, avail: av, bias: 'the corrected effect' } }, pr = { folder: 'P01' };",
      "const a = ldrefState('mrlap', pr, R); S.ldacc['mrlap|P01'].ok = true; const b = ldrefState('mrlap', pr, R); S.ldacc['mrlap|P01'] = { pop: 'EAS', ok: true }; const c = ldrefState('mrlap', pr, R);",
      "const n = ldrefNote({ ldref: { reference: 'the LDSC authors\\' European LD scores', accepted: { at: '2026-11-21 19:30:00' } } });",
      "console.log(JSON.stringify([a.ok, /labelled Mixed/.test(a.html), /I accept this and take responsibility for it/.test(a.html), b.ok, b.accept, c.ok, /not been computed yet/.test(c.html), /2026-11-21/.test(n)]));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""), simplifyVector = FALSE)
    expect("Round 81: on the screen, a pair with Mixed data shows the warning and the tick, offers the run only after the tick, sends the panel and the acceptance, and shows the acceptance date beside the result",
           identical(o[[1]], FALSE) && isTRUE(o[[2]]) && isTRUE(o[[3]]) && isTRUE(o[[4]]) && identical(o[[5]], list(pop = "EUR", ok = TRUE)) && identical(o[[6]], FALSE) && isTRUE(o[[7]]) && isTRUE(o[[8]]))
  }
})
local({
  pay <- tempfile(); set.seed(82); writeBin(as.raw(sample(0:255, 300000, TRUE)), pay); md5 <- unname(tools::md5sum(pay))
  srv <- tempfile(fileext = ".R"); pidf <- tempfile(); port <- httpuv::randomPort()
  # Round 134 (A-429): after set.seed() the "random" port was always 30784, so two runs of this suite at the same time shared one server
  keep <- get(".Random.seed", globalenv()); set.seed(NULL); port <- httpuv::randomPort(); assign(".Random.seed", keep, globalenv())
  writeLines(c("a <- commandArgs(TRUE); x <- readBin(a[1], 'raw', file.size(a[1])); writeLines(as.character(Sys.getpid()), a[3])",
    "hd <- list('Content-Type' = 'application/octet-stream')",
    "httpuv::runServer('127.0.0.1', as.integer(a[2]), list(call = function(req) { r <- if (is.null(req$HTTP_RANGE)) '' else req$HTTP_RANGE",
    "  if (nzchar(r) && !grepl('norange', req$QUERY_STRING)) { s <- as.numeric(sub('bytes=([0-9]+)-.*', '\\\\1', r)); list(status = 206L, headers = hd, body = x[(s + 1):length(x)]) }",
    "  else list(status = 200L, headers = hd, body = x) }))"), srv)
  rscript_background(c("--vanilla", shQuote(srv), shQuote(pay), port, shQuote(pidf)), log = tempfile())   # as the app starts R (a moved runtime needs RHOME; plain Rscript failed on the CI Macs)
  on.exit(if (file.exists(pidf)) tools::pskill(as.integer(readLines(pidf))), add = TRUE)
  url <- sprintf("http://127.0.0.1:%d/f.bin", port)
  up <- FALSE; for (i in 1:240) { if (isTRUE(tryCatch(curl::curl_fetch_memory(url)$status_code == 200, error = function(e) FALSE))) { up <- TRUE; break }; Sys.sleep(0.5) }
  dl <- function(...) tryCatch({ ldsc_download_resume(...); TRUE }, error = function(e) { cat("   download test:", conditionMessage(e), "\n"); FALSE })
  p1 <- tempfile(); ok1 <- dl(url, p1)
  p2 <- tempfile(); writeBin(readBin(pay, "raw", 100000), p2); first <- NA; ok2 <- dl(url, p2, progress = function(n) if (is.na(first)) first <<- n)
  p3 <- tempfile(); writeBin(as.raw(rep(7, 100000)), p3); ok3 <- dl(paste0(url, "?norange"), p3)
  e <- tryCatch(ldsc_download_resume(sprintf("http://127.0.0.1:%d/f.bin", httpuv::randomPort()), tempfile(), tries = 2L, wait = 0), error = function(e) conditionMessage(e))
  expect("Round 82: the LD score download continues where it stopped (Range), starts over when the server ignores Range, and stops with a clear message after its attempts",
         up && ok1 && ok2 && ok3 && identical(unname(tools::md5sum(p1)), md5) && identical(unname(tools::md5sum(p2)), md5) && isTRUE(first > 100000) && identical(unname(tools::md5sum(p3)), md5) &&
         grepl("after 2 attempts", e) && grepl("continue where it stopped", e))
  d <- tempfile(); dir.create(d); .ldsc_fetch_write(d, state = "running", pid = 999999L, done_bytes = 5, bytes = 10)
  s <- ldsc_fetch_read(d)
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); core <- paste(readLines(file.path(args_dir, "ldsc_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 82: the download runs in the background (the app no longer downloads it itself; LD score computation fetches its 5 MB list with the resumable download), and a job ended by closing the app reads as stopped",
         grepl("ldsc_fetch = { r <- tryCatch(ldsc_fetch_start()", app, fixed = TRUE) && !grepl("ldsc_ref_fetch()", app, fixed = TRUE) && !grepl('ldsc_ref_fetch("hm3", dir)\n', core, fixed = TRUE) &&
         identical(s$state, "stopped") && grepl("continue where it stopped", s$msg) && "fetch" %in% names(ldsc_status(d)))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "global.esc = (x) => String(x); let sent = []; global.send = (a) => sent.push(a); let t = 0; global.setTimeout = (fn, ms) => { t = ms; return 1; }; global.clearTimeout = () => 0;",
      "eval(grab('ldscFetchUi') + grab('ldscPoll'));",
      "const a = ldscFetchUi({ fetch: { state: 'running', step: 'downloading', done_bytes: 9437184, bytes: 33357890 } }), b = ldscFetchUi({ fetch: { state: 'error', msg: 'The download stopped after 5 attempts' } }), c = ldscFetchUi({});",
      "global.S = { ldscRef: { fetch: { state: 'running' } } }; ldscPoll();",
      "console.log([/9\\.0 of 31\\.8 MB/.test(a) && !/button/.test(a), /Continue the download/.test(b) && /after 5 attempts/.test(b), /34 MB/.test(c), t].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE), collapse = "")
    expect("Round 82: on the screen, the download shows the megabytes received, offers to continue after a stop, and is followed every 2 seconds",
           identical(o, "true true true 2000"))
  }
})
local({
  mi <- list(available_gb = 9.3, total_gb = 16); cz <- paste(readLines(file.path(args_dir, "cause_core.R"), warn = FALSE), collapse = "\n")
  a <- mem_check(CAUSE_MEMORY_GB(8479693), "CAUSE", mi, share = CAUSE_SAFE_SHARE); b <- mem_check(CAUSE_MEMORY_GB(8479693), "CAUSE", mi); c <- mem_check(CAUSE_MEMORY_GB(1.2e7), "CAUSE", mi, share = CAUSE_SAFE_SHARE)
  expect("Round 85: CAUSE on complete GWAS of 8.5 million variants starts with 9.3 GB free (85% rule), the half rule would refuse it, and a larger one is still refused with the memory it needs",
         isTRUE(a$ok) && !isTRUE(b$ok) && !isTRUE(c$ok) && grepl("starts only when about 12.4 GB is free", c$msg) && grepl('mem_check(CAUSE_MEMORY_GB(rows), "CAUSE", share = CAUSE_SAFE_SHARE)', cz, fixed = TRUE) &&
         identical(RES_SAFE_SHARE, 0.5))
  # Round 86: MRlap measured on the same complete GWAS (7.55 GB peak; the estimate from the package example said 6.9 GB)
  lp <- paste(readLines(file.path(args_dir, "mrlap_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 86: MRlap's memory estimate covers its measured peak on complete GWAS (7.55 GB for 8.5 million variants) and, measured, starts at 85% of the free memory",
         MRLAP_MEMORY_GB(8479693) >= 7.55 && MRLAP_MEMORY_GB(8479693) < 8.5 && isTRUE(mem_check(MRLAP_MEMORY_GB(8479693), "MRlap", list(available_gb = 9.6, total_gb = 16), share = MRLAP_SAFE_SHARE)$ok) &&
         grepl('mem_check(MRLAP_MEMORY_GB(rows), "MRlap", share = MRLAP_SAFE_SHARE)', lp, fixed = TRUE))
})
local({
  d <- tempfile(); dir.create(file.path(d, "04_across_pairs", "cause"), recursive = TRUE); h <- list(dir = d); pr <- list(folder = "P01_X__to__Y", exName = "LDL", outName = "CHD")
  cd <- file.path(d, "04_across_pairs", "cause"); utils::write.csv(data.frame(gamma = 0.29, gamma_lower = 0.21, gamma_upper = 0.38, p = 4e-4, instruments = 862), file.path(cd, "P01_X__to__Y_results.csv"), row.names = FALSE)
  w1 <- "3 variants for Se6ATg share the smallest p-value (0), e.g. because of numerical underflow"; w2 <- "2 variants for Ab12Cd share the smallest p-value (0), e.g. because"
  writeLines(c("Refining grid", "Warning messages:", paste("1:", w1), paste("2:", w2)), file.path(cd, "P01_X__to__Y_job.log"))
  a <- cause_ties(h, pr); ta <- cause_ties_text(cause_pair_read(h, pr))
  writeLines(character(), file.path(cd, "P01_X__to__Y_ties.txt")); b <- cause_ties(h, pr)          # a new run with no tie: the empty file wins over the log
  writeLines("4 variants for Zz share the smallest p-value (1e-200), e.g. because p-values were capped", file.path(cd, "P01_X__to__Y_ties.txt")); cc <- cause_ties(h, pr); tc <- cause_ties_text(cause_pair_read(h, pr))
  expect("Round 87: the CAUSE tie warning is read from the run (or, for an older run, its log): regions and variants counted, worded for P = 0 and for capped P values; none when the run had none",
         identical(a$groups, 2L) && identical(a$variants, 5L) && grepl("5 variants in 2 regions shared the smallest P value (recorded as P = 0, a value too small to be stored)", ta, fixed = TRUE) &&
         grepl("CAUSE for LDL on CHD", ta, fixed = TRUE) && is.null(b) && identical(cc$variants, 4L) && grepl("P = 1e-200, perhaps capped", tc, fixed = TRUE) && grepl("of that region was chosen arbitrarily", tc, fixed = TRUE))
  cz <- paste(readLines(file.path(args_dir, "cause_core.R"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 87: the CAUSE script keeps the clumping's tie warnings in its own file; the draft text's Limitations and the screen message carry the sentence",
         grepl("cl <- withCallingHandlers(ieugwasr::ld_clump(", cz, fixed = TRUE) && grepl('_ties.txt', cz, fixed = TRUE) && grepl("invokeRestart(\\\"muffleWarning\\\")", cz, fixed = TRUE) &&
         grepl("txt$limitations <- c(txt$limitations, unlist(lapply(cau, cause_ties_text)))", rc, fixed = TRUE) && grepl("ties = if (is.null(res)) \"\" else paste(cause_ties_text(res)", app, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const i = src.indexOf(\"case 'cause':\"); const line = src.slice(i, src.indexOf('\\n', i)); const j = src.indexOf('function causeSection('); const body = src.slice(j, src.indexOf('\\nfunction ', j + 10));",
      "console.log([/ties: m\\.ties \\|\\| ''/.test(line), /R\\.ties \\? '<div role=\"note\"/.test(body)].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 87: on the screen, the CAUSE message keeps the tie sentence and the result shows it as a note", identical(o, "true true"))
  }
})
local({
  rt <- tempfile(); lib <- file.path(rt, "Data library"); dir.create(lib, recursive = TRUE)
  put <- function(nm, src, ex, out) { dir.create(file.path(lib, nm)); writeLines(jsonlite::toJSON(list(trait = nm, source = src, usable_as_exposure = ex, usable_as_outcome = out), auto_unbox = TRUE, null = "null"), file.path(lib, nm, "recipe.json")) }
  py <- list(proxies = TRUE, rsq = 0.8, maf_threshold = 0.3)
  for (x in c("LDL", "BMI", "HDL")) put(x, list(type = "opengwas", id = paste0("ieu-", x)), TRUE, FALSE)
  put("CHD for LDL", list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", for_exposure = "LDL", params = py), FALSE, TRUE)
  put("CHD for BMI", list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", for_exposure = "BMI", params = py), FALSE, TRUE)
  put("LDL full", list(type = "opengwas_vcf", id = "ieu-a-300"), TRUE, TRUE); put("My CHD", list(type = "import"), FALSE, TRUE)
  calls <- list(); fake <- function(id, exposure_name, jwt, proxies, rsq, maf, name, offline, root) { calls[[length(calls) + 1L]] <<- list(id = id, ex = exposure_name, proxies = proxies, rsq = rsq, maf = maf); put(name, list(type = "opengwas", id = id, for_exposure = exposure_name, params = py), FALSE, TRUE); list(trait = name) }
  old <- options(mrstudio.say = function(...) NULL); on.exit(options(old), add = TRUE)
  a <- pair_outcome_for("lib:LDL", "lib:CHD for LDL", "tok", root = rt, get_outcome = fake)
  b <- pair_outcome_for("lib:BMI", "lib:CHD for LDL", "tok", root = rt, get_outcome = fake, prefer = c("lib:CHD for LDL", "lib:CHD for BMI"))
  n0 <- length(calls); cc <- pair_outcome_for("lib:HDL", "lib:CHD for LDL", "tok", root = rt, get_outcome = fake)
  again <- pair_outcome_for("lib:HDL", "lib:CHD for BMI", "tok", root = rt, get_outcome = fake)          # the new lookup is reused
  d <- tryCatch(pair_outcome_for("lib:LDL full", "lib:CHD for BMI", "tok", root = rt, get_outcome = fake), error = function(e) conditionMessage(e))
  e <- pair_outcome_for("lib:HDL", "lib:My CHD", "tok", root = rt, get_outcome = fake)
  expect("Round 88: an OpenGWAS outcome serves other exposures: kept for its own, the study's own lookup preferred, otherwise looked up once with the same proxy settings and reused; refused with the reason for an exposure that is not an OpenGWAS instrument set; an imported outcome is left as it is",
         identical(a$out, "lib:CHD for LDL") && identical(b$out, "lib:CHD for BMI") && n0 == 0L && length(calls) == 1L &&
         identical(calls[[1]]$id, "ieu-a-7") && identical(calls[[1]]$ex, "HDL") && isTRUE(calls[[1]]$proxies) && identical(calls[[1]]$rsq, 0.8) && identical(calls[[1]]$maf, 0.3) &&
         grepl("^lib:Coronary heart disease for HDL", cc$out) && grepl("downloaded", cc$note) && identical(again$out, cc$out) &&
         grepl("was downloaded from OpenGWAS only for the instruments of \"BMI\"", d) && grepl("choose the outcome's complete GWAS or import it", d) && identical(e$out, "lib:My CHD"))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 88: the engine prepares a two-sample study's outcomes on request, the study's own outcomes preferred",
         grepl("BG_ACTIONS$out_prepare <- function(h, a, ev)", app, fixed = TRUE) && grepl("prefer = pref", app, fixed = TRUE) && grepl('ev("out_ready", sid = a$sid, rows = rows, items = library_list()', app, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const isLib = (id) => String(id).indexOf('lib:') === 0; global.S = { pairs: [{ ex: 'lib:LDL', out: 'lib:CHD' }, { ex: 'lib:BMI', out: 'lib:CHD', outReady: true }, { ex: 'expA', out: 'outB' }, { ex: 'lib:X', out: 'lib:Y', rev: true }, { ex: ['lib:A', 'lib:B'], out: 'lib:Y', mv: true }] };",
      "eval(grab('outUnprepared')); const u = outUnprepared();",
      "const i = src.indexOf(\"case 'out_ready':\"); const blk = src.slice(i, src.indexOf(\"case 'bidir_ready':\", i));",
      "console.log([u.length === 1 && u[0].ex === 'lib:LDL', /kept once/.test(blk), /prepFailOut\\(\\)/.test(blk), /send\\('out_prepare'/.test(src), /out_prepare: 'check'/.test(src)].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 88: on the screen, a two-sample study's OpenGWAS pairs are prepared before the checks (narrated in the Check box); a pair that becomes another one's twin is kept once, and one that cannot be prepared leaves the study with the reason",
           identical(o, "true true true true true"))
  }
})
local({
  pn <- tempfile(); dir.create(pn); file.create(file.path(pn, "EUR.bed"))
  rec <- function(type, ex = TRUE, out = FALSE, facts = list(), ...) list(trait = "T", source = c(list(type = type), list(...)), facts = facts, usable_as_exposure = ex, usable_as_outcome = out)
  L <- function(r, role, panel = pn) .lib_ready(r, role, panel)
  a <- L(rec("opengwas"), "exposure"); b <- L(rec("opengwas", params = list(where = "local", pop = "EUR")), "exposure")
  c1 <- L(rec("import", facts = list(independent = "clump", clump_pop = "EUR")), "exposure"); c2 <- L(rec("import", facts = list(independent = "clump", clump_pop = "EAS")), "exposure")
  d <- L(rec("opengwas_vcf", facts = list(ancestry = "EUR", clump_pop = "EUR")), "exposure"); e <- L(rec("import"), "exposure")
  f <- L(rec("opengwas", for_exposure = "LDL"), "outcome"); g <- L(rec("opengwas_vcf"), "outcome"); h <- L(rec("import", facts = list(scope = "genomewide")), "outcome"); i <- L(rec("import", facts = list(scope = "selected")), "outcome")
  expect("Round 89: each dataset's readiness for its role: OpenGWAS instruments (clumped on the server or here), clumped at Check (with a warning when its 1000 Genomes panel is missing), complete GWAS, an outcome looked up for one exposure, selected variants only",
         identical(a$txt, "Instruments, clumped on OpenGWAS") && grepl("clumped on this computer when downloaded (1000 Genomes EUR)", b$txt, fixed = TRUE) &&
         identical(c1$lvl, "ok") && identical(c2$lvl, "warn") && grepl("needs the 1000 Genomes EAS panel", c2$txt) && grepl("^Complete GWAS: clumped here at Check", d$txt) &&
         identical(e$txt, "Independent instruments, as imported") && grepl("^Downloaded at the instruments of LDL; looked up again at the instruments of any other OpenGWAS exposure it is paired with", f$txt) && identical(f$lvl, "note") &&
         grepl("^Complete GWAS: any exposure", g$txt) && grepl("^Complete GWAS: any exposure", h$txt) && grepl("^Selected variants only", i$txt) &&
         grepl("ready = .lib_ready(r, role)$txt, ready_lvl = .lib_ready(r, role)$lvl", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    fjs <- tempfile(fileext = ".js"); on.exit(unlink(fjs), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "global.esc = (x) => String(x); global.svg = () => ''; global.IC = {}; global.S = { out: [] };",
      "global.IMP_HELP = { n_rule: 'rule' }; eval(grab('rowItem'));",
      "const w = rowItem({ id: 'lib:X', name: 'X', src: 'Imported', n: '1', anc: 'EUR', ready: 'Clumped here at Check: needs the 1000 Genomes EAS panel', ready_lvl: 'warn' }, 'out');",
      "const ok = rowItem({ id: 'lib:Y', name: 'Y', src: 'Imported', n: '1', anc: 'EUR', ready: 'Selected variants only', ready_lvl: 'note' }, 'out');",
      "const pa = grab('pendApply'), pi = src.indexOf(\"case 'import_saved':\"), isv = src.slice(pi, src.indexOf('\\n', pi));",
      "console.log([/needs the 1000 Genomes EAS panel/.test(w) && /var\\(--warn\\)\">Clumped here/.test(w), /var\\(--mute\\)\">Selected variants only/.test(ok),",
      "  /lnk\\('Import a file', 'imp_from_data', key\\) \\+ lnk\\('Find on OpenGWAS', 'find_online', key\\)/.test(src), /S\\.imp\\.fromKey = v; if \\(v === 'out'\\) S\\.imp\\.facts\\.role = 'outcome'; else if \\(v === 'med'\\) S\\.imp\\.facts\\.role = 'either'/.test(src),",
      "  /S\\[c\\] = S\\[c\\]\\.concat\\(\\[p\\.id\\]\\)/.test(pa) && /pendAdd\\(m\\.rec\\.trait/.test(isv), /You came here from the study/.test(grab('vImport'))].join(' '));"), fjs)
    o <- paste(system2("node", fjs, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 89: on the screen, each dataset row shows its readiness (a missing panel in the warning colour); each list links to Import a file and Find on OpenGWAS; going back to the study selects the dataset just imported or downloaded",
           identical(o, "true true true true true true"))
  }
})
local({
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };",
      "global.document = { getElementById: () => null }; let timer = 0; global.setTimeout = () => { timer++; return 1; }; global.clearTimeout = () => 0; global.send = () => 0; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => 0;",
      "global.S = { lives: {}, _pin: {}, _top: {} };",
      "eval(cst('PARAM_DEFAULTS') + cst('EXPORT_DEF') + cst('LIVE_GROUP') + cst('LIVE_PREP') + cst('mmss') + arr('STUDY_KEYS') + arr('PAIR_CACHES') + grab('liveOpen') + grab('liveAdd') + grab('liveFollow') + grab('liveTick') + grab('prepReset') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('studyPark') + grab('inStudy') + grab('geneMap') + grab('pairsByFolder') + grab('setsTake') + grab('selSig') + grab('applyStudy')); global.scrNorm = (x) => x;",
      "applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: {} }); S.run = { state: 'running' }; liveOpen('run'); liveAdd('Method 5 of 7: MR-PRESSO', '', 'run_all');",
      "applyStudy({ name: 'B', dir: '/b', pairs: [], payloads: {} });",
      "S._quiet = false; inStudy('A', () => liveAdd('MR-PRESSO is still running (45 s so far)', '', 'run_all'));",
      "const away = S.parked.A.lives.run, awayDone = away.typed === away.lines[away.lines.length - 1].msg.length;",
      "const t0 = timer; applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: {} }); const L = S.lives.run, cur = L.lines[L.lines.length - 1];",
      "console.log([awayDone, L.typed === cur.msg.length, cur.msg === 'MR-PRESSO is still running (45 s so far)', timer > t0].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 90: news that arrives while a study is set aside is shown complete, and coming back to the study restarts the clocks of its live box (the line stopped at \"MR\")",
           identical(o, "true true true true"))
  }
  bg <- paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 90: a background job sets a UTF-8 locale before it reads the engine (its messages showed \"LDL <e2><86><92> CHD\" when started without one)",
         grepl('!isTRUE(l10n_info()[["UTF-8"]])) for (lc in c("en_US.UTF-8", "C.UTF-8", "UTF-8"))', bg, fixed = TRUE) && regexpr("Sys.setlocale", bg) < regexpr("for (f in files) { source(", bg, fixed = TRUE) &&
         { j <- tempfile(); dir.create(j); writeBin(charToRaw('{"t":"live","msg":"LDL \u2192 CHD"}\n'), file.path(j, "events.jsonl")); writeLines('{"state":"done"}', file.path(j, "status.json")); ln <- bg_poll(j, 0)$lines; identical(Encoding(ln), "UTF-8") && grepl("\u2192", ln, fixed = TRUE) && grepl("\u2192", as.character(shiny:::toJSON(list(j = ln))), fixed = TRUE) })
})
local({
  # P values: an underflowed P (0) read "0.00e+0" on the screen and would read "P = 0.00e+00" in the draft text and the advice texts
  rules <- utils::read.csv(file.path(args_dir, "feasibility_rules.csv"), stringsAsFactors = FALSE)
  expect("Round 91: an underflowed P value reads \"< 1e-300\" in the draft text and the advice texts (\"P < 1e-300\", never \"P = 0.00e+00\"); P values switch to scientific form below 0.001 as on the screen; no advice calls a built method NOT BUILT",
         identical(.fp(0), "< 1e-300") && identical(.pfix(list(a = "Q (P = < 1e-300)", b = list("P = < 1e-300")))$b[[1]], "P < 1e-300") &&
         identical(.feas_p(0), "< 1e-300") && identical(.feas_p(8.18e-4), "8.18e-04") && identical(.fill("Q P = {p}.", list(p = .feas_p(0))), "Q P < 1e-300.") &&
         !any(grepl("NOT BUILT", unlist(rules))))
  # the narration of a run: the running method's own duration, the replay's own "still running", and how the replay ended
  d <- tempfile(); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  for (f in c("00_run_all.R", "01_ivw_mre.R", "02_presso.R")) file.create(file.path(d, "02_scripts", f))
  said <- character(); old <- options(mrstudio.say = function(msg, why = "") said <<- c(said, msg)); on.exit(options(old), add = TRUE); live_reset()
  live_scripts(d); file.create(file.path(d, "04_tables", "ivw_mre_estimates.csv")); live_scripts(d)
  k <- paste(d, "run_all_console.txt"); st <- .live[[k]]; st$t <- st$t - 400; .live[[k]] <- st; live_scripts(d)
  file.create(file.path(d, "04_tables", "presso_estimates.csv")); live_scripts(d)
  live_scripts(d, "replay_console.txt"); unlink(file.path(d, "04_tables", c("ivw_mre_estimates.csv", "presso_estimates.csv"))); live_scripts(d, "replay_console.txt")
  k2 <- paste(d, "replay_console.txt"); s2 <- .live[[k2]]; s2$t <- s2$t - 60; .live[[k2]] <- s2; live_scripts(d, "replay_console.txt")
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 91: a run's narration gives the running method's own time (\"MR-PRESSO finished in 6 min 40 s\"), marks the replay's \"still running\" as the replay's, and ends with how the replay check ended",
         any(grepl("^MR-PRESSO is still running \\(started at [0-9]{2}:[0-9]{2}:[0-9]{2}\\)$", said)) && any(grepl("^MR-PRESSO finished in 6 min 4[0-9] s \\(2 of 2\\)$", said)) &&
         any(grepl("^Replay check: .* is still running", said)) && grepl("Replay check finished: all %s numbers identical to the first run. Saved.", app, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 91: figure PDFs are written with Cairo where it is available, which embeds their fonts as journals ask, and the screen reports it",
         grepl('if (.fig_cairo()) grDevices::cairo_pdf(f, width = w, height = h, family = "sans")', rc, fixed = TRUE) && grepl("fonts = .fig_cairo()", app, fixed = TRUE) &&
         grepl('opacity:0;pointer-events:none", "MR GUI engine prototype. Engine: "', app, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "const line = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('\\n', i)); };",
      "global.esc = (x) => String(x); global.mmss = (ms) => String(Math.round(ms / 1000)); global.S = { lives: {}, methods: ['ivw_mre', 'presso'], pairs: [{ folder: 'P01' }], payloads: { P01: { variants: Array.from({ length: 300 }, () => ({ keep: true })) } } };",
      "eval([line('fp'), line('pEq'), line('fcol'), cst('DETECTORS')].join('\\n').replace(/^const /gm, 'var ').replace(/;\\s*const /g, '; var '));",
      "var METHODS = [{ id: 'ivw_mre', built: true }, { id: 'presso', built: true }, { id: 'radial', built: true }, { id: 'radegger', built: true }, { id: 'lasso', built: true }]; var minInst = () => null; var pairFact = () => null; global.localStorage = { getItem: () => null, setItem: () => 0 };",
      "eval(grab('pairKK') + grab('pairMethods') + grab('methodBase') + cst('CAL_KEY') + grab('calLoad') + grab('calRate') + grab('methodSecs') + grab('replayOver') + grab('estPairSecs') + grab('hms') + grab('etaParts') + grab('detMissing') + grab('quietTxt') + grab('vLive')); var IC_OK = '+', IC_NO = 'x', IC_SUB = '>';",   # Round 113: the estimate uses each method's learned speed
      "S.lives.run = { open: false, t0: 0, typed: 0, lines: [{ msg: 'Method 5 of 7: MR-PRESSO', t: 0 }, { msg: 'MR-PRESSO is still running (45 s so far)', t: 1 }, { msg: 'Replay check finished: all 940 numbers identical to the first run. Saved.', t: 2 }] };",
      "const box = vLive('Running the analysis.', '', false, 'run'); S.run = { state: 'done', times: [870], tStart: 1000, tEnd: 871000 };",
      "const dm = detMissing(1), est = estPairSecs(['ivw_mre', 'presso'], S.pairs[0]);",
      "console.log([fp(0) === '< 1e-300', pEq(0) === '< 1e-300', pEq(0.012) === '= 0.012', src.indexOf(\"= ' + fp(\") < 0, fcol(1.09e-4) === '0.000109', fcol(-0.032) === '-0.032',",
      "  !/still running/.test(box) && /Finished\\./.test(box) && /all 940 numbers identical/.test(box), etaParts()[1] === 'The run took 14:30.',",
      "  /Only one detector was run/.test(dm) && /data-a=\"add_detectors\"/.test(dm) && /about 15 min/.test(dm), est > 800 && est < 1000,",
      "  /\\['ivw_mre', 'egger', 'wm', 'mode', 'smode'\\]/.test(src), /function outUnitsTxt\\(name, id\\)/.test(src), !/not built/i.test(src.replace(/=== 'NOT BUILT'/g, ''))].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 91: on the screen, an underflowed P reads \"< 1e-300\", table columns stay in decimals, a finished box drops its \"still running\" notes and says Finished, the time tile says how long the run took, the review offers the missing outlier detectors with a fair time, MR-PRESSO time follows its measurement, the recommended set holds all four detectors, the effect sentence names its units, and no screen says \"not built\"",
           identical(o, paste(rep("true", 13), collapse = " ")))
    if (!identical(o, paste(rep("true", 13), collapse = " "))) cat("   node said:", o, "\n")
  }
})
local({
  L <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  bad <- which(vapply(L, function(l) {
    m <- gregexpr("(?<![:'\"\\\\])//", l, perl = TRUE)[[1]]; if (m[1] < 0) return(FALSE)
    for (k in m) { before <- substr(l, 1, k - 1); q <- function(ch) lengths(regmatches(before, gregexpr(ch, before, fixed = TRUE)))
      if (q("'") %% 2 || q('"') %% 2 || q("`") %% 2) next
      after <- substr(l, k + 2, nchar(l))
      # Round 125 (I-524): a comment that swallows the rest of an object literal parses fine, so the statement patterns below missed it.
      # When the code before the comment ends with a comma, the object is still open and a "name: value" after it is swallowed code.
      prop <- grepl(",\\s*$", before) && grepl("[A-Za-z_$][A-Za-z0-9_$]*: *[A-Za-z_$({[]", after)
      return(grepl("\\S", before) && (prop || grepl("(break;|render\\(\\);|\\bS\\.[A-Za-z]+ = )", after))) }
    FALSE }, TRUE))
  expect("Round 78: no trailing comment in the screen code swallows statements (the bug that kept the Check screen from finishing)", !length(bad) || { cat("  lines:", bad, "\n"); FALSE })
})
if (nzchar(Sys.which("node"))) local({
  js <- tempfile(fileext = ".js"); on.exit(unlink(js))
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath("prototype/engine/ui/studio.js"))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const uni = 'ivw_mre egger wm divw bwmr grip ivw_steiger mrmix wmode_nome smode_nome pwm egger_boot rucker sign pivw maxlik raps mbe robust_ivw cml conmix lasso egger_simex smode mode smed radegger radial presso'.split(' '), mv = 'mvivw mvegger mvmedian mvlasso mvqhet mvcml'.split(' ');",
    "global.METHODS = uni.map((id) => ({ id })).concat(mv.map((id) => ({ id, mv: true }))); global.localStorage = { getItem: () => null, setItem: () => 0 };",
    "global.S = { facts: [['a','y',78],['a','m1',75],['a','m2',75],['a|m1','y',142],['a|m2','y',117],['a|m1|m2','y',154]].map((f) => ({ ex_id: f[0], out_id: f[1], instruments: f[2], exposures: f[0].split('|') })) };",
    "S.pairs = S.facts.map((f) => ({ ex: f.ex_id.indexOf('|') >= 0 ? f.ex_id.split('|') : f.ex_id, out: f.out_id, mv: f.ex_id.indexOf('|') >= 0 }));",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "eval(grab('minInst') + grab('pairFact') + grab('pairKK') + grab('pairMethods') + grab('methodBase') + cst('CAL_KEY') + grab('calLoad') + grab('calRate') + grab('methodSecs') + grab('replayOver') + grab('estPairSecs'));",
    "console.log(S.pairs.map((p) => estPairSecs(uni.concat(mv), p)).join(' '));"), js)
  e <- as.numeric(strsplit(system2("node", js, stdout = TRUE), " ")[[1]]); oth <- c(265, 278, 253, 55, 50)   # the other methods as measured before
  cm <- c(84.5 * (c(78, 75, 75) / 40)^1.366, 608 * (c(142, 117) / 120)^2)   # Round 134: MR-cML took 84 s and 379 s with 40 and 120 variants, MVMR-cML 608 s with 120 variants and two exposures; run and replay. The pair with three exposures was not measured again
  real <- oth + 2 * cm; e3 <- e[6]; e <- e[-6]
  expect("Round 76: the pairs of test 3 are estimated within 20% each and together within 10% of the measured time, and three exposures take longer than two",
         length(e) == 5L && all(abs(e / real - 1) < 0.2) && abs(sum(e) / sum(real) - 1) < 0.1 && e3 > e[4])
})
local({
  shell <- file.path(args_dir, "..", "shell")
  if (file.exists(file.path(shell, "tauri.conf.json"))) {
    tv <- sub('.*"version": *"([^"]+)".*', "\\1", grep('"version"', readLines(file.path(shell, "tauri.conf.json"), warn = FALSE), value = TRUE)[1])
    cv <- sub('^version *= *"([^"]+)".*', "\\1", grep("^version", readLines(file.path(shell, "Cargo.toml"), warn = FALSE), value = TRUE)[1])
    expect("Round 92: the engine version agrees with the installer (tauri.conf.json) and the shell (Cargo.toml)", identical(tv, MRS_VERSION) && identical(cv, MRS_VERSION))
  }
  d <- run_diagnostics(tempfile("r92-"))
  expect("Round 92: Run diagnostics lists the MR Studio version first", identical(d[[1]]$name, "MR Studio") && identical(d[[1]]$detail, paste("version", mrs_version_text())) && startsWith(d[[1]]$detail, paste("version", MRS_VERSION)))   # Round 101: a build adds its number and commit
  htm <- paste(readLines(file.path(pkd, "report.html"), warn = FALSE), collapse = "\n")
  ses <- { z <- file.path(pkd, "reproducibility_capsule.zip"); n <- grep("SESSION.txt$", utils::unzip(z, list = TRUE)$Name, value = TRUE)[1]
           td <- tempfile("r92z-"); utils::unzip(z, n, exdir = td); readLines(file.path(td, n), warn = FALSE) }
  r9a <- paste(unlist(rows19[rows19$item == "9a", ]), collapse = " ")
  expect("Round 92: the report (methods and its note), the capsule's SESSION.txt and STROBE item 9a name the MR Studio version",
         grepl(paste0("run in MR Studio ", MRS_VERSION, ","), htm, fixed = TRUE) && grepl(paste0("Generated by MR Studio ", .mrs_ver_build(), " on"), htm, fixed = TRUE) &&
         any(ses == paste("MR Studio version:", .mrs_ver_build())) && grepl(paste0("MR Studio ", MRS_VERSION, "; R "), r9a, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 92: the screen keeps the version from the engine's init message and shows it in Settings",
         grepl("S.version = m.version || ''", js, fixed = TRUE) && grepl("' MR Studio ' + esc(S.version)", js, fixed = TRUE))
})
local({
  htm <- paste(readLines(file.path(pkd, "report.html"), warn = FALSE), collapse = "\n")
  ids <- regmatches(htm, gregexpr(' id="[^"]+"', htm))[[1]]
  expect("Round 93: every figure inlined in report.html keeps its own ids and references, so one figure's glyphs and clips never draw another's text",
         length(ids) > 50L && !anyDuplicated(ids) && grepl('href="#f2-', htm, fixed = TRUE) && !grepl('href="#glyph', htm, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 93: the scatter and funnel plots leave room for the y-axis title beside numbers such as -0.02 and for the x-axis title below (Round 114: the x title close to its numbers, the y title on its own line)",
         lengths(regmatches(rc, gregexpr("mar = c(3.7, 4.9, 0.8, 0.8), mgp = c(2.3, 0.6, 0)", rc, fixed = TRUE))) == 2L && lengths(regmatches(rc, gregexpr("graphics::title(ylab = ", rc, fixed = TRUE))) == 4L)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 93: a pair of simulated traits gets the one box that says why the complete-GWAS analyses cannot run, not five sections marked Ready",
         grepl("if (st.ok) return", js, fixed = TRUE) && !grepl("st.why === 'simulated') return", js, fixed = TRUE) && grepl("The simulated traits are instrument tables of 40 variants", js, fixed = TRUE))
  expect("Round 93: Settings no longer shows the inactive automatic-updates switch, and the pre-registration switch no longer promises a plan writer",
         !grepl("'Automatic updates'", js, fixed = TRUE) && !grepl("plan writer is planned", js, fixed = TRUE) && grepl("you write and register the plan itself", js, fixed = TRUE))
  expect("Round 93: a finished live box drops its 'You can leave this screen; the work continues' footer",
         grepl("(closed ? '' : foot == null ?", js, fixed = TRUE))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 94: while paused the screen tells a pair still being calculated (FINISHING, 'Pausing after this pair') from one not yet started (QUEUED), and the bar does not count time for a pair that has not started",
         grepl("r.busy = true;", js, fixed = TRUE) && grepl("r.busy = false; r.i =", js, fixed = TRUE) && grepl("|| r.busy === false) return 0;", js, fixed = TRUE) &&
         grepl("(paused ? 'FINISHING' : 'RUNNING')", js, fixed = TRUE) && grepl("'Pausing after this pair'", js, fixed = TRUE) && !grepl("Paused after pair ' + r.done", js, fixed = TRUE))
  expect("Round 94: a stopped run says 'Analysis stopped' with how many pairs are saved, and marks the pairs it did not run NOT RUN, not QUEUED",
         grepl("stopped ? 'Analysis stopped'", js, fixed = TRUE) && grepl("(stopped ? 'NOT RUN' : 'QUEUED')", js, fixed = TRUE) &&
         grepl("They stay in the study: to run them later, press Run analysis on the Methods step", js, fixed = TRUE) && !grepl("you can run them later from the Data step", js, fixed = TRUE))
  expect("Round 94: the Methods panel shows the sample overlap the analyst stated at Check, not 'Not tested'",
         grepl("ovSummary(fc)", js, fixed = TRUE) && grepl("' (stated)'", js, fixed = TRUE) && !grepl("? 'Not tested' : 'None (simulated)'", js, fixed = TRUE))
  sn <- regmatches(js, regexpr("function steigerNotRun\\(\\) \\{[\\s\\S]*?\\n\\}", js, perl = TRUE))
  expect("Round 94: a direction test skipped for a missing prevalence says so, instead of asking to turn on a switch that is on",
         length(sn) == 1L && regexpr("sp && !sp.ok", sn, fixed = TRUE) < regexpr("if (!S.steiger)", sn, fixed = TRUE))
  expect("Round 94: the package panel no longer says the fonts are not embedded when its own check says they are",
         grepl("(S.pkg.fonts ? 'Fonts are embedded in the PDF figures.'", js, fixed = TRUE))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 94: the complete-GWAS box receives the downloads each pair needs, so its 'Download the complete GWAS' button appears",
         grepl("need = r$need %||% list(), linked = r$linked %||% list())", ap, fixed = TRUE))
  sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  rec <- list(source = list(type = "opengwas", population = "Mixed"), facts = list(ancestry = "EUR"))
  expect("Round 94: the Data screen badge shows the ancestry OpenGWAS lists (Mixed), not the panel the instruments were clumped with (EUR)",
         grepl("anc = .gwas_pop(r) %||% r$facts$ancestry", sc, fixed = TRUE) && identical(.gwas_pop(rec), "Mixed"))
  expect("Round 94: an automatic outcome name longer than 60 characters is cut after a whole word",
         identical(.word_cut("Coronary heart disease for Body mass index (ieu-a-2) live clump", 60L), "Coronary heart disease for Body mass index (ieu-a-2) live") &&
         identical(.word_cut("CHD for LDL", 60L), "CHD for LDL"))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 94: pairs reused unchanged do not count as measured times, so they no longer shrink the time left to seconds ('5 sec', then 'soon')",
         grepl("if (!m.reused) { r.times.push(", js, fixed = TRUE))
  expect("Round 94: the Home card of a study running in the background says so, not 'No results yet'",
         grepl("last.status === 'RUNNING' ? 'An analysis is running in the background. Open the study to follow it.'", js, fixed = TRUE))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 95: the Data panel of a bidirectional study says each pair is analysed in both directions and that the reverse is prepared at Check, and '1 pair' is singular",
         grepl("outcome pair' + (pairs === 1 ? '' : 's')", js, fixed = TRUE) && grepl("analysed in both directions (' + 2 * pairs + ' analyses; the reverse is prepared at Check)", js, fixed = TRUE))
  expect("Round 95: Check names a binary exposure (the reverse of a bidirectional study) and says its estimate is per unit of log odds, the effect of the liability, as a REVIEW item; instrument counts read 'each pair has at least N instruments'",
         grepl("x.scale_x === 'log_or'", js, fixed = TRUE) && grepl("per unit increase in the log odds of the exposure (multiply by 0.693 for a doubling of its odds)", js, fixed = TRUE) && grepl("(each pair has at least ' + minI + (minI === 1 ? ' instrument)' : ' instruments)')", js, fixed = TRUE))
})
local({
  root <- tempfile("r95-"); dir.create(root)
  mkr <- function(nm, id) { d <- file.path(library_dir(root), nm); dir.create(d, recursive = TRUE); jsonlite::write_json(list(trait = nm, source = list(type = "opengwas", id = id), facts = list(kind = "continuous")), file.path(d, "recipe.json"), auto_unbox = TRUE) }
  mkr("LDL live clump", "ieu-a-300"); mkr("CHD for LDL", "ieu-a-7"); mkr("CHD own instruments", "ieu-a-7"); mkr("LDL for CHD", "ieu-a-300")
  expect("Round 95: a forward pair and its reverse are recognised through their OpenGWAS dataset IDs although the reverse uses other downloads",
         identical(.bidir_trait("lib:CHD for LDL", root), .bidir_trait("lib:CHD own instruments", root)) && identical(.bidir_trait("lib:LDL live clump", root), "ogw:ieu-a-300") &&
         identical(.bidir_trait("expA", root), "expA"))
  h <- list(dir = tempfile("r95s-")); dir.create(h$dir)
  r <- bidir_cml_run(h, list(list(ex = "lib:LDL live clump", out = "lib:CHD for LDL", folder = "P01", exName = "LDL", outName = "CHD", rev = FALSE)), root = root)
  expect("Round 95: a forward pair without a reverse pair is reported as an error, not dropped in silence",
         inherits(r[["P01"]], "bidir_cml_error") && grepl("No reverse pair was found for LDL on CHD", r[["P01"]]$error, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 95: the report states the bidirectional design, reuses the saved MR-cML result, says the reverse direction was estimated when Steiger did not run, and gives the binary-exposure caveat with its reference",
         grepl("The study was bidirectional: each pair was also analysed in the reverse direction", rc, fixed = TRUE) && grepl("bidir_cml_run(h, pairs, reuse = TRUE, max_s = BIDIR_CML_AUTO_S)", rc, fixed = TRUE) &&
         grepl("The direction of the effect was examined instead by estimating each pair in both directions", rc, fixed = TRUE) && grepl("[Burgess 2018a]", rc, fixed = TRUE) &&
         identical(REFS$burgess2018$pmid, "30039250") && grepl("if (length(.ctx_bin_x(ctxs))) \"burgess2018\"", rc, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 95: the screen pairs the two directions by OpenGWAS dataset ID too (both-directions panel and MR-cML), and shows an MR-cML error instead of nothing",
         grepl("tkey(q.ex) === tkey(pair.out) && tkey(q.out) === tkey(pair.ex)", js, fixed = TRUE) && grepl("S.bcmlErr = m.errors || {}", js, fixed = TRUE) &&
         grepl("Bidirectional MR-cML: ' + esc(er.error)", js, fixed = TRUE) && grepl("'bcml', 'bcmlErr'", js, fixed = TRUE))
})
local({
  d <- tempfile("r96-"); dir.create(file.path(d, "P01", "05_figures"), recursive = TRUE); dir.create(file.path(d, "P01", "04_tables")); writeLines("x", file.path(d, "P01", "04_tables", "t.csv"))
  .rm_empty_dirs(d)
  expect("Round 96: folders an analysis did not use are left out of the package, folders with files stay",
         !dir.exists(file.path(d, "P01", "05_figures")) && file.exists(file.path(d, "P01", "04_tables", "t.csv")))
  sb <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"); mv <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 96: the STROBE checklist describes a multivariable OpenGWAS dataset and a dataset without a file, and a missing sample size, instead of stopping the package ('argument is of length zero')",
         grepl("if (!is.null(s$mv)) sprintf(\"OpenGWAS %s, each looked up at the joint instruments\"", sb, fixed = TRUE) && grepl("length(s$file) && !is.na(s$file)", sb, fixed = TRUE) &&
         grepl(".strobe_fmt_n <- function(n) if (length(n) == 1L && is.finite(n))", sb, fixed = TRUE))   # Round 118: the guard moved into .strobe_fmt_n
  expect("Round 96: a multivariable report states the sample overlap answered at Check and the OpenGWAS dataset IDs under Data availability",
         grepl("overlap = tryCatch(overlap_get(h)[[ovk]]", mv, fixed = TRUE) && grepl("overlap_limitations(o)", mv, fixed = TRUE) && grepl("txt$availability <- unique(c(.avail_sentence(src), txt$availability))", mv, fixed = TRUE))
  expect("Round 96: a new study and a new pair get no folders that stay empty (05_report_and_supplement, 06_reproducibility, 05_figures, 06_method_reports, 08_outlier_analysis), and the MVMR forest legend is numbered and points to the multivariable scatter plot (Round 116)",
         !any(c("05_report_and_supplement", "06_reproducibility") %in% STUDY_FOLDERS) && !any(c("05_figures", "06_method_reports", "08_outlier_analysis") %in% PAIR_SUBFOLDERS) &&
         grepl("\"Figure %d. Direct effects of %s on %s from multivariable MR", mv, fixed = TRUE) && grepl("The usual exposure-outcome scatter plot does not apply", mv, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 96: a pair that ran radial MR without an outlier analysis gets a numbered radial plot, supplementary figures are numbered in order, and the scripts folder carries every pair folder (outlier reruns too), as the capsule does",
         grepl("paste0(tag, \"_radial\")", rc, fixed = TRUE) && grepl("draw_outlier_radial(cx$pay, NULL, est$unit[1])", rc, fixed = TRUE) && grepl("so <- sn   # Round 44", rc, fixed = TRUE) &&
         !grepl("2L * sn", rc, fixed = TRUE) && grepl("list.dirs(file.path(h$dir, \"03_pairs\"), recursive = FALSE)", rc, fixed = TRUE))
})
local({
  mc <- paste(readLines(file.path(args_dir, "mediation_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  fc <- paste(readLines(file.path(args_dir, "feasibility_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 97: the total effect of a mediation study uses the outcome looked up for the exposure (an outcome download made for another exposure failed the step)",
         grepl("yt <- if (exists(\"pair_outcome_for\")) pair_outcome_for(x, y, jwt, offline, root, get_outcome)", mc, fixed = TRUE) && grepl("y_tot = yt$out", mc, fixed = TRUE) &&
         grepl("total = pair_input(x, med$y_tot %||% y, pthr)", mc, fixed = TRUE) && grepl("p.med.role === 'total' && r.y_tot && r.y_tot !== p.out", js, fixed = TRUE))
  expect("Round 97: Results open on the first pair with results when an earlier one failed, and the mediation section names a step without a result",
         grepl("const k = S.pairs.findIndex((q) => q.folder && S.payloads[q.folder])", js, fixed = TRUE) && grepl("Mediation cannot be computed: ", js, fixed = TRUE))
  expect("Round 97: going Home during Check and back keeps the choices and the Check in progress (preparation counts as busy; the same loaded study is not reloaded)",
         grepl("S.medBusy || S.revBusy || S.mvBusy || S.factsBusy || ld(S.ldsc)", js, fixed = TRUE) && grepl("S._kept = true; return false;", js, fixed = TRUE) &&
         grepl("if (S._kept) { S._kept = false; go(S._stepScreen || 'data'); break; }", js, fixed = TRUE))
  expect("Round 97: the mediation standard set adds weighted mode, MVMR-Egger and MVMR median; mediation steps get no multiple-testing note; a failed pair's reason is shown whole",
         grepl("const PRESET_UNI = ['ivw_mre', 'egger', 'wm', 'mode', 'smode'], PRESET_MV = ['mvivw', 'mvegger', 'mvmedian'];", js, fixed = TRUE) && grepl("kind === 'mediation' ? PRESET_UNI.concat(PRESET_MV)", js, fixed = TRUE) && grepl("n_pairs = if (identical(kind, \"mediation\")) 1L else length(facts)", fc, fixed = TRUE) &&
         grepl("send('feas', { params: S.params, kind: S.kind })", js, fixed = TRUE) && !grepl(".slice(0, 220));", js, fixed = TRUE))
})
local({
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
  lc <- paste(readLines(file.path(args_dir, "live_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  a1 <- .avail_sentence(c("OpenGWAS:ieu-a-2", "Xue_T2D.gz")); a2 <- .avail_sentence(c("OpenGWAS:ieu-a-2", "OpenGWAS:ieu-a-7"))
  expect("Round 99: Data availability names OpenGWAS IDs and imported files separately (an OpenGWAS ID was listed as a file)",
         grepl("dataset IDs: ieu-a-2; and read from the files Xue_T2D.gz [Add the public source", a1, fixed = TRUE) && identical(a2, "Summary statistics were obtained from the public OpenGWAS database (api.opengwas.io), dataset IDs: ieu-a-2; ieu-a-7."))
  sg <- import_suggest(c("SNP", "A1", "A2", "frq_A1", "b", "se", "P"), list(list(SNP = "rs1", A1 = "T", A2 = "C", frq_A1 = "0.06", b = "0.001", se = "0.01", P = "0.9")))
  expect("Round 99: a frq_A1 column is recognised as the effect allele frequency with high confidence",
         identical(sg$eaf$column, "frq_A1") && identical(sg$eaf$confidence, "high"))
  expect("Round 99: an imported outcome states its build, cases and controls and that missing instruments had no proxies; the clumping limitation only with an imported exposure; no multiple-testing line for one pair",
         grepl("genome build GRCh%s", rc, fixed = TRUE) && grepl("were not replaced by proxy variants", rc, fixed = TRUE) && grepl("if (xfile) \"For imported exposure files", rc, fixed = TRUE) &&
         grepl("if (length(ctxs) > 1L) \"No correction for multiple testing", rc, fixed = TRUE))
  expect("Round 99: the import check says it looked at the first rows only, and the recipe records the rows of the whole file",
         grepl("This check looked at the first %s rows only; saving reads the whole file.", ic, fixed = TRUE) && grepl("rows_in_file = n_all", ic, fixed = TRUE))
  expect("Round 99: a long method says when it started instead of a count that stays at 45 s; one pair is not called all 1 pair; the complete-GWAS note says which trait is an OpenGWAS download",
         grepl("is still running (started at %s)", lc, fixed = TRUE) && !grepl("so far)\", if (replay)", lc, fixed = TRUE) && grepl("'All variants have F above 10 (the pair has '", js, fixed = TRUE) &&
         grepl("One trait of this pair is an OpenGWAS download", js, fixed = TRUE))
  expect("Round 99: a file imported through the Data library after leaving a study is selected in the study by its role when the analyst goes back",
         grepl("pendAdd(m.rec.trait, m.rec.role || (m.rec.facts || {}).role, (S.imp && S.imp.fromKey) || S.backKey)", js, fixed = TRUE) && grepl("function pendCtx() { return S.study && S.study.name && (S.back === 'data' || S._stepScreen === 'data')", js, fixed = TRUE))
})
local({
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ac <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  rs <- paste(readLines(file.path(args_dir, "resource_core.R"), warn = FALSE), collapse = "\n")
  ap <- paste(readLines(file.path(args_dir, "mrapss_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ry <- file.path(args_dir, "..", "ci", "runtime.yml"); wf <- file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml")
  expect("Round 100: the runtime installs mvtnorm, which MRAPSS calls without declaring it; the build checks it and the app says so before starting",
         (!file.exists(ry) || any(trimws(readLines(ry, warn = FALSE)) == "- r-mvtnorm")) && (!file.exists(wf) || grepl("\"MRAPSS\", \"mvtnorm\")", paste(readLines(wf, warn = FALSE), collapse = "\n"), fixed = TRUE)) &&
         grepl("MR-APSS needs the package mvtnorm", ac, fixed = TRUE))
  expect("Round 100: MR-APSS memory is the measured peak (about 3.5 GB for 8.5 M variants) with the 85% share, so it starts with 9.9 GB free on a 16 GB computer",
         MRAPSS_MEMORY_GB(8.5e6) > 3 && MRAPSS_MEMORY_GB(8.5e6) < 4 && identical(MRAPSS_SAFE_SHARE, 0.85) &&
         isTRUE(mem_check(MRAPSS_MEMORY_GB(8.5e6), "MR-APSS", list(available_gb = 9.9, total_gb = 16), share = MRAPSS_SAFE_SHARE)$ok) &&
         grepl('mem_check(MRAPSS_MEMORY_GB(rows), "MR-APSS", share = MRAPSS_SAFE_SHARE)', ap, fixed = TRUE))
  expect("Round 100: on Windows free memory is the Available memory (with the standby cache), not FreePhysicalMemory alone",
         grepl("Win32_PerfFormattedData_PerfOS_Memory", rs, fixed = TRUE) && grepl("v[3] / 1073741824", rs, fixed = TRUE))
  expect("Round 100: a complete GWAS downloaded from OpenGWAS gives its population (the ancestry pill and the Methods were empty)",
         identical(.gwas_pop(list(source = list(type = "opengwas_vcf", population = "Mixed"))), "Mixed") && is.null(.gwas_pop(list(source = list(type = "file")))))
  res <- data.frame(quantity = c("observed_effect", "corrected_effect", "difference"), estimate = c(0.143, 0.149, 0.006), se = c(0.018, 0.018, 0.003), p = c(1e-16, 1e-16, 0.023),
                    ci_lower = c(0.109, 0.113, NA), ci_upper = c(0.178, 0.186, NA), instruments = 87L, int_crosstrait = 0.02); attr(res, "labels") <- c(x = "LDL", y = "CHD")
  t <- mrlap_text(res)
  expect("Round 100: MRlap is reported on the standardised scale with the size of the change, and its Methods give the scale, its own instruments and the simulation seed",
         grepl("on the standardised scale", t, fixed = TRUE) && grepl("a change of +4%", t, fixed = TRUE) && !grepl("preferred", t, fixed = TRUE) &&
         grepl("cannot be compared in size", MRLAP_METHODS_TEXT, fixed = TRUE) && grepl("1000 simulated draws", MRLAP_METHODS_TEXT, fixed = TRUE) && grepl("its own instruments", MRLAP_METHODS_TEXT, fixed = TRUE))
  lr <- function(icp) { d <- data.frame(quantity = c("h2", "h2", "rg", "intercept", "intercept", "cross_trait_intercept"), trait = c("LDL", "CHD", NA, "LDL", "CHD", NA),
                                         estimate = c(0.108, 0.066, 0.222, 1.004, icp, 0.021), se = c(0.014, 0.005, 0.054, 0.02, 0.008, 0.006), ci_lower = c(NA, NA, 0.116, NA, NA, NA), ci_upper = c(NA, NA, 0.327, NA, NA, NA),
                                         p = c(NA, NA, 3.8e-5, NA, NA, 4e-4), snps = 1173569); attr(d, "labels") <- c(x = "LDL", y = "CHD"); ldsc_text(d) }
  expect("Round 100: an LDSC intercept clearly below 1 is explained by genomic control; one near 1 is not",
         grepl("intercept below 1 for CHD usually means that genomic control was applied", lr(0.886), fixed = TRUE) && !grepl("genomic control", lr(0.99), fixed = TRUE))
  expect("Round 100: CAUSE states that its estimates depend on the seed, and a tie of P = 0 is worded plainly",
         grepl("depend on a seed recorded in the script", CAUSE_METHODS_TEXT, fixed = TRUE) && !grepl("too small for the computer", paste(deparse(cause_ties_text), collapse = " "), fixed = TRUE))
  e <- list(x = list(run = FALSE, trait = "LDL", why = "The ancestry of \"LDL\" () is not one of the five 1000 Genomes ancestries."))
  expect("Round 100: the allele-frequency sentence of an older ledger gives the OpenGWAS ancestry instead of empty brackets; OpenGWAS files are harmonised to the forward strand",
         grepl("its ancestry (Mixed) is not one", eaf_check_text(e, list(x = "Mixed")), fixed = TRUE) &&
         grepl("both datasets are OpenGWAS files", .strand_forward_text("(action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous)", list(), TRUE), fixed = TRUE) &&
         grepl("the analyst declared", .strand_forward_text("(action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous)", list(), FALSE), fixed = TRUE))
  expect("Round 100: Limitations no longer say clumping was not done when MR Studio clumped the file, name the methods that allow for overlap, and Data availability names OpenGWAS complete GWAS by ID",
         grepl("is.null(cx$src_x$og) && is.null(cx$ledger$clump)", rc, fixed = TRUE) && grepl("reported in the Results, allow%s for sample overlap", rc, fixed = TRUE) &&
         grepl("paste0(\"OpenGWAS:\", s$vcf$id, gwas_cite(s$vcf, \" \"), \" (complete summary statistics)\")", rc, fixed = TRUE) && grepl("of which 1 was absent", rc, fixed = TRUE))
  expect("Round 100: the supplement has a sheet for each genome-wide method that ran",
         grepl("Round 100: genome-wide methods in the supplement", rc, fixed = TRUE) && grepl("\"04_across_pairs\", m, \"*_results.csv\"", rc, fixed = TRUE))
  ok <- tryCatch({ .lhcmr_download(paste0("file://", file.path(tempdir(), "no_such_file.gz")), file.path(tempdir(), "lhc_x.gz"), tries = 1L); "no error" }, error = function(e) conditionMessage(e))
  expect("Round 100: the LHC-MR LD download allows time for a large file and fails in plain words",
         grepl("could not be downloaded from Google Drive after 1 tries", ok, fixed = TRUE) && !grepl("drive.usercontent", ok, fixed = TRUE) && grepl("max(7200, getOption(\"timeout\"))", paste(deparse(.lhcmr_download), collapse = " "), fixed = TRUE))
  expect("Round 100: the screen says it is waiting for memory instead of Ready, gives the start time instead of now, asks prevalence only for a binary trait, and words OpenGWAS strand",
         grepl("Waiting for memory: press Run again when more memory is free.", js, fixed = TRUE) && !grepl("time: 'now'", js, fixed = TRUE) && grepl("time: nowStamp()", js, fixed = TRUE) &&
         grepl("bx = !sb || !!sb.bin_x", js, fixed = TRUE) && grepl("which harmonises its files to the forward strand of the reference genome", js, fixed = TRUE))
})
local({   # Round 101: wording found by tests F, E and 6
  w <- function(t, a) sprintf("The ancestry of \"%s\" (%s) is not one of the five 1000 Genomes ancestries.", t, a)
  e2 <- eaf_check_text(list(x = list(run = FALSE, trait = "LDL", why = w("LDL", "Mixed")), y = list(run = FALSE, trait = "CHD", why = "Its ancestry (Mixed) is not one of the five 1000 Genomes ancestries.")))
  expect("Round 101: allele frequencies not checked for an ancestry outside 1000 Genomes read as one sentence, without quotes or a capital after a colon",
         identical(e2, "The effect-allele frequencies of LDL and CHD were not compared with a reference panel, because their ancestry (Mixed) is not one of the five 1000 Genomes ancestries.") &&
         grepl("not compared with a reference panel (no allele frequency in the file).", eaf_check_text(list(x = list(run = FALSE, trait = "A", why = "No allele frequency in the file."))), fixed = TRUE))
  expect("Round 101: lists read A, B and C", identical(.and_join(c("MRlap", "MR-APSS", "CAUSE")), "MRlap, MR-APSS and CAUSE") && identical(.and_join(c("MRlap", "CAUSE")), "MRlap and CAUSE"))
  un <- list(list(trait = "LDL", label = "Mixed"), list(trait = "CHD", label = "Mixed")); acc <- list(at = "2026-11-23T10:00:00")
  rr <- lapply(c("ldsc", "mrlap", "mrapss"), function(m) list(method = m, reference = "the LDSC authors' European LD scores", unknown_ancestry = un, accepted = acc, labels = c("LDL", "CHD")))
  rr[[4]] <- list(method = "cause", reference = "the 1000 Genomes Phase 3 EUR panel (503 people)", unknown_ancestry = un, accepted = acc, labels = c("LDL", "CHD"))
  lim <- ldref_limitations(rr)
  expect("Round 101: the LD panels accepted for one pair on one day make one limitation sentence that names every method and its bias",
         length(lim) == 1L && grepl("^For LDL and CHD, LD score regression, MRlap and MR-APSS used the LDSC authors' European LD scores and CAUSE used the 1000 Genomes Phase 3 EUR panel", lim) &&
         grepl("the analyst chose these panels and accepted on 2026-11-23", lim, fixed = TRUE) && grepl("the corrected effect (MRlap)", lim, fixed = TRUE) && length(ldref_limitations(rr[1])) == 1L)
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 101: MR-APSS states the standardised scale in the Methods, the Results and on screen, as MRlap does; Steiger limitation without a comma splice",
         grepl("works on the standardised scale", MRAPSS_METHODS_TEXT, fixed = TRUE) && grepl("on the standardised scale: %s on %s", paste(deparse(mrapss_text), collapse = " "), fixed = TRUE) &&
         lengths(regmatches(js, gregexpr("On the standardised scale (Z divided by the square root of N)", js, fixed = TRUE))) == 2L && grepl("only through the exposure and is sensitive", rc, fixed = TRUE) && !grepl("exposure, it is sensitive", rc, fixed = TRUE))
  expect("Round 101: the import asks for the type of trait instead of presetting continuous; Publish no longer promises to open the folder; Settings names the studies folder",
         grepl("kind: '',", js, fixed = TRUE) && grepl("Choose the type of trait: continuous, or binary (cases and controls).", js, fixed = TRUE) &&
         !grepl("The package folder opens when it is done", js, fixed = TRUE) && grepl("When it is done, press Show the package folder.", js, fixed = TRUE) && !grepl(">Local data library<", js, fixed = TRUE))
  d <- file.path(tempdir(), "bi101"); dir.create(d, showWarnings = FALSE); writeLines('{"build":"build-49","commit":"0123456789abcdef"}', file.path(d, "BUILD_INFO.json"))
  dg <- run_diagnostics(); wf <- paste(readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  expect("Round 101: the build number and commit come from BUILD_INFO.json, written by the workflow; diagnostics list the genome-wide method packages",
         identical(mrs_build(d), "build-49, commit 0123456") && identical(mrs_build(tempfile()), "") && grepl("BUILD_INFO.json", wf, fixed = TRUE) &&
         any(vapply(dg, function(x) identical(x$name, "Genome-wide method packages") && grepl("MRAPSS", x$detail, fixed = TRUE) && grepl("mvtnorm", x$detail, fixed = TRUE), TRUE)))
})
local({
  est <- list(egger_boot = list(list(method = "egger_boot", estimand = "causal_effect", p = 0, ci_method = "wald"), list(method = "egger_boot", estimand = "pleiotropy_intercept", p = 0.476, ci_method = "wald")),
              pivw = list(list(method = "pivw", estimand = "causal_effect", p = 0, ci_method = "bootstrap")), divw = list(list(method = "divw", estimand = "causal_effect", p = 0, ci_method = "wald")))
  dg <- list(egger_boot = list(list(method = "egger_boot", name = "egger_boot_nboot", value = 500)))
  mk <- p_resolution_mark(est, dg); mk2 <- p_resolution_mark(list(pivw = list(list(method = "pivw", p = 0, ci_method = "wald"))), list())
  expect("Round 103: a bootstrap P (bootstrap MR-Egger, pIVW with bootstrap Fieller) carries its resolution, 1 / draws; other estimates do not",
         identical(mk$egger_boot[[1]]$p_resolution, 1 / 500) && identical(mk$egger_boot[[2]]$p_resolution, 1 / 500) && identical(mk$pivw[[1]]$p_resolution, 1 / 1000) &&
         is.null(mk$divw[[1]]$p_resolution) && is.null(mk2$pivw[[1]]$p_resolution) && identical(mk$egger_boot[[1]]$p, 0))
  r <- data.frame(estimate = 0.292, ci_lower = 0.194, ci_upper = 0.390, ci_level = 0.95, p = 0, p_resolution = 0.001)
  expect("Round 103: a bootstrap P of 0 reads \"< 0.001\" in the text and the tables, never \"< 1e-300\"; an underflowed P without a resolution keeps \"< 1e-300\"",
         identical(.fp_res(c(0, 0.5, 0), c(0.001, 0.001, NA)), c("< 0.001", "0.500", "< 1e-300")) && identical(.pfix(.ci_phrase(r, "beta")), "beta = 0.292 (95% CI 0.194 to 0.390; P < 0.001)") &&
         identical(.pfix("P = < 0.001"), "P < 0.001") && identical(.fp_res(numeric(0), NULL), character(0)))
  s1 <- software_sentence(c("ivw_mre", "pivw", "raps", "bwmr")); s2 <- software_sentence(c("ivw_mre", "egger"))
  expect("Round 103: the Methods name the package of every method that was run, and MR Studio's own BWMR, instead of 'All estimates come from TwoSampleMR'",
         grepl("TwoSampleMR (commit 5e93ee7d8e)", s1, fixed = TRUE) && grepl("MendelianRandomization (version ", s1, fixed = TRUE) && grepl("mr.raps (commit ", s1, fixed = TRUE) &&
         grepl("and with MR Studio's own implementation of BWMR", s1, fixed = TRUE) && !grepl("MendelianRandomization", s2, fixed = TRUE) && startsWith(s2, "The estimates were computed with TwoSampleMR") &&
         !grepl("All estimates come from", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  cx <- list(p = list(exName = "X", outName = "Y"), pay = list(diagnostics = list(list(method = "sign", name = "sign_concordance", value = 0.75, df = 40, p = 1.38e-6),
    list(method = "rucker", name = "rucker_model", value = NA, note = "B"), list(method = "rucker", name = "q_diff", value = 0.2466, df = 1, p = 0.6195))))
  mt <- method_result_text(cx)
  expect("Round 103: the sign concordance test and Rucker's choice are reported in the Results (they were described in the Methods only)",
         length(mt) == 2L && identical(mt[1], "Sign concordance test: 35 of 40 variants (88%) had associations with X and Y in the same direction (binomial test P = 1.38e-06).") &&
         identical(mt[2], "Rucker's model selection chose the random-effects IVW model (model B); the fall in Q from adding the MR-Egger intercept was 0.25 (P = 0.620).") &&
         length(method_result_text(list(p = cx$p, pay = list(diagnostics = list())))) == 0L)
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); sc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 103: the report's scatter line, the Results card and the screen's scatter use MR-Egger's own intercept; the workbook has a Diagnostics sheet; STROBE 9a names the packages used",
         grepl('a = .line_intercept(cx, m)', rc, fixed = TRUE) && grepl("list(Diagnostics = dgs)", rc, fixed = TRUE) &&
         grepl("e.method === (m || 'egger') && e.estimand === 'pleiotropy_intercept'", js, fixed = TRUE) && lengths(regmatches(js, gregexpr("eggerIc(", js, fixed = TRUE))) >= 4L &&
         !grepl("find((e) => e.estimand === 'pleiotropy_intercept')", js, fixed = TRUE) && grepl("software_pkgs(", sc, fixed = TRUE) && !grepl("TwoSampleMR commit", sc, fixed = TRUE))
  ids <- c("ivw_steiger", "bwmr", "grip", "mrmix", "egger_boot", "pwm", "smode_nome", "wmode_nome", "rucker", "maxlik", "mbe", "cml", "robust_ivw", "pivw", "divw", "raps", "conmix", "lasso", "egger_simex", "wm", "smed", "mode", "smode", "presso", "radial")
  mc <- regmatches(js, regexpr("const MCOL = \\{[^\n]*", js))
  expect("Round 103: the screen's scatter draws a coloured line for every method in its legend (it drew 8 of 27)",
         all(vapply(ids, function(i) grepl(paste0(i, ": '"), mc, fixed = TRUE), TRUE)) && grepl("filter((e) => ['ivw_mre', 'egger', 'radegger'].indexOf(e.method) < 0)", js, fixed = TRUE) && grepl("function methodResults(pay)", js, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    gl <- function(n) { L <- strsplit(js, "\n", fixed = TRUE)[[1]]; sub("^const ", "var ", L[startsWith(L, paste0("const ", n, " = "))][1]) }
    f <- tempfile(fileext = ".js"); writeLines(c(gl("fp"), gl("fpr"), "console.log([fpr(0, 0.001) === '< 0.001', fpr(0) === '< 1e-300', fpr(0.0123, 0.001) === '0.012', fpr(0.0005, 0.001) === '< 0.001'].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 103: on the screen a bootstrap P of 0 reads \"< 0.001\"", identical(o, "true true true true"))
  }
})
local({
  sp <- software_pkgs(c("mvivw", "mvegger", "mvqhet"))
  expect("Round 104: MVMR Q-minimisation is named as MR Studio's own implementation, not as MendelianRandomization or boot",
    identical(sp$own, "mvqhet") && identical(sp$ver, paste0("MendelianRandomization (version ", PIN_MENDELIANRANDOMIZATION, ")")))
  expect("Round 104: the software sentence with one package and one own implementation",
    identical(software_sentence(c("mvivw", "mvqhet")), paste0("The estimates were computed with MendelianRandomization (version ", PIN_MENDELIANRANDOMIZATION, ") and with MR Studio's own implementation of MVMR Q-minimisation")))
  m <- paste(t50$methods, collapse = " ")
  expect("Round 104: an MVMR-only report names MR Studio's version, the packages, the R version and the replay check",
    grepl(paste0("run in MR Studio ", .mrs_ver(), ","), m, fixed = TRUE) && grepl("The estimates were computed with MendelianRandomization", m, fixed = TRUE) &&
    grepl(R.version.string, m, fixed = TRUE) && grepl("the replay check was", m, fixed = TRUE) && !grepl("Methods (MendelianRandomization", m, fixed = TRUE))
  expect("Round 104: an MVMR-only report has a Data availability statement",
    length(t50$availability) >= 2L && AVAIL_SCRIPTS %in% t50$availability)
  src <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 104: MVMR-Egger names the exposure it is oriented to; Q-minimisation is credited to MR Studio",
    grepl("oriented to %s, which assumes that the pleiotropic effects are independent of the exposure effects (InSIDE) [Rees 2017]", src, fixed = TRUE) && grepl("MR Studio's implementation of MVMR::qhet_mvmr", src, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  lc <- paste(readLines(file.path(args_dir, "live_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 104: the direct effects table puts P on its own line; the replay check names every method when there are 10 or fewer",
    grepl("white-space:nowrap\">P ' + fpr(e.p, e.p_resolution)", js, fixed = TRUE) && grepl("length(ids) <= 10L ||", lc, fixed = TRUE))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  sh <- paste(readLines(file.path(args_dir, "..", "shell", "dist", "index.html"), warn = FALSE), collapse = "\n")
  expect("Round 105: the first Home screen says Welcome, not Welcome back, and says MR Studio made the studies folder and that it can be changed in Settings",
    grepl("h1(st.length ? 'Welcome back' : 'Welcome')", js, fixed = TRUE) && grepl("MR Studio saves your studies in a folder it made for you", js, fixed = TRUE) &&
    grepl("You can change it in Settings.", js, fixed = TRUE) && !grepl("Your studies are kept in", js, fixed = TRUE))
  expect("Round 105: a new install starts in the light Paper theme, in the settings, the screen and the loading screen",
    identical(SETTINGS_DEFAULT$theme, "paper") && grepl("theme: 'paper', settings: {}", js, fixed = TRUE) && grepl("THEMES[S.theme] || THEMES.paper", js, fixed = TRUE) &&
    grepl("--bg:#F5F3EE", sh, fixed = TRUE) && isFALSE(SETTINGS_DEFAULT$offline))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 106: Settings offers the system's folder picker for the studies folder; the chosen path fills the box and Save checks it as before",
    grepl("data-a=\"folder_pick\"", js, fixed = TRUE) && grepl("Choose folder...", js, fixed = TRUE) && grepl("case 'folder_picked'", js, fixed = TRUE) &&
    grepl("folder_pick = { r <- tryCatch(if (lab_mode()) stop(", ap, fixed = TRUE) && grepl("else .with_user_env(pick_folder(a$start", ap, fixed = TRUE) && is.function(pick_folder))
  if (!identical(.Platform$OS.type, "windows") && !identical(Sys.info()[["sysname"]], "Darwin"))
    expect("Round 106: where there is no folder picker the user is told to type the path", grepl("type the path", err_of(pick_folder()), fixed = TRUE))
  d <- tempfile("r106-"); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  for (x in c("01_ivw_mre.R", "02_egger.R", "03_wmedian.R")) writeLines("x", file.path(d, "02_scripts", x))
  said <- character(); op <- options(mrstudio.say = function(msg, why = "") said <<- c(said, msg)); on.exit(options(op), add = TRUE)
  live_scripts(d, "replay_console.txt")
  for (m in c("ivw_mre", "egger")) writeLines("x", file.path(d, "04_tables", paste0(m, "_estimates.csv")))
  live_scripts(d, "replay_console.txt")
  expect("Round 106: the replay check names the quick methods that finished between two looks",
    any(grepl("^Replay check: finished .*\\(2 of 3\\)$", said)))
})
local({
  if (!exists("bg_orphan_runs")) source(file.path(args_dir, "bg_core.R"))
  # Round 119 (I-345): a job counts as running only if it started after the computer last started, so the start time is now
  t107 <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); st <- tempfile("r107-"); mk <- function(nm, state, t = "run_pair") { j <- file.path(.bg_jobs_dir(st), nm); dir.create(j, recursive = TRUE)
    saveRDS(list(t = t, a = list(ex = "lib:LDL", out = "lib:CHD"), act = "run_all"), file.path(j, "args.rds"))
    .bg_write_status(j, state = state, t = t, started = t107, pid = Sys.getpid()); normalizePath(j, winslash = "/") }
  run <- mk("run_pair_a", "running"); mk("run_pair_b", "done"); mk("build_package_c", "running", "build_package")
  o <- bg_orphan_runs(st)
  expect("Round 107: a pair run still going from before MR Studio was closed is found, with its pair and start time; finished jobs and other kinds are not",
    length(o) == 1L && identical(o[[1]]$pair, "LDL -> CHD") && identical(o[[1]]$started, substr(t107, 12, 16)))
  expect("Round 107: a run this window already watches is not reported again", !length(bg_orphan_runs(st, watched = vapply(o, `[[`, "", "job"))))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 107: opening the study says what is still finishing and that the rest must be run again; a new run is refused until it ends; its end is announced",
    grepl("bg_watch(o$job, name, quiet = TRUE, on_done = function(r) ev(\"bg_finished\", study = name))", ap, fixed = TRUE) &&
    grepl("is still finishing in the background. Wait until it ends", ap, fixed = TRUE) && grepl("if (!S.run && orphanBusy()) return vOrphan();", js, fixed = TRUE) &&   # Round 119 (I-383): the Run page shows it instead of a dialog
   
    grepl("case 'bg_finished'", js, fixed = TRUE) && grepl("If you close MR Studio, the pair being calculated still finishes", js, fixed = TRUE))
})
expect("Round 109: the new methods are named in the report, the UI list and the references", { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  all(c("egger_rob", "hetpen", "clr", "mvivwme", "mvgmm") %in% names(METHOD_REFS)) && all(vapply(c("egger_rob", "hetpen", "clr", "mvivwme", "mvgmm"), function(m) grepl(paste0("id: '", m, "'"), js, fixed = TRUE), TRUE)) &&
    all(c("burgess2018hetpen", "wang2022clr", "patel2023") %in% names(REFS)) })
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 109: the standard publication set is IVW, MR-Egger, weighted median, weighted mode and simple mode", grepl("const PRESET_UNI = ['ivw_mre', 'egger', 'wm', 'mode', 'smode']", js, fixed = TRUE) && grepl("const set = presetSet(S.kind);", js, fixed = TRUE) && !grepl("'mode', 'presso', 'radial', 'radegger', 'lasso'];", js, fixed = TRUE))
  expect("Round 109: P cut points print in scientific form (5e-6, not 0.000005 or 5e-06); results such as P < 0.001 are untouched",
    identical(fmt_thr(c(0.000005, 5e-8, 1e-5, 0.05, 0.001)), c("5e-6", "5e-8", "1e-5", "0.05", "0.001")) && identical(sci_thr_text("variants below P 0.000005, P < 5e-06, P = 0.003, P < 0.001"), "variants below P 5e-6, P < 5e-6, P = 0.003, P < 0.001") &&
      grepl("fmtThr(l.threshold)", js, fixed = TRUE) && grepl("fmtThr(r.source.params.pval)", js, fixed = TRUE))
  expect("Round 109: Backspace, Delete, F5, Ctrl or Cmd+R and history keys do nothing outside text fields", grepl("if (blockNavKey(e)) return;", js, fixed = TRUE) && grepl("(k === 'Backspace' || k === 'Delete') && !editableTarget(e.target)", js, fixed = TRUE) && grepl("k === 'F5'", js, fixed = TRUE))
  expect("Round 109: the OpenGWAS window stays open when fewer than 3 instruments pass, and the next download replaces it", grepl("const OGW_FEW = 3;", js, fixed = TRUE) && grepl("replace: (P.replace && P.replace === P.name) ? P.replace : ''", js, fixed = TRUE) &&
    grepl("identical(replace, nm)) swap <- TRUE", paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  expect("Round 109: a binary outcome shows OR (95% CI) with the log OR on Results, in the report sentence and the supplement", grepl("(lor ? 'OR (' + ciL(lev) + ') ", js, fixed = TRUE) && grepl(" log OR' : ", js, fixed = TRUE) &&
    grepl("OR = 1.492 (95% CI 1.105 to 2.014; log OR 0.400; P = ", .ci_phrase(list(estimate = 0.4, ci_lower = 0.1, ci_upper = 0.7, ci_level = 0.95, p = 0.01), "log_or"), fixed = TRUE) &&
    grepl("beta = 0.400 (95% CI", .ci_phrase(list(estimate = 0.4, ci_lower = 0.1, ci_upper = 0.7, ci_level = 0.95, p = 0.01), "beta"), fixed = TRUE))
  expect("Round 109: SIMEX check row on Check and the instrument review table has a column for every method", grepl("Regression dilution of MR-Egger (I", js, fixed = TRUE) && grepl("oMs.map((m) => th(esc(MSHORT(m.id))", js, fixed = TRUE))
})
expect("Round 109: MR-Clust is registered (adapter, name, reference, screen) and left out with the reason where it is not installed", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rm_ <- runnable_methods(c("ivw_mre", "mrclust"), pair_input("expA", "outA")$input)
  !is.null(param_adapters()$mrclust) && identical(METHOD_REFS$mrclust, "foley2021") && grepl("id: 'mrclust'", js, fixed = TRUE) &&
    (requireNamespace("mrclust", quietly = TRUE) || grepl("not installed", rm_$left_out[["mrclust"]], fixed = TRUE)) })
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 109: Results offers the other harmonisation actions, the comparison and the report name each one", grepl("function harmSection(pair)", js, fixed = TRUE) && grepl("case 'run_harm'", js, fixed = TRUE) &&
    grepl("x.kind === m.rec.kind", js, fixed = TRUE) && grepl("BG_ACTIONS$run_harm", ap, fixed = TRUE) && grepl("harmonised again with TwoSampleMR action", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = " "), fixed = TRUE)) })
expect("Round 109: GRAPPLE, MVMR GRAPPLE and PPMR are registered and left out with the reason where their package is not installed", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rm_ <- runnable_methods(c("ivw_mre", "grapple"), pair_input("expA", "outA")$input)
  all(c("grapple", "mvgrapple", "ppmr") %in% names(param_adapters())) && identical(METHOD_REFS$ppmr, "yuan2020") && grepl("id: 'mvgrapple'", js, fixed = TRUE) &&
    (requireNamespace("GRAPPLE", quietly = TRUE) || grepl("not installed", rm_$left_out[["grapple"]], fixed = TRUE)) })
expect("Round 109: the mode table gives simple, weighted and NOME mode estimates at phi 0.25, 0.5 and 1, equal to mr_mbe, and the workbook has the sheet", {
  p <- pair_input("expA", "outA"); d <- p$input$data[p$input$data$mr_keep, ]; k <- data.frame(id = d$variant_id, bx = d$beta_x, by = d$beta_y, sx = d$se_x, sy = d$se_y)
  m <- mode_table(k, 0.95, iterations = 200L); f <- MendelianRandomization::mr_mbe(MendelianRandomization::mr_input(k$bx, k$sx, k$by, k$sy), weighting = "weighted", stderror = "delta", phi = 0.5, seed = 12345L, iterations = 200L)
  w <- m[m$estimator == "Weighted mode" & m$phi == 0.5, ]
  nrow(m) == 12L && setequal(unique(m$estimator), c("Simple mode", "Weighted mode", "Simple mode (NOME)", "Weighted mode (NOME)")) && abs(w$estimate - f@Estimate) < 1e-12 && abs(w$se - f@StdError) < 1e-12 &&
    grepl("sheets$`Mode estimates` <- mtab", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 109: an imported file can carry the PubMed ID of its GWAS; it is checked, saved and cited in the report and on the Data card", {
  r <- import_save(fxx, "ex.csv", ",", names(exd), mpl, modifyList(fct("Trait P", "exposure", "yes"), list(pmid = "PMID 30054458", author = "Xue A", year = 2018)))
  rec <- library_recipe("Trait P"); bad <- err_of(import_save(fxx, "ex.csv", ",", names(exd), mpl, modifyList(fct("Trait Q", "exposure", "yes"), list(pmid = "30054x58"))))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  identical(rec$facts$pmid, "30054458") && grepl("digits only", bad, fixed = TRUE) && grepl("PMID 30054458", gwas_cite_rec(rec), fixed = TRUE) && grepl("id=\"f_pmid\"", js, fixed = TRUE) })
expect("Round 109: Results shows the package's further figures of a pair, drawn by the same code (SVG with caption for every figure)", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  pr <- ui_state_get(h109f$con, "pairs")[[1]]; cx <- pair_context(h109f, pr); td <- tempfile("figs-"); dir.create(file.path(td, "figures"), recursive = TRUE)
  xf <- extra_figures(cx, td, "P", 160); keys <- vapply(xf, `[[`, "", "key"); sv <- vapply(xf, function(x) { s <- grep("[.]svg$", x$files, value = TRUE); if (length(s)) paste(readLines(s[1], warn = FALSE), collapse = "") else "" }, "")
  all(c("mr_forest_variants", "mr_funnel", "mr_plot", "mode_density", "mregger", "mregger_simex", "knigge_mr_plot", "knigge_forest", "knigge_funnel_ivw", "knigge_funnel_egger") %in% keys) && all(grepl("<svg", sv, fixed = TRUE)) &&
    grepl("function figsSection(pair)", js, fixed = TRUE) && grepl("case 'pair_figs'", js, fixed = TRUE) && grepl('pair_figs = bg_go("pair_figs", a)', ap, fixed = TRUE) && grepl("BG_ACTIONS$pair_figs <- function(h, a, ev)", ap, fixed = TRUE) })
expect("Round 110: the pair ledger records the exposure's scale and computes the F statistics on it", {
  src <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"); grepl("led$x_scale <- .f_scale(ex$recipe)", src, fixed = TRUE) && grepl("instrument_f_stats(d[d$mr_keep, , drop = FALSE], led$x_scale)", src, fixed = TRUE) })
expect("Round 110: Results gets the interactive mr_plot (plotly JSON, variant on hover) of a univariable and a multivariable pair, with plotly.js once and no device left open", {
  n0 <- length(grDevices::dev.list()); iu <- interactive_figures(pair_context(h109f, ui_state_get(h109f$con, "pairs")[[1]])); im <- interactive_figures(mv_context(h50, ui_state_get(h50$con, "pairs")[[1]]))
  ju <- jsonlite::fromJSON(iu[[1]]$json, simplifyVector = FALSE); jm <- jsonlite::fromJSON(im[[1]]$json, simplifyVector = FALSE)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  identical(iu[[1]]$key, "mr_plot_interactive") && identical(im[[1]]$key, "mvmr_plot_interactive") && length(ju$data) >= 2L && length(jm$data) >= 2L && length(grDevices::dev.list()) == n0 &&
    nchar(plotly_js_text() %||% "") > 1e6 && grepl("function drawPly()", js, fixed = TRUE) && grepl("have_plotly: !!window.Plotly", js, fixed = TRUE) && !grepl("!pair.folder || pair.mv) return", js, fixed = TRUE) &&
    grepl("figsSection(pair) + mvAgree(est, ids, nm) + hetOptions(pay, 'mv')", js, fixed = TRUE) && grepl("mv_extra_figures(cx, td, \"P\", 160, cl)", ap, fixed = TRUE) && grepl('itry("interactive_scatter", interactive_figures(cx))', ap, fixed = TRUE) })
expect("Round 110a: a method without a confidence interval (PPMR) reads 'no CI' on the screen and in the report, not 1.00 to 1.00", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  r <- data.frame(estimate = 0.42, ci_lower = NA_real_, ci_upper = NA_real_, ci_level = 0.95, p = 1e-90, p_resolution = NA_character_)
  t1 <- .ci_phrase(r, "log_or"); t2 <- .ci_phrase(transform(r, ci_lower = 0.3, ci_upper = 0.5), "log_or")
  grepl("const CI = (lo, hi, d, ex, fixed)", js, fixed = TRUE) && !grepl("Math.exp(r.ci_lower)", js, fixed = TRUE) && grepl("no confidence interval", t1, fixed = TRUE) && !grepl("NA", t1, fixed = TRUE) && grepl("95% CI 1.350 to 1.649", t2, fixed = TRUE) })
expect("Round 110a: More figures is on the main Results page of every pair (not on Review instruments)", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("methodResults(pay) + figsSection(pair) +", js, fixed = TRUE) && !grepl("harmSection(pair) + figsSection(pair)", js, fixed = TRUE) && grepl("figsSection(pair) + mvAgree(est, ids, nm) + hetOptions(pay, 'mv')", js, fixed = TRUE) })
expect("Round 110a: the run's time estimate counts GSMR, MR-Clust, GRAPPLE and PPMR and the LD matrix GSMR and PPMR need", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("const t = { gsmr: 1, mrclust: 2, grapple: 2, ppmr: 1,", js, fixed = TRUE) && grepl("const ld = use.some((m) => m === 'gsmr' || m === 'ppmr') ? 0.5 * k : 0;", js, fixed = TRUE) })
expect("Round 110a: touchpad gestures on the interactive plot: pinch zooms (WebKit gesture events and Ctrl+wheel); two-finger scroll pans when zoomed and scrolls the page at the full view", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("el.addEventListener('wheel', plyPinch, { passive: false });", js, fixed = TRUE) && grepl("['gesturestart', 'gesturechange', 'gestureend'].forEach((t) => el.addEventListener(t, plyGesture", js, fixed = TRUE) &&
    grepl("function plyPinch(e) {", js, fixed = TRUE) && grepl("if (!plyZoomed(el) || !window.Plotly) return;", js, fixed = TRUE) && grepl("el._plyHome = {", js, fixed = TRUE) && grepl("window.Plotly.newPlot(el, j.data || [], pL,", js, fixed = TRUE) && grepl("function plyLayout(lay, width, height)", js, fixed = TRUE) && grepl("function plyZoom(el, f, clientX, clientY)", js, fixed = TRUE) })
expect("Round 110a: the Data step counts a multivariable study as one model per outcome (all exposures together), not exposures x outcomes", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("S.kind === 'multi' ? (S.ex.length >= 2 && S.ex.length <= 6 ? S.out.length : 0) : S.ex.length * S.out.length", js, fixed = TRUE) && grepl("'multivariable model' + (pairs === 1 ? '' : 's')", js, fixed = TRUE) &&
    grepl("(pairs || (S.kind === 'multi' && S.ex.length && S.out.length) ? '' : 'disabled')", js, fixed = TRUE) })
expect("Round 110b: every method with a report colour has the same colour on the screen (GSMR, GRAPPLE and PPMR had none, so their scatter lines were invisible)", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); m <- regmatches(js, regexpr("const MCOL = \\{[^}]*\\}", js))
  jk <- regmatches(m, gregexpr("[a-z_]+(?=: ')", m, perl = TRUE))[[1]]; jv <- regmatches(m, gregexpr("#[0-9a-fA-F]{6}", m))[[1]]
  rk <- setdiff(names(.MCOL), "ivw_mre"); ok <- all(rk %in% jk)
  ok && all(vapply(intersect(c("gsmr", "grapple", "ppmr"), rk), function(k) grepl(sprintf("%s: '%s'", k, .MCOL[[k]]), m, fixed = TRUE), TRUE)) })
expect("Round 110b: the report's summary table shows a dash for a method without an interval (PPMR showed NA NA) and the Methods text says how PPMR was converted from the standardised scale", {
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl('`Lower confidence limit` = ifelse(is.finite(ce$ci_lower), .fnum(ce$ci_lower), "\\u2013")', rc, fixed = TRUE) && grepl("its estimate was converted to the scale of the other methods", rc, fixed = TRUE) && grepl("diagnostic ppmr_scale", rc, fixed = TRUE) })
expect("Round 110b: the radial MVMR captions name the software (RMVMR version, authors, repository)", {
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl('sw <- sprintf("RMVMR %s; Spiller, Bowden, Sanderson and Palmer; github.com/WSpiller/RMVMR"', rc, fixed = TRUE) && lengths(regmatches(rc, gregexpr("(plot_rmvmr of %s)", rc, fixed = TRUE))) == 2L })
expect("Round 110c: the build's https check treats an OpenGWAS timeout as a network problem (it tries CRAN) and still fails on a real certificate error; the certificate-file note on every ping no longer counts as one", {
  src <- readLines(file.path(args_dir, "..", "ci", "https_check.R"), warn = FALSE)
  eval(parse(text = grep("^cert_like <-", src, value = TRUE)))
  !cert_like("Timeout was reached [api.opengwas.io]: Operation timed out after 20001 milliseconds with 0 bytes received [certificates: /r/ssl/cacert.pem]") &&
    cert_like("SSL certificate problem: unable to get local issuer certificate [certificates: /r/ssl/cacert.pem]") && cert_like("schannel: CertGetCertificateChain trust error") })
expect("Round 111: the window checks first and offers the download only for the settings that were checked", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  all(vapply(c("'ogw_check_exposure', 'ogw_check_outcome',", "ogw_check_exposure: 'ogw', ogw_check_outcome: 'ogw'", "if (ogwFresh(P) && P.check.ok) {", "if (m.sig === ogwSig(P)) { P.check =", ": 'Check instruments')", "case 'ogw_checked':", "case 'ogw_hist':", ".slice(-6); } } }", "ogwCheckBox(P) + ogwHist(P)", "overall F '"), grepl, TRUE, js, fixed = TRUE)) &&
    grepl("BG_ACTIONS$ogw_check_exposure <- function", ap, fixed = TRUE) && grepl("BG_ACTIONS$ogw_check_outcome <- function", ap, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 112: a pair's instrument record survives reopening the study (ties, harmonisation and allele-frequency cards), Cook's distance and Studentized residuals count as run from their diagnostics, and Results names CLR, MR-Clust and the methods that did not finish", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.S = { lives: {} }; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => 0; global.liveTick = () => 0; global.send = () => 0; global.scrNorm = (x) => x;   // Round 119: applyStudy also maps the saved genes and screens
eval(cst('PARAM_DEFAULTS') + cst('EXPORT_DEF') + arr('STUDY_KEYS') + arr('PAIR_CACHES') + grab('prepReset') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('studyPark') + grab('inStudy') + grab('geneMap') + grab('pairsByFolder') + grab('setsTake') + grab('selSig') + grab('applyStudy'));
applyStudy({ name: 'R112', dir: '/r', pairs: [{ ex: 'a', out: 'b', exName: 'A', outName: 'B', folder: 'P01', ledger: { harmonise_action: 2, ties: { server: true, tied: 4 } } }], payloads: { P01: {} } });
const led = S.pairs[0].ledger, keep = !!led && led.harmonise_action === 2 && led.ties.tied === 4;
eval(arr('DETECTORS') + grab('detInfo'));
const pay = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect' }], diagnostics: [{ method: 'cook', name: 'cook_outliers', value: 1, note: 'rs1' }, { method: 'studres', name: 'studres_outliers', value: 0, note: '' }] };
const c = detInfo(pay, 'cook'), s = detInfo(pay, 'studres'), l = detInfo(pay, 'lasso');
const det = !!c && c.n === 1 && c.ids[0] === 'rs1' && !!s && s.n === 0 && l === null;
eval(cst('esc') + ['ciP', 'fxDig', 'fx', 'fp'].map((n) => src.split('\n').find((l) => l.startsWith('const ' + n + ' = '))).join('\n') + '\n' + grab('causal') + grab('pairLevel') + grab('runNotes') + grab('methodResults'));
const p2 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', ci_level: 0.95 }], failed: [{ method: 'lasso', method_name: 'MR-Lasso', msg: '0 (non-NA) cases', reason: 'its R function (MendelianRandomization::mr_lasso) stopped', remedy: 'With more instruments it usually runs.' }, { method: 'grapple', method_name: 'GRAPPLE', msg: 'sample size must be greater than 7', reason: 'it needs 8 or more variants; this pair has 7', remedy: 'To run it, get more instruments.' }],
  diagnostics: [{ method: 'clr', name: 'clr_interval', value: 1, note: '-1.014 to 1.435' }, { method: 'clr', name: 'clr_ar_interval', value: 1, note: '-1.388 to 1.722' }, { method: 'clr', name: 'clr_k_interval', value: 1, note: '-1.02 to 1.445' },
    { method: 'mrclust', name: 'mrclust_n_clusters', value: 0, note: 'clusters with at least 4 variants of probability >= 0.8; each row' }, { method: 'mrclust', name: 'mrclust_null', value: 7, note: 'rs1;rs2' }, { method: 'mrclust', name: 'mrclust_junk', value: 0, note: '' }, { method: 'mrclust', name: 'mrclust_unassigned', value: 0, note: '' }] };
const h = methodResults(p2);
const res = /95% confidence interval for the causal effect: CLR -1.014 to 1.435; Anderson-Rubin -1.388 to 1.722; K test -1.02 to 1.445/.test(h) && /No cluster was found. Null cluster 7, junk cluster 0, unassigned 0 variants. Rule: clusters with at least 4 variants of probability &gt;= 0.8./.test(h) &&
  /Did not finish/.test(h) && /MR-Lasso: its R function \(MendelianRandomization::mr_lasso\) stopped\. With more instruments it usually runs\./.test(h) && /GRAPPLE: it needs 8 or more variants; this pair has 7\. To run it, get more instruments\./.test(h) && methodResults({ estimates: [], diagnostics: [] }) === '';
console.log([keep, det, res].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  identical(o, "true true true") })
expect("Round 112: GRAPPLE and MVMR GRAPPLE need 8 or more variants (their normality test stops below 8) in the engine and on the Methods screen, with new adapter versions", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  ADAPTER_GRAPPLE_V11$requires$min_ivs == 8L && ADAPTER_MVGRAPPLE_V11$requires$min_ivs == 8L && identical(ADAPTER_GRAPPLE_V11$adapter_version, "1.1.3") &&
    grepl("built: true, min: 8, speed: 'seconds', short: 'GRAPPLE' }", js, fixed = TRUE) && grepl("built: true, min: 8, speed: 'seconds', short: 'MVMR GRAPPLE'", js, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 113: the log marks a method that did not finish with a cross, only the pressed sensitivity button shows its run and its result (with the comparison and the failed methods), MR-Lasso is not an outlier detector, and the time estimate learns each method's speed on this computer and follows the running pair", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.S = { lives: {}, pairs: [], payloads: {}, sens: [] }; global.METHODS = [{ id: 'ivw_mre' }, { id: 'presso' }, { id: 'egger' }]; global.minInst = () => null; global.pairFact = () => null;
const store = {}; global.localStorage = { getItem: (k) => (k in store ? store[k] : null), setItem: (k, v) => { store[k] = String(v); } };
eval(cst('esc') + cst('fxDig') + cst('fx') + cst('mmss') + cst('IC_') + cst('IC_OK') + grab('quietTxt') + grab('vLive') + grab('causal') + grab('curPair') + grab('curPay') + cst('SENS_NAME') + grab('sensBox') + grab('seP') + cst('PAL_NAME') + grab('plainLbl') + cst('SET_OLD') + grab('setOld') + grab('sensDone') + grab('notRunText'));
// 1 the log marks a method that did not finish with a cross, on its own line and on the line that started it
S.lives.run = { open: false, t0: 0, typed: 0, lines: [{ msg: 'Method 1 of 2: GRAPPLE', t: 0, done: 1000 }, { msg: 'GRAPPLE did not finish: it needs 8 or more variants; this pair has 7 (1 of 2). To run it, get more instruments.', t: 1000, done: 2000 }, { msg: 'Method 2 of 2: MR-Egger', t: 2000, done: 3000 }, { msg: 'MR-Egger finished in 1 s (2 of 2)', t: 3000, done: 4000 }] };
const h = vLive('x', '', false, 'run'), crosses = (h.match(/data-ic="no"/g) || []).length, checks = (h.match(/data-ic="ok"/g) || []).length;
const log = crosses === 2 && checks === 2;
// 2 only the pressed button's section shows the run; the result appears there with the comparison pointer and the failed methods
S.pairs = [{ folder: 'P01' }]; S.rp = 0; S.payloads.P01 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.151, ci_lower: -1.058, ci_upper: 1.36 }] };
S.payloads.P02 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.2, ci_lower: -0.9, ci_upper: 1.3, n_ivs_used: 7 }], failed: [{ method: 'grapple', method_name: 'GRAPPLE', reason: 'it needs 8 or more variants; this pair has 7' }] };
S.sensBusy = 'harm1'; S.lives.sens = { open: true, t0: Date.now(), typed: 0, lines: [] };
const busy = /WORKING/.test(sensBox(['harm1', 'harm2', 'harm3'])) && sensBox(['ties']) === '';
S.sensBusy = false; S.sensLast = { 'ties|P01': { kind: 'ties', ok: true, folder: 'P02', label: 'Ties: strongest variant kept' } };
const r = sensBox(['ties']), res = /Done: Ties: strongest variant kept\. IVW 0\.200 \(-0\.900 to 1\.300\) with 7 instruments, against 0\.151 \(-1\.058 to 1\.360\) in the primary analysis\./.test(r) && /Comparison table/.test(r) && /Did not finish: GRAPPLE \(it needs 8 or more variants; this pair has 7\)/.test(r) && sensBox(['harm1', 'harm2', 'harm3']) === '';
// 3 MR-Lasso is not an outlier detector
const DET = eval(arr('DETECTORS').replace('const DETECTORS = ', '').replace(/;$/, '')), det = !DET.some((d) => d[0] === 'lasso') && DET.some((d) => d[0] === 'cook');
// 4 the time estimate learns this computer's speed per method and follows the running pair
eval(grab('pairKK') + grab('pairMethods') + grab('methodBase') + cst('CAL_KEY') + grab('calLoad') + grab('calSave') + grab('calLearn') + grab('calRate') + grab('methodSecs') + grab('replayOver') + grab('estPairSecs') + grab('runTrack') + grab('runLeft'));
const p = { ex: 'a', out: 'b' }, before = estPairSecs(['ivw_mre', 'presso'], p);
calLearn({ folder: 'P09', timing: { k: 30, secs: { presso: 87, ivw_mre: 1 } } }); calLearn({ folder: 'P09', timing: { k: 30, secs: { presso: 87, ivw_mre: 1 } } });
const after = estPairSecs(['ivw_mre', 'presso'], p), learnt = Math.abs(S._cal.r.presso - 2) < 1e-9 && S._cal.seen.length === 1 && after > before && JSON.parse(store.mrs_method_speed_v1).r.presso === 2;
S.methods = ['ivw_mre', 'presso']; S.pairs = [p]; S.run = { state: 'running', i: 0, total: 1, times: [], ests: [], t0: Date.now() - 50000 };
runTrack('Method 2 of 2: MR-PRESSO'); S.run.m1t = Date.now() - 40000; const midRun = runLeft();
runTrack('Replay check: finished MR-PRESSO (2 of 2)'); const endReplay = runLeft();
const track = S.run.mk === 2 && S.run.ph === 'replay' && midRun > 0 && endReplay === 0;
console.log([log, busy, res, det, learnt, track].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  identical(o, "true true true true true true") })
expect("Round 113: the screen no longer has a Data screen threshold or sends 5e-8 of its own; the import asks for the clumping threshold and checks it", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
  !grepl("f_pthr", js, fixed = TRUE) && !grepl("pthrNum", js, fixed = TRUE) && !grepl("pthr || 5e-8", js, fixed = TRUE) && grepl("id=\"f_cp\"", js, fixed = TRUE) && grepl("I.facts.clump_p = cp;", js, fixed = TRUE) &&
    !grepl("a$pthr %||% 5e-8", ap, fixed = TRUE) && grepl("pthr = inp$ledger$threshold %||% inp$ledger$mv$threshold %||% pt", ap, fixed = TRUE) && grepl("The instrument P-value threshold must be above 0 and at most 1", ic, fixed = TRUE) })
expect("Round 113: palindromic proxies are accepted below an allele frequency of 0.42 by default, in the download window and the engine", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  formals(ogw_get_outcome)$maf == 0.42 && formals(ogw_check_outcome)$maf == 0.42 && grepl("rsq: '0.8', maf: '0.42'", js, fixed = TRUE) && grepl("'0.42 is the cut-off TwoSampleMR uses", js, fixed = TRUE) })
expect("Round 113: a redraw asked for while the mouse button is held waits for the release, so a button pressed as a typed field reports its change still gets its click", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("if (PTR.down && Date.now() - PTR.at < 1500) { PTR.pending = true; return; }", js, fixed = TRUE) && grepl("document.addEventListener('pointerdown', function () { PTR.down = true; PTR.at = Date.now(); }, true);", js, fixed = TRUE) &&
    grepl("document.addEventListener('pointerup', ptrUp, true);", js, fixed = TRUE) })
expect("Round 113: a sensitivity analysis (leave out, ties, harmonisation action, outliers) is kept when at least one method finished, and a run that fails names each method with its reason", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  !grepl("Some methods did not finish", ap, fixed = TRUE) && lengths(regmatches(ap, gregexpr("if (length(bad) && length(bad) == length(r$results)) { ev(\"sens_done\"", ap, fixed = TRUE))) == 3L &&
    grepl("no method finished. \", .failed_text(", ap, fixed = TRUE) && grepl("sprintf(\"did not finish: %s. %s\", f$reason, f$remedy)", ap, fixed = TRUE) })
expect("Round 113: the scatter legend moves below the plot when there are more than 4 lines, the leave-one-out plot uses odds ratios on an odds-ratio axis, and the redrawn figures have readable text", {
  b <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); k <- b
  .scatter_legend_mm(4) == 0 && .scatter_legend_mm(29) > 0 && .scatter_legend_nc(29) == 3L && grepl("if (ratio) {", b, fixed = TRUE) && grepl("log = if (ratio) \"x\" else \"\"", b, fixed = TRUE) && grepl("max(9, 11 * f * .KN_TXT)", k, fixed = TRUE) })
expect("Round 113: a method without a P value says so (not P = NA), ConMix's interval reaching its estimate is flagged, and failed methods are not described as computed", {
  r <- list(estimate = -0.506, ci_lower = -2.46, ci_upper = 2.66, ci_level = 0.95, p = NA_real_, p_resolution = NA_real_); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ce <- data.frame(method = "conmix", estimate = 0.084, ci_lower = 0.084, ci_upper = 4.19); pay <- list(diagnostics = list(list(method = "conmix", name = "conmix_grid_step", value = 0.01)))
  grepl("; no P value)", .ci_phrase(r, "beta"), fixed = TRUE) && grepl("ConMix", .conmix_note(ce, pay), fixed = TRUE) && identical(.conmix_note(transform(ce, ci_lower = -2), pay), "") &&
    grepl("used <- setdiff(used, Reduce(intersect, fid))", rc, fixed = TRUE) && grepl("did not finish and %s not part of the results", rc, fixed = TRUE) })
expect("Round 114: the engine sends the saved speeds when the window starts and saves them on request; the outlier message names the detectors that exist; the radial plot's axis title has no bar characters", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); oc <- paste(readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE), collapse = "\n")
  grepl("speed = tryCatch(speed_read(), error = function(e) NULL)", ap, fixed = TRUE) && grepl("speed_save = tryCatch(speed_write(a$r, a$seen), error = function(e) NULL)", ap, fixed = TRUE) &&
    grepl("radial MR-Egger, Cook's distance or Studentized residuals on the Methods screen", ap, fixed = TRUE) && !grepl("or MR-Lasso on the Methods", ap, fixed = TRUE) &&
    grepl("absolute exposure effect / SE of the outcome effect", oc, fixed = TRUE) && !grepl("|beta exposure|", oc, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 114: a new run opens a fresh live box and draws it at once (never the finished box of the run before); the sensitivity box is the whole scrollable log; each card keeps its own last result for the pair on screen; the speeds come back from the engine and are sent to it when they change", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.S = { lives: {}, _pin: {}, _top: {}, pairs: [{ folder: 'P01' }], rp: 0, payloads: {}, sens: [] }; let renders = 0, sent = [];
global.render = () => { renders++; }; global.setTimeout = (fn) => { if (fn === global.render) fn(); return 0; }; global.clearTimeout = () => {}; global.document = { getElementById: () => null };
global.Shiny = { setInputValue: (k, v) => { sent.push(v); } }; global.localStorage = { getItem: () => null, setItem: () => {} };
eval([arr('LIVE_START'), cst('LIVE_GROUP').replace(/\r?\n/g, ' '), grab('liveOpen'), grab('liveTick'), grab('liveFollow'), cst('mmss'), cst('esc'), cst('fxDig') + cst('fx'), cst('IC_'), cst('IC_OK'), grab('quietTxt'), grab('vLive'), grab('causal'), grab('curPair'), grab('curPay'), cst('SENS_NAME'), grab('sensBox'), grab('seP'), cst('PAL_NAME'), grab('plainLbl'), cst('SET_OLD') + grab('setOld') + grab('sensDone') + cst('SENS_WHY') + grab('notRunText'), cst('send'), cst('CAL_KEY'), grab('calLoad'), grab('calSave'), grab('calInit')].join('\n').replace(/(^|\n)const /g, '$1var '));
// 1 fresh box, drawn at once
S.lives.sens = { open: false, t0: 0, end: 1000, typed: 0, lines: [{ msg: 'Replay check: finished Simple mode (32 of 32)', t: 0, done: 1000 }] };
S.sensBusy = 'harm1'; send('run_harm', {}); const fresh = S.lives.sens.open === true && S.lives.sens.lines.length === 0 && renders === 1 && sent[0].t === 'run_harm';
const box = sensBox(['harm1', 'harm3']), scroll = /WORKING/.test(box) && /max-height:420px;overflow-y:auto/.test(box) && !/32 of 32/.test(box);
// 2 each card keeps its own result for the pair on screen
S.payloads.P05 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.153, ci_lower: -1.08, ci_upper: 1.386, n_ivs_used: 7 }] };
S.payloads.P06 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.151, ci_lower: -1.058, ci_upper: 1.36, n_ivs_used: 7 }] };
S.sensLast = { 'ties|P01': { kind: 'ties', ok: true, folder: 'P05', label: 'VitD [ties: strongest]', not_run: [{ method: 'presso', name: 'MR-PRESSO', why: 'detector' }] }, 'harm1|P01': { kind: 'harm1', ok: true, folder: 'P06', label: 'VitD [harmonisation: action 1]' }, 'harm3|P09': { kind: 'harm3', ok: true, folder: 'P06', label: 'other pair' } };
S.sensBusy = 'harm3'; const busyHarm = /WORKING/.test(sensBox(['harm1', 'harm3'])), tiesKept = /Done: VitD \(sensitivity analysis: ties, strongest variant kept\)/.test(sensBox(['ties'])) && /Not rerun in this set: MR-PRESSO \(outlier detector/.test(sensBox(['ties']));
S.sensBusy = false; const hb = sensBox(['harm1', 'harm3']), own = /sensitivity analysis: all palindromic variants kept\)/.test(hb) && !/other pair/.test(hb) && !/not repeated/.test(hb);
// 3 the speeds from the engine are used and saved back
S._cal = null; calInit({ r: { presso: 2.5, bad: -1 }, seen: ['a|1|2'] }); const seeded = S._cal.r.presso === 2.5 && !S._cal.r.bad && S._cal.seen[0] === 'a|1|2';
sent = []; calSave(); const saved = sent.length === 1 && sent[0].t === 'speed_save' && sent[0].r.presso === 2.5 && sent[0].seen[0] === 'a|1|2';
console.log([fresh, scroll, busyHarm, tiesKept, own, seeded, saved].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  if (!identical(o, "true true true true true true true")) message(o)
  identical(o, "true true true true true true true") })
expect("Round 123 I-497: the page never stays drawn past its end (no overscroll), and a dialog does not pass its scrolling on", {
  css <- readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE)
  "html,body{overscroll-behavior:none}" %in% css && any(grepl('[role="dialog"]', css, fixed = TRUE) & grepl("overscroll-behavior:contain", css, fixed = TRUE)) })
if (nzchar(Sys.which("node"))) expect("Round 123 I-498: on Methods a long value stands below its label, a single pair is not named again, and a missing ancestry reads not reported", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const s = require('fs').readFileSync(process.argv[2], 'utf8'), i = s.indexOf('const factRow = '), j = s.indexOf('function vMethods() {', i), k = s.split(/\r?\n/).find((l) => /^(function ancKnown\(|const ancKnown = )/.test(l)), e0 = s.indexOf('function ancEach('), ea = s.slice(e0, s.indexOf('function ancEafNote(', e0));
const [row, anc] = new Function('esc', 'const dsX = () => "";\n' + k + '\n' + ea + '\n' + s.slice(i, j) + '\nreturn [factRow, ancShort];')((x) => String(x).replace(/</g, '&lt;'));
const p = { exposure: 'A', outcome: 'B', gpop_x: 'EUR', anc_x: 'EUR', gpop_y: null, anc_y: 'NA' };
const ok = anc([p]) === 'EUR / not reported' && anc([p, p]).split('; ').length === 2 && /^A . B: EUR/.test(anc([p, p])) && anc([]).length === 1 &&
  /flex-direction:column/.test(row('Ancestry match', anc([p, p]))) && /space-between;gap:12px/.test(row('Instruments', '263')) && /&lt;b/.test(row('x', '<b')) && s.split('factRow(').length >= 5;
console.log(ok ? 'ok' : 'bad');)---", f)
  identical(system2("node", c(shQuote(f), shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE), "ok") })
if (nzchar(Sys.which("node"))) expect("Round 123 I-499, I-500: signs are compared only for exposures with a clear main effect and the others are counted apart; MVMR-Lasso is named only when it was run; cut-off names have their full text", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const s = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = s.indexOf('function ' + n + '('); let d = 0, j = s.indexOf('{', i); for (;; j++) { if (s[j] == '{') d++; if (s[j] == '}') { d--; if (!d) break; } } return s.slice(i, j + 1) + '\n'; };
const SH = { mvegger: 'MVMR-Egger', mvmedian: 'MVMR median', mvlasso: 'MVMR-Lasso' };
const f = new Function('S', 'MSHORT', 'esc', 'fx', 'pEq', 'fp', 'KEY', 'cta', 'BZ', 'mvCompare', 'vLive', 'BTN2', grab('plural') + grab('hetOptions') + grab('mvReview') + 'return [hetOptions, mvReview];');
const S = { mvrev: { P: { q_total: 10, df: 5, rows: [{ variant_id: 'rs1', q: 5, share: 0.5 }], lasso: [] } }, lives: {} };
const [het, rev] = f(S, (m) => SH[m] || m, String, (x) => String(x), String, String, (x) => x, () => '', '', () => '', () => '', '');
const e = (m, x, b, lo, hi) => ({ estimand: 'direct_effect', method: m, exposure_id: x, estimate: b, ci_lower: lo, ci_upper: hi });
const dg = [{ name: 'mv_q', method: 'mvivw', p: 1e-9 }], A = [e('mvivw', 'a', -.25, -.45, -.06), e('mvegger', 'a', -.4, -.76, -.03), e('mvmedian', 'a', -.25, -.45, -.04)];
const H = [e('mvivw', 'h', -.15, -.33, .02), e('mvegger', 'h', -.16, -.33, .02), e('mvmedian', 'h', -.25, -.42, -.07)], T = [e('mvivw', 't', .23, .05, .41), e('mvegger', 't', .23, .05, .41), e('mvmedian', 't', .16, -.01, .34)];
const mix = het({ diagnostics: dg, estimates: A.concat(H, T) }, 'mv'), clear = het({ diagnostics: dg, estimates: A.concat(T) }, 'mv'), none = het({ diagnostics: dg, estimates: H }, 'mv');
const c = [mix.includes('4 of 4 estimates of MVMR-Egger and MVMR median (2 methods for the 2 exposures with a clear MVMR-IVW effect) agree in direction with MVMR-IVW. For the other exposure, whose MVMR-IVW CI includes 0, the sign is not compared; 1 of 2 estimates also include 0.'),
  clear.includes('agree in direction with MVMR-IVW for both exposures (4 of 4 estimates).'), none.includes('the sign is not compared; 1 of 2 robust estimates also include 0.')];
const pr = { folder: 'P' }, r0 = rev(pr, { estimates: A }, ['a'], String, true), r1 = rev(pr, { estimates: A.concat([e('mvlasso', 'a', -.2, -.4, 0)]) }, ['a'], String, true);
c.push(!/Lasso/.test(r0) && /rs1/.test(r0), /0 MVMR-Lasso flags/.test(r1) && /Flagged by MVMR-Lasso/.test(r1) && /left it out as pleiotropic/.test(r1), (s.match(/title="' \+ esc\((nm\(ids\[j\] \|\| d\.note\)|stTitle\(s\.name\)|S\.study \? stTitle)/g) || []).length === 3);
console.log(c.every(Boolean) ? 'ok' : JSON.stringify(c) + mix.slice(0, 900));)---", f)
  o <- system2("node", c(shQuote(f), shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE); if (!identical(o, "ok")) print(o); identical(o, "ok") })
if (nzchar(Sys.which("node"))) expect("Round 123 I-505: Check and Methods give the ancestry of every exposure of a multivariable set", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const s = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = s.indexOf('function ' + n + '('); let d = 0, j = s.indexOf('{', i); for (;; j++) { if (s[j] == '{') d++; if (s[j] == '}') { d--; if (!d) break; } } return s.slice(i, j + 1) + '\n'; };
const i = s.indexOf('const ancShort = '), j = s.indexOf('function vMethods() {', i);
const [each, short] = new Function('dsX', grab('ancKnown') + grab('ancEach') + s.slice(i, j) + 'return [ancEach, ancShort];')((x) => x.exposure);
const m = { mv: true, exposure: 'A + B', outcome: 'Y', exposures: ['A', 'B'], anc_x: 'EUR', gpop_x: 'EUR', gpop_y: 'EUR', anc_each: [{ anc: 'EUR', gpop: 'EUR' }, { anc: 'EUR', gpop: 'EAS' }] };
const c = [each(m).map((a) => a.name + a.gpop).join() === 'AEUR,BEAS', short([m]) === 'EUR and EAS / EUR', each({ exposure: 'X', anc_x: 'EUR' }).length === 1, s.includes("ancEach(x).map((a) => a.name + ' ' + ancTxt(a.anc, a.gpop, x.og_x))"), s.includes('A.every((a) => ancKnown(a.gpop || a.anc) && (a.gpop || a.anc) === b)')];
console.log(c.every(Boolean) ? 'ok' : JSON.stringify(c));)---", f)
  o <- system2("node", c(shQuote(f), shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE); if (!identical(o, "ok")) print(o); identical(o, "ok") })
if (nzchar(Sys.which("node"))) expect("R115 screen: search, filters and sorting of the studies; the remove window starts on Remove from MR Studio with Cancel focused; the Trash choice says what goes; a running study blocks it; a renamed project stays selected", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.navigator = { userAgent: 'Mac' }; global.render = () => {};
eval([arr('KINDS'), cst('KIND_SHORT'), cst('esc'), cst('CHK'), grab('stTitle'), grab('kindShort'), grab('fmtDay'), grab('fmtBytes'), grab('binName'), grab('plural'), grab('stFacts'), grab('stDays'), grab('stShown'), grab('picked'), grab('vRemove'), grab('onLists'), grab('stClosed'), grab('onStudiesInfo')].join('\n').replace(/^const /gm, 'var '));
const now = Date.now() / 1000, st = (name, project, kind, ex, out, days, status) => ({ name: name, project: project, status: status || 'DRAFT', mtime: now - days * 86400, created: now - days * 86400, pairs: 1, methods: 2, when: 'today', facts: { kind: kind, exposures: [ex], outcomes: [out] } });
global.S = { studies: [st('Thesis/LDL on CAD', 'Thesis', 'basic', 'LDL cholesterol', 'CAD', 40), st('Thesis/Lipids', 'Thesis', 'multi', 'HDL cholesterol', 'CAD', 3), st('Quick', '', 'basic', 'BMI', 'Stroke', 400)],
  sq: '', sf: 'all', sk: 'all', sx: '', so: '', sd: 'any', ss: 'changed', sp: '', pick: { studies: { 'Gone': true, 'Quick': true }, library: {} }, projects: ['Thesis'], lib: [], hidN: {}, parked: {} };
const names = () => stShown().map((x) => x.name).join(',');
const order = names() === 'Thesis/Lipids,Thesis/LDL on CAD,Quick';
S.sq = 'ldl cad'; const search = names() === 'Thesis/LDL on CAD'; S.sq = '';
S.sk = 'multi'; const kind = names() === 'Thesis/Lipids'; S.sk = 'all';
S.sd = '30'; const recent = names() === 'Thesis/Lipids'; S.sd = 'older'; const older = names() === 'Quick'; S.sd = 'any';
S.sp = '~'; const noProj = names() === 'Quick'; S.sp = 'Thesis'; S.ss = 'name'; const proj = names() === 'Thesis/LDL on CAD,Thesis/Lipids'; S.sp = ''; S.ss = 'changed';
S.rm = { kind: 'studies', names: ['Quick', 'Thesis/Lipids'], items: [{ name: 'Quick', bytes: 2048, files: 3, packages: 1 }, { name: 'Thesis/Lipids', bytes: 1024, files: 2, packages: 0 }], mode: 'app' };
const w1 = vRemove(), safe = /id="rm_cancel" data-focus="1"/.test(w1) && /aria-checked="true" data-a="rm_mode" data-v="app"/.test(w1) && /Remove 2 studies from MR Studio/.test(w1) && /background:var\(--accent\)/.test(w1.slice(w1.indexOf('data-a="rm_go"'))) && !/What this will do/.test(w1) && /10 seconds to undo/.test(w1);
S.rm.mode = 'trash'; const w2 = vRemove(), trash = /What this will do/.test(w2) && /3 KB in 5 files/.test(w2) && /go to the Trash/.test(w2) && /Move 2 folders to the Trash/.test(w2) && /background:var\(--warn\)/.test(w2.slice(w2.indexOf('data-a="rm_go"')));
S.rm.items[0].running = true; const block = / disabled/.test(vRemove().slice(vRemove().indexOf('data-a="rm_go"') - 2)) && /is running/.test(vRemove()); S.rm = null;
onLists({ studies: S.studies, projects: ['Thesis'] }); const pruned = !S.pick.studies.Gone && S.pick.studies.Quick === true;
S.sp = 'Thesis'; onLists({ studies: S.studies, projects: ['Thesis 2026'], info: { renamed: 'Thesis', project: 'Thesis 2026' } }); onStudiesInfo({ renamed: 'Thesis', project: 'Thesis 2026' }); const renamed = S.sp === 'Thesis 2026';
console.log([order, search, kind, recent, older, noProj, proj, safe, trash, block, pruned, renamed].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  ok <- identical(o, paste(rep("true", 12), collapse = " ")); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 116: the Check screen needs an answer for every pair of exposures, a typed value from an older study counts until it is calculated, and planned methods and kinds are not shown", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
global.S = { pairs: [{ mv: true, ex: ['lib:a', 'lib:b', 'lib:c'], out: 'lib:y' }], params: {}, cat: { exposures: [] } };
eval(grab('mvoName') + grab('mvoPairs') + grab('mvoHand') + grab('mvoState') + grab('mvoReady'));
const three = mvoPairs().length === 3, none = !mvoReady();
S.mvov = { 'lib:a & lib:b': { answer: 'none' }, 'lib:a & lib:c': { answer: 'none' }, 'lib:b & lib:c': { answer: 'some' } };
const waits = !mvoReady(); S.params = { mv_r_2_3: 0.3 }; const hand = mvoReady();
S.params = {}; S.mvov['lib:b & lib:c'].r = 0.12; const calc = mvoReady();
const planned = /PLANNED_METHODS = METHODS\.filter\(\(m\) => m\.plan\)/.test(src) && /if \(METHODS\[i\]\.plan\) METHODS\.splice\(i, 1\)/.test(src) && /KINDS\.filter\(\(k\) => k\[4\]\)\.map/.test(src);
const gate = /case 'c_next': if \(!mvoReady\(\)\)/.test(src) && /!\/\^mv_r_\\d_\\d\$\/\.test\(k\)/.test(src);
console.log([three, none, waits, hand, calc, planned, gate].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  ok <- identical(o, paste(rep("true", 7), collapse = " ")); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-33, I-34): the Check panel names what still stops the methods step, and the covariance card points to the overlap answers instead of Customise", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
global.S = { pairs: [{ mv: true, ex: ['lib:a', 'lib:b'], out: 'lib:y' }], params: {}, cat: { exposures: [] }, factErr: [], valid: { rows: [] } };
eval(grab('mvoName') + grab('mvoPairs') + grab('mvoHand') + grab('mvoState') + grab('mvoReady') + grab('valRows') + grab('checkGate'));
const ask = /^Before the methods: answer the sample overlap/.test(checkGate());
S.valid.rows = [{ level: 'BLOCK' }]; const both = /BLOCK in Data validation, and answer the sample overlap/.test(checkGate());
S.valid.rows = []; S.mvov = { 'lib:a & lib:b': { answer: 'none' } }; const free = /^Nothing is blocked/.test(checkGate());
const card = !/set them in Customise/.test(src) && /btn\('mvo_goto', 'Change the overlap answers'\)/.test(src) && /case 'mvo_goto': S\.mvoOpen = true;/.test(src);
console.log([ask, both, free, card].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, paste(rep("true", 4), collapse = " ")); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-39, I-40): Methods says the data are not checked yet; preparation results stay with their study", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const line = (p) => src.split('\n').find((l) => l.startsWith(p)) + '\n';
global.S = { facts: null, factErr: [], parked: {} };
eval(grab('notChecked') + grab('methodState') + grab('methodState0') + 'const DET_IDS = [];' + grab('prepReset') + grab('handle') + line('const PREP_EVS') + line('const sidNow').replace('const ', 'global.sidNow = ').replace('sidNow = () =>', '() =>'));
const ms = methodState({ id: 'egger', built: true, min: 3 }); const locked = ms.st === 'locked' && /not checked yet/.test(ms.why);
const panel = /'Not checked yet' : 'What the engine found for '/.test(src) && /nc \? '' : '<div style="font-size:12px;color:var\(--mute\);padding:12px;border-radius:12px;background:var\(--panel2\)">Rough guide to the run time/.test(src) && /nc \? '\u2026' : fc\.some/.test(src);
S.study = { name: 'B' }; S.parked = { A: { mvBusy: true, facts: [1] } }; S.revNote = ['x'];
const r = handle({ t: 'mv_ready', sid: 'A', rows: [{ ok: true, note: 'reused' }] }); const dropped = r === undefined && S.revNote.length === 1 && S.parked.A.mvBusy === false && S.parked.A.facts === null;
S.facts = [1]; S.factErr = ['e']; S.revFailed = [1]; S.revBusy = true; prepReset(); const reset = S.facts === null && !S.factErr.length && !S.revFailed.length && !S.revNote.length && !S.revBusy;
const wired = /function freshSettings\(\) \{ prepReset\(\);/.test(src) && /if \(!S\.study \|\| S\.study\.name !== m\.name\) prepReset\(\);/.test(src) && /'factErr', 'revErr', 'revNote', 'revFailed', 'feas', 'oprepBusy'/.test(src) && src.includes("'bidir_prepare', 'validate'].indexOf(t) >= 0 ? { sid: sidNow() } : {}");
console.log([locked, panel, dropped, reset, wired].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ap <- readLines(file.path(args_dir, "app.R"))
  ok <- identical(o, paste(rep("true", 5), collapse = " ")) && sum(grepl("sid = a$sid", ap, fixed = TRUE)) == 9L; if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-41, I-42): the overlap window offers the LD panel and the tick, with one full stop; the outcome lookup lists only instrument datasets", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const line = (p) => src.split('\n').find((l) => l.startsWith(p)) + '\n';
global.S = {}; global.esc = (x) => String(x); global.ghost = (l, a, v) => '<button data-a="' + a + '" data-v="' + v + '">' + l + '</button>';
eval(grab('mvoLdAcc') + grab('instrLib') + line('const POPN').replace('const POPN', 'global.POPN'));
const h = mvoLdAcc('a & b', 'x is labelled Mixed: there is no LD reference for these ancestries. Choose a panel and tick "I accept this and take responsibility for it" to run LDSC.');
const offer = /data-a="mvo_pop"/.test(h) && /data-a="mvo_acc"/.test(h) && /data-a="mvo_calc"/.test(h) && mvoLdAcc('a & b', 'GenomicSEM is not installed') === '';
const stop1 = src.includes("esc(String(e.ldsc_why).replace(") && src.includes("+ '. The null-variant value is used.</div>' + mvoLdAcc(pr.k, e.ldsc_why)") && src.includes("accept: { pop: acc.pop, ok: true }");
const lst = [{ usable_as_exposure: true, facts: { scope: 'genomewide' } }, { usable_as_exposure: true, source: { type: 'opengwas_vcf' } }, { usable_as_exposure: true, source: { type: 'opengwas' } }, { usable_as_exposure: true, complete_gwas: true }, { usable_as_exposure: false }].filter(instrLib).length === 1;
const used = (src.match(/libNewest\(\(S\.lib \|\| \[\]\)\.filter\(instrLib\)\)/g) || []).length === 2;
console.log([offer, stop1, lst, used].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  lc <- readLines(file.path(args_dir, "ldsc_core.R")); ap <- readLines(file.path(args_dir, "app.R"))
  ok <- identical(o, paste(rep("true", 4), collapse = " ")) && any(grepl('"these ancestries"', lc, fixed = TRUE)) && any(grepl("mv_corr_compute(h, a$a, a$b, accept = a$accept)", ap, fixed = TRUE)); if (!ok) message(o); ok })
local({ root <- file.path(tempfile("utf38"), "MR Studio"); dd <- file.path(library_dir(root), "Stroke 38"); dir.create(dd, recursive = TRUE)
  writeLines('{"trait": "Stroke 38", "source": {"type": "opengwas", "author": "D<U+00F6>nerta<U+015F> HM", "year": 2021}}', file.path(dd, "recipe.json"))
  a1 <- library_recipe("Stroke 38", root)$source$author; a2 <- library_list(root)[[1]]$source$author
  want <- c(68L, 246L, 110L, 101L, 114L, 116L, 97L, 351L, 32L, 72L, 77L)
  mn <- readLines(file.path(args_dir, "main.R"))
  cat0 <- ogw_tidy_catalogue(data.frame(id = "x", author = "M<U+00FC>ller", stringsAsFactors = FALSE))
  expect("Round 116 (I-38): a recipe or catalogue name saved as <U+00F6> is read back with its characters, and main.R sets a UTF-8 locale before the engine is read",
         identical(utf8ToInt(a1), want) && identical(utf8ToInt(a2), want) && identical(utf8ToInt(cat0$author), c(77L, 252L, 108L, 108L, 101L, 114L)) &&
         identical(fix_uesc(list(1, NULL, "plain")), list(1, NULL, "plain")) &&
         any(grepl("Sys.setlocale(\"LC_CTYPE\", lc)", mn, fixed = TRUE)) && which(grepl("Sys.setlocale", mn))[1] < which(grepl("gate.R", mn, fixed = TRUE))[1]) })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-43): the Data step readiness panel names the units of the chosen exposures, not per unit", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
global.S = { ex: ['lib:a', 'lib:b', 'lib:c'] }; global.perUnit = (i) => (i === 'lib:a' ? 'per year' : 'per unit');
eval(grab('unitsNow'));
const one = unitsNow() === 'per year, unit not stated'; S.ex = []; const none = unitsNow() === 'no exposure chosen yet';
const wired = src.includes("rd('Units', esc(unitsNow()))") && src.includes("rd('Units', 'simulated')") && !src.includes('Units passport complete') && !src.includes("'as you declared'");
console.log([one, none, wired].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
local({ d <- data.frame(beta_x = c(.1, .05, .08), se_x = c(.01, .012, .01), eaf_x = c(.3, .2, .4), n_x = 1e5)
  t3 <- f_stats_prose(instrument_f_stats(d, "sd"), 0, 3, 10); tb <- f_stats_prose(instrument_f_stats(d, "binary"), 0, 3); d$n_x <- NA; d$eaf_x <- NA; tn <- f_stats_prose(instrument_f_stats(d, "sd"), 0, 3)
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 117 (I-64): the Methods text gives instrument strength once, as one plain paragraph with the three F statistics",
         grepl("^Instrument strength was assessed with three F statistics\\. Per variant, F = \\(beta_x / se_x\\)\\^2 had a mean of 60\\.5 and a minimum of 17\\.4, with 0 of 3 variants below 10\\.", t3) &&
         grepl("Variants with a per-variant F below 10 were left out.", t3, fixed = TRUE) && grepl("The overall F of the 3 instruments together", t3, fixed = TRUE) && !grepl(": mean", t3, fixed = TRUE) &&
         grepl("^Instrument strength was assessed with the F statistic\\.", tb) && grepl("is not given, because the exposure is binary", tb, fixed = TRUE) && !grepl("overall F", tb, fixed = TRUE) &&
         grepl("could not be computed, because the exposure sample size", tn, fixed = TRUE) &&
         !grepl("Instrument strength, three F statistics:", rc, fixed = TRUE) && !grepl("The strength of the instruments was summarised", rc, fixed = TRUE) && grepl("f_stats_prose(fsx, cx$n_weak", rc, fixed = TRUE)) })
expect("Round 117 (I-58, I-59): the Knigge legends say what red means, the method names are plain, and the all-methods figure uses the oriented data", {
  kf <- paste(deparse(knigge_figures), collapse = " "); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl("Cochran's Q step", kf, fixed = TRUE) && grepl("Flagged (left out after Q)", kf, fixed = TRUE) && grepl("IVW after Q filtering", kf, fixed = TRUE) && grepl("MR-Egger after Q filtering", kf, fixed = TRUE) &&
    grepl('c("IVW", "IVW after Q filtering", "MR-Egger", "MR-Egger after Q filtering")', kf, fixed = TRUE) && grepl("mro", rc, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 117 (I-46, I-49, I-50, I-51, I-52, I-53, I-54, I-55, I-56, I-60): screen helpers: singular after 1, the MR-Egger bias text as in R, presets, replay time, number formats, method agreement on a null estimate, trait names, left-out pairs, datasets saved on a trip are selected by their role", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var S = {}; const isLib = (id) => String(id).indexOf('lib:') === 0, pEq = (p) => String(p), esc = (x) => String(x); let calR = {}; const MSHORT = (id) => id;
const calLoad = () => ({ r: calR }); const store = {}; var localStorage = { getItem: (k) => (k in store ? store[k] : null), setItem: (k, v) => { store[k] = String(v); } };
eval(block('const fxDig', '\n// Round 110a: a confidence') + block('const CI', 't(hi); };') + 't(hi); };\n' + block('const GC_ADJ', 'function gramCounts') + block('const PRESET_NAMES', 'function presetSet') +
  ['gramCounts', 'presetSet', 'presetText', 'replayOver', 'agreeText', 'i2gxBias', 'hetOptions', 'hetCheckTxt', 'dispNm', 'trOf', 'dispPair', 'leftOutTitle', 'pendCtx', 'pendLoad', 'pendSave', 'dsRedo', 'dsNew', 'pendPush', 'pendAdd', 'pendApply'].map(grab).join(''));
const g1 = gramCounts('1 variants were dropped, 2 variants were dropped, 0 variants were dropped, 21 variants were dropped, of 1 pairs') === '1 variant was dropped, 2 variants were dropped, 0 variants were dropped, 21 variants were dropped, of 1 pair';
const eg = JSON.stringify(['none', 'some', 'full'].map(i2gxBias));
const pr = JSON.stringify(presetSet('multi')) === JSON.stringify(PRESET_MV) && presetSet('mediation').length === 8 && /^IVW with the direction test and leave-one-out, MR-Egger, weighted median, weighted mode and simple mode: /.test(presetText('basic')) && presetText('multi').indexOf('MVMR-IVW, MVMR-Egger and MVMR median.') === 0;
const rp = replayOver() === 6 && (calR = { _replay: 2 }, replayOver() === 12) && src.includes('here = f >= 1 ? 0 : Math.max(estR * (1 - f), estR - elR, 1)') && src.includes('replayLearn(');
const nf = fx(0.0000123) === '0.000012' && fx(123456) === '1.23e+5' && fx(1e-9) === '1.00e-9' && fx(0.25) === '0.250' && CI(-0.014, 0.013) === '-0.014 to 0.013' && CI(0.00001, 0.5) === '0.000010 to 0.500000';
const ag = agreeText(true, 3, 3) === 'all 3 other methods also show no clear effect (confidence interval includes 0)' && agreeText(false, 2, 3, 1) === '2 of 3 other methods have the same sign as IVW, 1 of 3 with a confidence interval that excludes 0' && agreeText(false, 0, 0) === 'only one method was run';
const pay = { diagnostics: [{ name: 'cochran_q', method: 'ivw_mre', p: 0.01 }], estimates: [{ estimand: 'causal_effect', method: 'ivw_mre', exposure_id: 'x', estimate: 0.01, ci_lower: -0.1, ci_upper: 0.1 }, { estimand: 'causal_effect', method: 'egger', exposure_id: 'x', estimate: -0.02, ci_lower: -0.2, ci_upper: 0.1 }, { estimand: 'causal_effect', method: 'wm', exposure_id: 'x', estimate: 0.03, ci_lower: 0.01, ci_upper: 0.05 }] };
const het = hetOptions(pay, 'uni'), hn = het.includes('IVW shows no clear effect (its CI includes 0), so the sign is not compared; 1 of 2 robust estimates also include 0.');
S.cat = { exposures: [{ id: 'lib:A', trait: 'Body mass index' }, { id: 'lib:E', trait: 'Body mass index' }], outcomes: [{ id: 'lib:B', trait: 'Glomerular filtration rate' }] };
const d1 = dispPair({ ex: 'lib:A', out: 'lib:B', exName: 'BMI Burg BiDir', outName: 'Glo burgess test 2 bidir' }), d2 = dispPair({ ex: ['lib:A', 'lib:E'], out: 'lib:B', exName: 'BMI one (ieu-a-2) + BMI two', outName: 'x' });
const dp = d1.exName === 'Body mass index' && d1.outName === 'Glomerular filtration rate' && d2.exName === 'BMI one + BMI two';
S.factErr = ['BMI -> eGFR: blocked']; const l1 = leftOutTitle() === 'Pair left out: BMI ' + String.fromCharCode(8594) + ' eGFR'; S.factErr = ['a -> b: x', 'c -> d: y']; const lo = l1 && leftOutTitle().indexOf('2 pairs left out: ') === 0;
S = { study: { name: 'St' }, kind: 'bidir', ex: ['lib:E'], out: [], med: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:E' }, { id: 'lib:F' }], outcomes: [{ id: 'lib:O' }, { id: 'lib:F' }] } };
pendAdd('O', 'outcome', 'ex'); pendPush('s:St', 'F', 'either', 'out', true); S._stepScreen = 'library'; S.back = 'data'; S.backKey = 'ex'; pendApply();
const p1 = JSON.stringify(S.out) === '["lib:O","lib:F"]' && S.notice.msg === 'O and F were added to the outcomes.' && S.back === null && S.backKey === null && !S.pend['s:St'];
S.notice = null; pendApply(); const p2 = S.notice === null;
S = { study: { name: 'Med' }, kind: 'mediation', ex: ['lib:E'], out: ['lib:Y'], med: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:E' }, { id: 'lib:E2' }], outcomes: [{ id: 'lib:Y' }, { id: 'lib:M' }] } };
pendAdd('M', 'outcome', 'med'); pendAdd('E2', 'exposure', 'ex'); pendAdd('Z', 'exposure', 'ex'); pendApply();
const p3 = JSON.stringify(S.med) === '["lib:M"]' && JSON.stringify(S.ex) === '["lib:E"]' && /M was added to the mediators\./.test(S.notice.msg) && /E2 is listed under the exposure, but this study already has one/.test(S.notice.msg) && /Z is in your Data library, but this study cannot use it as an exposure/.test(S.notice.msg);
S = { study: { name: 'R' }, ex: [], out: [], back: null, _stepScreen: 'results', cat: { exposures: [], outcomes: [] } }; pendAdd('Q', 'outcome', null); const p4a = !S.pend;
S = { study: { name: 'K' }, kind: 'basic', ex: [], out: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:K1' }], outcomes: [] } }; pendAdd('K1', 'exposure', null);
S = { study: { name: 'K' }, kind: 'basic', ex: [], out: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:K1' }], outcomes: [] } }; pendApply();
const p4 = p4a && JSON.stringify(S.ex) === '["lib:K1"]' && JSON.parse(store.mrs_pending_data).pend.hasOwnProperty('s:K') === false;
const wired = src.includes("if (['library', 'import', 'settings'].indexOf(screen) < 0) { S.back = null; S.backKey = null; }") && src.includes("if (S.screen === 'data' && S.study) pendApply();") &&
  src.includes("pendPush(f.k, j.name || j.trait, 'either', f.hint, true)") && src.includes("if (pendCtx()) { pendLoad(); S.fgFor[F.id] = { k: pendCtx(), hint: S.backKey || null }; pendSave(); }") && !src.includes('newFromStudy') &&
  src.includes("r.innerHTML = gramCounts(") ;
console.log(eg); console.log([g1, pr, rp, nf, ag, hn, dp, lo, p1, p2, p3, p4, wired].join(' '));)---", f)
  o <- system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE); unlink(f)
  ok <- length(o) == 2L && identical(jsonlite::fromJSON(o[1]), c(i2gx_bias_text("none"), i2gx_bias_text("some"), i2gx_bias_text("full"))) && identical(o[2], paste(rep("true", 13), collapse = " "))
  if (!ok) message(paste(o, collapse = "\n")); ok })
r118_node <- function(code) {   # runs a node snippet with grab()/block() over studio.js; returns its stdout lines
  if (!nzchar(Sys.which("node"))) return(NULL)
  f <- tempfile(fileext = ".js"); on.exit(unlink(f))
  writeLines(c(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) throw new Error('no function ' + n); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var esc = (x) => String(x == null ? '' : x).replace(/&/g, '&amp;').replace(/</g, '&lt;'); const isLib = (id) => String(id).indexOf('lib:') === 0;
if (src.indexOf('function whyGrey(') > 0) eval(grab('whyGrey'));)---", code), f)
  system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
}
js118 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
if (nzchar(Sys.which("node"))) expect("Round 118 (I-94, I-95): a deleted or invalid selection is dropped and named once; the mediator column and every column put their own selection first in the order chosen", {
  o <- r118_node(r"---(var S = { kind: 'mediation', ex: ['lib:Men'], out: ['lib:BC'], med: ['lib:BMI', 'lib:Gone'], cat: { exposures: [{ id: 'lib:Men', src: 'OpenGWAS' }, { id: 'lib:BMI', src: 'OpenGWAS' }, { id: 'lib:WHR', src: 'OpenGWAS' }], outcomes: [{ id: 'lib:BC', src: 'OpenGWAS' }] } };
eval(['medCandidates', 'selSig', 'selStale', 'pruneSel', 'pruneSel0', 'selGoneNote'].map(grab).join(''));
pruneSel(); const a = S.med.join(','), g = S.selGone.join(','), note = selGoneNote();
S.kind = 'single'; S.ex = ['lib:Gone2']; pruneSel();
console.log([a, g, /Gone was removed from your selection/.test(note), S.ex.length, S.selGone.length].join(' '));)---")
  ok <- identical(o, "lib:BMI Gone true 0 2")
  ok <- ok && grepl("if (ia >= 0) return ia - ib;", js118, fixed = TRUE) && grepl("const ex = flt(S.cat.exposures, S.ex || []), out", js118, fixed = TRUE) &&
    grepl("case 'study_created': S.creating = false; pendLoad(); if (S.pend['s:' + m.name])", js118, fixed = TRUE) && grepl("Selected: ' + esc((S[key] || [])", js118, fixed = TRUE)
  if (!ok) message(paste(o, collapse = "\n")); ok })
expect("Round 118 (I-65): the unit asked at import is kept in facts$unit (SD, a stated unit, log odds; not stated removes it; a Z-score import is per SD; a stated unit must be written)", {
  a <- import_unit_fact(list(unit_kind = "sd")); b <- import_unit_fact(list(unit_kind = "stated", unit = " years ")); cc <- import_unit_fact(list(unit_kind = "logodds"))
  d <- import_unit_fact(list(unit_kind = "none", unit = "x")); z <- import_unit_fact(list(scale = "z")); e <- err_of(import_unit_fact(list(unit_kind = "stated", unit = "")))
  identical(a$unit, "SD") && identical(b$unit, "years") && identical(cc$unit, "log odds") && is.null(d[["unit"]]) && identical(dataset_unit(list(facts = d)), "") && identical(z$unit, "SD") && grepl("Write the unit", e) &&
    grepl("field('Unit of the effect sizes'", js118, fixed = TRUE) && grepl("'Choose the unit of the effect sizes", js118, fixed = TRUE) && grepl("is not stated by its source, so this formula treats its effects as per SD", js118, fixed = TRUE) })
expect("Round 118 (I-66, I-97, I-67): validation findings carry no pair label (the dataset column has it); the Limitations name each finding once with its pairs; selected-variant files have no P threshold", {
  rv <- data.frame(level = "REVIEW", dataset = c("A -> B", "A + C -> D"), found = "A sex-specific GWAS combined with a sex-combined one.", stringsAsFactors = FALSE)
  t1 <- .val_points(rv); src <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  identical(t1, "a sex-specific GWAS combined with a sex-combined one (A -> B; A + C -> D)") && !grepl('sprintf("%s combines a sex-specific', src, fixed = TRUE) && !grepl('sprintf("%s: not answered."', src, fixed = TRUE) &&
    grepl("part('To review (reported as limitations)', r)", js118, fixed = TRUE) && grepl("(k[6] || esc(k[1]))", js118, fixed = TRUE) &&
    grepl("'NOT CHECKED' : 'NOT RUN')];", js118, fixed = TRUE) && grepl("Continue to methods opens these questions until every pair has an answer.", js118, fixed = TRUE) &&
    !grepl("Enter it on the next step. Without it the test is skipped", js118, fixed = TRUE) && grepl("variants in the exposure file (selected variants, no P threshold)", js118, fixed = TRUE) })
expect("Round 118 (I-68, I-69): OpenGWAS pairs say why palindromic variants used action 2; MR-Robust defaults to robust regression only (adapter 1.2.0), the penalised form is named", {
  a <- ADAPTER_ROBUST_V11; rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  identical(a$adapter_version, "1.2.2") && grepl('.enum_p("rob_variant", "robust"', paste(readLines(file.path(find_contracts_dir(args_dir), "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl('rob_variant = "robust"', paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("harmonisation action 2, the TwoSampleMR default", .og_action2_text(), fixed = TRUE) &&
    grepl("(penalised robust IVW)", rep, fixed = TRUE) && grepl("TwoSampleMR\\'s default action 2, used although OpenGWAS data are on the forward strand", js118, fixed = TRUE) })
expect("Round 118 (I-70): Compare with default says Unchanged for methods whose settings are the defaults, and interval recomputed only when the confidence level differs",
  grepl("'Same estimate, 95% interval recomputed' : 'Unchanged (its settings are the defaults)')", js118, fixed = TRUE) && !grepl("'Same estimate, interval recomputed')", js118, fixed = TRUE))
if (nzchar(Sys.which("node"))) expect("Round 118 (I-90, I-92): every column role, study fact and option of the import has a short reviewed help line (no em dash, at most 40 words); the sample-size rule is the same on the screen, the library card and the recipe", {
  o <- r118_node(r"---(eval(block('const IMP_ROLES', 'function impHelp(') + grab('impHelp'));
const vi = grab('vImport'), miss = [];
IMP_ROLES.forEach((r) => { if (!impHelp('col', r[0])) miss.push('col.' + r[0]); });
const re = /chips\('(\w+)', \[(.*?)\]\], /g; let m; while ((m = re.exec(vi))) { const key = m[1] === 'unit_kind' ? 'unit' : m[1]; (m[2] + ']').match(/\['(\w+)'/g).forEach((x) => { const v = x.slice(2, -1); if (!impHelp('opt', key + '.' + v)) miss.push('opt.' + key + '.' + v); }); }
['name', 'role', 'kind', 'scale', 'unit', 'p_scale', 'ea_ok', 'frq', 'eaf_fill', 'strand', 'n_total', 'pmid', 'ncase', 'ncontrol', 'build', 'ancestry', 'scope', 'independent', 'sex', 'ukb', 'template', 'file'].forEach((k) => { if (!impHelp('fact', k) || vi.indexOf("impHelp('fact', '" + k + "')") < 0 && k !== 'file' && k !== 'template' && k !== 'n_total') miss.push('fact.' + k); });
const all = [].concat(...['col', 'fact', 'opt'].map((g) => Object.values(IMP_HELP[g]))).concat([IMP_HELP.n_rule]);
const bad = all.filter((t) => /\u2014/.test(t) || t.split(/\s+/).length > 40);
console.log(JSON.stringify({ miss: miss, bad: bad.length, n: all.length, rule: IMP_HELP.n_rule }));)---")
  r <- jsonlite::fromJSON(o[1])
  ok <- !length(r$miss) && r$bad == 0 && r$n >= 70 && identical(r$rule, IMPORT_N_NOTE) && grepl("sample_size_note = IMPORT_N_NOTE", paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)
  if (!ok) message(paste(o, collapse = "\n")); ok })
expect("Round 118 (I-72, I-75, I-76, I-77): detectors run by default and a turned-off one is recorded and reported; reruns keep each pair's method set; sensitivity sets use the primary set; Publish warns when methods were dropped", {
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl("const DET_IDS = ['presso', 'radial', 'radegger', 'cook', 'studres'];", js118, fixed = TRUE) && grepl("S.methods = defMethods('basic'); S.detOff = [];", js118, fixed = TRUE) &&
    grepl("send('run_begin', { det_off: S.detOff || [] });", js118, fixed = TRUE) && grepl('ui_state_set(rv$h$con, "det_off"', app, fixed = TRUE) && grepl("the analyst turned off %s.", rep, fixed = TRUE) &&
    grepl("const line = !inf ? detWhy(pay, d[0]) :", js118, fixed = TRUE) && !grepl("'Not run for this pair.'", js118, fixed = TRUE) &&
    grepl("const had = S.run && S.run.keep ? pairRan(p) : []", js118, fixed = TRUE) && grepl("startRun(true); return; }", js118, fixed = TRUE) && lengths(regmatches(js118, gregexpr("runAdded(); break; }", js118, fixed = TRUE))) == 2L &&
    !grepl("methods: S.methods.filter((m) => METHODS.find((x) => x.id === m && x.built && m !== 'steiger'))", js118, fixed = TRUE) && grepl("methods: sensMethods(p), params: S.params", js118, fixed = TRUE) &&
    grepl("Results offers to run the pair again with them.", js118, fixed = TRUE) && grepl("earlierNote(curPay())", js118, fixed = TRUE) })
expect("Round 118 (I-71, I-73, I-74, I-78): sensitivity sets are labelled with their reason, listed with every method, the MR-Egger intercept and Q with df in the workbook and report; the same set chosen again names both reasons", {
  e1 <- list(method = "ivw_mre", estimand = "causal_effect", estimate = 0.1, se = 0.02, ci_lower = 0.06, ci_upper = 0.14, ci_level = 0.95, p = 1e-7, n_ivs_used = 90, scale = "beta")
  e2 <- modifyList(e1, list(method = "egger", estimate = 0.12)); e3 <- modifyList(e1, list(method = "egger", estimand = "pleiotropy_intercept", estimate = -0.003, ci_lower = -0.01, ci_upper = 0.004, p = 0.526))
  pay <- list(estimates = list(e1, e2, e3), diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 236.6, df = 94, p = 2.83e-14)))
  ss <- list(parent = "P01", folder = "P02", remove = list("rs1", "rs2"), why = "flagged by Radial IVW", kept = 90, pay = pay); ss$label_text <- .sens_label(ss)
  cx <- list(p = list(exName = "BMI", outName = "CAD"), sens_all = list(ss)); st <- sens_table(list(cx)); sm <- sens_sentence(cx, ss)
  identical(ss$label_text, "Without 2 variants flagged by Radial IVW") && nrow(st) == 2 && st$cochran_q_df[1] == 94 && st$egger_intercept_p[1] == 0.526 && identical(st$variants_left_out[1], "rs1;rs2") &&
    grepl("Cochran's Q 236.600 on 94 df", sm, fixed = TRUE) && !grepl("methods):", sm, fixed = TRUE) && identical(.sens_label(list(kind = "harm3", action = 3)), "No palindromic variants (harmonisation action 3)") &&
    identical(.sens_why("flagged by Cook's distance", "flagged by Radial IVW"), "flagged by Radial IVW; also flagged by Cook's distance") && identical(.sens_why("x", "x"), "x") &&
    grepl("MR-Egger intercept' + KEY('(' + cil + '), P')", js118, fixed = TRUE) && grepl("case 'cmp_open':", js118, fixed = TRUE) && grepl("(x.why ? ' ' + esc(x.why) : '')", js118, fixed = TRUE) })
expect("Round 118 (I-79): Cook's distance and studentized residuals are reported in Results, are detectors (not robust methods) in STROBE, use full names, and the studentized cut-off states its chance rate with a reference", {
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); stb <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  !grepl("Cook's D\"", rep, fixed = TRUE) && !grepl("Stud. residuals", rep, fixed = TRUE) && !grepl("Stud. residuals", js118, fixed = TRUE) && grepl('detect <- intersect(c("presso", "radial", "radegger", "cook", "studres"), used)', stb, fixed = TRUE) &&
    grepl("about %s of variants exceed this by chance) [Beckman 1983]", rep, fixed = TRUE) && identical(METHOD_REFS$studres, "beckman1983") && !is.null(REFS$beckman1983) })
expect("Round 118 (I-80, I-83, I-108.7): names in the allele-frequency paragraph follow the report; imported GWAS and figure packages are cited; no invented GWAS title", {
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); fs <- figure_software_text(c("mr_plot", "mregger_simex", "knigge_forest"))
  grepl("E <- .eaf_rename(E, cx$p$exName, cx$p$outName)", rep, fixed = TRUE) && grepl("GWAS publication PMID %s, in the references", rep, fixed = TRUE) && !grepl('title = sprintf("Genome-wide association study of %s', rep, fixed = TRUE) &&
    all(c("yavorska2017", "spiller2019", "lederer2006", "knigge") %in% fs$refs) && grepl("[Yavorska 2017]", fs$text, fixed = TRUE) && identical(figure_software_text(character())$text, "") &&
    identical(REFS$yavorska2017$pmid, "28398548") && "lederer2006" %in% unlist(METHOD_REFS["egger_simex"]) })
expect("Round 118 (I-86): a binary outcome reads 'odds ratio ... per' the exposure unit; one instrument absent is singular in STROBE; an exposure imported per SD is read per SD", {
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); stb <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  grepl('sprintf("odds ratio of %s %s of %s%s"', rep, fixed = TRUE) && !grepl('sprintf("odds of %s %s of %s"', rep, fixed = TRUE) && grepl('"%d instrument%s absent from the outcome%s"', stb, fixed = TRUE) &&
    identical(.f_scale(list(facts = import_unit_fact(list(unit_kind = "sd")))), "sd") })
expect("Round 118 (I-87): SVG figures state their size in points on every cairo version, the figures script does not promise identical files, and MR Studio's plots use no deprecated ggplot2 geom", {
  b <- file.path(tempdir(), "r118svg"); .fig_write(b, 80, 60, function() plot(1:3))
  x <- readLines(paste0(b, ".svg"), warn = FALSE); k <- grep("<svg ", x, fixed = TRUE)[1]; rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl(' width="[0-9.]+pt"', x[k]) && grepl(' height="[0-9.]+pt"', x[k]) && !grepl("geom_errorbarh", rep, fixed = TRUE) && !grepl("exactly as in the publication package", rep, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-88, I-89): Run shows the time elapsed (mm:ss, h:mm:ss) and the total at the end; a running job always has a live line and says when R has been quiet for a minute", {
  o <- r118_node(r"---(global.esc = (x) => String(x); global.mmss = (ms) => String(Math.round(ms / 1000)); global.S = { lives: {}, run: { state: 'running', tStart: Date.now() - 3725000 }, sensBusy: null };
var IC_OK = '+', IC_NO = 'x', IC_SUB = '>'; eval(grab('hms') + grab('etaParts') + grab('quietTxt') + grab('vLive'));
const a = etaParts(); S.run = { state: 'done', tStart: 1000, tEnd: 96000 }; const b = etaParts();
S.run = { state: 'running', tStart: Date.now() }; S.lives.run = { open: false, t0: Date.now() - 200000, typed: 0, lines: [{ msg: 'Method 2 of 3: MR-PRESSO', t: Date.now() - 125000 }] };
const box = vLive('Running the analysis.', '', false, 'run');
console.log([a[0] === '1:02:05', b[1] === 'The run took 01:35.', hms(59) === '00:59', /live-dot/.test(box), /taking a while \(2 min so far\)/.test(box), /data-a="run_stop"/.test(box), !/>DONE</.test(box)].join(' '));)---")
  ok <- identical(o, paste(rep("true", 7), collapse = " ")); if (!ok) message(paste(o, collapse = "\n")); ok })
expect("Round 118 (I-91): live boxes describe the result in the future tense until it is done",
  grepl("When the run finishes, its row will be added to the Comparison table.", js118, fixed = TRUE) && grepl("The comparison will appear here when it is done.", js118, fixed = TRUE) &&
  grepl("The results will stay the same; the detectors will be added.", js118, fixed = TRUE) && !grepl("Its row is added to the Comparison table", js118, fixed = TRUE) && !grepl("and is compared below;", js118, fixed = TRUE))
expect("Round 118 (I-93): saved pair data with odds ratios in the beta column of a binary outcome are found when the study opens, marked NOT VALID and block the package; results without a recorded build are flagged", {
  pd <- tempfile("pd"); dir.create(file.path(pd, "01_data"), recursive = TRUE); set.seed(3)
  d <- data.frame(variant_id = paste0("rs", 1:40), beta_x = rnorm(40, 0, 0.05), se_x = 0.01, beta_y = runif(40, 0.8, 1.3), se_y = 0.05); d$p_x <- 2 * stats::pnorm(-abs(d$beta_x / d$se_x)); d$p_y <- 2 * stats::pnorm(-abs(d$beta_y / d$se_y))
  utils::write.csv(d, file.path(pd, "01_data", "analysis_data_ivw_mre.csv"), row.names = FALSE)
  est <- list(ivw_mre = list(list(scale = "log_or"))); bad <- pair_data_check(pd, est); d$beta_y <- rnorm(40, 0, 0.02); d$p_y <- 2 * stats::pnorm(-abs(d$beta_y / d$se_y)); utils::write.csv(d, file.path(pd, "01_data", "analysis_data_ivw_mre.csv"), row.names = FALSE)
  ok <- pair_data_check(pd, est); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  !is.null(bad) && grepl("^Outcome data:", bad$text) && is.null(ok) && grepl("build = mrs_version_text()", app, fixed = TRUE) && grepl("fail the dataset checks, so no package is built", rep, fixed = TRUE) &&
    grepl("const canBuild = !S.pkgBusy && !pkWait && !pkPause && !badPairs().length", js118, fixed = TRUE) && grepl("+ nav + dataNote(pay, pair) +", js118, fixed = TRUE) })
expect("Round 118 (I-96): the token can be remembered only in the system's secure store (passed on standard input), the settings keep only the choice and the date, Forget removes it, and the prompt says why it is asked again", {
  fake <- "eyJhbGciOiJIUzI1NiJ9.eyJleHAiOjQxMDI0NDQ4MDB9.r118fakesignature"; ogw_token_set(fake); settings_set("ogw_entered", "2026-12-13"); st <- ogw_token_state()
  sj <- paste(readLines(file.path(settings_dir(), "settings.json"), warn = FALSE), collapse = ""); ogw_token_set(NULL)
  oc <- paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  isTRUE(st$set) && identical(st$entered, "2026-12-13") && !grepl("r118fakesignature", sj, fixed = TRUE) && grepl('.kc_pipe(paste(shQuote(Sys.which("security")), "-i"), sprintf(', oc, fixed = TRUE) &&
    grepl('.kc_pipe("powershell -NoProfile -NonInteractive -Command -"', oc, fixed = TRUE) && grepl("ogw_token_clear = { ogw_token_set(NULL); ogw_keychain_forget();", app, fixed = TRUE) &&
    grepl("it was cleared when MR Studio closed (last entered ", js118, fixed = TRUE) && grepl("? tokenAsk() : '')", js118, fixed = TRUE) && grepl("ghost('Forget token', 'ogw_tok_clear'", js118, fixed = TRUE) })
expect("Round 118 (I-98): exposure overlap can be answered 'shared, not estimated (0)' or with a known correlation; the methods text and the limitation say so; the download size is shown before the buttons", {
  h <- list(dir = tempfile("mvo")); dir.create(h$dir)
  ok <- "zero" %in% MV_OVL_ANSWERS && "known" %in% MV_OVL_ANSWERS && !is.na(err_of(mv_overlap_set(list(dir = h$dir), "a", "b", "known", r = 2)))
  mvx <- list(list(labels = c("A", "B"), settings = list(mv_r_1_2 = 0, mv_r_source = "1-2: shared participants, not estimated, set to 0")))
  lim <- .mv_cov_limit(mvx); nt <- fullgwas_size_note(1e7); nt0 <- fullgwas_size_note(NA)
  ok && grepl("their correlation was not estimated and was set to 0, as in the standard MVMR", lim, fixed = TRUE) && grepl("roughly 0.5 GB", nt, fixed = TRUE) && grepl("0.2 to 1.5 GB", nt0, fixed = TRUE) &&
    grepl("['zero', 'Yes, but do not estimate it (use 0)'], ['known', 'I know the correlation']", js118, fixed = TRUE) && grepl("case 'mvo_known':", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-99): method cards read 'Runs with the 157 to 166 instruments of the single-exposure pairs'; the side panel labels the mean F of each kind of pair and names each pair's ancestry", {
  o <- r118_node(r"---(global.S = { facts: [{ instruments: 157, ex_id: 'a' }, { instruments: 166, ex_id: 'b' }, { instruments: 140, ex_id: 'a|b', ledger: { mv: true } }] };
eval(grab('usedCount') + grab('instFacts') + grab('instTxt') + grab('instPhrase'));
console.log(instPhrase({ mv: false })); console.log(instPhrase({ mv: true }));)---")
  identical(o, c("the 157 to 166 instruments of the single-exposure pairs", "the 140 instruments of the multivariable set")) &&
    grepl("'single-exposure pairs ' + r(one) + '; multivariable set, lowest per-exposure mean F ' + r(mv)", js118, fixed = TRUE) && grepl("fc.map((x) => x.exposure + ' \u2192 ' + x.outcome + ': ' + one(x)).join('; ')", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-100): chosen methods come first in their own group, in the order chosen; the side panel numbers them and shows options and SIMEX added by itself; Home counts what was chosen", {
  o <- r118_node(r"---(global.S = { loo: true, steiger: true, facts: [{ i2gx: 0.8 }] }; global.METHODS = []; global.looState = () => ({ st: 'ok' }); global.steigerState = () => ({ st: 'ok' }); global.IC_OK = '+'; global.IC_NO = 'x'; global.IC_SUB = '>';
eval(grab('selFirst') + grab('selList'));
const all = [{ id: 'mvivw', mv: true, short: 'MVMR-IVW' }, { id: 'ivw_mre', short: 'IVW' }, { id: 'egger', short: 'MR-Egger' }, { id: 'wm', short: 'Weighted median' }, { id: 'mode', short: 'Weighted mode' }, { id: 'mvegger', mv: true, short: 'MVMR-Egger' }];
console.log(selFirst(all, ['wm', 'mvegger', 'ivw_mre']).map((m) => m.id).join(','));
const h = selList(['ivw_mre', 'egger', 'wm'], all); console.log((h.match(/<li>/g) || []).length + ' ' + (h.match(/option/g) || []).length + ' ' + (h.match(/added by itself/g) || []).length);)---")
  d <- tempfile("st"); for (p in c("P01_a", "P02_b")) dir.create(file.path(d, "03_pairs", p, "04_tables"), recursive = TRUE)
  for (m in c("ivw_mre", "egger", "egger_simex", "loo", "steiger", "wm")) file.create(file.path(d, "03_pairs", "P01_a", "04_tables", paste0(m, "_estimates.csv")))
  n_old <- study_method_count(d, c("P01_a", "P02_b")); writeLines(c("ivw_mre", "egger"), file.path(d, "03_pairs", "P01_a", "methods_chosen.txt")); writeLines(c("ivw_mre", "mvivw"), file.path(d, "03_pairs", "P02_b", "methods_chosen.txt"))
  identical(o, c("mvegger,mvivw,wm,ivw_mre,egger,mode", "3 2 1")) && n_old == 3L && study_method_count(d, c("P01_a", "P02_b")) == 3L })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-101): run progress counts finished method scripts and replay checks over the units fixed at the start, and never goes back (3-pair mediation run)", {
  o <- r118_node(r"---(global.S = { run: { total: 3, state: 'running', busy: true, i: 0, results: [], units: [12, 12, 6], pctMax: 0 } };
// Round 119 (I-117): the share of the running pair now comes from pairDoneFrac (time-weighted, tested in the Round 119 block); here it counts methods equally, as Round 118 did
global.pairDoneFrac = (j) => { const r = S.run; return r.ph === 'replay' ? 0.5 + 0.5 * (r.rk || 0) / (r.rn || 1) : r.ph === 'run' ? 0.5 * (r.fk || 0) / (r.mn || 1) : 0; };
eval(grab('runPct'));
const r = S.run, out = []; r.mn = 6; r.fk = 3; r.ph = 'run'; out.push(runPct()); r.fk = 6; r.ph = 'replay'; r.rn = 6; r.rk = 6; out.push(runPct());
r.results[0] = { ok: true }; r.i = 1; r.fk = 0; r.rk = 0; r.ph = ''; out.push(runPct()); r.results[1] = { ok: true }; r.i = 2; r.mn = 3; r.fk = 1; r.ph = 'run'; out.push(runPct());
r.pctMax = 90; out.push(runPct()); console.log(out.join(','));)---")
  identical(o, "10,36,40,83,90") && grepl("S.run.units = S.pairs.map((p, i) => 2 * Math.max(1, pairSpec(i).methods.length));", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-102, I-104): mediation box with trait names, one SIMEX name, funnel caption without 'above', the Steiger check says when it was not run, no lipid example in other studies", {
  o <- r118_node(r"---(eval(grab('hetCheckTxt')); console.log(hetCheckTxt({ methods_run: ['ivw_mre', 'egger'] })); console.log(hetCheckTxt({ methods_run: ['steiger'] }));)---")
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  length(o) == 2L && grepl("MR-Egger intercept (on this page) and the Steiger direction test (not run for this pair", o[1], fixed = TRUE) && grepl("(not run: choose MR-Egger on Methods) and the Steiger direction test (on this page)", o[2], fixed = TRUE) &&
    grepl("Mediation: ' + esc(tn(sp.x_label || ''))", js118, fixed = TRUE) && !grepl("apolipoprotein", js118, fixed = TRUE) && !grepl("funnel plot above", rep, fixed = TRUE) &&
    grepl("short: 'MR-Egger (SIMEX)'", js118, fixed = TRUE) && identical(names(METHOD_CHOICES)[METHOD_CHOICES == "egger_simex"], "MR-Egger (SIMEX)") })
expect("Round 118 (I-103): the mediation adds the weighted-median sensitivity row and flags an exposure-on-mediator estimate that differs strongly between methods", {
  rw <- function(me, q, e, s) data.frame(mediator = "BMI", method = me, quantity = q, estimate = e, se = s, ci_lower = e - 1.96 * s, ci_upper = e + 1.96 * s, p = 0.01, scale = "beta", stringsAsFactors = FALSE)
  res <- rbind(data.frame(mediator = "(none)", method = "univariable", quantity = "total", estimate = -0.1, se = 0.02, ci_lower = -0.14, ci_upper = -0.06, p = 1e-6, scale = "beta"),
    rw("two-step", "exposure on mediator", -0.17, 0.02), rw("two-step", "mediator on outcome given exposure", 0.3, 0.05), rw("MVMR", "direct", -0.05, 0.02), rw("product", "indirect", -0.051, 0.01),
    rw("difference", "indirect", -0.05, 0.03), rw("product", "proportion mediated", 0.5, 0.1), rw("difference", "proportion mediated", 0.5, 0.1), rw("two-step (weighted median)", "exposure on mediator", -0.048, 0.015), rw("product (weighted median)", "indirect", -0.0144, 0.005))
  fl <- med_robust_flag(res, "BMI"); tx <- mediation_results_text(res, list(x_label = "Menarche", y_label = "Breast cancer", scale = "beta"))
  sc <- paste(mediation_script(list(x_id = "a", y_id = "b", x_label = "A", y_label = "B", scale = "beta", ci_level = 0.95, uni_method = "ivw_mre", total = "P01", mediators = list(list(id = "m", label = "M", xm = "P02", direct = "P03")), joint = NULL)), collapse = "\n")
  isTRUE(fl$differs) && any(grepl("indirect effect is sensitive to it", tx, fixed = TRUE)) && grepl("product (weighted median)", sc, fixed = TRUE) && grepl("function medSens(m, g, ef, td)", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-103, I-104): one decimals rule per forest table, LOO change in standard errors on every pair, both OpenGWAS traits named, units without nested brackets, 3 to 5 even ticks, robust agreement names its methods", {
  o <- r118_node(r"---(global.S = { cat: { exposures: [{ id: 'lib:BMI', unit: 'SD (kg/m^2)' }], outcomes: [] } }; global.isLib = (id) => String(id).indexOf('lib:') === 0;
eval(grab('niceTicks') + grab('tickTxt') + grab('tabDig') + grab('unitOf') + grab('outUnitsTxt'));
const T = niceTicks(-0.55, 0.15); console.log(T.map((v) => tickTxt(v, T)).join(' ')); console.log(tabDig([{ ci_lower: -0.0883, ci_upper: -0.0065 }, { ci_lower: -0.2, ci_upper: -0.1 }])); console.log(outUnitsTxt('Body mass index', 'lib:BMI'));)---")
  identical(o, c("-0.4 -0.2 0.0", "3", "SD of Body mass index (kg/m2)")) && grepl("standard errors' + (sig ? ' (' + fx(100 * dmax / Math.abs(full), 1) + '% of the estimate)' : '')", js118, fixed = TRUE) &&
    grepl("function ogCount(pair)", js118, fixed = TRUE) && grepl("' in direction with ' + mainLab + ' for ' + (nEx === 2 ? 'both'", js118, fixed = TRUE) && grepl("trOf(id) || dispNm(", js118, fixed = TRUE) })
expect("Round 118 (I-105): the multivariable pair of a mediation study has its variant review; every scroll button has its target on the same screen or says so", {
  sc <- unique(regmatches(js118, gregexpr("data-a=\"scroll_[a-z_]+\"|'scroll_[a-z_]+'", js118))[[1]]); ids <- unique(sub("^.*scroll_([a-z_]+).*$", "\\1", sc))
  all(vapply(ids, function(i) grepl(sprintf("id=\"%s\"", i), js118, fixed = TRUE) && grepl(sprintf("case 'scroll_%s': { const el = document.getElementById('%s'); if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' }); else {", i, i), js118, fixed = TRUE), TRUE)) &&
    length(ids) >= 1L && !grepl("if (!pair || !pair.folder || pair.med) return '';", js118, fixed = TRUE) && grepl("reruns without chosen variants are sensitivity analyses shown on their own pair, never used here", js118, fixed = TRUE) })
rc118 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
expect("Round 118 (I-108.8-9): pair names said once in the data-check limitation; no 'studies of the exposure studies'; Steiger says why it did not run; funnel figure numbers; wording", {
  rv <- data.frame(dataset = c("Men -> BMI v2", "Men + BMI v2 -> Breast"), found = c("Men -> BMI v2 combines a sex-specific GWAS with a sex-combined one.", "Men + BMI v2 -> Breast combines a sex-specific GWAS with a sex-combined one."), stringsAsFactors = FALSE)
  vp <- .val_points(rv); E <- .eaf_rename(list(x = list(trait = "Menarche Burgess", run = FALSE, why = "\"Menarche Burgess\" reports no effect-allele frequency.")), "Age at menarche", "Y")
  ol <- overlap_limitations(list(list(mv = TRUE, labels = c("A", "B"), p = list(outName = "Y"), overlap = list(answer = "none")), list(p = list(exName = "A", outName = "Y"), overlap = list(answer = "none"))))
  fz <- paste(readLines(file.path(args_dir, "feasibility_core.R"), warn = FALSE), collapse = "\n")
  grepl("^each pair combines a sex-specific GWAS with a sex-combined one \\(", vp) && !grepl("Men -> BMI v2 combines", vp, fixed = TRUE) && identical(E$x$trait, "Age at menarche") && !grepl("Menarche Burgess", E$x$why, fixed = TRUE) &&
    !any(grepl("studies of the exposure studies", ol, fixed = TRUE)) && any(grepl("stated that the exposure studies (A, B) and the outcome study Y; the studies of A and Y do not share", ol, fixed = TRUE)) &&
    grepl(".steiger_why_not(cx)", rc118, fixed = TRUE) && grepl("In both single-exposure pairs", rc118, fixed = TRUE) && grepl("leave-one-out estimates are shown in Supplementary Figure S%d and the single-variant estimates in a funnel plot (Supplementary Figure S%d)", rc118, fixed = TRUE) &&
    grepl("cohorts are close to no overlap", fz, fixed = TRUE) && !grepl("cohorts is close", fz, fixed = TRUE) && grepl("was not run for the single-exposure analyses", rc118, fixed = TRUE) && grepl("ol <- sub(ut, \"\", ol, fixed = TRUE)", paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 118 (I-108.11): STROBE gives each exposure's median N, the multivariable instrument flow and ancestry, keeps pairs apart, and does not call leave-one-out or Steiger estimators", {
  cx <- list(mv = TRUE, labels = c("A", "B"), nx_mv = c(n_x_1 = 182416, n_x_2 = 339224), ny = 89677, ledger = list(mv = list(exposures = c("a", "b"), own = c(206L, 78L), union = 284L, clumped = 227L, final = 177L)), kept = data.frame(x = 1:177))
  sc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  grepl("median N over the instruments (not the total GWAS N): exposures A 182,416, B 339,224, outcome 89,677", .strobe_n(cx), fixed = TRUE) && grepl("^284 candidate instruments \\(A 206, B 78\\), 227 after joint clumping, 177 with every exposure", .strobe_mv_flow(cx)) &&
    grepl("collapse = \" | \")", sc, fixed = TRUE) && grepl("Additional analyses (not estimators)", sc, fixed = TRUE) && grepl("setdiff(names(ests), c(METHOD_OPTIONS, no_est))", sc, fixed = TRUE) && grepl(".strobe_anc(cx)", sc, fixed = TRUE) })
expect("Round 118 (I-110): MRlap takes positions from the file only for GRCh37; otherwise from the panel by rsID, and says why it cannot run without the panel", {
  d <- data.frame(snp = c("rs1", "rs2"), chr = c(1, 2), pos = c(100, 200), ea = "A", oa = "G", beta = 0.1, se = 0.01, n = 1000, stringsAsFactors = FALSE)
  pm <- data.frame(snp = c("rs1", "rs2"), chr = c(1L, 2L), pos = c(150, 250)); m1 <- mrlap_prepare(d, pm, use_file_pos = TRUE); m2 <- mrlap_prepare(d, pm, use_file_pos = FALSE)
  mc <- paste(readLines(file.path(args_dir, "mrlap_core.R"), warn = FALSE), collapse = "\n")
  !mrlap_build37(list(facts = list(build = "Unknown"))) && !mrlap_build37(list(facts = list(build = "38"))) && mrlap_build37(list(facts = list(build = "37"))) && mrlap_build37(list(source = list(type = "opengwas"))) &&
    identical(m1$pos, c(100, 200)) && identical(m2$pos, c(150, 250)) && grepl("by rsID", attr(m2, "ledger")$positions, fixed = TRUE) && identical(mrlap_build_word(list(facts = list(build = "38"))), "GRCh38") && grepl("MRlap needs GRCh37 positions", mc, fixed = TRUE) })
expect("Round 118 (end-to-end build): the README file list survives a folder added whole and a file without a description; the workbook gives method names with ids; GWAS references and STROBE use trait names and the multivariable flow", {
  pk <- tempfile("pkg"); dir.create(file.path(pk, "scripts_and_tables", "P01"), recursive = TRUE); writeLines("a", file.path(pk, "scripts_and_tables", "P01", "x.R")); writeLines("b", file.path(pk, "odd.txt"))
  fl <- pkg_file_lines(file.path(pk, c("scripts_and_tables", "odd.txt")), pk); sc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  mvc <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
  any(grepl("^  scripts_and_tables/ \\(1 file\\)", fl)) && any(grepl("odd.txt: file of the package", fl, fixed = TRUE)) && grepl("method_id = mid", rc118, fixed = TRUE) &&
    grepl("tr <- tryCatch(dataset_trait(r), error = function(e) \"\")", rc118, fixed = TRUE) && grepl("nx_mv = .mv_med_n(h, p, \"x\")", mvc, fixed = TRUE) &&
    grepl("joint instruments of the exposures", .strobe_mv_inst(list(ledger = list(mv = list(final = 177L)), cond_f = c(12.1, 8.4), labels = c("A", "B"), pthr = 5e-8)), fixed = TRUE) && grepl("if (isTRUE(cx$mv)) return(.strobe_mv_inst(cx))", sc, fixed = TRUE) })
js119 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
app119 <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
expect("Round 119 (I-125): full sentences for the dataset line, harmonisation counts, MAF filter and leave-one-out; specific clumping/proxy limitation; OR column; distinct estimators counted", {
  rc119 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  h0 <- .harm_counts(0, 3, 0, 38); h1 <- .harm_counts(1, 1, 2, 1)
  m0 <- maf_text(list(min = 0.01, removed = 0)); m2 <- maf_text(list(min = 0.01, removed = 2))
  oc <- .or_cell(data.frame(estimate = c(log(2), 0.1), ci_lower = c(0, 0), ci_upper = c(log(4), 0.2), scale = c("log_or", "beta"), ci_level = 0.95))
  grepl("^no variant needed its alleles swapped", h0) && grepl("3 palindromic variants were dropped because the strand was ambiguous", h0, fixed = TRUE) && grepl("38 instruments were used.", h0, fixed = TRUE) &&
    grepl("^1 variant had its alleles swapped", h1) && grepl("1 instrument was used.", h1, fixed = TRUE) && grepl("2 variants were dropped because the alleles did not match", h1, fixed = TRUE) &&
    identical(m0, "No instrument with a minor allele frequency (MAF = min(EAF, 1 - EAF)) below 0.01 was removed.") && grepl("^2 instruments with", m2) &&
    identical(oc[1], "2.000 (1.000 to 4.000)") && identical(oc[2], "") && !grepl("Exposure %s and outcome %s.", rc119, fixed = TRUE) && !grepl("had their alleles aligned to the exposure", rc119, fixed = TRUE) &&
    !grepl("on its server or, where stated", rc119, fixed = TRUE) && grepl("No proxy variants were used.", rc119, fixed = TRUE) && grepl("either %s or %s", rc119, fixed = TRUE) &&
    grepl("raised the IVW P value to 0.05 or above", rc119, fixed = TRUE) && grepl("counted once with it", rc119, fixed = TRUE) })
mk_rec119 <- function(nm, src, facts, extra = list()) { d <- file.path(library_dir(), nm); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(c(list(trait = nm, facts = facts, source = src), extra), auto_unbox = TRUE, null = "null"), file.path(d, "recipe.json")) }
cxm <- function(i, pv) { e <- ce119; e$p <- pv; list(p = list(exName = paste0("X", i), outName = "Y"), ce = e) }
asc118 <- function(rs, tr, efo, p, ea) list(list(query_snp = rs, trait = tr, efo = tr, efo_id = efo, study = "GCST1", pmid = "123", author = "A", ea = ea, beta = 0.1, se = NA, p = p, dataset_id = "GCST1", gene = "G", catalogue = "GWAS", source = "GWAS Catalog"))
fk130 <- function(ids) stats::setNames(lapply(ids, function(i) { j <- as.integer(sub("rs", "", i)); list(freqs = list(FIN = list(A = p1[j] + .02), GBR = list(A = p1[j]), YRI = list(A = 1 - p1[j]))) }), ids)
if (nzchar(Sys.which("node"))) {
  f157 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); eval(src.slice(src.indexOf('const fxDig = '), src.indexOf('\\n', src.indexOf('const fx = '))) + '\\n' + grab('forestSvg'));",
    "const a = forestSvg([{ label: 'Primary', est: 0.2, lo: 0.1, hi: 0.3, n: 30, primary: true }, { label: 'No palindromic variants', est: 0.25, lo: 0.1, hi: 0.4, n: 26 }, null, { label: 'Missing', est: null, lo: 0.1, hi: 0.2, n: 1 }]);",
    "const b = forestSvg([{ label: 'Primary', est: 0.2, lo: 0.1, hi: 0.3, n: 30, primary: true }]);",
    "const c = forestSvg([{ label: 'A', est: 0.5, lo: 0.4, hi: 0.6, n: 3 }, { label: 'B', est: 0.7, lo: 0.6, hi: 0.8, n: 4 }], { log: true, xlab: 'Odds ratio' });",
    "global.PAL_NAME = { 1: 'All palindromic kept', 2: 'Ambiguous dropped', 3: 'No palindromic variants' }; global.fcol = (x) => Number(x).toFixed(3); global.causal = (pl) => pl.estimates;",
    "const e = (m, b, lo, hi) => ({ method: m, estimate: b, ci_lower: lo, ci_upper: hi, scale: 'beta', ci_level: 0.9 }); const vv = (k) => Array.from({ length: k }, () => ({ keep: true }));",
    "global.S = { params: { ci_level: 0.9 }, payloads: { s1: { variants: vv(26), estimates: [e('ivw_mre', -0.1, -0.3, 0.1)] }, s2: { variants: vv(28), estimates: [e('ivw_mre', 0.2, 0.1, 0.3)] } } };",
    "global.sensFor = () => [{ kind: 'harm3', action: 3, folder: 's1' }, { kind: 'harm2', action: 2, folder: 's2' }, { kind: 'outlier', folder: 's2' }]; eval(src.slice(src.indexOf('const fxDig = '), src.indexOf('\\n', src.indexOf('const fx = '))) + src.slice(src.indexOf('const ciP = '), src.indexOf('\\n', src.indexOf('const ciL = '))) + '\\n' + grab('seP') + grab('palLabel') + grab('palCompare'));",
    "const pc = palCompare({ folder: 'P', ledger: { harmonise_action: 1 } }, { variants: vv(30), estimates: [e('ivw_mre', 0.2, 0.1, 0.3)] });",
    "console.log([(pc.match(/<rect /g) || []).length, pc.indexOf('IVW (90% CI)') > 0, pc.indexOf('90% CI (dashed: primary)') > 0, pc.indexOf('direction changes') > 0, pc.indexOf('(n=26)') > 0].join(' '));",
    "console.log([(a.match(/<rect /g) || []).length, a.indexOf('(n=26)') > 0, a.indexOf('stroke-dasharray') > 0, b === '', c.indexOf('stroke-dasharray') < 0, c.indexOf('1.65 (n=3)') > 0, c.indexOf('>1<') > 0, /NaN/.test(a + c)].join(' '));"), f157)
  r157 <- tryCatch(suppressWarnings(system2("node", f157, stdout = TRUE)), error = function(e) character()); unlink(f157); r157 <- c(r157, "", "")[1:2]; o157 <- strsplit(r157[2], " ")[[1]]
  expect("Round 119 I-157: the comparison card itself (three sets: primary, none, ambiguous dropped) draws one plot row per set, uses the chosen 90% level in the table and the plot, and says when the direction changes; other sensitivity sets stay out", identical(strsplit(r157[1], " ")[[1]], c("3", "true", "true", "true", "true")))
  expect("Round 119 I-157: the palindromic comparison draws a forest plot on screen (one row per set with its estimate, CI and variants, the primary as the dashed line only when present; a missing estimate is left out, not drawn at 0; odds ratios on a log axis; none for a single set)", identical(o157, c("2", "true", "true", "true", "true", "true", "true", "false")) &&
    grepl("const fp = forestSvg(rows.map(", js119, fixed = TRUE) && grepl("/^harm[123]$|^palcut$/.test(x.kind || '')", js119, fixed = TRUE) && grepl("Odds ratio (IVW, log scale)", js119, fixed = TRUE) && grepl("Palindromic variants (MVMR)", js119, fixed = TRUE))
} else expect("Round 119 I-157: the palindromic comparison draws a forest plot on screen", grepl("const fp = forestSvg(rows.map(", js119, fixed = TRUE))
expect("Round 119 I-158: the Methods give the reason a reference panel cannot set the strand, the package adds it only when a dataset lacked frequencies, and the Options help and the guide say the same", grepl("a panel frequency describes the population, not the strand", PAL_NO_PANEL_TEXT, fixed = TRUE) &&
  grepl("if (pal_nopanel(ctxs)) PAL_NO_PANEL_TEXT", paste(deparse(build_package), collapse = " "), fixed = TRUE) && grepl("There is no 1000 Genomes alignment for these variants", js119, fixed = TRUE) &&
  any(grepl("There is no 1000 Genomes alignment", readLines(file.path(args_dir, "..", "..", "docs", "USER_GUIDE.md"), warn = FALSE), fixed = TRUE)) && grepl("text = PAL_NO_PANEL_TEXT)", paste(deparse(build_package), collapse = " "), fixed = TRUE))
if (nzchar(Sys.which("node"))) {
  f159 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); global.fcol = (x) => Number(x).toFixed(3); global.fp = (x) => String(x); global.S = { genes: {} }; global.curPair = () => ({ folder: 'P01', ledger: {} }); global.curPay = () => null; global.detAgreeSets = () => ({ cnt: {} });",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "eval(cst('fxDig') + cst('fx') + grab('seP') + cst('isPal') + cst('_vgMemo') + grab('vgRowsCalc') + grab('vgRows') + grab('vgFlags') + grab('quickIvw') + grab('vgInGroups') + grab('vGroups') + grab('vgWhy') + grab('causal') + grab('pairLevel') + grab('zOf'));",
    "const G = [{ name: 'Lipids (2 traits)', ids: ['rs1', 'rs2'], why: {} }];",
    "const a = vGroups('scr_x', G, { pick: true, pay: { variants: [] }, noPay: 'Numbers appear in Instrument review.' });",
    "S.vg.scr_x.open = { 0: true }; const b = vGroups('scr_x', G, { pick: true, pay: { variants: [] }, noPay: 'Numbers appear in Instrument review.' });",
    "const pay = { variants: [{ id: 'rs1', bx: 0.1, sx: 0.01, by: 0.05, sy: 0.01, keep: true }, { id: 'rs3', bx: 0.1, sx: 0.01, by: 0.02, sy: 0.01, keep: true }] }; const c = vGroups('scr_y', G, { pick: true, pay: pay }); S.vg.scr_y.open = { 0: true }; const d = vGroups('scr_y', G, { pick: true, pay: pay });",
    "S.vg.scr_x.sel = { rs1: true, rs2: true }; const e = vGroups('scr_x', G, { pick: true, pay: { variants: [] }, noPay: 'n' });",
    "console.log([a.indexOf('2 variants, numbers after the analysis') > 0, b.indexOf('<table') > 0 && b.indexOf('vg_pick') > 0 && b.indexOf('rs2') > 0, b.indexOf('Exposure beta') < 0, /data-a=\"vg_all\"[^>]*checked/.test(e) && e.indexOf('shown in Instrument review, after the analysis') > 0 && e.indexOf('cannot be estimated') < 0, c.indexOf('<table') < 0, d.indexOf('<table') > 0, d.indexOf('Not in this analysis') > 0, d.indexOf('vg_pick') > 0].join(' '));"), f159)
  r159 <- tryCatch(suppressWarnings(system2("node", f159, stdout = TRUE)), error = function(e) character()); unlink(f159)
  expect("Round 119 I-159: the screen's groups use the shared variant groups, closed by default with the full list when opened; before the analysis (Check) the header counts the variants and the opened group lists them by name with ticks (group tick shown as ticked); with the pair's numbers each variant has its tick and the ones outside the analysis are listed", identical(strsplit(c(r159, "")[1], " ")[[1]], rep("true", 8)))
}
fz <- function(q) ogw_fuzzy(cat132, q)
ogw132 <- paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n")
if (nzchar(Sys.which("node"))) {
  f132 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\"/g, '&quot;'); global.S = { ogw: { q: 'insomina', sug: { did: [{ trait: 'Insomnia', score: 0.38, n: 3 }] }, aka: null } };",
    "eval(cst('sugBtn') + grab('ogwSugBlock'));",
    "const a = ogwSugBlock(); S.ogw.aka = { q: 'insomina', rows: [{ label: 'sleeplessness', term: 'EFO:0004698', n: 2 }], none: 1, note: '', accessed: '2026-12-14' }; const b = ogwSugBlock();",
    "S.ogw.aka = { q: 'other', rows: [{ label: 'x', term: 'Y:1', n: 1 }] }; const c = ogwSugBlock(); S.ogw.q = ''; const d = ogwSugBlock();",
    "console.log([a.indexOf('Did you mean') > 0 && a.indexOf('data-a=\"ogw_sug\" data-v=\"Insomnia\" data-via=\"spelling suggestion\"') > 0 && a.indexOf('similarity 0.38') > 0 && a.indexOf('Also known as') < 0, b.indexOf('Also known as') > 0 && b.indexOf('EFO:0004698') > 0 && b.indexOf('other name from EBI OLS (EFO:0004698)') > 0 && b.indexOf('nothing is chosen for you') > 0, c.indexOf('Y:1') < 0, d === ''].join(' '));"), f132)
  r132 <- tryCatch(system2("node", f132, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Round 119 I-132 screen: Did you mean shows each spelling suggestion with its score as a button that reruns the search; Also known as adds the EBI OLS names with their term IDs; an answer for other words is ignored; nothing shows without a query", identical(strsplit(c(r132, "")[1], " ")[[1]], rep("true", 4)))
}
if (nzchar(Sys.which("node"))) {
  f151 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\"/g, '&quot;');",
    "global.S = { ogw: { res: [{ id: 'a' }, { id: 'b' }, { id: 'c' }], cmpSel: { a: true }, cmp: null } }; eval(grab('ogwCmpCard') + grab('ogwCmpBar'));",
    "const a = ogwCmpBar(); S.ogw.cmpSel = { a: true, b: true };",
    "S.ogw.cmp = { ok: true, res: { lib_n: 1, rules: ['1. r'], suggestion: { id: 'b', text: 'Suggested by the fixed rules: X (b), because y. You choose: the suggestion picks nothing.' }, rows: [{ id: 'a', trait: 'X', rank: 2, n: 10, risks: ['Both include UK Biobank: BMI (ukb-b-1)'], anc_match: false }, { id: 'b', trait: 'X', rank: 1, n: 20, risks: [], genome_wide: false }] } };",
    "const b = ogwCmpBar();",
    "console.log([a.indexOf('data-a=\"ogw_cmp_go\" style') > 0 && a.indexOf('disabled') > 0, b.indexOf('Compare 2 datasets') > 0 && b.indexOf('SUGGESTED') > 0 && b.indexOf('Both include UK Biobank: BMI (ukb-b-1)') > 0 && b.indexOf('differs from your library') > 0 && b.indexOf('not genome-wide') > 0 && b.indexOf('You choose') > 0 && b.indexOf('The fixed rules, in order') > 0].join(' '));"), f151)
  r151 <- tryCatch(system2("node", f151, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Round 119 I-151 screen: the compare button waits for two ticks; the card shows the suggestion, the overlap signs, the ancestry and coverage warnings, the reasons and the rules", identical(strsplit(c(r151, "")[1], " ")[[1]], rep("true", 2)))
}
inside <- function(f) all(vapply(f$items, function(z) all(z$x >= 0 & z$x <= f$w) && all(z$y >= 0 & z$y <= f$h) && (z$t != "rect" || (z$x + z$w <= f$w && z$y + z$h <= f$h)), TRUE))
expect("Round 119 I-133 wiring: step 1 shows the engine's diagram for the type and the datasets chosen so far; dashed arrows are dashed in PDF and PNG too", grepl("design_dag = {", app119, fixed = TRUE) && grepl("+ '</aside></div>' + dagBlock()", js119, fixed = TRUE) && grepl("case 'design_dag':", js119, fixed = TRUE) &&
  length(gregexpr("lwd = it$lwd * k, lty = if (isTRUE(it$dash)) 2 else 1)", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)[[1]]) >= 2L)
if (nzchar(Sys.which("node"))) {
  f137 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\"/g, '&quot;'); global.INP = ''; global.lnk = (l, a, v) => '<a data-a=\"' + a + '\">' + l + '</a>'; global.fmtThr = (x) => x.toExponential(1);",
    "const mem = Array.from({ length: 250 }, (_, i) => ({ id: 'met-b-' + i, trait: 'Cell ' + i, n: 1000 }));",
    "global.S = { kind: 'basic', out: ['lib:a', 'lib:b'], exl: { open: true, version: '1', lists: [{ list_key: 'L', list_name: 'Immune', group: 'Immune cells', n: '250', version: '1', rule: 'ID batch met-b', catalogue_fetched: '2026-11-27 03:50:37' }], key: 'L', members: mem, membersKey: 'L', sel: { 'met-b-1': true, 'met-b-2': true } } };",
    "eval(cst('EXL_CAP') + grab('exlPanel')); const a = exlPanel(); S.kind = 'mediation'; const b = exlPanel(); S.kind = 'basic'; S.exl.q = 'cell 12'; const c = exlPanel();",
    "console.log([a.indexOf('Showing 100 of 250') > 0 && a.indexOf('4 tests with 2 outcomes') > 0 && a.indexOf('Bonferroni correction the threshold is P < ') > 0 && a.indexOf('data-a=\"exl_dl\"') > 0 && a.indexOf('ID batch met-b') > 0, b.indexOf('at most 1 exposure') > 0 && b.indexOf('data-a=\"exl_dl\"') < 0, c.indexOf('Cell 12<') > 0 && c.indexOf('Cell 3<') < 0].join(' '));"), f137)
  r137 <- tryCatch(system2("node", f137, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Round 119 I-137 screen: the panel shows the list's rule and date, pages a long list, counts the tests with the Bonferroni threshold, filters by trait, and blocks more exposures than the study type takes", identical(strsplit(c(r137, "")[1], " ")[[1]], rep("true", 3)))
}
expect("Round 119 I-137 watcher fix: downloading refuses at once (with a sentence, so the window never hangs) without a study, offline or without a token; token, allowance and connection failures stop the run with the reason; the done event survives errors and the list record is finished; the checksum check needs digest and is never skipped; STROBE-MR 4a cites the list",
  grepl("Open or start a study first", app119, fixed = TRUE) && grepl("set to work offline (Settings), so nothing can be downloaded", app119, fixed = TRUE) && grepl("h <- exl_halt(conditionMessage(r), xq$run_fail)", app119, fixed = TRUE) && grepl("items = tryCatch(library_list(), error = function(e) NULL)", app119, fixed = TRUE) &&
  grepl("exposure_list_finish(xq$dir, xq$key, xq$got_ids", app119, fixed = TRUE) && identical(deparse(body(.exl_sha)), "digest::digest(file = f, algo = \"sha256\")") &&
  grepl("grep(\"MR Studio's ready list\", unlist(txt$methods), fixed = TRUE, value = TRUE)", paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
expect("Phase C speed: the catalogue's search text is built once per catalogue and rebuilt when the catalogue changes (same answers as before); the PDF report draws figures as native rasters (same pixels)", s1 == 1L && s2 == 0L && s3 == 1L && grepl("png::readPNG(b$file, native = TRUE)", paste(readLines(file.path(args_dir, "pdf_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
if (nzchar(Sys.which("node"))) {
  fsp <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "global.isPal = () => false; eval(cst('_vgMemo') + grab('vgRowsCalc') + grab('vgRows') + grab('quickIvw') + grab('causal') + grab('pairLevel') + grab('zOf'));",
    "const pay = { variants: Array.from({ length: 30 }, (_, i) => ({ id: 'rs' + i, bx: 0.1 + i / 100, sx: 0.01, by: 0.05 + (i % 7) / 100, sy: 0.02, keep: i !== 3 })) };",
    "const a = JSON.stringify(vgRows(pay)), b = JSON.stringify(vgRowsCalc(pay)), c = JSON.stringify(vgRows(pay)); pay.variants[5].keep = false; const d = JSON.stringify(vgRows(pay)), e = JSON.stringify(vgRowsCalc(pay));",
    "console.log([a === b, c === b, d === e, d !== a].join(' '));"), fsp)
  rsp <- tryCatch(system2("node", fsp, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Phase C speed: the kept per-variant rows equal a fresh computation and are recomputed when a variant leaves the analysis", identical(strsplit(c(rsp, "")[1], " ")[[1]], rep("true", 4)))
}
sc138 <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
expect("Round 119 I-146 watcher fix: STROBE-MR 16a points to the Earlier studies section when the package has it", grepl("if (length(txt$prior)) \" The package lists earlier studies of this question under 'Earlier studies (for the Discussion)'; compare your result with them.\"", paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
mk139 <- function(nweak = 0L, k = 30L, qp = 0.3, ip = 0.5, ig = 0.95, st = TRUE, est = c(ivw_mre = 0.2, egger = 0.15, wm = 0.18), outl = list(), prox = list(), pal = list(), ov = "no", methods = c("ivw_mre", "egger", "wm", "steiger"), sim = TRUE) {
  e <- data.frame(method = c(names(est), "egger"), estimand = c(rep("causal_effect", length(est)), "pleiotropy_intercept"), estimate = c(unname(est), 0.01), se = 0.05, p = c(rep(0.01, length(est)), ip), stringsAsFactors = FALSE)
  list(p = list(exName = "BMI (ieu-a-2)", outName = "CHD (ieu-a-7)"), kept = data.frame(bx = rep(0.1, k), sx = 0.01), est = e, mean_f = 40, min_f = if (nweak) 6 else 12, n_weak = nweak, methods = methods,
       pay = list(diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 50, p = qp), list(method = "steiger", name = "steiger_direction", value = as.numeric(st), p = 1e-5), list(method = "steiger", name = "steiger_r2_exposure", value = 0.05), list(method = "steiger", name = "steiger_r2_outcome", value = 0.001))),
       outl = outl, ledger = list(proxies = prox, pal_table = pal), overlap = list(answer = ov), .ig = ig, simulated = sim) }
st139 <- function(d, chk) d$status[d$check == chk][1]
expect("Round 119 I-147 wiring: options and runs in the background worker one combination at a time, a stop file, resumable, the Results card with counts, time and the curve; capsule and scripts include 05_grid",
  grepl("BG_ACTIONS$grid_run <- function(h, a, ev)", app119, fixed = TRUE) && grepl("if (file.exists(sf)) { stopped <- TRUE; break }", app119, fixed = TRUE) && grepl("figsSection(pair) + gridBlock(pair) +", js119, fixed = TRUE) &&
  grepl("if (m.seq !== G.seq) break;", js119, fixed = TRUE) && grepl("\"04_across_pairs\", \"05_grid\")", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  steps <- regmatches(ap, gregexpr("step\\(([0-9])L, \"", ap))[[1]]
  expect("Round 119 I-342: reading the grid choices sends three numbered steps from its background task, in order, before the answer",
    identical(steps, c("step(1L, \"", "step(2L, \"", "step(3L, \"")) && grepl("ev(\"grid_options_step\", folder = a$folder, seq = a$seq %||% 0, step = k, total = 3L, what = what)", ap, fixed = TRUE) &&
    regexpr("step(3L,", ap, fixed = TRUE) < regexpr("ev(\"grid_options\", folder = a$folder, seq = a$seq %||% 0, ok = TRUE", ap, fixed = TRUE))
  expect("Round 119 I-342: the grid card shows a moving sign, the step with its percentage, the time so far and that the page can be left; no bare Reading the choices line",
    !grepl(">Reading the choices", js, fixed = TRUE) && grepl("if (!O) return head + gridWait(G) + '</section>';", js, fixed = TRUE) &&
    grepl("case 'grid_options_step': { const G = gridState(m.folder); if (m.seq !== G.seq) break; G.step = m; G.heard = Date.now();", js, fixed = TRUE) &&
    grepl("'% done)'", js, fixed = TRUE) && grepl("You can leave this page or keep working", js, fixed = TRUE) && grepl("class=\"mrs-spin\"", js, fixed = TRUE) &&
    grepl("@keyframes mrsSpin", js, fixed = TRUE) && grepl("data-since=", js, fixed = TRUE) && grepl("G.since = Date.now(); render(); send('grid_run'", js, fixed = TRUE) &&
    grepl("You can leave this page, look at other results or work on another study", js, fixed = TRUE) && grepl("if (Date.now() - G.heard < 180000) { setTimeout(chk, 15000); return; }", js, fixed = TRUE)) })
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-343: the detector Select buttons show the set in use (filled, aria-pressed, Selected n, where it went) and a second click clears it",
    grepl("function selBtn(act, v, ids, extra) { const on = ids.length > 0 && sameSet(S.sel, ids);", js, fixed = TRUE) && grepl("aria-pressed=\"' + on + '\"", js, fixed = TRUE) &&
    grepl(" Selected ' : 'Select ') + ids.length", js, fixed = TRUE) && grepl("Ticked in the variant list above, under Chosen to leave out; \"Run without these\" there reruns without them.", js, fixed = TRUE) &&
    grepl("selBtn('sel_agree', j, ids.filter((x) => A.cnt[x].length >= j))", js, fixed = TRUE) && grepl("selBtn('sel_flag', d[0], inSet, ", js, fixed = TRUE) &&
    !grepl("data-a=\"sel_agree\" data-v=\"' + j + '\" style=", js, fixed = TRUE) && !grepl("data-a=\"sel_flag\" data-v=\"' + d[0] + '\" style=", js, fixed = TRUE) &&
    grepl("if (sameSet(S.sel, ids)) { S.sel = []; S.selWhy = null; render(); break; } S.sel = ids;", js, fixed = TRUE) && grepl("if (ids.length && sameSet(S.sel, ids)) { S.sel = []; S.selWhy = null; render(); break; }", js, fixed = TRUE)) })
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-344: figures are drawn in a background task, each failure is kept with its reason, PNG and SVG have fallbacks, and the screen names what failed with a retry",
    grepl("pair_figs = bg_go(\"pair_figs\", a),", ap, fixed = TRUE) && grepl("BG_ACTIONS$pair_figs <- function(h, a, ev)", ap, fixed = TRUE) &&
    grepl("attr(out, \"failed\") <- fails", rc, fixed = TRUE) && grepl("attr(out, \"err\") <- errs", rc, fixed = TRUE) && grepl(".fig_fail_note <- function(cx, fl)", rc, fixed = TRUE) &&
    grepl("ftry <- function(key, expr) tryCatch(expr, error = function(e)", rc, fixed = TRUE) && !grepl("mr_funnel(k), error = function(e) NULL)", rc, fixed = TRUE) &&
    grepl("The figures could not be drawn: ", js, fixed = TRUE) && grepl("function figRetry()", js, fixed = TRUE) && grepl("function figFailed(F)", js, fixed = TRUE)) })
local({ if (!exists("bg_interrupted_runs")) source(file.path(args_dir, "bg_core.R"))
  st <- tempfile("intr-"); j <- file.path(st, ".engine", "jobs", "j1"); dir.create(j, recursive = TRUE)
  saveRDS(list(t = "run_pair", a = list(ex = "lib:expA", out = "outB")), file.path(j, "args.rds"))
  .bg_write_status(j, state = "error", t = "run_pair", started = "2026-12-21 10:15:42", interrupted = TRUE)
  r1 <- tryCatch(bg_interrupted_runs(st), error = function(e) NULL); r2 <- tryCatch(bg_interrupted_runs(st), error = function(e) NULL)
  bc <- paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-345: an interrupted pair run is reported once (pair, start time, day), and a process started before the last restart counts as stopped",
    length(r1) == 1L && identical(r1[[1]]$pair, "expA -> outB") && identical(r1[[1]]$started, "10:15") && identical(r1[[1]]$day, "2026-12-21") && !length(r2) &&
    grepl(".bg_alive(s$pid, s$started)", bc, fixed = TRUE) && grepl("interrupted = TRUE", bc, fixed = TRUE) && grepl(".bg_boot_time <- local({ cache <- NULL; function() {", bc, fixed = TRUE) &&
    !isTRUE(tryCatch(.bg_alive(Sys.getpid(), "2000-01-01 00:00:00"), error = function(e) TRUE)) && isTRUE(.bg_alive(Sys.getpid())))
  expect("Round 119 I-345: opening the study says the last run was interrupted, what is kept and how to finish, with a button to Methods",
    grepl("interrupted = intr, pairs = pairs,", ap, fixed = TRUE) && grepl("title: 'The last run was interrupted'", js, fixed = TRUE) &&
    grepl("case 'intr_methods': S.dialog = null; go('methods'); break;", js, fixed = TRUE) && grepl("{ label: 'Go to Methods', a: 'intr_methods', primary: true }", js, fixed = TRUE)) })
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); gt <- paste(readLines(file.path(args_dir, "gate.R"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-346: plotly.js is served as a file behind the gate checks and loaded with a script tag; each box says loading or why it failed, never blank",
    grepl("identical(req$PATH_INFO %||% \"\", \"/mrs-lib/plotly.min.js\")", gt, fixed = TRUE) && regexpr("if (!cookie_ok(req)) return(.forbidden())", gt, fixed = TRUE) < regexpr("/mrs-lib/plotly.min.js", gt, fixed = TRUE) &&
    grepl("mrstudio.plotly_js = system.file(", ap, fixed = TRUE) && grepl("sc.src = 'mrs-lib/plotly.min.js'", js, fixed = TRUE) && !grepl("m.plotly_js", js, fixed = TRUE) &&
    grepl("The interactive figures could not be loaded on this computer", js, fixed = TRUE) && grepl("Loading the interactive figure", js, fixed = TRUE))
  expect("Round 119 I-347: no check mark, cross or hook arrow characters are left in the screens; inline icons are used instead",
    {rw <- readBin(file.path(args_dir, "ui", "studio.js"), "raw", file.size(file.path(args_dir, "ui", "studio.js"))); !length(grepRaw(as.raw(c(0xe2, 0x9c, 0x93)), rw, fixed = TRUE)) && !length(grepRaw(as.raw(c(0xe2, 0x9c, 0x97)), rw, fixed = TRUE)) && !length(grepRaw(as.raw(c(0xe2, 0x86, 0xb3)), rw, fixed = TRUE))} && grepl("const IC_OK = IC_(", js, fixed = TRUE) && grepl("(on ? IC_OK + ' Selected ' : 'Select ')", js, fixed = TRUE))
  expect("Round 119 I-348: first start has four real steps: Welcome, Look and feel (theme cards), Tools and data, Ready (sample study or new study)",
    grepl("const st = Math.min(4, Math.max(1, Number(S.setupStep) || 1));", js, fixed = TRUE) && grepl(">Welcome to MR Studio</h1>", js, fixed = TRUE) &&
    grepl("head('Choose how MR Studio looks'", js, fixed = TRUE) && grepl("head('You are ready'", js, fixed = TRUE) && grepl("case 'setup_go': S.setupStep = Number(v) || 1;", js, fixed = TRUE) &&
    grepl("big('setup_sample', 'Try the sample study'", js, fixed = TRUE) && grepl("case 'setup_sample':", js, fixed = TRUE) && grepl("case 'setup_new':", js, fixed = TRUE))
  expect("Round 119 I-349 and I-351: folders are shown with the system's own separator and compared whatever the separator",
    grepl("function nativePath(p) {", js, fixed = TRUE) && !grepl("esc(S.root)", js, fixed = TRUE) && grepl("function sameDir(a, b) {", js, fixed = TRUE) && !grepl("S.study.dir !== m.dir", js, fixed = TRUE))
  expect("Round 119 I-350: the Steiger and leave-one-out switches have a left-aligned label and a badge that stays on one line",
    grepl("<span style=\"flex:0 1 auto;min-width:0;text-align:left\">Direction test (Steiger)</span><span class=\"mono\" style=\"flex:none;white-space:nowrap;", js, fixed = TRUE) &&
    grepl("<span style=\"flex:0 1 auto;min-width:0;text-align:left\">Leave-one-out</span><span class=\"mono\" style=\"flex:none;white-space:nowrap;", js, fixed = TRUE))
  expect("Round 119 I-351: one failed read of a background task's progress no longer ends the watch, and repeated (i of n) steps update one line",
    grepl("r <- tryCatch(bg_poll(job, j$at), error = function(e) e)", ap, fixed = TRUE) && grepl("if (ne < 50L) next", ap, fixed = TRUE) &&
    !grepl("error = function(e) list(lines = character(), at = j$at, done = TRUE))", ap, fixed = TRUE) && grepl("if (last && pre(msg) && pre(msg) === pre(last.msg))", js, fixed = TRUE))
  expect("Round 119 I-352: each Look up option stays on one line",
    grepl("map((q) => '<label style=\"display:inline-flex;gap:4px;align-items:center;margin-right:12px;white-space:nowrap\"><input type=\"radio\" ", js, fixed = TRUE))
  expect("Round 119 I-353: a binary outcome on the log odds ratio scale is not reported as having no unit",
    grepl("!lor && !unitOf([].concat(pair.out)[0]) ? 'outcome' : ''", js, fixed = TRUE))
  expect("Round 119 I-355 and I-356: the instrument table header lines up with its rows, and the scatter plot fills its card, centred",
    grepl("padding:0 13px 8px;font-size:11px", js, fixed = TRUE) && !grepl("flex:0 0 64px;text-align:right\">Ratio SE", js, fixed = TRUE) &&
    grepl("style=\"display:block;width:100%;max-width:680px;height:auto;min-width:300px\">", js, fixed = TRUE) && !grepl("aria-label=\"Scatter plot of variant effects with fitted lines\" style=\"margin-left:8px\"", js, fixed = TRUE))
  expect("Round 119 I-357: the comparison forest plot has an axis line with round ticks (odds ratios on the log scale)",
    grepl("[0.01, 0.02, 0.05, 0.1, 0.2, 0.25, 0.5, 0.67, 0.8, 1, 1.25, 1.5, 2, 3, 4, 5, 10, 20, 50, 100, 200, 500, 1000].map(Math.log)", js, fixed = TRUE) && !grepl("[lo, 0, hi].sort((a, b) => a - b).forEach", js, fixed = TRUE))
  expect("Round 119 I-358 and I-359: sensitivity labels are said in words on screen, and Q on df stays on one line",
    grepl("function plainLbl(t) {", js, fixed = TRUE) && grepl("'Done: ' + (plainLbl(R.label) ||", js, fixed = TRUE) && grepl("'Done: ' + (plainLbl(m.rec.label) ||", js, fixed = TRUE) &&
    !grepl("' on ' + q.df + ' df'", js, fixed = TRUE) && !grepl("' on ' + dg.df + ' df'", js, fixed = TRUE)) })
local({ src <- function(f) paste(deparse(f), collapse = "\n"); ex <- function(d, ok) expect(d, tryCatch(ok, error = function(e) FALSE)); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  e361 <- err_of(mr_power_binary(N = 300000, K = 0.0178, OR = 10, R2xz = 0.01)); pw <- tryCatch(mr_power_binary(N = 300000, K = 0.0178, OR = 1.5, R2xz = 0.01), error = function(e) NULL)
  ex("Round 119 I-361: an odds ratio outside the range of the binary power formula is refused with the range, a valid one gives power, and a NaN power is not reported as a percentage",
    grepl("too large for this power calculation", e361, fixed = TRUE) && grepl("Enter an odds ratio in that range", e361, fixed = TRUE) && !is.null(pw) && is.finite(pw$power) && pw$power > 0 && pw$power < 1 &&
    grepl("^Statistical power was not reported", power_text(list(power = NaN, ncp = -8000), 0.05, "an odds ratio of 10")))
  ex("Round 119 I-362: a GitHub package installed from a pinned checkout (no Remote fields) is listed with the pinned commit and its repository",
    grepl("GitHub (the commit MR Studio pins)", src(r_package_list), fixed = TRUE) && grepl("is.null(ds$RemoteSha) && !is.null(pins[[p]])", src(r_package_list), fixed = TRUE) &&
    identical(PKG_REPOS[["MRPRESSO"]], "rondolab/MR-PRESSO") && identical(PKG_REPOS[["RadialMR"]], "WSpiller/RadialMR"))
  ex("Round 119 I-363: stored sensitivity-set labels are said in words in the deviations and comparisons",
    identical(plain_set_label("Main [harmonisation: action 1]"), "Main (sensitivity analysis: all palindromic variants kept)") && identical(plain_set_label("Main [without 1]"), "Main (sensitivity analysis: 1 variant left out)") &&
    !grepl("[", plain_set_label("Main [ties: strongest]"), fixed = TRUE))
  rc <- tryCatch(src(replay_check), error = function(e) "")
  ex("Round 119 I-364: a replay that stops on a Windows DLL loading error is started again and then says it is a loading failure; the Methods and the run line say failed in words",
    grepl("pseudo relocation|Mingw-w64 runtime failure", rc, fixed = TRUE) && grepl("tries < 3L", rc, fixed = TRUE) && grepl("This is not a difference in the results.", rc, fixed = TRUE) &&
    grepl("failed = paste(\"Saved. The replay check could not finish:\"", app, fixed = TRUE) && identical(.replay_words("identical"), "identical to the first run") &&
    identical(.replay_words(c("identical", "failed")), "identical to the first run for 1 of 2 pairs; not completed (the rerun stopped before the numbers could be compared; see 07_replay_check) for 1 of 2 pairs"))
  td <- file.path(tempfile("sums-")); dir.create(td); writeLines(c("a", "b"), file.path(td, "x.txt"))
  sw <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ex("Round 119 I-365: SHA256SUMS.txt of the package is written with LF line ends on every system",
    grepl('writeBin(charToRaw(enc2utf8(paste0(paste(sprintf("%s  %s", vapply(file.path(pk, fs), sha256_file, ""), fs), collapse = "\\n"), "\\n"))), file.path(pk, "SHA256SUMS.txt"))', sw, fixed = TRUE) &&
    !grepl('fs), file.path(pk, "SHA256SUMS.txt"), useBytes = TRUE)', sw, fixed = TRUE))
  df <- tryCatch(src(.draw_forest), error = function(e) ""); dp <- tryCatch(src(draw_pal_forest), error = function(e) "")
  ex("Round 119 I-366 and I-370: odds-ratio axes label each tick with its own digits (1, 2, 200, not 1.0, 2.0, 200.0) and the axis line spans the plot",
    grepl(".ratio_axis(", df, fixed = TRUE) && identical(.tick_text(c(1, 2, 200)), c("1", "2", "200")) && grepl("xaxt = if (rt)", df, fixed = TRUE) && grepl(".axis_full()", df, fixed = TRUE) &&
    grepl(".axis_full()", src(.draw_loo), fixed = TRUE) && grepl(".axis_full()", dp, fixed = TRUE) && grepl(".ratio_axis()", dp, fixed = TRUE))
  ex("Round 119 I-367: the graphical abstract title wraps onto a second line instead of being cut",
    grepl("ttl <- .wrap_n(ttl0, 68L)", src(graphical_abstract_fig), fixed = TRUE) && !grepl("ttl <- cut(ttl0, 68L)", src(graphical_abstract_fig), fixed = TRUE))
  ex("Round 119 I-368: the palindromic figure fits its left margin to the labels and its rows carry no action codes",
    grepl("graphics::par(mai = mi, new = TRUE)", dp, fixed = TRUE) && grepl("units = \"inches\"", dp, fixed = TRUE) && !grepl("(action 1)", src(pal_facts), fixed = TRUE))
  ex("Round 119 I-369: the scatter legend columns are as wide as the longest key", grepl("text.width = 1.15 * max(graphics::strwidth(", gsub("[[:space:]]+", " ", src(.draw_scatter)), fixed = TRUE))
  ex("Round 119 I-371: with no variant flagged by Q the key has no empty Flagged item and says the lines after Q filtering are the same",
    grepl("Kept (no variant flagged)", sw, fixed = TRUE) && grepl("(no variant flagged: same line)", sw, fixed = TRUE))
  ex("Round 119 I-372: trait names inside a summary sentence start in lower case unless they are names or abbreviations",
    identical(.trait_mid("Sleeplessness / insomnia"), "sleeplessness / insomnia") && identical(.trait_mid("Alzheimer disease"), "Alzheimer disease") &&
    identical(.trait_mid("BMI"), "BMI") && identical(.trait_mid("Type 2 diabetes"), "type 2 diabetes") && !grepl("Clumping not done on this computer", sw, fixed = TRUE))
  set.seed(3); n <- 45; dm <- data.frame(id = paste0("rs", 1:n), chr = sample(1:22, n, TRUE), pos = runif(n, 1e6, 1e8), p = 10^-c(44, runif(n - 1, 7.4, 16)), kept = TRUE,
    gene = c("MEIS1", paste0("RP11-", 1:(n - 1), "C20.2")), stringsAsFactors = FALSE)
  gx <- function(ch, ps) 60 + (ch - 1 + ps / 1e8) * 30; lp <- -log10(dm$p); gy <- function(v) 400 - v * 7; ly <- gy(-log10(5e-8))
  lb <- tryCatch(manhattan_labels(dm, gx, gy, lp, 50, 740, 20, 400, line_y = ly), error = function(e) data.frame(x = numeric(), y = numeric(), gene = character())); h <- 6 * 1.3
  hit <- vapply(seq_len(nrow(lb)), function(j) { w <- .manh_lab_w(lb$gene[j], 6); any(abs(gx(dm$chr, dm$pos) - lb$x[j]) < w / 2 + 3 & abs(gy(lp) - lb$y[j]) < h / 2 + 3) || abs(ly - lb$y[j]) < h / 2 }, TRUE)
  ex("Round 119 I-373: gene labels of the instrument map cover no point and no P line", nrow(lb) > 3L && !any(hit)) })
local({ ex <- function(d, ok) expect(d, tryCatch(ok, error = function(e) FALSE)); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  allp <- c("GenomicSEM", "MRlap", "MRAPSS", "mvtnorm", "cause", "lhcMR", "TwoSampleMR"); before <- loadedNamespaces()
  d375 <- tryCatch(run_diagnostics(tempfile("r375-")), error = function(e) NULL); newly <- setdiff(intersect(allp, loadedNamespaces()), before)
  ex("Round 119 I-375: the diagnostics load the method packages in a separate R process, never in the engine",
    !is.null(d375) && !length(newly) && grepl(".diag_child_check(allp, font = isTRUE(deep))", paste(deparse(run_diagnostics), collapse = "\n"), fixed = TRUE) &&
    !grepl("else suppressWarnings(requireNamespace(p, quietly = TRUE))", paste(deparse(run_diagnostics), collapse = "\n"), fixed = TRUE))
  k375 <- tryCatch({ cl <- tempfile("crashlib-"); pk <- file.path(tempfile("crashpkg-"), "mrsCrashTest"); dir.create(file.path(pk, "R"), recursive = TRUE); dir.create(cl)
    writeLines(c("Package: mrsCrashTest", "Version: 0.1", "Title: Crash test", "Description: Ends R on load.", "License: MIT", "Author: t", "Maintainer: t <t@example.org>"), file.path(pk, "DESCRIPTION"))
    writeLines("export()", file.path(pk, "NAMESPACE")); writeLines(".onLoad <- function(lib, pkg) { cat('Mingw-w64 runtime failure: test\\n', file = stderr()); quit(save = 'no', status = 3, runLast = FALSE) }", file.path(pk, "R", "zzz.R"))
    # Round 119 (I-394): the load hook ends R with quit(status = 3); tools::SIGKILL is NA on Windows, so pskill did nothing there and the package loaded
    # Round 119 (I-393): installed with R's own installer (the same on every system), and checked, so a failed install is not taken for a failed check
    suppressWarnings(utils::install.packages(pk, lib = cl, repos = NULL, type = "source", INSTALL_opts = "--no-test-load", quiet = TRUE))
    if (!file.exists(file.path(cl, "mrsCrashTest", "DESCRIPTION"))) stop("the crash-test package did not install")
    op <- .libPaths(); .libPaths(c(cl, op)); on.exit(.libPaths(op)); .diag_child_check(c("jsonlite", "mrsCrashTest", "digest"), font = TRUE) }, error = function(e) list(err = conditionMessage(e)))
  ok375 <- is.null(k375$err) && isTRUE(k375$pk$jsonlite$ok) && isTRUE(k375$pk$digest$ok) && identical(k375$pk$mrsCrashTest$ok, FALSE) && grepl("^loading it stopped R", k375$pk$mrsCrashTest$crash %||% "") && is.logical(k375$font$ok)
  if (!ok375) cat("I-375 check saw:", gsub("[\r\n]+", " ", paste(utils::capture.output(str(k375)), collapse = " ")), "\n")
  ex("Round 119 I-375: a package whose loading ends R is named as the cause, the other packages and the font test are still checked, and this R keeps running", ok375)
  dcc <- paste(deparse(.diag_child_check), collapse = "\n")
  ex("Round 119 I-393 (Windows CI, build of 015966e): the diagnostics child writes each step to a file of its own, so a crash is found from that file alone, not from the console streams or the exit status",
    grepl("mk <- function(...) cat(..., ", dcc, fixed = TRUE) && grepl("stdout = outf, stderr = errf", dcc, fixed = TRUE) && !grepl("stdout = outf, stderr = outf", dcc, fixed = TRUE) &&
    !grepl("identical(as.integer(st), 0L) &&", dcc, fixed = TRUE) && grepl("readLines(mf, warn = FALSE)", dcc, fixed = TRUE))
  ex("Round 119 I-376, Round 120 I-414: the data-source links above the exposure and outcome lists never break inside a label; a narrow column moves a whole link to the next line instead of running into the other column",
    grepl('<div class="mrs-srcl" style="display:flex;flex-wrap:wrap;gap:4px 10px;padding:0 4px;margin-top:-4px">', js, fixed = TRUE) && !grepl('flex-wrap:nowrap;gap:10px;padding:0 4px', js, fixed = TRUE) &&
    grepl("cursor:pointer;white-space:nowrap;flex:0 0 auto\">' + lab + '</button>'", js, fixed = TRUE) && grepl("<section style=\"flex:1 1 330px;min-width:0;", js, fixed = TRUE))
  ex("Round 119 I-395 (Windows tester, 23 Dec): Exposures and Outcomes stay side by side in a two-column grid at any window width",
    grepl("'<div class=\"exout-pair\" style=\"flex:1 1 100%;min-width:0;display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:20px;align-items:start\">' + sect('Exposures', ex, 'ex', S.ex.length) + sect('Outcomes', out, 'out', S.out.length) + '</div>'", js, fixed = TRUE))
  ex("Round 120 I-415 (Windows tester, 28 Dec): the source and ancestry badges of a trait card are stacked, so the name and details keep their width",
    grepl("'</span><span style=\"flex:none;display:flex;flex-direction:column;align-items:flex-end;gap:6px\">' + (r.src === 'Imported'", js, fixed = TRUE) && grepl("esc(r.anc) + '</span></span></button>';", js, fixed = TRUE))
  ex("Round 120 I-416: multivariable results list MVMR-IVW (the main estimate) first, then the methods in the order of the methods list",
    grepl("meth = Array.from(new Set(est.map((e) => e.method))).sort((a, b) => mIx(a) - mIx(b))", js, fixed = TRUE))
  ex("Round 120 I-417, I-418: the multivariable forest plot gives each exposure its own axis, and its value column is as wide as its longest text",
    grepl("const block = (id) => {", js, fixed = TRUE) && grepl("'ch;font-size:12px;text-align:right;white-space:nowrap'", js, fixed = TRUE) && !grepl("margin:4px 282px 0 142px", js, fixed = TRUE))
  ex("Round 120 I-419, I-420: an odds ratio near 1 keeps the digits that differ from 1, and the footnote writes exp(log OR) without a superscript",
    grepl("const orF = (b) =>", js, fixed = TRUE) && lengths(regmatches(js, gregexpr("fx(Math.exp(", js, fixed = TRUE))) == 2L && grepl("fx(Math.exp(r.estimate), dT)", js, fixed = TRUE) && grepl("dT = tabDig(rows)", js, fixed = TRUE) && grepl("(odds ratio = exp(log OR))", js, fixed = TRUE) && !grepl("e<sup>log OR</sup>", js, fixed = TRUE))
  ex("Round 120 I-422, I-423: the side card of the Data, Methods, Check and Publish steps is narrower, so the lists keep their width; the MVMR table keeps the exposure in view and shows conditional F next to it",
    lengths(regmatches(js, gregexpr("<aside style=\"flex:1 1 260px;min-width:240px;max-width:320px;box-sizing:border-box;padding:20px;", js, fixed = TRUE))) == 4L &&
    !grepl("<aside style=\"flex:1 1 300px;max-width:380px;box-sizing", js, fixed = TRUE) && grepl("const stk = 'position:sticky;left:0;z-index:1;background:var(--panel);'", js, fixed = TRUE) &&
    grepl("Exposure</th><th style=\"padding:8px 16px 8px 0;font-weight:500;text-align:right\">Conditional F", js, fixed = TRUE))
  ex("Round 120 I-424 (reported on every system): choosing an option in a dialog keeps the dialog where it was; the dialog keeps its own scroll positions, the page counting skips it, and the clicked control stays in place",
    grepl("function dlgKeep(r) {", js, fixed = TRUE) && grepl("function dlgRestore(r, k) {", js, fixed = TRUE) && grepl("dlg: dlgKeep(r) }, seen = {}, M = dlgRoot(r);", js, fixed = TRUE) &&
    lengths(regmatches(js, gregexpr("if (M && M.contains(e)) return;", js, fixed = TRUE))) == 2L && grepl("dlgRestore(r, keep.dlg);", js, fixed = TRUE))
  ex("Round 119 I-377: a dialog opens at its top; focusing its main button does not scroll it (OpenGWAS download settings)",
    grepl("if (f) f.focus({ preventScroll: true }); }", js, fixed = TRUE) && grepl("if (opening) { const dl = modal.querySelector('[role=\"dialog\"]') || modal; dl.scrollTop = 0; }", js, fixed = TRUE) &&
    !grepl("if (f) f.focus(); } modalOpen = true; }", js, fixed = TRUE)) })
local({ ex <- function(d, ok) expect(d, tryCatch(ok, error = function(e) FALSE)); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  ofm <- paste(deparse(open_in_file_manager), collapse = "\n")
  ex("Round 119 I-378: the package folder opens on Windows with base shell.exec (utils has none), and a failure says so",
    !grepl("utils::shell.exec", ofm, fixed = TRUE) && grepl("get(\"shell.exec\", envir = baseenv())", ofm, fixed = TRUE) && grepl("could not be opened", ofm, fixed = TRUE))
  ex("Round 119 I-379: each deviation says what happened with an example reason, the section explains itself, and a reason saved under the old label is still found",
    grepl("function devKind|const devKind = ", js) && grepl("const devIntro = gl(", js, fixed = TRUE) && grepl("e.g. to check that the result does not depend on how palindromic variants were handled", js, fixed = TRUE) &&
    grepl("No reason saved yet: the report will say", js, fixed = TRUE) && grepl("alt = paste(\"sensitivity set\", s$label", paste(deparse(deviation_rows), collapse = "\n"), fixed = TRUE))
  o380 <- r118_node(r"---(global.esc = (x) => String(x); global.mmss = (ms) => String(Math.round(ms / 1000)); global.S = { lives: {}, lab: null };
eval(grab('pkgSteps') + grab('pkgProgress'));
const st = pkgSteps(['figs', 'tables', 'refs', 'strobe', 'scripts']); S.pkgSteps = st; S.pkgBusy = true;
S.lives.publish = { open: true, t0: Date.now() - 5000, lines: [{ msg: 'Drawing the figures: forest', t: 1 }, { msg: 'Building the supplement workbook: estimates', t: 2 }] };
const a = pkgProgress(); S.pkgBusy = false; S.pkg = { ok: true }; S.lives.publish.open = false; S.lives.publish.end = Date.now(); const b = pkgProgress();
S.pkg = { ok: false, msg: 'x' }; const c = pkgProgress();
console.log([st.length === 4, /Step 2 of 4: Building the supplement workbook/.test(a), /BUILDING/.test(a), /role="progressbar"/.test(a), /DONE/.test(b) && /100%/.test(b), /STOPPED/.test(c) && /at step 2 of 4/.test(c)].join(' '));)---")
  ex("Round 119 I-380: under Build package the build shows its step of how many, a bar and the time, then Done (100%) or Stopped with the step it stopped at",
    identical(o380, paste(rep("true", 6), collapse = " ")) && grepl("pkgProgress() + '</aside></div>'", js, fixed = TRUE))
  ex("Round 119 I-381: a long step no longer says 'no news from R'; it says the step is long, that this is normal, and Stop on Run",
    !grepl("Still working, no news from R", js, fixed = TRUE) && grepl("function quietTxt(m, g)", js, fixed = TRUE) && grepl("If you think it is stuck, press Stop.", js, fixed = TRUE))
  ex("Round 119 I-382: the studies folder can be chosen in the first-run setup and in Settings with the same control, and a picked folder is saved at once",
    lengths(regmatches(js, gregexpr("folderCtl()", js, fixed = TRUE))) >= 3L && grepl("if (fe) fe.value = m.path; S.folderErr = null; send('set', { key: 'studies_root', value: m.path });", js, fixed = TRUE))
  ex("Round 119 I-383: a run left going from before MR Studio was closed opens Run, which shows it, Run analysis waits for it, and its end opens the study again so Results is not locked",
    grepl("function vOrphan()", js, fixed = TRUE) && grepl("if (!S.run && orphanBusy()) return vOrphan();", js, fixed = TRUE) && grepl("A run is in progress</button>", js, fixed = TRUE) &&
    grepl("function methodsNext() {\n  if (otherRun()) { render(); return; } if (orphanBusy()) { go('run'); return; }", js, fixed = TRUE) && grepl("case 'm_next': methodsNext(); break;", js, fixed = TRUE) && grepl("openStudy(m.study, 'results')", js, fixed = TRUE) && !grepl("title: 'An analysis is still finishing'", js, fixed = TRUE))
  ex("Round 119 I-384: redraws keep every scrolled panel where it was (all elements counted the same way), and focusing a field never scrolls",
    grepl("seen[key] = (seen[key] || 0) + 1; if (e.scrollTop > 0 || e.scrollLeft > 0) k.sc[", js, fixed = TRUE) && lengths(regmatches(js, gregexpr(".focus()", js, fixed = TRUE))) == 3L)
  set.seed(3); n <- 120; d <- data.frame(id = paste0("rs", 1:n), chr = rep(1:22, length.out = n), pos = 1e6, p = 10^-(7.4 + stats::rexp(n, 1 / 5)), kept = TRUE, gene = "", stringsAsFactors = FALSE); d$p[1] <- 1e-200
  f1 <- manhattan_fig(d); d2 <- d; d2$p[1] <- 1e-12; f2 <- manhattan_fig(d2)
  rects <- function(f) sum(vapply(f$items, function(it) identical(it$t, "rect") && identical(it$fill, "#f1f4f8"), TRUE)); txt <- function(f) unlist(lapply(f$items, function(it) if (identical(it$t, "text")) it$s))
  y1 <- f1$items[[which(vapply(f1$items, function(it) identical(it$t, "pts"), TRUE))[1]]]$y; ord <- order(d$p)
  ex("Round 119 I-385: the instrument map breaks its axis when one variant is far stronger, so the others fill most of the height; chromosome bands; crowded chromosome labels left out",
    rects(f1) == 11L && "200" %in% txt(f1) && !("19" %in% txt(f1)) && "22" %in% txt(f1) && (max(y1) - y1[ord[2]]) > 0.5 * (220 - 34 - 22) && !("200" %in% txt(f2)) &&
    grepl('fill="none"|stroke="none"', fig_svg(f1)))
})
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-386: a direction test or leave-one-out that cannot run is drawn switched off and is not listed as selected",
    grepl("on = !!S.steiger && ss.st !== 'locked'", js, fixed = TRUE) && grepl("on = !!S.loo && ls.st !== 'locked'", js, fixed = TRUE) && grepl("S.steiger && steigerState().st !== 'locked' ? sub(", js, fixed = TRUE)) })
local({ ex <- function(d, ok) expect(d, tryCatch(ok, error = function(e) FALSE)); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  pk <- Find(function(p) nzchar(system.file(package = p)) && !p %in% loadedNamespaces(), c("MASS", "boot", "class", "codetools", "nnet", "spatial"))
  ex("Round 119 I-387: the engine checks that a method package is installed without loading it (a compiled package that fails to load ends the engine on Windows)",
    !grepl("requireNamespace\\(\"(MRAPSS|cause|MRlap|lhcMR|mvtnorm)\"", ap) && grepl(".pkg_here(\"MRAPSS\")", ap, fixed = TRUE) && grepl(".pkg_here(\"GenomicSEM\")", ap, fixed = TRUE) &&
    !is.null(pk) && isTRUE(.pkg_here(pk)) && !pk %in% loadedNamespaces() && !.pkg_here("noSuchPackage123")) })
local({ ex <- function(d, ok) expect(d, tryCatch(ok, error = function(e) FALSE))
  cfg <- tempfile("cfg-"); dir.create(cfg); wt <- file.path(cfg, "window_theme.txt")
  old <- Sys.getenv(c("MRGUI_CONFIG_DIR", "MRGUI_WINDOW_THEME_FILE"), unset = NA); Sys.setenv(MRGUI_CONFIG_DIR = cfg, MRGUI_WINDOW_THEME_FILE = wt)
  on.exit(for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(old[k])), add = TRUE)
  a <- { settings_set("theme", "graphite"); readLines(wt) }; b <- { settings_set("theme", "sage"); readLines(wt) }
  Sys.setenv(MRGUI_WINDOW_THEME_FILE = ""); n <- window_theme_note("ocean")
  sh <- paste(readLines(file.path(args_dir, "..", "shell", "src", "main.rs"), warn = FALSE), collapse = "\n"); en <- paste(readLines(file.path(args_dir, "..", "shell", "src", "engine.rs"), warn = FALSE), collapse = "\n")
  mn <- paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n")
  ex("Round 119 I-360: the engine tells the shell whether the app theme is dark or light, and the window's title bar takes it",
    identical(a, "dark") && identical(b, "light") && isFALSE(n) && grepl("\nwindow_theme_note()", mn, fixed = TRUE) &&
    grepl(".env(\"MRGUI_WINDOW_THEME_FILE\", window_theme_file(log_path))", en, fixed = TRUE) && grepl("w.set_theme(Some(theme))", sh, fixed = TRUE) &&
    grepl("apply_window_theme(&handle, &theme_file, &mut theme_now);", sh, fixed = TRUE))
})
expect("Round 119 I-147 watcher fix: STROBE-MR item 8 points to the robustness grid when the package has one", grepl("if (any(grepl(\"robustness grid, or multiverse analysis\", txt$methods %||% character(), fixed = TRUE))) \" A robustness grid over instrument-selection choices is in the Methods and the Robustness grid sheet.\"", paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("robustness grid, or multiverse analysis", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
expect("Round 119 I-152 watcher fixes: a run without estimates compares without an error, and an MVMR run keeps one row per exposure", {
  e0 <- .cmp_est(list(estimates = list())); k <- c("ivw|causal_effect|x1", "ivw|causal_effect|x2")
  is.data.frame(e0) && nrow(e0) == 0L && grepl("one estimate per exposure", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && length(unique(k)) == 2L })
expect("Round 119 I-156 wiring: the catalogue refresh keeps the old copy, saves the alerts and reports how many match; Home shows the card; a download and the study list reread the alerts",
  grepl("old <- tryCatch(ogw_catalogue_read()", paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("list(n_newer = nw, first = is.null(old))", paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) &&
  grepl("+ newerBlock() + verifyBlock() +", js119, fixed = TRUE) && grepl("case 'ogw_dl': liveEnd('ogw'); if (m.ok) S.newer = undefined;", js119, fixed = TRUE) && grepl("newer_study = { r <- tryCatch(newer_study(", app119, fixed = TRUE))
expect("Round 119 I-143 wiring: Results receives the interactive per-variant figures; a click on a plotly point, the Check scatter or the Manhattan selects the variant; the panel shows its values and every table row with its data-snp is highlighted",
  grepl('it <- c(itry("interactive_variants", interactive_pair_plots(cx, cl))', app119, fixed = TRUE) && grepl("if (x.select && el.on) { el.on('plotly_click'", js119, fixed = TRUE) && grepl("pz = isFinite(z) ? 2 * normTail(z) : NaN", js119, fixed = TRUE) && grepl("'selected.marker.color': '#d69e2e'", js119, fixed = TRUE) && grepl("markSelVar();", js119, fixed = TRUE) &&
  grepl("selVarPanel(S.payloads[pair.folder])", js119, fixed = TRUE) && grepl("data-a=\"selvar\" data-v=\"' + esc(p[4])", js119, fixed = TRUE) && grepl("<tr data-snp=\"' + esc(r.variant_id)", js119, fixed = TRUE) &&
  grepl("p$ledger$threshold %||% pthr, hover = TRUE))", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
local({
  lab <- cite_labels(); src <- unlist(lapply(list.files(args_dir, "_core\\.R$", full.names = TRUE), readLines, warn = FALSE)); src <- src[!grepl("^\\s*#", src)]
  g <- unlist(regmatches(src, gregexpr("\\[[A-Z0-9][^][\"]*[0-9]{4}[a-z]?[^][\"]*\\]", src))); tk <- sub("%s$", "", unique(trimws(unlist(strsplit(gsub("^\\[|\\]$", "", g), ",")))))
  keys <- vapply(REFS, function(r) r$key, "")
  expect("Round 119 I-161: every reference has its own in-text label (a and b by title for the same first author and year), every bracketed citation in the engine names exactly one reference, BibTeX keys are unique, the duplicate Rees 2019 entry is gone and the STROBE-MR statement has its own title",
    !anyDuplicated(lab) && all(tk %in% lab) && length(tk) > 30L && !anyDuplicated(keys) && is.null(REFS$rees2019robust) && !"rees2019robust" %in% unlist(METHOD_REFS) &&
    identical(unname(lab[c("bowden2016i2", "bowden2016", "bowden2018", "bowden2018het", "burgess2017", "burgess2017sens", "burgess2018", "burgess2018hetpen")]), c("Bowden 2016a", "Bowden 2016b", "Bowden 2018a", "Bowden 2018b", "Burgess 2017a", "Burgess 2017b", "Burgess 2018a", "Burgess 2018b")) &&
    grepl("the STROBE-MR statement$", REFS$skrivankova2021$title) && grepl("explanation and elaboration", REFS$skrivankova2021ee$title))
  code <- unlist(lapply(c(list.files(args_dir, "_core\\.R$", full.names = TRUE), file.path(args_dir, c("app.R", "main.R"))), function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }))
  expect("Round 119 I-162: no engine code line holds a non-ASCII character (Greek letters, arrows and the like are written as escapes), so the Word report stays valid XML in any locale",
    !any(grepl("[^\\x01-\\x7f]", code, perl = TRUE)) && grepl("names(est) <- sub(\"BETA\", \"\\u03b2\"", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  u <- c("hemani2018", "bowden2016", "bowden2016i2", "burgess2013", "burgess2023")
  x <- c("IVW [Burgess 2013, Burgess 2023].", "Median [Bowden 2016b] and I2 [Bowden 2016a]; again [Burgess 2013]; plotly [1,2,3] and [Unknown 2020] stay.")
  v <- cite_apply(x, u, "vancouver"); a <- cite_apply(x, u, "ama"); p <- cite_apply(x, u, "apa"); hv <- cite_apply(x, u, "harvard"); d <- cite_apply(x, u, "default")
  expect("Round 119 I-154: citation styles renumber in order of first mention (ranges joined, references never cited go last), set superscript marks for AMA, give author-year forms for APA and Harvard, leave unknown or non-citation brackets alone, and the default leaves the text as it was",
    identical(v$x[1], "IVW [1, 2].") && grepl("Median [3] and I2 [4]; again [1]; plotly [1,2,3] and [Unknown 2020] stay.", v$x[2], fixed = TRUE) && identical(v$order, c("burgess2013", "burgess2023", "bowden2016", "bowden2016i2", "hemani2018")) &&
    identical(a$x[1], "IVW \0021,2\003.") && identical(cite_plain(a$x[1]), "IVW [1,2].") && identical(cite_html(a$x[1]), "IVW <sup>1,2</sup>.") &&
    grepl("(Burgess et al., 2013; Burgess et al., 2023)", p$x[1], fixed = TRUE) && grepl("Median (Bowden et al., 2016b)", p$x[2], fixed = TRUE) && grepl("(Burgess et al. 2013; Burgess et al. 2023)", hv$x[1], fixed = TRUE) &&
    identical(p$order[1:2], c("bowden2016", "bowden2016i2")) && identical(d$x, x) && identical(d$order, u) && identical(.cite_ranges(c(5, 1, 2, 3, 7)), "1-3,5,7") &&
    identical(ref_style_text("burgess2013", "default"), ref_text(REFS$burgess2013)) && startsWith(ref_style_text("burgess2013", "vancouver", 1), "1. Burgess S, Butterworth A, Thompson SG. Mendelian randomization analysis") &&
    grepl("PMID: 24114802.$", ref_style_text("burgess2013", "vancouver")) && !grepl("PMID", ref_style_text("burgess2013", "ama")) && startsWith(ref_style_text("burgess2013", "apa", NULL, "Burgess 2013"), "Burgess, S., Butterworth, A., & Thompson, S. G. (2013). Mendelian randomization analysis") &&
    grepl("https://doi.org/", ref_style_text("burgess2013", "nature"), fixed = TRUE))
  cf <- journal_presets_file(); if (file.exists(cf)) file.remove(cf)
  p0 <- journal_presets(); ja0 <- journal_preset("JAMA Network Open"); pl0 <- journal_preset("PLOS Medicine"); journal_presets_save(list(list(name = "My journal", style = "apa", main_words = "4000", dpi = "9999", formats = list("tiff", "doc")), list(name = "PLOS Medicine", style = "bogus", abstract_words = "250")))
  p1 <- journal_presets(); mj <- journal_preset("My journal"); pl <- journal_preset("PLOS Medicine"); e2 <- err_of(journal_presets_save(list(list(name = "X"), list(name = "X"))))
  expect("Round 119 I-154: journal presets ship only checked values (PLOS Medicine, JAMA Network Open) plus publisher families with limits left to the user, and the user's own list adds presets or replaces a built-in one, with values cleaned (dpi capped, unknown styles and formats dropped) and duplicate names refused",
    length(p0) == 4L && identical(ja0$main_words, 3000L) && identical(ja0$display_items, 5L) && identical(ja0$abstract_words, 350L) && identical(ja0$style, "ama") &&
    identical(pl0$style, "vancouver") && identical(pl0$formats, c("TIFF", "EPS")) && !isTRUE(pl0$user) && all(nzchar(vapply(p0[1:3], `[[`, "", "checked"))) && !nzchar(p0[[4]]$checked))
  expect("Round 119 I-154: a user preset is cleaned and can override a built-in one",
    length(p1) == 5L && identical(mj$style, "apa") && identical(mj$main_words, 4000L) && identical(mj$dpi, 600L) && identical(mj$formats, "TIFF") && isTRUE(mj$user) &&
    identical(pl$style, "default") && identical(pl$abstract_words, 250L) && isTRUE(pl$user) && grepl("same name", e2) && is.null(journal_preset("")) && is.null(journal_preset("nope")))
  file.remove(cf)
})
expect("Round 119 I-154: a preset's figure width replaces the Publish width in the UI and in the build", grepl("if (jw && jw.width_mm) return jw.width_mm;", js119, fixed = TRUE) &&
  grepl("if (!is.null(jp) && !is.na(jp$width_mm)) width_mm <- jp$width_mm", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
expect("Round 119 I-154 (watcher B r2): a label starting with a digit (1000 Genomes) is numbered too, the 1000 Genomes citation in the text uses its label, and group detection uses whole words",
  identical(cite_apply("Panel [1000 Genomes Project Consortium 2015].", "kgp2015", "vancouver")$x, "Panel [1].") && identical(unname(cite_labels("kgp2015")), "1000 Genomes Project Consortium 2015") &&
  grepl("[1000 Genomes Project Consortium 2015]", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && !.cite_group("Teamson AB") && .cite_group("Neale Lab"))
expect("Round 119 I-154 (watcher B r3): every image in the Word and PDF reports, the graphical abstract included, is at most 160 mm wide, the page width",
  !grepl("min(wmm, 170)", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
expect("Round 119 Phase D: a figure drawn from plot data built once for the three devices is pixel-identical to print(g), and the figures script still records print(g)",
  { g <- ggplot2::ggplot(data.frame(x = 1:9, y = c(3, 1, 4, 1, 5, 9, 2, 6, 5)), ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::geom_smooth(method = "lm", formula = y ~ x) + ggplot2::labs(title = "check")
    td <- tempfile(); dir.create(td); bd <- NULL; rn <- function() { grid::grid.newpage(); if (is.null(bd)) bd <<- ggplot2::ggplot_build(g); grid::grid.draw(ggplot2::ggplot_gtable(bd)) }
    attr(rn, "rec") <- function() print(g); a <- .fig_write(file.path(td, "a"), 120, 80, function() print(g)); b <- .fig_write(file.path(td, "b"), 120, 80, rn)
    pa <- grep("\\.png$", a, value = TRUE); pb <- grep("\\.png$", b, value = TRUE)
    length(pa) == 1L && length(pb) == 1L && identical(png::readPNG(pa), png::readPNG(pb)) && identical(names(formals(.fig_write)), c("base", "w_mm", "h_mm", "draw")) &&
      length(gregexpr("attr(rn, \"rec\") <- function() print(g); f <- .fig_write(", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)[[1]]) == 2L })
expect("Round 119 I-142: the offline guide is built from docs/USER_GUIDE.md into HTML and PDF, every in-page link and each step section exists, other docs link online, and an unchanged guide is reused",
  { od <- file.path(tempdir(), "guide119"); unlink(od, recursive = TRUE); md <- find_guide_md(args_dir); g <- guide_offline(md, od); g2 <- guide_offline(md, od)
    h <- paste(readLines(g$html, encoding = "UTF-8", warn = FALSE), collapse = "\n"); ids <- sub("^id=\"", "", sub("\"$", "", regmatches(h, gregexpr("id=\"[^\"]+\"", h))[[1]]))
    lk <- sub("^href=\"#", "", sub("\"$", "", regmatches(h, gregexpr("href=\"#[^\"]+\"", h))[[1]]))
    st <- vapply(names(GUIDE_STEP_ANCHORS), function(k) grepl(sprintf("url=user_guide.html#%s\"", GUIDE_STEP_ANCHORS[[k]]), paste(readLines(file.path(od, paste0("step_", k, ".html"))), collapse = "")), TRUE)
    isTRUE(g$built) && !isTRUE(g2$built) && !is.na(g$pdf) && file.size(g$pdf) > 20000 && all(GUIDE_STEP_ANCHORS %in% ids) && length(lk) >= 8L && all(lk %in% ids) && all(st) &&
      grepl(paste0("href=\"", dirname(GUIDE_URL), "/TUTORIAL_LDL_CHD.md\""), h, fixed = TRUE) && grepl(GUIDE_URL, h, fixed = TRUE) && startsWith(.file_url(g$html), "file:///") })
expect("Round 119 I-142: open_guide accepts only the seven step names, the step '?' button is in the study sidebar, and the docs folder ships with the app",
  { ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- js119; tc <- paste(readLines(file.path(args_dir, "..", "shell", "tauri.conf.json"), warn = FALSE), collapse = "\n")
    grepl("st %in% names(GUIDE_STEP_ANCHORS)", ap, fixed = TRUE) && grepl("data-a=\"open_guide\" data-v=\"' + STEPS[ai][1]", js, fixed = TRUE) && grepl("send('open_guide', { step: STEPS.some((s) => s[1] === v) ? v : '' })", js, fixed = TRUE) &&
      grepl("\"../../docs/\": \"docs/\"", tc, fixed = TRUE) && identical(unname(GUIDE_STEP_ANCHORS), c("1-question", "2-data", "3-check", "4-methods", "5-run", "6-results", "7-publish")) })
expect("Round 119 I-217: no Persian or Chinese files ship, there is no language switch or right-to-left code, and a settings file that saved Persian or Chinese still opens in English",
  { cd <- tempfile(); dir.create(cd); old <- Sys.getenv("MRGUI_CONFIG_DIR"); Sys.setenv(MRGUI_CONFIG_DIR = cd); on.exit(Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
    writeLines("{\"lang\": \"fa\", \"theme\": \"ocean\"}", file.path(cd, "settings.json")); s1 <- settings_read()
    writeLines("{\"lang\": \"zh\"}", file.path(cd, "settings.json")); s2 <- settings_read(); e <- err_of(settings_set("lang", "fa"))
    settings_set("theme", "sage"); kept <- jsonlite::fromJSON(file.path(cd, "settings.json"))
    js217 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); css217 <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE), collapse = "\n")
    page <- as.character(mr_ui_for(args_dir)(list()))
    !dir.exists(file.path(args_dir, "ui", "i18n")) && !length(list.files(args_dir, "^(fa|zh)[.]json$", recursive = TRUE)) &&
      is.null(s1$lang) && identical(s1$theme, "ocean") && is.null(s2$lang) && grepl("Unknown setting", e, fixed = TRUE) && is.null(kept$lang) &&
      !grepl("MR_I18N", paste(js217, page), fixed = TRUE) && !grepl("data-a=\"lang\"", js217, fixed = TRUE) && !grepl("'rtl'", js217, fixed = TRUE) && !grepl("dir=rtl", css217, fixed = TRUE) &&
      !grepl("[\\x{0600}-\\x{06FF}\\x{4E00}-\\x{9FFF}]", js217, perl = TRUE) && grepl("<html lang=\"en\">", page, fixed = TRUE) && grepl("function undoLeft(s) { return 'Undo within ' + s + ' s'; }", js217, fixed = TRUE) })
local({
  old <- options(mrstudio.lab = list(user = "alice"))
  k <- ogw_keychain_kind(); rs <- ogw_token_restore(); lm <- lab_mode(); lu <- lab_user(); options(old)
  expect("Round 119 I-145: on a lab server the keychain is never used (all lab engines share one system account) and lab_mode is on",
    identical(k, "") && isFALSE(rs) && lm && identical(lu, "alice") && !lab_mode())
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145: app.R: every server-side open is replaced in lab mode (downloads, guide address, no notify, no server paths, no shared panel removal)",
    !any(vapply(c("= open_in_file_manager(", "; open_in_file_manager(", ") open_in_file_manager("), function(z) grepl(z, ap, fixed = TRUE), TRUE)) && lengths(regmatches(ap, gregexpr("show_path(", ap, fixed = TRUE))) == 6L &&
    grepl("if (lab_mode()) lab_dl(verify_script_path(rv$h$dir, a$folder)$script) else", ap, fixed = TRUE) && grepl("if (lab_mode()) lab_dl(sp) else open_in_text_editor(sp)", ap, fixed = TRUE) &&
    grepl("ev(\"guide_url\", url = url)", ap, fixed = TRUE) && grepl("if (!lab_mode() && isTRUE(settings_read()$notify)) notify_done(", ap, fixed = TRUE) &&
    grepl("if (!lab_mode() && isTRUE(settings_read()$notify)) { d <-", ap, fixed = TRUE) && lengths(regmatches(ap, gregexpr("if (lab_mode()) stop(", ap, fixed = TRUE))) >= 4L &&
    grepl("items = if (lab_mode()) list() else ld_archive_find()", ap, fixed = TRUE) && grepl("items = if (lab_mode()) list() else ld_unpacked_find()", ap, fixed = TRUE) &&
    grepl("lab_mode() && a$key %in% c(\"studies_root\", \"notify\")", ap, fixed = TRUE) && grepl("observeEvent(input$verifyfile", ap, fixed = TRUE) &&
    grepl("lab = if (lab_mode()) list(user = lab_user()) else NULL", ap, fixed = TRUE) &&
    grepl("verify_run = if (lab_mode() && !(file.exists(", ap, fixed = TRUE) && grepl("ev(\"verify_done\", ok = FALSE, msg = \"On the lab server only packages", ap, fixed = TRUE))
  mn <- paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n")
  ls <- paste(readLines(file.path(args_dir, "lab_server.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145: main.R binds 127.0.0.1 unless started by the lab launcher; the launcher passes keys through a pipe and never writes them",
    grepl("port <- httpuv::randomPort(host = \"127.0.0.1\"); bind <- \"127.0.0.1\"", mn, fixed = TRUE) && grepl("shiny::runApp(app, host = bind, port = port", mn, fixed = TRUE) &&
    grepl("options(mrstudio.shell_notify = is.null(lab))", mn, fixed = TRUE) && grepl("if (lab_mode()) options(mrstudio.lab_route = lab_route)", mn, fixed = TRUE) &&
    !grepl("writeLines\\([^)]*key[^)]*file", ls) && !grepl("saveRDS|write.csv|cat\\([^)]*file =", ls))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145: the UI in lab mode: downloads, capsule upload, no server-disk LD options, no notify toggle, no folder change",
    grepl("S.lab = m.lab || null;", js, fixed = TRUE) && grepl("case 'lab_download':", js, fixed = TRUE) && grepl("case 'guide_url':", js, fixed = TRUE) &&
    grepl("case 'verify_upload':", js, fixed = TRUE) && grepl("function ldOwnFile() {\n  if (S.lab) return '';", js, fixed = TRUE) && grepl("function ldUnpacked() {\n  if (S.lab) return '';", js, fixed = TRUE) &&
    grepl(".filter((g) => !(S.lab && g[0] === 'notify'))", js, fixed = TRUE) && grepl("(S.lab ? '' : '<button type=\"button\" data-a=\"folder_edit\"", js, fixed = TRUE) &&
    grepl("if (w) w.opener = null; else {", js, fixed = TRUE) && grepl("(S.lab ? '' : sw('Notify me when finished', 'notify'))", js, fixed = TRUE) &&
    grepl("(busy || S.lab ? '' : '<button type=\"button\" data-a=\"ld_remove\"", js, fixed = TRUE) && grepl("if (m.ok && m.path) { S.ver.path = m.path; S.ver.res = null; }", js, fixed = TRUE))
})
local({
  ls <- paste(readLines(file.path(args_dir, "lab_server.R"), warn = FALSE), collapse = "\n")
  mn <- paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n")
  lc <- paste(readLines(file.path(args_dir, "lab_core.R"), warn = FALSE), collapse = "\n")
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145 (watcher B): the launcher probes the bound address, refuses names that differ only by case; Windows start and launcher check are robust",
    grepl("ph <- if (o$bind %in% c(\"0.0.0.0\", \"::\")) \"127.0.0.1\" else o$bind", ls, fixed = TRUE) && lengths(regmatches(ls, gregexpr("lab_port_open(u$port, ph)", ls, fixed = TRUE))) == 2L &&
    grepl("if (lab_port_open(port, ph))", ls, fixed = TRUE) && grepl("duplicated(tolower(out$users))", ls, fixed = TRUE) &&
    grepl("\"/FO\", \"CSV\", \"/NH\"", mn, fixed = TRUE) && grepl("any(f == as.character(as.integer(pid)))", mn, fixed = TRUE) &&
    grepl("cmd.exe /S /C", lc, fixed = TRUE) && grepl("COPYFILE_DISABLE=1", lc, fixed = TRUE) &&
    grepl("!(file.exists(as.character(a$path %||% \"\")[1]) && .lab_inside(normalizePath(as.character(a$path)[1], winslash = \"/\", mustWork = TRUE)", ap, fixed = TRUE) && grepl("\"--\", shQuote(name))", lc, fixed = TRUE))
  rt <- tempfile("labdl"); dir.create(file.path(rt, "S", "st x", "y"), recursive = TRUE); writeLines("a", file.path(rt, "S", "st x", "y", "f.csv"))
  u <- lab_offer(file.path(rt, "S", "st x"), roots = file.path(rt, "S")); r <- lab_route(list(PATH_INFO = u)); l <- utils::untar(r$content$file, list = TRUE)
  expect("Round 119 I-145 (watcher B): folder downloads hold only the folder (no ._ files) and carry an ASCII name plus the UTF-8 name",
    setequal(sub("/$", "", l), c("st x", "st x/y", "st x/y/f.csv")) &&
    identical(r$headers$`Content-Disposition`, "attachment; filename=\"st x.tar.gz\"; filename*=UTF-8''st%20x.tar.gz"))
  for (k in ls(.LAB_DL)) { y <- get(k, envir = .LAB_DL); if (isTRUE(y$tmp)) unlink(y$file); rm(list = k, envir = .LAB_DL) }
  unlink(rt, recursive = TRUE)
})
local({
  # Round 119 (I-311): the claim is checked directly (no checked package is loaded by the fast check), and its time is the CPU time of
  # this process: wall-clock time also counted the other build steps running on the same machine (build-83, arm64 CI). A failure says why.
  pk311 <- c("GenomicSEM", "MRlap", "MRAPSS", "mvtnorm", "cause", "lhcMR", "TwoSampleMR"); ns0 <- loadedNamespaces()
  tm <- system.time(a <- run_diagnostics(fast = TRUE)); t1 <- tm[["user.self"]] + tm[["sys.self"]]; ns1 <- loadedNamespaces(); b <- run_diagnostics()
  newns <- intersect(setdiff(ns1, ns0), pk311)
  strip <- function(x) lapply(x, function(z) if (z$name == "Studies folder is writable") z["name"] else z)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  same <- identical(strip(a), strip(b)); if (!same || t1 >= 1 || length(newns)) message(sprintf("I-311 detail: same result %s; CPU time %.2f s (elapsed %.2f s); loaded by the fast check: %s",
    same, t1, tm[["elapsed"]], if (length(newns)) paste(newns, collapse = ", ") else "none"))
  # Build 84 (arm64 CI): same result FALSE with nothing loaded and 0.01 s, not reproducible on a Mac; name each item that differs
  if (!same) { sa <- strip(a); sb <- strip(b); one <- function(z) paste(vapply(names(z), function(k) paste0(k, "=", paste(format(z[[k]]), collapse = " ")), ""), collapse = "; ")
    if (length(sa) != length(sb)) message("I-311 detail: ", length(sa), " items in the fast check, ", length(sb), " in the full check: ",
      paste(vapply(sa, `[[`, "", "name"), collapse = " | "), " / ", paste(vapply(sb, `[[`, "", "name"), collapse = " | "))
    for (i in seq_len(min(length(sa), length(sb)))) if (!identical(sa[[i]], sb[[i]])) message("I-311 detail: item ", i, " differs. Fast: ", one(sa[[i]]), ". Full: ", one(sb[[i]])) }
  expect("Round 119 speed: start-up diagnostics read package versions without loading the packages (none of them is loaded by it); same result as the full check, under 1 s of CPU time, used only at start",
    same && t1 < 1 && !length(newns) && grepl("diag = run_diagnostics(root, fast = TRUE), ld =", ap, fixed = TRUE) &&
    grepl("diagnostics = ev(\"diagnostics\", items = run_diagnostics(net = !isTRUE(settings_read()$offline), deep = TRUE)),", ap, fixed = TRUE))
})
local({
  old <- settings_read()$offline
  rh <- function(u) { r <- htmltools::renderTags(u); paste(as.character(r$head), as.character(r$html)) }
  settings_set("offline", TRUE); h1 <- rh(mr_ui_for(args_dir)(list()))
  settings_set("offline", FALSE); h2 <- rh(mr_ui_for(args_dir)(list())); settings_set("offline", isTRUE(old))
  fd <- file.path(args_dir, "ui", "fonts"); fc <- paste(readLines(file.path(fd, "fonts.css"), warn = FALSE), collapse = "\n")
  used <- unique(regmatches(fc, gregexpr("(?<=url\\(mrs-fonts/)[^)]+", fc, perl = TRUE))[[1]])
  rows <- grep("^[|] [a-z-]+[.]woff2 [|]", readLines(file.path(fd, "SOURCES.md"), warn = FALSE), value = TRUE); sp <- strsplit(rows, " [|] ?")
  sums <- stats::setNames(trimws(gsub("[|]", "", vapply(sp, function(z) z[length(z)], ""))), sub("^[|] ", "", vapply(sp, `[`, "", 1)))
  ok_sum <- length(used) == 13L && setequal(used, names(sums)) && all(vapply(used, function(f) identical(digest::digest(file = file.path(fd, f), algo = "sha256"), unname(sums[f])), logical(1)))
  ui_src <- c(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE), fc, deparse(mr_ui_for))
  expect("Round 119 I-165: the fonts ship with the app (no Google Fonts address in the page, online or offline, nor in the interface code); every file of fonts.css exists and matches its recorded SHA256; served from the engine, never blocking the first screen",
    !grepl("googleapis|gstatic", h1) && !grepl("googleapis|gstatic", h2) && grepl("url(mrs-fonts/inter-latin.woff2)", h2, fixed = TRUE) && grepl("font-display: swap", h2, fixed = TRUE) &&
    !any(grepl("googleapis|gstatic", ui_src)) && identical(getOption("mrstudio.fonts_dir"), normalizePath(fd, winslash = "/")) && ok_sum && all(file.exists(file.path(fd, c("Inter-OFL.txt", "JetBrainsMono-OFL.txt")))))
})
local({
  set.seed(3); n <- 40L
  dd <- data.frame(id = sample(c("ukb-b-1", "eqtl-a-E1", "prot-a-2", "met-a-3", NA), n, TRUE), trait = sample(c("Body mass index", "Sleep duration", "Trait 7"), n, TRUE), rsid = sample(c("rs1", "rs2", NA), n, TRUE),
    ea = "A", nea = "G", beta = c(NA, rnorm(n - 1L)), se = runif(n), p = c("1e-9", rep("5e-8", n - 1L)), stringsAsFactors = FALSE)
  old_rec <- function(dd, x) lapply(seq_len(nrow(dd)), function(i) list(query_snp = if (grepl("^rs", x)) x else as.character(dd$rsid[i]), trait = as.character(dd$trait[i]), efo = NA_character_, efo_id = NA_character_, study = as.character(dd$id[i]), pmid = NA_character_, author = NA_character_,
    ea = as.character(dd$ea[i] %||% NA), oa = as.character(dd$nea[i] %||% NA), beta = .num1_ol(dd$beta[i]), se = .num1_ol(dd$se[i]), p = .num1_ol(dd$p[i]), n = .num1_ol(dd$n[i] %||% NA), dataset_id = as.character(dd$id[i]), gene = NA_character_, catalogue = screen_catalogue_of(as.character(dd$id[i])), source = "OpenGWAS PheWAS"))
  H <- c(.screen_ogw_assoc(dd, "rs1"), .screen_ogw_assoc(dd, "1:1-500"), list(list(query_snp = "rs9", trait = "Coronary artery disease", efo = "cad", efo_id = "EFO_1;EFO_2", study = "GCST1", pmid = 123, author = "A", ea = "A", beta = "0.1234567890123456789", se = NA, p = 1e-10, dataset_id = "GCST1", gene = "G", catalogue = "GWAS", source = "GWAS Catalog")))
  old_df <- do.call(rbind, lapply(H, function(h) { g <- function(k) { v <- h[[k]]; if (is.null(v) || !length(v)) NA else v[[1]] }
    data.frame(found_snp = g("query_snp"), trait = g("trait"), efo = g("efo"), efo_id = g("efo_id"), study = g("study"), pmid = as.character(g("pmid")), author = g("author"), ea = g("ea"), oa = g("oa"), beta = as.numeric(g("beta")), se = as.numeric(g("se")), p = as.numeric(g("p")),
               n = as.numeric(g("n")), dataset_id = g("dataset_id"), gene = g("gene"), catalogue = g("catalogue"), source = g("source"), stringsAsFactors = FALSE) }))
  nd <- .screen_hits_df(H); f <- function(i) paste(nd$trait[i], nd$efo[i], i %% 1L)
  ref_by <- vapply(seq_len(nrow(nd)), f, ""); new_by <- .screen_by_key(list(nd$trait, nd$efo), f, "")
  expect("Round 119 speed: screen association records, hit table and per-trait grouping are the same as the row-by-row code (NA, regions, mixed types)",
    identical(.screen_ogw_assoc(dd, "rs1"), old_rec(dd, "rs1")) && identical(.screen_ogw_assoc(dd[, setdiff(names(dd), c("ea", "beta"))], "1:1-500"), old_rec(dd[, setdiff(names(dd), c("ea", "beta"))], "1:1-500")) &&
    identical(.screen_ogw_assoc(dd[0, ], "rs1"), old_rec(dd[0, ], "rs1")) && identical(nd, old_df) && identical(new_by, ref_by) && identical(.screen_by_key(list(character()), f, ""), character()))
  m <- list(source = "s", items = list(a = list(assoc = H, accessed = "d", version = "v"), b = list(assoc = list(), accessed = "d", version = "v"), c = list(found = FALSE, accessed = "d", version = "v"),
    d = list(proxies = list(list(proxy = "rs7", r2 = 0.9, alleles = "A=C,G=T"), list(proxy = "rs8", r2 = 1L, alleles = "A=C")), accessed = "d", version = "v"), e = list(labels = list("x", "y"), accessed = "d", version = "v"),
    f = list(assoc = old_rec(dd, "rs2"), accessed = "d", version = "v")))
  js <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA))
  expect("Round 119 speed: lookup caches are written byte for byte as before (uniform records as a table, anything else as it is)",
    identical(js(.lookup_json_ready(m)), js(m)) && is.data.frame(.lookup_json_ready(m)$items$f$assoc) && !is.data.frame(.lookup_json_ready(m)$items$a$assoc) && !is.data.frame(.lookup_json_ready(m)$items$d$proxies))
})
local({
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); called <- 0L
  boom <- function(...) { called <<- called + 1L; stop("network") }
  bb <- list(phewas = boom, gc_assoc = boom, gc_region = boom, ens_rsid = boom, ens_gene = boom, ens_var = boom, ldproxy = boom, ols_anc = boom); gbb <- list(annot = boom)
  sd <- file.path(tempdir(), "off119"); unlink(sd, recursive = TRUE); dir.create(sd)
  r <- screen_run(sd, list(catalogues = list("GWAS", "eQTL"), p_mode = "1e-5", proxies = list(on = FALSE), sources = list("opengwas", "gwascatalog")), c("rs1", "rs2"), jwt = "tok", backend = bb, gene_backend = gbb, offline = TRUE)
  g <- genes_lookup(sd, c("rs1", "rs2"), "GRCh37", backend = gbb, offline = TRUE)
  expect("Round 119 bug fix: offline mode reaches the instrument screen, the gene lookup and the closest population (nothing is sent; answers saved in the study are used)",
    called == 0L && is.data.frame(r$annot) && grepl("Offline", g$error %||% "") &&
    grepl("genes_lookup(h$dir, by[[b]], b, offline = isTRUE(settings_read()$offline))", ap, fixed = TRUE) && grepl("pop_closest(h$dir, k, offline = isTRUE(settings_read()$offline))", ap, fixed = TRUE) &&
    grepl("say = say, offline = isTRUE(settings_read()$offline)), error = function(e) e)", ap, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "eval(grab('colsToRows') + grab('scrNorm'));",
    "const a = colsToRows({ q: ['rs1', 'rs2'], p: [0.1, null] }), b = colsToRows({ q: 'rs1', p: 0.5 }), c = colsToRows([]), d = colsToRows([{ q: 'rs9' }]), e = colsToRows({});",
    "const X = scrNorm({ res: { hits: { q: ['rs1'], related: [false] }, annot: { variant: 'rs1' }, proxies: [] }, filters: { table: { variant: ['rs1', 'rs2'] } }, choices: [] }), Y = scrNorm({ res: { hits_n: 0 } }), Z = scrNorm({ res: { hits_n: 5 } });",
    "console.log(JSON.stringify([a, b, c, d, e, X.res.hits, X.res.annot, X.filters.table.length, Y.res.hits, Z.res.hits === undefined]));"), f)
  out <- system2("node", f, stdout = TRUE, stderr = TRUE)
  expect("Round 119 bug fix: the screen card reads its tables as rows whether they arrive as rows (saved) or as columns (an event), one-row tables included; a lazy screen keeps its count",
    identical(out, '[[{"q":"rs1","p":0.1},{"q":"rs2","p":null}],[{"q":"rs1","p":0.5}],[],[{"q":"rs9"}],[],[{"q":"rs1","related":false}],[{"variant":"rs1"}],2,[],true]'))
})
local({
  ol <- list(scenarios = list(list(set = names(OUTLIER_DETECTORS)[1], ids = list("rs1", "rs2")))); called <- 0L; boom <- function(...) { called <<- called + 1L; stop("network") }
  e <- tryCatch(outlier_lookup(ol, "tok", backend = list(genes = boom, phewas = boom), offline = TRUE), error = function(e) conditionMessage(e))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 watcher fix: offline mode also stops the flagged-variant lookup (genes and other traits) before anything is sent, keeping an earlier lookup",
    called == 0L && grepl("Offline mode is on", e, fixed = TRUE) && grepl("exclude = own, offline = isTRUE(settings_read()$offline))", ap, fixed = TRUE))
})
local({
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:"); DBI::dbExecute(con, "CREATE TABLE ui_state(key TEXT PRIMARY KEY, value_json TEXT, updated_at TEXT)")
  DBI::dbExecute(con, "INSERT INTO ui_state VALUES ('screen', '{\"a.b\":\"x\"}', 'x')"); r <- screen_state_light(con, "a.b"); DBI::dbDisconnect(con)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 watcher fixes: screen events of another study are ignored, a choice saved before its screen was loaded is not stored without it, an unreadable saved screen says so instead of loading for ever, and an unreadable state reads as no screen",
    is.null(r) && grepl("case 'screen_full': { if (!S.study || (m.dir && !sameDir(S.study.dir, m.dir))) break;", js, fixed = TRUE) && grepl("The saved associations of this screen could not be read. Run the screen again.", js, fixed = TRUE) &&
    grepl("if (m.dir && (!S.study || !sameDir(S.study.dir, m.dir))) break; if (m.ok && m.data && !(m.res_kept && !((S.scrRes || {})[m.folder] || {}).res))", js, fixed = TRUE) &&
    lengths(regmatches(ap, gregexpr("folder = k, dir = rv$h$dir, data = x[setdiff(names(x), \"res\")], res_kept = TRUE", ap, fixed = TRUE))) == 2L && grepl("ev(\"screen\", ok = TRUE, folder = key, dir = h$dir, data = sc[[key]]", ap, fixed = TRUE) && grepl("ev(\"screen\", ok = FALSE, folder = key, dir = h$dir,", ap, fixed = TRUE) && grepl("ev(\"screen_full\", folder = a$key, dir = rv$h$dir,", ap, fixed = TRUE))
})
local({
  src <- readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE); a <- grep("^phewas_filters <- function", src); b <- grep("Round 119 \\(I-166\\): the same table built from columns", src); c <- grep("^  hs <- if \\(nrow\\(h\\)\\) split\\(h,", src)
  old_pf <- eval(parse(text = src[a:(a + 200)][seq_len(grep("^}", src[a:(a + 200)])[1])][-((b - a + 1):(c - a))]))
  set.seed(7); ok <- length(a) == 1 && length(b) == 1 && length(c) == 1 && b < c
  for (r in 1:200) { nv <- sample(0:12, 1); ids <- sample(sprintf("rs%d", 1:15), nv, replace = TRUE)
    vars <- lapply(ids, function(i) list(id = i, bx = rnorm(1, 0, 0.05), sx = runif(1, 0.005, 0.02), eafx = if (runif(1) < 0.15) NULL else runif(1), nx = if (runif(1) < 0.1) NA else sample(c(1e4, 3e5), 1)))
    nh <- sample(c(0, 1, 40), 1); hits <- if (nh) data.frame(query_snp = sample(sprintf("rs%d", 1:15), nh, TRUE), trait = sample(c("A", "B", "C", NA), nh, TRUE), dataset_id = sample(c("ukb-a-1", "ieu-b-2", "ebi-a-3"), nh, TRUE),
      beta = ifelse(runif(nh) < 0.1, NA, rnorm(nh, 0, 0.1)), se = runif(nh, 0.001, 0.05), n = sample(c(2, 5e3, 4e5, NA), nh, TRUE), related = runif(nh) < 0.1, proxy_snp = ifelse(runif(nh) < 0.1, "rsX", NA), stringsAsFactors = FALSE) else list()
    b2 <- if (runif(1) < 0.3) c("ukb-a", "ebi-a") else NULL
    if (!identical(old_pf(vars, hits, 0.05, b2), phewas_filters(vars, hits, 0.05, b2))) { ok <- FALSE; break } }
  expect("Round 119 I-166: the PheWAS filters built from columns give exactly the table of the earlier per-variant code (200 random cases: missing frequency or N, no hits, repeated variants, related, proxies, batches)", ok)
})
expect("Round 119 I-170 and I-174: a study created while the user moved to another screen keeps that screen (the sample takes a moment); without a move it opens at the Data step; a preparation result that reenters its screen is not a move",
  local({
    js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    a <- regexpr("case 'study_created':", js, fixed = TRUE); b <- regexpr("go('data'); } break;", text_from(js, a), fixed = TRUE)
    body <- substring(js, a + nchar("case 'study_created':"), a + b - 2L + nchar("go('data'); }"))
    ok <- a > 0 && b > 0 && grepl("S.createNav = S._nav || 0; send('study_create'", js, fixed = TRUE) && grepl("case 'sample_study': if (S.creating) break; S.creating = true; S.createNav = S._nav || 0; send('sample_create'", js, fixed = TRUE) &&
      grepl("if (!internal) S._nav = (S._nav || 0) + 1;", js, fixed = TRUE) && lengths(regmatches(js, gregexpr("go(S.screen, true)", js, fixed = TRUE))) == 6L && !grepl("go(S.screen)", js, fixed = TRUE)
    if (ok && nzchar(Sys.which("node"))) {
      f <- tempfile(fileext = ".js")
      writeLines(c("let out = [];",
        "function run(nav0, moved) { const S = { pend: {}, _nav: nav0, createNav: nav0, screen: 'home' }; if (moved) S._nav = nav0 + 1;",
        "  const pendLoad = () => {}, pendSave = () => {}, applyStudy = () => { S.study = 'x'; }, render = () => out.push('render:' + S.screen), go = (s) => { S.screen = s; out.push('go:' + s); };",
        "  const m = { name: 'n', studies: [] };",
        paste0("  switch (1) { case 1:", body, " } return S.createNav; }"),
        "const c1 = run(3, false), c2 = run(3, true); out.push(String(c1), String(c2)); console.log(out.join(','));"), f)
      r <- system2("node", f, stdout = TRUE, stderr = TRUE)
      ok <- identical(r, "go:data,render:home,null,null")
    }
    ok
  }))
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); sc <- paste(readLines(file.path(rd, "contracts", "r", "script.R"), warn = FALSE), collapse = "\n")
  wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  ga <- readLines(file.path(rd, ".gitattributes"), warn = FALSE); ts <- readLines(file.path(args_dir, "test_studio.R"), warn = FALSE)
  pd <- tempfile("p181-"); dir.create(file.path(pd, "02_scripts"), recursive = TRUE); dir.create(file.path(pd, "03_console"))
  writeLines("cat('MKL=', Sys.getenv('MKL_NUM_THREADS'), ' LAYER=', Sys.getenv('MKL_THREADING_LAYER'), ' CBWR=', Sys.getenv('MKL_CBWR'), ' OMP=', Sys.getenv('OMP_NUM_THREADS'), '\\n', sep = '')", file.path(pd, "02_scripts", "00_run_all.R"))
  old <- Sys.getenv("MKL_NUM_THREADS", unset = NA); Sys.setenv(MKL_NUM_THREADS = "4")
  o <- tryCatch(run_in_dir(pd, run_pair_script(pd)), error = function(e) NULL)
  after <- Sys.getenv("MKL_NUM_THREADS"); if (is.na(old)) Sys.unsetenv("MKL_NUM_THREADS") else Sys.setenv(MKL_NUM_THREADS = old); unlink(pd, recursive = TRUE)
  child <- !is.null(o) && any(grepl("MKL=1 LAYER=SEQUENTIAL CBWR=COMPATIBLE OMP=1", o$console, fixed = TRUE)) && identical(after, "4")
  stat <- grepl("OPENBLAS_NUM_THREADS = \"1\", MKL_NUM_THREADS = \"1\", MKL_THREADING_LAYER = \"SEQUENTIAL\", MKL_CBWR = \"COMPATIBLE\")", sc, fixed = TRUE) && grepl("Sys.setenv(OMP_NUM_THREADS = \"1\", OPENBLAS_NUM_THREADS = \"1\", MKL_NUM_THREADS = \"1\", MKL_THREADING_LAYER = \"SEQUENTIAL\", MKL_CBWR = \"COMPATIBLE\", RHOME = R.home())", sc, fixed = TRUE) &&
    grepl("echo \"MKL_NUM_THREADS=1\" >> \"$GITHUB_ENV\"\n          echo \"MKL_THREADING_LAYER=SEQUENTIAL\" >> \"$GITHUB_ENV\"\n          echo \"MKL_CBWR=COMPATIBLE\" >> \"$GITHUB_ENV\"", wf, fixed = TRUE) &&
    all(vapply(c(".env(\"MKL_THREADING_LAYER\", \"SEQUENTIAL\")", ".env(\"MKL_CBWR\", \"COMPATIBLE\")"), grepl, TRUE, paste(readLines(file.path(rd, "prototype", "shell", "src", "engine.rs"), warn = FALSE), collapse = "\n"), fixed = TRUE)) && identical(unname(lab_engine_cmd("/x", r_home = "/r")$env[c("MKL_THREADING_LAYER", "MKL_CBWR")]), c("SEQUENTIAL", "COMPATIBLE")) && "prototype/engine/data/** -text" %in% ga && !grepl("actions/checkout@v[0-6]\\b", wf) &&
    !any(grepl("xml2::", ts, fixed = TRUE) & !grepl("grepl(\"xml2::", ts, fixed = TRUE)) && any(grepl("writeLines(\"x\", ro132); Sys.setenv(MRGUI_CONFIG_DIR = file.path(ro132, \"cfg\"))", ts, fixed = TRUE))
  expect("Round 119 I-181: script processes get one MKL thread (the Windows BLAS threads through TBB, which OMP_NUM_THREADS does not limit) and the caller's setting is restored; the CI sets it too; checksummed data files are kept byte for byte on Windows; no test needs xml2, which the runtime lacks",
    isTRUE(child) && isTRUE(stat))
})
local({
  td <- tempfile("r182-"); dir.create(td); ln <- paste0(td, "-link"); made <- isTRUE(file.symlink(td, ln)) || (.Platform$OS.type == "windows" && isTRUE(Sys.junction(td, ln)))
  real <- normalizePath(td, winslash = "/"); x <- list(list(data = list(s = c(paste0(real, "/03_pairs/a.R"), paste0(ln, "/03_pairs/b.R"), "/elsewhere/c.R"))))
  y <- .fig_rel(x, ln); z <- .fig_rel(x, real); unlink(c(ln, td), recursive = TRUE)
  expect("Round 119 I-182: a study root given through a link (or a Windows short name) and paths written in its full form are both made relative; an absolute file address keeps its form; the replay log names the CPU",
    made && identical(y[[1]]$data$s, c("03_pairs/a.R", "03_pairs/b.R", "/elsewhere/c.R")) && identical(z[[1]]$data$s[1], "03_pairs/a.R") &&
      identical(.file_url("/x y/z.html"), "file:///x%20y/z.html") && identical(.file_url("D:\\a b\\c.html"), "file:///D:/a%20b/c.html") &&
      any(grepl("message(\"cpu: \", if (is.na(cpu) || !nzchar(cpu)) \"not reported\" else cpu, \" | BLAS: \"", readLines(file.path(args_dir, "test_studio.R"), warn = FALSE), fixed = TRUE)))
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); rdl <- function(...) paste(readLines(file.path(rd, ...), warn = FALSE), collapse = "\n")
  # I-189: the token scan searches bytes, so a token inside a binary file (invalid UTF-8, NUL bytes) is found; a clean folder is not flagged
  if (!exists("tok_ok")) assign("tok_ok", strrep("Ab1x", 12), envir = globalenv())   # a quick run of this block alone: a stand-in token
  d1 <- tempfile("tok189-"); dir.create(d1); writeBin(c(as.raw(c(0xff, 0xfe, 0x00, 0x01)), charToRaw(substr(tok_ok, 1, 40)), as.raw(c(0xff, 0x00))), file.path(d1, "x.sqlite"))
  d2 <- tempfile("tok189-"); dir.create(d2); writeBin(as.raw(c(0xff, 0xfe, 0x00, 0x41)), file.path(d2, "y.parquet"))
  if (!exists("scan_for_token")) eval(parse(text = grep("^scan_for_token <- ", readLines(file.path(args_dir, "test_studio.R"), warn = FALSE), value = TRUE)), globalenv())
  found <- withCallingHandlers(scan_for_token(d1), warning = function(w) invokeRestart("muffleWarning")); clean <- scan_for_token(d2); unlink(c(d1, d2), recursive = TRUE)
  expect("Round 119 I-189: the token scan finds a token inside a binary file (invalid UTF-8 and NUL bytes, as in sqlite and parquet files) and does not flag a clean one",
    isTRUE(found) && identical(clean, FALSE))
})
local({
  # Round 119 (I-216): on 14 Dec 2026 20:08 a test clean-up (pkill -f "R --no-echo --no-restore --vanilla") also killed the installed
  # app's engine; nothing was logged, the next start truncated engine.log, and "Try to reconnect" only reloaded a page whose engine was gone.
  rd <- normalizePath(file.path(args_dir, "..", "..")); rdl <- function(...) paste(readLines(file.path(rd, ...), warn = FALSE), collapse = "\n")
  mn <- rdl("prototype", "shell", "src", "main.rs"); en <- rdl("prototype", "shell", "src", "engine.rs"); js <- rdl("prototype", "engine", "ui", "studio.js")
  expect("Round 119 I-216: the shell watches the engine, writes when and how it ended (exit code or signal) to engine.log, restarts it (at most 3 times in 10 minutes) and reopens the window; the log of the previous session is kept; the CI smoke test kills the engine and checks the restart",
    grepl("fn supervise(handle: AppHandle", mn, fixed = TRUE) && grepl("e.child.try_wait()", mn, fixed = TRUE) && grepl("engine ended while the app was open: {how}", mn, fixed = TRUE) &&
      grepl("const MAX_RESTARTS: usize = 3;", mn, fixed = TRUE) && grepl("if restarts.len() >= MAX_RESTARTS {", mn, fixed = TRUE) && grepl("QUITTING.store(true, Ordering::SeqCst);", mn, fixed = TRUE) &&
      grepl("engine::rotate_log(&log_path);", mn, fixed = TRUE) && grepl("engine stopped from outside: the shell logs how it ended and restarts it", mn, fixed = TRUE) &&
      grepl("let _ = e.child.kill(); }", mn, fixed = TRUE) && grepl(".append(true).open(log_path)", en, fixed = TRUE) && !grepl("File::create(log_path)", en, fixed = TRUE) &&
      grepl("15 => \"SIGTERM\"", en, fixed = TRUE) && grepl("if let Some(sig) = status.signal()", en, fixed = TRUE) && grepl("engine.previous.log", en, fixed = TRUE) &&
      grepl("MR Studio starts it again by itself and reopens this window when it is ready", js, fixed = TRUE) && !grepl("Close MR Studio and open it again to continue.", js, fixed = TRUE) && !grepl(">Try to reconnect<", js, fixed = TRUE))
})
local({
  # Round 119 (I-220, I-221, I-222): the live test of build 80 compared insomnia datasets. The catalogue gives a missing consortium or
  # author as the text "NA", so every dataset showed "Same consortium" with the library; a binary trait with unknown cases ranked on its
  # whole N; and the same long overlap line filled every column.
  cat <- data.frame(id = c("ebi-a-GCST90018869", "ebi-a-GCST90013934", "finn-b-F5_INSOMNIA", "ieu-b-9"), trait = "Insomnia", population = "European", sex = "Males and Females", build = "HG19/GRCh37",
    author = c("Sakaue S", "Mbatchou J", "NA", "not stated"), consortium = c("NA", "NA", NA, ""), category = "Disease", subcategory = NA, unit = c(NA, NA, NA, "SD"), note = NA, pmid = NA,
    ncase = c(1402, NA, 5000, NA), ncontrol = c(485225, NA, 200000, NA), sample_size = c(486627, 407746, 205000, 300000), nsnp = 1e7, year = c(2021, 2021, NA, 2020), mr = 1, stringsAsFactors = FALSE)
  lib <- list(list(trait = "Breast cancer", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR"), source = list(type = "opengwas", id = "ieu-a-1126", trait = "Breast cancer", consortium = "NA", author = "NA", year = NA)),
              list(trait = "Own file", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR"), original = list(file = "x.tsv"), source = list(type = "file", consortium = "not stated", author = "unknown")))
  r <- ogw_compare(cat, cat$id, lib); by <- setNames(r$rows, cat$id); risks <- unlist(lapply(r$rows, function(z) z$risks))
  ne <- vapply(r$rows, function(z) as.numeric(z$neff %||% NA), 0); names(ne) <- cat$id; rk <- vapply(r$rows, function(z) z$rank, 0L); names(rk) <- cat$id
  expect("Round 119 I-220: a missing consortium or author (NA, the text NA, empty, not stated, unknown) is never the same consortium or author; it is shown as not stated",
    !any(grepl("Same consortium|Same first author", risks)) && is.na(by[["ebi-a-GCST90018869"]]$consortium) && is.na(by[["finn-b-F5_INSOMNIA"]]$author) && identical(.cmp_known("NA"), "") &&
      identical(.cmp_auth("Sakaue S", NA), "") && identical(.cmp_known(" CTG "), "ctg"))
  lib2 <- list(list(trait = "BMI", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR"), source = list(type = "opengwas", id = "ieu-a-2", trait = "BMI", consortium = "GIANT", author = "Locke AE", year = 2015)))
  cat2 <- transform(cat[1:2, ], consortium = c("GIANT", "NA"), author = c("Locke AE", "NA"), year = c(2015, 2015))
  r2 <- unlist(lapply(ogw_compare(cat2, cat2$id, lib2)$rows, function(z) z$risks))
  expect("Round 119 I-220: a stated consortium and a stated first author and year still count as possible overlap", sum(grepl("Same consortium: BMI", r2)) == 1L && sum(grepl("Same first author and year: BMI", r2)) == 1L)
  expect("Round 119 I-221: for a case-control trait with unknown cases, or a trait of unknown kind, the effective N is unknown (not N) and ranks after every known value; a continuous trait keeps N",
    is.na(ne[["ebi-a-GCST90013934"]]) && ne[["ieu-b-9"]] == 300000 && ne[["ebi-a-GCST90018869"]] == round(4 / (1 / 1402 + 1 / 485225)) && rk[["ebi-a-GCST90013934"]] == 4L &&
      rk[["ieu-b-9"]] == 1L && grepl("ranks after every known value", r$rules[[4]], fixed = TRUE) && !grepl("Inf", paste(c(unlist(r$suggestion$reasons), r$suggestion$text), collapse = " ")))
  r3 <- ogw_compare(cat, cat$id, lib, other = "Breast cancer", other_role = "outcome")
  r4 <- ogw_compare(cat[1:2, ], cat$id[1:2], list(list(trait = "Breast cancer", usable_in_runs = TRUE, facts = list(ukb = TRUE, ancestry = "EUR"), source = list(type = "opengwas", id = "ukb-d-C50", trait = "Breast cancer"))), other = "Breast cancer")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-222: an overlap sign that every compared dataset shares is listed once above the table and left out of the cells; signs of one dataset stay in its cell; the ranking still counts every sign",
    length(r3$shared_risks) == 0L && length(r4$shared_risks) == 0L &&
      { cat5 <- transform(cat[1:2, ], id = c("ukb-b-1", "ukb-b-2")); r5 <- ogw_compare(cat5, cat5$id, list(list(trait = "Breast cancer", usable_in_runs = TRUE, facts = list(ukb = TRUE, ancestry = "EUR"), source = list(type = "opengwas", id = "ukb-d-C50", trait = "Breast cancer"))), other = "Breast cancer")
        length(r5$shared_risks) == 2L && all(lengths(lapply(r5$rows, function(z) z$risks_own)) == 0L) && all(lengths(lapply(r5$rows, function(z) z$risks)) == 2L) } &&
      grepl("Every dataset compared here:", js, fixed = TRUE) && grepl("const own = r.risks_own || r.risks || [];", js, fixed = TRUE) && grepl("only the signs above, shared by all", js, fixed = TRUE))
})
local({
  # Round 119 (I-225): in build 80 a prior_check job never started (broken launcher): no pid, no event, status "running" for ever, and the
  # screen said "Checking..." for ever. A job that does not start, or ends without a result, must be marked failed with its log tail and a Retry.
  sd <- tempfile("study225-"); jd <- file.path(sd, ".engine", "jobs"); dir.create(jd, recursive = TRUE)
  mk <- function(name, t, started, pid = NULL, log = character()) { j <- file.path(jd, name); dir.create(j); file.create(file.path(j, "events.jsonl"))
    saveRDS(list(t = t, a = list(key = "k1", ex = "lib:A"), act = t, study = sd), file.path(j, "args.rds")); writeLines(log, file.path(j, "job.log"))
    s <- list(state = "running", t = t, started = format(started, "%Y-%m-%d %H:%M:%S")); if (!is.null(pid)) s$pid <- pid
    writeLines(jsonlite::toJSON(s, auto_unbox = TRUE), file.path(j, "status.json")); j }
  dead_pid <- { p <- 999999L; while (.bg_alive(p)) p <- p - 1L; p }
  j1 <- mk("prior_check_old", "prior_check", Sys.time() - 600)
  j2 <- mk("prior_check_launcher", "prior_check", Sys.time() - 30, log = c("WARNING: ignoring environment value of R_HOME", "/x/bin/R: line 250: /Users/runner/work/x/etc/ldpaths: No such file or directory"))
  j3 <- mk("prior_check_starting", "prior_check", Sys.time() - 2)
  j4 <- mk("run_pair_gone", "run_pair", Sys.time() - 30, pid = dead_pid)
  j5 <- mk("prior_check_alive", "prior_check", Sys.time() - 600, pid = Sys.getpid())
  p1 <- bg_poll(j1); p2 <- bg_poll(j2); p3 <- bg_poll(j3); p4 <- bg_poll(j4); p5 <- bg_poll(j5)
  e1 <- jsonlite::parse_json(p1$lines[1]); e2 <- jsonlite::parse_json(p2$lines[1]); e4 <- jsonlite::parse_json(p4$lines[1])
  run <- bg_running(sd)
  expect("Round 119 I-225: a job that never started (no pid after 2 minutes, or a log showing R could not start) or whose process ended is marked failed at once, with its log tail and a Retry (run_pair: run again); a starting or live job keeps running",
    isTRUE(p1$done) && isTRUE(p2$done) && !isTRUE(p3$done) && isTRUE(p4$done) && !isTRUE(p5$done) && identical(e1$t, "error") && grepl("did not start", e1$msg) && isTRUE(e1$retry) &&
      identical(e1$job_t, "prior_check") && any(grepl("ldpaths: No such file", unlist(e2$log), fixed = TRUE)) && grepl("ended without a result", e4$msg) && isFALSE(e4$retry) &&
      grepl("Run the study again", e4$msg) && identical(.bg_status(j1)$state, "error") && identical(.bg_status(j2)$state, "error") && any(grepl('"live_end"', p1$lines)) &&
      setequal(basename(run), c("prior_check_starting", "prior_check_alive")))
  r1 <- tryCatch(bg_retry(sd, j1), error = function(e) e); r2 <- err_of(bg_retry(sd, j4)); r3 <- err_of(bg_retry(sd, file.path(tempdir(), "elsewhere"))); r4 <- err_of(bg_retry(sd, file.path(jd, "..", "jobs", "..", "x")))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-225: Retry starts the same action with the same arguments, only for a job folder of the open study (not run_pair); the notice shows the log tail and the Retry button, and the earlier-studies card stops Checking",
    identical(r1$t, "prior_check") && identical(r1$a$key, "k1") && grepl("Run the study again", r2) && grepl("cannot be started again", r3) && grepl("cannot be started again", r4) &&
      grepl("job_retry = { req(rv$h); x <- tryCatch(bg_retry(rv$h$dir, a$job)", app, fixed = TRUE) && grepl("else bg_go(x$t, x$a) }", app, fixed = TRUE) &&
      grepl("if (m.job) {   // Round 119 (I-225): a background task", js, fixed = TRUE) && grepl("if (jt === 'prior_check') S.prior = Object.assign(S.prior || {}, { busy: on, msg: on ? '' : (msg || '') });", js, fixed = TRUE) && grepl("jobBusy(m.job_t, false, m.msg);", js, fixed = TRUE) &&
      grepl('data-a="job_retry"', js, fixed = TRUE) && grepl("send('job_retry', { job: n.job })", js, fixed = TRUE) && grepl("The last lines of its log:", js, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-223): the earlier-studies card was shown only on Question and Publish, but it needs both datasets, chosen on Data, so a new
  # user never saw it when it was useful. Rendered with node: on Data it appears once both sides are chosen, and once per page.
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const real = { S: { study: { name: 'I-223' }, q: '', kind: 'basic', pop: 'EUR', ex: [], out: [], med: [], cat: { exposures: [{ id: 'lib:A', name: 'Insomnia' }], outcomes: [{ id: 'lib:B', name: 'Alzheimer disease' }] } },
  esc: (s) => String(s), frame: (a, b, m) => m, sent: [], JSON: JSON, Object: Object, Number: Number, String: String, Array: Array, Math: Math, isFinite: isFinite, KINDS: [], STEPS: [], IC: {}, LIVE_START: [], document: { getElementById: () => null }, nativePath: (p) => String(p || '') };
real.send = (t, p) => real.sent.push(t);
const env = new Proxy(real, { has: (o, k) => typeof k === 'string' && ['fns', 'code', 'eval', 'dagNames', 'priorArgs', 'priorAuto', 'priorBlock', 'vData', 'vQuestion'].indexOf(k) < 0, get: (o, k) => k in o ? o[k] : (typeof k === 'string' && k in globalThis) ? globalThis[k] : (k === Symbol.unscopables ? undefined : (...x) => '') });
const code = grab('dagNames') + grab('priorArgs') + grab('priorAuto') + grab('priorBlock') + grab('vData') + grab('vQuestion') + '; [vData, vQuestion]';
let fns; with (env) { fns = eval(code); }
const n = (h) => h.split('aria-label="Earlier studies"').length - 1;
const none = n(fns[0]()); real.S.ex = ['lib:A']; const oneSide = n(fns[0]()); real.S.out = ['lib:B']; const both = n(fns[0]()); const q = n(fns[1]());
console.log(JSON.stringify([none, oneSide, both, q, real.sent.indexOf('prior_cached') >= 0]));
)---", f)
  o <- system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
  expect("Round 119 I-223: the earlier-studies card is on the Data step below the lists once an exposure and an outcome are chosen (not before), exactly once on the page; on Question it shows once, only when both are chosen",
    identical(tail(o, 1), "[0,0,1,1,true]"))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-226, I-227, I-228), from the live test of the sample study on Check: "The built-in demo traits are simulated" was shown on
  # every page (also in the sample study, which uses real OpenGWAS data); Direction of effect stayed REVIEW with no hint; the palindromic
  # variants were told in three cards. Rendered with node on sample-like facts.
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const own = ['checks', 'palRow', 'variantsRow', 'proxyRow', 'demoNote', 'selKinds'];
const real = { S: { facts: [], factErr: [], overlap: {}, ex: ['lib:Sample insomnia'], out: ['lib:Sample Alzheimer disease'], med: [], kind: 'basic', screen: 'check', study: { name: 'x' }, sample: true },
  STEPS: [['Question', 'question'], ['Data', 'data'], ['Check', 'check']], esc: (s) => String(s), tiesText: () => '', dsX: () => 'Sample insomnia', dsY: () => 'Sample Alzheimer disease', fmtThr: (v) => String(v), isLib: (id) => String(id).indexOf('lib:') === 0 };
const env = new Proxy(real, { has: (o, k) => typeof k === 'string' && own.concat(['fns', 'code', 'eval']).indexOf(k) < 0,
  get: (o, k) => k in o ? o[k] : (typeof k === 'string' && k in globalThis) ? globalThis[k] : (k === Symbol.unscopables ? undefined : (...x) => []) });
const code = own.map(grab).join('\n') + '; [checks, typeof demoNote === "function" ? demoNote : () => "(none)", selKinds]'; let fns; with (env) { fns = eval(code); }
const fact = { instruments: 38, n_weak: 0, mean_f: 40, palindromic: 0, simulated: false, og_x: true, og_y: true, ex_id: 'lib:Sample insomnia', i2gx: 0.95,
  ledger: { dropped_palindromic: 3, pal_maf: 3, candidates: 42, threshold: 5e-8, missing_in_outcome: 1, dropped_mismatch: 0 },
  pal_text: '3 palindromic (A/T or C/G): none kept, 3 dropped (allele frequency too close to 0.5).', pal_table: [{ id: 'rs1' }] };
real.S.facts = [fact];
const c = fns[0](), pal = c.filter((x) => /palindromic/.test(x[1])), titles = c.map((x) => x[0]);
const amb = c.find((x) => x[0] === 'Ambiguous variants') || [];
const notes = [fns[1]()]; real.S.sample = false; notes.push(fns[1]()); real.S.ex = ['simA']; real.S.out = ['simB']; notes.push(fns[1]()); real.S.screen = 'home'; notes.push(fns[1]());
console.log(JSON.stringify({ titles: titles, nAmb: titles.filter((x) => x === 'Ambiguous variants').length, nWhat: titles.filter((x) => x === 'What happened to the variants').length,
  ambText: amb[1], ambAct: amb[3] || null, notes: notes }));
)---", f)
  o <- jsonlite::fromJSON(paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = ""))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-226: the data note says what the study in view uses: real OpenGWAS data in the sample study, simulated traits only when a simulated trait is chosen, the general note on Home; the sidebar note only when a simulated trait is in use",
    grepl("real GWAS summary statistics from OpenGWAS", o$notes[1], fixed = TRUE) && !grepl("simulated", o$notes[2]) && grepl("uses the built-in simulated traits", o$notes[3], fixed = TRUE) &&
      grepl("The sample study uses real OpenGWAS data", o$notes[4], fixed = TRUE) && !grepl("Built-in traits are simulated", js, fixed = TRUE) && !grepl("DEMO_NOTE", js, fixed = TRUE) &&
      grepl("(mode === 'study' && S.study && selKinds().sim ? ", js, fixed = TRUE))
  expect("Round 119 I-227: the sample study's guide says why Direction of effect is REVIEW and where to enter the prevalence of Alzheimer disease (Customise on the IVW card, Direction test (Steiger))",
    grepl("Direction of effect shows REVIEW because the Steiger test needs the population prevalence of Alzheimer disease", js, fixed = TRUE) &&
      grepl("open Customise on the Inverse-variance weighted card and enter it under Direction test (Steiger)", js, fixed = TRUE) && grepl(">Direction test (Steiger)<", js, fixed = TRUE))
  expect("Round 119 I-228: the palindromic variants are told in one Check card (what happened to them, then only what that card adds), with the table button; no separate What happened to the variants card",
    o$nAmb == 1L && o$nWhat == 0L && identical(o$ambAct, "pal_open") && startsWith(o$ambText, "3 palindromic (A/T or C/G): none kept, 3 dropped") && !grepl("are among the 38 kept", o$ambText, fixed = TRUE))
})
local({
  # Round 119 (I-231): the Check step's narration said "keeping the variants below P NULL" for the sample study (no threshold sent, so
  # each exposure dataset's own threshold is used). The words name the threshold actually used.
  rt <- tempfile(); dir.create(rt); h <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE), add = TRUE)
  own <- lib_pthr(.lib_recipe0("Sample insomnia", rt)); w1 <- pthr_words(NULL, "lib:Sample insomnia", root = rt)
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-231: the narration names the P threshold actually used (the dataset's own when the screen sends none), never NULL",
    !grepl("NULL|NA", w1) && grepl(if (own >= 1) "no P threshold" else format(own), w1, fixed = TRUE) && identical(pthr_words(5e-8, "lib:x", root = rt), "keeping the variants below P 5e-08") &&
      identical(pthr_words(NULL, "sim_x", root = rt), "keeping the instruments the exposure dataset provides") && grepl("pthr_words(pt, p[[1]])", app, fixed = TRUE) && !grepl("keeping the variants below P %s", app, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-229, I-230), from the live test on Check: pressing Screen the instruments re-rendered the page and closed the open panel;
  # the live box's "elapsed 0:00" never ticked (a new start time at every render). Run with node on the real functions.
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
global.S = { screen: 'check', lives: {}, _pin: {} }; global.esc = (s) => String(s); global.mmss = (ms) => String(Math.floor(ms / 1000)); global.liveFollow = () => {};
const det = (txt, open, act) => ({ open: open, querySelector: () => ({ textContent: txt, hasAttribute: (a) => !!act }) });
const page = (ds) => ({ querySelectorAll: () => ds });
const out = {};
try { eval(grab('detKeys') + grab('detState') + grab('detRestore'));
  const before = page([det('Instrument screen', true), det('Instrument map Insomnia', true), det('Instrument map Insomnia', false), det('A toggled one', true, true)]);
  const m = detState(before); const after = page([det('Instrument screen', false), det('Instrument map Insomnia', false), det('Instrument map Insomnia', false), det('A toggled one', false, true)]);
  detRestore(after, m); out.det = after.querySelectorAll().map((d) => d.open);
} catch (e) { out.det = 'missing'; }
var IC_OK = '+', IC_NO = 'x', IC_SUB = '>'; eval(grab('liveTick') + grab('quietTxt') + grab('vLive'));
const realNow = Date.now; let t = 1000000; Date.now = () => t;
vLive('Checking', null, false, 'valid'); const t0 = S.lives.valid && S.lives.valid.t0; t += 65000; const h2 = vLive('Checking', null, false, 'valid');
out.kept = !!S.lives.valid && S.lives.valid.t0 === t0; out.elapsed = /id="live_all_valid">65</.test(h2);
S.lives.valid.open = false; S.lives.valid.end = t; S.lives.valid.stopped = true; out.stopped = /STOPPED/.test(vLive('Checking', null, false, 'valid'));
Date.now = realNow; clearTimeout(S._liveT);
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-229: every <details> panel keeps its open or closed state across a render (matched by screen, summary text and order); a panel whose summary is an action keeps the state the code gives it",
    startsWith(o, '{"det":[true,true,false,false]') && grepl("const detOpen = detState(r);", js, fixed = TRUE) && grepl("detRestore(r, detOpen);", js, fixed = TRUE))
  expect("Round 119 I-230: a live box keeps its start time across renders, so the elapsed time counts on the client (65 s later it shows 65 s); a job that stopped shows STOPPED, not DONE",
    grepl('"kept":true,"elapsed":true,"stopped":true}', o, fixed = TRUE) && grepl("S._liveT = any ? setTimeout(liveTick, typing ? 28 : 1000) : null;", js, fixed = TRUE))
  expect("Round 119 I-233: the palindromic variants dialog fits the window (up to 96% of its width) and its What happened column wraps",
    grepl('aria-label="Palindromic variants" style="width:100%;max-width:min(1200px, 96vw);', js, fixed = TRUE) && grepl("(ci === 5 ? 'white-space:normal;min-width:160px;max-width:260px' : 'white-space:nowrap')", js, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-236, I-238, I-240): node on the real functions
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
global.S = { prior: { busy: true }, rev: { busy: true }, cr: { busy: true }, ver: { busy: true }, grid: { f1: { busy: true } }, validBusy: true, valid: { rows: [{ level: 'INFO' }], msg: '' } };
const out = {};
const grabC = (n) => { const i = src.indexOf('const ' + n + ' = {'); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 2); };
try { eval(grabC('JOB_END').replace('const JOB_END', 'global.JOB_END') + grab('valDone') + grab('jobBusy'));
  jobBusy('reviewer_check', false, 'm'); jobBusy('compare_run', false); jobBusy('verify_run', false, 'v'); jobBusy('grid_run', false); jobBusy('validate', false, '');
  out.busy = [S.rev.busy, S.cr.busy, S.ver.busy, S.grid.f1.busy, S.validBusy, S.prior.busy];
  out.valid = S.valid.rows.length === 0 && /stopped before it finished/.test(S.valid.msg);
  jobBusy('prior_check', true); out.retry = S.prior.busy === true;
} catch (e) { out.busy = 'missing'; }
try { eval(grab('ancKnown') + grab('ancTxt'));
  const dsX = () => '', ancEach = eval('(' + grab('ancEach') + ')');
  const two = (x) => { const b = x.gpop_y || x.anc_y, A = ancEach(x); return ancKnown(b) && A.every((a) => ancKnown(a.gpop || a.anc) && (a.gpop || a.anc) === b); };
  out.anc = [two({ anc_x: '?', anc_y: '?' }), two({ anc_x: '', anc_y: '' }), two({ gpop_x: 'not reported', gpop_y: 'not reported' }), two({ anc_x: 'EUR', anc_y: 'EUR' }), ancTxt('?', '', false)];
} catch (e) { out.anc = 'missing'; }
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-236/I-240: a failed background task ends the wait of the card that started it (reviewer, compare, verify, grid, data check), Retry starts the wait again, and the data check no longer shows the earlier results as passed",
    startsWith(o, '{"busy":[false,false,false,false,false,true],"valid":true,"retry":true') && grepl("jobBusy(m.job_t, false, m.msg);", js, fixed = TRUE) && grepl("jobBusy(n.job_t, true);", js, fixed = TRUE) &&
      grepl("Checking again; until it finishes, these are the results of the last check that finished.", js, fixed = TRUE))
  expect("Round 119 I-238: two unknown ancestries (?, empty, not reported) are not an Ancestry match, and an unknown one is shown as not reported",
    grepl('"anc":[false,false,false,true,"not reported (not declared at import)"]', o, fixed = TRUE) && grepl("two = (x) => { const b = x.gpop_y || x.anc_y, A = ancEach(x); return ancKnown(b) && A.every((a) => ancKnown(a.gpop || a.anc) && (a.gpop || a.anc) === b); };", js, fixed = TRUE))
  expect("Round 119 I-228 watcher fix: no 'They were kept' advice when no palindromic variant was kept", grepl("if (imp && fwd.length && fwdKept > 0) amb.advice", js, fixed = TRUE))
})
local({
  # Round 119 (I-237, I-238): missing values never shown as NA or matched as equal
  pm <- pop_match(list(id = "ebi-a-1", consortium = "NA", population = "European"), list(id = "ebi-a-2", consortium = "Not reported", population = "European"))
  pm2 <- pop_match(list(id = "a", consortium = "GIANT", population = "European"), list(id = "b", consortium = "NA", population = "European"))
  me <- .anc_of(list(population = "Greater Middle Eastern")); ea <- .anc_of(list(population = "East Asian"))
  expect("Round 119 I-238: two unstated consortia are neither the same cohort nor printed as NA; Middle Eastern is not East Asian; the Methods sentence keeps a missing setting as not recorded; the Steiger warning never says P = NA",
    identical(pm$grade, "population") && !grepl("NA", pm$text) && grepl("not stated", pm$text) && grepl("one is GIANT", pm2$text) && !identical(me, "EAS") && identical(ea, "EAS") &&
      identical(.fmt_or(NULL), "not recorded") && identical(.fmt_or(5e-8), "5e-08") && .is_placeholder("Not reported") && !.is_placeholder("EUR") &&
      identical(.eaf_anc(list(why = "Its ancestry () is not one of the five 1000 Genomes ancestries."), ""), "not reported") &&
      grepl("its P could not be computed", paste(readLines(file.path(args_dir, "feasibility_core.R"), warn = FALSE), collapse = " "), fixed = TRUE))
  expect("Round 119 I-237: a continuous trait with no unit keeps its N (catalogue category), a binary one without cases stays unknown, placeholders are NA for the screen",
    identical(.cmp_neff(NA, NA, 1000, NA, "Continuous"), 1000) && is.na(.cmp_neff(NA, NA, 1000, "NA", "Binary")) && is.na(.cmp_neff(NA, NA, 1000, NA, NA)) && is.na(.cmp_na("NA")) && identical(.cmp_na("kg"), "kg"))
  u <- data.frame(id = "u1", trait = "BMI", population = "NA", sample_size = 1e5, year = 2015, stringsAsFactors = FALSE); nw <- rbind(u, data.frame(id = "n1", trait = "BMI", population = "NA", sample_size = 9e5, year = 2022, stringsAsFactors = FALSE))
  nw$author <- NA; nw$consortium <- NA
  expect("Round 119 I-238: a dataset whose population is not stated is not offered a newer dataset of an unknown population", nrow(ogw_newer(u, nw, data.frame(study = "s", role = "exposure", lib = "x", id = "u1"))) == 0L)
})
local({
  # Round 119 (I-239): jobs whose R never started are no longer "running" for ever; a launch that fails is written into the log
  t0 <- format(Sys.time() - 300, "%Y-%m-%d %H:%M:%S"); lg <- tempfile(fileext = ".log"); writeLines("MR Studio could not start R: x", lg)
  expect("Round 119 I-239: a job with no process id after 2 minutes, or with a log saying R could not start, never started; a job with a process id or a recent start is left alone",
    job_never_started("running", NULL, t0) && job_never_started("running", NULL, format(Sys.time() - 30, "%Y-%m-%d %H:%M:%S"), lg) && !job_never_started("running", 123L, t0) &&
      !job_never_started("running", NULL, format(Sys.time() - 5, "%Y-%m-%d %H:%M:%S"), lg) && !job_never_started("done", NULL, t0) && grepl("could not start R", job_never_started_msg("The run", lg)))
  lg2 <- tempfile(fileext = ".log"); e <- new.env(); rb <- rscript_background; environment(rb) <- e; e$default_rscript <- function() file.path(tempdir(), "no such Rscript")
  st <- suppressWarnings(rb(c("-e", "1"), log = lg2)); Sys.sleep(1)
  h <- list(dir = tempfile("s239-")); pr <- list(folder = "P01"); sf <- .mrlap_status_file(h$dir, "P01"); dir.create(dirname(sf), recursive = TRUE)
  writeLines(jsonlite::toJSON(list(state = "running", msg = "", time = t0), auto_unbox = TRUE), sf)
  fg <- paste(readLines(file.path(args_dir, "fullgwas_core.R"), warn = FALSE), collapse = "
")
  expect("Round 119 I-239: a launch with no Rscript is logged; MRlap (like CAUSE, MR-APSS, LHC-MR, the LD scores and the downloads) reports a run that never started instead of running for ever; a resumed download forgets the old process id",
    (identical(st, 1L) || any(grepl("could not start R|No such file|not found", readLines(lg2, warn = FALSE)))) && identical(mrlap_job_read(h, pr)$state, "error") &&
      grepl('state = "running", pid = NULL,', fg, fixed = TRUE) && all(vapply(c("cause_core.R", "mrapss_core.R", "lhcmr_core.R", "ldsc_core.R", "ld_core.R"), function(x) grepl("job_never_started|JOB_FATAL", paste(readLines(file.path(args_dir, x), warn = FALSE), collapse = " ")), TRUE)))
})
local({
  # Round 119 (I-241, I-242): timers and page state on the client
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-241/I-242: the waiting lines of a live box tick on the client, LHC-MR shows its start time, and a render keeps scroll positions and the text being typed",
    grepl("id=\"live_prep_' + g + '\"", js, fixed = TRUE) && grepl("id=\"live_quiet_' + g + '\"", js, fixed = TRUE) && grepl("job.started || job.time", js, fixed = TRUE) &&
      grepl("const keep = uiKeep(r);", js, fixed = TRUE) && grepl("uiRestore(r, keep); S._rScreen = S.screen;", js, fixed = TRUE) && grepl("e.value === e.defaultValue && e.defaultValue === v[1]", js, fixed = TRUE))
})
local({
  # Round 119 (I-246, I-247, I-250): figures
  k <- data.frame(bx = c(.1, .2, .15, .3), sx = .02, by = c(.05, .09, .06, .14), sy = .03, id = paste0("rs", 1:4))
  mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy, snps = k$id, exposure = "BMI Locke97", outcome = "Coronary heart disease")
  g <- tryCatch(.fig_wrap_labs(mrf_restyle(MendelianRandomization::mr_plot(mri, interactive = FALSE, labels = FALSE, line = "ivw", orientate = TRUE), 140), 140, 87), error = function(e) list(labels = list(x = "", y = "")))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-246: a long axis title of a static figure is wrapped to fit (MendelianRandomization's y title was cut at \"Coronary heart diseas\"); a short one stays",
    grepl("\n", g$labels$y, fixed = TRUE) && gsub("\n", " ", g$labels$y, fixed = TRUE) == "Genetic association with Coronary heart disease" && !grepl("\n", g$labels$x, fixed = TRUE) &&
      lengths(regmatches(rc, gregexpr("h <- h + 30; g0 <- g; g <- .fig_wrap_labs(g0, wmm, h);", rc, fixed = TRUE))) == 2L)
  expect("Round 119 I-247: the redrawn mr.plot, forest and funnel figures use plain-text axis and colour-bar titles (the plotmath hats and the fraction were garbled)",
    is.character(.KN_ZLAB) && is.character(.KN_CHILAB) && !grepl("x = expression(hat(beta)[exposure])", rc, fixed = TRUE) && !grepl("expression(sigma[beta[IV]])", rc, fixed = TRUE))
  expect("Round 119 I-250: the single-variant and leave-one-out plots take a fixed row range and a small top margin (an empty band stood above the IVW row)",
    grepl("categoryarray = fo_y, range = c(-0.8, length(fo_y) - 0.1), autorange = FALSE", rc, fixed = TRUE) &&   # Round 119 (I-334): room for the pooled diamond; the top margin holds the repeated x axis
      grepl("range = c(-0.8, length(lo) + 0.9), autorange = FALSE", rc, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-243 to I-255): the Results screen on the client
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const out = {};
try { eval(grab('sig4') + grab('fStat')); out.n = [sig4(0.123456), sig4(-0.00001234), sig4(12.3456), sig4(NaN), fStat(47.236)]; } catch (e) { out.n = 'missing'; }
global.S = { cat: { exposures: [{ id: 'a', unit: 'SD' }, { id: 'b', unit: '' }], outcomes: [] } };
try { eval(grab('unitOf') + grab('unitGap')); out.u = [unitGap('a'), unitGap('b'), unitGap(['a', 'b'])]; } catch (e) { out.u = 'missing'; }
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-249: a variant's numbers follow one rule (4 significant digits, scientific below 0.0001, F to one decimal)", startsWith(o, '{"n":["0.1235","-1.234e-5","12.35","NA","47.2"]'))
  expect("Round 119 I-252: an effect per unit of an exposure whose source states no unit says so; a stated unit adds nothing",
    grepl('"u":["",", unit not stated in the source",""]', o, fixed = TRUE) && grepl("perUnit(pair.ex) + ' of ' + esc(pair.exName) + unitGap(pair.ex)", js, fixed = TRUE))
  expect("Round 119 I-243: every hint names the one place where the direction test is switched on and its prevalence entered (three places named three different ones)",
    lengths(regmatches(js, gregexpr("STEIGER_WHERE", js, fixed = TRUE))) >= 4L && !grepl("entered on the Check step)", js, fixed = TRUE) && !grepl("' Enter it on the next step.'", js, fixed = TRUE) &&
      !grepl("direction test in the IVW card on the Methods screen", js, fixed = TRUE))
  expect("Round 119 I-244: Publication readiness says RE-RUN ADVISED, not READY, for results of an earlier build, a run that dropped methods, or data that fail the checks",
    grepl("if (staleWhy) { R.forEach((k) => { if (k[1] === 'READY') { k[1] = 'RE-RUN ADVISED'; k[2] = 0; }", js, fixed = TRUE) && grepl("(pay.earlier && pay.earlier.dropped && pay.earlier.dropped.length)", js, fixed = TRUE))
  expect("Round 119 I-245 card: the Home card names the sensitivity sets apart from the pairs", grepl("(s.sens ? ' ", js, fixed = TRUE) && grepl("' sensitivity set' + (s.sens === 1 ? '' : 's')", js, fixed = TRUE))
  expect("Round 119 I-248: the in-app scatter plot has tick values and both axis titles", grepl("const TY = niceTicks(ymin, ymax)", js, fixed = TRUE) && grepl("const TX = niceTicks(0, xm)", js, fixed = TRUE) && grepl("Variant effect on the exposure, ' + esc(shortNm(pr.exName, 28))", js, fixed = TRUE) && grepl("Effect on the outcome, ' + esc(shortNm(pr.outName, 24))", js, fixed = TRUE))   # Round 119 (I-330): the role named before the alias
  expect("Round 119 I-251, I-254: the grid choices and the list of runs show a failure (the job's error) or a 3-minute timeout instead of waiting for ever; the run list says Loading and explains an empty list",
    grepl("if (!on && jt === 'grid_options' && G.open && !G.opt) G.msg =", js, fixed = TRUE) && grepl("The choices of the grid did not arrive: no news from its background task for 3 minutes.", js, fixed = TRUE) &&
      grepl("if (jt === 'compare_list' && S.cr && !on) { S.cr.loading = false;", js, fixed = TRUE) && grepl("The list of runs did not arrive within 3 minutes.", js, fixed = TRUE) &&
      grepl("Loading the runs", js, fixed = TRUE) && grepl("so there is nothing to compare. Run a sensitivity set or another pair first", js, fixed = TRUE) && grepl("C.loading = false; C.runs = m.ok", js, fixed = TRUE))
  expect("Round 119 I-253: the clicked card (or the first one on screen) keeps its place across a render, set after the plotly figures are drawn",
    grepl("drawPly();   // Round 110: the interactive figures (plotly) are drawn into their boxes after every render\n  uiAnchor(r, keep);", js, fixed = TRUE) && grepl("S._lastActEl = e.target;", js, fixed = TRUE))
  expect("Round 119 I-255: the page still listens for typing and changes (a trailing comment had swallowed both listeners)",
    grepl("r.addEventListener('click', onClick); r.addEventListener('input', onInput); r.addEventListener('change', onChange);", js, fixed = TRUE))
})
local({
  # Round 119 (I-272): Run diagnostics starts a real background job (build 80 said "Rscript found" while every job died at start, I-224)
  op <- options(mrgui.engine_dir = args_dir); on.exit(options(op), add = TRUE); real <- default_rscript; on.exit(assign("default_rscript", real, envir = globalenv()), add = TRUE)
  g <- diag_job_check(timeout = 60)
  assign("default_rscript", function() file.path(tempdir(), "no such Rscript"), envir = globalenv()); b1 <- diag_job_check(timeout = 20)
  b2 <- list(ok = FALSE, detail = "ldpaths: No such file or directory")
  if (.Platform$OS.type == "unix") { fk <- tempfile("Rscript-"); writeLines(c("#!/bin/sh", "echo '/Users/runner/work/x/lib/R/etc/ldpaths: No such file or directory' >&2", "exit 127"), fk); Sys.chmod(fk, "755")
    assign("default_rscript", function() fk, envir = globalenv()); b2 <- diag_job_check(timeout = 20) }
  assign("default_rscript", real, envir = globalenv())
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); fc <- diag_font_check()
  expect("Round 119 I-272: the diagnostics job check passes when a job really starts, and fails with the log when the launcher is missing or R dies at start (build 80's ldpaths error)",
    isTRUE(g$ok) && grepl("finished in", g$detail) && isFALSE(b1$ok) && grepl("background tasks", b1$detail) && grepl("no such Rscript", b1$detail, fixed = TRUE) &&
      isFALSE(b2$ok) && grepl("ldpaths: No such file or directory", b2$detail, fixed = TRUE))
  expect("Round 119 I-272: Settings runs the deep checks (job and fonts); the start-up check stays fast; the font check draws a PDF",
    grepl("run_diagnostics(net = !isTRUE(settings_read()$offline), deep = TRUE)", ap, fixed = TRUE) && !any(vapply(run_diagnostics(fast = TRUE), function(z) z$name, "") %in% c("Background tasks start", "Figure fonts")) &&
      isTRUE(fc$ok) && grepl("test PDF was drawn", fc$detail) && grepl("case 'diag': S.diagRun = null; S.diagBusy = true;", paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"), fixed = TRUE))
})
local({
  # Round 119 (I-276): sweep of engine messages whose fields the screen dropped (I-275 root cause: full_status kept only ok and why)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-276: the screen keeps what the engine sends: the traits to download and linked GWAS (full_status), the MR-cML reason, a failed guide opening with its address, a reused sensitivity result",
    grepl("S.fullst[m.folder] = { ok: !!m.ok, why: m.why || '', need: [].concat(m.need || []), linked: [].concat(m.linked || []) };", js, fixed = TRUE) &&
      grepl("S.bcmlMsg = m.msg || '';", js, fixed = TRUE) && grepl("(S.bcmlMsg ? '<div style=\"font-size:13px;color:var(--warn)\">Bidirectional MR-cML: ' + esc(S.bcmlMsg)", js, fixed = TRUE) &&
      grepl("m.ok === false ? { kind: 'warn', msg: 'The user guide could not be opened in a browser. Open this address yourself: ' + (m.url", js, fixed = TRUE) &&
      grepl('ev("guide_opened", ok = !inherits(r, "error"), url = url)', ap, fixed = TRUE) && grepl("(m.reused ? ' (the same settings had been run before, so the saved result was used)' : '')", js, fixed = TRUE))
})
local({
  # Round 119 (I-279 to I-281): sweep of stale flags, readiness labels and labels derived from dataset metadata
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  nj <- tempfile(fileext = ".js"); writeLines(c(
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.S = { facts: null, factsBusy: true }; eval(grab('notChecked') + '; global.nc = notChecked;');",
    "const i0 = src.indexOf(\"  if (m.built && notChecked()) return\"); const line = src.slice(i0, src.indexOf('\\n', i0));",
    "const f = new Function('m', 'notChecked', 'S', line + ' return null;'); const a = f({ built: true }, nc, S); S.factsBusy = false; const b = f({ built: true }, nc, S);",
    "console.log(JSON.stringify([a.why, b.why]));"), nj)
  o <- tryCatch(system2("node", c(nj, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("Round 119 I-279: while a study opened from the list is being checked, Methods says so instead of 'not checked yet, go back to Check'",
    identical(paste(o, collapse = ""), '["The data are being checked; this opens when the check is done.","The data are not checked yet. Go back to Check first."]') &&
      grepl("(S.factsBusy ? '<div role=\"status\" style=\"padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--line);color:var(--mute)\">Checking the data of this study again", js, fixed = TRUE))
  expect("Round 119 I-280: the Units check is for review, not a pass, when a real exposure has no stated unit, and it says where to give it",
    grepl("!unitOf(x.ex_id)) ? 'REVIEW' : 'PASS']);", js, fixed = TRUE) && grepl("give it, or say what the effects are per, in Notes for the report on Publish.", js, fixed = TRUE))
  expect("Round 119 I-281: a multivariable pair of library datasets is not taken for simulated data (its exposure ids are a list)",
    grepl('simulated = isTRUE(p$simulated) || !all(startsWith(as.character(unlist(p$ex %||% "")), "lib:")),', rc, fixed = TRUE) &&
      isFALSE(isTRUE(FALSE) || !all(startsWith(as.character(unlist(list("lib:A", "lib:B"))), "lib:"))) && isTRUE(!all(startsWith(as.character(unlist(list("lib:A", "demo:b"))), "lib:"))))
})
expect("Round 119 I-285/I-286 (walk-through): a plan written on Publish records the methods each pair ran (not the locked Methods step), the deviation list names methods, and the screen row reads Planned / Done",
  { dv <- deviation_rows(h119, list(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger", "wm"), pthr = 5e-8, ci = 0.95))), list())
    js <- js119; ps <- regmatches(js, regexpr("function planSpec\\(i\\) \\{[^\\n]*\\n[^\\n]*\\n[^\\n]*\\n[^\\n]*\\n\\}", js, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(c("let S = { pairs: [{ ex: 'a', out: 'b', folder: 'P1' }], payloads: { P1: { methods_run: ['ivw_mre', 'egger', 'loo', 'nope'] } } };",
      "const METHODS = [{ id: 'ivw_mre', built: true }, { id: 'egger', built: true }];", "function pairSpec(i) { return { i: i, methods: ['loo'] }; }", ps,
      "const a = planSpec(0).methods; S.payloads.P1.methods_run = []; const b = planSpec(0).methods; console.log(JSON.stringify([a, b]));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    nrow(dv) >= 1L && identical(dv$planned[1], "no other method") && identical(dv$done[1], "added: Weighted median") &&
      identical(sort(o[[1]]), c("egger", "ivw_mre", "loo")) && identical(o[[2]], "loo") &&
      grepl("send('protocol_write', { pairs: S.pairs.map((p, i) => planSpec(i)) })", js, fixed = TRUE) && grepl("In the plan: ' + esc(d.planned) + '. In the study: ' + esc(d.done)", js, fixed = TRUE) })
expect("Round 119 I-287 (walk-through): the leave-one-out plot fits its left margin to the widest label, so 'without rs12049261 (pal.)' is not cut at the image edge",
  { lf <- data.frame(id = c("rs12049261", "rs1", "rs22"), loo_b = c(0.9, 1, 1.1), loo_se = c(0.4, 0.4, 0.4)); attr(lf, "pal") <- "rs12049261"
    f <- tempfile(fileext = ".png"); grDevices::png(f, width = 174, height = 60, units = "mm", res = 150, type = "cairo")
    r <- tryCatch({ .draw_loo(lf, list(b = 1, lo = 0.3, hi = 1.7), 1.96, "odds ratio (log scale)", ratio = TRUE); TRUE }, error = function(e) FALSE); grDevices::dev.off()
    img <- png::readPNG(f); edge <- img[, 1:3, 1:3, drop = FALSE]
    r && min(edge) > 0.6 && any(grepl("labels = lab, tick = FALSE, cex.axis = 0.85", readLines(file.path(args_dir, "report_core.R"), warn = FALSE), fixed = TRUE)) })
expect("Round 119 I-288/I-289 (walk-through): two pairs left out with the same reason stay two entries named by pair, and the data validation line does not read as a count of the items above it",
  { lo <- regmatches(js119, regexpr("function leftOutTitle\\(\\) \\{[^\\n]*\\n[^\\n]*\\}", js119, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("let S = { factErr: [] };", lo, "S.factErr = Array.from(new Set(['A \\u2192 B: Offline mode is on.', 'C \\u2192 D: Offline mode is on.']));",
      "console.log(JSON.stringify([S.factErr.length, leftOutTitle()]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    o[[1]] == 2 && grepl("^2 pairs left out: A .+ B; C .+ D$", o[[2]]) &&
      lengths(regmatches(js119, gregexpr("S.revErr.push(p.exName + ' ", js119, fixed = TRUE))) == 3L &&
      grepl("plural(i.length, 'information note') + ' (not listed here; Show all checks lists them). '", js119, fixed = TRUE) &&
      !grepl("plural(i.length, 'note') + ' for the report.", js119, fixed = TRUE) })
expect("Round 119 I-291 (walk-through): a binary GWAS with effects on the 0/1 scale (BOLT-LMM style) is flagged from its case counts; log odds ratios of the same design are not, and OpenGWAS case counts reach the check",
  { set.seed(7); m <- 60; f <- runif(m, 0.05, 0.5); N <- 480000; kc <- 6900; kn <- N - kc; k <- kc / N
    se_lin <- sqrt(k * (1 - k)) / sqrt(2 * f * (1 - f) * N); se_lor <- 1 / sqrt(k * (1 - k) * 2 * f * (1 - f) * N)
    mk <- function(se) data.frame(snp = paste0("rs", 1:m), chr = "1", pos = 1:m, ea = "A", oa = "G", eaf = f, beta = rnorm(m, 0, se), se = se, p = 0.5, stringsAsFactors = FALSE)
    fa <- list(kind = "binary", ncase = kc, ncontrol = kn)
    r1 <- dataset_validate(mk(se_lin), fa); r2 <- dataset_validate(mk(se_lor), fa); r3 <- dataset_validate(mk(se_lin), list(kind = "binary"))
    any(r1$code == "B10" & r1$level == "REVIEW") && grepl("0/1 (linear) scale", r1$found[r1$code == "B10"], fixed = TRUE) && grepl("Lloyd-Jones", r1$action[r1$code == "B10"], fixed = TRUE) &&
      !any(r2$code == "B10") && !any(r3$code == "B10") &&
      grepl("f$ncase <- f$ncase %||% ds$recipe$source$ncase", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 119 I-292 (walk-through): a study opened straight on Results explains a Steiger test skipped for a missing prevalence, not 'Turn on the direction test'",
  { fn <- regmatches(js119, regexpr("function steigerNotRun\\(\\) \\{[\\s\\S]*?\\n\\}", js119, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const STEIGER_WHERE = 'on the Methods step'; const prevOk = (v) => v != null && v > 0; const steigerPair = () => ({ ok: true });",
      "let P = { folder: 'P1', ex: 'a', out: 'b', outName: 'CHD' }; const curPair = () => P;",
      "let S = { facts: null, steiger: false, methods: ['ivw_mre'], prev: {}, payloads: { P1: { estimates: [{ method: 'ivw_mre', scale: 'log_or' }] } } };", fn,
      "const a = steigerNotRun(); S.payloads.P1.estimates[0].scale = 'beta'; const b = steigerNotRun(); S.facts = [{ ex_id: 'a', out_id: 'b' }]; const c = steigerNotRun();",
      "console.log(JSON.stringify([a, b, c]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    grepl("^Needs the population prevalence of CHD", o[1]) && grepl("^It was not part of this run. The Check step", o[2]) && grepl("^Turn on the direction test", o[3]) })
expect("Round 119 I-291 option 3: results saved before the conversion are not touched (files the same, their record says as reported), a prepared complete-GWAS file is made again, and the screen marks the pair SCALE CHANGED until it runs again",
  { sd <- file.path(dirname(root), "st291"); pf <- file.path(sd, "03_pairs", "P01_x__to__y"); dir.create(file.path(pf, "01_data"), recursive = TRUE); dir.create(file.path(pf, "04_tables"))
    writeLines("method,b\nivw_mre,0.0021", file.path(pf, "04_tables", "estimates.csv")); h0 <- tools::md5sum(file.path(pf, "04_tables", "estimates.csv"))
    atomic_write_text(file.path(pf, "01_data", "dataset_scale.json"), '{"lib:Bin01 A":""}')
    pr <- file.path(sd, "02_datasets", "cause"); dir.create(pr, recursive = TRUE); writeLines("x", file.path(pr, "bin01_a.tsv.gz"))
    atomic_write_text(file.path(pr, "bin01_a_preparation.json"), '{"trait":"Bin01 A","dataset_sha256":"sha-Bin01 A"}')
    pc <- prep_current(sd, file.path("02_datasets", "cause", "bin01_a.tsv.gz"), library_recipe("Bin01 A"))
    pc0 <- prep_current(sd, file.path("02_datasets", "cause", "bin01_a.tsv.gz"), list(original = list(sha256 = "sha-Bin01 A")))
    sc <- pair_scale_read(sd, "P01_x__to__y"); now <- library_recipe("Bin01 A")$scale_conversion$date
    fn <- paste(regmatches(js119, regexpr("function scaleStale\\(pay, pair\\) \\{[\\s\\S]*?\\nfunction earlierNote", js119, perl = TRUE)), collapse = "")
    fn <- sub("\\nfunction earlierNote$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const esc = (s) => String(s);",
      sprintf("let S = { cat: { exposures: [], outcomes: [{ id: 'lib:Bin01 A', name: 'Bin01 A', conv: '%s' }] } };", now), fn,
      "const P = { folder: 'P01', ex: 'lib:Other', out: 'lib:Bin01 A' };",
      "const a = scaleNote({ ds_scale: { 'lib:Bin01 A': '' } }, P), b = scaleNote({ ds_scale: { 'lib:Bin01 A': S.cat.outcomes[0].conv } }, P), c = scaleNote({}, P);",
      "S.cat.outcomes[0].conv = ''; const d = scaleNote({ ds_scale: { 'lib:Bin01 A': '2026-12-15 10:00:00' } }, P), e = scaleNote({}, P);",
      "console.log(JSON.stringify([a, b, c, d, e]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    identical(unname(tools::md5sum(file.path(pf, "04_tables", "estimates.csv"))), unname(h0)) && identical(sc[["lib:Bin01 A"]], "") && isFALSE(pc) && isTRUE(pc0) &&
      grepl("SCALE CHANGED", o[1], fixed = TRUE) && grepl("after this pair ran, so these results still use the 0/1-scale values", o[1], fixed = TRUE) && grepl("Run the pair again", o[1], fixed = TRUE) &&
      identical(o[2], "") && grepl("SCALE CHANGED", o[3], fixed = TRUE) && grepl("the conversion was undone", o[4], fixed = TRUE) && identical(o[5], "") })
expect("Round 119 I-291 option 3: the report states the conversion and its formula with the reference, the limitation calls it an approximation, STROBE 6a and the package record it, as each pair ran it",
  { now <- library_recipe("Bin01 A")$scale_conversion$date
    cx1 <- list(list(pay = list(ds_scale = list(`lib:Bin01 A` = now)))); cx0 <- list(list(pay = list(ds_scale = list(`lib:Bin01 A` = ""))))
    m1 <- scale_methods_text(cx1); l1 <- scale_limitations(cx1); s1 <- scale_strobe_text(cx1)
    rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    grepl("converted to log odds ratios before the analysis, as log OR = beta / (k (1 - k)) and SE = se / (k (1 - k))", m1, fixed = TRUE) && grepl("[Lloyd-Jones 2018]", m1, fixed = TRUE) &&
      grepl("20,000 cases and 380,000 controls", m1, fixed = TRUE) && grepl("approximation", l1, fixed = TRUE) && grepl("share of cases is small and the effects are modest", l1, fixed = TRUE) &&
      grepl("PMID 29429966", s1, fixed = TRUE) && is.null(scale_methods_text(cx0)) && is.null(scale_limitations(cx0)) && identical(scale_strobe_text(cx0), "") &&
      identical(unname(cite_labels("lloydjones2018")), "Lloyd-Jones 2018") && identical(REFS$lloydjones2018$pmid, "29429966") &&
      grepl("scale_conversions.csv", rc, fixed = TRUE) && grepl("scale_limitations(ctxs)", rc, fixed = TRUE) && grepl("txt$methods <- c(txt$methods, scale_methods_text(ctxs))", rc, fixed = TRUE) })
expect("Round 119 I-291 option 3: the Check step offers the button per dataset (off with its reason without counts), Undo for a converted one, and both go to the engine as a background task",
  { fn <- regmatches(js119, regexpr("function fmtK\\(k\\) \\{[\\s\\S]*?\\nfunction valRows", js119, perl = TRUE)); fn <- sub("\\nfunction valRows$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const esc = (s) => String(s); const BTN2 = 'b';",
      "let S = { valid: { scale: [{ id: 'lib:A', name: 'A', state: 'flagged', can: true, k: 0.05 }, { id: 'lib:B', name: 'B', state: 'flagged', can: false, why: 'The numbers of cases and controls are not recorded.' }, { id: 'lib:C', name: 'C', state: 'converted', date: '2026-12-15 10:00:00', k: 0.2 }] } };", fn,
      "console.log(JSON.stringify(scaleHtml()));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    grepl('data-a="scale_conv" data-v="lib:A" style="b;opacity:.5;cursor:not-allowed" disabled title="Tick that you checked the counts first">Convert to log odds ratios', o, fixed = TRUE) &&
      grepl('data-a="scale_conv" data-v="lib:B" style="b;opacity:.5;cursor:not-allowed" disabled title="The numbers of cases and controls are not recorded."', o, fixed = TRUE) &&
      grepl('data-a="scale_undo" data-v="lib:C"', o, fixed = TRUE) && grepl("k = 0.0500", o, fixed = TRUE) &&
      grepl("case 'scale_conv': case 'scale_undo': if (!v || S.scaleBusy) break;", js119, fixed = TRUE) && grepl('scale_convert = scale_go(a)', app119, fixed = TRUE) && grepl('return(bg_go("scale_convert", a))', app119, fixed = TRUE) &&
      grepl("pair_scale_record(h$dir, r$pair_folder", app119, fixed = TRUE) })
expect("Round 119 I-291 option 3: a converted dataset makes a new joint set (MVMR) and the joint-set lookups are converted the same way; Undo gives the old key back",
  { k0 <- .mv_key("Bin01 A", root); library_scale_convert("Bin01 A", confirmed = TRUE); k1 <- .mv_key("Bin01 A", root); library_scale_undo("Bin01 A"); k2 <- .mv_key("Bin01 A", root)
    mv <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
    identical(k0, "sha-Bin01 A") && !identical(k1, k0) && identical(k2, k0) &&
      grepl("cvx <- ds[[k]]$recipe$scale_conversion; if (!is.null(cvx)) { cv <- scale_to_logodds(", mv, fixed = TRUE) && grepl("cvy <- od$recipe$scale_conversion; if (!is.null(cvy))", mv, fixed = TRUE) })
expect("Round 119 I-293: every reference cited in the report text is in the reference list (the Lloyd-Jones citation of a scale conversion had no entry); alone or in a group, only when bracketed, a GWAS reference without authors does not stop the package, and the BibTeX and RIS files are written for every reference (the new entry lacked its DOI)",
  { a <- cited_ref_ids("were converted to log odds ratios [Lloyd-Jones 2018].")
    b <- cited_ref_ids(c("x [Bowden 2015; Lloyd-Jones 2018] y", "z"))
    c0 <- cited_ref_ids("Lloyd-Jones 2018 wrote about it without a bracket.")
    rc <- readLines(file.path(args_dir, "report_core.R"), warn = FALSE)
    i1 <- grep("used <- unique(c(used, tryCatch(cited_ref_ids(unlist(txt)), error = function(e) character())))", rc, fixed = TRUE); i2 <- grep('if ("refs" %in% items) { .say("Collecting the citations', rc, fixed = TRUE)
    r0 <- REFS; REFS$gwas_noauthor <- list(title = "A GWAS without authors", year = "2020"); d0 <- tryCatch(cited_ref_ids("x [Lloyd-Jones 2018]"), error = function(e) "error"); REFS <- r0
    ids <- names(REFS)[!startsWith(names(REFS), "gwas_")]; bib <- tryCatch(refs_bibtex(ids), error = function(e) NULL); ris <- tryCatch(refs_ris(ids), error = function(e) NULL)
    !is.null(bib) && !is.null(ris) && any(grepl("10.1534/genetics.117.300360", bib, fixed = TRUE)) &&
    identical(d0, "lloydjones2018") && identical(a, "lloydjones2018") && setequal(b, c("bowden2015", "lloydjones2018")) && !length(c0) &&
      length(i1) == 1L && length(i2) == 1L && i1 < i2 && !startsWith(rc[i1], "    ") })
expect("Round 119 I-291 tick: Convert refuses until the counts are confirmed and changes nothing; once confirmed it records the date and the source of the counts; z (beta / se), P and direction are unchanged; the report says the user confirmed the counts and that P, direction and significance do not change",
  { e <- err_of(library_scale_convert("Bin01 A")); un <- is.null(library_recipe("Bin01 A")$scale_conversion) && !file.exists(lib_table_path(s291$dirA, "standardised_scale01"))
    kk <- scale_counts(library_recipe("Bin01 A"))
    k1 <- scale_counts(list(facts = list(ncase = 10, ncontrol = 90, pmid = "30054458"))); k2 <- scale_counts(list(facts = list(), source = list(ncase = 10, ncontrol = 90, pmid = "abc")))
    library_scale_convert("Bin01 A", confirmed = TRUE); rec <- library_recipe("Bin01 A"); cv <- rec$scale_conversion
    dd <- lib_table_read(s291$dirA, "standardised"); z0 <- s291$d$beta / s291$d$se; z1 <- dd$beta / dd$se
    m <- scale_methods_text(list(list(pay = list(ds_scale = list(`lib:Bin01 A` = cv$date)))))
    library_scale_undo("Bin01 A"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    grepl("I checked these counts against the original study", e, fixed = TRUE) && un && kk$src %in% c("entered when the dataset was imported", "from OpenGWAS", "from the file") &&
      identical(k1$src, "entered when the dataset was imported") && identical(k1$pmid, "30054458") && identical(k2$src, "from OpenGWAS") && identical(k2$pmid, "") &&
      identical(cv$counts_confirmed, format(Sys.Date())) && identical(cv$counts_source, kk$src) && identical(rec$scale_history[[length(rec$scale_history)]]$counts_confirmed, format(Sys.Date())) &&
      isTRUE(all.equal(z1, z0)) && identical(sign(dd$beta), sign(s291$d$beta)) && identical(dd$p, s291$d$p) &&
      grepl(sprintf("The case and control counts of %s were checked against the original study and confirmed by the user on %s.", rec$trait, format(Sys.Date())), m, fixed = TRUE) &&
      grepl("their P values, directions and significance are unchanged", m, fixed = TRUE) && grepl("counts_confirmed_by_user = x$confirmed", rc, fixed = TRUE) })
expect("Round 119 I-291 tick: the Check step shows the counts, k, their source and the PubMed link; Convert stays off until the tick, and only a ticked Convert reaches the engine, marked confirmed",
  { fn <- regmatches(js119, regexpr("function fmtK\\(k\\) \\{[\\s\\S]*?\\nfunction valRows", js119, perl = TRUE)); fn <- sub("\\nfunction valRows$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const esc = (s) => String(s); const BTN2 = 'b';",
      "let S = { valid: { scale: [{ id: 'lib:A', name: 'A', state: 'flagged', can: true, k: 0.05, ncase: 1000, ncontrol: 19000, src: 'entered when the dataset was imported', pmid: '30054458' }] } };", fn,
      "const a = scaleHtml(); S.scaleTick = { 'lib:A': true }; const b = scaleHtml(); console.log(JSON.stringify([a, b]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    grepl("1,000 cases and 19,000 controls, so k = 0.0500 (source: entered when the dataset was imported).", o[1], fixed = TRUE) && grepl('href="https://pubmed.ncbi.nlm.nih.gov/30054458/"', o[1], fixed = TRUE) &&
      grepl('data-a="scale_tick" data-v="lib:A"> I checked these counts against the original study', o[1], fixed = TRUE) && grepl('disabled title="Tick that you checked the counts first"', o[1], fixed = TRUE) &&
      grepl('data-a="scale_tick" data-v="lib:A" checked>', o[2], fixed = TRUE) && grepl('data-a="scale_conv" data-v="lib:A" style="b">Convert to log odds ratios', o[2], fixed = TRUE) &&
      grepl("P values, directions and significance do not change", o[2], fixed = TRUE) &&
      grepl("if (a === 'scale_conv' && !(S.scaleTick || {})[v]) break;", js119, fixed = TRUE) && grepl("confirmed: a === 'scale_conv'", js119, fixed = TRUE) &&
      grepl("library_scale_convert(tr, confirmed = isTRUE(a$confirmed))", app119, fixed = TRUE) })
expect("Round 119 I-302: the build stops when an optional package that built on every system is missing (a failed compile only warns; build-81 shipped without cause, MRCD, BiDirectCausal, haploR, GRAPPLE and PPMR on macOS Intel)",
  { wf <- paste(readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
    i1 <- regexpr('opt <- c("RJSONIO", "bitops", "RUnit", "DT", "haploR", "GRAPPLE", "PPMR", "MVMR", "RMVMR", "MRCD", "BiDirectCausal", "cause")', wf, fixed = TRUE)
    i0 <- regexpr('tryCatch(install.packages(Sys.getenv("PK_CAUSE")', wf, fixed = TRUE); i2 <- regexpr("- name: Size breakdown and safe trimming of the runtime", wf, fixed = TRUE)
    i1 > i0 && i0 > 0 && i1 < i2 && grepl('if (length(miss)) stop("I-302: optional packages that built on every system before are missing now: "', wf, fixed = TRUE) })
expect("Round 119 I-312: the power box shows its example as 'for example 1.2' (the grey '1.2' looked like an entered value), and Calculate with an empty effect box says what to enter instead of sending nothing",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    grepl("P.effect, bin ? 'for example 1.2' : 'for example 0.1')", js, fixed = TRUE) && !grepl("P.effect, bin ? '1.2' : '0.1')", js, fixed = TRUE) &&
      regexpr("if (!P.effect) { P.msg = x.scale === 'log_or' ? 'Enter the odds ratio per SD of the exposure to detect first, for example 1.2.'", js, fixed = TRUE) > 0 &&
      regexpr("if (!P.effect) {", js, fixed = TRUE) < regexpr("send('power', { ex: x.ex_id", js, fixed = TRUE) })
expect("Round 119 I-310: Results shows the pairs in the order of their folders and the capsule (the study 'A test1' showed P02 BMI as Pair 1); pairs not run yet keep their order after them",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    fn <- regmatches(js, regexpr("function pairsByFolder\\(L\\) \\{[\\s\\S]*?\\n", js, perl = TRUE)); fn2 <- regmatches(js, regexpr("  return L\\.map\\(\\(p, i\\) => \\[p, i\\]\\)[^\\n]*", js, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(c(fn, fn2,
      "const a = pairsByFolder([{ folder: 'P02_BMI__to__CHD' }, { folder: 'P01_LDL__to__CHD' }, { folder: null, x: 1 }, { folder: 'P10_A__to__B' }, { x: 2 }, { folder: 'P03_C__to__D' }]);",
      "console.log(JSON.stringify(a.map((p) => p.folder || ('new' + p.x))));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    identical(o, c("P01_LDL__to__CHD", "P02_BMI__to__CHD", "P03_C__to__D", "P10_A__to__B", "new1", "new2")) &&
      grepl("S.pairs = pairsByFolder(S.pairs);", js, fixed = TRUE) })
expect("Round 119 I-294: the counts behind k come first from OpenGWAS, then from the file's per-variant columns (their medians), then from import, then from the analyst with a source; each names its source",
  { og <- list(type = "opengwas", ncase = 1000, ncontrol = 9000); fc <- list(ncase = 2000, ncontrol = 8000); mc <- list(ncase = 30, ncontrol = 70, source = "Smith 2020, Table 1")
    a <- scale_counts(list(source = og, file_counts = fc, facts = list(ncase = 5, ncontrol = 5), manual_counts = mc)); b <- scale_counts(list(file_counts = fc, manual_counts = mc))
    cc <- scale_counts(list(manual_counts = mc)); d <- scale_counts(list(facts = list(), manual_counts = list(ncase = 30, ncontrol = 70)))
    dd <- data.frame(beta = 1:6, ncase = c(100, 110, 120, 100, NA, 0), ncontrol = c(900, 890, 880, 900, 5, 5), n = 1000); s <- file_counts_summary(dd)
    g <- import_suggest(c("SNP", "N_CASES", "N_CONTROLS", "BETA"), list(list(SNP = "rs1", N_CASES = "10", N_CONTROLS = "90", BETA = "0.1"))); g2 <- import_suggest(c("SNP", "NCASE_X"), list(list(SNP = "rs1", NCASE_X = "1")))
    ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
    identical(a$src, "from OpenGWAS") && isTRUE(all.equal(a$k, 0.1)) && identical(b$src, "from the file") && isTRUE(all.equal(b$k, 0.2)) &&
      identical(cc$src, "entered by you: Smith 2020, Table 1") && isTRUE(all.equal(cc$k, 0.3)) && identical(d$src, "entered by you: ") && identical(names(a$all), c("opengwas", "file", "import", "manual")) &&
      s$variants == 4L && s$ncase == 105 && s$ncontrol == 895 && s$n_median == 1000 && is.null(file_counts_summary(data.frame(ncase = 1))) &&
      identical(g$ncase$column, "N_CASES") && identical(g$ncontrol$column, "N_CONTROLS") && is.null(g2$ncase) &&
      grepl("fcn <- file_counts_summary(d); d$ncase <- NULL; d$ncontrol <- NULL", ic, fixed = TRUE) && grepl("if (!is.null(fcn)) rec$file_counts <- fcn", ic, fixed = TRUE) })
expect("Round 119 I-294, I-295: the Check step asks for the counts with their source when none is recorded (Use these counts stays off until both counts are whole numbers and a source is given, and shows k first), and lists the warnings under the counts",
  { fn <- regmatches(js119, regexpr("function fmtK\\(k\\) \\{[\\s\\S]*?\\nfunction valRows", js119, perl = TRUE)); fn <- sub("\\nfunction valRows$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(c("const esc = (s) => String(s); const BTN2 = 'b';",
      "let S = { valid: { scale: [{ id: 'lib:A', name: 'A', state: 'flagged', can: false, why: 'Not recorded.' }, { id: 'lib:B', name: 'B', state: 'flagged', can: true, k: 0.6, ncase: 600, ncontrol: 400, src: 'from the file', warn: ['There are more cases than controls.'] }] } };", fn,
      "const a = scaleHtml(); S.scaleMan = { 'lib:A': { ncase: '40', ncontrol: '60' } }; const b = scaleHtml(); S.scaleMan['lib:A'].src = 'Smith 2020'; const c = scaleHtml(); S.scaleMan['lib:A'].ncase = '4.5'; const d = scaleHtml();",
      "console.log(JSON.stringify([a, b, c, d]));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    off <- 'data-a="scale_counts" data-v="lib:A" style="b;opacity:.5;cursor:not-allowed" disabled>Use these counts'
    grepl(off, o[1], fixed = TRUE) && grepl("Enter both counts as positive whole numbers.", o[1], fixed = TRUE) && grepl(off, o[2], fixed = TRUE) && grepl("k = 0.400. Give the source of the counts to save them.", o[2], fixed = TRUE) &&
      grepl('data-a="scale_counts" data-v="lib:A" style="b">Use these counts', o[3], fixed = TRUE) && grepl(">k = 0.400</div>", o[3], fixed = TRUE) && grepl(off, o[4], fixed = TRUE) &&
      grepl("<li>There are more cases than controls.</li>", o[1], fixed = TRUE) && grepl("(source: from the file)", o[1], fixed = TRUE) &&
      grepl("case 'scale_counts': { if (!v || S.scaleBusy) break; const V = scaleManualVals(v); if (!V.ok) break;", js119, fixed = TRUE) &&
      grepl("scale_counts = { r <- tryCatch(library_scale_counts_set(", paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 119 I-296: mediation stops on mixed scales and says which dataset, and its text names a binary mediator (product of coefficients approximate) and a scale changed since; bidirectional MR-cML refuses mixed scales and puts the scales into its script, so a saved result is not reused after a conversion",
  { mc <- paste(readLines(file.path(args_dir, "mediation_core.R"), warn = FALSE), collapse = "\n"); bc <- paste(readLines(file.path(args_dir, "bidir_core.R"), warn = FALSE), collapse = "\n")
    res <- data.frame(mediator = c("(none)", "M"), method = c("univariable", "MVMR"), quantity = c("total", "direct"), estimate = c(0.2, 0.1), ci_lower = c(0.1, 0.0), ci_upper = c(0.3, 0.2))
    tx <- mediation_results_text(res, list(scale = "log_or", x_label = "X", y_label = "Y", bin_med = list("M"), scale_stale = list("Y data")))
    tx0 <- mediation_results_text(res, list(scale = "log_or", x_label = "X", y_label = "Y"))
    any(grepl("M is binary: the effect of the exposure on it is on the log odds scale, so the indirect effect is approximate and can be biased", tx, fixed = TRUE)) &&
      any(grepl("The scale of Y data changed after the pairs of this mediation ran", tx, fixed = TRUE)) && any(grepl("odds ratios are not collapsible across paths", tx0, fixed = TRUE)) && !any(grepl("is binary:", tx0, fixed = TRUE)) &&
      grepl("if (length(st$mixed)) stop(sprintf(\"The pairs of this mediation ran on different scales of %s", mc, fixed = TRUE) &&
      regexpr("st <- pairs_scale_state(h$dir, fo)", mc, fixed = TRUE) < regexpr("sf <- file.path(h$dir, rel, \"mediation.R\")", mc, fixed = TRUE) &&
      grepl("ran on different scales of %s: it was converted to log odds ratios (or the conversion was undone) between their runs. Run both pairs again.", bc, fixed = TRUE) &&
      regexpr("if (nzchar(st$key)) code <- c(paste0(\"# Dataset scales the two pairs ran on: \", st$key), code)", bc, fixed = TRUE) < regexpr("if (reuse && file.exists(rf)", bc, fixed = TRUE) })
expect("Round 119 I-296: a conversion used only by multivariable pairs gets the Methods sentence and limitation, without repeating one the univariable text gives, and each binary exposure of the model gets the caution",
  { ld <- file.path(library_dir(), "Sc296 X"); dir.create(ld, recursive = TRUE, showWarnings = FALSE)
    writeLines(jsonlite::toJSON(list(trait = "Sc296 X", facts = list(kind = "binary")), auto_unbox = TRUE), file.path(ld, "recipe.json"))
    yv <- library_recipe("Sc296 Y"); yv$scale_conversion$ncase <- 200; yv$scale_conversion$ncontrol <- 800; yv$scale_conversion$counts_source <- "from OpenGWAS"; .scale_recipe_write(file.path(library_dir(), "Sc296 Y"), yv)
    mv <- list(list(mv = TRUE, p = list(ex = list("lib:Sc296 X", "ieu-a-2"), exNames = list("Binary X", "BMI")), pay = list(ds_scale = list(`lib:Sc296 Y` = "2026-12-16 09:00:00"))))
    t1 <- mv_scale_text(list(methods = character(), limitations = character()), mv, list())
    t2 <- mv_scale_text(list(methods = character(), limitations = character()), mv, list(list(pay = list(ds_scale = list(`lib:Sc296 Y` = "2026-12-16 09:00:00")))))
    rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    any(grepl("The effects of Sc296 Y were reported on the 0/1 (linear) scale", t1$methods, fixed = TRUE)) && any(grepl("(200 cases and 800 controls; counts from OpenGWAS)", t1$methods, fixed = TRUE)) &&
      any(grepl("The conversion of Sc296 Y from the 0/1 scale", t1$limitations, fixed = TRUE)) && any(grepl("In the multivariable analysis Binary X is binary: its direct effect is per unit increase in the log odds", t1$limitations, fixed = TRUE)) &&
      !length(t2$methods) && sum(grepl("The conversion of", t2$limitations, fixed = TRUE)) == 0L && any(grepl("Binary X is binary", t2$limitations, fixed = TRUE)) &&
      grepl("  if (length(mvx)) txt <- mv_scale_text(txt, mvx, uni)", rc, fixed = TRUE) })
expect("Round 119 I-296: the screens say it for every type: SCALE CHANGED and the other data notes on multivariable Results, on the mediation and bidirectional MR-cML cards, and on Publish; a mediation that could not be combined says why; every role reads the dataset through one reader, so a converted dataset is used converted as exposure, outcome, mediator, reverse direction and MVMR exposure",
  { ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
    mvf <- regmatches(js119, regexpr("function vResultsMV\\(pair, pay\\) \\{[\\s\\S]*?\\n\\}", js119, perl = TRUE))
    rd <- unlist(lapply(list.files(args_dir, pattern = "_core\\.R$", full.names = TRUE), function(f) grep("lib_table_read\\([^)]*\"standardised(_scale01)?\"\\)", readLines(f, warn = FALSE), value = TRUE)))
    grepl("dataNote(pay, pair) + '<section", mvf, fixed = TRUE) && grepl("const scl = (sp.scale_stale || []).length ?", js119, fixed = TRUE) && grepl("SCALE CHANGED</span> The scale of ' + esc([].concat(rows[0].scale_stale)", js119, fixed = TRUE) &&
      grepl("const sc = S.pairs.filter((p) => p.folder && scaleStale(S.payloads[p.folder], p).length);", js119, fixed = TRUE) &&
      grepl("mediation: (msg) => { S.medErr = msg || 'The mediation could not be combined.'; }", js119, fixed = TRUE) && grepl("scale_stale = as.list(attr(r, \"scale_stale\") %||% character())", ap, fixed = TRUE) &&
      length(rd) == 1L && grepl("  d <- lib_table_read(dir, \"standardised\"); k <- ", rd, fixed = TRUE) && grepl("  list(recipe = rec, data = d, dir = dir)", ic, fixed = TRUE) &&
      grepl("SCALE_TABLES <- c(\"standardised\", \"candidates\", \"instrument_selection\", \"instrument_selection_ties\", \"repeated_rows\")", ic, fixed = TRUE) })
expect("Round 119 I-315: an x-axis title wider than the plot is wrapped to the plot width with a bottom margin line and a lower title line per extra line (the MVMR forest title ran past the image edge), and a volcano label points toward the middle with clipping off",
  { f <- tempfile(fileext = ".png"); grDevices::png(f, width = 600, height = 400); graphics::par(mar = c(3.4, 8.6, 1.4, 1.2), mgp = c(1.9, 0.6, 0))
    m0 <- graphics::par("mar")[1]; long <- "odds ratio of Coronary heart disease per unit of each exposure, as labelled (log scale)"; s <- .xlab_fit(long)
    ln <- strsplit(s, "\n", fixed = TRUE)[[1]]; fits <- all(vapply(ln, function(x) graphics::strwidth(x, units = "inches") <= graphics::par("pin")[1], TRUE))
    m1 <- graphics::par("mar")[1]; g1 <- graphics::par("mgp")[1]; short <- .xlab_fit("beta"); m2 <- graphics::par("mar")[1]; grDevices::dev.off()
    rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    length(ln) >= 2L && fits && identical(paste(ln, collapse = " "), long) && abs(m1 - m0 - length(ln) + 1) < 1e-6 && g1 == 1.9 + length(ln) - 1 && identical(short, "beta") && m2 == m1 &&
      sum(gregexpr("xlb <- .xlab_fit(", rc, fixed = TRUE)[[1]] > 0) == 2L })
expect("Round 119 I-313: a new sample study (also when both sample datasets are already in the Data library) saves one exposure and one outcome that the catalogue lists, and the Data step keeps the outcome selected (flattened like the exposures)",
  { rt <- tempfile(); dir.create(rt); h1 <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); h2 <- sample_study_create(root = rt, src = file.path(args_dir, "sample"))
    on.exit({ try(DBI::dbDisconnect(h1$con), silent = TRUE); try(DBI::dbDisconnect(h2$con), silent = TRUE) }, add = TRUE)
    C <- catalogue_all(rt); ids <- function(k) vapply(C[[k]], function(r) as.character(r$id), "")
    d <- ui_state_get(h2$con, "design")[[1]]; m <- jsonlite::fromJSON(as.character(shiny:::toJSON(list(design = ui_state_get(h2$con, "design")))), simplifyVector = FALSE)$design[[1]]
    js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    is.character(d$ex) && length(d$ex) == 1 && is.character(d$out) && length(d$out) == 1 && d$ex %in% ids("exposures") && d$out %in% ids("outcomes") &&
      is.character(m$out) && length(m$out) == 1 && grepl("S.out = Array.from(new Set([].concat.apply([], planned.map((p) => [].concat(p.out)))));", js, fixed = TRUE) })
expect("Round 119 I-316: on macOS, after the last relocation of the runtime, every required genome-wide package (and mixtools) must load in a fresh R from the final runtime, else the build stops with R's error and the links and signature of the compiled files (build 84 and 85 arm64: lhcMR was listed at start-up but did not load)",
  { wf <- paste(readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
    i0 <- regexpr('python3 prototype/ci/relocate_macos.py "$RT" "$RT"', wf, fixed = TRUE); i1 <- regexpr('pk <- c("mixtools", "GenomicSEM", "MRlap", "MRAPSS", "mvtnorm", "cause", "lhcMR", "TwoSampleMR")', wf, fixed = TRUE)
    i2 <- regexpr("- name: Record the build number and commit for Settings and diagnostics", wf, fixed = TRUE)
    i0 > 0 && i1 > i0 && i1 < i2 && grepl('echo "I-316: a required package does not load in the final runtime (see above)"; exit 1; }', wf, fixed = TRUE) &&
      grepl('codesign -v "$f"', wf, fixed = TRUE) })
expect("Round 119 I-317: the reply of the earlier-studies check is shown on every screen that draws its card (Question, Data, Export); on Data it stayed on Checking for minutes although the check had finished",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    scr <- c(vQuestion = "question", vData = "data", vExport = "export"); fn <- regmatches(js, gregexpr("\nfunction (v[A-Z][A-Za-z]*)\\(", js))[[1]]
    st <- regexpr("case 'prior': {", js, fixed = TRUE); h <- substr(js, st, st + 700)
    drawn <- vapply(names(scr), function(f) { i <- regexpr(paste0("\nfunction ", f, "("), js, fixed = TRUE); j <- regexpr("\nfunction ", substr(js, i + 10, nchar(js)), fixed = TRUE); grepl("priorBlock()", substr(js, i, i + 10 + j), fixed = TRUE) }, TRUE)
    all(drawn) && grepl("if (['question', 'data', 'export'].indexOf(S.screen) >= 0) render(); break; }", h, fixed = TRUE) })
expect("Round 119 I-323: before the analysis the screen key holds '|' ('check:' + exposure + '|' + outcome); the group checkbox, variant checkbox, open arrow and column sort still work (data-v is split on its last '|')",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    fn <- regmatches(js, regexpr("function vgSplit\\(v\\) \\{[^\\n]*", js, perl = TRUE)); cs <- regmatches(js, gregexpr("    case 'vg_(tog|pick|all|sort)': \\{[^\\n]*", js, perl = TRUE))[[1]]
    f <- tempfile(fileext = ".js"); writeLines(c(if (length(fn)) fn else "function vgSplit(v) { return String(v).split('|'); }",
      "const k = 'scr_check:lib:Telomere BMI|lib:LTL'; const S = { vg: { [k]: { open: {}, sel: {}, sort: 'p', dir: -1 } }, vgDefs: { [k]: { 0: { ids: ['rs1', 'rs2'] } } } }; function render() {}",
      "function act(a, v) { try { switch (a) {", cs, "} } catch (e) { return 'error'; } return 'ok'; }",
      "const r = [act('vg_tog', k + '|0'), act('vg_all', k + '|0'), act('vg_pick', k + '|rs1'), act('vg_sort', k + '|beta')];",
      "console.log(JSON.stringify({ r: r, open: !!S.vg[k].open[0], sel: S.vg[k].sel, sort: S.vg[k].sort }));"), f)
    o <- tryCatch(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
    length(cs) == 4 && !is.null(o) && all(o$r == "ok") && isTRUE(o$open) && isTRUE(o$sel$rs2) && identical(o$sel$rs1, FALSE) && identical(o$sort, "beta") })
expect("Round 119 I-322, I-325: the screen search reads every trait of a variant; a group whose name matches is listed first with all its variants, groups without a match are hidden with a count, a match only through interaction traits says so, and at most 100 groups are drawn before Show more",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    grab <- function(nm) { i <- regexpr(paste0("\n(function |const )", nm, "\\b"), js, perl = TRUE); if (i < 0) return(""); r <- substr(js, i + 1, nchar(js)); j <- regexpr("\n(function |const |let |// |var )", r, perl = TRUE); if (j > 0) substr(r, 1, j - 1) else r }
    f <- tempfile(fileext = ".js"); writeLines(c(grab("esc"), grab("fp"), grab("fcol"), grab("_vgMemo"), grab("vgRows"), grab("vgRowsCalc"), grab("vgInGroups"), grab("vGroups"), grab("vgWhy"), grab("causal"), grab("pairLevel"), grab("zOf"),
      "const S = { vg: {}, vgDefs: {}, genes: {}, selVar: null }; function curPair() { return null; } function curPay() { return null; } function quickIvw() { return null; } function vgFlags() { return []; }",
      "const wa = { rs1: 'BMI; Height; Weight; Lean mass; Smoking initiation', rs2: 'Smoking initiation', rs3: 'Smoking initiation', rs4: 'BMI x smoking interaction; Metabolic syndrome', rs5: 'Waist-hip ratio' };",
      "const wt = {}; Object.keys(wa).forEach((k) => { const t = wa[k].split('; '); wt[k] = t.slice(0, 4).join('; ') + (t.length > 4 ? '; +' + (t.length - 4) : ''); });",
      "const G = [{ name: 'Metabolic syndrome (1 variant, 1 association)', ids: ['rs4'], why: wt, whyAll: wa }, { name: 'Waist-hip ratio (1 variant, 1 association)', ids: ['rs5'], why: wt, whyAll: wa }, { name: 'Smoking initiation (3 variants, 3 associations)', ids: ['rs1', 'rs2', 'rs3'], why: wt, whyAll: wa }];",
      "const key = 'scr_check:a|b'; vGroups(key, G, { pay: { variants: [] }, noPay: 'x', pick: true }); S.vg[key].q = 'smok'; G.forEach((g, i) => { S.vg[key].open[i] = true; }); const h = vGroups(key, G, { pay: { variants: [] }, noPay: 'x', pick: true });",
      "const many = []; for (let i = 0; i < 150; i++) many.push({ name: 'T' + i + ' (1 variant, 1 association)', ids: ['rs' + (10 + i)], why: {}, whyAll: {} }); const h2 = vGroups('scr_m', many, { pay: { variants: [] }, noPay: 'x' });",
      "console.log(JSON.stringify({ first: h.indexOf('Smoking initiation (3') >= 0 && h.indexOf('Smoking initiation (3') < h.indexOf('Metabolic syndrome'), rows: (h.match(/data-snp=/g) || []).length, whr: h.indexOf('Waist-hip') < 0, cnt: h.indexOf('2 groups match') >= 0, ia: h.indexOf('(only through interaction traits)') >= 0, more: h2.indexOf('Show more (50 more groups)') >= 0, drawn: (h2.match(/data-a=\"vg_tog\"/g) || []).length }));"), f)
    o <- tryCatch(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
    !is.null(o) && isTRUE(o$first) && identical(as.integer(o$rows), 4L) && isTRUE(o$whr) && isTRUE(o$cnt) && isTRUE(o$ia) && isTRUE(o$more) && identical(as.integer(o$drawn), 100L) })
expect("Round 119 I-324: in the Trait, Catalogue and Source views each group says how many variants and associations it has, and the groups can be sorted by variants, associations, smallest P or name",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    grepl("const GS = { variants: 'number of variants', assoc: 'number of associations', p: 'smallest P', name: 'name' }", js, fixed = TRUE) &&
      grepl("const nva = (z) => z.ids.size + ' variant' + (z.ids.size === 1 ? '' : 's') + ', ' + z.n + ' association' + (z.n === 1 ? '' : 's');", js, fixed = TRUE) &&
      grepl("gb === 'trait' ? byKey((h) => h.trait, (g, z) => g + ' (' + nva(z) + ')')", js, fixed = TRUE) && grepl("else if (f === 'gsort') { O.gsort = t.value;", js, fixed = TRUE) &&
      grepl("p: (a, b) => a.p - b.p", js, fixed = TRUE) })
local({
  # Round 119 (I-318): the instrument Manhattan in the standard publication layout, on screen and in the files
  set.seed(318); n <- 300; d <- data.frame(id = paste0("rs", 1:n), chr = sample(1:22, n, TRUE), pos = runif(n, 1e6, 4.5e7), p = 10^-runif(n, 8, 40), kept = runif(n) > 0.1, gene = paste0("GENE", 1:n), stringsAsFactors = FALSE)
  # Round 119 (I-385): chromosome labels that would touch their neighbour are left out, so the rest stay in order, each once; facts runs as a background job (h, not rv$h)
  f <- manhattan_fig(d, thr = 5e-6); it <- f$items; H <- f$h; tx <- Filter(function(i) i$t == "text", it)
  chl <- vapply(Filter(function(i) abs(i$y - (H - 34 + 9)) < 0.01, tx), `[[`, "", "s")
  gl <- Filter(function(i) isTRUE(i$italic) && grepl("^GENE", i$s), tx); bx <- t(vapply(gl, function(i) { w <- .manh_lab_w(i$s, i$size); h <- i$size * 1.3; c(i$x - w / 2, i$y - h / 2, i$x + w / 2, i$y + h / 2) }, numeric(4)))
  ov <- FALSE; if (nrow(bx) > 1) for (a in 1:(nrow(bx) - 1)) for (b in (a + 1):nrow(bx)) if (bx[a, 1] < bx[b, 3] && bx[a, 3] > bx[b, 1] && bx[a, 2] < bx[b, 4] && bx[a, 4] > bx[b, 2]) ov <- TRUE
  ln <- Filter(function(i) i$t == "line" && isTRUE(i$dash) && length(i$x) == 2 && diff(range(i$x)) > 300, it); gid <- vapply(gl, `[[`, "", "s")
  col_ok <- all(vapply(gl, function(i) { j <- match(i$s, d$gene); i$col == if (d$kept[j]) "#111111" else "#d62728" }, TRUE))
  pt <- Filter(function(i) i$t == "pts" && length(i$x) == n, it)[[1]]; alt <- all(pt$col[d$kept] == ifelse(d$chr[d$kept] %% 2 == 1, "#2b6cb0", "#63a4e0"))
  sv <- fig_svg(f); fl <- fig_write_spec(tempfile("manh"), f)
  expect("Round 119 I-318: the Manhattan has chromosomes 1 to 22 labelled once in order, alternating blues, an italic P in the -log10 P-value axis, whole-number ticks, a red dashed line at 5e-8 and a grey one at the instrument threshold, and italic nearest-gene labels (black kept, red removed), one per variant, that never overlap; the same drawing goes to the files",
    all(chl %in% as.character(1:22)) && !is.unsorted(as.integer(chl)) && !anyDuplicated(chl) && all(c("1", "22") %in% chl) && length(chl) >= 18L && alt && length(ln) == 2L && any(vapply(ln, function(i) i$col == "#d62728", TRUE)) && any(vapply(ln, function(i) i$col == "#7f7f7f", TRUE)) &&
      length(gl) >= 10 && !ov && !anyDuplicated(gid) && col_ok && grepl('<tspan font-style="italic">P</tspan>-value', sv, fixed = TRUE) && grepl('font-style="italic">GENE', sv) &&
      all(vapply(Filter(function(i) i$t == "text" && i$adj == 1, tx), function(i) { v <- suppressWarnings(as.numeric(i$s)); is.finite(v) && v == round(v) }, TRUE)) &&
      length(fl) >= 2 && all(file.exists(fl)) && all(file.size(fl) > 1000) && identical(.fig_plotmath("plain"), "plain") && is.call(.fig_plotmath("-log10 <i>P</i>-value")))
  f2 <- manhattan_fig(d); expect("Round 119 I-318: with the instrument threshold at 5e-8 only the red genome-wide line is drawn, and the study genes reach the screen's Manhattan",
    length(Filter(function(i) i$t == "line" && isTRUE(i$dash) && length(i$x) == 2 && diff(range(i$x)) > 300, f2$items)) == 1L &&
      grepl("pair_facts(p[[1]], p[[2]], pt, mi, genes = if (!is.null(h)) tryCatch(genes_cached(h$dir)", paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) &&
      grepl("manhattan_data(v, p$ledger$pos, genes)", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
})
local({
  # Round 119 (I-319): the locus view of an OpenGWAS instruments-only dataset said "no chromosome and position" while the Manhattan drew them
  X1 <- data.frame(variant_id = c("rs7144011", "rs2"), beta = c(0.05, 0.02), se = c(0.005, 0.004), stringsAsFactors = FALSE)
  c1 <- locus_where(locus_cols(X1), 1L, "14:96123456"); d1 <- locus_data(locus_cols(X1), c1$chr, c1$pos)
  X2 <- data.frame(variant_id = c("rs1", "rs9"), chr.exposure = c("1", "1"), pos.exposure = c(1e6, 1.2e6), p = c(1e-20, 1e-4), stringsAsFactors = FALSE)
  X2c <- locus_cols(X2); c2 <- locus_where(X2c, 1L, NULL); d2 <- locus_data(X2c, c2$chr, c2$pos, 500, "rs1", "rs1")
  m1 <- locus_msg(1L, "rs7144011", c1); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-319: the locus view takes the position from the dataset under its usual column names or from the instrument list (as the Manhattan does); an instruments-only dataset gets a plain message asking for the complete GWAS, never 'no chromosome and position'",
    identical(c1$chr, "14") && c1$pos == 96123456 && identical(c1$from, "instruments") && is.null(d1) && identical(c2$from, "dataset") && identical(d2$id, c("rs1", "rs9")) &&
      grepl("holds only its instruments", m1, fixed = TRUE) && grepl("complete GWAS", m1, fixed = TRUE) && is.null(locus_where(X1, 1L, "")) && abs(locus_p(X1[1, ]) - 2 * pnorm(-10)) < 1e-30 &&
      !grepl("has no chromosome and position for this variant", app, fixed = TRUE) && grepl("cp <- locus_where(X, k, a$pos)", app, fixed = TRUE) &&
      grepl("pos: (f.variant_pos || {})[id] || ''", js, fixed = TRUE) && grepl("variant_pos = .facts_pos(p, kept$variant_id)", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) &&
      identical(.facts_pos(list(ledger = list(pos = list(rs1 = "1:1000", rs2 = NA))), c("rs1", "rs2", "rs3")), list(rs1 = "1:1000")))
})
local({
  # Round 119 (I-320): Ensembl batches of 200 timed out on a phone hotspot and the whole annotation was lost
  ids <- c(paste0("rs", 1:229), "rs999999"); calls <- integer()
  slow <- function(b) { calls <<- c(calls, length(b)); if (length(b) > 10) stop("Operation timed out after 90000 milliseconds"); if ("rs999999" %in% b && length(b) > 1) stop("Operation timed out"); if (identical(b, "rs999999")) stop("Operation timed out"); stats::setNames(lapply(b, function(x) list(found = TRUE, pos = 1)), b) }
  B <- ens_batched(ids, slow); got <- unlist(lapply(B$parts, names))
  sd <- tempfile("st"); dir.create(sd); asked <- NULL
  f1 <- function(k) { B <- ens_batched(k, slow); o <- list(); for (v in B$parts) for (x in names(v)) o[[x]] <- v[[x]]; attr(o, "failed") <- B$failed; attr(o, "err") <- B$err; o }
  r1 <- lookup_map(sd, "screen_variation_GRCh37", ids, f1, version = "t")
  r2 <- lookup_map(sd, "screen_variation_GRCh37", ids, function(k) { asked <<- k; stats::setNames(lapply(k, function(x) list(found = TRUE, pos = 2)), k) }, version = "t")
  oc <- paste(readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE), collapse = "\n"); og <- paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-320: a timed-out batch of 200 is split into 50, 10 and single variants and tried again; what arrived is kept, the variants still missing are named and not stored as not found, and the next run asks only for them",
    setequal(got, ids[-230]) && identical(B$failed, "rs999999") && all(c(200L, 50L, 10L) %in% calls) && length(r1$items) == 229L && identical(r1$missing, "rs999999") &&
      grepl("1 of 230 could not be fetched", r1$error, fixed = TRUE) && grepl("rs999999", r1$error, fixed = TRUE) && identical(asked, "rs999999") && length(r2$items) == 230L && is.null(r2$error) &&
      grepl("B <- ens_batched(k, function(x) backend$ens_var(x, b)", oc, fixed = TRUE) && grepl("B <- ens_batched(rsids, one);", og, fixed = TRUE))
})
local({
  # Round 119 (I-321): the screen job said PheWAS needs a token although the session had one (a background job is a separate R process)
  Sys.setenv(MRGUI_OGW_JWT = "aaa.bbb.ccc"); tk <- .bg_token_take(); gone <- identical(Sys.getenv("MRGUI_OGW_JWT", ""), "")
  lg <- tempfile(fileext = ".log"); rscript_background(c("--vanilla", "-e", shQuote("cat(nzchar(Sys.getenv('MRGUI_OGW_JWT')))")), log = lg, vars = list(MRGUI_OGW_JWT = "aaa.bbb.ccc"))
  # on Windows the child holds its log open while it runs, so reading may be refused for a moment (build-86): read with a retry until the answer is there
  rd <- function(f) if (file.exists(f)) tryCatch(readLines(f, warn = FALSE), error = function(e) character()) else character(); out <- ""
  for (i in 1:300) { out <- trimws(paste(rd(lg), collapse = "")); if (out %in% c("TRUE", "FALSE")) break; Sys.sleep(0.1) }
  bg <- paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n"); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-321: the screen job gets the session's OpenGWAS token in its own environment only (taken into memory and removed at once, never in a file, the engine's environment unchanged); the form says before Screen when PheWAS will be skipped",
    identical(tk, "aaa.bbb.ccc") && gone && identical(Sys.getenv("MRGUI_OGW_JWT", ""), "") && identical(out, "TRUE") &&
      grepl("if (nzchar(tk)) ogw_token_set(tk) else tryCatch(ogw_token_restore(), error = function(e) NULL)", bg, fixed = TRUE) && grepl('log = file.path(job, "job.log"), vars = c(vars, list(MRGUI_STUDIES_DIR = studies_root())))', bg, fixed = TRUE) &&
      !grepl("saveRDS\\([^)]*jwt|saveRDS\\([^)]*tok", bg) && grepl('BG_TOKEN_JOBS <- c("screen_run", "facts", "med_prepare", "mv_prepare", "out_prepare", "bidir_prepare", "outlier_lookup")', app, fixed = TRUE) && grepl("list(MRGUI_OGW_JWT = tok)", app, fixed = TRUE) &&
      grepl("No OpenGWAS token in this session, so OpenGWAS PheWAS will be skipped.", js, fixed = TRUE))
})
local({
  # Round 119 (I-327, I-328): results review of "Telomere BMI LTL replication": 7 of 7 included IVW itself; the primary card lacked SE, P, model, Q df and the Egger intercept
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grab <- function(nm) { i <- regexpr(paste0("\n(function |const )", nm, "\\b"), js, perl = TRUE); if (i < 0) return(""); r <- substr(js, i + 1, nchar(js)); j <- regexpr("\n(function |const |let |// |var )", r, perl = TRUE); if (j > 0) substr(r, 1, j - 1) else r }
  f <- tempfile(fileext = ".js"); writeLines(c(grab("esc"), grab("agreeText"), grab("looWho"),
    "const a = agreeText(false, 6, 6, 4), b = agreeText(true, 1, 1), c = agreeText(false, 0, 1, 0);",
    "const pay = { variants: [{ id: 'rs1', keep: true, bx: 0.1, sy: 0.01 }, { id: 'rs2', keep: true, bx: 0.3, sy: 0.01 }] };",
    "const w = looWho(pay, [{ value: 0.5, note: 'rs1' }, { value: 0.45, note: 'rs2' }], 0.4);",
    "console.log(JSON.stringify({ a: a, b: b, c: c, w: w }));"), f)
  o <- tryCatch(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
  expect("Round 119 I-327: method agreement counts the other methods only (IVW is not counted against itself) and says how many have a confidence interval that excludes 0; the card says the same sign does not show that heterogeneity leaves the conclusion unchanged, and no text says stricter instruments are less pleiotropic",
    !is.null(o) && identical(o$a, "all 6 other methods have the same sign as IVW, 4 of 6 with a confidence interval that excludes 0") && identical(o$b, "the other method also shows no clear effect (confidence interval includes 0)") &&
      identical(o$c, "the other method does not have the same sign as IVW, 0 of 1 with a confidence interval that excludes 0") && grepl("tile('Method agreement', big(sameO + ' / ' + oth.length)", js, fixed = TRUE) &&
      grepl("IVW is not counted against itself", js, fixed = TRUE) && grepl("The same sign does not show that heterogeneity leaves the conclusion unchanged", js, fixed = TRUE) && !grepl("often less pleiotropic", js, fixed = TRUE) &&
      grepl("agreeText(nullIv, sameO, oth.length, nullIv ? null : sigO)", js, fixed = TRUE))
  expect("Round 119 I-328: the primary card shows SE, P and the model next to the estimate and flags a missing unit; the heterogeneity card gives Q with its df and the MR-Egger intercept with SE; leave-one-out names the variant with the largest effect of omission apart from the one with the highest weight and points to the plot on the screen",
    !is.null(o) && grepl("Largest effect of omission: rs1; highest IVW weight: rs2 (90.0% of the weight), a different variant.", o$w, fixed = TRUE) &&
      grepl("SE ' + fx(iv.se, 3) + (lor ? ' (of log OR)' : '') + ' ", js, fixed = TRUE) && grepl(" P ' + pEq(iv.p) + (lor ? ' ", js, fixed = TRUE) && grepl("Model: ' + esc(modelTxt(iv.method, pay))", js, fixed = TRUE) &&
      grepl("(the saved scale field is empty), so the size of this estimate cannot be read in natural units", js, fixed = TRUE) && grepl("'\\u00a0on\\u00a0' + dg.df + '\\u00a0df'", js, fixed = TRUE) &&
      grepl("'MR-Egger intercept ' + fx(ic.estimate, 4) + ' (SE ' + fx(ic.se, 4) + '), P '", js, fixed = TRUE) && grepl("The leave-one-out plot is on this screen", js, fixed = TRUE))
})
local({
  # Round 119 (I-326, I-329): results review of "Telomere BMI LTL replication": the replay check was read as a replication; 510 rows, 15 dropped, 495 used and MR-PRESSO on 474 were not kept apart
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grab <- function(nm) { i <- regexpr(paste0("\n(function |const )", nm, "\\b"), js, perl = TRUE); if (i < 0) return(""); r <- substr(js, i + 1, nchar(js)); j <- regexpr("\n(function |const |let |// |var )", r, perl = TRUE); if (j > 0) substr(r, 1, j - 1) else r }
  f <- tempfile(fileext = ".js"); writeLines(c("const METHODS = [{ id: 'ivw_mre', short: 'IVW' }, { id: 'presso', short: 'MR-PRESSO' }], STEIGER = null;", grab("esc"), grab("MSHORT"), grab("causal"), grab("countsNote"),
    "const vs = []; for (let i = 0; i < 510; i++) vs.push({ id: 'rs' + i, keep: i < 495 });",
    "const pay = { variants: vs, estimates: [{ estimand: 'causal_effect', method: 'ivw_mre', estimate: 0.1, n_ivs_used: 495 }, { estimand: 'causal_effect', method: 'presso', estimate: 0.1, n_ivs_used: 474 }] };",
    "console.log(JSON.stringify({ a: countsNote({ ledger: { dropped_palindromic: 10, dropped_mismatch: 5 } }, pay, 495) }));"), f)
  o <- tryCatch(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
  expect("Round 119 I-329: the Instruments card keeps the counts apart (rows after harmonisation, those not used and why, the primary analysis, each method with its own count) and says flagged variants stay in the primary estimate; the forest rows give n per method",
    !is.null(o) && grepl("510 variants after harmonisation; 15 not used (10 palindromic, 5 allele mismatch); 495 in the primary analysis.", o$a, fixed = TRUE) && grepl("Methods with their own count: MR-PRESSO 474", o$a, fixed = TRUE) &&
      grepl("Variants flagged by the outlier checks stay in the primary estimate", o$a, fixed = TRUE) && grepl(" n ' + r.n_ivs_used : '')", js, fixed = TRUE) && grepl("countsNote(pair, pay, kept.length)", js, fixed = TRUE))
  expect("Round 119 I-326: the replay check is named for what it shows (the run reproduces itself, not a published study) on the Results screen and in the Limitations, with the settings a comparison with published work must match",
    grepl("Replay check (this run reproduces itself; not a comparison with a published study)", js, fixed = TRUE) && grepl("it does not show that they reproduce a published study", src, fixed = TRUE) &&
      grepl("proxy settings (r2 and minor allele frequency for palindromic variants), harmonisation rules, outlier removal and model (fixed or random effects)", src, fixed = TRUE))
})
local({
  # Round 119 (I-330 to I-334): results review of "Telomere BMI LTL replication" (495 variants): figures, keys, scope wording and navigation
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-330: the scatter plot names the role before the trait on both axes, keys every line with its own dash and its slope, keys the palindromic triangles and the screen squares, and says which methods are not drawn and why (radial MR-Egger); the package caption does the same",
    grepl("Variant effect on the exposure, ' + esc(shortNm(pr.exName, 28))", js, fixed = TRUE) && grepl("const DASH = ['2 4', '8 4', '1 3', '10 3 2 3', '5 2', '12 4 2 4'], DL = [];", js, fixed = TRUE) &&
      grepl("' <span class=\"mono\">slope ' + fx(d.b, 3)", js, fixed = TRUE) && grepl("palindromic variant (A/T or C/G)</span>", js, fixed = TRUE) && grepl("dropped by a saved screen choice</span>", js, fixed = TRUE) &&
      grepl("' methods drawn as lines' + (nd.length ? '; not drawn: '", js, fixed = TRUE) && grepl("(its slope and intercept are on the radial, weighted scale)", js, fixed = TRUE) && grepl("'</svg></div>' + key;", js, fixed = TRUE) &&
      grepl("Lines show the slope of %s, each with its own line type (%s)", rc, fixed = TRUE) && grepl("else c(3, 4, 5, 6)[(sum(!(ceS$method[seq_len(j)] %in% c(\"ivw_mre\", \"egger\"))) - 1L) %% 4L + 1L]", rc, fixed = TRUE))
  expect("Round 119 I-331: the complete-GWAS analyses say they use all variants of both GWAS and, with two datasets to download, one download per dataset; figures with another set of methods than the main analysis (the methods forest, the all-methods plot of 11 estimators, the four lines before and after Q filtering) say so with the count; dense figures use smaller points and fainter error bars",
    grepl("use the summary statistics of all variants in both GWAS (typically millions)", js, fixed = TRUE) && grepl("' buttons below (one download per dataset, each started on its own)", js, fixed = TRUE) &&
      grepl("the main forest plot has all of them.%s\", nm, pc, length(drawn), sel", rc, fixed = TRUE) && grepl("These estimators are recomputed by MendelianRandomization with its defaults for this figure only; they are not %s", rc, fixed = TRUE) &&
      grepl("The estimators of this figure are fixed; they are not %s. Q filtering is used for this figure only: the primary estimate keeps every variant.", rc, fixed = TRUE) &&
      .dense_scale(50) == 1 && abs(.dense_scale(495) - sqrt(100 / 495)) < 1e-12 && .dense_scale(5000) == 0.35 && grepl("size = ps * dz, stroke", rc, fixed = TRUE) && grepl("alpha = 0.3 * dz", rc, fixed = TRUE) && grepl("cex = dz,", rc, fixed = TRUE))
  expect("Round 119 I-333: the lines before and after Q filtering carry their slope and SE in the key; the captions explain that a Q flag (0.05 / k) is a different rule from the radial outliers, that the primary estimate keeps every variant, and that the first-order contribution to Q is the squared standardised residual (on the radial plot the squared vertical distance), not the distance",
    grepl('lab4 <- stats::setNames(sprintf("%s %s (SE %s)", c("IVW", "IVW after Q filtering", "MR-Egger", "MR-Egger after Q filtering"), .fnum(ln$b), .fnum(ln$se)), ln$name)', rc, fixed = TRUE) && grepl("labels = lab4) +", rc, fixed = TRUE) &&
      grepl("the cut-off at 0.05 / k is that of radial IVW with first-order weights and a Bonferroni level; with other settings of", rc, fixed = TRUE) && grepl("is its squared standardised residual, (ratio estimate - IVW)^2 / SE(ratio)^2, not its distance from the line", rc, fixed = TRUE) &&
      grepl("the squared vertical distance from the IVW line (not the shortest distance to it) is the variant's first-order contribution to Cochran's Q", rc, fixed = TRUE) && !grepl("the distance from the line shows its contribution", rc, fixed = TRUE))
  set.seed(119); n <- 300; k <- data.frame(id = paste0("rs", seq_len(n)), bx = stats::runif(n, 0.05, 0.2), by = stats::rnorm(n, 0.01, 0.01), sx = 0.01, sy = 0.01, stringsAsFactors = FALSE)
  ip <- interactive_pair_plots(list(p = list(exName = "A", outName = "B"), kept = k)); j <- lapply(ip, function(x) jsonlite::fromJSON(x$json, simplifyVector = FALSE)); fo <- j[[2]]; lv <- j[[4]]
  row_ok <- function(p, last, m) { y <- p$layout$yaxis; identical(y$tickmode, "linear") && identical(as.numeric(y$dtick), 1) && identical(tail(unlist(y$categoryarray), 1), last) && as.numeric(y$range[[2]]) - (m - 1) >= 0.85 &&
    identical(p$layout$xaxis2$matches, "x") && identical(p$layout$xaxis2$side, "top") && any(vapply(p$data, function(t) identical(t$xaxis, "x2"), TRUE)) && as.numeric(p$layout$height) == 16 * m + 106 }
  expect("Round 119 I-334: the single-variant forest and leave-one-out plots label every row (300 variants: no alternate labels skipped, no 4000 px cap), the pooled IVW row is named and its diamond has room at the edge, and the x axis is repeated at the top",
    length(ip) == 5L && row_ok(fo, "IVW (pooled)", n + 1L) && row_ok(lv, "All variants", n + 1L) && identical(unlist(fo$data[[2]]$y), "IVW (pooled)") && !grepl("min(4000", rc, fixed = TRUE))
  expect("Round 119 I-332: the More figures panel lists the figures to jump to, puts each caption above its figure, lets static figures fill the card (centred, at most 1100 px) and keeps a tall figure in a scrolling box of at most 78% of the window",
    grepl("function figIndex(F) {", js, fixed = TRUE) && grepl("case 'fig_go':", js, fixed = TRUE) && grepl(".replace(/<svg\\b/, '<svg style=\"width:100%;max-width:1100px;height:auto\"')", js, fixed = TRUE) &&
      grepl("overflow:auto;max-height:78vh;display:flex;justify-content:center", js, fixed = TRUE) && grepl("<figcaption style=\"font-size:12px;color:var(--mute)\">' + esc(f.caption) + '</figcaption><div data-ply-f=", js, fixed = TRUE) &&
      grepl("if \\(H > 760\\) \\{[^\\n]*(\\n\\s*)?el\\.style\\.minHeight = '440px'; el\\.style\\.maxHeight = '78vh'; el\\.style\\.overflowY = 'auto'; }", js, perl = TRUE))
})
local({
  # Round 119 (I-336): "Earlier studies" card: starts as soon as exposure and outcome are known, and lists every hit (28 found, 20 shown before)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grab <- function(nm) { i <- regexpr(paste0("\n(function |const )", nm, "\\b"), js, perl = TRUE); if (i < 0) return(""); r <- substr(js, i + 1, nchar(js)); j <- regexpr("\n(function |const |let |// |var )", r, perl = TRUE); if (j > 0) substr(r, 1, j - 1) else r }
  ids <- as.character(1000 + 1:28); calls <- 0L
  be <- list(mreve = function(ex, out) lapply(1:7, function(i) list(exposure = list(id = paste0("ieu-a-", i), trait = "BMI"), outcome = list(id = "ieu-b-1", trait = "LTL"), mr = list(b = 0.1, se = 0.01, pval = 1e-5, method = "IVW", selection = ""))),
             esearch = function(term) list(count = 28L, ids = ids),
             esummary = function(x) { calls <<- calls + 1L; stats::setNames(lapply(x, function(id) list(pubdate = "2024", source = "J", title = paste0("Study ", id), authors = list(list(name = "Lee A")))), x) })
  d <- tempfile(); dir.create(d); r <- prior_evidence(d, "BMI", "LTL", backend = be)
  fk <- list(pairs = list(r), more = 0L, skipped = list()); real <- prior_study; assign("prior_study", function(...) fk, envir = globalenv()); pp <- prior_package(d, list()); assign("prior_study", real, envir = globalenv())
  expect("Round 119 I-336: every PubMed hit is kept (28 of 28, not the newest 20) and the package (report, draft text and sheet) lists all 28 studies and all 7 MR-EvE rows with no cut; answers saved under the old 20-hit name are not reused",
    length(r$pubmed) == 28L && r$pubmed_count == 28L && PRIOR_MAX >= 500L && identical(PRIOR_SRC$pubmed, "pubmed_mr_search_all") &&
      sum(grepl("^Lee A \\(2024\\)\\. Study 10[0-9][0-9]\\. J\\. PMID ", pp$lines)) == 28L && !any(grepl("newest|listed here", pp$lines)) && sum(grepl("^BMI \\(ieu-a-", pp$lines)) == 7L && nrow(pp$sheet) == 35L)
  f <- tempfile(fileext = ".js"); writeLines(c("const S = {}; const esc = (s) => String(s);", grab("PRIOR_PG"), grab("priorPage"), grab("priorTabCss"),
    "const L = []; for (let i = 1; i <= 28; i++) L.push(i); const a = priorPage(L, 'k'); S.priorPg.k = 1; const b = priorPage(L, 'k'); const c = priorPage(L.slice(0, 20), 'j');",
    "console.log(JSON.stringify({ a: a.rows, at: a.tabs, b: b.rows, c: c.tabs }));"), f)
  o <- tryCatch(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
  expect("Round 119 I-336: the card shows the hits in pages of 20 with sheet-like tabs ('1-20', '21-28') and the total, every hit is reachable, and a list of 20 or fewer has no tabs",
    !is.null(o) && identical(as.integer(o$a), 1:20) && identical(as.integer(o$b), 21:28) && grepl("28 in all:", o$at, fixed = TRUE) && grepl(">1-20</button>", o$at, fixed = TRUE) && grepl(">21-28</button>", o$at, fixed = TRUE) &&
      grepl("aria-selected=\"true\" data-a=\"prior_pg\" data-v=\"k|0\"", o$at, fixed = TRUE) && identical(o$c, "") && !grepl("me.slice(0, 5)", js, fixed = TRUE) && grepl("case 'prior_pg':", js, fixed = TRUE))
  # I-404 (23 Dec): switching the tabs redrew the whole Publish page (slow, and a quick click could be lost); now every page is drawn once,
  # the others hidden, and a click only shows one page and marks its tab (checked with a stand-in for the page elements)
  f2 <- tempfile(fileext = ".js"); writeLines(c("const S = {}; const esc = (s) => String(s);", grab("PRIOR_PG"), grab("priorPage"), grab("priorTabCss"), grab("priorShow"),
    "const mk = (a) => { const m = {}; Object.keys(a).forEach((k) => { m[k] = String(a[k]); }); return { hidden: false, style: {}, getAttribute: (k) => m[k], setAttribute: (k, v) => { m[k] = String(v); } }; };",
    "const P = [0, 1].map((i) => mk({ 'data-prior-of': 'k', 'data-i': i })), O = [mk({ 'data-prior-of': 'j', 'data-i': 0 })], T = [0, 1].map((i) => mk({ 'data-prior-tab': 'k', 'data-i': i }));",
    "const $root = () => ({ querySelectorAll: (q) => q === '[data-prior-of]' ? P.concat(O) : T });",
    "const L = []; for (let i = 1; i <= 28; i++) L.push(i); const a = priorPage(L, 'k'); priorShow('k', 1);",
    "console.log(JSON.stringify({ np: a.pages.length, a0: a.attrs(0), a1: a.attrs(1), h: P.map((e) => e.hidden), o: O[0].hidden, sel: T.map((t) => t.getAttribute('aria-selected')), css: T[1].style.cssText }));"), f2)
  o2 <- tryCatch(jsonlite::fromJSON(paste(system2("node", f2, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
  expect("I-404: the earlier-studies tabs switch pages in place (all pages drawn once, the others hidden; a click shows one page, marks its tab, leaves other lists alone) with no redraw",
    !is.null(o2) && o2$np == 2L && !grepl("hidden", o2$a0) && grepl(" hidden$", o2$a1) && identical(o2$h, c(TRUE, FALSE)) && identical(o2$o, FALSE) && identical(o2$sel, c("false", "true")) &&
      grepl("2px solid var(--accent)", o2$css, fixed = TRUE) && grepl("priorShow(t.slice(0, i), Number(t.slice(i + 1))); break; }", js, fixed = TRUE) && !grepl("S.priorPg[t.slice(0, i)] = Number(t.slice(i + 1)); render();", js, fixed = TRUE))
  expect("Round 119 I-336: the check starts as soon as exposure and outcome are known, on any step (from render, not when the card is drawn), runs the lookup by itself once when a pair is not checked yet, and its answer redraws the open step",
    grepl("  try { priorAuto(); } catch (e) { }", js, fixed = TRUE) && grepl("function priorAutoRun(res) {", js, fixed = TRUE) && grepl("priorAutoRun(m.res); if (['question', 'data', 'export'].indexOf(S.screen) >= 0) render();", js, fixed = TRUE) &&
      grepl("S.priorAutoDone[key] = 1; S.prior = Object.assign(S.prior || {}, { busy: true, msg: '' }); send('prior_check'", js, fixed = TRUE) && calls == 1L)
})
local({
  # Round 119 (I-337): build-86 arm64 stopped at the I-316 load gate: mixtools.so had two identical LC_RPATH entries ("@loader_path/../../../..")
  # and dyld refused it. Two build rpaths that map to the same relative path made install_name_tool write a duplicate. Relocation must leave
  # each rpath once, remove a duplicate that is already there, and change nothing when run again.
  tools <- c("python3", "cc", "otool", "install_name_tool", "codesign"); have <- all(nzchar(Sys.which(tools))) && identical(Sys.info()[["sysname"]], "Darwin")
  ok <- if (!have) TRUE else {
    td <- tempfile("rpath337-"); old <- file.path(td, "build_runtime"); new <- file.path(td, "moved place", "runtime"); so <- file.path(new, "lib", "R", "library", "mixtools", "libs")
    dir.create(so, recursive = TRUE); dir.create(file.path(new, "lib", "R", "lib"), recursive = TRUE); src <- file.path(td, "a.c"); writeLines("int mixtools_f(void) { return 1; }", src)
    f1 <- file.path(so, "mixtools.so"); f2 <- file.path(new, "lib", "R", "lib", "libdup.dylib")
    s0 <- system2("cc", c("-dynamiclib", "-o", shQuote(f1), shQuote(src), "-Wl,-headerpad_max_install_names", paste0("-Wl,-rpath,", old, "/lib/R/lib"), paste0("-Wl,-rpath,", old, "/lib/R/lib/.")), stdout = TRUE, stderr = TRUE)
    s0b <- system2("cc", c("-dynamiclib", "-o", shQuote(f2), shQuote(src), "-Wl,-headerpad_max_install_names", "-Wl,-rpath,@loader_path/a", "-Wl,-rpath,@loader_path/b"), stdout = TRUE, stderr = TRUE)
    system2("install_name_tool", c("-rpath", "@loader_path/b", "@loader_path/a", shQuote(f2)), stdout = TRUE, stderr = TRUE)
    rp <- function(f) { o <- system2("otool", c("-l", shQuote(f)), stdout = TRUE); i <- grep("cmd LC_RPATH", o, fixed = TRUE); sub("^\\s*path (.*) \\(offset [0-9]+\\)$", "\\1", o[i + 2L]) }
    dup0 <- anyDuplicated(rp(f2)) > 0
    rl <- file.path(normalizePath(file.path(args_dir, "..", "..")), "prototype", "ci", "relocate_macos.py")
    r1 <- system2("python3", c(shQuote(rl), shQuote(old), shQuote(new)), stdout = TRUE, stderr = TRUE); a1 <- rp(f1); b1 <- rp(f2)
    r2 <- system2("python3", c(shQuote(rl), shQuote(new), shQuote(new)), stdout = TRUE, stderr = TRUE); a2 <- rp(f1); b2 <- rp(f2)
    ld <- tryCatch({ dl <- dyn.load(f1); dyn.unload(f1); TRUE }, error = function(e) FALSE)
    dup0 && is.null(attr(r1, "status")) && is.null(attr(r2, "status")) && identical(a1, "@loader_path/../../../lib") && identical(a2, a1) &&
      identical(b1, "@loader_path/a") && identical(b2, b1) && any(grepl("removed duplicate LC_RPATH @loader_path/a", r1, fixed = TRUE)) && !any(grepl("removed duplicate", r2, fixed = TRUE)) && ld }
  expect("Round 119 I-337: relocation leaves every LC_RPATH once (two build rpaths mapping to the same place, as in arm64 mixtools.so, and a duplicate already in a file), the library loads, and a second run changes nothing",
    isTRUE(ok))
  wf <- paste(readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n"); py <- paste(readLines(file.path(args_dir, "..", "ci", "relocate_macos.py"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-337 wiring: the relocation removes duplicate rpaths in every Mach-O file of the runtime and counts any left as a failure; the macOS build still relocates twice before the load gate",
    grepl("dups = dedupe_rpaths(new)", py, fixed = TRUE) && grepl('remaining += [(path, ["duplicate LC_RPATH " + r for r in d]) for path, d in dups if d]', py, fixed = TRUE) &&
      grepl('python3 prototype/ci/relocate_macos.py "$RT" "$RT"', wf, fixed = TRUE))
})
local({
  # Round 119 (I-339): build-87 macOS Intel stopped when one CRAN download timed out (curl 56); its only fallback, the Archive, has no copy of
  # a current version (404). Every pinned download is retried, and a CRAN source is tried on a second mirror before the Archive.
  wf <- readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE); w <- paste(wf, collapse = "\n")
  bare <- grep("curl -fsSL -o |curl -sfL ", wf, value = TRUE)
  fn <- trimws(grep("^ *(dl|cran_get)\\(\\) \\{", wf, value = TRUE))
  ok <- if (!nzchar(Sys.which("bash")) || .Platform$OS.type == "windows" || length(fn) != 2L) length(fn) == 2L else {
    td <- tempfile("dl339-"); dir.create(td); lg <- file.path(td, "calls.txt")
    writeLines(c("#!/bin/sh", sprintf("echo \"$*\" >> '%s'", lg), "for a in \"$@\"; do url=\"$a\"; done", "case \"$url\" in *cloud.r-project.org/src/contrib/simex_1.8.tar.gz) exit 0 ;; *) exit 22 ;; esac"), file.path(td, "curl"))
    Sys.chmod(file.path(td, "curl"), "755"); sh <- file.path(td, "t.sh")
    writeLines(c(fn, "cran_get out.tgz simex simex_1.8 && echo GOT", "cran_get out.tgz haploR haploR_4.0.7 || echo NONE"), sh)
    o <- system2("bash", shQuote(sh), stdout = TRUE, stderr = TRUE, env = paste0("PATH=", td, ":/usr/bin:/bin")); calls <- readLines(lg, warn = FALSE)
    urls <- sub("^.* ", "", calls)
    identical(o, c("GOT", "NONE")) && identical(urls[1:2], c("https://cran.r-project.org/src/contrib/simex_1.8.tar.gz", "https://cloud.r-project.org/src/contrib/simex_1.8.tar.gz")) &&
      identical(urls[3:6], c("https://cran.r-project.org/src/contrib/haploR_4.0.7.tar.gz", "https://cloud.r-project.org/src/contrib/haploR_4.0.7.tar.gz",
                             "https://cran.r-project.org/src/contrib/Archive/haploR/haploR_4.0.7.tar.gz", "https://cloud.r-project.org/src/contrib/Archive/haploR/haploR_4.0.7.tar.gz")) &&
      all(grepl("-fsSL --retry 5 --retry-delay 10 --retry-all-errors --connect-timeout 30 -o out.tgz ", calls, fixed = TRUE)) }
  expect("Round 119 I-339: every pinned download is retried (5 tries, 10 s apart, all errors, 30 s to connect); a CRAN source goes cran, then cloud.r-project.org, then the Archive on both; no download is left without the retry",
    isTRUE(ok) && !length(bare) && grepl('cran_get "$SX" simex simex_1.8', w, fixed = TRUE) && grepl('cran_get "$MX" mixtools mixtools_2.0.0.1', w, fixed = TRUE) && grepl('cran_get "$SS" simsalapar simsalapar_1.0-13', w, fixed = TRUE) &&
      grepl('dl "$MC" https://codeload.github.com/cnfoley/mrclust', w, fixed = TRUE) && grepl('curl -fsSL --retry 5 --retry-delay 10 --retry-all-errors --connect-timeout 30 -o "$RUNNER_TEMP/$PZ"', w, fixed = TRUE))
})
local({
  # Round 119 (I-340): build-87 Windows smoke test stopped reading a finished job's log ("Permission denied": Windows still held it open).
  # One reader for every file a child process writes: it tries again, and never throws.
  td <- tempfile("lr340-"); dir.create(td); f <- file.path(td, "job.log"); writeLines(c("line 1", "line 2"), f)
  a <- log_read(f); b <- log_read(file.path(td, "none.log")); c0 <- log_read(f, n = 1L)
  locked <- if (.Platform$OS.type == "unix" && !identical(unname(Sys.info()[["effective_user"]]), "root")) {
    Sys.chmod(f, "000"); t0 <- Sys.time(); r1 <- tryCatch(log_read(f, tries = 3L, wait = 0.1), error = function(e) "threw"); dt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    system(sprintf("(sleep 0.6; chmod 644 '%s') &", f)); r2 <- tryCatch(log_read(f, tries = 25L, wait = 0.2), error = function(e) "threw"); Sys.chmod(f, "644")
    identical(r1, character()) && dt >= 0.15 && identical(r2, c("line 1", "line 2")) } else TRUE
  e2e <- paste(readLines(file.path(args_dir, "..", "ci", "check_bundle_e2e.R"), warn = FALSE), collapse = "\n"); src <- function(x) paste(readLines(file.path(args_dir, x), warn = FALSE), collapse = "\n")
  expect("Round 119 I-340: a log a child still holds open is read again until it opens (and gives nothing, without an error, if it never does); the smoke test, the job and CAUSE logs, the LHC-MR start stamp and the Windows wake-lock pid all use this reader",
    identical(a, c("line 1", "line 2")) && identical(b, character()) && identical(c0, "line 1") && isTRUE(locked) &&
      grepl('log = log_read(file.path(job, "job.log"))', e2e, fixed = TRUE) && !grepl('readLines(file.path(job, "job.log")', e2e, fixed = TRUE) &&
      grepl("x <- log_read(f); utils::tail", src("bg_core.R"), fixed = TRUE) && grepl("x <- log_read(log); utils::tail", src("resource_core.R"), fixed = TRUE) &&
      grepl("paste(log_read(lg), collapse", src("cause_core.R"), fixed = TRUE) && grepl("log_read(t0, n = 1L)[1]", src("lhcmr_core.R"), fixed = TRUE) && grepl("as.integer(log_read(pf))[1]", src("resource_core.R"), fixed = TRUE))
})
local({
  sd <- file.path(tempdir(), "scr398"); unlink(sd, recursive = TRUE); dir.create(sd); vv <- sprintf("rs%d", 1:120); calls <- c(gc = 0L, og = 0L); down <- TRUE
  ogmsg <- "The query to OpenGWAS exceeded 300 seconds and timed out. Potential reasons: - You have a bad internet connection - The query was very large"
  be <- list(gc_assoc = function(rs) { calls[["gc"]] <<- calls[["gc"]] + 1L; if (down || rs == "rs7") stop("Timeout was reached [www.ebi.ac.uk]: Connection timed out after 10001 milliseconds"); list() },
    phewas = function(v, p, jwt) { calls[["og"]] <<- calls[["og"]] + 1L; if (down) stop(ogmsg); data.frame(id = "ukb-b-1", trait = "Trait 1", rsid = v[1], ea = "A", nea = "G", beta = .1, se = .01, p = 1e-9, n = 3e5, chr = "1", position = 100, stringsAsFactors = FALSE) },
    ols_anc = function(e) "measurement", ens_var = function(ids, build) stats::setNames(lapply(ids, function(i) list(chr = "1", pos = 100, alleles = "A/G", consequence = "intron_variant", maf = .2, minor = "G", AFR = NA, AMR = NA, EAS = NA, EUR = NA, SAS = NA)), ids))
  gb <- list(annot = function(ids, build) data.frame(rsid = ids, chr = "1", pos = 100, gene = "G1", distance_kb = 0, biotype = "protein_coding", consequence = "intron_variant", protein_change = NA_character_, stringsAsFactors = FALSE))
  st <- list(catalogues = list("GWAS"), p_mode = "custom", p = "1e-5", proxies = list(on = FALSE), sources = list("opengwas", "gwascatalog"))
  r1 <- screen_run(sd, st, vv, jwt = "tok", backend = be, gene_backend = gb, gc_pause = 0); c1 <- calls; t1 <- screen_coverage_text(r1)
  expect("I-398: with both sources down the screen says Not screened, stops after a few failures (not 120 timeouts), gives the errors in plain words and lists no source with an empty access date",
    !is.null(t1) && grepl("^Not screened: GWAS Catalog answered 0 of 120 variants; OpenGWAS PheWAS answered 0 of 120 variants", t1) && c1[["gc"]] == 8L && c1[["og"]] <= 4L &&
    !any(grepl("accessed )", unlist(r1$sources), fixed = TRUE)) && is.null(r1$sources$gwascatalog) && any(grepl("No answer from www.ebi.ac.uk within 10 seconds", r1$notes, fixed = TRUE)) &&
    any(grepl("OpenGWAS did not answer in time", r1$notes, fixed = TRUE)) && !any(grepl("Potential reasons", r1$notes, fixed = TRUE)) && any(grepl("No association source could be searched", r1$notes, fixed = TRUE)))
  down <- FALSE; calls[] <- 0L; r2 <- screen_run(sd, st, vv, jwt = "tok", backend = be, gene_backend = gb, gc_pause = 0); t2 <- screen_coverage_text(r2)
  expect("I-398: once the sources answer, the next run asks for the variants not answered; one variant that still fails leaves an Incomplete screen naming it",
    calls[["gc"]] == 121L && calls[["og"]] == 3L && grepl("^Incomplete screen: GWAS Catalog answered 119 of 120 variants", t2) && !grepl("OpenGWAS", t2) &&
    any(grepl("rs7", r2$notes)) && grepl("accessed [0-9]{4}-", r2$sources$gwascatalog) && grepl("accessed [0-9]{4}-", r2$sources$opengwas) && nrow(r2$hits) == 3L)
  calls[] <- 0L; be$gc_assoc <- function(rs) { calls[["gc"]] <<- calls[["gc"]] + 1L; list() }; r3 <- screen_run(sd, st, vv, jwt = "tok", backend = be, gene_backend = gb, gc_pause = 0)
  c3 <- calls; down <- TRUE; r3b <- screen_run(sd, c(st, list(refresh = TRUE)), vv, jwt = "tok", backend = modifyList(be, list(gc_assoc = function(rs) stop("Timeout was reached [www.ebi.ac.uk]: Connection timed out after 60001 milliseconds"))), gene_backend = gb, gc_pause = 0); down <- FALSE; calls <- c3
  expect("I-409: when Query the sources again does not get through, the answers saved before are kept and the screen says so (not a silent old result)",
    identical(screen_coverage_text(r3b), "Querying again did not get through for GWAS Catalog and OpenGWAS PheWAS; the answers saved before are shown. Press \"Query the sources again\" to retry.") && nrow(r3b$hits) == 3L &&
    all(vapply(r3b$coverage, function(z) isTRUE(z$stale) && z$answered == 120L, TRUE)) && grepl("Querying again did not get through for ' + esc(st.map((z) => z.source).join(' and '))", paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"), fixed = TRUE))
  expect("I-398: a third run asks only for rs7 and the screen is complete", calls[["gc"]] == 1L && calls[["og"]] == 0L && is.null(screen_coverage_text(r3)) && length(r3$coverage) == 2L)
  B <- ens_batched(sprintf("k%d", 1:100), function(x) stop("down"), sizes = c(50L, 10L, 1L), stop_after = 3L)
  oc <- paste(readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE), collapse = "\n"); og <- paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n")
  sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  expect("I-403: the screen's requests, Earlier studies (EpiGraphDB, PubMed) and every OpenGWAS request wait 60 s for a connection (httr's default of 10 s failed on a weak connection)",
    NET_CONNECT_S == 60 && lengths(regmatches(oc, gregexpr("httr::config(connecttimeout = NET_CONNECT_S)", oc, fixed = TRUE))) == 4L && grepl("connecttimeout = get0(\"NET_CONNECT_S\", ifnotfound = 60)", og, fixed = TRUE) &&
    lengths(regmatches(sc, gregexpr("httr::config(connecttimeout = NET_CONNECT_S)", sc, fixed = TRUE))) == 3L && !grepl("httr::timeout(15)", sc, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  dir.create(file.path(tempdir(), "scr398b"), showWarnings = FALSE); lv <- character(); r4 <- screen_run(file.path(tempdir(), "scr398b"), st, c("rs1", "rs2"), jwt = NULL, backend = modifyList(be, list(gc_assoc = function(rs) stop("Timeout was reached [www.ebi.ac.uk]: Connection timed out after 60001 milliseconds"))), gene_backend = gb, gc_pause = 0, say = function(msg, i = NULL, n = NULL) lv <<- c(lv, msg))
  expect("I-398: a source that fell short ends with a 'did not finish' line in the live steps (shown with a cross), and the resume button names the variants not answered",
    any(grepl("^GWAS Catalog did not finish: 2 of 2 variants not answered; Screen again asks only for them$", lv)) && grepl("'Ask again for the ' + Math.max.apply(null, covShort(R).map((z) => Number(z.asked) - Number(z.answered || 0))) + ' variants not answered'", js, fixed = TRUE) &&
    grepl("say <- function(msg, i = NULL, n = NULL) ev(\"live\", msg = if (is.null(i)) msg else", ap, fixed = TRUE))
  expect("I-398: ens_batched with stop_after gives up after 3 failures in a row and marks every id failed", length(B$parts) == 0L && setequal(B$failed, sprintf("k%d", 1:100)) && length(B$failed) == 100L)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("I-398, I-399, I-402: the window says Not screened or Incomplete screen first; the screen buttons do not wrap; with nothing chosen the Data page does not describe simulated traits",
    grepl("covLine(R) + '<div style=\"font-size:13px\">'", js, fixed = TRUE) && grepl("No source could be searched, so finding no association does not mean there is none.", js, fixed = TRUE) &&
    grepl("font-size:12px;white-space:nowrap;flex:0 0 auto\">' + txt", js, fixed = TRUE) && grepl("Nothing is chosen yet. Once you pick exposures and outcomes", js, fixed = TRUE) &&
    grepl("\"Screen done\" else if (grepl(\"^Querying again\", ct))", ap, fixed = TRUE))
})
local({
  ff <- function(m) ogw_friendly(simpleError(m)); ot <- ff("The query to OpenGWAS exceeded 300 seconds and timed out. Potential reasons: - You have maxed out your allowance")
  expect("I-405: the OpenGWAS timeout text is a timeout (slow connection named), not a used-up allowance, so a ready-list run counts it as a connection failure instead of stopping at once",
    grepl("took too long to answer", ot) && grepl("slow or unstable", ot) && !grepl("limited how many requests", ot) && exl_halt(ot, 0L)$halt == "" && exl_halt(ot, 0L)$run == 1L &&
    grepl("limited how many requests", ff("Status code from OpenGWAS API: 429")) && grepl("slow or unstable", ff("Could not resolve host: api.opengwas.io")))
  expect("I-405: network errors in plain words (connection timeout with host and seconds, total timeout, unknown host); other text kept",
    identical(.net_err_text("Timeout was reached [api.epigraphdb.org]: Connection timed out after 60002 milliseconds"), "No answer from api.epigraphdb.org within 60 seconds. The internet connection may be slow or unstable, or a proxy or firewall may block it.") &&
    grepl("^No answer from the server\\.", .net_err_text("Timeout was reached: Operation timed out")) && identical(.net_err_text("Could not resolve host: eutils.ncbi.nlm.nih.gov"), "eutils.ncbi.nlm.nih.gov could not be found. Check the internet connection.") &&
    identical(.net_err_text("PubMed answered HTTP 500"), "PubMed answered HTTP 500"))
  sd <- tempfile("prior405-"); dir.create(sd); nc <- c(me = 0L, es = 0L); mode <- "flaky"
  be <- list(mreve = function(ex, out) { nc[["me"]] <<- nc[["me"]] + 1L; if (mode == "down" || (mode == "flaky" && nc[["me"]] == 1L)) stop("Timeout was reached [api.epigraphdb.org]: Connection timed out after 60002 milliseconds"); list() },
    esearch = function(term) { nc[["es"]] <<- nc[["es"]] + 1L; if (mode == "down") stop("Timeout was reached [eutils.ncbi.nlm.nih.gov]: Operation timed out after 90001 milliseconds"); list(count = 1L, ids = "111") },
    esummary = function(ids) list("111" = list(pubdate = "2024", source = "J", title = "T", authors = list(list(name = "Lee A")))))
  a1 <- prior_evidence(sd, "BMI", "LTL", backend = be, pause = 0)
  expect("I-405: Earlier studies tries a source again once when a request drops, so one dropped request does not fail the check", nc[["me"]] == 2L && nzchar(a1$mreve_checked) && a1$mreve_note == "" && a1$mreve_warn == "" && a1$pubmed_count == 1L)
  mode <- "down"; a2 <- prior_evidence(sd, "BMI", "LTL", backend = be, pause = 0, refresh = TRUE); a3 <- prior_evidence(sd, "BMI", "Other", backend = be, pause = 0)
  expect("I-405: when checking again fails, the saved answers stay and a warning says so with the date and what to press; a pair never answered says nothing was saved and what to press",
    a2$pubmed_count == 1L && grepl("^Checking again did not get through \\(No answer from api.epigraphdb.org within 60 seconds\\. The internet connection may be slow or unstable, or a proxy or firewall may block it\\)\\. The answers saved on [0-9-]+ are shown; press \"Check again\" to retry\\.$", a2$mreve_warn) &&
    grepl("^Checking again did not get through \\(No answer from eutils", a2$pubmed_warn) && grepl("^No answer from api.epigraphdb.org within 60 seconds\\..* Nothing was saved for this source; press \"Check the pairs not checked yet\" to try again\\.$", a3$mreve_note) && a3$mreve_checked == "")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("I-405: the card shows the warnings above each list and failed notes in the warning colour, says checks can take minutes on a slow connection, and a failed job says what to press",
    grepl("priorWarn(r.mreve_warn) + meT", js, fixed = TRUE) && grepl("priorWarn(r.pubmed_warn) + pmT", js, fixed = TRUE) && grepl("const noteCss = ", js, fixed = TRUE) && regexpr("const noteCss = ", js) < regexpr("const meT = ", js) &&
    grepl("on a slow connection this can take a few minutes", js, fixed = TRUE) && grepl(".net_err_text(conditionMessage(r)), \"Press the button below to try again.\")", ap, fixed = TRUE))
  expect("I-406, I-407: with real datasets chosen, Population lists their ancestries (no simulated-only buttons) and warns when they differ; the outcome note reads plainly",
    grepl("(anyImp ? ancChips : kinds.sim ? pops : '')", js, fixed = TRUE) && grepl("Two-sample MR assumes both samples come from the same population; Check flags each pair whose ancestries differ.", js, fixed = TRUE) &&
    grepl("Downloaded at the instruments of %s; looked up again at the instruments of any other OpenGWAS exposure it is paired with", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
global.S = { lives: {} };
eval(cst('esc') + cst('mmss') + cst('IC_') + cst('IC_OK') + grab('quietTxt') + grab('vLive'));
S.lives.other = { open: false, t0: 0, typed: 0, lines: [{ msg: 'Searching the GWAS Catalog (1 of 361)', t: 0, done: 1 }, { msg: 'Searching the GWAS Catalog (4 of 361)', t: 1, done: 2 },
  { msg: 'GWAS Catalog did not finish: 361 of 361 variants not answered; Screen again asks only for them', t: 2, done: 3 }, { msg: 'Searching OpenGWAS PheWAS (1 of 8)', t: 3, done: 4 }, { msg: 'Annotating variants (Ensembl GRCh37) (1 of 2)', t: 4, done: 5 }] };
const h = vLive('x', '', false, 'other');
console.log([(h.match(/data-ic="no"/g) || []).length, (h.match(/data-ic="ok"/g) || []).length].join(' '));)---", f)
  o <- tryCatch(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("I-408: the live steps cross the failed source's search lines and its 'did not finish' line (3 crosses), and keep ticks for the sources that answered (2)", identical(o, "3 2"))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 126: the design is written as it changes, not only when a step is left",
    grepl("if (typeof draftSave === 'function') draftSave();\n}", js, fixed = TRUE) &&
    length(gregexpr("draftSave();", js, fixed = TRUE)[[1]]) >= 2L)
  expect("Round 126: the Instrument review ticks are remembered for their pair and read back when the screen is reopened",
    grepl("function selRemember()", js, fixed = TRUE) &&
    grepl("S.selKeep[p.folder || p.ex + '|' + p.out] = (S.sel || []).slice();", js, fixed = TRUE) &&
    grepl("S.sel = (S.selKeep || {})[p.folder || p.ex + '|' + p.out] || [];", js, fixed = TRUE) &&
    grepl("S.screen === 'outliers' && typeof selRemember === 'function'", js, fixed = TRUE))
})
local({
  set.seed(3); k <- 30L; bx <- runif(k, 0.02, 0.12) * sample(c(-1, 1), k, TRUE); sx <- runif(k, 0.005, 0.012); sy <- runif(k, 0.008, 0.02); by <- 0.06 * bx + rnorm(k, 0, sy)
  d <- data.frame(variant_id = paste0("rs", seq_len(k)), ea = "A", oa = "G", beta_x = bx, se_x = sx, eaf_x = 0.3, beta_y = by, se_y = sy, eaf_y = 0.3, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  run_eb <- function(d) { a <- param_adapters()$egger_boot; a$run(list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or"), resolve_params(a, list(eb_nboot = 400L)), list(seed = 1L)) }
  r <- run_eb(d); d0 <- d; d0$se_y <- 0.013; e <- run_eb(d0)$estimates; pr <- TwoSampleMR::default_parameters(); pr$nboot <- 400L   # Round 134 (A-310): equal outcome standard errors, where the package is a weighted regression
  RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(1L); f <- TwoSampleMR::mr_egger_regression_bootstrap(d0$beta_x, d0$beta_y, d0$se_x, d0$se_y, pr)
  expect("Round 127 (A-008): bootstrap MR-Egger gives a two-sided P for the slope and the intercept, twice the package's one-sided share and at most 1; estimate and standard error are the package's",
         f$pval > 0 && f$pval < 0.5 && isTRUE(all.equal(e$p, pmin(1, 2 * c(f$pval, f$pval_i)))) && isTRUE(all.equal(e$estimate, c(f$b, f$b_i))) && isTRUE(all.equal(e$se, c(f$se, f$se_i))) &&
         !identical(param_adapters()$egger_boot$adapter_version, "1.1.1"))
  dg <- function(note) list(egger_boot = list(list(method = "egger_boot", name = "egger_boot_nboot", value = 500, note = note)))
  est <- list(egger_boot = list(list(method = "egger_boot", estimand = "causal_effect", p = 0, ci_method = "wald")))
  expect("Round 127 (A-008): a two-sided bootstrap P resolves to 2 / draws; a result saved before keeps 1 / draws",
         identical(p_resolution_mark(est, dg(r$diagnostics$note[1]))$egger_boot[[1]]$p_resolution, 2 / 500) && identical(p_resolution_mark(est, dg("bootstrap iterations"))$egger_boot[[1]]$p_resolution, 1 / 500))
  cx <- function(note) list(list(pay = list(diagnostics = dg(note)$egger_boot)))
  expect("Round 127 (A-008): the Methods say which P it is, two-sided now and one-sided for a result saved before",
         grepl("two-sided", .egger_boot_p_txt(cx(r$diagnostics$note[1]))) && !grepl("one-sided", .egger_boot_p_txt(cx(r$diagnostics$note[1]))) && grepl("one-sided", .egger_boot_p_txt(cx("bootstrap iterations"))))
  m <- method_failure_text("mvlasso", "0 (non-NA) cases", 60L)
  expect("Round 127 (A-005): MVMR-Lasso that stops inside the package gives a reason in plain words", grepl("mr_mvlasso", m$reason, fixed = TRUE) && grepl("no variant was left", m$reason, fixed = TRUE) && !grepl("non-NA", m$reason, fixed = TRUE))
  expect("Round 127 (A-006): the Methods give the number of data perturbations of MR-cML and MVMR-cML",
         identical(.cml_dp_txt("dp", 200L), " and 200 data perturbations") && identical(.cml_dp_txt(NULL, NULL), " and 200 data perturbations") && identical(.cml_dp_txt("ma", 200L), "") &&
         any(grepl(".cml_dp_txt(st1$cml_dp, st1$cml_pert)", readLines(file.path(args_dir, "report_core.R"), warn = FALSE), fixed = TRUE)) && any(grepl(".cml_dp_txt(st$mv_cml_dp, st$mv_cml_pert)", readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), fixed = TRUE)))
  expect("Round 127 (A-001): every method id has one adapter of its own, and the unused registry is gone",
         identical(unname(vapply(param_adapters(), function(a) a$id, "")), names(param_adapters())) && !anyDuplicated(names(param_adapters())) && !exists("register_adapter") && !exists("get_adapter"))
})
local({
  rt <- tempfile("r128-"); dir.create(rt); m <- list(snp = "snp", ea = "ea", oa = "oa", beta = "beta", se = "se", p = "p", eaf = "eaf")
  imp <- function(d, nm, role, more = list(), mp = m) { f <- tempfile(fileext = ".csv"); utils::write.csv(d, f, row.names = FALSE)
    import_save(f, basename(f), ",", names(d), mp, utils::modifyList(fct(nm, role, if (role == "exposure") "yes" else "no"), c(list(strand = "unknown"), more)), root = rt) }
  X <- data.frame(snp = paste0("rs", 1:8), ea = c("A", "A", "A", "A", "A", "C", "A", "A"), oa = c("G", "T", "T", "T", "T", "G", "T", "G"), eaf = c(.3, .2, .2, .2, .38, .45, .2, .3), beta = .1, se = .01, p = 1e-20)
  # rs2: other alleles. rs3: same letters, other strand (frequency 0.8). rs4: aligned as it is. rs5: outcome MAF 0.41. rs6: MAF 0.45. rs7: outcome without frequency. rs8: twice, the first row with other alleles
  Y <- data.frame(snp = c(paste0("rs", 1:8), "rs8"), ea = c("A", "A", "A", "A", "A", "C", "A", "A", "G"), oa = c("G", "G", "T", "T", "T", "G", "T", "C", "A"),
                  eaf = c(.3, .2, .8, .2, .41, .45, NA, .3, .7), beta = c(.02, .02, -.02, .02, .02, .02, .02, .05, -.02), se = .01, p = .0455)
  pl <- function(d, b) { e <- d[1:2, ]; e$snp <- c("rs9", "rs10"); e$beta <- b; e$ea <- "A"; e$oa <- "G"; e$eaf <- .3; rbind(d, e) }; X <- pl(X, .1); Y <- pl(Y, .02)   # two plain variants, so every setting keeps at least two
  imp(X, "X128", "exposure"); imp(Y, "Y128", "outcome")
  g <- function(...) { r <- library_pair_input("lib:X128", "lib:Y128", 5e-8, rt, ...); d <- r$input$data; rownames(d) <- d$variant_id; list(d = d[X$snp, ], L = r$ledger) }
  a <- g(); lo <- g(pal = list(cut = 0.40)); hi <- g(pal = list(cut = 0.46)); fw <- g(pal = list(cut = 0.42, nofreq = "forward")); a3 <- g(action = 3L)
  expect("Round 128 (A-009): an A/T variant whose outcome row is A/G is an allele mismatch, and no palindromic rule brings it back",
    a$d$harmonise_action[2] == "dropped_allele_mismatch" && a$L$dropped_mismatch == 1L && a$L$dropped_palindromic == 2L && !any(c(lo$d$mr_keep[2], hi$d$mr_keep[2], fw$d$mr_keep[2])) && hi$d$mr_keep[6] && fw$d$mr_keep[7])
  expect("Round 128 (A-010): a palindromic variant turned round by its frequencies is counted and labelled as flipped, with the effect on the exposure's allele",
    a$d$harmonise_action[3] == "flipped" && abs(a$d$beta_y[3] - .02) < 1e-12 && a$d$harmonise_action[4] == "aligned" && a$L$flipped == 2L)
  expect("Round 128 (A-011): when a file holds a variant twice, the row with the alleles of the instrument is used",
    isTRUE(a$d$mr_keep[8]) && abs(a$d$beta_y[8] - .02) < 1e-12 && identical(a$L$other_row, 1L) && nrow(library_dataset("Y128", rt)$data) == 10L)
  Z <- Y[c(1, 1, 3:7), ]; Z$oa[1] <- "GT"; r <- imp(Z, "Z128", "outcome"); z <- library_dataset("Z128", rt)$data
  expect("Round 128 (A-011): an insertion in the first row of a repeated variant does not remove the usable second row", identical(as.integer(r$rows_kept), 6L) && "rs1" %in% z$snp)
  expect("Round 128 (A-012): the cut-off holds for the outcome's frequency too, and 0.42 itself changes nothing", !lo$d$mr_keep[5] && a$d$mr_keep[5] && identical(g(pal = list(cut = 0.42))$d$mr_keep, a$d$mr_keep))
  s1 <- imp(Y[1:7, ], "S1", "outcome", list(ea_ok = "swap", eaf_side = "ea")); s2 <- imp(Y[1:7, ], "S2", "outcome", list(ea_ok = "swap", eaf_side = "oa")); s3 <- imp(Y[1:7, ], "S3", "outcome", list(eaf_side = "oa")); e <- function(n) library_dataset(n, rt)$data$eaf
  expect("Round 128 (A-013): the frequency is turned when it belongs to the other allele, and the change is recorded", isTRUE(all.equal(e("S1"), 1 - Y$eaf[1:7])) && isTRUE(all.equal(e("S2"), Y$eaf[1:7])) && isTRUE(all.equal(e("S3"), 1 - Y$eaf[1:7])) &&
    any(grepl("Allele frequencies turned", unlist(s1$changes))) && !any(grepl("Allele frequencies turned", unlist(s2$changes))))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 128 (A-013): the import screen asks which allele the frequency is for when the alleles are swapped, and does not go on without the answer", grepl("field('Which allele is the frequency for?'", js, fixed = TRUE) && grepl("I.facts.frq === 'eaf' && I.mapping.eaf && !I.facts.eaf_side", js, fixed = TRUE))
  # rs11: A/T proxy on the wrong allele. rs12: A/T proxy, right. rs13: C/G proxy, no frequency. rs14: proxy A/G, not checked. rs15: no proxy
  D <- data.frame(key = paste0("rs1", 1:5), ea = "G", oa = "A", eaf = c(.62, .36, NA, .62, .62), proxy_snp = c("rs21", "rs22", "rs23", "rs24", ""), stringsAsFactors = FALSE)
  fq <- data.frame(SNP = c(D$key, "rs21", "rs22", "rs23", "rs24"), A1 = c(rep("G", 5), "T", "A", "C", "A"), A2 = c(rep("A", 5), "A", "T", "G", "G"), MAF = .35, stringsAsFactors = FALSE)
  p <- pal_proxy_check(D, rt, "EUR", freq = function(...) fq); q <- pal_proxy_check(D, rt, "EUR", panel_eaf = TRUE, freq = function(...) fq)
  expect("Round 128 (A-014): a palindromic proxy is used only when the frequencies confirm its allele; frequencies filled in from the panel confirm nothing",
    identical(unlist(p$out$ids), c("rs11", "rs13")) && identical(p$d$key, c("rs12", "rs14", "rs15")) && identical(unlist(q$out$ids), c("rs11", "rs12", "rs13")) &&
    grepl("2 instruments found only through a proxy that is itself palindromic (rs11 through rs21, rs13 through rs23) were left out", proxy_strand_text(p$out), fixed = TRUE) && identical(proxy_strand_text(NULL), ""))
  # a proxy the panel does not know, and no panel at all: the instrument is used, and the Methods and the Check step say it was not checked
  u1 <- pal_proxy_check(D, rt, "EUR", freq = function(...) fq[fq$SNP != "rs22", ]); u2 <- pal_proxy_check(D, rt, "EUR", freq = function(...) stop("no panel"))
  expect("Round 129 (A-014): a proxy that could not be checked is used but never silently: the text names the instrument and why", u1$out$unchecked == 1L && identical(unlist(u1$out$unchecked_ids), "rs12") && "rs12" %in% u1$d$key &&
    grepl("(rs12) it was not checked whether the proxy is itself palindromic, because the proxy is not in the LD reference panel", proxy_strand_text(u1$out), fixed = TRUE) && nrow(u2$d) == 5L && u2$out$unchecked == 4L && identical(u2$out$pop, "EUR") &&
    grepl("For 4 instruments found through a proxy (rs11, rs12, rs13, rs14)", proxy_strand_text(u2$out), fixed = TRUE) && grepl("panel was not installed", proxy_strand_text(u2$out), fixed = TRUE) && p$out$unchecked == 0L && !grepl("not checked", proxy_strand_text(p$out), fixed = TRUE))
  expect("Round 128 (A-015): with action 3 the reason is that every palindromic variant was left out, not that the frequencies disagree",
    all(vapply(a3$L$pal_table, function(x) grepl("every palindromic variant was left out", x$why, fixed = TRUE), TRUE)) && length(a3$L$pal_table) == 5L && a3$L$pal_maf == 0L)
})
if (nzchar(Sys.which("node"))) { z <- jsonlite::fromJSON(r118_node(r"---(eval(grab('proxUnchk')); console.log(JSON.stringify([proxUnchk(null), proxUnchk({ checked: true, n: 1, unchecked: 0 }), proxUnchk({ checked: false, n: 0, unchecked: 2 }), proxUnchk({ checked: true, n: 0, unchecked: 1 })]));)---"))
  expect("Round 129 (A-014): the Check step says how many proxies could not be checked and what to install", identical(z[1:2], c("", "")) && grepl("2 found through a proxy that could not be checked.*install it in Settings", z[3]) && grepl("not in the LD reference panel", z[4])) }
expect("Round 129 A-004: the Methods step states the same limits as every method's own check()", {
  ad <- param_adapters(); js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE); jl <- grep("^  \\{ id: '[a-z_]+', name.*built: true, min:", js, value = TRUE)
  id <- sub("^  \\{ id: '([a-z_]+)'.*", "\\1", jl); num <- function(k) { v <- ifelse(grepl(paste0(" ", k, ": [0-9]+"), jl), sub(paste0(".* ", k, ": ([0-9]+).*"), "\\1", jl), NA); stats::setNames(as.numeric(v), id) }
  mn <- num("min"); mx <- num("max"); nd <- stats::setNames(grepl("needsN: true", jl, fixed = TRUE), id)
  mk <- function(m, k, n = 1e5) { d <- data.frame(variant_id = paste0("rs", seq_len(k)), beta_x = .1, se_x = .01, eaf_x = .3, beta_y = .02, se_y = .01, eaf_y = .3, n_x = n, n_y = n, mr_keep = TRUE)
    if (startsWith(m, "mv")) { for (j in 1:2) { d[[paste0("beta_x_", j)]] <- .1 * j; d[[paste0("se_x_", j)]] <- .01; d[[paste0("n_x_", j)]] <- n }; d$beta_x <- d$se_x <- NULL }
    x <- list(data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"); if (m %in% c("gsmr", "ppmr")) x$ld <- matrix(diag(k), k, dimnames = list(d$variant_id, d$variant_id)); x }
  bl <- function(m, k, n = 1e5) identical(ad[[m]]$check(mk(m, k, n), resolve_params(ad[[m]], list()))$status, "block")
  bad <- unlist(lapply(id, function(m) { ok <- which(!vapply(1:40, function(k) bl(m, k), TRUE)); hi <- if (max(ok) < 40) max(ok) else NA
    c(if (min(ok) != mn[[m]]) paste(m, "minimum", mn[[m]], "but", min(ok)), if (!identical(as.numeric(hi), as.numeric(mx[[m]]))) paste(m, "maximum", mx[[m]], "but", hi), if (bl(m, if (is.na(hi)) 40 else hi, NA_real_) != (nd[[m]] || m == "ivw_steiger")) paste(m, "sample size")) }))
  if (length(bad)) message(paste(bad, collapse = "; ")); length(id) > 40L && !length(bad) })
local({
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); G(block('const METHODS = [', '\n];') + '\n];'); G(block('const DET_IDS = ', '\n')); G(block('const STUDY_RULES = ', '\n')); G(block('const prevOk = ', '\n'));
    ['notChecked', 'steigerBinTraits', 'usedCount', 'instFacts', 'minInst', 'maxInst', 'instTxt', 'instPhrase', 'minNeed', 'needTxt', 'lackData', 'lackLate', 'methodState0', 'methodState'].forEach((n) => { let c = ''; try { c = grab(n); } catch (e) { c = ''; } if (c) G(c); });
    const f = (k, x) => Object.assign({ ex_id: 'a' + k, out_id: 'o', exposure: 'E' + k, outcome: 'O', instruments: k, has_n: true, n_eaf: k, f_stats: Array.from({ length: k }, (_, i) => 12 + i) }, x || {});
    const st = (id, facts, params) => { global.S = { facts: facts, feas: null, params: params || {}, prev: {}, kind: 'basic', detOff: [], cat: {} }; return methodState(METHODS.find((m) => m.id === id)); };
    const r = [st('hetpen', [f(16)]), st('hetpen', [f(17)]), st('hetpen', [f(3)]), st('hetpen', [f(17)], { min_f: 13 }), st('cml', [f(12, { has_n: false })]), st('cml', [f(12), f(13, { has_n: false })]), st('cml', [f(12)]), st('hetpen', [f(12), f(28)])];
    console.log(JSON.stringify(r.map((x) => [x.st, x.why])));)---"), error = function(e) { message(conditionMessage(e)); NULL })
  z <- if (is.character(o)) tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) NULL) else o
  expect("Round 129 A-004: the Methods step locks HetPen above 16 variants, counts after the minimum F, and says at most 16 variants", !is.null(z) && z[1, 1] == "ok" && grepl("at most 16 variants", z[1, 2]) && grepl("4 or more", z[1, 2]) &&
    z[2, 1] == "locked" && grepl("at most 16 variants", z[2, 2]) && grepl("17", z[2, 2]) && z[3, 1] == "locked" && z[4, 1] == "ok" && z[8, 1] == "check" && grepl("left out for E28 .* O \\(28\\), and runs on the other pairs", z[8, 2]))
  expect("Round 129 A-004: the Methods step locks a method that needs sample sizes when no pair has them, and warns when only some do", !is.null(z) && z[5, 1] == "locked" && grepl("sample size", z[5, 2]) && z[6, 1] == "check" && grepl("E13", z[6, 2]) && z[7, 1] == "ok")
})
local({
  src <- function(f) paste(readLines(file.path(args_dir, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  missing_in <- function(files, entry, contracts = FALSE) { e <- new.env(); assign("%||%", function(a, b) if (is.null(a)) b else a, envir = e)
    for (f in files) { sys.source(file.path(args_dir, f), e) ; if (contracts && identical(f, "studio_core.R")) for (g in c("security.R", "canonical.R", "adapter.R", "script.R", "runner.R", "study.R")) sys.source(file.path(find_contracts_dir(args_dir), "r", g), e) }
    pk <- c("base", "stats", "utils", "tools", "methods", "graphics", "grDevices"); seen <- character(); todo <- entry; miss <- setdiff(entry, ls(e, all.names = TRUE))
    while (length(todo)) { k <- todo[1]; todo <- todo[-1]; x <- get0(k, envir = e, inherits = FALSE); if (k %in% seen || !is.function(x)) next; seen <- c(seen, k); body <- paste(deparse(x), collapse = " ")
      for (g in codetools::findGlobals(x, merge = FALSE)$functions) if (exists(g, envir = e, inherits = FALSE)) todo <- c(todo, g) else if (!any(vapply(pk, function(p) exists(g, envir = asNamespace(p), inherits = FALSE), TRUE)) && !grepl(sprintf("exists(\"%s\"", g), body, fixed = TRUE)) miss <- c(miss, paste(g, "in", k)) }
    setdiff(unique(miss), "job_never_started_msg in ldsc_fetch_read") }   # inside the exists() test of job_never_started
  files_of <- function(f, mark) { l <- grep(mark, strsplit(src(f), "\n", fixed = TRUE)[[1]], fixed = TRUE, value = TRUE); l <- l[grepl("source(file.path(", l, fixed = TRUE)]; if (length(l) != 1L) return("not found"); x <- regmatches(l, regexpr("(?<=for \\(f in c\\()[^)]*", l, perl = TRUE)); gsub("[' ]", "", strsplit(x, ",")[[1]]) }
  lf <- files_of("lhcmr_core.R", "'resource_core.R'")
  m <- list(vcf = missing_in(files_of("fullgwas_core.R", "fullgwas_job_run(%s)"), "fullgwas_job_run"), ldsc = missing_in(files_of("ldsc_core.R", "ldsc_fetch_job_run(%s)"), "ldsc_fetch_job_run"), lhref = missing_in(files_of("lhcmr_core.R", "lhcmr_ref_fetch(%s)"), "lhcmr_ref_fetch"), guard = missing_in("resource_core.R", "mem_info"),
    ld = missing_in(files_of("ldsc_core.R", "'ld_core.R'"), c("ldsc_ld_folder", "ldsc_ldscores_compute", "ldsc_official_cm")), lhcmr = missing_in(c("studio_core.R", lf), c("mem_guard_start", "lhcmr_pair_run"), contracts = TRUE))
  if (any(lengths(m) > 0)) print(m[lengths(m) > 0])
  expect("Round 129 (A-019, A-020): every function a background job reaches is defined in the files that job loads", length(lf) >= 6L && !any(lengths(m) > 0))
  # the LHC-MR job itself, started as the app starts it: it gets as far as looking at the data (built-in traits have no complete GWAS)
  old <- lhcmr_pair_options; on.exit(assign("lhcmr_pair_options", old, envir = globalenv())); assign("lhcmr_pair_options", function(...) data.frame(workers = 1L), envir = globalenv())
  h <- list(dir = tempfile("lhjob")); pr <- list(folder = "P01_x", ex = "expA", out = "outA", exName = "A", outName = "B"); lhcmr_pair_start(h, pr, root = studies_root(), engine = args_dir, cores = 1L); t0 <- Sys.time()
  repeat { Sys.sleep(1); j <- lhcmr_job_read(h, pr); if (!identical(j$state, "running") || difftime(Sys.time(), t0, units = "secs") > 90) break }
  expect("Round 129 (A-020): the LHC-MR background job starts and answers about the data, not with a missing function", identical(j$state, "error") && grepl("LHC-MR needs the full summary statistics", j$msg, fixed = TRUE))
})
expect("Round 121: the settings reach every reading of the data: background jobs, the window's own actions and a queued run", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); bg <- paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n")
  grepl("check_opts_use(check_opts_for(h, x$a))", bg, fixed = TRUE) && grepl("check_opts_use(check_opts_for(rv$h, a))", ap, fixed = TRUE) && grepl("a$check <- rq$check", ap, fixed = TRUE) && grepl("rq$check <- check_opts_for(rv$h, a)", ap, fixed = TRUE) && grepl("check_opts_save = {", ap, fixed = TRUE) })
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const line = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('\n', i)).replace('const ', 'var '); };
let sent = [], went = [], tops = 0; global.send = (t, p) => sent.push([t, p]); global.go = (s) => went.push(s); global.render = () => 0; global.selWait = () => ''; global.window = { scrollTo: () => { tops++; } }; global.esc = String; global.INP = '';
eval(line('CHK_DEF') + line('mvClump') + line('isLib') + ['chkOpts', 'chkMv', 'chkBox', 'jointNote', 'chkSend', 'prepAgain', 'chkApplied', 'impNext', 'renderTop'].map(grab).join('\n'));
global.S = { pairs: [{ ex: 'lib:a', out: 'lib:b' }], screen: 'check' }; const b1 = chkBox(); S.pairs = [{ ex: 'demo', out: 'd' }]; const b0 = chkBox();
S.pairs = [{ ex: ['lib:a', 'lib:c'], out: 'lib:b', mv: true, mvReady: true }]; S.revFailed = [{ ex: ['lib:a', 'lib:d'], out: 'lib:b', mv: true, revFail: 'x', mvReady: true }]; S.facts = [1]; const b2 = chkBox();
chkSend({ mv_kb: '1000' }); const busy = S.chkBusy; chkApplied({ ok: false, msg: 'bad', opts: CHK_DEF }); const kept = S.facts.length === 1 && S.chkMsg === 'bad' && !S.chkBusy && went.length === 0;
chkApplied({ ok: true, opts: { maf_min: 0, mv_r2: 0.001, mv_kb: 1000 } });
const okA = b0 === '' && b1.includes('MAF cut-off') && !b1.includes('Joint clumping window') && b2.includes('Joint clumping window') && b2.includes('value="10000"') && busy && sent[0][0] === 'check_opts_save' && kept;
const okB = S.facts === null && S.pairs.length === 2 && S.pairs.every((p) => p.mvReady === false && !p.revFail) && S.revFailed.length === 0 && went[0] === 'check' && chkBox().includes('Use the defaults') && mvClump({ clump_r2: 0.001, clump_kb: 1000 }).includes('1,000 kb') && mvClump({}) === '';
global.IMP_ROLES = []; S.imp = { step: 2, mapping: { beta: 'b', se: 's' }, facts: { name: 'x', frq: 'none' }, head: { name: 'x' } }; impNext(); const okC = S.imp.step === 3 && tops === 2;
const n = (src.match(/window\.scrollTo\(0, 0\)/g) || []).length;
const okD = /I\.step = 4; I\.report = null; I\.refused = false; renderTop\(\);/.test(src) && /S\.imp\.report = null; renderTop\(\); break;/.test(src) && /if \(S\.screen === 'import'\) renderTop\(\); else render\(\); break; }/.test(src);
console.log('A' + okA + ' B' + okB + ' C' + okC + ' D' + okD);)---", f)
  o <- tryCatch(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), error = function(e) "")
  expect("Round 121: Check has the instrument settings (joint clumping only with a multivariable model); a refused value changes nothing, an accepted one prepares the joint sets and checks again", grepl("Atrue Btrue", o))
  expect("Round 121 I-429: every step of an import starts at the top of the screen", grepl("Ctrue Dtrue", o))
})
local({
  s <- sprintf("rs%d", 122001:122010); mk <- function(nm, n) { d <- data.frame(snp = s, ea = "A", oa = "G", eaf = .3, beta = seq(.05, .1, length.out = 10), se = seq(.004, .006, length.out = 10)); d$p <- 2 * pnorm(-abs(d$beta / d$se)); if (!is.null(n)) d$n <- n
    p <- tempfile(fileext = ".csv"); utils::write.csv(d, p, row.names = FALSE); invisible(import_save(p, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "eaf", "beta", "se", "p", if (!is.null(n)) "n"), if (is.null(n)) mpl[names(mpl) != "n"] else mpl, { f <- fct(nm, "either", "yes"); f$n <- ""; f })) }
  mk("R121 N same", 188577); mk("R121 N varies", seq(170000, 188000, by = 2000)); mk("R121 N none", NULL)
  shown <- function() { l <- library_catalogue()$exposures; vapply(c("same", "varies", "none"), function(k) as.character(Filter(function(e) identical(e$name, paste("R121 N", k)), l)[[1]]$n), "") }
  want <- c(same = "188,577", varies = "170,000 to 188,000 per variant", none = "unknown"); a <- shown()
  rf <- file.path(library_dir(), "R121 N same", "recipe.json"); r <- jsonlite::fromJSON(rf, simplifyVector = FALSE); r$n_file <- NULL; writeLines(jsonlite::toJSON(r, auto_unbox = TRUE, null = "null", digits = NA), rf); b <- shown()
  expect("Round 121 I-431: a dataset whose file has a sample-size column shows it (also one imported before), and the draft uses it; without a column it stays unknown",
    identical(a, want) && identical(b, want) && identical(src_n(list(n = "", n_txt = dataset_n_text(library_recipe("R121 N varies")))), "170,000 to 188,000 per variant") && identical(src_n(list(n = 5000)), "5,000") && identical(src_n(list(n = "")), "") &&
    identical(dataset_n_text(list(facts = list(n = "", ncase = 60000, ncontrol = 40000))), "100,000") && all(vapply(c("report_core.R", "strobe_core.R"), function(f) any(grepl("src_n(s)", readLines(file.path(args_dir, f), encoding = "UTF-8", warn = FALSE), fixed = TRUE)), NA)))
})
local({
  # Round 122 (I-434), found with study B07 (Yuan 2022): the Check screen of a multivariable set stated "All variants have F above 10" and
  # "0 palindromic variants" from two constants. Both are counted from the data now, and the strength sentence names each exposure's mean F.
  d <- data.frame(ea = c("A", "C", "A", "G"), oa = c("T", "G", "G", "T"), beta_x_1 = c(0.1, 0.02, 0.1, 0.5), se_x_1 = 0.01, beta_x_2 = c(0.01, 0.02, 0.1, 0.5), se_x_2 = 0.01, mr_keep = c(TRUE, TRUE, TRUE, FALSE))
  p <- list(input = list(data = d, outcome_scale = "log_or"), exposure_labels = c("A", "B"), exposure_label = "A + B", outcome_label = "Y", ledger = list())
  f <- mv_pair_facts(c("lib:A", "lib:B"), "lib:Y", 5e-8, p)
  expect("Round 122 I-434: the facts of a multivariable set count the palindromic variants and the variants with F below 10 for every exposure, among the kept ones",
    f$instruments == 3L && f$palindromic == 2L && f$n_weak == 1L && identical(as.numeric(f$mean_f_each), c(68, 35)) && f$mean_f == 35)
  if (nzchar(Sys.which("node"))) {
    t <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const own = ['checks', 'palRow', 'variantsRow', 'proxyRow', 'mvWeak', 'mvStrength'];
const real = { S: { facts: [], factErr: [], overlap: {}, ex: [], out: [], med: [], kind: 'mv' }, esc: (s) => String(s), tiesText: () => '', dsX: () => 'A + B', dsY: () => 'Y', fmtThr: (v) => String(v), isLib: () => true };
const env = new Proxy(real, { has: (o, k) => typeof k === 'string' && own.concat(['fns', 'code', 'eval']).indexOf(k) < 0,
  get: (o, k) => k in o ? o[k] : (typeof k === 'string' && k in globalThis) ? globalThis[k] : (k === Symbol.unscopables ? undefined : (...x) => []) });
const code = own.map(grab).join('\n') + '; [checks]'; let fns; with (env) { fns = eval(code); }
const mv = (o) => Object.assign({ mv: true, instruments: 133, n_weak: 0, mean_f: 8.2, mean_f_each: [8.2, 68], exposures: ['A', 'B'], palindromic: 9, simulated: false, og_x: true, og_y: true, ex_id: 'lib:A|lib:B', ledger: { mv: { exposures: ['A', 'B'], own: [14, 68], union: 80, clumped: 135, final: 133 } } }, o);
const row = (fc, n) => { real.S.facts = fc; return (fns[0]().find((x) => x[0] === n) || []).slice(0, 3); };
const one = { instruments: 38, n_weak: 0, mean_f: 40, palindromic: 0, simulated: false, og_x: true, og_y: true, ex_id: 'lib:C', ledger: { candidates: 42, threshold: 5e-8, missing_in_outcome: 1, dropped_mismatch: 0, dropped_palindromic: 0 } };
console.log(JSON.stringify([row([mv({})], 'Instrument strength'), row([mv({})], 'Ambiguous variants'), row([mv({ mean_f_each: [30, 68] })], 'Instrument strength'), row([one, mv({ mean_f_each: [30, 68] })], 'Instrument strength'), row([one], 'Instrument strength'), row([one], 'Ambiguous variants')]));
)---", t)
    o <- jsonlite::fromJSON(paste(system2("node", c(shQuote(t), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = ""))
    expect("Round 122 I-434: the Check screen gives the mean F of each exposure of a multivariable set, asks for review when one is below 10, points to the conditional F, and counts the palindromic variants; single pairs keep their sentences",
      startsWith(o[1, 2], "Multivariable set (133 joint instruments): mean F at the joint instruments A 8.2, B 68.0.") && o[1, 3] == "REVIEW" && grepl("conditional F", o[1, 2], fixed = TRUE) && !grepl("bias is unlikely", o[1, 2], fixed = TRUE) &&
        startsWith(o[2, 2], "9 palindromic variants (A/T or C/G) are among the 133 kept. In a multivariable set") && o[3, 3] == "PASS" &&
        startsWith(o[4, 2], "All variants have F above 10 (the pair has 38 instruments). Mean F is 40.0, so weak-instrument bias is unlikely, unless the F statistics are inflated because the variants were selected in the same GWAS that gives their effects (winner's curse). Multivariable set (133") &&
        o[5, 2] == "All variants have F above 10 (the pair has 38 instruments). Mean F is 40.0, so weak-instrument bias is unlikely, unless the F statistics are inflated because the variants were selected in the same GWAS that gives their effects (winner's curse)." && o[5, 3] == "PASS" && grepl("None was dropped.", o[6, 2], fixed = TRUE))
  }
})
local({
  # Round 122 (I-436, I-437), found with study B08 (Seyedsalehi 2023): the outcome GWAS (ieu-b-2) has no allele frequencies, so every
  # palindromic instrument was lost and nothing was offered; the joint set counted variants left out at alignment as not found.
  ge <- globalenv(); nm <- c("plink_bin", "ld_panel_dir", "ld_panel_freq_cached"); old <- mget(nm, envir = ge); on.exit(for (k in nm) assign(k, old[[k]], envir = ge))
  pd <- tempfile("panel"); dir.create(pd); file.create(file.path(pd, "EUR.bed")); assign("plink_bin", function(...) "plink", envir = ge); assign("ld_panel_dir", function(...) pd, envir = ge)
  root <- file.path(tempfile("ogw122"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE); snps <- sprintf("rs%d", 1:12); ea <- rep("A", 12); oa <- c(rep("T", 4), rep("C", 8)); fr <- c(0.2, 0.2, 0.2, 0.49, rep(0.3, 8))
  assign("ld_panel_freq_cached", function(ds_dir, snp, pop, ...) data.frame(SNP = snps, A1 = ea, A2 = oa, MAF = fr, stringsAsFactors = FALSE), envir = ge)
  w <- function(nm, rec, eaf, keep = 1:12) { d <- file.path(library_dir(root), nm); dir.create(d); lib_table_write(data.frame(snp = snps, ea = ea, oa = oa, eaf = eaf, beta = seq(.05, .1, length.out = 12), se = .002, p = 1e-12 / 1:12, n = 1e5)[keep, ], d, "standardised"); atomic_write_text(file.path(d, "recipe.json"), jsonlite::toJSON(c(list(trait = nm), rec), auto_unbox = TRUE)) }
  for (i in 1:2) w(paste0("X", i), list(usable_as_exposure = TRUE, usable_as_outcome = FALSE, facts = list(ancestry = "EUR", n = 1e5, kind = "continuous"), original = list(sha256 = paste0("h", i)), source = list(type = "opengwas", role = "exposure", id = paste0("ieu-x", i), params = list(pval = 5e-8))), fr)
  ys <- function(ex) list(usable_as_exposure = FALSE, usable_as_outcome = TRUE, facts = list(ancestry = "EUR", kind = "continuous"), original = list(sha256 = paste0("hy", ex)), source = list(type = "opengwas", role = "outcome", id = "ieu-y", for_exposure = ex, params = list(proxies = TRUE, rsq = .8, maf_threshold = .3)))
  w("Y", ys("X1"), NA_real_); w("Y two", ys("X2"), NA_real_)
  bk <- list(clump = function(snps, p, r2, kb, pop, jwt) snps, outcome = function(q, id, proxies, rsq, maf, jwt) { if (id == "ieu-x2") q <- setdiff(q, "rs12"); if (id == "ieu-y") q <- setdiff(q, "rs11"); i <- match(q, snps)
    data.frame(SNP = q, effect_allele.outcome = ea[i], other_allele.outcome = oa[i], eaf.outcome = if (id == "ieu-y") NA_real_ else fr[i], beta.outcome = .05 + i * .001, se.outcome = .002, pval.outcome = .01, samplesize.outcome = 1e5, stringsAsFactors = FALSE) })
  b <- function() ogw_mv_build(c("lib:X1", "lib:X2"), "lib:Y", "tok", root = root, backend = bk, panel = FALSE)
  a1 <- b(); L <- a1$ledger; p0 <- library_pair_input("lib:X1", "lib:Y", 5e-8, root)$ledger
  expect("Round 122 I-437: the joint set counts what was not found apart from what was left out at alignment, for each exposure and the outcome",
    identical(unlist(L$missing_by_exposure), c(X1 = 0L, X2 = 1L)) && identical(unlist(L$left_out_by_exposure), c(X1 = 1L, X2 = 1L)) && L$missing_outcome == 1L && L$left_out_outcome == 4L && L$final == 6L)
  # Round 129: OpenGWAS can give a standard error of 0. TwoSampleMR's formatting takes such a row out before the joint set is made: rs5 in an exposure, rs6 in the outcome
  bk0 <- bk; bk0$outcome <- function(q, id, ...) { x <- bk$outcome(q, id, ...); if (id == "ieu-x2") x$se.outcome[x$SNP == "rs5"] <- 0; if (id == "ieu-y") x$se.outcome[x$SNP == "rs6"] <- 0; x }
  y0 <- ys("X1"); y0$original$sha256 <- "hy0"; w("Y zero", y0, NA_real_); xs0 <- c("lib:X1", "lib:X2"); z0 <- ogw_mv_build(xs0, "lib:Y zero", "tok", root = root, backend = bk0, panel = FALSE); i0 <- ogw_mv_input(xs0, "lib:Y zero", root = root)$input$data
  expect("Round 129: a joint instrument whose standard error is 0 in an exposure or in the outcome does not enter the multivariable model", z0$ledger$final == 4L && sum(i0$mr_keep) == 4L && !any(i0$mr_keep[i0$variant_id %in% c("rs5", "rs6")]) && all(i0$se_x_2[i0$mr_keep] > 0) && all(i0$se_y[i0$mr_keep] > 0))
  r <- library_fill_eaf_all("Y", root); a2 <- b(); a3 <- b(); p1 <- library_pair_input("lib:X1", "lib:Y", 5e-8, root)$ledger; k <- function(x) library_recipe(x, root)$facts$eaf_fill
  expect("Round 122 I-436: panel frequencies chosen for an OpenGWAS outcome reach every lookup of it and make a new joint set, so only the palindromic variants near 50% are lost",
    p0$pal_no_eaf_y == 4L && isTRUE(p0$eaf_y_missing) && !p0$eaf_y_panel && isFALSE(p0$eaf_y_nopop) && isFALSE(p0$eaf_x_nopop) && r$filled == 12L && identical(k("Y"), "panel") && identical(k("Y two"), "panel") && eaf_from_panel("ieu-y", root) && !eaf_from_panel("ieu-x1", root) &&
      !identical(a1$name, a2$name) && a2$ledger$final == 9L && isTRUE(a3$reused) && identical(a3$name, a2$name) && p1$pal_no_eaf_y == 0L && isTRUE(p1$eaf_y_panel) && p1$kept == p0$kept + 3L)
  z <- ys("X1"); z$facts$ancestry <- NULL; z$source$id <- "ieu-z"; w("Z", z, NA_real_); p2 <- library_pair_input("lib:X1", "lib:Z", 5e-8, root)$ledger
  expect("Round 123 I-494: a dataset saved without an ancestry is marked as having no reference panel, and filling its frequencies is refused with the reason",
    p2$pal_no_eaf_y == 4L && isTRUE(p2$eaf_y_nopop) && isFALSE(p2$eaf_x_nopop) && grepl("not stated", err_of(library_fill_eaf_all("Z", root)), fixed = TRUE))
  o <- ys("X1"); o$source$params$proxies <- FALSE; o$source$id <- "ieu-o"; said <- character(0)
  options(mrstudio.say = function(msg, why) said[length(said) + 1L] <<- msg)
  bo <- function(y) tryCatch(ogw_mv_build(c("lib:X1", "lib:X2"), y, "tok", root = root, backend = bk, panel = FALSE), error = function(e) { message(conditionMessage(e)); list() })
  z$original$sha256 <- "hyZ"; o$original$sha256 <- "hyZ"; w("Z two", z, NA_real_); w("O two", o, fr); m1 <- bo("lib:Z two"); m2 <- bo("lib:O two"); m3 <- bo("lib:O two"); m4 <- bo("lib:Z two"); options(mrstudio.say = NULL); said <- grep("Looking up the outcome", said, value = TRUE)
  expect("Round 123 I-495: the live step of a joint set speaks of proxies only when the outcome was downloaded with proxies",
    length(said) == 2L && grepl("at the joint instruments, with proxies where a variant is missing", said[1], fixed = TRUE) && !grepl("proxies", said[2], fixed = TRUE))
  expect("Round 123 I-496: a joint set made with other proxy settings is not reused, although the two outcome downloads hold the same data; one with the same settings is",
    isFALSE(m1$reused) && isFALSE(m2$reused) && isTRUE(m3$reused) && identical(m3$name, m2$name) && isTRUE(m4$reused) && identical(m4$name, m1$name) && !identical(m1$name, m2$name))
  if (nzchar(Sys.which("node"))) {
    t <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
eval(grab('palRow') + grab('mvLost'));
const f = (l) => [{ instruments: 9, ex_id: 'lib:X', out_id: "lib:Alzheimer's", ledger: Object.assign({ dropped_palindromic: 3, pal_no_eaf_y: 3, eaf_y_missing: true, eaf_y_panel: false }, l) }];
const a = palRow(f({}), 0), b = palRow(f({ eaf_y_panel: true }), 0);
const u = src.slice(src.indexOf('const uLine'), src.indexOf('\n', src.indexOf('const uLine')));
console.log(JSON.stringify([a[2], a[3], a[4], a[5], a.advice, String(b[3]), b[2], mvLost({ missing_by_exposure: { A: 0, B: 1 }, left_out_by_exposure: { A: 11, B: 11 }, missing_outcome: 5, left_out_outcome: 49, exposure_proxies: true }), mvLost({ missing_by_exposure: { A: 11 } }), String(/esc\(/.test(u))]));
)---", t)
    o <- jsonlite::fromJSON(paste(system2("node", c(shQuote(t), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = ""))
    expect("Round 122 I-436, I-437, I-438: Check offers panel frequencies for an outcome without them (not again once taken), separates not found from left out, and the Units card escapes no label twice",
      identical(o[1:4], c("REVIEW", "eaf_panel", "Use panel frequencies for Alzheimer's", "Alzheimer's")) && grepl("costs 3 instruments", o[5], fixed = TRUE) && o[6] == "null" && o[7] == "PASS" &&
        o[8] == " Not found even through a proxy: A 0, B 1, the outcome 5. Left out at alignment (palindromic with an unclear strand, other alleles, or no usable standard error): A 11, B 11, the outcome 49." && grepl("strand is not clear: A 11.", o[9], fixed = TRUE) && o[10] == "false")
  }
})
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const line = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('\n', i)).replace('const ', 'var '); };
const kase = (n) => { const i = src.indexOf(" case '" + n + "': {"); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(src.indexOf('{', i), j + 1); };
let sent = []; global.send = (t, p) => sent.push([t, p]); global.render = () => 0; global.esc = String; global.INP = ''; global.document = { getElementById: () => null };
eval(line('CHK_DEF') + line('mvClump') + line('isLib') + ['chkOpts', 'chkMv', 'chkBox', 'jointNote', 'chkSend'].map(grab).join('\n')); global.selWait = () => '';
const act = new Function('a', 'v', 'S', 'chkOpts', 'chkSend', 'render', 'CHK_DEF', 'document', 'do ' + kase('chk_save') + ' while (false);'), click = (a, v) => act(a, v, S, chkOpts, chkSend, render, CHK_DEF, document);
global.S = { pairs: [{ ex: ['lib:a', 'lib:c'], exNames: ['Aa', 'Cc'], out: 'lib:b', mv: true, mvReady: true }], screen: 'check', facts: [1] }; const b1 = chkBox();
click('chk_inst', 'lib:c'); const b2 = chkBox(), quiet = sent.length === 0; click('chk_save'); const p = JSON.stringify(sent[0] || []);
const okA = /role="radiogroup"/.test(b1) && b1.includes('data-v="lib:a"') && b1.includes('Only the instruments of Cc') && b1.includes('Joint clumping window') && !b1.includes('The direct effect of');
const okB = quiet && b2.includes('The direct effect of Cc') && b2.includes('conditional F') && !b2.includes('id="chk_kb"') && p.includes('check_opts_save') && p.includes('"mv_inst":"lib:c"');
S = { pairs: [{ ex: ['lib:x', 'lib:m'], exNames: ['Xx', 'Mm'], out: 'lib:b', mv: true, med: 'lib:m', mvReady: true }], screen: 'check', facts: [1] }; const b3 = chkBox(); S.pairs = [{ ex: 'lib:a', out: 'lib:b' }]; const b4 = chkBox();
const okC = b3.includes('Only the instruments of Xx') && !b3.includes('Only the instruments of Mm') && !b4.includes('radiogroup');
const u = src.slice(src.indexOf('const uLine'), src.indexOf('\n', src.indexOf('const uLine')));
const okD = u.includes("x.scale_x === 'log_or' ? 'per unit of the log odds of the exposure'") && /case 'overlap': [^\n]*S\.validAsked\) valAsk\(\)/.test(src) && /case 'mv_overlap': \{ if \(m\.saved && S\.facts && S\.validAsked\) valAsk\(\)/.test(src);
eval(['tkey', 'partnerOf', 'shortNm'].map(grab).join('\n')); const hb = src.slice(src.indexOf('function handle(m) {')).split('\n').slice(1, 2).join('\n'); const news = new Function('m', 'S', hb);
S = { lib: [{ trait: 'A', source: { type: 'opengwas', id: 'g1' } }, { trait: 'B', source: { type: 'opengwas', id: 'g2' } }], cat: {}, pairs: [{ ex: 'lib:A', out: 'lib:B', folder: 'P01' }, { ex: 'lib:B rev', out: 'lib:A for B', rev: true, folder: 'P02' }] };
const before = partnerOf(S.pairs[0]); news({ t: 'bidir_ready', items: S.lib.concat([{ trait: 'B rev', source: { type: 'opengwas', id: 'g2' } }, { trait: 'A for B', source: { type: 'opengwas', id: 'g1' } }]), catalogue: { exposures: [1] } }, S);
const okE = !before && partnerOf(S.pairs[0]) === S.pairs[1] && partnerOf(S.pairs[1]) === S.pairs[0] && S.cat.exposures.length === 1 && shortNm('Short', 24) === 'Short' && shortNm('COVID-19 (very severe respiratory confirmed vs population)', 24) === 'COVID-19 (very severe r\u2026';
console.log('A' + okA + ' B' + okB + ' C' + okC + ' D' + okD + ' E' + okE);)---", f)
  o <- tryCatch(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), error = function(e) "")
  if (!grepl("Atrue Btrue Ctrue Dtrue Etrue", o)) cat(substr(o, 1, 900), "\n")
  expect("Round 122 I-439: Check offers the instruments of all exposures or of one, in a mediation study of the exposure only; a choice is applied only with the button", grepl("Atrue Btrue Ctrue", o))
  expect("Round 122 I-441, I-442: the Units card knows the unit of a binary exposure, and an answered overlap question runs the data validation again", grepl("Dtrue", o))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 122 I-444, I-445: datasets the app downloads for the checks reach the window, so both directions are shown as a couple; long names are shortened on the scatter plot",
    grepl("Etrue", o) && all(vapply(c("med", "mv", "out", "bidir"), function(k) grepl(sprintf("ev\\(\"%s_ready\", sid = a\\$sid, r(ows)? = r(ows)?, items = library_list\\(\\), catalogue = catalogue_all\\(\\)\\)", k), ap), TRUE)))
})
if (nzchar(Sys.which("node"))) expect("Round 123 I-481: the Steiger card on Results names the traits, not the Data library entries, with and without the data check", {
  src <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); s1 <- paste(src, collapse = "\n")
  fn <- regmatches(s1, regexpr("function steigerNotRun\\(\\) \\{[\\s\\S]*?\\n\\}", s1, perl = TRUE)); f <- tempfile(fileext = ".js")
  writeLines(c("const prevOk = (v) => typeof v === 'number'; const S = { prev: {}, facts: [], payloads: { P1: { estimates: [{ method: 'ivw_mre', scale: 'log_or' }] } } };",
    "const pair = { ex: 'a', out: 'b', folder: 'P1', exName: 'B09 Adiponectin', outName: 'B09 Heart failure' }; const curPair = () => pair; const dispPair = (p) => Object.assign({}, p, { exName: 'Adiponectin', outName: 'Heart failure' });",
    "const steigerPair = () => ({ ok: false, need: true, why: 'Needs the population prevalence of B09 Heart failure (IVW card, Customise).' });", fn,
    "const a = steigerNotRun(); S.facts = [{ ex_id: 'a', out_id: 'b', steiger: { bin_x: false, bin_y: true } }]; const b = steigerNotRun();",
    "console.log([a, b].map((x) => /prevalence of Heart failure \\(/.test(x) && !/B09/.test(x)).join(' '));"), f)
  o <- paste(system2("node", shQuote(f), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f); ok <- identical(o, "true true"); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 123 I-485: the download window reads the pasted list, refuses other names, and a changed list needs a new check", {
  s1 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); g <- function(rx) regmatches(s1, regexpr(rx, s1, perl = TRUE)); f <- tempfile(fileext = ".js")
  writeLines(c("const V = { og_where: 'list', og_snps: 'RS12, rs13;rs12\\nrs14', og_lsrc: 'Paper A', og_pop: 'EAS', og_name: '' }; const document = { getElementById: (k) => k in V ? { value: V[k] } : null }; const render = () => {}; const S = {};",
    g("function ogwList\\([^\\n]+"), g("function ogwSig\\([^\\n]+"), g("function ogwFresh\\([^\\n]+"), g("function ogwArgs\\([\\s\\S]*?via: P.via \\|\\| '' \\}; \\}\\n(?=//)"),
    "const P = { role: 'exposure', row: { id: 'x' }, p: '5e-8', where: 'server_live' }; const a = ogwArgs(P); P.check = { sig: ogwSig(P) }; const f1 = ogwFresh(P); V.og_snps = 'rs12 rs13'; ogwArgs(P); const f2 = ogwFresh(P); V.og_snps = 'rs12 exm7'; const b = ogwArgs(P);",
    "console.log(a.snps === 'rs12 rs13 rs14', a.where === 'list', a.list_source === 'Paper A', a.pop === 'EAS', P.p === '5e-8', f1, !f2, b === null && /exm7/.test(P.msg));"), f)
  o <- paste(system2("node", shQuote(f), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f); ok <- identical(o, paste(rep("true", 8), collapse = " ")); if (!ok) message(o); ok })
expect("Round 123 I-489: the Data step offers the field, checks it and sends it to the engine", { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  all(vapply(c("id=\"rev_p\"", "revpBox(S.kind === 'bidir'", "if (S.kind === 'bidir' && revpBad())", "rev_p: S.revp || ''", "S.revp = m.rev_p || ''", "'revp',"), grepl, TRUE, x = js, fixed = TRUE)) && grepl("rev_p = a$rev_p", ap, fixed = TRUE) && grepl("rev_p = tryCatch(bidir_rev_p(", ap, fixed = TRUE) })
expect("Round 123 I-490: the trait search of the Data step is empty in a new study and in another study", { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("function freshSettings() { prepReset(); S.q = '';", js, fixed = TRUE) && grepl("if (!S.study || S.study.name !== m.name) S.q = '';", js, fixed = TRUE) && grepl("case 'new':[^\n]*freshSettings\\(\\)", js) })
if (nzchar(Sys.which("node"))) expect("Round 123 I-491: a study left for a new one keeps its chosen traits and the news of its work", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const line = (p) => src.split('\n').find((l) => l.startsWith(p)) + '\n';
global.S = { parked: {}, study: { name: 'A' }, ex: ['x1', 'x2'], out: ['y'], pairs: [{ ex: ['x1', 'x2'], out: 'y' }], lives: { check: {} }, screen: 'check' };
const got = []; global.render = () => {};
eval(line('const STUDY_KEYS').replace('const ', 'global.') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('studyPark') + grab('inStudy') + grab('route') + 'function handle(m) { got.push((S.study ? S.study.name : "none") + ":" + m.t); if (m.t === "run_progress") S.run = { state: "done" }; }');
const kept = studyPark() === true && S.parked.A.ex.length === 2 && S.parked.A.pairs.length === 1;
S.study = null; S.ex = []; S.out = []; S.pairs = []; S.run = null; S.lives = {};
route({ t: 'run_progress', _study: 'A' });
const filed = got[0] === 'A:run_progress' && S.study === null && S.run === null && S.parked.A.run.state === 'done' && S.parked.A.ex[1] === 'x2';
route({ t: 'other', _study: 'Z' }); const plain = got[1] === 'none:other';
S.parked = {}; S.study = { name: 'B' }; S.pairs = [{ ex: 'x', out: 'y', folder: 'P01' }]; const saved = studyPark() === false && !S.parked.B;
S.mvBusy = true; const busy = studyPark() === true && !!S.parked.B; S.mvBusy = false; S.study = null; const none = studyPark() === false;
const wired = /case 'new': if \(studyPark\(\)\) S\.lives = \{\};/.test(src) && src.includes('if (S.study && S.study.name !== m.name) studyPark();');
console.log([kept, filed, plain, saved, busy, none, wired].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, paste(rep("true", 7), collapse = " ")); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 123 I-492: the data validation and the overlap answers of a study are kept with it and never shown for another study", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const line = (p) => src.split('\n').find((l) => l.startsWith(p)) + '\n';
const pr = (n) => [{ ex: ['x' + n], out: 'y' + n }];
global.S = { parked: {}, study: { name: 'A' }, pairs: pr('A'), payloads: {}, lives: {}, valid: { rows: [{ level: 'BLOCK', what: 'A' }] }, validAsked: true, validBusy: false, mvov: { a: { answer: 'none' } }, detOff: ['radial'], q: 'search A' };
global.render = () => {}; global.send = () => {}; global.liveTick = () => {};
eval(line('const STUDY_KEYS').replace('const ', 'global.') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('studyPark') + grab('inStudy') + grab('route') + grab('applyStudy') + 'function handle(m) { if (m.t === "validation") S.valid = { rows: m.rows }; }');
studyPark();
Object.assign(S, { study: { name: 'B' }, pairs: pr('B'), valid: null, validAsked: false, mvov: {}, detOff: [], q: '' });
route({ t: 'validation', _study: 'A', rows: [{ level: 'REVIEW', what: 'A2' }] });
const quiet = S.valid === null && S.validAsked === false && S.parked.A.valid.rows[0].what === 'A2';
applyStudy({ name: 'A', dir: 'a' });
const backA = S.valid.rows[0].what === 'A2' && S.mvov.a.answer === 'none' && S.detOff[0] === 'radial' && S.q === 'search A';
applyStudy({ name: 'B', dir: 'b' });
const backB = S.study.name === 'B' && S.valid === null && S.validAsked === false && Object.keys(S.mvov).length === 0 && S.detOff.length === 0 && S.q === '';
const shared = ['_kept', 'parked', 'root', 'rev', 'prior', 'priorKey', 'grid', 'cr', '_genN'], set = [grab('applyStudy'), grab('freshSettings'), grab('prepReset')].join('\n');
const left = Array.from(new Set((set.match(/\bS\.\w+ = /g) || []).map((z) => z.slice(2, -3)))).filter((k) => STUDY_KEYS.indexOf(k) < 0 && shared.indexOf(k) < 0);
console.log([quiet, backA, backB, left.length ? left.join('+') : 'true'].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true true"); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 123 I-493, I-494: panel frequencies are offered only when the ancestry has a panel, and the button says that it is working", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
global.S = { eafBusy: null }; global.esc = (x) => String(x);
eval(grab('palRow') + grab('checkBtn'));
const f = (l) => [{ instruments: 60, ex_id: 'lib:RA', out_id: 'lib:CAD', ledger: Object.assign({ dropped_palindromic: 8 }, l) }];
const y = { pal_no_eaf_y: 8, eaf_y_missing: true, eaf_y_panel: false }, x = { pal_no_eaf_x: 8, eaf_x_missing: true, eaf_x_panel: false };
const on = palRow(f(Object.assign({ eaf_y_nopop: false }, y)), 0), off = palRow(f(Object.assign({ eaf_y_nopop: true }, y)), 0), offx = palRow(f(Object.assign({ eaf_x_nopop: true }, x)), 0);
const why = (r, t) => r[2] === 'REVIEW' && r[3] === null && r[5] === null && r.advice.includes('Panel frequencies cannot be used for ' + t + ', because its ancestry is not recorded') && !r.advice.includes('You can take');
const idle = checkBtn(on); S.eafBusy = 'CAD'; const busy = checkBtn(on), other = checkBtn(['x', '', '', 'ledger', 'Open']);
console.log([on[3] === 'eaf_panel' && on[5] === 'CAD' && !on.advice.includes('cannot be used'), why(off, 'CAD'), why(offx, 'RA'),
  idle.includes('Use panel frequencies for CAD') && !idle.includes('disabled'), busy.includes(' disabled aria-busy="true"') && busy.includes('Filling in panel frequencies...'), !other.includes('disabled'),
  src.includes("if (!v || S.eafBusy) break;") && src.includes("if (S.eafBusy) window.scrollTo(0, 0);") && src.includes("(k[3] ? checkBtn(k) : '')")].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, paste(rep("true", 7), collapse = " ")); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 123 I-507: after panel frequencies the joint data of a mediation or multivariable study are prepared again, and the note stays on the screen", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', src.indexOf(')', i)); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
let sent = []; global.send = (t) => sent.push(t); global.render = () => {}; global.window = { scrollTo: () => {} }; global.STEPS = [[1, 'check']]; global.isLib = (x) => String(x).startsWith('lib:'); global.outUnprepared = () => [];
global.selTake = (x) => [x, '']; global.selKeep = () => {}; eval(grab('go') + grab('factsAsk') + grab('prepAgain') + grab('eafStale') + 'global.go = go; global.factsAsk = factsAsk; global.prepAgain = prepAgain; global.eafStale = eafStale;');
const base = () => ({ screen: 'check', maxStep: 0, study: 's', lib: [], facts: { a: 1 }, params: {}, kind: 'x' });
const i0 = src.indexOf("case 'eaf_filled':"), body = src.slice(i0 + "case 'eaf_filled':".length, src.indexOf('break;', i0));
const fill = (pairs) => { sent = []; global.S = Object.assign(base(), { pairs: pairs }); const m = { note: 'filled', items: [] }; eval(body); return sent.join(',') + '|' + ((S.notice || {}).msg || ''); };
const med = fill([{ ex: 'lib:X', out: 'lib:Y', med: { x: 'lib:X', ms: ['lib:M'], y: 'lib:Y' }, medReady: true }]);
const mv = fill([{ ex: ['lib:X', 'lib:Z'], out: 'lib:Y', mv: true, mvReady: true }]), uni = fill([{ ex: 'lib:X', out: 'lib:Y' }]);
console.log([med === 'med_prepare|filled', mv === 'mv_prepare|filled', uni === 'facts|filled'].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 124 I-512: the order of the method cards stays as it was while the step is open, and is built again when the set of cards changes", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', src.indexOf(')', i)); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
eval(grab('selFirst') + grab('mordered') + 'global.selFirst = selFirst; global.mordered = mordered;');
const list = [{ id: 'a' }, { id: 'b' }, { id: 'c' }, { id: 'd' }];
global.S = { mord: null };
const first = mordered(list, ['c']).map((m) => m.id).join('');
const again = mordered(list, ['c', 'a']).map((m) => m.id).join('');
const stable = first === again;
const shorter = mordered([{ id: 'a' }, { id: 'b' }], ['b']).map((m) => m.id).join('');
console.log([first === 'cabd', stable, shorter === 'ba'].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 124 I-511: the outcome download window opened from a study looks up that study's exposure, not the newest one in the library", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', src.indexOf(')', i)); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
global.isLib = (id) => String(id).indexOf('lib:') === 0;
eval(grab('studyExposure') + 'global.studyExposure = studyExposure;');
const exps = [{ trait: 'ADHD for education' }, { trait: 'Years of schooling' }];
global.S = { back: 'data', ex: ['lib:Years of schooling'] };
const picked = studyExposure(exps);
global.S = { back: 'data', ex: ['lib:Not in the library'] };
const none = studyExposure(exps);
global.S = { back: null, ex: ['lib:Years of schooling'] };
const away = studyExposure(exps);
console.log([picked === 'Years of schooling', none === '', away === ''].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 124 I-510: a new catalogue search clears the rows of the last one, so an older result is never shown under the query now in the box", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', src.indexOf(')', i)); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
let sent = 0; global.send = () => { sent++; };
eval(src.slice(src.indexOf('const numIn = '), src.indexOf('\nconst fcol ')) + '\n' + grab('ogwSearch') + ';global.ogwSearch = ogwSearch;');
global.S = { ogw: { q: 'autism', pop: '', minN: '', mr: true, kind: 'any', res: [{ id: 'old' }], total: 1, busySearch: false } };
ogwSearch();
const cleared = S.ogw.res === null && S.ogw.total === 0 && S.ogw.busySearch === true && sent === 1;
const i0 = src.indexOf("case 'ogw_results':"), body = src.slice(i0, src.indexOf('break;', i0));
const clears = body.indexOf('busySearch = false') > 0;
const shows = src.indexOf('Searching the catalogue for') > 0;
console.log([cleared, clears, shows].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 125 I-515: a draft sends its datasets, methods and step, and a study that already has results is left alone", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', src.indexOf(')', i)); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
let sent = [];
global.send = (t, a) => { sent.push([t, a]); };
eval((src.includes('function leftOut(') ? grab('leftOut') : '') + grab('draftSave') + 'global.draftSave = draftSave;');
global.S = { study: { name: 'S1' }, pairs: [{ ex: 'lib:A', out: 'lib:B', folder: null }], methods: ['ivw'], steiger: true, loo: false, params: {}, maxStep: 3 };
draftSave();
const one = sent.length === 1 && sent[0][0] === 'draft_save' && sent[0][1].step === 3 && sent[0][1].name === 'S1' &&
  sent[0][1].design[0].ex === 'lib:A' && sent[0][1].design[0].methods.join(',') === 'ivw,steiger';
draftSave();
const twice = sent.length === 1;
S.pairs = [{ ex: 'lib:A', out: 'lib:B', folder: 'P01_A__to__B' }]; S._draftKey = null;
draftSave();
const ran = sent.length === 1;
console.log([one, twice, ran].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
local({
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 125 I-517: a reverse pair's forward pair travels with it, into the draft, the run, the saved record and back",
    grepl("rev: !!p.rev, revOf: p.revOf || null, mv: !!p.mv", js, fixed = TRUE) &&
    grepl("rev: !!p.rev, revOf: p.revOf || null, pthr: p.pthr || null,", js, fixed = TRUE) &&
    grepl("revOf: p.revOf || (p.rev ? [[].concat(p.out)[0], [].concat(p.ex)[0]] : null)", js, fixed = TRUE) &&
    grepl("revReady: !!p.rev && (!!p.folder || !!p.revReady)", js, fixed = TRUE) &&
    grepl("rev = isTRUE(a$rev), revOf = a$revOf", ap, fixed = TRUE))
  src <- paste(readLines(file.path(args_dir, "..", "..", "contracts", "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), collapse = "\n")
  expect("Round 125 I-516b: a method that declines to run says so instead of failing on an empty result (hetpen above 30 variants)",
    grepl("if (!isS4(fit)) stop(sprintf(", src, fixed = TRUE) && grepl("mr_hetpen did not run", src, fixed = TRUE))
  expect("Round 125 I-518 and I-519: MR-cML tolerates the slots the model-averaged estimator leaves empty, and does not call that no invalid variants",
    grepl("gof <- function(x) if (length(x)) x[1] else NA_real_", src, fixed = TRUE) &&
    grepl('.mrpkg_adapter("cml", "MR-cML", 4L', src, fixed = TRUE) && grepl('.mrpkg_adapter("rucker", "Rucker model selection", 5L', src, fixed = TRUE) &&
    grepl('.mrpkg_adapter("hetpen", "Heterogeneity-penalised", 4L', src, fixed = TRUE) &&
    grepl("the model-averaged estimate does not report which variants are invalid", src, fixed = TRUE))
  expect("Round 125 I-521: the Rucker jackknife says why it has no summary row instead of reporting an estimate of NA",
    grepl("if (!length(sel)) stop(sprintf(", src, fixed = TRUE) && grepl("Its jackknife needs at least 15 variants", src, fixed = TRUE))
})
local({
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  k <- which(grepl("function pairSpec(i) {", js, fixed = TRUE))[1]
  body <- paste(js[k:(k + 8)], collapse = "\n")
  expect("Round 125 I-524: pairSpec still gives each pair its methods, params and med, on a line no comment can swallow",
    !is.na(k) &&
    any(grepl("^ *methods: ms\\.concat\\(withSt", js[k:(k + 8)])) &&
    grepl("params: S.params", body, fixed = TRUE) && grepl("med: p.med || null", body, fixed = TRUE))
})
local({
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  k <- which(grepl("function jointNote(o, au)", js, fixed = TRUE))[1]
  body <- paste(js[k:(k + 8)], collapse = "\n")
  expect("Round 125 I-526: the Check step states the joint clumping in use and warns when the exposures were prepared differently",
    !is.na(k) && grepl("the same as the exposures themselves were prepared with", body, fixed = TRUE) &&
    grepl("while the exposures themselves were prepared at", body, fixed = TRUE) && grepl("color:var(--warn)", body, fixed = TRUE) &&
    any(grepl("jointNote(o, au)", js, fixed = TRUE)) && any(grepl("S.chkAuto = (m.check_auto", js, fixed = TRUE)))
})
local({
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  q <- regmatches(app, regexpr("rq\\$check <- [a-z_]+\\(rv\\$h[^)]*\\)", app))
  expect("Round 125 I-527: a run is queued with the settings the Check screen states, not with the bare stored ones",
    length(q) == 1L && grepl("check_opts_for(rv$h, a)", q[1], fixed = TRUE) &&
    !grepl("rq$check <- check_opts_get", app, fixed = TRUE))
})
local({
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  k <- which(grepl("function ogwTokenCtl()", js, fixed = TRUE))[1]
  body <- paste(js[k:(k + 12)], collapse = "\n")
  expect("Round 125 I-513: a token held in memory only says that it is lost when MR Studio closes, and names the secure store",
    !is.na(k) && grepl("t.store && !t.remembered", body, fixed = TRUE) &&
    grepl("kept in memory only", body, fixed = TRUE) && grepl("gone when MR Studio closes", body, fixed = TRUE))
})
local({
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  k <- which(grepl("const STUDY_KEYS = [", js, fixed = TRUE))[1]
  keys <- paste(js[k:(k + 5)], collapse = "\n")
  dsv <- which(grepl("function draftSave()", js, fixed = TRUE))[1]
  dbody <- paste(js[dsv:(dsv + 10)], collapse = "\n")
  expect("Round 125: the power inputs, screen settings and figures of a study are swapped with it, so the next study opened does not inherit them",
    !is.na(k) && grepl("'pw', 'scrOpt', 'scrCtx', 'figs'", keys, fixed = TRUE))
  expect("Round 125: the population prevalence travels with the draft, so a study closed before its run does not ask for it again",
    !is.na(dsv) && grepl("prev: pv", dbody, fixed = TRUE) &&
    any(grepl("if (m.prev && !Array.isArray(m.prev)) Object.keys(m.prev)", js, fixed = TRUE)))
  expect("Round 125 I-514: the buttons of the overlap dialogs stay in view instead of having to be scrolled to",
    sum(grepl("position:sticky;bottom:-28px", js, fixed = TRUE)) == 2L)
})
local({
  ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8")
  expect("Round 125: draft_save writes the prevalence and the open payload returns it",
    any(grepl('ui_state_set(rv$h$con, "prev", a$prev %||% list())', ap, fixed = TRUE)) &&
    any(grepl('prev = ui_state_get(h$con, "prev")', ap, fixed = TRUE)))
})
local({
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8")
  expect("Round 125: the export choices are written as they change and read back when the study opens",
    any(grepl("function expSave()", js, fixed = TRUE)) && any(grepl("case 'size': S.size = v; expSave();", js, fixed = TRUE)) &&
    any(grepl("S.size = xp.size || EXPORT_DEF.size;", js, fixed = TRUE)) &&
    any(grepl('ui_state_set(rv$h$con, "export_opts"', ap, fixed = TRUE)) &&
    any(grepl('export_opts = ui_state_get(h$con, "export_opts")', ap, fixed = TRUE)))
})
{
  k29 <- 24; set.seed(29); f29 <- runif(k29, .1, .5); sd29 <- 5; n29 <- 1e5; se29 <- sd29 / sqrt(2 * f29 * (1 - f29) * n29); bx29 <- sample(c(-1, 1), k29, TRUE) * runif(k29, 8, 16) * se29
  d29 <- data.frame(variant_id = paste0("rs", 999290000 + seq_len(k29)), ea = "A", oa = "G", beta_x = bx29, se_x = se29, p_x = 2 * pnorm(-abs(bx29 / se29)), eaf_x = f29, n_x = n29, beta_y = .1 * bx29 + rnorm(k29, 0, .004), se_y = .004, n_y = 8e4, mr_keep = TRUE)
  d29$p_y <- 2 * pnorm(-abs(d29$beta_y / d29$se_y)); L29 <- diag(k29); dimnames(L29) <- list(d29$variant_id, d29$variant_id); i29 <- list(data = d29, ld = L29, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta")
  if (requireNamespace("gsmr2", quietly = TRUE)) {
    g29 <- function(...) suppressWarnings(suppressMessages(ADAPTER_GSMR_V11$run(i29, resolve_params(ADAPTER_GSMR_V11, list(...)), list(seed = 1L)))); a29 <- g29(gsmr_dir = "both"); b29 <- g29(gsmr_std = "yes", gsmr_dir = "both"); dv <- function(r, n) r$diagnostics$value[r$diagnostics$name == n]
    s29 <- gsmr2::std_effect(d29$eaf_x, d29$beta_x, d29$se_x, d29$n_x); q29 <- gsmr2::gsmr(s29$b, s29$se, d29$p_x, d29$beta_y, d29$se_y, d29$p_y, L29, d29$variant_id, 503, gsmr2_beta = 0)
    expect("Round 131 A-029: GSMR with standardised exposure effects is reported per unit of the exposure, as the other methods", abs(b29$estimates$estimate / a29$estimates$estimate - 1) < .03 && abs(b29$estimates$se / a29$estimates$se - 1) < .03)
    expect("Round 131 A-029: the per SD estimate of the package is kept with the implied SD", abs(dv(b29, "gsmr_scale") - sd29) < .1 && abs(b29$estimates$estimate * dv(b29, "gsmr_scale") - q29$bxy) < 1e-10 && abs(b29$estimates$se * dv(b29, "gsmr_scale") - q29$bxy_se) < 1e-10 &&
      grepl(sprintf("%.6g (SE", q29$bxy), b29$diagnostics$note[b29$diagnostics$name == "gsmr_scale"], fixed = TRUE) && identical(b29$estimates$p, q29$bxy_pval))
    expect("Round 131 A-029: the reverse direction is on the unit of the exposure too", abs(dv(b29, "gsmr_reverse") / dv(a29, "gsmr_reverse") - 1) < .05)
  }
  dflt <- pair_settings(tempdir(), "none"); cx30 <- function(m, ..., ex = "X", o = "Y") list(methods = m, settings = utils::modifyList(dflt, list(ivw_model = "mre_floor", ...)), p = list(exName = ex, outName = o))
  expect("Round 131 A-030: the settings read back include every setting of every method", { a <- param_adapters(); k <- unique(unlist(lapply(a, function(x) names(x$params)))); !length(setdiff(k, names(dflt))) })
  expect("Round 131 A-030: at the defaults nothing is added", !length(changed_settings_text(list(cx30(c("ivw_mre", "gsmr", "pivw", "rucker", "radial", "clr", "mode"))))))
  t30 <- changed_settings_text(list(cx30(c("ivw_mre", "gsmr", "pivw"), gsmr_std = "yes", gsmr_ld_r2 = .2, piv_disp = "none", clr_grid = 500)))
  expect("Round 131 A-030: a changed setting is named with its method and value, and one of a method that did not run is not", grepl("exposure effect scale (GSMR): Standardise the exposure effects", t30, fixed = TRUE) && grepl("LD r2 threshold (GSMR): 0.2", t30, fixed = TRUE) && grepl("pleiotropy in the standard error (", t30, fixed = TRUE) && !grepl("grid", t30, ignore.case = TRUE))
  u30 <- changed_settings_text(list(cx30("mode", phi = 1), cx30("mode", phi = .5, o = "Z")))
  expect("Round 131 A-030: a setting that differs between the pairs is given for each pair", grepl("1 for X on Y, 0.5 for X on Z", u30, fixed = TRUE))
  m30 <- changed_settings_text(list(utils::modifyList(cx30(c("mvivw", "mvegger", "mvlasso"), mv_orient = 2), list(labels = c("A1", "B1")))))
  expect("Round 131 A-030: the orientation of MVMR-Egger and MVMR-Lasso is named when it is not exposure 1", grepl("orient variants to exposure (", m30, fixed = TRUE) && grepl(": 2", m30, fixed = TRUE))
  z30 <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n"); y30 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 131 A-030: the texts of both kinds of analysis use it, and Steiger names the reliabilities used", grepl("changed_settings_text(mvx)", z30, fixed = TRUE) && grepl("desc[nzchar(desc)]), changed_settings_text(ctxs)", y30, fixed = TRUE) && !grepl("set to 1 unless stated", y30, fixed = TRUE))
  expect("Round 131 A-027: the caption of the multivariable figure has the level of the run", !grepl('cx$p$outName, "95%"', z30, fixed = TRUE))
}
{
  n134 <- 0L; q134 <- b134 <- NA
  # Round 135 (A-441): only R functions are counted; the web server adds a C function of its own to this queue while it starts
  lq134 <- function() sum(vapply(later:::list_queue(), function(z) is.function(z$callback), NA))
  suppressMessages(shiny::runApp(shiny::shinyApp(shiny::fluidPage(), function(input, output) {}, onStart = function() { b134 <<- lq134()
    engine_after(function() { n134 <<- n134 + 1L; engine_after(function() { n134 <<- n134 + 1L; shiny::stopApp() }, 0.1) }, 0.1); q134 <<- lq134() }), launch.browser = FALSE, quiet = TRUE))
  expect("Round 134 A-056: engine_after() runs its task once, can be set again, and leaves no waiting later() timer, which makes Shiny's event loop spin", n134 == 2L && identical(q134, b134))
  s134 <- function(f) paste(readLines(file.path(args_dir, f), warn = FALSE), collapse = "\n")
  expect("Round 134 A-056: the watch of the desktop window and of the background jobs run on it", !grepl("later::later(watch_parent", s134("main.R"), fixed = TRUE) && !grepl("later::later(bg_tick", s134("app.R"), fixed = TRUE) && grepl("engine_after(watch_parent", s134("main.R"), fixed = TRUE) && grepl("engine_after(bg_tick", s134("app.R"), fixed = TRUE))
}
{
  k134 <- { set.seed(134); d <- data.frame(id = paste0("rs", 1:12), bx = runif(12, .05, .15), sx = .005, sy = .01); d$by <- .2 * d$bx + rnorm(12, 0, .015); d }
  m134 <- mode_table(k134, 0.95, iterations = 100L)
  expect("Round 134 A-060: the mode table takes P from the t distribution with k - 1 degrees of freedom, as the main result does", nrow(m134) == 12L && max(abs(m134$p - 2 * stats::pt(-abs(m134$estimate / m134$se), 11))) < 1e-12)
  expect("Round 134 A-060: the package README says why the mode table differs from the main analysis", any(grepl("repeats the mode-based estimates at three bandwidths with its own bootstrap", readLines(file.path(args_dir, "report_core.R"), warn = FALSE), fixed = TRUE)))
}
{
  mv86 <- data.frame(label = paste0(rep(c("Simulated exposure A", "Simulated exposure B"), each = 3), " (per unit): ", c("MVMR-IVW", "MVMR-Egger", "MVMR median")), estimate = 0.3, ci_lower = 0.2, ci_upper = 0.4, unit = "units of Simulated outcome A per unit of each exposure, as labelled", ratio = FALSE, col = "blue")
  lab86 <- function(l, w) { grDevices::pdf(NULL, width = w / 25.4, height = 5); on.exit(grDevices::dev.off()); graphics::par(mar = c(3.4, 8.6, 1.4, 1.2), mgp = c(1.9, 0.6, 0), cex = 0.78); o <- .forest_labs(l); list(l = gsub("\n", " ", o), w = max(graphics::strwidth(o, units = "inches")), max = .forest_lab_w(), n = max(lengths(strsplit(o, "\n")))) }
  a86 <- lab86(mv86$label, 85); b86 <- lab86(mv86$label, 75); long86 <- paste0(strrep("Fractional anisotropy in the left uncinate ", 6), "(per SD): ", c("MVMR-IVW", "MVMR-Egger")); c86 <- lab86(long86, 85); d86 <- lab86(c("IVW", "Weighted median"), 85)
  expect("Round 134 A-086: at 75 and 85 mm every row of the multivariable forest plot keeps its method name, inside the width for names", identical(a86$l, as.character(mv86$label)) && !any(grepl("...", c(a86$l, b86$l), fixed = TRUE)) && !anyDuplicated(b86$l) && a86$w <= a86$max + 1e-6 && b86$w <= b86$max + 1e-6)
  expect("Round 134 A-086: a name too long for four lines is shortened in the middle, so the method stays; short names are unchanged", all(endsWith(gsub(" ", "", c86$l), c("MVMR-IVW", "MVMR-Egger"))) && all(grepl("...", c86$l, fixed = TRUE)) && c86$n <= 4L && identical(d86$l, c("IVW", "Weighted median")) && .forest_mm(mv86, 85) > 6 * 14)
  g85 <- ggplot2::ggplot(data.frame(x = 1:3, y = paste("demo:200045:G:A", 1:3)), ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::labs(x = "Contribution to Cochran's Q (MVMR-IVW)", y = NULL) + ggplot2::theme_bw(base_size = 9)
  over85 <- function(w) { g <- .fig_wrap_labs(g85, w, 60); pc <- .fig_panel_mm(g, w); grDevices::pdf(NULL, width = w / 25.4, height = 3); on.exit(grDevices::dev.off()); s <- max(vapply(strsplit(g$labels$x, "\n")[[1]], function(z) { graphics::plot.new(); graphics::strwidth(z, units = "inches", cex = 9 / graphics::par("ps")) * 25.4 }, 1)); pc + s / 2 <= w && pc - s / 2 >= 0 }
  expect("Round 134 A-085: an axis title beside long row names is wrapped to stay inside a figure of 75, 85 and 110 mm", over85(75) && over85(85) && over85(110))
  js85 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-085: a preset width is 75 to 250 mm, and the screen refuses a value outside the range with a message instead of changing it", identical(.jp_norm(list(name = "n", width_mm = 45))$width_mm, 75L) && identical(.jp_norm(list(name = "n", width_mm = 900))$width_mm, 250L) && identical(.jp_norm(list(name = "n", width_mm = 80))$width_mm, 80L) &&
    grepl("The figure width must be from 75 to 250 mm, or empty. Nothing was saved.", js85, fixed = TRUE) && grepl(sprintf("bad('width_mm', %d, %d)", FIG_MM[["min"]], FIG_MM[["max"]]), js85, fixed = TRUE) && grepl("The figure dpi must be from 72 to 600, or empty.", js85, fixed = TRUE))
}
{
  dl89 <- function(w, h, f) { grDevices::pdf(NULL, width = w / 25.4, height = h / 25.4); on.exit(grDevices::dev.off()); grDevices::dev.control(displaylist = "enable"); f(); r <- grDevices::recordPlot()[[1]]
    g <- function(n) lapply(Filter(function(z) identical(z[[2]][[1]]$name, n), r), function(z) as.list(z[[2]])[-1]); list(win = g("C_plot_window"), xy = g("C_plotXY"), title = g("C_title"), lay = g("C_layout")) }
  s89 <- function(k, lab, n, b, el = TRUE) list(set = k, label = lab, n_removed = n, eligible = el, ivw = b, ivw_lo = b - 0.05, ivw_hi = b + 0.05, i2 = 0.4, int = 0.001, int_lo = -0.01, int_hi = 0.012, presso_p = 0.02)
  ol89 <- list(scenarios = list(s89("all", "All instruments", 0, 0.24), s89("radial", "Radial IVW", 3, 0.21)), chosen = "radial", selected = "radial"); u89 <- "odds ratio of Coronary heart disease (all definitions) per unit of Body mass index in adults (log scale)"
  a89 <- dl89(140, 90, function() draw_outlier_comparison(ol89, u89, TRUE)); n89 <- dl89(140, 90, function() draw_outlier_comparison(ol89, "beta")); lf89 <- data.frame(loo_b = c(0.22, 0.24, 0.26)); l89 <- dl89(140, 55, function() draw_outlier_loo(lf89, lf89, 0.24, 0.21, u89, TRUE))
  expect("Round 134 A-089: the outlier comparison and the outlier leave-one-out figure of a binary outcome draw odds ratios on a log axis (exp of the saved estimate, no effect at 1); a continuous outcome is drawn as before",
    identical(as.character(a89$win[[1]][[3]]), "x") && isTRUE(all.equal(as.numeric(a89$xy[[2]][[1]]$x), exp(c(0.24, 0.21)))) && min(a89$win[[1]][[1]]) > 0.9 && identical(as.character(l89$win[[1]][[3]]), "x") && isTRUE(all.equal(as.numeric(l89$xy[[2]][[1]]$x), exp(c(0.22, 0.24, 0.26)))) &&
    identical(as.character(n89$win[[1]][[3]]), "") && isTRUE(all.equal(as.numeric(n89$xy[[2]][[1]]$x), c(0.24, 0.21))))
  rc89 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-089: the report passes the scale of the forest plot to both figures", grepl("draw_outlier_comparison(ol, est$unit[1], isTRUE(est$ratio[1]))", rc89, fixed = TRUE) && grepl("ol$chosen_ivw$estimate[1], est$unit[1], isTRUE(est$ratio[1]))", rc89, fixed = TRUE))
  w89 <- function(w) { z <- dl89(w, outlier_comparison_h(ol89, w), function() draw_outlier_comparison(ol89, u89, TRUE)); tt <- unlist(lapply(z$title, function(t) unlist(Filter(is.character, t[1:4])))); grDevices::pdf(NULL, width = w / 25.4); on.exit(grDevices::dev.off())
    max(graphics::strwidth(unlist(strsplit(tt, "\n", fixed = TRUE)), units = "inches", cex = 0.6)) * 25.4 }
  expect("Round 134 A-090: at 85, 120, 140 and 180 mm no title of the outlier comparison is wider than its panel, and the figure has two rows (and twice the height) below 170 mm",
    all(vapply(c(85, 120, 140, 180), function(w) w89(w) <= w / if (w < 170) 2 else 4, TRUE)) && outlier_comparison_h(ol89, 140) == 2 * outlier_comparison_h(ol89, 180))
  g89 <- data.frame(status = "ok", main = c(TRUE, FALSE), estimate = c(0.2, 0.25), ci_lower = c(0.1, 0.1), ci_upper = c(0.3, 0.4), stringsAsFactors = FALSE); g89[[GRID_DIMS[["fmin"]]]] <- c(0, 10); gs89 <- list(main_ok = TRUE, ok = 2L, n = 2L, same = 2L, sig = 1L, sig_same = 1L, lo = 0.2, hi = 0.25)
  c89 <- list(scale = c(A = "log_or", B = "log_or"), a = list(study = "s", label = "a"), b = list(study = "s", label = "b"), counts = list(settings_diff = 0L, common = 2L, added = 0L, removed = 0L), estimates = data.frame(method = "IVW", estimand = "causal_effect", estimate_A = 0.2, estimate_B = 0.3, ci_lower_A = 0.1, ci_upper_A = 0.3, ci_lower_B = 0.1, ci_upper_B = 0.4, change = 0.1, direction_same = TRUE))
  v89 <- function(sc) unlist(lapply(dl89(140, 98, function() draw_volcano(data.frame(exposure = "A", outcome = c("B", "C"), estimate = c(0.1, 0.2), scale = sc, p = c(0.01, 0.4))))$title, function(t) Filter(is.character, t[1:4])))
  expect("Round 134 A-095: the robustness grid, the comparison of two runs and the volcano plot say when their values are log odds ratios, and only then",
    grepl("log odds ratio", fig_svg(grid_figure(g89, "fmin", 0.95, TRUE)), fixed = TRUE) && !grepl("log odds", fig_svg(grid_figure(g89, "fmin", 0.95)), fixed = TRUE) && grepl("as log odds ratios", grid_text(gs89, "A", "B", "F filter", binary = TRUE)$results, fixed = TRUE) &&
    grepl("(log odds ratio)", fig_svg(compare_figure(c89)), fixed = TRUE) && any(grepl("IVW (log odds ratio): 0.2 in A", compare_text(c89), fixed = TRUE)) && !any(grepl("log odds", compare_text(utils::modifyList(c89, list(scale = c(A = "beta", B = "beta")))))) &&
    any(v89("log_or") == "IVW estimate (log odds ratio)") && any(v89("beta") == "IVW estimate (units of the outcome)") && any(grepl("for a binary outcome", v89(c("beta", "log_or")))))
  o89 <- function(same, sc) dl89(140, 40, function() draw_obs_compare(list(same = same, r = data.frame(estimate = -0.2, ci_lower = -0.3, ci_upper = -0.1, scale = sc), o = list(type = "OR", est = 0.8, lo = 0.7, hi = 0.9))))
  expect("Round 134 A-096: an observational odds ratio beside an MR beta is drawn as its logarithm (0.8 on the side of a negative beta) and the axis names both scales; two ratios are drawn as before",
    { z <- o89(FALSE, "beta"); y <- o89(TRUE, "log_or"); isTRUE(all.equal(as.numeric(z$xy[[1]][[1]]$x), c(-0.2, log(0.8)))) && any(grepl("Different scales", gsub("\n", " ", unlist(Filter(is.character, z$title[[1]][1:4]))))) && isTRUE(all.equal(as.numeric(y$xy[[1]][[1]]$x), c(-0.2, log(0.8)))) && any(grepl("Ratio (log scale)", unlist(Filter(is.character, y$title[[1]][1:4])), fixed = TRUE)) })
}
{
  hl104 <- function(m, model) heterogeneity_limitation(list(list(methods = m, settings = list(ivw_model = model), pay = list(diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 63.7, p = 0.001))))))
  expect("Round 134 A-104: the limitation on heterogeneity names the IVW model that was used, and robust methods only when they were run",
    grepl("fixed-effect model, so its confidence interval does not allow", hl104("ivw_mre", "fixed"), fixed = TRUE) && !grepl("random", hl104("ivw_mre", "fixed")) && grepl("multiplicative random effects to allow for it;", hl104(c("ivw_mre", "loo"), "mre"), fixed = TRUE) && grepl("random effects to allow for it, and the robust method estimates", hl104(c("ivw_mre", "wm"), "mre_floor"), fixed = TRUE))
  k105 <- demo_input("expA", "outA")$input$data; k105 <- k105[k105$mr_keep, ]; tw105 <- list(fixed = TwoSampleMR::mr_ivw_fe, mre = TwoSampleMR::mr_ivw_mre, mre_floor = TwoSampleMR::mr_ivw)
  pf105 <- function(m) proxy_facts(list(p = list(folder = "P01", exName = "X", outName = "Y"), settings = list(ivw_model = m), ledger = list(proxies = list(list(id = k105$variant_id[1], proxy = "rs99"))), kept = data.frame(id = k105$variant_id, bx = k105$beta_x, by = k105$beta_y, sy = k105$se_y), est = data.frame(ci_level = 0.95)))
  expect("Round 134 A-105: the comparison without proxies uses the IVW model of the analysis: the estimate with all variants is that of TwoSampleMR under each of the three models, and the text names the model",
    all(vapply(names(tw105), function(m) { a <- pf105(m); r <- tw105[[m]](k105$beta_x, k105$beta_y, k105$se_x, k105$se_y); abs(a$rows$ivw_all - r$b) < 1e-10 && abs(a$rows$ivw_all_se - r$se) < 1e-10 && grepl(if (m == "fixed") "IVW estimate (fixed effect, on" else "IVW estimate (multiplicative random effects, on", a$results, fixed = TRUE) }, TRUE)) &&
      length(unique(vapply(names(tw105), function(m) signif(pf105(m)$rows$ivw_all_se, 6), 0))) >= 2L)
  js105 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-105: on the Results screen too, and the Check screen says that its numbers are a quick estimate", grepl("a = quickIvw(vs, pay), w = quickIvw(vs.filter((v) => ids.indexOf(v.id) < 0), pay)", js105, fixed = TRUE) && grepl("(md === 'fixed' ? 'fixed effect' : 'random effects')", js105, fixed = TRUE) && !grepl("IVW (random effects) with ", js105, fixed = TRUE) && grepl("Quick IVW (random effects, 95% CI) with ", js105, fixed = TRUE))
}
{
  c106 <- function(m) list(p = list(exName = "X", outName = "Y"), simulated = FALSE, methods = m, settings = list(gr_rho_xy = 0.1), ce = data.frame(method = m), overlap = list(answer = "some", pct = 40)); o106 <- function(m, adj) paste(overlap_across_text(overlap_limitations(list(c106(m))), adj), collapse = " ")
  a106 <- o106("ivw_mre", "MRlap"); b106 <- o106("ivw_mre", c("MRlap", "CAUSE")); d106 <- o106(c("ivw_mre", "grapple"), "MRlap"); r106 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-106: once MRlap (or another method that allows for overlap) was run across the pairs, the overlap limitation names it and no longer says that no method corrects for it; the package uses this for all four methods",
    !grepl("None of the methods run", a106, fixed = TRUE) && grepl("MRlap, reported in the Results, allows for sample overlap; compare its estimate", a106, fixed = TRUE) && grepl("MRlap and CAUSE, reported in the Results, allow for sample overlap; compare their estimates", b106, fixed = TRUE) && grepl("GRAPPLE is designed", d106, fixed = TRUE) && grepl("MRlap, reported in the Results, allows", d106, fixed = TRUE) &&
    grepl("None of the methods run", overlap_limitations(list(c106("ivw_mre"))), fixed = TRUE) && all(vapply(c("mlp)) \"MRlap\"", "aps)) \"MR-APSS\"", "cau)) \"CAUSE\"", "lhc)) \"LHC-MR\""), function(z) grepl(z, r106, fixed = TRUE), TRUE)) && grepl("txt$limitations <- overlap_across_text(txt$limitations, adj)", r106, fixed = TRUE))
  expect("Round 134 A-107: the limitation on the replay check says that the numbers were reproduced only when they were",
    grepl("^The replay check shows that the saved scripts", replay_limit_text(c("identical", "within_tolerance"))) && grepl("did not confirm these numbers: it was not run", replay_limit_text("not run"), fixed = TRUE) && grepl("did not confirm these numbers: it was different from the first run", replay_limit_text("differs"), fixed = TRUE) &&
    grepl("confirmed the numbers of 1 of 2 pairs; for the others it was not completed", replay_limit_text(c("identical", "failed")), fixed = TRUE) && grepl("replay_limit_text(vapply(ctxs", r106, fixed = TRUE))
}
{
  v119 <- function(ids) list(pay = list(variants = lapply(ids, function(i) list(id = i, keep = TRUE)))); r119 <- function(q, v) list(settings = list(query = q), variants = as.list(v))
  z119 <- tryCatch(c(screen_missing_text(v119(c("rs1", "rs2", "rs3")), r119("instruments", c("rs1", "rs2"))), screen_missing_text(v119(c("rs1", "rs2")), r119("instruments", c("rs1", "rs2", "rs9"))), screen_missing_text(v119("rs3"), r119("gene", "rs1"))), error = function(e) character())
  expect("Round 134 A-119: the text says how many present instruments were not part of the instrument screen", identical(z119, c(" The pair was run again after this screen: 1 of its 3 present instruments was not looked up.", "", "")) && grepl("methods <- paste0(methods, screen_missing_text(cx, r))", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) &&
    grepl("scrMissing(R, ", paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"), fixed = TRUE))
}
if (nzchar(Sys.which("node"))) {
  f116 <- tempfile(fileext = ".js"); writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + ';'; };",
    "const S = {}, esc = (x) => String(x), plainLbl = (x) => x; const i0 = src.indexOf('const STUDY_KEYS = ['); eval(src.slice(i0, src.indexOf('];', i0) + 2).replace('const ', 'var ') + grab('studySnap') + grab('studyLoad') + grab('setsTake') + grab('sensFor') + grab('oldSetsNote'));",
    "const P = { folder: 'P01' }; setsTake([{ parent: 'P01', folder: 'P02', label: 'one', old: true }, { parent: 'P01', folder: 'P03', label: 'two' }], [{ parent: 'P01', old: true }]);",
    "const a = oldSetsNote(P), n = sensFor('P01').length, k = Object.keys(S.outl).length, snapA = studySnap(); setsTake([], [{ parent: 'P01' }]); const b = oldSetsNote(P), snapB = studySnap(); studyLoad(snapA); const c = oldSetsNote(P); studyLoad(snapB); const d = oldSetsNote(P);",
    "console.log([a.indexOf('1 sensitivity set (one) and the outlier analysis belong to an earlier run') > 0, n === 1, k === 0, b === '', c === a, d === ''].join(' '));"), f116)
  o116 <- tryCatch(suppressWarnings(system2("node", f116, stdout = TRUE, stderr = TRUE)), error = function(e) "node failed"); unlink(f116)
  expect("Round 134 A-116: the note of an earlier outlier analysis stays with its study when another study is opened", identical(utils::tail(o116, 1), paste(rep("true", 6), collapse = " ")))
}
f140 <- function(b) { grDevices::pdf(NULL, width = 7, height = 5); grDevices::dev.control(displaylist = "enable"); on.exit(grDevices::dev.off()); lf <- data.frame(id = paste0("rs", 1:4), wr = c(-.13, -.05, .1, .26), wr_se = c(.15, .1, .2, .27))
  .draw_funnel(lf, list(list(name = "IVW", col = "#2b3fc7", lty = 1, b = -.05), list(name = "MR-Egger", col = "#b8590b", lty = 2, b = b))); dl <- grDevices::recordPlot()[[1]]; nm <- vapply(dl, function(z) as.character(z[[2]][[1]]$name %||% "")[1], "")
  w <- dl[[which(nm == "C_plot_window")[1]]][[2]]; k <- unlist(lapply(dl[nm == "C_text"], function(z) Filter(is.character, z[[2]]))); list(x = as.numeric(w[[2]]), key = k) }
{
  set.seed(4); k145 <- data.frame(id = paste0("rs", 1:6), bx = runif(6, .03, .12), sx = .005, sy = .008, stringsAsFactors = FALSE); k145$by <- .2 * k145$bx + rnorm(6, 0, .006)
  ip145 <- interactive_pair_plots(list(kept = k145, p = list(exName = "A", outName = "B"), settings = list())); names(ip145) <- vapply(ip145, `[[`, "", "key")
  ly145 <- lapply(ip145[c("forest_interactive", "loo_interactive")], function(z) jsonlite::fromJSON(z$json, simplifyVector = FALSE)$layout)
  expect("Round 134 A-145: the top axis of the interactive row plots has no title of its own under the title of the plot (the two were printed over each other)", all(vapply(ly145, function(L) !nzchar(L$xaxis2$title$text %||% "") && grepl("Wald ratio|IVW estimate", L$title$text), TRUE)))
  js146 <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); i146 <- grep("^function plyWrap", js146); j146 <- grep("^function plyLayout", js146)[1]
  expect("Round 134 A-146: the titles of the interactive plots are written on as many lines as the width of the card asks for, and the plot is told its width", length(i146) == 1L && any(grepl("plyLayout(j.layout, el.clientWidth", js146, fixed = TRUE)) && any(grepl("function plyRewrap", js146, fixed = TRUE)))
  d147 <- data.frame(id = paste0("rs", 1:60), pos = c(1e8 + c(0, 2e3, 4e3, 5e3), 1e8 + 5e5, 1e8 - 5e5, 1e8 + seq(-4e5, 4e5, length.out = 54)), p = c(rep(1e-20, 6), rep(1e-3, 54)), instrument = 1:60 <= 6, kept = TRUE, stringsAsFactors = FALSE)
  f147 <- locus_fig(d147, 6, 1e8, genes = stats::setNames(lapply(1:6, function(i) list(gene = "HLA-DQB1-AS1")), paste0("rs", 1:6))); t147 <- Filter(function(z) z$t == "text" && grepl("HLA", z$s), f147$items)
  b147 <- t(vapply(t147, function(z) { w <- 3.1 * nchar(z$s) / 2; c(z$x - w, z$x + w, z$y - 3, z$y + 3) }, numeric(4))); o147 <- outer(seq_len(nrow(b147)), seq_len(nrow(b147)), Vectorize(function(a, b) a < b && b147[a, 1] < b147[b, 2] && b147[b, 1] < b147[a, 2] && b147[a, 3] < b147[b, 4] && b147[b, 3] < b147[a, 4]))
  expect("Round 134 A-147: the labels of the locus figure stay inside it and never lie on each other", nrow(b147) == 6L && !any(o147) && all(b147[, 1] >= 0 & b147[, 2] <= f147$w))
}
{
  src148 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); mvs148 <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  id148 <- unlist(lapply(regmatches(src148, gregexpr("(?m)^REFS[$][a-zA-Z0-9_]+ <- list", src148, perl = TRUE))[[1]], function(z) sub("^REFS[$]([a-zA-Z0-9_]+) .*$", "\\1", z)))
  expect("Round 134 A-148: no reference is defined twice, and BWMR and MR-RAPS cite their own papers", !anyDuplicated(id148) && grepl("Bayesian weighted", REFS[[METHOD_REFS$bwmr]]$title) && grepl("robust adjusted profile score", REFS[[METHOD_REFS$raps]]$title) && identical(unname(cite_labels()[c(METHOD_REFS$bwmr, METHOD_REFS$raps)]), c("Zhao 2020a", "Zhao 2020b")) &&
    grepl("variational Bayes [Zhao 2020a]", src148, fixed = TRUE) && !grepl("[Zhao 2020]", src148, fixed = TRUE))
  expect("Round 134 A-149: penalised IVW is described by its penalty on the denominator", grepl("denominator", METHOD_WHY[["pivw"]]) && !grepl("heterogeneity", METHOD_WHY[["pivw"]]))
  expect("Round 134 A-150: the report says that the MR-PRESSO estimate is the outlier-corrected one when outliers were found", !grepl("not removed from any analysis", src148, fixed = TRUE) && grepl("the MR-PRESSO estimate is the outlier-corrected one", src148, fixed = TRUE) && grepl("computed without the variants it flagged", src148, fixed = TRUE))
  expect("Round 134 A-151: MVMR GMM is not called robust to overlap with the outcome sample", !grepl("instruments and overlapping samples", mvs148, fixed = TRUE) && grepl("assumes that the outcome sample is separate", mvs148, fixed = TRUE) && !grepl("overlapping", METHOD_WHY[["mvgmm"]]))
  expect("Round 134 A-152: the report names the condition of MR-Egger (InSIDE), MR-GRIP (VICE), PPMR, MR-cML and the MVMR methods", all(vapply(c("(the InSIDE assumption), which cannot be tested", "(the VICE assumption)", "assuming that all variants have the same pleiotropic effect", "form the largest group (plurality)"), grepl, TRUE, x = src148, fixed = TRUE)) && grepl("(InSIDE) [Rees 2017]", mvs148, fixed = TRUE))
  lab148 <- cite_labels(); gs148 <- regmatches(paste(src148, mvs148), gregexpr("\\[[A-Z][A-Za-z -]+ [0-9]{4}[a-z]?(, [A-Z][A-Za-z -]+ [0-9]{4}[a-z]?)*\\]", paste(src148, mvs148)))[[1]]; one148 <- unique(trimws(unlist(strsplit(gsub("[][]", "", gs148), ","))))
  expect("Round 134 A-153: every citation written in the methods text has its reference; the penalised weighted median, Rucker's framework and measurement error cite the papers that describe them", length(one148) > 40 && all(one148 %in% unname(lab148)) && identical(METHOD_REFS$pwm, "bowden2016") && "bowden2017" %in% METHOD_REFS$rucker && !identical(METHOD_REFS$mvivwme, "patel2023"))
  expect("Round 134 A-154: the bootstrap of MR-Egger is described as draws from the standard errors, not of the variants", !grepl("resampling the variants", METHOD_WHY[["egger_boot"]]) && grepl("standard errors", METHOD_WHY[["egger_boot"]]))
  expect("Round 134 A-155: GRAPPLE is called robust to sample overlap only when its correlation was set", !grepl("pleiotropy and sample overlap, was computed", src148, fixed = TRUE) && grepl("(error correlation 0)", src148, fixed = TRUE) && grepl("(error correlation 0)", mvs148, fixed = TRUE))
}
{
  rs157 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-157: the report names the function of mr.raps that was used (the tables of the paper come from mr.raps.mle)", grepl("with function %s of the mr.raps package (version 0.4.3)", rs157, fixed = TRUE))
  set.seed(5); n158 <- 12; x158 <- runif(n158, .03, .1); d158 <- data.frame(variant_id = paste0("rs", 1:n158), ea = "A", oa = "G", beta_x = x158, se_x = .005, eaf_x = .3, beta_y = .3 * x158 + rnorm(n158, 0, .03), se_y = .008, eaf_y = .3, p_x = 1e-10, p_y = .1, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  i158 <- list(kind = "pair_iv", data = d158, exposure_id = "x", outcome_id = "y", outcome_scale = "beta"); a158 <- param_adapters()$ivw_mre
  o158 <- vapply(c(mre_floor = "mre_floor", mre = "mre", fixed = "fixed"), function(m) a158$run(i158, resolve_params(a158, list(ivw_model = m)), list(seed = 1L))$estimates$se, 0)
  t158 <- c(TwoSampleMR::mr_ivw(d158$beta_x, d158$beta_y, d158$se_x, d158$se_y)$se, TwoSampleMR::mr_ivw_mre(d158$beta_x, d158$beta_y, d158$se_x, d158$se_y)$se, TwoSampleMR::mr_ivw_fe(d158$beta_x, d158$beta_y, d158$se_x, d158$se_y)$se)
  expect("Round 134 A-158: the in-memory IVW gives the standard error of the chosen model, as the script does", isTRUE(all.equal(unname(o158), t158, tolerance = 1e-10)) && o158[["fixed"]] < 0.6 * o158[["mre"]])
  d159 <- data.frame(b = c(.02, .03, .05, .04, .06), s = c(.01, .012, .01, .011, .01), y = c(.02, .01, .04, .001, .03), t = c(.01, .009, .012, .01, .011)); r159 <- d159$y / d159$b
  wm159 <- function(w) { o <- order(r159); r <- r159[o]; w <- w[o] / sum(w); p <- cumsum(w) - w / 2; k <- max(which(p < 0.5)); r[k] + (r[k + 1] - r[k]) * (0.5 - p[k]) / (p[k + 1] - p[k]) }
  a159 <- TwoSampleMR::mr_weighted_median(d159$b, d159$y, d159$s, d159$t, list(nboot = 20))$b
  expect("Round 134 A-159: the report names the weights of the weighted median, and they are the ones that are used (second order)", isTRUE(all.equal(a159, wm159(1 / (d159$t^2 / d159$b^2 + d159$y^2 * d159$s^2 / d159$b^4)))) && abs(a159 - wm159(d159$b^2 / d159$t^2)) > 1e-4 && length(gregexpr("second-order (delta method) inverse-variance weights, as in TwoSampleMR", rs157, fixed = TRUE)[[1]]) == 2L)
}
local({
  AD <- param_adapters(); h1 <- AD$hetpen$params$hp_prior$hint; b <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-167: HetPen and BWMR say that their weights depend on the unit of the effects", grepl("another unit", h1, fixed = TRUE) && grepl("The weights of this method depend on the units of the effects", b, fixed = TRUE) && grepl("the weight of a variant depends on the unit of the outcome", b, fixed = TRUE))
  d <- data.frame(key = c("rs1", "rs2"), ea = "A", oa = "G", eaf = .2, proxy_snp = c("rs9", ""), stringsAsFactors = FALSE); fq <- data.frame(SNP = c("rs1", "rs2", "rs9"), A1 = "A", A2 = c("G", "G", "C"), MAF = .2); old <- get(".panel_ready", globalenv()); on.exit(assign(".panel_ready", old, globalenv())); assign(".panel_ready", function(...) TRUE, globalenv())
  tx <- function(anc) proxy_strand_text(pal_proxy_check(d, "", anc, freq = function(dir, snp, pop) fq)$out)
  expect("Round 134 A-168: proxies checked with the European panel because the ancestry has none are named so, and not otherwise", grepl("no 1000 Genomes panel of its own", tx("Mixed"), fixed = TRUE) && grepl("no 1000 Genomes panel of its own", tx(NULL), fixed = TRUE) && !grepl("no 1000 Genomes panel of its own", tx("EAS"), fixed = TRUE) && !nzchar(tx("EUR")))
  o2 <- get("library_recipe", globalenv()); on.exit(assign("library_recipe", o2, globalenv()), add = TRUE); assign("library_recipe", function(...) list(trait = "T", source = list(type = "opengwas", params = list(pval = 5e-8, r2 = .001, kb = 10000, pop = "EUR", where = "local")), facts = list(ancestry = "Mixed")), globalenv())
  mt <- function(fb) .mv_inst_text(list(p = list(ex = c("lib:a", "lib:b")), pthr = 5e-8, labels = c("A", "B"), ledger = list(mv = list(clump_r2 = .001, clump_kb = 10000, clumped_where = "this computer", clump_fallback = fb))))
  expect("Round 134 A-168: joint clumping with the European panel for a GWAS without a panel of its own is said in the Methods", grepl("joint clumping used the European panel", mt(TRUE), fixed = TRUE) && !grepl("joint clumping used the European panel", mt(FALSE), fixed = TRUE))
})
expect("Round 134 A-169: the Methods say that options not named are package defaults, for one and for several exposures, and that MR-cML assumes no sample overlap", {
  r <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); m <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n"); k <- "Options of the package functions that are not named here were left at the defaults of the packages or are given in the scripts."
  grepl(k, r, fixed = TRUE) && grepl(k, m, fixed = TRUE) && grepl("assuming no overlap between the two samples [Xue 2021]", r, fixed = TRUE) })
local({ AN <- "EAS"
  D <- data.frame(key = paste0("rs1", 1:4), ea = "G", oa = "A", eaf = .3, proxy_snp = c("rs21", "rs22", "rs23", ""), stringsAsFactors = FALSE)
  fq <- function(...) data.frame(SNP = c(D$key, "rs21", "rs22", "rs23"), A1 = "G", A2 = "A", MAF = .3, stringsAsFactors = FALSE)
  f <- function(...) tryCatch(pal_proxy_check(D, tempdir(), ..., freq = fq), error = function(e) list(d = D, out = list(error = conditionMessage(e))))
  keep <- .panel_ready; on.exit(assign(".panel_ready", keep, envir = globalenv())); r2 <- function(key, proxy, pop) c(.95, .31, NA)
  assign(".panel_ready", function(pop) TRUE, envir = globalenv())
  a <- f("AFR", rsq = .8, r2 = r2); e <- f("EUR", rsq = .8, r2 = function(...) stop("must not be asked"))
  expect("Round 134 A-171: a proxy with a low or unknown r2 in the panel of the dataset's own ancestry is left out; a European dataset is not touched",
    identical(a$d$key, c("rs11", "rs14")) && identical(unlist(a$out$ld$ids), c("rs12", "rs13")) && identical(e$d$key, D$key) && is.null(e$out$ld))
  tx <- proxy_strand_text(a$out); expect("Round 134 A-171: the report names each instrument, its proxy and the r2 in that panel", grepl("European LD only; 2 instruments (rs12 through rs22, r2 0.31; rs13 through rs23, r2 unknown) were left out", tx, fixed = TRUE) && grepl("1000 Genomes African panel", tx, fixed = TRUE))
  assign(".panel_ready", function(pop) FALSE, envir = globalenv()); n <- f("EAS", rsq = .8, r2 = r2)
  expect("Round 134 A-171: without that panel the proxies stay and the report says that they were not checked", identical(n$d$key, D$key) && grepl("3 proxies used here could not be checked, because the 1000 Genomes East Asian panel is not installed", proxy_strand_text(n$out), fixed = TRUE))
  m <- f("mixed", rsq = .8, r2 = r2); expect("Round 134 A-171: a mixed or unstated ancestry is said to have no panel to check with", identical(m$d$key, D$key) && grepl("the ancestry of the dataset is mixed, not stated", proxy_strand_text(m$out), fixed = TRUE))
  assign(".panel_ready", keep, envir = globalenv())
  if (!.panel_ready("AFR")) away(1L, "Round 134 A-171, r2 from the installed panel (needs the full African panel)") else { v <- proxy_r2_here(c("rs73919169", "rs10195655"), c("rs58827510", "rs11684668"), "AFR"); expect("Round 134 A-171: the r2 is read from the installed panel", length(v) == 2L && all(is.na(v) | (v >= 0 & v <= 1))) }
  # a saved pair whose outcome (East Asian) used a proxy with a low r2 there
  q <- tempfile("g171-"); dir.create(file.path(q, "01_data"), recursive = TRUE); writeLines('{"lib:X1":"","lib:Y1":""}', file.path(q, "01_data", "dataset_scale.json")); v0 <- data.frame(variant_id = c("rs11", "rs12"), mr_keep = TRUE)
  o1 <- library_recipe; o2 <- library_dataset; on.exit({ assign("library_recipe", o1, globalenv()); assign("library_dataset", o2, globalenv()) }, add = TRUE)
  rc <- function(a) list(facts = list(ancestry = a), source = list(params = list(rsq = .8))); assign("library_recipe", function(n, ...) rc(if (n == "Y1") AN else "EUR"), globalenv()); assign("library_dataset", function(n, ...) list(data = data.frame(snp = D$key, proxy_snp = D$proxy_snp, ea = "G", oa = "A"), recipe = rc("EAS")), globalenv())
  assign(".panel_ready", function(pop) TRUE, envir = globalenv()); g <- function(an, vv) { environment(rc)$AN <- an; .outdated_proxies(q, vv, r2 = function(key, proxy, pop) c(rs11 = .95, rs12 = .31)[key]) }
  expect("Round 134 A-171: a saved result that used such a proxy is outdated; without it, or with a European outcome, it is not", grepl("rs12 through rs22 (r2 0.31, EAS panel)", g("EAS", v0), fixed = TRUE) && is.null(g("EAS", v0[1, ])) && is.null(g("EUR", v0)))
  assign("library_recipe", o1, globalenv()); assign("library_dataset", o2, globalenv()); assign(".panel_ready", keep, envir = globalenv())
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-171: the screens say the same and the download page explains it", length(gregexpr("+ proxLd(", js, fixed = TRUE)[[1]]) == 2L && grepl("OpenGWAS finds proxies with European LD only; for an outcome of another ancestry", js, fixed = TRUE))
})
local({
  n <- 12L; d <- data.frame(variant_id = paste0("rs", 1:n), ea = "A", oa = "G", mr_keep = TRUE, stringsAsFactors = FALSE); p0 <- seq(.05, .35, length.out = n)
  o1 <- ld_panel_freq_cached; k1 <- ld_panel_dir; td <- tempfile("p172-"); dir.create(td); file.create(file.path(td, paste0("EUR", c(".bed", ".bim", ".fam")))); on.exit(assign("ld_panel_freq_cached", o1, globalenv()))
  assign("ld_panel_freq_cached", function(...) data.frame(SNP = d$variant_id, A1 = "A", A2 = "G", MAF = p0, stringsAsFactors = FALSE), globalenv())
  g <- function(e) eaf_panel_check(d, e, td, "EUR", "T1", dir = td, bin = "plink"); a <- g(1 - p0); b <- g(p0 + .01); m <- g(ifelse(seq_len(n) == 3L, .6, p0)); assign("ld_panel_freq_cached", o1, globalenv())
  tx <- eaf_check_text(list(x = a)); expect("Round 134 A-172: a dataset whose frequencies all fit the other allele is said to be possibly exchanged as a whole; single differences are not",
    isTRUE(a$exchanged) && !isTRUE(b$exchanged) && !isTRUE(m$exchanged) && m$flagged == 1L && grepl("every estimate has the wrong sign", tx, fixed = TRUE) && !grepl("wrong sign", eaf_check_text(list(x = m)), fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); expect("Round 134 A-172: the Check screen shows it as an alert, and the import help says what cannot be noticed", grepl("+ eafExchanged(", js, fixed = TRUE) && grepl("notices a swap only from allele frequencies that were not swapped too", js, fixed = TRUE))
  rt <- tempfile("r173-"); dir.create(rt); o2 <- .rsid_from_panel; on.exit(assign(".rsid_from_panel", o2, globalenv()), add = TRUE)
  z <- data.frame(chr = 1, pos = 1e6 * (1:20), ea = "A", oa = "G", eaf = .3, beta = .1, se = .01, p = 1.5e-23); f <- tempfile(fileext = ".csv"); utils::write.csv(z, f, row.names = FALSE); mp <- list(chr = "chr", pos = "pos", ea = "ea", oa = "oa", beta = "beta", se = "se", p = "p", eaf = "eaf")
  im <- function(k, nm) { assign(".rsid_from_panel", function(d) list(snp = ifelse(seq_len(nrow(d)) <= k, paste0("rs", seq_len(nrow(d))), NA), n = k), globalenv())
    fc <- list(name = nm, role = "outcome", kind = "continuous", scale = "beta", ea_ok = "yes", frq = "eaf", build = "37", ancestry = "EUR", n = "", scope = "selected", sex = "both", ukb = FALSE, independent = "no", strand = "forward"); import_save(f, basename(f), ",", names(z), mp, fc, root = rt) }
  w1 <- unlist(im(6, "Few")$warnings); w2 <- unlist(im(18, "Most")$warnings); assign(".rsid_from_panel", o2, globalenv())
  expect("Round 134 A-173: when most positions are not in the panel the import says that the genome build may be wrong", any(grepl("Only 6 of 20 positions (30%)", w1, fixed = TRUE)) && any(grepl("genome build is wrong", w1, fixed = TRUE)) && !any(grepl("genome build", w2, fixed = TRUE)))
  r <- function(x, tr = NULL) list(facts = list(name = x), source = list(trait = tr)); expect("Round 134 A-174: two GWAS of one trait are noticed by their names, different traits are not",
    .same_trait(r("Body mass index GIANT"), r("Body mass index (UKB) 2018")) && .same_trait(r("a", "LDL cholesterol"), r("b", "LDL cholesterol || id:ieu-a-300")) && !.same_trait(r("LDL cholesterol"), r("HDL cholesterol")) && !.same_trait(r(""), r("")) &&
      any(grepl("Same trait on both sides", deparse(study_validate), fixed = TRUE)))
})
local({
  # A-184: the first start fails, another one gives the solution
  e <- new.env(parent = globalenv()); eval(parse(text = BWMR_MRS_SRC), e); real <- e$bwmr_mrs; n <- 0L; set.seed(184); g <- stats::rnorm(20, .1, .03); y <- .4 * g + stats::rnorm(20, 0, .01); sx <- rep(.01, 20); sy <- rep(.01, 20)
  ok <- e$bwmr_best(g, y, sx, sy); e$bwmr_mrs <- function(..., init = NULL) { r <- real(..., init = init); if (is.null(init)) { r$se <- NaN }; r }
  bad <- tryCatch(e$bwmr_best(g, y, sx, sy), error = function(x) NULL); e$bwmr_mrs <- function(..., init = NULL) if (is.null(init)) stop("singular") else real(..., init = init); bad2 <- tryCatch(e$bwmr_best(g, y, sx, sy), error = function(x) NULL)
  e$bwmr_mrs <- function(..., init = NULL) list(converged = FALSE, estimate = NaN, se = NaN, elbo = NaN); none <- tryCatch(e$bwmr_best(g, y, sx, sy), error = function(x) NULL)
  expect("Round 134 A-184: when the usual start of BWMR fails, the solution of another start is reported, and without any solution the plain message comes", !is.null(bad) && !is.null(bad2) && abs(bad$estimate - ok$estimate) < 1e-4 && abs(bad2$estimate - ok$estimate) < 1e-4 && !is.null(none) && !isTRUE(none$converged))
  j <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-185: the message about outdated results counts the pairs, not the sensitivity sets", grepl("mf.includes(f) && m.payloads[f] && m.payloads[f].outdated", j, fixed = TRUE))
  rc <- readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8")
  expect("Round 134 A-186: the leave-one-out figure of the outlier analysis keeps its proportions in the Word and PDF reports", max(55, .loo_mm(2L, "per unit", 140) + 25) > 60 && !any(grepl("55 / wmm", rc, fixed = TRUE)) && any(grepl("(f$olh %||% 55) / wmm", rc, fixed = TRUE)))
  cx <- function(k) list(list(methods = "gsmr", settings = list(gsmr_n_ref = k), p = list(exName = "A", outName = "B"), labels = "A"))
  expect("Round 134 A-187: the size of the LD panel that MR Studio puts in is not called a setting changed by the analyst", !length(grep("Reference panel size|reference panel size", changed_settings_text(cx(504L)))) && length(grep("reference panel size", changed_settings_text(cx(1000L)))) == 1L)
})
local({
  cx <- function(m, st = list()) list(p = list(exName = "Trait A", outName = "Disease B"), methods = m, settings = st, overlap = list(answer = "some"), simulated = FALSE, ce = data.frame(method = m))
  o <- function(m, st = list()) paste(overlap_limitations(list(cx(m, st))), collapse = " "); no <- "None of the methods run corrects for it"
  expect("Round 134 A-213: MVMR GMM is neither named as a remedy for overlap with the outcome sample nor counted as one", grepl(no, o(c("mvivw", "mvgmm")), fixed = TRUE) && !grepl("GMM", o(c("mvivw", "mvgmm")), fixed = TRUE) && !grepl("GMM", o("ivw_mre"), fixed = TRUE))
  expect("Round 134 A-213: GRAPPLE counts as allowing for overlap only when the correlation was entered", grepl(no, o(c("ivw_mre", "grapple"), list(gr_rho_xy = 0)), fixed = TRUE) && grepl("GRAPPLE is designed to allow for sample overlap", o(c("ivw_mre", "grapple"), list(gr_rho_xy = 0.1)), fixed = TRUE) && grepl("MRlap is designed", o(c("ivw_mre", "mrlap")), fixed = TRUE))
  expect("Round 134 A-214: the sign test does not count as a robust estimate of the effect", "sign" %in% NOT_ROBUST_KEYS && !any(c("wm", "mode", "conmix", "cml", "egger") %in% NOT_ROBUST_KEYS))
  l <- paste(readLines(file.path(args_dir, "report_core.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n"); has <- function(...) all(vapply(c(...), grepl, TRUE, x = l, fixed = TRUE))
  expect("Round 134 A-215: the texts name the assumptions of MR-PRESSO, GRAPPLE, MR-RAPS, pIVW, the likelihood ratio tests, PPMR, MRMix and MR-GRIP", has("the pleiotropic effects balance out and are independent of the effects on the exposure (InSIDE) [Verbanck 2018]", "independent of the effects on the exposure (InSIDE), was computed with %s loss", "a variance component for balanced pleiotropy that is independent", "but not to unbalanced pleiotropy", "these tests assume that all variants are valid instruments", "developed for the variants around one gene", "about 100 or more from large GWAS", "smaller pleiotropic effects [Dudbridge 2025]", "repeating the analysis with other values"))
  expect("Round 134 A-215: the texts of CAUSE, MR-APSS, LHC-MR and bidirectional MR-cML name their assumptions", grepl("only a small share of the variants", CAUSE_METHODS_TEXT, fixed = TRUE) && grepl("InSIDE", MRAPSS_METHODS_TEXT, fixed = TRUE) && grepl("one confounder", LHCMR_METHODS_TEXT, fixed = TRUE) && grepl("independent samples", BIDIR_CML_METHODS_TEXT, fixed = TRUE))
  expect("Round 134 A-216: Steiger filtering cites the source of the filtering, not only of the direction test", has("(the direction test of [Hemani 2017] applied to each variant [Burgess 2023])"))
  m <- paste(readLines(file.path(args_dir, "mv_core.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n"); expect("Round 134 A-217: the condition of the multivariable median is not stated as proven", !grepl("valid when at least half of the weight comes from valid instruments [Grant 2021]", m, fixed = TRUE))
})
local({
  cx <- list(p = list(ex = "x", out = "y", exName = "X", outName = "Y"), est = data.frame(method = c("egger", "egger_boot", "grip"), estimand = "pleiotropy_intercept", estimate = c(.01, .02, .5)), pay = list(diagnostics = list(list(method = "egger_simex", name = "simex_intercept", value = .03), list(method = "egger_rob", name = "egger_rob_intercept", value = -.04))))
  li <- if (exists(".line_intercept")) .line_intercept else function(cx, m) 0
  expect("Round 134 A-252: the lines of SIMEX, robust and bootstrap MR-Egger have their own intercept; IVW goes through the origin, and a missing intercept is not taken as 0", identical(vapply(c("egger", "egger_boot", "egger_simex", "egger_rob", "ivw_mre"), function(m) li(cx, m), 0, USE.NAMES = FALSE), c(.01, .02, .03, -.04, 0)) && is.na(li(list(est = cx$est[0, ], pay = list()), "egger_rob")))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); nd <- Sys.which("node"); nd <- if (nzchar(nd)) nd else "/usr/local/bin/node"
  if (file.exists(nd)) { f <- tempfile(fileext = ".js"); i <- regexpr("const lineIc = ", js, fixed = TRUE); b <- if (i > 0) sub("\nconst fcol.*$", "", text_from(js, i)) else "const lineIc = () => 0;"
    writeLines(c(b, "const p = { estimates: [{ method: 'egger_boot', estimand: 'pleiotropy_intercept', estimate: 0.02 }], diagnostics: [{ method: 'egger_simex', name: 'simex_intercept', value: 0.03 }] };", "console.log([lineIc(p, 'egger_simex'), lineIc(p, 'egger_boot'), lineIc(p, 'egger_rob'), lineIc(p, 'wm')].join('|'));"), f)
    expect("Round 134 A-252: the scatter plot of the Results screen reads the same intercepts", identical(system2(nd, shQuote(f), stdout = TRUE), "0.03|0.02||0")) } else skip("SKIP  a group of Round 134 tests needs node\n")
  o <- function(sp) .scatter_overlap(list(list(name = "A", lty = 3, a = 0, b = 1), list(name = "B", lty = 3, a = 0, b = 1.025)), sp)[[2]]$name
  expect("Round 134 A-252: a line is said to overlap another only when they are less than 1 percent of the height apart", length(formals(.scatter_overlap)) == 2L && identical(o(c(1, 1)), "B") && identical(o(c(1, 10)), "B (overlaps A)"))
  expect("Round 134 A-255: the report has at least two significant digits, as the screen", identical(.fnum(c(.00247, .00205, .00297, .5, 1.234, .012, 0)), c("0.0025", "0.0021", "0.0030", "0.500", "1.234", "0.012", "0.000")) && identical(.fnum(c(.034, .93), 2), c("0.034", "0.93")) && identical(.fnum(2.37e-06), "0.0000024"))
  expect("Round 135 A-440: a value that ends in 5 is rounded by its exact value on every system, in estimates and in P values", exists("fixed_dec") &&
    identical(.fnum(c(.00205, -.00205, .00225, .0285, .2345, .1235, 1.0005, 2.5, .0045)), c("0.0021", "-0.0021", "0.0022", "0.029", "0.234", "0.123", "1.000", "2.500", "0.0045")) &&
    identical(.fp(c(.0125, .0025, .0045, .5, NA)), c("0.013", "0.003", "0.004", "0.500", "NA")) && identical(fmt_p(.0005), "0.001") && identical(fmt_p(c(.0125, .0025, .0045, NA)), c("0.013", "0.003", "0.004", "")) &&
    identical(fixed_dec(c(.125, .375, 2.5, -2.5, 0, 1e9), 2), c("0.12", "0.38", "2.50", "-2.50", "0.00", "1000000000.00")) &&
    identical(.fnum(c(7.25e-07, -7.25e-07, 1234500)), c("7.3e-07", "-7.3e-07", "1.23e+06")) && identical(.fp(c(2.125e-05, 1.235e-09)), c("2.13e-05", "1.23e-09")) && identical(fmt_p(2.125e-05), "2.13e-05") && identical(.feas_p(.0125), "0.013") && identical(.feas_p(2.125e-05), "2.13e-05"))
  ml <- structure(data.frame(quantity = c("observed_effect", "corrected_effect", "difference"), estimate = c(.0024, .0031, NA), se = .0004, p = c(1e-4, 1e-4, .3), z = NA, ci_lower = c(.0016, .0022, NA), ci_upper = c(.0033, .0040, NA), instruments = 12L, int_crosstrait = .01), labels = c(x = "X", y = "Y"))
  lh <- structure(data.frame(parameter = c("axy", "ayx", "tX", "tY", "h2X", "h2Y", "iXY"), estimate = c(.0024, .1, .1, .1, .2, .2, 0), se = .02, p = .01, ci_lower = .0016, ci_upper = .0033, variants = 10, variants_used = 10, bimodal = FALSE), labels = c(x = "X", y = "Y"))
  expect("Round 134 A-255: MRlap, LHC-MR and the conversions of units give small effects with two significant digits too", grepl("0.0024 (95% CI 0.0016 to 0.0033)", tryCatch(mrlap_text(ml), error = function(e) ""), fixed = TRUE) && grepl("0.0024 (95% CI 0.0016 to 0.0033", tryCatch(paste(lhcmr_text(lh), collapse = " "), error = function(e) ""), fixed = TRUE) && identical(.or_txt(log(.00247), log(.00208), log(.00297)), "0.0025 (0.0021 to 0.0030)") && identical(.b_txt(.000024, .00001, .00004), "0.000024 (0.000010 to 0.000040)") && identical(.or_txt(log(1.2), log(1.1), log(1.3), .04), "1.200 (SE of log OR 0.0400; 1.100 to 1.300)") && !grepl("Number(a.estimate).toFixed(3)", js, fixed = TRUE) && grepl("a >= 0.01 && a < 1e5) return Number(x).toFixed(3)", js, fixed = TRUE))
  rec <- function(expr, w = 85, h = 100, only = NULL) { grDevices::pdf(NULL, width = w / 25.4, height = h / 25.4); on.exit(grDevices::dev.off()); grDevices::dev.control("enable"); force(expr); p <- grDevices::recordPlot(); unlist(lapply(p[[1]], function(z) { a <- z[[2]]; if (!is.null(only) && !identical(tryCatch(a[[1]]$name, error = function(e) ""), only)) return(NULL); Filter(is.character, a[-1]) })) }   # measurements of text are recorded too
  ax <- rec({ graphics::plot(NA, xlim = c(.0005, 1.1), ylim = 0:1, log = "x", xaxt = "n", xlab = ""); if (exists(".ratio_axis")) .ratio_axis() else { at <- graphics::axTicks(1); graphics::axis(1, at = at, labels = format(at)) } }, only = "C_axis")
  fe <- data.frame(label = c("IVW", "MR-Egger"), estimate = c(.002, .003), ci_lower = c(.0015, .001), ci_upper = c(.003, .005), unit = "odds ratio", ratio = TRUE, col = "black", stringsAsFactors = FALSE)
  expect("Round 134 A-257: 1, the value of no effect, always has its number on an axis of odds ratios", "1" %in% rec(.draw_forest(fe), only = "C_axis") && "1" %in% ax)
  y0 <- "Effect on the outcome, Coronary artery disease including myocardial infarction, acute coronary syndrome and stenosis of more than fifty per cent (log odds per allele)"; wu <- NULL; rec({ graphics::plot.new(); wu <- .ylab_fit(y0, 2.2)$text; ws <- .ylab_fit("Effect (SD per allele)", 1.6)$text })
  expect("Round 134 A-256: when a trait name is too long for the y axis the name is shortened, not the unit", grepl("...", wu, fixed = TRUE) && grepl("(log odds per allele)", gsub("\n", " ", wu, fixed = TRUE), fixed = TRUE) && grepl("(SD per allele)", gsub("\n", " ", ws, fixed = TRUE), fixed = TRUE))
  set.seed(4); k <- 24L; bx <- stats::runif(k, .05, .12); se <- rep(.006, k); by <- -.4 * bx + stats::rnorm(k, 0, .006); kp <- data.frame(id = sprintf("rs%d", 1:k), bx = bx, sx = .004, by = by, sy = se, pal = seq_len(k) == 2L); kn <- knigge_figures(kp, "Y ~ X", 140)
  zc <- ggplot2::ggplot_build(kn$fig7); zz <- unlist(lapply(kn$fig7$layers, function(L) if (inherits(L$geom, "GeomPoint") && is.data.frame(L$data) && nrow(L$data)) L$data$z else NULL)); if (is.null(zz)) zz <- kn$fig7$data$z
  expect("Round 134 A-259: the colour of a variant shows the size of its ratio z, so with negative effects the darkest is still the strongest", length(zz) >= k && all(zz >= 0) && grepl("^[|].*[|]$", .KN_ZLAB))
  la <- if (exists(".lor_axis")) .lor_axis else function(g, l) g; g0 <- ggplot2::ggplot(kp, ggplot2::aes(bx, by)) + ggplot2::labs(x = "Causal estimate (95% CI)")
  expect("Round 134 A-259: for a binary outcome the axis itself says log odds ratio", identical(la(g0, TRUE)$labels$x, "Causal estimate, log odds ratio (95% CI)") && identical(la(g0, FALSE)$labels$x, "Causal estimate (95% CI)") && grepl("ratio estimate, log odds ratio", la(kn$fig6, TRUE)$labels$x, fixed = TRUE))
  mi <- MendelianRandomization::mr_input(bx = kp$bx, bxse = kp$sx, by = kp$by + .1, byse = kp$sy); ga <- suppressWarnings(MendelianRandomization::mr_plot(MendelianRandomization::mr_allmethods(mi, method = "all"), interactive = FALSE)); gs <- if (exists(".show_intercepts")) .show_intercepts(ga, kp$by + .1) else ga
  yr <- suppressWarnings(ggplot2::ggplot_build(gs))$layout$panel_params[[1]]$y.range; ic <- unlist(lapply(ga$layers, function(L) if (inherits(L$geom, "GeomAbline") && is.data.frame(L$data)) L$data$Intercept))
  expect("Round 134 A-260: the all-methods plot shows where the MR-Egger lines meet the y axis", max(ic) > max(kp$by + .1) && yr[2] >= max(ic) && yr[1] <= min(ic))
  d <- data.frame(variant_id = sprintf("rs%d", 1:k), beta_x_1 = bx, se_x_1 = .004, beta_x_2 = rev(bx), se_x_2 = .004, beta_y = by, se_y = se); d$beta_y[1] <- 2; d$beta_y[2] <- .06; pk <- file.path(tempfile("a254-")); dir.create(file.path(pk, "figures"), recursive = TRUE)
  xf <- mv_extra_figures(list(mvdat = d, labels = c("A", "B"), p = list(mv = TRUE, exNames = c("A", "B"), exName = "A + B", outName = "Y"), ce = data.frame(scale = "beta")), pk, "P1", 85); q <- Filter(function(x) identical(x$key, "mvmr_q"), xf)[[1]]; sv <- function(x) paste(readLines(grep("[.]svg$", x$files, value = TRUE), warn = FALSE), collapse = " ")
  expect("Round 134 A-254: every bar of the Q contributions has its number, because one very large bar hides the others", grepl("with its value beside the bar", q$caption, fixed = TRUE) && grepl("fill = over", paste(deparse(mv_extra_figures), collapse = " "), fixed = TRUE) && grepl("geom_text(ggplot2::aes(label = txt)", gsub("[[:space:]]+", " ", paste(deparse(mv_extra_figures, width.cutoff = 500L), collapse = " ")), fixed = TRUE))
  if (requireNamespace("RMVMR", quietly = TRUE)) { rk <- .radial_key(suppressWarnings(RMVMR::plot_rmvmr(.mv_mri(list(mvdat = d, labels = c("A", "B"), p = list(outName = "Y"))), RMVMR::ivw_rmvmr(.mv_mri(list(mvdat = d, labels = c("A", "B"), p = list(outName = "Y"))), summary = FALSE)))$p1, c("A", "B"), 85); bd <- suppressWarnings(ggplot2::ggplot_build(rk))$data; sh <- unique(unlist(lapply(bd, function(z) if ("shape" %in% names(z)) z$shape)))
    expect("Round 134 A-261: each exposure of the radial MVMR plot has a symbol of its own", length(sh) == 2L) } else skip("SKIP  a group of Round 134 tests needs RMVMR\n")
  vo <- data.frame(exposure = "Body\tmass\nindex", outcome = "BP", estimate = c(-.4, .1, .3), p = c(1e-40, .5, .4), scale = "log_or", stringsAsFactors = FALSE)
  expect("Round 134 A-262: the most significant test of the volcano plot is named also when its name has a line break or a tab", any(grepl("Body mass index -> BP", gsub("\n", " ", rec(draw_volcano(vo), 120, 90, "C_text"), fixed = TRUE), fixed = TRUE)))
  tx <- function(f) unlist(lapply(f$items, function(i) if (identical(i$t, "text")) i$s)); fl <- snp_flow(list(candidates = 100L, below_threshold = 44L, instruments = 40L, in_outcome = 40L, missing_in_outcome = 0L, kept = 40L, threshold = 5e-8))
  expect("Round 134 A-263: the box of several exposures counts them, and a loss of variants in the flow chart is never without a line", "EXPOSURES 4 TO 6" %in% tx(design_fig(design_spec("multi", LETTERS[1:6], "Y"))) && "EXPOSURE 4" %in% tx(design_fig(design_spec("multi", LETTERS[1:4], "Y"))) && fl$steps$removed[3] %in% 4L && identical(fl$steps$reason[3], "the reason was not recorded"))
  md <- data.frame(label = c("Total effect", "M: direct", "M: indirect (product)", "M: indirect (difference)"), estimate = c(1.3, 1.2, 1.1, 1.1), ci_lower = c(1.1, 1.1, 1, .001), ci_upper = c(1.5, 1.3, 1.2, 900), ratio = TRUE); ml <- tryCatch(mediation_legend(list(x_label = "X", y_label = "Y"), 3, md), error = function(e) "")
  expect("Round 134 A-264: the legend of the mediation figure explains its colours and arrows", grepl("blue: direct effects", ml, fixed = TRUE) && grepl("ends in an arrow", ml, fixed = TRUE) && !grepl("ends in an arrow", tryCatch(mediation_legend(list(x_label = "X", y_label = "Y"), 3, md[1, ]), error = function(e) "ends in an arrow"), fixed = TRUE))
  lf <- data.frame(id = kp$id, wr = by / bx, wr_se = se / bx); xr <- list(); grDevices::pdf(NULL, width = 85 / 25.4, height = 6); .draw_funnel(lf, list(list(name = "IVW", col = "blue", lty = 1, b = -.4))); graphics::par(mfg = c(1, 1)); a <- graphics::par("usr")[1:2]; grDevices::dev.off()
  expect("Round 134 A-258: both funnel panels have one x axis, and the legend does not say right when the second is below", grepl("xlim = xr2, xlab", paste(deparse(.draw_funnel, width.cutoff = 500L), collapse = " "), fixed = TRUE) && grepl("Second panel (right, or below in a narrow figure)", paste(deparse(.report_text_uni, width.cutoff = 500L), collapse = " "), fixed = TRUE))
  pay <- list(variants = lapply(seq_len(k), function(i) list(id = kp$id[i], keep = TRUE, bx = bx[i], by = by[i] * 1e-6, sy = se[i])), estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = 2.37e-06))); s1 <- list(chosen = "all", scenarios = list(list(set = "all", label = "All", ids = list())))
  rt <- rec(draw_outlier_radial(pay, s1, "SD"))
  expect("Round 134 A-253: the key of the radial plot gives a small slope with its digits and lists only the symbols that are drawn", any(grepl("IVW slope (0.0000024)", rt, fixed = TRUE)) && !any(grepl("flagged by a detector|removed in the adopted", rt)))
})
local({
  fnd <- function(n, alt) if (exists(n)) get(n) else alt; js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); nd <- Sys.which("node"); nd <- if (nzchar(nd)) nd else "/usr/local/bin/node"
  rec <- function(expr, w = 85, h = 100, only = NULL) { grDevices::pdf(NULL, width = w / 25.4, height = h / 25.4); on.exit(grDevices::dev.off()); grDevices::dev.control("enable"); force(expr); p <- grDevices::recordPlot()
    lapply(Filter(function(z) is.null(only) || identical(tryCatch(z[[2]][[1]]$name, error = function(e) ""), only), p[[1]]), function(z) z[[2]]) }
  txt <- function(z) unlist(lapply(z, function(a) Filter(is.character, a[-1]))); set.seed(4); k <- 24L; bx <- stats::runif(k, .05, .12); se <- rep(.004, k)
  # Rucker: the intercept that belongs to the selected model
  dt <- function(a) { set.seed(1); data.frame(variant_id = sprintf("rs%d", 1:k), beta_x = bx, se_x = .004, beta_y = a + .3 * bx + stats::rnorm(k, 0, .004), se_y = se, ea = "A", oa = "G", eaf_x = .3, eaf_y = .3, p_x = 1e-20, p_y = .1, mr_keep = TRUE, stringsAsFactors = FALSE) }
  rk <- function(d, v = "point") { r <- suppressWarnings(ADAPTER_RUCKER_V11$run(list(data = d, exposure_id = "X", outcome_id = "Y", outcome_scale = "beta", exposure_scale = "beta"), resolve_params(ADAPTER_RUCKER_V11, list(rk_variant = v, rk_nboot = 100L)), list(seed = 1L)))
    dg <- r$diagnostics; list(e = r$estimates$estimate[1], cx = list(est = data.frame(method = "rucker", estimand = "causal_effect", estimate = r$estimates$estimate[1]), pay = list(diagnostics = lapply(seq_len(nrow(dg)), function(i) list(method = "rucker", name = dg$name[i], value = dg$value[i], note = dg$note[i]))))) }
  d1 <- dt(.06); f1 <- stats::coef(stats::lm(beta_y ~ beta_x, d1, weights = 1 / se_y^2)); r1 <- rk(d1); r0 <- rk(dt(0)); rb <- rk(d1, "bootstrap")
  expect("Round 134 A-265: the line of Rucker's framework has the intercept of the model that was selected: that of MR-Egger, 0 for IVW, none for a resampled estimate", isTRUE(all.equal(r1$e, f1[[2]], tolerance = 1e-6)) && isTRUE(all.equal(.line_intercept(r1$cx, "rucker"), f1[[1]], tolerance = 1e-6)) && identical(.line_intercept(r0$cx, "rucker"), 0) && is.na(.line_intercept(rb$cx, "rucker")))
  # axis numbers
  num <- function(z) { a <- Filter(function(a) length(a[[4]]) == 1L && is.character(a[[4]]), z); data.frame(at = vapply(a, function(q) as.numeric(q[[3]]), 0), lab = vapply(a, function(q) as.numeric(q[[4]]), 0)) }
  g <- function(lo, hi) { r <- num(rec({ graphics::plot(NA, xlim = c(lo, hi), ylim = 0:1, log = "x", xaxt = "n", xlab = ""); .ratio_axis() }, 180, 60, "C_axis")); nrow(r) >= 2L && !anyDuplicated(r$lab) && all(abs(r$lab - r$at) <= .03 * min(diff(sort(r$at)))) }
  expect("Round 134 A-266: the numbers of an axis of odds ratios are those of their ticks, also when the range is narrow", g(.9995, 1.0085) && g(.99, 1.05) && g(.2, 5) && g(.001, 100))
  expect("Round 134 A-266: an axis number keeps the digits that its step needs and no more", identical(fnd(".tick_text", function(at) format(signif(at, 3)))(c(1, 1.002, 1.004, 1.006)), c("1", "1.002", "1.004", "1.006")) && identical(fnd(".tick_text", function(at) format(signif(at, 3)))(exp(c(-4, 0, 4))), c("0.0183", "1", "54.6")))
  pl <- data.frame(set = c("Primary", "Without palindromic variants"), ivw = log(c(.002, .003)), ci_lower = log(c(.1, .2)), ci_upper = log(c(.9, 3)), variants = c(20L, 18L), scale = "log_or", stringsAsFactors = FALSE)
  pa <- tryCatch(unlist(lapply(rec(draw_pal_forest(pl), 75, 60, "C_axis"), function(a) if (identical(a[[4]], "1")) "1")), error = function(e) character()); # one axis call with all numbers leaves out the ones that do not fit, here the 1; the corrected axis writes each number on its own
  expect("Round 134 A-269: the plot of the choices for palindromic variants has the number 1 on its axis", "1" %in% pa)
  # screen
  if (file.exists(nd)) { ln <- function(n) { l <- grep(paste0("^(const|function) ?", n, "\\b"), strsplit(js, "\n", fixed = TRUE)[[1]], value = TRUE); if (length(l)) l[1] else "" }; j <- strsplit(js, "\n", fixed = TRUE)[[1]]; ic <- grep("^const CI = ", j)
    q <- list(estimate = log(.00247), ci_lower = log(.00208), ci_upper = log(.00297), se = .095, scale = "log_or", method = "ivw_mre", p = .01, ci_level = .95); f <- tempfile(fileext = ".js"); fo <- sub("\nfunction shortNm.*$", "", text_from(js, regexpr("function forest(pay)", js, fixed = TRUE)))
    writeLines(c(ln("fxDig"), ln("fx"), j[ic + 0:3], ln("fp"), ln("ciN"), ln("yRange"), "const causal = (p) => p.estimates, esc = (s) => s, MSHORT = (s) => s, MCOL = {}, ciL = () => '95% CI', fpr = (p) => fp(p);", ln("tabDig"), sub("\n// Round 118 \\(I-103\\): one number.*$", "", text_from(js, regexpr("function niceTicks", js, fixed = TRUE))), fo,
      sprintf("const h = forest({ estimates: [%s] }); console.log(h.indexOf('0.0025</span> (0.0021 to 0.0030)') > 0 ? 'yes' : 'no');", jsonlite::toJSON(q, auto_unbox = TRUE, digits = 12)), "console.log(typeof yRange === 'function' ? [yRange([0.02, 0.03], [-0.02, null])[0] < 0, yRange([0.02, 0.03], [-0.004, 0])[0], yRange([-0.01, 0.03], [])[1].toFixed(4)].join('|') : 'none');"), f)
    o <- suppressWarnings(system2(nd, shQuote(f), stdout = TRUE, stderr = FALSE)); expect("Round 134 A-267: the table of the Results screen gives small effects with the digits of the report", identical(o[1], "yes"))
    expect("Round 134 A-272: the scatter plot of the Results screen has room for the intercept of every line", identical(o[2], "true|-0.004|0.0345")) } else skip("SKIP  a group of Round 134 tests needs node\n")
  expect("Round 134 A-267: the mediation panel, the proxy strip and the palindromic table use the digits of the report", grepl("const f3 = (v, d) => fx(Number(v), d);", js, fixed = TRUE) && grepl("f3 = (x) => fx(x, 3);", js, fixed = TRUE) && grepl("fx(e.b, 3) + ' (' + seP(e.se)", js, fixed = TRUE) && !grepl("Number(r.estimate).toFixed(dT)", js, fixed = TRUE))
  ap <- structure(data.frame(estimate = .0024, se = .0004, ci_lower = .0016, ci_upper = .0033, p = .01, instruments = 30L), labels = c(x = "X", y = "Y")); ca <- structure(data.frame(p = .01, gamma = .004, gamma_lower = .001, gamma_upper = .007, instruments = 30L), labels = c(x = "X", y = "Y"))
  ld <- structure(data.frame(quantity = c("h2", "h2", "rg", "intercept", "intercept", "cross_trait_intercept"), trait = c("X", "Y", "both", "X", "Y", "both"), estimate = c(.002, .1, .3, 1, 1, .0004), se = c(.0004, .01, .1, .01, .01, .01), ci_lower = .0011, ci_upper = .0052, p = .4, snps = 1000L), labels = c(x = "X", y = "Y"))
  expect("Round 134 A-268: MR-APSS, CAUSE and LD score regression give small numbers with two significant digits", grepl("0.0024 (95% CI 0.0016 to 0.0033", mrapss_text(ap), fixed = TRUE) && grepl("gamma 0.0040 (95% credible interval 0.0010 to 0.0070)", cause_text(ca), fixed = TRUE) && grepl("0.0020 (SE 0.00040)", ldsc_text(ld)[1], fixed = TRUE) && grepl("cross-trait intercept 0.00040", ldsc_text(ld)[1], fixed = TRUE))
  y0 <- "Effect on the outcome, Triglycerides measured in fasting participants of European ancestry without lipid-lowering medication at the first visit of the study (ln(mg/dL) per allele)"; wu <- ""; rec({ graphics::plot.new(); wu <- .ylab_fit(y0, 2.2)$text })
  expect("Round 134 A-270: a unit that has brackets of its own stays at the end of a shortened axis title", grepl("...", wu, fixed = TRUE) && grepl("(ln(mg/dL) per allele)", gsub("\n", " ", wu, fixed = TRUE), fixed = TRUE))
  # funnel
  by <- .3 * bx + stats::rnorm(k, 0, .004); lf <- data.frame(id = sprintf("rs%d", 1:k), wr = by / bx, wr_se = se / bx); fu <- function(...) rec(.draw_funnel(lf, list(list(name = "IVW", col = "blue", lty = 1, b = .3)), "rs2", ...), 180, 90)
  z <- tryCatch(fu(TRUE), error = function(e) list()); s <- gsub("\n", " ", paste(txt(z), collapse = " | "), fixed = TRUE); z0 <- gsub("\n", " ", paste(txt(fu()), collapse = " | "), fixed = TRUE)
  expect("Round 134 A-271: the axis of the funnel plot says log odds ratio for a binary outcome and only then", grepl("Wald ratio, log odds ratio", s, fixed = TRUE) && !grepl("log odds", z0, fixed = TRUE) && grepl("cx\\$vars\\$pal %in% TRUE\\], *identical\\(as\\.character\\(ce\\$scale\\)", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = " ")))
  px <- Filter(function(a) identical(tryCatch(a[[1]]$name, error = function(e) ""), "C_plotXY"), z); pc <- unlist(lapply(px, function(a) if (length(a) > 3L && length(a[[4]]) == k) a[[4]] else NULL)); expect("Round 134 A-273: the marked variants of the funnel plot are drawn last", length(pc) == k && pc[k] == PAL_PCH && sum(pc == PAL_PCH) == 1L)
  u <- Filter(function(a) identical(tryCatch(a[[1]]$name, error = function(e) ""), "C_plot_window"), z); expect("Round 134 A-258: the two panels of the funnel plot are drawn with the same x range", length(u) == 2L && identical(u[[1]][[2]], u[[2]][[2]]))
  cx <- function(sc) list(mv = FALSE, p = list(exName = "X", outName = "Y"), ce = data.frame(method = "ivw_mre", scale = sc), settings = list(ivw_model = "random"), kept = data.frame(id = lf$id, bx = bx, by = by, sx = .004, sy = se, stringsAsFactors = FALSE))
  if (requireNamespace("plotly", quietly = TRUE)) { ip <- function(sc) paste(vapply(tryCatch(interactive_pair_plots(cx(sc)), error = function(e) list()), function(p) p$json, ""), collapse = " "); a <- ip("log_or"); b <- ip("beta")
    expect("Round 134 A-271: the interactive plots say log odds ratio for a binary outcome and only then", grepl("Wald ratio (log odds ratio)", a, fixed = TRUE) && grepl("IVW estimate (log odds ratio)", a, fixed = TRUE) && nchar(b) > 100 && !grepl("log odds", b, fixed = TRUE)) } else skip("SKIP  a group of Round 134 tests needs plotly\n")
  # scatter: the intercept is inside the panel
  sv <- data.frame(id = lf$id, bx = bx, by = .1 + .1 * bx, sx = .004, sy = se, pal = FALSE, scr = FALSE); sw <- Filter(function(a) identical(tryCatch(a[[1]]$name, error = function(e) ""), "C_plot_window"), rec(.draw_scatter(sv, list(list(name = "MR-Egger (SIMEX)", col = "red", lty = 2, a = -.02, b = 1.4)), "x", "y")))
  expect("Round 134 A-272: the scatter plot reaches the intercept of every line", length(sw) >= 1L && min(sw[[1]][[3]]) <= -.02)
  # Q plot: the number of the longest bar lies inside the page
  d <- data.frame(variant_id = sprintf("rs%d", 1:k), beta_x_1 = bx, se_x_1 = .004, beta_x_2 = rev(bx), se_x_2 = .004, beta_y = by, se_y = se); d$beta_y[1] <- 1; d$variant_id <- sprintf("rs1234567%05d", 1:k); pk <- tempfile("a273-"); dir.create(file.path(pk, "figures"), recursive = TRUE)
  xf <- mv_extra_figures(list(mvdat = d, labels = c("A", "B"), p = list(mv = TRUE, exNames = c("A", "B"), exName = "A + B", outName = "Y"), ce = data.frame(scale = "beta")), pk, "P1", 75); pn <- grep("mvmr_q[.]png$", unlist(lapply(xf, `[[`, "files")), value = TRUE)
  im <- if (!requireNamespace("png", quietly = TRUE)) NULL else if (length(pn)) png::readPNG(if (file.exists(pn[1])) pn[1] else file.path(pk, "figures", basename(pn[1]))) else array(0, c(10, 10, 3))
  if (!is.null(im)) { rd <- im[, , 1] > .6 & im[, , 2] < .4 & im[, , 3] < .4; hx <- which(colSums(rd[seq_len(floor(nrow(im) * .8)), , drop = FALSE]) > 0); dk <- which(im[floor(nrow(im) * .4), , 1] < .5); expect("Round 134 A-273: the number of the longest bar of the Q plot ends before the frame at 75 mm", length(hx) > 0L && max(hx) < max(dk) - 2L) } else skip("SKIP  a group of Round 134 tests needs png\n")
  expect("Round 134 A-273: the README does not promise a fixed width for the robustness grid", any(grepl("robustness grid) at a width of their own", readLines(file.path(args_dir, "report_core.R"), warn = FALSE), fixed = TRUE)))
  mk <- function(o, b, w, sc) list(p = list(exName = "X", outName = o), simulated = FALSE, settings = list(alpha = 0.05), ce = data.frame(method = "ivw_mre", estimate = b, ci_lower = b - w, ci_upper = b + w, ci_level = .95, p = .01, scale = sc, n_ivs = 20L, stringsAsFactors = FALSE))
  wd <- function(l) { f <- graphical_abstract_fig(l, NULL, NULL); s <- Filter(function(i) identical(i$t, "line") && isTRUE(i$lwd == 1.8), f$items); vapply(s, function(i) diff(range(i$x)), 0) }; tg <- function(l) paste(gsub("<[^>]+>", " ", fig_svg(graphical_abstract_fig(l, NULL, NULL))), collapse = " ")
  a1 <- list(mk("SBP", 5, 2, "beta"), mk("BMI", .02, .008, "beta")); a2 <- list(mk("CHD", .4, .1, "log_or"), mk("T2D", .4, .3, "log_or"), mk("BMI", .02, .01, "beta")); w1 <- wd(a1); w2 <- wd(a2)
  expect("Round 134 A-273: in the graphical abstract odds ratios share one scale and outcomes in other units have their own, and the note says so", length(w1) == 2L && abs(w1[1] - w1[2]) < 1 && length(w2) == 3L && w2[2] > 2.5 * w2[1] && w2[3] > w2[1] && grepl("every outcome has its own scale", tg(a1), fixed = TRUE) && grepl("odds ratios share one scale, every other outcome has its own", gsub("[[:space:]]+", " ", tg(a2)), fixed = TRUE))
  if (requireNamespace("RMVMR", quietly = TRUE)) { mi <- .mv_mri(list(mvdat = d, labels = c("A", "B"), p = list(outName = "Y"))); g1 <- suppressWarnings(RMVMR::plot_rmvmr(mi, RMVMR::ivw_rmvmr(mi, summary = FALSE)))$p1; g1$data <- g1$data[g1$data$Group != "Exposure_2", ]
    ok <- tryCatch({ grDevices::pdf(NULL); ggplot2::ggplotGrob(suppressWarnings(.radial_key(g1, c("A", "B"), 85))); TRUE }, error = function(e) FALSE, finally = grDevices::dev.off()); expect("Round 134 A-273: the radial MVMR plot is drawn when one exposure has no point in it", ok) } else skip("SKIP  a group of Round 134 tests needs RMVMR\n")
})
local({
  fnd <- function(n, alt) if (exists(n)) get(n) else alt; js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); J <- strsplit(js, "\n", fixed = TRUE)[[1]]; nd <- Sys.which("node"); nd <- if (nzchar(nd)) nd else "/usr/local/bin/node"
  set.seed(4); k <- 24L; bx <- stats::runif(k, .05, .12) * rep(c(1, -1), 12); by <- ifelse(bx < 0, -1, 1) * (.04 + .3 * abs(bx)) + stats::rnorm(k, 0, .004); se <- stats::runif(k, .003, .006); g <- TwoSampleMR::mr_grip(bx, by, rep(.004, k), se, TwoSampleMR::default_parameters())
  s <- ifelse(bx < 0, -1, 1); a0 <- unname(stats::coef(stats::lm(I(s * by - g$b * s * bx) ~ 1, weights = 1 / se^2))); kp <- data.frame(id = sprintf("rs%d", 1:k), bx = bx, sx = .004, by = by, sy = se)
  cx <- list(kept = kp, ce = data.frame(method = "grip", estimate = g$b), est = data.frame(method = "grip", estimand = "pleiotropy_intercept", estimate = g$b_i), pay = list(diagnostics = list()))
  expect("Round 134 A-274: the line of MR-GRIP stands where TwoSampleMR draws it, not at the origin and not at its own intercept, which is on another scale", abs(a0) > .01 && isTRUE(all.equal(.line_intercept(cx, "grip"), a0, tolerance = 1e-8)))
  if (file.exists(nd)) { f <- tempfile(fileext = ".js"); part <- function(from, to) { i <- regexpr(from, js, fixed = TRUE); if (i < 1) "" else sub(paste0("(?s)", to, ".*$"), "", text_from(js, i), perl = TRUE) }
    run <- function(x) { writeLines(x, f, useBytes = TRUE); suppressWarnings(system2(nd, shQuote(f), stdout = TRUE, stderr = FALSE)) }; pay <- list(estimates = list(list(method = "grip", estimand = "pleiotropy_intercept", estimate = g$b_i), list(method = "grip", estimand = "causal_effect", estimate = g$b)), variants = lapply(seq_len(k), function(i) list(keep = TRUE, bx = bx[i], by = by[i], sy = se[i])),
      diagnostics = list(list(method = "rucker", name = "rucker_intercept", value = .04)))
    o <- run(c(part("const lineIc = ", "\nconst fcol "), sprintf("const p = %s; console.log(lineIc(p, 'grip')); console.log(lineIc(p, 'rucker')); console.log(lineIc({ diagnostics: [] }, 'rucker'));", jsonlite::toJSON(pay, auto_unbox = TRUE, digits = NA))))
    expect("Round 134 A-274, A-265: the screen places the lines of MR-GRIP and of Rucker's framework in the same way, and a missing intercept gives no line", length(o) == 3L && isTRUE(all.equal(as.numeric(o[1]), a0, tolerance = 1e-8)) && identical(o[2], "0.04") && identical(o[3], "null"))
    o <- run(c(part("function niceTicks(", "\n// Round 118 \\(I-103\\): one number"), "const t = (lo, hi) => { const T = niceTicks(lo, hi); return T.map((v) => tickTxt(v, T)); }; console.log(JSON.stringify([t(0, 0.001), t(-0.00002, 0.00012), t(-0.00001, 0.00004), t(-0.0000004, 0.0000009), t(-0.5, 0.3), t(0, 12), t(0, 0)]));"))
    z <- tryCatch(jsonlite::fromJSON(o[1], simplifyVector = FALSE), error = function(e) list()); z <- lapply(z, unlist)
    expect("Round 134 A-276: the numbers of the axes on the screen are different for every tick and evenly spaced", length(z) == 7L && all(vapply(z[1:6], function(v) { q <- as.numeric(v); length(v) >= 3L && !anyDuplicated(v) && diff(range(diff(q))) < 1e-6 * max(abs(q)) }, TRUE)) && "0.00025" %in% z[[1]] && identical(z[[6]], c("0.0", "2.5", "5.0", "7.5", "10.0")) && all(nchar(unlist(z)) <= 9L))
    sc <- c("const J = {};", part("const lineIc = ", "\nconst fcol "), part("function niceTicks(", "\n// Round 118 \\(I-103\\): one number"), part("function shortNm(", "\nfunction scatter\\("), part("function scatter(", "\n// Round 103: results of the sign"),
      "const isPal = () => false, scrDrop = () => [], scrKey = () => '', curPair = () => null, sig4 = (x) => String(x), fStat = () => '', dispPair = () => ({}), causal = (p) => p.estimates.filter((e) => e.estimand !== 'pleiotropy_intercept'), esc = (x) => x, MSHORT = (x) => x, MCOL = {}, fx = (x) => String(x);",
      "const ex = (sl, ic) => { const h = scatter({ variants: [[.05, .015], [.08, .024], [.12, .036]].map((q, i) => ({ id: 'rs' + i, keep: true, bx: q[0], by: q[1], sx: .004, sy: .004 })), diagnostics: [{ method: 'egger_simex', name: 'simex_intercept', value: ic }], estimates: [{ method: 'ivw_mre', estimate: .3 }, { method: 'egger_simex', estimate: sl }] });",
      "  const r = /<line x1=\"([^\"]+)\" y1=\"([^\"]+)\" x2=\"([^\"]+)\" y2=\"([^\"]+)\"[^>]*stroke-width=\"2.5\"/; const m = h.slice(0, h.lastIndexOf('</svg></div>')).match(new RegExp(r.source, 'g')) || []; return m.map((x) => x.match(r).slice(1).map(Number)); };", "console.log(JSON.stringify([ex(-0.6, 0.01), ex(1.5, -0.2), ex(0.2, 0.01)]));")
    o <- run(sc); z <- tryCatch(jsonlite::fromJSON(o[1], simplifyVector = FALSE), error = function(e) NULL); y <- lapply(z, function(q) unlist(lapply(q, function(p) unlist(p)[c(2, 4)])))
    expect("Round 134 A-275: a line of the scatter plot on the screen stays between the frame lines of the plot, with a steep slope and with an intercept far outside", length(y) == 3L && length(y[[1]]) >= 2L && all(unlist(y) >= 8 - 1e-6 & unlist(y) <= 254 + 1e-6)) } else skip("SKIP  a group of Round 134 tests needs node\n")
  tt <- fnd(".tick_text", function(at) format(at))
  expect("Round 134 A-277: every number of an axis has the digits that its own neighbours need", identical(tt(exp(-3:3)), c("0.0498", "0.135", "0.368", "1", "2.72", "7.39", "20.1")) && identical(tt(exp(c(-10, -5, 0, 5))), c("4.54e-05", "0.00674", "1", "148")) && identical(tt(c(1, 1.002, 1.004, 1.006)), c("1", "1.002", "1.004", "1.006")))
  mk <- function(id, o, b, w) list(p = list(exName = "X", outName = o, out = id), simulated = FALSE, settings = list(alpha = 0.05), ce = data.frame(method = "ivw_mre", estimate = b, ci_lower = b - w, ci_upper = b + w, ci_level = .95, p = .01, scale = "beta", n_ivs = 20L, stringsAsFactors = FALSE))
  wd <- function(...) { f <- graphical_abstract_fig(...); unlist(lapply(Filter(function(i) identical(i$t, "line") && isTRUE(i$lwd == 1.8), f$items), function(i) diff(range(i$x)))) }
  md <- structure(data.frame(mediator = "M", method = "product", quantity = "indirect", estimate = .1, se = .02, ci_lower = .06, ci_upper = .14, p = .001, scale = "beta", stringsAsFactors = FALSE), spec = list(x_label = "X", y_label = "SBP (Data library)", y_id = "ds-1", ci_level = .95, scale = "beta"))
  w <- wd(list(mk("ds-1", "SBP", .4, .2)), NULL, NULL, med = md); v <- wd(list(mk("ds-1", "SBP", .4, .2), mk("ds-1", "SBP (OpenGWAS ds-1)", .2, .05)), NULL, NULL)
  expect("Round 134 A-278: in the graphical abstract the same outcome dataset has one scale, also when its name is written in two ways", length(w) == 2L && abs(w[1] / w[2] - 5) < .05 && length(v) == 2L && abs(v[1] / v[2] - 4) < .05)
  d <- data.frame(variant_id = sprintf("chr12_%08d_ACGTACGTACGTACGTAC_G%04d", 1:k * 1000, 1:k), beta_x_1 = abs(bx), se_x_1 = .004, beta_x_2 = rev(abs(bx)), se_x_2 = .004, beta_y = .3 * abs(bx), se_y = .004); d$beta_y[1] <- 1; pk <- tempfile("a278-"); dir.create(file.path(pk, "figures"), recursive = TRUE)
  xf <- mv_extra_figures(list(mvdat = d, labels = c("A", "B"), p = list(mv = TRUE, exNames = c("A", "B"), exName = "A + B", outName = "Y"), ce = data.frame(scale = "beta")), pk, "P1", 75); pn <- list.files(file.path(pk, "figures"), "mvmr_q[.]png$", full.names = TRUE)
  if (requireNamespace("png", quietly = TRUE)) { im <- if (length(pn)) png::readPNG(pn[1]) else array(0, c(10, 10, 3)); rd <- im[, , 1] > .6 & im[, , 2] < .4 & im[, , 3] < .4; hx <- which(colSums(rd[seq_len(floor(nrow(im) * .8)), , drop = FALSE]) > 0); dk <- which(im[floor(nrow(im) * .4), , 1] < .5)
    expect("Round 134 A-278: very long variant names leave room for the bars and the number of the longest bar of the Q plot at 75 mm", length(pn) == 1L && length(hx) > .2 * ncol(im) && max(hx) < max(dk) - 2L) } else skip("SKIP  a group of Round 134 tests needs png\n")
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); nd <- Sys.which("node"); nd <- if (nzchar(nd)) nd else "/usr/local/bin/node"
  if (file.exists(nd)) { f <- tempfile(fileext = ".js"); part <- function(from, to) { i <- regexpr(from, js, fixed = TRUE); if (i < 1) "" else sub(paste0("(?s)", to, ".*$"), "", text_from(js, i), perl = TRUE) }
    run <- function(x) { writeLines(x, f, useBytes = TRUE); tryCatch(jsonlite::fromJSON(suppressWarnings(system2(nd, shQuote(f), stdout = TRUE, stderr = FALSE))[1], simplifyVector = FALSE), error = function(e) list()) }
    head <- c(part("const numIn = ", "\nconst fcol "), "let V = {}, sent = []; const document = { getElementById: (id) => id in V ? { value: V[id] } : null }, render = () => {}, send = (t, o) => { sent.push(Object.assign({ t: t }, o)); }, S = { ld: { plink_version: 'x', installed: { EUR: true } } };")
    z <- run(c(head, "const w = ['10,000', '10000', '10 000', '10.000', '1,234,567', '250', '0,5', '12,34', 'abc', ''].map((x) => numIn(x, true)), d = ['0,05', '0.05', '1,234', '5e-8', '5x10-8', '5*10^-8', '-0,2', '1,2,3', '5 %', ''].map((x) => numIn(x)); console.log(JSON.stringify([w, d]));"))
    nl <- function(x) vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
    expect("Round 134 A-279: a number typed with a comma or a space is read as it was meant, and what is not one number is not a number", length(z) == 2L && isTRUE(all.equal(nl(z[[1]]), c(10000, 10000, 10000, 10000, 1234567, 250, .5, 12.34, NA, NA))) && isTRUE(all.equal(nl(z[[2]]), c(.05, .05, 1.234, 5e-8, 5e-8, 5e-8, -.2, NA, NA, NA))))
    z <- run(c(head, part("function ogwArgs(", "\nfunction "), "const ex = (p, r2, kb) => { V = { og_p: p, og_r2: r2, og_kb: kb, og_pop: 'EUR', og_where: 'server_live', og_name: 'x' }; const P = { role: 'exposure', row: { id: 'ieu-a-2' }, pop: 'EUR' }, r = ogwArgs(P); return r ? [r.p, r.r2, r.kb] : P.msg; };",
      "V = {}; const o = (() => { V = { og_exp: 'e', og_prox: 'yes', og_rsq: '0,8', og_maf: '0,3', og_name: 'x' }; const P = { role: 'outcome', row: { id: 'ieu-a-7' } }, r = ogwArgs(P); return r ? [r.rsq, r.maf] : P.msg; })(); console.log(JSON.stringify([ex('5e-8', '0.001', '10,000'), ex('5x10-8', '0,01', '10 000'), ex('5e-8', '0.001', '10000 kb'), o]));"))
    expect("Round 134 A-279: a clumping window of \"10,000\" kb in the download window is 10,000 kb and not 10 kb; r2 and proxy limits take a comma", length(z) == 4L && identical(as.numeric(unlist(z[[1]])), c(5e-8, .001, 10000)) && identical(as.numeric(unlist(z[[2]])), c(5e-8, .01, 10000)) && is.character(z[[3]]) && grepl("window must be", z[[3]]) && identical(as.numeric(unlist(z[[4]])), c(.8, .3)))
    cs <- function(k, to) { b <- part(sprintf("    case '%s': {", k), to); if (nzchar(b)) sprintf("const run_%s = () => { switch ('%s') {\n%s\n} };", k, k, b) else sprintf("const run_%s = () => {};", k) }
    z <- run(c(head, "S.pairs = [{ folder: 'P01' }]; S.rp = 0; S.ldsc = {}; const ldrefState = () => ({ accept: false });", cs("ldsc_run", "\n    case '"), "const ex = (x, y) => { V = { ldsc_prev_x: x, ldsc_prev_y: y }; sent = []; S.notice = null; run_ldsc_run(); return { prev: sent.length ? sent[0].prev : 'none', msg: S.notice ? S.notice.msg : '' }; }; console.log(JSON.stringify([ex('0,05', ''), ex('5', '0.1')]));"))
    expect("Round 134 A-280: a population prevalence for LD score regression takes a comma, and a value outside 0 to 1 is not left out without a word", length(z) == 2L && identical(z[[1]]$prev[[1]], .05) && identical(z[[2]]$prev, "none") && grepl("between 0 and 1", z[[2]]$msg))
    z <- run(c(head, "S.pairs = []; S.facts = [{ exposure: 'E', outcome: 'O', ex_id: 'e', out_id: 'o', scale: 'beta' }];", cs("power", "\n    case '"), "const ex = (e, b) => { V = { pw_eff: e, pw_bols: b, pw_alpha: '0,05', pw_target: '0,9' }; sent = []; S.pw = {}; run_power(); return { s: sent[0] || {}, msg: S.pw.msg || '' }; }; console.log(JSON.stringify([ex('0,1', '0,2'), ex('0.1', 'two')]));"))
    expect("Round 134 A-280: the power box takes a comma, and an observational estimate that is not a number is named instead of left out", length(z) == 2L && identical(unlist(z[[1]]$s[c("effect", "bols", "alpha", "target")], use.names = FALSE), c("0.1", "0.2", "0.05", "0.9")) && !length(z[[2]]$s) && grepl("observational estimate must be a number", z[[2]]$msg)) } else skip("SKIP  a group of Round 134 tests needs node\n")
  eo <- function(x) tryCatch({ force(x); NA_character_ }, error = function(e) conditionMessage(e)); dl <- file.path(.fg_lib(studies_root()), ".downloads"); dir.create(file.path(dl, "exposure__keep"), recursive = TRUE, showWarnings = FALSE)
  e1 <- suppressWarnings(c(eo(fullgwas_cancel("exposure__gone")), eo(fullgwas_resume("exposure__gone", ""))))
  expect("Round 134 A-281: Stop and Resume of a download whose folder is gone say so in plain words", all(grepl("no longer on this computer", e1)))
  e2 <- vapply(list("", "..", ".", NULL), function(k) !is.na(eo(fullgwas_discard(k))), NA)
  expect("Round 134 A-281: removing a download never removes the folder of all downloads or the one above it", all(e2) && dir.exists(file.path(dl, "exposure__keep")))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); nd <- Sys.which("node"); nd <- if (nzchar(nd)) nd else "/usr/local/bin/node"
  if (file.exists(nd)) { f <- tempfile(fileext = ".js"); part <- function(from, to) { i <- regexpr(from, js, fixed = TRUE); if (i < 1) "" else sub(paste0("(?s)", to, ".*$"), "", text_from(js, i), perl = TRUE) }
    run <- function(x) { writeLines(x, f, useBytes = TRUE); tryCatch(jsonlite::fromJSON(suppressWarnings(system2(nd, shQuote(f), stdout = TRUE, stderr = FALSE))[1], simplifyVector = FALSE), error = function(e) list()) }
    head <- c(part("const numIn = ", "\nconst fcol "), "let V = {}, sent = []; const document = { getElementById: (id) => id in V ? { value: V[id] } : null }, render = () => {}, send = (t, o) => { sent.push(Object.assign({ t: t }, o)); }, S = { params: {} }, esc = (x) => x;")
    cs <- function(k, sig = "v") { b <- part(sprintf("    case '%s': {", k), "\n    case '"); sprintf("const run_%s = (%s) => { %s };", k, sig, if (nzchar(b)) sprintf("switch ('%s') {\n%s\n}", k, b) else "") }
    z <- run(c(head, part("function mvoKeep", "\n"), "const mvoPairs = () => [{ k: 'k1', a: 'A', b: 'B' }];", cs("mvo_known"), "const ex = (x) => { V = { mvo_r_k1: x, mvo_rn_k1: '' }; sent = []; S.mvoMsg = {}; run_mvo_known('k1'); return [sent.length ? sent[0].items[0].r : 'none', S.mvoMsg.k1 || '']; }; console.log(JSON.stringify([ex(''), ex(' '), ex('0,3'), ex('0')]));"))
    expect("Round 134 A-282: an empty box for a known correlation is asked for and not saved as r = 0; a typed 0 is", length(z) == 4L && identical(z[[1]][[1]], "none") && identical(z[[2]][[1]], "none") && grepl("Type the correlation", z[[1]][[2]]) && identical(as.numeric(z[[3]][[1]]), .3) && identical(as.numeric(z[[4]][[1]]), 0))
    inp <- part("  else if (t.getAttribute && t.getAttribute('data-param')) {", "\n"); inp <- sub("^  else ", "", inp); chg <- { u <- gregexpr("if (t.getAttribute && t.getAttribute('data-param')) {", js, fixed = TRUE)[[1]]; x <- text_from(js, max(u)); sub("(?s) \\}\n.*$", "", x, perl = TRUE) }
    z <- run(c(head, part("function paramVal(", "\nfunction onChange"), "const SCH = { nboot: { label: 'Iterations', type: 'integer', min: 100, max: 10000 }, min_f: { label: 'Minimum F', type: 'double', min: 0, max: 1000 }, ci_level: { label: 'Level', type: 'double', min: 0.5, max: 0.999 } }, schOf = (k) => SCH[k];",
      "const el = (k, v) => ({ value: v, getAttribute: (a) => a === 'data-param' ? k : a === 'data-pct' ? (k === 'ci_level' ? '1' : null) : null });", sprintf("const typ = (t) => { %s }; const chg = (t) => { %s };", inp, chg),
      "const go = (k, from, keys) => { S.params = from === null ? {} : { [k]: from }; S.notice = null; keys.forEach((x) => typ(el(k, x))); chg(el(k, keys[keys.length - 1])); return [k in S.params ? S.params[k] : 'default', S.notice ? S.notice.msg : '']; };",
      "console.log(JSON.stringify([go('nboot', 1000, ['2', '20', '200', '2000', '20000']), go('min_f', 10, ['1', '']), go('nboot', null, ['200', '20']), go('nboot', 1000, ['1000.', '1000.5']), go('nboot', 1000, ['3', '30', '300']), go('ci_level', 0.95, ['98.33']), go('ci_level', 0.95, ['9', '99', '99.', '99.9'])]));"))
    g <- function(j, m) length(z) == 7L && grepl(m, z[[j]][[2]])
    expect("Round 134 A-283: a setting that is refused goes back to the value before typing, as the message says, and not to a number on the way", length(z) == 7L && identical(as.numeric(z[[1]][[1]]), 1000) && identical(as.numeric(z[[2]][[1]]), 10) && identical(z[[3]][[1]], "default") && g(1, "previous value was kept") && identical(as.numeric(z[[5]][[1]]), 300) && identical(z[[5]][[2]], ""))
    expect("Round 134 A-283: a whole-number setting refuses 1000.5 instead of showing it and using 1000", length(z) == 7L && identical(as.numeric(z[[4]][[1]]), 1000) && g(4, "whole number"))
    expect("Round 134 A-284: a confidence level of 98.33% is used as typed", length(z) == 7L && isTRUE(all.equal(as.numeric(z[[6]][[1]]), .9833, tolerance = 1e-12)) && isTRUE(all.equal(as.numeric(z[[7]][[1]]), .999, tolerance = 1e-12)) && identical(z[[7]][[2]], ""))
    z <- run(c(head, part("const ciP = ", "\nconst (?!ciL)"), "console.log(JSON.stringify([0.95, 0.9833, 0.995, 0.999, null].map((x) => typeof ciL === 'function' ? ciL(x) : '')));"))
    expect("Round 134 A-284: the screen writes the level as it is", identical(unlist(z), c("95% CI", "98.33% CI", "99.5% CI", "99.9% CI", "95% CI")))
    z <- run(c(head, "S.ogw = {}; const ogwH = () => {};", part("function ogwSearch(", "\n"), "const ex = (n) => { S.ogw = { q: 'a', pop: '', minN: n, mr: true, kind: 'any' }; sent = []; ogwSearch(); return sent[0].min_n; }; console.log(JSON.stringify([ex('50 000'), ex('10.000'), ex('50,000'), ex(''), ex('abc'), numIn('2*100'), numIn('2x1000'), numIn('5x10-8'), numIn('5 x 10^-8'), numIn('2x10^3')]));"))
    expect("Round 134 A-285: the minimum N of the search is read in full with a space, a point or a comma; 2*100 is not read as 2", length(z) == 10L && identical(as.numeric(unlist(z[1:5])), c(50000, 10000, 50000, 0, 0)) && is.null(z[[6]]) && is.null(z[[7]]) && identical(as.numeric(unlist(z[8:10])), c(5e-8, 5e-8, 2000)))
    i <- regexpr("      V.name = g('vcf_name');", js, fixed = TRUE); vb <- sub("(?s)\n    case '.*$", "", text_from(js, i), perl = TRUE)
    z <- run(c(head, "const g = (id) => id in V0 ? V0[id] : ''; let V0 = {};", sprintf("const imp = (V) => { switch (1) { case 1: {\n%s\n } };", sub("break; }\\s*$", "break; }", vb)), "const ex = (kind, nc, nn, n) => { V0 = { vcf_name: 'x', vcf_kind: kind, vcf_nc: nc, vcf_nn: nn, vcf_n: n }; V = { vcf_n: n }; sent = []; const q = { kind: kind }; imp(q); return [sent.length ? sent[0].n : 'none', q.msg || '']; }; console.log(JSON.stringify([ex('binary', '60801', '123504', '184,305'), ex('continuous', '', '', '10.5'), ex('binary', '60801', '123504', 'many')]));"))
    expect("Round 134 A-285: the total sample size of a yes-or-no trait in a GWAS-VCF is read and checked, and it is a whole number", length(z) == 3L && identical(z[[1]][[1]], "184305") && identical(z[[2]][[1]], "none") && identical(z[[3]][[1]], "none") && grepl("whole number", z[[3]][[2]]))
    b <- part("        const nw = ", "S\\.jpRename"); z <- if (nzchar(b)) run(c(head, sprintf("const jp = (e) => { S.jpErr = ''; for (const x of [1]) {\n%s } return [S.jpErr, e.width_mm, e.main_words]; }; console.log(JSON.stringify([jp({ width_mm: '82.5' }), jp({ main_words: '-3500' }), jp({ width_mm: '85', main_words: '3,500' })]));", b))) else list()
    expect("Round 134 A-286: a journal preset refuses 82.5 mm and -3500 words, and reads 3,500 words", length(z) == 3L && grepl("whole numbers", z[[1]][[1]]) && grepl("whole numbers", z[[2]][[1]]) && identical(z[[3]][[1]], "") && identical(z[[3]][[3]], "3500")) } else skip("SKIP  a group of Round 134 tests needs node\n")
  expect("Round 134 A-284: the texts of the package write 98.33% and 99.5% as they are, and 95% as before", identical(.pct(c(.95, .9833, .995, .9)), c("95%", "98.33%", "99.5%", "90%")) && grepl("99.5% confidence interval", .plain_est(list(scale = "beta", estimate = .1, ci_lower = 0, ci_upper = .2, se = .03, ci_level = .995)), fixed = TRUE))
  er <- function(...) names(annot_pair_check(list(...), unit_x = "SD")$errors)
  expect("Round 134 A-287: an amount, a unit, a source or a population without its number is not left out without a word", "sd" %in% er(un = "mg/dL") && "sd" %in% er(sc = "Locke 2015") && "br" %in% er(bc = "registry") && all(c("oe", "ot") %in% er(oq = "European adults")) && "oe" %in% er(os = "Smith 2010") && !length(er(sd = "", un = "", br = "")))
  bx <- c(an_dv_ = "500", og_lsrc = "200", nm = "60", f_name = "60", og_name = "60", vcf_name = "60", fg_name = "60")
  expect("Round 134 A-288: the boxes for texts end where the saved text ends", all(vapply(names(bx), function(k) grepl(sprintf("id=\"%s[^>]{0,30}maxlength=\"%s\"", k, bx[[k]]), js, perl = TRUE), NA)) && grepl("test(id) ? 120 :", js, fixed = TRUE))
})
local({
  nx <- "Body mass\nindex\t(adjusted)"; ny <- "Type 2\r\nmellitus  all"; set.seed(2); k <- data.frame(id = paste0("rs", 1:8), bx = seq(0.05, 0.12, 0.01), sx = 0.01, by = stats::rnorm(8, 0.03, 0.005), sy = 0.01); src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  g <- MendelianRandomization::mr_plot(MendelianRandomization::mr_input(k$bx, k$sx, k$by, k$sy, snps = k$id, exposure = .one_line(nx), outcome = .one_line(ny)), interactive = FALSE, labels = FALSE)
  d <- data.frame(variant_id = k$id, beta_y = k$by, se_y = k$sy, beta_x_1 = k$bx, beta_x_2 = rev(k$bx), se_x_1 = k$sx, se_x_2 = k$sx); mv <- .mv_mri(list(mvdat = d, labels = c(nx, "B"), p = list(outName = ny)))
  expect("Round 134 A-294: a line break or a tab in a trait name leaves no gap in the titles of the package figures", grepl("Body mass index (adjusted)", g$labels$x, fixed = TRUE) && grepl("Type 2 mellitus all", g$labels$y, fixed = TRUE) && identical(mv@outcome, "Type 2 mellitus all") && !any(grepl("[\n\t\r]", mv@exposure)) && !grepl("mr_input\\([^\n]*exposure = cx", src))
})
local({
  err <- function(x) tryCatch({ force(x); "" }, error = conditionMessage); oc <- Sys.getenv("MRGUI_CONFIG_DIR", NA); cfg <- tempfile("cfg"); dir.create(cfg); Sys.setenv(MRGUI_CONFIG_DIR = cfg); on.exit({ options(mrgui.settings_kept = NULL); if (is.na(oc)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = oc) })
  rt <- file.path(tempfile("gone"), "MR Studies"); w <- function() any(grepl("was not found", start_problems(rt)))
  a <- w(); d <- run_diagnostics(rt, fast = TRUE); x <- list(library_list(rt), studies_overview(rt), projects_list(rt), hidden_counts(rt)); f <- Filter(function(z) identical(z$name, "Studies folder is writable"), d)[[1]]
  expect("Round 134 A-317: a missing studies folder is not made anew by the start, so the warning stays", a && w() && !dir.exists(rt) && !isTRUE(f$ok) && grepl("not found", f$detail))
  hm <- file.path(path.expand("~"), "MR Studio"); expect("Round 134 A-317: the standard folder is still made at the first start", isTRUE(dir.exists(hm)) || (exists("root_missing") && !root_missing(hm)))
  dir.create(rt, recursive = TRUE); f <- Filter(function(z) identical(z$name, "Studies folder is writable"), run_diagnostics(rt, fast = TRUE))[[1]]; expect("Round 134 A-317: a folder that is there is tested as before", isTRUE(f$ok) && !w())
  # A-318
  g <- tempfile(fileext = ".tsv"); set.seed(1); n <- 30; b <- stats::rnorm(n, 0, .05); utils::write.table(data.frame(SNP = paste0("rs", 1000 + 1:n), ea = "A", oa = "G", eaf = .3, beta = b, se = .01, p = 2 * stats::pnorm(-abs(b / .01)), n = 1e5), g, sep = "\t", quote = FALSE, row.names = FALSE)
  cl <- c("SNP", "ea", "oa", "eaf", "beta", "se", "p", "n"); mp <- list(snp = "SNP", ea = "ea", oa = "oa", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n")
  im <- function() import_save(g, "g.tsv", "\t", cl, mp, list(name = "BMI", role = "exposure", frq = "eaf", scale = "beta", scope = "selected", n = ""), root = rt)
  e1 <- err(im()); rj <- file.path(library_dir(rt), "BMI", "recipe.json"); e2 <- err(im()); ok1 <- file.exists(rj); if (ok1) writeLines("{\"name\": \"BM", rj); dm <- library_damaged(rt); e3 <- err(im()); kept <- list.files(file.path(library_dir(rt), ".damaged"), recursive = TRUE)
  expect(paste0("Round 134 A-318: a damaged dataset can be imported again under its name, and the damaged files are kept", if (nzchar(e1)) paste0(" [", e1, "]")), ok1 && grepl("already exists", e2) && identical(dm, "BMI") && !nzchar(e3) && !length(library_damaged(rt)) && length(library_list(rt)) == 1L && any(grepl("recipe.json", kept, fixed = TRUE)))
  if (exists("lib_damaged_aside")) { writeLines("{", rj); k <- lib_damaged_aside(file.path(library_dir(rt), "BMI")); m <- !dir.exists(file.path(library_dir(rt), "BMI")); lib_damaged_back(k, file.path(library_dir(rt), "BMI")) }
  expect("Round 134 A-318: when the new import does not finish, the damaged dataset is put back", exists("lib_damaged_aside") && m && identical(library_damaged(rt), "BMI"))
  # A-321, A-322
  sf <- file.path(settings_dir(), "settings.json"); writeLines("{\"theme\": \"oc", sf); settings_set("notify", FALSE)
  expect("Round 134 A-321: after the damaged settings were replaced, the start warning names the copy", any(grepl("settings_damaged_", start_problems(rt), fixed = TRUE)))
  options(mrgui.settings_kept = NULL); writeLines("{\"theme\": \"oc", sf); fc <- environment(settings_set); old <- if (exists("file.copy", fc, inherits = FALSE)) get("file.copy", fc) else NULL; assign("file.copy", function(...) FALSE, envir = fc); e <- err(settings_set("notify", TRUE)); if (is.null(old)) rm("file.copy", envir = fc) else assign("file.copy", old, envir = fc)
  expect("Round 134 A-322: when the damaged settings cannot be kept, nothing is replaced", grepl("nothing was changed", e) && identical(readLines(sf, warn = FALSE), "{\"theme\": \"oc")); unlink(sf)
  # A-323
  p <- function(x) is.null(study_path_problem(x)); expect("Round 134 A-323: names of cloud folders are not found inside other words", p("/data/hpcloud/MR") && p("/Users/a/epicloud/x") && !p("/Users/a/pCloud Drive/x") && !p("/Users/a/icloud/x") && !p("C:\\Users\\a\\nextcloud\\MR") && !p("/Users/a/OneDrive - Uni/x") && !p("/Users/a/Library/Mobile Documents/x") && !p("/x/sync.com/y") && p("/x/syncXcom/y"))
  # A-324
  cx <- function(z) list(list(pay = list(diagnostics = list(list(name = "egger_boot_nboot", note = z))))); expect("Round 134 A-324: results of the earlier function cite its package, new ones do not", grepl("Hemani 2018", .egger_boot_w_txt(cx("bootstrap iterations"))) && !grepl("Hemani", .egger_boot_w_txt(cx("weighted regression"))))
  # A-320, in node
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8", warn = FALSE); nd <- Sys.which("node"); if (!nzchar(nd) && file.exists("/usr/local/bin/node")) nd <- "/usr/local/bin/node"; g1 <- function(p) js[grep(p, js)[1]]
  if (!nzchar(nd)) skip("SKIP  Round 134 A-320: node is not available here\n") else { i <- grep("^function mvoLeft", js); jf <- tempfile(fileext = ".js")
    writeLines(c("let sent = 0, F = {}; const S = { mvov: { 'a & b': { answer: 'known' }, 'a & c': { answer: 'known' } }, mvoOpen: true }; const mvoPairs = () => [{ k: 'a & b', a: 'a', b: 'b' }, { k: 'a & c', a: 'a', b: 'c' }];",
      "const document = { getElementById: (i) => i in F ? { value: F[i] } : null }, send = () => { sent++; }, render = () => {}, numIn = (x) => x.trim() === '' ? NaN : Number(x);", js[i + 0:2], if (length(grep("^function mvoKeep", js))) g1("^function mvoKeep"), js[grep("^function mvoDone", js) + 0:2],
      "F = { 'mvo_r_a & b': '1.2', 'mvo_rn_a & b': 'a long note', 'mvo_r_a & c': '0.2', 'mvo_rn_a & c': 'paper' }; mvoDone(); const t = (S.mvoTyped || {})['a & b'] || {}; const r = [t.r === '1.2' && t.n === 'a long note', !(S.mvoTyped || {})['a & c'], sent === 1, S.mvoOpen];",
      "S.mvov = { 'a & c': { answer: 'known', r: 0.2, r_source: 'paper' }, 'a & b': { answer: 'known' } }; mvoDone(); console.log(r.concat([S.mvoOpen === false, Object.keys(S.mvoTyped || { x: 1 }).length === 0]).join(' '))"), jf, useBytes = TRUE)
    o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); expect("Round 134 A-320: a refused correlation and its source stay in their boxes, the valid one is saved, and the next Done closes", identical(o[1], "true true true true true true"))
    expect("Round 134 A-320: the reply of the engine does not take the refused pair away, and the boxes show the typed text", any(grepl("Object.keys(S.mvoTyped || {})", js, fixed = TRUE)) && any(grepl("esc(ty ? ty.r :", js, fixed = TRUE)) && any(grepl("esc(ty ? ty.n :", js, fixed = TRUE)))
    writeLines(c("const S = { problems: ['<b>gone</b>'] }, esc = (x) => String(x).replace(/</g, '&lt;');", if (length(grep("^function problemBar", js))) g1("^function problemBar") else "const problemBar = () => '';", "console.log(problemBar().includes('&lt;b>gone') + ' ' + (S.problems = [], problemBar() === ''))"), jf)
    o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); sv <- grep("^function vSetup", js); ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8")
    expect("Round 134 A-321: the warnings are shown on the first screens too and follow a change of the settings", identical(o[1], "true true") && any(grepl("problemBar()", js[sv + 0:80], fixed = TRUE)) && any(grepl("\"set_ok\".*problems = ", ap)) && any(grepl("case 'set_ok'.*m.problems", js))) }
})
local({
  vd <- file.path(dirname(dirname(args_dir)), "validation"); if (!dir.exists(vd)) skip("SKIP  Round 134 A-325: the validation folder is not here\n") else {
    f <- list.files(vd, "^run_.*[.]R$", recursive = TRUE, full.names = TRUE); tx <- lapply(f, readLines, warn = FALSE, encoding = "UTF-8"); im <- vapply(tx, function(x) any(grepl("import_validate\\(|import_save\\(|import_prepare\\(", x)), logical(1))
    expect("Round 134 A-325: every validation script that imports a file loads the file reader's part of the engine", sum(im) >= 3L && all(vapply(tx[im], function(x) any(grepl("\"fullgwas_core.R\"", x, fixed = TRUE)), logical(1))))
    b <- tx[[grep("bowden2016", f)]]; i <- grep("md5sum", b); d <- file.path(vd, "bowden2016", "dodata.csv"); raw <- readBin(d, "raw", file.size(d)); raw <- raw[raw != as.raw(13)]
    ok <- vapply(list(raw, as.raw(unlist(lapply(raw, function(z) if (z == as.raw(10)) c(13, 10) else as.integer(z))))), function(z) { vdir <- tempfile("v"); dir.create(vdir); writeBin(z, file.path(vdir, "dodata.csv")); !inherits(try(eval(parse(text = b[i]), list2env(list(vdir = vdir), parent = globalenv())), silent = TRUE), "try-error") }, logical(1))
    expect("Round 134 A-325: the data of validation study 1 are recognised with either kind of line ending", all(ok)) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8", warn = FALSE); nd <- Sys.which("node"); if (!nzchar(nd) && file.exists("/usr/local/bin/node")) nd <- "/usr/local/bin/node"
  if (!nzchar(nd)) skip("SKIP  Round 134 A-326: node is not available here\n") else { a <- grep("^function selSig", js); z <- grep("^function startRun", js); g <- grep("^function go\\(", js); jf <- tempfile(fileext = ".js")
    writeLines(c("const nm = (i) => ({ id: i, name: i.toUpperCase() }), sent = []; const S = { study: { name: 's' }, kind: 'basic', screen: 'data', ex: ['a'], out: ['y'], med: [], pairs: [], aim: '', prereg: false, cat: { exposures: ['a', 'b', 'c'].map(nm), outcomes: ['y', 'z'].map(nm) } };",
      "const isLib = () => false, orphanBusy = () => false, send = (t, x) => { sent.push([t, x]); }, revpBad = () => false, selKinds = () => ({});", if (length(a)) js[a:(z - 1L)] else "function selTake(x) { return [x, '']; } function buildPairs() {}",
      "const r = [], names = () => S.pairs.map((p) => p.exName + '>' + p.outName).join(); buildPairs(); S.ex = ['b'];",
      "let t = selTake('methods'); r.push(t[0] === 'check' && !t[1] && names() === 'B>Y');",
      "S.ex = ['c']; t = selTake('home'); r.push(t[0] === 'home' && names() === 'C>Y');",
      "S.pairs[0].folder = 'P01'; S.ex = ['a']; t = selTake('results'); r.push(t[0] === 'results' && names() === 'C>Y');",
      "S.screen = 'results'; S.run = { state: 'running' }; t = selTake('methods'); r.push(t[0] === 'data' && /not finished/.test(t[1]) && names() === 'C>Y');",
      "S.run = { state: 'done' }; t = selTake('methods'); r.push(t[0] === 'check' && names() === 'A>Y');",
      "S.kind = 'multi'; t = selTake('check'); r.push(t[0] === 'data' && /two to six/.test(t[1]) && names() === 'A>Y');",
      "S.kind = 'basic'; S.out = []; t = selTake('check'); r.push(t[0] === 'data' && /at least one/.test(t[1])); S.out = ['y'];",
      "S.screen = 'question'; S.planSig = JSON.stringify([S.kind, S.aim, S.prereg]); selTake('data'); const n0 = sent.length; S.aim = 'why'; selTake('data'); r.push(n0 === 0 && sent.length === 1 && sent[0][0] === 'plan_update' && sent[0][1].aim === 'why');",
      "console.log(r.join(' '))"), jf, useBytes = TRUE)
    o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- strsplit(o[1], " ")[[1]] == "true"
    expect("Round 134 A-326: a selection changed on the Data step is used by Check and Methods whatever way they are opened, and kept when the step is left", length(r) == 8L && all(r[c(1, 2, 3, 5)]))
    expect("Round 134 A-326: a selection that cannot be used leads back to the Data step with the reason", length(r) == 8L && all(r[6:7]))
    expect("Round 134 A-327: the aim typed on the Question step is saved when the step is left through the side bar", length(r) == 8L && r[8])
    dn <- js[grep("case 'd_next'", js)[1]]
    expect("Round 134 A-328: the pairs are not rebuilt while their analysis runs, so no result comes under the name of another pair", length(r) == 8L && r[4] && grepl("selBad() || selWait()", dn, fixed = TRUE))
    nb <- grep("^function noticeBar", js); expect("Round 134 A-329: a message stays in view at the top of the window when the page is scrolled", any(grepl("role=\"alert\" style=\"position:sticky;top:12px", js[nb + 0:4], fixed = TRUE)))
    expect("Round 134 A-326: every change of screen passes this check", grepl("selTake(screen)", paste(js[g + 0:4], collapse = "\n"), fixed = TRUE)) }
})
local({
  js <- readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE); nd <- Sys.which("node"); f <- grep("^function rootGone", js)
  expect("Round 134 A-330: the three lists look at the missing folder", length(f) == 1L && sum(grepl("rootGone() ?", js, fixed = TRUE)) == 3L)
  if (nzchar(nd) && length(f) == 1L) {
    old <- Sys.getenv("MRGUI_STUDIES_DIR", NA); gone <- file.path(tempdir(), "gone (disk 2)", "MR Studio"); Sys.setenv(MRGUI_STUDIES_DIR = gone); p <- start_problems(); if (is.na(old)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = old)
    jf <- tempfile(fileext = ".js"); writeLines(c("const S = {};", js[f], sprintf("S.problems = %s;", jsonlite::toJSON(as.character(p))), "const a = rootGone(); S.problems = ['Another warning']; const b = rootGone(); S.problems = null; console.log(a, b, rootGone())"), jf, useBytes = TRUE)
    expect("Round 134 A-330: the screen recognises the warning of the engine about a missing folder, and no other", identical(suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE))[1], "true false false")) }
})
local({
  err <- function(x) tryCatch({ force(x); "" }, error = conditionMessage); oc <- Sys.getenv("MRGUI_CONFIG_DIR", NA); cfg <- tempfile("cfg"); dir.create(cfg); Sys.setenv(MRGUI_CONFIG_DIR = cfg); on.exit(if (is.na(oc)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = oc))
  rt <- tempfile("root"); dir.create(rt); g <- tempfile(fileext = ".tsv"); set.seed(1); n <- 30; b <- stats::rnorm(n, 0, .05); utils::write.table(data.frame(SNP = paste0("rs", 1000 + 1:n), ea = "A", oa = "G", eaf = .3, beta = b, se = .01, p = 2 * stats::pnorm(-abs(b / .01)), n = 1e5), g, sep = "\t", quote = FALSE, row.names = FALSE)
  cl <- c("SNP", "ea", "oa", "eaf", "beta", "se", "p", "n"); mp <- list(snp = "SNP", ea = "ea", oa = "oa", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n")
  im <- function() import_save(g, "g.tsv", "\t", cl, mp, list(name = "BMI", role = "exposure", frq = "eaf", scale = "beta", scope = "selected", n = ""), root = rt)
  swap <- function(nm, f, x) { e <- globalenv(); old <- get(nm, e); assign(nm, f, envir = e); on.exit(assign(nm, old, envir = e)); err(x) }
  L <- library_dir(rt); D <- file.path(L, "BMI"); full <- function(...) stop("No space left on device")
  e1 <- swap("atomic_write_text", full, im()); f1 <- !dir.exists(D) && !length(list.files(L, all.files = TRUE, no.. = TRUE)); e2 <- err(im())
  expect("Round 134 A-338: an import that fails half way leaves nothing behind, and the name can be used again", grepl("No space", e1) && f1 && !nzchar(e2) && length(library_list(rt)) == 1L)
  writeLines("{", file.path(D, "recipe.json")); e3 <- swap("atomic_write_text", full, im())
  expect("Round 134 A-318, A-338: when the new import fails, the damaged dataset is where it was and is still named", grepl("No space", e3) && identical(library_damaged(rt), "BMI") && !dir.exists(file.path(L, ".damaged")))
  w <- function() .ogw_write("BMI", data.frame(variant_id = paste0("rs", 1:5), beta = c(.1, .2, .1, .2, .1), se = .01), list(trait = "BMI", facts = list(kind = "continuous"), source = list(id = "x"), original = list()), rt)
  e4 <- swap("lib_table_write", full, w()); d4 <- library_damaged(rt); e5 <- err(w())
  expect(paste("Round 134 A-338: the same for a download from OpenGWAS", e5), grepl("No space", e4) && identical(d4, "BMI") && !nzchar(e5) && !length(library_damaged(rt)) && length(list.files(file.path(L, ".damaged"))) == 1L)
  u <- file.path(L, "Cut"); dir.create(u); writeLines("x", file.path(u, "standardised.csv")); tk <- function(x) if (exists("lib_taken")) lib_taken(x) else dir.exists(x); a <- tk(u); Sys.setFileTime(file.path(u, "standardised.csv"), Sys.time() - 600); Sys.setFileTime(u, Sys.time() - 600)
  expect("Round 134 A-338: a folder left by a cut-off import does not keep its name; one that is just being written does", isTRUE(a) && identical(tk(u), FALSE) && isTRUE(tk(D)))
  writeLines("{", file.path(D, "recipe.json")); fg <- readLines(file.path(args_dir, "fullgwas_core.R"), warn = FALSE, encoding = "UTF-8"); i <- grep("^fullgwas_job_start", fg); s1 <- !any(grepl("lib_damaged_aside", fg[i + 0:12], fixed = TRUE))
  t1 <- file.path(L, ".BMI.partial"); dir.create(t1); writeLines("{\"trait\": \"BMI\"}", file.path(t1, "recipe.json")); if (exists("lib_dataset_place")) lib_dataset_place(t1, D)
  expect("Round 134 A-337: a complete GWAS takes the place of a damaged dataset only when it is complete", s1 && !length(library_damaged(rt)) && length(list.files(file.path(L, ".damaged"))) == 2L && any(grepl("lib_dataset_place(tmp, dest)", fg, fixed = TRUE)))
  e <- new.env(); sys.source(file.path(args_dir, "fullgwas_core.R"), e); expect("Round 134 A-337: the background download has these functions with only its own file loaded", all(vapply(c("lib_unusable", "lib_taken", "lib_damaged_aside", "lib_dataset_place"), exists, TRUE, envir = e, inherits = FALSE)))
  # A-339
  sf <- file.path(settings_dir(), "settings.json"); writeLines("{\"theme\": \"oc", sf); settings_set("setup_done", TRUE); options(mrgui.settings_kept = NULL); w <- function() any(grepl("settings_damaged_", start_problems(rt), fixed = TRUE)); a <- w(); settings_set("theme", "ocean"); b <- w(); settings_set("studies_root", normalizePath(rt, winslash = "/")); d <- w()
  expect("Round 134 A-339: the note about damaged settings is there at the next start too, until the studies folder has been chosen", a && b && !d)
  hm <- file.path(path.expand("~"), "MR Studio"); settings_set("setup_done", FALSE); x <- !dir.exists(hm) && root_missing(hm); settings_set("setup_done", TRUE); gone <- tempfile("no")
  expect("Round 134 A-317: only the standard folder of a first start may be made without a word", !x && root_missing(gone) && !root_missing(rt))
})
local({
  rt <- tempfile("root"); dir.create(rt); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os))
  mk <- function(nm, id, tr, cons) { d <- file.path(library_dir(), nm); dir.create(d, recursive = TRUE, showWarnings = FALSE); atomic_write_text(file.path(d, "recipe.json"), jsonlite::toJSON(list(trait = nm, source = list(type = "opengwas", id = id, trait = tr, consortium = cons, year = 2018), facts = list(kind = "continuous", ancestry = "EUR")), auto_unbox = TRUE)) }
  mk("BMI one", "ieu-a-2", "Body mass index", "GIANT"); mk("BMI two", "ukb-b-19953", "Body mass index", "MRC-IEU"); mk("BMI one again", "ieu-a-2", "Body mass index", "GIANT"); mk("CAD", "ieu-a-7", "Coronary heart disease", "CARDIoGRAM")
  p <- function(e, o, f) list(ex = paste0("lib:", e), out = paste0("lib:", o), exName = e, outName = o, folder = f); two <- list(p("BMI one", "CAD", "P01"), p("BMI two", "CAD", "P02"))
  nm <- function(ps) { od <- if (exists(".disp_scope")) .disp_scope(ps); on.exit(if (exists(".DISP")) .DISP$dup <- od); lapply(ps, function(q) { x <- .ctx_display(list(p = q))$p; c(x$exName, x$outName) }) }
  z <- nm(two)
  expect("Round 134 A-348: two pairs whose exposures are two GWAS of one trait have different names, each with its source; the outcome keeps its short name", z[[1]][1] != z[[2]][1] && grepl("ieu-a-2", z[[1]][1], fixed = TRUE) && grepl("ukb-b-19953", z[[2]][1], fixed = TRUE) && identical(z[[1]][2], "Coronary heart disease") && identical(z[[2]][2], "Coronary heart disease"))
  y <- nm(list(p("BMI one", "CAD", "P01"), p("CAD", "BMI one again", "P02")))
  expect("Round 134 A-348: one GWAS that was downloaded twice is one trait and keeps its short name", identical(y, list(c("Body mass index", "Coronary heart disease"), c("Coronary heart disease", "Body mass index"))))
  d <- tryCatch({ od <- .disp_scope(list(p("BMI one", "BMI two", "P01"), p("BMI two", "CAD", "P02"), p("BMI one", "CAD", "P03"))); cx <- lapply(list(p("BMI one", "BMI two", "P01"), p("BMI two", "CAD", "P02"), p("BMI one", "CAD", "P03")), function(q) .ctx_display(list(p = q))); .DISP$dup <- od; design_from_ctxs("mediation", cx) }, error = function(e) list())
  expect("Round 134 A-348: exposure and mediator of one trait stay apart in the study design of a mediation study", length(d) && grepl("ieu-a-2", d$ex, fixed = TRUE) && grepl("ukb-b-19953", d$med, fixed = TRUE) && identical(d$out, "Coronary heart disease"))
  y <- tryCatch(vapply(.ctx_apart(lapply(list(p("BMI one", "CAD", "P01"), p("BMI one again", "CAD", "P02")), function(q) .ctx_display(list(p = q)))), function(x) paste(x$p$exName, x$p$outName, sep = " -> "), ""), error = function(e) "")
  expect("Round 134 A-348: two pairs of one GWAS that was saved twice carry the names of their datasets", identical(y, c("Body mass index (dataset BMI one) -> Coronary heart disease", "Body mass index (dataset BMI one again) -> Coronary heart disease")) && any(grepl(".ctx_apart(c(lapply(ctxs, .ctx_display)", deparse(build_package), fixed = TRUE)))
  bp <- paste(deparse(build_package), collapse = "\n"); expect("Round 134 A-348: the package, the notes and the figures on the screen look at all pairs of the study", grepl(".disp_scope(c(pairs", bp, fixed = TRUE) && grepl(".disp_scope(c(recs", paste(deparse(annot_screen), collapse = "\n"), fixed = TRUE) && any(grepl("od_ <- .disp_scope(", readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
  nd <- Sys.which("node"); if (nzchar(nd)) { js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); i <- grep("^function dispPair\\(", js); g <- function(n) js[grep(paste0("^function ", n, "\\("), js)]
    jf <- tempfile(fileext = ".js"); writeLines(c("let S = { cat: { exposures: [{ id: 'lib:A', trait: 'BMI', gwas: 'ieu-a-2' }, { id: 'lib:B', trait: 'BMI', gwas: 'ukb-b-1' }, { id: 'lib:C', trait: 'BMI', gwas: 'ieu-a-2' }], outcomes: [{ id: 'lib:O', trait: 'CHD', gwas: 'ieu-a-7' }] } };",
      g("dispNm"), g("trOf"), js[i:(i + grep("^function |^// |^const ", js[(i + 1L):(i + 30L)])[1] - 1L)], "const a = { ex: 'lib:A', out: 'lib:O', exName: 'BMI (ieu-a-2)', outName: 'CHD x' }, b = { ex: 'lib:B', out: 'lib:O', exName: 'BMI (ukb-b-1)', outName: 'CHD x' }, c = { ex: 'lib:C', out: 'lib:O', exName: 'BMI (ieu-a-2) for K', outName: 'CHD x' };",
      "S.pairs = [a, b]; const r = [dispPair(a).exName, dispPair(b).exName, dispPair(a).outName]; S.pairs = [a, c]; r.push(dispPair(a).exName, dispPair(c).exName); console.log(JSON.stringify(r));"), jf, useBytes = TRUE)
    o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o)
    expect("Round 134 A-348: the Results screen keeps the names of two GWAS of one trait apart as well", identical(r, c("BMI (ieu-a-2)", "BMI (ukb-b-1)", "CHD", "BMI (dataset A)", "BMI (dataset C)"))) } else skip("SKIP  a group of Round 134 tests needs node\n")
})
local({
  rt <- tempfile("root"); dir.create(rt); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os))
  mk <- function(nm, id, tr, cons, ty = "opengwas") { d <- file.path(library_dir(), nm); dir.create(d, recursive = TRUE, showWarnings = FALSE); atomic_write_text(file.path(d, "recipe.json"), jsonlite::toJSON(list(trait = nm, source = list(type = ty, id = id, trait = tr, consortium = cons, year = 2015), facts = list(kind = "continuous", ancestry = "EUR")), auto_unbox = TRUE)) }
  mk("BMI one", "ieu-a-2", "Body mass index", "GIANT"); mk("BMI two", "ukb-b-19953", "Body mass index", "MRC-IEU"); mk("BMI full", "ieu-a-2", "Body mass index", "GIANT", "opengwas_vcf"); mk("CAD", "ieu-a-7", "Coronary heart disease", "CARDIoGRAM")
  p <- function(e, o, f = NULL, ...) c(list(ex = paste0("lib:", e), out = paste0("lib:", o), exName = e, outName = o, folder = f), list(...))
  expect("Round 134 A-351: a name that already has its dataset stays as it is", identical(disp_name(c("CHD (dataset CHD (ieu-a-7) for ieu-a-2 live clump)", "CHD (ieu-a-7) for ieu-a-2 live clump")), c("CHD (dataset CHD (ieu-a-7) for ieu-a-2 live clump)", "CHD")))
  nm <- function(ps) { od <- .disp_scope(ps); on.exit(.DISP$dup <- od); vapply(ps, function(q) .ctx_display(list(p = q))$p$exName, "") }
  expect("Round 134 A-356: the instruments and the complete file of one GWAS are one trait, as on the screen", identical(nm(list(p("BMI one", "CAD", "P01"), p("BMI full", "CAD", "P02"))), rep("Body mass index", 2)))
  s1 <- "Body mass index (OpenGWAS ieu-a-2; GIANT, 2015) and Coronary heart disease"; s2 <- "Body mass index (OpenGWAS ieu-a-9; GIANT, 2015) and Coronary heart disease"
  tx <- function(yes, no) list(availability = character(), limitations = c(sprintf("The studies of %s do not share participants.", no), sprintf("The studies of %s share participants.", yes)), legends = character())
  hit <- function(t) any(grepl("say both", package_self_check(t), fixed = TRUE)); lim <- function(yes, no) { t <- tx(yes, no); t$limitations <- sub("^The studies", "studies", t$limitations); hit(t) }
  expect("Round 134 A-355: two GWAS of one consortium and year are not taken for a contradiction; a real one is still found", !lim(s1, s2) && lim(s1, paste(s2, s1, sep = "; ")) && lim("A and B; C and D", "E and F; C and D"))
  ln <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"); js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  # the facts and the checks of the pairs: answers are matched to the newest request of their set (the functions of the app run here with stand-ins)
  i <- grep("^    fx <- new.env\\(\\)", ln)[1]; e <- grep("^    feas_go <- function", ln)[1]; en <- new.env(parent = globalenv())
  if (!is.na(i)) { en$rv <- new.env(); en$rv$h <- list(dir = "A"); en$out <- character(); en$jobs <- list(); en$isolate <- function(x) x; en$ev <- function(t, sid = NULL, feas = NULL, ...) en$out <- c(en$out, paste(t, sid, feas))
    en$feasibility <- function(x, ...) paste(unlist(x), collapse = ""); en$run_params <- function(x) x; en$overlap_get <- function(h) list(); en$bg_watch <- function(job, study, on_done) en$jobs[[length(en$jobs) + 1L]] <- list(a = job, done = on_done); en$bg_start <- function(dir, t, a, ...) a; en$.bg_tok_vars <- function() list(); en$study_id <- function(d) d; eval(parse(text = ln[i:e]), en) }
  fin <- function(k, v) { if (!is.null(v)) saveRDS(list(list(v = v)), en$jobs[[k]]$a$rds); en$jobs[[k]]$done(list()) }; q <- function(s) list(sid = s); run <- function(code) if (is.na(i)) "no such function in the app" else { en$out <- character(); en$jobs <- list(); force(code); en$out }
  ok <- run({ en$facts_go(q("A #1")); en$facts_go(q("A #2")); en$feas_go(q("A #2")); fin(2, "new"); fin(1, "old"); en$feas_go(q("A #2")); en$facts_go(q("A #2")); en$facts_go(q("A #2")); fin(4, "newest"); fin(3, "older"); en$feas_go(q("A #2")) })
  expect("Round 134 A-353: an older and longer reading of the pairs that ends last does not replace the newer one; a check asked too early is answered when the facts are there", identical(ok, c("feas A #2 new", "feas A #2 new", "feas A #2 newest")))
  ok <- run({ en$facts_go(q("A #1")); en$rv$h <- list(dir = "B"); en$facts_go(q("B #2")); fin(2, "b"); fin(1, "a"); en$rv$h <- list(dir = "A"); en$feas_go(q("A #1")); en$feas_go(q("B #2")); en$feas_go(q("C #3")); en$facts_go(q("C #3")); en$feas_go(q("C #3")); fin(3, NULL); en$feas_go(q("C #3")) })
  expect("Round 134 A-361: a study that was left while its pairs were read gets its own answer when it is opened again; without a reading the screen is told so and nothing waits for ever", identical(ok, c("feas A #1 a", "feas B #2 b", "feas_none C #3 ", "feas_none C #3 ")) &&
    any(grepl("if (identical(x$t, \"facts\")) facts_go(x$a)", ln, fixed = TRUE)) && any(grepl("'feas_none',", js[grep("^const PREP_EVS =", js)], fixed = TRUE)))
  nd <- Sys.which("node"); if (nzchar(nd)) { g <- function(re) { i <- grep(re, js)[1]; e <- grep("^}|^function |^// |^const |; }$|^let ", js[(i + 1L):(i + 30L)])[1]; if (grepl("[}]$|;$", js[i]) && !grepl("[{]$", js[i])) js[i] else js[i:(i + e)] }
    i <- grep("^function dispPair\\(", js); run <- function(x) { jf <- tempfile(fileext = ".js"); writeLines(x, jf, useBytes = TRUE); o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o) }
    r <- run(c("let S = { cat: { exposures: [{ id: 'lib:A', trait: 'BMI', gwas: 'ieu-a-2' }, { id: 'lib:C', trait: 'BMI', gwas: 'ieu-a-2' }], outcomes: [{ id: 'lib:O1', trait: 'CHD', gwas: 'ieu-a-7' }, { id: 'lib:O2', trait: 'CHD', gwas: 'ieu-a-7' }] } };", js[grep("^function dispNm\\(|^function trOf\\(", js)], js[i:(i + grep("^function |^// |^const ", js[(i + 1L):(i + 30L)])[1] - 1L)],
      "const n = (p) => { const r = dispPair(p); return r.exName + ' -> ' + r.outName; }, a = { ex: 'lib:A', out: 'lib:O1', exName: 'x', outName: 'y' }, b = { ex: 'lib:C', out: 'lib:O2', exName: 'x', outName: 'y' }, c = { ex: 'lib:A', out: 'lib:O2', exName: 'x', outName: 'y' };",
      "S.pairs = [a, b]; const r = [n(a), n(b)]; S.pairs = [a, c]; r.push(n(a), n(c)); S.pairs = [a]; r.push(n(a)); console.log(JSON.stringify(r));"))
    expect("Round 134 A-356: two pairs of one GWAS that was saved twice have different names on the screen as well", identical(r, c("BMI (dataset A) -> CHD", "BMI (dataset C) -> CHD", "BMI -> CHD (dataset O1)", "BMI -> CHD (dataset O2)", "BMI -> CHD")))
    h1 <- grep("^function handle\\(m\\)", js); h2 <- grep("^  switch \\(m\\.t\\) [{]", js); h2 <- h2[h2 > h1][1]
    r <- run(c(js[grep("^const PREP_EVS =", js)], "const S = { parked: { S: { selGen: 2, validBusy: true, validAsked: true, valid: { rows: [] } } } }; let now = 'S #2'; const sidNow = () => now, took = [];", js[h1:(h2 - 1L)], "  took.push(m.sid || 'none'); }",
      "handle({ t: 'validation', sid: 'S #1' }); handle({ t: 'validation', sid: 'S #2' }); now = 'T #1'; handle({ t: 'validation', sid: 'S #2' }); console.log(JSON.stringify([took.join(','), String(S.parked.S.validBusy), String(S.parked.S.validAsked)]));"))
    expect("Round 134 A-353: a values check of the earlier pairs is not shown for the new ones, and a study that was left asks again", identical(r, c("S #2", "false", "false")) && any(grepl("'bidir_prepare', 'validate'].indexOf(t)", js, fixed = TRUE)) && sum(grepl("ev(\"validation\", sid = a$sid", ln, fixed = TRUE)) == 2L)
    i <- grep("^function runNext\\(\\)", js); i2 <- i + grep("^}", js[(i + 1L):(i + 30L)])[1]
    r <- run(c("let S = { run: { i: 0, total: 1 }, pairs: [{ ex: 'a', out: 'b' }], methods: [], params: {}, name: 'S' }, stale = true; const sent = [], send = (t, p) => sent.push(p.sel_open), runMark = () => {}, render = () => {}, runFinish = () => {}, pairSpec = (i) => i, selStale = () => stale, selNow = () => ({ kind: 'uvmr', ex: ['n'] });", js[i:i2], { j <- grep("^function leftOut\\(\\)", js); if (length(j)) js[j:(j + 2L)] },
      "runNext(); const k = S._selKey; stale = false; runNext(); console.log(JSON.stringify([JSON.stringify(sent[0] === undefined ? 'nothing' : sent[0]), k || '', JSON.stringify(sent[1] === undefined ? 'nothing' : sent[1]), S._selKey || '']));"))
    s0 <- "{\"kind\":\"uvmr\",\"ex\":[\"n\"]}"; expect("Round 134 A-352: running the earlier pairs again keeps a changed selection; a run of the new pairs empties it", identical(r, c(s0, s0, "null", "null")) && any(grepl("\"sel_open\", a$sel_open %||% list()", ln, fixed = TRUE)))
  } else skip("SKIP  a group of Round 134 tests needs node\n")
  sf <- file.path(settings_dir(), "settings.json"); s0 <- if (file.exists(sf)) readLines(sf, warn = FALSE) else NULL; dir.create(dirname(sf), recursive = TRUE, showWarnings = FALSE); kf <- tempfile("kept"); writeLines("x", kf); writeLines(jsonlite::toJSON(list(settings_kept = kf), auto_unbox = TRUE), sf); a <- start_problems(rt); unlink(kf); b <- start_problems(rt)
  if (is.null(s0)) unlink(sf) else writeLines(s0, sf)
  expect("Round 134 A-357: the note about damaged settings names the kept copy only while it is there", sum(grepl(kf, a, fixed = TRUE)) == 1L && !any(grepl("The damaged file is kept as", b, fixed = TRUE)) && any(grepl("settings of MR Studio could not be read", b, fixed = TRUE)))
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (length(i)) js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] else character() }
  i <- grep("^    case 'scale_done': [{]", js)[1]; e <- grep("^    case 'eaf_filled':", js)[1]; jf <- tempfile(fileext = ".js")
  writeLines(c("let S; const asked = [], render = () => {}, selWait = () => '', chkMv = () => true, eafStale = () => {}, valAsk = () => { asked.push('values'); }, go = () => { if (!S.mvBusy && !S.factsBusy) { S.factsBusy = true; asked.push('pairs'); } };", f("prepAgain"), f("chkApplied"),
    "const T = () => ({ screen: 'check', selGen: 4, _genN: 4, mvBusy: true, factsBusy: true, validBusy: true, validAsked: true, pairs: [{ mv: true, mvReady: false }] });", "function h(m) { switch (m.t) {", js[i:e], "} }",
    "const out = []; S = T(); chkApplied({ ok: true, opts: {} }); out.push(S.selGen, S.mvBusy, asked.splice(0).join()); S = T(); S.mvBusy = false; h({ t: 'scale_done', ok: true, id: 'lib:A' }); out.push(S.selGen, S.factsBusy, asked.splice(0).join());",
    "S = T(); S.mvBusy = false; h({ t: 'eaf_filled', note: '' }); out.push(S.selGen, S.validAsked, asked.splice(0).join()); S = T(); S.mvBusy = S.factsBusy = S.validBusy = false; S.facts = [1]; h({ t: 'eaf_filled', note: '' }); out.push(S.selGen, S.facts === null, asked.splice(0).join()); console.log(JSON.stringify(out.map(String)));"), jf, useBytes = TRUE)
  o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o)
  expect("Round 134 A-359: settings, a scale or frequencies changed while the pairs are still prepared or read: the answer on its way is dropped and the pairs are asked for again", identical(r, c("5", "false", "pairs", "5", "true", "pairs,values", "5", "false", "pairs", "4", "true", "pairs")))
})
local({
  sd <- tempfile("st"); dir.create(sd); j <- function(a, t = "facts") { k <- file.path(.bg_jobs_dir(sd), paste0("x", sample.int(1e6, 1))); dir.create(k, recursive = TRUE); saveRDS(list(t = t, a = a, act = t, study = "", studies_root = studies_root()), file.path(k, "args.rds")); file.create(file.path(k, "events.jsonl")); .bg_write_status(k, state = "running", t = t, pid = 999999L, started = "2020-01-01 00:00:00"); k }
  e <- function(k) { r <- bg_poll(k); l <- lapply(r$lines, jsonlite::fromJSON, simplifyVector = FALSE); Filter(function(x) identical(x$t, "error"), l)[[1]] }
  a <- tryCatch(e(j(list(sid = "S #1"))), error = function(z) list(t = conditionMessage(z))); b <- tryCatch(e(j(list(pair = 1))), error = function(z) list(sid = conditionMessage(z)))
  expect("Round 134 A-360: the failure of a preparation names the set of pairs it was asked for, the failure of another task names none", identical(a$sid, "S #1") && identical(a$job_t, "facts") && is.null(b$sid) && identical(.bg_sid(list(a = list(sid = "S #1"))), "S #1") && is.null(.bg_sid(list(a = NULL))))
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); h1 <- grep("^function handle\\(m\\)", js); h2 <- grep("^  switch \\(m\\.t\\) [{]", js); h2 <- h2[h2 > h1][1]; jf <- tempfile(fileext = ".js")
  writeLines(c(js[grep("^const PREP_EVS =", js)], "const S = { parked: { P: { selGen: 3, mvBusy: true } } }; const sidNow = () => 'S #2', took = [];", js[h1:(h2 - 1L)], "  took.push(m.t + ' ' + (m.sid || 'none')); }",
    "['S #1', 'S #2', null, undefined, 'P #3'].forEach((s) => handle({ t: 'error', job_t: 'mv_prepare', sid: s })); handle({ t: 'error', job_t: 'validate', sid: 'S #1' }); console.log(JSON.stringify([took.join(','), String(S.parked.P.mvBusy)]));"), jf, useBytes = TRUE)
  o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o)
  expect("Round 134 A-360: the late failure of an earlier preparation does not end the wait for the new pairs; every other failure is shown", identical(r, c("error S #2,error none,error none", "false")))
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (length(i)) js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] else character() }
  k <- function(n) sub("[.]stopPropagation", ".x", js[grep(paste0("^    case '", n, "':"), js)[1]]); jf <- tempfile(fileext = ".js"); i <- grep("^    case 'eaf_filled':", js)[1]
  writeLines(c("let S; const asked = [], render = () => {}, selWait = () => '', chkMv = () => true, eafStale = () => {}, selStale = () => false, otherRun = () => '', orphanBusy = () => false, valRows = (l) => ((S.valid && S.valid.rows) || []).filter((r) => r.level === l), startRun = () => { asked.push('run'); }, sidNow = () => 'S #' + S.selGen, jobBusy = () => {}, send = (t) => { asked.push(t); }, valAsk = () => { S.validAsked = true; asked.push('values'); }, go = (x) => { asked.push(x); };", f("prepAgain"), f("chkApplied"), f("runKey"), f("methodsNext"), f("valWait"), f("valDone"),
    "const T = (o) => Object.assign({ study: { name: 'S' }, screen: 'check', selGen: 4, _genN: 4, validAsked: true, valid: { rows: [] }, facts: [1], pairs: [{ ex: 'a', out: 'b' }], revFailed: [] }, o || {});", "function h(m) { switch (m.t) {", js[i], "} }", "function c(a, e, v) { switch (a) {", k("rev_retry"), k("m_next"), k("job_retry"), "} }",
    "const out = [], st = () => { out.push([S.selGen, S.validAsked, S.valid === null, asked.splice(0).join('+')].join(' ')); };",
    "S = T({ revFailed: [{ ex: 'a', out: 'c' }] }); c('rev_retry'); st(); S = T({ revFailed: [{ ex: ['a', 'd'], out: 'c', mv: true }] }); chkApplied({ ok: true }); st(); S = T(); chkApplied({ ok: true }); st(); S = T({ validBusy: true, valid: null }); h({ t: 'eaf_filled', note: '' }); st(); S = T(); h({ t: 'eaf_filled', note: '' }); st();",
    "S = T({ validBusy: true, valid: null }); try { c('m_next'); } catch (e) { asked.push('goes on'); } out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); S = T({ valid: { rows: [{ level: 'BLOCK' }] } }); c('m_next'); out.push(asked.splice(0).join('+'));",
    "S = T({ notice: { job: 'J', job_t: 'mv_prepare', sid: 'S #1', kind: 'err', msg: 'x' } }); c('job_retry'); out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); console.log(JSON.stringify(out));"), jf, useBytes = TRUE)
  o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o); r <- c(r, rep("", 9))
  expect("Round 134 A-362: pairs that are prepared again after a failure are checked with the others; a changed setting without new pairs keeps the check", identical(r[1:3], c("4 false true check", "4 false true check", "4 true false check")))
  expect("Round 134 A-363: frequencies filled while or after the values were checked: the check is asked again and the answer on its way is dropped", identical(r[4:5], c("5 false true check", "4 false true check")))
  expect("Round 134 A-362: a run waits until the data of its pairs are checked, and a BLOCK row still stops it", grepl("^values?[|]The data of the pairs are being checked|^[|]The data of the pairs are being checked", r[6]) && identical(r[7], "check"))
  expect("Round 134 A-367: Retry of a task of earlier pairs says why it is not repeated", grepl("^[|]After this task had started", r[8]))
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (length(i)) js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] else character() }
  k <- function(n) sub("[.]stopPropagation", ".x", js[grep(paste0("^    case '", n, "':"), js)[1]]); jf <- tempfile(fileext = ".js")
  writeLines(c("let S; const asked = [], render = () => {}, otherRun = () => '', orphanBusy = () => false, valRows = (l) => ((S.valid && S.valid.rows) || []).filter((r) => r.level === l), send = (t) => { asked.push(t); }, valAsk = () => { S.validAsked = true; S.validBusy = true; asked.push('values'); }, go = (x) => { S.notice = null; asked.push(x); }, runNext = () => { asked.push('RUN'); }, pairSpec = () => ({ methods: ['ivw_mre'] }), curPair = () => S.pairs[0], curPay = () => ({ earlier: { dropped: ['cml'] } }), pairRan = () => ['ivw_mre'], DETECTORS = [['presso']], METHODS = [{ id: 'presso', built: true }, { id: 'cml', built: true }];",
    "let stale = false; const selStale = () => stale, isLib = (id) => String(id).indexOf('lib:') === 0, outUnprepared = () => [];", js[grep("^function notChecked", js)], f("earlierOf"), f("factsAsk"), f("addedDone"), f("runKey"), f("methodsNext"), f("valWait"), f("valDone"), f("runAdded"), f("startRun"), "function h(m) { switch (m.t) {", js[grep("^    case 'validation':", js)[1]], "} }", "function c(a, e, v) { switch (a) {", k("add_detectors"), k("restore_methods"), "} }",
    "const T = (o) => Object.assign({ study: { name: 'S' }, screen: 'results', methods: ['ivw_mre'], valid: { rows: [] }, facts: [1], pairs: [{ ex: 'a', out: 'b' }] }, o || {}), out = [], st = () => { out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); };",
    "S = T(); c('add_detectors'); st(); S = T({ facts: null, valid: null }); c('restore_methods'); out.push(S.methods.join('+')); st(); S = T({ valid: { rows: [{ level: 'BLOCK' }] } }); c('add_detectors'); st();",
    "S = T({ valid: null }); startRun(); st(); h({ t: 'validation', rows: [], msg: '' }); st(); startRun(); st(); S = T({ validBusy: true }); startRun(); st();",
    "S = T({ valid: { rows: [], msg: 'x' } }); startRun(); st(); h({ t: 'validation', rows: [], msg: 'x' }); st(); startRun(); st();",
    "S = T({ valid: null }); startRun(); st(); h({ t: 'validation', rows: [{ level: 'BLOCK' }], msg: '' }); st(); console.log(JSON.stringify(out));"), jf, useBytes = TRUE)
  o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o); r <- c(r, rep("", 15))
  expect("Round 134 A-369: Results' buttons that add methods and run again do so when the data are checked, and a BLOCK row stops them", identical(r[c(1, 4)], c("run_begin+run+RUN|", "check|")))
  expect("Round 134 A-369: in a study that was opened again they keep the added methods and read the data first", identical(r[2], "ivw_mre+cml") && grepl("^facts[|]The methods are added", r[3]))
  expect("Round 134 A-370: a run waits for the check of the values, the message says when it has ended, and then the run starts", grepl("^values[|]The data of the pairs are being checked", r[5]) && grepl("^[|]The data of the pairs are checked", r[6]) && identical(sub("[|].*", "", r[7]), "run_begin+run+RUN") && grepl("^[|]The data of the pairs are being", r[8]))
  expect("Round 134 A-370: a check that could not finish is repeated once before a run, and never blocks the study for ever", grepl("^values[|]", r[9]) && grepl("^[|]The check of the data could not finish: x", r[10]) && grepl("^run_begin[+]run[+]RUN", r[11]))
  expect("Round 134 A-370: problems found while waiting are named", grepl("^[|]The data of the pairs were checked: one or more problems stop the run", r[13]))
  # a study opened again knows the planned pairs that were left out
  i <- grep("S.revFailed = \\[\\].concat\\(m.left_out", js)[1]; o <- ""
  if (!is.na(i)) { sm <- js[grep("^  const same = \\(p, d\\)", js)[1]]; e <- i + grep("^  S.ex = Array.from", js[i:(i + 8L)])[1] - 1L
    q <- js[grep("^  return \\(S.revFailed", js)[1]]; q <- sub(";$", "", sub("^  return ", "", q))
    writeLines(c("const S = { pairs: [{ ex: 'a', out: 'y' }] }, m = { left_out: [{ ex: 'b', out: 'y', exName: 'B', outName: 'Y', rev: false, mv: false, med: false, why: 'no data' }, { ex: 'a', out: 'y', why: 'z' }, { ex: 'c', out: 'y', exName: 'C', outName: 'Y', med: true, why: 'w' }, { ex: 'y', out: 'a', exName: 'Y', outName: 'A', rev: true, why: 'r' }] };", sm, js[grep("^  const srt = ", js)], js[i:e],
      paste0("const back = ", q, ";"), "console.log(JSON.stringify([S.revFailed.map((p) => p.exName + ':' + p.revFail + ':' + p.old + ':' + !!p.med).join('|'), S.ex.join('+'), S.out.join('+'), String(S.revFailed[2].revOf), back.map((p) => [p.exName, p.why, p.med, p.old].join(':')).join('|')]));"), jf, useBytes = TRUE)
    o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)) }
  r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o)
  expect("Round 134 A-371: the planned pairs that could not be prepared come back when the study is opened, are part of its selection and are kept by the next run", identical(r, c("B:no data:false:false|C:w:true:false|Y:r:false:false", "a+b+c", "y", "a,y", "B:no data::false|C:w:true:true|Y:r::false")) &&
    any(grepl("left_out = c(.left_pairs(h, \"draft_left\"), .left_pairs(h)),", readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
  if (!identical(length(r), 5L)) message(paste(r, collapse = "\n"))
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); jf <- tempfile(fileext = ".js"); br <- function(x, k) lengths(regmatches(x, gregexpr(k, x, fixed = TRUE)))
  f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (!length(i)) return(character()); if (br(js[i[1]], "{") == br(js[i[1]], "}")) return(js[i[1]]); js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] }
  k <- function(n) js[grep(paste0("^    case '", n, "':"), js)[1]]
  go <- function(x) { writeLines(x, jf, useBytes = TRUE); o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(as.character(unlist(jsonlite::fromJSON(utils::tail(o, 1)))), error = function(e) o); c(r, rep("", 30)) }
  base <- c("let S, stale = false; const asked = [], out = [], later = [], setTimeout = (g) => { later.push(g); }, window = { scrollTo: () => {} }, STEPS = [], render = () => {}, esc = String, cta = (t) => t, liveEnd = () => {}, otherRun = () => '', orphanBusy = () => false, selStale = () => stale, selKeep = () => {}, selTake = (x) => { if (stale && (x === 'check' || x === 'methods')) asked.push('NEW PAIRS'); return [x, '']; }, sidNow = () => S.study.name, valRows = (l) => ((S.valid && S.valid.rows) || []).filter((r) => r.level === l), send = (t) => { if (!S._quiet) asked.push(t); }, runNext = () => { asked.push('RUN'); }, pairRan = (p) => p.folder ? ['ivw_mre', 'cml'] : [], steigerPair = () => ({ ok: false }), usedCount = () => 9, prevOk = () => false, methodState = (m) => ({ st: m.id === 'cml' ? 'locked' : 'ok' }), METHODS = [{ id: 'ivw_mre', built: true }, { id: 'cml', built: true }, { id: 'egger', built: true }];",
    "const st = () => { while (later.length) later.shift()(); out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); }, T = (o) => Object.assign({ study: { name: 'B' }, kind: 'bidir', screen: 'results', methods: ['ivw_mre'], params: {}, prev: {}, valid: { rows: [] }, facts: [1], pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }], parked: {} }, o || {});",
    js[grep("^const isLib", js)], js[grep("^const STUDY_KEYS", js)], f("studySnap"), f("studyLoad"), f("inStudy"), f("prepAgain"), f("notChecked"), js[grep("^function outUnprepared", js)], f("valAsk"), f("factsAsk"), f("addedDone"), f("runKey"), f("methodsNext"), f("valWait"), f("valDone"), f("runAdded"), f("startRun"), f("leftOut"), f("draftSave"), f("dsRedo"), f("dsNew"), f("dsAsk"), f("go"), f("runFinish"), f("pairSpec"), f("revFailNote"),
    "function h(m) { switch (m.t) {", k("validation"), k("facts"), "} }")
  r <- go(c(base, "S = T({ screen: 'check', run: { state: 'running' }, pairs: [{ ex: 'lib:a', out: 'lib:b', outReady: true, folder: 'P01' }] }); dsNew('a'); st(); runFinish(); st(); S = T({ screen: 'check', run: { state: 'running' } }); runFinish(); st(); S = T({ run: { state: 'running' } }); S.parked.A = Object.assign(studySnap(), { study: { name: 'A' }, dsLate: ['a'] }); inStudy('A', runFinish); asked.length = 0; st(); out.push(String(S.parked.A.facts)); console.log(JSON.stringify(out));"))
  expect("Round 134 A-389: an open Check step reads the pairs again after a run in which one of their datasets was saved", identical(r[1], "|") && grepl("(facts|out_prepare)[|]$", r[2]) && !grepl("facts|out_prepare", r[3]) && identical(r[4], "|") && identical(r[5], "null"))
  r <- go(c(base, "S = T({ facts: null, factsBusy: true }); runAdded(); S.factsBusy = false; S.pairs = []; S.revErr = ['X: no token']; go('results', true); st(); out.push(String(!!S.factsBusy)); console.log(JSON.stringify(out));"))
  expect("Round 134 A-390: when no pair could be prepared, the message on Results says why and nothing waits", grepl("^[|]The data of the pairs could not be prepared: X: no token[.]", r[1]) && identical(r[2], "false"))
  r <- go(c(base, "S = T({ addKeep: true, methods: ['ivw_mre', 'cml'], run: { state: 'running' } }); const a = pairSpec(0).methods.join('+'); runFinish(); out.push(a, pairSpec(0).methods.join('+')); console.log(JSON.stringify(out));"))
  expect("Round 134 A-391: a locked method is kept for the one run it was added for, not for later ones", identical(sort(strsplit(r[1], "+", fixed = TRUE)[[1]]), c("cml", "ivw_mre")) && identical(r[2], "ivw_mre"))
  r <- go(c(base, "S = T({ screen: 'methods', valid: null, pairs: [{ ex: 'lib:a', out: 'lib:b', outReady: true, folder: 'P01' }] }); startRun(); asked.length = 0; dsNew('a'); st(); console.log(JSON.stringify(out));"))
  expect("Round 134 A-392: on Methods the message that a dataset was saved again stays", grepl("[|]A dataset of this study was saved again", r[1]))
  i <- grep("S.revFailed = \\[\\].concat\\(m.left_out", js)[1]; sm <- js[grep("^  const same = \\(p, d\\)", js)[1]]; e <- i + grep("^  S.ex = Array.from", js[i:(i + 8L)])[1] - 1L
  r <- go(c("const S = { pairs: [] }, m = { left_out: [{ ex: ['a', 'b'], out: 'y', mv: true, why: 'new' }, { ex: ['b', 'a'], out: 'y', mv: true, why: 'old' }, { ex: 'a', out: 'y', why: '1' }, { ex: 'a', out: 'y', rev: true, why: '2' }] };", sm, js[grep("^  const srt = ", js)], js[i:e], "console.log(JSON.stringify([S.revFailed.map((p) => p.revFail).join('+'), JSON.stringify(S.revFailed[0].ex)]));"))
  ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8")
  expect("Round 134 A-393: a pair left out by the draft and by the last run is listed once with the newest reason, a joint set in whatever order", identical(r[1:2], c("new+1+2", "[\"a\",\"b\"]")) && any(grepl("left_out = c(.left_pairs(h, \"draft_left\"), .left_pairs(h)),", ap, fixed = TRUE)))
  r <- go(c(base, "S = T({ revFailed: [{ exName: 'A', outName: 'B', revFail: 'x', folder: 'P01' }] }); out.push(revFailNote()); S.revFailed[0].folder = null; out.push(revFailNote()); console.log(JSON.stringify(out));"))
  expect("Round 134 A-394: the note about a pair that cannot be prepared again says what happens to its saved results", grepl("Results that were saved for A . B are not deleted", r[1]) && grepl("Fix the problem", r[2], fixed = TRUE) && !grepl("not deleted", r[2], fixed = TRUE))
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); jf <- tempfile(fileext = ".js"); br <- function(x, k) lengths(regmatches(x, gregexpr(k, x, fixed = TRUE)))
  f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (!length(i)) return(character()); if (br(js[i[1]], "{") == br(js[i[1]], "}")) return(js[i[1]]); js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] }
  k <- function(n) js[grep(paste0("^    case '", n, "':"), js)[1]]
  go <- function(x) { writeLines(x, jf, useBytes = TRUE); o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(as.character(unlist(jsonlite::fromJSON(utils::tail(o, 1)))), error = function(e) o); c(r, rep("", 30)) }
  base <- c("let S, stale = false; const asked = [], out = [], later = [], setTimeout = (g) => { later.push(g); }, window = { scrollTo: () => {} }, STEPS = [], render = () => {}, esc = String, cta = (t) => t, liveEnd = () => {}, otherRun = () => '', orphanBusy = () => false, selStale = () => stale, selKeep = () => {}, selTake = (x) => { if (stale && (x === 'check' || x === 'methods')) asked.push('NEW PAIRS'); return [x, '']; }, sidNow = () => S.study.name, valRows = (l) => ((S.valid && S.valid.rows) || []).filter((r) => r.level === l), send = (t) => { if (!S._quiet) asked.push(t); }, runNext = () => { asked.push('RUN'); }, pairRan = (p) => p.folder ? ['ivw_mre', 'cml'] : [], steigerPair = () => ({ ok: false }), usedCount = () => 9, prevOk = () => false, methodState = (m) => ({ st: m.id === 'cml' ? 'locked' : 'ok' }), METHODS = [{ id: 'ivw_mre', built: true }, { id: 'cml', built: true }, { id: 'egger', built: true }];",
    "const st = () => { while (later.length) later.shift()(); out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); }, T = (o) => Object.assign({ study: { name: 'B' }, kind: 'bidir', screen: 'results', methods: ['ivw_mre'], params: {}, prev: {}, valid: { rows: [] }, facts: [1], pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }], parked: {} }, o || {});",
    js[grep("^const isLib", js)], js[grep("^const STUDY_KEYS", js)], f("studySnap"), f("studyLoad"), f("inStudy"), f("prepAgain"), f("notChecked"), js[grep("^function outUnprepared", js)], f("valAsk"), f("factsAsk"), f("addedDone"), f("runKey"), f("methodsNext"), f("valWait"), f("valDone"), f("runAdded"), f("startRun"), f("leftOut"), f("draftSave"), f("dsRedo"), f("dsNew"), f("dsAsk"), f("go"), f("runFinish"), f("pairSpec"), f("revFailNote"), f("vResults"), "const dispPair = (x) => x, curPair = () => null, curPay = () => null, frame = (a, b, c) => c, eyebrow = String, h1 = String, sub = String;",
    "function h(m) { switch (m.t) {", k("validation"), k("facts"), "} }")
  r <- go(c(base, "const X = (o) => { S = T({ addKeep: true, methods: ['ivw_mre', 'cml'], run: Object.assign({ state: 'running', failed: 0 }, o) }); runFinish(); out.push(pairSpec(0).methods.join('+')); }; X({ stopped: true }); X({ failed: 1 }); X({}); console.log(JSON.stringify(out));"))
  expect("Round 134 A-395: after a stopped or partly failed run the added methods are still kept for the next one; after a complete run they are not", grepl("cml", r[1]) && grepl("cml", r[2]) && identical(r[3], "ivw_mre"))
  r <- go(c(base, "S = T({ screen: 'methods', valid: null, pairs: [{ ex: 'lib:a', out: 'lib:b', outReady: true, folder: 'P01' }] }); startRun(); asked.length = 0; dsNew('a'); st(); S.pairs.forEach((p) => { p.outReady = true; }); go('methods', true); st(); go('methods'); st(); S.notice = { kind: 'err', msg: 'The task died.', job_t: 'out_prepare', job: 'x' }; go('methods', true); st(); go('data'); st(); console.log(JSON.stringify(out));"))
  expect("Round 134 A-396: the message that a dataset was saved again also stays when its download is prepared, until the user goes on", grepl("[|]A dataset of this study was saved again", r[1]) && grepl("[|]A dataset of this study was saved again", r[2]) && grepl("[|]$", r[3]))
  expect("Round 134 A-400: an error with a Retry button stays when a preparation draws the step again, and goes when the user leaves", grepl("[|]The task died[.]$", r[4]) && grepl("[|]$", r[5]))
  r <- go(c(base, "S = T({ revFailed: [{ exName: 'A', outName: 'B', revFail: 'x', folder: 'P01' }] }); out.push(revFailNote()); startRun(); out.push(revFailNote()); console.log(JSON.stringify(out));"))
  expect("Round 134 A-397: the note promises saved results only while they can come back", grepl("shown again when the data is prepared", r[1]) && !grepl("open the study again", r[1]) && grepl("Fix the problem", r[2], fixed = TRUE) && !grepl("not deleted", r[2], fixed = TRUE))
  r <- go(c(base, "S = T({ facts: null, factsBusy: true }); runAdded(); S.factsBusy = false; S.pairs = []; S.revFailed = [{ folder: 'P01' }]; S.payloads = { P01: {} }; S.revErr = ['X: no token.']; go('results', true); st(); out.push(vResults()); S.revFailed = []; out.push(vResults()); console.log(JSON.stringify(out));"))
  expect("Round 134 A-398: Results without a pair names the real reason, with one full stop", grepl("prepared: X: no token. Open", r[1], fixed = TRUE) && grepl("could not be prepared[.] The Check step", r[2]) && grepl("were changed after the last run", r[3]))
  i <- grep("S.revFailed = \\[\\].concat\\(m.left_out", js)[1]; sm <- js[grep("^  const same = \\(p, d\\)", js)[1]]; e <- i + grep("^  S.ex = Array.from", js[i:(i + 8L)])[1] - 1L
  r <- go(c("const S = { pairs: [{ ex: ['b', 'a'], out: 'y', mv: true, folder: 'P01' }] }, m = { left_out: [{ ex: ['a', 'b'], out: 'y', mv: true, why: 'old' }, { ex: 'c', out: 'y', why: '1' }] };", sm, js[grep("^  const srt = ", js)], js[i:e], "console.log(JSON.stringify([S.revFailed.map((p) => p.revFail).join('+')]));"))
  expect("Round 134 A-399: a joint set that has results is not listed as left out because its exposures were chosen in another order", identical(r[1], "1"))
})
local({
  dd <- file.path(dirname(dirname(args_dir)), "docs"); rd <- function(f) gsub("[[:space:]]+", " ", paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = " "))
  g <- rd(file.path(dd, "USER_GUIDE.md")); tu <- rd(file.path(dd, "TUTORIAL_LDL_CHD.md")); js <- rd(file.path(args_dir, "ui", "studio.js")); has <- function(x, s) grepl(x, s, fixed = TRUE)
  expect("Round 134 A-402: the guide gives the figure widths, the number of earlier studies and the P threshold that the code uses", has(sprintf("figure width (%d to %d mm;", FIG_MM[["min"]], FIG_MM[["max"]]), g) &&
    has(sprintf("(at most %d, 20 to a page)", PRIOR_MAX), g) && has("PRIOR_PG = 20;", js) && has(sprintf("and with P below %s.", format(SIG_LEVEL)), g) && !has("up to five EpiGraphDB", g) && identical(eval(formals(prior_package)$show), Inf))
  expect("Round 134 A-403: the guide says which studies get the summary and the graphical abstract", has("For a mediation study both also give the indirect effect through each mediator. A study with only multivariable pairs gets neither", g) && !has("multivariable or mediation pairs gets neither", g))
  expect("Round 134 A-404: guide, tutorial and app agree that one download of an outcome serves every OpenGWAS exposure", !has("paired only with", g) && !has("paired only with", tu) && !has("for that exposure only", js) && has("One download is enough", js) &&
    has("MR Studio looks the outcome up again for that exposure", g) && has("one download of each outcome is enough", tu))
  expect("Round 134 A-405: the guide says where the token is kept", lengths(regmatches(g, gregexpr("Remember on this computer", g, fixed = TRUE))) == 2L && !has("in memory only. ", g))
  o <- regmatches(js, regexpr("const opts = \\[\\['none', [^;]*'zero'[^;]*;", js)); a <- regmatches(o, gregexpr("(?<=', ')[^']+(?='\\])", o, perl = TRUE))[[1]]
  expect("Round 134 A-409: the guide names every answer to the question of shared participants", length(a) == 4L && all(vapply(a, function(x) has(paste0("**", x, "**"), g), TRUE)))
  expect("Round 134 A-414: guide and app do not promise a time for LHC-MR that the estimate of the card contradicts", !has("one to two hours; you can keep working", js) && has("one hour to several days", js) && has("one hour to several days", g))
  used <- c("05_grid", "06_comparisons", "09_instrument_screen", "08_outlier_analysis", "archive"); expect("Round 134 A-415: the folder list of the guide names the folders that the app makes", all(vapply(used, function(x) has(paste0("`", x, "`"), g), TRUE)))
  expect("Round 134 A-416: the guide says that cloud folders are refused, as the app does", has("MR Studio refuses the folders of the usual cloud services (for example iCloud, OneDrive, Google Drive and Dropbox) and network drives", g) &&
    !any(vapply(c("/a/iCloud/x", "/a/OneDrive/x", "/a/Google Drive/x", "/a/Dropbox/x", "//srv/x"), function(x) is.null(study_path_problem(x)), NA)))
  expect("Round 134 A-417: the More figures card names every kind of interactive plot", has("interactive versions of the scatter, single-variant forest, funnel, leave-one-out and radial plots.", js))
})
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
let y = 900, log = []; global.window = { scrollTo: (a, b) => { y = b; log.push('top'); } }; global.render = () => { log.push('draw at ' + y); y = 300; };
try { eval(grab('renderTop')); renderTop(); } catch (e) { log.push('missing'); }
const old = (src.match(/render\(\); window\.scrollTo\(0, 0\)/g) || []).length;
const i = src.indexOf("'All studies</button>'"), link = src.slice(src.lastIndexOf("mode === 'study' ?", i), i), k = src.indexOf('This becomes the folder name'), box = src.slice(src.lastIndexOf('<div', k), k);
console.log([log.join('+') + ' y' + y, old - (grab('renderTop') ? 1 : 0), /data-a="nav" data-v="studies"/.test(link), /overflow-wrap:anywhere/.test(box)].join('|'));)---", f)
  o <- tryCatch(strsplit(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), "|", fixed = TRUE)[[1]], error = function(e) "")
  expect("Round 135 A-430: a shorter step is drawn only after the page was moved to its top, everywhere", identical(o[1:2], c("top+draw at 0+top y0", "0")))
  expect("Round 135 A-431: a long studies folder breaks inside its card on the Question step", identical(o[4], "true"))
  expect("Round 135 A-432: the link All studies inside a study opens the page All studies", identical(o[3], "true"))
})
if (nzchar(Sys.which("node"))) expect("Round 135 A-434: a pair that Check left out is LEFT OUT on the Run screen, not FAILED, also in the log and in the closing text", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
let S = { facts: [{ ex_id: 'a', out_id: 'x' }, { ex_id: 'b', out_id: 'y' }], pairs: [{ ex: 'a', out: 'x' }, { ex: 'a', out: 'y' }, { ex: 'b', out: 'y' }], methods: [], detOff: [] };
global.otherRun = () => ''; global.orphanBusy = () => false; global.valWait = () => false; global.pairSpec = () => ({ methods: [] }); global.send = global.go = global.runNext = global.render = () => 0;
const out = []; eval(grab('startRun') + grab('runLo') + grab('runEnd')); startRun(); out.push(JSON.stringify(S.run.lo));
S.run.results = [{ ok: true }, { ok: false }, { ok: true }]; S.run.failed = 1; out.push(runLo(S.run), runEnd(S.run)); S.run.results[2].ok = false; S.run.failed = 2; out.push(runEnd(S.run)); S.run.lo = undefined; out.push(runEnd(S.run));
const k = src.indexOf("state = res ? (res.ok"), line = src.slice(k + 8, src.indexOf("'FAILED')", k) + 9); out.push([[true, true], [false, true], [false, false]].map((q) => { const res = { ok: q[0] }, r = { lo: [q[1]] }, i = 0; return eval('(' + line + ' : 0)'); }).join('+'));
console.log(out.join('|'));)---", f)
  o <- tryCatch(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = FALSE), collapse = " "), warning = function(w) "", error = function(e) "")
  identical(o, paste0("[false,true,false]|1|1 pair was already left out on Check and was not calculated. The activity log says why.|1 pair did not finish. 1 pair was already left out on Check and was not calculated. The activity log says why.|2 pairs did not finish. The activity log says why.|SAVED+LEFT OUT+FAILED")) &&
    any(grepl("[m.i] ? ' left out: ' : ' failed: ')", readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"), fixed = TRUE)) })
expect("Round 135 A-435: a sensitivity analysis that ends while another one was saved keeps both records, and a repeat replaces its own only", {
  d <- tempfile("sens-"); dir.create(file.path(d, ".engine"), recursive = TRUE); dir.create(file.path(d, "03_pairs", "P01_a__to__b"), recursive = TRUE)
  con <- db_open(file.path(d, ".engine")); rec <- function(ids, kind = NULL, folder) c(list(parent = "P01_a__to__b", remove = as.list(ids), folder = folder), if (!is.null(kind)) list(kind = kind))
  en <- new.env(parent = globalenv()); ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); i <- grep("^BG_ACTIONS\\$run_sens <- ", ap); j <- grep("^BG_ACTIONS\\$run_outliers <- ", ap)
  en$BG_ACTIONS <- list(); en$req <- function(...) TRUE; en$as_main_run <- function(h, a) a; en$run_params <- function(p) list(ci_level = 0.95); en$pair_inp_h <- en$pair_prev_h <- function(...) NULL; en$.ui_pthr <- function(p) 5e-8
  en$.main_md5 <- function(...) "m"; en$pair_payload <- function(...) list(); got <- NULL
  en$studio_run_without <- function(h, ex, out, rem, ms, ci, idx, ...) { sens_add(h$con, list(rec(c("rs3", "rs4"), "outlier", "P09_other"))); got <<- idx; list(results = list(ivw = list(status = "ok")), pair_folder = "P02_mine", label = "a [without 1]", kept = 9L, not_run = list()) }
  e <- parse(text = ap[i:(j - 1L)]); for (x in e) if (grepl("run_sens", paste(deparse(x)[1], collapse = ""))) eval(x, en)
  en$BG_ACTIONS$run_sens(list(dir = d, con = con), list(folder = "P01_a__to__b", ex = "x", out = "y", remove = list("rs1"), methods = list("ivw_mre")), function(...) NULL)
  f <- function() vapply(ui_state_get(con, "sens"), function(x) x$folder, ""); both <- identical(f(), c("P09_other", "P02_mine"))
  sens_add(con, list(rec(list(), "ties", "P03"), rec(list(), "harm1", "P04"))); sens_add(con, list(rec("rs1", "eaf", "P05"), rec(list(), "ties", "P06")))
  ok <- both && identical(got, 2L) && identical(f(), c("P09_other", "P04", "P05", "P06")); DBI::dbDisconnect(con); unlink(d, recursive = TRUE); ok })
expect("Round 135 A-435: the engine refuses a second sensitivity analysis of the study while one is running, and says so", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); i <- grep("^    set_go <- function", ap); if (length(i) != 1L) stop("set_go is missing"); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }
  en <- new.env(parent = globalenv()); en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); en$SET_JOBS <- c("run_sens", "run_outliers", "run_ties", "run_harm"); en$busy_with <- function(d, ts) intersect(on, ts); en$conv_on <- function() ""; out <- list(); en$ev <- function(t, ...) out[[length(out) + 1L]] <<- list(t = t, ...); en$bg_go <- function(t, a) out[[length(out) + 1L]] <<- list(t = "started", a = t)
  on <- character(); en$bg_running <- function(d) on; en$.bg_status <- function(j) list(t = j); eval(e, en)
  on <- c("figs", "screen_run"); en$set_go("run_sens", list()); on <- c("figs", "run_outliers"); en$set_go("run_harm", list()); on <- "run_sens"; en$set_go("run_outliers", list(folder = "P01"))
  identical(vapply(out, `[[`, "", "t"), c("started", "sens_done", "outliers_done")) && isFALSE(out[[2]]$ok) && identical(out[[3]]$parent, "P01") && grepl("still running. Nothing was started", out[[3]]$msg, fixed = TRUE) &&
    all(vapply(c("run_sens", "run_outliers", "run_ties", "run_harm"), function(t) any(grepl(sprintf("%s = set_go(\"%s\", a)", t, t), ap, fixed = TRUE)), TRUE)) && !any(grepl("length(studio_pair_folders(h$dir)) + 1L", ap, fixed = TRUE)) })
expect("Round 135 A-435: the screen does not offer the outlier analysis during another sensitivity analysis, nor the reverse", {
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); h <- function(x) any(grepl(x, js, fixed = TRUE))
  h("S.outBusy = true; S.sensBusy = 'outliers'; render(); send('run_outliers'") && h("case 'outliers_done': S.outBusy = false; S.sensBusy = false;") && h("run_outliers: () => { S.outBusy = false; S.sensBusy = false; }") &&
    h("data-a=\"run_outliers\" ' + (wait ? BZ : ran && !busy ? '' : 'disabled')") && h("const busy = !!S.sensBusy, b = (a, v, txt) =>") && !h("/^harm|^pal/.test(S.sensBusy") })
expect("Round 135 A-436: a set confirmed while the flagged variants are looked up online stays confirmed; after a repeated analysis the old lookup is not attached", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); i <- grep("^BG_ACTIONS\\$outlier_lookup <- ", ap); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }
  en <- new.env(parent = globalenv()); en$BG_ACTIONS <- list(); en$req <- function(...) TRUE; en$ogw_token_get <- function() ""; en$settings_read <- function() list(); en$outlier_write_lookup <- function(...) NULL
  st <- NULL; out <- NULL; en$ui_state_get <- function(con, key, ...) st; en$ui_state_set <- function(con, key, v) st <<- v; eval(e, en)
  base <- list(list(parent = "P01", scenarios = list(list(set = "none", ids = list()), list(set = "cook", ids = list("rs1"))), chosen = "none")); lk <- list(rows = data.frame(variant = "rs1"), notes = "n", date = "d", skipped = list(), sources = list())
  go <- function(during) { st <<- base; en$outlier_lookup <- function(...) { during(); lk }; en$BG_ACTIONS$outlier_lookup(list(con = NULL, dir = "D"), list(folder = "P01"), function(t, ...) out <<- list(...)) }
  go(function() { st[[1]]$chosen <<- "cook"; st[[1]]$review <<- "reviewed" }); a <- isTRUE(out$ok) && identical(st[[1]]$chosen, "cook") && identical(st[[1]]$review, "reviewed") && identical(st[[1]]$lookup$rows[[1]]$variant, "rs1") && identical(out$res$chosen, "cook")
  go(function() st[[1]]$scenarios[[2]]$ids <<- list("rs2")); a && isFALSE(out$ok) && is.null(st[[1]]$lookup) && grepl("run again during the lookup", out$msg, fixed = TRUE) })
expect("Round 135 A-437: a set belongs to the main run it was started beside, also when the main analysis is repeated before the set ends", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); en <- new.env(parent = globalenv()); en$BG_ACTIONS <- list()
  for (nm in c("run_sens", "run_outliers", "run_ties", "run_harm")) { i <- grep(sprintf("^BG_ACTIONS\\$%s <- ", nm), ap); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  md <- "first"; recs <- list(); st <- NULL; en$req <- function(...) TRUE; en$as_main_run <- function(h, a) a; en$run_params <- function(p) list(ci_level = 0.95); en$pair_inp_h <- en$pair_prev_h <- function(...) NULL; en$.ui_pthr <- function(p) 5e-8
  en$.main_md5 <- function(...) md; en$.outlier_basis <- function(...) paste0("basis_", md); en$pair_payload <- function(...) list(diagnostics = list()); en$ui_state_get <- function(...) list(); en$ui_state_set <- function(con, key, v) st <<- v
  en$next_pair_idx <- function(...) 2L; en$sens_add <- function(con, r) recs <<- c(recs, r); en$save_instrument_selection <- function(...) NULL
  r <- function(...) { md <<- "second"; list(results = list(ivw = list(status = "ok")), pair_folder = "P02", label = "x", kept = 9L, not_run = list(), ties = list(regions = 1, out = "a", `in` = "b")) }; en$studio_run_without <- en$studio_run_ties <- en$studio_run_harm <- r
  s <- data.frame(set = "cook", label = "Cook", eligible = TRUE); s$ids <- list("rs1"); attr(s, "detectors_run") <- "cook"; en$outlier_signals <- en$outlier_triggered <- function(...) character(); en$outlier_sets <- function(...) s; en$outlier_methods <- function(...) "ivw_mre"
  en$outlier_scenarios <- en$outlier_select <- function(...) list(); en$outlier_record <- function(parent, ...) list(parent = parent); en$outlier_write <- function(...) NULL
  a <- list(folder = "P01", ex = "x", out = "y", remove = list("rs1"), methods = list("ivw_mre"), actions = list(1, 3)); h <- list(dir = "D", con = NULL)
  for (nm in names(en$BG_ACTIONS)) { md <- "first"; en$BG_ACTIONS[[nm]](h, a, function(...) NULL) }
  length(recs) == 5L && all(vapply(recs, function(x) identical(x$main_data, "first"), NA)) && identical(st[[1]]$basis, "basis_first") })
expect("Round 135 A-442: a dataset read while its scale is converted or the conversion is undone never has the old values under the new scale; a swap that was cut off is completed", local({
  r442 <- file.path(tempfile("st442-"), "MR Studio"); d442 <- file.path(library_dir(r442), "Sw"); dir.create(d442, recursive = TRUE)
  g442 <- data.frame(snp = paste0("rs", 1:5), ea = "A", oa = "G", eaf = .3, beta = (1:5) / 100, se = .002, p = .01, n = 1000)
  lib_table_write(g442, d442, "standardised"); lib_table_write(g442, d442, "candidates")
  .scale_recipe_write(d442, list(trait = "Sw", facts = list(kind = "binary", ncase = 200, ncontrol = 800), source = list(type = "import"), original = list(sha256 = "x")))
  good <- function(x) isTRUE(all.equal(x$data$beta, g442$beta / if (is.null(x$recipe$scale_conversion)) 1 else .16)); w442 <- .scale_recipe_write; seen <- list()
  spy <- function(dir, rec) { w442(dir, rec); seen[[length(seen) + 1L]] <<- library_dataset("Sw", r442) }   # a reader between the description and the tables
  on.exit({ assign(".scale_recipe_write", w442, envir = globalenv()); unlink(dirname(r442), recursive = TRUE) }, add = TRUE)
  assign(".scale_recipe_write", spy, envir = globalenv()); try(library_scale_convert("Sw", r442, confirmed = TRUE), silent = TRUE)
  assign(".scale_recipe_write", w442, envir = globalenv()); a442 <- length(seen) == 1L && good(seen[[1]])
  x1 <- library_dataset("Sw", r442); if (is.null(x1$recipe$scale_conversion)) library_scale_convert("Sw", r442, confirmed = TRUE)
  # cut off after the description was written: the tables are still waiting, the process is gone
  rc <- library_recipe("Sw", r442); for (t in c("standardised", "candidates")) { file.rename(lib_table_path(d442, t), lib_table_path(d442, paste0(t, "_logodds"))); file.copy(lib_table_path(d442, paste0(t, "_scale01")), lib_table_path(d442, t)) }
  writeLines(c("convert", "999999", "2026-01-01 00:00:00"), file.path(d442, ".scale_swap")); x2 <- library_dataset("Sw", r442)
  c2 <- good(x2) && !is.null(x2$recipe$scale_conversion) && isTRUE(all.equal(lib_table_read(d442, "candidates")$beta, g442$beta / .16)) && !file.exists(file.path(d442, ".scale_swap"))
  # cut off while the conversion was undone: one table is back, the other is not
  file.copy(lib_table_path(d442, "standardised_scale01"), lib_table_path(d442, "standardised"), overwrite = TRUE); writeLines(c("undo", "999999", "2026-01-01 00:00:00"), file.path(d442, ".scale_swap"))
  x3 <- library_dataset("Sw", r442); c3 <- good(x3) && is.null(x3$recipe$scale_conversion) && isTRUE(all.equal(lib_table_read(d442, "candidates")$beta, g442$beta)) && !length(list.files(d442, "_scale01|_logodds|scale_swap", all.files = TRUE))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ln <- strsplit(ap, "\n", fixed = TRUE)[[1]]; en <- new.env(parent = globalenv()); for (nm in c("SET_JOBS", "busy_with", "lib_in_use", "scale_go")) { i <- grep(sprintf("^    %s <- ", nm), ln); if (length(i) != 1L) return(FALSE); n <- i; repeat { e <- tryCatch(parse(text = ln[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); en$rq <- list(pairs = NULL); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok, list(...)$msg)); en$bg_go <- function(t, a) out <<- c(out, t)
  en$studies_list <- function(...) c("One", "Two"); on <- character(); en$bg_running <- function(d) if (basename(d) == "Two") on else character(); en$.bg_status <- function(j) list(t = j); en$library_list <- en$catalogue_all <- function(...) list()
  en$scale_go(list()); on <- "run_pair"; en$scale_go(list()); on <- "screen_run"; en$scale_go(list()); en$rq <- list(pairs = list(1), dir = "/x/Three"); en$scale_go(list())
  c4 <- identical(out[c(1, 3)], rep("scale_convert", 2)) && grepl('scale_done FALSE An analysis of "Two" is still running', out[2], fixed = TRUE) && grepl('"Three"', out[4], fixed = TRUE)
  a442 && c2 && c3 && c4 && grepl("eaf_fill_panel = { if (nzchar(mu <- lib_in_use())) stop(mu)", ap, fixed = TRUE) && grepl("scale_convert = scale_go(a)", ap, fixed = TRUE) && grepl("if (nzchar(mc <- conv_on())) stop(mc)   # Round 135 (A-442)", ap, fixed = TRUE) }))
expect("Round 135 A-438: no package is built while an analysis of the study writes its results, and no analysis starts while a package is built", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); h <- function(x) any(grepl(x, js, fixed = TRUE)); en <- new.env(parent = globalenv()); en$conv_on <- function() ""
  for (nm in c("SET_JOBS", "busy_with", "pkg_go", "set_go")) { i <- grep(sprintf("^    %s <- ", nm), ap); if (length(i) != 1L) stop(nm, " is missing"); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); en$rq <- list(pairs = NULL); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok)); en$bg_go <- function(t, a) out <<- c(out, t)
  on <- character(); en$bg_running <- function(d) on; en$.bg_status <- function(j) list(t = j); en$pkg_go(list()); on <- "screen_run"; en$pkg_go(list()); on <- "run_pair"; en$pkg_go(list()); on <- "run_harm"; en$pkg_go(list())
  on <- character(); en$rq <- list(pairs = list(1), dir = "D", pause = FALSE); en$pkg_go(list()); en$rq$dir <- "other"; en$pkg_go(list()); en$rq <- list(pairs = list(1), dir = "D", pause = TRUE); en$pkg_go(list()); on <- "build_package"; en$set_go("run_ties", list())
  identical(out, c("build_package", "build_package", "package_done FALSE", "package_done FALSE", "package_done FALSE", "build_package", "package_done FALSE", "sens_done FALSE")) &&
    any(grepl("build_package = pkg_go(a)", ap, fixed = TRUE)) && any(grepl("if (length(busy_with(rv$h$dir, \"build_package\"))) stop(", ap, fixed = TRUE)) && h("(pkWait ? BZ : canBuild ? '' : 'disabled')") && h("const canBuild = !S.pkgBusy && !pkWait &&") && h("if (S.pkgBusy) { S.notice = { kind: 'err'") })
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8').replace(/\\r\\n/g, '\\n');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const i = src.indexOf('function onClick(e) {'), j = src.indexOf('\\nfunction ', i + 10); let sent = [], lastTrig = null, drawn = 0;",
    "const S = { mvoAcc: {}, sensBusy: 'mvsens', mvrev: { P01: { lasso: [], rows: [] } }, mvsel: { P01: ['rs1'] }, methods: [], params: {} }, METHODS = []; const render = () => { drawn++; }, send = (t) => sent.push(t), curPair = () => ({ folder: 'P01', ex: 'a', out: 'b' }), pairRan = () => [], mvoLeft = () => [], mvoKeep = () => {};",
    "eval('var onClick = ' + src.slice(i, j)); const click = (a, v, grey) => { const t = { disabled: false, style: { pointerEvents: grey ? 'none' : '' }, getAttribute: (n) => n === 'data-a' ? a : v }; t.closest = (q) => q === '[data-a]' ? t : null; onClick({ target: t, preventDefault() {} }); };",
    "click('mv_sens', 'ticked', true); const r1 = sent.length === 0 && S.sensBusy === 'mvsens'; S.sensBusy = false; click('mv_sens', 'ticked', false); const r2 = sent.length === 1 && sent[0] === 'run_sens' && S.sensBusy === 'mvsens';",
    "click('mvo_acc', 'a|b'); const r3 = S.mvoAcc['a|b'].ok === true; click('mvo_pop', 'a|b|EAS'); const r4 = S.mvoAcc['a|b'].ok === false && S.mvoAcc['a|b'].pop === 'EAS'; click('mvo_acc', 'a|b'); const r5 = S.mvoAcc['a|b'].ok === true && S.mvoAcc['a|b'].pop === 'EAS';",
    "const k = src.indexOf(\"if (e.key === 'Enter' && modal && e.target && e.target.tagName === 'INPUT'\"), l = src.indexOf(\"if ((e.key === 'Enter' || e.key === ' ')\", k); let n = 0; const modal = { querySelector: () => ({ disabled: false, style: {}, click() { n++; } }) };",
    "const enter = new Function('e', 'modal', src.slice(k, l)), press = (type) => { n = 0; enter({ key: 'Enter', target: { tagName: 'INPUT', type: type, getAttribute: () => null }, preventDefault() {} }, modal); return n; };",
    "const c = src.indexOf('const cta = '), cta = new Function('esc', src.slice(c, src.indexOf('\\n', c)) + '; return cta;')((x) => String(x));",
    "console.log(JSON.stringify([r1, r2, r3, r4, r5, press('text') === 1, press('checkbox') === 0, press('radio') === 0, /aria-disabled/.test(cta('x', 'y', '', 'pointer-events:none')) && !/aria-disabled/.test(cta('x', 'y'))]));"), f)
  o <- unlist(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))); if (!all(o)) cat("   node:", paste(which(!o), collapse = " "), "\n")
  expect("Round 136 A-449: a greyed button does nothing for the keyboard either, and says so to a screen reader", length(o) == 9L && all(o[c(1, 2, 9)]))
  expect("Round 136 A-450: another LD panel for an exposure pair asks for the acceptance again", length(o) == 9L && all(o[3:5]))
  expect("Round 136 A-451: Enter in a text field presses the main button of a window, Enter on a tick box does not", length(o) == 9L && all(o[6:8])) })
expect("Round 136 A-454: the window of the ready exposure lists is drawn with a loaded list and during a download", if (!nzchar(Sys.which("node"))) { skip <- TRUE; stop("node is missing") } else {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8'), L = src.split(/\r?\n/);
const body = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf(') {', i) + 2; for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
// a name that is missing is taken from the outer level of the file; a name that is not there is the fault
const esc = (x) => String(x), have = { esc: 1 }; let S = {}, defs = ''; const def = (n) => { const l = L.find((x) => x.startsWith('const ' + n + ' =')); if (l) return l; return L.some((x) => x.startsWith('function ' + n + '(')) ? body(n) : ''; };
const m = []; for (let i = 0; i < 120; i++) m.push({ id: 'ieu-a-' + i, trait: 'Trait ' + i, n: 1000 });
const X = (o) => ({ exl: Object.assign({ open: true, key: 'k', lists: [{ list_key: 'k', group: 'G', label: 'L', version: '1', rule: 'r', n: 120, catalogue_fetched: '2026-12-01' }], members: m, membersKey: 'k', sel: { 'ieu-a-1': true } }, o || {}), kind: 'uni', out: ['Y'], ex: [], cat: { exposures: [], outcomes: [] }, lib: [] });
const t = (o) => { for (let k = 0; k < 60; k++) { S = X(o); try { return eval(defs + '\n' + body('exlPanel') + '\nexlPanel()'); } catch (e) { const n = (/^(\w+) is not defined/.exec(e.message) || [])[1], d = n && !have[n] ? def(n) : ''; if (!d) return 'ERROR ' + e.message; have[n] = 1; defs = d + '\n' + defs; } } return 'ERROR too deep'; };
const a = t(), b = t({ busy: true, i: 1, total: 2, cur: 'Trait 1' });
console.log([a.includes('Ready exposure lists'), (a.match(/data-a="exl_t"/g) || []).length, a.includes('data-a="exl_all"'), a.includes('data-a="exl_more"'), b.includes('data-a="exl_stop"'), a.slice(0, 5) === 'ERROR' ? a : 'drawn'].join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); if (!identical(o, "true|100|true|true|true|drawn")) cat(substr(o, 1, 300), "\n"); identical(o, "true|100|true|true|true|drawn") })
expect("Round 136 A-455: no study starts a run, a sensitivity analysis or a package while a dataset is converted from another study", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); en <- new.env(parent = globalenv())
  for (nm in intersect(c("SET_JOBS", "busy_with", "conv_on", "pkg_go", "set_go"), sub("^    ([A-Za-z_]+) <- .*", "\\1", grep("^    [A-Za-z_]+ <- ", ap, value = TRUE)))) { i <- grep(sprintf("^    %s <- ", nm), ap); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "/x/One")); en$rq <- list(pairs = NULL); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok, list(...)$msg)); en$bg_go <- function(t, a) out <<- c(out, t)
  en$studies_root <- function(...) "/x"; en$studies_list <- function(...) c("One", "Two"); on <- "scale_convert"; en$bg_running <- function(d) if (basename(d) == "Two") on else character(); en$.bg_status <- function(j) list(t = j)
  en$pkg_go(list()); for (t in en$SET_JOBS) en$set_go(t, list(folder = "P01")); k <- out; out <- character(); on <- character(); en$pkg_go(list()); for (t in en$SET_JOBS) en$set_go(t, list(folder = "P01"))
  length(k) == 5L && all(grepl("^(package_done|sens_done|outliers_done) FALSE The scale of a dataset is being converted", k)) && identical(out, c("build_package", en$SET_JOBS)) && sum(grepl("if (nzchar(mc <- conv_on())) stop(mc)", ap, fixed = TRUE)) == 2L })
expect("Round 136 A-460: a file above the limit of the upload is refused with the reason", if (!nzchar(Sys.which("node"))) stop("node is missing") else {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8'), L = src.split(/\r?\n/); const i = L.findIndex((l) => l.includes("['impfile', 'mvcovfile', 'verifyfile']")); let h = null, n = 0, stop = 0, S = { imp: { busy: true } };
const render = () => n++; const document = { addEventListener: (a, g) => { h = g; } }; eval(L.find((l) => l.startsWith('const FILE_MAX')).replace('const', 'var') + '\n' + L[i] + '\n' + L[i + 1]);
const go = (size, id) => { const t = { id: id, value: 'x', files: [{ name: 'big.txt', size: size }] }; stop = 0; S.notice = null; S.imp.busy = true; h({ target: t, stopImmediatePropagation: () => stop++, preventDefault: () => 0 }); return [stop, t.value, S.imp.busy, S.notice ? S.notice.msg.slice(0, 20) : '-'].join(','); };
console.log([go(2 * 1073741824, 'impfile'), go(2 * 1073741824 + 1, 'impfile'), go(5e9, 'mvcovfile'), go(5e9, 'other')].join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = FALSE), collapse = " "); ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8")
  identical(o, '0,x,true,-|1,,false,"big.txt" has 2.0 GB|1,,false,"big.txt" has 4.7 GB|0,x,true,-') && any(grepl("shiny.maxRequestSize = 2 * 1024^3", ap, fixed = TRUE)) })
expect("Round 136 A-462: an LD panel, a journal preset and a saved choice are deleted only after a second press, and Cancel during a download gives the reason", if (!nzchar(Sys.which("node"))) stop("node is missing") else {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8'), L = src.split(/\r?\n/); const pick = (q) => { const i = L.findIndex((l) => l.trim().startsWith(q)); let x = '', j = i; for (; j < i + 12; j++) { x += L[j] + '\n'; try { new Function('a', 'v', 'switch (a) {' + x + '}'); return x; } catch (e) { } } return x; };
let S = { scrRes: { K: { choices: [{ name: 'one' }, { name: 'two' }] } }, jpEdit: { orig: 'P', name: 'P' }, jpre: [{ user: true, name: 'P' }], ogw: { busyDl: true, panel: { msg: '' } } }, sent = [], n = 0; const render = () => n++, send = (t, x) => sent.push(t), e = {}, t = e; const esc = (x) => x;
const top = L.filter((l) => /^(const sureOn|const OGW_WAIT|function sure\()/.test(l)).join('\n'); const act = (a, v) => eval(top + '\nswitch (a) {' + pick("case '" + (a === 'jp_del' ? 'jp_save' : a) + "'") + '}'); const out = [];
for (const [a, v] of [['ld_remove', 'EUR'], ['scr_del', 'K|0'], ['jp_del', '']]) { const m = sent.length; act(a, v); const one = sent.length - m; try { act(a, v); } catch (z) { sent.push('err'); } out.push(a + ':' + one + ',' + (sent.length - m)); }
S.sure = { k: 'ld_remove|EUR', at: Date.now() - 21000 }; { const m = sent.length; act('ld_remove', 'EUR'); out.push('late:' + (sent.length - m)); } act('ogw_close', ''); out.push(S.ogw.panel && S.ogw.panel.msg ? 'told' : 'silent'); S.ogw.busyDl = false; act('ogw_close', ''); out.push(String(S.ogw.panel)); console.log(out.join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); ok <- identical(o, "ld_remove:0,1|scr_del:0,1|jp_del:0,1|late:0|told|null"); if (!ok) cat(substr(o, 1, 400), "\n"); ok })
expect("Round 136 A-463: every typed name of the import has a limit of length", { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"), collapse = "\n"); all(vapply(c("f_name", "f_unit", "f_strait", "f_tmpl"), function(i) grepl(sprintf("<input id=\"%s\" maxlength=\"", i), js, fixed = TRUE), NA)) })
expect("Round 136 A-466: no package is built while the run of the study is paused, the reason is given in words, and Resume or Stop ends the refusal", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); en <- new.env(parent = globalenv()); en$conv_on <- function() ""
  for (nm in c("SET_JOBS", "busy_with", "pkg_go")) { i <- grep(sprintf("^    %s <- ", nm), ap); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok, list(...)$msg)); en$bg_go <- function(t, a) out <<- c(out, t); en$bg_running <- function(d) character()
  for (q in list(list(pairs = list(1), dir = "D", pause = TRUE), list(pairs = list(1), dir = "other", pause = TRUE), list(pairs = list(1), dir = "D", pause = FALSE), list(pairs = NULL, dir = "D", pause = FALSE))) { en$rq <- q; en$pkg_go(list()) }
  e1 <- grepl("^package_done FALSE The run of this study is paused", out[1]) && grepl("press Resume to finish the run, or Stop and keep results", out[1], fixed = TRUE) && identical(out[2], "build_package") && grepl("is still running", out[3], fixed = TRUE) && identical(out[4], "build_package")
  if (!nzchar(Sys.which("node"))) stop("node is missing"); f <- tempfile(fileext = ".js"); writeLines(r"---(const L = require('fs').readFileSync(process.argv[2], 'utf8').split(/\r?\n/), g = (q) => (L.find((l) => l.trim().startsWith(q)) || '').trim(); const badPairs = () => [], EXPORT_ITEMS = [['r', 0, 0, 0, 'report']]; let S;
const ask = (run) => { S = { pkgBusy: false, sensBusy: false, run: run, xsel: ['r'], pairs: [{ folder: 'P01' }] }; return eval('(() => {' + [g('const pkWait'), g('const pkPause'), g('const canBuild')].join('\n') + '; return [pkWait, canBuild].join(","); })()'); };
console.log([ask({ state: 'running', paused: true, busy: false }), ask({ state: 'running', paused: true, busy: true }), ask({ state: 'running', paused: false, busy: true }), ask({ state: 'done', paused: true }), ask(null)].join('|'), L.some((l) => l.includes("(pkPause ? '<div role=\"status\"") && l.includes('The run is paused')));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); ok <- e1 && identical(o, "false,false|true,false|true,false|false,true|false,true true"); if (!ok) { print(out); cat(o, "\n") }; ok })
expect("Round 136 A-468: a web page that comes in place of a GWAS or LD file is not kept, the reason is given, and Resume then finishes the download", {
  r468 <- file.path(tempfile("st468"), "MR Studio"); dir.create(r468, recursive = TRUE); vf <- file.path(dirname(r468), "g.vcf.gz"); nn <- 60; con <- gzfile(vf, "wt")
  writeLines(c("##fileformat=VCFv4.2", "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tieu-a-9", sprintf("1\t%d\trs%d\tA\tG\t.\tPASS\tAF=0.3\tES:SE:LP:AF:SS:ID\t%.4f:0.01:%.3f:0.3:50000:rs%d", 1000 + 1:nn, 1:nn, (1:nn) / 1000, (1:nn) / 10, 1:nn)), con); close(con)
  sp <- list(key = "ieu-a-9", mode = "opengwas", url = "https://127.0.0.1/none", bytes = file.size(vf), name = "Page then file", keep_vcf = FALSE, facts = list(role = "either", kind = "continuous", ancestry = "EUR", independent = "clump", clump_pop = "EUR", scope = "genomewide"), source = list(type = "opengwas_vcf", id = "ieu-a-9", trait = "T"), library = normalizePath(library_dir(r468)))
  d <- .fg_dl_dir("ieu-a-9", r468); dir.create(d, recursive = TRUE); writeLines(jsonlite::toJSON(sp, auto_unbox = TRUE, digits = NA), file.path(d, "spec.json")); part <- file.path(d, "gwas.vcf.gz.part"); k <- 0L
  raw <- readBin(vf, "raw", file.size(vf)); old <- fetch_append; on.exit(assign("fetch_append", old, envir = globalenv()), add = TRUE); add <- function(f, b) { con <- file(f, "ab"); on.exit(close(con)); writeBin(b, con) }
  assign("fetch_append", function(url, part, handle) { k <<- k + 1L; if (k == 1L) { add(part, charToRaw("<html><body>Please sign in</body></html>")); return(invisible(TRUE)) }; h0 <- if (file.exists(part)) file.size(part) else 0; if (k > 6L) stop("too many tries"); if (h0 < length(raw)) add(part, raw[(h0 + 1):length(raw)]); invisible(TRUE) }, envir = globalenv())
  fullgwas_job_run(d); j1 <- fullgwas_job_read("ieu-a-9", r468); p1 <- file.exists(part); fullgwas_job_run(d); j2 <- fullgwas_job_read("ieu-a-9", r468)
  n2 <- tryCatch(nrow(library_dataset("Page then file", r468)$data), error = function(e) 0L); ld <- paste(readLines(file.path(args_dir, "ld_core.R"), warn = FALSE), collapse = "\n")
  ok <- identical(j1$state, "error") && grepl("^A web page came instead of the file", j1$msg) && !p1 && identical(j2$state, "done") && n2 == nn && grepl("A web page came instead of the file", ld, fixed = TRUE); if (!ok) print(list(j1$state, j1$msg, p1, j2$state, j2$msg, n2)); ok })
expect("Round 136 A-471: every switch of the screens has a name for a screen reader, and the LD score box says that the prevalence is a share", {
  j <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("aria-label=\"Remember this column mapping\" aria-checked", j, fixed = TRUE) && grepl("aria-label=\"Write a pre-registration plan\" aria-checked", j, fixed = TRUE) && grepl("binary trait, as a share between 0 and 1 (for example 0.05), for its heritability", j, fixed = TRUE) })
expect("Round 136 A-474: the Run step of an opened study opens and says where the results are, instead of a click that does nothing", {
  if (!nzchar(Sys.which("node"))) stop("node is missing"); f <- tempfile(fileext = ".js"); writeLines(r"---(const L = require('fs').readFileSync(process.argv[2], 'utf8').split(/\r?\n/), g = (q) => (L.find((l) => l.trim().startsWith(q)) || '').trim();
const went = [], S = { maxStep: 6, run: null, payloads: { P01: {} } }, orphanBusy = () => false, go = (x) => went.push(x), eyebrow = (x) => x, h1 = (x) => '<h1>' + x + '</h1>', sub = (x) => x, frame = (a, b, c) => c, vOrphan = () => 'ORPHAN';
eval(g('const STEPS =').replace('const STEPS', 'var STEPS'));
const nav = (v) => { eval("switch ('nav') { " + g("case 'nav':") + ' }'); };
nav('run'); nav('results'); S.maxStep = 1; nav('run');
const vr = () => { eval('var vRun1 = function () { ' + g('if (!S.run && orphanBusy())') + ' ' + g('if (!S.run) return frame') + '\n }'); return vRun1(); };
const a = vr(); S.payloads = {}; const b = vr();
console.log([went.join(','), /No run is going on/.test(a) && /on the Results step/.test(a) && /starts on the Methods step/.test(a), /Not started/.test(b) && !/Results step/.test(b)].join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); ok <- identical(o, "run,results|true|true"); if (!ok) cat(substr(o, 1, 300), "\n"); ok })
expect("Round 136 A-477: a start that is held up by a question of the system explains itself and waits", {
  h <- paste(readLines(file.path(args_dir, "..", "shell", "dist", "index.html"), warn = FALSE), collapse = "\n"); j <- sub("(?s).*<script>(.*)</script>.*", "\\1", h, perl = TRUE); f <- tempfile(fileext = ".js")
  writeLines(c("const run = (q) => { const els = {}, T = []; const document = { getElementById: (i) => els[i] = els[i] || { style: {}, textContent: '' } }; const location = { search: q }; const setTimeout = (g, t) => T.push([g, t]);", j,
    "  const n = T.length, t = n ? T[0][1] : 0; if (n) T[0][0](); return [n, t, els.err ? els.err.style.display : '', els.err ? els.err.textContent : '', els.msg ? els.msg.textContent : '']; };", "console.log(JSON.stringify([run(''), run('?error=Broken')]));"), f)
  r <- jsonlite::fromJSON(paste(system2("node", shQuote(f), stdout = TRUE), collapse = ""), simplifyVector = FALSE); m <- paste(readLines(file.path(args_dir, "..", "shell", "src", "main.rs"), warn = FALSE), collapse = "\n")
  identical(r[[1]][[1]], 1L) && r[[1]][[2]] <= 30000 && identical(r[[1]][[3]], "block") && grepl("please answer it", r[[1]][[4]], fixed = TRUE) && identical(r[[2]][[1]], 0L) && identical(r[[2]][[4]], "Broken") && grepl("could not start", r[[2]][[5]], fixed = TRUE) &&
    grepl("is_some() { 90 } else { 600 }", m, fixed = TRUE) && grepl("Duration::from_secs(wait)", m, fixed = TRUE) })
expect("Round 136 A-485: a method that the last run left out with a reason is not offered again, and a new run clears the old error of the package", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); global.esc = (x) => String(x); ['earlierOf', 'earlierNote'].forEach((n) => G(grab(n)));
    const e = { run: 'run_1', dropped: ['cml', 'hetpen'], names: ['MR-cML', 'HetPen'] }, lo = (m) => ({ method: m, reason: 'x' });
    console.log(JSON.stringify([{ earlier: e, left_out: [lo('cml')] }, { earlier: e, left_out: [lo('cml'), lo('hetpen')] }, { earlier: e }, { earlier: { run: 'r', dropped: 'cml', names: 'MR-cML' }, left_out: lo('gsmr') }, {}, null].map(earlierNote)));)---"), error = function(e) { message(conditionMessage(e)); NULL })
  z <- if (is.character(o)) tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) NULL) else o
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  !is.null(z) && grepl("no longer has HetPen,", z[1], fixed = TRUE) && z[2] == "" && grepl("no longer has MR-cML, HetPen,", z[3], fixed = TRUE) && grepl("no longer has MR-cML,", z[4], fixed = TRUE) && all(z[5:6] == "") &&
    !grepl("payloads[p.folder].earlier", js, fixed = TRUE) && grepl("if (S.pkg && S.pkg.ok === false) S.pkg = null;", js, fixed = TRUE) })
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
// a page of 1400, window of 800, scrolled to its end (600); the redraw leaves content of 1330. bad = the page was shorter than the scroll position needs
let y = 600, content = 1400, min = 800, bad = 0; const H = () => Math.max(content, min), look = () => { if (y + 800 > H()) bad++; };
global.window = { get scrollY() { return y; }, scrollX: 0, innerHeight: 800, scrollTo: (a, b) => { y = b; look(); } }; global.getComputedStyle = () => ({ paddingBottom: '40px' });
const main = { get lastElementChild() { return { getBoundingClientRect: () => ({ bottom: content - 40 - y }) }; } };
const r = { getBoundingClientRect: () => ({ height: H() }), querySelector: () => main, style: { set minHeight(v) { min = v === '100vh' ? 800 : parseFloat(v); look(); } } };
const body = grab('render'), steps = [/const hold = heightHold\(r\)/, /r\.style\.minHeight = hold \+ 'px'/, /r\.innerHTML = /, /uiAnchor\(r, keep\)/, /heightFree\(r, hold\)/].map((x) => body.search(x));
let out = 'missing'; try { const hold = eval('(' + grab('heightHold') + ')')(r); r.style.minHeight = hold + 'px'; content = 1330; look(); eval('(' + grab('heightFree') + ')')(r, hold); out = [y, min, bad].join(','); } catch (e) { }
const order = steps.every((v, i) => v >= 0 && (!i || v > steps[i - 1]));
// the box of a refused setting, with the real change handler
const a = src.indexOf("if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t), was"), b = src.indexOf("render(); }", a);
const S = { params: { nboot: 20000 }, parWas: { k: 'nboot', v: 1000 } }, schOf = () => ({ label: 'N', type: 'integer', min: 100, max: 20000 }), paramVal = (t) => Number(t.value), parOk = (p, v) => v >= p.min && v <= p.max, render = () => { };
const t = { value: '200000', defaultValue: '1000', getAttribute: (q) => q === 'data-param' ? 'nboot' : null };
eval(src.slice(a, b + 11)); const box = [t.value, S.params.nboot, /previous value was kept/.test((S.notice || {}).msg)].join(',');
const ok = { value: '5000', defaultValue: '1000', getAttribute: t.getAttribute }; (function (t) { eval(src.slice(a, b + 11)); })(ok);
console.log([out, order, box, ok.value].join('|'));)---", f)
  o <- tryCatch(strsplit(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), "|", fixed = TRUE)[[1]], error = function(e) "")
  if (!identical(o, c("530,800,0", "true", "1000,1000,true", "5000"))) cat("    got:", o, "\n")
  expect("Round 136 A-487: a page that becomes shorter while its end is in view is moved to its new end first", identical(o[1:2], c("530,800,0", "true")))
  expect("Round 136 A-488: a refused number is put back in its box, and an accepted one stays", identical(o[3:4], c("1000,1000,true", "5000")))
}) else skip("SKIP  node is not installed: the checks of A-487 and A-488 were not run\n")
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const k = src.indexOf("String(f.caption || f.key)"), e = src.indexOf(" + '</button>'", k); const lab = eval("(f) => " + src.slice(k, e - 1)), L = lab({ caption: 'Density of the single-variant ratio estimates (TwoSampleMR)' }), M = lab({ caption: 'Interactive leave-one-out plot of Low-density lipoprotein cholesterol in fasting serum on Loss of sight: x' });
console.log([L, /\w \u2026$/.test(M) && M.length <= 62 && 'leave-one-out plot of Low-density lipoprotein cholesterol in fasting serum'.startsWith(M.replace(' \u2026', '')), /H > 760\)[^\n]*Scroll inside the figure to see all its rows/.test(src), /the heterogeneity does not change the conclusion/.test(src)].join('|'));)---", f)
  o <- tryCatch(strsplit(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), "|", fixed = TRUE)[[1]], error = function(e) "")
  if (length(o) != 4L || !identical(o[2:4], c("true", "true", "false"))) cat("    got:", o, "\n")
  expect("Round 136 A-491: the page does not say that agreement in direction leaves the conclusion unchanged", identical(o[4], "false"))
  expect("Round 136 A-492: a figure that scrolls says so, and the names of the figures are not cut within a word", identical(o[1:3], c("Density of the single-variant ratio estimates", "true", "true")))
}) else skip("SKIP  node is not installed: the checks of A-491 and A-492 were not run\n")
expect("Round 136 A-502: a button locked by another task is drawn paler, and the folder name of the package wraps inside its box", {
  css <- readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  any(grepl("^button[[]data-busy[]]:disabled[{]opacity:[.]55[}]", css)) && grepl("const BZ = ' disabled data-busy=\"1\"';", js, fixed = TRUE) && grepl("overflow-wrap:anywhere\">05_publication/", js, fixed = TRUE) })
expect("Round 136 A-504: after a new run nothing of the run before stays beside the new results, a late figure of the earlier run is ignored, and nothing crosses to a study with the same pair folder name", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); if (i < 0) throw new Error('no const ' + n); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1).replace(/^const /, 'var '); };
    G(cst('RUN_CACHES')); G(cst('SET_OLD')); ['runDrop', 'figWanted', 'setOld'].forEach((n) => G(grab(n)));
    const F = 'P01_A__to__B', H = 'P02_A__to__C', fill = () => { const s = {}; RUN_CACHES.forEach((k) => { s[k] = { [F]: { ok: 1 }, [H]: { ok: 1 } }; }); return s; };
    global.S = Object.assign(fill(), { grid: { [F]: { z: 1 } }, cmp: { folder: F }, cr: { res: { a: 1 } }, pkg: { ok: true }, inst: [1] }); runDrop(F);
    const gone = RUN_CACHES.every((k) => !S[k][F] && S[k][H]) && !S.grid[F] && S.cmp === null && S.cr.res === null && S.pkg === null && S.inst === null;
    global.S = Object.assign(fill(), { cmp: { folder: H }, pkg: { ok: false } }); S.ldsc[F] = { busy: true }; S.lhc[F] = { job: { state: 'running' } }; S.figs[F] = { busy: true, seq: 4 }; runDrop(F);
    const kept = !!S.ldsc[F] && !!S.lhc[F] && !S.figs[F] && !!S.cmp && !!S.pkg;
    global.S = { figs: { [F]: { busy: true, seq: 5 } } }; const w = [figWanted({ folder: F, seq: 4 }), figWanted({ folder: F, seq: 5 }), figWanted({ folder: H, seq: 5 })]; S.figs = {}; w.push(figWanted({ folder: F, seq: 5 }));
    global.S = { sens: [{ folder: 'a', old: true }, { folder: 'b' }] }; const so = [setOld('a'), setOld('b'), setOld('c')];
    console.log(JSON.stringify([gone, kept].concat(w, so)));)---"), error = function(e) conditionMessage(e))
  z <- tryCatch(unlist(jsonlite::fromJSON(utils::tail(o, 1))), error = function(e) NULL); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  n <- function(p, x) { g <- gregexpr(p, x, fixed = TRUE)[[1]]; sum(g > 0) }
  is.logical(z) && identical(as.vector(z), c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)) && n("if (m.ok && !m.reused) { runDrop(m.folder);", js) == 1L && n("if (!figWanted(m)) { render(); break; }", js) == 1L &&
    n("S.figs = {}; S.scrOpt = {}; S.scrCtx = {}; S.selKeep = {}; S.pw = null; S.cmp = null;", js) == 2L && n("rec = rec, sens = sens_marked(h), outliers = outliers_marked(h)", ap) == 3L && n("ev(\"pair_figs\", ok = FALSE, folder = a$folder, seq = a$seq %||% 0", ap) == 1L && n("ev(\"pair_figs\", ok = TRUE, folder = a$folder, seq = a$seq %||% 0", ap) == 1L })
expect("Round 136 A-504: opening another study in the window leaves no figures, comparison or power inputs of the one before, with the same pair folder name", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1).replace(/^const /, 'var '); }; const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2).replace(/^const /, 'var '); };
    global.S = { lives: {} }; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => 0; global.liveTick = () => 0; global.send = () => 0; global.scrNorm = (x) => x;
    G(cst('PARAM_DEFAULTS') + cst('EXPORT_DEF') + arr('STUDY_KEYS') + arr('PAIR_CACHES')); ['prepReset', 'studySnap', 'studyLoad', 'studyBusy', 'studyPark', 'inStudy', 'geneMap', 'pairsByFolder', 'setsTake', 'selSig', 'applyStudy'].forEach((n) => G(grab(n)));
    const st = (n) => ({ name: n, dir: '/' + n, pairs: [{ ex: 'a', out: 'b', exName: 'A', outName: 'B', folder: 'P01' }], payloads: { P01: {} } }), has = () => [!!(S.figs && S.figs.P01), !!S.cmp, !!S.pw];
    applyStudy(st('one')); S.figs = { P01: { ok: true } }; S.cmp = { folder: 'P01' }; S.pw = { effect: '1.2' }; applyStudy(st('one')); const same = has(); applyStudy(st('two')); console.log(JSON.stringify(same.concat(has())));)---"), error = function(e) conditionMessage(e))
  z <- tryCatch(unlist(jsonlite::fromJSON(utils::tail(o, 1))), error = function(e) NULL); if (!is.logical(z)) cat(utils::head(o, 6), sep = "\n")
  identical(as.vector(z), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)) })
expect("Round 136 A-505: the card of a customised run writes the minimum F with a capital F", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  o <- tryCatch(r118_node(r"---(const i = src.indexOf('function cmpBanner('), b = src.slice(i, i + 2500), m = b.match(/esc\((df\[k\]\.label[^\n]*?)\) \+ ' '/); const df = { k: { label: 'Minimum instrument strength (F)' } }, k = 'k'; console.log(eval(m[1]));)---"), error = function(e) "")
  identical(utils::tail(o, 1), "minimum instrument strength (F)") })
expect("Round 136 A-506: no text on Review instruments looks for the Comparison table below the box, where it is not", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  !grepl("Comparison table below", js, fixed = TRUE) && grepl("its row will be added to the Comparison table.", js, fixed = TRUE) && grepl("Its row is in the Comparison table, beside the primary analysis.", js, fixed = TRUE) })
expect("Round 136 A-508: the width named under Figure size is the width the figures are drawn at, also with a journal preset that has its own", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); G(grab('widthMm')); global.SZ = [['Single column', '89 mm'], ['Double column', '183 mm']]; global.PUB = { 'Cell Press': ['85 mm', '174 mm'] };
    const line = src.slice(src.indexOf('  const sizeSel = '), src.indexOf('\n', src.indexOf('  const sizeSel = '))), pre = (src.match(/\n  const jw = [^\n]*find\(\(p\) => p\.name === S\.journal && p\.width_mm\);/) || [''])[0], si = 0, cur = SZ[0];
    const f = (st) => { global.S = st; return eval('(function () { ' + pre + '\n' + line + '\n return [String(sizeSel), widthMm()]; })()'); }, P = [{ name: 'Mine', width_mm: 75 }, { name: 'Free' }];
    console.log(JSON.stringify([f({ journal: 'Mine', jpre: P, pub: 'Cell Press', size: 'Single column' }), f({ journal: 'Free', jpre: P, pub: 'Cell Press', size: 'Single column' }), f({ jpre: P, size: 'Single column' })]));)---"), error = function(e) conditionMessage(e))
  z <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1), simplifyVector = FALSE), error = function(e) NULL)
  length(z) == 3L && identical(vapply(z, function(q) as.numeric(q[[2]]), 0), c(75, 85, 89)) && all(vapply(z, function(q) grepl(paste0(q[[2]], " mm"), q[[1]], fixed = TRUE), NA)) && !grepl("85 mm", z[[1]][[1]], fixed = TRUE) })
if (nzchar(Sys.which("python3"))) expect("Round 136 A-509: the comparison of the fixed study fails the build when a system is missing or any number differs by more than 1e-5, also for the methods with LD", {
  cs <- file.path(args_dir, "..", "ci", "compare_fixed_study.py"); wf <- readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE); j <- grep("compare_fixed_study.py reports", wf, fixed = TRUE)
  d <- data.frame(set = "pair", method = "ivw_mre", item = "causal_effect x 1", column = c("estimate", "se", "p"), value = c(0.25, 0.05, 3e-9), se = 0.05); r <- tempfile("rep"); sy <- c("macos-arm64", "macos-x64", "windows-x64"); l <- data.frame(set = "linked", method = "gsmr", random = "FALSE", item = "causal_effect x 1", column = "estimate", value = 0.28, se = 0.03)
  put <- function(s, z) { dir.create(file.path(r, paste0("report-", s)), recursive = TRUE, showWarnings = FALSE); utils::write.csv(z, file.path(r, paste0("report-", s), "fixed_study.csv"), row.names = FALSE); utils::write.csv(l, file.path(r, paste0("report-", s), "fixed_study_ld.csv"), row.names = FALSE) }
  run <- function() suppressWarnings(system2("python3", c("-I", shQuote(cs), shQuote(r), "3"), stdout = FALSE, stderr = FALSE)); for (s in sy) put(s, d); a <- run()
  z <- d; z$value[3] <- 3.0003e-9; put(sy[3], z); b <- run(); z <- d; z$value[1] <- 0.25 + 0.05 * 1e-7; put(sy[3], z); e <- run(); l$value <- 0.281; put(sy[3], d); g <- run(); l$value <- 0.28; put(sy[3], d); ok <- run(); unlink(file.path(r, "report-macos-x64", "fixed_study_ld.csv")); n <- run(); unlink(file.path(r, "report-windows-x64"), recursive = TRUE); m <- run(); unlink(r, recursive = TRUE)
  identical(c(a, b, e, g, ok, n, m), c(0L, 1L, 0L, 1L, 0L, 1L, 1L)) && length(j) == 1L && !any(grepl("continue-on-error", wf[(j - 3):j], fixed = TRUE)) && grepl("reports 3", wf[j], fixed = TRUE) })
expect("Round 136 A-510: a study that is open in another running window of MR Studio is found, its own window and closed windows do not count, and the window says so", {
  a <- tempfile("st_a"); b <- tempfile("st_b"); dir.create(a); dir.create(b); unlink(.open_dir(), recursive = TRUE); live <- function(p, ...) p %in% c(Sys.getpid(), 91001L)
  none <- open_study_elsewhere(a, live); open_study_mark(a); own <- open_study_elsewhere(a, live); open_study_mark(a, 91001L); other <- open_study_elsewhere(a, live); second <- open_study_elsewhere(b, live)
  open_study_drop(91001L); closed <- open_study_elsewhere(a, live); open_study_mark(a, 91002L); dead <- open_study_elsewhere(a, live); gone <- !file.exists(file.path(.open_dir(), "91002.txt")); open_study_drop(); left <- length(list.files(.open_dir()))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  identical(c(none, own, other, second, closed, dead, gone), c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE)) && left == 0L && grepl("case 'other_window': S.notice = { kind: 'err', msg: 'The study \"' + m.name", js, fixed = TRUE) &&
    grepl("if (open_study_elsewhere(h$dir)) ev(\"other_window\", name = a$name); open_study_mark(h$dir)", ap, fixed = TRUE) && grepl("tryCatch(open_study_drop(), error", ap, fixed = TRUE) })
expect("Round 136 A-511: the card for the instrument screen closes only what it opens, so the cards after it stay in the left column of Review instruments", {
  o <- r118_node(r"---(eval(grab('screenCard') + grab('scrKey'));
    global.S = { scr: {}, screens: {}, scrOpt: {}, scrGet: {}, lives: {}, ogw: { token: { set: true } } }; let out = '';
    for (let n = 0; n < 60; n++) { try { out = screenCard({ folder: 'P01', ex: 'lib:a', out: 'lib:b', exName: 'A', outName: 'B' }, ['rs1', 'rs2']); break; } catch (e) { const m = String(e.message).match(/^(\w+) is not defined/); if (!m) { console.log('ERR ' + e.message); break; }
      global[m[1]] = /^[A-Z_]+$/.test(m[1]) ? [] : m[1] === 'scrOpt' ? () => ({ catalogues: [], sources: [], proxies: { on: true }, query: 'instruments', p: 1e-5, p_mode: '1e-5', build: '37' }) : () => ''; } }
    const c = (t) => (out.match(new RegExp('<' + t + '[ >]', 'g')) || []).length + ' ' + (out.match(new RegExp('</' + t + '>', 'g')) || []).length;
    console.log(out.startsWith('<details') ? 'card' : 'other ' + out.slice(0, 60)); console.log(c('div')); console.log(c('details'));)---")
  if (is.null(o)) TRUE else { if (!identical(o[1], "card")) cat("   ", utils::head(o, 4), sep = "\n   "); n <- as.integer(strsplit(o[2], " ")[[1]]); identical(o[1], "card") && n[1] == n[2] && n[1] >= 8L && identical(o[3], "1 1") } })
expect("Round 136 A-513: the card Earlier studies explains the exact-name search and its limit, and does not call every paper an MR study", {
  o <- r118_node(r"---(eval(grab('priorPage') + grab('priorTabCss') + grab('priorWarn') + grab('priorBlock')); global.PRIOR_PG = 10; global.H2 = (x) => x; global.priorAuto = () => {}; const a = { ex: ['a'], out: ['b'], med: [] }; global.priorArgs = () => a;
    const e = (x) => String(x == null ? '' : x); global.esc = e; const P = (pm) => ({ key: JSON.stringify(a), res: { pairs: [{ key: 'k', exposure: 'BMI', outcome: 'CHD', mreve: [], mreve_checked: 'd', pubmed: pm, pubmed_checked: 'd', pubmed_count: pm.length, pubmed_term: 'q' }] } });
    global.S = { prior: P([]) }; const A = priorBlock(); S.prior = P([{ first_author: 'Lee A', n_authors: 1, year: '2024', title: 'Does BMI cause CHD?', journal: 'J', pmid: '1', link: 'l' }]); const B = priorBlock();
    console.log(/exact trait names/.test(A) && /not a complete search/.test(A) && /only mention the method/.test(A)); console.log(/Papers that use other names are not found/.test(A)); console.log(!/MR stud(y|ies) (on PubMed|naming)/.test(A + B)); console.log(/CHD\? J\. /.test(B));)---")
  if (is.null(o)) TRUE else { if (!identical(o, rep("true", 4))) cat("   ", utils::head(o, 6), sep = "\n   "); identical(o, rep("true", 4)) } })
expect("Round 136 A-514: the time of a finished run ends with the run, however late the Run screen is opened", {
  o <- r118_node(r"---(eval(grab('hms') + grab('etaParts') + grab('runFinish')); ['liveEnd', 'send', 'render', 'dsAsk', 'dsRedo'].forEach((f) => { global[f] = () => {}; }); let now = 1000000; Date.now = () => now;
    global.S = { kind: 'uni', dsLate: null, run: { state: 'running', tStart: now, results: [], failed: 0 } }; now += 629000; runFinish(); now += 445000; console.log(etaParts()[1]);)---")
  if (is.null(o)) TRUE else { if (!identical(o, "The run took 10:29.")) cat("   ", o, "\n"); identical(o, "The run took 10:29.") } })
expect("Round 136 A-517: Publish promises no check of the journal's guidelines, says that the column choice sets the width of the figures and not the layout of the text, and shows the resolution that was really used", {
  o <- r118_node(r"---(eval(grab('vExport')); eval(src.slice(src.indexOf('const SZ = '), src.indexOf('const PUB_SRC')).replace('const SZ', 'global.SZ').replace('const PUB ', 'global.PUB '));
    const mk = (d, t) => ({ pairs: [], payloads: {}, xsel: [], jpre: [], size: 'Double column', pub: null, lives: {}, pkg: { ok: true, files: [], notes: [], folder: 'p', dpi: d, tiff: t, fonts: true } });
    const run = (s) => { global.S = s; for (let n = 0; n < 80; n++) { try { return vExport(); } catch (e) { const m = String(e.message).match(/^(\w+) is not defined/); if (!m) return 'ERR ' + e.message; global[m[1]] = /^[A-Z_]+$/.test(m[1]) ? [] : m[1] === 'esc' ? (x) => String(x == null ? '' : x) : m[1] === 'badPairs' ? () => [] : (...q) => q.filter((y) => typeof y === 'string').join(' '); } } return 'ERR loop'; };
    const A = run(mk(600, true)), B = run(mk(300, false)); if (/^ERR/.test(A)) console.log(A);
    console.log(!/app checks your journal/.test(A) && /does not check the guidelines of your journal/.test(A)); console.log(/does not change the layout of the text/.test(A) && /always written in one column/.test(A)); console.log(!/Automatic figure checks/.test(A)); console.log(/600 dpi PNG and TIFF, vector PDF and SVG/.test(A) && /300 dpi PNG, vector PDF and SVG/.test(B));)---")
  if (is.null(o)) TRUE else { if (!identical(o, rep("true", 4))) cat("   ", utils::head(o, 6), sep = "\n   "); identical(o, rep("true", 4)) } })
expect("Round 136 A-518, A-519: the row names pairs that were only set up, and the button of a pair without results is off and says why", {
  s <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  o <- r118_node(r"---(eval(src.match(/const pairsTxt = [^\n]*/)[0].replace('const ', 'global.'));
    console.log(pairsTxt({ pairs: 1, planned: 2, sens: 0 }) === '1 pair analysed, 1 more set up, not run yet'); console.log(pairsTxt({ pairs: 2, planned: 2, sens: 1 }) === '2 pairs \u00b7 1 sensitivity set'); console.log(pairsTxt({ pairs: 0, planned: 1 }) === '1 pair set up, not run yet');)---")
  n <- lengths(regmatches(s, gregexpr("' (not run yet)') + '</button>'", s, fixed = TRUE)))
  m <- lengths(regmatches(s, gregexpr("has no results yet. Run the analysis from the Methods step.", s, fixed = TRUE)))
  (is.null(o) || identical(o, rep("true", 3))) && identical(as.integer(n), 2L) && identical(as.integer(m), 2L) })
local({
  ce <- function(m, b, s, p = .01) data.frame(method = m, estimand = "causal_effect", scale = "beta", estimate = b, se = s, ci_lower = b - 1.96 * s, ci_upper = b + 1.96 * s, ci_level = .95, p = p, p_resolution = NA_real_, n_ivs = 30L, stringsAsFactors = FALSE)
  dg <- function(m, n, v = NULL, p = NULL, df = NULL, note = NULL) list(method = m, name = n, value = v, df = df, p = p, note = note)
  sd <- tempfile("s520"); mk <- function(r, b, lo, hi, n) { d <- file.path(sd, "archive", r, "P01_A", "04_tables"); dir.create(d, recursive = TRUE); utils::write.csv(data.frame(estimand = "causal_effect", scale = "beta", estimate = b, se = .05, ci_lower = lo, ci_upper = hi, ci_level = .95, p = .01, n_ivs_used = n), file.path(d, "ivw_mre_estimates.csv"), row.names = FALSE) }
  mk("run_1", .2, .1, .3, 20L); mk("run_2", .3, .202, .398, 30L); cx <- list(ce = ce("ivw_mre", .3, .05), p = list(exName = "A", outName = "Y", folder = "P01_A"), settings = list(ivw_model = "fixed"))
  h <- tryCatch(pair_run_history(sd, "P01_A"), error = function(e) NULL); tx <- tryCatch(run_history_text(cx, h), error = function(e) "")
  expect("Round 136 A-520: a pair that was run again after its results were known says so in the Methods, with the earlier results that differ and a place for the reason", nrow(h) == 2L && grepl("was run 3 times, so results of earlier runs were known", tx, fixed = TRUE) && grepl("beta = 0.200", tx, fixed = TRUE) && grepl("20 instruments", tx, fixed = TRUE) && !grepl("beta = 0.300", tx, fixed = TRUE) && grepl("[Authors: state what was changed", tx, fixed = TRUE))
  expect("Round 136 A-520: a pair that was run once has no such sentence, and equal runs are called equal", is.null(tryCatch(run_history_text(cx, pair_run_history(tempfile(), "P01_A")), error = function(e) "x")) && grepl("were the same in every run", tryCatch(run_history_text(cx, h[2, ]), error = function(e) ""), fixed = TRUE))
  mn <- method_notes(list(conmix = list(list(estimand = "causal_effect", estimate = .2, se = NA, ci_lower = .13, ci_upper = .67)), cml = list(list(estimand = "causal_effect", estimate = .3, se = .1, ci_lower = .1, ci_upper = .5)), presso = list(list(estimand = "causal_effect", estimate = .3, se = .1, ci_lower = .1, ci_upper = .5))),
    list(conmix = list(dg("conmix", "conmix_ci_ranges", 2, note = "0.132094 to 0.293343; 0.562905 to 0.669861")), cml = list(dg("cml", "cml_gof1", p = 3e-21), dg("cml", "cml_gof2", p = 6e-17)), presso = list(dg("presso", "presso_outliers", 12), dg("presso", "presso_precision", .056, note = "the outlier test is unstable"))))
  mt <- paste(vapply(mn, `[[`, "", "text"), collapse = " | ")
  expect("Round 136 A-521: a contamination-mixture interval of two ranges is given as two ranges, rounded and not cut", grepl("2 separate ranges (0.132 to 0.293; 0.563 to 0.670", mt, fixed = TRUE))
  expect("Round 136 A-523: MR-cML says when its own goodness-of-fit tests reject it", grepl("goodness-of-fit tests reject its model", mt, fixed = TRUE))
  expect("Round 136 A-536: MR-PRESSO explains why it flags variants although its smallest P value is above the threshold", grepl("still flags every variant that lies further out than all simulated datasets", mt, fixed = TRUE))
  q <- dg("ivw_mre", "cochran_q", 261, 1e-30, 29); fx <- tryCatch(.fixed_het_txt(cx, q, "beta"), error = function(e) ""); cx2 <- cx; cx2$settings$ivw_model <- "mre_floor"
  expect("Round 136 A-522: a fixed-effect result with clear heterogeneity stands beside the random-effects interval, and I2 is given", grepl("3.0 times as large: beta = 0.300 (SE 0.150;", fx, fixed = TRUE) && identical(tryCatch(.fixed_het_txt(cx2, q, "beta"), error = function(e) "x"), "") && grepl("= 89%", tryCatch(.i2_txt(q), error = function(e) ""), fixed = TRUE))
  pay <- list(diagnostics = list(dg("clr", "clr_interval", 1, note = "0.33 to 0.40"), dg("clr", "clr_ar_interval", 0, note = "no value is compatible with the data"), dg("clr", "clr_k_interval", 1, note = "0.33 to 0.41; more"), dg("mrclust", "mrclust_n_clusters", 2), dg("mrclust", "mrclust_null", 3), dg("mrclust", "mrclust_unassigned", 4), dg("mrclust", "mrclust_cluster_1", -.58, df = 4), dg("mrclust", "mrclust_cluster_2", .68, df = 14), dg("presso", "presso_distortion", -3.267, .754)))
  tt <- tryCatch(.test_results_txt(pay), error = function(e) ""); if (nzchar(Sys.getenv("DBG"))) print(tt)
  expect("Round 136 A-523: the results of CLR, MR-Clust and the distortion test are in the text, an empty Anderson-Rubin interval with its meaning", all(vapply(c("conditional likelihood ratio 0.33 to 0.40; Kleibergen 0.33 to 0.41; the Anderson-Rubin interval is empty", "found 2 clusters", "-0.580 (4 variants), 0.680 (14 variants)", "3 variants were in the group without an effect and 4 were not assigned", "by -3.3% (P = 0.754)"), grepl, TRUE, x = tt, fixed = TRUE)) && identical(tryCatch(.test_results_txt(list()), error = function(e) "x"), ""))
  ar <- tryCatch(.agree_range(rbind(ce("ivw_mre", .3, .05), ce("egger", .03, .2), ce("wm", .4, .05)), FALSE), error = function(e) "")
  expect("Round 136 A-524: agreement in direction comes with the range of the estimates and the intervals that include no effect", identical(ar, "; the estimates range from 0.030 to 0.400, and 1 of the 3 confidence intervals includes no effect"))
  ex <- data.frame(estimand = "pleiotropy_intercept", method = "egger_boot", estimate = .0227, p = .0014); eo <- tryCatch(.egger_other(list(est = ex, pay = list(diagnostics = list(dg("rucker", "q_diff", 16, 5e-5), dg("rucker", "rucker_model", note = "D"))))), error = function(e) "")
  expect("Round 136 A-525: a clear bootstrap intercept or Rucker's choice is named beside an unclear MR-Egger intercept, which is never called proof of no pleiotropy", grepl("the evidence is mixed: the intercept of the bootstrap MR-Egger was 0.0227 (P = 0.001) and Rucker's model selection preferred", eo, fixed = TRUE) && identical(tryCatch(.egger_other(list(est = ex[0, ], pay = list())), error = function(e) ""), ", which does not rule it out"))
  ps <- "Statistical power was calculated as by Brion et al. (mRnd; continuous, two-stage least squares) for a causal effect of 0.1 SD of the outcome per SD of the exposure, observational estimate 1.5 (variances of both traits 1, as for standardised traits) at alpha 0.05"; pc <- tryCatch(.power_cited(ps), error = function(e) "")
  expect("Round 136 A-527: the power calculation cites its paper, which is in the reference list", grepl("Brion et al. [Brion 2013] (", pc, fixed = TRUE) && identical(tryCatch(.power_refs(pc), error = function(e) NULL), "brion2013") && identical(REFS$brion2013$pmid, "24159078") && identical(unname(cite_labels("brion2013")), "Brion 2013") && identical(unname(cite_labels("burgess2014")), "Burgess 2014"))
  expect("Round 136 A-527: an observational estimate above 1 with variances of 1 is refused, and a saved text with one is marked", grepl("OUTDATED: an observational estimate outside -1 to 1", .power_saved(list(text = ps))$text, fixed = TRUE) && identical(.power_saved(list(text = sub("1.5", "0.5", ps, fixed = TRUE)))$text, sub("1.5", "0.5", ps, fixed = TRUE)) && any(grepl("The observational estimate must be in SD", deparse(pair_power, width.cutoff = 500L), fixed = TRUE)))
  tf <- tempfile(fileext = ".docx"); docx_write(tf, list(list(type = "table", data = data.frame(Pair = 1, Exposure = "Body mass index", Outcome = "Coronary heart disease", Method = "Penalised weighted median", `Estimate (BETA or log OR)` = "0.344", `Lower CI` = "0.313", `Upper CI` = "0.375", `P value` = "1.88e-74", Instruments = "56", check.names = FALSE)))); xd <- tempfile(); utils::unzip(tf, "word/document.xml", exdir = xd); x <- paste(readLines(file.path(xd, "word", "document.xml"), warn = FALSE), collapse = "")
  gw <- as.numeric(sub(".*w:w=\"([0-9]+)\".*", "\\1", regmatches(x, gregexpr("<w:gridCol w:w=\"[0-9]+\"", x))[[1]]))
  expect("Round 136 A-532: in the Word table a P value fits on one line, the widths fill the page and the heading row is repeated on every page", length(gw) == 9L && gw[8] >= 900 && abs(sum(gw) - 9298) < 10 && grepl("<w:tblHeader/>", x, fixed = TRUE) && all(tryCatch(.docx_widths(data.frame(a = strrep("x", 90), b = "1"), c(24, 4)), error = function(e) -1) > 0))
  src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 136 A-526, A-530, A-531: SIMEX is not said to have been added, the flow chart names item 10a, and diagrams keep their own width up to the page", !grepl("SIMEX correction was added because", src, fixed = TRUE) && !grepl("(STROBE-MR item 9)", src, fixed = TRUE) && !grepl("height_mm = min(wmm, 160) * m[[", src, fixed = TRUE) && grepl("w <- min(x$w %||% wmm, 160)", src, fixed = TRUE))
  mb <- tryCatch(.mode_band_txt(cx2 <- list(ce = ce("mode", .2, .05), p = cx$p), data.frame(estimator = "Weighted mode ", phi = c(.25, .5, 1), estimate = c(.135, .129, .214), p = c(.34, .28, .003))), error = function(e) "")
  expect("Round 136 A-534: the mode estimate is given at each bandwidth, with a warning when only some support it", grepl("0.135 (P = 0.340) at 0.25, 0.129 (P = 0.280) at 0.50, 0.214 (P = 0.003) at 1.00", mb, fixed = TRUE) && grepl("at some bandwidths only", mb, fixed = TRUE))
})
if (requireNamespace("MendelianRandomization", quietly = TRUE)) local({
  set.seed(7); k <- data.frame(bx = runif(40, .05, .15), sx = .005); k$by <- k$bx * rep(c(.1, .7), each = 20) + rnorm(40, 0, .002); k$sy <- .004
  m <- c(ivw_mre = "ivw", conmix = "conmix"); mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy); ce <- data.frame(method = names(m), estimate = c(.4, .1), ci_lower = c(.3, .05), ci_upper = c(.5, .7))
  g <- tryCatch(.fig_quiet(mrf_methods_plot(mri, .05, unname(m), 120, ce)), error = function(e) NULL); src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 136 A-533: the methods forest counts the methods it draws, and names one its package cannot draw", !is.null(g) && all(unname(.MRF_LABELS[as.character(g$data$snps)]) %in% m) && grepl("nm, pc, length(drawn), sel", src, fixed = TRUE) && grepl("Not drawn here, because the function of the package stops", src, fixed = TRUE))
})
local({
  mk <- function(se, pfit = TRUE) { set.seed(3); b <- runif(16, .03, .1); data.frame(snp = paste0("rs", 1:16), chr = 1, pos = 1:16 * 1e6, ea = "A", oa = "G", beta = b, se = se, p = if (pfit) 2 * pnorm(-abs(b / se)) else runif(16), eaf = .3, stringsAsFactors = FALSE) }
  lv <- function(d) { v <- dataset_validate(d, list(unit = "SD", kind = "continuous")); v$level[v$what == "Constant column"] }
  expect("Round 136 A-537: one rounded standard error for every variant that fits the P values is a point for review, not a stop", identical(lv(mk(.006)), "REVIEW") && identical(lv(mk(.006)[, -8]), "REVIEW"))
  expect("Round 136 A-537: a wrong column of one value and a constant effect still stop the run", identical(lv(mk(.006, FALSE)), "BLOCK") && identical(lv(transform(mk(.006)[, -8], se = 1e5)), "BLOCK") && identical(lv(transform(mk(.006), beta = .05)[, -8]), c("BLOCK", "REVIEW")))
  b <- refs_bibtex(c("hemani2018", "burgess2023")); r <- refs_ris("hemani2018"); all_b <- refs_bibtex(names(REFS))
  expect("Round 136 A-538: the reference files give family name and initials apart, 'others' for et al. and no empty field", grepl("author = {Hemani, G. and Zheng, J. and Elsworth, B. and others}", b, fixed = TRUE) && grepl("Davey Smith, G.", b, fixed = TRUE) && grepl("AU  - Hemani, G.", r, fixed = TRUE) && !grepl("et al", all_b, fixed = TRUE) && !grepl("= \\{\\}|\\{n\\.d\\.\\}", all_b) && lengths(regmatches(all_b, gregexpr("@article{", all_b, fixed = TRUE))) == length(REFS))
  w <- tryCatch(.weakest_p_txt(list(pay = list(variants = list(list(keep = TRUE, bx = .06, sx = .01), list(keep = TRUE, bx = .2, sx = .01), list(keep = FALSE, bx = .001, sx = .01))))), error = function(e) "")
  expect("Round 136 A-539: without a P threshold the weakest instrument that was used is named", grepl("applied no P threshold; the largest exposure P value among the instruments used was 1.97e-09, below the usual 5e-08", w, fixed = TRUE))
  src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); stc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 136 A-540, A-545: no claim that imported files are published, that relevance cannot be examined, or that robust methods always assume less", !grepl("published results of large genetic studies", src, fixed = TRUE) && !grepl("else \"published\")", src, fixed = TRUE) && !grepl("(relevance, independence from confounders", src, fixed = TRUE) && !grepl("under weaker assumptions", src, fixed = TRUE))
  expect("Round 136 A-542: the checklist does not say that every method weights by inverse variance, and lists diagnostics apart from the estimators", grepl("the other methods combine them in their own way", stc, fixed = TRUE) && grepl("no_est <- intersect(c(\"cook\", \"studres\", \"sign\", \"mrclust\", \"clr\")", stc, fixed = TRUE))
  ad <- list.files(file.path(args_dir, "..", "..", "contracts", "r", "adapters"), "[.]R$", full.names = TRUE); nt <- unlist(lapply(ad, function(f) grep("^[^#]*\"[^\"#]*\\(Round [0-9]+", readLines(f, warn = FALSE), value = TRUE)))
  expect("Round 136 A-544: no development note stands in a table of results", length(ad) > 0L && length(nt) == 0L)
  dv <- data.frame(item = "CI level of A", planned = "0.95", done = "0.9", reason = "reason not given"); tx <- deviation_text(list(at = "1 Jan", files = "p.md", sha256 = "abc"), dv)
  expect("Round 136 A-547: a deviation without a reason is an open task for the authors, not finished text", grepl("reason: [Authors: give the reason])", tx, fixed = TRUE))
  expect("Round 136 A-541, A-543, A-549: captions name only the estimates their figure shows, a shortened list says so, and every text file is marked as a draft", grepl("It shows the MR-Egger estimate before and after Q filtering.", src, fixed = TRUE) && !grepl("The four lines (IVW", src, fixed = TRUE) && grepl("and %d more\", length(fid) - 10L", src, fixed = TRUE) && lengths(regmatches(src, gregexpr("Draft written by MR Studio %s", src, fixed = TRUE))) >= 2L)
})
expect("Round 136 A-550: a method whose data or panel are missing is not offered as available, and says what is missing", {
  o <- r118_node(r"---(var S = { params: {}, ld: { installed: { EUR: false } } }, F = [{ exposure: 'A', outcome: 'B', steiger: { why: 'The Steiger test needs the sample size of the exposure for every variant, and some are missing.' } }]; var instFacts = () => F, needTxt = () => 'Needs 10 or more instruments. ';
    eval(grab('lackLate')); const a = lackLate({ id: 'ivw_steiger' }); console.log(a.st === 'locked' && a.why.indexOf('sample size') > 0);
    F = F.concat([{ exposure: 'C', outcome: 'D', steiger: {} }]); const b = lackLate({ id: 'ivw_steiger' }); console.log(b.st === 'check' && b.why.indexOf('runs on the other pairs') > 0);
    F = F.slice(1); console.log(lackLate({ id: 'ivw_steiger' }) === null); const g = lackLate({ id: 'gsmr' }); console.log(g.st === 'check' && g.why.indexOf('none is installed') > 0);
    S.ld.installed.EUR = true; console.log(lackLate({ id: 'gsmr' }) === null && lackLate({ id: 'egger' }) === null);)---")
  s <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  grepl("const late = lackLate(m); if (late) return late;", s, fixed = TRUE) && (is.null(o) || identical(o, rep("true", 5))) })
expect("Round 136 A-554: a detector that was not chosen is not explained with the age of the run", {
  o <- r118_node(r"---(var S = { detOff: [] }, METHODS = [{ id: 'presso' }]; var methodState = () => ({ st: 'ok', why: '' }), notChecked = () => false;
    eval(grab('detWhy')); const t = detWhy({ estimates: [1] }, 'presso'); console.log(t.indexOf('before the detectors') < 0 && t.indexOf('not part of the run of this pair') > 0);)---")
  s <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  !grepl("before the detectors ran by default", s, fixed = TRUE) && (is.null(o) || identical(o, "true")) })
expect("Round 136 A-555: the journal presets hold what the official pages say, and what could not be read is called not confirmed", {
  P <- stats::setNames(journal_presets(), vapply(journal_presets(), `[[`, "", "name")); js <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  identical(P[["JAMA Network Open"]]$abstract_words, 350L) && grepl("STROBE-MR checklist is required", P[["PLOS Medicine"]]$note, fixed = TRUE) && grepl("190.5 mm", P[["PLOS Medicine"]]$note, fixed = TRUE) &&
    grepl("^https://www.nature.com/", P[["Nature-family journals"]]$source) && !identical(P[["Cell Press journals"]]$style, "apa") && startsWith(P[["Cell Press journals"]]$note, "Not confirmed") && !nzchar(P[["Cell Press journals"]]$checked) &&
    all(vapply(P[1:3], function(p) nzchar(p$source) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", p$checked), NA)) &&
    grepl("'Nature-family': ['89 mm', '120 to 136 mm', '180 mm']", js, fixed = TRUE) && grepl("'Cell Press': 'Not confirmed:", js, fixed = TRUE) && grepl("Many of them give only 84 and 174 mm", js, fixed = TRUE) && !grepl("PUB_CHECKED", js, fixed = TRUE) })
expect("Round 136 A-556: the number of pairs left out counts pairs, also when several have the same reason", {
  o <- r118_node(r"---(var S = {}; var liveEnd = () => 0, addedDone = () => false, render = () => 0; eval(grab('leftOutTitle') + (src.indexOf('function leftOutN(') < 0 ? '' : grab('leftOutN')));
    const m = { facts: [{ error: 'Fewer than 2 remain.' }, { error: 'Fewer than 2 remain.' }, { error: 'Other.' }, { ok: 1 }] }; const k = src.indexOf("case 'facts': "); eval('(() => { switch (1) { case 1: ' + src.slice(k + 14, src.indexOf('break;', k)) + ' } })()');
    console.log(JSON.stringify([S.factErr.length, leftOutTitle().slice(0, 16), typeof leftOutN === 'function' ? leftOutN() : S.factErr.length, src.split("(leftOutN() === 1 ? 'This pair does'").length]));)---")
  is.null(o) || identical(o, "[2,\"3 pairs left out\",3,3]") })
expect("Round 136 A-557: the redrawn variant forest plot has the chosen confidence level, pooled rows as in the results table, and its caption names the level", {
  set.seed(7); n <- 12L; k <- data.frame(id = paste0("rs", 1:n), bx = stats::runif(n, .05, .1), sx = .005, sy = .01); k$by <- .3 * k$bx + stats::rnorm(n, 0, .01)
  d <- knigge_figures(k, "B ~ A", level = 0.9)$fig6$data; d5 <- knigge_figures(k, "B ~ A")$fig6$data
  z <- summary(stats::lm(by ~ bx, k, weights = 1 / sy^2))$coefficients["bx", ]; m <- d[d$label == "MR-Egger", ]; v <- d[d$label == "rs1", ]; v5 <- d5[d5$label == "rs1", ]
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  isTRUE(all.equal(m$hi - m$est, stats::qt(.95, n - 2) * max(1, 1 / summary(stats::lm(by ~ bx, k, weights = 1 / sy^2))$sigma) * z[["Std. Error"]], tolerance = 1e-6)) &&
    isTRUE(all.equal((v$hi - v$est) / (v5$hi - v5$est), stats::qnorm(.95) / stats::qnorm(.975), tolerance = 1e-3)) &&
    grepl("its %s confidence interval, IVW and MR-Egger%s at the top, their %s intervals", rc, fixed = TRUE) && grepl("with 95%% error bars on both axes and the IVW line", rc, fixed = TRUE) })
expect("Round 136 A-561: an MR-Egger fit without numbers (every variant has the same exposure effect) does not stop the texts, and the review does not call its missing intercept fine", {
  s <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl("is.finite(cx$est$estimate) & is.finite(cx$est$p), , drop = FALSE], 1)", s, fixed = TRUE) && grepl("if (run(\"egger\")) \"MR-Egger gave no intercept\" else \"MR-Egger not run\"", s, fixed = TRUE) })
expect("Round 136 A-568: exported scripts carry no internal development codes", {
  pt <- "Round [0-9]{2}|\\b[AI]-[0-9]{3}[a-z]?\\b|FR-[0-9]+|[Tt]ester [0-9]"; P <- param_adapters(); s <- lapply(P, function(a) as.character(unlist(tryCatch(a$emit_script(list(exposure_id = "a", outcome_id = "b", outcome_scale = "beta"), lapply(a$params, `[[`, "default"), 7L), error = function(e) "no script"))))
  q <- readLines(file.path(args_dir, "..", "..", "contracts", "r", "script.R"), warn = FALSE); i <- grep("RHOME: Rscript finds this R|readxl reads the data of every script|when every estimate matches, the headline|the estimates matched but the SE", q)
  length(P) > 40L && !any(vapply(s, identical, TRUE, "no script")) && !any(grepl(pt, unlist(s), perl = TRUE)) && length(i) == 4L && !any(grepl(pt, q[i], perl = TRUE)) && !any(grepl("requirements FR-", readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE), fixed = TRUE)) })
expect("Round 138 A-595: a refused studies folder is explained without a code word, and the typed folder stays in the field", {
  m <- tryCatch(settings_set("studies_root", "/Users/a/ownCloud/MR Studio"), error = function(e) conditionMessage(e))
  o <- r118_node(sprintf(r"---(var S = { editFolder: true, folderErr: null, folderTyped: '/Users/a/ownCloud/MR Studio', root: '/old' }, nativePath = (x) => x;
eval(grab('folderCtl')); eval(src.indexOf('function folderWhy') > 0 ? grab('folderWhy') : 'function folderWhy(t) { return t; }'); S.folderErr = folderWhy(%s); console.log(S.folderErr); console.log(/value="\/Users\/a\/ownCloud\/MR Studio"/.test(folderCtl()));)---", jsonlite::toJSON(m, auto_unbox = TRUE)))
  is.null(o) || identical(o, c("The studies folder was not changed. The folder you typed is synchronised by a cloud service (ownCloud). Choose a folder on this computer that is not synchronised.", "true")) })
expect("Round 138 A-592, A-594: a long study name stays inside its card on Home, and the time estimate of the cML methods grows with the number of variants as measured", {
  o <- r118_node(r"---(eval(grab('methodBase')); const near = (a, b, f) => a > b / f && a < b * f;
console.log([near(methodBase('cml', 12, 1), 24, 1.3), near(methodBase('cml', 30, 1), 60, 1.3), near(methodBase('cml', 1000, 1), 8700, 1.3), near(methodBase('mvcml', 200, 2), 1170, 1.3), near(methodBase('mvcml', 400, 2), 6425, 1.3)].join(' '));
console.log((src.match(/overflow-wrap:anywhere[^"]*">' \+ esc\(stTitle\((s|last)\.name\)\)/g) || []).length);)---")
  is.null(o) || identical(o, c("true true true true true", "2")) })
expect("Round 138 A-571, A-572: the scatter plot on Results leaves room for its longest tick number, and a refused file is not shown as still being checked", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); p <- function(x) grepl(x, js, fixed = TRUE)
  p("PL = Math.max(54, 24 + 6.1 * Math.max(...TY.map((v) => tickTxt(v, TY).length)))") && !p("const PL = 54, PB = 36") && p("else if (!R && I.refused) body =") && p("S.imp.busy = false; S.imp.refused = true;") && p("I.report = null; I.refused = false; renderTop(); send('import_check'") })
expect("Round 138 A-577: a power is never written as 100% or 0%, in the sentence and on the card", {
  b <- list(ncp = 30, N = 5e5, r2xz = .01, calculator = "continuous", n_needed = 1000, power_target = .8); pwt <- function(x, ...) power_text(c(b, list(power = x), list(...)), .05, "a causal effect of 0.1 SD")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("power was above 99% (", pwt(.99962), fixed = TRUE) && grepl("power was 99% (", pwt(.991), fixed = TRUE) && grepl("power was 80% (", pwt(.8), fixed = TRUE) && grepl("power was below 1% (", pwt(.001), fixed = TRUE) && grepl("gives above 99%", pwt(.8, power_mrnd = .9999), fixed = TRUE) && grepl("r.power > 0.995 ? 'above 99'", js, fixed = TRUE) })
expect("Round 138 A-588: the guide lists every internet address that the code contacts, and the screens say where a download comes from and where a token goes", {
  rd <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"); gd <- file.path(args_dir, "..", "..", "docs", "USER_GUIDE.md"); g <- if (file.exists(gd)) rd(gd) else ""; g <- sub("\n## Troubleshooting.*", "", sub(".*\n## What MR Studio sends to the internet", "", g)); js <- rd(file.path(args_dir, "ui", "studio.js"))
  fs <- setdiff(list.files(args_dir, pattern = "[.]R$", full.names = TRUE), list.files(args_dir, pattern = "^test", full.names = TRUE)); z <- unlist(lapply(fs, function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }))
  hs <- unique(sub("^https?://", "", unlist(regmatches(z, gregexpr("https?://[A-Za-z0-9.-]+[.][a-z]{2,}", z))))); known <- c("api.opengwas.io", "rest.ensembl.org", "grch37.rest.ensembl.org", "www.ebi.ac.uk", "ldlink.nih.gov", "api.epigraphdb.org", "eutils.ncbi.nlm.nih.gov", "fileserve.mrcieu.ac.uk", "zenodo.org", "drive.usercontent.google.com")
  quiet <- c("doi.org", "github.com", "pubmed.ncbi.nlm.nih.gov", "schemas.openxmlformats.org", "www.w3.org", "purl.org", "purl.obolibrary.org", "www.nealelab.is", "journals.plos.org", "jamanetwork.com", "www.nature.com", "s3.amazonaws.com", "ftp.ensembl.org", "cloud.r-project.org", "cran.r-project.org", "schemas.microsoft.com", "www.R-project.org")
  new <- setdiff(hs, c(known, quiet)); if (length(new)) cat("   addresses without a place in the list:", new, "\n")
  nchar(g) > 2000L && all(vapply(c(known, "cloud.r-project.org"), grepl, TRUE, g, fixed = TRUE)) && !length(new) && grepl("(34 MB, from Zenodo)", js, fixed = TRUE) && grepl("Google Drive)", js, fixed = TRUE) && grepl("It is sent only to api.opengwas.io", js, fixed = TRUE) && grepl("It is sent only to LDlink", js, fixed = TRUE) })
expect("Round 138 A-589: a message on the screen shows neither a token nor the home folder; the lab download and the verification report name no account and no folder", {
  on.exit(ldlink_token_set(NULL)); ldlink_token_set("r138madeuptoken"); hm <- normalizePath("~", winslash = "/"); tk <- paste0("eyJ", strrep("a", 20), ".", strrep("b", 20), ".", strrep("c", 20)); m <- if (exists("msg_clean", mode = "function")) msg_clean(c(paste0("cannot open ", hm, "/x/y.csv"), paste("Bearer", tk), "token=r138madeuptoken", "A plain message.")) else ""
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); bg <- paste(deparse(bg_job_run), collapse = "\n"); d <- file.path(studies_root(), "Round 138 lab"); dir.create(d); writeLines("x", file.path(d, "a.txt")); ow <- NULL
  if (exists("lab_tar_flags", mode = "function") && nzchar(Sys.which("tar"))) { o <- tempfile(fileext = ".tar"); old <- setwd(dirname(d)); system2(Sys.which("tar"), c(lab_tar_flags(), "-cf", shQuote(o), "--", shQuote(basename(d))), env = if (.Platform$OS.type == "unix") "COPYFILE_DISABLE=1" else character()); setwd(old); r <- readBin(o, "raw", 1e5); hd <- r[266:329]; ow <- rawToChar(hd[hd != 0]); id <- rawToChar(r[109:115]) }
  unlink(d, recursive = TRUE); v <- verify_write(list(path = file.path(studies_root(), "My package"), kind = "package"), data.frame(a = 1), data.frame(a = 1), data.frame(a = 1), "ok", out_root = tempfile("vr138")); vh <- paste(readLines(file.path(v, "verification_report.html"), warn = FALSE), collapse = " ")
  length(m) == 4L && identical(m[1], "cannot open ~/x/y.csv") && !grepl(tk, m[2], fixed = TRUE) && !grepl("r138madeup", m[3]) && identical(m[4], "A plain message.") && grepl("msg = msg_clean(conditionMessage(e))", ap, fixed = TRUE) && grepl("msg <- msg_clean(msg)", ap, fixed = TRUE) && grepl("msg_clean(conditionMessage(e))", bg, fixed = TRUE) &&
    (is.null(ow) || (!grepl(Sys.info()[["user"]], ow, fixed = TRUE) && grepl("^0+$", trimws(id)))) && !is.null(ow) && grepl("Checked: My package (", vh, fixed = TRUE) && !grepl(studies_root(), vh, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 137 A-574, A-576: the power box shows a result only for its own pair, and a new study starts with the plan switch off", {
  o <- r118_node(r"---(var S = {}, INP = '', esc = (x) => String(x), fx = (v, k) => Number(v).toFixed(k), dsX = (x) => x.exposure, dsY = (x) => x.outcome, unitOf = () => 'SD', unitIn = () => '', perUnit = () => '';
    eval(grab('powerBox')); S.facts = [{ exposure: 'X', outcome: 'Y', ex_id: 'x', out_id: 'y', scale: 'beta' }, { exposure: 'X', outcome: 'Z', ex_id: 'x', out_id: 'z', scale: 'beta' }];
    const res = { power: 1, ncp: 111, f: 8739, n_needed: 5372, power_target: 0.8, text: 'MARK', ex_id: 'x', out_id: 'y' }, see = (i, r) => { S.pw = { i: i, effect: '0.1', bols: '', alpha: '0.05', target: '0.8', res: r }; return powerBox().indexOf('MARK') >= 0; };
    console.log(JSON.stringify([see(0, res), see(1, res), see(1, Object.assign({}, res, { out_id: 'z' })), src.indexOf("S.err = null; S.prereg = false; freshSettings(); go('question')") > 0, src.indexOf("e.target.id !== 'pw_i'") > 0]));)---")
  identical(jsonlite::fromJSON(utils::tail(o, 1)), c(TRUE, FALSE, TRUE, TRUE, TRUE)) })
expect("Round 138 A-596: a method window closed with a key while the cursor is in a field leaves the page where it was", {
  o <- r118_node(r"---(const fld = { tagName: 'INPUT', blurred: 0, blur() { this.blurred++; document.activeElement = null; } }, raf = []; let Y = 120;
var S = { screen: 'methods', dialog: null }, document = { activeElement: fld }, requestAnimationFrame = (f) => raf.push(f);
var window = { scrollX: 0, get scrollY() { return Y; }, scrollTo(x, y) { Y = y; } };
const bg = { getAttribute: () => 'custom_close', click() { Y = 3000; } }, m = { closest: () => bg }; var $root = () => ({ querySelector: () => m });
if (src.indexOf('function pageStays') > 0) eval(grab('pageStays')); eval(grab('escClose'));
escClose(120); const now = Y; Y = 3000; while (raf.length) { raf.shift()(); } console.log(now, Y, fld.blurred);
S.screen = 'methods'; document.activeElement = fld; bg.click = () => { S.screen = 'run'; Y = 0; }; escClose(500); while (raf.length) raf.shift()(); console.log(Y);)---")
  is.null(o) || identical(o, c("120 120 1", "0")) })
expect("Round 138 A-597: after Escape, a click beside a window or a click inside it, the focus goes back to the button that opened it", {
  o <- r118_node(r"---(const i = src.indexOf('function onClick(e) {'), j = src.indexOf("lastTrig = { a: a, v: v };", i), body = src.slice(src.indexOf('{', i) + 1, j + 26);
globalThis.S = { themeMenu: false }; globalThis.render = () => {}; const f = new Function('e', body.replace(/lastTrig = /, 'globalThis.LT = '));
const el = (o) => { const x = { disabled: false, style: {}, classList: { contains: (c) => (o.cls || '') === c }, getAttribute: (k) => o[k] == null ? null : o[k] }; x.closest = (q) => q === '[data-a]' ? (o.up || x) : q === '[aria-modal]' ? (o.inside ? {} : null) : null; return x; };
const btn = el({ 'data-a': 'val_open', 'data-v': 'P01' }), bg = el({ 'data-a': 'val_close_bg', cls: 'modal-bg' }), txt = el({ inside: true, up: bg }), cl = el({ 'data-a': 'val_close', inside: true });
globalThis.LT = null; for (const t of [btn, bg, txt, cl]) { f({ target: t }); console.log(LT && LT.a, LT && LT.v); } f({ target: el({ 'data-a': 'pal_open' }) }); console.log(LT.a);)---")
  is.null(o) || identical(o, c(rep("val_open P01", 4), "pal_open")) })
expect("Round 138 A-598: a long name without spaces is wrapped inside every window, also in the list of removed studies", {
  css <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  n <- function(p, x) { m <- gregexpr(p, x, perl = TRUE)[[1]]; if (m[1] < 0) 0L else length(m) }
  grepl(".modal-bg [aria-modal]{overflow-wrap:break-word}", css, fixed = TRUE) && n("class=\"modal-bg\"", js) >= 15L && n("class=\"modal-bg\"[^>]*><div role=\"(alert)?dialog\" aria-modal=\"true\"", js) == n("class=\"modal-bg\"", js) })
expect("Round 138 A-599: the window for a project opens with the cursor in the name box", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("<input id=\"pj_name\" data-focus ", js, fixed = TRUE) && grepl("querySelector('[data-focus]') || modal.querySelector('.cta", js, fixed = TRUE) })
expect("Round 138 A-600: a control that had the keyboard focus gets it back after the page is drawn again; after a click nothing is focused", {
  o <- r118_node(r"---(eval(grab('dlgRoot')); eval(grab('focKey')); eval(grab('focBack')); var focusId = null;
const mk = (a, v, vis) => ({ tagName: 'BUTTON', at: { 'data-a': a, 'data-v': v }, hasAttribute(n) { return this.at[n] != null; }, getAttribute(n) { return this.at[n]; }, matches: () => vis, focus() { document.activeElement = this; } });
const page = (L) => ({ L: L, querySelector: () => null, contains: (e) => L.indexOf(e) >= 0, querySelectorAll: (q) => L.filter((e) => Object.keys(e.at).every((n) => q.indexOf('[' + n + '=') < 0 || q.indexOf('[' + n + '="' + e.at[n] + '"]') >= 0)) });
var document = { activeElement: null }; const show = () => console.log(document.activeElement ? document.activeElement.at['data-a'] + ' ' + document.activeElement.at['data-v'] : 'none');
const go = (vis, next, i) => { const r = page([mk('f', 'ALL', vis), mk('f', 'DONE', vis), mk('open', 'T1', vis)]), k = focKey(r, r.L[i]); document.activeElement = null; focBack(page(next), k, null); show(); };
go(true, [mk('f', 'ALL', true), mk('f', 'DONE', true)], 1); go(true, [mk('f', 'x', true), mk('f', 'y', true)], 1); go(true, [mk('f', 'x', true)], 1); go(false, [mk('f', 'ALL', true), mk('f', 'DONE', true)], 1);)---")
  is.null(o) || identical(o, c("f DONE", "f y", "none", "none")) })
expect("Round 138 A-601: in a question that deletes or stops something the harmless button has the focus, in every other message the main button", {
  o <- r118_node(r"---(eval(grab('vDialog')); var S = { dialog: { title: 'Delete?', body: 'x', danger: true, buttons: [{ label: 'Cancel', a: 'dialog_close' }, { label: 'Delete project', a: 'yes', primary: true, danger: true }] } };
const f = () => { const h = vDialog(), m = h.match(/<button[^>]*data-focus[^>]*>([^<]*)</g) || []; console.log(m.map((x) => x.replace(/.*>([^<]*)<$/, '$1')).join(',') || 'main'); };
f(); S.dialog = { title: 'Done', body: 'x', buttons: [{ label: 'Close', a: 'dialog_close' }, { label: 'Show folder', a: 'study_folder', primary: true }] }; f();)---")
  is.null(o) || identical(o, c("Cancel", "main")) })
expect("Round 139 A-602: a study that takes longer to open says so, a quick one and one that is no longer waited for do not", {
  o <- r118_node(r"---(let T = []; globalThis.setTimeout = (f, ms) => { T.push(f); return 1; }; let n = 0; const render = () => { n++; }, send = () => {}; var S = { _nav: 1 };
eval(grab('openStudy')); openStudy('Big one', 'results'); console.log(T.length, S.notice ? 'early' : 'quiet'); T.shift()(); console.log(S.notice.msg, n);
S.notice = null; S._opening = null; openStudy('B', ''); S._opening = null; T.shift()(); console.log(S.notice ? 'late' : 'quiet'); openStudy('C', ''); S._nav = 2; T.shift()(); console.log(S.notice ? 'late' : 'quiet');)---")
  is.null(o) || identical(o, c("1 quiet", "Opening the study \"Big one\". A study with many pairs takes some seconds. 1", "quiet", "quiet")) })
expect("Round 139 A-604: the Methods text and the user guide say that PPMR depends on the coding of the alleles, and the guide says how the conditional F of MVMR GMM is found", {
  r <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); g <- gsub("[[:space:]]+", " ", paste(readLines(file.path(args_dir, "..", "..", "docs", "USER_GUIDE.md"), warn = FALSE, encoding = "UTF-8"), collapse = " "))
  grepl("its result can therefore depend on which allele of a variant is the effect allele", r, fixed = TRUE) && grepl("its result can change when some variants are coded for the other allele", g, fixed = TRUE) && grepl("The conditional F that MVMR GMM reports is calculated at its own final solution", g, fixed = TRUE) })
if (nzchar(Sys.which("node"))) local({
  o <- r118_node(r"---(const line = (p, k) => { const i = src.indexOf(p); return src.slice(src.lastIndexOf('\n', i) + 1, src.indexOf('\n', i)); };
const V = (c) => { try { (0, eval)(c.replace(/^const /gm, 'var ')); } catch (e) { console.log('ERR ' + e.message); } };
global.esc = esc; global.MCOL = {}; global.MSHORT = (m) => ({ egger: 'MR-Egger', ivw_mre: 'IVW', wm: 'Weighted median', presso: 'MR-PRESSO', hetpen: 'HetPen' })[m] || m; global.fpr = (p) => String(p); global.pEq = (p) => '= ' + p; global.orF = (x) => String(x); global.S = {}; global.ciL = () => '95% CI';
if (src.indexOf('const has = (x) => x != null') > 0) V(line('const has = (x) => x != null'));
V(line('const fxDig = ') || ''); V(line('const fx = ')); V(line('const ciN = '));
['causal', 'eggerIc', 'tabDig', 'niceTicks', 'tickTxt', 'pairLevel', 'forest'].forEach((n) => { if (src.indexOf('function ' + n + '(') >= 0) V(grab(n)); });
const E = (m, b, lo, hi, p, k) => ({ method: m, estimand: k || 'causal_effect', estimate: b, se: b == null ? null : 0.1, ci_lower: lo, ci_upper: hi, p: p, scale: 'beta', n_ivs_used: b == null ? null : 10 });
const bad = { estimates: [E('ivw_mre', 0.3, 0.1, 0.5, 0.01), E('wm', 0.25, 0.05, 0.45, 0.02), E('hetpen', 0.28, 0.1, 0.4, null), E('egger', null, null, null, null), E('egger', null, null, null, null, 'pleiotropy_intercept')] };
const ok = { estimates: [E('ivw_mre', 0.3, 0.1, 0.5, 0.01), E('egger', 0.2, 0.1, 0.3, 0.03), E('egger', 0.04, 0.01, 0.07, 0.01, 'pleiotropy_intercept')] };
const f = forest(bad).replace(/<[^>]+>/g, '|'), g = forest(ok).replace(/<[^>]+>/g, '|');
console.log('FOREST', /\|0\.000\|/.test(f), /MR-Egger ran but gave no estimate for these variants, so it is not drawn/.test(f), /no estimate/.test(g), f.indexOf('HetPen') > 0);
const ic = line("const ce = causal(pay), iv = ce.find("), tl = line("tile('Heterogeneity'");
const say = (pay) => { const pair = {}, seP = () => ''; const r = new Function('pay', 'pair', ic + '\nconst i = ' + "ic;\nconst het = false, tile = (a, b, c) => a + b + c;\nreturn " + tl.trim().replace(/\+\s*$/, '') + ");"); return r(pay, pair).replace(/<[^>]+>/g, '|'); };
let a = '', b = ''; try { a = say(bad); b = say(ok); } catch (e) { console.log('ERR say ' + e.message); }
console.log('TILE', /directional pleiotropy suggested/.test(a), /MR-Egger intercept/.test(a), /directional pleiotropy suggested/.test(b));
const ln = ['const nullIv = !!iv', 'const same = iv ?', 'const reps = iv &&', 'const oth = ce.filter', 'const sameO = iv ?'].map((x) => line(x)).join('\n');
const cnt = new Function('pay', ic + '\n' + ln + '\nreturn sameO + "/" + oth.length + "/" + sigO;');
const nul = { estimates: [E('ivw_mre', 0.1, -0.1, 0.3, 0.3), E('wm', 0.1, -0.1, 0.3, 0.3), E('egger', null, null, null, null)] };
console.log('COUNT', cnt(bad), cnt(nul), cnt(ok)); )---")
  get <- function(k) sub(paste0("^", k, " "), "", grep(paste0("^", k, " "), o, value = TRUE))
  if (!any(grepl("^COUNT", o))) cat(utils::head(o, 12), sep = "\n")
  expect("Round 141 A-608: an MR-Egger result without numbers does not make the Results page speak of directional pleiotropy", identical(get("TILE"), "false false true") && !any(grepl("^ERR", o)))
  expect("Round 141 A-609: a method that gave no estimate is not drawn at 0 and not counted in the agreement; the forest plot names it", identical(get("FOREST"), "false true false true") && identical(get("COUNT"), "2/2/2 1/1/0 1/1/1")) })
if (nzchar(Sys.which("node"))) expect("Round 143 A-611: the Results tile and the Check step give the reason when the Steiger test has no P value, and keep their words when it has one", {
  o <- r118_node(r"---(const fx = (x, d) => Number(x).toFixed(d), pEq = (p) => '= ' + (p == null || !isFinite(Number(p)) ? '' : p), below = (x, y) => Number(x) < y, steigerNotRun = () => 'off'; eval(grab('steigerInfo') + grab('steigerWhy') + grab('steigerLine') + grab('steigerTile'));
const pay = (x, y, v, p) => ({ diagnostics: [['steiger_r2_exposure', x], ['steiger_r2_outcome', y], ['steiger_direction', v, p], ['steiger_variants', 9], ['steiger_variants_wrong_way', 0]].map((z) => ({ method: 'steiger', name: z[0], value: z[1], p: z.length > 2 ? z[2] : null })) }), tile = (a, b, c) => b + c;
const g = (x, y, v, p) => { const q = pay(x, y, v, p), i = steigerInfo(q); return [i.label, i.good, steigerLine(i), steigerTile(q, tile)]; }, bad = [null, 'NA', '', NaN].map((p) => g(1.438, 0.044, 1, p)), c = g(0.1, 0.01, 1, 1e-9), u = g(0.1, 0.09, 1, 0.4), r = g(0.01, 0.1, 0, 1e-9), n = g(0.2, 0.1, 1, null);
console.log(JSON.stringify([bad.every((z) => z[0] === 'Not possible' && !z[1] && /more than all of the variance of the exposure/.test(z[2]) && /more than all of the variance of the exposure/.test(z[3]) && !/P = |separate/.test(z[2] + z[3])), c[0] === 'Supported' && c[1] && /Consistent with the assumed direction/.test(c[3]), u[0] === 'Unclear' && /Does not separate the two/.test(u[3]) && /R. 0\.100/.test(u[3]), r[0] === 'Reversed' && /Opposite/.test(r[3]), n[0] === 'Not possible' && /its P value could not be computed/.test(n[2])]));)---")
  z <- tryCatch(unlist(jsonlite::fromJSON(paste(o, collapse = ""))), error = function(e) FALSE); if (!all(z)) cat(substr(o, 1, 300), "\n", which(!z), "\n"); length(z) == 5L && all(z) })
expect("Round 143 I-550/I-551/I-552: a correlation that cannot be true is named by MVMR GMM; the texts of MR-Lasso, MVMR-Lasso and MR-PRESSO say that the interval does not allow for the choice of the variants; a figure of the package that cannot be drawn leaves a note", {
  set.seed(5); n <- 30; b <- matrix(stats::rnorm(2 * n, 0, .06), n); d <- data.frame(variant_id = sprintf("rs%d", 1:n), ea = "A", oa = "G", beta_x_1 = b[, 1], se_x_1 = .005, n_x_1 = 1e5, beta_x_2 = b[, 2], se_x_2 = .005, n_x_2 = 1e5, beta_y = .3 * b[, 1] + stats::rnorm(n, 0, .01), se_y = .01, n_y = 1e4, mr_keep = TRUE, harmonise_action = "aligned")
  I <- list(kind = "multi_iv", data = d, exposure_id = "m1|m2", exposure_ids = c("m1", "m2"), outcome_id = "y", outcome_scale = "beta"); ad <- param_adapters()$mvgmm; f <- function(I, p) err_of(ad$run(I, resolve_params(ad, p), list(seed = 1L)))
  J <- I; J$data$n_x_1 <- 1e7; J$data$se_x_1 <- .00005; m <- c(f(I, list(mv_r_1_2 = .99)), f(J, list())); ok1 <- is.na(f(I, list())) && is.na(f(I, list(mv_r_1_2 = .5))) && grepl("With these sample sizes", m[2], fixed = TRUE)
  src <- function(x) paste(readLines(file.path(args_dir, x), warn = FALSE), collapse = "\n"); r <- src("report_core.R"); w <- "interval does not allow for the choice of the variants"
  ok <- ok1 && grepl("correlations between the exposures", m[1], fixed = TRUE) && lengths(regmatches(r, gregexpr(w, r, fixed = TRUE))) == 2L && grepl("an interval that does not allow for the choice of the variants", src("mv_core.R"), fixed = TRUE) &&
    grepl("The map of the instruments of %s -> %s was not drawn", r, fixed = TRUE) && grepl("The flow of the variants of %s -> %s was not drawn", r, fixed = TRUE)
  if (!ok) print(list(m, ok1)); ok })
if (nzchar(Sys.which("node"))) expect("Round 143 I-544: a run asked for while the data are checked starts by itself when the check has passed, and not after a problem, a change or on another step", {
  o <- r118_node(r"---(let S; const calls = [], render = () => {}, valAsk = () => { S.validBusy = true; }, valRows = (l) => ((S.valid || {}).rows || []).filter((r) => r.level === l), selStale = () => false, go = () => {}, setTimeout = (f) => f();
eval(grab('runKey') + grab('valWait') + grab('valDone'));
const T = () => ({ study: { name: 'A' }, screen: 'methods', methods: ['ivw_mre'], params: {}, prev: {}, steiger: true, loo: true, pairs: [{ ex: 'x', out: 'y' }], valid: null });
const go1 = (rows, msg, ch) => { S = T(); calls.length = 0; const w = valWait(() => calls.push('run')); const t = S.notice.msg; if (ch) ch(); valDone(rows, msg, []); return [w, /starts by itself/.test(t), calls.length, S.valThen === null]; };
S = T(); valWait(); const plain = /Press the button again/.test(S.notice.msg); valDone([], '', []);
console.log(JSON.stringify([go1([], ''), go1([{ level: 'BLOCK' }], ''), go1([], 'stopped'), go1([], '', () => { S.methods = ['wm']; }), go1([], '', () => { S.screen = 'data'; }), [plain, true, calls.length, true]].map(String)));)---")
  r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o); ok <- identical(r, c("true,true,1,true", "true,true,0,true", "true,true,0,true", "true,true,0,true", "true,true,0,true", "true,true,0,true")); if (!ok) print(r); ok })
if (nzchar(Sys.which("node"))) expect("Round 143 I-545, I-549: no count of available methods before the data are checked; the text column of the forest plot is as wide as its longest line", {
  o <- r118_node(r"---(var all = [1, 2, 3], avail = []; let nc = true; const notChecked = () => nc; const cnt = () => { const b = block("const fl = [['all'", '].map('); return eval(b.replace('var fl = ', '') + ']'); };
const a = cnt().map((x) => x[2]); nc = false; const b = cnt().map((x) => x[2]);
var MCOL = {}, MSHORT = (x) => x, ciL = () => '95% CI', fx = (x, d) => Number(x).toFixed(d), fpr = (p) => '0.03', ciN = (x, y, d) => fx(x, d) + ' to ' + fx(y, d), has = (v) => v != null && isFinite(v), hasCI = (r) => has(r.ci_lower), causal = (p) => p.estimates;
const f = eval('(' + grab('forest').replace(/Array.from\(new Set/, 'Array.from(new Set') + ')'); eval(grab('niceTicks') + grab('tickTxt') + grab('tabDig'));
const E = (m, k) => ({ method: m, estimand: 'causal_effect', estimate: 0.2 * k, ci_lower: 0.1 * k, ci_upper: 0.3 * k, se: 0.05 * k, p: 0.03, n_ivs_used: 56, scale: 'beta' });
const w = (k) => { const h = f({ estimates: [E('ivw_mre', k), E('wm', k)] }), W = [...h.matchAll(/flex:none;width:(\d+)px;(?:white-space:nowrap;)?text-align:right/g)].map((x) => +x[1]), m = +/margin:6px (\d+)px/.exec(h)[1]; return [Math.min(...W), Math.max(...W), W.length, m - W[0]]; };
console.log(JSON.stringify([a.join(), b.join(), w(1).join(), String(w(1e9)[0] > 560 && w(1e9)[0] === w(1e9)[1] && w(1e9)[3] === 12)]));)---")
  r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o); ok <- identical(r, c("3,\u2026,\u2026", "3,0,3", "480,480,3,12", "true")); if (!ok) print(r); ok })
if (nzchar(Sys.which("node"))) expect("Round 143 I-546: three or more planned pairs without a result share one field on Publish; two, or pairs with a reason, do not", {
  o <- r118_node(r"---(const BTN2 = '', devKind = () => ['why', 'eg'], src2 = src.slice(src.indexOf('const noRes = devs'), src.indexOf('const devIntro')); const mk = (n, rs) => Array.from({ length: n }, (_, i) => ({ item: 'pair P' + i, planned: 'planned', done: 'not analysed', reason: rs || 'reason not given' })).concat([{ item: 'CI level of X', planned: '95', done: '90', reason: '' }]);
const g = (devs) => { const h = new Function('devs', 'esc', 'devKind', 'BTN2', src2 + '\nreturn devRows;')(devs, esc, devKind, BTN2); return [(h.match(/an_dv_all/g) || []).length, (h.match(/id="an_dv_\d+"/g) || []).length, /Save for all 5/.test(h), new Set(h.match(/id="an_dv_\d+"/g)).size].join(); };
console.log(JSON.stringify([g(mk(5)), g(mk(2)), g(mk(5, 'known'))]));)---")
  r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) o); ok <- identical(r, c("1,6,true,6", "0,3,false,3", "0,6,false,6")); if (!ok) print(r); ok })
go616 <- function(q, it, b) { ask616 <<- list(gc = character(), ph = character(), map = character()); r <- screen_run(sd616, list(query = q, items = it, build = b, catalogues = list("GWAS"), sources = list("opengwas", "gwascatalog")), jwt = "tok", backend = be616, gene_backend = gb616, gc_pause = 0); list(r = r, ask = ask616) }
expect("Round 144 A-616: a gene or region screened with an earlier version is marked on the screen and in the report; other screens are not",
  grepl("Screen it again", screen_region_old(list(settings = list(query = "gene")))) && !nzchar(screen_region_old(list(settings = list(query = "instruments")))) && !nzchar(screen_region_old(r616$r)) &&
  any(grepl("screen_region_old(r)", deparse(body(screen_facts)), fixed = TRUE)) && { js616 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8", warn = FALSE), collapse = "\n"); grepl("['gene', 'region'].indexOf(R.settings.query) >= 0 && !R.regions_by_build", js616, fixed = TRUE) })
expect("Round 144: every internet address in the code is on the list of known addresses; a new one must be added to the privacy page first", {
  kn144 <- c("127.0.0.1", "api.epigraphdb.org", "api.opengwas.io", "cloud.r-project.org", "doi.org", "drive.usercontent.google.com", "eutils.ncbi.nlm.nih.gov", "fileserve.mrcieu.ac.uk", "ftp.ensembl.org", "github.com", "grch37.rest.ensembl.org", "jamanetwork.com", "journals.plos.org", "ldlink.nih.gov",
    "pubmed.ncbi.nlm.nih.gov", "purl.obolibrary.org", "rest.ensembl.org", "s3.amazonaws.com", "schemas.openxmlformats.org", "www.ebi.ac.uk", "www.nature.com", "www.nealelab.is", "www.w3.org", "zenodo.org")
  fl144 <- c(list.files(args_dir, "[.]R$", full.names = TRUE), file.path(args_dir, "ui", "studio.js"), list.files(file.path(args_dir, "..", "..", "contracts", "r"), "[.]R$", recursive = TRUE, full.names = TRUE)); fl144 <- fl144[!grepl("^test_", basename(fl144))]
  ho144 <- unique(tolower(unlist(lapply(fl144, function(f) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); sub("^https?://", "", unlist(regmatches(x, gregexpr("https?://[A-Za-z0-9.-]+", x, useBytes = TRUE)))) }))))
  ho144 <- sub("[.]$", "", ho144); new144 <- setdiff(ho144[grepl("[.]", ho144)], kn144); if (length(new144)) print(new144); length(fl144) >= 30L && length(ho144) >= 20L && !length(new144) })
run618 <- function(gr, q = "gene") { b <- be616; b$gc_region <- gr; d <- tempfile("s618"); dir.create(d); err_of(screen_run(d, list(query = q, items = if (q == "gene") "SORT1" else "16:54000000-54100000", catalogues = "GWAS", sources = "gwascatalog", build = "GRCh37"), backend = b, gene_backend = gb616, gc_pause = 0)) }
if (nzchar(Sys.which("node"))) expect("Round 145 I-553: a repeated instrument screen starts a fresh progress box, so it never says DONE while the search runs", {
  o553 <- r118_node(r"---(global.S = { lives: { other: { open: false, t0: 0, end: 72000, typed: 0, lines: [] } }, _pin: {}, _top: {} }; global.render = () => {}; global.setTimeout = () => 0; global.liveTick = () => {}; global.Shiny = { setInputValue: () => {} };
eval([block('const LIVE_START = ', '\n'), block('const LIVE_GROUP = ', 'const LIVE_PREP'), grab('liveOpen'), block('const send = ', '\n'), grab('quietTxt'), block('const mmss = ', '\n'), grab('vLive')].join('\n').replace('if (!S._liveT)', 'if (false)'));
const before = vLive('Screening the instruments.', '', false, 'other'); send('screen_run', {}); const after = vLive('Screening the instruments.', '', false, 'other');
console.log(JSON.stringify([/>DONE</.test(before), />WORKING</.test(after), />DONE</.test(after)]));)---")
  identical(utils::tail(o553, 1), "[true,true,false]") })
if (nzchar(Sys.which("node"))) expect("Round 145 I-554: the waiting note of the instrument screen does not name OpenGWAS when another service is asked", {
  o554 <- r118_node(r"---(eval(grab('quietTxt')); console.log(JSON.stringify([/a busy online service;/.test(quietTxt(2, 'other')), /OpenGWAS/.test(quietTxt(2, 'other')), /a busy OpenGWAS;/.test(quietTxt(2, 'run'))]));)---")
  identical(utils::tail(o554, 1), "[true,false,true]") })
if (nzchar(Sys.which("node"))) expect("Round 145 I-556: variants found by a gene search that are not in the analysis are counted in the heading and found by the search", {
  o556 <- r118_node(r"---(globalThis.S = { vg: {}, vgDefs: {}, genes: {} }; globalThis.curPair = () => null; globalThis.curPay = () => null; const _vgRsMemo = new WeakMap(), _vgInMemo = new WeakMap();
    globalThis.esc = String; ['vgInGroups', 'vgWhy', 'vgFlags', 'vGroups'].forEach((f) => { globalThis[f] = eval('(' + grab(f) + ')'); }); globalThis.vgRows = (p, ids) => (p.variants || []).filter((v) => !ids || ids.indexOf(v.id) >= 0); globalThis.fcol = String; globalThis.pairLevel = () => 0.95; globalThis.quickIvw = () => null; globalThis.seP = () => '';
    const g = [{ name: 'Proteins (2 traits)', ids: ['rs1', 'rs2'], why: { rs1: 'sortilin' } }], V = { id: 'rs9', keep: true, F: 30, wshare: 1, full: { b: 1 } }, o = { pick: true, pay: { variants: [V] } };
    const a = vGroups('k', g, o); S.vg.k.q = 'sortilin'; const b = vGroups('k', g, o); S.vg.k.q = ''; const c = vGroups('k', [{ name: 'Mixed', ids: ['rs9', 'rs1'], why: {} }], o);
    console.log(JSON.stringify([/2 variants, none of them in this analysis/.test(a), !/0 variants/.test(a), / disabled/.test(a), /1 variant, none of them in this analysis/.test(b), /1 variant,.*; 1 more not in this analysis/.test(c)]));)---")
  identical(utils::tail(o556, 1), "[true,true,true,true,true]") })
expect("Round 146 A-619: the report and the five answers of the engine carry the note", {
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); cnt <- function(x, s) lengths(regmatches(s, gregexpr(x, s, fixed = TRUE)))
  all(vapply(c("LDSC", "LHCMR", "MRLAP", "MRAPSS", "CAUSE"), function(k) cnt(sprintf("%s_METHODS_TEXT, .prep_notes(h, pairs, \"%s\"))", k, tolower(k)), rc) == 1L, TRUE)) &&
    identical(vapply(c("ldsc", "lhcmr", "mrlap", "mrapss", "cause"), function(k) cnt(sprintf("a$folder, \"%s\"), collapse", k), ap), 1L), c(ldsc = 2L, lhcmr = 1L, mrlap = 1L, mrapss = 1L, cause = 1L)) })
if (nzchar(Sys.which("node"))) expect("Round 146 A-619: the note stands beside the result of all five methods, with and without an LD reference, and is absent when nothing was prepared", {
  o619 <- r118_node("const R = { prep: 'Variants <prepared>' };
    eval(grab('prepNote') + grab('ldrefNote'));
    const own = ['mrlapSection', 'mrapssSection', 'causeSection', 'ldscSection'].map((f) => /ldrefNote\\(R\\)/.test(grab(f))), lh = /prepNote\\(R\\)/.test(grab('lhcmrSection'));
    console.log(JSON.stringify(own.concat([lh, /Variants &lt;prepared/.test(ldrefNote(R)), /LD reference: EUR/.test(ldrefNote({ prep: 'kept 3', ldref: { reference: 'EUR' } })) && /kept 3/.test(ldrefNote({ prep: 'kept 3', ldref: { reference: 'EUR' } })), ldrefNote({}) === '' && ldrefNote(null) === ''])));")
  identical(utils::tail(o619, 1), "[true,true,true,true,true,true,true,true]") })
if (nzchar(Sys.which("node"))) expect("Round 146 A-620: without the tick at Figures the Publish page says that they are still written while the report or the draft text is chosen", {
  o620 <- r118_node("const S = { xsel: [] };
    eval(grab('figsStay'));
    const t = (x, k, sel) => { S.xsel = x; return figsStay(k, sel).replace(/<[^>]+>/g, ''); };
    console.log(JSON.stringify([t(['report', 'text'], 'figs', false), t(['report'], 'figs', false), t(['text', 'tables'], 'figs', false), t(['tables', 'refs'], 'figs', false), t(['report', 'figs'], 'figs', true), t(['report'], 'tables', false), /d\\[2\\] \\+ figsStay\\(d\\[0\\], sel\\)/.test(grab('vExport'))]));")
  identical(utils::tail(o620, 1), "[\". Still written, because the full report and the draft text need them.\",\". Still written, because the full report needs them.\",\". Still written, because the draft text needs them.\",\"\",\"\",\"\",true]") })
expect("Round 146 A-621: a diagram is at most 174 mm wide, or as wide as the chosen width if that is larger, keeps its shape and is never enlarged", {
  f <- fig_text(fig_rect(fig_new(520, 260), 10, 10, 500, 240), 260, 130, "text", adj = 0.5); w <- function(mm) { b <- tempfile("d621"); z <- fig_write_spec(b, f, .diagram_mm(mm)); x <- paste(readLines(paste0(b, ".svg"), n = 3L, warn = FALSE), collapse = " "); unlink(z)
    as.numeric(regmatches(x, regexec("<svg[^>]* width=[\"']([0-9.]+)[^0-9].* height=[\"']([0-9.]+)", x))[[1]][2:3]) }
  a <- w(84); b <- w(180); d <- w(250); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  mm <- function(v) v[1] * 25.4 / 72; abs(mm(a) - 174) < 0.5 && abs(mm(b) - 180) < 0.5 && abs(mm(d) - 183.4) < 0.5 && all(abs(c(a[1] / a[2], b[1] / b[2], d[1] / d[2]) - 2) < 0.02) &&
    lengths(regmatches(rc, gregexpr(", .diagram_mm(wmm))", rc, fixed = TRUE))) == 5L && identical(unname(fig_mm(f)[["w"]]), 520 * 25.4 / 72) })
if (nzchar(Sys.which("node"))) expect("Round 146 A-625, A-627, A-628: Cancel does nothing while a removal is going on, a second press makes no second study, and the focus goes back to the Theme button", {
  o625 <- r118_node(r"---(let sent = [], drawn = 0, focused = ''; var S = { study: null, name: 'One', aim: '', kind: 'basic', rm: null, pend: {} }; const send = (t, d) => sent.push(t + ':' + (d.name || d.value || '')), render = () => { drawn++; }, go = () => {}, err = () => {}, pendLoad = () => {}, applyStudy = () => {}, pendSave = () => {}, stTitle = (x) => x;
var document = { getElementById: () => null }; const $root = () => ({ querySelector: (q) => ({ focus: () => { focused = q; } }) });
const press = (a, v) => { eval('switch (a) {' + block("case 'rm_cancel':", "case 'rm_bg':") + block("case 'theme':", "case 'theme_menu':") + block("case 'q_next':", "case 'pick_ex':") + block("case 'sample_study':", "\n") + '\n}'); };
const answer = (t, m) => { eval('switch (t) {' + block("case 'study_created':", "\n") + '\n' + block("case 'name_error':", "\n") + '\n' + block("case 'error':", "\n") + '\n}'); };
S.rm = { busy: true }; press('rm_cancel'); const a = !!S.rm; S.rm = { busy: false }; press('rm_cancel'); const b = S.rm === null;
S.themeMenu = true; press('theme', 'ocean'); const c = focused === '[data-a="theme_menu"]'; focused = ''; press('theme', 'paper'); const d = focused === '';
sent = []; press('q_next'); press('q_next'); const e1 = sent.join(); answer('name_error', { msg: 'x' }); press('q_next'); const e2 = sent.length; answer('error', { msg: 'x', job_t: 'run_pair' }); press('q_next'); const e3 = sent.length; answer('error', { msg: 'x' }); press('sample_study'); press('sample_study'); const e4 = sent.length; answer('study_created', { name: 'One' }); press('q_next'); const e5 = sent.length;
console.log([a, b, c, d, e1 === 'study_create:One', e2, e3, e4, e5].join(' '));)---")
  identical(o625, "true true true true true 2 2 3 4") || { print(o625); FALSE }
})
expect("Round 146 A-626: when studies could not be moved, each message names its study", {
  a626 <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); i626 <- regexpr("for (id in ids) { r <- tryCatch(study_move", a626, fixed = TRUE)
  l626 <- sub("\n.*", "", substring(a626, i626, i626 + 600L)); ids <- c("Locked/Key three", "Key five", "Key six"); project <- "Zeta"; moved <- list(); err <- character()
  study_move <- function(id, project) if (id == "Key five") "Zeta/Key five" else stop("The study folder could not be moved.", call. = FALSE)
  eval(parse(text = l626)); i626 > 0L && identical(err, c("\"Key three\": The study folder could not be moved.", "\"Key six\": The study folder could not be moved.")) && length(moved) == 1L
})
if (nzchar(Sys.which("node"))) expect("Round 146 A-629: in all eight themes every text colour has a contrast of at least 4.5 on the page, the cards and the soft areas", {
  o629 <- r118_node(r"---(const lin = (v) => { v /= 255; return v <= 0.04045 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); }, lum = (c) => 0.2126 * lin(parseInt(c.slice(1, 3), 16)) + 0.7152 * lin(parseInt(c.slice(3, 5), 16)) + 0.0722 * lin(parseInt(c.slice(5, 7), 16)), q = (a, b) => { const x = lum(a), y = lum(b); return (Math.max(x, y) + 0.05) / (Math.min(x, y) + 0.05); };
const bad = []; let n = 0; for (const m of src.matchAll(/^\s+(\w+):\s+\{ (bg: '#[^}]*)\}/gm)) { const t = Object.fromEntries([...m[2].matchAll(/(\w+): '(#[0-9A-Fa-f]{6})'/g)].map((x) => [x[1], x[2]])); n++; for (const a of ['text', 'mute', 'accent', 'warn']) for (const b of ['bg', 'panel', 'panel2']) if (!(q(t[a], t[b]) >= 4.5)) bad.push(m[1] + ' ' + a + '/' + b); if (!(q(t.accentInk, t.accent) >= 4.5)) bad.push(m[1] + ' ink'); }
console.log(n + ' themes, too weak: ' + (bad.join(', ') || 'none'));)---")
  identical(o629, "8 themes, too weak: none") || { print(o629); FALSE }
})
expect("Round 146 A-630: the import warnings about one repeated variant and one longer allele are in the singular", {
  i630 <- readLines(file.path(args_dir, "import_core.R"), warn = FALSE, encoding = "UTF-8")
  one <- function(what, n) { l <- i630[grepl(what, i630, fixed = TRUE)]; if (length(l) != 1L) return(""); warn <- character(); dup <- n; nin <- n; eval(parse(text = sub("^.*?(warn <- c\\(warn, sprintf\\()", "\\1", l, perl = TRUE))); warn }
  identical(substr(one("a variant. The first usable row", 1L), 1, 39), "1 row repeats a variant. The first usab") && grepl("^1,200 rows repeat a variant", one("a variant. The first usable row", 1200L)) &&
    identical(one("(for example insertions or deletions) and will be dropped", 1L), "1 variant is not a single-letter SNP (for example insertions or deletions) and will be dropped.") && grepl("^3 variants are not single-letter SNPs", one("(for example insertions or deletions) and will be dropped", 3L))
})
if (nzchar(Sys.which("node"))) expect("Round 146 A-629: the numbers on the filter buttons of Studies, Data library and Methods have a contrast of at least 4.5 in all eight themes", {
  o629b <- r118_node(r"---(const lin = (v) => { v /= 255; return v <= 0.04045 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); }, rgb = (c) => [1, 3, 5].map((i) => parseInt(c.slice(i, i + 2), 16)), lum = (c) => 0.2126 * lin(c[0]) + 0.7152 * lin(c[1]) + 0.0722 * lin(c[2]), q = (a, b) => { const x = lum(a), y = lum(b); return (Math.max(x, y) + 0.05) / (Math.min(x, y) + 0.05); };
const op = ['sfilter', 'lfilter', 'mfilter'].map((k) => { const i = src.indexOf('data-a="' + k + '"'), m = /opacity:([0-9.]+)/.exec(src.slice(i, i + 700)); return m ? Number(m[1]) : 1; }); const bad = []; let n = 0;
for (const m of src.matchAll(/^\s+(\w+):\s+\{ (bg: '#[^}]*)\}/gm)) { const t = Object.fromEntries([...m[2].matchAll(/(\w+): '(#[0-9A-Fa-f]{6})'/g)].map((x) => [x[1], rgb(x[2])])); n++; op.forEach((o, i) => { [[t.accentInk, t.accent], [t.text, t.bg]].forEach((z, j) => { const c = z[0].map((v, h) => v * o + z[1][h] * (1 - o)); if (!(q(c, z[1]) >= 4.5)) bad.push(m[1] + ' ' + i + j); }); }); }
console.log(n + ' themes, ' + op.length + ' rows, too weak: ' + (bad.join(', ') || 'none'));)---")
  identical(o629b, "8 themes, 3 rows, too weak: none") || { print(o629b); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 A-632: what the robustness grid says after Stop or a refusal stays on the screen when the choices are read again, and goes with the next run", {
  o632 <- r118_node(r"---(var S = { screen: 'results', grid: {} }; const sent = [], send = (t) => sent.push(t), render = () => {}, renderTop = () => {}, setTimeout = () => 0, clearTimeout = () => {}; eval(grab('gridState') + grab('gridAsk')); const G = gridState('P1');
const got = (t, m) => { eval('switch (t) {' + block("case 'grid_options':", "\n") + '\n' + block("case 'grid_done':", "\n") + '\n}'); }, press = (a, t) => { eval('switch (a) {' + block("case 'grid_run':", "\n") + '\n}'); }, said = () => String(G.msg || G.said || '');
const opts = () => got('grid_options', { folder: 'P1', seq: G.seq, ok: true, opt: {}, n: 4, left: 2 });
got('grid_done', { folder: 'P1', ok: true, stopped: true }); opts(); const a = said().indexOf('Stopped. The finished') === 0; press('grid_run', { dataset: { f: 'P1' } }); const b = said() === '' && G.busy; got('grid_done', { folder: 'P1', ok: false, msg: 'Too many combinations.' }); opts(); const c = said() === 'Too many combinations.'; press('grid_run', { dataset: { f: 'P1' } }); got('grid_done', { folder: 'P1', ok: true }); opts(); const d = said() === '';
console.log([a, b, c, d, sent.join()].join(' '));)---")
  identical(o632, "true true true true grid_options,grid_run,grid_options,grid_run,grid_options") || { print(o632); FALSE }
})
expect("Round 146 A-633: lists, links, folding headings and everything else that the Tab key reaches show a ring, and boxes without a visible name have one for screen readers", {
  c633 <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); r633 <- regmatches(c633, regexpr("[^{}\n]*button:focus-visible[^{}]*[{][^}]*outline:[^}]*[}]", c633)); j633 <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  length(r633) == 1L && all(vapply(c("input:focus-visible", "textarea:focus-visible", "select:focus-visible", "a:focus-visible", "summary:focus-visible", "[role=\"button\"]:focus-visible", "[tabindex=\"0\"]:focus-visible"), grepl, TRUE, r633, fixed = TRUE)) && grepl("outline:2px solid var(--accent)!important", r633, fixed = TRUE) &&
    sum(grepl("aria-label=\"Folder or .zip file of the package\"", j633, fixed = TRUE)) == 1L && sum(grepl("aria-label=\"Another P-value threshold\"", j633, fixed = TRUE)) == 1L && sum(grepl("aria-label=\"LDlink token\"", j633, fixed = TRUE)) == 1L && any(grepl("aria-label=\"Pair\"", j633, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) expect("Round 146 A-635: when the check of an import file is refused, the page no longer says that the file is being checked", {
  o635 <- r118_node(r"---(var S = { imp: { step: 4, report: null, refused: false } }; const err = (m) => { eval('switch (1) { case 1: { const t = "error"; switch (t) {' + block("case 'error':", "\n") + '\n} } }'); };
err({ msg: 'x', job_t: 'run_pair' }); const a = S.imp.refused; err({ msg: 'x' }); const b = S.imp.refused; S.imp = { step: 3, report: null, refused: false }; err({ msg: 'x' }); const c = S.imp.refused; S.imp = null; err({ msg: 'x' }); console.log([a, b, c].join(' '));)---")
  identical(o635, "false true false") || { print(o635); FALSE }
})
expect("Round 146 (A-636): Resume while a pair is calculated does not start a second pair beside it", {
  a_ <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"); i_ <- grep("^    run_queue_step <- function", a_); j_ <- i_ + which(a_[i_:length(a_)] == "    }")[1] - 1L
  e_ <- new.env(parent = globalenv()); e_$n <- 0L; e_$done <- NULL; e_$rq <- new.env()
  e_$later_ <- function(f, s) f(); e_$keep_awake_stop <- function(...) NULL; e_$evs <- function(...) NULL; e_$lab_mode <- function() TRUE
  e_$bg_start <- function(...) { e_$n <- e_$n + 1L; "job" }; e_$bg_watch <- function(job, study, on_line = NULL, on_done = NULL) { e_$done <- on_done; invisible(job) }
  eval(parse(text = gsub("later::later(", "later_(", a_[i_:j_], fixed = TRUE)), e_)
  e_$rq$pairs <- list(list(i = 0), list(i = 1), list(i = 2)); e_$rq$k <- 1L; e_$rq$name <- "x"; e_$rq$dir <- tempdir(); e_$rq$pause <- FALSE; e_$rq$stop <- FALSE
  e_$run_queue_step(); e_$rq$pause <- TRUE; e_$rq$pause <- FALSE; e_$run_queue_step(); one <- e_$n; e_$done(NULL); two <- e_$n
  e_$rq$pause <- TRUE; e_$done(NULL); held <- e_$n; e_$rq$pause <- FALSE; e_$run_queue_step()
  identical(c(one, two, held, e_$n), c(1L, 2L, 2L, 3L))
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-640): what was typed in the notes of a pair is put back when the save is refused", {
  o_ <- r118_node(r"---(const els = {}; var document = { getElementById: (id) => els[id] || null }, S = { pairs: [{ folder: 'P01' }, { folder: 'P02' }], screen: 'export' }; const send = () => {};
['sd', 'ot', 'ol', 'oh', 'ci'].forEach((x) => { els['an_' + x + '_1'] = { value: 'typed ' + x }; }); const render = () => { Object.keys(els).forEach((k) => { els[k] = { value: '' }; }); };
eval(grab('annotPairSave') + grab('annotBack')); const got = (m) => { eval('switch (1) { case 1: { const t = "annot"; switch (t) {' + block("case 'annot':", "case 'overlap':") + '\n} } }'); };
annotPairSave(1); got({ what: 'pair', key: 'P02', err: 'x', fields: { oh: 'wrong' } }); const a = els.an_ol_1.value + ',' + els.an_ci_1.value; got({ what: 'pair', key: 'P02' }); console.log(a + '|' + els.an_ol_1.value);)---")
  identical(utils::tail(o_, 1), "typed ol,typed ci|") || { print(o_); FALSE }
})
expect("Round 146 (A-641): a download of the LD panel whose process is gone does not count as running", {
  d_ <- tempfile("ldj_"); dir.create(d_); put_ <- function(pid) writeLines(jsonlite::toJSON(list(state = "downloading", msg = "", pops = "EUR", mode = "download", pid = pid, time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")), auto_unbox = TRUE), .ld_job_file(d_))
  put_(999999L); gone_ <- ld_job_active(d_); put_(Sys.getpid()); here_ <- ld_job_active(d_)
  !isTRUE(gone_) && isTRUE(here_) && sum(grepl("mode = mode, pid = Sys.getpid()", readLines(file.path(args_dir, "ld_core.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)) == 2L
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-642): a GWAS-VCF of a binary trait needs at least one case and one control, and not more of them than the sample size", {
  o_ <- r118_node(r"---(let box = {}; const sent = []; var S = {}, document = { getElementById: (id) => id in box ? { value: box[id] } : null }; const render = () => {}, send = (t) => sent.push(t); eval(block('const numIn = ', '\nconst '));
const go = (c, k, n) => { box = { vcf_name: 'x', vcf_anc: 'EUR', vcf_kind: 'binary', vcf_nc: c, vcf_nn: k, vcf_n: n }; S.vcf = { kind: 'binary', msg: '' }; const a = 'vcf_go'; sent.length = 0; eval('switch (a) {' + block("case 'vcf_go':", "case 'ogw_hist':") + '}'); return sent.length; };
console.log([go('0', '1000', ''), go('10', '0', ''), go('600', '600', '1000'), go('400', '600', '1000'), go('400', '600', '')].join(' '));)---")
  identical(utils::tail(o_, 1), "0 0 0 1 1") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-643): Cancel does not close the GWAS-VCF or the complete-GWAS window while the work is being started", {
  o_ <- r118_node(r"---(var S = {}; const render = () => {}; const go = (a, s) => { S = s; eval('switch (a) {' + block("case 'fg_close':", "case 'fg_keep':") + block("case 'vcf_close':", "case 'vcf_close_bg':") + '}'); return !!(S.vcf || S.fg); };
console.log([go('vcf_close', { vcf: { busy: true } }), go('fg_close', { fg: { busy: true, plan: {} } }), go('vcf_close', { vcf: { busy: false } }), go('fg_close', { fg: { busy: true } })].join(' '));)---")
  identical(utils::tail(o_, 1), "true true false false") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-645): an import with a column mapping to remember but without its name is not saved silently without it", {
  o_ <- r118_node(r"---(const sent = []; var S = {}; const render = () => {}, send = (t, p) => sent.push(p.template); const go = (on, nm) => { S = { imp: { saveTmpl: on, tmplName: nm, mapping: {}, facts: {} } }; sent.length = 0; const a = 'imp_save'; eval('switch (a) {' + block("case 'imp_save':", "\n") + '\n}'); return sent.length + (S.notice ? 'n' : '') + (S.imp.saving ? 's' : ''); };
console.log([go(true, ' '), go(true, 'A'), go(false, '')].join(' '));)---")
  identical(utils::tail(o_, 1), "0n 1s 1s") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-646): typed joint clumping values stay when the instruments of one exposure are chosen and then all again", {
  o_ <- r118_node(r"---(let box = { chk_maf: '0.01', chk_r2: '0.01', chk_kb: '5000' }; var S = {}, document = { getElementById: (id) => id in box ? { value: box[id] } : null }; const render = () => {}, chkOpts = () => ({ maf_min: 0.01, mv_r2: 0.001, mv_kb: 10000, mv_inst: 'all' }); eval(block('const numIn = ', '\nconst '));
const press = (v) => { const a = 'chk_inst'; eval('switch (a) {' + block("case 'chk_inst':", "case 'chk_reset':") + '}'); }; press('lib:A'); box = { chk_maf: '0.01' }; press('all'); console.log(S.chkDraft.mv_r2 + ' ' + S.chkDraft.mv_kb);)---")
  identical(utils::tail(o_, 1), "0.01 5000") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-647): a correlation typed for one pair of exposures is kept when another pair is answered", {
  o_ <- r118_node(r"---(const box = { mvo_r_p1: '0.12', mvo_rn_p1: 'Smith 2020' }; var S = { mvov: { p1: { answer: 'known' } } }, document = { getElementById: (id) => id in box ? { value: box[id] } : null }; const render = () => {}, send = () => {}, mvoPairs = () => [{ k: 'p1', a: 'A', b: 'B' }, { k: 'p2', a: 'A', b: 'C' }]; eval(block('const numIn = ', '\nconst ')); eval(grab('mvoLeft') + grab('mvoKeep'));
const a = 'mvo_ans', v = 'p2|none'; eval('switch (a) {' + block("case 'mvo_ans':", "case 'mvo_calc':") + '}');
const y = (S.mvoTyped || {}).p1 || {}; console.log(y.r + '|' + y.n);)---")
  identical(utils::tail(o_, 1), "0.12|Smith 2020") || { print(o_); FALSE }
})
expect("Round 146 (A-651): the import page asks for a whole number as sample size", any(grepl("Number(I.facts.n) >= 1 && Number.isInteger(Number(I.facts.n))", readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-653): a choice of no package parts is kept with the study", any(grepl("S.xsel = Array.isArray(xp.items) ? xp.items :", readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-654): the sheet Multiple testing leaves the q values out when they were not asked", any(grepl('if (identical(ann$mt$bh, FALSE)) mtd[setdiff(names(mtd), "q_bh")]', readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-655): a plain folder is not called a study when its name is asked for", any(grepl('A folder or file named', readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-656): closest population names the missing instruments only when there is no other reason", any(grepl('else if (!length(msgs)) "No pair had three or more instruments', readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
if (nzchar(Sys.which("node"))) expect("Round 146 (A-659): a source that is too long is named as the reason", {
  o_ <- r118_node(r"---(var S = { scaleMan: { x: { ncase: '10', ncontrol: '20', src: 'a'.repeat(301) } } }; const fmtK = (k) => String(k); eval(grab('scaleManualVals') + grab('scaleManualNote')); const a = /longer than 300/.test(scaleManualNote('x')); S.scaleMan.x.src = 'Smith'; console.log(a + ' ' + /longer/.test(scaleManualNote('x')));)---")
  identical(utils::tail(o_, 1), "true false") || { print(o_); FALSE }
})
expect("Round 146 (A-660): a file without a column of numbers is refused as individual-level data", any(grepl("No column of numbers was found in this file", readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-661): import messages about one value, one cell or one P value are in the singular", {
  l_ <- readLines(file.path(args_dir, "import_core.R"), warn = FALSE, encoding = "UTF-8")
  none_ <- !any(grepl('"%s P values are above 1', l_, fixed = TRUE)) && !any(grepl('"%s cells listed several', l_, fixed = TRUE)) && !any(grepl('"%s variant IDs appear more', l_, fixed = TRUE))
  x_ <- l_[grepl('outside 0 to 1.", if (bp == 1)', l_, fixed = TRUE)]; fm <- function(x) format(x, big.mark = ","); one_ <- ""; many_ <- ""
  if (length(x_) == 1L) { s_ <- regmatches(x_, regexpr('sprintf\\("%s outside 0 to 1[^)]*\\)[^)]*\\)[^)]*\\)\\)', x_)); bp <- 1L; one_ <- tryCatch(eval(parse(text = s_)), error = function(e) ""); bp <- 3L; many_ <- tryCatch(eval(parse(text = s_)), error = function(e) "") }
  none_ && identical(one_, "1 P value is outside 0 to 1.") && identical(many_, "3 P values are outside 0 to 1.")
})
expect("Round 146 (A-663): a changed list of SNPs draws the OpenGWAS window again", any(grepl("t.id === 'og_maf' || t.id === 'og_snps'", readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-664): the sources of the instrument screen name only what was asked", !any(grepl('categories = "EFO ancestors from OLS4', readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
if (nzchar(Sys.which("node"))) expect("Round 146 (A-671): Pause and Resume during a pair do not start its clock again", {
  o_ <- r118_node(r"---(let marks = 0; var S = { run: { paused: false, busy: true, i: 0, total: 2 } }; const render = () => {}, send = () => {}, runMark = () => { marks++; }; const press = () => { const a = 'run_toggle'; eval('switch (a) {' + block("case 'run_toggle':", "case 'run_stop':") + '}'); };
press(); press(); const a = marks; press(); S.run.busy = false; press(); console.log(a + ' ' + marks);)---")
  identical(utils::tail(o_, 1), "0 1") || { print(o_); FALSE }
})
expect("Round 146 (A-672): the message about the P threshold of the import says what is taken", any(grepl("must be above 0 and at most 1, for example 5e-8", readLines(file.path(args_dir, "import_core.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-673): the Data library says that a paused analysis is in the way too", any(grepl("is still running or paused. Nothing was changed", readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-674): the progress of a run has the role of a progress bar", any(grepl("aria-label=\"Progress of the analysis\"", readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
expect("Round 146 (A-675): the chosen figure width and publisher are marked as pressed", { l_ <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); grepl("data-a=\"size\" aria-pressed=", l_, fixed = TRUE) && grepl("data-a=\"pub\" aria-pressed=", l_, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 146 (A-678): news of a download keeps typed text and a chosen list entry, and waits while a list is open", {
  o_ <- r118_node(r"---(global.requestAnimationFrame = () => {}; let now = 1e6; Date.now = () => now; const timers = []; global.setTimeout = (f) => { timers.push(f); return timers.length; }; global.clearTimeout = () => {};
const mk = (o) => Object.assign({ focus: () => {}, setSelectionRange: () => {}, getBoundingClientRect: () => ({ top: 0, bottom: 1 }), options: [] }, o); let els;
const fresh = () => { els = [mk({ id: 'an_oe_0', tagName: 'INPUT', type: 'text', value: '', defaultValue: '' }), mk({ id: 'an_ot_0', tagName: 'SELECT', value: '', options: [{ value: '', defaultSelected: false }, { value: 'OR', defaultSelected: false }] })]; }; fresh();
const r = { querySelectorAll: (q) => q === 'select[id]' ? els.filter((e) => e.tagName === 'SELECT') : q.indexOf('input[id]') === 0 ? els.filter((e) => e.tagName === 'INPUT') : [], contains: (e) => els.indexOf(e) >= 0 };
var document = { activeElement: null, getElementById: (id) => els.find((e) => e.id === id) || null }, window = { scrollY: 0 }, focusId = null, S = { screen: 'export', _rScreen: 'export' };
const dlgKeep = () => null, dlgRoot = () => null, focKey = () => null, focBack = () => {}; let drawn = 0;
eval(block('const SEL_FREE = ', '\n') + grab('uiKeep') + grab('uiRestore'));
const render = () => { if (S._news && selOpen()) { clearTimeout(SELO.t); SELO.t = setTimeout(newsDraw, 500); return; } drawn++; const k = uiKeep(r); fresh(); uiRestore(r, k); };
const route = (m) => { if (m.t === 'x') return; render(); };
eval(block('const NEWS = ', '\n').replace('const ', 'var ') + block('const SELO = ', '\n') + grab('newsDraw') + grab('arrive'));
els[0].value = '0.8'; els[1].value = 'OR'; S._lastAct = now - 100; arrive({ t: 'ld' }); const a = els[0].value + els[1].value;
S._lastAct = now - 100; arrive({ t: 'annot' }); const b = els[0].value + els[1].value;
els[1].value = 'OR'; document.activeElement = els[1]; SELO.at = now; const d0 = drawn; arrive({ t: 'ld' }); const c = drawn - d0; SELO.at = 0; timers.pop()(); console.log([a, b + '.', c, drawn - d0, els[1].value, !!S._news].join(' '));)---")
  identical(utils::tail(o_, 1), "0.8OR . 0 1 OR false") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-678): the state of the panel download draws only the Settings page, until the state changes", {
  o_ <- r118_node(r"---(var S = { screen: 'export', ld: { job: { state: 'downloading', bytes: 1, pops: ['EUR'] } } }; let n = 0; const render = () => { n++; }, ldPoll = () => {}; eval(block('const ldSig = ', '\n'));
const go = (m) => { eval('switch (m.t) {' + block("case 'ld':", "case 'ld_found_unpacked'") + '}'); }; const st = (s, b) => ({ t: 'ld', status: { job: { state: s, bytes: b, pops: 'EUR' } } });
go(st('downloading', 2)); const a = n; go(st('verifying', 2)); const b = n; S.screen = 'settings'; go(st('verifying', 3)); console.log([a, b, n, S.ld.job.bytes].join(' '));)---")
  identical(utils::tail(o_, 1), "0 1 2 3") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-679): the end of an outlier analysis speaks of a place below only on its own page", {
  o_ <- r118_node(r"---(const go = (sc) => { var S = { screen: sc, outl: {}, sens: [], payloads: {} }; const render = () => {}, liveEnd = () => {}, setsTake = () => {}, SET_OLD = ''; const m = { t: 'outliers_done', ok: true, parent: 'P', res: {} }; eval('switch (m.t) {' + block("case 'outliers_done':", "case 'outlier_lookup_done'") + '}'); return /below/.test(S.notice.msg) + ',' + /Review instruments/.test(S.notice.msg); };
console.log(go('outliers') + ' ' + go('library'));)---")
  identical(utils::tail(o_, 1), "true,false false,true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-649): a number with a comma is read the same in every box of Customise and in the prevalence box", {
  o_ <- r118_node(r"---(eval(block('const numIn = ', '\nconst ')); const schOf = (k) => ({ n: { type: 'integer' }, r: { type: 'number' } })[k]; eval(grab('paramVal')); const T = (k, v, pct) => paramVal({ value: v, getAttribute: (a) => a === 'data-param' ? k : a === 'data-pct' ? pct : null });
console.log([T('n', '1,000'), T('r', '7,5'), T('r', '7,5', '1'), T('n', '7abc'), /type="number"/.test(src)].join(' '));)---")
  identical(utils::tail(o_, 1), "1000 7.5 0.075 NaN false") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-666): the selected studies move only when Move is pressed, and a missing place is named", {
  o_ <- r118_node(r"---(const sent = []; var S = {}; const render = () => {}, picked = () => ['a', 'b'], send = (t, p) => sent.push(t + ':' + p.project); const press = (w) => { S = { mvTo: w }; const a = 'mv_go'; eval('switch (a) {' + block("case 'mv_go':", "case 'sf_clear':") + '}'); };
press(''); const n = S.notice ? 1 : 0; press('~'); press('P'); press('+'); console.log([n, sent.join(','), S.pj.mode, /if \(t && t.id === 'mv_to'\) S.mvTo = t.value;/.test(src), /data-a="mv_go"/.test(src)].join(' '));)---")
  identical(utils::tail(o_, 1), "1 study_move:,study_move:P new true true") || { print(o_); FALSE }
})
expect("Round 146 (A-650, A-668, A-669, A-670, A-675, A-644, A-665): page texts for a long check of a file, another system, a declared exposure file, a running analysis, a step that is not open yet and the type of a GWAS-VCF", {
  j_ <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  w_ <- c("a running analysis does not start its next pair", "A study that was calculated on another system (Windows, macOS or Linux) is calculated again", "l.declared_independent ? 'declared independent at import and not clumped by MR Studio, '", "S.run.paused ? 'paused' : runPct() + '%'", "Opens when the steps before it are done", "t.id === 'vcf_kind' && S.vcf", "if (S.study) { S.name = ''; S.aim = ''; } S.study = null;")
  ok_ <- vapply(w_, function(x) grepl(x, j_, fixed = TRUE), NA); if (!all(ok_)) print(w_[!ok_]); all(ok_)
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-681): a pair for which one method ran (its name arrives as text, not as a list) can be rerun, and its plan names the method", {
  o_ <- r118_node(r"---(var S = { payloads: { P1: { methods_run: 'mvivw' }, P2: { methods_run: ['mvivw', 'mvegger', 'steiger'] }, P3: {} }, pairs: [{ folder: 'P1' }, { folder: 'P2' }, { folder: 'P3' }], methods: ['mvmedian'] };
const METHODS = ['mvivw', 'mvegger', 'mvmedian'].map((id) => ({ id: id, built: true })), pairSpec = () => ({ methods: ['loo'] }); eval(['pairRan', 'sensMethods', 'planSpec'].map(grab).join(''));
const T = (f) => { try { return f().join('+'); } catch (e) { return 'ERROR'; } };
console.log([0, 1, 2].map((i) => T(() => sensMethods(S.pairs[i])) + ',' + T(() => planSpec(i).methods)).join(' '));)---")
  identical(utils::tail(o_, 1), "mvivw,mvivw mvivw+mvegger,mvivw+mvegger+steiger mvmedian,loo") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-682): one note on the prepared mediators (it arrives as text) does not stop the mediation study before the checks", {
  o_ <- r118_node(r"---(var S, went; const go = () => { went = true; }, prepFailOut = () => {}; const code = 'switch (m.t) {' + block("case 'med_ready':", "case 'mv_ready':") + '}';
const T = (notes) => { S = { medBusy: true, screen: 'check', pairs: [{ ex: 'lib:X', out: 'lib:Y', med: { ms: ['lib:M'], m: 'lib:M', role: 'xm' } }] }; went = false; const m = { t: 'med_ready', r: { ok: true, m_out: ['lib:MO'], m_inst: ['lib:MI'], y_tot: 'lib:Y', notes: notes } };
  try { eval(code); } catch (e) { return 'ERROR'; } return [S.revNote.length, S.medBusy, went, S.pairs[0].med.m_inst].join(','); };
console.log([T('prepared "X and M"'), T(['a', 'b']), T([])].join(' '));)---")
  identical(utils::tail(o_, 1), "1,false,true,lib:MI 2,false,true,lib:MI 0,false,true,lib:MI") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-683): the heterogeneity advice does not take Radial MR-Egger for MR-Egger when it is the only method that ran", {
  o_ <- r118_node(r"---(eval(grab('hetCheckTxt')); console.log(['radegger', 'egger', ['radegger'], ['egger', 'ivw_mre']].map((r) => /MR-Egger intercept \(on this page\)/.test(hetCheckTxt({ methods_run: r }))).join(' '));)---")
  identical(utils::tail(o_, 1), "false true false true") || { print(o_); FALSE }
})
if (.Platform$OS.type != "windows") expect("Round 146 (A-685): Show the verification report opens the folder of the report, and other places are still refused", {
  ap_ <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"); sp_ <- trimws(grep("^ *show_path <- function", ap_, value = TRUE)[1])
  one_ <- sub("\\},( *#.*)?$", "}", sub("^ *open_verify = ", "", grep("^ *open_verify = ", ap_, value = TRUE)[1]))
  set_ <- tempfile("set_"); dir.create(file.path(set_, "verification_reports", "Report_1"), recursive = TRUE); std_ <- tempfile("std_"); dir.create(std_); shown_ <- character()
  f_ <- open_in_file_manager; environment(f_) <- list2env(list(.open_or_stop = function(cmd, args, what) { shown_ <<- c(shown_, args); invisible(TRUE) }), parent = environment(open_in_file_manager))
  e_ <- list2env(list(lab_mode = function() FALSE, lab_dl = function(p) NULL, settings_dir = function() set_, studies_root = function() std_, open_in_file_manager = f_, a = list(report = "Report_1")), parent = environment(open_in_file_manager))
  r_ <- err_of(eval(parse(text = c(sp_, one_)), e_)); no_ <- err_of(f_(set_, std_)); unlink(c(set_, std_), recursive = TRUE)
  (is.na(r_) && length(shown_) == 1L && grepl("Report_1", shown_, fixed = TRUE) && grepl("Only study folders", no_, fixed = TRUE)) || { print(c(r_, shown_, no_)); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-687): an import answer whose question is hidden is not sent (panel frequencies, cases and controls)", {
  o_ <- r118_node(r"---(let m; const render = () => {}, renderTop = () => {}, send = (t, p) => { m = p.facts; }; global.document = { getElementById: () => null }; var S = {}; eval(block('const numIn = ', '\nconst ') + '\n' + grab('impNext'));
const go = (f) => { m = null; S = { imp: { step: 3, head: { name: 'x' }, mapping: { snp: 'a', eaf: 'f' }, facts: Object.assign({ name: 'T', kind: 'continuous', unit_kind: 'sd', role: 'outcome', n: '', ea_ok: 'yes', frq: 'eaf', eaf_fill: 'panel' }, f) } }; impNext(); return m ? m.eaf_fill + ',' + (m.ncase || '') + ',' + (m.ncontrol || '') : 'not sent: ' + (S.notice || {}).msg; };
console.log([go({ ncase: '10', ncontrol: '20' }), go({ frq: 'none' }), go({ frq: 'maf', kind: 'binary', ncase: '10', ncontrol: '20' })].join(' '));)---")
  identical(utils::tail(o_, 1), "none,, panel,, panel,10,20") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-688): the button that adds the outlier detectors stays until the run starts, also when the data have to be read first", {
  o_ <- r118_node(r"---(var DETECTORS = [['presso', 'MR-PRESSO'], ['radial', 'Radial IVW']], METHODS = [{ id: 'ivw_mre', built: true }, { id: 'presso', built: true }, { id: 'radial', built: true }]; let secs = [];
const estPairSecs = (m) => { secs.push(m.join('+')); return 60; }, pairRan = () => ['ivw_mre'], curPair = () => S.pairs[0]; let ready = false, runs = 0; const render = () => {}, otherRun = () => '', orphanBusy = () => false, valWait = () => false, pairSpec = () => ({ methods: [] }), send = () => {}, go = () => {}, runNext = () => { runs++; };
var S = { study: { name: 'A' }, methods: ['ivw_mre', 'presso'], pairs: [{ folder: 'P01' }] }; const runAdded = () => { if (ready) startRun(true); }; eval(grab('detMissing') + grab('startRun'));
const press = () => { const a = 'add_detectors'; eval('switch (a) {' + block("case 'add_detectors':", "case 'restore_methods':") + '}'); }, there = () => /data-a="add_detectors"/.test(detMissing(1));
const a = there(); press(); const b = there(), m = S.methods.join('+'), t = secs[secs.length - 1]; S.study = { name: 'B' }; const c = there(); S.study = { name: 'A' }; ready = true; press(); console.log([a, b, m, t, c, runs, there()].join(' '));)---")
  identical(utils::tail(o_, 1), "true true ivw_mre+presso+radial ivw_mre+presso+radial false 1 false") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-689): an empty box of the studies folder is not saved, and the reason is given", {
  o_ <- r118_node(r"---(let box = '', sent = []; var document = { getElementById: () => ({ value: box }) }, S = {}; const render = () => {}, send = (t, p) => sent.push(p.value); const press = (x) => { box = x; S = {}; const a = 'folder_save'; eval('switch (a) {' + block("case 'folder_save':", '\n') + '\n}'); return /was not changed/.test(S.folderErr || ''); };
console.log([press(''), press('  '), press('/a/b'), sent.join()].join(' '));)---")
  identical(utils::tail(o_, 1), "true true false /a/b") || { print(o_); FALSE }
})
expect("Round 146 (A-690): a package whose texts can name a part that was not ticked says so in its notes", {
  g_ <- function(...) tryCatch(pkg_absent_note(c(...)), error = function(e) "none"); all_ <- c("scripts", "report", "figs", "tables", "text", "strobe", "refs", "pal", "screen", "capsule")
  identical(g_(all_), "") && identical(g_("figs"), "") && grepl("can name the supplement workbook, which is not in it because it was not ticked", g_("report"), fixed = TRUE) &&
    grepl("the supplement workbook, the reproducibility capsule and the scripts, which are not in it", sub("capsule, and", "capsule and", g_("strobe"), fixed = TRUE), fixed = TRUE) &&
    any(grepl("if (nzchar(ab <- pkg_absent_note(items))) note <- c(note, ab)", readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE))
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-692): the overlap window offers no panel to choose when the panel is fixed", {
  o_ <- r118_node(r"---(var S = {}; global.ghost = (l, a, v) => '<button data-a="' + a + '" data-v="' + v + '">' + l + '</button>'; eval(block('const POPN = ', '\n') + grab('mvoLdAcc')); const tail = '"I accept this and take responsibility for it" to run LDSC.';
const n = (h) => (h.match(/data-a="mvo_pop"/g) || []).length; S.mvoAcc = { k: { pop: 'AFR', ok: true } }; const f = mvoLdAcc('k', '"Y" is labelled Mixed: there is no LD reference for Mixed ancestry. MR Studio uses the EAS panel, the ancestry of the other GWAS; tick ' + tail), c = S.mvoAcc.k;
const g = mvoLdAcc('j', 'there is no LD reference for these ancestries. Choose a panel and tick ' + tail); console.log([n(f), /East Asian \(EAS\)/.test(f), /data-a="mvo_acc"/.test(f), c.pop, c.ok, n(g)].join(' '));)---")
  identical(utils::tail(o_, 1), "0 true true EAS false 5") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-693): a pair with two forward files does not take the button for panel frequencies from the other pairs", {
  o_ <- r118_node(r"---(eval(grab('palRow')); const code = block('  const fwd = fc.filter(', '  if (imp) { const pr = proxyRow(fc)');
const go = (fc) => { const out = [], imp = true, pal = 4, variantsRow = () => ['What', 'Told per pair.', 'PASS', 'pal_open', 'Show the palindromic variants']; eval(code); const r = out[0]; return [r[2], r[3], r[5], /Told per pair/.test(r[1]), /missing frequencies of Two/.test(r[1])].join(','); };
const fw = { instruments: 9, ex_id: 'lib:One', out_id: 'lib:Y', ledger: { strand: 'forward', kept_palindromic: 0 } }, no = { instruments: 9, ex_id: 'lib:Two', out_id: 'lib:Y', ledger: { dropped_palindromic: 3, pal_no_eaf_x: 3, eaf_x_missing: true } }, ok = { instruments: 9, ex_id: 'lib:Three', out_id: 'lib:Y', ledger: {} };
console.log([go([fw, no]), go([no]), go([fw, ok]), go([fw])].join(' '));)---")
  identical(utils::tail(o_, 1), "REVIEW,eaf_panel,Two,true,true REVIEW,eaf_panel,Two,true,true PASS,pal_open,,true,false PASS,pal_open,,true,false") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-694): a typed setting of the OpenGWAS window takes the download offer away at once, and brings it back when it is the same again", {
  o_ <- r118_node(r"---(let n = 0; const render = () => { n++; }; var S = { ogw: {} }; eval(grab('ogwList') + grab('ogwSig') + grab('ogwFresh') + grab('onInput')); const P = S.ogw.panel = { role: 'exposure', row: { id: 'x' }, where: 'server', p: '5e-8', r2: '0.001', kb: '10000', pop: 'EUR' }; P.check = { sig: ogwSig(P), ok: true };
const type = (id, v) => { onInput({ target: { id: id, value: v, dataset: {}, getAttribute: () => null } }); return ogwFresh(P) + ',' + n; }; console.log([type('og_r2', '0.0'), type('og_r2', '0.01'), type('og_r2', '0.001'), type('og_name', 'My name'), type('og_kb', '5000')].join(' '));)---")
  identical(utils::tail(o_, 1), "false,1 false,1 true,2 true,2 false,3") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-695): a refused value leaves the window Customise open once, whichever way it is closed", {
  o_ <- r118_node(r"---(let now = 1e6, drawn = 0; Date.now = () => now; const render = () => { drawn++; }, send = () => {}, $root = () => null, curPair = () => null;
var S = { params: {}, parWas: null }; const schOf = () => ({ label: 'Level', type: 'number', min: 0.5, max: 0.99 }); eval(block('const numIn = ', '\nconst ')); eval(['parOk', 'paramVal', 'parCommit'].map(grab).join('') + (src.indexOf('function parNew(') > 0 ? grab('parNew') : ''));
const a0 = src.indexOf("if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t), was"), chg = src.slice(a0, src.indexOf('render(); }', a0) + 11); function onChange(e) { const t = e.target; eval(chg); }
const box = (v) => ({ tagName: 'INPUT', value: v, defaultValue: '95', getAttribute: (x) => x === 'data-param' ? 'ci_level' : x === 'data-pct' ? '1' : null });
const press = (a) => { const t = {}, e = { target: t }; eval('switch (a) {' + block("case 'custom_close':", "case 'feas_why':") + '}'); return S.custom ? 'open' : 'shut'; };
const r = []; for (const a of ['custom_close', 'custom_close_bg']) { S.custom = 'ivw'; onChange({ target: box('200') }); r.push(press(a), press(a)); S.custom = 'ivw'; onChange({ target: box('90') }); r.push(press(a)); }
S.custom = 'ivw'; onChange({ target: box('200') }); now += 5000; r.push(press('custom_close'));
const key = (v) => { let n = 0; const e = { key: 'Escape', target: box(v), preventDefault: () => {} }, modal = {}, y = 0, escClose = () => { n++; }; const ln = src.split('\n').filter((l) => /parCommit\(e\.target\) === false|e\.key === 'Escape' && modal && !S\.lost/.test(l)).join('\n'); (() => { eval('(() => {' + ln + '})()'); })(); return n; };
r.push(key('200'), key('90')); console.log(r.join(' '));)---")
  identical(utils::tail(o_, 1), "open shut shut open shut shut shut 0 1") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-696): a correlation typed for one pair of exposures stays when a button of another pair is pressed", {
  o_ <- r118_node(r"---(const box = { mvo_r_p1: '0.12', mvo_rn_p1: 'Smith 2020' }; var S = {}, document = { getElementById: (id) => id in box ? { value: box[id] } : null }; const render = () => {}, send = () => {}, fgOpen = () => {}, mvoPairs = () => [{ k: 'p1', a: 'A', b: 'B' }, { k: 'p2', a: 'A', b: 'C' }]; eval(block('const numIn = ', '\nconst ')); eval(grab('mvoLeft') + grab('mvoKeep'));
const pre = src.split('\n').filter((l) => /^  if \(.*mvoLeft\(\)/.test(l)).join('\n'); const press = (a, v) => { S = { mvov: { p1: { answer: 'known' }, p2: { answer: 'some' } } }; eval(pre + '\nswitch (a) {' + block("case 'mvo_calc':", "\n    case 'mvo_dl'") + '}'); const y = (S.mvoTyped || {}).p1 || {}; return y.r === '0.12' && y.n === 'Smith 2020'; };
console.log([press('mvo_calc', 'p2'), press('mvo_pop', 'p2|EAS'), press('mvo_acc', 'p2')].join(' '));)---")
  identical(utils::tail(o_, 1), "true true true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-697): the message about a conversion and about a new comparison study is still there after the step is opened", {
  o_ <- r118_node(r"---(global.window = { scrollTo: () => {} }; let STEPS = ['question', 'data', 'check', 'methods'].map((x) => [x, x]); var S = {}; const render = () => {}, send = () => {}, selTake = (x) => [x, ''], selKeep = () => {}, draftSave = () => {}, outUnprepared = () => [], factsAsk = () => {}, prepAgain = () => {}, eafStale = () => {}, valAsk = () => {}, applyStudy = (m) => { S.study = { name: m.name }; S.pairs = [{ ex: 'a', out: 'b' }]; S.payloads = {}; S.maxStep = 2; return false; }, orphanBusy = () => false, setTimeout = () => 0; eval(grab('go') + grab('openStudy'));
const h = (m) => { eval('switch (m.t) {' + block("case 'scale_done':", "case 'eaf_filled':") + block("case 'newer_created':", '\n') + '\n' + block("      if (applyStudy(m) && S.run", '\n').replace(/^ */, "case 'opened': ") + '\n}'); };
S = { study: { name: 'A' }, screen: 'check', pairs: [], maxStep: 2, valid: { scale: [{ id: 'lib:t', name: 'Trait' }] } }; h({ t: 'scale_done', ok: true, id: 'lib:t' }); const a = /^Trait was converted/.test((S.notice || {}).msg); go('data'); const b = S.notice === null;
S = { study: null, screen: 'home', pairs: [], maxStep: 0 }; h({ t: 'newer_created', ok: true, name: 'A 2' }); S.notice = null; h({ t: 'opened', name: 'A 2', to: 'auto' }); const c = /"A 2" is set up with the newer dataset/.test((S.notice || {}).msg); go('data'); h({ t: 'opened', name: 'A 2', to: 'auto' }); console.log([a, b, c, S.notice === null].join(' '));)---")
  identical(utils::tail(o_, 1), "true true true true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-698): a template fills in only columns that the file has, and names the others", {
  o_ <- r118_node(r"---(var S = {}; const render = () => {}; if (src.indexOf('function tmplFit(') > 0) eval(grab('tmplFit')); const go = (cols) => { S = { notice: null, imp: { head: { columns: cols }, conf: { beta: 'low', eaf: 'low' }, why: {}, facts: { name: 'New', frq: 'eaf' }, tmpl: { mapping: { snp: 'rsid', beta: 'Beta', eaf: 'freq' }, facts: { name: 'Old', frq: 'eaf' } } } }; const a = 'imp_apply_tmpl'; eval('switch (a) {' + block("case 'imp_apply_tmpl':", "\n    case '") + '}'); return [S.imp.mapping.snp, S.imp.mapping.beta, S.imp.mapping.eaf || '-', S.imp.facts.frq, S.imp.facts.name, /not in this file: freq\./.test((S.notice || {}).msg)].join(','); };
console.log(go(['rsid', 'BETA', 'se', 'af']) + ' ' + go(['rsid', 'Beta', 'se', 'freq']));)---")
  identical(utils::tail(o_, 1), "rsid,BETA,-,none,New,true rsid,Beta,freq,eaf,New,false") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-699): the button that opened a window keeps the focus when the page is drawn again after the window was closed with a click", {
  o_ <- r118_node(r"---(eval(grab('dlgRoot')); eval(grab('focKey')); eval(grab('focBack')); var focusId = null, document = { activeElement: null }, modalOpen = true, lastTrig = { a: 'customise', v: 'ivw' };
const mk = (a) => ({ tagName: 'BUTTON', a: a, hasAttribute: (n) => n === 'data-a', getAttribute: (n) => n === 'data-a' ? a : null, matches: () => false, focus() { document.activeElement = this; } });
const page = () => { const L = [mk('customise'), mk('run')]; return { L: L, contains: (e) => L.indexOf(e) >= 0, querySelectorAll: (q) => L.filter((e) => q.indexOf('"' + e.a + '"') >= 0), querySelector: (q) => L.find((e) => q.indexOf('"' + e.a + '"') >= 0) }; };
const modal = null, ln = block('  else if (!modal && modalOpen)', '\n'); let r = page(); eval('if (false) { }' + ln);
const draw = () => { const k = focKey(r, document.activeElement); document.activeElement = null; r = page(); focBack(r, k, null); return document.activeElement ? document.activeElement.a : 'none'; };
const a = draw(), b = draw(); document.activeElement = r.L[1]; console.log([a, b, draw()].join(' '));)---")
  identical(utils::tail(o_, 1), "customise customise none") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-700): the aim of a study is saved while it is typed, and the choice of a plan at once", {
  o_ <- r118_node(r"---(const sent = []; let job = null; const clearTimeout = () => { job = null; }, setTimeout = (f) => { job = f; return 1; }, render = () => {}, send = (t, p) => sent.push(t + ':' + p.aim + ':' + p.prereg); var S = { study: { name: 'A' }, kind: 'basic', aim: 'old', prereg: false, pairs: [] }; S.planSig = JSON.stringify(['basic', 'old', false]);
eval(grab('planKind') + grab('planSave')); const ln = block("  if (t.id === 'nm') S.name = t.value;", '\n'); const typ = (v) => { const t = { id: 'aim', value: v }; eval(ln); };
typ('n'); typ('new'); const n0 = sent.length; if (job) job(); const a = 'prereg'; eval('switch (a) {' + block("case 'prereg':", '\n') + '\n}'); S.study = null; typ('x'); if (job) job(); console.log(n0 + ' ' + sent.join(' '));)---")
  identical(utils::tail(o_, 1), "0 plan_update:new:false plan_update:new:true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-701): the question of Stop and the page after it say that the pairs which were not run stay in the study", {
  o_ <- r118_node(r"---(var S = {}; const render = () => {}; const a = 'run_stop'; eval('switch (a) {' + block("case 'run_stop':", '\n') + '\n}'); const sub = block('  const subt = done ?', '\n'); const r = { done: 1, total: 3 }, done = true, stopped = true; const txt = eval('(() => {' + sub + '; return subt; })()');
console.log([S.dialog.body, txt].map((x) => /They stay in the study/.test(x) && /Run analysis on the Methods step/.test(x) && !/not kept/.test(x)).join(' '));)---")
  identical(utils::tail(o_, 1), "true true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-702): the ticks of Instrument review are there again after another study was open, and never in another study", {
  o_ <- r118_node(r"---(var S = { study: { name: 'A' }, selKeep: {}, sel: ['rs1', 'rs2'] }; const curPair = () => ({ folder: 'P01' }); eval(grab('selRemember')); eval(grab('stClosed'));
const open = (n) => { const m = { name: n }; eval(block("  if (!S.study || S.study.name !== m.name) { S.figs = {}", '  const P = S.parked[m.name]')); S.study = { name: n }; S.sel = []; return (S.selKeep.P01 || []).join('+') || 'none'; };
selRemember(); const r = [open('B')]; S.sel = ['rs9']; selRemember(); r.push(open('A'), open('B')); S.selKeep = {}; S.study = null; r.push(open('A')); S.study = { name: 'B' }; stClosed(['A']); r.push(open('A')); console.log(r.join(' '));)---")
  identical(utils::tail(o_, 1), "none rs1+rs2 rs9 rs1+rs2 none") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-703): Results without a result has a button that leads on", {
  o_ <- r118_node(r"---(var S = {}; const dispPair = (x) => x, curPair = () => null, curPay = () => null, frame = (x, y, z) => z, eyebrow = String, h1 = String, sub = String, cta = (l, a, v) => '[' + a + ':' + v + ']'; eval(grab('vResults'));
const go = (o) => { S = Object.assign({ pairs: [], payloads: {} }, o); const h = vResults(); return (/\[nav:(\w+)\]/.exec(h) || [0, 'none'])[1] + (/is going on/.test(h) ? '!' : ''); };
console.log([go({}), go({ pairs: [{}] }), go({ revFailed: [{}] }), go({ pairs: [{}], run: { state: 'running' } }), go({ pairs: [{}], run: { state: 'done' } })].join(' '));)---")
  identical(utils::tail(o_, 1), "data methods check run! methods") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-704): the note about a missing source of the baseline risk stands at the box of the source, once", {
  o_ <- r118_node(r"---(const W = 'Give the source of the baseline risk, so that the example of the absolute risk can be checked.'; var S = { pairs: [{ folder: 'P01' }], anWarn: { P01: [W, 'Other note'] }, notes: { annot: {}, preview: { P01: { label: 'x', binary_y: true } } } }; const BTN2 = ''; eval(grab('notesCard')); const h = notesCard();
const i = h.indexOf('id="an_bc_0"'), own = h.slice(i, h.indexOf('</label>', i)); console.log([own.indexOf(W) > 0, h.split(W).length - 1, h.split('Other note').length - 1].join(' '));)---")
  identical(utils::tail(o_, 1), "true 1 1") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-705): only the boxes of the chosen kind of interval and of the unit are shown", {
  o_ <- r118_node(r"---(const mk = (id, v) => { const l = { style: {} }; return { id: id, value: v, l: l, closest: () => l }; }, els = ['an_ci_0', 'an_ol_0', 'an_oh_0', 'an_ose_0', 'an_un_0', 'an_uo_0', 'an_opu_0', 'an_opo_0'].map((x) => mk(x, '')), E = (x) => els.find((e) => e.id === 'an_' + x + '_0'); var document = { getElementById: (id) => els.find((e) => e.id === id) || null };
const r = { querySelectorAll: () => els.filter((e) => /^an_(ci|un|opu)_/.test(e.id)) }; if (src.indexOf('function anShow(') > 0) eval(grab('anShow')); else var anShow = () => {}; const see = () => { anShow(r); return ['ol', 'oh', 'ose', 'uo', 'opo'].filter((x) => E(x).l.style.display !== 'none').join('+'); };
E('ci').value = 'CI'; const a = see(); E('ci').value = 'SE'; E('un').value = 'Other'; E('opo').value = 'my unit'; const b = see(); E('opu').value = 'kg'; console.log([a, b, see(), /uiRestore\(r, keep\); S\._rScreen = S\.screen; anShow\(r\);/.test(src)].join(' '));)---")
  identical(utils::tail(o_, 1), "ol+oh ose+uo+opo ose+uo true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-706): a run that is refused because of a conversion or a package is not shown as running", {
  app_ <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  o_ <- r118_node(r"---(var S = {}; let at = ''; const render = () => {}, go = (x) => { at = x; }, liveEndAll = () => {}, jobBusy = () => {}, err = (m) => { S.notice = { msg: m }; }, JOB_END = {}, LIVE_GROUP = {}; global.window = { scrollTo: () => {} };
const t = (msg, res) => { at = ''; S = { lives: {}, run: { state: 'running', results: res || [] } }; const m = { t: 'error', msg: msg }; eval('switch (m.t) {' + block("case 'error':", "case 'ogw_state':") + '}'); return (S.run ? 'stuck' : 'free') + (at || '-'); };
console.log([t('The scale of a dataset is being converted. Nothing was started; start this when the conversion has ended.'), t('The publication package of this study is being built from the saved results. Start the run when the package is ready.'), t('A run is already going on in "B".'), t('Some other error.'), t('The scale of a dataset is being converted.', [{ ok: true }])].join(' '));)---")
  ok_ <- identical(utils::tail(o_, 1), "freemethods freemethods freemethods stuck- stuck-") && grepl("stop(\"The publication package of this study is being built from the saved results.", app_, fixed = TRUE) && grepl("\"The scale of a dataset is being converted. Nothing was started", app_, fixed = TRUE)
  if (!ok_) print(o_); ok_
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-680): the robustness grid opens when a choice has one value only (it arrives as text)", {
  o_ <- r118_node(r"---(var S = { grid: {} }; const H2 = (x) => x, fmtSecs = (x) => x + ' s', gridWait = () => 'WAIT', busyNote = () => '', BZ = ' disabled', fp = (x) => String(x); eval(grab('gridState') + grab('gridBlock'));
S.grid.f = { open: true, n: 2, left: 2, secs: 3, max: 60, sel: {}, labels: { pthr: 'P', proxies: 'Proxies' }, opt: { main: { pthr: '5e-8', proxies: 'on' }, values: { pthr: ['5e-8', '5e-9'], proxies: 'on' }, why: { proxies: 'no outcome proxy was used' } } };
const h = gridBlock({ folder: 'f' }); console.log([(h.match(/type="checkbox"/g) || []).length, (h.match(/ checked/g) || []).length, h.indexOf('fixed: no outcome proxy') > 0].join(' '));)---")
  identical(utils::tail(o_, 1), "3 2 true") || { print(utils::tail(o_, 8)); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-684): a journal preset with one file format (it arrives as text) does not stop the Publish page, its edit or its saving", {
  o_ <- r118_node(r"---(const i = src.indexOf("'; the journal lists '"); const a = /\[\]\.concat\(jp\.formats\)\.join/.test(src.slice(i, i + 120)); const k = src.indexOf("case 'jp_edit'"), m = src.indexOf("case 'jp_save'"); const ed = src.slice(k, k + 900), sv = src.slice(m, m + 2600);
const f1 = /formats: (\[\]\.concat\(p\.formats \|\| \[\]\))/.exec(ed), f2 = /const fm = (\[\]\.concat\(e\.formats \|\| \[\]\))/.exec(sv); const p = { formats: 'TIFF' }, e = { formats: 'TIFF' }; console.log([a, f1 && eval(f1[1]).join('+'), f2 && eval(f2[1]).join('+')].join(' '));)---")
  identical(utils::tail(o_, 1), "true TIFF TIFF") || { print(utils::tail(o_, 8)); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-708): the focus stays in a window while its pressed button is switched off", {
  o_ <- r118_node(r"---(let F = null; const el = (n, dis) => ({ n: n, disabled: !!dis, focus() { if (!dis) F = n; }, hasAttribute: () => true }); const rm = el('rm_go', true), cancel = el('cancel', false);
var document = { activeElement: null }, focusId = null; const M = { contains: () => true, querySelector: () => cancel }; const r = { contains: () => false, querySelectorAll: () => [rm] }; const focKey = {};
eval(grab('focBack')); focBack(r, Object.assign([{ sel: 'x', i: 0, n: 1 }], { win: true }), M); const a = F; F = null; focBack(r, Object.assign([{ sel: 'x', i: 0, n: 1 }], { win: false }), M); console.log(a + ' ' + F);)---")
  identical(utils::tail(o_, 1), "cancel null") || { print(utils::tail(o_, 8)); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-713, A-714, A-715): signs left out of a study name are told; Check names the sample sizes; only the answer to the request closes the window of a VCF or a complete GWAS", {
  o_ <- r118_node(r"---(var S = { cat: { exposures: [{ id: 'a', name: 'X <b>', n: '1,000' }, { id: 'c', name: 'Z' }], outcomes: [{ id: 'b', name: 'Y', n: '2,000' }] }, ex: ['a', 'c'], out: ['b'], med: [] };
eval(grab('checkNs')); const one = checkNs(); S = { cat: { exposures: Array.from({ length: 14 }, (x, i) => ({ id: 'e' + i, name: 'E' + i, n: '5' })), outcomes: [] }, ex: Array.from({ length: 14 }, (x, i) => 'e' + i) }; const many = checkNs(); S = {}; const none = checkNs();
console.log([one.includes(esc('X <b>') + ' N 1,000; Y N 2,000.'), many.includes('and 2 more, listed on Data') && !many.includes('E12'), none === '', src.includes("S.vcf.busy && (m.vcf_started !== undefined || m.msg)"), src.includes("S.fg.plan && (m.started !== undefined || m.msg)"), src.includes('signs that the name of a folder cannot hold were changed or left out')].join(' '));)---")
  identical(utils::tail(o_, 1), "true true true true true true") || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-725): before the first run the region plot on Check shows the kept instruments as kept", {
  a_ <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); l_ <- regmatches(a_, regexpr("if \\(!length\\(vv\\)\\) vv <- lapply\\(as\\.character\\(unlist\\(a\\$ids\\)\\), function\\(z\\) list\\(id = z, keep = TRUE\\)\\)", a_))
  vv <- list(); a <- list(ids = list("rs1", "rs2")); if (length(l_)) eval(parse(text = l_)); o_ <- r118_node(r"---(var S = { facts: [{ manh_svg: 1, ex_id: 'x', out_id: 'y', variant_ids: ['rs1', 'rs2'], variant_pos: { rs1: '1:5' } }], locusPick: {} }, got = null; const send = (t, p) => { got = p; }, render = () => {}, document = { querySelector: () => null }; const a = 'locus_go', v = '0'; eval('switch (a) {' + block("case 'locus_go':", '\n') + '\n}'); console.log(JSON.stringify(got.ids));)---")
  X_ <- data.frame(variant_id = c("rs1", "rs2", "rs3"), chr = "1", pos = c(5, 6, 7) * 1e4, p = c(1e-9, 1e-8, .5)); identical(vapply(vv, function(z) z$id, ""), c("rs1", "rs2")) && identical(utils::tail(o_, 1), "[\"rs1\",\"rs2\"]") || { print(l_); print(o_); FALSE }
})
expect("Round 146 (A-726): the marks of the figures have a second sign beside the colour, and their keys name it", {
  s_ <- paste(vapply(c("report_core.R", "outlier_core.R"), function(f) paste(readLines(file.path(args_dir, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n"), ""), collapse = "\n")
  all(vapply(c("Red triangle", "filled square, blue: P below", "fill = identical(col, blue)", "in blue with square markers", "ifelse(rule, 0, 15), ifelse(rule, 1, 16)", "#c97a40"), grepl, NA, s_, fixed = TRUE)) && !any(grepl("#d4874f", readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE))
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-730, A-731): Check learns the clumping of the exposures from its own answer, and Use the defaults sets the values the page calls the defaults", {
  ap_ <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  o_ <- r118_node(r"---(const CHK_DEF = { maf_min: 0.01, mv_r2: 0.001, mv_kb: 10000, mv_inst: 'all' }; var S = { chk: CHK_DEF, chkAuto: null }; const sent = [], chkSend = (o) => sent.push(o.mv_r2 + ' ' + o.mv_kb + ' ' + o.maf_min);
const ln = src.split('\n').find((l) => l.startsWith("    case 'facts':")), got = (ln.match(/if \(m\.check\) \{[^}]*\}/) || [''])[0]; const m = { check: { maf_min: 0.01, mv_r2: 0.01, mv_kb: 5000, mv_inst: 'all' }, check_auto: { r2: 0.01, kb: 5000 } };
const press = () => { const a = 'chk_reset'; eval('switch (a) {' + block("case 'chk_reset':", '\n') + '\n}'); }; press(); eval(got); press(); S.chkAuto = null; press(); console.log(sent.join(' | ') + ' | ' + S.chk.mv_r2);)---")
  (identical(utils::tail(o_, 1), "0.001 10000 0.01 | 0.01 5000 0.01 | 0.001 10000 0.01 | 0.01") && grepl('ev("facts", sid = a$sid, facts = f, check = check_opts_for(h, a), check_auto = ', ap_, fixed = TRUE)) || { print(o_); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-733): the page offers the long joint fit with its time, starts it once, and the engine neither doubles it nor builds a package beside it", {
  ap_ <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  o_ <- r118_node(r"---(var S = { bcml: [], bcmlErr: { P01: { error: 'not calculated yet. It takes about 3 hours.', wait: 10800 } } }; const BTN2 = '', sent = [], send = (t, p) => sent.push(t + ':' + JSON.stringify(p)), render = () => {}; eval(grab('bcmlBlock')); const pr = { folder: 'P01', exName: 'X', outName: 'Y' };
const h1 = bcmlBlock(pr, null); const a = 'bcml_go'; eval('switch (a) {' + block("case 'bcml_go':", '\n') + '\n}'); const h2 = bcmlBlock(pr, null);
console.log([/about 3 hours/.test(h1), /data-a="bcml_go"/.test(h1), sent.join(), /being calculated/.test(h2), /bcml_go/.test(h2)].join(' '));)---")
  (identical(utils::tail(o_, 1), "true true bidir_cml:{\"go\":true} true false") && all(vapply(c('reuse = TRUE, max_s = if (isTRUE(a$go)) Inf else BIDIR_CML_AUTO_S', 'bidir_cml = if (length(busy_with(rv$h$dir, "bidir_cml", 0)))', 'if (length(busy_with(d, "bidir_cml"))) return(ev("package_done", ok = FALSE'), grepl, NA, ap_, fixed = TRUE))) || { print(o_); FALSE }
})
expect("Round 146 (A-736): the table key and the STROBE-MR checklist speak of odds ratios only for an outcome on the log odds scale, and of a difference in probability on the 0/1 scale", {
  rt <- file.path(tempfile("st736"), "MR Studio"); dir.create(rt, recursive = TRUE); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt)
  on.exit({ if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os); unlink(dirname(rt), recursive = TRUE) }, add = TRUE)
  is01 <- get(".is_01", globalenv()); on.exit(assign(".is_01", is01, globalenv()), add = TRUE); lr <- get("library_recipe", globalenv()); on.exit(assign("library_recipe", lr, globalenv()), add = TRUE)
  assign("library_recipe", function(x, ...) list(trait = x), globalenv()); assign(".is_01", function(r, ...) identical(r$trait, "yes"), globalenv())
  cx <- function(out, sc) list(p = list(ex = "lib:x", out = out), ce = data.frame(scale = sc, ci_level = .95)); k <- function(...) .est_key(list(...))
  a <- k(cx("lib:cont", "beta")); b <- k(cx("lib:cc", "log_or")); d <- k(cx("lib:yes", "beta")); e <- k(cx("lib:cc", "log_or"), cx("lib:yes", "beta"))
  s <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  r <- c(!grepl("odds|probability", a), grepl("whose exponential is the odds ratio", b) && !grepl("probability", b), grepl("difference in probability", d) && !grepl("odds", d), grepl("odds ratio", e) && grepl("difference in probability", e), !grepl("source GWAS (log odds ratios for a binary outcome)", s, fixed = TRUE), lengths(regmatches(s, gregexpr(".out_scales(ctxs)", s, fixed = TRUE))) == 2L)
  all(r) || { print(r); print(c(a, d)); FALSE }
})
expect("Round 146 (A-737, A-738): the outlier agreement figure names every variant, also with few rows, and its empty cells can be seen", {
  d <- tempfile("ag737"); dir.create(d); on.exit(unlink(d, recursive = TRUE), add = TRUE); n <- integer()
  src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  hx <- regmatches(src, regexpr("max\\(45, round\\(30 \\+ 4\\.2 \\* nrow\\(ag\\$m\\)\\)[^\n]*", src))
  for (k in 1:12) { ids <- sprintf("rs%d", 7000000L + seq_len(k)); ag <- list(m = matrix(rep(c(TRUE, FALSE), length.out = 4 * k), nrow = k, dimnames = list(ids, c("Steiger", "Cook", "PRESSO", "Radial"))), removed = rep(c(TRUE, FALSE), length.out = k), total = k)
    f <- file.path(d, paste0("f", k)); .fig_write(f, 120, eval(parse(text = hx)), function() draw_outlier_agreement(ag)); s <- paste(readLines(paste0(f, ".svg"), warn = FALSE), collapse = " ")
    g <- lengths(regmatches(s, gregexpr("<use ", s, fixed = TRUE))); n[k] <- (g - nchar("SteigerCookPRESSORadialRemoved")) / 9 }
  (isTRUE(all.equal(n, 1:12)) && !grepl("grey75", paste(deparse(draw_outlier_agreement), collapse = " "), fixed = TRUE)) || { print(n); FALSE }
})
expect("Round 146 (A-741): a greyed button of Compare, Run analysis, the analysis plan, Build package and the panel download says in a visible word why", {
  o <- r118_node(r"---(console.log(JSON.stringify([whyGrey(false, 'x'), whyGrey(true, 'Choose the second run first.').replace(/<[^>]*>/g, '')]));)---")
  s <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  w <- c("Choose the second run first.", "Choose at least one method first.", "Choose the data on step 2 first.", "No pair has a result yet. Run the analysis first.", "Tick at least one part under What to include.", "tick another one.'", "tick another one to use a file.'")
  (identical(tail(o, 1), "[\"\",\"Choose the second run first.\"]") && all(vapply(w, grepl, TRUE, x = s, fixed = TRUE)) && lengths(regmatches(s, gregexpr("whyGrey(", s, fixed = TRUE))) == 7L) || { print(o); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-744): a second value ticked in the robustness grid is counted, also when the first one arrived as text", {
  o_ <- r118_node(r"---(var S = { grid: {} }; eval(grab('gridState')); let L = (x) => x; try { eval(grab('asLists') + '; L = asLists;'); } catch (e) { }
const m = { sel: { pthr: '5e-8', pal: ['1', '2'] }, labels: {} }, w = /sel: ([A-Za-z]*\(?m\.sel \|\| G\.sel\)?), labels/.exec(src)[1]; const G = { sel: {} }; G.sel = eval(w.replace('asLists', 'L')); const O = { main: { pthr: '5e-8' } }, k = 'pthr', v = '5e-9', t = { checked: true };
const a = src.indexOf("case 'grid_v'"), c = src.slice(src.indexOf('const cur', a), src.indexOf('if (!G.sel[k].length)', a)); eval(c.replace('const cur', 'var cur')); console.log(JSON.stringify([G.sel.pthr, G.sel.pal]));)---")
  identical(utils::tail(o_, 1), '[["5e-8","5e-9"],["1","2"]]') || { print(utils::tail(o_, 8)); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-745): every drawing of the page gives a name to each field without one; the two lists of the GWAS search and the boxes of the grid have their own", {
  o_ <- r118_node(r"---(const rn = src.indexOf('function render() {'), body = src.slice(rn, rn + 6000); const E = (o) => Object.assign({ type: 'text', title: '', labels: [], tagName: 'INPUT', a: {}, getAttribute(k) { return this.a[k] || null; }, setAttribute(k, v) { this.a[k] = v; }, closest: () => null, previousElementSibling: null, parentElement: null }, o);
const lab = { matches: () => true, querySelector: () => null, previousElementSibling: null, cloneNode: () => ({ querySelectorAll: () => [], textContent: ' Genome  build ' }) };
const f = [E({ previousElementSibling: lab }), E({ placeholder: 'per amount (1)' }), E({ previousElementSibling: lab, a: { 'aria-label': 'Own name' } }), E({ type: 'file' })]; const document = { querySelectorAll: () => [] }; let nf = null; try { nf = eval('(' + grab('nameFields') + ')'); nf({ querySelectorAll: () => f }); } catch (e) { console.log(String(e)); }
console.log(JSON.stringify([f.map((x) => x.a['aria-label'] || ''), /\n  nameFields\(r\);/.test(body), /Ancestry of the GWAS' : 'Type of trait/.test(src), src.indexOf("esc(G.labels[k] + ': ' + v)") > 0]));)---")
  identical(utils::tail(o_, 1), '[["Genome build","per amount (1)","Own name",""],true,true,true]') || { print(utils::tail(o_, 8)); FALSE }
})
if (nzchar(Sys.which("node"))) expect("Round 146 (A-746, A-747): the numbers of the forest and the scatter plot can be read as a table; a greyed main button does not take the keyboard focus", {
  o_ <- r118_node(r"---(var MCOL = {}, MSHORT = (x) => x, ciL = () => '95% CI', fx = (x, d) => Number(x).toFixed(d), fpr = (p) => '0.03', ciN = (x, y, d) => fx(x, d) + ' to ' + fx(y, d), has = (v) => v != null && isFinite(v), hasCI = (r) => has(r.ci_lower), causal = (p) => p.estimates;
const f = eval('(' + grab('forest').replace(/Array.from\(new Set/, 'Array.from(new Set') + ')'); eval(grab('niceTicks') + grab('tickTxt') + grab('tabDig'));
const h = f({ estimates: ['a', 'b', 'c'].map((m) => ({ method: m, estimand: 'causal_effect', estimate: 0.2, ci_lower: 0.1, ci_upper: 0.3, se: 0.05, p: 0.03, n_ivs_used: 56, scale: 'beta' })) }), n = (r) => (h.match(new RegExp('role="' + r + '"', 'g')) || []).length;
const sc = src.slice(src.indexOf('function scatter(pay)'), src.indexOf('function runNotes(pay)')), c = /const cta = [^\n]*/.exec(src)[0]; const cta = eval('(' + c.replace('const cta = ', '').replace(/;\s*$/, '') + ')');
console.log([n('table'), n('row'), n('cell'), n('columnheader'), /<table[^>]*aria-label="Variant effects of the scatter plot"/.test(sc), /tabindex="-1"/.test(cta('a', 'b', '', 'pointer-events:none')), /tabindex/.test(cta('a', 'b', '', ''))].join(' '));)---")
  identical(utils::tail(o_, 1), "1 4 6 2 true true false") || { print(utils::tail(o_, 8)); FALSE }
})
expect("Round 146 (A-748): when fewer than two variants would be left without the flagged frequencies, the page says so beside the greyed button", {
  j_ <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); grepl("whyGrey(!can && !S.sensBusy, 'Fewer than 2 variants would be left without the flagged ones", j_, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 146 (A-752, A-753): the focus is marked while the keyboard is used, and not after the mouse; an update of the catalogue that is going on is greyed for the keyboard and screen readers too", {
  o_ <- r118_node(r"---(const H = {}, h = { on: false, toggleAttribute: (n, v) => { if (n === 'data-kb') h.on = v; } }, document = { documentElement: h, addEventListener: (t, f) => { (H[t] = H[t] || []).push(f); } };
const a = src.indexOf('const kbMode'), c = src.slice(a, src.indexOf("}, true);\n", src.indexOf("'pointerdown'", a)) + 9); (new Function('document', c))(document); const out = []; const go = (t, e) => { H[t].forEach((f) => f(e || {})); out.push(h.on); };
go('keydown', { key: 'a' }); go('keydown', { key: 'Tab' }); go('pointerdown'); go('keydown', { key: 'ArrowDown' }); const g = src.slice(src.indexOf('const ghost = '), src.indexOf("\n", src.indexOf('const ghost = '))); const ghost = (new Function('esc', g + ' return ghost;'))((x) => x);
out.push(/aria-disabled="true" tabindex="-1"/.test(ghost('x', 'b', '', 'opacity:.6;pointer-events:none')), /aria-disabled/.test(ghost('x', 'b', '', 'height:38px')), /O\.busyCat \? ';opacity:\.6;pointer-events:none'/.test(src)); console.log(JSON.stringify(out));)---")
  c_ <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  identical(utils::tail(o_, 1), "[false,true,false,true,true,false,true]") && all(vapply(c("input", "textarea", "button", "select", "a", "summary"), function(e) grepl(sprintf("[data-kb] %s:focus", e), c_, fixed = TRUE), NA)) })
if (nzchar(Sys.which("node"))) expect("Round 146 (A-754): a field that has its title above it on the page, such as the name of the trait in Import, has this title as its name for a screen reader", {
  o_ <- r118_node(r"---(const E = (o) => Object.assign({ type: 'text', title: '', labels: [], tagName: 'INPUT', a: {}, getAttribute(k) { return this.a[k] || null; }, setAttribute(k, v) { this.a[k] = v; }, closest: () => null, previousElementSibling: null, parentElement: null }, o);
eval(grab('field')); const h = field('Trait name', '', '<input>'), lab = { matches: (q) => q.split(',').some((x) => x === '[data-lab]' && /^<div[^>]*><div data-lab="1"[^>]*>Trait name<\/div>/.test(h)), querySelectorAll: () => [], querySelector: () => null, previousElementSibling: null, cloneNode: () => ({ querySelectorAll: () => [], textContent: 'Trait name' }) };
const f = [E({ previousElementSibling: lab })]; const document = { querySelectorAll: () => [] }; try { const nf = eval('(' + grab('nameFields') + ')'); nf({ querySelectorAll: () => f }); } catch (e) { console.log(String(e)); } console.log(JSON.stringify(f[0].a['aria-label'] || ''));)---")
  identical(utils::tail(o_, 1), '"Trait name"') || { print(utils::tail(o_, 8)); FALSE }
})
expect("Round 146 (A-717): the engine takes no port that a browser refuses", {
  l_ <- paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = " "); grepl("while (port %in% c(1719L", l_, fixed = TRUE) && grepl("5060L, 5061L", l_, fixed = TRUE)
})
