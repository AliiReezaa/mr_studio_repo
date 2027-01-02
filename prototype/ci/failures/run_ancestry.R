# UNTESTED draft, never run. Exposure and outcome from different populations, and palindromic variants near 50%.
#   Rscript --vanilla run_ancestry.R ENGINE_DIR WORK
# 100 invented instruments, true effect 0.3, no LD and no connection:
#   60 ordinary variants (A/G), 30% in the exposure GWAS, 45% in the outcome GWAS
#   10 palindromic (A/T), 30% and 32%: can be aligned
#   10 palindromic, 41% and 41%: just below the limit of 42%, kept
#   10 palindromic, 43% and 43%: above it, left out
#   10 palindromic, 35% and 65%, both files on the same strand: in two populations a real difference, but the rule by frequency takes it for the
#      other strand and turns the effect. The app cannot know; it must name these variants as turned, and say that the ancestries differ.
# The expected IVW estimates are calculated here from the same numbers, with the rule written again in this file.
# Expected number of comparisons: 14
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(2L, "run_ancestry.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2]); source(file.path(here, "p8pairs.R")); set.seed(20270101)
g <- rep(c("plain", "near30", "near41", "near43", "other"), c(60, 10, 10, 10, 10)); n <- length(g); bx <- round(stats::runif(n, .05, .1) * sample(c(-1, 1), n, TRUE), 6); by <- round(.3 * bx + stats::rnorm(n, 0, .006), 6)
fx <- c(plain = .30, near30 = .30, near41 = .41, near43 = .43, other = .35)[g]; fy <- c(plain = .45, near30 = .32, near41 = .41, near43 = .43, other = .65)[g]; snp <- sprintf("rs%d", 800000000 + seq_len(n))
make_csv <- function(b, s, f, N, name) { p <- file.path(a[2], name); utils::write.csv(data.frame(SNP = snp, effect_allele = "A", other_allele = ifelse(g == "plain", "G", "T"), eaf = unname(f), beta = b, se = s, p = signif(2 * stats::pnorm(-abs(b / s)), 6), N = N), p, row.names = FALSE, quote = FALSE); p }
fX <- make_csv(bx, .005, fx, 100000, "exposure.csv"); fY <- make_csv(by, .006, fy, 80000, "outcome.csv")
imp <- function(f, name, role, anc) invisible(p8_import(f, p8_facts(name, role, if (role == "exposure") "yes" else "no", ancestry = anc), E$root))
imp(fX, "X EUR", "exposure", "EUR"); imp(fX, "X EAS", "exposure", "EAS"); imp(fX, "X mixed", "exposure", "Mixed"); imp(fY, "Y EAS", "outcome", "EAS"); imp(fY, "Y EUR", "outcome", "EUR")
P <- pair_input("lib:X EUR", "lib:Y EAS"); d <- P$input$data; w <- function(k) d[match(snp[g == k], d$variant_id), ]; T <- P$ledger$pal_table; what <- vapply(T, function(z) z$what, ""); names(what) <- vapply(T, function(z) z$id, "")
near("variants kept", sum(d$mr_keep), 90, 0); ok("ordinary variants are never turned, whatever their frequency", all(w("plain")$mr_keep) && all(w("plain")$harmonise_action == "aligned")); ok("43%: left out, and the reason is the frequency", !any(w("near43")$mr_keep) && all(what[snp[g == "near43"]] == "drop_maf"), paste(unique(what), collapse = " "))
ok("30% and 41%: kept as they are", all(what[snp[g %in% c("near30", "near41")]] == "kept_aligned"), paste(unique(what), collapse = " ")); ok("35% against 65%: the list names all ten as turned", all(what[snp[g == "other"]] == "kept_flipped"), paste(unique(what), collapse = " "))
k <- g != "near43"; s <- ifelse(g == "other", -1, 1); rule <- p8_ivw(bx[k], (s * by)[k], rep(.006, sum(k))); r <- p8_method("ivw_mre", P$input); near("IVW with the turned variants", r$estimate, rule[1], 1e-8); near("its standard error", r$se, rule[2], 1e-8)
Q <- pair_input("lib:X EUR", "lib:Y EAS", action = 3L); j <- g == "plain"; plain <- p8_ivw(bx[j], by[j], rep(.006, sum(j))); r3 <- p8_method("ivw_mre", Q$input); near("IVW without palindromic variants", r3$estimate, plain[1], 1e-8); near("it finds the true effect", r3$estimate, .3, 3 * r3$se)
h <- studio_new("Ancestry"); v <- function(x, y) { z <- study_validate(h, list(list(ex = paste0("lib:", x), out = paste0("lib:", y))), E$root); z[z$code == "G28", , drop = FALSE] }; z <- v("X EUR", "Y EAS")
ok("the self-check says that the ancestries differ and names both", nrow(z) == 1L && z$level == "REVIEW" && grepl("EUR", z$found) && grepl("EAS", z$found), paste(z$found, collapse = " ")); ok("no such line for one ancestry", nrow(v("X EUR", "Y EUR")) == 0L); DBI::dbDisconnect(h$con)
ok("LD panel: the one of the exposure (EUR)", identical(as.character(P$input$ld_pop), "EUR"), P$input$ld_pop); ok("LD panel: the one of the exposure (EAS)", identical(as.character(pair_input("lib:X EAS", "lib:Y EUR")$input$ld_pop), "EAS")); ok("LD panel: the one of the outcome when the exposure is mixed", identical(as.character(pair_input("lib:X mixed", "lib:Y EAS")$input$ld_pop), "EAS"))
p8_end(14L)
