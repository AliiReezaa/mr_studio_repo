# the seeds of the page tests: invented data only
out <- commandArgs(TRUE)[2]; k <- file.path(out, "keys_cat"); dir.create(file.path(k, "studies"), recursive = TRUE); dir.create(file.path(k, "config"), recursive = TRUE)
d <- data.frame(id = c("inv-a-1", "inv-a-2", "inv-a-3", "inv-b-1", "inv-b-2", "inv-b-3"), trait = c("Invented height", "Invented height", "Invented height in women", "Invented glucose", "Invented sleep score", "Invented lung disease"),
  population = "European", sex = "Males and Females", build = "HG19/GRCh37", author = "Invented", consortium = "", category = "", subcategory = "", unit = "", note = "", pmid = "",
  ncase = c(NA, NA, NA, NA, NA, 10000), ncontrol = c(NA, NA, NA, NA, NA, 40000), sample_size = c(1e5, 2.5e5, 5e4, 1.2e5, 8e4, 5e4), nsnp = 9e6, year = c(2015, 2021, 2018, 2019, 2020, 2017), mr = 1, stringsAsFactors = FALSE)
saveRDS(list(fetched = "2027-01-01 10:00:00", data = d), file.path(k, "config", "opengwas_catalogue.rds")); cat("seed keys_cat:", nrow(d), "rows\n")
