# Builds the ready exposure lists (data/exposure_lists/exposure_lists_v1.csv) from a saved OpenGWAS catalogue, by fixed rules:
# each list is the catalogue's datasets of one ID batch or one paper, with the trait, author, year and PubMed ID as the catalogue lists them.
# Run once per list version:  Rscript make_exposure_lists.R <opengwas_catalogue.rds> <version>
# The lists are fixed files: the app never rebuilds them, so every study that uses a list version uses the same IDs.
`%||%` <- function(a, b) if (is.null(a)) b else a
args <- commandArgs(TRUE); cat_file <- args[1]; ver <- if (length(args) > 1) args[2] else "1"
x <- readRDS(cat_file); d <- x$data; fetched <- x$fetched
pre <- vapply(strsplit(d$id, "-"), function(z) paste(z[1:min(2, length(z))], collapse = "-"), "")
LISTS <- list(
  list(key = "proteins_sun2018", name = "Plasma proteins, INTERVAL (Sun et al. 2018)", group = "Proteins", rule = "ID batch prot-a", ok = pre == "prot-a"),
  list(key = "proteins_suhre2017", name = "Plasma proteins, KORA (Suhre et al. 2017)", group = "Proteins", rule = "ID batch prot-c", ok = pre == "prot-c"),
  list(key = "proteins_folkersen2017", name = "Cardiovascular proteins (Folkersen et al. 2017)", group = "Proteins", rule = "ID batch prot-b", ok = pre == "prot-b"),
  list(key = "metabolites_shin2014", name = "Blood metabolites (Shin et al. 2014)", group = "Metabolites", rule = "ID batch met-a", ok = pre == "met-a"),
  list(key = "metabolites_kettunen2016", name = "Circulating metabolites, NMR (Kettunen et al. 2016)", group = "Metabolites", rule = "ID batch met-c", ok = pre == "met-c"),
  list(key = "metabolites_ukb_nmr", name = "UK Biobank NMR metabolic biomarkers (met-d)", group = "Metabolites", rule = "ID batch met-d", ok = pre == "met-d"),
  list(key = "immune_roederer2015", name = "Immune cell traits (Roederer et al. 2015)", group = "Immune cells", rule = "ID batch met-b", ok = pre == "met-b"),
  list(key = "immune_orru2020", name = "Immune cell traits, SardiNIA (Orru et al. 2020)", group = "Immune cells", rule = "first author Orru, 2020 (PMID 32929287)", ok = grepl("^Orr", d$author %||% "") & d$year %in% 2020 & d$pmid %in% "32929287"),
  list(key = "gut_microbes_kurilshikov2021", name = "Gut microbiome taxa, MiBioGen (Kurilshikov et al. 2021)", group = "Gut microbes", rule = "first author Kurilshikov, 2021 (PMID 33462485)", ok = grepl("^Kurilshikov", d$author %||% "") & d$pmid %in% "33462485"),
  list(key = "gene_expression_eqtlgen", name = "Blood gene expression, cis-eQTLs, eQTLGen (Vosa et al. 2018; traits are Ensembl gene IDs)", group = "Other OpenGWAS batches", rule = "ID batch eqtl-a", ok = pre == "eqtl-a"),
  list(key = "brain_imaging_elliott2018", name = "UK Biobank brain imaging phenotypes (Elliott et al. 2018)", group = "Other OpenGWAS batches", rule = "ID batch ubm-a", ok = pre == "ubm-a"),
  list(key = "brain_imaging_elliott2021", name = "UK Biobank brain imaging phenotypes (Elliott et al. 2021)", group = "Other OpenGWAS batches", rule = "ID batch ubm-b", ok = pre == "ubm-b"),
  list(key = "biobank_japan", name = "BioBank Japan traits (East Asian; ID batch bbj-a)", group = "Other OpenGWAS batches", rule = "ID batch bbj-a", ok = pre == "bbj-a"))
# Left out: ukb-e (Pan-UKB, 3,793 datasets), whose trait names are empty in the catalogue, so a list could not show what each dataset measures.
rows <- do.call(rbind, lapply(LISTS, function(L) { z <- d[which(L$ok), , drop = FALSE]; z <- z[order(z$id), , drop = FALSE]
  data.frame(list_key = L$key, id = z$id, trait = z$trait, author = z$author, year = z$year, pmid = z$pmid, population = z$population, sample_size = z$sample_size, nsnp = z$nsnp, stringsAsFactors = FALSE) }))
meta <- do.call(rbind, lapply(LISTS, function(L) data.frame(list_key = L$key, list_name = L$name, group = L$group, rule = L$rule, version = ver, catalogue_fetched = fetched, n = sum(rows$list_key == L$key), stringsAsFactors = FALSE)))
dir.create(file.path("data", "exposure_lists"), recursive = TRUE, showWarnings = FALSE)
out <- file.path("data", "exposure_lists", sprintf("exposure_lists_v%s.csv", ver)); utils::write.csv(rows, out, row.names = FALSE, fileEncoding = "UTF-8", na = "")
utils::write.csv(meta, file.path("data", "exposure_lists", sprintf("exposure_lists_v%s_index.csv", ver)), row.names = FALSE, fileEncoding = "UTF-8", na = "")
cat(out, nrow(rows), "rows\n"); print(meta[, c("list_key", "n")])
