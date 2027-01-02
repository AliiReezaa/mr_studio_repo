# MR Studio user guide

MR Studio runs Mendelian randomization (MR) analyses with GWAS summary statistics on your own computer. You choose a question,
pick or import the data, and the app checks the data, offers only the methods the data can support, runs them, and builds a
publication package. Every analysis is written as an R script that you can rerun yourself.

This guide follows the seven steps of a study. For a worked example from start to finish, see the
[tutorial](TUTORIAL_LDL_CHD.md).

This guide also comes with the app and opens without internet: the ? button next to "Step n of 7" in a study opens it at that
step, and Open the user guide under Help in Settings opens it at the start. The app keeps an HTML and a PDF copy in its settings folder, made from the
guide that came with your version; this online page is the latest version.

## Contents

1. [Install](#install)
2. [The sample study](#the-sample-study)
3. [Before your first study](#before-your-first-study)
4. [The Data library](#the-data-library)
5. [A study in seven steps](#a-study-in-seven-steps)
6. [Analyses that need full summary statistics](#analyses-that-need-full-summary-statistics)
7. [Checking the results in R](#checking-the-results-in-r)
8. [Where things are kept](#where-things-are-kept)
9. [What MR Studio sends to the internet](#what-mr-studio-sends-to-the-internet)
10. [Troubleshooting](#troubleshooting)

## Install

Download the installer for your system from the project's Releases page on GitHub:

- **macOS**: the `.dmg` for Apple Silicon (M1 or later) or for Intel. Open it and drag MR Studio to Applications. The app is not yet
  signed with an Apple developer certificate, so the first time macOS refuses to open it. Open **System Settings > Privacy & Security**,
  find the message about MR Studio near the bottom and choose **Open Anyway**. This is needed only once.
- **Windows**: the `.exe` installer. If Windows SmartScreen stops it, choose **More info**, then **Run anyway**.

MR Studio includes everything it needs: R, the R packages of every method and PLINK. Nothing else has to be installed.

This guide describes MR Studio 0.9.0. The version is shown in Settings and in Run diagnostics, and is written into every report,
reproducibility capsule and STROBE-MR checklist.

## The sample study

Home has a card, Try the sample study. It makes a study that asks whether genetically predicted insomnia raises the risk of Alzheimer disease, with its
data included: the 42 insomnia instruments (UK Biobank, OpenGWAS ukb-b-3957) and their associations with Alzheimer disease (FinnGen
R5, finn-b-G6_ALZHEIMER, looked up without proxies) come with MR Studio, so no token or download is needed. The two datasets are
copied into the Data library as Sample insomnia and Sample Alzheimer disease. The study opens at the Data step with the pair and the
methods chosen, and a short note in the left panel explains each step. The run takes about two minutes.

On Results the left panel shows the installation check: the IVW estimate, its standard error, the number of variants, the MR-Egger
estimate and the weighted median are compared with TwoSampleMR on the same 38 variants (to 4 decimals). Installation check passed
means this copy of MR Studio reproduces the validated numbers. If it says the results differ, see Troubleshooting and send the
Run diagnostics from Settings with your report. You can open the sample study again at any time; each one gets its own name.

The sample data come from IEU OpenGWAS (UK Biobank via the MRC-IEU GWAS pipeline, and FinnGen release 5); their sources, terms
and the acknowledgements they ask for are listed in THIRD_PARTY_LICENSES.md, with
thanks to the participants and investigators of UK Biobank and FinnGen.

## Before your first study

Open **Settings > Data and access**.

- **OpenGWAS access token.** Needed to search and download public GWAS from OpenGWAS. It is free: sign in at api.opengwas.io and
  copy your token. MR Studio keeps it in memory only, never in a file, so you paste it again after closing the app, unless you
  choose **Remember on this computer**: then the macOS Keychain or the Windows Credential Manager keeps it.
- **OpenGWAS catalogue.** The list of every public dataset. It is downloaded once and kept on your computer, so searching is instant.
  When you refresh it, MR Studio compares the new copy with the old one. If the refresh added a dataset with the same trait and
  population as one your studies use, with a larger sample or a later year, Home lists it under **Newer datasets for your
  studies**. **Find it in the Data library** opens the OpenGWAS search for it; once it is downloaded (with the same role),
  **Set up a comparison study** makes a new study that repeats the original with the newer dataset, ready to run. The original
  study and its results do not change. After running the new study, **Compare two runs** on Results shows both side by side.
  **Dismiss** hides an alert. Nothing is listed after the first download, because there is no older copy to compare with.
- **1000 Genomes reference panel** (optional, 1.57 GB). Needed to clump on your own computer: your own GWAS files, or OpenGWAS
  downloads if you prefer local clumping. Without it, OpenGWAS downloads are clumped on the OpenGWAS server.

**Lab server.** A lab can run MR Studio on one computer and let several people use it from their browsers on the local network,
each with their own studies. The results are the same as in the desktop app. See [LAB_SERVER.md](LAB_SERVER.md) for setting it up.

**Offline mode** (also in Settings) uses only data already on your computer. The simulated demo traits are always available, so
you can try every step without a token. Offline, the instrument screen, the nearest genes and the closest population use the
answers already saved in the study and send nothing; and the lookup of flagged variants waits until you are online again. The
fonts of the window (Inter and JetBrains Mono) come with MR Studio, so it loads nothing from the web for them, online or offline.

On a screen with many saved associations, the Instrument review step opens at once and loads the associations when the screen
card is shown (a line says so meanwhile). The saved associations are kept in tables of their own inside the study, so saving a choice or
applying the PheWAS filters takes about a second even with 150,000 associations. The first time this version opens a study
saved by an earlier one, it moves the saved screens to these tables (checked, and nothing changes if the check fails). After
that, open the study only with this version or a newer one: an earlier MR Studio would show its screens as empty, and a newer
format is refused with a message to update.

## The Data library

The Data library holds the traits on your computer. Each study picks its exposures and outcomes from it.

### Downloading from OpenGWAS

Choose **Find more on OpenGWAS**, search by trait name or dataset ID, and pick a dataset.

- **Misspellings and other names.** Every word you type must appear in the dataset's trait, ID, author, consortium or note (an
  apostrophe is ignored, so "alzheimers" finds "Alzheimer's"). When fewer than 3 datasets match, two kinds of suggestion appear:
  - **Did you mean** lists trait names from the saved catalogue that are spelled like your words, with a similarity score from 0 to 1
    (shared groups of three letters) and the number of datasets. It works offline.
  - **Also known as** lists other names for the trait from the free EBI Ontology Lookup Service (EFO, with the term ID), for example
    "heart attack" gives myocardial infarction (MONDO:0005068). It needs internet and asks once you stop typing. Answers are kept on
    this computer, so the same words are not asked again. Offline, or when the service cannot be reached, only Did you mean is shown and
    the window says so.
  A suggestion only searches again with that name: nothing is chosen for you, and the analysis uses the dataset ID you pick. What you
  typed, the search that found the dataset and how you reached it (typed, spelling suggestion or other name) are saved with the dataset
  in your Data library, and a study that uses the dataset keeps them in 01_study_plan/dataset_searches.json. They are never written into
  the report, where datasets are named by trait and ID. Other languages are not supported.
  Every OpenGWAS search goes through this window, whatever the role you need (exposure, outcome, an extra exposure for multivariable MR,
  a mediator, or both directions), and **Find more on OpenGWAS** on the Data step carries your words here. The counts next to each
  suggestion use the filters set above (ancestry, type, minimum N, flagged for MR), so they match what a click shows. Only the words you
  type are sent to EBI OLS; its answers are kept in ols_synonyms.json in MR Studio's settings folder, which you can delete at any time.
- **Compare datasets.** When several datasets match, tick **Compare** on two to six of them (or choose **Compare the first 5**) to see them
  side by side: N, cases and controls, effective N, ancestry, sex, build, year, number of variants, consortium, author and unit, as the
  catalogue lists them, with signs of sample overlap with the datasets already in your Data library (the same dataset, both including
  UK Biobank, the same consortium, or the same first author and year; a consortium or author the catalogue leaves blank never counts).
  A sign that every compared dataset shares is listed once above the table. When you came from the Data step, overlap with the outcome (or
  exposure) already chosen for this study is named first, since that overlap biases a two-sample MR estimate. A trait without case
  counts shows "none (continuous trait)" when the catalogue gives a unit, otherwise "not stated in the catalogue". A suggestion from fixed rules is shaded, with its reasons. The
  rules, in order: no sign of overlap (with the other side of this study or your library); the same ancestry as most of your
  library; at least 1,000,000 variants; the larger effective sample size (shown as unknown, and ranked after every known value, when a
  case-control trait lacks its cases or controls or the kind of trait is not stated); the more recent study. When the rules cannot separate the top datasets it says so. The suggestion picks nothing: you
  choose with **Use as exposure** or **Use as outcome**. Overlap is judged from catalogue information only, so check the papers.
- **Your own files.** On import, the field **Trait as the GWAS names it** offers catalogue trait names spelled like what you type. Use one
  only if it is the same trait as in your file.

- **Use as exposure** downloads the independent instruments: the variants below the P-value threshold (5e-8 by default), with one
  variant kept per region (clumping). You choose where clumping happens:
  - **OpenGWAS, clumped live (recommended)**: the server clumps the variants for your threshold.
  - **OpenGWAS, stored clumps (fastest)**: the server sends clumps it stored in advance, which can keep a weaker variant as the lead
    of a region.
  - **This computer**: OpenGWAS sends every variant below the threshold and MR Studio clumps them with PLINK and the 1000 Genomes
    panel. You then see every candidate variant and why it was kept or removed.
- **Use as outcome** looks up the instruments of one exposure in the outcome GWAS. You choose that exposure. If an instrument is
  missing from the outcome, a proxy (a variant in strong linkage with it, r² at least 0.8 by default) is used instead. A palindromic
  proxy (A/T or C/G) is accepted only when its minor allele frequency is below 0.42 by default, so its strand can be told from the frequency.
- **Check instruments before downloading.** The window first shows **Check instruments**. It asks OpenGWAS with your settings and
  shows the result before anything is saved: for an exposure, how many independent instruments the threshold, clumping r², window
  and reference population give, their strength (F = (beta / SE)²), the variance in the exposure they explain (R²) and the overall
  F (with clumping on this computer also how many variants passed the threshold and how many clumping removed); for an outcome, how
  many of the exposure's instruments were found, directly or through a proxy. R² matters more for the power of the analysis than
  the number of instruments; for a binary exposure it is not defined on the observed scale, and the window says so. If the result
  is enough, press **Download these instruments**: the checked result is saved as it was shown, with no second request. If not,
  change a setting and check again; the download button is offered only for the settings that were checked. Every check is listed
  in the window, newest first, so you can compare them; **Use these settings** goes back to an earlier one without a new request
  (the last 6 checks are kept for an hour). Each new check is one request to OpenGWAS and counts against your allowance.

- **Complete GWAS** downloads every variant of the dataset (its GWAS-VCF file, usually 0.2 to 1.5 GB). Before it starts, MR Studio
  shows the file size, the space it needs (the download and the standard copy made from it), the free space on your disk and the
  memory needed to read it. If the disk does not have enough space, the download cannot start; if little space would be left, you
  are warned. The download continues in the background and is listed under **Complete GWAS downloads** with its progress; **Stop**
  and **Resume** continue where it stopped, also after closing the app. A complete GWAS can be an outcome for any exposure, an
  exposure (clumped on this computer), and the data of the analyses that need full summary statistics. Complete downloads count
  against your OpenGWAS allowance.

An outcome downloaded with **Use as outcome** holds only the variants of the exposure you chose. You can still pair it with any other exposure
downloaded from OpenGWAS: before the Check step MR Studio looks the outcome up again for that exposure (online, with your token). For an
exposure from another source, use the complete GWAS of the outcome or import it; a message on the Check step says so.

### Importing your own file

Choose **Import a GWAS file** and pick a text table (TSV, CSV or space separated, optionally `.gz`), or a GWAS-VCF file (`.vcf` or
`.vcf.gz`, the format of OpenGWAS and the GWAS Catalog). A VCF is read directly: you give only its name, the ancestry and the type of
trait (and the numbers of cases and controls if the file does not list them). MR Studio reads the columns,
shows what it recognised (variant ID, alleles, effect, standard error, P value, allele frequency, sample size), and asks about
anything unclear: for example whether effects are log odds ratios or odds ratios. It then saves the file in a standard layout.

When you import a file, you say whether it is:

- a set of **independent instruments** already (for example lead variants from a published table), or
- **full summary statistics**, which MR Studio clumps on your computer when it is used as an exposure (this needs rsIDs and the
  1000 Genomes panel). You set the instrument P-value threshold (5e-8 by default), r², window and panel here, at import; an
  OpenGWAS download keeps the threshold you chose when you downloaded it, and a set of independent instruments is used as it is, or
- used as an **outcome only**.

Files from other sources (for example a consortium website or a paper's supplementary table) often differ in layout. MR Studio
handles the common differences and lists every change on the **Check and save** step, before anything is saved:

- **Excel workbooks** (`.xlsx`, `.xls`): the sheet with the table is found (you can pick another), and title, note and footnote
  rows are left out.
- **Layout:** comment lines before the heading (`##`, or a heading that starts with `#`), a byte-order mark, decimal commas
  (`0,05`), and chromosome names such as `chr1` or `23`.
- **Headings:** case, spaces and punctuation do not matter, and common names are recognised (`MarkerName`, `A1`, `ALT`,
  `effect_allele`, `StdErr`, `P-value`, `Freq1`, `POS_hg38` and many others). Each match shows how sure it is; check those marked
  MEDIUM or LOW. Always check which allele the effect belongs to: the app shows your first row and asks.
- **A minor allele frequency** (`MAF`) is recognised as such and not used as the effect allele frequency.
- **-log10(P)** columns are recognised and converted.
- **A missing standard error** is derived from the effect and its P value (SE = |b| / z; Altman and Bland 2011). The P values must
  be two-sided; rounded P values give approximate standard errors.
- **Z scores only:** the effect and its standard error are derived per standard deviation of the trait from the Z score, the
  sample size and an allele frequency (Zhu et al. 2016). Not for binary traits.
- **No allele frequency:** frequencies can be taken from the 1000 Genomes panel of the file's ancestry (Settings, LD reference
  panel), matched by rsID and alleles. Palindromic variants (A/T, C/G) get no panel frequency unless the file is declared
  forward strand, because the panel cannot tell on which strand the file reported them.
- **GRCh38 positions** are converted to GRCh37 with the Ensembl chain file included in the app; variants that cannot be converted
  are dropped and counted. A file with positions but no rsIDs needs its genome build.

**Large files:** a text table is read into memory as a whole. A file of 10 million rows needs about 9 GB, one of 30 million rows about 27 GB.
MR Studio estimates this before it reads the file. It tells you when less memory is free, and it refuses a file that this computer
cannot hold. For such a file, keep only the rows you need, or use the GWAS-VCF format, which needs about half as much.

Your file is never changed. The recipe saved with the data records the file's checksum, the column mapping, your answers and every
change. For a mediator, choose **Any role (exposure, mediator or outcome)**.

### Removing datasets

Your imported and downloaded datasets can be searched, filtered to exposures or outcomes, and ticked. Choose **Remove** to see
what you are about to remove. **Remove from MR Studio only** (the first choice) keeps the folder on your computer; the dataset
comes back from **Removed from MR Studio, folders kept. Show**. **Also move the folders to the Trash** (Recycle Bin on Windows)
lists the size and the studies that used the dataset: they keep their results but cannot be run again with it until it is imported
or downloaded again. Cancel is the default. After you confirm, a notice in the bottom corner offers **Undo** for 10 seconds;
folders are moved only when it closes, and they can still be put back from the Trash.

## Studies and projects

**Studies** lists every study with its kind, exposures and outcomes, the date it was made and when it last changed. Search by
study name, exposure, outcome, kind or date, filter by kind, exposure, outcome, date made or status, and sort by last change,
newest, oldest or name.

A project is a folder in your studies folder that holds studies of any kind, for example your thesis or the studies with one
co-author. Create one with **+ New**, rename or delete it from its row (a project is deleted only when it is empty), and drag
studies onto a project to move their folders there; ticked studies move together, and **Move to** in the selection bar does the
same with the keyboard. **No project** keeps a study directly in the studies folder. A study cannot be moved while one of its
analyses runs. Studies are removed as datasets are (above), with the same two choices and 10 seconds to undo.

## A study in seven steps

Choose **All studies**, then start a new study. The left side shows the seven steps. Your progress is saved in the study folder
after every step, so you can close the app and continue later.

### 1. Question

Give the study a name and choose what you want to find out:

| Question | Analysis |
|---|---|
| Does one thing cause another? | Two-sample MR of one or more exposures on one or more outcomes |
| Which of several factors really matters? | Multivariable MR (MVMR): the direct effects of two to six related exposures on each outcome |
| Does the effect act through something else? | Mediation: the total effect split into a direct part and parts through one or more mediators |
| Which way does the effect go? | Bidirectional MR: every pair in both directions |

Below the choices, a **study design diagram** shows how the question is answered: the instruments, the exposure (or exposures), any
mediators and the outcome, unmeasured confounders, and the three instrumental-variable assumptions (A1 relevance; A2 independence and
A3 exclusion restriction, drawn as red crossed paths that are assumed absent). Bidirectional studies show both directions. It updates
as you choose the type and the datasets, and becomes Figure 1 of the report (SVG, PDF and PNG in the figures folder), with a sentence
in the Methods. The figures that follow are numbered from 2.

**Earlier studies on this question** (optional, also on the Publish step): once exposures and outcomes are chosen, MR Studio looks up
each pair by itself (each exposure with each outcome, and each mediator in both directions; at most 12 pairs; not while you work offline) in two free
sources and lists what they give, without summarising or judging it. EpiGraphDB MR-EvE gives precomputed MR estimates between
OpenGWAS datasets with the same trait names (dataset IDs, direction, estimate, SE, P, method); rows with your own datasets are shaded.
PubMed is searched for MR studies naming both traits in the title or abstract (the exact search is shown); every study found is listed (at most 500, 20 to a page)
with first author, year, journal, title and a PMID link. Only the two trait names are sent. The answers are saved in the study with the
date checked (01_study_plan/lookups), so they show again offline. After you add datasets only the new pairs are checked, and the button on the card checks again;
once all are checked, **Check again** asks the sources anew. PubMed requests are paced to its limit of 3 a second. Simulated
datasets are skipped.

The question decides which methods the study offers. Analyses planned for later versions (drug-target analyses with SMR, cis-MR and
colocalisation; MR-BMA; XMR) are not shown.

### 2. Data

Pick the exposures and outcomes from the Data library. Under each dataset a short line says what it is ready for in that role (for
example "Instruments, clumped on OpenGWAS", "Clumped here at Check", "Complete GWAS: any exposure; genome-wide methods" or "Looked up
for LDL"); a line in the warning colour means something is missing, such as the 1000 Genomes panel a dataset is clumped with. Each list
also offers "Import a file" and "Find on OpenGWAS": when you come back to the study, what you imported or downloaded is selected and
your other choices are kept. In a two-sample or bidirectional study, every exposure is paired with every
outcome. An OpenGWAS outcome download holds only the variants looked up for the exposure it was made for, so pick it once: before the
Check step MR Studio looks the same outcome up again for each other exposure that is an OpenGWAS instrument download (same proxy
settings), saves it in the Data library as "<outcome> for <exposure>" and reuses it afterwards. When you picked two downloads of the
same outcome, each exposure gets its own and the same pair is kept once. For an exposure clumped on this computer, use the outcome's
complete GWAS or an imported file. If you want different outcomes for different exposures, use one study per exposure.

**Ready exposure lists.** The exposures list also offers "Ready exposure lists": fixed lists of OpenGWAS datasets, version 1, each
chosen by one rule from the OpenGWAS catalogue as downloaded on 27 November 2026 (one batch of IDs or one paper per list): plasma
proteins (Sun et al. 2018, 3,282; Suhre et al. 2017, 1,124; Folkersen et al. 2017, 83), metabolites (Shin et al. 2014, 452; Kettunen et
al. 2016, 123; UK Biobank NMR biomarkers, 249), immune cell traits (Roederer et al. 2015, 150; Orru et al. 2020, 731), gut microbiome
taxa (Kurilshikov et al. 2021, 211) and other OpenGWAS batches: blood gene expression cis-eQTLs (eQTLGen, Vosa et al. 2018, 19,935,
named by Ensembl gene ID), UK Biobank brain imaging (Elliott et al. 2018, 3,143; 2021, 3,935) and BioBank Japan (120, East Asian).
Pan-UKB (ukb-e) is left out because the catalogue gives no trait names for it. Filter by trait or ID and tick some or all. The window counts the tests (exposures times outcomes,
twice for a bidirectional study) and gives the Bonferroni threshold; choose the correction at Methods. **Download the instruments**
then fetches each exposure's instruments with the default settings (P < 5e-8, clumped live on the OpenGWAS server at r2 0.001 within
10,000 kb, the dataset's own ancestry), one after another, with **Stop after this one**; datasets already in your Data library with the
same settings are reused, and an exposure with no instrument at P < 5e-8 is listed with the reason and skipped. The downloaded
exposures are selected for this study, and the pairs run one at a time, as every MR Studio run does. A dataset's own
problem (no instrument at P < 5e-8, too few instruments) only skips that dataset; a rejected or expired token or the request allowance
stops the downloads at once, and three connection failures in a row stop them too, saying why. The list, its version, the IDs you ticked, the IDs
actually used and those that failed (with the reason) are saved in the study (01_study_plan/exposure_list.json, one record per list),
copied into the package and named in the Methods, which also count the ticked datasets that were not used. Downloading needs a study,
your OpenGWAS token and online mode. A multivariable study takes at most 6
exposures from a list and a mediation study 1. The lists are rebuilt only for a new version (make_exposure_lists.R), never inside a study.

Multivariable studies, and the multivariable step of a mediation study, look up each instrument's effect on every exposure. With
OpenGWAS downloads MR Studio does this itself on OpenGWAS before the Check step (as TwoSampleMR's `mv_extract_exposures` does); with
imported files, every exposure must be the full summary statistics. The outcome is looked up again at all joint instruments, so the
exposure an outcome download was made for does not matter.

### 3. Check

The app checks every pair before you choose methods, and shows each result with what it means:

- **Data validation** (first card): every dataset of the study and the study as a whole, checked before every run: required columns,
  impossible values (P outside 0 to 1, allele frequencies outside 0 to 1, zero standard errors), effects, standard errors and P values
  that do not agree, odds ratios stored as effects of a binary trait, repeated variants, alleles, sample size, units, the same GWAS as
  exposure and outcome, female-only with male-only GWAS, different ancestries, unanswered overlap questions, near-collinear exposures and
  mediators that are also the exposure or the outcome. **BLOCK** stops the study until it is fixed, **REVIEW** is reported as a
  limitation, **INFO** is reported. **Show all checks** lists everything; the list is saved in `02_datasets/validation_summary.csv` and
  goes into the publication package. The result of a dataset is kept next to it and checked again when the dataset changes.
- **Instrument strength** (F statistics), and how many instruments each pair has. F = (beta / SE)^2 is given for every exposure. The
  F from the variance explained (R2 from EAF) assumes the exposure is in SD units: for another unit R2 comes from beta, SE and N,
  and for a binary exposure it is not given.
- **What happened to each instrument**: found in the outcome or not, found through a proxy, dropped because the alleles could not be
  matched or because it is palindromic with an ambiguous strand.
- **Ambiguous variants**: how many were palindromic (A/T or C/G alleles, which read the same on both DNA strands), and
  for each one whether it was kept as it was, kept after flipping the outcome strand, or dropped, and why (minor allele frequency
  above 0.42, no allele frequency in one dataset, or the two frequencies disagree). **Show the palindromic variants** opens the full
  table with the frequencies, the betas, the ratio, F and the share of the IVW weight each variant carries. The card then adds only
  what is left to say: why the strand could be trusted (forward-strand files), or what you can do when variants were dropped for a
  missing allele frequency.
- **Ancestry** of each GWAS, as OpenGWAS lists it or as you declared it.
- **Sample overlap**: whether the two GWAS share participants. This cannot be calculated from instruments alone, so you answer it
  (**Answer now**); the answer is reported in the draft text.
- **Overlap between the exposure studies** (multivariable studies and the multivariable steps of mediation): for every pair of
  exposures you answer whether their GWAS share participants, with **No, different cohorts**, **Yes, some people are in both**,
  **Yes, but do not estimate it (use 0)** or **I know the correlation** (you type the value and where it comes from). You
  cannot continue until every pair is answered. With "No" the correlation between their association estimates is 0. With "Yes, some people are in both" MR
  Studio calculates it from the complete GWAS of both exposures: the LD score regression cross-trait intercept when LDSC can run (the
  LD scores and GenomicSEM installed), otherwise the correlation of the z-scores of variants with P above 0.5 in both GWAS, corrected
  for that selection, with a standard error from a block jackknife. When a complete GWAS is missing, the window offers to download it
  from OpenGWAS (or asks you to import it), and the calculation starts by itself when both are there. The correlations are used by the
  conditional F statistics, Q_A and the methods that allow for overlap, and the draft text says how each was obtained. Studies made
  before this version keep the correlations typed then, reported as entered by hand, until the question is answered and the value
  calculated.
- **Units** and other data problems.
- **Instrument settings** (optional): variants with a minor allele frequency (MAF) below 0.01 are left out by default; 0 turns this
  filter off. In a multivariable study the instruments of all exposures are pooled and clumped together, by default at r2 0.001 within
  10,000 kb, or at the r2 and window of the exposures when all of them were clumped with the same ones. You can also use the
  instruments of one exposure only; they are not clumped again. A joint set made from OpenGWAS downloads has no MAF filter. Press
  **Apply and check again** after a change; **Use the defaults** brings the defaults back. The settings are saved with the study.

Items marked REVIEW do not stop the study. Each is reported as a limitation in the draft text. A pair with a data problem does not run.

**Instrument screen for other traits** (optional, here and in Instrument review). It looks up the instruments, a typed list of
variants (rsID or chr:pos), a gene or a region of up to 1 Mb, as PhenoScanner did, in the catalogues you tick: GWAS diseases and
traits, gene expression (eQTL), proteins (pQTL), metabolites (mQTL), DNA methylation (methQTL) or the variant annotation only. Set the
P threshold (1e-5, 5e-8, Bonferroni or your own), proxies (1000 Genomes ancestry and r2 from 0.5 to 1; needs a free LDlink token,
kept in memory for this session only) and the genome build. Sources: OpenGWAS PheWAS (needs your OpenGWAS token) and the GWAS
Catalog (no token); positions, frequencies and genes come from Ensembl and trait groups from EFO. No public source answers methQTL
queries today; the screen says so. Only rsIDs, positions, gene names or regions are sent, and every answer is saved in the study,
so a rerun does not query again (**Query the sources again** refreshes them). The variants are listed in closed groups you can open, by trait category, trait, catalogue or source (your ticks stay
when you switch); before the analysis the variants are listed and can be ticked by name, and their numbers appear in Instrument review; for an
MVMR, hits on any of its exposures count as related; hits on the
exposure or outcome or close relatives are shown apart and never counted. Tick the traits or categories that count as other
pathways, or variants one by one, name the choice and save it; save as many as you like. In Instrument review, **Compare with and
without** runs each choice as its own sensitivity analysis, one after another, and shows every method, Cochran's Q, I2GX, mean F,
the change from the primary analysis and a forest plot. Dropped variants are open purple squares in the scatter plot.
In Instrument review, **Apply PheWAS-TT and PheWAS-PVE** adds the two filters of Sutton et al. (2026) as saved choices:
PheWAS-PVE drops a variant that explains more variance in any screened trait than in the exposure (Shim 2015), and PheWAS-TT
one whose association with a screened trait is significantly stronger (one-sided Steiger test, Bonferroni over the traits;
the papers do not give the exact test, so MR Studio states its choice). Only OpenGWAS hits with beta, SE and N are compared;
you can restrict them to Neale UK Biobank round 2 (ukb-d), as in the paper. The paper found that filtering did not recover
the answer of a functional variant, so treat the result as a sensitivity analysis.

### 4. Methods

The Methods screen shows the methods of your study's question. Each card says whether the method is **Available**, needs a
**Check** (it can run, with a note to read), or is **Locked**, with the reason (for example too few instruments). Nothing is
hidden.

Some methods also have an upper limit or need more columns. Heterogeneity-penalised model averaging takes at most 16 variants, because
it weighs every subset of them. MR-cML, MRMix, CLR, PPMR, MVMR-cML and MVMR GMM need the sample sizes of all GWAS, and MRMix also needs allele frequencies. PPMR assumes one pleiotropic effect
per effect allele, so its result can change when some variants are coded for the other allele. The conditional F that MVMR GMM reports is calculated at its own final
solution; it can differ a little from the one of MVMR-IVW and from that of the R package. If you set a minimum F, the variants are
counted after it. MR Studio checks this again for each pair just before the run: a method the pair's data do not support is left out with
the reason (in the Run log, in Results and in the report), and the other methods run. Variants are never dropped to make a method fit.

**Use the standard publication set** selects the core set of a two-sample MR paper:

- inverse-variance weighted (IVW), with the Steiger direction test and leave-one-out analysis
- MR-Egger
- weighted median
- weighted mode
- simple mode

MR-PRESSO, radial MR, Cook's distance and Studentized residuals, the outlier detectors of the instrument review on Results, are ticked in a new study but are not in the set, so choosing the set
unticks them; tick them again when you want that review. (MR-Lasso is an estimation method, not an outlier detector.)

Each rests on a different assumption about pleiotropy. Add others as needed. **Customise** on a card changes its settings; the
settings are written into the script and the report. The correlations between the exposures of a multivariable model are not typed in
Customise: they come from the overlap answers on the Check screen. A new study always starts from the default settings.

A few methods use the full GWAS of both traits instead of instruments (LHC-MR, MRlap, MR-APSS, CAUSE). They run from the Results
page; see [below](#analyses-that-need-full-summary-statistics).

### 5. Run

Run analysis. Each pair is saved as soon as it finishes, so a closed laptop never loses finished work, and a resumed run gives the
same numbers as an uninterrupted one. Each method runs on its own: if one fails, the others still finish, and the activity log marks
it with a cross and says why and what to do (for example GRAPPLE needs 8 or more variants). The time left is estimated from how long
each method takes on this computer, learned from earlier runs and kept in MR Studio's settings folder (so it is remembered after
the app is closed, on macOS and Windows alike), and is corrected as each method finishes.

The run works in the background, as do the reanalyses on the Results screen (leaving variants out, outliers, ties), mediation,
bidirectional MR-cML, LD score regression and the publication package. While it runs you can open Studies, look at other studies and
open the running one again: it shows its Run screen with the progress so far. The Studies list marks it RUNNING. One study runs at a
time; when a run ends while you are looking at another study, a note says so.

### 6. Results

For each pair:

- the estimate of every method, with its confidence interval, in a table and a forest plot;
- the scatter plot of the variant effects;
- diagnostics: heterogeneity (Cochran's Q), the MR-Egger intercept, the Steiger direction test, leave-one-out;
- **Which instruments drive the result?**: outlier analyses (MR-PRESSO, radial MR) and a rerun without chosen variants;
- the analyses that need full summary statistics, if you run them.
- **More figures** (Show the figures): the forest, funnel and scatter plots of MendelianRandomization, the all-methods plot, the
  mode-estimate density, the MR-Egger and SIMEX plots and Figures 5 to 8 of mendelianrandomization, as in the publication package,
  and interactive versions of the scatter, single-variant forest, funnel, leave-one-out and radial plots (plus the scatter plot of
  MendelianRandomization). Hover a point to see the variant ID (rs number), its associations with the exposure and the outcome with
  their SEs, the exposure P, F and its share of the IVW weight. Click a point to select the variant: its values appear under the
  figures and its row is outlined in every table that lists it (click again or press Clear to drop it). The points of the
  scatter plot and the instrument Manhattan plot on the Check step can be hovered and clicked the same way. Pinch or drag a box
  to zoom, scroll with two fingers to move around while zoomed in, and double-click to reset. The package keeps the static
  figures, unchanged. A multivariable pair shows
  the multivariable scatter plot (outcome associations against the fitted values), each variant's contribution to Cochran's Q
  with the Bonferroni cut-off, the radial MVMR plots without and with correction (when the optional RMVMR package is installed) and
  the interactive scatter plot. The plots of single-exposure pairs rest on each variant's ratio estimate, which a variant does not
  have with several exposures, so they are not drawn for a multivariable pair.

**Reading the result.** Check whether the methods agree in direction and roughly in size, whether the MR-Egger intercept is close
to zero, and whether heterogeneity is large. When the methods disagree, the result depends on which pleiotropy assumption holds,
and the report says so.

**Palindromic variants** (Instrument review). The primary analysis always uses the TwoSampleMR default (action 2: the strand of a
palindromic variant is read from the allele frequencies, and one with a minor allele frequency above 0.42 is dropped). **Compare
with and without palindromic variants** runs two labelled sensitivity analyses at once, with every palindromic variant kept
(action 1) and with none (action 3), and shows a small forest plot of the IVW estimate of every set (the primary as a dashed
line; odds ratios on a log axis for a binary outcome; your confidence level) and a table of the IVW, MR-Egger and weighted median estimates, the change from the primary analysis and whether the direction or the significance changes. Under **Options** you can set another cut-off (0.30 to
0.49) and keep the palindromic variants of a dataset without allele frequencies by taking both datasets as forward strand; a
cut-off other than 0.42 must be explained in your methods. There is no 1000 Genomes alignment for a dataset without allele frequencies: a
reference panel gives how common an allele is, not which strand a study reported it on, so it cannot decide the strand. Palindromic variants are drawn as orange triangles in the scatter,
funnel and leave-one-out plots. For an MVMR the card lists where each exposure's palindromic variants are reported; the
comparison needs a univariable pair, because each exposure has its own palindromic variants and strand
decision, so one switch for the whole model could not be read.

**Compare two runs.** Below the robustness grid, Choose the runs puts two saved runs side by side: this pair and one of its
sensitivity sets (for example proxies off or outliers removed), two pairs of the study, or a pair of another study. It lists the
settings that differ, the datasets, the instruments added and removed, and every estimate of A and B with the change, plus a paired
forest plot. The change is shown without a test, because two runs that share data are not independent. Nothing is rerun or changed;
the figure (PDF, SVG, PNG) and a workbook are saved in the study folder under 06_comparisons.

**Robustness grid.** Under the figures of a single-exposure pair, Set up the grid reruns the pair's IVW analysis over the
instrument-selection choices you tick: P threshold (5e-10, 5e-8, 5e-6, or a value you type), clumping r2 (0.001, 0.01) and window (10,000 or
1,000 kb), F filter (none or 10), outcome proxies (on or off), palindromic action (1, 2 or 3) and removal of the outlier set chosen at
this step (off or on). A choice that cannot vary for the pair is shown as fixed, with the reason: for example, a dataset that holds only
its instruments cannot use a looser P threshold, and instruments made independent by their source are not clumped again. The card
shows the number of combinations (at most 96) and the expected time before you start. The combinations run one at a time in the
background, each in its own folder (05_grid) with its own data and R script and the replay check, and are saved as they finish, so Stop
keeps them and a later run continues. The main analysis stays the one you chose. The result is a specification curve (estimate and its
CI per combination, sorted, the main analysis in red, the choices underneath), with the number of combinations in the same direction
and with P below 0.05. The package has the curve as a supplementary figure, the table as the Robustness grid sheet, and sentences for
the Methods, Results and, when the direction or significance depends on the choices, the Limitations. When the main analysis changes,
the saved combinations no longer apply and run again.

### 7. Publish

Build your publication package. Choose any of:

| Item | What it is |
|---|---|
| Full report | Summary table, methods, results, figures, limitations and references |
| Figures | The study design diagram (Figure 1), then forest and scatter plots for every pair, at your journal's column width. Diagrams (study design, graphical abstract, SNP flow, instrument map, robustness grid) are drawn for two columns, at most 174 mm wide, or the width you choose if that is larger, because their text would be too small in one column |
| Supplement workbook | Estimates, settings and the instruments of every pair |
| Draft Methods, Results and Limitations | Filled with your numbers and settings, ready to edit |
| STROBE-MR checklist | All 20 items, each marked as filled from your study, partly filled, or for you to write |
| Citations | Every method and tool named in the text, checked against PubMed |
| Scripts and data tables | The R scripts, the analysis data and every result table of every pair |
| Palindromic-variant comparison | Every palindromic variant and what happened to it (sheet), the estimates with all, some and none of them, a Methods and a Results paragraph and the comparison forest plot |
| Instrument screen | Settings, every association, the variant annotation, the keep or drop decisions and the sensitivity analyses of each saved choice, with Methods, Results and Limitations text |
| Reproducibility capsule | Every pair folder with scripts, data, results and the replay check, plus the R version |

The draft text names each method and cites it. Read it, edit it, and add what only you know (for example why you chose the traits).

**Journal presets.** Under Journal preset on the Publish step, choose the journal you will submit to. A preset sets the
reference style of the report, the draft text, the HTML report and the STROBE-MR checklist (Vancouver, AMA, Nature, APA 7,
Harvard, or MR Studio's default author and year in brackets). Numbered styles count the references in the order they are first
cited. Vancouver lists up to six authors and AMA three when a paper has more than six. Journal names are written in full and
without italics. These five styles are built into MR Studio; no CSL style files are included, so a style outside these five is
not available. A preset can also set the figure width (75 to 250 mm; the figure files keep it, and the Word and PDF
reports show figures at most 160 mm wide, the page width) and resolution, and adds TIFF copies of the figures when the journal asks
for TIFF. With the
report or the draft text, the package adds `journal_check.txt`: the word counts of the drafted Methods, Results and Limitations
against the journal's limit, the number of figures and tables against its limit on display items, and the figure resolution and
formats. The built-in presets give only values read from the journal's own author page, with the page and the date it was checked
(PLOS Medicine and JAMA Network Open), plus Nature-family and Cell Press presets that set the reference style (for Cell Press,
the APA 7 author-year form, close to Cell's own) and figure widths and leave the limits for you. The abstract is not counted,
because MR Studio does not write it. STROBE-MR has one official checklist for every journal: the checklist in the package keeps
that layout, names the journal and gives its references in the journal's style. Use New preset, or Copy and edit, to keep your own presets. They are saved in `journal_presets.json`
in the MR Studio settings folder, and a preset of yours with a built-in name replaces the built-in one. Check the journal's page
before you submit, because journals change their limits and format references in their own ways. Two references by the same first author in the same year are told
apart as 2016a and 2016b, in title order (GWAS datasets after the other references), in every style.

**Plain-language summary and graphical abstract.** With the report or the draft text, the package also holds
`plain_language_summary.txt`, a short summary for patients and the press, and `figures/graphical_abstract` (PDF, SVG and PNG):
one panel with the study design, the IVW estimate of each single-exposure pair (up to eight; pairs on different scales get their
own axis) and the key checks, with how many pairs passed each. The figure's alt text is in the SVG and at the end of the summary
file. For a mediation study both also give the indirect effect through each mediator. A study with only multivariable pairs gets neither, and the package
notes say why. Both come
from fixed wording: a clear result is described as consistent with an effect and never as proof, a result without clear
evidence is never called "no effect", the checks that need review are named in plain words, and the limits of the design are
stated. The report opens with the summary and the figure. Adapt the wording with care before you share it.

**Reviewer self-check.** The card on this step checks, by fixed rules, the points reviewers of MR studies often raise: instrument
strength (F statistics), fewer than 10 instruments, sample overlap, ancestry, heterogeneity (Cochran's Q), the MR-Egger intercept and
I2GX, the Steiger direction, agreement between methods, outliers, proxies, palindromic variants, multiple testing and a power
calculation. Each check shows its status (REVIEW, NOT RUN, OK or NOT APPLICABLE), the numbers and a plain sentence you can adapt in a
reply to reviewers; the sentences state the numbers and what was done and never claim causality. The report has the same list as a
section "Reviewer self-check" and the supplement workbook as a sheet; the draft manuscript text does not include it. The ancestry
check uses the population match of each pair (grade and Fst). Multivariable pairs get two lines: one points to the Diagnostics
sheet, the other says whether the other methods agree with MVMR-IVW. When
the results change after a check, the card asks you to run it again.

**Earlier studies.** When you have checked earlier studies (step 1 or the card on this step), the report, the draft text and the
supplement workbook list them for your Discussion: a section "Earlier studies (for the Discussion)" with each PubMed study (first
author, year, title, journal, PMID) and every EpiGraphDB MR-EvE estimate of each pair (datasets, estimate, SE, P, method, direction;
those using a dataset of this study marked), and an "Earlier studies" sheet with every row, its source, link, search and date checked.
They are taken from the answers saved in the study, so the package builds offline, and they are listed as given: MR Studio draws no
conclusion from them. If you never checked, the package says so.

## Analyses that need full summary statistics

These run from a pair's Results page, in the background at low priority, after a check that enough memory is free:

| Analysis | What it adds | Needs |
|---|---|---|
| LD score regression | Heritability, genetic correlation, and the cross-trait intercept (a sign of shared participants) | Full GWAS of both traits; LD scores of their ancestry (European: 34 MB download; others computed from the panel) |
| LHC-MR | Effects in both directions with a heritable confounder | Full GWAS of both traits, both European; the LHC-MR LD files (524 MB); one hour to several days, depending on the computer; the card shows an estimate |
| MRlap | IVW corrected for weak instruments, winner's curse and sample overlap | Full GWAS of both traits; LD scores of their ancestry |
| MR-APSS | Allows for pleiotropy and sample structure, with more instruments | Full GWAS of both traits; LD scores and 1000 Genomes panel of their ancestry |
| CAUSE | Tests a causal effect against correlated pleiotropy (a shared heritable factor) | Full GWAS of both traits; 1000 Genomes panel of their ancestry |

"Full GWAS" means genome-wide summary statistics with rsIDs and sample size in the Data library: downloaded with **Complete GWAS**
from OpenGWAS, or imported (a table or a GWAS-VCF file). A pair made from OpenGWAS instrument downloads uses the complete GWAS of the
same OpenGWAS datasets when you have downloaded them: the Results page offers the downloads it needs.

**Ancestry and LD reference.** These analyses need LD from the same population as the GWAS. Both GWAS must be of one ancestry, and
its 1000 Genomes panel must be installed (Settings, LD reference panel). For European GWAS the LDSC authors' LD scores are used; for
another ancestry, the LD score regression section computes LD scores from that panel (about 30 minutes, once for this computer).
When a GWAS is labelled Mixed by OpenGWAS, or has no ancestry reported, no panel matches it: the section shows a warning, you choose
one of the installed panels (European is proposed), and the analysis runs only after you tick **I accept this and take responsibility
for it**. Your choice and the date are saved beside the result and stated in the Limitations of the draft text. LHC-MR uses its
authors' European LD files, which cannot be replaced, so it needs two European GWAS.

## Checking the results in R

Each pair has its own folder in the study, with the analysis data (`01_data`), the R scripts (`02_scripts`), the console output
and the result tables. To rerun a pair in your own R:

1. Open the pair folder and open `VERIFY_IN_R.R` in RStudio (or `MR_Studio_pair.Rproj`).
2. Click **Source**.

The script copies the pair's data and scripts into a new folder (`09_verification/run_<date and time>`), runs them in a fresh R
session and compares every number with the results MR Studio saved. Your original results are never changed. If a package is
missing, it shows the lines to install it. `README_RERUN.md` in the same folder explains the package versions. After each run MR Studio does the same check itself (the
replay check), and the report states its result.

### Checking a package from someone else

As a reviewer or co-author you can check another person's MR Studio package on the Home screen, under **Check a package from
someone else**, without a study, an account or a token. Choose the package folder, its `reproducibility_capsule.zip`, or the folder
the capsule was unpacked to, and press **Check**. MR Studio:

- checks every file against `SHA256SUMS.txt` (and the capsule against its own list): verified, changed, missing or not listed;
- reruns every pair's analysis scripts (and any robustness-grid combinations) from the saved analysis data in a temporary copy and compares each saved estimate and diagnostic
  with the rerun: verified (identical), verified (within 1e-8 relative) or not verified;
- lists the R and package versions recorded with the package and the ones on this computer (other versions can explain small
  numeric differences).

The across-pairs analyses and the figure scripts are checked by checksum only, not rerun. Checking runs the package's own R
scripts on this computer, so open packages only from people you trust; nothing is sent anywhere. A zip that holds paths outside
its own folder is refused. If a rerun fails (for example a package is missing on this computer), the last lines of its console
are shown next to each number of that pair.

Nothing is written into the folder you opened. The verification report (HTML and a workbook) is saved in MR Studio's own folder,
under `verification_reports`, and **Show the verification report** opens it. Stop ends the check after the current pair; the
pairs not rerun are reported as not verified. A package needs the reproducibility capsule, or Scripts and tables, to be rerun.

## Where things are kept

- **Studies and the Data library**: by default the `MR Studio` folder in your home folder (you can choose another in Settings). Each study is an ordinary folder that you can back
  up, share or archive. MR Studio refuses the folders of the usual cloud services (for example iCloud,
  OneDrive, Google Drive and Dropbox) and network drives, because syncing during a run can damage a study.
- **Inside a study**: `01_study_plan` (the question and settings), `02_datasets` (data prepared for the study, such as LD score inputs), `03_pairs` (one folder per
  analysis: `01_data`, `02_scripts`, `03_console`, `04_tables`, `07_replay_check`, and `08_outlier_analysis` or `09_instrument_screen` once one of these is run), `04_across_pairs`
  (analyses that combine pairs, such as mediation, MR-cML, LD score regression, MRlap and CAUSE), `05_publication` (each package you build), `05_grid` (robustness grid), `06_comparisons` (comparisons of two runs) and `archive` (earlier
  runs of a pair you ran again, and files that were changed outside MR Studio). Only `01_study_plan` and `03_pairs` are made with the study; the others appear when the analysis that uses them runs.
- **Reference data** (1000 Genomes panel, LD scores, the OpenGWAS catalogue): the app's data folder, shared by all studies.
- **Your OpenGWAS token**: in memory only, or in the macOS Keychain or the Windows Credential Manager if you chose **Remember on this computer**.

## What MR Studio sends to the internet

MR Studio has no account of its own, no usage statistics and no update check. Your data files are never uploaded. When you use an online source, it sends
only what that source needs, as listed here. Each source also sees the internet address of your computer, as every website does. Your name, the name of
your computer and your folders are not part of any request. With **Offline mode** on (Settings), MR Studio sends nothing to the internet.

| Source | When | What is sent |
|---|---|---|
| OpenGWAS, api.opengwas.io | You update the catalogue, choose OpenGWAS datasets, download variants, clump on the server, look up traits of variants or test the token | Dataset IDs, variant names (rsIDs), the limits you set, and your OpenGWAS token. The token is sent to no other address |
| The file store named by OpenGWAS | You download a complete GWAS | A download link that is valid for a short time; it is not saved |
| Ensembl, rest.ensembl.org and grch37.rest.ensembl.org | Nearest genes, closest population, instrument screen (also to convert a region between GRCh37 and GRCh38), lookup of flagged variants | rsIDs, positions, regions and gene names |
| EBI, www.ebi.ac.uk | Other names for a trait, by itself when a search in the OpenGWAS window finds few datasets; GWAS Catalog in the instrument screen | The words you typed; rsIDs or a region |
| LDlink, ldlink.nih.gov | The instrument screen, only if you ask for proxies | rsIDs, the population and your LDlink token, which this service wants inside the web address |
| EpiGraphDB, api.epigraphdb.org, and PubMed, eutils.ncbi.nlm.nih.gov | Earlier studies, by itself once an exposure and an outcome are chosen; PubMed also when a package is built, for the references of your datasets | Names of your exposure and outcome; PubMed numbers |
| fileserve.mrcieu.ac.uk | You download the 1000 Genomes panel | Nothing but the request. The address has no encryption; the file is compared with a fixed checksum |
| Zenodo, zenodo.org | You download the LD scores, or compute your own | Nothing but the request |
| Google Drive, drive.usercontent.google.com | You download the LHC-MR LD files of the authors | Nothing but the request |
| CRAN, cloud.r-project.org | Only if you run VERIFY_IN_R.R in your own R and packages are missing | Nothing but the request |

Links that you click, for example to PubMed, open in your browser.

## Troubleshooting

| What you see | What to do |
|---|---|
| "No token yet" or "token expired" | Paste a new token in Settings > Data and access (api.opengwas.io; tokens expire after a while). |
| An outcome "cannot be paired" with an exposure | It was downloaded for the variants of another exposure, and this exposure is not an OpenGWAS download, so MR Studio cannot look it up again. Use the complete GWAS of the outcome or import it. |
| A method is locked | The card gives the reason, for example too few instruments for that method. |
| A pair finished with some methods failed | The activity log names each failed method and its error; the others are saved. |
| Clumping on this computer is not offered | Install the 1000 Genomes panel in Settings > Data and access. |
| "Not enough free space" before a complete GWAS download | Free space on the disk shown, or choose another folder for studies and the Data library in Settings. |
| A complete GWAS download stopped | Choose **Resume** under Complete GWAS downloads; it continues where it stopped and asks OpenGWAS for a new link. |
| Slow or failing OpenGWAS requests | OpenGWAS may be busy. Try again later; finished downloads are kept. |

Each method's reference, and how MR Studio was checked against it, is listed in `validation/README.md`.
