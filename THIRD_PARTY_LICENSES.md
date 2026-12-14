# Third-party components and their licences

MR Studio's own code (the R engine in `prototype/engine`, the interface, the analysis contracts and the desktop shell) is released
under the MIT licence (`LICENSE`). The installer also bundles R, R packages and PLINK. Each of these is a separate program under its
own licence, unchanged except where noted. They are listed below with the versions or commits that the build pipeline pins
(`.github/workflows/prototype.yml`, `prototype/ci/runtime.yml`). The licence text of each package is installed with it, in its
folder inside the bundled R library. The exact versions in each installer, including the packages that these depend on, are
recorded by the pipeline in `runtime-lock-<system>.txt`.

Licences are given as each package's `DESCRIPTION` file states them. "GPL-2 | GPL-3" means the user may choose either version.

## Runtime and tools

| Component | Version | Licence | Source |
|---|---|---|---|
| R | 4.5 (conda-forge) | GPL-2 \| GPL-3 | r-project.org |
| PLINK | 1.9, official build of 2026-09-27 (checked by SHA-256) | GPL-3 | cog-genomics.org/plink |
| Tauri (desktop shell) and its Rust crates | see `Cargo.lock` | MIT or Apache-2.0 (Tauri); each crate states its own, and the build fails if one is under GPL, LGPL or AGPL only (`prototype/ci/check_crate_licences.py`) | tauri.app |

## Source code of the bundled components

Each installer is published with the source of every GPL, LGPL or MPL component it contains, as one archive on the same release page:
`MR-Studio-sources-<system>.tar.gz` (for example `MR-Studio-sources-windows-x64.tar.gz` next to `MR-Studio-windows-x64.exe`), with
its SHA-256 in `MR-Studio-sources-<system>.tar.gz.sha256`. The build pipeline makes it from the very sources it builds from
(`prototype/ci/collect_sources.py`, step "Collect the corresponding source of the GPL and LGPL components" of
`.github/workflows/prototype.yml`). It holds:

- `conda/<package>-<version>/`: for every conda-forge package left in the bundled runtime whose licence is GPL, LGPL or MPL (R
  itself, the R packages from conda-forge such as data.table, libraries such as libgfortran): the upstream source it was built from, checked against the
  SHA-256 in its recipe, and the recipe itself (build scripts and patches);
- `pinned/`: the R packages installed from pinned GitHub commits, as installed (mr.raps as modified, with `patch_mrraps.py`);
- `downloaded/`: the CRAN and GitHub source files the build downloads and checks by SHA-256 (simex, mrclust, gsmr2, MVMR, RMVMR,
  GRAPPLE, haploR, PPMR, simsalapar, mixtools and their pinned imports);
- `plink/`: the PLINK 1.9 source of the bundled build (chrchang/plink-ng, commit 665f8a6, "1.9.0", 27 September 2026; the build
  checks that the bundled program reports PLINK v1.9.0 of 27 Sep 2026);
- `INDEX.tsv`: every component with its licence, origin and the SHA-256 of its source.

The source of a component can also be taken from its origin listed in the tables above, at the version or commit given there.

## Modified components

- **mr.raps** (GPL-3) is modified. On 17 November 2026 (Round 38), `prototype/ci/patch_mrraps.py` removed `rsnps` from Imports and
  Remotes in its `DESCRIPTION` and `import(rsnps)` from its `NAMESPACE`, before it is installed. Why: rsnps serves only the optional
  online annotation of `mr.raps.scatterplot` (it queries NCBI), which MR Studio never calls, and rsnps cannot be installed on Apple
  silicon (its dependency RJSONIO has no osx-arm64 build on conda-forge). The estimator code is unchanged. The installed package
  carries this notice (`DESCRIPTION` field `Modification` and `MODIFIED_BY_MR_STUDIO.txt` in its folder), and the modified source
  is in `pinned/mrraps` of the source archive.

## Fonts of the interface

The two typefaces of the interface are bundled in `prototype/engine/ui/fonts`, unchanged, so the window loads no font from the web.
`SOURCES.md` there gives the source address and the SHA-256 of each file; the licence texts are next to them.

| Font | Version | Licence | Source |
|---|---|---|---|
| Inter | 4.001 (git 66647c0bb), as Google Fonts release v21 (variable woff2, 7 character subsets) | SIL Open Font License 1.1 (`Inter-OFL.txt`) | github.com/rsms/inter, served by fonts.google.com |
| JetBrains Mono | 2.211, as Google Fonts release v24 (variable woff2, 6 character subsets) | SIL Open Font License 1.1 (`JetBrainsMono-OFL.txt`) | github.com/JetBrains/JetBrainsMono, served by fonts.google.com |

## R packages that MR Studio calls for its methods

| Package | Version or commit | Licence | Source |
|---|---|---|---|
| TwoSampleMR | commit 5e93ee7 | MIT | GitHub MRCIEU/TwoSampleMR |
| MendelianRandomization | 0.10.0 | GPL-2 \| GPL-3 | CRAN |
| MRMix | commit 56afdb2 | GPL-2 | GitHub gqi/MRMix |
| MRPRESSO | commit 3e3c92d | GPL-3 | GitHub rondolab/MR-PRESSO |
| RadialMR | commit 7ca35c0 | GPL-3 | GitHub WSpiller/RadialMR |
| mr.raps | commit dd79b5b, **modified** (rsnps import removed; see "Modified components" below) | GPL-3 | GitHub qingyuanzhao/mr.raps |
| simex | 1.8 (CRAN source, checked by SHA-256) | GPL-3 | CRAN |
| GenomicSEM | commit da95d43 | GPL-3 | GitHub GenomicSEM/GenomicSEM |
| simsalapar | 1.0-13 (CRAN source, checked by SHA-256) | GPL-2 \| GPL-3 | CRAN |
| MRcML | commit 58a3481 | MIT | GitHub xue-hr/MRcML |
| MRCD | commit 11ca095 | MIT | GitHub xue-hr/MRCD |
| BiDirectCausal | commit b463ff1 | MIT | GitHub xue-hr/BiDirectCausal |
| lhcMR | commit aee7f34 | MIT | GitHub LizaDarrous/lhcMR |
| mixtools | 2.0.0.1 | GPL (>= 2) | CRAN |
| MRlap | commit 660f026 | GPL-2 | GitHub n-mounier/MRlap |
| MRAPSS | commit 85c18ea | MIT (the repository's `LICENSE` file; its `DESCRIPTION` licence field is left unfilled) | GitHub YangLabHKUST/MR-APSS |
| cause | commit 6257e6c (compiled; where a system cannot build it, the app says CAUSE is not installed) | GPL (>= 2) | GitHub jean997/cause |
| gsmr2 | commit e7953cc (checked by SHA-256) | GPL (>= 2) | GitHub JianYang-Lab/gsmr2 |
| mrclust | commit 039ed85 (checked by SHA-256) | GPL-3 | GitHub cnfoley/mrclust |
| GRAPPLE | 0.2.2, commit 317e837 (optional; checked by SHA-256) | GPL (>= 2) | GitHub jingshuw/GRAPPLE |
| haploR | 4.0.7 (CRAN archive; needed by GRAPPLE; checked by SHA-256) | GPL-3 | CRAN |
| PPMR | 1.0.1 (optional; checked by SHA-256) | GPL-3 | CRAN |
| MVMR | 0.4.9, tag v0.4.9 (optional; needed by RMVMR; checked by SHA-256) | GPL-3 | GitHub WSpiller/MVMR |
| RMVMR | 0.4.7, tag v0.4.7 (optional; radial MVMR figures; checked by SHA-256) | GPL-2 | GitHub WSpiller/RMVMR |
| loo | 2.8.0 (pinned for cause, see `prototype/ci/runtime.yml`) | GPL (>= 3) | CRAN |
| boot | 1.3-32 | Unlimited | CRAN |
| ieugwasr | conda-forge | MIT | CRAN |

## Other R packages in the bundled runtime

| Licence | Packages |
|---|---|
| MIT | cli, curl (asynchronous EBI OLS lookups), dplyr, httr (web requests), mixsqp, purrr, ggplot2, gtable, jsonlite, later, magrittr, mgsub (1.7.3), nanoparquet, plotly, readr, readxl (Excel import) and its imports cellranger and rematch, scales, stringr, tidyr |
| GPL-2 | cowplot, doParallel, glmnet, kernlab, numDeriv |
| GPL-3 | gdata, ggnewscale, rmarkdown, rslurm, shiny, splitstackshape, ggrepel |
| GPL (>= 2) | digest, expm, gridExtra, httpuv, lattice, lavaan, nortest, pbapply, psych, Rcpp, rootSolve, sfsmisc |
| GPL (>= 3) | ashr, pracma, RcppParallel |
| GPL (any version) | gridBase, knitr, segmented |
| GPL-2 \| GPL-3 | e1071, MASS, png |
| LGPL (>= 2) or (>= 2.1) | DBI, R.utils, RSQLite, survival |
| MPL-2.0 | data.table |
| Apache-2.0 | foreach, iterators |
| BSD-3-Clause | colorspace |
| Artistic-2.0 | intervals, matrixStats |

## Reference data in the installer

- **GRCh38 to GRCh37 chain file** (`prototype/engine/data/liftover/GRCh38_to_GRCh37.chain.gz`, 114 KB): Ensembl assembly mapping
  (ftp.ensembl.org/pub/assembly_mapping/homo_sapiens/), kept to chromosomes 1 to 22, X, Y and MT. Ensembl data are available without
  restriction on use. Used to convert positions of imported GRCh38 files; checked by SHA-256 in `liftover_core.R`.
- **Ready exposure lists, version 1** (`prototype/engine/data/exposure_lists/exposure_lists_v1.csv` and `_index.csv`, 3.8 MB): 13
  lists of OpenGWAS dataset IDs with the trait, first author, year, PubMed ID, population, sample size and number of variants as the
  OpenGWAS catalogue (gwas-api.mrcieu.ac.uk) listed them on 27 November 2026, chosen by one rule per list (an ID batch or one paper; the
  rule is in the index). They hold catalogue metadata only, no GWAS results; the OpenGWAS terms of use apply, and each dataset's own
  paper should be cited. Built by `prototype/engine/make_exposure_lists.R`; checked by SHA-256 in `opengwas_core.R` (`EXPOSURE_LISTS`).

- **Sample study data** (`prototype/engine/sample/`, 36 KB): two extracts downloaded from IEU OpenGWAS on 13 December 2026 and
  copied into the Data library by Try the sample study. Sample insomnia: the 42 independent instruments (P below 5e-8, clumped on
  OpenGWAS) of Sleeplessness / insomnia, ukb-b-3957 (UK Biobank, MRC-IEU GWAS pipeline, Elsworth 2018). Sample Alzheimer disease:
  the associations of those variants with Alzheimer disease, finn-b-G6_ALZHEIMER (FinnGen release 5), looked up without proxies.
  OpenGWAS data are provided for research under the OpenGWAS terms (opengwas.io/policies/eula), which ask users to cite OpenGWAS
  (Elsworth et al., bioRxiv 2020, doi 10.1101/2020.08.10.244293; Hemani et al., eLife 2018;7:e34408) and each dataset's source.
  FinnGen states that its public results may be freely used by the scientific community and asks for this acknowledgement: We want
  to acknowledge the participants and investigators of the FinnGen study (Kurki et al., Nature 2023;613:508-518, doi
  10.1038/s41586-022-05473-8). UK Biobank: this research used summary statistics derived from the UK Biobank Resource. No licence
  name is stated by either source.

## Web sources queried on request (nothing bundled)

- **EpiGraphDB MR-EvE** (api.epigraphdb.org/mr) and **NCBI PubMed** (E-utilities, eutils.ncbi.nlm.nih.gov): asked only when the user
  presses Check earlier studies, with the two trait names of each pair; the answers are kept in the study with the access date. Their
  own terms of use apply; cite EpiGraphDB (Liu et al. 2021, Bioinformatics) and the MR-EvE resource (Hemani et al. 2017, bioRxiv) when its
  estimates are used, and each PubMed article by its own citation.

## Not bundled

- **BWMR** (Zhao et al. 2020): its repository states no licence, so it may not be redistributed. MR Studio runs its own implementation
  of the published algorithm instead (MIT, part of MR Studio), validated against the package in `validation/zhao2020_bwmr`.
- **Reference data** (1000 Genomes European LD panel, the LDSC authors' LD scores, OpenGWAS summary statistics) are not in the
  installer. MR Studio downloads them on request from their original sources, under those sources' terms, and checks each file.
