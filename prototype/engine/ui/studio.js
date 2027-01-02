// MR Studio front-end. Ported from the frozen design (UI package, 10 screens, 6 themes; Sage and Peach added 2026-11-05) plus the screens added in the same style.
// All numbers shown come from the engine; nothing here is sample data except the clearly labelled demo traits.
(function () {
'use strict';
const THEMES = {
  aurora:   { bg: '#0B0F14', panel: '#121821', panel2: '#18212C', line: '#243142', text: '#E8EEF5', mute: '#93A3B6', accent: '#5EE6C2', accentInk: '#04261E', warn: '#F5B54A' },
  paper:    { bg: '#F5F3EE', panel: '#FFFFFF', panel2: '#F1EEE7', line: '#E3DFD4', text: '#16181D', mute: '#666A73', accent: '#4338CA', accentInk: '#FFFFFF', warn: '#A64B07' },
  graphite: { bg: '#131314', panel: '#1C1C1E', panel2: '#252528', line: '#34343A', text: '#F2F2F3', mute: '#A0A0A9', accent: '#FF8A3D', accentInk: '#2A1000', warn: '#F5C04A' },
  ocean:    { bg: '#08121F', panel: '#0D1B2E', panel2: '#132640', line: '#1F3858', text: '#E6F0FB', mute: '#8DA7C4', accent: '#4FB4FF', accentInk: '#03203A', warn: '#F2B84B' },
  rose:     { bg: '#FBF4F5', panel: '#FFFFFF', panel2: '#F6E9EC', line: '#EBD7DC', text: '#2A1B22', mute: '#745A64', accent: '#B83A6B', accentInk: '#FFFFFF', warn: '#97500A' },
  lilac:    { bg: '#F7F4FC', panel: '#FFFFFF', panel2: '#EEE8F8', line: '#DDD3EE', text: '#221B33', mute: '#625780', accent: '#7B4FD6', accentInk: '#FFFFFF', warn: '#8F4E00' },
  // Sage and Peach from theme_options.html. Accents 3% darker than the mock-up (#2F7A5A, #C2410C) so accent text passes 4.5:1 on panel2;
  // warn colours added (the mock-up had none), chosen to stay distinct from the accent and above 4.5:1 on every background.
  sage:     { bg: '#F3F6F1', panel: '#FFFFFF', panel2: '#E8EFE5', line: '#D4DFD0', text: '#1C2A21', mute: '#526658', accent: '#2E7657', accentInk: '#FFFFFF', warn: '#8A4B00' },
  peach:    { bg: '#FFF6F0', panel: '#FFFFFF', panel2: '#FCE9DD', line: '#F2D6C5', text: '#2E1F18', mute: '#775B4D', accent: '#BC3F0C', accentInk: '#FFFFFF', warn: '#9F1239' }
};
const THEME_NAMES = { aurora: ['Aurora', 'Dark, mint accent'], graphite: ['Graphite', 'Dark, amber accent'], ocean: ['Ocean', 'Dark, sky accent'], paper: ['Paper', 'Light, indigo accent'], rose: ['Rosé', 'Light, raspberry accent'], lilac: ['Lilac', 'Light, violet accent'], sage: ['Sage', 'Light, forest green accent'], peach: ['Peach', 'Light, burnt orange accent'] };
const THEME_GROUPS = [['Dark', ['aurora', 'graphite', 'ocean']], ['Light', ['paper', 'rose', 'lilac', 'sage', 'peach']]];
const IC = {
  home: 'M4 11l8-7 8 7v9a1 1 0 0 1-1 1h-4v-6H9v6H5a1 1 0 0 1-1-1v-9z', studies: 'M4 5h16M4 12h16M4 19h10',
  library: 'M4 6c0-1.7 3.6-3 8-3s8 1.3 8 3-3.6 3-8 3-8-1.3-8-3zM4 6v6c0 1.7 3.6 3 8 3s8-1.3 8-3V6M4 12v6c0 1.7 3.6 3 8 3s8-1.3 8-3v-6',
  settings: 'M12 15a3 3 0 1 0 0-6 3 3 0 0 0 0 6zM19 12a7 7 0 0 0-.1-1.2l2-1.5-2-3.5-2.3.9a7 7 0 0 0-2-1.2L14 3h-4l-.6 2.5a7 7 0 0 0-2 1.2l-2.3-.9-2 3.5 2 1.5A7 7 0 0 0 5 12c0 .4 0 .8.1 1.2l-2 1.5 2 3.5 2.3-.9a7 7 0 0 0 2 1.2L10 21h4l.6-2.5a7 7 0 0 0 2-1.2l2.3.9 2-3.5-2-1.5c.1-.4.1-.8.1-1.2z',
  question: 'M9 3h6M10 3v6l-5 9a2 2 0 0 0 2 3h10a2 2 0 0 0 2-3l-5-9V3', data: 'M4 6c0-1.7 3.6-3 8-3s8 1.3 8 3-3.6 3-8 3-8-1.3-8-3zM4 6v6c0 1.7 3.6 3 8 3s8-1.3 8-3V6M4 12v6c0 1.7 3.6 3 8 3s8-1.3 8-3v-6',
  methods: 'M6 3v12M18 9a3 3 0 1 0 0-6 3 3 0 0 0 0 6zM6 21a3 3 0 1 0 0-6 3 3 0 0 0 0 6zM18 9c0 6-12 3-12 6', check: 'M12 3l8 3v6c0 5-3.5 8-8 9-4.5-1-8-4-8-9V6l8-3zM9 12l2 2 4-4',
  run: 'M7 4l13 8-13 8V4z', results: 'M4 20V4M4 20h16M8 16v-5M12 16V8M16 16v-3', export: 'M7 3h7l5 5v13H7V3zM14 3v5h5',
  arrow: 'M5 12h14M13 6l6 6-6 6', tick: 'M5 12l5 5 9-10', plus: 'M12 5v14M5 12h14', info: 'M12 8v5M12 16h.01', search: 'M20 20l-3.5-3.5', back: 'M19 12H5M11 6l-6 6 6 6'
};
// Check comes before Methods (2026-11-05): quality control of the data and instruments decides which methods can run.
const STEPS = [['Question', 'question'], ['Data', 'data'], ['Check', 'check'], ['Methods', 'methods'], ['Run', 'run'], ['Results', 'results'], ['Publish', 'export']];
const KINDS = [['basic', 'Does one thing cause another?', 'Classic two-sample analysis of one or more exposures on one or more outcomes.', 'EXPOSURE → OUTCOME', true],
  ['multi', 'Which of several factors really matters?', 'Multivariable analysis that separates the direct effects of two to six related exposures on each outcome.', 'MULTIVARIABLE', true],
  ['mediation', 'Does the effect act through something else?', 'Splits the total effect of one exposure on one outcome into a direct part and parts through one or more mediators (two-step MR and multivariable MR).', 'MEDIATION', true],
  ['drug', 'Is this gene or protein a drug target?', 'Gene-region analysis with colocalisation, using expression or protein levels.', 'DRUG TARGET', false],
  ['bidir', 'Which way does the effect go?', 'Runs every pair in both directions: each exposure on each outcome and each outcome on each exposure, and adds bidirectional MR-cML. With the complete GWAS of both traits, LD score regression on the Results page gives their genetic correlation.', 'BIDIRECTIONAL', true]];
// Methods the engine can run today (contracts D4: a method is enabled only with a parameter schema, a script emitter and a replay test).
const METHODS = [
  { id: 'mvivw', name: 'MVMR-IVW', family: 'Multivariable', built: true, min: 3, speed: 'instant', short: 'MVMR-IVW', mv: true },
  { id: 'mvegger', name: 'MVMR-Egger', family: 'Multivariable, pleiotropy-robust', built: true, min: 4, speed: 'instant', short: 'MVMR-Egger', mv: true },
  { id: 'mvmedian', name: 'MVMR median', family: 'Multivariable, pleiotropy-robust', built: true, min: 4, speed: 'seconds', short: 'MVMR median', mv: true },
  { id: 'mvlasso', name: 'MVMR-Lasso', family: 'Multivariable, pleiotropy-robust', built: true, min: 4, speed: 'instant', short: 'MVMR-Lasso', mv: true },
  { id: 'mvcml', name: 'MVMR-cML', family: 'Multivariable, pleiotropy-robust', built: true, min: 4, needsN: true, speed: 'seconds', short: 'MVMR-cML', mv: true },
  { id: 'mvgrapple', name: 'MVMR GRAPPLE', family: 'Multivariable, weak-instrument robust', built: true, min: 8, speed: 'seconds', short: 'MVMR GRAPPLE', mv: true },
  { id: 'mvivwme', name: 'MVMR-IVW (measurement error)', family: 'Multivariable', built: true, min: 3, speed: 'instant', short: 'MVMR-IVW (ME)', mv: true },
  { id: 'mvgmm', name: 'MVMR GMM', family: 'Multivariable, weak-instrument robust', built: true, min: 4, needsN: true, speed: 'instant', short: 'MVMR GMM', mv: true },
  { id: 'mvqhet', name: 'MVMR Q-minimisation', family: 'Multivariable, weak-instrument-robust', built: true, min: 4, speed: 'seconds', short: 'MVMR Q-min', mv: true },
  { id: 'ivw_mre', name: 'Inverse-variance weighted', family: 'Core estimator', built: true, min: 2, speed: 'instant', short: 'IVW' },
  { id: 'divw', name: 'Debiased IVW', family: 'Weak-instrument robust', built: true, min: 2, speed: 'instant', short: 'dIVW' },
  { id: 'bwmr', name: 'BWMR', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'BWMR' },
  { id: 'grip', name: 'MR-GRIP', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-GRIP' },
  { id: 'ivw_steiger', name: 'IVW after Steiger filtering', family: 'Sensitivity (instrument filtering)', built: true, min: 3, speed: 'instant', short: 'IVW (Steiger-filtered)' },
  { id: 'mrmix', name: 'MRMix', family: 'Pleiotropy-robust', built: true, min: 3, needsN: true, needsEaf: true, speed: 'seconds', short: 'MRMix' },
  { id: 'egger_boot', name: 'MR-Egger (bootstrap)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Egger boot' },
  { id: 'pwm', name: 'Penalised weighted median', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Pen. WM' },
  { id: 'smode_nome', name: 'Simple mode (NOME)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Simple mode NOME' },
  { id: 'wmode_nome', name: 'Weighted mode (NOME)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Weighted mode NOME' },
  { id: 'rucker', name: 'Rucker model selection', family: 'Diagnostic', built: true, min: 5, speed: 'seconds', short: 'Rucker' },
  { id: 'sign', name: 'Sign concordance test', family: 'Diagnostic', built: true, min: 6, speed: 'instant', short: 'Sign test' },
  { id: 'pivw', name: 'Penalised IVW', family: 'Weak-instrument robust', built: true, min: 3, speed: 'seconds', short: 'pIVW' },
  { id: 'grapple', name: 'GRAPPLE', family: 'Weak-instrument robust', built: true, min: 8, speed: 'seconds', short: 'GRAPPLE' },
  { id: 'ppmr', name: 'PPMR (correlated instruments)', family: 'Pleiotropy-robust', built: true, min: 3, needsN: true, speed: 'seconds', short: 'PPMR' },
  { id: 'gsmr', name: 'GSMR (with HEIDI-outlier)', family: 'Pleiotropy-robust', built: true, min: 10, speed: 'seconds', short: 'GSMR' },
  { id: 'mrclust', name: 'MR-Clust', family: 'Diagnostic', built: true, min: 4, speed: 'seconds', short: 'MR-Clust' },
  { id: 'cook', name: "Cook's distance (IVW)", family: 'Diagnostic', built: true, min: 3, speed: 'instant', short: "Cook's distance" },
  { id: 'studres', name: 'Studentized residuals (IVW)', family: 'Diagnostic', built: true, min: 3, speed: 'instant', short: 'Studentized residuals' },
  { id: 'egger_rob', name: 'MR-Egger (robust / penalised)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-Egger (robust)' },
  { id: 'hetpen', name: 'Heterogeneity-penalised model averaging', family: 'Pleiotropy-robust', built: true, min: 4, max: 16, maxWhy: 'it weighs every subset of the variants', speed: 'seconds', short: 'HetPen' },
  { id: 'clr', name: 'Conditional likelihood ratio', family: 'Weak-instrument robust', built: true, min: 2, needsN: true, speed: 'instant', short: 'CLR' },
  { id: 'maxlik', name: 'Maximum likelihood', family: 'Core estimator', built: true, min: 3, speed: 'instant', short: 'Max. likelihood' },
  { id: 'cml', name: 'MR-cML', family: 'Pleiotropy-robust', built: true, min: 4, needsN: true, speed: 'seconds', short: 'MR-cML' },
  { id: 'robust_ivw', name: 'MR-Robust', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-Robust' },
  { id: 'mbe', name: 'Mode-based estimate (MBE)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'MBE' },
  { id: 'raps', name: 'MR-RAPS', family: 'Weak-instrument robust', built: true, min: 3, speed: 'seconds', short: 'MR-RAPS' },
  { id: 'conmix', name: 'Contamination mixture', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'ConMix' },
  { id: 'lasso', name: 'MR-Lasso', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-Lasso' },
  { id: 'egger', name: 'MR-Egger', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-Egger' },
  { id: 'egger_simex', name: 'MR-Egger (SIMEX)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'MR-Egger (SIMEX)' },
  { id: 'wm', name: 'Weighted median', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Weighted median' },
  { id: 'smed', name: 'Simple median', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Simple median' },
  { id: 'mode', name: 'Weighted mode', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Weighted mode' },
  { id: 'smode', name: 'Simple mode', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Simple mode' },
  { id: 'presso', name: 'MR-PRESSO', family: 'Outlier detection', built: true, min: 4, speed: 'minutes', short: 'MR-PRESSO' },
  { id: 'radial', name: 'Radial IVW', family: 'Outlier detection', built: true, min: 3, speed: 'seconds', short: 'Radial IVW' },
  { id: 'radegger', name: 'Radial MR-Egger', family: 'Outlier detection', built: true, min: 4, speed: 'seconds', short: 'Radial MR-Egger' },
  // Methods not chosen on this screen. `where`: built, but run elsewhere; `plan`: the version it is planned for.
  { id: 'lhc', kinds: ['basic', 'bidir'], name: 'LHC-MR', family: 'Bidirectional, latent confounder', where: 'Available: run it from a pair\'s results page, with the full GWAS of both traits imported into the Data library.' },
  { id: 'mrlap', kinds: ['basic', 'bidir'], name: 'MRlap', family: 'Overlap and winner\'s curse', where: 'Available: run it from a pair\'s results page, with the full GWAS of both traits imported into the Data library.' },
  { id: 'cause', kinds: ['basic', 'bidir'], name: 'CAUSE', family: 'Correlated pleiotropy', where: 'Available: run it from a pair\'s results page, with the full GWAS of both traits imported into the Data library.' },
  { id: 'apss', kinds: ['basic', 'bidir'], name: 'MR-APSS', family: 'Pleiotropy and sample structure', where: 'Available: run it from a pair\'s results page, with the full GWAS of both traits imported into the Data library.' },
  { id: 'bma', kinds: ['multi'], name: 'MR-BMA', family: 'Variable selection', plan: 'Planned for a later version (multivariable, 5 or more exposures).' },
  { id: 'xmr', kinds: ['basic', 'bidir'], name: 'XMR', family: 'Cross-population', plan: 'Needs both traits in 2 or more ancestries. Planned for a later version.' },
  { id: 'smr', kinds: ['drug'], name: 'SMR / HEIDI', family: 'Molecular, drug target', plan: 'Needs an eQTL or pQTL exposure. Planned for version 1.1 (drug-target analyses).' },
  { id: 'cis', kinds: ['drug'], name: 'cis-MR (cML)', family: 'Drug target', plan: 'Needs a single gene region as the exposure. Planned for version 1.1 (drug-target analyses).' },
  { id: 'coloc', kinds: ['drug'], name: 'Colocalisation', family: 'Drug target', plan: 'Needs a gene region with full summary data. Planned for version 1.1 (drug-target analyses).' }
];
// Round 116 (I-32): methods planned for later versions are kept here as the record for the next versions (see requirements_spec.md,
// "Planned for later versions") but are not shown: no PLANNED cards, not counted in All or Locked.
const PLANNED_METHODS = METHODS.filter((m) => m.plan);
for (let i = METHODS.length - 1; i >= 0; i--) if (METHODS[i].plan) METHODS.splice(i, 1);
// The Steiger direction test is part of IVW on screen (Round 16). In the engine it stays its own scripted method, so saved studies are unchanged.
const STEIGER = { id: 'steiger', name: 'Steiger direction test', family: 'Part of IVW', built: true, min: 3, short: 'Steiger' };
const SZ = [['Single column', '84 to 90 mm', 36, 'One simple plot: a scatter, funnel or leave-one-out plot with few variants.', 'Nature-family, Elsevier, Springer and Cell Press journals', 'left:0'],
  ['1.5 column', '114 to 140 mm', 62, 'A forest plot with many methods, or a two-panel figure.', 'Elsevier, Springer and Cell Press journals', 'left:0'],
  ['Double column', '174 to 190 mm', 100, 'Multi-panel composite figures: forest, scatter and leave-one-out together.', 'The full-page width in most major journals, including Nature-family, Cell Press, Elsevier and Springer', 'right:0']];
const PUB = { 'Nature-family': ['89 mm', '120 to 136 mm', '180 mm'], 'Cell Press': ['85 mm', '114 mm', '174 mm'], 'Elsevier': ['90 mm', '140 mm', '190 mm'], 'Springer': ['84 mm', '129 mm', '174 mm'] };
// Sources of the PUB widths and the day each was checked.
const PUB_SRC = { 'Nature-family': 'From the pages of Nature, Nature Genetics and Nature Communications, checked 2 January 2027. Nature prints two columns up to 183 mm wide, the other two at most 180 mm.',
  'Cell Press': 'Not confirmed: the Cell Press figure page could not be read at the check of 2 January 2027; the widths are those of 17 November 2026. Trends journals use other widths.',
  'Elsevier': 'From the Elsevier artwork sizing page, checked 2 January 2027.',
  'Springer': 'From the pages of several Springer journals, checked 2 January 2027. Many of them give only 84 and 174 mm, and small-format journals 119 mm.' };
// Round 119 (I-269): the order and the words of the guide's Publish table
const EXPORT_ITEMS = [['report', 'Full report', 'Summary table, methods, results, figures, limitations and references', 'DOCX · PDF · HTML', true],
  ['figs', 'Figures', 'The study design diagram (Figure 1), then forest and scatter plots for every pair (multivariable: forest plot of the direct effects), at your journal width', 'PDF · SVG · PNG', true],
  ['tables', 'Supplement workbook', 'Estimates, settings and the instruments of every pair', 'XLSX', true],
  ['text', 'Draft Methods, Results and Limitations', 'Filled with your numbers and settings, ready to edit', 'DOCX', true],
  ['strobe', 'STROBE-MR checklist', 'All 20 items and their sub-items, each marked filled from your study, partly filled, or for you to write', 'DOCX', true],
  ['refs', 'Citations', 'Every method and tool named in the text, checked against PubMed', 'BibTeX · RIS', true],
  ['scripts', 'Scripts and data tables', 'The R scripts, the analysis data and every result table (CSV), copied for every pair', 'R · CSV', true],
  ['pal', 'Palindromic-variant comparison', 'Every palindromic variant and what happened to it, the estimates with all, some and none of them, a Methods and a Results paragraph and the comparison forest plot (when the pairs have palindromic variants)', 'XLSX · DOCX', true],
  ['screen', 'Instrument screen', 'Settings, every association, the variant annotation, the keep or drop decisions and the sensitivity analyses of each saved choice, with Methods, Results and Limitations text (when the screen ran)', 'XLSX · DOCX', true],
  ['capsule', 'Reproducibility capsule', 'Every pair folder with scripts, data, results and the replay check, plus the R version', 'ZIP', true]];

const S = { med: [], medRes: null, screen: 'boot', overlap: {}, ovl: null, theme: 'paper', settings: {}, studies: [], cat: { exposures: [], outcomes: [] }, schemas: {}, study: null, maxStep: 0,
  kind: 'basic', name: '', aim: '', prereg: false, err: null, notice: null, q: '', pthr: '5e-8', factErr: [], ex: [], out: [], pop: 'EUR', methods: ['ivw_mre', 'egger', 'presso', 'radial', 'radegger', 'cook', 'studres'], detOff: [], steiger: true, loo: true, prev: {}, mfilter: 'all', mord: null,
  params: { ci_level: 0.95, min_f: 0, ivw_model: 'mre_floor' }, outl: {}, outlOld: {}, outBusy: false, custom: null, facts: null, pairs: [], run: null, payloads: {}, rp: 0, size: 'Double column', pub: null, xsel: ['scripts', 'report', 'figs', 'tables', 'text', 'strobe', 'refs', 'pal', 'screen', 'capsule'], pkg: null,
  info: null, diag: null, editFolder: false, folderErr: null, root: '', dialog: null, lost: false, cmp: null, inst: null, sel: [], sens: [], sensBusy: false, lib: [], tmpls: [], imp: null, sq: '', sf: 'all',
  ogw: { token: { set: false }, cat: { have: false }, offline: false, q: '', pop: '', minN: '', kind: 'any', mr: true, res: null, busySearch: false, total: 0, busyCat: false, busyDl: false, tokBusy: false, tokMsg: null, panel: null } };
// Round 116: the settings a new study starts with. Nothing typed in one study (Customise values, prevalence, Steiger, leave-one-out,
// methods, covariance tables) may carry into the next one; an opened study loads only its own saved settings.
const PARAM_DEFAULTS = { ci_level: 0.95, min_f: 0, ivw_model: 'mre_floor' };
// Round 116 (I-42): only datasets that hold instruments are offered for an outcome lookup; a complete GWAS (millions of variants) is not
function instrLib(x) { return !!x.usable_as_exposure && !x.complete_gwas && !(x.facts && x.facts.scope === 'genomewide') && !(x.source && x.source.type === 'opengwas_vcf'); }
function freshSettings() { prepReset(); S.q = ''; S.parWas = null; S.valid = null; S.validAsked = false; S.validBusy = false; S.valAgain = false; S.dsLate = null; S.addKeep = false; S.validOpen = false; S.mvov = {}; S.mvfull = {}; S.mvoPrefilled = false; S.mvoConf = null; S.ovlConf = []; S.mvoAsked = false; S.mvoBusy = null; S.mvoTried = {}; S.mvoMsg = {}; S.mvoTyped = {}; S.mvoOpen = false; S.params = Object.assign({}, PARAM_DEFAULTS); S.prev = {}; S.steiger = true; S.loo = true; S.revp = ''; S.methods = defMethods('basic'); S.detOff = []; S.kind = 'basic'; S.overlap = {}; S.mvcov = []; S.mvc = null; S.sel = []; S.selWhy = null; S.custom = null; S.figs = {}; S.scrOpt = {}; S.scrCtx = {}; S.selKeep = {}; S.pw = null; S.cmp = null; S.cmpBusy = null; S.bcmlErr = {}; S.scaleTick = {}; S.scaleMsg = null; }
// Round 116 (I-40): what the preparation and the checks found belongs to one study; it is cleared when another study opens or a new one starts
// Round 119 (I-126d): the Check page names each dataset by its Data library name with the source trait and ID beside it
const dsX = (x) => x.exposure_ds || x.exposure, dsY = (x) => x.outcome_ds || x.outcome;
function prepReset() { S.mvoAcc = {}; S.facts = null; S.feas = null; S.factErr = []; S.revErr = []; S.revNote = []; S.revFailed = []; S.factsBusy = false; S.revBusy = false; S.mvBusy = false; S.medBusy = false; S.oprepBusy = false; }
const PREP_EVS = ['facts', 'feas', 'feas_none', 'mv_ready', 'med_ready', 'out_ready', 'bidir_ready'];
const sidNow = () => (S.study ? S.study.name + (S.selGen ? ' #' + S.selGen : '') : '');   // Round 134 (A-331): with the number of the set of pairs
let focusId = null;
let modalOpen = false, lastTrig = null;
const $root = () => document.getElementById('root');
const esc = (x) => String(x == null ? '' : x).replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
// Round 75d: the Check screen narrates the background work live. Each step the engine reports is typed out, with a one-sentence
// explanation; a pulsing dot and two clocks (the whole check, and the current step) show that the app is still working.
const LIVE_START = ['facts', 'mv_prepare', 'med_prepare', 'bidir_prepare', 'out_prepare', 'run_pair', 'run_all', 'build_package', 'ogw_dl_exposure', 'ogw_dl_outcome', 'ogw_check_exposure', 'ogw_check_outcome', 'run_sens', 'run_ties', 'run_harm', 'mediation', 'bidir_cml', 'run_outliers'];   // Round 75e: every wait
// Round 114: a new live box is drawn at once, so a run never shows the finished box of the run before
const send = (t, p) => { if (S._quiet) { (S._deferred = S._deferred || []).push([t, p]); return; } if (LIVE_START.indexOf(t) >= 0) { const g = LIVE_GROUP[t]; if (!(S.lives[g] && S.lives[g].open)) { liveOpen(g); setTimeout(render, 0); } } Shiny.setInputValue('act', Object.assign({ t: t, nonce: Math.random() }, ['facts', 'feas', 'mv_prepare', 'med_prepare', 'out_prepare', 'bidir_prepare', 'validate'].indexOf(t) >= 0 ? { sid: sidNow() } : {}, p || {}), { priority: 'event' }); };   // Round 116 (I-40): preparation requests carry the study
const C = () => THEMES[S.theme] || THEMES.paper;
const svg = (d, s, sw) => '<svg width="' + (s || 18) + '" height="' + (s || 18) + '" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="' + (sw || 1.8) + '" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="' + d + '"></path></svg>';
// Round 119 (I-271): the standard secondary button and chip; a button without them took the browser's grey bevel (light in Graphite)
const BTN2 = 'height:32px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:12px;cursor:pointer';
const CHIP = 'padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:var(--text);background:var(--panel2);border:1px solid var(--line);cursor:pointer';
// Round 119 (I-245, I-274, I-277): one wording wherever a study's pairs are counted: run pairs, sensitivity sets apart, set-up pairs not yet run
const pairsTxt = (s) => (!s.pairs && s.planned ? s.planned + ' pair' + (s.planned === 1 ? '' : 's') + ' set up, not run yet' : s.pairs + ' pair' + (s.pairs === 1 ? '' : 's') + (s.planned > s.pairs ? ' analysed, ' + (s.planned - s.pairs) + ' more set up, not run yet' : '')) + (s.sens ? ' · ' + s.sens + ' sensitivity set' + (s.sens === 1 ? '' : 's') : '');
const cta = (label, a, v, extra) => '<button type="button" class="cta" data-a="' + a + '" data-v="' + esc(v || '') + '"' + (/pointer-events:none/.test(extra || '') ? ' aria-disabled="true"' : '') + ' style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;padding:0 24px;' + (extra || '') + '">' + label + '</button>';
const ghost = (label, a, v, extra) => '<button type="button" data-a="' + a + '" data-v="' + esc(v || '') + '" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px;' + (extra || '') + '">' + label + '</button>';
const H2 = (t) => '<h2 style="margin:0;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">' + t + '</h2>';
const eyebrow = (t) => '<div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:8px">' + t + '</div>';
const h1pair = (a, b) => { return '<h1 title="' + esc(a + ' → ' + b) + '" style="margin:0 0 8px;overflow-wrap:anywhere;font-size:clamp(22px,2.4vw,32px);line-height:1.2;letter-spacing:-0.025em;font-weight:650">' + esc(a) + ' → ' + esc(b) + '</h1>'; };
const h1 = (t) => '<h1 style="margin:0 0 8px;font-size:32px;line-height:1.15;letter-spacing:-0.025em;font-weight:650">' + t + '</h1>';
const sub = (t) => '<p style="margin:0;color:var(--mute)">' + t + '</p>';
const num = (x, d) => (x == null || isNaN(x)) ? '' : Number(x).toPrecision(d || 3).replace(/\.?0+$/, (m) => m.indexOf('e') >= 0 ? m : '').replace(/^(-?)0\.0+(\d)/, '$1' + '0.' + '$2');
// Round 117 (I-55, I-62): effects in fixed notation with at least two significant digits (-0.00069, not -6.92e-4; 0.00030, never 0.000);
// scientific notation only below 1e-8 or from 1e5. P values keep their own format (fp).
const fxDig = (a, d) => (a === 0 || !isFinite(a)) ? d : Math.min(8, Math.max(d, 1 - Math.floor(Math.log10(a))));
const orF = (b) => { const a = Math.abs(b); return fx(Math.exp(b), !isFinite(a) || !a || a >= 0.05 ? 2 : Math.min(6, Math.ceil(-Math.log10(a)) + 1)); };   // Round 120 (I-419): an odds ratio near 1 keeps the digits that differ from 1
const fx = (x, d) => { if (x == null || isNaN(x)) return ''; const a = Math.abs(x); if (a !== 0 && (a < 1e-8 || a >= 1e5)) return Number(x).toExponential(2); return Number(x).toFixed(fxDig(a, d == null ? (a < 0.1 ? 4 : 3) : d)); };
// Round 110a: a confidence interval as text; a method without one (PPMR) reads 'no CI' (exp(null) was 1, so it read 1.00 to 1.00).
const CI = (lo, hi, d, ex, fixed) => { const ok = (v) => v != null && v !== '' && isFinite(Number(v)); if (!ok(lo) || !ok(hi)) return 'no CI'; const w = (v) => ex ? Math.exp(Number(v)) : Number(v);
  // Round 117 (I-55): both bounds with the same number of decimals, enough for the smaller one
  const dd = fixed ? d : Math.max(fxDig(Math.abs(w(lo)), d == null ? 3 : d), fxDig(Math.abs(w(hi)), d == null ? 3 : d)), big = (v) => { const a = Math.abs(w(v)); return a !== 0 && (a < 1e-8 || a >= 1e5); };
  const t = (v) => big(v) ? fx(w(v), d) : w(v).toFixed(dd); return t(lo) + ' to ' + t(hi); };
// Round 134 (A-267): an interval whose limits have their own digits, as in the report: 0.0025 (0.0021 to 0.0030), not 0.002 (0.002 to 0.003)
const ciN = (lo, hi, d, ex) => { const ok = (v) => v != null && v !== '' && isFinite(Number(v)), w = (v) => fx(ex ? Math.exp(Number(v)) : Number(v), d); return ok(lo) && ok(hi) ? w(lo) + ' to ' + w(hi) : 'no CI'; };
const fp = (p) => p == null || isNaN(p) ? '' : p > 1 || p < 0 ? 'invalid' : (p < 1e-300 ? '< 1e-300' : p < 1e-3 ? Number(p).toExponential(2) : Number(p).toFixed(3));   // Round 91: an underflowed P is '< 1e-300', never 0.00e+0
// Round 134 (A-252): the intercept of a line of the scatter plot. The SIMEX and robust versions of MR-Egger save it as a diagnostic; null when it was not saved.
const lineIc = (pay, m) => { const dn = { egger_simex: 'simex_intercept', egger_rob: 'egger_rob_intercept', rucker: 'rucker_intercept' }, ok = (v) => v != null && v !== '' && isFinite(Number(v)) ? Number(v) : null;
  if (m === 'grip') { const e = (pay.estimates || []).find((x) => x.method === m && x.estimand !== 'pleiotropy_intercept'), v = (pay.variants || []).filter((x) => x.keep && x.sy > 0); if (!e || ok(e.estimate) == null || !v.length) return null;   // Round 134 (A-274): placed as in TwoSampleMR
    let a = 0, w = 0; v.forEach((x) => { const s = x.bx < 0 ? -1 : 1, q = 1 / (x.sy * x.sy); a += q * s * (x.by - e.estimate * x.bx); w += q; }); return a / w; }
  if (m === 'egger_boot') { const r = (pay.estimates || []).find((e) => e.method === m && e.estimand === 'pleiotropy_intercept'); return r ? ok(r.estimate) : null; }
  if (dn[m]) { const d = (pay.diagnostics || []).find((x) => x.method === m && x.name === dn[m]); return d ? ok(d.value) : null; }
  return 0; };
// Round 134 (A-272): the y range of the scatter plot has the intercepts of the lines, at most half the range of the variants further
const yRange = (y, ic) => { const a = Math.min(...y, 0) * 1.15, b = Math.max(...y, 0) * 1.15, h = (b - a) / 2, k = (ic || []).filter((v) => v != null && isFinite(Number(v))).map((v) => Math.min(Math.max(Number(v), a - h), b + h)); return [Math.min(a, ...k), Math.max(b, ...k)]; };
// Round 134 (A-275): the part of the line y = a + b x between x = 0 and x1 that lies between y0 and y1; it ran over the numbers of the axis
const clipLn = (a, b, x1, y0, y1) => { if (!b) return a < y0 || a > y1 ? null : [0, x1]; const p = (y0 - a) / b, q = (y1 - a) / b, l = Math.max(0, Math.min(p, q)), r = Math.min(x1, Math.max(p, q)); return l < r ? [l, r] : null; };
// Round 134 (A-279): the number in a text box, or NaN when it is not one number: 0,05 is 0.05; 10,000 is ten thousand in a box for whole numbers; 5x10-8 is 5e-8. parseFloat read "10,000" as 10
const numIn = (x, whole) => { let s = String(x == null ? '' : x).trim().replace(/\u2212/g, '-').replace(/(\d)[\s\u00a0\u202f](?=\d{3}(\D|$))/g, '$1').replace(/\s*[x*\u00d7]\s*10\s*(?:\^\s*(?=[-+]?\d+$)|(?=[-+]\d+$))/i, 'e'); if (!s) return NaN;
  if (whole && /^[1-9]\d{0,2}([.,])\d{3}(\1\d{3})*$/.test(s)) s = s.replace(/[.,]/g, ''); else if (s.indexOf('.') < 0 && s.split(',').length === 2) s = s.replace(',', '.'); return Number(s); };
const fcol = (x) => { if (x == null || isNaN(x)) return ''; const a = Math.abs(x); if (a === 0) return '0'; if (a >= 0.01 && a < 1e5) return Number(x).toFixed(3); if (a >= 1e-6 && a < 1e5) return Number(x).toFixed(Math.min(8, 2 - Math.floor(Math.log10(a)))); return Number(x).toExponential(2); };   // Round 91: a table column stays in decimals (0.000109, not 1.09e-4 among 0.016)
// Round 103: bootstrap MR-Egger and pIVW give P as a share of bootstrap draws; below 1 / draws it reads "< 0.001", never "< 1e-300".
const fpr = (p, res) => (res && p != null && !isNaN(p) && p < res) ? '< ' + res : fp(p);
const pEq = (p) => { const t = fp(p); return t.charAt(0) === '<' ? t : '= ' + t; };   // 'P = 0.012' or 'P < 1e-300'   // below 0.001 in scientific form, never 0.000

// ---- shell: sidebar and page frame ------------------------------------------------------------------------------------
const dot = (k, sz) => '<span aria-hidden="true" style="flex:none;width:' + sz + 'px;height:' + sz + 'px;border-radius:50%;box-sizing:border-box;border:1px solid ' + THEMES[k].line + ';background:linear-gradient(135deg,' + THEMES[k].bg + ' 50%,' + THEMES[k].accent + ' 50%)"></span>';
// The theme control outside Settings: one small button that names the current theme and opens a short list (up = opens above it).
function themeButton(up, noMore) {   // noMore: no link to Settings (first-run setup)
  const k = THEMES[S.theme] ? S.theme : 'paper', open = !!S.themeMenu;
  const list = !open ? '' : '<div id="theme_menu" role="menu" aria-label="Theme" style="position:absolute;' + (up ? 'bottom:calc(100% + 8px)' : 'top:calc(100% + 8px)') + ';left:0;right:' + (up ? '0' : 'auto') + ';min-width:220px;z-index:20;box-sizing:border-box;padding:8px;border-radius:14px;background:var(--panel);border:1px solid var(--line);box-shadow:0 12px 32px rgba(0,0,0,.25);display:flex;flex-direction:column;gap:2px">' +
    THEME_GROUPS.map((g) => '<div style="font-size:11px;color:var(--mute);padding:6px 8px 2px" class="mono">' + g[0].toUpperCase() + '</div>' + g[1].map((t) => { const on = t === k;
      return '<button type="button" role="menuitemradio" aria-checked="' + on + '" data-a="theme" data-v="' + t + '" style="display:flex;align-items:center;gap:10px;height:34px;padding:0 8px;border:0;border-radius:8px;font-size:13px;font-weight:' + (on ? 600 : 500) + ';color:var(--text);background:' + (on ? 'var(--panel2)' : 'transparent') + ';text-align:left">' + dot(t, 16) + '<span style="flex-grow:1">' + THEME_NAMES[t][0] + '</span>' + (on ? '<span style="color:var(--accent);display:flex">' + svg(IC.tick, 14, 2.4) + '</span>' : '') + '</button>'; }).join('')).join('') +
    (noMore ? '' : '<button type="button" data-a="theme_more" style="margin-top:4px;height:32px;border:0;border-top:1px solid var(--line);background:transparent;color:var(--accent);font-size:12px;font-weight:550;text-align:left;padding:0 8px">All themes in Settings</button>') + '</div>';
  return '<div style="position:relative">' + list + '<button type="button" data-a="theme_menu" aria-haspopup="menu" aria-expanded="' + open + '" aria-label="Theme: ' + THEME_NAMES[k][0] + '. Change theme" style="display:flex;align-items:center;gap:10px;width:100%;box-sizing:border-box;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:13px">' + dot(k, 16) + '<span style="color:var(--mute)">Theme</span><span style="flex-grow:1;text-align:left;font-weight:550">' + THEME_NAMES[k][0] + '</span><span aria-hidden="true" style="color:var(--mute);font-size:10px">' + (up ? '▴' : '▾') + '</span></button></div>';
}
function sidebar(mode, active) {
  let nav = '', top = '';
  const item = (label, d, a, v, on, done, numtxt, dis) => '<button type="button" class="nav" data-a="' + a + '" data-v="' + v + '" ' + (dis ? 'disabled' : '') + ' ' + (on ? 'aria-current="page" ' : '') + 'style="display:flex;align-items:center;gap:12px;height:40px;padding:0 12px;border:0;border-radius:10px;font-size:14px;font-weight:' + (on ? 600 : 500) + ';color:' + (on || done || !dis ? 'var(--text)' : 'var(--mute)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';opacity:' + (dis ? .5 : 1) + '">' + svg(d) + '<span style="flex-grow:1;text-align:left">' + label + '</span>' + (numtxt ? '<span class="mono" style="font-size:11px;color:var(--mute)">' + numtxt + '</span>' : '') + '</button>';
  if (mode === 'study') {
    const ai = STEPS.findIndex((s) => s[1] === active);
    nav = STEPS.map((s, i) => item(s[0], IC[s[1]], 'nav', s[1], i === ai, i < ai, '0' + (i + 1), i > S.maxStep)).join('');
    top = '<div><div style="font-weight:600;font-size:15px;letter-spacing:-0.01em">MR Studio</div><div title="' + esc(S.study ? stTitle(S.study.name) : 'New study') + '" style="font-size:12px;color:var(--mute);max-width:150px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(S.study ? stTitle(S.study.name) : 'New study') + '</div></div>';
  } else {
    nav = [['Home', 'home', 'home'], ['Studies', 'studies', 'studies'], ['Data library', 'library', 'library'], ['Settings', 'settings', 'settings']].map((x) => item(x[0], IC[x[1]], 'nav', x[2], x[2] === active, false, '', false)).join('');
    top = '<div style="font-weight:600;font-size:15px;letter-spacing:-0.01em">MR Studio</div>';
  }
  const back = mode === 'study' ? '<button type="button" class="nav" data-a="nav" data-v="studies" style="display:flex;align-items:center;gap:8px;height:34px;padding:0 12px;border:0;border-radius:10px;font-size:13px;color:var(--mute);background:transparent">' + svg(IC.back, 16) + 'All studies</button>' : '';
  let prog = '';
  if (mode === 'study') { const ai = Math.max(0, STEPS.findIndex((s) => s[1] === active)); prog = '<div style="padding:14px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Saved in the study folder</div><div style="display:flex;align-items:center;justify-content:space-between;gap:8px;margin-bottom:10px"><div style="font-weight:600">Step ' + (ai + 1) + ' of 7</div><button type="button" data-a="open_guide" data-v="' + STEPS[ai][1] + '" title="Open the user guide at this step (works offline)" aria-label="Help: the user guide at step ' + (ai + 1) + '" style="width:26px;height:26px;border-radius:13px;border:1px solid var(--line);background:var(--panel);color:var(--text);font-weight:700;font-size:13px;cursor:pointer">?</button></div><div style="height:4px;border-radius:2px;background:var(--line)"><div style="width:' + Math.round((ai + 1) / 7 * 100) + '%;height:4px;border-radius:2px;background:var(--accent)"></div></div>' + sampleNote(STEPS[ai][1]) + '</div>'; }
  return '<aside style="flex:1 1 248px;max-width:264px;min-width:220px;box-sizing:border-box;padding:20px 16px;display:flex;flex-direction:column;gap:18px;position:sticky;top:0;height:100vh;align-self:flex-start;overflow-y:auto;background:var(--panel);border-right:1px solid var(--line)">' +
    '<div style="display:flex;align-items:center;gap:12px;padding:0 8px"><div style="width:32px;height:32px;border-radius:10px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center;font-weight:700;font-size:13px;letter-spacing:-0.02em">MR</div>' + top + '</div>' + back +
    '<nav style="display:flex;flex-direction:column;gap:2px" aria-label="' + (mode === 'study' ? 'Study steps' : 'Main') + '">' + nav + '</nav>' +
    '<div style="margin-top:auto;display:flex;flex-direction:column;gap:16px">' + prog + '<div style="padding:0 4px">' + themeButton(true) + '</div>' +
    (mode === 'study' && S.study && selKinds().sim ? '<div style="display:flex;align-items:center;gap:8px;padding:0 8px;font-size:12px;color:var(--mute)"><span style="width:8px;height:8px;border-radius:50%;background:var(--accent)"></span>This study uses simulated traits</div>' : '') + '</div></aside>';   // Round 119 (I-226): only when a simulated trait is in use
}
function noticeBar() {
  if (!S.notice) return '';
  const warn = S.notice.kind === 'err';
  return '<div role="alert" style="position:sticky;top:12px;z-index:4;max-height:45vh;overflow:auto;display:flex;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid ' + (warn ? 'var(--warn)' : 'var(--line)') + '"><span style="color:' + (warn ? 'var(--warn)' : 'var(--accent)') + ';display:flex">' + svg('M12 21a9 9 0 1 0 0-18 9 9 0 0 0 0 18z' + IC.info.replace('M12 8', 'M12 8'), 20, 2) + '</span><span style="flex-grow:1;white-space:pre-wrap">' + esc(S.notice.msg) + ((S.notice.log || []).length ? '<span style="display:block;margin-top:6px;font-size:12px;color:var(--mute)">The last lines of its log:</span><span class="mono" style="display:block;font-size:11px;color:var(--mute)">' + S.notice.log.map(esc).join('\n') + '</span>' : '') + '</span>' + (S.notice.job ? '<button type="button" data-a="job_retry" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550">Retry</button>' : '') + '<button type="button" data-a="dismiss" aria-label="Dismiss" style="border:0;background:transparent;color:var(--mute);font-size:18px">×</button></div>';
}
// Round 134 (A-312): a message that appears while a window is open is shown at the top of that window, not on the page behind it
function noticeIn(h) {
  const n = S.notice; if (n && n !== S._ntc && n.kind === 'err' && modalOpen) n.win = true; S._ntc = n; if (!n || !n.win) return h;
  const bar = noticeBar(), k = h.lastIndexOf('aria-modal="true"'); if (k < 0) { n.win = false; return h; }
  const e = h.indexOf('>', k) + 1; return h.slice(0, e).replace(bar, () => '') + '<div style="position:sticky;top:0;z-index:3;margin-bottom:14px">' + bar + '</div>' + h.slice(e);
}
// Round 134 (A-330): the studies folder is not there, so an empty list does not mean that there are no studies.
function rootGone() { return (S.problems || []).some((x) => /^The studies folder .* was not found/.test(x)); }
function problemBar() { return (S.problems || []).length ? '<div role="alert" style="display:flex;flex-direction:column;gap:8px;padding:14px 18px;border-radius:14px;border:1px solid var(--warn);font-size:13px;overflow-wrap:anywhere">' + S.problems.map((x) => '<div>' + esc(x) + '</div>').join('') + '</div>' : ''; }
function frame(mode, active, main) {
  return sidebar(mode, active) + '<main style="flex:1 1 0;min-width:0;box-sizing:border-box;padding:32px clamp(20px,4vw,44px) 40px;display:flex;flex-direction:column;gap:24px">' + noticeBar() +
    (mode === 'global' ? problemBar() : '') + main + '</main>';   // Round 134 (A-297, A-298, A-309)
}
// Round 119 (I-226): "The built-in demo traits are simulated" was shown on every page, also in the sample study, which uses real OpenGWAS
// data, so a user read the sample results as fake. The note now describes the data of the study in view.
function demoNote() { const n = (s) => '<div style="font-size:12px;color:var(--mute)">' + s + '</div>', inStudy = STEPS.some((x) => x[1] === S.screen) || S.screen === 'outliers';   // Round 119 (I-267): Instrument review too
  if (inStudy && S.sample) return n('The sample study uses real GWAS summary statistics from OpenGWAS (insomnia, UK Biobank ukb-b-3957; Alzheimer disease, FinnGen R5 finn-b-G6_ALZHEIMER), shipped with MR Studio.');
  if (inStudy && S.study) { const k = selKinds(); return k.sim ? n('This study uses the built-in simulated traits (made-up data for practice, not real GWAS results).') : k.imp ? n('Imported traits are your own files or OpenGWAS downloads, read exactly as you described them when you imported them.') : ''; }
  return n('The built-in demo traits under Data are simulated, for practice. The sample study uses real OpenGWAS data shipped with MR Studio; imported traits are your own files or OpenGWAS downloads.'); }

// ---- screens ----------------------------------------------------------------------------------------------------------
// Round 119 (I-141): the sample study explains each step, and on Results shows the installation check against TwoSampleMR
const SAMPLE_NOTES = {
  question: 'Sample study: does genetically predicted insomnia raise the risk of Alzheimer disease? The question is set; go on to Data.',
  data: 'The two datasets came with MR Studio: 42 insomnia instruments (UK Biobank, OpenGWAS ukb-b-3957) and their associations with Alzheimer disease (FinnGen R5, finn-b-G6_ALZHEIMER), looked up without proxies. No token is needed. Go on to Check.',
  check: 'MR Studio aligns the alleles of the two GWAS and checks the instruments. Sample overlap is set to none: UK Biobank and FinnGen do not share participants. 38 variants remain after alignment. Direction of effect shows REVIEW because the Steiger test needs the population prevalence of Alzheimer disease, which the sample does not set: on Methods, open Customise on the Inverse-variance weighted card and enter it under Direction test (Steiger), from a population study that matches the outcome GWAS (FinnGen, Finland), then run again.',
  methods: 'The methods of the validated study are chosen. You can add others; the check compares IVW, MR-Egger and the weighted median. The Steiger direction test runs once you enter the population prevalence of Alzheimer disease under Customise on the Inverse-variance weighted card.',
  run: 'Each method runs as an R script saved in the study folder; this pair takes about two minutes (MR-PRESSO is the slowest).',
  results: 'Installation check: the results are compared with TwoSampleMR on the same 38 variants.',
  export: 'Build a publication package as for any study.'
};
function sampleNote(step) {
  if (!S.sample) return '';
  let h = '<div style="margin-top:12px;font-size:12px;line-height:1.45;color:var(--text)"><b>Sample study.</b> ' + esc(SAMPLE_NOTES[step] || '') + '</div>';
  const c = S.sampleChk;
  if (step === 'results' && c) {
    if (c.msg) h += '<div role="status" style="margin-top:8px;font-size:12px;color:var(--mute)">The installation check could not be made: ' + esc(c.msg) + '</div>';
    else if (c.state === 'not_run') h += '<div style="margin-top:8px;font-size:12px;color:var(--mute)">Run the pair first; the check appears here.</div>';
    else if (c.state === 'changed') h += '<div role="status" style="margin-top:8px;font-size:12px;color:var(--mute)">The settings or variants of this pair differ from the validated study (confidence level 95%, IVW model, minimum F, 38 variants), so the installation check does not apply. Open the sample study again from Home to run the check.</div>';
    else h += '<div role="status" style="margin-top:8px;padding:8px 10px;border-radius:10px;font-size:12px;line-height:1.45;border:1px solid ' + (c.state === 'passed' ? 'var(--accent)' : 'var(--warn, #c0392b)') + '"><b>' + (c.state === 'passed' ? 'Installation check passed' : 'Installation check: results differ') + '</b><br>' +
      (c.rows || []).map((r) => esc(r.what) + ': ' + (r.value == null || r.ok == null ? 'not run' : Number(r.value).toFixed(r.what === 'Variants used' ? 0 : 5) + ' (reference ' + r.ref + ')' + (r.ok ? '' : ' differs'))).join('<br>') +
      '<br><span style="color:var(--mute)">Reference: ' + esc(c.source || '') + '.' + (c.state === 'passed' ? '' : ' A difference means this installation does not reproduce the validated numbers; see Troubleshooting in the user guide.') + '</span></div>';
  }
  return h;
}
function vHome() {
  const st = S.studies, last = st[0];
  const resume = last ? '<div style="flex:999 1 480px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--accent);display:flex;flex-direction:column;gap:16px"><div style="display:flex;align-items:center;gap:8px"><span style="width:8px;height:8px;border-radius:50%;background:' + (last.status === 'COMPLETE' ? 'var(--accent)' : 'var(--warn)') + '"></span><span class="mono" style="font-size:12px;color:' + (last.status === 'COMPLETE' ? 'var(--accent)' : 'var(--warn)') + '">LAST STUDY · ' + esc(last.when.toUpperCase()) + '</span></div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em;overflow-wrap:anywhere">' + esc(stTitle(last.name)) + '</div><div style="color:var(--mute)">' + pairsTxt(last) + ' in this study folder. ' + (last.status === 'COMPLETE' ? 'Results are saved with their scripts.' : last.status === 'RUNNING' ? 'An analysis is running in the background. Open the study to follow it.' : 'No results yet. Pick up at the data step.') + '</div><div style="display:flex;gap:12px;flex-wrap:wrap">' + cta('Open study', 'open', last.name, 'height:44px') + (last.status === 'COMPLETE' ? ghost('View results', 'open_results', last.name) : '') + '</div></div>' : '';
  const start = '<button type="button" class="card" data-a="new" style="flex:1 1 260px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel2);border:1px dashed var(--mute);display:flex;flex-direction:column;justify-content:center;align-items:flex-start;gap:10px;color:var(--text);text-align:left"><span style="width:44px;height:44px;border-radius:12px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center">' + svg(IC.plus, 22, 2.2) + '</span><span style="font-size:18px;font-weight:600">Start a new study</span><span style="color:var(--mute)">Choose exposures, outcomes and methods in a few clicks.</span></button>' +
    '<button type="button" class="card" data-a="sample_study" style="flex:1 1 260px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel2);border:1px solid var(--line);display:flex;flex-direction:column;justify-content:center;align-items:flex-start;gap:10px;color:var(--text);text-align:left"><span style="font-size:18px;font-weight:600">Try the sample study</span><span style="color:var(--mute)">Insomnia on Alzheimer disease, with its data included: no token or download. Each step is explained, and the result is checked against TwoSampleMR, so it also tests this installation.</span></button>';   // Round 119 (I-141)
  return frame('global', 'home', '<header>' + eyebrow('HOME') + h1(st.length ? 'Welcome back' : 'Welcome') + sub(st.length ? 'Pick up where you stopped, or start something new.' : 'Start your first study. The built-in simulated traits need no account.') + '</header>' +
    '<section style="display:flex;flex-wrap:wrap;gap:20px;align-items:stretch">' + resume + start + '</section>' + studyGrid(st.slice(0, 8), 'Recent studies') + newerBlock() + verifyBlock() + demoNote());
}
function studyGrid(list, title) {
  const tone = (s) => s === 'COMPLETE' ? 'var(--accent)' : (s === 'PAUSED' || s === 'RUNNING' ? 'var(--warn)' : 'var(--mute)');
  const cards = list.map((s) => '<button type="button" class="card" data-a="open" data-v="' + esc(s.name) + '" style="box-sizing:border-box;padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;align-items:flex-start;gap:8px;text-align:left;color:var(--text)"><span class="mono" style="font-size:11px;color:' + tone(s.status) + '">' + s.status + '</span><span style="font-size:16px;font-weight:600;letter-spacing:-0.01em;max-width:100%;overflow-wrap:anywhere">' + esc(stTitle(s.name)) + '</span><span style="font-size:13px;color:var(--mute)">' + pairsTxt(s) + ' · ' + s.methods + ' method' + (s.methods === 1 ? '' : 's') + ' · ' + (s.created ? 'created ' + esc(fmtDay(s.created)) + ', changed ' : '') + esc(s.when) + '</span></button>').join('');
  return '<section><h2 style="margin:0 0 14px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">' + title + '</h2>' + (list.length ? '<div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:14px">' + cards + '</div>' : '<div style="color:var(--mute)">' + (rootGone() ? 'Your studies cannot be shown, because the studies folder was not found: <span class="mono">' + esc(nativePath(S.root)) + '</span>.' : 'No studies yet. MR Studio saves your studies in a folder it made for you: <span class="mono">' + esc(nativePath(S.root)) + '</span>. You can change it in Settings.') + '</div>') + '</section>';
}
// ---- Round 115: Studies with projects (folders), search and filters, selection, removal with 10 seconds to undo ----
Object.assign(S, { pick: { studies: {}, library: {}, _hid: {} }, rm: null, toasts: [], hid: null, hidN: { studies: 0, library: 0 }, projects: [], sp: '', sk: 'all', sx: '', so: '', sd: 'any', ss: 'changed', lq: '', lr: 'all', pj: null });
const KIND_SHORT = { basic: 'Two-sample', multi: 'Multivariable', mediation: 'Mediation', drug: 'Drug target', bidir: 'Bidirectional' };
function stTitle(id) { return String(id || '').split('/').pop(); }
function kindShort(k) { return KIND_SHORT[k] || (KINDS.find((x) => x[0] === k) || [k, k])[1] || 'Two-sample'; }
function fmtDay(sec) { if (!sec) return ''; try { return new Date(sec * 1000).toLocaleDateString('en-GB', { day: 'numeric', month: 'short', year: 'numeric' }); } catch (x) { return ''; } }
function fmtBytes(b) { b = Number(b) || 0; return b < 1024 ? b + ' bytes' : b < 1048576 ? (b / 1024).toFixed(0) + ' KB' : b < 1073741824 ? (b / 1048576).toFixed(1) + ' MB' : (b / 1073741824).toFixed(2) + ' GB'; }
// Round 116 (I-28): the unit of a dataset as its source states it, as "per year" / "per SD" / "per unit" (unknown).
function unitOf(id) { const r = (S.cat.exposures || []).concat(S.cat.outcomes || []).find((x) => x.id === id); return (r && r.unit) || ''; }
// Round 116 (I-43): the units of the chosen exposures for the Data step readiness panel ("per year, per SD"), or that a unit is not stated
function unitsNow() { const ids = [].concat(S.ex || []); if (!ids.length) return 'no exposure chosen yet'; return Array.from(new Set(ids.map((i) => { const u = perUnit(i); return u === 'per unit' ? 'unit not stated' : u; }))).join(', '); }
// Round 117 (I-56): on the Results screen and its figures, the trait its GWAS source names, not the Data library label; two datasets of
// the same trait in one pair keep their labels (without the dataset ID suffix) so they stay apart. The same rule as .ctx_display in R.
function dispNm(n) { const m = /^(.+?) \((?:ieu|ebi|ukb|finn|bbj|met|prot|eqtl|ubm)-[A-Za-z0-9_.-]+\)(?: live clump| clumped here| stored clumps| listed SNPs)?(?: for .+)?$/.exec(String(n || '')); return m ? m[1] : String(n || ''); }
function trOf(id) { const r = ((S.cat && S.cat.exposures) || []).concat((S.cat && S.cat.outcomes) || []).find((x) => x.id === id); return (r && r.trait) || ''; }
// Round 134 (A-348): the traits that come from more than one GWAS among all pairs of the study; their datasets keep the whole library label
// Round 134 (A-356): two pairs that would still have one name (a GWAS saved twice) carry the names of their datasets, as .ctx_apart does in R
function dispPair(p) { if (!p) return p; const all = ((S.cat && S.cat.exposures) || []).concat((S.cat && S.cat.outcomes) || []), P = (S.pairs || []).concat(S.revFailed || []), sig = P.map((q) => [q.ex, q.out, q.exName, q.outName].join('|')).join('\n');
  const key = (r) => r.exName + ' -> ' + r.outName, lib = (i) => [].concat(i).map((x) => String(x).replace(/^lib:/, '')).join(' + ');
  const one = (q, G) => { const two = (t) => !!(t && G[t] && G[t].size > 1), ids = [].concat(q.ex), names = q.exNames && q.exNames.length === ids.length ? q.exNames.slice() : ids.length > 1 ? String(q.exName || '').split(' + ') : [q.exName];
    const tr = ids.map(trOf).concat([trOf(q.out)]), nz = tr.filter(Boolean), same = nz.length !== new Set(nz).size;
    const ex = ids.map((id, i) => two(tr[i]) ? names[i] : (!same && tr[i]) || dispNm(names[i])), out = two(tr[tr.length - 1]) ? q.outName : (!same && tr[tr.length - 1]) || dispNm(q.outName);
    return Object.assign({}, q, { exName: ex.join(' + '), exNames: ids.length > 1 ? ex : q.exNames, outName: out }); };
  let c = dispPair._c; if (!c || c.sig !== sig || c.cat !== S.cat) { const G = {}; P.forEach((q) => [].concat(q.ex, q.out).forEach((id) => { const t = trOf(id), r = all.find((x) => x.id === id) || {}; if (t) (G[t] = G[t] || new Set()).add(r.gwas || id); }));
    c = dispPair._c = { sig: sig, cat: S.cat, G: G, N: P.map((q) => ({ q: q, r: one(q, G) })) }; }
  const r = one(p, c.G), g = c.N.filter((z) => key(z.r) === key(r)); if (g.length < 2) return r;
  const ex = !g.some((z) => [].concat(z.q.ex).length > 1), nx = new Set(g.map((z) => lib(z.q.ex))).size, no = new Set(g.map((z) => lib(z.q.out))).size;
  if (ex && nx > 1) r.exName += ' (dataset ' + lib(p.ex) + ')';
  if (no > 1 && !(ex && nx === g.length)) r.outName += ' (dataset ' + lib(p.out) + ')';
  return r; }
// Round 117 (I-56): the outcome's unit as its source states it, after "units of <outcome>"
// Round 118 (I-103): the outcome's unit without nested brackets: "SD of Body mass index (kg/m2)", "units of eGFR (log eGFR)"
function outUnitsTxt(name, id) { const u = isLib(id) ? String(unitOf(id) || '').replace(/\^2/g, '2').trim() : ''; if (!u) return 'units of ' + name + (isLib(id) ? ' (unit not stated by the outcome GWAS)' : '');
  const sd = /^(SD|standard deviations?)\b\s*(?:\((.*)\))?\s*$/i.exec(u); if (sd) return 'SD of ' + name + (sd[2] ? ' (' + sd[2] + ')' : '');
  return 'units of ' + name + (/[()]/.test(u) ? ': ' + u : ' (' + u + ')'); }
function outUnitNote(id) { if (!isLib(id)) return ''; const u = unitOf(id); return u ? ' (' + u + ')' : ' (unit not stated by the outcome GWAS)'; }
// Round 119 (I-252): "per unit of BMI" read as a stated unit; when the source records none, say so (", unit not stated in the source")
function unitGap(id) { const i = [].concat(id)[0]; return (i != null && !Array.isArray(id) && !/\|/.test(String(id)) && !unitOf(i)) ? ', unit not stated in the source' : ''; }
function perUnit(id) { const u = unitOf([].concat(id)[0]); if (!u) return 'per unit'; if (/^SD\b|standard deviation/i.test(u)) return 'per SD'; if (/log ?odds|^log ?OR$/i.test(u)) return 'per unit of log odds'; if (/^(ln|loge|log10|log2|log)\b/i.test(u)) return 'per unit of ' + u; return 'per ' + u.replace(/\s*\(.*$/, '').replace(/s$/, ''); }
function unitIn(id) { const w = perUnit(id).replace(/^per (unit of (?=ln|log))?/, ''); return 'in ' + (/^[a-z]+$/i.test(w) && !/s$/.test(w) ? w + 's' : w); }   // Round 116 (I-36): "measured in years"
// Round 119 (I-347, Windows tester 21 Dec): the check mark, the cross and the hook arrow are not in the bundled font subsets; Windows drew
// the check as a root sign and the hook arrow as a strange letter. They are small inline icons now, the same on every system.
const IC_ = (d, w, nm) => '<svg data-ic="' + nm + '" aria-hidden="true" width="' + (w || 12) + '" height="12" viewBox="0 0 ' + (w || 12) + ' 12" style="display:inline-block;vertical-align:-1px;flex:none"><path d="' + d + '" fill="none" stroke="currentColor" stroke-width="1.7" stroke-linecap="round" stroke-linejoin="round"/></svg>';
const IC_OK = IC_('M2.2 6.4l2.6 2.6L9.8 3.2', 12, 'ok'), IC_NO = IC_('M3 3l6 6M9 3l-6 6', 12, 'no'), IC_SUB = IC_('M2.5 1.5v5.2h7.5M7.5 4.2l2.5 2.5-2.5 2.5', 13, 'sub');
// Round 119 (I-349): a folder shown with the system's own separator ("C:\\Users\\ACER/MR Studio" mixed both on Windows)
// Round 119 (I-351): one folder written two ways on Windows (C:\\Users\\x and C:/Users/x, or another letter case) is the same folder
function sameDir(a, b) { const n = (p) => { p = String(p || '').replace(/\\/g, '/').replace(/\/+$/, ''); return /^[A-Za-z]:\//.test(p) ? p.toLowerCase() : p; }; return n(a) === n(b); }
function nativePath(p) { p = String(p || ''); return /^[A-Za-z]:[\\/]|^\\\\/.test(p) || /Windows/i.test(navigator.userAgent || '') ? p.replace(/\//g, '\\') : p; }
function binName() { return /Windows/i.test(navigator.userAgent || '') ? 'Recycle Bin' : 'Trash'; }
function plural(n, one, many) { return n + ' ' + (n === 1 ? one : (many || one + 's')); }
function stFacts(s) { return s.facts || { kind: 'basic', exposures: [], outcomes: [] }; }
function stDays(s) { return (Date.now() / 1000 - (s.created || s.mtime || 0)) / 86400; }
function stShown() {
  const words = S.sq.trim().toLowerCase().split(/\s+/).filter(Boolean);
  let l = S.studies.filter((s) => {
    const f = stFacts(s), d = stDays(s);
    if (S.sp === '~' ? s.project : (S.sp && s.project !== S.sp)) return false;
    if (S.sf !== 'all' && s.status !== S.sf) return false;
    if (S.sk !== 'all' && f.kind !== S.sk) return false;
    if (S.sx && (f.exposures || []).indexOf(S.sx) < 0) return false;
    if (S.so && (f.outcomes || []).indexOf(S.so) < 0) return false;
    if (S.sd !== 'any' && (S.sd === 'older' ? d <= 365 : d > Number(S.sd))) return false;
    if (!words.length) return true;
    const hay = [stTitle(s.name), s.project, kindShort(f.kind), s.status].concat(f.exposures || [], f.outcomes || [], [fmtDay(s.created), fmtDay(s.mtime)]).join(' ').toLowerCase();
    return words.every((w) => hay.indexOf(w) >= 0);
  });
  const by = { changed: (a, b) => b.mtime - a.mtime, created: (a, b) => (b.created || 0) - (a.created || 0), oldest: (a, b) => (a.created || 0) - (b.created || 0), name: (a, b) => stTitle(a.name).localeCompare(stTitle(b.name)) }[S.ss] || ((a, b) => b.mtime - a.mtime);
  return l.slice().sort(by);
}
function picked(k) { return Object.keys(S.pick[k]).filter((x) => S.pick[k][x]); }
const CHK = 'width:18px;height:18px;margin:0;accent-color:var(--accent);cursor:pointer;flex:0 0 auto';
function selBar(k, shown, extra) {
  const n = picked(k).length; if (!n) return '';
  const all = shown.length && shown.every((x) => S.pick[k][x]);
  return '<div role="toolbar" aria-label="Selected items" style="position:sticky;top:12px;z-index:4;display:flex;flex-wrap:wrap;align-items:center;gap:10px 14px;padding:12px 16px;border-radius:14px;background:var(--panel);border:1px solid var(--accent);box-shadow:0 8px 24px rgba(0,0,0,.12)">' +
    '<span style="font-weight:600">' + n + ' selected</span>' +
    (all ? '' : '<button type="button" data-a="pick_all" data-v="' + k + '" style="border:0;background:transparent;color:var(--text);text-decoration:underline;padding:0">Select all ' + shown.length + ' shown</button>') +
    '<button type="button" data-a="pick_none" data-v="' + k + '" style="border:0;background:transparent;color:var(--mute);text-decoration:underline;padding:0">Clear selection</button><span style="flex:1 1 20px"></span>' + (extra || '') +
    '<button type="button" data-a="rm_open" data-v="' + k + '" style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--warn);background:transparent;color:var(--warn);font-weight:600;display:inline-flex;align-items:center;gap:8px"><svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M3 6h18M8 6V4h8v2M6 6l1 14h10l1-14"></path></svg>Remove…</button></div>';
}
function projRail() {
  const cnt = (p) => S.studies.filter((s) => p === '' ? true : p === '~' ? !s.project : s.project === p).length;
  const item = (v, label, drop, tools) => { const on = S.sp === v; return '<div class="pj-row" ' + (drop != null ? 'data-drop="' + esc(drop) + '" ' : '') + 'style="display:flex;align-items:center;gap:4px;border-radius:10px;background:' + (on ? 'var(--panel2)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'transparent') + '"><button type="button" data-a="sp" data-v="' + esc(v) + '" aria-pressed="' + on + '" style="flex:1 1 auto;min-width:0;display:flex;align-items:center;gap:10px;padding:9px 10px;border:0;background:transparent;color:var(--text);text-align:left;font-weight:' + (on ? 600 : 500) + '"><svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" aria-hidden="true" style="flex:0 0 auto;color:' + (on ? 'var(--accent)' : 'var(--mute)') + '"><path d="' + (v === '' ? 'M4 5h16M4 12h16M4 19h16' : 'M3 7a2 2 0 0 1 2-2h4l2 2h8a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2z') + '"></path></svg><span title="' + esc(label) + '" style="flex:1 1 auto;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(label) + '</span><span class="mono" style="font-size:11px;color:var(--mute)">' + cnt(v) + '</span></button>' + (tools || '') + '</div>'; };
  const tool = (a, v, label, path) => '<button type="button" class="pj-tool" data-a="' + a + '" data-v="' + esc(v) + '" title="' + label + '" aria-label="' + label + '" style="width:28px;height:28px;flex:0 0 auto;display:inline-flex;align-items:center;justify-content:center;border:0;border-radius:8px;background:transparent;color:var(--mute)"><svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="' + path + '"></path></svg></button>';
  return '<aside aria-label="Projects" style="flex:0 0 270px;min-width:220px;box-sizing:border-box;padding:14px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:4px;align-self:flex-start;position:sticky;top:12px">' +
    '<div style="display:flex;align-items:center;justify-content:space-between;padding:2px 4px 8px"><span class="mono" style="font-size:11px;color:var(--mute);letter-spacing:.06em">PROJECTS</span><button type="button" data-a="pj_new" style="height:30px;padding:0 10px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px;font-weight:600">+ New</button></div>' +
    item('', 'All studies', null) + item('~', 'No project', '') +
    S.projects.map((p) => item(p, p, p, '<span class="pj-tools">' + tool('pj_rename', p, 'Rename ' + p, 'M4 20h4L19 9l-4-4L4 16zM14 6l4 4') + tool('pj_delete', p, 'Delete ' + p, 'M3 6h18M8 6V4h8v2M6 6l1 14h10l1-14') + '</span>')).join('') +
    '<div style="font-size:12px;color:var(--mute);padding:10px 4px 2px">Each project is a folder in your studies folder. Drag studies onto a project to move their folders there.</div></aside>';
}
function stRow(s) {
  const f = stFacts(s), on = !!S.pick.studies[s.name], run = s.status === 'RUNNING';
  const tone = s.status === 'COMPLETE' ? 'var(--accent)' : 'var(--warn)';
  const ex = f.exposures || [], ou = f.outcomes || [];
  const pairs = ex.length || ou.length ? esc(ex.slice(0, 2).join(', ') + (ex.length > 2 ? ' +' + (ex.length - 2) : '')) + ' <span style="color:var(--mute)">→</span> ' + esc(ou.slice(0, 2).join(', ') + (ou.length > 2 ? ' +' + (ou.length - 2) : '')) : '<span style="color:var(--mute)">No exposures or outcomes chosen yet</span>';
  const chip = (t) => '<span class="mono" style="font-size:10.5px;padding:2px 8px;border-radius:999px;border:1px solid var(--line);color:var(--mute);white-space:nowrap">' + esc(t) + '</span>';
  return '<div data-drag="' + esc(s.name) + '" draggable="true" style="display:flex;flex-wrap:wrap;align-items:center;gap:12px 14px;padding:16px 18px;border-radius:16px;background:var(--panel);border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' +
    '<input type="checkbox" data-a="pick" data-v="' + esc('studies|' + s.name) + '"' + (on ? ' checked' : '') + (run ? ' disabled title="An analysis of this study is running"' : '') + ' aria-label="Select ' + esc(stTitle(s.name)) + '" style="' + CHK + '">' +
    '<span style="flex:1 1 300px;min-width:0;display:flex;flex-direction:column;gap:4px"><span style="display:flex;flex-wrap:wrap;align-items:center;gap:8px"><span class="mono" style="font-size:11px;color:' + tone + '">' + s.status + '</span><span title="' + esc(stTitle(s.name)) + '" style="font-size:16px;font-weight:600;letter-spacing:-0.01em;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;max-width:100%">' + esc(stTitle(s.name)) + '</span>' + chip(kindShort(f.kind)) + (s.project && S.sp !== s.project ? '<span class="mono" style="display:inline-flex;align-items:center;gap:5px;font-size:10.5px;padding:2px 8px;border-radius:999px;border:1px solid var(--line);color:var(--mute);white-space:nowrap"><svg width="11" height="11" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round" aria-hidden="true"><path d="M3 7a2 2 0 0 1 2-2h4l2 2h8a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2z"></path></svg>' + esc(s.project) + '</span>' : '') + '</span>' +
    '<span style="font-size:13px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + pairs + '</span>' +
    '<span style="font-size:12px;color:var(--mute)">' + (s.created ? 'Created ' + esc(fmtDay(s.created)) + ' · ' : '') + 'last changed ' + esc(s.when) + ' · ' + pairsTxt(s) + ' · ' + plural(s.methods, 'method') + '</span></span>' +
    '<span style="display:flex;gap:10px;flex-wrap:wrap">' + (s.status === 'COMPLETE' ? ghost('Results', 'open_results', s.name, 'height:38px;padding:0 16px') : '') + ghost(S.lab ? 'Download (.tar.gz)' : 'Show folder', 'study_folder', s.name, 'height:38px;padding:0 16px') + cta('Open', 'open', s.name, 'height:38px;padding:0 20px') + '</span></div>';
}
function vStudies() {
  const all = S.studies, shown = stShown(), ids = shown.filter((s) => s.status !== 'RUNNING').map((s) => s.name);
  const uniq = (k) => Array.from(new Set([].concat.apply([], all.map((s) => stFacts(s)[k] || [])))).sort((a, b) => a.localeCompare(b));
  const kinds = Array.from(new Set(all.map((s) => stFacts(s).kind))).sort();
  const sel = (id, val, opts, label) => '<select id="' + id + '" aria-label="' + label + '" style="' + INP + ';height:40px;width:auto;max-width:220px;' + (val && val !== 'all' && val !== 'any' && val !== 'changed' ? 'border-color:var(--accent)' : '') + '">' + opts.map((o) => '<option value="' + esc(o[0]) + '"' + (o[0] === val ? ' selected' : '') + '>' + esc(o[1]) + '</option>').join('') + '</select>';
  const cnt = (f) => all.filter((x) => (f === 'all' || x.status === f) && (S.sp === '' || (S.sp === '~' ? !x.project : x.project === S.sp))).length;
  const chips = [['all', 'All'], ['COMPLETE', 'Complete'], ['DRAFT', 'Draft'], ['RUNNING', 'Running']].filter((x) => x[0] !== 'RUNNING' || cnt('RUNNING')).map((x) => { const on = S.sf === x[0]; return '<button type="button" data-a="sfilter" data-v="' + x[0] + '" aria-pressed="' + on + '" style="height:34px;padding:0 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + x[1] + '<span class="mono" style="margin-left:8px;font-size:12px;opacity:.75">' + cnt(x[0]) + '</span></button>'; }).join('');
  const busy = S.sq.trim() || S.sf !== 'all' || S.sk !== 'all' || S.sx || S.so || S.sd !== 'any';
  const search = '<div style="display:flex;flex-direction:column;gap:12px;padding:16px;border-radius:16px;background:var(--panel);border:1px solid var(--line)">' +
    '<label style="display:flex;align-items:center;gap:12px;padding:0 16px;height:50px;border-radius:14px;background:var(--bg);border:1px solid ' + (S.sq.trim() ? 'var(--accent)' : 'var(--line)') + ';color:var(--mute)"><svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true"><circle cx="11" cy="11" r="7"></circle><path d="' + IC.search + '"></path></svg><input id="sq" aria-label="Search studies" placeholder="Search by study, exposure, outcome, kind or date" value="' + esc(S.sq) + '" autocomplete="off" spellcheck="false" style="flex-grow:1;min-width:0;height:100%;border:0;outline:0;background:transparent;color:var(--text);font:inherit;font-size:15px">' + (S.sq ? '<button type="button" data-a="sq_clear" aria-label="Clear the search" style="border:0;background:transparent;color:var(--mute);font-size:18px;line-height:1;padding:4px">×</button>' : '') + '</label>' +
    '<div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center">' +
    sel('f_sk', S.sk, [['all', 'Any kind of study']].concat(kinds.map((k) => [k, kindShort(k)])), 'Kind of study') +
    sel('f_sx', S.sx, [['', 'Any exposure']].concat(uniq('exposures').map((x) => [x, x])), 'Exposure') +
    sel('f_so', S.so, [['', 'Any outcome']].concat(uniq('outcomes').map((x) => [x, x])), 'Outcome') +
    sel('f_sd', S.sd, [['any', 'Created any time'], ['7', 'Created in the last 7 days'], ['30', 'Created in the last 30 days'], ['365', 'Created in the last 12 months'], ['older', 'Created over a year ago']], 'Date created') +
    '</div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center">' + chips + (busy ? '<button type="button" data-a="sf_clear" style="margin-left:6px;border:0;background:transparent;color:var(--mute);text-decoration:underline">Clear search and filters</button>' : '') + '<span style="flex:1 1 10px"></span><span style="font-size:12px;color:var(--mute)">' + plural(shown.length, 'study', 'studies') + ' shown</span>' + sel('f_ss', S.ss, [['changed', 'Sort: last changed first'], ['created', 'Sort: newest first'], ['oldest', 'Sort: oldest first'], ['name', 'Sort: name A to Z']], 'Sort') + '</div></div>';
  const mv = '<select id="mv_to" aria-label="Move the selected studies to a project" style="' + INP + ';height:38px;width:auto"><option value="">Move to…</option><option value="~">No project</option>' + S.projects.map((p) => '<option value="' + esc(p) + '">' + esc(p) + '</option>').join('') + '<option value="+">New project…</option></select>';
  const where = S.sp === '' ? 'All studies' : S.sp === '~' ? 'Studies without a project' : S.sp;
  const empty = !all.length && rootGone() ? '<div style="padding:32px;border-radius:16px;border:1px dashed var(--mute);background:var(--panel2);color:var(--mute)">Your studies cannot be shown, because the studies folder was not found.</div>' : !all.length ? '<div style="display:flex;flex-direction:column;align-items:flex-start;gap:14px;padding:32px;border-radius:16px;border:1px dashed var(--mute);background:var(--panel2)"><div style="font-size:18px;font-weight:600">No studies yet</div><div style="color:var(--mute);max-width:520px">A study holds your question, the data you chose, every result and the scripts to reproduce it, in one normal folder in <span class="mono">' + esc(nativePath(S.root)) + '</span>.</div>' + cta('Start a new study', 'new', '', 'height:44px;padding:0 24px;display:inline-flex') + '</div>' :
    (!shown.length ? '<div style="display:flex;flex-direction:column;gap:6px;align-items:flex-start;padding:28px;border-radius:16px;border:1px dashed var(--line);color:var(--mute)"><span style="font-weight:600;color:var(--text)">No study matches</span>' + (busy ? 'Try fewer words or clear the filters.' : (S.sp && S.sp !== '~' ? 'This project is empty. Drag studies here, or start a new study in it.' : '')) + '</div>' : '');
  const hidden = S.hidN.studies ? '<button type="button" data-a="hid_open" data-v="studies" style="align-self:flex-start;border:0;background:transparent;color:var(--mute);text-decoration:underline;padding:4px">' + plural(S.hidN.studies, 'study', 'studies') + ' removed from MR Studio, folders kept. Show</button>' : '';
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + eyebrow('STUDIES') + h1(esc(where)) + sub('Every study is a normal folder in <span class="mono">' + esc(nativePath(S.root)) + '</span>' + (S.sp && S.sp !== '~' ? ', in the project folder <span class="mono">' + esc(S.sp) + '</span>' : '') + '.') + '</div>' + cta(S.sp && S.sp !== '~' ? 'New study in ' + esc(S.sp) : 'New study', 'new', '', 'height:44px;padding:0 20px') + '</header>' +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start">' + projRail() + '<div style="flex:1 1 520px;min-width:0;display:flex;flex-direction:column;gap:14px">' + (all.length ? search : '') + selBar('studies', ids, mv) + '<section aria-label="Studies" style="display:flex;flex-direction:column;gap:10px">' + shown.map(stRow).join('') + empty + '</section>' + hidden + '</div></div>';
  return frame('global', 'studies', main);
}
function pjSave() {
  const P = S.pj; if (!P || P.sent) return; const nm = (P.name || '').trim();   // Round 134 (A-303): Enter sent the request twice, and the second one met the project the first had made
  if (!nm) { P.err = 'Give the project a name.'; render(); return; }
  P.sent = true; if (P.mode === 'new') send('project_new', { name: nm, move: P.move || [] }); else send('project_rename', { old: P.old, name: nm });
}
// Drag one study, or every selected study when the dragged one is selected, onto a project (or "No project") to move the folders.
function stDnD(r) {
  const clear = () => r.querySelectorAll('.drop-on').forEach((x) => x.classList.remove('drop-on'));
  r.addEventListener('dragstart', (e) => { const d = e.target.closest && e.target.closest('[data-drag]'); if (!d) return; const id = d.getAttribute('data-drag');
    S.drag = S.pick.studies[id] ? picked('studies') : [id]; e.dataTransfer.effectAllowed = 'move'; try { e.dataTransfer.setData('text/plain', S.drag.map(stTitle).join('\n')); } catch (x) { } d.style.opacity = '0.5'; });
  r.addEventListener('dragend', (e) => { const d = e.target.closest && e.target.closest('[data-drag]'); if (d) d.style.opacity = ''; S.drag = null; clear(); });
  r.addEventListener('dragover', (e) => { const z = S.drag && e.target.closest && e.target.closest('[data-drop]'); if (!z) return; e.preventDefault(); e.dataTransfer.dropEffect = 'move'; if (!z.classList.contains('drop-on')) { clear(); z.classList.add('drop-on'); } });
  r.addEventListener('dragleave', (e) => { const z = e.target.closest && e.target.closest('[data-drop]'); if (z && !z.contains(e.relatedTarget)) z.classList.remove('drop-on'); });
  r.addEventListener('drop', (e) => { const z = S.drag && e.target.closest && e.target.closest('[data-drop]'); if (!z) return; e.preventDefault(); clear();
    const p = z.getAttribute('data-drop'), ids = S.drag.filter((id) => (id.indexOf('/') > 0 ? id.split('/')[0] : '') !== p); S.drag = null; if (ids.length) send('study_move', { ids: ids, project: p }); });
}
// The Data library list: search, role filter, selection.
// Round 116 (I-24): the joint sets MR Studio builds for multivariable and mediation studies are not datasets to choose; they get their own group.
function isMvSet(r) { return r.role === 'multivariable' || (r.source && r.source.type === 'opengwas_mv'); }
function mvSetRows() {
  const L = S.lib.filter(isMvSet); if (!L.length) return '';
  return '<section style="display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2('Prepared for multivariable and mediation studies') + '</div>' + L.map((r) => { const src = r.source || {}, led = r.ledger || {}, on = !!S.pick.library[r.trait];
    return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + libCheck(r) + '<span style="flex:1 1 260px;min-width:0"><span style="display:block;font-weight:600">' + esc([].concat(src.exposure_names || []).join(' + ')) + ' → ' + esc(src.outcome_name || '') + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' +
      (led.main ? led.union + ' instruments of ' + esc(led.main) + ' only, ' + led.final + ' with every exposure and the outcome' : led.union != null ? led.union + ' candidates, ' + led.clumped + ' after joint clumping' + mvClump(led) + (led.clumped_where ? ' (' + esc(led.clumped_where) + ')' : '') + ', ' + led.final + ' with every exposure and the outcome' : (r.rows_kept || 0) + ' joint instruments') + (src.downloaded_at ? ' · built ' + esc(String(src.downloaded_at).slice(0, 16)) : '') + '</span><span style="display:block;font-size:12px;color:var(--mute);margin-top:2px">Built by MR Studio from your downloads and reused by the studies that use these exposures and outcome. Removing it is safe: a study that needs it builds it again on its next Check.</span></span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">JOINT SET</span></div>'; }).join('') + '</section>';
}
function libSaved(r) { return String(r.saved_at || (r.source && r.source.downloaded_at) || ''); }
function libNewest(l) { return l.map((r, i) => [r, i]).sort((a, b) => libSaved(b[0]).localeCompare(libSaved(a[0])) || a[1] - b[1]).map((x) => x[0]); }   // Round 116 (I-25)
function libRole(r) { return r.role === 'outcome' ? 'outcome' : r.role === 'either' ? 'either' : 'exposure'; }
function libShown() {
  const w = S.lq.trim().toLowerCase().split(/\s+/).filter(Boolean);
  return libNewest(S.lib).filter((r) => !isMvSet(r) && (S.lr === 'all' || libRole(r) === S.lr || libRole(r) === 'either') && (!w.length || w.every((x) => [r.trait, r.original && r.original.file, r.source && r.source.id, libRole(r), r.saved_at].join(' ').toLowerCase().indexOf(x) >= 0)));
}
function libTools() {
  if (!S.lib.length) return '';
  const cnt = (k) => S.lib.filter((r) => !isMvSet(r) && (k === 'all' || libRole(r) === k || libRole(r) === 'either')).length;
  const chips = [['all', 'All'], ['exposure', 'Exposures'], ['outcome', 'Outcomes']].map((x) => { const on = S.lr === x[0]; return '<button type="button" data-a="lfilter" data-v="' + x[0] + '" aria-pressed="' + on + '" style="height:34px;padding:0 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + x[1] + '<span class="mono" style="margin-left:8px;font-size:12px;opacity:.75">' + cnt(x[0]) + '</span></button>'; }).join('');
  return '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center"><label style="flex:1 1 280px;display:flex;align-items:center;gap:10px;padding:0 14px;height:44px;border-radius:12px;background:var(--panel);border:1px solid ' + (S.lq.trim() ? 'var(--accent)' : 'var(--line)') + ';color:var(--mute)"><svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true"><circle cx="11" cy="11" r="7"></circle><path d="' + IC.search + '"></path></svg><input id="lq" aria-label="Search your datasets" placeholder="Search your datasets by name, file or OpenGWAS ID" value="' + esc(S.lq) + '" autocomplete="off" spellcheck="false" style="flex-grow:1;min-width:0;height:100%;border:0;outline:0;background:transparent;color:var(--text);font:inherit"></label>' + chips + '</div>' + selBar('library', libShown().map((r) => r.trait));
}
function libCheck(r) { const on = !!S.pick.library[r.trait]; return '<input type="checkbox" data-a="pick" data-v="' + esc('library|' + r.trait) + '"' + (on ? ' checked' : '') + ' aria-label="Select ' + esc(r.trait) + '" style="' + CHK + '">'; }
// The confirmation window. "Remove from MR Studio" is chosen first and Cancel has the focus, so Enter or Esc changes nothing.
function vRemove() {
  const R = S.rm; if (!R) return '';
  const st = R.kind === 'studies', n = R.names.length, what = st ? plural(n, 'study', 'studies') : plural(n, 'dataset');
  const items = R.items || [], tot = items.reduce((a, x) => a + (x.bytes || 0), 0), files = items.reduce((a, x) => a + (x.files || 0), 0);
  const running = items.filter((x) => x.running).map((x) => stTitle(x.name)), used = Array.from(new Set([].concat.apply([], items.map((x) => x.used_by || [])))).map(stTitle);
  const trash = R.mode === 'trash', bin = binName();
  const list = '<div style="max-height:180px;overflow:auto;display:flex;flex-direction:column;gap:6px;padding:10px 12px;border-radius:12px;background:var(--panel2)">' + R.names.map((nm) => { const it = items.find((x) => x.name === nm); return '<div style="display:flex;gap:10px;align-items:baseline"><span style="flex:1 1 auto;min-width:0;font-weight:550;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(stTitle(nm)) + (st && nm.indexOf('/') > 0 ? ' <span style="font-weight:400;color:var(--mute)">in ' + esc(nm.split('/')[0]) + '</span>' : '') + '</span><span class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">' + (it ? fmtBytes(it.bytes) : '…') + '</span></div>'; }).join('') + '</div>';
  const opt = (m, title, body) => { const on = R.mode === m; return '<button type="button" role="radio" aria-checked="' + on + '" data-a="rm_mode" data-v="' + m + '" style="display:flex;gap:12px;align-items:flex-start;text-align:left;padding:14px;border-radius:14px;border:' + (on ? '2px solid ' + (m === 'trash' ? 'var(--warn)' : 'var(--accent)') : '1px solid var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text)"><span style="flex:0 0 18px;height:18px;margin-top:1px;border-radius:50%;box-sizing:border-box;border:2px solid ' + (on ? (m === 'trash' ? 'var(--warn)' : 'var(--accent)') : 'var(--mute)') + ';display:flex;align-items:center;justify-content:center">' + (on ? '<span style="width:8px;height:8px;border-radius:50%;background:' + (m === 'trash' ? 'var(--warn)' : 'var(--accent)') + '"></span>' : '') + '</span><span style="display:flex;flex-direction:column;gap:4px"><span style="font-weight:600">' + title + '</span><span style="font-size:13px;color:var(--mute)">' + body + '</span></span></button>'; };
  const conseq = trash ? '<div role="alert" style="display:flex;flex-direction:column;gap:6px;padding:14px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><b style="color:var(--warn)">What this will do</b>' +
    (R.items ? '<span>' + (n === 1 ? 'The folder' : 'The ' + n + ' folders') + ' (' + fmtBytes(tot) + ' in ' + plural(files, 'file') + ') ' + (n === 1 ? 'goes' : 'go') + ' to the ' + bin + '.</span>' : '<span>Measuring the folders…</span>') +
    (st ? '<span>Everything in ' + (n === 1 ? 'it' : 'them') + ' goes too: the data, results, figures, scripts' + (items.some((x) => x.packages) ? ' and ' + plural(items.reduce((a, x) => a + (x.packages || 0), 0), 'publication package') : ' and publication packages') + '.</span>' : '<span>Studies that used ' + (n === 1 ? 'this dataset' : 'these datasets') + ' keep their results and scripts, but cannot be run again with ' + (n === 1 ? 'it' : 'them') + ' until you import or download ' + (n === 1 ? 'it' : 'them') + ' again.' + (used.length ? ' Used by: ' + esc(used.slice(0, 6).join(', ')) + (used.length > 6 ? ' and ' + (used.length - 6) + ' more' : '') + '.' : '') + '</span>') +
    '<span>You can get ' + (n === 1 ? 'it' : 'them') + ' back from the ' + bin + ' until it is emptied.</span></div>' : '';
  const block = running.length ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);font-size:13px">An analysis of ' + esc(running.join(', ')) + ' is running. Wait for it to finish, or stop it, before removing ' + (running.length === 1 ? 'this study' : 'these studies') + '.</div>' : '';
  const can = !R.busy && !running.length && (!trash || R.items);
  const go = trash ? 'Move ' + plural(n, 'folder') + ' to the ' + bin : 'Remove ' + what + ' from MR Studio';
  return '<div class="modal-bg" data-a="rm_bg"><div role="alertdialog" aria-modal="true" aria-labelledby="rm_t" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid ' + (trash ? 'var(--warn)' : 'var(--line)') + ';color:var(--text);display:flex;flex-direction:column;gap:16px">' +
    '<div id="rm_t" style="font-size:20px;font-weight:600;letter-spacing:-0.02em">Remove ' + what + '?</div>' + list +
    '<div role="radiogroup" aria-label="How to remove" style="display:flex;flex-direction:column;gap:10px">' +
    opt('app', 'Remove from MR Studio only', 'The folders stay on your computer, untouched. You can bring ' + (n === 1 ? 'it' : 'them') + ' back at any time from the list of removed ' + (st ? 'studies' : 'datasets') + '.') +
    opt('trash', 'Also move the folders to the ' + bin, 'For when you no longer need ' + (n === 1 ? 'it' : 'them') + ' at all.') + '</div>' + conseq + block + (R.err ? '<div role="alert" style="color:var(--warn);font-size:13px">' + esc(R.err) + '</div>' : '') +
    '<div style="font-size:12px;color:var(--mute)">After you confirm, you have 10 seconds to undo it.</div><div style="display:flex;flex-wrap:wrap;gap:10px;justify-content:flex-end;align-items:center">' +
    '<button type="button" id="rm_cancel" data-focus="1" data-a="rm_cancel" style="height:44px;padding:0 22px;border-radius:12px;border:2px solid var(--accent);background:transparent;color:var(--text);font-weight:600;font-size:14px">Cancel</button>' +
    '<button type="button" data-a="rm_go"' + (can ? '' : ' disabled') + ' style="height:44px;padding:0 20px;border-radius:12px;border:0;background:' + (trash ? 'var(--warn)' : 'var(--accent)') + ';color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (can ? 1 : 0.5) + '">' + (R.busy ? 'Removing…' : go) + '</button></div></div></div>';
}
// Removed items whose folders were kept: pick some and bring them back.
function vHidden() {
  const H = S.hid; if (!H) return '';
  const st = H.kind === 'studies', list = (st ? H.studies : H.library) || [], key = (x) => st ? x.name : x.trait, n = picked('_hid').length;
  const rows = list.length ? list.map((x) => { const k = key(x), on = !!S.pick._hid[k]; return '<label style="display:flex;gap:12px;align-items:center;padding:10px 12px;border-radius:12px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';cursor:pointer"><input type="checkbox" data-a="pick" data-v="' + esc('_hid|' + k) + '"' + (on ? ' checked' : '') + ' style="' + CHK + '"><span style="flex:1 1 auto;min-width:0"><span style="display:block;font-weight:550">' + esc(st ? stTitle(k) : k) + '</span><span style="display:block;font-size:12px;color:var(--mute)">' + (st ? (x.project ? 'In ' + esc(x.project) + ' · ' : '') + (x.created ? 'created ' + esc(fmtDay(x.created)) : '') : esc((x.role || '') + ' · saved ' + (x.saved_at || ''))) + '</span></span></label>'; }).join('') : '<div style="color:var(--mute)">' + (H.items === null ? 'Loading…' : 'Nothing is removed.') + '</div>';
  return '<div class="modal-bg" data-a="hid_bg"><div role="dialog" aria-modal="true" aria-label="Removed ' + (st ? 'studies' : 'datasets') + '" style="width:100%;max-width:520px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:14px">' +
    '<div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">Removed ' + (st ? 'studies' : 'datasets') + '</div><div style="color:var(--mute);font-size:13px">These were removed from MR Studio, but their folders are still on your computer. Bring back the ones you need.</div>' + rows +
    '<div style="display:flex;gap:10px;justify-content:flex-end"><button type="button" data-a="hid_close" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Close</button>' + cta(n ? 'Bring back ' + n : 'Bring back', 'hid_back', '', 'height:44px;padding:0 20px' + (n ? '' : ';opacity:.5')) + '</div></div></div>';
}
// New project, or a new name for one.
function vProj() {
  const P = S.pj; if (!P) return '';
  return '<div class="modal-bg" data-a="pj_bg"><div role="dialog" aria-modal="true" aria-label="' + (P.mode === 'new' ? 'New project' : 'Rename project') + '" style="width:100%;max-width:460px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:14px">' +
    '<div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + (P.mode === 'new' ? 'New project' : 'Rename the project') + '</div><div style="color:var(--mute);font-size:13px">' + (P.mode === 'new' ? 'A project is a folder in your studies folder that holds studies of any kind, for example your thesis, or the studies with one co-author.' + (P.move && P.move.length ? ' The ' + plural(P.move.length, 'selected study', 'selected studies') + ' will be moved into it.' : '') : 'The project folder is renamed on your computer. A study of it that is open is closed first.') + '</div>' +
    '<input id="pj_name" data-focus value="' + esc(P.name) + '" placeholder="For example: Thesis" aria-label="Project name" autocomplete="off" maxlength="60" style="' + INP + '">' + (P.err ? '<div role="alert" style="color:var(--warn);font-size:13px">' + esc(P.err) + '</div>' : '') +
    '<div style="display:flex;gap:10px;justify-content:flex-end"><button type="button" data-a="pj_cancel" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Cancel</button>' + cta(P.mode === 'new' ? 'Create project' : 'Rename', 'pj_save', '', 'height:44px;padding:0 20px') + '</div></div></div>';
}
// The Undo notice, bottom right, outside the page so typing elsewhere is never disturbed. Its bar empties over the 10 seconds.
function toastHost() { let h = document.getElementById('mrs_toasts'); if (!h) { h = document.createElement('div'); h.id = 'mrs_toasts'; h.setAttribute('aria-live', 'polite'); h.addEventListener('click', onToast); document.body.appendChild(h); } return h; }
function toastsDraw() {
  const h = toastHost(), c = C(), now = Date.now();
  S.toasts = S.toasts.filter((t) => t.until > now);
  h.setAttribute('style', Object.keys(c).map((k) => '--' + k + ':' + c[k] + ';').join('') + 'position:fixed;right:20px;bottom:20px;z-index:60;display:flex;flex-direction:column;gap:10px;align-items:flex-end;font-family:Inter,system-ui,-apple-system,"Segoe UI",sans-serif;font-size:14px;max-width:calc(100vw - 40px)');
  h.innerHTML = S.toasts.map((t) => { const dur = t.until - t.at, gone = now - t.at;
    return '<div role="status" style="width:380px;max-width:100%;box-sizing:border-box;border-radius:14px;overflow:hidden;background:var(--panel);color:var(--text);border:1px solid var(--line);box-shadow:0 12px 32px rgba(0,0,0,.22)"><div style="display:flex;align-items:center;gap:12px;padding:14px 14px 12px 16px"><span style="flex:0 0 28px;height:28px;border-radius:50%;background:var(--panel2);display:flex;align-items:center;justify-content:center;color:' + (t.warn ? 'var(--warn)' : 'var(--accent)') + '"><svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="' + (t.warn ? 'M3 6h18M8 6V4h8v2M6 6l1 14h10l1-14' : 'M5 12l5 5L20 7') + '"></path></svg></span><span style="flex:1 1 auto;min-width:0"><span style="display:block;font-weight:600">' + esc(t.text) + '</span>' + (t.sub ? '<span data-left="' + t.id + '" style="display:block;font-size:12px;color:var(--mute)">' + esc(t.sub(Math.ceil((t.until - now) / 1000))) + '</span>' : '') + '</span>' +
      (t.undo ? '<button type="button" data-t="undo" data-v="' + t.id + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:600">Undo</button>' : '') + '<button type="button" data-t="x" data-v="' + t.id + '" aria-label="Close this notice" style="width:28px;height:28px;border:0;background:transparent;color:var(--mute);font-size:18px">×</button></div>' +
      '<div style="height:3px;background:var(--panel2)"><div style="height:100%;background:' + (t.warn ? 'var(--warn)' : 'var(--accent)') + ';transform-origin:left;animation:mrsToast ' + dur + 'ms linear forwards;animation-delay:-' + gone + 'ms"></div></div></div>'; }).join('');
  clearInterval(S._toastT); if (S.toasts.length) S._toastT = setInterval(toastTick, 250);
}
function undoLeft(s) { return 'Undo within ' + s + ' s'; }
function toastTick() {
  const now = Date.now(); if (S.toasts.some((t) => t.until <= now)) { toastsDraw(); return; }
  S.toasts.forEach((t) => { const e = document.querySelector('[data-left="' + t.id + '"]'); if (e && t.sub) e.textContent = t.sub(Math.ceil((t.until - now) / 1000)); });
}
function toastAdd(t) { t.id = 't' + Date.now() + Math.floor(Math.random() * 1000); t.at = Date.now(); t.until = t.at + (t.ms || 10000); S.toasts = S.toasts.concat([t]).slice(-3); toastsDraw(); }
function onToast(e) {
  const b = e.target.closest('[data-t]'); if (!b) return;
  const t = S.toasts.find((x) => x.id === b.getAttribute('data-v')); if (!t) return;
  S.toasts = S.toasts.filter((x) => x !== t); toastsDraw();
  if (b.getAttribute('data-t') === 'undo' && t.undo) t.undo();
}
// A study that was removed, moved or renamed away is closed on screen too (the engine has closed it).
function stClosed(ids) {
  ids.forEach((id) => { if (S.parked) delete S.parked[id]; });
  if (S.study && ids.indexOf(S.study.name) >= 0) { S.study = null; S.run = null; S.pairs = []; S.payloads = {}; if (['studies', 'home', 'library', 'settings'].indexOf(S.screen) < 0) S.screen = 'studies'; }
}
function onLists(m) {
  if (m.studies) S.studies = m.studies; if (m.root) S.root = m.root; if (m.projects) S.projects = [].concat(m.projects); if (m.hidden) S.hidN = m.hidden;
  if (m.items) S.lib = m.items; if (m.templates) S.tmpls = m.templates; if (m.catalogue) S.cat = m.catalogue;
  if (S.sp && S.sp !== '~' && S.projects.indexOf(S.sp) < 0 && !(m.info && m.info.renamed === S.sp)) S.sp = '';
  ['studies', 'library'].forEach((k) => { const have = k === 'studies' ? S.studies.map((s) => s.name) : S.lib.map((r) => r.trait); Object.keys(S.pick[k]).forEach((x) => { if (have.indexOf(x) < 0) delete S.pick[k][x]; }); });
}
function onStudiesInfo(i) {
  if (!i) return;
  if (i.renamed) { if (S.sp === i.renamed) S.sp = i.project; S.pj = null; stClosed((S.study && S.study.name.indexOf(i.renamed + '/') === 0) ? [S.study.name] : []); }
  else if (i.project != null && S.pj && S.pj.mode === 'new') { S.pj = null; S.sp = i.project; }
  if (i.deleted && S.sp === i.deleted) S.sp = '';
  const mv = i.moved || [];
  if (mv.length) {
    stClosed(mv.map((x) => x.from));
    if (!i.undo) { const back = mv.map((x) => ({ id: x.to, to: x.from.indexOf('/') > 0 ? x.from.split('/')[0] : '' }));
      toastAdd({ text: 'Moved ' + plural(mv.length, 'study', 'studies') + ' to ' + (i.project ? i.project : 'No project'), sub: (s) => undoLeft(s), undo: () => { const g = {}; back.forEach((b) => { (g[b.to] = g[b.to] || []).push(b.id); }); Object.keys(g).forEach((p) => send('study_move', { ids: g[p], project: p, undo: true })); } }); }
  }
  if ((i.errors || []).length) S.dialog = { title: (i.errors.length === 1 ? 'A study' : 'Some studies') + ' could not be moved', body: i.errors.join('\n\n'), buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] };
}
// ---- OpenGWAS: token, catalogue search and downloads (Round 12) ----
const INP = 'width:100%;box-sizing:border-box;height:44px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit';
const OGW_POPS = [['EUR', 'European'], ['EAS', 'East Asian'], ['SAS', 'South Asian'], ['AFR', 'African'], ['AMR', 'Admixed American']];
function ogwTokenCtl() {
  const O = S.ogw, t = O.token || {};
  const msg = O.tokMsg ? '<div role="status" style="font-size:12px;color:' + (O.tokMsg.ok ? 'var(--accent)' : 'var(--warn)') + '">' + esc(O.tokMsg.text) + '</div>' : '';
  if (t.set) {
    const when = t.expires ? (t.expired ? 'expired on ' + t.expires : 'valid until ' + t.expires + (t.days_left != null ? ' (' + Math.max(0, Math.floor(t.days_left)) + ' days left)' : '')) : 'expiry date could not be read';
    return '<div style="display:flex;flex-direction:column;gap:8px"><div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px"><span class="mono" style="font-size:12px;color:' + (t.expired ? 'var(--warn)' : 'var(--accent)') + '">' + (t.expired ? 'EXPIRED' : 'SET') + '</span><span style="font-size:12px;color:var(--mute);flex:1 1 160px">' + esc(when) + '. ' + (t.remembered ? 'Remembered on this computer (' + (t.store === 'mac' ? 'macOS Keychain' : 'Windows Credential Manager') + ').' : 'In memory until you close MR Studio.') + '</span>' +
      (t.store ? ghost(t.remembered ? 'Do not remember' : 'Remember on this computer', 'ogw_tok_remember', t.remembered ? '0' : '1', 'height:36px;padding:0 14px;font-size:13px') : '') +
      ghost(O.tokBusy ? 'Checking…' : 'Check with OpenGWAS', 'ogw_tok_test', '', 'height:36px;padding:0 14px;font-size:13px') + ghost('Forget token', 'ogw_tok_clear', '', 'height:36px;padding:0 14px;font-size:13px') + '</div>' +
      // Round 125 (I-513): a token held in memory only is gone at the next start, and nothing said so. It cost a restart on 29 Dec,
      // when the token was pasted without the box ticked and every download was blocked after the app closed.
      (t.store && !t.remembered ? '<div style="font-size:12px;color:var(--warn)">This token is kept in memory only, so it is gone when MR Studio closes and has to be pasted again. "Remember on this computer" keeps it in the ' + (t.store === 'mac' ? 'macOS Keychain' : 'Windows Credential Manager') + ', never in a file.</div>' : '') + msg + '</div>';
  }
  return '<div style="display:flex;flex-direction:column;gap:8px"><div style="display:flex;gap:8px"><input id="ogw_tok" type="password" autocomplete="off" spellcheck="false" placeholder="Paste your token here" aria-label="OpenGWAS access token" style="' + INP + ';flex:1;min-width:0">' + cta('Save', 'ogw_tok_save', '', 'height:44px;padding:0 20px') + '</div>' + msg +
    (t.store ? '<label style="display:flex;gap:8px;align-items:center;font-size:12px"><input id="ogw_remember" type="checkbox"> Remember on this computer (only in the ' + (t.store === 'mac' ? 'macOS Keychain' : 'Windows Credential Manager') + ', never in a file; Forget token removes it). It is sent only to api.opengwas.io</label>' : '') +
    '<div style="font-size:12px;color:var(--mute)">' + (t.entered ? 'MR Studio does not save your token unless you ask it to remember it; it was cleared when MR Studio closed (last entered ' + esc(t.entered) + '). Paste it again. ' : 'Free: sign in at api.opengwas.io and copy your token. ') + 'Without Remember, it is kept in memory only and pasted again after closing MR Studio. Tokens expire after a while.</div></div>';
}
function ogF(label, hint, ctl) { return '<div style="display:flex;flex-direction:column;gap:6px"><label style="font-weight:550">' + label + '</label>' + ctl + (hint ? '<div style="font-size:12px;color:var(--mute)">' + hint + '</div>' : '') + '</div>'; }
function ogRow(r) {
  const cases = r.ncase ? ' · ' + Number(r.ncase).toLocaleString() + ' cases, ' + Number(r.ncontrol || 0).toLocaleString() + ' controls' : (r.sample_size ? ' · N ' + Number(r.sample_size).toLocaleString() : '');
  const who = [r.author, r.year].filter(Boolean).join(' ') + (r.consortium ? ' (' + r.consortium + ')' : '');
  const btn = (l, a) => '<button type="button" data-a="' + a + '" data-v="' + esc(r.id) + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550;font-size:13px;white-space:nowrap">' + l + '</button>';
  return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel2)"><span style="flex:1 1 260px;min-width:0"><span style="display:block;font-weight:600">' + esc(r.trait) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px;word-break:break-word">' + esc(r.id) + cases + (who ? ' · ' + esc(who) : '') + (r.mr === 1 ? '' : ' · NOT FLAGGED FOR MR BY OPENGWAS') + '</span></span>' +
    '<span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">' + esc(r.pop || r.population || '?') + '</span>' + '<label style="display:flex;align-items:center;gap:6px;font-size:12px;color:var(--mute);cursor:pointer"><input type="checkbox" data-a="ogw_cmp_t" data-v="' + esc(r.id) + '"' + (S.ogw.cmpSel && S.ogw.cmpSel[r.id] ? ' checked' : '') + '>Compare</label>' + btn('Use as exposure', 'ogw_use_ex') + btn('Use as outcome', 'ogw_use_out') + btn('Complete GWAS', 'fg_open') + '</div>';
}
function vOgw() {
  const O = S.ogw, t = O.token || {}, c = O.cat || {};
  const tokLine = t.set ? (t.expired ? 'Your token has expired. Paste a new one in Settings.' : 'Token set (expires ' + (t.expires || 'unknown') + ').') : 'No token yet. Paste it in Settings (free, from api.opengwas.io).';
  const catLine = c.have ? Number(c.n).toLocaleString() + ' datasets saved on this computer, updated ' + String(c.fetched).slice(0, 10) + (c.age_days > 30 ? ' (over a month old)' : '') + '.' : 'The catalogue has not been downloaded yet.';
  const upd = ghost(O.busyCat ? 'Downloading the catalogue…' : (c.have ? 'Update catalogue' : 'Download the catalogue'), 'ogw_cat_update', '', 'height:38px;padding:0 16px;font-size:13px' + (O.busyCat ? ';opacity:.6' : ''));
  const sel = (id, opts, val) => '<select id="' + id + '" style="' + INP + ';height:40px;width:auto">' + opts.map((o) => '<option value="' + esc(o[0]) + '"' + (o[0] === val ? ' selected' : '') + '>' + esc(o[1]) + '</option>').join('') + '</select>';
  const form = c.have ? '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center"><input id="oq" value="' + esc(O.q) + '" placeholder="Search by trait, ID, author or consortium, for example: body mass index" aria-label="Search public GWAS" autocomplete="off" style="' + INP + ';flex:1 1 320px;min-width:0">' +
    sel('ogw_pop', [['', 'Any ancestry']].concat(OGW_POPS), O.pop) + sel('ogw_kind', [['any', 'Any type'], ['continuous', 'Continuous'], ['binary', 'Binary (cases and controls)']], O.kind) +
    '<input id="ogw_minn" value="' + esc(O.minN) + '" inputmode="numeric" placeholder="Minimum N" aria-label="Minimum sample size" style="' + INP + ';height:40px;width:120px">' + (String(O.minN || '').trim() && isNaN(numIn(O.minN, true)) ? '<span role="alert" style="color:var(--warn);font-size:12px">The minimum N is not a number, so it is not used.</span>' : '') +
    '<button type="button" role="switch" aria-checked="' + O.mr + '" data-a="ogw_mr" style="height:40px;padding:0 14px;border-radius:12px;border:1px solid ' + (O.mr ? 'var(--accent)' : 'var(--line)') + ';background:' + (O.mr ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-weight:550;font-size:13px">' + (O.mr ? IC_OK + ' ' : '') + 'Flagged suitable for MR</button></div>' : '';
  let res = '';
  if (c.have && O.busySearch && !O.res) res = '<div role="status" style="color:var(--mute);padding:4px">Searching the catalogue for "' + esc(O.q.trim()) + '"…</div>';   // Round 124 (I-510)
  if (c.have && O.res) {
    res = O.res.length ? '<div style="font-size:12px;color:var(--mute)">' + (O.total > O.res.length ? 'Showing the best ' + O.res.length + ' of ' + Number(O.total).toLocaleString() + ' matches. Add words to narrow it down.' : O.total + ' match' + (O.total === 1 ? '' : 'es') + '.') + '</div>' + O.res.map(ogRow).join('') :
      '<div style="color:var(--mute);padding:4px">' + (O.q.trim() ? 'No dataset matches. Try fewer words' + (O.mr ? ', or switch off "Flagged suitable for MR"' : '') + '.' : 'Type a trait to search.') + '</div>';
    if (O.mr && O.hidMr && O.q.trim()) res += '<div style="font-size:12px;color:var(--mute);padding:0 4px">' + Number(O.hidMr).toLocaleString() + ' more match' + (O.hidMr === 1 ? '' : 'es') + ' but OpenGWAS has not flagged ' + (O.hidMr === 1 ? 'it' : 'them') + ' for MR (most have no flag at all, which does not mean unsuitable). <button type="button" data-a="ogw_mr" style="border:0;background:transparent;color:var(--accent);text-decoration:underline;padding:0">Show them</button></div>';   // Round 116 (I-15)
  }
  if (c.have && O.res) res += ogwSugBlock();   // Round 119 (I-132)
  if (c.have && O.res && O.res.length > 1) res = ogwCmpBar() + res;   // Round 119 (I-151)
  return '<section style="display:flex;flex-direction:column;gap:12px"><div style="padding:0 4px">' + H2('Search public GWAS (OpenGWAS)') + '</div><div style="box-sizing:border-box;padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:14px">' +
    '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px 16px"><span style="flex:1 1 320px;font-size:13px;color:var(--mute)">' + esc(tokLine) + '<br>' + esc(catLine) + (O.offline ? '<br><b>Offline mode is on in Settings, so nothing is downloaded.</b>' : '') + '</span>' + upd + '</div>' +
    (c.have ? '' : '<div style="font-size:12px;color:var(--mute)">The catalogue lists every public dataset on OpenGWAS. It is downloaded once (this can take a minute or more) and kept on this computer, so searching is instant and works without internet. Downloading data for a trait later needs internet and your token.</div>') +
    form + res + '</div><div style="font-size:12px;color:var(--mute);padding:0 4px">An exposure is downloaded as independent instruments: the genome-wide significant variants, with those in linkage disequilibrium removed (clumped) either by OpenGWAS or on this computer, as you choose when downloading. An outcome is looked up for exactly those variants, with proxies when one is missing. Both are saved in your Data library with where they came from and the settings used.</div></section>';
}
function vOgwPanel() {
  const P = S.ogw.panel; if (!P) return '';
  const r = P.row, ex = P.role === 'exposure', busy = S.ogw.busyDl;
  const exps = libNewest((S.lib || []).filter(instrLib));   // Round 116 (I-42)
  let body;
  if (ex) {
    const ldOk = !!(S.ld && S.ld.plink_version), popOk = !!(S.ld && S.ld.installed && S.ld.installed[P.pop]), loc = P.where === 'local', lst = P.where === 'list', isDef = String(P.p).trim() === '5e-8' && String(P.r2).trim() === '0.001' && String(P.kb).trim() === '10000';
    const whereHelp = {
      list: 'You give the SNPs, for example the instrument table of a published paper. MR Studio reads their effects from this dataset. It applies no P-value threshold and does not clump them, and it says so in the report.',
      server_live: 'Recommended. OpenGWAS clumps the variants now, with exactly the settings below, and sends the independent ones. Slower than stored clumps. On body mass index it matched clumping on this computer in 503 of its 510 instruments; the others differ only where two variants had equal P, which this computer settles by the stronger effect (|beta/SE|).',
      server: isDef ? 'Fastest. With the usual settings OpenGWAS sends clumps it stored in advance, which can keep a weaker variant as the lead of a region (on body mass index: 501 instruments, only 314 the same as live clumping). With any other setting it clumps live.' : 'With these settings OpenGWAS cannot use its stored clumps, so it clumps live (the same as the first choice).',
      local: !ldOk ? 'PLINK was not found in this installation, so this cannot run. Run diagnostics in Settings.' : (!popOk ? 'The ' + esc(P.pop) + ' reference panel is not installed on this computer. Install it in Settings > Data and access, or clump on OpenGWAS.' : 'Every variant below the threshold is downloaded (larger and slower) and clumped here with PLINK and your ' + esc(P.pop) + ' panel, the panel OpenGWAS uses. You see every candidate and why it was kept or removed.')
    }[P.where] || '';
    body = '<div style="font-size:13px;color:var(--mute)">' + (lst ? 'OpenGWAS sends the effects of the SNPs you list in this dataset.' : loc ? 'OpenGWAS sends every variant for this trait that reaches the P-value threshold, and MR Studio keeps one per region on this computer.' : 'OpenGWAS finds the variants for this trait that reach the P-value threshold and keeps one per region.') + ' These become the instruments.</div>' +
      ogF('How to choose the instruments', whereHelp, '<select id="og_where" style="' + INP + (loc && !(ldOk && popOk) ? ';border-color:var(--warn)' : '') + '">' + [['server_live', 'OpenGWAS, clumped live (recommended)'], ['server', 'OpenGWAS, stored clumps (fastest)'], ['local', 'This computer (PLINK and 1000 Genomes panel)'], ['list', 'Only the SNPs I list (for example from a paper)']].map((o) => '<option value="' + o[0] + '"' + (P.where === o[0] ? ' selected' : '') + '>' + o[1] + '</option>').join('') + '</select>') +
      (lst ? ogF('SNPs to use as instruments (rsIDs)', 'Paste them separated by spaces, commas or new lines, up to 2,000. SNPs that this dataset does not have are named after the check.', '<textarea id="og_snps" rows="6" spellcheck="false" placeholder="rs1421085 rs17024393 rs13021737" style="' + INP + ';height:auto;padding:12px;resize:vertical;font-family:var(--mono,monospace);font-size:13px">' + esc(P.snps || '') + '</textarea>') +
      ogF('Where the list comes from (optional)', 'Written in the report, for example the first author, year, table number and PMID of the paper.', '<input id="og_lsrc" maxlength="200" value="' + esc(P.lsrc || '') + '" style="' + INP + '">') :
      ogF('Instrument P-value threshold', '5e-8 is the usual genome-wide standard. A less strict value (for example 5e-6) finds more variants but weaker instruments, and you should say so in the paper.', '<input id="og_p" value="' + esc(P.p) + '" style="' + INP + '">') +
      ogF('Clumping r²', '0.001 is the TwoSampleMR default. Lower means stricter independence.', '<input id="og_r2" value="' + esc(P.r2) + '" style="' + INP + '">') +
      ogF('Clumping window (kb)', '10,000 kb is the TwoSampleMR default.', '<input id="og_kb" value="' + esc(P.kb) + '" style="' + INP + '">')) +
      ogF(lst ? 'Reference population' : 'Reference population for clumping', r.pop ? 'Taken from the dataset (' + esc(r.population || r.pop) + '). Change it only if you know why.' : 'This dataset\'s ancestry (' + esc(r.population || 'not reported') + ') has no reference panel, so you must choose one. Pick the closest and say so in the paper.', '<select id="og_pop" style="' + INP + '">' + OGW_POPS.map((o) => '<option value="' + o[0] + '"' + (o[0] === P.pop ? ' selected' : '') + '>' + o[1] + '</option>').join('') + '</select>');
  } else {
    body = '<div style="font-size:13px;color:var(--mute)">Only the instruments of the exposure you choose are looked up now. You can still pair this outcome with any other OpenGWAS exposure in a study: before Check, MR Studio looks it up again for that exposure (online, with your token). One download is enough.</div>' +
      (exps.length ? ogF('Exposure whose instruments to look up', '', '<select id="og_exp" style="' + INP + '">' + exps.map((x) => '<option value="' + esc(x.trait) + '"' + (x.trait === P.exposure ? ' selected' : '') + '>' + esc(x.trait) + '</option>').join('') + '</select>') :
        '<div style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);color:var(--text)">There is no exposure in your Data library yet. Download or import the exposure first; the outcome is looked up for its instruments.</div>') +
      ogF('If an instrument is missing, use a proxy', 'A proxy is a different variant in strong linkage with the missing one. TwoSampleMR aligns its alleles to the instrument. OpenGWAS finds proxies with European LD only; for an outcome of another ancestry MR Studio checks each proxy in the 1000 Genomes panel of that ancestry, when it is installed, and leaves out those below the r\u00b2 you set. Turn off to keep only variants found directly.', '<select id="og_prox" style="' + INP + '"><option value="yes"' + (P.proxies ? ' selected' : '') + '>Yes, use proxies</option><option value="no"' + (P.proxies ? '' : ' selected') + '>No, direct hits only</option></select>') +
      ogF('Minimum r² of a proxy', '0.8 is the TwoSampleMR default.', '<input id="og_rsq" value="' + esc(P.rsq) + '" style="' + INP + '">') +
      ogF('Allele frequency limit for palindromic proxies', '0.42 is the cut-off TwoSampleMR uses when it harmonises palindromic variants (extract_outcome_data itself defaults to 0.3). Palindromic variants (A/T, C/G) are only accepted as proxies when their minor allele frequency is below this value, so the strand can be told from the frequency.', '<input id="og_maf" value="' + esc(P.maf) + '" style="' + INP + '">');
  }
  const facts = [r.id, r.ncase ? Number(r.ncase).toLocaleString() + ' cases, ' + Number(r.ncontrol || 0).toLocaleString() + ' controls' : (r.sample_size ? 'N ' + Number(r.sample_size).toLocaleString() : ''), r.population, r.author ? r.author + (r.year ? ' ' + r.year : '') : ''].filter(Boolean).join(' · ');
  const canGo = !busy && (ex || exps.length);
  return '<div class="modal-bg" data-a="ogw_close_bg"><div role="dialog" aria-modal="true" aria-label="Download from OpenGWAS" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:18px">' +
    '<div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">DOWNLOAD AS ' + (ex ? 'EXPOSURE' : 'OUTCOME') + '</div><div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + esc(r.trait) + '</div><div class="mono" style="font-size:11px;color:var(--mute);margin-top:4px;word-break:break-word">' + esc(facts) + '</div></div>' + body +
    ogF('Name in your Data library', 'Leave empty to use the trait name and its ID.', '<input id="og_name" maxlength="60" value="' + esc(P.name) + '" style="' + INP + '">') +
    (busy && !P.checking ? '' : ogwCheckBox(P) + ogwHist(P)) +
    (P.msg ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);white-space:pre-wrap">' + esc(P.msg) + '</div>' : '') +
    // Round 116 (I-17): a dataset with few variants (a genotyping array) needs many proxy searches; long waits are explained as they happen
    (!ex && P.row && Number(P.row.nsnp) > 0 && Number(P.row.nsnp) < 1e6 ? '<div role="note" style="font-size:12px;padding:10px 12px;border-radius:10px;border:1px solid var(--warn)">This dataset holds only ' + Number(P.row.nsnp).toLocaleString() + ' variants (probably a genotyping array without imputation), so many instruments may be missing from it: they need proxy searches, the check can take several minutes, and fewer instruments may be found. An imputed copy of the same GWAS under another ID, if there is one, works better.</div>' : '') +
    (busy ? vLiveG('ogw', (P.checking ? 'Checking with OpenGWAS. ' : 'Talking to OpenGWAS. ') + 'This can take a while (' + (ex && P.where === 'local' ? 'every variant below the threshold is downloaded, then clumped on this computer' : 'clumping and proxy searches run on their server') + ').', ogwWaitNote(), true) : '') +
    '<div style="display:flex;gap:10px;justify-content:flex-end"><button type="button" data-a="ogw_close" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Cancel</button>' +
    '<button type="button" class="cta" data-a="ogw_dl" ' + (canGo ? '' : 'disabled') + ' style="height:44px;padding:0 24px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;' + (canGo ? '' : 'opacity:.6') + '">' + esc(busy ? (P.checking ? 'Checking…' : 'Downloading…') : ogwFresh(P) && P.check.ok ? (ex ? 'Download these ' + P.check.res.kept + ' instruments' : 'Download (' + P.check.res.found + ' of ' + P.check.res.requested + ' found)') : 'Check instruments') + '</button></div></div></div>';
}
function ogwPanelSync() { const P = S.ogw.panel; if (!P) return; const g = (id) => { const el = document.getElementById(id); return el ? el.value.trim() : null; };
  ['p', 'r2', 'kb', 'name', 'rsq', 'maf', 'snps', 'lsrc'].forEach((k) => { const v = g('og_' + k); if (v !== null) P[k] = v; }); const w = g('og_where'), pp = g('og_pop'), xe = g('og_exp'), pr = g('og_prox'); if (w) P.where = w; if (pp) P.pop = pp; if (xe !== null) P.exposure = xe; if (pr !== null) P.proxies = pr !== 'no'; render(); }
// Round 111: the settings a check was made with. A count is offered for download only while the settings are still the same.
// Round 123 (I-485): the pasted list as rsIDs, once each; bad holds the entries that are not rsIDs
function ogwList(x) { const v = String(x || '').split(/[^A-Za-z0-9_:.+-]+/).filter(Boolean), ok = v.filter((s) => /^rs[0-9]+$/i.test(s)).map((s) => s.toLowerCase()); return { ids: ok.filter((s, i) => ok.indexOf(s) === i), bad: v.filter((s) => !/^rs[0-9]+$/i.test(s)) }; }
function ogwSig(P) { return P.role === 'exposure' && P.where === 'list' ? ['x', P.row.id, 'list', ogwList(P.snps).ids.join(' '), String(P.lsrc || '').trim(), P.pop].join('|') : P.role === 'exposure' ? ['x', P.row.id, P.where, String(P.p).trim(), String(P.r2).trim(), String(P.kb).trim(), P.pop].join('|') : ['y', P.row.id, P.exposure, P.proxies ? 1 : 0, String(P.rsq).trim(), String(P.maf).trim()].join('|'); }
function ogwFresh(P) { return !!(P && P.check && P.check.sig === ogwSig(P)); }
function ogwCheckBox(P) {
  const C = P.check, ex = P.role === 'exposure', box = (bd, txt) => '<div id="og_chk" role="status" style="padding:12px 14px;border-radius:12px;border:1px solid ' + bd + ';font-size:13px;line-height:1.5;white-space:pre-wrap">' + txt + '</div>';
  if (!C) return '<div style="font-size:12px;color:var(--mute)">Check instruments first: OpenGWAS ' + (ex ? (P.where === 'list' ? 'looks up the SNPs you listed in this dataset' : 'selects and clumps the instruments with these settings') : 'looks up the exposure\'s instruments in this outcome') + ' and MR Studio shows how many there are, before anything is saved. Each check is one request to OpenGWAS and counts toward your allowance; using the result sends no further request.</div>';
  if (!ogwFresh(P)) return box('var(--line)', '<span style="color:var(--mute)">The settings changed since the last check' + (C.ok ? ' (' + esc(ex ? C.res.kept + ' instruments' : C.res.found + ' of ' + C.res.requested + ' found') + ')' : '') + '. Press Check instruments again.</span>');
  if (!C.ok) return box('var(--warn)', esc(C.msg));
  const R = C.res, few = ex ? Number(R.kept) < OGW_FEW : Number(R.found) < OGW_FEW;
  let t;
  if (ex && R.where === 'list') {
    const ab = [].concat(R.absent || []);
    t = '<b>' + R.kept + ' of the ' + R.listed + ' listed SNPs can be used</b> (' + esc(R.pop) + '). No P-value threshold and no clumping was applied.';
    if (ab.length) t += '\nNot in this dataset under that rsID (' + ab.length + '): ' + esc(ab.slice(0, 40).join(', ')) + (ab.length > 40 ? ' and ' + (ab.length - 40) + ' more' : '') + '.';
    if (R.found > R.kept) t += '\n' + (R.found - R.kept) + ' more could not be used (see the warnings after download).';
    if (Number(R.above_gws) > 0) t += '\n' + R.above_gws + (Number(R.above_gws) === 1 ? ' has a' : ' have a') + ' P-value of 5e-8 or more in this dataset. Kept, because you listed ' + (Number(R.above_gws) === 1 ? 'it' : 'them') + '.';
    t += '\nInstrument strength, F = (beta / SE)²: mean ' + Number(R.f_mean).toFixed(1) + ', minimum ' + Number(R.f_min).toFixed(1) + '.';
    if (R.f_all != null) t += '\nVariance in the exposure explained by these instruments: R² ' + ogwPct(R.r2_total) + '; overall F ' + Number(R.f_all).toFixed(1) + '.';
    t += '\nMR Studio did not check that these SNPs are independent of each other. That rests on the source of the list.';
  } else if (ex) {
    t = '<b>' + R.kept + ' independent instrument' + (R.kept === 1 ? '' : 's') + '</b> at P &lt; ' + esc(fmtThr(R.p)) + ', clumped at r² ' + esc(String(R.r2)) + ' within ' + Number(R.kb).toLocaleString() + ' kb (' + esc(R.pop) + ', ' + (R.where === 'local' ? 'on this computer' : R.stored ? 'stored clumps' : 'live on OpenGWAS') + ').';
    if (R.candidates != null) t += '\n' + R.candidates + ' variants passed the threshold; ' + R.clumped + (R.clumped === 1 ? ' was' : ' were') + ' removed as correlated with a stronger one' + (R.not_in_panel ? ', ' + R.not_in_panel + (R.not_in_panel === 1 ? ' was' : ' were') + ' not in the reference panel' : '') + '.';
    else if (R.rows !== R.kept) t += '\n' + (R.rows - R.kept) + ' of the ' + R.rows + ' rows OpenGWAS sent could not be used (see the warnings after download).';
    t += '\nInstrument strength, F = (beta / SE)²: mean ' + Number(R.f_mean).toFixed(1) + ', minimum ' + Number(R.f_min).toFixed(1) + '.';
    if (R.f_all != null) t += '\nVariance in the exposure explained by these instruments: R² ' + ogwPct(R.r2_total) + ' (from ' + esc(R.r2_from || 'beta, SE and N') + '); overall F ' + Number(R.f_all).toFixed(1) + ' (' + (Number(R.f_n) % 1 ? 'median N per variant ' : 'N ') + Math.round(Number(R.f_n)).toLocaleString() + '). The power of the analysis depends on R² more than on the number of instruments.';
    else if (R.f_why) t += '\nVariance explained and overall F: not available, because ' + esc(R.f_why) + '.';
  } else {
    t = '<b>' + R.found + ' of ' + R.requested + ' instruments found</b> in this outcome (' + R.direct + ' directly, ' + R.by_proxy + ' through proxies' + (R.proxies ? ', r² at least ' + esc(String(R.rsq)) : '') + ')' + (R.missing ? '; ' + R.missing + ' not available' + (R.proxies ? '' : ' (proxies are off)') : '') + '.';
  }
  t += few ? '\nThis is fewer than ' + OGW_FEW + '; most MR methods need more. ' + (ex && R.where === 'list' ? 'Check the dataset ID and the list.' : ex ? 'A less strict P-value threshold (for example 5e-6) or a looser clumping r² finds more, but weaker or less independent, instruments.' : 'Turning proxies on, or a lower proxy r², can find more.') :
    (ex && R.kept < 10 ? '\nFewer than 10: MR-Egger, the median methods and the outlier detectors will be less informative.' : '');
  t += '\nIf this is enough, download it. If not, change a setting and check again.';
  return box(few ? 'var(--warn)' : 'var(--accent)', t);
}
function ogwPct(x) { const v = 100 * Number(x); return (v >= 10 ? v.toFixed(1) : v >= 0.1 ? v.toFixed(2) : v.toPrecision(2)) + '%'; }
// Round 111: earlier checks in this window, newest first; the engine keeps the last 6 per role, so going back sends no new request
function ogwHistLine(h, role) { const R = h.res, x = h.set;
  return role === 'exposure' && x.where === 'list' ? R.listed + ' listed SNPs: ' + R.kept + ' usable' : role === 'exposure' ? 'P < ' + fmtThr(x.p) + ', r² ' + x.r2 + ', ' + Number(x.kb).toLocaleString() + ' kb, ' + x.pop + ', ' + ({ local: 'this computer', server: 'stored clumps', server_live: 'live' }[x.where] || x.where) + ': ' + R.kept + ' instruments' + (R.f_all != null ? ', R² ' + ogwPct(R.r2_total) + ', overall F ' + Number(R.f_all).toFixed(0) : '') :
    (x.proxies ? 'proxies r² ' + x.rsq + ', MAF ' + x.maf : 'no proxies') + ', for ' + x.exposure + ': ' + R.found + ' of ' + R.requested + ' found'; }
function ogwHist(P) { const H = (P.hist || []); if (H.length < 2 && !(H.length === 1 && !ogwFresh(P))) return '';
  const cur = P.check && P.check.sig;
  return '<div style="display:flex;flex-direction:column;gap:6px"><div style="font-size:12px;color:var(--mute)">Checks in this window (newest first). Going back to one sends no new request.</div>' +
    H.slice().reverse().map((h) => { const i = H.indexOf(h), on = h.sig === cur && ogwFresh(P);
      return '<div style="display:flex;align-items:center;gap:10px;font-size:12px"><span class="mono" style="flex:1 1 auto;' + (on ? 'font-weight:600' : 'color:var(--mute)') + '">' + esc(ogwHistLine(h, P.role)) + '</span>' +
        (on ? '<span style="font-size:12px;color:var(--accent)">shown above</span>' : '<button type="button" data-a="ogw_hist" data-v="' + i + '" style="height:28px;padding:0 10px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">Use these settings</button>') + '</div>'; }).join('') + '</div>'; }
// Round 111: reads and checks the window's settings; returns the message to send, or null after showing what is wrong.
function ogwArgs(P) { const g = (id) => { const el = document.getElementById(id); return el ? el.value.trim() : ''; }; P.name = g('og_name'); P.msg = '';
  const bad = (m) => { P.msg = m; render(); return null; };
  if (P.role === 'exposure' && g('og_where') === 'list') { P.where = 'list'; P.pop = g('og_pop') || P.pop; P.snps = g('og_snps'); P.lsrc = g('og_lsrc'); const L = ogwList(P.snps);
    if (L.bad.length) return bad((L.bad.length === 1 ? 'This entry is not an rsID: ' : 'These entries are not rsIDs: ') + L.bad.slice(0, 8).join(', ') + (L.bad.length > 8 ? ' and ' + (L.bad.length - 8) + ' more' : '') + '. Correct or remove ' + (L.bad.length === 1 ? 'it' : 'them') + ' and check again.');
    if (L.ids.length < 2) return bad('Paste at least 2 rsIDs, for example rs1421085 rs17024393.');
    if (L.ids.length > 2000) return bad('The list holds ' + L.ids.length.toLocaleString() + ' SNPs; at most 2,000 can be looked up at once.');
    return { id: P.row.id, p: 5e-8, r2: 0.001, kb: 10000, pop: P.pop, name: P.name, where: 'list', snps: L.ids.join(' '), list_source: P.lsrc, replace: (P.replace && P.replace === P.name) ? P.replace : '', query: P.query || '', typed: P.typed || '', via: P.via || '' }; }
  if (P.role === 'exposure') { P.p = g('og_p'); P.r2 = g('og_r2'); P.kb = g('og_kb'); P.pop = g('og_pop') || P.pop; P.where = ['local', 'server_live', 'server'].indexOf(g('og_where')) >= 0 ? g('og_where') : 'server_live'; const p = numIn(P.p), r2 = numIn(P.r2), kb = numIn(P.kb, true);
    if (!isFinite(p) || p < 1e-30 || p > 1e-3) return bad('The P-value threshold must be a number between 1e-30 and 0.001, for example 5e-8.');
    if (!isFinite(r2) || r2 <= 0 || r2 > 0.5) return bad('The clumping r² must be above 0 and at most 0.5.');
    if (!isFinite(kb) || kb < 10 || kb > 100000) return bad('The clumping window must be between 10 and 100,000 kb.');
    if (P.where === 'local' && !(S.ld && S.ld.plink_version)) return bad('PLINK was not found in this installation, so the variants cannot be clumped on this computer. Choose the OpenGWAS server.');
    if (P.where === 'local' && !(S.ld && S.ld.installed && S.ld.installed[P.pop])) return bad('The ' + P.pop + ' reference panel is not installed. Download it in Settings > Data and access, or choose the OpenGWAS server.');
    return { id: P.row.id, p: p, r2: r2, kb: kb, pop: P.pop, name: P.name, where: P.where, replace: (P.replace && P.replace === P.name) ? P.replace : '', query: P.query || '', typed: P.typed || '', via: P.via || '' }; }
  P.exposure = g('og_exp'); P.proxies = g('og_prox') !== 'no'; P.rsq = g('og_rsq'); P.maf = g('og_maf'); const rs = numIn(P.rsq), mf = numIn(P.maf);
  if (!P.exposure) return bad('Choose the exposure whose instruments should be looked up.');
  if (!isFinite(rs) || rs < 0.5 || rs > 1) return bad('The proxy r² must be between 0.5 and 1.');
  if (!isFinite(mf) || mf <= 0 || mf > 0.5) return bad('The allele frequency limit must be above 0 and at most 0.5.');
  return { id: P.row.id, exposure: P.exposure, proxies: P.proxies, rsq: rs, maf: mf, name: P.name, query: P.query || '', typed: P.typed || '', via: P.via || '' }; }
// Round 119 (I-132): "Did you mean" (spelling, from the saved catalogue) and "Also known as" (EBI OLS, EFO) when the search finds few datasets; each only reruns the search
const sugBtn = (label, v, via) => '<button type="button" data-a="ogw_sug" data-v="' + esc(v) + '" data-via="' + esc(via) + '" style="border:0;background:transparent;color:var(--accent);text-decoration:underline;padding:0;font-size:13px;font-weight:550">' + esc(label) + '</button>';
function ogwSugBlock() { const O = S.ogw, g = O.sug, k = O.aka && O.aka.q === O.q ? O.aka : null; if (!O.q.trim() || (!(g && g.did && g.did.length) && !k)) return '';
  const n = (x) => Number(x).toLocaleString() + ' dataset' + (Number(x) === 1 ? '' : 's');
  const did = g && g.did && g.did.length ? '<div style="font-size:13px"><b>Did you mean:</b> ' + g.did.map((d) => sugBtn(d.trait, d.trait, 'spelling suggestion') + ' <span style="color:var(--mute);font-size:12px">(' + n(d.n) + ', similarity ' + Number(d.score).toFixed(2) + ')</span>').join(' · ') + '</div>' : '';
  const aka = k && k.rows && k.rows.length ? '<div style="font-size:13px"><b>Also known as</b> <span style="color:var(--mute);font-size:12px">(EBI Ontology Lookup Service, EFO' + (k.accessed ? ', looked up ' + esc(k.accessed) : '') + ')</span>: ' + k.rows.map((r) => sugBtn(r.label, r.label, 'other name from EBI OLS (' + (r.term || 'no term ID') + ')') + ' <span class="mono" style="color:var(--mute);font-size:11px">' + esc(r.term || '') + '</span> <span style="color:var(--mute);font-size:12px">(' + n(r.n) + ')</span>').join(' · ') + '</div>' : '';
  const none = k && !(k.rows && k.rows.length) && k.none ? '<div style="font-size:12px;color:var(--mute)">EBI OLS knows ' + k.none + ' other name' + (k.none === 1 ? '' : 's') + ' for this, but none of them finds a dataset in the saved catalogue.</div>' : '';
  const note = k && k.note ? '<div style="font-size:12px;color:var(--mute)">' + esc(k.note) + '</div>' : '';
  return '<div role="status" style="display:flex;flex-direction:column;gap:6px;padding:12px 14px;border-radius:12px;background:var(--panel2)">' + did + aka + none + note + '<div style="font-size:12px;color:var(--mute)">A suggestion only searches again; nothing is chosen for you. Other languages are not supported.</div></div>'; }
function impTraitSug(F) { const g = S.imp && S.imp.tsug; if (!g || g.q !== (F.source_trait || '') || !g.rows.length) return '';
  return '<div style="font-size:12px;color:var(--mute);margin-top:6px">OpenGWAS catalogue names spelled like this: ' + g.rows.map((r) => '<button type="button" data-a="imp_tsug" data-v="' + esc(r.trait) + '" style="border:0;background:transparent;color:var(--accent);text-decoration:underline;padding:0;font-size:12px">' + esc(r.trait) + '</button>').join(' · ') + '. Use one only if it is the same trait as in your file.</div>'; }
// Round 119 (I-151): datasets side by side when several match a trait, with overlap signs against the Data library and a fixed-rule suggestion
function ogwCmpBar() { const O = S.ogw, n = Object.keys(O.cmpSel || {}).filter((k) => O.cmpSel[k]).length;
  const b = (l, a, on) => '<button type="button" data-a="' + a + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550;font-size:13px' + (on ? '' : ';opacity:.5') + '"' + (on ? '' : ' disabled') + '>' + l + '</button>';
  return '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center;font-size:12px;color:var(--mute)"><span style="flex:1 1 260px">Several datasets match. Tick Compare on two or more (up to 6) to see them side by side, with signs of sample overlap with your Data library.</span>' +
    b(n >= 2 ? 'Compare ' + n + ' datasets' : 'Compare ticked datasets', 'ogw_cmp_go', n >= 2 && n <= 6) + b('Compare the first ' + Math.min(5, O.res.length), 'ogw_cmp_top', !O.cmpBusy) + (n ? b('Clear ticks', 'ogw_cmp_clear', true) : '') + '</div>' + ogwCmpCard(); }
function ogwCmpCard() { const C = S.ogw.cmp; if (!C) return ''; if (!C.ok) return '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(C.msg || '') + '</div>';
  const R = C.res, rows = R.rows || [], sid = R.suggestion && R.suggestion.id, nf = (x) => (x == null || x === '' || !isFinite(Number(x))) ? 'not stated' : Number(x).toLocaleString();
  const line = (lab, f) => '<tr><th scope="row" style="text-align:left;padding:6px 10px;font-weight:550;white-space:nowrap">' + lab + '</th>' + rows.map((r) => '<td style="padding:6px 10px;vertical-align:top' + (r.id === sid ? ';background:var(--panel)' : '') + '">' + f(r) + '</td>').join('') + '</tr>';
  const tbl = '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:12px;min-width:100%"><caption style="text-align:left;font-size:12px;color:var(--mute);padding:4px 0">Catalogue information as OpenGWAS lists it. The shaded column is the fixed-rule suggestion.</caption><thead><tr><th></th>' + rows.map((r) => '<th scope="col" style="text-align:left;padding:6px 10px;vertical-align:bottom' + (r.id === sid ? ';background:var(--panel)' : '') + '"><span style="display:block">' + esc(r.trait) + '</span><span class="mono" style="font-size:11px;color:var(--mute)">' + esc(r.id) + '</span>' + (r.id === sid ? '<span class="mono" style="display:block;font-size:10px;color:var(--accent)">SUGGESTED</span>' : '') + '</th>').join('') + '</tr></thead><tbody>' +
    line('Rank by the rules', (r) => String(r.rank)) + line('Sample size (N)', (r) => nf(r.n)) + line('Cases / controls', (r) => r.ncase ? nf(r.ncase) + ' / ' + nf(r.ncontrol) : r.continuous === true ? 'none (continuous trait' + (r.unit ? ', unit ' + r.unit : '') + ')' : 'not stated in the catalogue') + line('Effective N', (r) => r.neff == null || r.neff === '' || !isFinite(Number(r.neff)) ? 'unknown (cases and controls not both stated, or the kind of trait is not stated); ranked after known values' : Number(r.neff).toLocaleString()) +
    line('Ancestry', (r) => esc(r.population || r.ancestry || 'not stated') + (r.anc_match === false ? ' <span style="color:var(--warn)">(differs from your library)</span>' : '')) + line('Sex', (r) => esc(r.sex || 'not stated')) + line('Build', (r) => esc(r.build || 'not stated')) + line('Year', (r) => esc(r.year || 'not stated')) +
    line('Variants', (r) => nf(r.nsnp) + (r.genome_wide === false ? ' <span style="color:var(--warn)">(not genome-wide)</span>' : '')) + line('Consortium', (r) => esc(r.consortium || 'not stated')) + line('Author', (r) => esc(r.author || 'not stated')) + line('Unit', (r) => esc(r.unit || 'not stated')) + line('UK Biobank', (r) => r.ukb ? 'yes' : 'no sign') +
    line('Overlap with this study and your library', (r) => { const own = r.risks_own || r.risks || []; return own.length ? own.map((x) => '<span style="display:block;color:var(--warn)">' + esc(x) + '</span>').join('') : !R.lib_n ? 'library empty' : (R.shared_risks || []).length ? 'only the signs above, shared by all' : 'no sign'; }) + line('', (r) => '<span style="display:flex;gap:6px;flex-wrap:wrap"><button type="button" data-a="ogw_use_ex" data-v="' + esc(r.id) + '" style="font-size:12px">Use as exposure</button><button type="button" data-a="ogw_use_out" data-v="' + esc(r.id) + '" style="font-size:12px">Use as outcome</button></span>') + '</tbody></table></div>';
  const shared = (R.shared_risks || []).length ? '<div role="note" style="font-size:12px;color:var(--warn)"><b>Every dataset compared here:</b>' + R.shared_risks.map((x) => '<span style="display:block">' + esc(x) + '</span>').join('') + '</div>' : '';   // Round 119 (I-222)
  return '<div role="region" aria-label="Dataset comparison" style="display:flex;flex-direction:column;gap:8px;padding:14px;border-radius:12px;background:var(--panel2)"><div style="display:flex;justify-content:space-between;gap:10px"><b>Compare datasets</b><button type="button" data-a="ogw_cmp_close" aria-label="Close the comparison" style="border:0;background:transparent;color:var(--mute)">Close</button></div>' + shared + tbl +
    '<div style="font-size:13px">' + esc(R.suggestion.text) + '</div><details style="font-size:12px;color:var(--mute)"><summary>The fixed rules, in order</summary>' + (R.rules || []).map((x) => '<div>' + esc(x) + '</div>').join('') + '<div>Overlap is judged from catalogue information only (dataset, UK Biobank, consortium, author and year); the Data library has ' + R.lib_n + ' dataset' + (R.lib_n === 1 ? '' : 's') + '. Sample overlap biases two-sample MR toward the observational association.</div></details></div>'; }
// Round 124 (I-510): the rows of the last search are cleared as a new one is sent, so an older result is never read as the answer to the query now in the box.
function ogwSearch() { const O = S.ogw; O.res = null; O.total = 0; O.hidMr = 0; O.sug = null; O.busySearch = true; send('ogw_search', { q: O.q, pop: O.pop, min_n: numIn(O.minN, true) || 0, mr_only: O.mr, kind: O.kind }); }
function ogwNote(m) { return m.ok ? '' : m.msg; }
const OGW_WAIT = 'The download from OpenGWAS is still going on, so this window stays open until it ends.';
const OGW_FEW = 3;   // Round 109: fewer independent instruments than this keeps the download window open
function ogwDone(m) {
  const O = S.ogw; O.busyDl = false;
  if (!m.ok) { if (O.panel) O.panel.msg = m.msg; else S.notice = { kind: 'err', msg: m.msg }; render(); return; }
  const rec = m.rec, p = O.panel;
  if (rec && rec.role === 'exposure' && p && Number(rec.rows_kept) < OGW_FEW) {   // Round 109: too few instruments: the window stays open to search again with another cut point
    S.lib = m.items || S.lib; S.tmpls = m.templates || S.tmpls; if (m.catalogue) S.cat = m.catalogue; p.replace = rec.trait; p.name = rec.trait; pendAdd(rec.trait, rec.role, S.backKey);
    p.msg = p.where === 'list' ? 'Only ' + rec.rows_kept + ' of the listed SNPs could be used. Most MR methods need at least ' + OGW_FEW + '. Change the list and press Check instruments again: a new download replaces this one. Or close the window to keep it.' : 'Only ' + rec.rows_kept + ' independent instrument' + (Number(rec.rows_kept) === 1 ? '' : 's') + ' passed P < ' + fmtThr(p.p) + '. Most MR methods need at least ' + OGW_FEW + '. Change the P cut point (for example 5e-6) and press Check instruments again: a new download replaces this one. Or close the window to keep it.'; p.check = null;
    render(); return; }
  O.panel = null; S.lib = m.items || S.lib; S.tmpls = m.templates || S.tmpls; if (m.catalogue) S.cat = m.catalogue;
  if (rec && rec.trait) pendAdd(rec.trait, rec.role, S.backKey);   // I-46: selected in the study's column for its role when its Data step is shown again
  let t;
  if (rec.role === 'exposure') t = (m.reused ? 'Already in your Data library: ' : 'Downloaded: ') + rec.trait + '. ' + (rec.clump ? rec.clump.candidates + ' variants below the threshold were clumped on this computer: ' + rec.clump.clumped + ' removed as correlated with a stronger variant, ' + rec.clump.not_in_panel + ' not in the reference panel (removed), ' + rec.rows_kept + ' independent instruments kept' + (rec.rows_in_file !== rec.clump.candidates ? ' (' + (rec.rows_in_file - rec.clump.candidates) + ' unusable rows dropped before clumping, see the warnings in the library)' : '') : rec.listed ? rec.rows_kept + ' of the ' + rec.listed.listed + ' listed SNPs, with their effects in this dataset (not clumped)' : rec.rows_kept + ' independent instruments' + (rec.rows_in_file !== rec.rows_kept ? ' (' + (rec.rows_in_file - rec.rows_kept) + ' dropped, see the warnings in the library)' : '')) + '. It is now offered as an exposure in a new study.';
  else { const l = rec.lookup || {}; t = (m.reused ? 'Already in your Data library: ' : 'Downloaded: ') + rec.trait + '. ' + l.found + ' of ' + l.requested + ' instruments found (' + l.direct + ' directly, ' + l.by_proxy + ' through proxies)' + (l.missing ? ', ' + l.missing + ' not available in this outcome' : '') + '. It is now offered as an outcome. For another OpenGWAS exposure MR Studio looks it up again before Check.'; }
  S.notice = { kind: 'ok', msg: t }; render();
}
// ---- Round 75: complete GWAS inside the app (OpenGWAS GWAS-VCF downloads and VCF imports) -------------------------------------
// Before a download the engine asks OpenGWAS for the file's size and compares it with the free space of the disk that holds the
// Data library; a download that does not fit cannot start. Downloads and VCF imports run in the background and are listed in the
// Data library with their progress, and can be stopped, resumed (a new link is asked for) or removed.
const fmtB = (b) => (b == null || !isFinite(b)) ? 'unknown' : (b >= 1073741824 ? (b / 1073741824).toFixed(1) + ' GB' : Math.max(0, Math.round(b / 1048576)) + ' MB');
function fgActive() { return (S.fgjobs || []).some((j) => j.state === 'running'); }
function fgPoll() { clearTimeout(S._fgT); if (fgActive()) S._fgT = setTimeout(() => send('fullgwas_status', {}), 3000); }
function fgOpen(id, trait) { S.fg = { id: id, trait: trait || id, busy: true, plan: null, msg: '', keep: true, name: '' }; send('fullgwas_plan', { id: id }); render(); }
// Round 80: one narration box (and clock) per kind of wait, in every kind of study. Each engine message names the action that sent it;
// the action's group decides the box: the Check step (data preparation and the checks), the run, a sensitivity rerun, the outlier
// analysis, the publication package, an OpenGWAS download, and the analyses after a run. Before, all waits shared one box, so a run
// showed the Check step's clock, and news from one wait could land in another's box.
const LIVE_GROUP = { facts: 'check', mv_prepare: 'check', med_prepare: 'check', bidir_prepare: 'check', out_prepare: 'check', run_all: 'run', run_pair: 'run', build_package: 'publish',
  ogw_dl_exposure: 'ogw', ogw_dl_outcome: 'ogw', ogw_check_exposure: 'ogw', ogw_check_outcome: 'ogw', run_sens: 'sens', run_outliers: 'outliers', mediation: 'results', bidir_cml: 'results', instruments: 'review',
  run_harm: 'sens',  run_ties: 'sens', compare_default: 'compare', init: 'startup', diagnostics: 'startup' };
const LIVE_PREP = ['mv_prepare', 'med_prepare', 'bidir_prepare', 'out_prepare'];   // the checks follow in the same box
S.lives = {}; S._pin = {}; S._top = {};
function liveOpen(g) { const L = { open: true, t0: Date.now(), lines: [], typed: 0, stopped: false }; S.lives[g] = L; S._pin[g] = true; liveTick(); return L; }
function liveEnd(g) { const L = S.lives[g]; if (L && L.open) { L.open = false; L.end = Date.now(); const ll = L.lines; if (ll.length) ll[ll.length - 1].done = L.end; } }
function liveEndAll(keep) { Object.keys(S.lives).forEach((g) => { if (g !== keep) liveEnd(g); }); }
// Round 113: the run's position inside the running pair, from the engine's own lines (for the time estimate)
function runTrack(msg) { const r = S.run, a = /^Method (\d+) of (\d+): /.exec(msg);
  if (a) { r.mk = Number(a[1]); r.mn = Number(a[2]); r.ph = 'run'; r.mkT = Date.now(); if (r.mk === 1 || !r.m1t) r.m1t = Date.now(); return; }
  const fin = /\((\d+) of (\d+)\)\s*$/.exec(msg); if (fin && r.ph === 'run' && !/^Replay/.test(msg)) { r.fk = Number(fin[1]); r.fkT = Date.now(); }   // Round 116 (I-4): methods finished so far
  if (/^Replay check/.test(msg)) { if (r.ph !== 'replay') { r.ph = 'replay'; r.rk = 0; r.rpT = Date.now(); r.rpTot = null; } const b = /\((\d+) of (\d+)\)\s*$/.exec(msg) || /method (\d+) of (\d+)/.exec(msg); if (b) { if (Number(b[1]) !== r.rk) r.rkT = Date.now(); r.rk = Number(b[1]); r.rn = Number(b[2]); } } }
function liveAdd(msg, why, act) { const g = LIVE_GROUP[act] || 'other';
  if (act === 'run_all' && S.run && S.run.state === 'running' && typeof runTrack === 'function') runTrack(String(msg || ''));
  const L = (S.lives[g] && S.lives[g].open) ? S.lives[g] : liveOpen(g);   // news after a box closed starts a new box and clock
  const last = L.lines[L.lines.length - 1];
  // Round 119 (I-351): "Searching the GWAS Catalog (2 of 38)" after "(1 of 38)" updates that line, so it ends at "(38 of 38)", not one line each
  const pre = (x) => { const r = /^(.*) \((\d+) of (\d+)\)$/.exec(x || ''); return r ? r[1] + '|' + r[3] : null; };
  if (last && pre(msg) && pre(msg) === pre(last.msg)) { last.msg = String(msg); L.typed = last.msg.length; if (!S._quiet) liveTick(); return; }
  if (last) last.done = Date.now();
  L.lines.push({ msg: String(msg || ''), why: String(why || ''), t: Date.now() }); L.typed = S._quiet ? L.lines[L.lines.length - 1].msg.length : 0; if (!S._quiet) liveTick(); }   // Round 90: news filed into a study set aside is complete, not typed
const clock24 = (d) => [d.getHours(), d.getMinutes(), d.getSeconds()].map((v) => String(v).padStart(2, '0')).join(':');   // Round 80: one time format (the engine's)
const fmtDur = (x) => { x = Math.round(Number(x) || 0); return x < 60 ? x + ' s' : Math.floor(x / 60) + ' min ' + String(x % 60).padStart(2, '0') + ' s'; };   // Round 80
setInterval(() => { S._beat = Date.now(); }, 1000);   // Round 80: a heartbeat; a gap means the window was asleep (locked screen)
const mmss = (ms) => { const s = Math.max(0, Math.floor(ms / 1000)); return Math.floor(s / 60) + ':' + String(s % 60).padStart(2, '0'); };
// The list follows the newest line unless the user has scrolled up to read; the position is kept across redraws
function liveFollow() { Object.keys(S.lives).forEach((g) => { const el = document.getElementById('live_list_' + g); if (!el) return;
  if (!el._f) { el._f = true; el.addEventListener('scroll', () => { S._pin[g] = el.scrollTop + el.clientHeight >= el.scrollHeight - 24; S._top[g] = el.scrollTop; }); }
  if (S._pin[g] === false) el.scrollTop = S._top[g] || 0; else el.scrollTop = el.scrollHeight; }); }
// Round 119 (I-381): "no news from R for 1 min" told the user nothing they could use; it now says the step is long, that this is normal, and what they can do
function quietTxt(m, g) { return 'This step is taking a while (' + m + ' min so far). That is normal for large data, slow methods or a busy OpenGWAS; the list moves on when it finishes.' + (g === 'run' ? ' If you think it is stuck, press Stop.' : ''); }
function liveTick() {
  liveFollow(); clearTimeout(S._liveT); let typing = false, any = false;
  Object.keys(S.lives).forEach((g) => { const L = S.lives[g]; if (!L.open) return; any = true;
    const cur = L.lines[L.lines.length - 1], full = cur ? cur.msg : '';
    if (cur && L.typed < full.length) { typing = true; L.typed = Math.min(full.length, L.typed + 2); const el = document.getElementById('live_typing_' + g); if (el) el.textContent = full.slice(0, L.typed); if (L.typed >= full.length) { const w = document.getElementById('live_why_' + g); if (w) w.style.opacity = 1; } }
    const a = document.getElementById('live_all_' + g), b = document.getElementById('live_step_' + g); if (a) a.textContent = mmss(Date.now() - L.t0); if (b && cur) b.textContent = mmss(Date.now() - cur.t);
    // Round 119 (I-241): the "Preparing the next step" time and the "no news from R" minutes moved only when the page was drawn again
    const p = document.getElementById('live_prep_' + g); if (p && cur && cur.done) p.textContent = mmss(Date.now() - cur.done);
    const quiet = Date.now() - (cur ? Math.max(cur.t || 0, cur.done || 0) : L.t0), q = document.getElementById('live_quiet_' + g);
    if (quiet > 60000) { const txt = quietTxt(Math.floor(quiet / 60000), g); if (q) q.textContent = txt; else if (L._q !== Math.floor(quiet / 60000) && document.getElementById('live_all_' + g)) { L._q = Math.floor(quiet / 60000); S._liveRender = true; } } });
  const pe = document.getElementById('pkg_el'), PL = S.lives.publish; if (pe && PL && PL.open) pe.textContent = mmss(Date.now() - PL.t0);   // Round 119 (I-380)
  if (S._liveRender) { S._liveRender = false; render(); }
  S._liveT = any ? setTimeout(liveTick, typing ? 28 : 1000) : null;   // Round 119 (I-230): null when no box ticks, so a box shown later starts the clock
}
function ogwWaitNote() { const L = S.lives && S.lives.ogw, el = L && L.t0 ? (Date.now() - L.t0) / 1000 : 0;
  if (el > 600) return 'Keep this window open. It has taken over 10 minutes: OpenGWAS may be busy. You can Cancel and try again later; nothing is saved until you download, and the check counts as one request.';
  if (el > 60) return 'Keep this window open. Still working: OpenGWAS answers in one go, so progress per variant cannot be shown. Proxy searches are slow, most of all for a dataset with few variants; up to about 10 minutes is normal.';
  return 'Keep this window open.'; }
setInterval(() => { if (S.ogw && S.ogw.busyDl && S.ogw.panel && !S.dialog && S.screen === 'library') render(); }, 20000);   // Round 116 (I-17): the waiting note follows the elapsed time
function vLiveG(g, fallback, foot, compact) { return vLive(fallback, foot, compact, g); }
function vLive(fallback, foot, compact, g) {
  // Round 119 (I-230): a box shown for a job whose live group was never opened got a new start time at every render, so its elapsed time
  // stayed 0:00; the group is now kept from the first time it is shown, and the client clock ticks it (liveTick)
  if (!S.lives[g]) { S.lives[g] = { open: true, t0: Date.now(), lines: [], typed: 0 }; if (!S._liveT) S._liveT = setTimeout(liveTick, 1000); }
  const L = S.lives[g], n = L.lines.length, cur = L.lines[n - 1];
  // Round 118 (I-89): a box whose job is still running is never shown as finished, and always has one live line
  const busy = (g === 'sens' && !!S.sensBusy) || (g === 'run' && !!S.run && S.run.state === 'running'), closed = L.open === false && !busy, upto = closed ? n : n - 1;   // Round 80: a finished box lists every line, with no line still being typed
  // Round 113: a method that did not finish gets a cross, on its own line and on the line that started it, instead of a check mark
  // I-408: a screen source that fell short ("GWAS Catalog did not finish: ...") also crosses the lines that searched it ("Searching the GWAS Catalog (1 of 361)")
  const badM = L.lines.map((x) => (/^(.+?) did not finish: /.exec(x.msg) || [])[1]).filter(Boolean), srch = (msg) => (/^Searching (?:the )?(.+?) \(\d+ of \d+\)$/.exec(msg) || [])[1];
  const isBad = (msg) => / did not finish: /.test(msg) || (/^Method \d+ of \d+: (.+)$/.test(msg) && badM.indexOf(/^Method \d+ of \d+: (.+)$/.exec(msg)[1]) >= 0) || (!!srch(msg) && badM.indexOf(srch(msg)) >= 0);
  const past = L.lines.slice(compact ? Math.max(0, upto - 4) : 0, upto).filter((x) => !(closed && / is still running \(/.test(x.msg))).map(   // Round 91: a finished box drops the passing 'still running' notes   // Round 80: the whole log (a scrollable list), the short tail only in compact boxes
    (x) => '<li style="display:flex;gap:10px;align-items:flex-start;color:var(--mute)">' + (isBad(x.msg) ? '<span aria-label="did not finish" style="color:var(--warn);flex:none;font-weight:700">' + IC_NO + '</span>' : '<span aria-hidden="true" style="color:var(--accent);flex:none">' + IC_OK + '</span>') + '<span style="flex:1;min-width:0">' + esc(x.msg) + '</span><span class="mono" style="flex:none;font-size:11px">' + mmss((x.done || Date.now()) - x.t) + '</span></li>').join('');
  const now = closed ? '' : cur ? '<li style="display:flex;gap:10px;align-items:flex-start"><span class="live-dot" aria-hidden="true"></span><span style="flex:1;min-width:0"><span id="live_typing_' + g + '" style="font-weight:550">' + esc(cur.msg.slice(0, L.typed)) + '</span><span class="live-caret" aria-hidden="true">▍</span>' +
    (cur.why ? '<div id="live_why_' + g + '" style="font-size:12px;color:var(--mute);margin-top:4px;transition:opacity .6s;opacity:' + (L.typed >= cur.msg.length ? 1 : 0) + '">' + esc(cur.why) + '</div>' : '') + '</span><span class="mono" style="flex:none;font-size:11px;color:var(--mute)" id="live_step_' + g + '">' + mmss(Date.now() - cur.t) + '</span></li>' :
    '<li style="display:flex;gap:10px;align-items:center"><span class="live-dot" aria-hidden="true"></span><span>' + esc(fallback) + '</span></li>';
  const last = cur ? Math.max(cur.t || 0, cur.done || 0) : L.t0, quiet = closed ? 0 : Date.now() - last;
  const wait = closed || !cur ? '' : (cur.done ? '<li style="display:flex;gap:10px;align-items:flex-start"><span class="live-dot" aria-hidden="true"></span><span style="flex:1;min-width:0">Preparing the next step</span><span class="mono" style="flex:none;font-size:11px;color:var(--mute)" id="live_prep_' + g + '">' + mmss(Date.now() - cur.done) + '</span></li>' : '') +
    (quiet > 60000 ? '<li style="display:flex;gap:10px;align-items:center;color:var(--warn)"><span class="live-dot" aria-hidden="true"></span><span style="flex:1" id="live_quiet_' + g + '">' + quietTxt(Math.floor(quiet / 60000), g) + '</span>' + (g === 'run' ? '<button type="button" data-a="run_stop" style="height:28px;padding:0 10px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">Stop</button>' : '') + '</li>' : '');
  return '<style>.live-dot{flex:none;width:10px;height:10px;margin-top:5px;border-radius:50%;background:var(--accent);animation:livepulse 1.2s ease-in-out infinite}@keyframes livepulse{0%,100%{opacity:1;transform:scale(1)}50%{opacity:.35;transform:scale(.7)}}.live-caret{color:var(--accent);animation:liveblink 1s steps(1) infinite;margin-left:1px}@keyframes liveblink{50%{opacity:0}}@media (prefers-reduced-motion:reduce){.live-dot,.live-caret{animation:none}}</style>' +
    '<div role="status" aria-live="polite" style="box-sizing:border-box;padding:20px 24px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:14px">' +
    '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px 16px"><span class="mono" style="color:' + (closed && L.stopped ? 'var(--warn)' : 'var(--accent)') + '">' + (closed ? (L.stopped ? 'STOPPED' : 'DONE') : 'WORKING') + '</span><span style="flex:1 1 200px;font-size:13px;color:var(--mute)">' + esc(closed ? (L.stopped ? 'Stopped: the background task did not finish (see the message above).' : 'Finished.') : fallback) + '</span><span class="mono" style="font-size:12px;color:var(--mute)">elapsed <span id="live_all_' + g + '">' + mmss((L.end || Date.now()) - L.t0) + '</span></span></div>' +
    '<ol id="live_list_' + g + '" style="list-style:none;margin:0;padding:0 4px 0 0;display:flex;flex-direction:column;gap:10px;font-size:13px;max-height:' + (compact ? 'none' : '420px') + ';overflow-y:auto">' + past + now + wait + '</ol>' +
    '<div style="font-size:12px;color:var(--mute)">' + (closed ? '' : foot == null ? 'The checks will appear here when it is done. You can leave this screen; the work continues.' : foot) + (cur && Date.now() - cur.t > 20000 && /OpenGWAS|Looking up|Asking/.test(cur.msg) ? ' This step waits for OpenGWAS, which can be slow when it is busy.' : '') + '</div></div>';
}
function vFgPanel() {
  const F = S.fg; if (!F) return '';
  const P = F.plan; let body = '';
  if (!P && F.busy) body = '<div role="status" style="font-size:13px;color:var(--mute)">Asking OpenGWAS for the file and its size, and checking the free space on this computer…</div>';
  else if (P) {
    const col = P.level === 'ok' ? 'var(--accent)' : 'var(--warn)';
    const lab = { ok: 'ENOUGH SPACE', warn: 'LITTLE SPACE LEFT', block: 'NOT ENOUGH SPACE', unknown: 'SPACE NOT CHECKED IN ADVANCE' }[P.level] || '';
    const row = (k, v) => '<div style="display:flex;flex-wrap:wrap;gap:4px 12px;font-size:13px"><span style="flex:0 0 170px;color:var(--mute)">' + k + '</span><span class="mono" style="flex:1 1 200px;min-width:0;word-break:break-word">' + v + '</span></div>';
    body = '<div style="display:flex;flex-direction:column;gap:6px">' + row('File', esc(P.id) + '.vcf.gz (GWAS-VCF)') +
      row('Download size', fmtB(P.bytes) + (P.have_bytes > 0 ? ' (' + fmtB(P.have_bytes) + ' already downloaded)' : '')) + row('Variants', P.nsnp ? Number(P.nsnp).toLocaleString() : 'not listed') +
      row('Standard copy', 'about ' + fmtB(P.std_bytes)) + row('Space needed', 'about ' + fmtB(P.need_bytes)) + row('Free on this disk', fmtB(P.free_bytes)) + row('Saved in', esc(P.folder)) +
      row('Memory while reading', 'about ' + Number(P.mem_gb || 0).toFixed(1) + ' GB') + '</div>' +
      '<div role="' + (P.level === 'ok' ? 'status' : 'alert') + '" style="padding:12px 14px;border-radius:12px;border:1px solid ' + col + ';font-size:13px"><div class="mono" style="font-size:11px;color:' + col + ';margin-bottom:4px">' + lab + '</div>' + esc(P.msg) + '</div>' +
      (P.mem_msg ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);font-size:13px">' + esc(P.mem_msg) + '</div>' : '') +
      (P.existing ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);font-size:13px">The complete GWAS of ' + esc(P.id) + ' is already in your Data library as "' + esc(P.existing) + '".</div>' :
        ogF('Name in your Data library', '', '<input id="fg_name" maxlength="60" value="' + esc(F.name || P.name || '') + '" style="' + INP + '">') +
        '<div style="display:flex;flex-direction:column;gap:6px"><button type="button" role="switch" aria-checked="' + F.keep + '" data-a="fg_keep" style="align-self:flex-start;height:40px;padding:0 14px;border-radius:12px;border:1px solid ' + (F.keep ? 'var(--accent)' : 'var(--line)') + ';background:' + (F.keep ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-weight:550;font-size:13px">' + (F.keep ? IC_OK + ' ' : '') + 'Keep the original VCF file (' + fmtB(P.bytes) + ')</button>' +
        '<div style="font-size:12px;color:var(--mute)">' + (F.keep ? 'Kept next to the standard copy, to share it or to read it with other software.' : 'Deleted after reading. Its SHA-256 and the dataset ID are recorded, so the same file can be downloaded again.') + '</div></div>') +
      '<div style="font-size:12px;color:var(--mute)">' + esc(P.note) + ' Once saved, it can be an outcome for any exposure, an exposure (clumped on this computer with the 1000 Genomes panel), and it lets LD score regression, MRlap, MR-APSS, CAUSE and LHC-MR run on pairs made from your OpenGWAS downloads of ' + esc(P.id) + '.</div>';
  }
  const can = P && P.level !== 'block' && !P.existing && !F.busy;
  return '<div class="modal-bg" data-a="fg_close_bg"><div role="dialog" aria-modal="true" aria-label="Download the complete GWAS" style="width:100%;max-width:600px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:16px">' +
    '<div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">COMPLETE GWAS</div><div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + esc(F.trait) + '</div><div class="mono" style="font-size:11px;color:var(--mute);margin-top:4px">' + esc(F.id) + ' · every variant, as needed by the analyses of the complete GWAS</div></div>' + body +
    (F.msg ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);white-space:pre-wrap;font-size:13px">' + esc(F.msg) + '</div>' : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:10px;justify-content:flex-end">' + ghost('Close', 'fg_close') + (P && !P.existing ? cta(F.busy ? 'Starting…' : (P.have_bytes > 0 ? 'Continue the download' : 'Download'), 'fg_go', '', can ? '' : 'opacity:.5;pointer-events:none') : '') + '</div></div></div>';
}
function vFgJobs() {
  const J = S.fgjobs || []; if (!J.length) return '';
  const item = (j) => {
    const run = j.state === 'running', dl = run && j.step === 'downloading', pct = j.bytes ? Math.min(100, 100 * (j.done_bytes || 0) / j.bytes) : null;
    const what = j.state === 'done' ? (j.msg || 'Saved.') : j.state === 'error' ? 'Stopped: ' + (j.msg || 'unknown error') : j.state === 'cancelled' ? (j.msg || 'Stopped.') :
      (dl ? 'Downloading: ' + fmtB(j.done_bytes) + ' of ' + fmtB(j.bytes) + (pct != null ? ' (' + Math.floor(pct) + '%)' : '') : j.step === 'reading' ? 'Reading the VCF: ' + Number(j.rows || 0).toLocaleString() + ' rows so far' : j.step === 'saving' ? 'Saving the standard copy' : 'Starting');
    const tag = { running: 'RUNNING', done: 'SAVED', error: 'STOPPED', cancelled: 'PAUSED' }[j.state] || '';
    const btns = run ? ghost('Stop', 'fg_cancel', j.key, 'height:36px;padding:0 14px;font-size:13px') :
      (j.state !== 'done' && (j.mode === 'opengwas') ? ghost('Resume', 'fg_resume', j.key, 'height:36px;padding:0 14px;font-size:13px') : '') + ghost(j.state === 'done' ? 'Clear' : 'Remove', 'fg_discard', j.key, 'height:36px;padding:0 14px;font-size:13px');
    return '<div style="display:flex;flex-direction:column;gap:8px;padding:14px 16px;border-radius:14px;background:var(--panel2)"><div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px"><span style="flex:1 1 240px;min-width:0"><span style="display:block;font-weight:600">' + esc(j.name || j.key) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + esc((j.id ? j.id + ' · ' : '') + (j.mode === 'local' ? 'VCF file' : 'OpenGWAS')) + '</span></span>' +
      '<span class="mono" style="font-size:11px;color:' + (j.state === 'error' ? 'var(--warn)' : 'var(--accent)') + '">' + tag + '</span>' + btns + '</div>' +
      (dl && pct != null ? '<div role="progressbar" aria-valuemin="0" aria-valuemax="100" aria-valuenow="' + Math.floor(pct) + '" style="height:6px;border-radius:3px;background:var(--line);overflow:hidden"><div style="height:100%;width:' + pct.toFixed(1) + '%;background:var(--accent)"></div></div>' : '') +
      '<div style="font-size:12px;color:' + (j.state === 'error' ? 'var(--warn)' : 'var(--mute)') + '">' + esc(what) + '</div></div>';
  };
  return '<section style="display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2('Complete GWAS downloads') + '</div>' + J.map(item).join('') +
    '<div style="font-size:12px;color:var(--mute);padding:0 4px">Downloads continue in the background while you work. If MR Studio or the computer is closed, Resume continues where the download stopped.</div></section>';
}
// A GWAS-VCF chosen in "Import a GWAS file": read by its own reader (no column mapping); the facts the header does not give are asked here.
function vVcfPanel() {
  const V = S.vcf; if (!V) return '';
  const h = V.head || {}, bin = V.kind === 'binary', hasN = (h.format || []).indexOf('SS') >= 0;
  const sel = (id, opts, val) => '<select id="' + id + '" style="' + INP + '">' + opts.map((o) => '<option value="' + esc(o[0]) + '"' + (o[0] === val ? ' selected' : '') + '>' + esc(o[1]) + '</option>').join('') + '</select>';
  return '<div class="modal-bg" data-a="vcf_close_bg"><div role="dialog" aria-modal="true" aria-label="Import a GWAS-VCF file" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:16px">' +
    '<div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">GWAS-VCF FILE</div><div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + esc(h.name || '') + '</div><div class="mono" style="font-size:11px;color:var(--mute);margin-top:4px">' + fmtB(h.size) + ' · fields ' + esc((h.format || []).join(':')) + (h.variants ? ' · ' + Number(h.variants).toLocaleString() + ' variants listed' : '') + (h.build ? ' · ' + esc(h.build) : '') + '</div></div>' +
    '<div style="font-size:13px;color:var(--mute)">MR Studio reads the effect (ES), standard error (SE), P value (LP), allele frequency (AF) and sample size (SS) of every variant. The effect belongs to the ALT allele. The whole genome-wide file is kept, so it can be an outcome for any exposure, an exposure clumped on this computer, and a complete GWAS for LD score regression, MRlap, MR-APSS, CAUSE and LHC-MR.</div>' +
    ogF('Name in your Data library', '', '<input id="vcf_name" maxlength="60" value="' + esc(V.name) + '" style="' + INP + '">') +
    ogF('Ancestry of the GWAS sample', 'Used to choose the 1000 Genomes panel when the file is clumped as an exposure.', sel('vcf_anc', OGW_POPS, V.anc)) +
    ogF('Type of trait', h.kind ? 'Read from the file header.' : 'The file header does not say.', sel('vcf_kind', [['continuous', 'Continuous'], ['binary', 'Binary (cases and controls)']], V.kind)) +
    (bin ? '<div style="display:grid;grid-template-columns:1fr 1fr;gap:12px">' + ogF('Cases', '', '<input id="vcf_nc" inputmode="numeric" value="' + esc(V.ncase) + '" style="' + INP + '">') + ogF('Controls', '', '<input id="vcf_nn" inputmode="numeric" value="' + esc(V.ncontrol) + '" style="' + INP + '">') + '</div>' : '') +
    (hasN ? '' : ogF('Total sample size', 'The file has no sample size field (SS). Methods that need N use this value.', '<input id="vcf_n" inputmode="numeric" value="' + esc(V.n) + '" style="' + INP + '">')) +
    (V.msg ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);font-size:13px">' + esc(V.msg) + '</div>' : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:10px;justify-content:flex-end">' + ghost('Cancel', 'vcf_close') + cta(V.busy ? 'Starting…' : 'Read and save', 'vcf_go', '', V.busy ? 'opacity:.5;pointer-events:none' : '') + '</div></div></div>';
}
function vLibrary() {
  const rows = (list, t) => '<section style="flex:1 1 300px;min-width:0;display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2(t) + '</div>' + list.map((r) => '<div style="display:flex;align-items:center;gap:12px;padding:14px;border-radius:14px;background:var(--panel);border:1px solid var(--line)"><span style="flex-grow:1;min-width:0"><span style="display:block;font-weight:550">' + esc(r.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + esc(r.src) + ' · <span title="' + esc(IMP_HELP.n_rule) + '">N ' + esc(r.n) + '</span>' + (r.pub ? ' · ' + esc(r.pub) : '') + '</span></span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">' + esc(r.anc) + '</span></div>').join('') + '</section>';
  const shownLib = libShown();
  const mine = !S.lib.length && rootGone() ? '<div style="color:var(--mute)">Your files cannot be shown, because the studies folder, which holds the data library, was not found.</div>' : S.lib.length ? (shownLib.length ? '' : '<div style="color:var(--mute);padding:4px">No dataset matches. Try fewer words or another filter.</div>') + shownLib.map((r) => '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel);border:1px solid ' + (S.pick.library[r.trait] ? 'var(--accent)' : 'var(--line)') + '">' + libCheck(r) + '<span style="flex:1 1 220px;min-width:0"><span style="display:block;font-weight:600">' + esc(r.trait) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + esc(r.original.file) + (libPub(r) ? ' · ' + esc(libPub(r)) : '') + ' · ' + Number(r.rows_kept).toLocaleString() + ' variants kept of ' + Number(r.rows_in_file).toLocaleString() + ' · ' + esc(r.saved_at) + '</span>' + (r.lookup ? '<span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">Looked up ' + r.lookup.requested + ' instruments: ' + r.lookup.direct + ' directly, ' + r.lookup.by_proxy + ' by proxy, ' + r.lookup.missing + ' not available. Looked up for ' + esc(r.source.for_exposure) + '.</span>' : '') + (r.source && r.source.type === 'opengwas' && r.source.params && r.source.params.pval ? '<span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + (r.source.params.where === 'list' ? esc((r.listed ? r.listed.kept + ' of ' : '') + r.source.params.n_listed + ' SNPs listed by you, values from OpenGWAS; no P-value threshold, not clumped here.' + (r.source.params.list_source ? ' Source: ' + r.source.params.list_source : '')) : r.source.params.where === 'local' && r.clump ? 'Clumped on this computer with PLINK: P < ' + fmtThr(r.source.params.pval) + ', r² ' + r.source.params.r2 + ', ' + Number(r.source.params.kb).toLocaleString() + ' kb, 1000 Genomes ' + (r.source.params.pop || 'ancestry') + ' panel. ' + Number(r.clump.candidates).toLocaleString() + ' candidates, ' + r.clump.clumped + ' removed for LD, ' + r.clump.not_in_panel + ' not in the panel, ' + r.clump.kept + ' kept (all listed in instrument_selection.csv).' : (r.source.params.where === 'server_live' ? 'Clumped live on OpenGWAS' : (String(r.source.params.pval) === '5e-08' || Number(r.source.params.pval) === 5e-8) && Number(r.source.params.r2) === 0.001 && Number(r.source.params.kb) === 10000 ? 'Stored clumps from OpenGWAS' : 'Clumped on OpenGWAS') + ': P < ' + r.source.params.pval + ', r² ' + r.source.params.r2 + ', ' + Number(r.source.params.kb).toLocaleString() + ' kb, ' + (r.source.params.pop || 'ancestry') + ' panel.') + '</span>' : '') + '</span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">' + esc(r.role === 'outcome' ? 'OUTCOME' : (r.role === 'either' ? 'EITHER' : 'EXPOSURE')) + '</span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:' + (r.usable_as_exposure || r.usable_as_outcome ? 'var(--accent)' : 'var(--warn)') + ';border:1px solid ' + (r.usable_as_exposure || r.usable_as_outcome ? 'var(--accent)' : 'var(--warn)') + '">' + (r.usable_as_exposure && r.usable_as_outcome ? 'USABLE AS EXPOSURE OR OUTCOME' : (r.usable_as_exposure ? 'USABLE AS EXPOSURE' : (r.usable_as_outcome ? 'USABLE AS OUTCOME' : 'NOT USABLE: NOT MARKED INDEPENDENT'))) + '</span></div>').join('') : '<div style="color:var(--mute);padding:4px">Nothing imported yet. Files you import are checked, saved with a recipe of how they were read, and listed here.</div>';
  const tm = S.tmpls.length ? S.tmpls.map((t) => '<div style="display:flex;align-items:center;gap:12px;padding:12px 16px;border-radius:14px;background:var(--panel2)"><span style="flex-grow:1"><span style="display:block;font-weight:550">' + esc(t.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute)">' + Object.keys(t.mapping || {}).length + ' columns mapped</span></span><button type="button" data-a="tmpl_delete" data-v="' + esc(t.name) + '" style="border:0;background:transparent;color:var(--mute);text-decoration:underline">Remove</button></div>').join('') : '<div style="color:var(--mute);padding:4px">No templates yet. After an import you can save the column mapping as a template for files with the same layout.</div>';
  const back = S.back === 'data' && S.study ? '<div role="status" style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--accent);font-size:13px"><span style="flex:1 1 260px">You came here from the study <b>' + esc(stTitle(S.study.name)) + '</b>. Download what you need, then go back: your selection is kept and the new traits are listed.</span><button type="button" data-a="back_data" class="cta" style="padding:8px 16px;border-radius:10px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600">Back to the study</button></div>' : '';
  return frame('global', 'library', back + '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + eyebrow('DATA LIBRARY') + h1('Traits on this computer') + sub('The built-in simulated traits, the GWAS files you import, and the public GWAS you download from OpenGWAS.') + '</div><div style="display:flex;gap:10px;flex-wrap:wrap">' + ghost(S.lab ? 'Download (.tar.gz)' : 'Show folder', 'library_folder') + cta('Import a GWAS file', 'imp_new', '', 'height:44px;padding:0 20px') + '</div></header>' +
    vOgw() + vFgJobs() + '<section style="display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2('Your imported and downloaded files') + '</div>' + libTools() + mine + (S.hidN.library ? '<button type="button" data-a="hid_open" data-v="library" style="align-self:flex-start;border:0;background:transparent;color:var(--mute);text-decoration:underline;padding:4px">' + plural(S.hidN.library, 'dataset') + ' removed from MR Studio, folders kept. Show</button>' : '') + '<div style="font-size:12px;color:var(--mute);padding:0 4px">Imported files are read and saved in a standard layout. In a study, an imported exposure must be independent already or set to be clumped on this computer; exposures downloaded from OpenGWAS are clumped at download, on its server or on this computer, as you choose. Any imported file can be an outcome. Alleles are aligned to the exposure when the pair is built.</div></section>' +
    mvSetRows() + '<section style="display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2('Saved column templates') + '</div>' + tm + '</section>' +
    '<div style="display:flex;flex-wrap:wrap;gap:20px">' + rows(S.cat.exposures.filter((r) => r.src === 'Demo, simulated'), 'Built-in exposures (simulated)') + rows(S.cat.outcomes.filter((r) => r.src === 'Demo, simulated'), 'Built-in outcomes (simulated)') + '</div>' + demoNote() + vOgwPanel());
}
// ---- import wizard (FR-71 to FR-78) ---------------------------------------------------------------------------------------
const IMP_ROLES = [['snp', 'Variant ID (rsID)', true], ['chr', 'Chromosome', false], ['pos', 'Position', false], ['ea', 'Effect allele', true], ['oa', 'Other allele', true], ['eaf', 'Effect allele frequency', false], ['beta', 'Effect size', false], ['se', 'Standard error', false], ['p', 'P value', false], ['n', 'Sample size', false], ['z', 'Z score', false], ['ci_lower', 'Lower 95% confidence limit', false], ['ci_upper', 'Upper 95% confidence limit', false], ['test', 'Test (PLINK 2, REGENIE: rows other than ADD are left out)', false], ['oa_alt', 'ALT allele (PLINK 2: the other allele where A1 is REF)', false], ['ncase', 'Number of cases per variant (binary trait; k for a 0/1-scale conversion)', false], ['ncontrol', 'Number of controls per variant (binary trait)', false]];   // Round 119 (I-294)   // Round 79   // Round 77: the effect and SE can be derived (SE from effect and P; both from a Z score)
const IMP_STEPS = ['File', 'Columns', 'Study facts', 'Check and save'];
// Round 118 (I-90, I-92): one short line for every import field and option, reviewed for accuracy, clarity and agreement with the engine (requirements_spec.md)
const IMP_HELP = {"col": {"snp": "Required unless chromosome and position are given. The variant's rsID (for example rs1421085), used to match the same variant across datasets; without it, rsIDs are added from the 1000 Genomes panel.", "chr": "Optional. The chromosome of each variant. Needed with the position when the file has no rsIDs.", "pos": "Optional. The base-pair position in the genome build you give on the next step. Needed with the chromosome when the file has no rsIDs.", "ea": "Required. The allele the effect size refers to. A wrong effect allele reverses every result, so you confirm it on the next step.", "oa": "Required. The other allele of the variant. With the effect allele, it aligns both datasets of a pair to the same effect allele.", "eaf": "Optional. The frequency of the effect allele (0 to 1). It helps align A/T and C/G variants and measure instrument strength.", "beta": "The effect of one copy of the effect allele (beta, log odds ratio or odds ratio). Required unless the effects are given as Z scores.", "se": "The standard error of the effect (for odds ratios, of the log odds ratio), needed by every MR method. If missing, it is derived from the P value or the 95% limits.", "p": "Optional. The P value of each association, used to pick instruments (variants strongly associated with the exposure). Without it, P is computed from the effect and standard error.", "n": "Optional. The number of participants per variant. Not needed for IVW and most estimates; used for instrument strength, power, the direction (Steiger) test, Z-score conversion, LDSC and MRlap.", "z": "Optional. The Z score of each association, used when the effect size is given as a Z score: effect and standard error are then derived per SD. Not for binary traits.", "ci_lower": "Optional. The lower 95% confidence limit of the effect, used only to derive a missing standard error.", "ci_upper": "Optional. The upper 95% confidence limit of the effect, used only to derive a missing standard error.", "test": "Optional, for PLINK 2 and REGENIE files only. Rows whose test is not ADD (additive) are left out, so each variant keeps one additive effect.", "oa_alt": "Optional, for PLINK 2 files only. The ALT column, used as the other allele when the A1 column holds the reference (REF) allele.", "ncase": "Optional, binary traits. Cases per variant. With the controls column, their medians give k, the share of cases, if the effects need converting from the 0/1 scale to log odds ratios.", "ncontrol": "Optional, binary traits. Controls per variant, used with the cases column. Neither column is kept as a column of the dataset."}, "fact": {"file": "Required. A table of GWAS summary statistics with one row per variant. It is read on this computer, never uploaded and never changed.", "name": "Required. The name of this dataset in the Data library and, unless the source names the trait, in results and the report.", "role": "Required. Whether this dataset can be an exposure, an outcome or both. A mediator is used both ways, so choose Any role for it.", "kind": "Required. A binary trait has cases and controls, and its effects are usually log odds ratios; a continuous trait is measured on a scale.", "scale": "Required. How the effect column is written. Odds ratios are converted to log odds ratios; Z scores are converted to effects per SD.", "unit": "Required. The unit of one effect, for example per SD or per year. It is written next to every estimate, in the figures and in the report.", "p_scale": "Required when a P value column is matched. Choose -log10(P) when the values are mostly above 1, for example 7.3 for P = 5e-8.", "ea_ok": "Required. Confirms which allele the effect size refers to. A swapped allele reverses the sign of every MR estimate. MR Studio notices a swap only from allele frequencies that were not swapped too. Compare one variant with the paper.", "eaf_side": "Which of the two allele columns the frequency belongs to. If it is not the effect allele, the frequency is turned round (1 minus the frequency) when the file is saved.", "frq": "Required when a frequency column is matched. Only an effect allele frequency can align A/T and C/G variants; a minor allele frequency (MAF) cannot.", "eaf_fill": "Optional. Without frequencies, they can be taken from the 1000 Genomes panel of the ancestry below (panel installed in Settings, rsIDs needed).", "strand": "Required. Whether the alleles are on the forward strand of the reference genome; it decides how A/T and C/G variants are aligned. Choose Not sure if the paper does not say.", "n_total": "Optional. The total number of participants (cases plus controls for a binary trait). Not needed for most MR estimates; see the rule below.", "source_trait": "Recommended. The trait as the paper or file names it. Reports, tables and scripts use it with the file name (the file name alone if empty). The library name above only helps find it. Similar OpenGWAS catalogue names are suggested.", "pmid": "Optional. The PubMed ID of the GWAS paper, digits only. The report cites the paper next to this dataset.", "ncase": "Optional. The number of people with the condition. With the controls, an allele frequency and the prevalence, it allows the direction (Steiger) test of a binary trait.", "ncontrol": "Optional. The number of people without the condition. Cases plus controls give the total sample size.", "build": "Required when variants have no rsIDs. The reference genome version of the positions; GRCh38 positions are converted to GRCh37, the build MR Studio uses.", "ancestry": "Required. The ancestry of the GWAS participants. It picks the matching reference panel and lets MR Studio warn when two datasets differ in ancestry.", "scope": "Required. Whether the file holds all tested variants (a complete GWAS) or only a selection, such as a published table of lead variants.", "independent": "Required for an exposure. MR needs instruments that are not correlated with each other: say whether the variants are already independent, should be pruned here, or are not for exposure use.", "sex": "Required. The sex of the GWAS participants. A sex-specific GWAS paired with a sex-combined one is flagged for review; female with male is blocked.", "ukb": "Required. Whether the GWAS includes UK Biobank participants. Used only to warn about possible participant overlap when both datasets of a pair include it.", "template": "Optional. Saves this column matching under a name, so a file with the same headings is filled in automatically next time."}, "opt": {"role.exposure": "Offered as an exposure only: its variants can become instruments.", "role.outcome": "Offered as an outcome only: it is looked up at another trait's instruments.", "role.either": "Offered as exposure, outcome or mediator.", "kind.continuous": "Effects are read per unit of the trait; the direction (Steiger) test uses the effect, standard error and sample size.", "kind.binary": "Effects are log odds ratios; the direction (Steiger) test needs cases, controls, an allele frequency and the prevalence, entered on the Methods step (Customise on the Inverse-variance weighted card, then Direction test (Steiger)).", "scale.beta": "The effects are used as they are (beta, or log odds ratio for a binary trait).", "scale.or": "Each odds ratio is converted to a log odds ratio; the standard error must be that of the log odds ratio.", "scale.z": "Effect and standard error are derived per SD from the Z score, a frequency and the sample size, which are both needed. Not allowed for a binary trait.", "unit.sd": "Effects are per standard deviation (SD) of the trait.", "unit.stated": "Write the unit, for example years or mmol/L; results then read per that unit.", "unit.logodds": "Effects are log odds ratios per effect allele (a binary trait).", "unit.none": "Results read per unit of the trait, and the report says the unit is not stated.", "p_scale.p": "The column holds P values between 0 and 1.", "p_scale.mlog10": "The column holds -log10(P), which is converted back to P.", "ea_ok.yes": "The effect allele column is used as the effect allele.", "ea_ok.swap": "The two allele columns are swapped before saving.", "eaf_side.ea": "The frequency is that of the allele in the effect allele column of the file.", "eaf_side.oa": "The frequency is that of the allele in the other allele column of the file.", "frq.eaf": "Used to align A/T and C/G variants, to measure instrument strength and to check frequencies against the reference panel.", "frq.maf": "Used only to convert Z scores, then removed: later steps run as if there were no frequency, so A/T and C/G variants cannot be aligned by it.", "frq.none": "A/T and C/G variants cannot be aligned by frequency and are dropped, unless both datasets of a pair are declared forward strand.", "eaf_fill.none": "Kept without frequencies; the steps that need them are skipped and reported as such.", "eaf_fill.panel": "Frequencies are taken from the 1000 Genomes panel, matched by rsID and alleles; for A/T and C/G variants only when the strand is forward. The report says so.", "strand.unknown": "A/T and C/G variants are aligned by frequency (TwoSampleMR action 2): dropped when either dataset has no frequency, or when the minor allele frequency is above 0.42.", "strand.forward": "A/T and C/G variants are kept as they are when the other dataset is also a file declared forward (action 1); with OpenGWAS data they are handled as for Not sure.", "build.37": "Positions are used as they are.", "build.38": "Positions are converted to GRCh37; variants that cannot be converted are dropped and counted.", "build.unknown": "Positions are kept as in the file and not converted; datasets are matched by rsID, and methods that need GRCh37 positions take them from the 1000 Genomes panel by rsID or are not run.", "scope.genomewide": "Treated as a complete GWAS: instruments are selected from it, and genome-wide methods are offered when it has at least 200,000 usable variants.", "scope.selected": "Treated as a set of selected variants: as an outcome, an exposure's instruments must be among them; genome-wide methods need more variants.", "independent.yes": "Every variant in the file is used as an instrument as it is, with no P value threshold and no pruning.", "independent.clump": "When a study uses it, variants below your P threshold are pruned to independent ones on this computer (PLINK and the 1000 Genomes panel).", "independent.no": "Not offered as an exposure; it can still be an outcome if its role allows.", "sex.both": "Treated as a sex-combined GWAS.", "sex.female": "Treated as female only; paired with a sex-combined GWAS it is flagged for review, and with a male-only GWAS it is blocked.", "sex.male": "Treated as male only; paired with a sex-combined GWAS it is flagged for review, and with a female-only GWAS it is blocked.", "ukb.no": "No UK Biobank overlap warning is raised for this dataset.", "ukb.yes": "A warning is raised when the other dataset of a pair also includes UK Biobank.", "ancestry.EUR": "The European 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.EAS": "The East Asian 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.AFR": "The African 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.SAS": "The South Asian 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.AMR": "The American 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.Mixed": "No single 1000 Genomes panel matches: the allele-frequency check is not run, and LD score methods run only after you pick a panel and accept the possible bias."}, "n_rule": "A sample-size column gives N per variant. Without one, enter the total N (or cases and controls) from the paper. If unknown, leave it empty; F from variance explained, power, Steiger, Z-score conversion, LDSC and MRlap are not run."};
function impHelp(g, k) { return (IMP_HELP[g] && IMP_HELP[g][k]) || ''; }
// Clumping settings asked for when an exposure file is to be clumped on this computer (Round 19). Defaults: r² 0.001 within
// 10,000 kb, as in TwoSampleMR::clump_data and the OpenGWAS server; reference ancestry from the declared ancestry.
function clumpFields(F) {
  const pops = [['EUR', 'European'], ['EAS', 'East Asian'], ['AFR', 'African'], ['AMR', 'Admixed American'], ['SAS', 'South Asian']], pop = F.clump_pop || (pops.some((x) => x[0] === F.ancestry) ? F.ancestry : '');
  const inst = (S.ld && S.ld.installed) || {}, plinkOk = !!(S.ld && S.ld.plink_version);
  const warn = !plinkOk ? 'PLINK was not found in this installation, so clumping cannot run. Run diagnostics in Settings.' : (pop && !inst[pop] ? 'The ' + pop + ' reference panel is not installed yet. You can save the file now and download the panel in Settings > Data and access before you run a study.' : '');
  return '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:16px;margin-top:16px">' +
    field('Instrument P-value threshold', 'Variants below this P-value are clumped, and the strongest of each region becomes an instrument. 5e-8 is the usual genome-wide choice; a less strict value (for example 5e-6) finds more but weaker instruments.', '<input id="f_cp" class="mono" inputmode="decimal" value="' + esc(F.clump_p == null ? '5e-8' : F.clump_p) + '" style="' + inStyle + '">') +
    field('LD threshold (r²)', 'Variants with r² above this with a stronger variant are removed. 0.001 is the usual choice.', '<input id="f_cr2" inputmode="decimal" value="' + esc(F.clump_r2 == null ? '0.001' : F.clump_r2) + '" style="' + inStyle + '">') +
    field('Window (kb)', 'Distance within which LD is checked. 10,000 kb is the usual choice.', '<input id="f_ckb" inputmode="numeric" value="' + esc(F.clump_kb == null ? '10000' : F.clump_kb) + '" style="' + inStyle + '">') +
    '<div style="grid-column:1/-1">' + field('Reference panel ancestry', 'Should match the ancestry of the GWAS sample. A mixed sample has no single right panel: choose the largest group and report it.', chips('clump_pop', pops, pop)) + '</div>' +
    (warn ? '<div style="grid-column:1/-1;font-size:12px;color:var(--warn)">' + esc(warn) + '</div>' : '') + '</div>';
}
function impNew() { return { step: 1, busy: false, head: null, mapping: {}, conf: {}, why: {}, tmpl: null, facts: { name: '', role: 'exposure', kind: '', scale: 'beta', ea_ok: 'yes', eaf_side: '', frq: 'none', p_scale: 'p', eaf_fill: 'none', strand: 'unknown', build: 'unknown', ancestry: 'EUR', n: '', scope: 'genomewide', sex: 'both', ukb: false, independent: 'no' }, report: null, checking: false, saveTmpl: false, tmplName: '', saved: null, saving: false, err: null }; }
const selStyle = 'height:40px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit;max-width:100%';
const inStyle = 'height:44px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit;box-sizing:border-box;width:100%';
function opt(v, label, cur) { return '<option value="' + esc(v) + '"' + (v === cur ? ' selected' : '') + '>' + esc(label) + '</option>'; }
function field(label, hint, inner) { return '<div style="display:flex;flex-direction:column;gap:6px"><div style="font-weight:550">' + label + '</div>' + (hint ? '<div style="font-size:12px;color:var(--mute)">' + hint + '</div>' : '') + inner + '</div>'; }
function chips(key, list, cur) { return '<div style="display:flex;flex-wrap:wrap;gap:8px">' + list.map((x) => { const on = x[0] === cur; return '<button type="button" data-a="imp_fact" data-k="' + key + '" data-v="' + x[0] + '" aria-pressed="' + on + '" title="' + esc(impHelp('opt', (key === 'unit_kind' ? 'unit' : key) + '.' + x[0])) + '" style="padding:8px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + x[1] + '</button>'; }).join('') + '</div>' + (impHelp('opt', (key === 'unit_kind' ? 'unit' : key) + '.' + cur) ? '<div style="font-size:12px;color:var(--mute);margin-top:6px">Your choice: ' + esc(impHelp('opt', (key === 'unit_kind' ? 'unit' : key) + '.' + cur)) + '</div>' : ''); }
function vImport() {
  const I = S.imp, st = I.step;
  const bar = '<div style="display:flex;gap:8px">' + IMP_STEPS.map((l, i) => '<div style="flex:1"><div style="height:4px;border-radius:2px;background:' + (i < st ? 'var(--accent)' : 'var(--line)') + '"></div><div class="mono" style="margin-top:8px;font-size:11px;color:' + (i === st - 1 ? 'var(--text)' : 'var(--mute)') + '">' + (i + 1) + ' · ' + l + '</div></div>').join('') + '</div>';
  let body = '';
  if (st === 1) {
    body = '<div style="display:flex;flex-direction:column;align-items:flex-start;gap:16px;padding:32px;border-radius:16px;border:1px dashed var(--mute);background:var(--panel2)"><div style="font-size:18px;font-weight:600">Choose a GWAS summary file</div><div style="color:var(--mute);max-width:560px">Text tables with a heading row: tab, comma, semicolon or space separated, optionally compressed as .gz, and Excel workbooks (.xlsx, .xls; the sheet with the table is found, title and note rows are skipped). Files from any source work: comment lines before the heading, decimal commas and GRCh38 positions are handled, and a missing standard error or effect size can be derived. Column order does not matter, and common spellings of the headings are recognised. GWAS-VCF files (.vcf or .vcf.gz, as OpenGWAS and the GWAS Catalog publish them) are read directly, with no columns to match. The file never leaves your computer and is never changed.</div>' + (I.busy ? '<div class="mono" style="color:var(--accent)">Reading the file…</div>' : cta('Choose a file', 'imp_choose', '', 'height:44px;padding:0 24px')) + '<div style="font-size:12px;color:var(--mute)">' + esc(impHelp('fact', 'file')) + '</div><div style="font-size:12px;color:var(--mute)">Not supported: .zip and .bgz files (unpack them first). Individual-level data is refused.</div></div>';
  } else if (st === 2) {
    const h = I.head, first = h.rows[0] || {};
    const sel = IMP_ROLES.map((r) => { const cur = I.mapping[r[0]] || '', conf = I.conf[r[0]];
      return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><div style="flex:1 1 190px"><div style="font-weight:550">' + r[1] + (r[2] ? ' <span style="color:var(--warn)" title="Required">*</span>' : '') + '</div>' + (impHelp('col', r[0]) ? '<div style="font-size:12px;color:var(--mute);margin:2px 0">' + esc(impHelp('col', r[0])) + '</div>' : '') + '<div class="mono" style="font-size:11px;color:var(--mute)">' + (cur && first[cur] != null ? 'first row: ' + esc(first[cur]) : (cur ? '' : 'not in this file')) + '</div></div><select data-map="' + r[0] + '" aria-label="' + r[1] + '" style="' + selStyle + ';flex:1 1 200px"><option value="">Not in this file</option>' + h.columns.map((c) => opt(c, c, cur)).join('') + '</select><span class="mono" style="flex:0 0 76px;text-align:right;font-size:11px;color:' + (conf === 'high' ? 'var(--accent)' : (conf ? 'var(--warn)' : 'var(--mute)')) + '" title="' + esc(I.why[r[0]] || '') + '">' + (conf ? conf.toUpperCase() : (cur ? 'YOUR CHOICE' : '')) + '</span></div>'; }).join('');
    const prev = '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:12px"><thead><tr>' + h.columns.map((c) => '<th class="mono" style="text-align:left;padding:6px 14px 6px 0;color:var(--mute);font-weight:500;white-space:nowrap">' + esc(c) + '</th>').join('') + '</tr></thead><tbody>' + h.rows.slice(0, 5).map((r) => '<tr>' + h.columns.map((c) => '<td class="mono" style="padding:4px 14px 4px 0;white-space:nowrap">' + esc(r[c]) + '</td>').join('') + '</tr>').join('') + '</tbody></table></div>';
    const tb = I.tmpl ? '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--accent)"><span class="mono" style="font-size:11px;color:var(--accent)">TEMPLATE FOUND</span><span style="flex-grow:1">This file has the same headings as your template <b>' + esc(I.tmpl.name) + '</b> (' + Math.round(I.tmpl.similarity * 100) + '% match). Applying it fills in the columns and the study facts. You still see everything before saving.</span>' + ghost('Apply template', 'imp_apply_tmpl', '', 'height:38px') + '</div>' : '';
    // Round 77: what was cleaned while reading, and the sheet of an Excel workbook
    const pill = (on) => 'padding:8px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)');
    const shb = h.sheets && h.sheets.length > 1 ? '<div style="display:flex;flex-direction:column;gap:8px"><div style="font-weight:550">Sheet</div><div style="font-size:12px;color:var(--mute)">The workbook has ' + h.sheets.length + ' sheets. The first one with a table was chosen; pick another if your results are elsewhere.</div><div style="display:flex;flex-wrap:wrap;gap:8px">' + h.sheets.map((x) => '<button type="button" data-a="imp_sheet" data-v="' + esc(x) + '" aria-pressed="' + (x === h.sheet) + '" style="' + pill(x === h.sheet) + '">' + esc(x) + '</button>').join('') + '</div></div>' : '';
    const nb = h.notes && h.notes.length ? '<div style="display:flex;flex-direction:column;gap:6px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><span class="mono" style="font-size:11px;color:var(--accent)">CLEANED WHILE READING</span>' + h.notes.map((x) => '<div style="font-size:13px">' + esc(x) + '</div>').join('') + '<div style="font-size:12px;color:var(--mute)">Your file was not changed; MR Studio reads a cleaned copy.</div></div>' : '';
    body = shb + nb + tb + '<div style="display:flex;flex-direction:column;gap:8px"><div style="font-size:13px;color:var(--mute)"><b style="color:var(--text)">' + esc(h.name) + '</b> · ' + (h.size / 1048576).toFixed(1) + ' MB · ' + h.columns.length + ' columns. Check each match. Suggestions marked MEDIUM or LOW are guesses.</div>' + sel + '</div><div><div style="font-size:12px;color:var(--mute);margin-bottom:8px">First rows of the file</div>' + prev + '</div>';
  } else if (st === 3) {
    const F = I.facts, h = I.head, first = h.rows[0] || {}, ea = first[I.mapping.ea], oa = first[I.mapping.oa];
    body = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(300px,1fr));gap:22px">' +
      field('Trait name', impHelp('fact', 'name'), '<input id="f_name" maxlength="60" value="' + esc(F.name) + '" style="' + inStyle + '">') +
      field('Use it as', impHelp('fact', 'role'), chips('role', [['exposure', 'Exposure'], ['outcome', 'Outcome'], ['either', 'Any role (exposure, mediator or outcome)']], F.role)) +
      field('Type of trait', impHelp('fact', 'kind'), chips('kind', [['continuous', 'Continuous'], ['binary', 'Binary (cases and controls)']], F.kind)) +
      field('Effect size is', impHelp('fact', 'scale'), chips('scale', [['beta', 'Beta or log odds'], ['or', 'Odds ratio'], ['z', 'Z score (effect and SE derived)']], F.scale)) +
      field('Unit of the effect sizes', impHelp('fact', 'unit'), chips('unit_kind', [['sd', 'SD of the trait'], ['stated', 'A stated unit'], ['logodds', 'Log odds (binary trait)'], ['none', 'Not stated']], F.unit_kind) + (F.unit_kind === 'stated' ? '<input id="f_unit" maxlength="60" value="' + esc(F.unit || '') + '" placeholder="For example years, mmol/L or kg/m2" aria-label="Unit of the effect sizes" style="' + inStyle + ';margin-top:8px">' : '')) +
      (F.scale === 'z' ? '<div style="grid-column:1/-1;font-size:13px;color:var(--mute)">From a Z score, the effect and its standard error are derived per standard deviation of the trait: b = z / √(2f(1 − f)(N + z²)), SE = 1 / √(2f(1 − f)(N + z²)) (Zhu et al. 2016). This needs the sample size and an allele frequency (a minor allele frequency works too). Not for binary traits, whose effects would not be log odds ratios.</div>' : '') +
      (I.mapping.p ? field('The P value column holds', (I.hints && I.hints.p_scale === 'mlog10' ? 'The heading or values suggest -log10(P). ' : '') + impHelp('fact', 'p_scale') + (!I.mapping.se && F.scale !== 'z' ? ' The standard error will be derived from the effect and this P value (SE = |b| / z, Altman and Bland 2011); P values must be two-sided.' : ''), chips('p_scale', [['p', 'P value'], ['mlog10', '-log10(P)']], F.p_scale || 'p')) : '') +
      '<div style="grid-column:1/-1;padding:16px;border-radius:14px;background:var(--panel2);border:1px solid ' + (F.ea_ok === 'yes' ? 'var(--line)' : 'var(--warn)') + '">' + field('Which allele is the effect allele?', impHelp('fact', 'ea_ok') + ' Check it against your first row.', '<div style="margin:6px 0">In your first row the file says: effect allele <b class="mono">' + esc(ea || '?') + '</b>, other allele <b class="mono">' + esc(oa || '?') + '</b>.</div>' + chips('ea_ok', [['yes', 'Yes, the effect size is for ' + esc(ea || 'the effect allele')], ['swap', 'No, it is for ' + esc(oa || 'the other allele') + ' (swap them)']], F.ea_ok)) + '</div>' +
      field('The frequency column is', I.mapping.eaf ? (I.hints && I.hints.frq === 'maf' ? 'The heading says minor allele frequency. ' : '') + impHelp('fact', 'frq') : 'No frequency column was chosen.', chips('frq', [['eaf', 'Effect allele frequency'], ['maf', 'Minor allele frequency'], ['none', 'No frequency']], F.frq)) +
      (F.frq === 'eaf' && I.mapping.eaf && (F.ea_ok === 'swap' || F.eaf_side) ? field('Which allele is the frequency for?', impHelp('fact', 'eaf_side'), chips('eaf_side', [['ea', esc(ea || 'effect allele column')], ['oa', esc(oa || 'other allele column')]], F.eaf_side)) : '') +
      (F.frq !== 'eaf' ? field('Without an effect allele frequency', impHelp('fact', 'eaf_fill'), chips('eaf_fill', [['none', 'Leave without'], ['panel', 'Take from the 1000 Genomes panel']], F.eaf_fill || 'none')) : '') +
      field('Strand of the alleles', impHelp('fact', 'strand'), chips('strand', [['unknown', 'Not sure'], ['forward', 'Forward (+) strand of the reference genome']], F.strand || 'unknown')) +
      field('Sample size' + (I.mapping.n ? ' (the file has a column)' : ''), impHelp('fact', 'n_total') + ' ' + IMP_HELP.n_rule, '<input id="f_n" inputmode="numeric" value="' + esc(F.n) + '" placeholder="For example 250000" style="' + inStyle + '">') +
      field('Trait as the GWAS names it', impHelp('fact', 'source_trait'), '<input id="f_strait" maxlength="200" value="' + esc(F.source_trait || '') + '" placeholder="For example Low density lipoprotein cholesterol" style="' + inStyle + '">' + impTraitSug(F)) +
      field('PubMed ID of the GWAS (optional)', impHelp('fact', 'pmid'), '<input id="f_pmid" inputmode="numeric" value="' + esc(F.pmid || '') + '" placeholder="For example 30054458" style="' + inStyle + '">') +   // Round 109: item 10
      (F.kind === 'binary' ? field('Number of cases', impHelp('fact', 'ncase'), '<input id="f_ncase" inputmode="numeric" value="' + esc(F.ncase || '') + '" placeholder="For example 60801" style="' + inStyle + '">') +
        field('Number of controls', impHelp('fact', 'ncontrol'), '<input id="f_ncontrol" inputmode="numeric" value="' + esc(F.ncontrol || '') + '" placeholder="For example 123504" style="' + inStyle + '">') : '') +
      field('Genome build', (I.hints && I.hints.build_why ? I.hints.build_why + ' ' : I.hints && I.hints.build ? 'Suggested from the headings. ' : '') + impHelp('fact', 'build'), chips('build', [['37', 'GRCh37 (hg19)'], ['38', 'GRCh38 (hg38)'], ['unknown', 'Unknown']], F.build)) +
      field('Ancestry', impHelp('fact', 'ancestry'), chips('ancestry', [['EUR', 'European'], ['EAS', 'East Asian'], ['AFR', 'African'], ['SAS', 'South Asian'], ['AMR', 'American'], ['Mixed', 'Mixed']], F.ancestry)) +
      field('Which variants are in the file?', impHelp('fact', 'scope'), chips('scope', [['genomewide', 'Genome-wide'], ['selected', 'Only selected variants']], F.scope)) +
      (F.role !== 'outcome' ? '<div style="grid-column:1/-1;padding:16px;border-radius:14px;background:var(--panel2);border:1px solid ' + (F.independent === 'yes' ? 'var(--line)' : 'var(--warn)') + '">' + field('Are the variants in this file already independent?', impHelp('fact', 'independent') + ' A published table of lead variants is usually independent (Yes); a full set of summary statistics needs pruning here.', chips('independent', [['yes', 'Yes, clumped and independent'], ['clump', 'No, clump it on this computer'], ['no', 'No, use it as an outcome only']], F.independent)) + (F.independent === 'clump' ? clumpFields(F) : '') + '</div>' : '') +
      field('Sex of the sample', impHelp('fact', 'sex'), chips('sex', [['both', 'Both'], ['female', 'Female'], ['male', 'Male']], F.sex)) +
      field('Includes UK Biobank?', impHelp('fact', 'ukb'), chips('ukb', [['no', 'No or not sure'], ['yes', 'Yes']], F.ukb ? 'yes' : 'no')) + '</div>';
  } else {
    const R = I.report, sv = I.saved;
    if (sv) body = '<div style="display:flex;flex-direction:column;gap:14px;padding:24px;border-radius:16px;background:var(--panel2);border:1px solid var(--accent)"><span class="mono" style="font-size:11px;color:var(--accent)">SAVED</span><div style="font-size:18px;font-weight:600">' + esc(sv.rec.trait) + ' is in your Data library</div><div style="color:var(--mute)">' + Number(sv.rec.rows_kept).toLocaleString() + ' variants kept of ' + Number(sv.rec.rows_in_file).toLocaleString() + '. The standard copy and a recipe (original file name, size, checksum, column mapping and your answers) were saved next to each other, so the import can be repeated exactly.' + (sv.template ? ' The column mapping was saved as the template "' + esc(sv.template) + '".' : '') + '</div><div style="color:' + ((sv.rec.usable_as_exposure || sv.rec.usable_as_outcome) ? 'var(--mute)' : 'var(--warn)') + ';font-size:13px">' + (sv.rec.usable_as_exposure ? (sv.rec.facts && sv.rec.facts.independent === 'clump' ? 'It can be used as an exposure: its variants below the P threshold are clumped on this computer when a study uses it (r² < ' + sv.rec.facts.clump_r2 + ' within ' + Number(sv.rec.facts.clump_kb).toLocaleString() + ' kb, 1000 Genomes ' + sv.rec.facts.clump_pop + ' panel).' : 'It can be used as an exposure (you said the variants are independent).') + (sv.rec.usable_as_outcome ? ' It can also be an outcome.' : '') : (sv.rec.usable_as_outcome ? 'It can be used as an outcome. It is not an exposure, as you chose.' : 'It cannot be used in a study: it is an exposure file that is neither independent nor set to be clumped.')) + ' Alleles are aligned to the other trait when a study is built, and every dropped variant is listed.'+'</div><div>' + cta('Back to the Data library', 'imp_done', '', 'height:44px;padding:0 24px;display:inline-flex') + '</div></div>';
    else if (!R && I.refused) body = '<div style="color:var(--mute)">The file was not checked to the end, and nothing was saved. The reason is above. Go back to change the columns or the facts, or start again with another file.</div>';   // Round 138 (A-572)
    else if (!R) body = '<div class="mono" style="color:var(--accent)">Checking the whole file…</div>';
    else {
      const st2 = R.stats || {}, li = (arr, c, tag) => arr.map((x) => '<div style="display:flex;gap:12px;align-items:flex-start;padding:12px 16px;border-radius:12px;background:var(--panel2);border:1px solid ' + (tag === 'ERROR' ? 'var(--warn)' : 'var(--line)') + '"><span class="mono" style="flex:none;font-size:11px;color:' + c + ';padding-top:2px">' + tag + '</span><span>' + esc(x) + '</span></div>').join('');
      body = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(160px,1fr));gap:12px">' + [['Rows read', Number(st2.rows || 0).toLocaleString()], ['Variants kept', Number(st2.kept || 0).toLocaleString()], ['Palindromic', Number(st2.palindromic || 0).toLocaleString()], ['With rsID', Number(st2.snps || 0).toLocaleString()]].map((x) => '<div style="padding:16px;border-radius:14px;background:var(--panel2)"><div style="font-size:12px;color:var(--mute)">' + x[0] + '</div><div class="mono" style="font-size:24px;font-weight:500;margin-top:4px">' + x[1] + '</div></div>').join('') + '</div>' +
        (R.errors.length ? '<div style="display:flex;flex-direction:column;gap:8px">' + li(R.errors, 'var(--warn)', 'ERROR') + '</div>' : '') + (R.changes && R.changes.length ? '<div style="display:flex;flex-direction:column;gap:8px">' + li(R.changes, 'var(--accent)', 'CHANGE') + '</div>' : '') + (R.warnings.length ? '<div style="display:flex;flex-direction:column;gap:8px">' + li(R.warnings, 'var(--warn)', 'CHECK') + '</div>' : '') + (R.ok && !R.warnings.length ? '<div style="color:var(--accent)">Nothing unusual found.</div>' : '') +
        (R.ok ? '<div style="display:flex;flex-direction:column;gap:12px;padding:16px;border-radius:14px;background:var(--panel2)"><div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">Remember this column mapping</span><span style="display:block;font-size:12px;color:var(--mute)">' + esc(impHelp('fact', 'template')) + '</span></span><button type="button" role="switch" aria-label="Remember this column mapping" aria-checked="' + I.saveTmpl + '" data-a="imp_tmpl_toggle" style="flex:none;width:40px;height:24px;border-radius:12px;border:0;padding:0;position:relative;background:' + (I.saveTmpl ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;width:18px;height:18px;border-radius:50%;background:' + (I.saveTmpl ? 'var(--accentInk)' : 'var(--mute)') + ';left:' + (I.saveTmpl ? 19 : 3) + 'px;transition:left .15s"></span></button></div>' + (I.saveTmpl ? '<input id="f_tmpl" maxlength="60" value="' + esc(I.tmplName) + '" placeholder="For example: FinnGen R12" style="' + inStyle + '">' : '') + '</div>' : '');
    }
  }
  const back = st > 1 && !I.saved ? ghost('Back', 'imp_back') : (st === 1 ? ghost('Cancel', 'imp_done') : '');
  let next = '';
  if (st === 2) next = cta('Continue', 'imp_next', '', 'height:44px;padding:0 24px');
  else if (st === 3) next = cta('Check the file', 'imp_next', '', 'height:44px;padding:0 24px');
  else if (st === 4 && !I.saved) next = '<button type="button" class="cta" data-a="imp_save" ' + (I.report && I.report.ok && !I.saving ? '' : 'disabled') + ' style="height:44px;padding:0 24px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (I.report && I.report.ok && !I.saving ? 1 : .5) + '">' + (I.saving ? 'Saving…' : 'Save to the Data library') + '</button>';
  const toStudy = S.back === 'data' && S.study ? '<div role="status" style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--accent);font-size:13px"><span style="flex:1 1 260px">You came here from the study <b>' + esc(stTitle(S.study.name)) + '</b>. ' + (I.saved ? 'Saved: go back and it is selected in the study.' : 'Import the file, then go back: your selection is kept.') + '</span><button type="button" data-a="back_data" class="cta" style="padding:8px 16px;border-radius:10px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600">Back to the study</button></div>' : '';   // Round 89
  const main = toStudy + '<header style="max-width:680px">' + eyebrow('DATA LIBRARY · IMPORT') + h1('Import a GWAS file') + sub('Four short steps. Nothing is changed in your original file, and every answer is written into a recipe that is saved with the data.') + '</header>' +
    '<section style="box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:24px">' + bar + body + '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;align-items:center"><span>' + back + '</span><span>' + next + '</span></div></section>';
  return frame('global', 'library', main);
}
function vSetup() {
  const d = S.diag || [], ok = (n) => (d.find((x) => x.name === n) || {}).ok;
  const K = [['Analysis engine (R)', 'Bundled with the app', 100, 'DONE'], ['Statistical packages', ok('TwoSampleMR package') === false ? 'TwoSampleMR is missing' : 'TwoSampleMR and the script runner, pre-built for your system', ok('TwoSampleMR package') === false ? 0 : 100, ok('TwoSampleMR package') === false ? 'MISSING' : 'DONE'],
    ['PLINK and LD tools', S.ld && S.ld.plink_version ? 'PLINK 1.9 is bundled with the app. It clumps your own GWAS files on this computer.' : 'PLINK was not found in this installation. Run diagnostics in Settings.', S.ld && S.ld.plink_version ? 100 : 0, S.ld && S.ld.plink_version ? 'DONE' : 'MISSING'],
    ['Reference panels', (S.ld && Object.values(S.ld.installed || {}).some(Boolean)) ? '1000 Genomes panel installed on this computer for clumping your own files and, if you choose, OpenGWAS downloads.' : 'Optional: download the 1000 Genomes panel (1.57 GB) in Settings > Data and access to clump your own files, or OpenGWAS downloads, on this computer. Without it OpenGWAS downloads are clumped on its server.', (S.ld && Object.values(S.ld.installed || {}).some(Boolean)) ? 100 : 0, (S.ld && Object.values(S.ld.installed || {}).some(Boolean)) ? 'DONE' : 'OPTIONAL'], ['Trait catalogue', 'Public GWAS are searched and downloaded from OpenGWAS (free token and internet needed). The simulated demo traits stay available.', 100, 'ONLINE']];
  const tasks = K.map((k) => { const done = k[2] === 100; const bad = k[3] === 'MISSING';
    return '<div style="display:flex;align-items:center;gap:16px;padding:14px 16px;border-radius:14px;background:var(--panel2)"><span style="flex:none;width:10px;height:10px;border-radius:50%;box-sizing:border-box;background:' + (done ? 'var(--accent)' : 'transparent') + ';border:2px solid ' + (bad ? 'var(--warn)' : (done ? 'var(--accent)' : 'var(--mute)')) + '"></span><div style="flex-grow:1;min-width:0"><div style="font-weight:550">' + k[0] + '</div><div style="font-size:12px;color:var(--mute)">' + esc(k[1]) + '</div></div><div style="flex:none;width:140px"><div style="height:4px;border-radius:2px;background:var(--line)"><div style="height:4px;border-radius:2px;background:var(--accent);width:' + k[2] + '%"></div></div></div><span class="mono" style="flex:none;width:64px;text-align:right;font-size:12px;color:' + (bad ? 'var(--warn)' : (done ? 'var(--accent)' : 'var(--mute)')) + '">' + k[3] + '</span></div>'; }).join('');
  // Round 119 (I-348, Windows tester 21 Dec): the stepper promised Welcome, Look and feel, Tools and data and Ready, but the page opened at
  // step 3 with no welcome. The four steps are real now, the same on Windows and macOS.
  const st = Math.min(4, Math.max(1, Number(S.setupStep) || 1));
  const steps = ['1 · Welcome', '2 · Look and feel', '3 · Tools and data', '4 · Ready'].map((l, i) => '<div style="flex:1"><div style="height:4px;border-radius:2px;background:' + (i < st ? 'var(--accent)' : 'var(--line)') + '"></div><div class="mono" style="margin-top:8px;font-size:11px;color:' + (i === st - 1 ? 'var(--text)' : 'var(--mute)') + '"' + (i === st - 1 ? ' aria-current="step"' : '') + '>' + l + '</div></div>').join('');
  const ghostB = (l, a, v) => '<button type="button" data-a="' + a + '" data-v="' + (v || '') + '" style="height:44px;padding:0 22px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">' + l + '</button>';
  const nav = (back, next) => '<div style="display:flex;flex-wrap:wrap;gap:12px;align-items:center;justify-content:space-between;border-top:1px solid var(--line);padding-top:24px"><span>' + (back || '') + '</span><span>' + next + '</span></div>';
  const head = (t, p) => '<div><h1 style="margin:0 0 8px;font-size:30px;line-height:1.15;letter-spacing:-0.025em;font-weight:650">' + t + '</h1><p style="margin:0;color:var(--mute);max-width:640px">' + p + '</p></div>';
  let body = '';
  if (st === 1) {
    const tile = (ic, t, p) => '<div style="flex:1 1 220px;box-sizing:border-box;padding:20px;border-radius:16px;background:var(--panel2);display:flex;flex-direction:column;gap:10px"><span style="width:36px;height:36px;border-radius:10px;background:var(--panel);color:var(--accent);display:flex;align-items:center;justify-content:center">' + svg(ic, 18, 2) + '</span><div style="font-weight:600">' + t + '</div><div style="font-size:13px;color:var(--mute);line-height:1.5">' + p + '</div></div>';
    body = '<div style="display:flex;flex-direction:column;align-items:flex-start;gap:18px;padding:8px 0 4px"><div style="width:64px;height:64px;border-radius:18px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center;font-weight:700;font-size:22px;letter-spacing:-0.02em">MR</div>' +
      '<div><div class="mono" style="font-size:11px;letter-spacing:0.08em;color:var(--accent);margin-bottom:10px">WELCOME' + (S.version ? ' · VERSION ' + esc(S.version) : '') + '</div><h1 style="margin:0 0 12px;font-size:40px;line-height:1.1;letter-spacing:-0.03em;font-weight:700">Welcome to MR Studio</h1>' +
      '<p style="margin:0;font-size:17px;line-height:1.55;color:var(--mute);max-width:660px">Mendelian randomization from the research question to the publication package, on your own computer. Every result comes with its R script and a replay check, so you and your reviewers can reproduce each number.</p></div></div>' +
      '<div style="display:flex;flex-wrap:wrap;gap:14px">' + tile(IC.question, 'Plan the study', 'State the question, then choose GWAS from OpenGWAS or import your own files. Each dataset is checked before it is used.') +
      tile(IC.methods, 'Run sound analyses', 'More than 40 methods. A method your data cannot support is locked with the reason, so nothing is hidden.') +
      tile(IC.export, 'Publish with confidence', 'Report, journal-sized figures, tables, the STROBE-MR checklist and every script, each number checked by a rerun.') + '</div>' +
      '<div style="font-size:13px;color:var(--mute)">Setup takes about a minute: choose a look, check the tools, and you are ready. Your studies are saved in a folder on this computer; online services are used only when you search or download public data.</div>' +
      nav('', cta('Get started', 'setup_go', '2', 'display:inline-flex;padding:0 28px'));
  } else if (st === 2) {
    const card = (k) => { const T = THEMES[k], on = (S.theme || 'paper') === k, nm = THEME_NAMES[k] || [k, ''];
      return '<button type="button" data-a="theme" data-v="' + k + '" role="radio" aria-checked="' + on + '" style="flex:1 1 180px;box-sizing:border-box;padding:12px;border-radius:16px;border:2px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:var(--panel2);color:var(--text);text-align:left;display:flex;flex-direction:column;gap:10px">' +
        '<span aria-hidden="true" style="display:flex;gap:6px;height:64px;padding:8px;box-sizing:border-box;border-radius:10px;background:' + T.bg + '"><span style="width:28%;border-radius:6px;background:' + T.panel2 + '"></span><span style="flex:1;border-radius:6px;background:' + T.panel + ';display:flex;flex-direction:column;justify-content:flex-end;gap:5px;padding:7px;box-sizing:border-box"><span style="height:5px;width:70%;border-radius:3px;background:' + T.text + ';opacity:.8"></span><span style="height:9px;width:44%;border-radius:4px;background:' + T.accent + '"></span></span></span>' +
        '<span style="display:flex;align-items:center;gap:8px"><b style="font-weight:600">' + esc(nm[0]) + '</b>' + (on ? '<span style="color:var(--accent);display:flex">' + svg(IC.tick, 14, 2.4) + '</span>' : '') + '</span><span style="font-size:12px;color:var(--mute)">' + esc(nm[1]) + '</span></button>'; };
    body = head('Choose how MR Studio looks', 'Pick a theme; the window changes at once. You can change it at any time from the menu at the bottom of the sidebar or in Settings.') +
      THEME_GROUPS.map((g) => '<div role="radiogroup" aria-label="' + g[0] + ' themes" style="display:flex;flex-direction:column;gap:10px"><div class="mono" style="font-size:11px;letter-spacing:0.06em;color:var(--mute)">' + g[0].toUpperCase() + '</div><div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(200px,1fr));gap:12px">' + g[1].map(card).join('') + '</div></div>').join('') +
      nav(ghostB('Back', 'setup_go', '1'), cta('Continue', 'setup_go', '3', 'display:inline-flex;padding:0 28px'));
  } else if (st === 3) {
    body = head('Getting your workspace ready', 'This happens once. The engine and the statistics packages are inside the app, so there is nothing to install.') +
      '<div style="display:flex;flex-direction:column;gap:12px">' + tasks + '</div>' +
      '<div style="display:flex;flex-wrap:wrap;gap:20px;border-top:1px solid var(--line);padding-top:24px"><div style="flex:1 1 320px"><div style="font-weight:550;margin-bottom:4px">OpenGWAS access token <span style="color:var(--mute);font-weight:400">(optional now)</span></div><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Needed only to search and download public GWAS. You can add it later in Settings.</div>' + ogwTokenCtl() + '</div>' +
      '<div style="flex:1 1 320px"><div style="font-weight:550;margin-bottom:4px">Where should your studies live?</div><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Every study, its scripts, results, figures and publication packages are saved here. Press Change to choose another folder now; you can also change it at any time in Settings.</div>' + folderCtl() + '</div></div>' +
      '<div style="font-size:12px;color:var(--mute)">The reference panel is optional and can be downloaded at any time in Settings.</div>' +
      nav(ghostB('Back', 'setup_go', '2'), cta('Continue', 'setup_go', '4', 'display:inline-flex;padding:0 28px'));
  } else {
    const tok = S.ogw && S.ogw.token && S.ogw.token.set, bad = K.filter((k) => k[3] === 'MISSING');
    const row = (okk, t, p) => '<div style="display:flex;gap:12px;align-items:flex-start;padding:12px 16px;border-radius:12px;background:var(--panel2)"><span style="flex:none;margin-top:2px;color:' + (okk ? 'var(--accent)' : 'var(--warn)') + ';display:flex">' + svg(okk ? IC.tick : IC.info, 16, 2.4) + '</span><span><b style="font-weight:600">' + t + '</b><span style="display:block;font-size:12px;color:var(--mute)">' + p + '</span></span></div>';
    const big = (a, t, p, tag) => '<button type="button" class="card" data-a="' + a + '" style="flex:1 1 260px;box-sizing:border-box;padding:24px;border-radius:18px;background:var(--panel2);border:1px solid ' + (tag ? 'var(--accent)' : 'var(--line)') + ';display:flex;flex-direction:column;align-items:flex-start;gap:8px;color:var(--text);text-align:left">' + (tag ? '<span class="mono" style="font-size:11px;color:var(--accent)">' + tag + '</span>' : '') + '<span style="font-size:18px;font-weight:600">' + t + '</span><span style="font-size:13px;color:var(--mute);line-height:1.5">' + p + '</span></button>';
    body = head('You are ready', 'MR Studio is set up on this computer. Start with the sample study to see every step once, or begin your own.') +
      '<div style="display:flex;flex-direction:column;gap:10px">' + row(!bad.length, bad.length ? 'Some tools are missing' : 'Engine and statistics packages', bad.length ? bad.map((k) => k[0]).join(', ') + ': run the diagnostics in Settings.' : 'Bundled with the app and checked.') +
      row(!!tok, tok ? 'OpenGWAS token saved' : 'No OpenGWAS token yet', tok ? 'Public GWAS can be searched and downloaded.' : 'The sample study and your own files work without it; add it in Settings to search OpenGWAS.') +
      row(true, 'Studies folder', esc(nativePath(S.root))) + '</div>' +
      '<div style="display:flex;flex-wrap:wrap;gap:14px">' + big('setup_sample', 'Try the sample study', 'Insomnia on Alzheimer disease, ready to run in about 2 minutes. It also checks this installation: the results are compared with TwoSampleMR.', 'RECOMMENDED FIRST') + big('setup_new', 'Start a new study', 'Ask your own question and choose the data.') + '</div>' +
      nav(ghostB('Back', 'setup_go', '3'), ghostB('Go to Home', 'setup_done'));
  }
  return '<div style="min-height:100vh;box-sizing:border-box;padding:28px 32px 48px;background:var(--bg);color:var(--text);display:flex;flex-direction:column;gap:32px;align-items:center;width:100%">' + problemBar() +
    '<div style="width:100%;max-width:960px;display:flex;flex-wrap:wrap;gap:16px;align-items:center;justify-content:space-between"><div style="display:flex;align-items:center;gap:12px"><div style="width:32px;height:32px;border-radius:10px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center;font-weight:700;font-size:13px">MR</div><span style="font-weight:600;font-size:15px">MR Studio</span></div><div style="width:210px">' + themeButton(false, true) + '</div></div>' +
    '<div style="width:100%;max-width:960px;display:flex;gap:8px" aria-label="Setup progress">' + steps + '</div>' +
    '<div style="width:100%;max-width:960px;box-sizing:border-box;padding:40px;border-radius:24px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:28px">' + noticeBar() + body + '</div></div>';
}
function vQuestion() {
  const kinds = KINDS.filter((k) => k[4]).map((k) => { const sel = S.kind === k[0], on = k[4];   // Round 116 (I-32): planned kinds (drug target, version 1.1) are not shown
    return '<button type="button" class="row" data-a="kind" data-v="' + k[0] + '" ' + (on ? '' : 'disabled') + ' aria-pressed="' + sel + '" style="display:flex;align-items:center;gap:16px;width:100%;box-sizing:border-box;padding:20px;border-radius:16px;color:var(--text);opacity:' + (on ? 1 : .55) + ';background:' + (sel ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (sel ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s"><span style="flex:none;width:20px;height:20px;border-radius:50%;box-sizing:border-box;display:flex;align-items:center;justify-content:center;border:1.5px solid ' + (sel ? 'var(--accent)' : 'var(--mute)') + '"><span style="width:10px;height:10px;border-radius:50%;background:' + (sel ? 'var(--accent)' : 'transparent') + '"></span></span><span style="flex-grow:1;min-width:0;text-align:left"><span style="display:block;font-size:16px;font-weight:600;letter-spacing:-0.01em">' + k[1] + '</span><span style="display:block;color:var(--mute);margin-top:2px">' + k[2] + '</span></span><span class="mono" style="flex:none;font-size:11px;color:var(--mute);text-align:right">' + (on ? k[3] : 'PLANNED') + '</span></button>'; }).join('');
  const locked = !!S.study;
  const toggle = '<button type="button" role="switch" aria-label="Write a pre-registration plan" aria-checked="' + S.prereg + '" data-a="prereg" style="flex:none;width:40px;height:24px;border-radius:12px;border:0;padding:0;position:relative;background:' + (S.prereg ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;width:18px;height:18px;border-radius:50%;background:' + (S.prereg ? 'var(--accentInk)' : 'var(--mute)') + ';left:' + (S.prereg ? 19 : 3) + 'px;transition:left .15s"></span></button>';
  const main = '<header style="max-width:680px">' + eyebrow('STEP 1 OF 7 · QUESTION') + h1('What do you want to find out?') + sub('Choose the kind of question. The app sets up the right analyses, and you can still change any choice later.') + '</header>' +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><section style="flex:999 1 520px;min-width:0;display:flex;flex-direction:column;gap:10px">' + kinds + '</section>' +
    '<aside style="flex:1 1 300px;max-width:400px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:18px">' +
    '<div><label for="nm" style="display:block;font-weight:550;margin-bottom:8px">Study name</label><input id="nm" maxlength="60" value="' + esc(S.name) + '" ' + (locked ? 'disabled' : '') + ' placeholder="For example: Exposure A and outcome B" style="width:100%;box-sizing:border-box;height:44px;padding:0 14px;border-radius:12px;border:1px solid ' + (S.err ? 'var(--warn)' : 'var(--line)') + ';background:var(--bg);color:var(--text);font:inherit;' + (locked ? 'opacity:.6' : '') + '">' + (S.err ? '<div style="margin-top:8px;font-size:12px;color:var(--warn)">' + esc(S.err) + '</div>' : (locked ? '<div style="margin-top:8px;font-size:12px;color:var(--mute)">The study folder exists, so the name is fixed.</div>' : '<div style="margin-top:8px;font-size:12px;color:var(--mute);overflow-wrap:anywhere">This becomes the folder name in ' + esc(nativePath(S.root)) + '.</div>')) + '</div>' +
    '<div><label for="aim" style="display:block;font-weight:550;margin-bottom:4px">Your aim, in your own words</label><div style="font-size:12px;color:var(--mute);margin-bottom:8px">Used to start the Methods section of your draft.</div><textarea id="aim" rows="4" style="width:100%;box-sizing:border-box;padding:12px 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit;resize:vertical">' + esc(S.aim) + '</textarea></div>' +
    '<div style="display:flex;align-items:center;gap:12px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><span style="flex-grow:1"><span style="display:block;font-weight:550">Write a pre-registration plan</span><span style="display:block;font-size:12px;color:var(--mute)">Fixes your methods before you see results. Your choice is saved in the study and reported; you write and register the plan itself.</span></span>' + toggle + '</div>' +
    cta('Continue to data' + svg(IC.arrow, 16, 2.2), 'q_next') + '</aside></div>' + dagBlock() + priorBlock();
  return frame('study', 'question', main);
}
// Round 119 (I-133): the study design diagram (drawn by the engine, as Figure 1 of the package), with the datasets chosen so far
function dagNames(ids) { const rows = (S.cat && (S.cat.exposures || []).concat(S.cat.outcomes || [])) || []; return (ids || []).map((id) => { const r = rows.find((x) => x.id === id); return r ? r.name : ''; }).filter(Boolean); }
function dagBlock() { const k = S.kind || 'basic', ex = dagNames(S.ex), out = dagNames(S.out), med = k === 'mediation' ? dagNames(S.med) : [], key = [k, ex.join('|'), out.join('|'), med.join('|')].join('#');
  if (S.dagKey !== key) { S.dagKey = key; send('design_dag', { key: key, kind: k, ex: ex, out: out, med: med }); }
  const has = S.dag && S.dag.key === key && S.dag.svg;
  return '<section aria-label="Study design diagram" style="margin-top:24px;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Study design') +
    '<div style="font-size:12px;color:var(--mute)">How the question is answered, with the three instrumental-variable assumptions. It updates with the type and the datasets you choose, and becomes Figure 1 of the report.' + (ex.length || out.length ? '' : ' Datasets are named once you choose them at the next step.') + '</div>' +
    (has ? '<div role="img" aria-label="Study design diagram: ' + esc(k) + '" style="background:#fff;border-radius:12px;padding:8px;overflow-x:auto">' + S.dag.svg.replace(/width="[0-9.]+pt" height="[0-9.]+pt"/, 'width="100%" style="max-width:720px;height:auto"') + '</div>' : '<div style="color:var(--mute);font-size:13px">' + (S.dag && S.dag.key === key && S.dag.msg ? esc(S.dag.msg) + ' The report is still made, without the diagram.' : 'Drawing the diagram…') + '</div>') + '</section>'; }
// Round 119 (I-147): robustness grid (multiverse analysis) of one pair: the choices that can vary, the number of combinations and the
// expected time before starting; one combination at a time in the background, saved as it finishes, so a stopped grid resumes.
function gridState(f) { S.grid = S.grid || {}; return S.grid[f] || (S.grid[f] = { sel: {}, open: false }); }
function gridBlock(pair) { if (!pair || pair.mv || pair.med || !pair.folder) return ''; const G = gridState(pair.folder), O = G.opt, f = esc(pair.folder);
  const head = '<section aria-label="Robustness grid" style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Robustness grid') +
    '<div style="font-size:12px;color:var(--mute)">Reruns this pair\'s IVW analysis over a set of instrument-selection choices (P threshold, clumping, F filter, proxies, palindromic action, outlier removal) and shows how much the estimate depends on them. The main analysis stays the one you chose; the grid is a sensitivity analysis with its own figure, sheet and sentences in the package.</div>';
  if (!G.open) return head + '<div><button type="button" data-a="grid_open" data-f="' + f + '" style="height:36px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">Set up the grid</button></div></section>';
  if (G.msg && !O) return head + '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(G.msg) + '</div></section>';
  if (!O) return head + gridWait(G) + '</section>';
  const dims = Object.keys(G.labels || {}), sel = (k) => G.sel[k] || [O.main[k]];
  const rows = dims.map((k) => { const vals = O.values[k] || [], why = O.why[k] || '';
    return '<div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center;font-size:13px"><b style="min-width:150px">' + esc(G.labels[k]) + '</b>' + vals.map((v) => '<label style="display:flex;gap:4px;align-items:center"><input type="checkbox" data-a="grid_v" data-f="' + f + '" data-k="' + k + '" data-v="' + esc(v) + '"' + (sel(k).indexOf(v) >= 0 ? ' checked' : '') + (G.busy ? BZ : '') + '>' + esc(v) + (v === O.main[k] ? ' (main)' : '') + '</label>').join('') +
      (k === 'pthr' && O.custom_pthr ? '<input type="text" inputmode="decimal" placeholder="other, e.g. 1e-5" data-a="grid_custom" data-f="' + f + '" style="width:120px;height:28px" ' + (G.busy ? 'disabled' : '') + '>' : '') +
      (why ? '<span style="font-size:11px;color:var(--mute)">fixed: ' + esc(why) + '</span>' : '') + '</div>'; }).join('');
  const over = G.n > G.max, few = G.n < 2;
  const info = '<div style="font-size:13px">' + G.n + ' combination' + (G.n === 1 ? '' : 's') + (G.left < G.n ? ', ' + G.left + ' still to run' : '') + (G.left ? ', about ' + fmtSecs(G.secs) + ' (one at a time, each replay-checked)' : '') + '.' + (over ? ' <span style="color:var(--warn)">At most ' + G.max + ': choose fewer values.</span>' : '') + (few ? ' <span style="color:var(--mute)">Tick a second value for at least one choice.</span>' : '') + '</div>';
  const V = G.view, prog = G.busy ? busyNote((G.prog ? 'Running combination ' + G.prog.i + ' of ' + G.prog.total + ' (' + G.prog.all + ' in the grid), ' + Math.round(100 * (G.prog.i - 1) / Math.max(1, G.prog.total)) + '% done' : 'Starting the background task'), G.since,
    'Runs in the background, one combination at a time; each finished one is saved. You can leave this page, look at other results or work on another study, and come back: the progress is kept here. "Stop after this combination" ends it without losing the finished ones.') : '';   // Round 119 (I-342)
  const res = V ? '<div style="overflow:auto;background:#fff;border-radius:10px;border:1px solid var(--line);padding:6px">' + V.svg + '</div><div style="font-size:13px">' + esc(V.results) + '</div>' + (V.limitations && V.limitations.length ? '<div style="font-size:12px;color:var(--mute)">' + esc([].concat(V.limitations).join(' ')) + '</div>' : '') : '';
  const btn = (a, l, dis) => '<button type="button" data-a="' + a + '" data-f="' + f + '" ' + (dis ? 'disabled ' : '') + 'style="height:36px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">' + l + '</button>';
  return head + rows + info + (G.stale ? '<div style="font-size:12px;color:var(--warn)">The main analysis changed since the grid ran, so its saved combinations no longer apply and run again.</div>' : '') + (G.msg ? '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(G.msg) + '</div>' : '') + prog + res +
    '<div style="display:flex;gap:8px">' + (G.busy ? btn('grid_stop', 'Stop after this combination', false) : btn('grid_run', G.left < G.n && G.left > 0 ? 'Run the remaining combinations' : (G.left ? 'Run the grid' : 'Up to date'), over || few || !G.left)) + '</div></section>'; }
function gridAsk(f) { const G = gridState(f); G.seq = (G.seq || 0) + 1; const k = G.seq; G.msg = ''; G.step = null; G.asked = G.heard = Date.now(); send('grid_options', { folder: f, sel: G.sel, seq: G.seq });
  // Round 119 (I-251): "Reading the choices" stayed for ever when the answer never came (build 80: its background task could not start)
  // Round 119 (I-342): the wait ends after 3 minutes with no news from the task, not 3 minutes in all: a slow pair that keeps reporting steps is not cut off
  const chk = () => { if (G.seq !== k || G.opt || G.msg) return; if (Date.now() - G.heard < 180000) { setTimeout(chk, 15000); return; } G.msg = 'The choices of the grid did not arrive: no news from its background task for 3 minutes. Close and open the grid again; if it fails again, the activity log says why.'; if (S.screen === 'results') render(); };
  setTimeout(chk, 180000); }
// Round 119 (I-342): a wait on the grid said only "Reading the choices..." with no sign of life; now a moving sign, the step and its
// percentage, the time so far, and what the user may do meanwhile
function gridWait(G) { const st = G.step, pct = st ? Math.round(100 * (st.step - 1) / Math.max(1, st.total)) : 0;
  return busyNote(st ? 'Reading the choices of the grid: step ' + st.step + ' of ' + st.total + ', ' + esc(st.what || '') + ' (' + pct + '% done)' : 'Reading the choices of the grid: starting the background task', G.asked,
    'This runs in the background and only reads; nothing is run until you press "Run the grid". It usually takes under a minute; the first background task after MR Studio starts can take longer while R loads its packages. You can leave this page or keep working; the choices will be here when you come back.'); }
function busyNote(line, since, help) { return '<div role="status" aria-live="polite" style="display:flex;flex-direction:column;gap:4px;font-size:12px"><div style="display:flex;gap:8px;align-items:center"><span class="mrs-spin" aria-hidden="true"></span><b style="font-weight:600">' + line + '…</b>' +
  (since ? '<span class="mono" style="color:var(--mute)" data-since="' + since + '">' + fmtClock((Date.now() - since) / 1000) + '</span>' : '') + '</div>' + (help ? '<div style="color:var(--mute)">' + esc(help) + '</div>' : '') + '</div>'; }
const fmtClock = (s) => { s = Math.max(0, Math.floor(s)); return Math.floor(s / 60) + ':' + String(s % 60).padStart(2, '0') + ' so far'; };
// the moving sign and the elapsed time tick without a render, so a page the user is scrolling or typing in is not rebuilt (I-242)
(function () { const st = document.createElement('style'); st.textContent = '@keyframes mrsSpin{to{transform:rotate(360deg)}}.mrs-spin{display:inline-block;flex:none;width:14px;height:14px;box-sizing:border-box;border:2px solid var(--line);border-top-color:var(--accent);border-radius:50%;animation:mrsSpin .9s linear infinite}@media (prefers-reduced-motion:reduce){.mrs-spin{animation-duration:2.5s}}'; document.head.appendChild(st);
  setInterval(() => { document.querySelectorAll('[data-since]').forEach((el) => { const t = Number(el.getAttribute('data-since')); if (t) el.textContent = fmtClock((Date.now() - t) / 1000); }); }, 1000); })();
const fmtSecs = (s) => s < 90 ? Math.max(1, Math.round(s)) + ' s' : (s < 5400 ? Math.round(s / 60) + ' min' : (s / 3600).toFixed(1) + ' h');
// Round 119 (I-156): datasets added to OpenGWAS since the last catalogue refresh that are larger or newer than one a study uses (same
// trait and population). Find it in the Data library, download it, then set up a comparison study; the original study never changes.
function newerBlock() { if (S.newer === undefined) { S.newer = null; send('newer_list', {}); } const N = S.newer; if (!N || !(N.rows || []).length) return '';
  const fmt = (n) => (n == null || !isFinite(n)) ? '?' : Number(n).toLocaleString();
  const rows = N.rows.map((r) => '<tr><td style="padding:4px 8px;vertical-align:top">' + esc(r.study) + '<div style="color:var(--mute)">' + esc(r.role) + '</div></td><td style="padding:4px 8px;vertical-align:top">' + esc(r.trait) + ' (' + esc(r.id) + ')<div style="color:var(--mute)">' + esc(r.population || '') + ', n ' + fmt(r.n) + ', ' + (r.year || '?') + '</div></td>' +
    '<td style="padding:4px 8px;vertical-align:top"><b>' + esc(r.new_id) + '</b> (' + esc(r.why) + ')<div style="color:var(--mute)">n ' + fmt(r.new_n) + ', ' + (r.new_year || '?') + (r.new_author ? ', ' + esc(r.new_author) : '') + (r.new_consortium ? ', ' + esc(r.new_consortium) : '') + '</div></td>' +
    '<td style="padding:4px 8px;vertical-align:top;white-space:nowrap">' + (r.new_lib ? '<button type="button" data-a="newer_study" data-v="' + esc(r.key) + '" style="height:30px;padding:0 10px;border-radius:9px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">Set up a comparison study</button>' : '<button type="button" data-a="newer_find" data-v="' + esc(r.key) + '" style="height:30px;padding:0 10px;border-radius:9px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">Find it in the Data library</button>') +
    ' <button type="button" data-a="newer_dismiss" data-v="' + esc(r.key) + '" aria-label="Dismiss this alert" style="height:30px;padding:0 10px;border-radius:9px;border:1px solid var(--line);background:transparent;color:var(--mute)">Dismiss</button></td></tr>').join('');
  return '<section aria-label="Newer datasets" style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Newer datasets for your studies') +
    '<div style="font-size:12px;color:var(--mute)">The OpenGWAS catalogue refresh' + (N.checked ? ' of ' + esc(N.checked) : '') + ' added these datasets with the same trait and population as one your studies use, with a larger sample or a later year. Download one into the Data library (with the same role), then set up a comparison study: it repeats the study with the newer dataset, ready to run, and your original study and its results do not change. After running it, Compare two runs on Results shows both side by side.</div>' +
    (S.newerMsg ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(S.newerMsg) + '</div>' : '') +
    '<div style="overflow:auto"><table style="border-collapse:collapse;font-size:12px"><tr><th style="text-align:left;padding:4px 8px">Study</th><th style="text-align:left;padding:4px 8px">Dataset used</th><th style="text-align:left;padding:4px 8px">Newer dataset</th><th></th></tr>' + rows + '</table></div></section>'; }
// Round 119 (I-143): one selected variant per screen, chosen by a click on any interactive figure (or a point of the Check scatter or
// Manhattan plot); its values are shown under the figures and every row or point that carries its data-snp is highlighted.
// the selected variant is marked in each interactive figure, and a zoom survives the redraw a selection causes
function plySel(el, x) { if (x._range) window.Plotly.relayout(el, { 'xaxis.range': x._range.x, 'yaxis.range': x._range.y });
  el.on('plotly_relayout', (ev) => { if (ev && (ev['xaxis.autorange'] || ev['yaxis.autorange'])) { x._range = null; return; } const L = el._fullLayout; if (L && L.xaxis && L.yaxis) x._range = { x: L.xaxis.range.slice(), y: L.yaxis.range.slice() }; });
  el.on('plotly_doubleclick', () => { x._range = null; });
  const idx = [], tr = []; (el.data || []).forEach((t, i) => { if (Array.isArray(t.customdata)) { tr.push(i); idx.push(S.selVar ? t.customdata.map((c, j) => c === S.selVar ? j : -1).filter((j) => j >= 0) : null); } });
  if (tr.length && S.selVar) window.Plotly.restyle(el, { selectedpoints: idx, 'selected.marker.color': '#d69e2e', 'selected.marker.size': 12, 'unselected.marker.opacity': 0.55 }, tr); }
function selVar(id) { S.selVar = S.selVar === id ? null : id; render(); }
function markSelVar() { const id = S.selVar; document.querySelectorAll('[data-snp]').forEach((el) => { const on = !!id && el.getAttribute('data-snp') === id; if (el.tagName === 'TR') { el.style.outline = on ? '2px solid var(--accent)' : ''; return; }
  const sh = el.tagName === 'g' ? el.querySelector('circle,rect,polygon,path') : el; if (!sh) return; if (!sh.hasAttribute('data-stroke')) { sh.setAttribute('data-stroke', sh.getAttribute('stroke') || 'none'); sh.setAttribute('data-sw', sh.getAttribute('stroke-width') || '1'); }
  sh.setAttribute('stroke', on ? '#d69e2e' : sh.getAttribute('data-stroke')); sh.setAttribute('stroke-width', on ? '3' : sh.getAttribute('data-sw')); }); }
// Round 119 (I-249): one rule for a variant's numbers in the selected-variant bar and the plot tooltips: effects, SEs and ratios to 4
// significant digits (scientific notation below 0.0001), P as everywhere else (pEq), F to one decimal as in the Instruments card
function sig4(x) { if (x == null || !isFinite(x)) return 'NA'; const a = Math.abs(x); return (a !== 0 && (a < 1e-4 || a >= 1e6)) ? Number(x).toExponential(3) : Number(Number(x).toPrecision(4)).toString(); }
function fStat(x) { return (x == null || !isFinite(x)) ? 'NA' : Number(x).toFixed(1); }
function selVarPanel(pay) { const id = S.selVar; if (!id || !pay) return ''; const v = (pay.variants || []).find((x) => x.id === id); if (!v) return '';
  const kept = (pay.variants || []).filter((x) => x.keep && isFinite(x.bx) && isFinite(x.sy) && x.sy > 0), wt = (x) => (x.bx * x.bx) / (x.sy * x.sy), tw = kept.reduce((a, x) => a + wt(x), 0), g = sig4;
  const z = isFinite(v.bx / v.sx) ? Math.abs(v.bx / v.sx) : NaN, pz = isFinite(z) ? 2 * normTail(z) : NaN;
  const cells = [['Variant', v.id], ['beta exposure', g(v.bx) + ' (SE ' + g(v.sx) + ')'], ['beta outcome', g(v.by) + ' (SE ' + g(v.sy) + ')'], ['P exposure', isFinite(pz) ? pEq(pz).replace(/^= /, '') : 'NA'], ['F', fStat(z * z)], ['IVW weight', v.keep && tw > 0 ? (100 * wt(v) / tw).toFixed(1) + '%' : 'not used'], ['Wald ratio', g(v.by / v.bx)], ['Used in the analysis', v.keep ? 'yes' : 'no']];
  return '<div role="status" aria-live="polite" style="box-sizing:border-box;padding:12px 14px;border-radius:12px;background:var(--panel2);display:flex;flex-wrap:wrap;gap:6px 18px;align-items:center;font-size:12px"><b>Selected variant</b>' + cells.map((c) => '<span><span style="color:var(--mute)">' + esc(c[0]) + '</span> <span class="mono">' + esc(c[1]) + '</span></span>').join('') + '<button type="button" data-a="selvar_clear" style="height:26px;padding:0 10px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text)">Clear</button></div>'; }
function normTail(z) { if (z < 3) return 1 - normCdf(z); const d = 0.3989422804014327 * Math.exp(-z * z / 2); let f = z; for (let k = 40; k >= 1; k--) f = z + k / f; return d / f; }   // upper tail; continued fraction for z >= 3 keeps strong instruments exact (P below 1e-300 shows as 0)
function normCdf(x) { const t = 1 / (1 + 0.2316419 * Math.abs(x)), d = 0.3989422804014327 * Math.exp(-x * x / 2), p = d * t * (0.31938153 + t * (-0.356563782 + t * (1.781477937 + t * (-1.821255978 + t * 1.330274429)))); return x >= 0 ? 1 - p : p; }
// Round 119 (I-149): reviewer replay viewer: check anyone's MR Studio package or capsule (files against SHA256SUMS, every script rerun
// in a temporary copy, each saved number compared, versions used and present). No study and no token needed; nothing is written into it.
function verifyBlock() { const V = S.ver = S.ver || {}, R = V.res;
  const head = '<section aria-label="Check a package" style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Check a package from someone else') +
    '<div style="font-size:12px;color:var(--mute)">For reviewers and co-authors: choose an MR Studio package folder, a reproducibility_capsule.zip, or the folder it was unpacked to. MR Studio checks every file against its SHA-256 checksum, reruns every script from the saved analysis data in a temporary copy, compares each saved estimate with the rerun, and lists the R and package versions used and on this computer. No account or token is needed, and nothing is written into the folder you open; the report is saved in MR Studio\'s own folder. Checking runs the package\'s own R scripts on this computer (nothing is sent anywhere), so open packages only from people you trust. The across-pairs analyses and figure scripts are checked by checksum, not rerun.</div>';
  const row = '<div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center"><input id="verify_path" type="text" placeholder="Folder or .zip path" value="' + esc(V.path || '') + '" style="flex:1 1 360px;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)"' + (V.busy ? BZ : '') + '>' +
    '<button type="button" data-a="' + (S.lab ? 'verify_upload' : 'verify_browse') + '" ' + (V.busy ? 'disabled ' : '') + 'style="height:36px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">' + (S.lab ? 'Upload a capsule (.zip)…' : 'Choose folder…') + '</button>' +
    (V.busy ? '<button type="button" data-a="verify_stop" style="height:36px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">Stop after this pair</button>' : '<button type="button" data-a="verify_go" style="height:36px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">Check</button>') + '</div>';
  const prog = V.busy ? '<div style="font-size:12px">' + (V.prog && V.prog.step === 'pairs' ? 'Rerunning pair ' + V.prog.i + ' of ' + V.prog.total + ' (' + esc(V.prog.pair || '') + ')…' : 'Checking the files…') + '</div>' : '';
  const tb = (hdr, rows) => '<div style="overflow:auto;max-height:36vh"><table style="border-collapse:collapse;font-size:12px"><tr>' + hdr.map((x) => '<th style="text-align:left;padding:3px 8px;border-bottom:1px solid var(--line)">' + esc(x[1]) + '</th>').join('') + '</tr>' + rows.map((r) => '<tr>' + hdr.map((x) => { const v = r[x[0]]; return '<td style="padding:3px 8px;border-bottom:1px solid var(--line)' + (x[0] === 'status' && /^not|changed|missing/.test(String(v)) ? ';color:var(--warn)' : '') + '">' + esc(typeof v === 'number' ? (isFinite(v) ? Number(v.toPrecision(6)) : '') : (v === true ? 'yes' : v === false ? 'no' : (v == null ? '' : v))) + '</td>'; }).join('') + '</tr>').join('') + '</table></div>';
  const res = R ? (R.msg ? '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(R.msg) + '</div>' : '<div style="font-size:14px;font-weight:600;color:' + (/^Verified/.test(R.summary[0] || '') ? 'var(--good, #2e7d32)' : 'var(--warn)') + '">' + esc(R.summary[0] || '') + '</div><div style="font-size:12px">' + R.summary.slice(1).map(esc).join('<br>') + '</div>' +
    '<b style="font-size:13px">Numbers</b>' + tb([['pair', 'Pair'], ['method', 'Method'], ['estimand', 'Estimate'], ['saved', 'Saved'], ['rerun', 'Rerun'], ['rel_diff', 'Relative difference'], ['status', 'Result'], ['note', 'Why']], R.estimates || []) +
    '<b style="font-size:13px">Versions</b>' + tb([['item', ''], ['used', 'Used'], ['present', 'On this computer'], ['same', 'Same']], R.versions || []) +
    '<b style="font-size:13px">Files</b>' + (R.files && R.files.length ? tb([['file', 'File'], ['status', 'Result']], R.files) : '<div style="font-size:12px;color:var(--mute)">' + (R.n_files ? 'All ' + R.n_files + ' files verified.' : 'No checksum list was found.') + '</div>') +
    (R.report ? '<div><button type="button" data-a="verify_report" style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">' + (S.lab ? 'Download the verification report (.tar.gz)' : 'Show the verification report (HTML and workbook)') + '</button></div>' : '')) : '';
  return head + row + prog + res + '</section>'; }
// Round 119 (I-152): read-only comparison of two runs (this pair and a sensitivity set, two pairs, or pairs of two studies)
const crId = (r) => r ? (r.here ? '' : r.study + '/') + (r.archive ? r.archive + '/' : '') + r.folder : '';   // Round 119 (I-254): an earlier run has its own id
function compareBlock(pair) { const C = S.cr = S.cr || {}, runs = C.runs || [], a = C.a || (pair && pair.folder ? pair.folder : ''), opt = (sel) => '<option value="">Choose a run</option>' + runs.map((r) => '<option value="' + esc(crId(r)) + '"' + (crId(r) === sel ? ' selected' : '') + '>' + esc((r.here ? '' : r.study + ': ') + r.label) + '</option>').join('');
  const head = '<section aria-label="Compare two runs" style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Compare two runs') +
    '<div style="font-size:12px;color:var(--mute)">Puts two saved runs side by side, for example a pair and one of its sensitivity sets (proxies off, outliers removed), two pairs, or a pair of another study: the settings that differ, the datasets, the instruments added and removed, and every estimate with the change. Read-only: nothing is rerun or changed. A figure and a workbook are saved in the study folder (06_comparisons).</div>';
  if (!C.open) return head + '<div><button type="button" data-a="cr_open" style="height:36px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">Choose the runs</button></div></section>';
  const R = C.res, sel = '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center;font-size:13px"><label>A <select data-f="cr_a" style="max-width:320px">' + opt(a) + '</select></label><label>B <select data-f="cr_b" style="max-width:320px">' + opt(C.b || '') + '</select></label><button type="button" data-a="cr_run" ' + (C.busy || !a || !C.b ? 'disabled ' : '') + 'style="height:34px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">' + (C.busy ? 'Comparing…' : 'Compare') + '</button></div>';
  const tbl = (hdr, rows) => '<div style="overflow:auto;max-height:40vh"><table style="border-collapse:collapse;font-size:12px"><tr>' + hdr.map((x) => '<th style="text-align:left;padding:3px 8px;border-bottom:1px solid var(--line)">' + esc(x[1]) + '</th>').join('') + '</tr>' + rows.map((r) => '<tr>' + hdr.map((x) => { const v = r[x[0]]; return '<td style="padding:3px 8px;border-bottom:1px solid var(--line)">' + esc(typeof v === 'number' ? (isFinite(v) ? Number(v.toPrecision(4)) : '') : (v === true ? 'yes' : v === false ? 'no' : (v == null ? '' : v))) + '</td>'; }).join('') + '</tr>').join('') + '</table></div>';
  const res = R && R.key === crId({ here: true, folder: a }) + '|' + (C.b || '') ? (R.msg ? '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(R.msg) + '</div>' : '<div style="font-size:13px">' + R.text.map(esc).join(' ') + '</div>' + (R.svg ? '<div style="overflow:auto;background:#fff;border-radius:10px;border:1px solid var(--line);padding:6px">' + R.svg + '</div>' : '') +
    '<b style="font-size:13px">Estimates</b>' + tbl([['method', 'Method'], ['estimand', 'Estimand'], ['estimate_A', 'A'], ['estimate_B', 'B'], ['change', 'Change'], ['p_A', 'P (A)'], ['p_B', 'P (B)'], ['n_ivs_A', 'Instruments (A)'], ['n_ivs_B', 'Instruments (B)']], (R.estimates || []).map((r) => Object.assign({}, r, { p_A: fpr(r.p_A, r.p_resolution_A), p_B: fpr(r.p_B, r.p_resolution_B) }))) +
    '<b style="font-size:13px">Settings that differ</b>' + (R.settings && R.settings.length ? tbl([['setting', 'Setting'], ['A', 'A'], ['B', 'B']], R.settings) : '<div style="font-size:12px;color:var(--mute)">None.</div>') +
    '<b style="font-size:13px">Datasets</b>' + tbl([['item', ''], ['A', 'A'], ['B', 'B'], ['same', 'Same']], R.datasets || []) +
    '<b style="font-size:13px">Instruments added or removed</b>' + (R.instruments && R.instruments.length ? tbl([['variant', 'Variant'], ['change', 'Change']], R.instruments) : '<div style="font-size:12px;color:var(--mute)">The same instruments in both.</div>') +
    '<div><button type="button" data-a="cr_folder" style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">' + (S.lab ? 'Download the figure and workbook (.tar.gz)' : 'Show the figure and workbook in the folder') + '</button></div>') : '';
  // Round 119 (I-254): the list is read in the background; while it is read, say so; when it failed or holds fewer than two runs, say why
  if (C.loading) return head + '<div style="font-size:12px;color:var(--mute)">Loading the runs…</div></section>';
  if (C.msg) return head + '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(C.msg) + '</div><div><button type="button" data-a="cr_open" style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">Try again</button></div></section>';
  if (runs.length < 2) return head + '<div style="font-size:13px">Only ' + (runs.length ? 'one saved run' : 'no saved run') + ' so far, so there is nothing to compare. Run a sensitivity set or another pair first; an earlier run of a pair is listed once the pair is run again.</div></section>';
  return head + sel + res + '</section>'; }
// Round 119 (I-139): reviewer self-check by fixed rules: status, numbers and a sentence to adapt in a reply (also a sheet and a report section)
const RV_COL = { REVIEW: 'var(--warn)', 'NOT RUN': 'var(--mute)', OK: 'var(--good, #2e7d32)', 'NOT APPLICABLE': 'var(--mute)' };
// the results the self-check read: the pairs' folders and their saved payload times; rows for other results are hidden
const _payIds = new WeakMap(); let _payN = 0; const payId = (o) => { if (!o || typeof o !== 'object') return 0; if (!_payIds.has(o)) _payIds.set(o, ++_payN); return _payIds.get(o); };
const revKey = () => (S.pairs || []).map((p) => (p.folder || '') + '@' + payId((S.payloads || {})[p.folder])).join('|');
function reviewBlock() { const R0 = S.rev || {}, R = (R0.key === undefined || R0.key === revKey() || R0.busy) ? R0 : { stale: true }, rows = R.rows || [], n = (s) => rows.filter((r) => r.status === s).length;
  return '<section aria-label="Reviewer self-check" style="margin-top:24px;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Reviewer self-check') +
    '<div style="font-size:12px;color:var(--mute)">The points reviewers of MR studies often raise, checked by fixed rules on your results: instrument strength, number of instruments, sample overlap, ancestry, heterogeneity, the MR-Egger intercept and I2GX, Steiger direction, agreement between methods, outliers, proxies, palindromic variants, multiple testing and power. Each comes with the numbers and a sentence you can adapt in a reply. The package has the same list as a sheet and a report section.</div>' +
    (R.stale ? '<div style="font-size:12px;color:var(--warn)">The results changed since the last self-check. Run it again.</div>' : '') + (R.msg ? '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(R.msg) + '</div>' : '') +
    (rows.length ? '<div style="font-size:13px">' + n('REVIEW') + ' for review, ' + n('NOT RUN') + ' not run, ' + n('OK') + ' without concern.</div><div style="max-height:50vh;overflow:auto;border:1px solid var(--line);border-radius:10px">' +
      rows.map((r) => '<div style="padding:8px 10px;border-bottom:1px solid var(--line);display:flex;flex-direction:column;gap:3px"><div style="display:flex;gap:8px;align-items:baseline;flex-wrap:wrap"><b style="font-size:11px;color:' + (RV_COL[r.status] || 'var(--mute)') + '">' + esc(r.status) + '</b><b style="font-size:13px">' + esc(r.check) + '</b><span style="font-size:12px;color:var(--mute)">' + esc(r.pair) + ' · ' + esc(r.numbers) + '</span></div><div style="font-size:12px">' + esc(r.reply) + '</div></div>').join('') + '</div>' : '') +
    '<div><button type="button" data-a="reviewer_check" ' + (R.busy ? 'disabled ' : '') + 'style="height:40px;padding:0 16px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">' + (R.busy ? 'Checking…' : rows.length ? 'Check again' : 'Run the self-check') + '</button></div></section>'; }
// Round 119 (I-138): earlier evidence on the same question, listed with its source and the date checked; nothing is interpreted
function priorArgs() { return { ex: dagNames(S.ex), out: dagNames(S.out), med: S.kind === 'mediation' ? dagNames(S.med) : [] }; }
// Round 119 (I-336): the check starts as soon as exposure and outcome are known (from render, on any step), not when the card is first drawn
// or its button pressed: the saved answer is asked for, and the lookup runs by itself once per traits if any pair is not checked yet
function priorAuto() { const a = priorArgs(), key = JSON.stringify(a); if (!a.ex.length || !a.out.length || !S.study) return;
  if (S.priorKey !== key) { S.priorKey = key; S.prior = { key: key }; send('prior_cached', Object.assign({ key: key }, a)); } }
function priorAutoRun(res) { const key = S.priorKey; S.priorAutoDone = S.priorAutoDone || {}; if (!key || S.priorAutoDone[key] || (S.prior || {}).busy || (S.ogw || {}).offline) return;
  const ps = (res && res.pairs) || []; if (!ps.length || ps.every((r) => r.mreve_checked && r.pubmed_checked)) return;
  S.priorAutoDone[key] = 1; S.prior = Object.assign(S.prior || {}, { busy: true, msg: '' }); send('prior_check', Object.assign(priorArgs(), { key: key, refresh: false })); }
// Round 119 (I-336): every hit, in pages of 20 with sheet-like tabs ("1-20", "21-28") and the total
const PRIOR_PG = 20;
// I-404 (23 Dec): a tab click redrew the whole Publish page, so switching was slow and a quick click could land on a page being replaced.
// Every page is now in the page from the start, the others hidden; a click only shows one and hides the rest (priorShow), with no redraw.
function priorPage(list, id) { S.priorPg = S.priorPg || {}; const n = list.length, np = Math.ceil(n / PRIOR_PG), pg = Math.min(np - 1, Math.max(0, Number(S.priorPg[id] || 0)));
  const tabs = np > 1 ? '<div role="tablist" style="display:flex;flex-wrap:wrap;gap:4px;align-items:center;font-size:12px"><span style="color:var(--mute)">' + n + ' in all:</span>' + Array.from({ length: np }, (_, i) => '<button type="button" role="tab" aria-selected="' + (i === pg) + '" data-a="prior_pg" data-v="' + esc(id + '|' + i) + '" data-prior-tab="' + esc(id) + '" data-i="' + i + '" style="' + priorTabCss(i === pg) + '">' + (i * PRIOR_PG + 1) + '-' + Math.min(n, (i + 1) * PRIOR_PG) + '</button>').join('') + '</div>' : '';
  const pages = Array.from({ length: Math.max(1, np) }, (_, i) => list.slice(i * PRIOR_PG, (i + 1) * PRIOR_PG));
  // wrap(rows) gives one page's HTML; attrs(i) marks its outer element so priorShow can find it
  const attrs = (i) => ' data-prior-of="' + esc(id) + '" data-i="' + i + '"' + (i === pg ? '' : ' hidden');
  return { tabs: tabs, rows: pages[pg] || [], pages: pages, attrs: attrs }; }
function priorTabCss(on) { return 'height:24px;padding:0 8px;border-radius:6px 6px 0 0;border:1px solid var(--line);border-bottom:' + (on ? '2px solid var(--accent)' : '1px solid var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-size:12px;cursor:pointer'; }
function priorShow(id, i) { const r = $root();
  r.querySelectorAll('[data-prior-of]').forEach((el) => { if (el.getAttribute('data-prior-of') === id) el.hidden = Number(el.getAttribute('data-i')) !== i; });
  r.querySelectorAll('[data-prior-tab]').forEach((b) => { if (b.getAttribute('data-prior-tab') === id) { const on = Number(b.getAttribute('data-i')) === i; b.setAttribute('aria-selected', String(on)); b.style.cssText = priorTabCss(on); } }); }
// I-405: checking again failed and the answers saved before are shown: said above the list, in the warning colour
function priorWarn(t) { return t ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(t) + '</div>' : ''; }
function priorBlock() { const a = priorArgs(), key = JSON.stringify(a), P = S.prior || {};
  if (!a.ex.length || !a.out.length) return '';
  priorAuto();
  const R = P.key === key ? P.res : null, nf = (x) => isFinite(x) && x !== null ? Number(x).toPrecision(3) : 'NA';
  const pair = (r) => { const me = r.mreve || [], pm = r.pubmed || [], MP = priorPage(me, r.key + ' mreve'), PP = priorPage(pm, r.key + ' pubmed');
    // I-405: a source that could not be reached says so in the warning colour, with what to press
    const noteCss = (t) => / Nothing was saved for this source/.test(t || '') ? 'font-size:12px;color:var(--warn)' : 'font-size:12px;color:var(--mute)';
    const meT = me.length ? '<table style="width:100%;border-collapse:collapse;font-size:12px"><thead><tr style="text-align:left;color:var(--mute)"><th>Exposure dataset</th><th>Outcome dataset</th><th>Direction</th><th>Estimate (SE)</th><th>P</th><th>Method</th></tr></thead>' + MP.pages.map((rows, i) => '<tbody' + MP.attrs(i) + '>' +
      rows.map((x) => '<tr style="border-top:1px solid var(--line)' + (x.same ? ';background:var(--panel2)' : '') + '"><td>' + esc(x.exposure_trait + ' (' + x.exposure_id + ')') + '</td><td>' + esc(x.outcome_trait + ' (' + x.outcome_id + ')') + '</td><td>' + esc(x.direction) + '</td><td class="mono">' + nf(x.b) + ' (' + nf(x.se) + ')</td><td class="mono">' + nf(x.pval) + '</td><td>' + esc(x.method + (x.selection ? ', ' + x.selection : '')) + '</td></tr>').join('') + '</tbody>').join('') +
      '</table>' + MP.tabs : '<div style="' + noteCss(r.mreve_note) + '">' + esc(r.mreve_note || 'EpiGraphDB has no precomputed MR for these two trait names, exactly as written here.') + '</div>';
    const pmT = pm.length ? PP.pages.map((rows, i) => '<div' + PP.attrs(i) + '><ul style="margin:0;padding-left:18px;font-size:12px;display:flex;flex-direction:column;gap:4px">' + rows.map((x) => '<li>' + esc((x.first_author || 'Unknown') + (x.n_authors > 1 ? ' et al.' : '') + ' (' + (x.year || 'n.d.') + '). ' + x.title + (/[.?!]$/.test(x.title || '') ? ' ' : '. ') + x.journal + '. ') + '<a href="' + esc(x.link) + '" target="_blank" rel="noopener">PMID ' + esc(x.pmid) + '</a></li>').join('') + '</ul></div>').join('') + PP.tabs +
      (r.pubmed_count > pm.length ? '<div style="font-size:12px;color:var(--mute)">' + r.pubmed_count + ' found; the newest ' + pm.length + ' are listed.</div>' : '') : '<div style="' + noteCss(r.pubmed_note) + '">' + esc(r.pubmed_note || 'PubMed found no paper that names both traits exactly as written here and Mendelian randomization in the title or abstract. Papers that use other names are not found by this search.') + '</div>';
    return '<div style="display:flex;flex-direction:column;gap:8px;padding-top:10px;border-top:1px solid var(--line)"><b style="font-size:14px">' + esc(r.exposure + ' and ' + r.outcome) + '</b>' +
      '<div style="font-size:12px;font-weight:600">EpiGraphDB MR-EvE' + (r.mreve_checked ? ' <span style="font-weight:400;color:var(--mute)">(checked ' + esc(r.mreve_checked) + '; your own datasets shaded)</span>' : '') + '</div>' + priorWarn(r.mreve_warn) + meT +
      '<div style="font-size:12px;font-weight:600">PubMed' + (r.pubmed_checked ? ' <span style="font-weight:400;color:var(--mute)">(checked ' + esc(r.pubmed_checked) + '; search: ' + esc(r.pubmed_term) + ')</span>' : '') + '</div>' + priorWarn(r.pubmed_warn) + pmT + '</div>'; };
  const any = R && (R.pairs || []).some((r) => r.mreve_checked || r.pubmed_checked);
  return '<section aria-label="Earlier studies" style="margin-top:24px;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + H2('Earlier studies on this question') +
    '<div style="font-size:12px;color:var(--mute)">Optional. Lists EpiGraphDB\'s precomputed MR estimates between OpenGWAS datasets (MR-EvE) and papers on PubMed that name both traits and Mendelian randomization in the title or abstract, for each pair, as the sources give them. PubMed is searched for the exact trait names shown with each pair: papers that use another name or a short form (coronary artery disease for coronary heart disease, BMI for body mass index) are not found, and some papers in the list only mention the method. This is not a complete search of the literature; for a paper, also search PubMed yourself with the other names. Only the trait names are sent. The results are saved in the study with the date checked, so they also show offline. MR Studio does not summarise or judge them; read the papers.</div>' +
    (R && R.skipped && R.skipped.length ? '<div style="font-size:12px;color:var(--mute)">Not checked: ' + esc(R.skipped.join('; ')) + '.</div>' : '') +
    (P.msg ? '<div role="alert" style="font-size:13px;color:var(--warn)">' + esc(P.msg) + '</div>' : '') +
    (R ? (R.pairs || []).map(pair).join('') + (R.more ? '<div style="font-size:12px;color:var(--mute)">The first ' + R.pairs.length + ' pairs are checked; ' + R.more + ' more are not.</div>' : '') : '') +
    '<div><button type="button" data-a="prior_check" ' + (P.busy ? 'disabled ' : '') + 'style="height:40px;padding:0 16px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:600">' + (P.busy ? 'Checking…' : R && (R.pairs || []).length && (R.pairs || []).every((r) => r.mreve_checked && r.pubmed_checked) ? 'Check again' : any ? 'Check the pairs not checked yet' : 'Check earlier studies') + '</button>' + (P.busy ? ' <span style="font-size:12px;color:var(--mute)">Each source is asked in turn and tried twice; on a slow connection this can take a few minutes. Answers are saved as they arrive.</span>' : '') + '</div></section>'; }
// Round 119 (I-137): ready exposure lists (fixed, versioned lists of OpenGWAS IDs); the user ticks some or all, and the instruments are downloaded one at a time
// Round 136 (A-454): defined inside vData() only, so the window of the ready lists could not be drawn once a list was loaded
const lnk = (lab, act, v) => '<button type="button" data-a="' + act + '" data-v="' + v + '" style="padding:0;border:0;background:transparent;color:var(--accent);font-size:12px;text-decoration:underline;cursor:pointer;white-space:nowrap;flex:0 0 auto">' + lab + '</button>';   // Round 89: add data from the study; Round 119 (I-376): never broken inside a label
// Round 136 (A-462): the first press asks, the second press within 20 seconds deletes
const sureOn = (a, v) => !!S.sure && S.sure.k === a + '|' + (v || '') && Date.now() - S.sure.at < 20000;
function sure(a, v) { if (sureOn(a, v)) { S.sure = null; return true; } S.sure = { k: a + '|' + (v || ''), at: Date.now() }; render(); return false; }
const FILE_MAX = 2 * 1073741824;
const EXL_CAP = { multi: 6, mediation: 1 };
function exlPanel() { const X = S.exl; if (!X || !X.open) return '';
  const lists = X.lists || [], L = lists.find((l) => l.list_key === X.key), mem = X.key && X.members && X.membersKey === X.key ? X.members : null, q = (X.q || '').trim().toLowerCase();
  const sel = Object.keys(X.sel || {}).filter((k) => X.sel[k]), k = sel.length, nOut = Math.max(1, (S.out || []).length), tests = k * nOut * (S.kind === 'bidir' ? 2 : 1), cap = EXL_CAP[S.kind];
  const match = mem ? mem.filter((r) => !q || (r.trait + ' ' + r.id).toLowerCase().indexOf(q) >= 0) : [], shown = match.slice(0, X.more ? 400 : 100);
  const pick = '<label style="display:flex;flex-direction:column;gap:6px;font-size:13px;font-weight:550">List<select data-f="exl_key" style="' + INP + ';height:40px"><option value="">Choose a list</option>' + lists.map((l) => '<option value="' + esc(l.list_key) + '"' + (l.list_key === X.key ? ' selected' : '') + '>' + esc(l.group + ': ' + l.list_name + ' (' + Number(l.n).toLocaleString() + ')') + '</option>').join('') + '</select></label>';
  const info = L ? '<div style="font-size:12px;color:var(--mute)">Version ' + esc(L.version) + ', chosen by one fixed rule (' + esc(L.rule) + ') from the OpenGWAS catalogue as downloaded on ' + esc(String(L.catalogue_fetched).slice(0, 10)) + '. The list never changes within a version, so the same IDs are used every time.</div>' : '';
  const rows = mem ? '<input id="exl_q" data-f="exl_q" value="' + esc(X.q || '') + '" placeholder="Filter by trait or ID" aria-label="Filter the list" style="' + INP + ';height:38px">' +
    '<div style="display:flex;flex-wrap:wrap;gap:12px;font-size:12px;align-items:center"><span style="color:var(--mute)">' + (match.length > shown.length ? 'Showing ' + shown.length + ' of ' + match.length.toLocaleString() + ' matching. ' : match.length.toLocaleString() + ' matching. ') + '</span>' + lnk('Tick all ' + match.length.toLocaleString() + ' matching', 'exl_all', '1') + lnk('Untick all', 'exl_all', '0') + (match.length > shown.length && !X.more ? lnk('Show more', 'exl_more', '') : '') + '</div>' +
    '<div style="max-height:40vh;overflow:auto;border:1px solid var(--line);border-radius:10px">' + shown.map((r) => '<label style="display:flex;gap:10px;align-items:center;padding:6px 10px;border-bottom:1px solid var(--line);font-size:13px"><input type="checkbox" data-a="exl_t" data-v="' + esc(r.id) + '"' + (X.sel && X.sel[r.id] ? ' checked' : '') + '><span style="flex:1">' + esc(r.trait) + '</span><span class="mono" style="font-size:11px;color:var(--mute)">' + esc(r.id) + (r.n ? ' · N ' + Number(r.n).toLocaleString() : '') + '</span></label>').join('') + '</div>' : (X.key ? '<div style="color:var(--mute)">Loading the list…</div>' : '');
  const warn = k ? '<div role="status" style="font-size:12px;padding:10px 12px;border-radius:10px;background:var(--panel2)">' + k + ' exposure' + (k === 1 ? '' : 's') + ' ticked: ' + tests.toLocaleString() + ' test' + (tests === 1 ? '' : 's') + ' with ' + nOut + ' outcome' + (nOut === 1 ? '' : 's') + (S.kind === 'bidir' ? ' in both directions' : '') + '. With a Bonferroni correction the threshold is P < ' + fmtThr(0.05 / tests) + '; set the correction at Methods (multiple testing), and the report states the number of tests. Each exposure is one OpenGWAS request (it counts against your allowance), made one after another; the pairs then run one at a time, as every MR Studio run does.' + (cap && k > cap ? ' <b style="color:var(--warn)">This study type takes at most ' + cap + ' exposure' + (cap === 1 ? '' : 's') + '.</b>' : '') + '</div>' : '';
  const prog = X.busy ? '<div role="status" style="font-size:13px">Downloading ' + (X.i || 0) + ' of ' + (X.total || k) + (X.cur ? ': ' + esc(X.cur) : '') + '… ' + lnk('Stop after this one', 'exl_stop', '') + '</div>' : '';
  const done = X.done ? '<div role="status" style="font-size:13px">' + X.done.got + ' downloaded or already in your library and added as exposures' + (X.done.stopped ? ' (stopped)' : '') + '.' + (X.done.failed.length ? ' ' + X.done.failed.length + ' could not be downloaded: ' + X.done.failed.slice(0, 8).map((f) => esc(f.trait + ' (' + f.id + '): ' + f.why)).join('; ') + (X.done.failed.length > 8 ? '; and ' + (X.done.failed.length - 8) + ' more, listed with the reasons in exposure_list.json in the study' : '') : '') + '</div>' : '';
  const go = !X.busy && k && !(cap && k > cap) ? '<button type="button" class="cta" data-a="exl_dl" style="height:44px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600">Download the instruments of ' + k + ' exposure' + (k === 1 ? '' : 's') + '</button>' : '';
  return '<div class="modal-bg" data-a="exl_close_bg"><div role="dialog" aria-modal="true" aria-label="Ready exposure lists" style="width:100%;max-width:720px;max-height:92vh;overflow:auto;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:14px">' +
    '<div style="display:flex;justify-content:space-between;gap:10px"><b style="font-size:17px">Ready exposure lists</b>' + (X.busy ? '' : '<button type="button" data-a="exl_close" aria-label="Close" style="border:0;background:transparent;color:var(--mute)">Close</button>') + '</div>' +
    '<div style="font-size:12px;color:var(--mute)">Fixed lists of OpenGWAS datasets (version ' + esc(X.version || '1') + '). Tick some or all; each exposure\'s instruments are downloaded with the default settings (P < 5e-8, clumped live on the OpenGWAS server at r2 0.001 within 10,000 kb, the dataset\'s own ancestry), then they are added to this study as exposures. The list, its version and the IDs you ticked are saved in the study and named in the Methods.</div>' +
    (X.msg ? '<div role="alert" style="color:var(--warn);font-size:13px">' + esc(X.msg) + '</div>' : '') + pick + info + rows + warn + prog + done + go + '</div></div>'; }
function rowItem(r, key) {
  const sel = S[key].indexOf(r.id) >= 0;
  return '<button type="button" class="row" data-a="pick_' + key + '" data-v="' + esc(r.id) + '" aria-pressed="' + sel + '" style="display:flex;align-items:center;gap:12px;width:100%;box-sizing:border-box;padding:14px;border-radius:14px;color:var(--text);background:' + (sel ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (sel ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s"><span style="flex:none;width:20px;height:20px;border-radius:6px;display:flex;align-items:center;justify-content:center;box-sizing:border-box;color:var(--accentInk);background:' + (sel ? 'var(--accent)' : 'transparent') + ';border:1.5px solid ' + (sel ? 'var(--accent)' : 'var(--mute)') + '">' + (sel ? svg(IC.tick, 12, 3.5) : '') + '</span><span style="flex-grow:1;min-width:0;text-align:left"><span style="display:block;font-weight:550;font-size:14px">' + esc(r.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + esc(r.src) + ' · <span title="' + esc(IMP_HELP.n_rule) + '">N ' + esc(r.n) + '</span>' + (r.pub ? ' · ' + esc(r.pub) : '') + '</span>' + (r.ready ? '<span style="display:block;font-size:12px;margin-top:4px;color:' + (r.ready_lvl === 'warn' ? 'var(--warn)' : 'var(--mute)') + '">' + esc(r.ready) + '</span>' : '') + '</span><span style="flex:none;display:flex;flex-direction:column;align-items:flex-end;gap:6px">' + (r.src === 'Imported' || r.src === 'OpenGWAS' ? '<span class="mono" style="flex:none;font-size:11px;padding:3px 8px;border-radius:999px;color:var(--accent);border:1px solid var(--accent)">' + (r.src === 'OpenGWAS' ? 'OPENGWAS' : 'IMPORTED') + '</span>' : '') + '<span class="mono" style="flex:none;font-size:11px;padding:3px 8px;border-radius:999px;color:' + (r.anc === 'Mixed' ? 'var(--warn)' : 'var(--mute)') + ';border:1px solid var(--line)">' + esc(r.anc) + '</span></span></button>';
}
// Round 118 (I-95): a selection that is no longer in the Data library, or no longer a valid choice for its column, is dropped and said once
// Round 119 (I-323): a screen key can hold '|' (before the analysis it is 'check:' + exposure + '|' + outcome), so data-v is split
// on its LAST '|': group numbers, variant ids (rsID, chr:pos) and column names never contain one
function vgSplit(v) { const t = String(v), i = t.lastIndexOf('|'); return [t.slice(0, i), t.slice(i + 1)]; }
function pruneSel() { const st = selStale(); pruneSel0(); if (!st && (S.pairs || []).some((p) => p.folder)) S.selSig = selSig(); }   // Round 134 (A-326): a dataset deleted from the library is no new selection of a study that has run
function pruneSel0() {
  const C = S.cat || {}; if (!(C.exposures || []).length && !(C.outcomes || []).length) return;
  const ids = (l) => (l || []).map((r) => r.id), ex = ids(C.exposures), out = ids(C.outcomes), gone = [];
  const keep = (key, ok) => { const a = S[key] || [], k = a.filter(ok); a.filter((x) => !ok(x)).forEach((x) => gone.push(String(x).replace(/^lib:/, ''))); if (k.length !== a.length) S[key] = k; };
  keep('ex', (x) => ex.indexOf(x) >= 0); keep('out', (x) => out.indexOf(x) >= 0);
  if (S.kind === 'mediation') { const mc = ids(medCandidates(C.exposures || [], C.outcomes || [])); keep('med', (x) => mc.indexOf(x) >= 0); }
  if (gone.length) S.selGone = (S.selGone || []).concat(gone.filter((g) => (S.selGone || []).indexOf(g) < 0));
}
function selGoneNote() {
  const g = S.selGone || []; if (!g.length) return '';
  return '<div role="status" style="padding:12px 14px;border-radius:12px;background:var(--panel2);border:1px solid var(--warn);font-size:13px">' + esc(g.length === 1 ? g[0] + ' was removed from your selection because it is no longer in the Data library or can no longer be used in this column.' : g.slice(0, -1).join(', ') + ' and ' + g[g.length - 1] + ' were removed from your selection because they are no longer in the Data library or can no longer be used in their column.') + '</div>';
}
function vData() {
  pruneSel();
  // I-402: with nothing chosen, the Population note and Data readiness no longer describe simulated traits (they did in a study of real OpenGWAS traits)
  // Round 116 (I-25): the chosen datasets first, then the newest saved, the built-in simulated traits last; Round 118 (I-94): each column puts its own selection first, in the order chosen
  const q = S.q.trim().toLowerCase(), flt = (l, sel) => l.filter((r) => !q || r.name.toLowerCase().indexOf(q) >= 0).map((r, i) => [r, i]).sort((a, b) => {
    const ia = sel.indexOf(a[0].id), ib = sel.indexOf(b[0].id); if ((ia >= 0) !== (ib >= 0)) return ia >= 0 ? -1 : 1; if (ia >= 0) return ia - ib;
    const da = /^Demo/.test(a[0].src || '') ? 1 : 0, db = /^Demo/.test(b[0].src || '') ? 1 : 0; if (da !== db) return da - db;
    return String(b[0].saved || '').localeCompare(String(a[0].saved || '')) || a[1] - b[1]; }).map((x) => x[0]);
  const ex = flt(S.cat.exposures, S.ex || []), out = flt(S.cat.outcomes, S.out || []), kinds = selKinds(), mixed = !!(kinds.imp && kinds.sim), anyImp = !!kinds.imp, mediation = S.kind === 'mediation', nmed = (S.med || []).length, pairs = mixed ? 0 : mediation ? (S.ex.length === 1 && S.out.length === 1 && nmed ? 1 + 2 * nmed + (nmed > 1 ? 1 : 0) : 0) : S.kind === 'multi' ? (S.ex.length >= 2 && S.ex.length <= 6 ? S.out.length : 0) : S.ex.length * S.out.length, allRows = S.cat.exposures.concat(S.cat.outcomes), selOg = (id) => (allRows.find((r) => r.id === id) || {}).src === 'OpenGWAS', impIds = S.ex.concat(S.out).filter(isLib), ogAny = impIds.some(selOg), fileAny = impIds.some((id) => !selOg(id));
  // Round 119 (I-395): Exposures and Outcomes sit in a two-column grid, side by side at any window width (on Windows at 125% or 150% scaling they wrapped one under the other)
  const sect = (t, list, key, cnt) => '<section style="flex:1 1 330px;min-width:0;display:flex;flex-direction:column;gap:10px"><div style="display:flex;justify-content:space-between;align-items:baseline;padding:0 4px">' + H2(t) + '<span class="mono" style="font-size:12px;color:var(--accent)">' + cnt + ' selected</span></div>' + (cnt ? '<div style="padding:0 4px;margin-top:-6px;font-size:12px;color:var(--mute)">Selected: ' + esc((S[key] || []).map((id) => ((S.cat.exposures.concat(S.cat.outcomes)).find((r) => r.id === id) || {}).name || String(id).replace(/^lib:/, '')).join(', ')) + '</div>' : '') + ('<div class="mrs-srcl" style="display:flex;flex-wrap:wrap;gap:4px 10px;padding:0 4px;margin-top:-4px">' + lnk('Import a file', 'imp_from_data', key) + lnk('Find on OpenGWAS', 'find_online', key) + (key === 'ex' ? lnk('Ready exposure lists', 'exl_open', key) : '') + '</div>') + (list.length ? list.map((r) => rowItem(r, key)).join('') : '<div style="color:var(--mute);padding:8px 4px">No trait matches "' + esc(S.q) + '".</div>') + '</section>';
  const dot = (c) => '<span style="width:8px;height:8px;border-radius:50%;background:' + c + '"></span>';
  const rd = (a, b) => '<div style="display:flex;gap:10px;align-items:center">' + dot('var(--accent)') + '<span style="flex-grow:1">' + a + '</span><span class="mono" style="font-size:12px;color:var(--mute)">' + b + '</span></div>';
  // I-406 (Windows tester): with real datasets chosen, the EUR, EAS and AFR buttons (which only describe the simulated traits) are replaced by
  // the ancestry of each chosen dataset, and datasets of different ancestries (EUR with SAS) are said before Check
  const selIds = S.ex.concat(S.out, S.kind === 'mediation' ? (S.med || []) : []).filter(isLib), selRows = selIds.map((id) => allRows.find((r) => r.id === id)).filter(Boolean);
  const ancs = Array.from(new Set(selRows.map((r) => String(r.anc || '').trim().toUpperCase()).filter((x) => x && x !== '?' && x !== 'NA')));
  const ancChips = ancs.map((x) => '<span class="mono" style="padding:6px 14px;border-radius:999px;font-size:13px;border:1px solid var(--line)">' + esc(x) + '</span>').join('');
  const ancWarn = ancs.length > 1 ? '<div role="alert" style="font-size:12px;color:var(--warn);margin-top:10px">The chosen datasets are of different ancestries (' + esc(selRows.map((r) => r.name + ': ' + String(r.anc || '?').toUpperCase()).join('; ')) + '). Two-sample MR assumes both samples come from the same population; Check flags each pair whose ancestries differ.</div>' : '';
  const pops = ['EUR', 'EAS', 'AFR'].map((p) => { const on = S.pop === p, avail = p === 'EUR'; return '<button type="button" ' + (avail ? 'data-a="pop" data-v="' + p + '"' : 'disabled title="The simulated traits are European only"') + ' style="padding:6px 14px;border-radius:999px;font-size:13px;font-weight:500;opacity:' + (avail ? 1 : .5) + ';color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + p + '</button>'; }).join('');
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:620px">' + eyebrow('STEP 2 OF 7 · DATA') + (mediation ? h1('Choose the exposure, mediators and outcome') + sub('One exposure, one outcome and one to five mediators. With OpenGWAS downloads, the app prepares what each mediator needs when you continue: the mediator looked up at the exposure\'s instruments, and its own instruments for the multivariable steps.') : h1('Choose exposures and outcomes') + sub(S.kind === 'multi' ? 'Pick two to six exposures and one or more outcomes. With OpenGWAS downloads, every exposure and the outcome are looked up on OpenGWAS at the joint instruments when you continue, so any download of the outcome trait works, whichever exposure it was made for.' : 'Pick one or more of each. Every exposure is paired with every outcome, and the app checks each pair before you spend time on it.')) + '</div>' +
    '<label style="display:flex;align-items:center;gap:10px;padding:0 14px;height:44px;min-width:260px;border-radius:12px;background:var(--panel);border:1px solid var(--line);color:var(--mute)"><svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true"><circle cx="11" cy="11" r="7"></circle><path d="' + IC.search + '"></path></svg><input id="q" aria-label="Search traits" placeholder="Search ' + (S.cat.exposures.length + S.cat.outcomes.length) + ' traits" value="' + esc(S.q) + '" style="flex-grow:1;border:0;outline:0;background:transparent;color:var(--text);font:inherit"></label></header>' + (tokenMissing() && Object.values(pendLoad() || {}).some((L) => L && L.length) ? tokenAsk() : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 560px;min-width:0;display:flex;flex-wrap:wrap;gap:20px">' + selGoneNote() + (mediation ? sect('Exposure', ex, 'ex', S.ex.length) + sect('Mediators', medCandidates(ex, out).map((r, i) => [r, i]).sort((a, b) => { const ia = S.med.indexOf(a[0].id), ib = S.med.indexOf(b[0].id); if ((ia >= 0) !== (ib >= 0)) return ia >= 0 ? -1 : 1; return ia >= 0 ? ia - ib : a[1] - b[1]; }).map((x) => x[0]), 'med', nmed) + sect('Outcome', out, 'out', S.out.length) : '<div class="exout-pair" style="flex:1 1 100%;min-width:0;display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:20px;align-items:start">' + sect('Exposures', ex, 'ex', S.ex.length) + sect('Outcomes', out, 'out', S.out.length) + '</div>') + '<div style="flex:1 1 100%;display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;border:1px dashed var(--line);font-size:13px;color:var(--mute)"><span style="flex:1 1 260px">' + (S.q.trim() ? 'Not finding <b style="color:var(--text)">' + esc(S.q.trim()) + '</b>? ' : 'Need a trait that is not listed? ') + 'Search OpenGWAS, download it, and come back here with your selection kept.</span><button type="button" data-a="find_online" style="padding:8px 14px;border-radius:10px;font-size:13px;font-weight:550;border:1px solid var(--accent);background:transparent;color:var(--accent)">Find more on OpenGWAS</button></div>' + '</div>' +
    '<aside style="flex:1 1 260px;min-width:240px;max-width:320px;box-sizing:border-box;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Your study</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + pairs + '</span><span style="color:var(--mute)">' + (S.kind === 'multi' ? 'multivariable model' + (pairs === 1 ? '' : 's') + (pairs ? ' (' + S.ex.length + ' exposures together on ' + (pairs === 1 ? 'the outcome' : 'each outcome') + ')' : '') : 'exposure–outcome pair' + (pairs === 1 ? '' : 's')) + (S.kind === 'bidir' && pairs ? ', analysed in both directions (' + 2 * pairs + ' analyses; the reverse is prepared at Check)' : '') + '</span></div></div>' +
    '<div><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Population</div><div style="display:flex;flex-wrap:wrap;gap:8px">' + (anyImp ? ancChips : kinds.sim ? pops : '') + '</div>' + ancWarn + '<div style="font-size:12px;color:var(--mute);margin-top:10px">' + (anyImp ? (ogAny && !fileAny ? 'Ancestry is the one OpenGWAS lists for each dataset. This app does not verify it.' : ogAny ? 'Ancestry is what OpenGWAS lists for downloaded datasets, or what you declared when you imported a file. This app does not verify it.' : 'Ancestry is what you declared when you imported the file. It is not verified.') : kinds.sim ? 'Ancestry is declared, not verified, for simulated traits: <span class="mono" style="color:var(--text)">EUR</span>' : 'The ancestry of the datasets you choose shows here.') + '</div></div>' +
    revpBox(S.kind === 'bidir' && ogAny && S.ex.length && S.out.length) +
    (mixed ? '<div role="alert" style="padding:12px;border-radius:12px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn);font-size:13px">A simulated trait cannot be paired with an imported one. Choose only simulated traits, or only imported ones.</div>' : '') +
    '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">Data readiness</div>' + (anyImp ? rd('Alleles aligned to the exposure', 'on the next step') + rd('Units', esc(unitsNow())) + rd('Sample overlap', 'not tested') + '<div style="font-size:12px;color:var(--mute)">' + (ogAny && !fileAny ? 'Sample overlap is not tested yet. The next steps show what happened to every instrument.' : 'Genome build and sample overlap are not tested yet. The next steps show what happened to every instrument.') + '</div>' : kinds.sim ? rd('Genome build harmonised', 'simulated') + rd('Units', 'simulated') + rd('Sample overlap', 'none by design') + '<div style="font-size:12px;color:var(--mute)">Simulated data pass these checks by construction. Real data will be tested.</div>' : '<div style="font-size:12px;color:var(--mute)">Nothing is chosen yet. Once you pick exposures and outcomes, this shows what will be checked for them.</div>') + '</div>' +
    '<button type="button" class="cta" data-a="d_next" ' + (pairs || (S.kind === 'multi' && S.ex.length && S.out.length) ? '' : 'disabled') + ' style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (pairs ? 1 : .5) + '">Continue to check' + svg(IC.arrow, 16, 2.2) + '</button></aside></div>' + demoNote() + exlPanel();
  // Round 119 (I-223): the earlier-studies card where both sides are chosen, below the lists; it was only on Question and Publish, before
  // the datasets exist on a new study's first visit. It follows the selection (its cache key is the chosen names).
  return frame('study', 'data', main + priorBlock());
}
const isLib = (id) => String(id).indexOf('lib:') === 0;
// Round 124 (I-511): the outcome download window opened from a study looks up the exposure that study has chosen, not the newest one in the library.
function studyExposure(exps) { if (S.back !== 'data') return ''; const want = (S.ex || []).filter(isLib).map((id) => String(id).slice(4));
  const hit = want.find((t) => (exps || []).some((x) => x.trait === t)); return hit || ''; }
// Round 123 (I-489): a bidirectional study may select the instruments of its two directions at different P thresholds
function revpBad() { const v = String(S.revp || '').trim(); if (!v) return false; const x = Number(v); return !(isFinite(x) && x >= 1e-30 && x <= 1e-3); }
function revpBox(on) { return !on ? '' : '<div><label for="rev_p" style="display:block;font-size:12px;color:var(--mute);margin-bottom:6px">P threshold of the reverse direction (optional)</label><input id="rev_p" type="text" inputmode="decimal" placeholder="same as the forward direction" value="' + esc(S.revp || '') + '" style="width:100%;box-sizing:border-box;height:40px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font:inherit"><div style="font-size:12px;color:var(--mute);margin-top:6px">The instruments of the outcome trait are downloaded for the reverse direction at this threshold, with the clumping and proxy settings of the forward direction. Example: 5e-8.</div></div>'; }
function selKinds() { const k = {}; S.ex.concat(S.out, S.kind === 'mediation' ? (S.med || []) : []).forEach((id) => { k[isLib(id) ? 'imp' : 'sim'] = true; }); return k; }
// Round 129 (A-004): a method is judged on the variants it would use: the instruments left after the minimum F of its settings, as the engine's own check counts them
function usedCount(f) { const q = Number((S.params || {}).min_f); return q > 0 && Array.isArray(f.f_stats) ? f.f_stats.filter((v) => Number(v) >= q).length : f.instruments; }
function minInst(m) { const f = instFacts(m); return f ? Math.min.apply(null, f.map((x) => m ? usedCount(x) : x.instruments)) : null; }
function maxInst(m) { const f = instFacts(m); return f ? Math.max.apply(null, f.map((x) => m ? usedCount(x) : x.instruments)) : null; }
// The smallest number of variants a method takes (GSMR: its own setting) and the sentence with its limits
function minNeed(m) { const g = Number((S.params || {}).gsmr_nsnps); return m.id === 'gsmr' && g > 0 ? g : m.min; }
function needTxt(m) { const n = minNeed(m), a = n >= 3 ? 'Needs ' + n + ' or more instruments' : '', b = m.max ? 'at most ' + m.max + ' variants' : ''; return a && b ? a + ' and takes ' + b + '. ' : a ? a + '. ' : b ? 'Takes ' + b + '. ' : ''; }
// Round 136 (A-550): what the run itself would find out: the data of the Steiger test (IVW after Steiger filtering) and an LD panel (GSMR)
function lackLate(m) {
  if (m.id === 'ivw_steiger') { const f = instFacts(m) || [], bad = f.filter((x) => x.steiger && x.steiger.why); if (!bad.length) return null; const why = Array.from(new Set(bad.map((x) => x.steiger.why))).join(' ');
    return bad.length === f.length ? { st: 'locked', why: why } : { st: 'check', why: why + ' It is left out for ' + bad.map((x) => x.exposure + ' \u2192 ' + x.outcome).join('; ') + ', and runs on the other pairs.' }; }
  if (m.id === 'gsmr' && S.ld && S.ld.installed && !Object.values(S.ld.installed).some(Boolean)) return { st: 'check', why: needTxt(m) + 'Needs an LD reference panel, and none is installed: without one it is left out of the run. Download it in Settings > Data and access.' };
  return null; }
// Sample sizes and allele frequencies: locked when no pair has them; when only some have them the method runs on those pairs
function lackData(m) { const f = instFacts(m) || [], bad = f.filter((x) => (m.needsN && x.has_n === false) || (m.needsEaf && x.n_eaf != null && x.n_eaf < 3)); if (!bad.length) return null;
  const what = m.needsN && bad.some((x) => x.has_n === false) ? 'the sample sizes of the exposure and outcome GWAS for every variant' : 'the effect allele frequencies of at least 3 variants';
  return bad.length === f.length ? { st: 'locked', why: 'Needs ' + what + ', which the data do not give.' } : { st: 'check', why: 'Needs ' + what + '. It is left out for ' + bad.map((x) => x.exposure + ' → ' + x.outcome).join('; ') + ', which does not have them, and runs on the other pairs.' }; }
// Round 116 (I-20): a card counts the instruments of the pairs it runs on: univariable methods the single-exposure pairs, multivariable
// methods the multivariable sets (in a mediation study both exist, with different counts).
function instFacts(m) { if (!S.facts) return null; const mv = (f) => !!(f.ledger && f.ledger.mv) || Array.isArray(f.ex_id); const own = S.facts.filter((f) => !m || mv(f) === !!m.mv); return own.length ? own : S.facts; }
function instTxt(m) { const f = instFacts(m); if (!f) return '…'; const v = f.map((x) => m ? usedCount(x) : x.instruments), lo = Math.min.apply(null, v), hi = Math.max.apply(null, v), mixed = S.facts.some((x) => !!(x.ledger && x.ledger.mv) || Array.isArray(x.ex_id)) && S.facts.some((x) => !(x.ledger && x.ledger.mv) && !Array.isArray(x.ex_id));
  return (lo === hi ? String(lo) : lo + ' to ' + hi) + (mixed ? (m && m.mv ? ' in the multivariable set' : ' in the single-exposure pairs') : ''); }
// Round 118 (I-99): the count as a phrase that reads in a sentence: "the 157 to 166 instruments of the single-exposure pairs"
function instPhrase(m) { const t = instTxt(m), x = t.match(/^(.*?) in the (multivariable set|single-exposure pairs)$/); const q = Number((S.params || {}).min_f), fx = m && !m.mv && q > 0 && (instFacts(m) || []).some((y) => Array.isArray(y.f_stats)) ? ' (after the minimum F of ' + q + ')' : ''; return (x ? 'the ' + x[1] + ' instruments of the ' + x[2] : t + ' instruments') + fx; }
function notChecked() { return !(S.facts && S.facts.length); }
// Round 118 (I-72): a detector card says it runs by default and can be turned off
function methodState(m) { const r = methodState0(m); if (DET_IDS.indexOf(m.id) >= 0 && r.st !== 'locked') return Object.assign({}, r, { why: 'Runs by default as an outlier check; you can turn it off. ' + r.why }); return r; }
function methodState0(m) {
  // Round 72c: IVW after Steiger filtering needs the population prevalence of every binary trait (as the Steiger test does); without it
  // the script stops, so the card is locked with where to enter it, and the Run step never sends it (real-data test, LDL on CHD).
  if (m.id === 'ivw_steiger') { const miss = steigerBinTraits().filter((b) => !prevOk(S.prev[b.id])); if (miss.length) return { st: 'locked', why: 'Needs the population prevalence of ' + miss.map((b) => b.name).join(' and ') + ': open Customise on the Inverse-variance weighted card and enter it in percent under the direction test.' }; }
  // Round 116 (I-39): before any pair is checked there are no counts to judge by, so no method is offered yet
  if (m.built && notChecked()) return { st: 'locked', why: S.factsBusy ? 'The data are being checked; this opens when the check is done.' : 'The data are not checked yet. Go back to Check first.' };   // Round 119 (I-279)
  if (m.built) {
    const fe = S.feas && S.feas.methods && S.feas.methods[m.id], mi = minInst(m), mt = instTxt(m);
    if (fe) {   // feasibility engine (feasibility_rules.csv): first blocking rule, else first warning, else the instrument count
      const rs = fe.reasons || [], own = rs.filter((r) => STUDY_RULES.indexOf(r.rule) < 0), top = own.find((r) => r.level === 'BLOCK') || own.find((r) => r.level === 'WARN');
      const base = needTxt(m) + (needTxt(m) ? 'You have ' : 'Runs with ') + instPhrase(m) + '.';
      // Round 129: a card locked only by a setting (the minimum F, the simulations of MR-PRESSO) keeps Customise, or the setting could not be changed back
      const raw = instFacts(m) || [], blk = own.filter((r) => r.level === 'BLOCK'), fix = blk.length > 0 && blk.every((r) => r.rule === 'R31' || (r.rule === 'R20' && raw.length > 0 && raw.every((x) => x.instruments >= m.min)));
      return { st: fe.state, fix: fix, why: top ? top.msg : base + (rs.some((r) => r.level === 'WARN') ? ' Study-wide notes apply (panel on the right).' : ''), reasons: rs };
    }
    const raw = instFacts(m) || [], need = minNeed(m), hi = maxInst(m), lim = m.max || Infinity;
    const fixMin = raw.length > 0 && raw.every((x) => x.instruments >= (m.id === 'gsmr' ? 3 : m.min) && x.instruments <= lim);
    if (mi != null && mi < need) return { st: 'locked', fix: fixMin, why: 'Needs ' + need + ' or more instruments' + (m.id === 'gsmr' ? ' (its minimum number of variants, a setting)' : '') + '. ' + (raw.length > 1 ? 'The smallest pair has ' + mi : 'You have ' + mi) + (mi < Math.min.apply(null, raw.map((x) => x.instruments)) ? ' after the minimum F of ' + Number(S.params.min_f) : '') + '.' };
    // Round 136 (A-482): one large pair locked the method for the whole study, although it is left out pair by pair with the reason
    if (m.max && hi > m.max && raw.some((x) => usedCount(x) <= m.max)) return { st: 'check', why: 'Takes at most ' + m.max + ' variants, because ' + m.maxWhy + '. It is left out for ' + raw.filter((x) => usedCount(x) > m.max).map((x) => x.exposure + ' → ' + x.outcome + ' (' + usedCount(x) + ')').join('; ') + ', and runs on the other pairs.' };
    if (m.max && hi > m.max) return { st: 'locked', why: 'Takes at most ' + m.max + ' variants, because ' + m.maxWhy + '. ' + (raw.length > 1 ? 'The largest pair has ' + hi : 'You have ' + hi) + '.' };
    const lack = lackData(m); if (lack) return lack;
    const late = lackLate(m); if (late) return late;
    return { st: 'ok', why: needTxt(m) + (needTxt(m) ? 'You have ' : 'Runs with ') + instPhrase(m) + '.' }; }
  if (m.where) return { st: 'locked', why: m.where };
  return { st: 'locked', why: m.plan || 'Not available in this version.' };
}
// ---- Steiger direction test, as part of IVW -------------------------------------------------------------------------------------
// Binary traits of the selected pairs (they need a prevalence), as [{ id, name }], from the engine facts.
// Round 80: datasets made from the same OpenGWAS GWAS (for example its instruments and its look-up for another exposure) share one prevalence
function gwasOf(id) { const c = (S.cat && S.cat.exposures || []).concat(S.cat && S.cat.outcomes || []).find((x) => x.id === id); return c && c.gwas ? c.gwas : ''; }
function sameGwas(id) { const g = gwasOf(id); if (!g) return [id]; return Array.from(new Set([id].concat((S.cat.exposures || []).concat(S.cat.outcomes || []).filter((x) => x.gwas === g).map((x) => x.id)))); }
// Round 80: an OpenGWAS download states its population (OpenGWAS's words) and, when another panel was used for its instruments, that panel
// Round 119 (I-238): "?", "", "NA", "not reported", "Mixed" are no ancestry to compare or to show as one
function ancKnown(v) { return !!v && !/^(\?|na|n\/a|nan|null|none|not reported|not stated|unknown|mixed|-)$/i.test(String(v).trim()); }
function ancTxt(anc, gpop, og) { if (!ancKnown(gpop) && !ancKnown(anc)) return 'not reported' + (og ? ' (OpenGWAS)' : ' (not declared at import)'); if (gpop && gpop !== anc) return gpop + ' (OpenGWAS); its instruments were clumped with the 1000 Genomes ' + anc + ' panel'; return (gpop || anc) + (og ? ' (from OpenGWAS)' : ' (declared at import)'); }
function steigerBinTraits() {
  const out = [], seen = {};
  (S.facts || []).forEach((f) => { if (!f.steiger) return; [[f.steiger.bin_x, f.ex_id, f.exposure], [f.steiger.bin_y, f.out_id, f.outcome]].forEach((x) => { const k = gwasOf(x[1]) || x[1]; if (x[0] && !seen[k]) { seen[k] = 1; out.push({ id: x[1], name: x[2] + (gwasOf(x[1]) ? ' (' + gwasOf(x[1]) + ')' : '') }); } }); });
  return out;
}
const prevOk = (v) => typeof v === 'number' && isFinite(v) && v > 0 && v < 1;
// Can the test run for this pair (facts f)? Returns { ok, why }.
function steigerPair(f) {
  if (!f) return { ok: false, why: 'Checking the data…' };
  if (usedCount(f) < STEIGER.min) return { ok: false, why: 'Needs ' + STEIGER.min + ' or more instruments; this pair has ' + usedCount(f) + '.' };
  if (f.steiger && f.steiger.why) return { ok: false, why: f.steiger.why };
  const miss = [];
  if (f.steiger && f.steiger.bin_x && !prevOk(S.prev[f.ex_id])) miss.push(f.exposure);
  if (f.steiger && f.steiger.bin_y && !prevOk(S.prev[f.out_id])) miss.push(f.outcome);
  if (miss.length) return { ok: false, need: true, why: 'Needs the population prevalence of ' + miss.join(' and ') + ' (IVW card, Customise). Without it the Steiger test is skipped for this pair and the draft text reports directionality as not tested.' };   // Round 116 (I-20)
  return { ok: true, why: '' };
}
// Study-wide state: st = off | ok | partial | needs | locked.
function steigerState() {
  if (S.methods.indexOf('ivw_mre') < 0) return { st: 'off', why: 'Runs together with IVW. Select IVW to use it.' };
  if (!S.steiger) return { st: 'off', why: 'Turned off. The draft text will report directionality as not tested.' };
  const fc = S.facts || []; if (!fc.length) return { st: 'ok', why: 'Checks whether the exposure, rather than the outcome, explains more variance in the instruments.' };
  const rs = fc.map((f) => ({ f: f, r: steigerPair(f) })), ok = rs.filter((x) => x.r.ok), bad = rs.filter((x) => !x.r.ok), pre = (x) => (fc.length > 1 ? x.f.exposure + ' → ' + x.f.outcome + ': ' : '');
  if (!bad.length) return { st: 'ok', why: 'Checks whether the exposure, rather than the outcome, explains more variance in the instruments.' };
  if (bad.every((x) => x.r.need)) return { st: 'needs', why: Array.from(new Set(bad.map((x) => x.r.why))).join(' ') };
  if (!ok.length && !bad.some((x) => x.r.need)) return { st: 'locked', why: bad.map((x) => pre(x) + x.r.why).join(' ') };
  return { st: 'partial', why: bad.map((x) => pre(x) + x.r.why).join(' ') + ' ' + (ok.length ? 'It runs for the other pairs.' : '') };
}
// Round 119 (I-243): the one place where the direction test is switched on and its prevalence entered; every hint names it (three
// places named three different ones: the IVW card on Methods, the Check step, "the next step")
const STEIGER_WHERE = 'on the Methods step (Customise on the Inverse-variance weighted card, then Direction test (Steiger))';
const STEIGER_TAG = { ok: ['ON', 'var(--accent)'], partial: ['PARTLY', 'var(--warn)'], needs: ['NEEDS INPUT', 'var(--warn)'], locked: ['NOT POSSIBLE', 'var(--mute)'], off: ['OFF', 'var(--mute)'] };
// Round 119 (I-350, Windows tester 21 Dec): the label is left-aligned and the badge (NEEDS INPUT) stays on one line; both were centred and wrapped
function steigerSwitch() {
  const ss = steigerState(), on = !!S.steiger && ss.st !== 'locked', tg = STEIGER_TAG[ss.st];   // Round 119 (I-386): a test that cannot run is never drawn switched on
  return '<button type="button" role="switch" aria-checked="' + on + '" data-a="steiger_toggle" title="' + esc(ss.why) + '" aria-label="Steiger direction test, part of IVW: ' + tg[0] + '. ' + esc(ss.why) + '" style="display:inline-flex;max-width:100%;box-sizing:border-box;align-items:center;gap:8px;padding:6px 10px 6px 6px;border-radius:999px;border:1px solid var(--line);background:var(--panel);color:var(--text);font-size:12px;font-weight:550;text-align:left"><span style="position:relative;flex:none;width:28px;height:16px;border-radius:999px;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:2px;left:' + (on ? '14px' : '2px') + ';width:12px;height:12px;border-radius:50%;background:' + (on ? 'var(--accentInk)' : 'var(--panel)') + '"></span></span><span style="flex:0 1 auto;min-width:0;text-align:left">Direction test (Steiger)</span><span class="mono" style="flex:none;white-space:nowrap;font-size:10px;color:' + tg[1] + '">' + tg[0] + '</span></button>';
}
// Round 39: leave-one-out and single-variant analyses, part of IVW like the Steiger test (needs 3 or more instruments).
function looState() {
  if (!S.loo) return { st: 'off', why: 'Turned off. The draft text will not report a leave-one-out analysis.' };
  const k = minInst(); if (k && k < 3) return { st: 'locked', why: 'Needs 3 or more instruments in every pair.' };
  return { st: 'ok', why: 'IVW is re-estimated with each variant left out in turn, and each variant gets its own Wald ratio (leave-one-out and funnel plots).' };
}
function looSwitch() {
  const ls = looState(), on = !!S.loo && ls.st !== 'locked', tg = STEIGER_TAG[ls.st];   // Round 119 (I-386)
  return '<button type="button" role="switch" aria-checked="' + on + '" data-a="loo_toggle" title="' + esc(ls.why) + '" aria-label="Leave-one-out and single-variant analyses, part of IVW: ' + tg[0] + '. ' + esc(ls.why) + '" style="display:inline-flex;max-width:100%;box-sizing:border-box;align-items:center;gap:8px;padding:6px 10px 6px 6px;border-radius:999px;border:1px solid var(--line);background:var(--panel);color:var(--text);font-size:12px;font-weight:550;text-align:left"><span style="position:relative;flex:none;width:28px;height:16px;border-radius:999px;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:2px;left:' + (on ? '14px' : '2px') + ';width:12px;height:12px;border-radius:50%;background:' + (on ? 'var(--accentInk)' : 'var(--panel)') + '"></span></span><span style="flex:0 1 auto;min-width:0;text-align:left">Leave-one-out</span><span class="mono" style="flex:none;white-space:nowrap;font-size:10px;color:' + tg[1] + '">' + tg[0] + '</span></button>';
}
// What the Check step left open, repeated on Methods (now the last screen before Run), with a way back.
function checkSummary() {
  const C = checks(); if (!C.length) return '';
  const rev = C.filter((c) => c[2] === 'REVIEW'), ok = C.filter((c) => c[2] === 'PASS').length, lo = C.filter((c) => c[2] === 'PAIR LEFT OUT');   // Round 117 (I-60)
  return '<div style="display:flex;flex-direction:column;gap:8px;padding:12px;border-radius:12px;background:var(--panel2);border:1px solid ' + (rev.length ? 'var(--warn)' : 'var(--line)') + '"><div style="display:flex;justify-content:space-between;align-items:baseline;gap:8px"><span style="font-size:12px;color:var(--mute)">Check (step 3)</span><span class="mono" style="font-size:12px;color:' + (rev.length ? 'var(--warn)' : 'var(--accent)') + '">' + ok + ' of ' + C.length + ' passed</span></div>' +
    (lo.length ? '<div style="font-size:12px;color:var(--warn)">' + esc(lo.map((c) => c[0]).join(', ')) + '.</div>' : '') +
    (rev.length ? '<div style="font-size:12px;color:var(--text)">To review: ' + esc(rev.map((c) => c[0]).join(', ')) + '. Open items are reported as limitations in your draft text.</div>' : '<div style="font-size:12px;color:var(--mute)">Nothing to review.</div>') +
    '<button type="button" data-a="to_check" style="align-self:flex-start;border:0;padding:0;background:transparent;color:var(--accent);font-weight:550;font-size:12px;text-decoration:underline">Back to the check</button></div>';
}
// The rules behind a method's state (feasibility engine), with their sources.
const STUDY_RULES = ['R05b', 'R13', 'R28', 'R29', 'R30'];   // rules about the data or the study, shown once in the side panel
// ---- Round 55: covariance of the exposure associations for MVMR (phenotypic correlations or individual-level data) ----
function mvCovPanel() {
  if (S.kind !== 'multi' || (S.ex || []).length < 2) return '';
  const key = S.ex.join('|'), cur = (S.mvcov || []).find((x) => x.key === key), nm = (e) => ((((S.cat && S.cat.exposures) || []).find((x) => x.id === e) || {}).name || e), M = S.mvc;
  const btn = (a, t, primary) => '<button type="button" data-a="' + a + '" style="padding:8px 14px;border-radius:10px;font-size:13px;font-weight:550;border:1px solid ' + (primary ? 'var(--accent)' : 'var(--line)') + ';background:' + (primary ? 'var(--accent)' : 'transparent') + ';color:' + (primary ? 'var(--accentInk)' : 'var(--text)') + '">' + t + '</button>';
  let body;
  if (M) {
    const opts = (k) => '<select data-mvc="' + k + '" aria-label="Column for ' + esc(nm(S.ex[k])) + '" style="padding:6px 8px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">' + '<option value="">Choose a column</option>' + M.columns.map((c) => '<option' + (M.cols[k] === c ? ' selected' : '') + '>' + esc(c) + '</option>').join('') + '</select>';
    const ready = S.ex.every((e, k) => M.cols[k]) && new Set(M.cols).size === S.ex.length;
    body = '<div style="font-size:13px">File: <span class="mono">' + esc(M.name) + '</span>. Choose the column of each exposure; every other column with values from 0 to 2 is read as the genotype dosage of the variant it is named after (a PLINK --recode A .raw file with the exposures added works as it is).</div>' +
      S.ex.map((e, k) => '<div style="display:flex;justify-content:space-between;align-items:center;gap:10px;font-size:13px"><span>' + esc(nm(e)) + '</span>' + opts(k) + '</div>').join('') +
      '<div style="display:flex;gap:8px;flex-wrap:wrap">' + (M.busy ? '<span style="font-size:13px;color:var(--mute)">Computing the covariances…</span>' : btn(ready ? 'mvc_compute' : 'mvc_none', 'Compute covariances', ready) + btn('mvc_cancel', 'Cancel')) + '</div>';
  } else if (cur) {
    body = '<div style="font-size:13px">From individual-level data: <span class="mono">' + esc(cur.source) + '</span>, ' + cur.people + ' people, ' + cur.variants + ' variants (exposure columns ' + esc((cur.exposure_cols || []).join(', ')) + '). The phenotypic correlation settings are not used.</div>' +
      '<div style="display:flex;gap:8px;flex-wrap:wrap">' + btn('mvc_choose', 'Replace file') + btn('mvc_clear', 'Use phenotypic correlations instead') + '</div>';
  } else {
    const P = mvoPairs();   // Round 116 (I-33): the correlations come from the sample overlap answers on the Check screen
    body = '<div style="font-size:13px">Correlations between the exposures come from your answers to the sample overlap question on the Check screen (0 for different cohorts, calculated from the complete GWAS when the studies share people).</div>' +
      (P.length ? '<ul style="margin:0;padding-left:18px;font-size:13px;display:flex;flex-direction:column;gap:4px">' + P.map((pr) => '<li>' + esc(mvoLine(pr)) + '</li>').join('') + '</ul>' : '') +
      '<div style="font-size:13px">If the exposures were measured in the same people and you have their genotypes, the covariances can be computed from that individual-level data instead.</div>' +
      '<div style="display:flex;gap:8px;flex-wrap:wrap">' + (P.length ? btn('mvo_goto', 'Change the overlap answers') : '') + btn('mvc_choose', 'Use individual-level data…') + '</div>';
  }
  return '<div style="display:flex;flex-direction:column;gap:10px;border-top:1px solid var(--line);padding-top:16px"><div style="font-size:12px;color:var(--mute)">Covariance of the exposure associations (conditional F, Q_A, Q-minimisation)</div>' + body +
    '<div style="font-size:12px;color:var(--mute)">Only the covariance table, which is summary-level, is saved in the study. The individual-level file is read once and not copied.</div></div>';
}
function studyNotes() {
  const seen = {}, out = []; Object.values((S.feas && S.feas.methods) || {}).forEach((fe) => (fe.reasons || []).forEach((r) => { if (STUDY_RULES.indexOf(r.rule) >= 0 && !seen[r.rule + r.msg]) { seen[r.rule + r.msg] = 1; out.push(r); } }));
  if (!out.length) return '';
  return '<div style="display:flex;flex-direction:column;gap:10px;border-top:1px solid var(--line);padding-top:16px"><div style="font-size:12px;color:var(--mute)">Notes for every method</div>' + out.map((r) => '<div style="display:flex;flex-direction:column;gap:2px;font-size:13px"><span><span class="mono" style="font-size:11px;color:' + (r.level === 'WARN' ? 'var(--warn)' : 'var(--mute)') + ';margin-right:6px">' + r.rule + '</span>' + esc(r.msg) + '</span><span class="mono" style="font-size:10px;color:var(--mute)">' + esc(r.source) + '</span></div>').join('') + '</div>';
}
const LVL = { BLOCK: ['LOCKS', 'var(--warn)'], WARN: ['WARNS', 'var(--warn)'], INFO: ['NOTE', 'var(--mute)'] };
function vWhy() {
  const m = METHODS.find((x) => x.id === S.why), fe = S.feas && S.feas.methods && S.feas.methods[S.why], rs = (fe && fe.reasons) || [];
  const rows = rs.map((r) => '<div style="display:flex;flex-direction:column;gap:4px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><div style="display:flex;gap:10px;align-items:baseline"><span class="mono" style="font-size:11px;color:' + LVL[r.level][1] + '">' + r.rule + ' · ' + LVL[r.level][0] + '</span></div><div>' + esc(r.msg) + '</div>' + (r.recommend ? '<div style="font-size:12px;color:var(--mute)">Consider: ' + esc(r.recommend) + '</div>' : '') + '<div class="mono" style="font-size:11px;color:var(--mute)">Source: ' + esc(r.source) + '</div></div>').join('');
  return '<div class="modal-bg" data-a="why_close_bg"><div role="dialog" aria-modal="true" aria-label="Rules for ' + esc(m ? m.name : '') + '" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:16px"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">FEASIBILITY RULES</div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">' + esc(m ? m.name : '') + '</div></div>' + (rows || '<div style="color:var(--mute)">No rule applies.</div>') +
    '<div style="font-size:12px;color:var(--mute)">' + (S.feas ? S.feas.rules_active + ' of ' + S.feas.rules_total + ' rules are active in this version; the others belong to methods that are not in this version.' : '') + ' Warnings never stop a run; they are reported so you can address them. Thresholds marked as rules of thumb are not fixed by the guidelines.</div><div style="display:flex;justify-content:flex-end">' + cta('Close', 'why_close', '', 'height:44px') + '</div></div></div>';
}
// Round 50: a multivariable study offers only the MVMR methods, and the others only the univariable ones.
// Round 70c: each card lists the study kinds it belongs to; built methods follow their type (univariable or multivariable),
// and a mediation study uses both. Cards that point elsewhere or are planned carry their own kinds, so a study shows only what applies.
function cardKinds(m) { return m.kinds || (m.mv ? ['multi', 'mediation'] : ['basic', 'bidir', 'mediation']); }
function kindMethods() { return METHODS.filter((m) => cardKinds(m).indexOf(S.kind) >= 0); }   // Round 57: mediation runs univariable and MVMR pairs
// Round 118 (I-100): the chosen methods come first, in the order chosen, inside their own group (multivariable or single-exposure);
// the others keep their order. The side panel lists them by name, with what the app adds by itself and the options of a card.
function selFirst(list, sel) { const grp = (m) => (m.mv ? 1 : 0), groups = []; list.forEach((m) => { if (groups.indexOf(grp(m)) < 0) groups.push(grp(m)); });
  return [].concat.apply([], groups.map((g) => { const L = list.filter((m) => grp(m) === g); return L.filter((m) => sel.indexOf(m.id) >= 0).sort((a, b) => sel.indexOf(a.id) - sel.indexOf(b.id)).concat(L.filter((m) => sel.indexOf(m.id) < 0)); })); }
// Round 124 (I-512): the order of the method cards is fixed while the step is open. Selecting one no longer moves it to the front under the pointer,
// which made the next click land on a card that had just slid into that place. go('methods') and a filter change build the order again.
function mordered(list, sel) { const ids = list.map((m) => m.id), o = S.mord;
  if (!o || o.length !== ids.length || o.some((id) => ids.indexOf(id) < 0)) { S.mord = selFirst(list, sel).map((m) => m.id); }
  return S.mord.map((id) => list.find((m) => m.id === id)).filter(Boolean); }
function selList(sel, all) { if (!sel.length) return '';
  const nm = (id) => { const m = all.find((x) => x.id === id) || METHODS.find((x) => x.id === id); return m ? (m.short || m.name) : id; }, sub = (t, k) => '<div style="margin-left:-4px;margin-top:4px;font-size:12px;color:var(--mute)">' + IC_SUB + ' ' + esc(t) + ' <span style="font-style:italic">(' + k + ')</span></div>';
  const firstEg = sel.find((x) => x === 'egger' || x === 'radegger'), fc = S.facts || [], lowI2 = fc.some((x) => x.i2gx != null && isFinite(x.i2gx) && x.i2gx < 0.9 && !(x.ledger && x.ledger.mv));
  const rows = sel.map((id) => '<li>' + esc(nm(id)) + (id === 'ivw_mre' ? (S.loo && looState().st !== 'locked' ? sub('Leave-one-out and single-variant analyses', 'option') : '') + (S.steiger && steigerState().st !== 'locked' ? sub('Steiger direction test', 'option') : '') : '') +
    (lowI2 && id === firstEg && sel.indexOf('egger_simex') < 0 ? sub('MR-Egger (SIMEX)', 'added by itself') : '') + '</li>');
  return '<ol style="margin:12px 0 0;padding-left:22px;display:flex;flex-direction:column;gap:4px;font-size:13px">' + rows.join('') + '</ol>'; }
// Round 123 (I-498): a long value stands below its label (side by side, the two ran into each other in the narrow card); `html` = already escaped
const factRow = (k, v, html) => { const long = String(v).replace(/<[^>]*>/g, '').length > 16;
  return '<div style="display:flex;' + (long ? 'flex-direction:column;gap:3px' : 'justify-content:space-between;gap:12px') + '"><span>' + k + '</span><span class="mono" style="min-width:0;overflow-wrap:anywhere' + (long ? ';font-size:12px;color:var(--mute)' : '') + '">' + (html ? v : esc(v)) + '</span></div>'; };
const ancShort = (fc) => { const an = (g, a) => ancKnown(g) ? g : ancKnown(a) ? a : 'not reported', one = (x) => Array.from(new Set(ancEach(x).map((a) => an(a.gpop, a.anc)))).join(' and ') + ' / ' + an(x.gpop_y, x.anc_y);
  return !fc.length ? '…' : fc.length === 1 ? one(fc[0]) : fc.map((x) => x.exposure + ' → ' + x.outcome + ': ' + one(x)).join('; '); };
function vMethods() {
  const all = kindMethods().map((m) => Object.assign({}, m, methodState(m))), avail = all.filter((m) => m.st !== 'locked');
  const f = S.mfilter, list = all.filter((m) => f === 'all' || (f === 'ok' && m.st !== 'locked') || (f === 'locked' && m.st === 'locked'));
  const sel = S.methods.filter((id) => avail.some((m) => m.id === id));
  const cards = mordered(list, sel).map((m) => { const locked = m.st === 'locked', chk = m.st === 'check', on = sel.indexOf(m.id) >= 0, col = locked ? 'var(--mute)' : (chk ? 'var(--warn)' : 'var(--accent)');
    const custom = ((!locked && on) || (locked && m.fix)) ? '<span role="button" tabindex="0" data-a="customise" data-v="' + m.id + '" style="margin-top:4px;font-size:12px;font-weight:550;color:var(--accent);text-decoration:underline;cursor:pointer">Customise</span>' : '';
    const stz = (m.id === 'ivw_mre' && !locked && on) ? '<div style="position:absolute;left:16px;right:16px;bottom:46px;display:flex;flex-direction:column;align-items:flex-start;gap:6px">' + steigerSwitch() + looSwitch() + '</div>' : '';
    return '<div style="position:relative"><button type="button" class="card" ' + (locked ? 'disabled' : '') + ' data-a="pick_method" data-v="' + m.id + '" aria-pressed="' + on + '" style="display:flex;flex-direction:column;gap:6px;align-items:flex-start;box-sizing:border-box;width:100%;height:100%;padding:16px;border-radius:16px;color:var(--text);opacity:' + (locked ? .55 : 1) + ';background:' + (on ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s' + (stz ? ';padding-bottom:124px' : (custom || (m.reasons && m.reasons.length) ? ';padding-bottom:40px' : '')) + '"><span style="display:flex;align-items:center;gap:8px;width:100%"><span style="width:8px;height:8px;border-radius:50%;background:' + (locked ? 'transparent' : col) + ';border:1.5px solid ' + col + '"></span><span class="mono" style="font-size:11px;color:' + col + '">' + (locked ? (m.where ? 'ELSEWHERE IN THE APP' : (m.plan ? 'PLANNED' : 'LOCKED')) : (chk ? 'CHECK' : 'AVAILABLE')) + '</span><span style="flex-grow:1"></span><span class="mono" style="font-size:11px;color:var(--mute)">' + speedLabel(m) + '</span></span><span style="display:block;text-align:left;font-size:16px;font-weight:600;letter-spacing:-0.01em">' + m.name + '</span><span style="display:block;text-align:left;font-size:12px;color:var(--mute)">' + m.family + '</span><span style="display:block;text-align:left;font-size:13px;color:' + (locked ? 'var(--mute)' : 'var(--text)') + '">' + esc(m.why) + '</span></button>' + ((custom || (m.reasons && m.reasons.length)) ? '<div style="position:absolute;right:16px;bottom:14px;display:flex;gap:12px;align-items:center">' + (m.reasons && m.reasons.length ? '<span role="button" tabindex="0" data-a="feas_why" data-v="' + m.id + '" style="margin-top:4px;font-size:12px;font-weight:550;color:var(--accent);text-decoration:underline;cursor:pointer">Why? (' + m.reasons.length + ')</span>' : '') + custom + '</div>' : '') + stz + '</div>'; }).join('');
  const fl = [['all', 'All', all.length], ['ok', 'Available', avail.length], ['locked', 'Locked', all.length - avail.length]].map((x) => { const on = f === x[0]; return '<button type="button" data-a="mfilter" data-v="' + x[0] + '" style="padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + x[1] + '<span class="mono" style="margin-left:8px;font-size:12px;opacity:.75">' + x[2] + '</span></button>'; }).join('');
  const fTxt = () => { if (!fc.length) return '…'; const isMv = (x) => !!(x.ledger && x.ledger.mv) || Array.isArray(x.ex_id) || /\|/.test(String(x.ex_id || '')), one = fc.filter((x) => !isMv(x)), mv = fc.filter(isMv);   // Round 118 (I-99): each value says what it is
    const r = (L) => { const v = L.map((x) => x.mean_f), a = Math.min.apply(null, v), b = Math.max.apply(null, v); return a === b ? a.toFixed(1) : a.toFixed(1) + ' to ' + b.toFixed(1); };
    if (!mv.length) return r(one); if (!one.length) return 'multivariable set, lowest per-exposure mean F ' + r(mv);
    return 'single-exposure pairs ' + r(one) + '; multivariable set, lowest per-exposure mean F ' + r(mv); };
  const fc = S.facts || [], rng = (k, d) => { if (!fc.length) return '…'; const v = fc.map((x) => x[k]); const a = Math.min.apply(null, v), b = Math.max.apply(null, v); return a === b ? a.toFixed(d || 0) : a.toFixed(d || 0) + ' to ' + b.toFixed(d || 0); };
  const nc = notChecked();   // Round 116 (I-39)
  const head = fc.length === 1 ? esc(fc[0].exposure + ' → ' + fc[0].outcome) : S.pairs.length + ' pairs';
  const secs = S.pairs.reduce((a, p) => a + estPairSecs(sel, p), 0);
  const main = '<header style="max-width:680px">' + eyebrow('STEP 4 OF 7 · METHODS') + h1('Only what your data can support') + sub('Methods that cannot run scientifically for this study are locked, with the reason. Nothing is hidden, so you always know what was ruled out and why.') + '</header>' + (badPairs().length ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">NOT VALID</span> Saved results of ' + badPairs().map((p) => esc(p.exName + ' → ' + p.outName)).join('; ') + ' are built on data that fail the dataset checks. Run them again with a checked dataset.</div>' : '') +
    (nc && !S.factErr.length ? (S.factsBusy ? '<div role="status" style="padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--line);color:var(--mute)">Checking the data of this study again (a study opened from the list is checked once per session); the methods open when it is done.</div>' : '<div role="status" style="padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn)">The data are not checked yet, so no method can be judged. Go back to Check: the methods open once each pair has been checked.</div>') : '') +   // Round 119 (I-279)
    (S.factErr.length ? '<div role="alert" style="padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn)">' + esc(S.factErr.join(' ')) + ' Go back to Data and change the selection.</div>' : '') + '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 560px;min-width:0;display:flex;flex-direction:column;gap:18px"><div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center">' + fl + '</div><div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:14px">' + cards + '</div></div>' +
    '<aside style="flex:1 1 260px;min-width:240px;max-width:320px;box-sizing:border-box;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Selected</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + sel.length + '</span><span style="color:var(--mute)">of ' + avail.length + ' available methods</span></div>' + selList(sel, all) + '</div>' +
    '<button type="button" data-a="preset" style="height:44px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:14px">Use the standard publication set</button>' +
    '<button type="button" data-a="select_all" style="height:44px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">Select every available method</button>' +
    '<div style="font-size:11px;color:var(--mute);margin-top:6px">' + esc(presetText(S.kind)) + '</div>' +
    '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">' + (nc ? 'Not checked yet' : 'What the engine found for ' + head) + '</div>' + factRow('Instruments', rng('instruments')) + factRow('Mean F-statistic', fTxt()) + factRow('Ancestry match', ancShort(fc)) +
      factRow('Sample overlap', nc ? '…' : fc.some((x) => !x.simulated) ? ovSummary(fc) : 'None (simulated)', true) + '</div>' +
    (nc ? '' : '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">Rough guide to the run time for your selection: <span class="mono" style="color:var(--text)">about ' + (secs >= 90 ? Math.round(secs / 60) + ' min' : secs + ' sec') + '</span> (MR-PRESSO and bootstrap methods can take much longer). The Run screen shows the time elapsed. Each pair is saved as soon as it finishes, so a closed laptop never loses finished work.</div>') +
    mvCovPanel() + studyNotes() + checkSummary() +
    (otherRun() ? '<button type="button" disabled style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--mute);font-weight:600;font-size:14px;cursor:not-allowed">Another run is in progress</button><div role="status" style="font-size:12px;color:var(--mute)">The study "' + esc(otherRun()) + '" is running. One analysis runs at a time, so each gets the computer\'s full speed; Run analysis comes back here when it ends. Meanwhile you can prepare and check this study.</div><button type="button" data-a="open" data-v="' + esc(otherRun()) + '" style="' + BTN2 + ';height:40px">See that run</button>' : '') + (otherRun() ? '' : orphanBusy() ? '<button type="button" disabled title="A run of this study is still going on; Run analysis is available again when it ends" style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--mute);font-weight:600;font-size:14px;cursor:not-allowed">A run is in progress</button><button type="button" data-a="nav" data-v="run" style="' + BTN2 + ';height:40px">See what is running</button>' : '<button type="button" class="cta" data-a="m_next" ' + (sel.length ? '' : 'disabled') + ' style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (sel.length ? 1 : .5) + '">Run analysis' + svg(IC.run, 16, 2.2) + '</button>') + '</aside></div>' + demoNote();
  return frame('study', 'methods', main + flowBlock()) + (S.custom ? vCustomise() : '') + (S.why ? vWhy() : '');
}
const PRESETS = { ci_level: [[0.9, '90%'], [0.95, '95%'], [0.99, '99%']], min_f: [[0, 'Off'], [10, '10']], nboot: [[500, '500'], [1000, '1000'], [5000, '5000']], phi: [[0.25, '0.25'], [0.5, '0.5'], [1, '1']], nbdist: [[1000, '1000'], [5000, '5000'], [10000, '10000']], signif: [[0.01, '0.01'], [0.05, '0.05']], alpha: [[0.001, '0.001'], [0.01, '0.01'], [0.05, '0.05']] };
const MSHORT = (id) => { const m = METHODS.find((x) => x.id === id) || (id === 'steiger' ? STEIGER : null); return m ? m.short : id; };
const MCOL = { gsmr: '#2f7d6d', grapple: '#6a5a2f', ppmr: '#2f5a6a', ivw_steiger: '#6b7f3a', bwmr: '#5a4a8a', grip: '#9a4f2a', mrmix: '#3a7a6b', egger_boot: '#c2703a', pwm: '#5f86c4', smode_nome: '#d98fb0', wmode_nome: '#b85c8a', rucker: '#6f7d3a', maxlik: '#3f6fb5', mbe: '#a0527a', cml: '#2f8a7a', robust_ivw: '#6b5b2e', pivw: '#4a5aa0', egger_rob: '#b8743a', hetpen: '#7a5a9a', clr: '#4f7f8f', mvivwme: '#3b6fa0', mvgmm: '#8a6a3a', ivw_mre: 'var(--accent)', divw: '#8fa3c8', raps: '#c9a46b', conmix: '#86b96a', lasso: '#c98ab8', egger_simex: '#e8a873', egger: 'var(--warn)', wm: '#6aa7ff', smed: '#c58cff', mode: '#ff8fb1', smode: '#5fd0b8', presso: '#e6b422', radial: '#7bd36b', radegger: '#c9776b' };
const schOf = (k) => (S.schemas[S.custom] || {})[k] || (S.custom === 'ivw_mre' ? (S.schemas.steiger || {})[k] : undefined);
const pcur = (k, p) => (S.params[k] == null ? p.default : S.params[k]);
const pisdef = (k, p) => (p.type === 'double' ? Number(pcur(k, p)) === Number(p.default) : String(pcur(k, p)) === String(p.default));
function pshow(k, p, v) {
  if (p.type === 'enum') { const i = (p.values || []).indexOf(v); return i >= 0 && p.value_labels ? p.value_labels[v] : String(v); }
  return k === 'ci_level' ? ciP(v) + '%' : (k === 'min_f' && Number(v) === 0 ? 'Off' : String(v));
}
function cmpParams(keys, sch) {
  const ch = keys.filter((k) => !pisdef(k, sch[k]));
  if (!keys.length) return '';
  if (!ch.length) return '<div style="font-size:12px;color:var(--accent)">All settings are at their defaults.</div>';
  return '<div><div style="font-size:12px;color:var(--mute);margin-bottom:8px">Compared with default</div><table style="width:100%;border-collapse:collapse;font-size:13px">' + ch.map((k) => '<tr><td style="padding:6px 0">' + esc(sch[k].label) + '</td><td class="mono" style="padding:6px 0;color:var(--mute)">' + esc(pshow(k, sch[k], sch[k].default)) + '</td><td class="mono" style="padding:6px 0 6px 8px">→ ' + esc(pshow(k, sch[k], pcur(k, sch[k]))) + '</td></tr>').join('') + '</table><div style="font-size:12px;color:var(--mute);margin-top:6px">After the run, the Results screen offers a side-by-side comparison with the default where that can be calculated from the saved results.</div></div>';
}
// Round 116 (I-3): the exposures of this study's multivariable model, in model order (mediation: the exposure, then the mediators).
function mvNames() { const ids = S.kind === 'mediation' ? [].concat(S.ex.slice(0, 1), S.med || []) : S.ex; return ids.map((id) => ((S.cat.exposures || []).find((x) => x.id === id) || {}).name || String(id).replace(/^lib:/, '')); }
function orientCtl(k, p) {
  const names = mvNames(), K = Math.max(1, names.length); if (Number(S.params[k] || 1) > K) S.params[k] = 1;
  const v = Number(pcur(k, p)), dflt = v === Number(p.default);
  const tag = '<span class="mono" style="font-size:12px;color:' + (dflt ? 'var(--accent)' : 'var(--warn)') + '">' + (dflt ? 'DEFAULT' : 'CHANGED') + '</span><button type="button" data-a="param_reset" data-v="' + k + '" style="border:0;background:transparent;color:var(--accent);font-weight:550">Reset to default</button>';
  const opts = names.map((n, i) => { const on = v === i + 1; return '<button type="button" role="radio" aria-checked="' + on + '" data-a="param_set" data-v="' + k + '|' + (i + 1) + '" style="text-align:left;display:flex;gap:10px;align-items:center;padding:10px 14px;border-radius:12px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text)"><span class="mono" style="font-size:12px;color:var(--mute)">' + (i + 1) + '</span><span style="font-weight:' + (on ? 600 : 500) + '">' + esc(n) + '</span></button>'; }).join('');
  const help = 'The MR-Egger intercept depends on which allele of each variant counts as the effect allele, so the variants are coded so that their effect on one chosen exposure is positive. In multivariable MR this can be done for only one exposure at a time. This is the orientate argument of mr_mvegger in the MendelianRandomization package (Rees, Wood and Burgess 2017). It changes the intercept (directional pleiotropy among variants that increase this exposure) and, slightly, the MVMR-Egger and MVMR-Lasso estimates; other methods are not affected. Choose your main exposure, or the one with the most and strongest instruments; running each choice is a sensitivity analysis.';
  return '<div style="display:flex;flex-direction:column;gap:10px"><div><div style="font-weight:550;margin-bottom:4px">' + esc(p.label) + '</div><div style="font-size:12px;color:var(--mute)">' + esc(help) + '</div></div><div role="radiogroup" aria-label="' + esc(p.label) + '" style="display:flex;flex-direction:column;gap:8px">' + (names.length ? opts : '<div style="font-size:13px;color:var(--mute)">Choose the exposures on the Data step first.</div>') + '</div><div style="display:flex;gap:12px;align-items:center">' + tag + '</div></div>';
}
function paramCtl(k, p) {
  if (k === 'mv_orient') return orientCtl(k, p);
  const v = pcur(k, p), dflt = pisdef(k, p);
  const tag = '<span class="mono" style="font-size:12px;color:' + (dflt ? 'var(--accent)' : 'var(--warn)') + '">' + (dflt ? 'DEFAULT' : 'CHANGED') + '</span><button type="button" data-a="param_reset" data-v="' + k + '" style="border:0;background:transparent;color:var(--accent);font-weight:550">Reset to default</button>';
  let ctl = '';
  if (p.type === 'enum') {
    ctl = '<div role="radiogroup" aria-label="' + esc(p.label) + '" style="display:flex;flex-direction:column;gap:8px">' + (p.values || []).map((o) => { const on = String(v) === String(o);
      return '<button type="button" role="radio" aria-checked="' + on + '" data-a="param_set" data-v="' + k + '|' + o + '" style="text-align:left;display:flex;gap:12px;align-items:flex-start;padding:12px 14px;border-radius:12px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text)"><span style="flex:none;margin-top:3px;width:14px;height:14px;border-radius:50%;box-sizing:border-box;border:2px solid ' + (on ? 'var(--accent)' : 'var(--mute)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + '"></span><span><span style="display:block;font-weight:550">' + esc(p.value_labels ? p.value_labels[o] : o) + (String(o) === String(p.default) ? ' <span class="mono" style="font-size:11px;color:var(--accent)">DEFAULT</span>' : '') + '</span><span style="display:block;font-size:12px;color:var(--mute);margin-top:2px">' + esc(p.value_hints ? p.value_hints[o] : '') + '</span></span></button>'; }).join('') + '</div><div style="display:flex;align-items:center;gap:12px">' + tag + '</div>';
  } else {
    const pct = k === 'ci_level', shown = pct ? ciP(v) : v, lo = pct ? p.min * 100 : p.min, hi = pct ? p.max * 100 : p.max;
    const chips = (PRESETS[k] || []).map((c) => { const on = Number(v) === c[0]; return '<button type="button" data-a="param_set" data-v="' + k + '|' + c[0] + '" aria-pressed="' + on + '" style="padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + c[1] + '</button>'; }).join('');
    ctl = '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px">' + chips + '<span style="display:flex;align-items:center;gap:8px"><input id="p_' + k + '" data-param="' + k + '"' + (pct ? ' data-pct="1"' : '') + ' type="number" step="' + (pct ? 'any' : (p.type === 'integer' || k === 'min_f' ? '1' : 'any')) + '" min="' + lo + '" max="' + hi + '" value="' + esc(shown) + '" aria-label="' + esc(p.label) + (pct ? ' in percent' : '') + '" style="width:110px;box-sizing:border-box;height:40px;padding:0 12px;border-radius:12px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit"><span style="color:var(--mute)">' + (pct ? '%' : '') + '</span></span></div><div style="display:flex;align-items:center;gap:12px">' + tag + '</div><div class="mono" style="font-size:11px;color:var(--mute)">Allowed ' + lo + (pct ? '%' : '') + ' to ' + hi + (pct ? '%' : '') + ' · default ' + pshow(k, p, p.default) + '</div>';
  }
  return '<div style="display:flex;flex-direction:column;gap:10px"><div><div style="font-weight:550;margin-bottom:4px">' + esc(p.label) + '</div><div style="font-size:12px;color:var(--mute)">' + esc(p.hint) + '</div></div>' + ctl + '</div>';
}
const NOT_ADJUSTABLE = {
  ivw_mre: 'Not adjustable here: instrument P-value threshold, clumping (r² and window) and handling of palindromic variants. They belong to data preparation and are set when the data are downloaded. Steiger filtering (removing variants by the Steiger test) is not offered: the guidelines warn against removing variants on the basis of the data. The direction test below checks the direction without removing any variant.',
  wm: 'The weighted median in TwoSampleMR has no other adjustable arguments: each variant is weighted by the inverse of the second-order variance of its single-variant ratio, as the package defines it. It needs at least 3 variants and at least half of the weight to come from valid instruments.',
  divw: 'Debiased IVW in MendelianRandomization has no other adjustable arguments. It removes the bias of IVW toward the null from weak instruments; its condition number, (mean F - 1) x the square root of the number of instruments, should exceed 20.',
  raps: 'Not adjustable here: the empirical Bayes shrinkage variant of function mr.raps (a later method); MR Studio runs the estimator without shrinkage, as TwoSampleMR does by default.',
  conmix: 'Not adjustable here: the search range of the grid (the ratio estimates less and plus two standard errors). The method gives no standard error. When the variants differ strongly from each other, its P value can be too small and its interval too narrow: in simulations without any effect it was significant at 0.05 in 17% to 37% of the pairs. Do not rely on it alone when Cochran\'s Q is large.',
  lasso: 'Not adjustable here: the tuning parameter lambda, which the package chooses by its heterogeneity stopping rule (reported in the diagnostics).',
  egger_simex: 'Not adjustable here: the extrapolation (quadratic, as in Bowden et al. 2016) and the amounts of added error (the simex defaults 0.5, 1, 1.5 and 2). A sensitivity analysis for MR-Egger when I2GX is below 0.9; it corrects less well with weak instruments.',
  smed: 'The simple median in TwoSampleMR has no other adjustable arguments: all variants get equal weight. At least half of the variants must be valid instruments.',
  mode: 'Besides the bootstrap size and the bandwidth multiplier, the weighted mode in TwoSampleMR has no other adjustable arguments. The NOME variant (no measurement error in the exposure effects) is a separate method you can choose on the Methods screen.',
  presso: 'Besides the number of simulated datasets and the significance threshold, MR-PRESSO has no other adjustable arguments in this app. The outlier test and the distortion test are always run, because the outlier list is what the Instrument review screen uses. MR-PRESSO can take several minutes with many variants.',
  radial: 'Radial IVW in RadialMR is adjustable through the outlier level, the weights and the convergence tolerance. Other arguments of the package only change plotting.',
  radegger: 'Radial MR-Egger in RadialMR is adjustable through the outlier level and the weights. Other arguments of the package only change plotting.',
  steiger: 'Besides the two measurement-reliability values, the Steiger test in TwoSampleMR has no other adjustable arguments. It uses the same variants as IVW (the minimum F above applies to both). Variance explained is summed over the variants: for a continuous trait from each variant\'s effect, standard error and sample size; for a binary trait on the liability scale from the log odds ratio, the effect allele frequency, the numbers of cases and controls and the prevalence. The test gives no causal estimate: it only checks the assumed direction.',
  smode: 'Besides the bootstrap size and the bandwidth multiplier, the simple mode in TwoSampleMR has no other adjustable arguments: all variants get equal weight, so it ignores how precise each ratio estimate is.',
  egger: 'MR-Egger regression in TwoSampleMR has no other adjustable arguments: variants are oriented to a positive exposure effect and the standard error is not allowed below the fixed-effect value, as the package defines it. Instrument P-value, clumping, palindromic handling and Steiger filtering are planned for the data download step.'
};
// Steiger section of IVW's Customise panel: on/off, its own settings (minimum F is shared with IVW, so the same variants are used),
// and the population prevalence of every binary trait (a fact about the population, written into the analysis data, not a setting).
function steigerPanel() {
  const ss = steigerState(), sch = S.schemas.steiger || {}, keys = Object.keys(sch).filter((k) => k !== 'min_f'), bins = steigerBinTraits();
  const prevs = bins.map((b, i) => { const okv = prevOk(S.prev[b.id]); return '<div style="display:flex;flex-direction:column;gap:8px"><label for="prev_' + i + '" style="font-weight:550">Prevalence of ' + esc(b.name) + '</label><div style="font-size:12px;color:var(--mute)">Share of the general population that has this condition (not the share of cases in the GWAS). Take it from a population study of the same ancestry and give the source in your methods. It turns the odds ratios of a case-control study into variance explained on the liability scale (Lee et al. 2012); a different value can change the result.</div><span style="display:flex;align-items:center;gap:8px"><input id="prev_' + i + '" data-prev="' + esc(b.id) + '" type="number" step="any" min="0.0001" max="99.99" inputmode="decimal" value="' + (okv ? esc(Math.round(S.prev[b.id] * 1e8) / 1e6) : '') + '" placeholder="e.g. 6.2" aria-label="Prevalence of ' + esc(b.name) + ' in percent" style="width:130px;box-sizing:border-box;height:40px;padding:0 12px;border-radius:12px;border:1px solid ' + (okv ? 'var(--line)' : 'var(--warn)') + ';background:var(--bg);color:var(--text);font:inherit"><span style="color:var(--mute)">%</span><span class="mono" style="font-size:12px;color:' + (okv ? 'var(--accent)' : 'var(--warn)') + '">' + (okv ? 'ENTERED' : 'REQUIRED') + '</span></span></div>'; }).join('');
  return '<div style="border-top:1px solid var(--line);padding-top:20px;display:flex;flex-direction:column;gap:18px"><div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;justify-content:space-between"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:4px">PART OF IVW</div><div style="font-size:18px;font-weight:600">Direction test (Steiger)</div></div>' + steigerSwitch() + '</div>' +
    '<div style="font-size:13px;color:' + (ss.st === 'ok' || ss.st === 'off' ? 'var(--mute)' : 'var(--warn)') + '">' + esc(ss.why) + '</div>' +
    (S.steiger ? keys.map((k) => paramCtl(k, sch[k])).join('') + prevs + cmpParams(keys, sch) + '<div style="font-size:12px;color:var(--mute)">' + esc(NOT_ADJUSTABLE.steiger) + '</div>' : '') + '</div>';
}
function vCustomise() {
  const m = METHODS.find((x) => x.id === S.custom), sch = (S.schemas[S.custom] || {});
  // Round 53: only the correlations between the exposures of this analysis, named after them
  const exn = (S.ex || []).map((e) => (((S.cat && S.cat.exposures) || []).find((x) => x.id === e) || {}).name || e), K = exn.length;
  const indiv = (S.mvcov || []).some((x) => x.key === (S.ex || []).join('|'));   // Round 55: individual-level covariances replace the correlations
  const keys = Object.keys(sch).filter((k) => !/^mv_r_\d_\d$/.test(k));   // Round 116 (I-2): the correlations come from the overlap answers on the Check screen
  const lab = (k) => { const m = /^mv_r_(\d)_(\d)$/.exec(k); return m ? Object.assign({}, sch[k], { label: 'Phenotypic correlation: ' + exn[m[1] - 1] + ' and ' + exn[m[2] - 1] }) : sch[k]; };
  const hasR = Object.keys(sch).some((k) => /^mv_r_\d_\d$/.test(k));
  const body = (hasR ? '<div style="font-size:13px;color:var(--mute)">' + (indiv ? 'The covariances of the exposure associations come from individual-level data (Methods page).' : 'The correlations between the exposures are not typed here: they come from your answers to the sample overlap question for each pair of exposures on the Check screen (0 for different cohorts, calculated from the complete GWAS when the studies share people).') + '</div>' : '') + (keys.length ? keys.map((k) => paramCtl(k, lab(k))).join('') : '<div style="color:var(--mute)">This method has no adjustable settings. It is run exactly as the package defines it, and the script says so.</div>');
  const stz = S.custom === 'ivw_mre' ? steigerPanel() : '';
  return '<div class="modal-bg" data-a="custom_close_bg"><div role="dialog" aria-modal="true" aria-label="Customise ' + esc(m.name) + '" style="width:100%;max-width:520px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:20px"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">CUSTOMISE</div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">' + esc(m.name) + '</div></div>' + body + cmpParams(keys, sch) + (NOT_ADJUSTABLE[S.custom] ? '<div style="font-size:12px;color:var(--mute)">' + esc(NOT_ADJUSTABLE[S.custom]) + '</div>' : '') + stz + '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">Every value you set is written into the script, and results from changed settings are marked as customised.</div><div style="display:flex;gap:12px;justify-content:flex-end">' + cta('Done', 'custom_close', '', 'height:44px') + '</div></div></div>';
}
// ---- Steiger directionality (diagnostic only: no causal estimate) ----------------------------------------------------------
function steigerInfo(pay) {
  const dg = ((pay && pay.diagnostics) || []).filter((d) => d.method === 'steiger'), g = (n) => dg.find((d) => d.name === n), d = g('steiger_direction'); if (!d) return null;
  const a = g('steiger_direction_adjusted'), rx = g('steiger_r2_exposure'), ry = g('steiger_r2_outcome'), w = g('steiger_variants_wrong_way'), nv = g('steiger_variants');
  const ok = Number(d.value) === 1, sig = d.p != null && below(d.p, 0.05), wn = w && w.note && w.note !== 'NA' ? String(w.note).split(';') : [];
  return { ok: ok, sig: sig, p: d.p, adjOk: a ? Number(a.value) === 1 : ok, adjP: a ? a.p : d.p, r2x: rx ? rx.value : null, r2y: ry ? ry.value : null, wrong: w ? Number(w.value) : 0, wrongIds: wn, n: nv ? Number(nv.value) : null,
    label: ok ? (sig ? 'Supported' : 'Unclear') : (sig ? 'Reversed' : 'Unclear'), good: ok && sig };
}
function steigerLine(si) {
  return 'In these variants the exposure explains ' + fx(si.r2x, 3) + ' of its own variance and the outcome ' + fx(si.r2y, 3) + ' (R²). ' + (si.ok ? (si.sig ? 'The exposure explains more, P ' + pEq(si.p) + ': consistent with the assumed direction.' : 'The exposure explains slightly more, but P ' + pEq(si.p) + ' does not separate the two.') : (si.sig ? 'The outcome explains more, P ' + pEq(si.p) + ': the assumed direction is doubtful.' : 'The outcome explains slightly more, but P ' + pEq(si.p) + ' does not separate the two.')) +
    (si.wrong ? ' ' + si.wrong + ' of ' + si.n + ' variants explain more variance in the outcome than in the exposure.' : '');
}
// Round 31: why the direction test is missing from the results, judged from the current settings.
// Round 94: the overlap the analyst stated, as the Check step records it
function ovSummary(fc) { const a = fc.map((x) => (S.overlap[ovKey(x)] || {}).answer); if (a.some((v) => !v)) return 'Not answered'; const lab = { none: 'None', some: 'Some', unknown: 'Unknown' }; return Array.from(new Set(a)).map((v) => lab[v] || v).join(', ') + ' (stated)'; }
function steigerNotRun() {
  const pair = curPair(), f = pair && (S.facts || []).find((x) => x.ex_id === pair.ex && x.out_id === pair.out), sp = f ? steigerPair(f) : null;
  // Round 123 (I-481): the trait names of this screen, not the Data library names
  const dp = pair && typeof dispPair === 'function' ? dispPair(pair) : pair;
  if (sp && !sp.ok) return (sp.need && !pair.mv ? 'Needs the population prevalence of ' + [f.steiger && f.steiger.bin_x && !prevOk(S.prev[f.ex_id]) ? dp.exName : '', f.steiger && f.steiger.bin_y && !prevOk(S.prev[f.out_id]) ? dp.outName : ''].filter(Boolean).join(' and ') + ' (IVW card, Customise). Without it the Steiger test is skipped for this pair and the draft text reports directionality as not tested.' : sp.why) + ' Then run again.';
  // Round 119 (I-292): a study opened straight on Results has no data check yet, and the toggle is rebuilt from the methods that ran, so a test
  // skipped for a missing prevalence read "Turn on the direction test"; the saved estimates say whether the outcome is binary
  if (pair && !f) { const pay = S.payloads[pair.folder], iv = pay && (pay.estimates || []).find((e) => e.method === 'ivw_mre');
    if (iv && iv.scale === 'log_or' && !prevOk(S.prev[pair.out])) return 'Needs the population prevalence of ' + dp.outName + ' (IVW card on the Methods step, Customise). Without it the test is skipped for this pair. Then run again.';
    return 'It was not part of this run. The Check step shows what the direction test needs for this pair; then run again.'; }
  if (!S.steiger) return 'Turn on the direction test ' + STEIGER_WHERE + ', then run again.';
  if (S.methods.indexOf('ivw_mre') < 0) return 'The direction test is part of IVW. Select IVW on the Methods screen, then run again.';
  return 'It was not part of this run. Check the direction test ' + STEIGER_WHERE + ', then run again.';
}
// Round 39: leave-one-out summary tile (same rule as the draft Results text: direction and P < 0.05 with each variant left out).
// Round 43 (FR-105): the strongest variant's share of the weight and the leave-subset-out spread, from the leave-one-out task.
function subsetText(pay) {
  const g = (n) => ((pay && pay.diagnostics) || []).find((d) => d.method === 'loo' && d.name === n), dm = g('dominant_share'); if (!dm) return '';
  const wo = ((pay.diagnostics) || []).find((d) => d.method === 'loo' && d.name === 'loo_estimate' && d.note === dm.note), r = g('lso_repeats');
  return ' Strongest variant ' + esc(dm.note) + ' carries ' + fx(100 * Number(dm.value), 1) + '% of the weight' + (wo ? ' (without it ' + fx(wo.value, 3) + ')' : '') + '.' +
    (r ? ' Leaving out ' + esc(String(r.note).replace(' left out each time', '')) + ' at random, ' + r.value + ' times: 95% of estimates ' + fx(g('lso_q025').value, 3) + ' to ' + fx(g('lso_q975').value, 3) + '.' : '');
}
function looTile(pay, tile) {
  const dg = ((pay && pay.diagnostics) || []).filter((d) => d.method === 'loo' && d.name === 'loo_estimate');
  const iv = causal(pay || {}).find((e) => e.method === 'ivw_mre');
  if (!dg.length || !iv) return tile('Leave-one-out', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:var(--mute)">Not run</div>', '<div style="font-size:12px;color:var(--mute)">' + (S.loo ? 'It was not part of this run. Run again with Leave-one-out on in the IVW card.' : 'Turn on Leave-one-out in the IVW card on the Methods screen, then run again.') + '</div>');
  const v = dg.map((d) => Number(d.value)), full = Number(iv.estimate), lo = Math.min.apply(null, v), hi = Math.max.apply(null, v);
  // Round 116 (I-29): judged on the scale of the confidence interval. For an effect (P < 0.05): a change of direction or P rising to 0.05 or
  // above. For no clear effect: a variant whose removal makes the result significant or moves it outside the main CI; a change of sign
  // or a percentage of an estimate near zero says nothing, so the change is given in standard errors.
  const sig = below(iv.p, 0.05), se = Number(iv.se) > 0 ? Number(iv.se) : (Number(iv.ci_upper) - Number(iv.ci_lower)) / 3.92, dmax = Math.max.apply(null, v.map((x) => Math.abs(x - full)));
  const flip = sig ? v.filter((x) => Math.sign(x) !== Math.sign(full)).length : 0, lost = sig ? dg.filter((d) => d.p != null && Number(d.p) >= 0.05).length : 0;
  const gain = sig ? 0 : dg.filter((d) => d.p != null && Number(d.p) < 0.05).length, out = sig ? 0 : v.filter((x) => x < Number(iv.ci_lower) || x > Number(iv.ci_upper)).length, ok = !flip && !lost && !gain && !out;
  const chgTxt = 'largest change ' + fx(se > 0 ? dmax / se : NaN, 2) + ' standard errors' + (sig ? ' (' + fx(100 * dmax / Math.abs(full), 1) + '% of the estimate)' : '') + (out ? '' : ', all inside the ' + ciL(iv.ci_level))   // Round 118 (I-103): one metric on every pair;
  return tile('Leave-one-out', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:' + (ok ? 'var(--accent)' : 'var(--warn)') + '">' + (ok ? 'Stable' : 'Depends on single variants') + '</div>',
    '<div style="font-size:12px;color:var(--mute)">IVW without each of ' + dg.length + ' variants: ' + fx(lo, 3) + ' to ' + fx(hi, 3) + ' (all: ' + fx(full, 3) + '); ' + chgTxt + '.' + (flip ? ' ' + flip + ' reverse the direction.' : '') + (lost ? ' ' + lost + ' raise P to 0.05 or above.' : '') + (gain ? ' ' + gain + ' make it significant (P < 0.05).' : '') + (out ? ' ' + out + ' move it outside the ' + ciL(iv.ci_level) + '.' : '') + subsetText(pay) + looWho(pay, dg, full) + ' The leave-one-out plot is on this screen (interactive figures below) and in the publication package.</div>');
}
// Round 119 (I-328): the variant whose omission moves IVW most is not necessarily the one with the highest IVW weight; both are named
// Round 119 (I-329): the counts kept apart: rows after harmonisation, those it dropped, the variants of the primary analysis, and each
// method that used a different number (MR-PRESSO after removing its outliers); flagged variants stay in the primary estimate
function countsNote(pair, pay, k) { const L = (pair && pair.ledger) || {}, all = ((pay && pay.variants) || []).length, dp = Number(L.dropped_palindromic || 0), dm = Number(L.dropped_mismatch || 0);
  const ce = causal(pay || {}), diff = ce.filter((e) => e.n_ivs_used != null && Number(e.n_ivs_used) !== k).map((e) => MSHORT(e.method) + ' ' + e.n_ivs_used);
  return '<div style="font-size:12px;color:var(--mute);margin-top:4px">' + (all > k ? all + ' variants after harmonisation; ' + (all - k) + ' not used (' + [dp ? dp + ' palindromic' : '', dm ? dm + ' allele mismatch' : '', all - k - dp - dm > 0 ? (all - k - dp - dm) + ' other' : ''].filter(Boolean).join(', ') + '); ' : '') + k + ' in the primary analysis.' +
    (diff.length ? ' Methods with their own count: ' + esc(diff.join(', ')) + ' (each removes variants by its own rule).' : '') + ' Variants flagged by the outlier checks stay in the primary estimate; they are left out only in the sensitivity analyses that say so.</div>'; }
function looWho(pay, dg, full) { if (!dg.length) return ''; const big = dg.reduce((a, d) => Math.abs(Number(d.value) - full) > Math.abs(Number(a.value) - full) ? d : a, dg[0]);
  const kv = ((pay && pay.variants) || []).filter((v) => v.keep && Number(v.sy) > 0), w = kv.map((v) => (v.bx * v.bx) / (v.sy * v.sy)), tw = w.reduce((a, x) => a + x, 0), j = w.indexOf(Math.max.apply(null, w.length ? w : [0]));
  const hv = j >= 0 && kv[j] ? kv[j].id : null, bid = String(big.note || '');
  return ' Largest effect of omission: ' + esc(bid || 'not named') + (hv ? '; highest IVW weight: ' + esc(hv) + ' (' + (100 * w[j] / tw).toFixed(1) + '% of the weight)' + (hv === bid ? ', the same variant.' : ', a different variant.') : '.'); }
function steigerTile(pay, tile, big) {
  const si = steigerInfo(pay);
  if (!si) return tile('Direction of effect (Steiger)', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:var(--mute)">Not run</div>', '<div style="font-size:12px;color:var(--mute)">' + esc(steigerNotRun()) + '</div>');
  return tile('Direction of effect (Steiger)', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:' + (si.good ? 'var(--accent)' : 'var(--warn)') + '">' + si.label + '</div>', '<div style="font-size:12px;color:var(--mute)">R² ' + fx(si.r2x, 3) + ' (exposure) vs ' + fx(si.r2y, 3) + ' (outcome), P ' + pEq(si.p) + '. ' + (si.good ? 'Consistent with the assumed direction.' : (si.ok ? 'Does not separate the two.' : 'Opposite to the assumed direction.')) + '</div>', '', si.good ? '' : 'var(--warn)');
}
// Round 119 (I-126c): the declared ancestry is not verified, but the allele-frequency check compares each dataset with the 1000 Genomes
// panel of that ancestry, so the card says whether the frequencies agree and points to that card
// Round 123 (I-505): the ancestry of every exposure of a multivariable set (only the first one was shown)
function ancEach(x) { const L = [].concat(x.anc_each || []), nm = [].concat(x.exposures || []);
  return x.mv && L.length && L.length === nm.length && L.every(Boolean) ? L.map((a, i) => ({ name: nm[i], anc: a.anc, gpop: a.gpop })) : [{ name: dsX(x), anc: x.anc_x, gpop: x.gpop_x }]; }
function ancEafNote(fc) { const all = fc.filter((x) => x.ledger && x.ledger.eaf_check).flatMap((x) => [x.ledger.eaf_check.x, x.ledger.eaf_check.y].filter(Boolean)).filter((e) => e.run);
  if (!all.length) return 'The declared ancestry is not verified, and the allele frequencies could not be compared with a reference panel.';
  const bad = all.filter((e) => Number(e.flagged) > 0);
  return 'The declared ancestry is not verified, but the effect-allele frequencies were compared with the 1000 Genomes panel of each declared ancestry: ' + (bad.length ? bad.map((e) => e.trait).join(' and ') + ' had variants that differ from it' : 'they agree with it') + ' (see Allele frequencies against the reference panel).'; }
// Round 33: effect-allele frequencies of both datasets against the 1000 Genomes panel of their ancestry (nothing is removed).
// Round 134 (A-172): a dataset whose frequencies all fit the other allele is said in an alert of its own
function eafExchanged(fc) { const b = Array.from(new Set(fc.filter((x) => x.ledger && x.ledger.eaf_check).flatMap((x) => [x.ledger.eaf_check.x, x.ledger.eaf_check.y]).filter((e) => e && e.run && e.exchanged).map((e) => e.trait)));
  return b.length ? '<div role="alert" style="padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn)"><b>' + esc(b.join(' and ')) + ':</b> the allele frequencies fit the other allele of the variants throughout. Either the effect allele and the other allele are exchanged in this dataset, and then every estimate has the wrong sign, or only its frequency is for the other allele. Check one variant with a known effect against the source before you go on, and import the file again if needed.</div>' : ''; }
function eafCheckRow(fc) {
  const withE = fc.filter((x) => x.ledger && x.ledger.eaf_check);
  if (!withE.length) return null;
  const ids = (v) => [].concat(v || []);
  const side = (e) => {
    if (!e) return '';
    if (!e.run) return e.trait + ': not checked. ' + e.why;
    const f = Number(e.flagged || 0), j = Number(e.judged || 0), mx = Number(e.max_difference);
    return e.trait + ': ' + (f ? f + ' of ' + j + ' judged variant' + (j === 1 ? '' : 's') + ' differ by more than ' + e.threshold + ' from the 1000 Genomes ' + e.pop + ' panel (' + ids(e.flagged_ids).slice(0, 5).join(', ') + (f > 5 ? ', …' : '') + '): ' + (e.exchanged ? 'WARNING. The frequencies fit the other allele of the variants throughout, so either the effect allele and the other allele are exchanged in this dataset, and then every estimate has the wrong sign, or only its frequency is for the other allele. Check one variant with a known effect against the source, and import the file again with the alleles corrected. ' : '') + 'possible allele or strand errors, kept in the analysis. After the run, Instrument review can run it without them.'
      : 'none of ' + j + ' judged variant' + (j === 1 ? '' : 's') + ' differs by more than ' + e.threshold + ' from the 1000 Genomes ' + e.pop + ' panel' + (isFinite(mx) && j ? ' (largest difference ' + mx.toFixed(2) + ').' : '.'));
  };
  const all = withE.flatMap((x) => [x.ledger.eaf_check.x, x.ledger.eaf_check.y].filter(Boolean));
  const flagged = all.some((e) => e.run && Number(e.flagged) > 0), ran = all.some((e) => e.run), nRun = all.filter((e) => e.run).length, nNot = all.length - nRun;   // Round 118 (I-97): PASS only when most datasets were judged
  const txt = withE.map((x) => (withE.length > 1 ? dsX(x) + ' → ' + dsY(x) + '. ' : '') + [side(x.ledger.eaf_check.x), side(x.ledger.eaf_check.y)].filter(Boolean).join(' ')).join(' ') +
    (ran ? ' Palindromic variants and variants with a minor allele frequency of ' + (all.find((e) => e.run).maf_limit || 0.4) + ' or more cannot be judged this way.' : '');
  return ['Allele frequencies against the reference panel', txt, flagged ? 'REVIEW' : (ran && nRun >= nNot ? 'PASS' : ran ? 'NOT CHECKED' : 'NOT RUN')];
}
function steigerCheckRow() {
  const sm = steigerState(), infos = (S.pairs || []).map((p) => ({ p: p, si: steigerInfo(S.payloads[p.folder]) })).filter((r) => r.si);
  if (infos.length && infos.length === S.pairs.length) {
    const good = infos.every((r) => r.si.good);
    return ['Direction of effect', infos.map((r) => (S.pairs.length > 1 ? r.p.exName + ' → ' + r.p.outName + ': ' : '') + steigerLine(r.si)).join(' ') + ' The Steiger test assumes the variants act on the outcome through the exposure, and measurement error or pleiotropy can mislead it.', good ? 'PASS' : 'REVIEW'];
  }
  if (sm.st === 'locked') return ['Direction of effect', 'The Steiger direction test (part of IVW) cannot be run for these pairs. ' + sm.why + ' The draft text reports this as a limitation.', 'NOT RUN'];
  if (sm.st === 'needs') return ['Direction of effect', 'The data allow the Steiger direction test (part of IVW), but it needs a prevalence first. ' + sm.why + ' Enter it ' + STEIGER_WHERE + '.', 'REVIEW'];
  if (sm.st === 'partial') return ['Direction of effect', 'The Steiger direction test (part of IVW) runs for some pairs only. ' + sm.why, 'REVIEW'];
  if (sm.st === 'ok') return ['Direction of effect', 'The data allow the Steiger direction test. It runs with IVW (switch on the IVW card, next step), and its result then appears here and on the Results screen.', 'NOT RUN'];
  return ['Direction of effect', 'The Steiger direction test is off. Turn it on in the IVW card on the next step (Methods) to test whether the exposure, rather than the outcome, explains more variance in the instruments. Otherwise the draft text reports directionality as not tested.', 'NOT RUN'];
}
function ovKey(x) { return x.ex_id + ' | ' + x.out_id; }
// Round 121 (I-428, I-430): the MAF cut-off and, for a multivariable model, the joint clumping of its instruments, set per study.
const CHK_DEF = { maf_min: 0.01, mv_r2: 0.001, mv_kb: 10000, mv_inst: 'all' };
function chkOpts() { return Object.assign({}, CHK_DEF, S.chk || {}); }
function chkMv() { return (S.pairs || []).concat(S.revFailed || []).some((p) => (p.mv || p.med) && isLib([].concat(p.ex)[0])); }
// Round 125 (I-526): the joint clumping in use and where it comes from, said plainly, because it decides how many instruments the
// multivariable model has. A joint set clumped differently from the exposures is a real difference in the analysis, not a detail.
function jointNote(o, au) {
  const r2 = Number(o.mv_r2), kb = Number(o.mv_kb), w = 'r\u00b2 ' + o.mv_r2 + ' within ' + kb.toLocaleString() + ' kb';
  if (!au) return '<div style="font-size:12px;color:var(--mute)">The joint instruments of the model are clumped at ' + w + '. The exposures do not record the clumping they were prepared with, so this setting is used as it stands.</div>';
  const exw = 'r\u00b2 ' + au.r2 + ' within ' + Number(au.kb).toLocaleString() + ' kb';
  if (r2 === Number(au.r2) && kb === Number(au.kb)) return '<div style="font-size:12px;color:var(--mute)">The joint instruments of the model are clumped at ' + w + ', the same as the exposures themselves were prepared with.</div>';
  return '<div role="alert" style="font-size:12px;color:var(--warn)">The joint instruments of the model are clumped at ' + w + ', while the exposures themselves were prepared at ' + exw + '. The model is therefore built from a set selected more or less strictly than its exposures, which changes how many instruments it has. Set the two below to ' + exw + ' to follow the exposures.</div>';
}
function chkBox() {
  if (!(S.pairs || []).concat(S.revFailed || []).some((p) => isLib([].concat(p.ex)[0]))) return '';
  const o = chkOpts(), D = S.chkDraft || {}, mv = chkMv(), val = (k) => (D[k] != null ? D[k] : String(o[k]));
  // Round 125 (I-526): the joint clumping of a multivariable model follows the exposures when they were all prepared the same way.
  // The default used to be a fixed r2 of 0.001 whatever the exposures said, so a model whose exposures were downloaded at 0.01 was
  // built from a joint set clumped ten times more strictly, and nothing on the screen said so.
  const au = S.chkAuto, dflt = Object.assign({}, CHK_DEF, au ? { mv_r2: au.r2, mv_kb: au.kb } : {});
  const same = Object.keys(dflt).every((k) => k === 'mv_inst' ? o[k] === dflt[k] : Number(o[k]) === dflt[k]);
  const inp = (id, k, lab) => '<label style="display:flex;flex-direction:column;gap:4px;font-size:12px;color:var(--mute);flex:1 1 140px">' + lab + '<input id="' + id + '" class="mono" inputmode="decimal" value="' + esc(val(k)) + '" style="' + INP + '"></label>';
  const btn = (a, t) => '<button type="button" data-a="' + a + '" ' + (S.chkBusy ? 'disabled' : '') + ' style="height:36px;padding:0 14px;border-radius:10px;border:1px solid var(--' + (a === 'chk_save' ? 'accent' : 'line') + ');background:transparent;color:var(--' + (a === 'chk_save' ? 'accent' : 'text') + ');font-weight:600;font-size:13px">' + t + '</button>';
  // Round 122 (I-439): the instruments of all exposures, or of one of them only (in a mediation study: of the exposure)
  const names = {}; (S.pairs || []).concat(S.revFailed || []).filter((p) => p.mv || p.med).forEach((p) => { const ids = [].concat(p.ex), nm = [].concat(p.exNames || []); if (ids.length > 1) (p.med ? ids.slice(0, 1) : ids).forEach((x, i) => { if (isLib(x)) names[x] = nm[i] || x.slice(4); }); });
  const cur = names[val('mv_inst')] ? val('mv_inst') : 'all', one = names[cur];
  const rad = (id, t) => '<button type="button" role="radio" aria-checked="' + (cur === id) + '" data-a="chk_inst" data-v="' + esc(id) + '" style="text-align:left;padding:8px 12px;border-radius:10px;border:1px solid var(--' + (cur === id ? 'accent' : 'line') + ');background:transparent;color:var(--text);font-size:13px;font-weight:' + (cur === id ? 600 : 400) + '">' + t + '</button>';
  const inst = !mv || !Object.keys(names).length ? '' : '<div role="radiogroup" aria-label="Instruments of the multivariable model" style="display:flex;flex-direction:column;gap:6px"><div style="font-size:12px;color:var(--mute)">Instruments of the multivariable model</div>' + rad('all', 'All exposures, pooled and clumped together (default)') + Object.keys(names).map((x) => rad(x, 'Only the instruments of ' + esc(names[x]))).join('') +
    (one ? '<div style="font-size:12px;color:var(--warn)">The direct effect of ' + esc(one) + ' is the main result. The other exposures can be weakly identified, because these instruments were not chosen for them: read their conditional F on Results. ' + esc(one) + ' keeps its own clumping, so the joint clumping is not used.</div>' : '') + '</div>';
  return '<div style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px"><div style="font-weight:600">Instrument settings (optional)</div>' +
    '<div style="font-size:12px;color:var(--mute)">' + (same ? 'The defaults are used. ' : 'Changed from the defaults (MAF 0.01' + (mv ? ', all exposures pooled, joint clumping r² ' + dflt.mv_r2 + ' within ' + Number(dflt.mv_kb).toLocaleString() + ' kb' : '') + '). ') + 'Instruments with a minor allele frequency below the cut-off are left out; 0 turns the filter off.' +
    (mv ? ' By default the instruments of all exposures in a multivariable model are pooled and clumped together with the r² and window below. A joint set made from OpenGWAS downloads has no MAF filter.' : '') + ' Set them before you look at results, for example as your protocol or a paper you repeat states. They are saved with the study and written into the draft Methods.</div>' + (mv && !one ? jointNote(o, au) : '') + inst +
    '<div style="display:flex;flex-wrap:wrap;gap:10px">' + inp('chk_maf', 'maf_min', 'MAF cut-off') + (mv && !one ? inp('chk_r2', 'mv_r2', 'Joint clumping r²') + inp('chk_kb', 'mv_kb', 'Joint clumping window (kb)') : '') + '</div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:10px">' + btn('chk_save', S.chkBusy ? 'Applying…' : 'Apply and check again') + (same ? '' : btn('chk_reset', 'Use the defaults')) + '</div>' +
    (S.chkMsg ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(S.chkMsg) + '</div>' : '') +
    ((S.pairs || []).some((p) => p.folder) ? '<div style="font-size:12px;color:var(--mute)">Pairs already run keep the settings they were run with until they are run again.</div>' : '') + '</div>';
}
function chkSend(o) { if (selWait()) { S.chkMsg = 'The analysis of this study is running. The settings can be changed when it has ended, so that all pairs are analysed with the same settings.'; render(); return; } S.chkBusy = true; S.chkMsg = ''; send('check_opts_save', { opts: o }); render(); }
// Round 134 (A-359): a setting, the scale or the frequencies of a dataset changed while the pairs were still prepared or read. The answer on its way was
// made with the earlier state and was taken for the new one; it is dropped now (it carries the earlier number) and the pairs are asked for again.
function prepAgain(vals) {
  const B = ['revBusy', 'mvBusy', 'medBusy', 'oprepBusy', 'factsBusy', 'validBusy'], on = B.some((k) => S[k]); S.facts = null;
  if (vals || S.validBusy) { S.valid = null; S.validAsked = false; }   // Round 134 (A-362, A-363): asked again for the pairs that were added and for the data as they are now
  if (on) { S.selGen = S._genN = (S._genN || 0) + 1; B.forEach((k) => { S[k] = false; }); }
}
function chkApplied(m) {   // the engine's answer: the data of every pair is read again with the new settings
  S.chkBusy = false; S.chk = m.opts || S.chk; if (!m.ok) { S.chkMsg = m.msg; render(); return; }
  S.chkDraft = null; S.chkMsg = ''; const joint = (p) => (p.mv || p.med) && !p.old; let addN = 0;
  if (chkMv() && !selWait()) { const F = (S.revFailed || []).filter(joint); addN = F.length; F.forEach((p) => { delete p.revFail; }); S.pairs = (S.pairs || []).concat(F); S.revFailed = (S.revFailed || []).filter((p) => !joint(p)); S.pairs.filter(joint).forEach((p) => { p.mvReady = false; p.medReady = false; }); S.revErr = []; S.revNote = []; }
  prepAgain(addN > 0); S.feas = null; if (S.screen === 'check' || S.screen === 'methods') go('check'); else render();
}
const mvClump = (v) => (v.clump_r2 != null ? ' (r² < ' + v.clump_r2 + ' within ' + Number(v.clump_kb).toLocaleString() + ' kb)' : '');
// Round 109: power calculation of one pair (mRnd formulas, Brion 2013). N, R2xz and K come from the pair; only the effect (and beta_OLS) is asked.
function powerBox() {
  const ok = (S.facts || []).filter((x) => !x.simulated && !(x.ledger && x.ledger.mv)); if (!ok.length) return '';
  const P = S.pw = S.pw || { i: 0, effect: '', bols: '', alpha: '0.05', target: '0.8' }, x = ok[Math.min(P.i, ok.length - 1)], bin = x.scale === 'log_or', r = P.res && (P.res.ex_id == null || (P.res.ex_id === x.ex_id && P.res.out_id === x.out_id)) ? P.res : null;   // Round 137 (A-574): a power is shown only for its own pair
  const xu = unitOf(x.ex_id), unitNote = xu && !/^SD\b|standard deviation/i.test(xu) ? '<div style="font-size:12px;color:var(--mute)">' + esc(dsX(x)) + ' is measured ' + esc(unitIn(x.ex_id)) + ': the formula needs the effect per SD of the exposure, so multiply a log odds ratio or beta ' + esc(perUnit(x.ex_id)) + ' by the SD of the exposure first.</div>' : !xu && isLib(x.ex_id) ? '<div style="font-size:12px;color:var(--mute)">The unit of ' + esc(dsX(x)) + ' is not stated by its source, so this formula treats its effects as per SD of the exposure; give the unit at import to be sure.</div>' : '';   // Round 116 (I-19), Round 118 (I-65)
  const inp = (id, lab, v, hint) => '<label style="display:flex;flex-direction:column;gap:4px;font-size:12px;color:var(--mute);flex:1 1 120px">' + lab + '<input id="' + id + '" class="mono" inputmode="decimal" value="' + esc(v) + '" style="' + INP + '" placeholder="' + esc(hint || '') + '"></label>';
  return '<div style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px"><div style="font-weight:600">Statistical power (optional)</div>' +
    '<div style="font-size:12px;color:var(--mute)">Sample size, variance explained by the instruments (R' + String.fromCharCode(178) + ') and, for a binary outcome, the share of cases in the study (K) are taken from the pair. Enter the effect you want to detect. ' + (bin ? 'Formula of Burgess 2014 for logistic regression; the mRnd value (Brion et al. 2013) is given for comparison.' : 'Formulas of Brion et al. 2013 (mRnd).') + '</div>' +
    (ok.length > 1 ? '<select id="pw_i" style="' + INP + '">' + ok.map((y, i) => '<option value="' + i + '"' + (i === P.i ? ' selected' : '') + '>' + esc(dsX(y) + ' ' + String.fromCharCode(8594) + ' ' + dsY(y)) + '</option>').join('') + '</select>' : '') +
    unitNote + '<div style="display:flex;flex-wrap:wrap;gap:10px">' + inp('pw_eff', bin ? 'Odds ratio per SD of the exposure' : 'Effect (SD of outcome per SD of the exposure)', P.effect, bin ? 'for example 1.2' : 'for example 0.1') + (bin ? '' : inp('pw_bols', 'beta_OLS (optional)', P.bols, 'observational')) + inp('pw_alpha', 'alpha', P.alpha) + inp('pw_target', 'Target power', P.target) + '</div>' +
    '<div><button type="button" data-a="power" ' + (P.busy ? 'disabled' : '') + ' style="height:36px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:13px">' + (P.busy ? 'Calculating' + String.fromCharCode(8230) : 'Calculate power') + '</button></div>' +
    (P.msg ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(P.msg) + '</div>' : '') + (r ? '<div style="font-size:13px">Power ' + (r.power > 0.995 ? 'above 99' : r.power < 0.005 ? 'below 1' : Math.round(100 * r.power)) + '% ' + String.fromCharCode(183) + ' NCP ' + fx(r.ncp, 2) + (r.f != null ? ' ' + String.fromCharCode(183) + ' F ' + fx(r.f, 1) : '') + (r.n_needed != null ? ' ' + String.fromCharCode(183) + ' N for ' + Math.round(100 * r.power_target) + '% power: ' + Number(r.n_needed).toLocaleString() : '') + '<div style="font-size:12px;color:var(--mute);margin-top:4px">' + esc(r.text) + ' This sentence goes into the draft Methods.</div></div>' : '') + '</div>';
}
function checks() {
  const fc = S.facts || []; if (!fc.length) return S.factErr.length ? [[leftOutTitle(), S.factErr.join(' ') + ' ' + (leftOutN() === 1 ? 'This pair does' : 'These pairs do') + ' not run.', 'PAIR LEFT OUT']] : [];   // Round 117 (I-60)
  // Round 122 (I-434): a multivariable set has its own strength sentence; its per-exposure F values are not an instrument F of one exposure
  const sg = fc.filter((x) => !x.mv), mvf = fc.filter((x) => x.mv);
  const minI = sg.length ? Math.min.apply(null, sg.map((x) => x.instruments)) : 0, weak = sg.reduce((a, x) => a + x.n_weak, 0), meanF = sg.length ? sg.reduce((a, x) => a + x.mean_f, 0) / sg.length : 0, pal = fc.reduce((a, x) => a + x.palindromic, 0);
  const imp = fc.some((x) => !x.simulated), two = (x) => { const b = x.gpop_y || x.anc_y, A = ancEach(x); return ancKnown(b) && A.every((a) => ancKnown(a.gpop || a.anc) && (a.gpop || a.anc) === b); };   // Round 80; Round 119 (I-238): two unknown ancestries are not a match
  const led = fc.filter((x) => x.ledger).map((x) => { const l = x.ledger, c = l.clump;
    if (l.mv) { const v = l.mv, ex = [].concat(v.exposures || []), own = [].concat(v.own || []);   // Round 75d: a multivariable pair has its own ledger (was shown as "undefined")
      return dsX(x) + ' → ' + dsY(x) + ': ' + (v.main ? 'the ' + v.union + ' instruments of ' + v.main + ' only (your choice; those of the other exposures were not added)' : v.union != null ? v.union + ' candidate instruments (the union of ' + ex.map((e, i) => e + ' ' + (own[i] != null ? own[i] : '?')).join(', ') + ')' : 'the joint instruments') +
        (v.clumped != null ? ', ' + v.clumped + ' after joint clumping' + mvClump(v) : '') + (v.final != null ? ', ' + v.final + ' with every exposure and the outcome' : '') + '.' +
        // Round 116 (I-18): where joint instruments were lost or found only through a proxy, per exposure
        mvLost(v) +
        (v.found_by_proxy && [].concat(v.found_by_proxy).some((n) => n > 0) ? ' Found only through a proxy (r² of at least ' + (v.proxy_rsq || 0.8) + '): ' + ex.map((e, i) => e + ' ' + ([].concat(v.found_by_proxy)[i] || 0)).join(', ') + '.' : ''); }
    return dsX(x) + ' → ' + dsY(x) + ': ' + (c ? l.below_threshold + ' variants under P ' + fmtThr(l.threshold) + ' in the exposure file, clumped on this computer with PLINK and the 1000 Genomes ' + c.pop + ' panel (r² < ' + c.r2 + ' within ' + Number(c.kb).toLocaleString() + ' kb): ' + c.clumped + ' removed as correlated with a stronger variant, ' + c.not_in_panel + ' not in the reference panel (LD unknown, removed), ' + c.kept + ' independent instruments; then ' : (l.instruments != null && l.instruments < l.candidates ? l.candidates + ' variants in the exposure file, ' + l.instruments + ' of them under P ' + fmtThr(l.threshold) + ', ' : !(Number(l.threshold) < 1) ? l.candidates + ' variants in the exposure file (selected variants, no P threshold), ' : l.candidates + ' variants under P ' + fmtThr(l.threshold) + ' in the exposure file, ')) + l.missing_in_outcome + ' not found in the outcome' + (l.by_proxy ? ' (' + l.by_proxy + (l.by_proxy === 1 ? ' more was' : ' more were') + ' found only through a proxy variant)' : '') + (l.proxy_strand && l.proxy_strand.n > 0 ? ' (' + l.proxy_strand.n + ' of the missing had only a palindromic proxy whose strand could not be confirmed)' : '') + proxUnchk(l.proxy_strand) + proxLd(l.proxy_strand) + (l.zero_effect > 0 ? ', ' + l.zero_effect + ' left out with an exposure effect of exactly 0' : '') + ', ' + l.dropped_palindromic + ' palindromic dropped (ambiguous strand' + (l.dropped_palindromic && x.og_x && x.og_y ? '; TwoSampleMR\'s default action 2, used although OpenGWAS data are on the forward strand, as in most published analyses; Instrument review can compare action 1' : '') + '), ' + l.dropped_mismatch + ' dropped (alleles do not match), ' + l.flipped + ' had their alleles aligned to the exposure (swapped, or on the opposite strand), ' + l.kept + ' kept.' + (x.maf_text ? ' ' + x.maf_text : '') + (tiesText(l.ties) ? ' ' + tiesText(l.ties) + (l.ties.regions > 0 ? ' A sensitivity analysis with the strongest variant can be run on the Instrument review screen.' : '') : ''); });
  const out = [['Instrument strength', (!sg.length ? '' : weak === 0 ? (sg.length === 1 ? 'All variants have F above 10 (the pair has ' + minI + (minI === 1 ? ' instrument)' : ' instruments)') : 'All variants in all ' + sg.length + ' pairs have F above 10 (each pair has at least ' + minI + (minI === 1 ? ' instrument)' : ' instruments)')) + '. Mean F is ' + meanF.toFixed(1) + ', so weak-instrument bias is unlikely, unless the F statistics are inflated because the variants were selected in the same GWAS that gives their effects (winner\'s curse).' : weak + (weak === 1 ? ' variant has' : ' variants have') + ' F below 10. Weak instruments bias estimates toward the null when the samples do not overlap.') + mvStrength(mvf, sg.length > 0) + fc.filter((x) => x.f_text).map((x) => ' ' + (fc.length > 1 ? dsX(x) + ' ' + String.fromCharCode(8594) + ' ' + dsY(x) + ': ' : '') + x.f_text).join(''), weak === 0 && !mvf.some(mvWeak) ? 'PASS' : 'REVIEW']];
  if (imp) out.push(['What happened to each instrument', led.join(' '), 'PASS']);
  const lowI2 = fc.filter((x) => x.i2gx != null && isFinite(x.i2gx) && x.i2gx < 0.9 && !(x.ledger && x.ledger.mv));   // Round 109: SIMEX is added by itself for these pairs when MR-Egger is chosen
  if (lowI2.length) out.push(['Regression dilution of MR-Egger (I' + String.fromCharCode(178) + 'GX)', lowI2.map((x) => (fc.length > 1 ? dsX(x) + ' ' + String.fromCharCode(8594) + ' ' + dsY(x) + ': ' : '') + 'I' + String.fromCharCode(178) + 'GX = ' + Number(x.i2gx).toFixed(2) + ', below 0.9: ' + i2gxBias((S.overlap[ovKey(x)] || {}).answer)).join('. ') + ' (NOME violation; Bowden 2016' + (lowI2.some((x) => ['some', 'unknown'].indexOf((S.overlap[ovKey(x)] || {}).answer) >= 0) ? '; Burgess, Davies and Thompson 2016' : '') + '). If you choose MR-Egger or radial MR-Egger, MR-Egger with SIMEX correction is added for ' + (lowI2.length === 1 ? 'this pair' : 'these pairs') + ' by itself.', 'REVIEW']);
  out.push(imp ? ['Ancestry match', fc.map((x) => ancEach(x).map((a) => a.name + ' ' + ancTxt(a.anc, a.gpop, x.og_x)).join(', ') + ', ' + dsY(x) + ' ' + ancTxt(x.anc_y, x.gpop_y, x.og_y)).join('; ') + '. ' + ancEafNote(fc) + popTxt(fc), fc.every(two) && fc.every((x) => !popOf(x).some((m) => m.grade === 'continent')) ? 'PASS' : 'REVIEW'] : ['Ancestry match', 'Both traits are declared European. Ancestry is not tested for simulated traits.', 'PASS']);
  if (!imp) out.push(['Sample overlap', 'The simulated traits are independent, so there is no overlap. Real data will be checked.', 'PASS']);
  else {
    const sd = (x) => dsX(x) + ' and ' + dsY(x), info = fc.map((x) => ({ x: x, o: S.overlap[ovKey(x)] }));
    const lines = info.map((r) => { const o = r.o, u = r.x.ukb_both ? ' Both datasets include UK Biobank, so the studies probably share people.' : '';
      if (!o) return sd(r.x) + ': not answered yet.' + u;
      if (o.answer === 'none') return sd(r.x) + ': you stated that the studies do not share people.' + (r.x.ukb_both ? ' Both datasets include UK Biobank, which conflicts with that statement. Please check.' : '');
      if (o.answer === 'some') return sd(r.x) + ': you stated that the studies share people' + (o.pct != null ? ' (about ' + o.pct + '%)' : '') + '.';
      return sd(r.x) + ': you do not know.' + u; });
    const bad = info.some((r) => !r.o || r.o.answer !== 'none' || r.x.ukb_both);
    out.push(['Sample overlap', lines.join(' ') + ' Overlap cannot be calculated from summary statistics, so this is your own statement and the draft text reports it as one. Overlap biases a two-sample estimate toward the observational association, more so with weaker instruments.', bad ? 'REVIEW' : 'PASS', 'ovl_open', info.every((r) => r.o) ? 'Change answer' : 'Answer now']);
  }
  const mvoR = imp ? mvoRow() : null; if (mvoR) out.push(mvoR);   // Round 116 (I-1, I-2)
  const valR = valRow(); if (valR) out.unshift(valR);   // Round 116 (I-23)
  const lorN = fc.filter((x) => x.scale === 'log_or' || x.scale === 'or').length;   // Round 31: say log odds ratio when the outcome is binary
  // Round 116 (I-36): each pair says its own scale and the unit of its exposure
  const uLine = (x) => dsX(x) + ' \u2192 ' + dsY(x) + ': ' + (x.scale === 'log_or' || x.scale === 'or' ? 'log odds ratio of the outcome' : 'change in the outcome (beta)') + ' ' + (Array.isArray(x.ex_id) || /\|/.test(String(x.ex_id)) ? 'per unit of each exposure' : x.scale_x === 'log_or' ? 'per unit of the log odds of the exposure' : perUnit(x.ex_id) + ' of the exposure');
  out.push(['Units', fc.map(uLine).join('; ') + '.' + (lorN ? ' For a binary outcome the odds ratio is the exponential of the log odds ratio.' : '') + (fc.some((x) => x.scale_x !== 'log_or' && !Array.isArray(x.ex_id) && !/\|/.test(String(x.ex_id)) && !unitOf(x.ex_id)) ? ' "per unit" means the source does not state the unit of the exposure: give it, or say what the effects are per, in Notes for the report on Publish.' : ''),
    fc.some((x) => !x.simulated && x.scale_x !== 'log_or' && !Array.isArray(x.ex_id) && !/\|/.test(String(x.ex_id)) && !unitOf(x.ex_id)) ? 'REVIEW' : 'PASS']);   // Round 119 (I-280): an unstated unit is for review, not a pass
  // Round 95: a binary exposure (for example the reverse direction of a bidirectional study) is read per unit of its log odds
  const binN = (x) => [].concat(x.bin_names || []), binX = fc.filter((x) => x.scale_x === 'log_or' || binN(x).length);   // Round 134 (A-211): also the binary exposures of a multivariable set
  if (binX.length) out.push(['Binary exposure', Array.from(new Set(binX.reduce((a, x) => a.concat(binN(x).length ? binN(x) : [dsX(x)]), []))).join(', ') + (binX.length === 1 && binN(binX[0]).length < 2 ? ' is a binary exposure' : ' are binary exposures') + ': the estimate is the change in the outcome per unit increase in the log odds of the exposure (multiply by 0.693 for a doubling of its odds). It reflects the effect of the liability to the trait, not of having it, so read it with care [Burgess and Labrecque 2018].', 'REVIEW']);
  const fwd = fc.filter((x) => (x.ledger || {}).strand === 'forward'), fwdKept = fwd.reduce((a, x) => a + ((x.ledger || {}).kept_palindromic || 0), 0);   // Round 26
  const amb = imp && fwd.length ? ['Ambiguous variants', fwdKept + ' palindromic variant' + (fwdKept === 1 ? ' (A/T or C/G) was' : 's (A/T or C/G) were') + ' kept because both files' + (fwd.length < fc.length ? ' of ' + fwd.length + ' pair' + (fwd.length === 1 ? '' : 's') : '') + (fwd.every((x) => x.og_x && x.og_y) ? ' come from OpenGWAS, which harmonises its files to the forward strand of the reference genome. It is reported as a limitation.' : ' are declared to be on the forward strand. This is your statement and is not checked; it is reported as a limitation.'), fwdKept && !fwd.every((x) => x.og_x && x.og_y) ? 'REVIEW' : 'PASS']   // Round 100: OpenGWAS files
    : imp ? palRow(fc, pal) : ['Ambiguous variants', pal + ' palindromic variant' + (pal === 1 ? '' : 's') + ' found. Allele frequency is used to resolve them when real data are loaded.', 'PASS'];
  // Round 119 (I-228): the palindromic variants were told three times (this card, What happened to the variants, the instrument card).
  // One card now: what happened to them, pair by pair, then only what this card adds (why they could be kept, or what to do); the table
  // button when there is no other action. The instrument card keeps only the count, as one step of the instruments' path.
  if (imp && fwd.length && fwdKept > 0) amb.advice = amb[1].replace(/^[0-9]+ palindromic variants? \(A\/T or C\/G\) (was|were) kept /, (m, v) => (v === 'was' ? 'It was' : 'They were') + ' kept ');
  const vr = imp ? variantsRow(fc) : null;
  if (vr) { amb[1] = vr[1] + (amb.advice ? ' ' + amb.advice : ''); if (!amb[3]) { amb[3] = vr[3]; amb[4] = vr[4]; } }
  out.push(amb);
  if (imp) { const pr = proxyRow(fc); if (pr) out.push(pr); }   // Round 119 (I-127A)
  const eafRow = eafCheckRow(fc); if (eafRow) out.push(eafRow);   // Round 33
  out.push(steigerCheckRow());
  if (S.factErr.length) out.unshift([leftOutTitle(), S.factErr.join(' ') + ' ' + (leftOutN() === 1 ? 'This pair does' : 'These pairs do') + ' not run; the other pairs continue.', 'PAIR LEFT OUT']);   // Round 31: also when other pairs pass; Round 117 (I-60): not an item to review
  if ((S.revNote || []).length) out.push(['Prepared from OpenGWAS', (S.revNote.some((n) => /downloaded/.test(n)) ? 'Data the study needs was downloaded with the settings of your own downloads. ' : '') + S.revNote.join(' '), 'PASS']);   // Round 88: the download sentence only when something was downloaded   // Round 72c
  return out;
}
// Round 78: no OpenGWAS token (said before preparing data from OpenGWAS) and reverse pairs that could not be prepared (with Try again)
function outUnprepared() { return (S.pairs || []).filter((p) => !p.rev && !p.mv && !p.med && !p.outReady && isLib(p.ex) && isLib(p.out)); }
function prepFailOut() { S.revFailed = (S.revFailed || []).concat((S.pairs || []).filter((p) => p.revFail)); S.pairs = (S.pairs || []).filter((p) => !p.revFail); if (!S.pairs.length) liveEnd('check'); }
const tokenMissing = () => !(S.ogw && S.ogw.token && S.ogw.token.set) && !(S.ogw && S.ogw.offline);
// Round 118 (I-96): the token is asked on the Data step, before any OpenGWAS work starts, with the reason it is asked again
function tokenAsk() { return '<div role="alert" style="display:flex;flex-direction:column;gap:10px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn)"><span class="mono" style="font-size:11px;color:var(--warn)">OPENGWAS TOKEN NEEDED</span><span style="font-size:13px">Some chosen data still has to be downloaded from OpenGWAS, which needs your access token. ' + (S.ogw && S.ogw.token && S.ogw.token.entered ? 'MR Studio does not save it unless you ask it to remember it, so it was cleared when MR Studio closed.' : 'The token is free: create it at api.opengwas.io.') + '</span>' + ogwTokenCtl() + '</div>'; }
function tokenNote() { return '<div role="alert" style="display:flex;flex-wrap:wrap;gap:12px;align-items:center;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn)"><span class="mono" style="font-size:11px;color:var(--warn)">NO OPENGWAS TOKEN</span><span style="flex:1 1 320px;font-size:13px">No OpenGWAS access token is set. Data that is not yet in your Data library cannot be downloaded, so this step will stop with a message. The token is free: create it at api.opengwas.io, then paste it in Settings, under OpenGWAS access token.</span>' + cta('Open Settings', 'go_settings', '', 'height:40px;padding:0 18px') + '</div>'; }
function revFailNote() {
  const F = S.revFailed || []; if (!F.length) return '';
  const tok = F.some((p) => /access token/i.test(p.revFail || ''));
  return '<div role="alert" style="display:flex;flex-direction:column;gap:10px;padding:16px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn)"><span class="mono" style="font-size:11px;color:var(--warn)">DATA NOT PREPARED</span>' +
    F.map((p) => '<div style="font-size:13px"><b>' + esc(p.exName + ' → ' + p.outName) + '</b>: ' + esc(p.revFail) + '</div>').join('') +
    '<div style="font-size:13px;color:var(--mute)">' + (F.length === 1 ? 'This pair is' : 'These pairs are') + ' left out of the study until the data is prepared, so nothing runs on the wrong data; any other pairs can continue. ' + (tok ? 'Paste your OpenGWAS access token in Settings, come back to this screen and choose Try again.' : F.every((p) => p.old) ? 'To include ' + (F.length === 1 ? 'it' : 'them') + ', choose the datasets again on the Data step.' : 'Fix the problem and choose Try again.') + (F.some((p) => p.folder) ? ' Results that were saved for ' + F.filter((p) => p.folder).map((p) => esc(p.exName + ' → ' + p.outName)).join(', ') + ' are not deleted: they are shown again when the data is prepared (Try again). A new run without this data takes the pair out of the study.' : '') + '</div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:10px">' + (tok ? cta('Open Settings', 'go_settings', '', 'height:40px;padding:0 18px') : '') + (F.every((p) => p.old) ? '' : cta('Try again', 'rev_retry', '', 'height:40px;padding:0 18px')) + '</div></div>';
}
// Round 116 (I-26): the real reason each palindromic variant was dropped, per pair, and the option to take the exposure's missing allele
// frequencies from the 1000 Genomes panel (off by default; the choice is kept in the dataset's recipe and reported).
// Round 117 (I-50): the direction of the MR-Egger bias when I\u00b2GX is low, by the sample overlap answer; the same sentence as i2gx_bias_text in R
// Round 117 (I-52): the standard publication set, one list for the button and for the text under it, by study kind
const PRESET_NAMES = { ivw_mre: 'IVW', egger: 'MR-Egger', wm: 'weighted median', mode: 'weighted mode', smode: 'simple mode', mvivw: 'MVMR-IVW', mvegger: 'MVMR-Egger', mvmedian: 'MVMR median' };
const PRESET_UNI = ['ivw_mre', 'egger', 'wm', 'mode', 'smode'], PRESET_MV = ['mvivw', 'mvegger', 'mvmedian'];
function presetSet(kind) { return kind === 'multi' ? PRESET_MV.slice() : kind === 'mediation' ? PRESET_UNI.concat(PRESET_MV) : PRESET_UNI.slice(); }
function presetText(kind) { const nm = (ids) => { const n = ids.map((i) => PRESET_NAMES[i]); return n.length < 3 ? n.join(' and ') : n.slice(0, -1).join(', ') + ' and ' + n[n.length - 1]; };
  const uni = nm(PRESET_UNI).replace(/^IVW/, 'IVW with the direction test and leave-one-out');
  if (kind === 'multi') return nm(PRESET_MV) + '. Other multivariable methods can be added by hand.';
  if (kind === 'mediation') return uni + ' for each single step; ' + nm(PRESET_MV) + ' for the direct effects (mediation needs IVW and MVMR-IVW). MR-PRESSO, radial MR and MR-Lasso can be added by hand.';
  return uni + ': each rests on a different assumption about pleiotropy. MR-PRESSO, radial MR and MR-Lasso can be added by hand.'; }
// Round 117 (I-53): the Results header says what the Method agreement card says: with a null IVW (CI includes 0) how many methods also
// show no clear effect; otherwise how many agree with IVW on direction. Never a direction claim the estimates do not support.
// Round 119 (I-327): counted over the OTHER methods (IVW against itself said 7 of 7), and the sign is kept apart from precision: how many
// of them have a confidence interval that excludes 0. Agreement in sign alone does not show that heterogeneity leaves the conclusion unchanged.
function agreeText(nullIv, same, n, sig) {
  if (n < 1) return 'only one method was run'; const m = n === 1 ? 'the other method' : (same === n ? 'all ' + n + ' other methods' : same + ' of ' + n + ' other methods');
  if (nullIv) return m + (n === 1 ? (same ? ' also shows' : ' does not show') : ' also show') + ' no clear effect (confidence interval includes 0)';
  return m + (n === 1 ? (same ? ' has' : ' does not have') : ' have') + ' the same sign as IVW' + (sig != null ? ', ' + sig + ' of ' + n + ' with a confidence interval that excludes 0' : ''); }
// Round 119 (I-328): the primary model in words, next to the estimate
// Round 134 (A-110): by the setting ivw_model of the pair; it always said random effects
const IVW_TXT = { mre_floor: 'IVW, multiplicative random effects', mre: 'IVW, multiplicative random effects without the fixed-effect floor', fixed: 'IVW, fixed effect' };
const modelTxt = (m, pay) => m === 'ivw_mre' ? IVW_TXT[((pay || {}).settings || {}).ivw_model || 'mre_floor'] || 'IVW' : MSHORT(m);
function i2gxBias(a) {
  if (a === 'some' || a === 'unknown') return 'the MR-Egger estimate is diluted toward the null by the uncertainty in the variant-exposure associations and, because the GWAS may share participants, also pulled toward the observational association between exposure and outcome, in proportion to the share of participants in both (a few shared cohorts are close to no overlap)';
  if (a === 'all' || a === 'full' || a === 'one_sample') return 'the GWAS share their participants, so the MR-Egger estimate is pulled toward the observational association between exposure and outcome by the uncertainty in the variant-exposure associations';
  return 'the MR-Egger estimate is diluted toward the null by the uncertainty in the variant-exposure associations';
}
// Round 119 (I-126a): the checks that could not be run are always counted and named in the summary, also when there are items to review
function nbSummary(C6) { const g = {}; C6.filter((c) => c[2] === 'NOT BUILT' || c[2] === 'NOT RUN' || c[2] === 'NOT CHECKED').forEach((c) => { (g[c[2]] = g[c[2]] || []).push(String(c[0]).replace(/<[^>]*>/g, '')); });
  return Object.keys(g).map((k) => g[k].length + ' ' + k.toLowerCase() + ': ' + g[k].join(', ')).join('. ') + '.'; }
// Round 119 (I-288): every left-out message starts with its pair, so pairs with the same reason are not merged into one
// Round 117 (I-60): the card of pairs whose data could not be prepared names them ("Pair left out: eGFR -> BMI"); it is not an item to review
// Round 136 (A-556): pairs with the same reason share one sentence, so the pairs are counted on their own
function leftOutN() { const e = S.factErr || []; return e.length ? Math.max(e.length, e.n || 0) : 0; }
function leftOutTitle() { const nm = (S.factErr || []).map((e) => { const m = /^(.+?) (?:->|→) (.+?): /.exec(String(e)); return m ? m[1] + ' ' + String.fromCharCode(8594) + ' ' + m[2] : null; }).filter(Boolean);
  const n = Math.max((S.factErr || []).length, (S.factErr || []).n || 0); return n === 1 ? 'Pair left out' + (nm.length ? ': ' + nm[0] : '') : n + ' pairs left out' + (nm.length ? ': ' + nm.join('; ') : ''); }
// Round 122 (I-434): the strength of a multivariable set on the Check screen: the mean F of each exposure at the joint instruments.
// The conditional F, which decides, is calculated by MVMR-IVW and shown on Results.
// Round 129 (A-014): proxies whose own alleles could not be looked up, so nothing says whether one is palindromic
// Round 134 (A-171): proxies come from European LD; for another ancestry they are checked in its own panel
function proxLd(o) { const L = o && o.ld; if (!L) return ''; return !L.checked ? ' (OpenGWAS finds proxies with European LD only, and ' + (L.pop && L.failed ? 'PLINK could not read the 1000 Genomes ' + L.pop + ' panel' : L.pop ? 'the 1000 Genomes ' + L.pop + ' panel is not installed' : 'the ancestry of this dataset is mixed, not stated or without a panel of its own') + ', so ' + L.of + (L.of === 1 ? ' proxy' : ' proxies') + ' could not be checked for this ancestry' + (L.pop ? (L.failed ? '; check the panel in Settings' : '; install it in Settings to check') : '') + ')' : L.n > 0 ? ' (' + L.n + ' left out: OpenGWAS finds proxies with European LD only, and in the 1000 Genomes ' + L.pop + ' panel the r\u00b2 of the proxy is below ' + L.rsq + ' or not known: ' + [].concat(L.ids || []).join(', ') + ')' : ''; }
function proxUnchk(o) { return o && o.unchecked > 0 ? ' (' + o.unchecked + ' found through a proxy that could not be checked for being palindromic, because ' + (o.checked ? 'the proxy is not in the LD reference panel' : 'the LD reference panel is not installed; install it in Settings to check') + ')' : ''; }
function mvWeak(x) { return x.n_weak > 0 || [].concat(x.mean_f_each || []).some((f) => f < 10); }
function mvStrength(m, more) {
  return m.map((x) => { const f = [].concat(x.mean_f_each || []), ex = [].concat(x.exposures || []);
    return (more ? ' ' : '') + 'Multivariable set (' + x.instruments + ' joint instruments): mean F at the joint instruments ' + f.map((v, i) => (ex[i] || 'exposure ' + (i + 1)) + ' ' + Number(v).toFixed(1)).join(', ') + '. ' +
      (x.n_weak ? x.n_weak + (x.n_weak === 1 ? ' variant has' : ' variants have') + ' F below 10 for every exposure. ' : 'Every variant has F of at least 10 for one or more of the exposures. ') +
      'The conditional F of each exposure, which shows weak instruments in a multivariable model, is calculated in the run and shown on Results.'; }).join('') ; }
// Round 122 (I-437): joint instruments that were not found, and those left out at alignment, for each exposure and the outcome (sets
// prepared before hold only one count, which mixed the two)
function mvLost(v) {
  if (!v.missing_by_exposure) return '';
  const list = (o, y) => Object.keys(o).map((k) => k + ' ' + o[k]).concat(y == null ? [] : ['the outcome ' + y]).join(', ');
  if (!v.left_out_by_exposure) return ' Not found, or left out because the strand is not clear: ' + list(v.missing_by_exposure) + '.';
  return ' Not found' + (v.exposure_proxies ? ' even through a proxy' : '') + ': ' + list(v.missing_by_exposure, v.missing_outcome) + '. Left out at alignment (palindromic with an unclear strand, other alleles, or no usable standard error): ' + list(v.left_out_by_exposure, v.left_out_outcome) + '.' +
    (v.proxy_strand && Object.keys(v.proxy_strand).some((k) => v.proxy_strand[k].n > 0) ? ' Palindromic proxies left out, strand not confirmed: ' + Object.keys(v.proxy_strand).filter((k) => v.proxy_strand[k].n > 0).map((k) => k + ' ' + v.proxy_strand[k].n).join(', ') + '.' : '') +
    Object.keys(v.proxy_strand || {}).map((k) => { const t = proxUnchk(v.proxy_strand[k]) + proxLd(v.proxy_strand[k]); return t ? ' ' + k + ': ' + t.slice(2, -1).replace(/\) \(/g, '; ') + '.' : ''; }).join('');
}
// Round 123 (I-493): the action of a check card; while panel frequencies are being filled in, the button says so and cannot be pressed again
function checkBtn(k) {
  const busy = k[3] === 'eaf_panel' && !!S.eafBusy;
  return '<button type="button" data-a="' + k[3] + '"' + (k[5] ? ' data-v="' + esc(k[5]) + '"' : '') + (busy ? ' disabled aria-busy="true"' : '') + ' style="flex:none;height:36px;padding:0 14px;margin-top:8px;border-radius:10px;border:1px solid var(--line);background:transparent;color:' + (busy ? 'var(--mute)' : 'var(--text)') + ';font-weight:550;font-size:13px">' + (busy ? 'Filling in panel frequencies...' : k[4]) + '</button>';
}
function palRow(fc, pal) {
  const sum = (k) => fc.reduce((a, x) => a + ((x.ledger || {})[k] || 0), 0), drop = sum('dropped_palindromic'), nx = sum('pal_no_eaf_x'), ny = sum('pal_no_eaf_y'), nm = sum('pal_maf');
  const kept = fc.reduce((a, x) => a + x.instruments, 0), noEaf = Array.from(new Set(fc.filter((x) => (x.ledger || {}).eaf_x_missing && !(x.ledger || {}).eaf_x_panel && !(x.ledger || {}).eaf_x_nopop && x.ex_id && String(x.ex_id).indexOf('lib:') === 0).map((x) => String(x.ex_id).slice(4))));
  // Round 122 (I-436): an OpenGWAS outcome without frequencies too (Kunkle 2019 lost 49 of 316 instruments of education)
  const noY = Array.from(new Set(fc.filter((x) => { const l = x.ledger || {}; return l.pal_no_eaf_y && l.eaf_y_missing && !l.eaf_y_panel && !l.eaf_y_nopop && x.out_id && String(x.out_id).indexOf('lib:') === 0; }).map((x) => String(x.out_id).slice(4))));
  // Round 123 (I-494): panel frequencies need one of the five 1000 Genomes ancestries; without it the button could only fail, so the reason is given instead
  const noPop = Array.from(new Set(fc.reduce((a, x) => { const l = x.ledger || {}; return a.concat(l.pal_no_eaf_x && l.eaf_x_missing && !l.eaf_x_panel && l.eaf_x_nopop ? [String(x.ex_id || '').replace(/^lib:/, '')] : [], l.pal_no_eaf_y && l.eaf_y_missing && !l.eaf_y_panel && l.eaf_y_nopop ? [String(x.out_id || '').replace(/^lib:/, '')] : []); }, []))).filter(Boolean);
  const popText = noPop.length ? 'Panel frequencies cannot be used for ' + noPop.join(', ') + ', because ' + (noPop.length === 1 ? 'its ancestry is' : 'their ancestries are') + ' not recorded as one of the five 1000 Genomes ancestries.' : '';
  const yText = ny && noY.length ? 'Dropping them for missing outcome frequencies costs ' + ny + (ny === 1 ? ' instrument.' : ' instruments.') + ' You can take the missing frequencies of ' + noY.join(', ') + ' from the 1000 Genomes panel of its ancestry, matched by rsID and alleles; the choice covers every lookup of this outcome and is reported.' : '';
  const parts = [];
  // Round 117 (I-49): singular and plural follow each count
  if (nx) parts.push(nx + ' because the exposure has no allele frequencies, so ' + (nx === 1 ? 'its' : 'their') + ' strand cannot be told (TwoSampleMR harmonisation, action 2)');
  if (ny) parts.push(ny + ' because the outcome has no allele frequency for ' + (ny === 1 ? 'it' : 'them'));
  if (nm) parts.push(nm + ' because ' + (nm === 1 ? 'its' : 'their') + ' allele frequency is too close to 50% (minor allele frequency above 0.42) to tell the strand');
  const txt = pal + ' palindromic variant' + (pal === 1 ? ' (A/T or C/G) is' : 's (A/T or C/G) are') + ' among the ' + kept + ' kept. ' + (!drop && fc.some((x) => x.mv) ? 'In a multivariable set they are aligned by allele frequency; one whose strand cannot be told is left out (see What happened to each instrument).' : drop ? drop + (drop === 1 ? ' was' : ' were') + ' dropped: ' + parts.join('; ') + '.' : 'None was dropped.') +
    (nx && noEaf.length ? ' That costs ' + nx + (nx === 1 ? ' instrument.' : ' instruments.') + ' You can take the missing frequencies of ' + noEaf.join(', ') + ' from the 1000 Genomes panel of its ancestry, matched by rsID and alleles; the choice is reported.' : '') + (yText ? ' ' + yText : '') + (popText ? ' ' + popText : '');
  const fill = (nx && noEaf[0]) || (yText && noY[0]) || null;
  const r = ['Ambiguous variants', txt, nx || yText || popText ? 'REVIEW' : 'PASS', fill ? 'eaf_panel' : null, fill ? 'Use panel frequencies for ' + fill : null, fill];
  r.advice = nx && noEaf.length ? 'Dropping them for missing exposure frequencies costs ' + nx + (nx === 1 ? ' instrument.' : ' instruments.') + ' You can take the missing frequencies of ' + noEaf.join(', ') + ' from the 1000 Genomes panel of its ancestry, matched by rsID and alleles; the choice is reported.' : '';   // Round 119 (I-228)
  if (yText) r.advice = (r.advice ? r.advice + ' ' : '') + yText;
  if (popText) r.advice = (r.advice ? r.advice + ' ' : '') + popText;
  return r;
}
function vCheck() {
  // Round 72e: while data is prepared from OpenGWAS or checked, say so (it showed "0 of 0 passed. Everything is in order")
  if (S.factsBusy || (!S.facts && (S.pairs || []).length)) {
    const what = S.mvBusy ? 'Preparing the multivariable data on OpenGWAS: the joint instruments of the exposures, and every exposure and the outcome looked up at them. This can take a few minutes.'
      : S.medBusy ? 'Preparing the mediation data on OpenGWAS: each mediator as an outcome of the exposure and as its own instruments, and the multivariable sets. This can take a few minutes.'
      : S.revBusy ? 'Preparing the reverse direction on OpenGWAS: each outcome as an exposure, and each exposure looked up at its instruments.'
      : 'Checking the data and the instruments of every pair.';
    return frame('study', 'check', '<header style="max-width:680px">' + eyebrow('STEP 3 OF 7 · CHECK') + h1('Check the data before choosing methods') + '</header>' +
      ((S.revBusy || S.mvBusy || S.medBusy) && tokenMissing() ? tokenNote() : '') + vLive(what, undefined, false, 'check'));
  }
  if (!(S.pairs || []).length && (S.revFailed || []).length) return frame('study', 'check', '<header style="max-width:680px">' + eyebrow('STEP 3 OF 7 · CHECK') + h1('Check the data before choosing methods') + '</header>' + revFailNote() + chkBox());   // Round 78: nothing left to check
  const none = !!S.facts && !S.facts.length && S.factErr.length > 0;   // Round 31: every pair failed the data check
  const C6 = checks(), passed = C6.filter((c) => c[2] === 'PASS').length, rev = C6.filter((c) => c[2] === 'REVIEW').length, nb = C6.filter((c) => c[2] === 'NOT BUILT' || c[2] === 'NOT RUN' || c[2] === 'NOT CHECKED').length, lo = leftOutN();   // Round 117 (I-60): pairs left out, counted apart
  const items = C6.map((k) => { const w = k[2] === 'REVIEW' || k[2] === 'PAIR LEFT OUT', nbk = k[2] === 'NOT BUILT' || k[2] === 'NOT RUN' || k[2] === 'NOT CHECKED';
    return '<div style="display:flex;gap:16px;align-items:flex-start;box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid ' + (w ? 'var(--warn)' : 'var(--line)') + '"><span style="flex:none;margin-top:6px;width:10px;height:10px;border-radius:50%;background:' + (w ? 'var(--warn)' : (nbk ? 'transparent' : 'var(--accent)')) + ';border:' + (nbk ? '2px solid var(--mute)' : 'none') + ';box-sizing:border-box"></span><div style="flex-grow:1;min-width:0"><div style="font-weight:600">' + k[0] + '</div><div style="color:var(--mute);margin-top:2px">' + (k[6] || esc(k[1])) + '</div>' + (k[3] ? checkBtn(k) : '') + '</div><span class="mono" style="flex:none;font-size:11px;color:' + (w ? 'var(--warn)' : (nbk ? 'var(--mute)' : 'var(--accent)')) + '">' + k[2] + '</span></div>'; }).join('');
  const main = '<header style="max-width:680px">' + eyebrow('STEP 3 OF 7 · CHECK') + h1('Check the data before choosing methods') + sub('The app looked at your data and instruments for problems that could mislead the result. Anything unusual comes with a suggested fix. What it finds here decides which methods can run on the next step.') + '</header>' +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><section style="flex:999 1 520px;min-width:0;display:flex;flex-direction:column;gap:10px">' + eafExchanged(S.facts || []) + items + chkBox() + powerBox() + '</section>' +
    '<aside style="flex:1 1 260px;min-width:240px;max-width:320px;box-sizing:border-box;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Result of the check</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + passed + '</span><span style="color:var(--mute)">of ' + C6.length + ' passed</span></div><div style="margin-top:6px;color:' + (rev || lo ? 'var(--warn)' : 'var(--accent)') + '">' + (lo ? lo + (lo === 1 ? ' pair left out. ' : ' pairs left out. ') : '') + (rev ? rev + (rev === 1 ? ' item' : ' items') + ' to review.' : lo ? 'Nothing else to review.' : (nb ? 'Everything that can be tested is in order.' : 'Everything is in order.')) + '</div>' + (nb ? '<div style="margin-top:4px;font-size:13px;color:var(--mute)">' + esc(nbSummary(C6)) + '</div>' : '') + '</div>' +
    (none ? '<div role="alert" style="font-size:12px;color:var(--warn);padding:12px;border-radius:12px;background:var(--panel2)">No pair can run yet. Fix the problem on the Data step: the next steps need at least one pair that passes.</div>' + cta('Back to data', 'nav', 'data')
      : '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">' + checkGate() + '</div>' +
    cta('Continue to methods' + svg(IC.arrow, 16, 2.2), 'c_next')) + '</aside></div>' + demoNote();
  const L = S.lives.check, lsum = L && !L.open && L.lines.length ? '<details style="box-sizing:border-box;padding:14px 18px;border-radius:14px;background:var(--panel2);font-size:13px"><summary style="cursor:pointer;font-weight:550">What the app did in the background (' + L.lines.length + ' step' + (L.lines.length === 1 ? '' : 's') + ', ' + mmss((L.end || Date.now()) - L.t0) + ')</summary><ol style="margin:10px 0 0;padding-left:20px;display:flex;flex-direction:column;gap:8px">' +
    L.lines.map((x) => '<li>' + esc(x.msg) + (x.why ? '<div style="font-size:12px;color:var(--mute)">' + esc(x.why) + '</div>' : '') + '</li>').join('') + '</ol></details>' : '';
  if (!S.mvoAsked && mvoPairs().length) setTimeout(mvoAsk, 0);
  if (!S.validAsked && S.facts) setTimeout(valAsk, 0);   // Round 116 (I-23)   // Round 116: the answers and whether the complete GWAS are there
  return frame('study', 'check', revFailNote() + main + popBar() + manhBlock() + vScreenCheck() + lsum) + vOverlap() + vMvo() + vVal() + vPal();
}
function vOverlap() {
  const d = S.ovl; if (!d) return '';
  const opts = [['none', 'No, different cohorts'], ['some', 'Yes, some people are in both'], ['unknown', 'I do not know']];
  const inp = 'box-sizing:border-box;width:100%;height:40px;padding:0 12px;border-radius:10px;background:var(--panel);color:var(--text);border:1px solid var(--line)';
  const blocks = d.items.map((it, i) => '<div style="display:flex;flex-direction:column;gap:12px;padding:16px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><div style="font-weight:600">' + esc(it.name) + '</div>' +
    '<div role="group" aria-label="Do the studies share people? ' + esc(it.name) + '" style="display:flex;flex-wrap:wrap;gap:8px">' + opts.map((o) => { const on = o[0] === it.answer; return '<button type="button" data-a="ovl_ans" data-v="' + i + '|' + o[0] + '" aria-pressed="' + on + '" style="padding:8px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + o[1] + '</button>'; }).join('') + '</div>' +
    (it.answer === 'some' ? '<div><label for="ovl_pct_' + i + '" style="display:block;font-size:12px;color:var(--mute);margin-bottom:6px">About what share of the people is in both studies? Percent, optional</label><input id="ovl_pct_' + i + '" class="mono" inputmode="decimal" value="' + esc(it.pct) + '" style="' + inp + '"></div>' : '') +
    '<div><label for="ovl_note_' + i + '" style="display:block;font-size:12px;color:var(--mute);margin-bottom:6px">Which cohorts are involved? Optional, it goes into your draft text</label><input id="ovl_note_' + i + '" maxlength="500" value="' + esc(it.note) + '" style="' + inp + '"></div></div>').join('');
  const bad = d.items.some((it) => it.answer === 'some' && String(it.pct).trim() !== '' && !(numIn(it.pct) >= 0 && numIn(it.pct) <= 100));
  return '<div class="modal-bg" data-a="ovl_close_bg"><div role="dialog" aria-modal="true" aria-label="Sample overlap" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:18px"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">SAMPLE OVERLAP</div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">Do the two studies share people?</div></div>' +
    '<div style="color:var(--mute)">The app cannot work this out from summary statistics, so it asks you. Check the two cohorts, for example whether both include UK Biobank. Your answer is saved with the study and written into the limitations of your draft text as your statement.</div>' + blocks +
    (bad ? '<div style="color:var(--warn);font-size:13px">The share must be a number from 0 to 100.</div>' : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:flex-end;position:sticky;bottom:-28px;padding:12px 0 0;margin-top:-4px;background:var(--panel)"><button type="button" data-a="ovl_close" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">Cancel</button><button type="button" class="cta" data-a="ovl_save" ' + (bad ? 'disabled' : '') + ' style="height:44px;padding:0 22px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px">Save answer</button></div></div></div>';
}
// Round 116 (I-1, I-2): overlap between the exposure studies of a multivariable model (MVMR and the mediation direct/joint steps).
// Every pair of exposures must be answered: "No, different cohorts" (correlation 0) or "Yes, some people are in both" (the
// correlation is calculated from the complete GWAS of both: LDSC cross-trait intercept, else null-variant z-scores).
function mvoName(id) { return ((((S.cat && S.cat.exposures) || []).find((x) => x.id === id) || {}).name) || String(id).replace(/^lib:/, ''); }
// Round 134 (A-302): a correlation typed but not saved was lost without a word when the window was closed with Enter, Done or Escape. It is now
// saved first and the window stays open to show it; text that is not a correlation is named once, and the next Done closes the window.
function mvoLeft() { return mvoPairs().map((pr) => { const e = (S.mvov || {})[pr.k] || {}, ri = document.getElementById('mvo_r_' + pr.k), rn = document.getElementById('mvo_rn_' + pr.k); if (e.answer !== 'known' || !ri) return null;
    const x = ri.value.trim(), r = numIn(x), ok = isFinite(r) && Math.abs(r) < 1, had = e.r != null, note = rn ? rn.value : '', src = String(e.r_source || '').replace(/^known value entered by the analyst ?\(?|\)$/g, '');
    if (x === '' ? !had : (had && r === Number(e.r) && note.trim() === src.trim())) return null; if (!ok && (S.mvoMsg || {})[pr.k]) return null; return { pr: pr, r: r, ok: ok, note: note, x: ri.value }; }).filter(Boolean); }
function mvoKeep(k, x) { S.mvoTyped = Object.assign({}, S.mvoTyped || {}); if (x) S.mvoTyped[k] = { r: x.x, n: x.note }; else delete S.mvoTyped[k]; }   // Round 134 (A-320): the refused text is drawn again, not the saved one
function mvoDone() { const L = mvoLeft(); if (!L.length) { S.mvoOpen = false; S.mvoTyped = {}; S.mvoMsg = {}; render(); return; }
  L.forEach((x) => { const m = Object.assign({}, S.mvoMsg || {}); if (x.ok) delete m[x.pr.k]; else m[x.pr.k] = 'Type the correlation as a number between -1 and 1.'; S.mvoMsg = m; mvoKeep(x.pr.k, x.ok ? null : x); });
  const it = L.filter((x) => x.ok).map((x) => ({ a: x.pr.a, b: x.pr.b, answer: 'known', r: x.r, r_note: x.note, note: S.mvoNote || '' })); if (it.length) send('mv_overlap_save', { items: it, pairs: mvoPairs().map((x) => [x.a, x.b]) }); render(); }
function mvoPairs() { const seen = {}, out = []; (S.pairs || []).filter((p) => p.mv && !p.rev).forEach((p) => { const ids = [].concat(p.ex);
  for (let i = 0; i < ids.length; i++) for (let j = i + 1; j < ids.length; j++) { const ab = [ids[i], ids[j]].sort(), k = ab.join(' & '); if (!seen[k]) { seen[k] = 1; out.push({ k: k, a: ab[0], b: ab[1] }); } } }); return out; }
function mvoHand(pr) { for (const p of (S.pairs || []).filter((q) => q.mv)) { const ids = [].concat(p.ex), i = ids.indexOf(pr.a), j = ids.indexOf(pr.b); if (i < 0 || j < 0) continue;
  const v = Number((S.params || {})['mv_r_' + (Math.min(i, j) + 1) + '_' + (Math.max(i, j) + 1)]); if (isFinite(v) && v !== 0) return v; } return null; }
function mvoState(pr) { const e = (S.mvov || {})[pr.k]; if (!e) return 'ask'; if (e.answer === 'none' || e.answer === 'zero') return 'done'; return e.r != null && isFinite(Number(e.r)) ? 'done' : 'need'; }
function mvoReady() { return mvoPairs().every((pr) => { const st = mvoState(pr); return st === 'done' || (st === 'need' && mvoHand(pr) != null); }); }
function mvoLine(pr) { const e = (S.mvov || {})[pr.k], nm = mvoName(pr.a) + ' and ' + mvoName(pr.b), h = mvoHand(pr);
  if (!e) return nm + ': not answered yet' + (h != null ? ' (this study used r = ' + h + ' entered by hand earlier)' : '') + '.';
  if (e.answer === 'none') return nm + ': different cohorts, correlation 0.';
  if (e.answer === 'zero') return nm + ': share people; correlation not estimated, set to 0 as in the standard MVMR (listed as a limitation).';
  if (e.r != null && isFinite(Number(e.r))) return nm + ': share people, r = ' + Number(e.r).toFixed(3) + ' (' + e.r_source + ').';
  return nm + ': share people, correlation not calculated yet' + (h != null ? '; r = ' + h + ' entered by hand earlier is used until then' : '') + '.'; }
function mvoRow() { const P = mvoPairs(); if (!P.length) return null;
  return ['Overlap between the exposure studies', P.map(mvoLine).join(' ') + ' The multivariable methods need the correlation between the association estimates of every two exposures whose GWAS share participants (for the conditional F statistics, Q_A and the methods that allow for overlap). Continue to methods opens these questions until every pair has an answer.',
    mvoReady() ? 'PASS' : 'REVIEW', 'mvo_open', 'Answer for each pair'];
}
function mvoAsk() { const P = mvoPairs(); if (!P.length || !S.study) return; S.mvoAsked = true; send('mv_overlap_status', { pairs: P.map((x) => [x.a, x.b]) }); }
function mvoAuto() { if (S.mvoBusy) return; const P = mvoPairs(); S.mvoTried = S.mvoTried || {};
  const pr = P.find((x) => { const e = (S.mvov || {})[x.k], f = (S.mvfull || {})[x.k]; return e && e.answer === 'some' && !(e.r != null && isFinite(Number(e.r))) && f && f.ok && !S.mvoTried[x.k]; });
  if (pr) { S.mvoTried[pr.k] = true; S.mvoBusy = pr.k; send('mv_corr', { a: pr.a, b: pr.b, pairs: P.map((x) => [x.a, x.b]) }); } }
// Round 116 (I-41): when LDSC needs a panel for a sample of mixed or unreported ancestry, the choice and the tick are offered here
function mvoLdAcc(k, why) {
  if (!/take responsibility/.test(why || '')) return ''; S.mvoAcc = S.mvoAcc || {}; const c = S.mvoAcc[k] || (S.mvoAcc[k] = { pop: 'EUR', ok: false });
  const pick = Object.keys(POPN).map((p) => { const on = p === c.pop; return '<button type="button" data-a="mvo_pop" data-v="' + esc(k + '|' + p) + '" aria-pressed="' + on + '" style="padding:6px 10px;border-radius:10px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-size:12px">' + p + '</button>'; }).join('');
  return '<div style="display:flex;flex-direction:column;gap:8px;margin-top:8px;font-size:13px"><div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center"><span style="font-size:12px;color:var(--mute)">LD panel:</span>' + pick + '</div>' +
    '<label style="display:flex;gap:8px;align-items:center"><input type="checkbox" data-a="mvo_acc" data-v="' + esc(k) + '"' + (c.ok ? ' checked' : '') + '> I accept this and take responsibility for it</label>' +
    '<div>' + ghost('Calculate again with LD score regression', 'mvo_calc', k, 'height:36px;padding:0 14px;font-size:13px') + '</div>' +
    '<div style="font-size:12px;color:var(--mute)">The panel must be installed (Settings, LD reference). LD from another population can bias the intercept.</div></div>';
}
function ovlConfNote() { const L = S.ovlConf || []; return L.length ? '<div role="alert" style="font-size:13px;padding:12px;border-radius:12px;border:1px solid var(--warn)"><span class="mono" style="font-size:11px;color:var(--warn)">ANSWERS DISAGREE</span> ' + L.map(esc).join(' ') + ' The draft text lists this as a limitation until the answers agree.</div>' : ''; }
function vMvo() {
  if (!S.mvoOpen) return ''; const P = mvoPairs(), f2 = (x) => Number(x).toFixed(3);
  const blk = P.map((pr) => { const e = (S.mvov || {})[pr.k] || {}, ty = (S.mvoTyped || {})[pr.k], f = (S.mvfull || {})[pr.k], h = mvoHand(pr), msg = (S.mvoMsg || {})[pr.k];
    const opts = [['none', 'No, different cohorts'], ['some', 'Yes, some people are in both'], ['zero', 'Yes, but do not estimate it (use 0)'], ['known', 'I know the correlation']];   // Round 118 (I-98)
    let more = '';
    if (e.answer === 'zero') more = '<div style="font-size:13px;color:var(--mute)">The correlation is set to 0, as in the standard MVMR and most published analyses. The draft text says that the exposure GWAS share participants, that their correlation was not estimated, and that the conditional F statistics and Q_A may be biased; this is listed as a limitation.</div>';
    if (e.answer === 'known') more = '<div style="display:flex;flex-direction:column;gap:8px;font-size:13px"><div style="display:flex;flex-wrap:wrap;gap:8px;align-items:flex-end"><label style="display:flex;flex-direction:column;gap:4px;flex:0 0 120px"><span style="font-size:12px;color:var(--mute)">Correlation (-1 to 1)</span><input id="mvo_r_' + esc(pr.k) + '" class="mono" inputmode="decimal" value="' + esc(ty ? ty.r : e.r != null ? String(e.r) : '') + '" style="box-sizing:border-box;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--panel);color:var(--text)"></label>' +
      '<label style="display:flex;flex-direction:column;gap:4px;flex:1 1 200px"><span style="font-size:12px;color:var(--mute)">Where it comes from (for example a paper or an LD score regression run)</span><input id="mvo_rn_' + esc(pr.k) + '" maxlength="300" value="' + esc(ty ? ty.n : String(e.r_source || '').replace(/^known value entered by the analyst ?\(?|\)$/g, '')) + '" style="box-sizing:border-box;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--panel);color:var(--text)"></label>' +
      ghost('Use this value', 'mvo_known', pr.k, 'height:36px;padding:0 14px;font-size:13px') + '</div>' + (e.r != null && isFinite(Number(e.r)) ? '<div>Correlation used: <span class="mono">r = ' + f2(e.r) + '</span> (' + esc(e.r_source) + ').</div>' : '') + (e.r_warn ? '<div role="alert" style="color:var(--warn)">' + esc(e.r_warn) + '</div>' : '') + '<div style="font-size:12px;color:var(--mute)">This is the correlation between the estimates of the two GWAS that comes from shared participants: the cross-trait intercept of LD score regression, or, when all participants are shared, the correlation between the two traits. It is not the genetic correlation. Its sign must follow the coding of both traits as in the two datasets.</div></div>';
    if (e.answer === 'some') {
      if (e.r != null && isFinite(Number(e.r))) more = '<div style="font-size:13px">Correlation used: <span class="mono">r = ' + f2(e.r) + '</span> (' + esc(e.r_source) + ').' +
        (e.ldsc_r != null && isFinite(Number(e.ldsc_r)) ? ' LD score regression cross-trait intercept ' + f2(e.ldsc_r) + ' (SE ' + f2(e.ldsc_se) + ').' : '') +
        (e.nullz_r != null ? ' Null-variant z-scores ' + f2(e.nullz_r) + ' (SE ' + f2(e.nullz_se) + ', ' + Number(e.nullz_n).toLocaleString() + ' variants with P above 0.5 in both).' : '') +
        (e.ldsc_why ? '<div style="font-size:12px;color:var(--mute);margin-top:4px">LD score regression could not run: ' + esc(String(e.ldsc_why).replace(/[.\s]+$/, '')) + '. The null-variant value is used.</div>' + mvoLdAcc(pr.k, e.ldsc_why) : '') + '</div>';
      else if (S.mvoBusy === pr.k) more = '<div style="font-size:13px;color:var(--mute)">Calculating the correlation from the complete GWAS of both exposures. This reads two large files and can take several minutes.</div>';
      else if (f && f.ok) more = '<div>' + ghost('Calculate the correlation', 'mvo_calc', pr.k, 'height:36px;padding:0 14px;font-size:13px') + '</div>';
      else if (f) more = '<div style="display:flex;flex-direction:column;gap:8px;font-size:13px"><div style="color:var(--mute)">The correlation is calculated from the complete summary statistics of both exposures, which are not in the Data library yet.</div>' +
        (f.need || []).map((n) => n.id ? '<div style="display:flex;flex-direction:column;gap:4px">' + (n.dl_note ? '<div style="font-size:12px;color:var(--mute)">' + esc(n.trait || n.name) + ': ' + esc(n.dl_note) + '</div>' : '') + '<div>' + ghost('Download the complete GWAS of ' + esc(n.trait || n.name), 'mvo_dl', n.id, 'height:36px;padding:0 14px;font-size:13px') + '</div></div>'
          : '<div>Import the complete summary statistics of ' + esc(n.trait || n.name) + ' on the Data step (Import a GWAS file), then come back.</div>').join('') +
        '<div style="font-size:12px;color:var(--mute)">When the downloads finish, the correlation is calculated by itself.</div></div>';
      else more = '<div style="font-size:13px;color:var(--mute)">Looking for the complete GWAS of both exposures…</div>';
      if (h != null && !(e.r != null && isFinite(Number(e.r)))) more += '<div style="font-size:12px;color:var(--mute)">This study used r = ' + h + ', entered by hand earlier. It is used, and reported as entered by hand, until the correlation is calculated.</div>';
    }
    if (msg) more += '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(msg) + '</div>';
    const pv = (S.mvprior || {})[pr.k], say = { some: 'some people are in both', none: 'different cohorts', unknown: 'not known' };
    if (pv) more = '<div style="font-size:12px;color:var(--mute)">On the Check step you answered for these two GWAS: ' + esc(say[pv] || pv) + '. That answer is the starting point here; a different answer needs a note.' + (e.note ? ' Your note: ' + esc(e.note) : '') + '</div>' + more;
    if (S.mvoConf && S.mvoConf.k === pr.k) more += '<div role="alert" style="display:flex;flex-direction:column;gap:8px;padding:12px;border-radius:12px;border:1px solid var(--warn);font-size:13px">This differs from your answer on the Check step (' + esc(say[S.mvoConf.prior] || S.mvoConf.prior) + '). Both questions are about the same two GWAS, so the draft text would contradict itself. Say why the answers differ:' +
      '<input id="mvo_cn" maxlength="500" style="box-sizing:border-box;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--panel);color:var(--text)"><div style="display:flex;gap:8px">' + ghost('Keep the Check step answer', 'mvo_conf_no', '', 'height:36px;padding:0 14px;font-size:13px') + cta('Use this answer with the note', 'mvo_conf_ok', '', 'height:36px;padding:0 14px;font-size:13px') + '</div></div>';
    return '<div style="display:flex;flex-direction:column;gap:12px;padding:16px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><div style="font-weight:600">' + esc(mvoName(pr.a) + ' and ' + mvoName(pr.b)) + '</div>' +
      '<div role="group" aria-label="Do the GWAS of ' + esc(mvoName(pr.a) + ' and ' + mvoName(pr.b)) + ' share people?" style="display:flex;flex-wrap:wrap;gap:8px">' + opts.map((o) => { const on = o[0] === e.answer;
        return '<button type="button" data-a="mvo_ans" data-v="' + esc(pr.k) + '|' + o[0] + '" aria-pressed="' + on + '" style="padding:8px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + o[1] + '</button>'; }).join('') + '</div>' + more + '</div>'; }).join('');
  return '<div class="modal-bg" data-a="mvo_close_bg"><div role="dialog" aria-modal="true" aria-label="Overlap between the exposure studies" style="width:100%;max-width:600px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:18px"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">OVERLAP BETWEEN THE EXPOSURE STUDIES</div><div style="font-size:22px;font-weight:600">Do the GWAS of these exposures share participants?</div></div>' +
    '<div style="color:var(--mute);font-size:14px">Answer for every pair. Exposures measured in the same people (for example lipids from one consortium, or two traits from UK Biobank) have correlated association estimates, and the multivariable methods need that correlation. With "Yes" the app calculates it from the complete GWAS of both exposures: the LD score regression cross-trait intercept when LDSC can run, otherwise the correlation of the z-scores of variants with P above 0.5 in both GWAS (corrected for that selection). With "No" the correlation is 0. If the studies share people but you do not want to download two complete GWAS, choose "Yes, but do not estimate it": the correlation is 0, as in the standard MVMR, and the draft text says so honestly. If you know the correlation, type it with its source. The draft text reports how each value was obtained.</div>' + blk +
    (S.mvoErr ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(S.mvoErr) + '</div>' : '') + ovlConfNote() +
    '<div style="display:flex;justify-content:flex-end;position:sticky;bottom:-28px;padding:12px 0 0;background:var(--panel)">' + cta('Done', 'mvo_close') + '</div></div></div>';
}
// Round 116 (I-23): one validator for every dataset and the study as a whole, run on the Check screen before every run
// Round 135 (A-433): a pair that was left out is not in the sample overlap question, so the check does not ask for its answer (noovl)
function valAsk() { if (!S.study || !(S.pairs || []).length) return; if (S.validBusy) { S.validMore = true; return; } S.validMore = false; S.validAsked = true; S.validBusy = true; send('validate', { pairs: (S.pairs || []).map((p) => ({ ex: p.ex, out: p.out, med: p.med || null, noovl: !!(S.facts && S.facts.length) && !S.facts.some((f) => f.ex_id + ' | ' + f.out_id === [].concat(p.ex).join('|') + ' | ' + p.out) })) }); }
function checkGate() {   // Round 116 (I-34): the panel says what still stops the methods step
  const need = [];
  if (valRows('BLOCK').length) need.push('fix the data problems marked BLOCK in Data validation');
  if (mvoPairs().length && !mvoReady()) need.push('answer the sample overlap question for every pair of exposures');
  if (need.length) return 'Before the methods: ' + need.join(', and ') + '. Other open items will be reported as limitations in your draft text.';
  return S.factErr.length ? 'Pairs with a data problem will not run. The others can continue, and each open item will be reported as a limitation in your draft text.' : 'Nothing is blocked. You can continue, and each open item will be reported as a limitation in your draft text.';
}
// Round 119 (I-291, option 3): a binary dataset on the 0/1 scale is converted to log odds ratios only when the analyst presses its button
// (one dataset at a time); a converted one can be undone. Without the case and control counts the button is off and says why
function fmtK(k) { const x = Number(k); return isFinite(x) ? x.toPrecision(3) : '?'; }
// Round 119 (I-294): counts the analyst enters when neither OpenGWAS nor the file has them, with their source (required). k is shown as
// soon as both counts are valid; Save stays off while a field is empty or invalid (scaleManualCheck runs on every key).
function scaleManualVals(id) { const M = (S.scaleMan || {})[id] || {}, w = (x) => /^[0-9]+$/.test(String(x || '').trim()) && Number(x) > 0 ? Number(x) : NaN;
  const a = w(M.ncase), b = w(M.ncontrol), s = String(M.src || '').trim(); return { a: a, b: b, s: s, ok: a > 0 && b > 0 && s.length > 0 && s.length <= 300 }; }
function scaleManualNote(id) { const V = scaleManualVals(id);
  if (!(V.a > 0 && V.b > 0)) return 'Enter both counts as positive whole numbers.';
  return 'k = ' + fmtK(V.a / (V.a + V.b)) + (V.s ? '' : '. Give the source of the counts to save them.'); }
function scaleManual(o) { const M = (S.scaleMan || {})[o.id] || {}, V = scaleManualVals(o.id), dis = !V.ok || S.scaleBusy;
  const f = (k, lab, w, ph) => '<label style="display:inline-flex;flex-direction:column;gap:2px;margin-right:8px;font-size:12px">' + lab + '<input data-scm="' + esc(o.id) + '" data-f="' + k + '" value="' + esc(M[k] || '') + '" placeholder="' + esc(ph) + '" style="width:' + w + 'px;padding:4px 6px;border-radius:6px;border:1px solid var(--line);background:var(--panel2);color:var(--text)"></label>';
  return '<div style="margin-top:4px">' + f('ncase', 'Cases', 110, 'for example 60801') + f('ncontrol', 'Controls', 110, 'for example 123504') + f('src', 'Source (paper, table or supplement)', 300, 'for example Nikpay 2015, Table 1') +
    '<button type="button" data-a="scale_counts" data-v="' + esc(o.id) + '" style="' + BTN2 + (dis ? ';opacity:.5;cursor:not-allowed' : '') + '"' + (dis ? ' disabled' : '') + '>Use these counts</button>' +
    '<div data-scmnote="' + esc(o.id) + '" style="font-size:12px;margin-top:2px">' + esc(scaleManualNote(o.id)) + '</div></div>'; }
function scaleManualCheck(id) { const V = scaleManualVals(id), r = $root(), q = (sel) => Array.prototype.find.call(r.querySelectorAll(sel), (el) => el.dataset.v === id || el.dataset.scmnote === id);
  const b = q('button[data-a="scale_counts"]'), nt = q('[data-scmnote]'); if (b) { const off = !V.ok || !!S.scaleBusy; b.disabled = off; b.style.opacity = off ? '.5' : ''; b.style.cursor = off ? 'not-allowed' : ''; } if (nt) nt.textContent = scaleManualNote(id); }
function scaleHtml() { const L = (S.valid && S.valid.scale) || []; if (!L.length) return '';
  const busy = S.scaleBusy, nm = (o) => '<b style="color:var(--text);font-weight:550">' + esc(o.name) + '</b>: ';
  const it = (o) => { const b = busy === o.id;
    if (o.state === 'converted') return '<li style="margin-top:6px">' + nm(o) + 'converted to log odds ratios on ' + esc(o.date) + ' (k = ' + fmtK(o.k) + '; Lloyd-Jones et al. 2018). <button type="button" data-a="scale_undo" data-v="' + esc(o.id) + '" style="' + BTN2 + '"' + (busy ? BZ : '') + '>' + (b ? 'Undoing' : 'Undo conversion') + '</button></li>';
    // Round 119 (I-291 tick): the counts behind k, where they come from and the study's PubMed link are shown, and Convert stays off
    // until the analyst ticks that they checked them against the original study
    const tk = !!(S.scaleTick || {})[o.id], ok = o.can && tk && !busy, n = (x) => Number(x).toLocaleString('en-US');
    const pm = o.pmid ? ' <a href="https://pubmed.ncbi.nlm.nih.gov/' + esc(o.pmid) + '/" target="_blank" rel="noopener">PMID ' + esc(o.pmid) + '</a>' : ' No PubMed ID is recorded for this dataset.';
    const cnt = o.can ? '<div style="margin-top:2px">' + n(o.ncase) + ' cases and ' + n(o.ncontrol) + ' controls, so k = ' + fmtK(o.k) + ' (source: ' + esc(o.src) + ').' + pm + '</div>' + ((o.warn || []).length ? '<ul style="margin:2px 0 0;padding-left:18px;color:var(--warn)">' + o.warn.map((w) => '<li>' + esc(w) + '</li>').join('') + '</ul>' : '') +
      '<label style="display:block;margin-top:2px"><input type="checkbox" data-a="scale_tick" data-v="' + esc(o.id) + '"' + (tk ? ' checked' : '') + (busy ? BZ : '') + '> I checked these counts against the original study</label>' : '';
    return '<li style="margin-top:6px">' + nm(o) + 'effects on the 0/1 scale.' + cnt + ' <button type="button" data-a="scale_conv" data-v="' + esc(o.id) + '" style="' + BTN2 + (ok ? '' : ';opacity:.5;cursor:not-allowed') + '"' + (ok ? '' : ' disabled') + (o.can ? (tk ? '' : ' title="Tick that you checked the counts first"') : ' title="' + esc(o.why) + '"') + '>' + (b ? 'Converting' : 'Convert to log odds ratios') + '</button> ' +
      (o.can ? 'Writes log OR = beta / (k (1 - k)) and SE = se / (k (1 - k)) (Lloyd-Jones et al. 2018), keeps the original values and can be undone. P values, directions and significance do not change: only the scale of the effects does. Pairs already run keep their results until they are run again.' : '<span style="color:var(--warn)">' + esc(o.why) + '</span>' + scaleManual(o)) + '</li>'; };
  return '<div style="margin-top:8px">Scale of binary effects</div><ul style="margin:2px 0 0;padding-left:18px">' + L.map(it).join('') + '</ul>' + (S.scaleMsg ? '<div role="alert" style="margin-top:4px;color:var(--warn)">' + esc(S.scaleMsg) + '</div>' : ''); }
function valRows(lv) { return ((S.valid && S.valid.rows) || []).filter((r) => !lv || r.level === lv); }
function valRow() {
  if (S.validBusy && !S.valid) return ['Data validation', 'Checking every dataset of the study (structure, impossible values, units, alleles) and the study as a whole. The first check of a complete GWAS reads the whole file.', 'NOT RUN'];
  if (!S.valid) return null; if (S.valid.msg) return ['Data validation', 'The validation could not finish: ' + S.valid.msg, 'REVIEW'];
  const b = valRows('BLOCK'), r = valRows('REVIEW'), i = valRows('INFO');
  // Round 118 (I-66, I-97): one line per finding, grouped by what it needs; a finding shared by several pairs names them once
  const grp = (L) => { const m = []; L.forEach((x) => { const k = x.found + '|' + (x.action || ''); let g = m.find((y) => y.k === k); if (!g) { g = { k: k, x: x, ds: [] }; m.push(g); } if (x.dataset && g.ds.indexOf(x.dataset) < 0) g.ds.push(x.dataset); }); return m; };
  const li = (g) => '<li>' + (g.ds.length ? '<b style="color:var(--text);font-weight:550">' + esc(g.ds.join('; ')) + '</b>: ' : '') + esc(g.x.found) + (g.x.action ? ' ' + esc(g.x.action) : '') + '</li>';
  const part = (t, L) => L.length ? '<div style="margin-top:4px">' + t + '</div><ul style="margin:2px 0 0;padding-left:18px">' + grp(L).map(li).join('') + '</ul>' : '';
  const tail = (!b.length && !r.length ? 'Every dataset and the study passed the checks. ' : '') + (i.length ? (b.length || r.length ? 'Also ' : '') + plural(i.length, 'information note') + ' (not listed here; Show all checks lists them). ' : '') + (b.length || r.length || i.length ? 'All of them go into the report; the' : 'The') + ' full list is saved in 02_datasets/validation_summary.csv.';   // Round 119 (I-289): the count was read as a count of the items listed above it
  const again = S.validBusy ? 'Checking again; until it finishes, these are the results of the last check that finished. ' : '';   // Round 119 (I-240)
  const txt = again + (b.length ? 'Must be fixed before the run: ' + grp(b).length + '. ' : '') + (r.length ? 'To review (reported as limitations): ' + grp(r).length + '. ' : '') + tail;
  const html = (again ? '<div style="margin-top:4px">' + esc(again) + '</div>' : '') + part('Must be fixed before the run', b) + part('To review (reported as limitations)', r) + scaleHtml() + '<div style="margin-top:4px">' + esc(tail) + '</div>';
  return ['Data validation', txt, b.length || r.length || S.validBusy ? 'REVIEW' : 'PASS', 'val_open', 'Show all checks', null, html];
}
// Round 119 (I-127A, B): what harmonisation did with the palindromic variants of each pair, before the run, and their table
// Round 119 (I-116): instruments that entered through an outcome proxy, and the IVW estimate without them
function proxyRow(fc) {
  const rows = fc.filter((x) => !x.simulated && x.proxies && x.proxies.n > 0); if (!rows.length) return null;
  const one = (x) => { const P = x.proxies, a = P.all, w = P.without, f = (e) => e ? fcol(e.b) + ' (' + seP(e.se) + fcol(e.lo) + ' to ' + fcol(e.hi) + ')' : 'not estimable (fewer than 2 variants)';
    return (rows.length > 1 ? dsX(x) + ' → ' + dsY(x) + ': ' : '') + P.n + ' instrument' + (P.n === 1 ? '' : 's') + ' entered through a proxy (' + P.list.map((z) => z.id + ' via ' + z.proxy).join(', ') + '). Quick IVW (random effects, 95% CI) with ' + (P.n === 1 ? 'it' : 'them') + ' ' + f(a) + ', without ' + f(w) + (P.change_pct != null ? ' (' + (P.change_pct > 0 ? '+' : '') + P.change_pct.toFixed(0) + '%)' : '') + '.'; };
  return ['Instruments found through a proxy', rows.map(one).join(' ') + ' A published analysis without proxies may not have these instruments; to replicate it, turn proxies off when you download the outcome.', 'REVIEW'];
}
function variantsRow(fc) {
  const rows = fc.filter((x) => !x.simulated && x.pal_text); if (!rows.length) return null; const anyPal = rows.some((x) => (x.pal_table || []).length);
  return ['What happened to the variants', rows.map((x) => (rows.length > 1 ? dsX(x) + ' → ' + dsY(x) + ': ' : '') + x.pal_text).join(' '), 'PASS', anyPal ? 'pal_open' : null, anyPal ? 'Show the palindromic variants' : null];
}
function vPal() {
  if (!S.palOpen) return ''; const fc = (S.facts || []).filter((x) => (x.pal_table || []).length), f3 = (x) => (x == null || !isFinite(x) ? '' : fcol(x));
  const one = (x) => { const tab = x.pal_table;
    return '<div style="margin-top:12px"><div style="font-weight:600;font-size:13px">' + esc(dsX(x) + ' → ' + dsY(x)) + '</div><div style="font-size:12px;color:var(--mute);margin:4px 0">' + esc(x.pal_text) + '</div><div style="overflow-x:auto"><table class="mono" style="font-size:11px;border-collapse:collapse;width:100%"><thead><tr>' +
      ['Variant', 'Alleles', 'EAF exposure', 'EAF outcome', 'MAF', 'What happened', 'Exposure beta', 'Outcome beta', 'Ratio', 'Ratio SE', 'F', 'Share of IVW weight'].map((h) => '<th style="text-align:left;padding:4px 6px;border-bottom:1px solid var(--line);color:var(--mute)">' + h + '</th>').join('') + '</tr></thead><tbody>' +
      tab.map((r) => '<tr data-snp="' + esc(r.id) + '"' + (r.keep ? '' : ' style="opacity:0.7"') + '>' + [esc(r.id), esc(r.ea + '/' + r.oa), f3(r.eaf_x), f3(r.eaf_y), f3(r.maf), esc(r.why), f3(r.bx), f3(r.by), r.bx ? f3(r.by / r.bx) : '', r.bx && r.sy ? f3(r.sy / Math.abs(r.bx)) : '', r.sx ? ((r.bx / r.sx) * (r.bx / r.sx)).toFixed(1) : '', r.w_share != null && isFinite(r.w_share) ? (100 * r.w_share).toFixed(1) + '%' + (r.keep ? '' : ' if kept') : ''].map((c, ci) => '<td style="padding:4px 6px;border-bottom:1px solid var(--line);' + (ci === 5 ? 'white-space:normal;min-width:160px;max-width:260px' : 'white-space:nowrap') + '">' + c + '</td>').join('') + '</tr>').join('') + '</tbody></table></div></div>'; };
  return '<div class="modal-bg" data-a="pal_close_bg"><div role="dialog" aria-modal="true" aria-label="Palindromic variants" style="width:100%;max-width:min(1200px, 96vw);max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text)">' +
    '<div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">PALINDROMIC VARIANTS</div><div style="font-size:13px;color:var(--mute)">A/T and C/G variants read the same on both strands, so the strand of each dataset is inferred from the allele frequencies. TwoSampleMR keeps those it can align and drops those whose minor allele frequency is above 0.42 (too close to 50% to tell). After the run, Instrument review compares the estimate with all of them kept and with none.</div>' +
    fc.map(one).join('') + '<div style="display:flex;justify-content:flex-end;margin-top:16px">' + cta('Close', 'pal_close') + '</div></div></div>';
}
function vVal() { if (!S.validOpen || !S.valid) return ''; const col = { BLOCK: 'var(--warn)', REVIEW: 'var(--warn)', INFO: 'var(--mute)' };
  const rows = (S.valid.rows || []).map((x) => '<tr><td class="mono" style="padding:6px 8px;color:' + col[x.level] + ';white-space:nowrap">' + esc(x.level) + '</td><td style="padding:6px 8px">' + esc(x.dataset || '') + '</td><td style="padding:6px 8px"><div style="font-weight:550">' + esc(x.what) + '</div><div>' + esc(x.found) + '</div>' + (x.action ? '<div style="color:var(--mute)">' + esc(x.action) + '</div>' : '') + '</td></tr>').join('');
  return '<div class="modal-bg" data-a="val_close_bg"><div role="dialog" aria-modal="true" aria-label="Data validation" style="width:100%;max-width:820px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:16px"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">DATA VALIDATION</div><div style="font-size:22px;font-weight:600">Every check of the datasets and the study</div></div>' +
    '<div style="font-size:13px;color:var(--mute)">BLOCK: the run cannot start until it is fixed. REVIEW: reported as a limitation in the draft text. INFO: reported.</div>' +
    (rows ? '<table style="border-collapse:collapse;font-size:13px;width:100%"><thead><tr style="text-align:left;color:var(--mute)"><th style="padding:6px 8px">Level</th><th style="padding:6px 8px">Dataset or pair</th><th style="padding:6px 8px">Check</th></tr></thead><tbody>' + rows + '</tbody></table>' : '<div>No problems found.</div>') +
    '<div style="display:flex;justify-content:flex-end">' + cta('Close', 'val_close') + '</div></div></div>'; }
// Round 72c: seconds one pair takes with these methods (also shown on the Methods screen). MR-PRESSO time grows with the square of the variants (about 45 s for 30).
// Round 72e: per-method times measured in the real-data tests (LDL on CHD, 77 variants: MR-cML 45 s, MR-PRESSO 98 s; MVMR on 143 variants: MVMR-cML 110 s;
// the others a few seconds), doubled because every run is replayed once to verify it.
// Round 76: test 3 (mediation, 35 methods) showed 52 min for about 26.5 min of real running, because every selected method was counted
// on every pair. Each pair now counts only the methods it runs (univariable or multivariable), at its own number of variants and
// exposures. Calibrated on test 3, first pass: 78 variants 171 s (MR-PRESSO 103, MR-cML 41, MRMix 7, MBE 5, the modes 2 to 3, most others
// under 1 s); MVMR 142 variants and 2 exposures 82 s (MVMR-cML 69, MVMR median 9), 154 and 3 exposures 131 s (MVMR-cML 115).
function pairFact(p) { if (!p) return null; const ex = Array.isArray(p.ex) ? p.ex.join('|') : p.ex; return (S.facts || []).find((x) => x.ex_id === ex && x.out_id === p.out) || null; }
// Round 91: a reopened study (no Check results loaded) counts the instruments of its saved results
function pairKK(p) { const f = pairFact(p), pv = p && p.folder && S.payloads && S.payloads[p.folder] && S.payloads[p.folder].variants; return { k: (f && f.instruments) || (pv && pv.filter((v) => v.keep).length) || minInst() || 30, K: (f && f.exposures && f.exposures.length) || (p && Array.isArray(p.ex) ? p.ex.length : 2) }; }
// The methods a pair runs, in the order the engine runs them (the order they were chosen)
function pairMethods(sel, p) { return sel.filter((m) => { const x = METHODS.find((y) => y.id === m); return !p || !x || !!x.mv === !!p.mv; }); }
// Seconds one method takes on the reference computer (test 3, macOS Intel) at k variants and K exposures
function methodBase(m, k, K) {
  // Round 91: MR-PRESSO grows about linearly with the instruments (it simulates 1,000 data sets, each over every instrument): about 100 s at 77
  // instruments (Round 76, test 3) and 441 s at 300 (TG1 on Omega3-TG1, macOS Intel). 0.017 per k squared gave 49 min for a 14.5 min run.
  // Round 138 (A-594): one search of the two cML methods grows faster than the number of variants. Measured: MR-cML 24 s at 12 variants, 60 s at 30, 145 min at 1,000;
  // one MVMR-cML search of two exposures 0.98 s at 200 variants and 5.4 s at 400.
  const t = { gsmr: 1, mrclust: 2, grapple: 2, ppmr: 1, presso: 1.45 * k, hetpen: Math.pow(2, Math.min(k, 16) - 12) * 0.5, cml: 0.53 * k * 4 * (1 + k / 300), mvcml: 0.47 * k * K * 6 * Math.pow(Math.max(1, k / 200), 1.5), mvmedian: Math.max(9, 0.12 * k), mvgmm: 0.03 * k * K, mvgrapple: Math.max(2, 0.011 * k * K), mvqhet: 2.5 * (K - 1), mrmix: 7, mbe: 5, egger_boot: 4, egger_simex: 4, mode: 2.5, smode: 2.5, wmode_nome: 2.5, smode_nome: 2.5, divw: 2, radial: 2, maxlik: 1 };
  return t[m] || 0.5; }
// Round 113: this computer's speed for each method, learned from the measured time of every finished method (the pair results carry
// them) and kept between sessions on this computer, so the estimate follows this machine (Apple Silicon, Intel, Windows differ).
const CAL_KEY = 'mrs_method_speed_v1';
function calLoad() { if (S._cal) return S._cal; let c = {}; try { c = JSON.parse(localStorage.getItem(CAL_KEY) || '{}') || {}; } catch (e) { c = {}; } c.r = c.r || {}; c.seen = c.seen || []; S._cal = c; return c; }
// Round 114: the engine keeps the speeds in the settings folder (the window's storage changes with the engine's port at every start)
function calSave() { try { localStorage.setItem(CAL_KEY, JSON.stringify(S._cal)); } catch (e) { /* no window storage */ } if (typeof send === 'function') send('speed_save', { r: S._cal.r, seen: S._cal.seen }); }
function calInit(sp) { const c = calLoad(), r = (sp && sp.r && typeof sp.r === 'object') ? sp.r : {}; Object.keys(r).forEach((m) => { const v = Number(r[m]); if (v > 0) c.r[m] = v; }); c.seen = [].concat((sp && sp.seen) || []).concat(c.seen).filter((x, i, a) => a.indexOf(x) === i).slice(-300); }
function calLearn(pay) { const T = pay && pay.timing; if (!T || !T.secs || typeof T.secs !== 'object') return; const C = calLoad(), ms = Object.keys(T.secs);
  const key = (pay.folder || '') + '|' + ms.length + '|' + ms.reduce((a, m) => a + Number(T.secs[m] || 0), 0).toFixed(2); if (C.seen.indexOf(key) >= 0) return;
  const k = Number(T.k) || 30; ms.forEach((m) => { const sec = Number(T.secs[m]), b = methodBase(m, k, 2); if (!(sec >= 0) || !(b > 0)) return; const r = Math.min(20, Math.max(0.02, Math.max(sec, 0.05) / b)); C.r[m] = C.r[m] ? 0.6 * C.r[m] + 0.4 * r : r; });
  C.seen = C.seen.concat([key]).slice(-300); calSave(); }
// A method not measured yet uses the median speed of the measured methods that take 2 s or more (the quick ones say little about speed)
function calRate(m) { const C = calLoad(); if (C.r[m]) return C.r[m]; const v = Object.keys(C.r).filter((x) => methodBase(x, 30, 2) >= 2).map((x) => C.r[x]).sort((a, b) => a - b); return v.length >= 2 ? v[Math.floor(v.length / 2)] : 1; }
function methodSecs(m, k, K) { return methodBase(m, k, K) * calRate(m); }
// Round 117 (I-51): the replay check starts a new R process and loads the packages before it reruns the methods: a fixed time on top of
// the methods' own, learned on this computer from every replay (kept as _replay, a multiple of 6 s, with the method speeds).
function replayOver() { const v = Number(calLoad().r._replay); return 6 * (v > 0 ? v : 1); }
function replayLearn(r) { if (!r || !r.rpT) return; const meas = (Date.now() - r.rpT) / 1000, over = meas - (r.rpTot || 0); r.rpT = null; r.rpTot = null; r.ph = null;
  if (!(meas > 0) || meas > 3600) return; const C = calLoad(), v = Math.min(20, Math.max(0.02, Math.max(over, 0.5) / 6)); C.r._replay = C.r._replay ? 0.6 * C.r._replay + 0.4 * v : v; calSave(); }
function estPairSecs(sel, p) { const kk = pairKK(p), k = kk.k, K = kk.K, use = pairMethods(sel, p);
  // Round 110a: GSMR and PPMR need the LD matrix of the instruments, built once per pair with PLINK before any method runs (38 s at 77
  // instruments, LDL on CAD, macOS Intel); without it the bar reached 95% while the data were still being prepared.
  const ld = use.some((m) => m === 'gsmr' || m === 'ppmr') ? 0.5 * k : 0;
  return Math.max(5, Math.round(2 * use.reduce((a, m) => a + methodSecs(m, k, K), 0) + ld + replayOver())); }
// Seconds left in the run: the estimate of every pair not yet finished, scaled by how the finished pairs compared with their estimates.
function runLeft() { const r = S.run, cur = r.t0 ? (Date.now() - r.t0) / 1000 : 0; let left = 0; for (let j = r.i + 1; j < r.total; j++) left += estPairSecs(S.methods, S.pairs[j]);
  const e = (r.ests || []).reduce((a, b) => a + b, 0), scale = r.times.length && e > 0 ? r.times.reduce((a, b) => a + b, 0) / e : 1, p = S.pairs[r.i];
  let here = estPairSecs(S.methods, p) * scale - cur;
  // Round 113: inside the running pair, follow the method that runs ("Method k of n", then the replay check): the time still needed is
  // that of the methods not yet run, scaled by how long the finished ones took against their estimate
  const ord = pairMethods(S.methods, p), kk = pairKK(p);
  if (r.mk && r.mn && ord.length === r.mn && r.m1t) { const per = ord.map((m) => methodSecs(m, kk.k, kk.K)), tot = per.reduce((a, b) => a + b, 0), since = (Date.now() - r.m1t) / 1000;
    if (r.ph === 'replay') { const f = r.rn ? Math.min(1, (r.rk || 0) / r.rn) : 0, s1 = r.s1 || 1; if (r.rpTot == null) r.rpTot = tot * s1;   // Round 117 (I-51): with the start-up time
      const estR = tot * s1 + replayOver(), elR = r.rpT ? (Date.now() - r.rpT) / 1000 : 0; here = f >= 1 ? 0 : Math.max(estR * (1 - f), estR - elR, 1); }
    else {   // Round 116 (I-4): the running method's own estimate minus its elapsed time; when it overruns, assume about half as long again
      const fk = Math.max(0, Math.min((r.fk || 0), r.mk ? r.mk - 1 : 0)), done = per.slice(0, fk).reduce((a, b) => a + b, 0), took = r.fkT && r.m1t ? (r.fkT - r.m1t) / 1000 : since;
      const s1 = done > 3 ? Math.min(4, Math.max(0.25, took / done)) : (r.s1 || 1); r.s1 = s1;
      const c = Math.max(1, r.mk || 1), estC = (per[c - 1] || 0) * s1, elC = r.mkT ? (Date.now() - r.mkT) / 1000 : 0, remC = elC < estC ? estC - elC : 0.5 * elC;
      here = remC + per.slice(c).reduce((a, b) => a + b, 0) * s1 + tot * s1 + replayOver(); } }   // the replay check reruns every method, after starting R
  return left * scale + Math.max(here, 0); }
// Before the first pair finishes, the estimate counts down from the Methods screen's figure; after that, the measured time per pair is used.
// Round 72e: share of the running pair done, from elapsed time against the estimate (measured time once pairs have finished); at most 95% until it is saved
function pairFrac() { const r = S.run; if (!r || r.state !== 'running' || !r.t0 || r.busy === false) return 0; const e = (r.ests || []).reduce((a, b) => a + b, 0), scale = r.times.length && e > 0 ? r.times.reduce((a, b) => a + b, 0) / e : 1, per = estPairSecs(S.methods, S.pairs[r.i]) * scale;
  return Math.min(0.95, ((Date.now() - r.t0) / 1000) / Math.max(1, per)); }
// Round 116 (I-4): one source for the percentage, the bar and the time remaining: time spent / (time spent + time left).
// Round 116 (I-4): the card's speed word follows this study's instruments and exposures and this computer's learned speed
function speedLabel(m) { if (!m.built || !S.facts) return m.speed || ''; const f = instFacts(m) || [], kk = f.length ? pairKK(S.pairs.find((p) => !!p.mv === !!m.mv) || S.pairs[0]) : null; if (!kk) return m.speed || '';
  const t = methodSecs(m.id, kk.k, kk.K); return t >= 60 ? 'minutes' : t >= 2 ? 'seconds' : 'instant'; }
// Round 118 (I-101): progress as finished work units over the units planned at the start (every method script of every pair, plus
// its replay check), so it never goes back when a pair finishes; the multivariable and mediation pairs count their own scripts.
// Round 119 (I-117): share of the running pair done, with each method weighted by its expected time (a slow MR-PRESSO no longer holds the
// bar still while quick methods jump it), and the running method advanced smoothly by its elapsed time against its estimate: up to 90%
// of its share by the estimate, then slowly towards 99% if it overruns; it never goes back. The replay check is the second half, alike.
function smoothShare(el, est) { est = Math.max(0.5, est); return el <= est ? 0.9 * el / est : 0.9 + 0.09 * (1 - Math.exp(-(el - est) / est)); }
function pairDoneFrac(j) { const r = S.run, p = S.pairs[j]; if (!r || !p) return 0; const ord = pairMethods(S.methods, p), kk = pairKK(p), s1 = r.s1 || 1;
  const per = ord.map((m) => Math.max(0.5, methodSecs(m, kk.k, kk.K))), tot = per.reduce((a, b) => a + b, 0) || 1, now = Date.now();
  const part = (k, cur, since) => { k = Math.max(0, Math.min(k, per.length)); const doneW = per.slice(0, k).reduce((a, b) => a + b, 0);
    const curW = k < per.length && since ? per[k] * smoothShare((now - since) / 1000, per[k] * s1) : 0; return Math.min(1, (doneW + curW) / tot); };
  let f; if (r.ph === 'replay') f = 0.5 + 0.5 * part(r.rk || 0, null, r.rkT || r.rpT); else f = 0.5 * part(Math.max(r.fk || 0, (r.mk || 1) - 1), null, r.mkT || r.m1t);
  r.pfMax = r.pfJ === j ? Math.max(r.pfMax || 0, f) : f; r.pfJ = j; return r.pfMax; }
function runPct() { const r = S.run; if (!r || !r.total) return 0; if (r.units && r.units.length) { const tot = r.units.reduce((a, b) => a + b, 0); let d = 0;
    r.units.forEach((u, j) => { if (r.results[j]) d += u; else if (j === r.i && r.state === 'running' && r.busy !== false) d += Math.min(u - 1, u * pairDoneFrac(j)); });
    r.pctMax = Math.max(r.pctMax || 0, Math.min(99, Math.floor(100 * d / Math.max(1, tot)))); return r.pctMax; }
  return runPct0(); }
function runPct0() { const r = S.run; if (!r || !r.total) return 0; const spent = (r.times || []).reduce((a, b) => a + (Number(b) || 0), 0) + (r.state === 'running' && r.t0 && r.busy !== false ? (Date.now() - r.t0) / 1000 : 0);
  const left = r.state === 'running' && r.busy !== false ? Math.max(0, runLeft()) : (r.total - r.results.filter(Boolean).length) * 5; return spent + left > 0 ? Math.min(99, Math.round(100 * spent / (spent + left))) : 0; }
function etaFmt(left) { return left <= 0 ? 'taking longer than estimated' : 'about ' + (left < 60 ? Math.max(5, Math.round(left / 5) * 5) + ' sec' : Math.ceil(left / 60) + ' min'); }
// Round 119 (I-117): the screen redraws every 2 s (was 5 s), so the bar moves steadily
setInterval(() => { if (S.screen === 'run' && S.run && S.run.state === 'running' && !S.dialog) render(); }, 2000);   // Round 72c-e: time remaining and the progress bar move between pair events   // Round 72c: the countdown moves between pair events
// Round 72e: the time-remaining tile as a short figure and a small note (the long text wrapped in the big font)
// Round 118 (I-88): the tile shows the time elapsed since Run analysis was pressed (kept while the screen is left and over a pause), and the total at the end
function hms(sec) { sec = Math.max(0, Math.floor(sec)); const h = Math.floor(sec / 3600), m = Math.floor(sec % 3600 / 60), x = sec % 60, p = (v) => String(v).padStart(2, '0'); return h ? h + ':' + p(m) + ':' + p(x) : p(m) + ':' + p(x); }
function etaParts() { const r = S.run; if (!r) return ['…', '']; const t0 = r.tStart || Date.now();
  if (r.state !== 'running') { if (!r.tEnd) r.tEnd = Date.now(); return [r.stopped ? 'stopped' : 'done', 'The run took ' + hms((r.tEnd - t0) / 1000) + '.']; }
  return [hms((Date.now() - t0) / 1000), r.paused ? 'Paused; the clock keeps the time since the run started.' : 'Since Run analysis was pressed.']; }
setInterval(() => { if (S.sensBusy && !S.dialog && (S.screen === 'outliers' || S.screen === 'results')) render(); }, 15000);   // Round 118 (I-89): the waiting and no-news lines of a sensitivity run
setInterval(() => { const el = typeof document !== 'undefined' ? document.getElementById('eta') : null; if (el && S.run && S.run.state === 'running') el.textContent = etaParts()[0]; }, 1000);
function elapsedLeft() { const r = S.run; if (!r) return 'calculating'; if (r.state !== 'running') return 'done';
  const t = runLeft(); return etaFmt(t) + (t > 0 && !r.times.length ? ' (estimate)' : ''); }
// Round 119 (I-383): a run of this study that started before MR Studio was closed (or the computer restarted) and is still going
// Round 119 (I-390): one analysis runs at a time; the study whose run is going on in the background, if it is another one
function otherRun() { const P = S.parked || {}; return Object.keys(P).find((k) => (!S.study || k !== S.study.name) && P[k] && P[k].run && P[k].run.state === 'running') || ''; }
// Round 119 (I-391): a control greyed out because an analysis is running says so, next to it and as its tooltip, instead of only going grey
const BZ = ' disabled data-busy="1"';
function busyWhy() {
  if (S.run && S.run.state === 'running') return 'An analysis is running. This becomes available when it finishes; you can work elsewhere meanwhile.';
  if (otherRun()) return 'The study "' + otherRun() + '" is running. This becomes available when it finishes.';
  return 'Another task of this study is running. This becomes available when it finishes; you can work elsewhere meanwhile.';
}
function markBusy(r) {
  const why = busyWhy();
  r.querySelectorAll('[data-busy]').forEach((e) => { e.title = why; e.setAttribute('aria-description', why); });
  const seen = new Set();
  r.querySelectorAll('button[data-busy]').forEach((b) => { const p = b.parentElement; if (!p || seen.has(p) || p.querySelector(':scope > .bz-why')) return; seen.add(p);
    const d = document.createElement('div'); d.className = 'bz-why'; d.setAttribute('role', 'note'); d.style.cssText = 'flex-basis:100%;font-size:12px;color:var(--mute)'; d.textContent = why; p.appendChild(d); });
}
function orphanBusy() { return !!(S.orphan && S.orphan.length && S.study && S.study.name === S.orphanStudy); }
function vOrphan() {
  const rows = S.orphan.map((o) => '<div style="display:flex;align-items:center;gap:14px;padding:12px 0;border-top:1px solid var(--line)"><span class="live-dot" aria-hidden="true" style="flex:none;width:10px;height:10px;border-radius:50%;background:var(--accent)"></span><span style="flex-grow:1">' + esc(String(o.pair || 'A pair of this study').replace(' -> ', ' \u2192 ')) + '</span><span class="mono" style="font-size:12px;color:var(--mute)">started ' + esc(o.started || '') + '</span><span class="mono" style="font-size:11px;color:var(--accent)">RUNNING</span></div>').join('');
  const main = '<header style="max-width:680px">' + eyebrow('STEP 5 OF 7 · RUN') + h1('A run is still finishing') + sub('This run started before MR Studio was closed (or before the computer restarted) and kept going in the background. Its results are saved when it ends, and Results opens with them. Until then Run analysis waits, so the same pair is not calculated twice.') + '</header>' +
    '<section role="status" style="box-sizing:border-box;padding:24px 28px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Running now</div>' + rows +
    '<div style="font-size:12px;color:var(--mute);margin-top:12px">Step-by-step news is not available for a run started by an earlier window; this page changes by itself when it ends. You can look at the other steps meanwhile. Pairs that had not started were not run: after it ends, press Run analysis on Methods and only those are calculated.</div></section>' +
    '<div><button type="button" disabled style="height:44px;padding:0 24px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--mute);font-weight:600;cursor:not-allowed">A run is in progress</button></div>';
  return frame('study', 'run', main);
}
function runLo(r) { return r.results.filter((x, i) => x && !x.ok && (r.lo || [])[i]).length; }
function runEnd(r) {
  const lo = runLo(r), f = r.failed - lo, w = (n) => n + (n === 1 ? ' pair' : ' pairs');
  return (f ? w(f) + ' did not finish. ' : '') + (lo ? w(lo) + (lo === 1 ? ' was' : ' were') + ' already left out on Check and ' + (lo === 1 ? 'was' : 'were') + ' not calculated. ' : '') + 'The activity log says why.';
}
function vRun() {
  if (!S.run && orphanBusy()) return vOrphan();
  if (!S.run) return frame('study', 'run', '<header>' + eyebrow('STEP 5 OF 7 \u00b7 RUN') + h1(Object.keys(S.payloads || {}).length ? 'No run is going on' : 'Not started') + sub(Object.keys(S.payloads || {}).length ? 'The saved results of this study are on the Results step. A new run starts on the Methods step.' : 'Start the analysis on the Methods step.') + '</header>');   // Round 134 (A-335)
  const r = S.run, done = r.state === 'done', paused = r.paused && !done, proc = r.results.filter(Boolean).length, pct = done ? 100 : runPct();   // Round 116 (I-4): the same numbers as the time remaining
  const busy = r.busy !== false, stopped = done && r.stopped && r.done + r.failed < r.total;
  const title = done ? (stopped ? 'Analysis stopped' : r.failed > runLo(r) ? 'Finished with problems' : 'Analysis finished') : (paused ? (busy ? 'Pausing after this pair' : 'Paused. Everything so far is saved.') : 'Running your analysis');
  const subt = done ? (stopped ? r.done + ' of ' + r.total + (r.total === 1 ? ' pair is' : ' pairs are') + ' saved, each with its scripts, data tables and replay check. The other pairs were not run and are not kept in the study; to add them, pick their traits again on the Data step and run.' : r.failed ? runEnd(r) : 'Every pair is saved with its scripts, data tables and replay check.') : (paused ? (busy ? 'The pair being calculated finishes and is saved first; then the run waits for you.' : 'Press Resume whenever you are ready. Saved pairs are kept, and the run continues with the next pair.') : 'You can leave this screen. Each pair is saved as soon as it finishes. If you close MR Studio, the pair being calculated still finishes; run again later for the rest, and saved pairs are reused.');
  const btns = done ? cta('View results', 'to_results', '', 'height:44px;display:inline-flex') : '<div style="display:flex;gap:10px"><button type="button" class="cta" data-a="run_toggle" style="height:44px;padding:0 24px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px">' + (paused ? 'Resume' : 'Pause') + '</button><button type="button" data-a="run_stop" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">Stop and keep results</button></div>';
  const note = paused ? '<div style="display:flex;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><span style="color:var(--warn);display:flex">' + svg('M12 21a9 9 0 1 0 0-18 9 9 0 0 0 0 18zM12 8v5M12 16h.01', 20, 2) + '</span><span style="flex-grow:1">' + (busy ? 'Pausing: pair ' + (r.i + 1) + ' of ' + r.total + ' is being calculated. It finishes and is saved, then the run waits.' : 'Paused with ' + r.done + ' of ' + r.total + ' pairs saved. Pair ' + (r.i + 1) + ' starts when you press Resume.') + '</span></div>' : '';
  const rows = S.pairs.map((p, i) => { const res = r.results[i], state = res ? (res.ok ? 'SAVED' : (r.lo || [])[i] ? 'LEFT OUT' : 'FAILED') : (i === r.i && !done && busy ? (paused ? 'FINISHING' : 'RUNNING') : (stopped ? 'NOT RUN' : 'QUEUED')); const dn = state === 'SAVED', run = state === 'RUNNING', pa = state === 'FINISHING', bad = state === 'FAILED';
    return '<div style="display:flex;align-items:center;gap:14px;padding:12px 0;border-top:1px solid var(--line)"><span style="flex:none;width:12px;height:12px;border-radius:50%;box-sizing:border-box;background:' + (dn ? 'var(--accent)' : 'transparent') + ';border:2px solid ' + (dn || run ? 'var(--accent)' : (pa || bad ? 'var(--warn)' : 'var(--mute)')) + '"></span><span style="flex-grow:1;color:' + (state === 'QUEUED' ? 'var(--mute)' : 'var(--text)') + '">Pair ' + (i + 1) + ': ' + esc(p.exName + ' → ' + p.outName) + '</span><span class="mono" style="font-size:12px;color:' + (dn || run ? 'var(--accent)' : (pa || bad ? 'var(--warn)' : 'var(--mute)')) + '">' + state + (res && res.finished ? ' · ' + res.finished + (res.secs != null ? ' · ' + fmtDur(res.secs) : '') : '') + '</span></div>'; }).join('');   // Round 80: finish time and duration as the engine measured them
  const sw = (label, key) => { const on = !!(S.settings && S.settings[key]); return '<div style="display:flex;justify-content:space-between;align-items:center;gap:12px"><span>' + label + '</span><button type="button" role="switch" aria-checked="' + on + '" aria-label="' + label + '" data-a="toggle" data-v="' + key + '" style="flex:none;width:44px;height:26px;border-radius:13px;border:0;padding:0;position:relative;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;left:' + (on ? '21px' : '3px') + ';width:20px;height:20px;border-radius:50%;background:#fff"></span></button></div>'; };
  const log = r.log.length ? '<div role="log" aria-label="Activity" tabindex="0" style="max-height:420px;overflow-y:auto">' + r.log.slice().reverse().map((x) => (/did not finish|failed|No method finished/.test(x) ? '<span aria-label="problem" style="color:var(--warn);font-weight:700">' + IC_NO + '</span> ' : '') + esc(x)).join('<br>') + '</div>' : 'Waiting to start…';   // Round 80: every entry, each with its clock time; Round 98: newest first
  const asleep = r.asleep ? '<div role="status" style="padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--line);font-size:13px"><span class="mono" style="font-size:11px;color:var(--accent)">WHILE THE WINDOW WAS ASLEEP</span><div style="margin-top:6px">' + esc(r.asleep) + '</div></div>' : '';
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:620px">' + eyebrow('STEP 5 OF 7 · RUN') + h1(title) + sub(subt) + '</div>' + btns + '</header>' + note + asleep +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start"><section style="flex:999 1 480px;min-width:0;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:12px"><span class="mono" style="font-size:36px;font-weight:500;letter-spacing:-0.04em">' + pct + '%</span><span class="mono" style="font-size:12px;color:var(--mute)">' + r.done + ' of ' + r.total + ' pairs saved</span></div><div style="height:8px;border-radius:4px;background:var(--line);margin-bottom:24px"><div style="height:8px;border-radius:4px;width:' + pct + '%;background:' + (paused ? 'var(--warn)' : 'var(--accent)') + '"></div></div>' + rows + '</section>' +
    '<aside style="flex:1 1 300px;max-width:380px;display:flex;flex-direction:column;gap:16px"><div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute)">Elapsed</div>' + (() => { const e = etaParts(); return '<div id="eta" class="mono" style="font-size:28px;font-weight:500;letter-spacing:-0.03em;margin-top:4px;white-space:nowrap">' + esc(e[0]) + '</div>' + (e[1] ? '<div style="font-size:12px;color:var(--mute);margin-top:4px">' + esc(e[1]) + '</div>' : ''); })() + '</div>' +
    '<div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:14px">' + sw('Keep computer awake', 'awake') + (S.lab ? '' : sw('Notify me when finished', 'notify')) + '<div style="font-size:12px;color:var(--mute)">Same inputs always give the same numbers, so a resumed run matches an uninterrupted one.</div></div>' +
    '<div style="padding:20px;border-radius:16px;background:var(--panel2);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute);margin-bottom:8px">Activity</div><div class="mono" style="font-size:12px;line-height:1.7;color:var(--mute)">' + log + '</div></div></aside></div>' + (S.lives.run && S.lives.run.lines.length ? '<section style="display:flex;flex-direction:column;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600;padding:0 4px">What is happening now</h2>' + vLive('Running the analysis.', 'Each pair is saved as soon as it finishes. You can leave this screen; the work continues.', false, 'run') + '</section>' : '') + demoNote();
  return frame('study', 'run', main);
}

// ---- results ----------------------------------------------------------------------------------------------------------
const pairHas = (p) => !!(p && p.folder && S.payloads[p.folder]);   // Round 136 (A-519): the button of a pair without results did nothing and gave no reason
function curPair() { const p = S.pairs[S.rp]; if (p && p.folder && S.payloads[p.folder]) return p; const k = S.pairs.findIndex((q) => q.folder && S.payloads[q.folder]); if (k >= 0) { S.rp = k; return S.pairs[k]; } return p; }   // Round 97: a failed first pair does not hide the saved ones
function curPay() { const p = curPair(); return p ? S.payloads[p.folder] : null; }
// Round 118 (I-75 to I-77): the methods a pair's saved results come from (not the detectors' sensitivity-only steps), so reruns and
// sensitivity sets use the primary method set and never a smaller one left on the Methods screen
function pairRan(p) { const pay = p && p.folder ? S.payloads[p.folder] : null; return ((pay && pay.methods_run) || []).filter((m) => m !== 'steiger' && m !== 'loo' && METHODS.some((x) => x.id === m && x.built && !!x.mv === !!(p && p.mv))); }
function sensMethods(p) { const r = pairRan(p); return (r.length ? r : S.methods).filter((m) => m !== 'steiger' && METHODS.find((x) => x.id === m && x.built)); }
// Round 118 (I-93): results whose saved data fail the dataset checks are marked not valid (and block the package); results saved by a
// build that did not record itself are flagged, since later fixes change some numbers. Round 119 (I-115): a pair just run takes this
// build at once (the screen's copy of the pair had only its folder until the study was reopened, so a fresh run showed the note)
function badPairs() { return S.pairs.filter((p) => p.folder && S.payloads[p.folder] && S.payloads[p.folder].data_check); }
function dataNote(pay, pair) { const dc = pay && pay.data_check, old = pair && pair.folder && !pair.build;
  const od = pay && pay.outdated ? [].concat(pay.outdated.methods || []) : [];   // Round 134 (A-163)
  return scaleNote(pay, pair) + (od.length ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">OUTDATED</span> ' + esc(od.join(', ')) + (od.length === 1 ? ': this saved result' : ': these saved results') + ' can be wrong because of a fault of MR Studio that has been corrected. Run the pair again (Methods, then Run analysis) before you use ' + (od.length === 1 ? 'it' : 'them') + '. The reason is in the notes on the methods.</div>' : '') + (dc ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">NOT VALID</span> The saved data of this pair fail the dataset checks, so these results must not be used. ' + esc(dc.text) + ' Run the pair again with a checked dataset (Data, then Check).</div>' : '') +
    (old ? '<div style="padding:10px 16px;border-radius:12px;border:1px solid var(--line);font-size:12px;color:var(--mute)">These results were saved by an earlier build of MR Studio that did not record itself. Fixes since then (proxies of the joint variant sets, settings carried over between studies) can change some numbers, so run the pair again before publishing.</div>' : ''); }
// Round 119 (I-291, option 3): a pair keeps its results when a dataset of it is converted to log odds ratios (or the conversion is undone)
// after it ran; they are marked here until the pair runs again. Pairs saved before the record existed ran on the values as reported
function scaleStale(pay, pair) { if (!pay || !pair || !pair.folder) return []; const ran = pay.ds_scale || {}, cat = S.cat ? (S.cat.exposures || []).concat(S.cat.outcomes || []) : [];
  const ids = Array.from(new Set([].concat(pair.ex, pair.out).filter((i) => typeof i === 'string' && i.indexOf('lib:') === 0)));
  return ids.map((id) => { const c = cat.find((r) => r.id === id); if (!c) return null; const now = c.conv || '', then = ran[id] || ''; return now === then ? null : { name: c.name, now: now, then: then }; }).filter(Boolean); }
function scaleNote(pay, pair) { const L = scaleStale(pay, pair); if (!L.length) return '';
  const one = (x) => x.now && !x.then ? esc(x.name) + ' was converted from the 0/1 scale to log odds ratios on ' + esc(x.now) + ', after this pair ran, so these results still use the 0/1-scale values.'
    : !x.now ? 'These results used ' + esc(x.name) + ' converted to log odds ratios (' + esc(x.then) + '); the conversion was undone, so the dataset has its original 0/1-scale values again.'
    : esc(x.name) + ' was converted again on ' + esc(x.now) + ', after this pair ran on its conversion of ' + esc(x.then) + '.';
  return '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">SCALE CHANGED</span> ' + L.map(one).join(' ') + ' Run the pair again before publishing.</div>'; }
// Round 136 (A-485): a method that the last run left out with a reason cannot run on this pair, so it is not offered again
function earlierOf(pay) { const e = pay && pay.earlier; if (!e) return null; const no = [].concat(pay.left_out || []).map((f) => f.method), nm = [].concat(e.names || []);
  const k = [].concat(e.dropped || []).map((id, i) => [id, nm[i]]).filter((x) => no.indexOf(x[0]) < 0);
  return k.length ? { run: e.run, dropped: k.map((x) => x[0]), names: k.map((x) => x[1]) } : null; }
function earlierNote(pay) { const e = earlierOf(pay); if (!e) return '';
  return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2)"><span class="mono" style="font-size:11px;color:var(--warn)">METHODS CHANGED</span><span style="flex:1 1 320px;font-size:13px">The last run of this pair no longer has ' + esc(e.names.join(', ')) + ', which the run before it had (kept in archive/' + esc(e.run) + '). The report and the package describe the current run only.</span><button type="button" data-a="restore_methods" style="height:32px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Run again with them</button></div>'; }
// Round 141 (A-608, A-609): a method can run and give no number (null). Comparisons and Number() read null as 0, so an empty P value was 'below 0.05' and an empty estimate was drawn as 0.
const has = (x) => x != null && x !== '' && isFinite(Number(x)), below = (x, y) => has(x) && Number(x) < y, hasCI = (e) => has(e.ci_lower) && has(e.ci_upper);
function causal(pay) { return (pay.estimates || []).filter((e) => e.estimand === 'causal_effect' && has(e.estimate)); }
function eggerIc(pay, m) { return ((pay && pay.estimates) || []).find((e) => e.method === (m || 'egger') && e.estimand === 'pleiotropy_intercept' && has(e.estimate)); }
// Round 75b: every number in a results table names its parameter (estimate, confidence interval, P value, statistic).
const ciP = (lev) => String(Number((100 * Number(lev || 0.95)).toFixed(3)));   // Round 134 (A-284): 98.33 was cut to 98.3, and 99.5 read 100 in some texts
const ciL = (lev) => ciP(lev) + '% CI';
const KEY = (t) => '<div style="font-size:11px;font-weight:400;color:var(--mute);white-space:nowrap;margin-top:2px">' + t + '</div>';
const LB = (t) => '<span style="color:var(--mute);font-size:11px">' + t + '</span> ';
// Round 118 (I-103, I-104): 3 to 5 evenly spaced round ticks inside the axis, always with 0 when 0 is in range
function niceTicks(lo, hi) { const span = hi - lo; if (!(span > 0)) return [0]; let best = null;
  [1, 2, 2.5, 5].forEach((m) => { for (let e = -12; e <= 9; e++) { const st = m * Math.pow(10, e), a = Math.ceil(lo / st - 1e-9), b = Math.floor(hi / st + 1e-9), n = b - a + 1; if (n >= 3 && n <= 5 && (!best || st < best.st)) best = { st: st, a: a, b: b }; } });
  if (!best) return [lo, 0, hi].filter((v) => v >= lo && v <= hi); const out = []; for (let k = best.a; k <= best.b; k++) out.push(Number((k * best.st).toPrecision(12))); return out; }
// Round 134 (A-276): as many decimals as the steps need (0.00025, 0.00050 and 0.00075 read 0.0003, 0.0005 and 0.0008); more than six in scientific form
function tickTxt(v, T) { const st = T.length > 1 ? Math.abs(T[1] - T[0]) : 1; let d = 0; while (d < 14 && T.some((t) => Math.abs(Number(t.toFixed(d)) - t) > st * 1e-3)) d++;
  return d <= 6 ? Number(v).toFixed(d) : Number(v) === 0 ? '0' : Number(Number(v).toPrecision(4)).toExponential(); }
// Round 118 (I-103): one number of decimals for a whole table, set by its smallest standard error (from the CI width): 3, or more for
// precise estimates, so every row reads the same way
function tabDig(rows) { const se = rows.map((r) => (Number(r.ci_upper) - Number(r.ci_lower)) / 3.92).filter((v) => isFinite(v) && v > 0); if (!se.length) return 3; return Math.max(3, Math.min(6, 1 - Math.floor(Math.log10(Math.min.apply(null, se))))); }
function forest(pay) {
  const rows = causal(pay); if (!rows.length) return '<div style="color:var(--mute)">No estimates for this pair.</div>';
  const ends = (rows, k) => rows.filter(hasCI).map((r) => Number(r[k])).concat(rows.map((r) => Number(r.estimate)));
  let lo = Math.min(0, ...ends(rows, 'ci_lower')), hi = Math.max(0, ...ends(rows, 'ci_upper')); const pad = (hi - lo) * 0.08 || 0.1; lo -= pad; hi += pad;
  const P = (v) => (v - lo) / (hi - lo) * 100, TK = niceTicks(lo, hi), ticks = TK.map((v) => [v, P(v)]);
  const lor = rows[0] && rows[0].scale === 'log_or', lev = rows[0] && rows[0].ci_level, dT = tabDig(rows);
  const hd = '<div style="display:flex;gap:12px;font-size:11px;color:var(--mute);padding-bottom:4px;border-bottom:1px solid var(--line)"><div style="flex:none;width:120px">Method</div><div style="flex-grow:1;min-width:140px">Estimate with its ' + ciL(lev) + ' (dashed line: no effect)</div><div style="flex:none;width:480px;text-align:right">' + (lor ? 'OR (' + ciL(lev) + ') · log OR · SE of log OR' : 'β (' + ciL(lev) + ') · SE') + ' · P · n variants</div></div>';
  const body = hd + rows.map((r, i) => '<div style="display:flex;align-items:center;height:38px;gap:12px"><div style="flex:none;width:120px;font-size:13px">' + esc(MSHORT(r.method)) + '</div><div style="flex-grow:1;position:relative;height:38px;min-width:140px"><div style="position:absolute;top:0;bottom:0;width:0;border-left:1px dashed var(--mute);left:' + P(0) + '%"></div><div style="position:absolute;top:18px;height:2px;border-radius:1px;background:' + (MCOL[r.method] || 'var(--mute)') + ';left:' + P(r.ci_lower) + '%;width:' + (P(r.ci_upper) - P(r.ci_lower)) + '%"></div><div style="position:absolute;top:12px;width:14px;height:14px;margin-left:-7px;border-radius:50%;box-sizing:border-box;border:3px solid var(--panel);background:' + (MCOL[r.method] || 'var(--text)') + ';left:' + P(r.estimate) + '%"></div></div><div class="mono" style="flex:none;width:480px;white-space:nowrap;text-align:right;font-size:12px;color:var(--mute)">' + (lor ? '<span style="color:var(--text)">' + fx(Math.exp(r.estimate), dT) + '</span> (' + ciN(r.ci_lower, r.ci_upper, dT, true) + ') · ' + fx(Number(r.estimate), dT) : '<span style="color:var(--text)">' + fx(Number(r.estimate), dT) + '</span> (' + ciN(r.ci_lower, r.ci_upper, dT, false) + ')') + (r.se != null && isFinite(r.se) ? ' · SE ' + fx(Number(r.se), Math.max(dT, 3)) : '') + (r.p == null || isNaN(r.p) ? ' · no P value' : ' · P ' + fpr(r.p, r.p_resolution)) + (r.n_ivs_used != null ? ' · n ' + r.n_ivs_used : '') + '</div></div>').join('');   // Round 119 (I-335 SE, I-329 n per method)
  const ax = '<div class="mono" style="position:relative;height:18px;margin:6px 492px 0 132px;font-size:11px;color:var(--mute)">' + ticks.map((t) => '<span style="position:absolute;left:' + t[1] + '%;transform:translateX(-50%)">' + tickTxt(t[0], TK) + '</span>').join('') + '</div>';
  const none = Array.from(new Set((pay.estimates || []).filter((e) => e.estimand === 'causal_effect' && !has(e.estimate)).map((e) => e.method))).filter((m) => !rows.some((r) => r.method === m)).map(MSHORT);
  return '<div style="overflow-x:auto"><div style="min-width:764px">' + body + ax + '</div></div>' + (none.length ? '<div role="note" style="font-size:12px;color:var(--mute);margin-top:8px">' + esc(none.length > 1 ? none.slice(0, -1).join(', ') + ' and ' + none[none.length - 1] : none[0]) + ' ran but gave no estimate for these variants, so ' + (none.length === 1 ? 'it is' : 'they are') + ' not drawn and not counted in the agreement between the methods.</div>' : '');
}
function shortNm(s, n) { s = String(s || ''); return s.length <= n ? s : s.slice(0, n - 1).replace(/[\s(,;:-]+$/, '') + '\u2026'; }   // Round 122 (I-445)
function scatter(pay) {
  const v = (pay.variants || []).filter((x) => x.keep); if (!v.length) return '';
  const sd = scrDrop(scrKey(curPair() || {})), pts = v.map((x) => { const s = x.bx < 0 ? -1 : 1, g = sig4; return [x.bx * s, x.by * s, isPal(x), sd.indexOf(x.id) >= 0, x.id, x.id + ': beta exposure ' + g(x.bx) + ' (SE ' + g(x.sx) + '), beta outcome ' + g(x.by) + ' (SE ' + g(x.sy) + '), F ' + fStat(isFinite(x.bx / x.sx) ? (x.bx / x.sx) * (x.bx / x.sx) : NaN) + '. Click to select.']; });   // Round 119 (I-118 O): variants a saved screen choice drops as open squares   // Round 119 (I-127D): palindromic variants as orange triangles
  const W = 460, Hh = 290, xm = Math.max(...pts.map((p) => p[0])) * 1.1, yr = yRange(pts.map((p) => p[1]), causal(pay).map((e) => e.method === 'egger' ? (eggerIc(pay) || {}).estimate : lineIc(pay, e.method))), ymax = yr[1], ymin = yr[0];
  // Round 119 (I-248): tick values and axis titles (the card had neither); the plot area leaves room for them
  const TY = niceTicks(ymin, ymax), PL = Math.max(54, 24 + 6.1 * Math.max(...TY.map((v) => tickTxt(v, TY).length))), PB = 36, PT = 8, PR = 8, X = (x) => PL + x / xm * (W - PL - PR), Y = (y) => Hh - PB - (y - ymin) / (ymax - ymin) * (Hh - PB - PT);   // Round 137 (A-571): room for the longest number
  const TX = niceTicks(0, xm), pr = dispPair(curPair() || {});   // Round 122 (I-440): the names of the page title
  const axes = TX.map((v) => '<line x1="' + X(v) + '" y1="' + (Hh - PB) + '" x2="' + X(v) + '" y2="' + (Hh - PB + 4) + '" stroke="var(--mute)"/><text x="' + X(v) + '" y="' + (Hh - PB + 15) + '" text-anchor="middle" font-size="10" fill="var(--mute)" class="mono">' + tickTxt(v, TX) + '</text>').join('') +
    TY.map((v) => '<line x1="' + (PL - 4) + '" y1="' + Y(v) + '" x2="' + PL + '" y2="' + Y(v) + '" stroke="var(--mute)"/><text x="' + (PL - 6) + '" y="' + (Y(v) + 3) + '" text-anchor="end" font-size="10" fill="var(--mute)" class="mono">' + tickTxt(v, TY) + '</text>').join('') +
    '<line x1="' + PL + '" y1="' + (Hh - PB) + '" x2="' + (W - PR) + '" y2="' + (Hh - PB) + '" stroke="var(--mute)"/><text x="' + ((PL + W - PR) / 2) + '" y="' + (Hh - 4) + '" text-anchor="middle" font-size="11" fill="var(--mute)"><title>' + esc(pr.exName || '') + '</title>Variant effect on the exposure, ' + esc(shortNm(pr.exName, 28)) + ' (oriented positive)</text>' +
    '<text transform="translate(11 ' + ((PT + Hh - PB) / 2) + ') rotate(-90)" text-anchor="middle" font-size="11" fill="var(--mute)"><title>' + esc(pr.outName || '') + '</title>Effect on the outcome, ' + esc(shortNm(pr.outName, 24)) + '</text>';
  const iv = causal(pay).find((e) => e.method === 'ivw_mre'), eg = causal(pay).find((e) => e.method === 'egger'), ic = eggerIc(pay);   // Round 103: MR-Egger's own intercept (MR-GRIP and bootstrap MR-Egger have one too)
  const line = (a, b, st) => { const c = clipLn(Number(a), Number(b), xm, ymin, ymax); return c ? '<line x1="' + X(c[0]) + '" y1="' + Y(Number(a) + b * c[0]) + '" x2="' + X(c[1]) + '" y2="' + Y(Number(a) + b * c[1]) + '" ' + st + '/>' : ''; };
  // Round 119 (I-330): one list of the drawn lines feeds both the plot and its key, each method with its own dash pattern and its slope in the
  // key (lines that lie on top of each other are told apart by the numbers); methods without a line say why; point symbols have their key
  const DASH = ['2 4', '8 4', '1 3', '10 3 2 3', '5 2', '12 4 2 4'], DL = [];
  if (iv) DL.push({ m: 'ivw_mre', a: 0, b: iv.estimate, col: 'var(--accent)', w: 3, dash: '' });
  if (eg && ic) DL.push({ m: 'egger', a: ic.estimate, b: eg.estimate, col: 'var(--warn)', w: 3, dash: '6 5' });
  causal(pay).filter((e) => ['ivw_mre', 'egger', 'radegger'].indexOf(e.method) < 0).forEach((e, i) => { const a = lineIc(pay, e.method); if (a != null) DL.push({ m: e.method, a, b: e.estimate, col: MCOL[e.method] || 'var(--mute)', w: 2.5, dash: DASH[i % DASH.length] }); });
  const nd = causal(pay).filter((e) => !DL.some((d) => d.m === e.method)).map((e) => esc(MSHORT(e.method)) + (e.method === 'radegger' ? ' (its slope and intercept are on the radial, weighted scale)' : e.method.indexOf('egger') === 0 ? ' (no intercept saved)' : e.method === 'rucker' ? ' (no single intercept, or none saved)' : ''));
  const sw = (d) => '<svg width="24" height="8" aria-hidden="true"><line x1="1" y1="4" x2="23" y2="4" stroke="' + d.col + '" stroke-width="' + d.w + '"' + (d.dash ? ' stroke-dasharray="' + d.dash + '"' : '') + '/></svg>';
  const key = '<div style="display:flex;flex-wrap:wrap;gap:6px 16px;margin-top:14px;font-size:12px;color:var(--mute)">' + DL.map((d) => '<span style="display:flex;align-items:center;gap:6px">' + sw(d) + esc(MSHORT(d.m)) + ' <span class="mono">slope ' + fx(d.b, 3) + (d.m === 'grip' ? ', placed at the mean distance of the variants' : d.a ? ', intercept ' + fx(d.a, 4) : '') + '</span></span>').join('') +
    '<span style="display:flex;align-items:center;gap:6px"><svg width="10" height="10" aria-hidden="true"><circle cx="5" cy="5" r="3.5" fill="var(--text)" opacity=".8"/></svg>variant</span>' +
    (pts.some((p) => p[2] && !p[3]) ? '<span style="display:flex;align-items:center;gap:6px"><svg width="10" height="10" aria-hidden="true"><path d="M5 0.5 l4 7.5 h-8 z" fill="#b8590b"/></svg>palindromic variant (A/T or C/G)</span>' : '') +
    (pts.some((p) => p[3]) ? '<span style="display:flex;align-items:center;gap:6px"><svg width="10" height="10" aria-hidden="true"><rect x="1" y="1" width="8" height="8" fill="none" stroke="#6a3fb5" stroke-width="1.6"/></svg>dropped by a saved screen choice</span>' : '') +
    '<span style="flex-basis:100%">' + DL.length + ' of ' + causal(pay).length + ' methods drawn as lines' + (nd.length ? '; not drawn: ' + nd.join(', ') : '') + '. x: variant effect on the exposure; y: on the outcome; oriented to a positive exposure effect.</span></div>';
  // Round 119 (I-356, Windows tester 21 Dec): the plot fills its card and is centred (it was a fixed 460 x 290 box at the left)
  return '<div style="padding-bottom:4px;display:flex;justify-content:center"><svg viewBox="0 0 ' + W + ' ' + Hh + '" role="img" aria-label="Scatter plot of variant effects with fitted lines" style="display:block;width:100%;max-width:680px;height:auto;min-width:300px"><line x1="' + PL + '" y1="' + Y(0) + '" x2="' + (W - PR) + '" y2="' + Y(0) + '" stroke="var(--line)"/><line x1="' + PL + '" y1="' + PT + '" x2="' + PL + '" y2="' + (Hh - PB) + '" stroke="var(--mute)"/>' + axes +
    pts.slice().sort((p, q) => (p[2] || p[3] ? 1 : 0) - (q[2] || q[3] ? 1 : 0)).map((p) => { const sel = ' data-snp="' + esc(p[4]) + '" data-a="selvar" data-v="' + esc(p[4]) + '" style="cursor:pointer"'; return p[3] ? '<rect x="' + (X(p[0]) - 4) + '" y="' + (Y(p[1]) - 4) + '" width="8" height="8" fill="none" stroke="#6a3fb5" stroke-width="1.6" data-stroke="#6a3fb5" data-sw="1.6"' + sel + '><title>' + esc(p[5]) + ' This variant is dropped by a saved screen choice.</title></rect>' : p[2] ? '<path d="M' + X(p[0]) + ' ' + (Y(p[1]) - 4.5) + ' l4 7.5 h-8 z" fill="#b8590b"' + sel + '><title>' + esc(p[5]) + ' This variant is palindromic (A/T or C/G).</title></path>' : '<circle cx="' + X(p[0]) + '" cy="' + Y(p[1]) + '" r="3.5" fill="var(--text)" opacity=".8"' + sel + '><title>' + esc(p[5]) + '</title></circle>'; }).join('') + DL.map((d) => line(d.a, d.b, 'stroke="' + d.col + '" stroke-width="' + d.w + '"' + (d.dash ? ' stroke-dasharray="' + d.dash + '"' : '') + ' stroke-linecap="round"')).join('') + '</svg></div>' + key;
}
// Round 103: results of the sign concordance test and Rucker's model selection, which have no row in the forest plot.
// Round 131 (A-039): what did not finish, what to read with care and what was left out, for two-sample and multivariable results
function runNotes(pay) { const out = [];
  // Round 112: methods whose script stopped with an error; until now only the Run log named them
  const why = (f) => f.reason ? f.reason + '. ' + (f.remedy || '') : 'it stopped with an error' + (f.msg ? ': ' + f.msg : '') + '.';   // Round 113: the reason and what to do come from the engine
  const fl = [].concat(pay.failed || []);
  if (fl.length) out.push(['Did not finish', fl.map((f) => (f.method_name || f.method) + ': ' + why(f)).join(' ') + ' The full messages are in 03_console/run_all_console.txt of the pair folder.']);
  const mn = [].concat(pay.method_notes || []);   // Round 131 (A-036, A-038)
  if (mn.length) out.push(['Read with care', mn.map((f) => f.method_name + ': ' + f.text.replace(/([^.])$/, '$1.')).join(' ')]);
  const lo = [].concat(pay.left_out || []);   // Round 129 (A-004)
  if (lo.length) out.push(['Left out before the run', lo.map((f) => (f.method_name || f.method) + ': ' + f.reason).join(' ')]);
  return out; }
function runNotesCard(pay) { const out = runNotes(pay); return !out.length ? '' : '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Notes on the methods</h2>' +
    out.map((x) => '<div style="display:flex;flex-direction:column;gap:2px;padding:10px 0;border-top:1px solid var(--line)"><span style="font-weight:550">' + esc(x[0]) + '</span><span style="color:var(--mute)">' + esc(x[1]) + '</span></div>').join('') + '</section>'; }
function methodResults(pay) {
  const dg = pay.diagnostics || [], g = (m, n) => dg.find((d) => d.method === m && d.name === n), out = [];
  const s = g('sign', 'sign_concordance'), k = s ? Number(s.df) : NaN;
  if (s && isFinite(Number(s.value)) && k > 0) { const same = Math.round((Number(s.value) / 2 + 0.5) * k); out.push(['Sign concordance test', same + ' of ' + k + ' variants (' + Math.round(100 * same / k) + '%) have associations with the exposure and the outcome in the same direction; binomial test P ' + pEq(Number(s.p)) + '.']); }
  const r = g('rucker', 'rucker_model'), qd = g('rucker', 'q_diff'), lab = { A: 'the fixed-effect IVW model', B: 'the random-effects IVW model', C: 'the fixed-effect MR-Egger model', D: 'the random-effects MR-Egger model' };
  if (r && lab[r.note]) out.push(['Rucker model selection', 'Chose ' + lab[r.note] + ' (model ' + r.note + ')' + (qd && qd.p != null && !isNaN(qd.p) ? '; the fall in Q from adding the MR-Egger intercept was ' + fx(Number(qd.value), 2) + ' (P ' + pEq(Number(qd.p)) + ')' : '') + '.']);
  // Round 112: the conditional likelihood ratio tests give an interval only, and MR-Clust gives clusters; neither has a forest plot row
  const nt = (d) => (d && d.note && d.note !== 'NA' ? String(d.note) : ''), clr = g('clr', 'clr_interval');
  if (clr && nt(clr)) { const ar = nt(g('clr', 'clr_ar_interval')), kk = nt(g('clr', 'clr_k_interval'));
    out.push(['Conditional likelihood ratio (CLR)', Math.round(pairLevel(pay) * 100) + '% confidence interval for the causal effect: CLR ' + nt(clr) + (ar ? '; Anderson-Rubin ' + ar : '') + (kk ? '; K test ' + kk : '') + '. These weak-instrument robust tests give an interval, not a single estimate, so they have no row in the forest plot.']); }
  const nc = g('mrclust', 'mrclust_n_clusters');
  if (nc) { const k = Number(nc.value), cl = dg.filter((d) => d.method === 'mrclust' && /^mrclust_cluster_[0-9]+$/.test(d.name)), cnt = (n) => { const d = g('mrclust', n); return d ? Number(d.value) : 0; };
    out.push(['MR-Clust', (k > 0 ? k + ' cluster' + (k === 1 ? '' : 's') + ': ' + cl.map((d) => 'mean ' + fx(Number(d.value), 3) + ' (' + d.df + ' variants)').join(', ') : 'No cluster was found') + '. Null cluster ' + cnt('mrclust_null') + ', junk cluster ' + cnt('mrclust_junk') + ', unassigned ' + cnt('mrclust_unassigned') + ' variants.' + (nt(nc) ? ' Rule: ' + nt(nc).split(';')[0] + '.' : '')]); }
  // Round 113: ConMix with few variants can give an interval that reaches its own estimate (the package defaults are kept)
  const cm = (pay.estimates || []).find((e) => e.method === 'conmix' && e.estimand === 'causal_effect'), cst = Number((g('conmix', 'conmix_grid_step') || {}).value) || 0.01;
  if (cm && (Math.abs(cm.ci_lower - cm.estimate) < cst / 2 || Math.abs(cm.ci_upper - cm.estimate) < cst / 2)) out.push(['Contamination mixture (ConMix)', 'Its interval reaches its own estimate (' + fx(Number(cm.estimate), 3) + ', interval ' + fx(Number(cm.ci_lower), 3) + ' to ' + fx(Number(cm.ci_upper), 3) + '). This happens when its likelihood is flat or its search range is too narrow, typically with few variants. Read this estimate with caution.']);
  runNotes(pay).forEach((x) => out.push(x));
  if (!out.length) return '';
  return '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Other method results</h2>' +
    out.map((x) => '<div style="display:flex;flex-direction:column;gap:2px;padding:10px 0;border-top:1px solid var(--line)"><span style="font-weight:550">' + esc(x[0]) + '</span><span style="color:var(--mute)">' + esc(x[1]) + '</span></div>').join('') +
    '<div style="font-size:12px;color:var(--mute);margin-top:8px">Every number from every method is in the Diagnostics sheet of the supplement workbook and in the pair folder (04_tables).</div></section>';
}
function pairLevel(pay) { const e = causal(pay)[0]; return e ? e.ci_level : 0.95; }
function diffSettings(pay, pair) {
  const st = pay.settings || {}, out = {}, ms0 = pair.methods || S.methods, ms = ms0.indexOf('steiger') < 0 && steigerInfo(pay) ? ms0.concat(['steiger']) : ms0;
  const show = (k, p, v) => (k === 'ci_level' ? ciP(v) + '%' : (p.type === 'enum' && p.value_labels && p.value_labels[v] ? p.value_labels[v] : String(v)));
  ms.forEach((m) => { const sch = S.schemas[m] || {}; Object.keys(sch).forEach((k) => { if (out[k] || st[k] == null) return; const p = sch[k], d = p.default;
    const same = p.type === 'enum' ? String(st[k]) === String(d) : Math.abs(Number(st[k]) - Number(d)) <= 1e-12 * Math.max(1, Math.abs(Number(d)));
    if (!same) out[k] = { label: p.label, now: show(k, p, st[k]), def: show(k, p, d) }; }); });
  return out;
}
function cmpBanner(pay, pair) {
  const df = diffSettings(pay, pair), ks = Object.keys(df); if (!ks.length) return '';
  const onlyCi = ks.length === 1 && ks[0] === 'ci_level', busy = S.cmpBusy === pair.folder;
  return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn)"><span class="mono" style="font-size:11px;color:var(--warn)">CUSTOMISED</span><span style="flex:1 1 320px">This pair was run with ' + ks.map((k) => esc(df[k].label.replace(/^[A-Z](?=[a-z])/, (c) => c.toLowerCase())) + ' ' + esc(df[k].now) + ' (default ' + esc(df[k].def) + ')').join(', ') + '. ' + (onlyCi ? 'The point estimates are the same; only the intervals differ.' : 'These settings can change the estimates, not only the intervals. The script in the pair folder records every setting.') + '</span><button type="button" class="ghost" data-a="compare" data-v="' + esc(pair.folder) + '" ' + (busy ? BZ : '') + ' style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">' + (busy ? 'Running with defaults…' : 'Compare with default') + '</button></div>';
}
function cmpPanel(pair) {
  if (!S.cmp || S.cmp.folder !== pair.folder) return '';
  const pay = curPay(), head = (t, last) => '<th style="padding:0 ' + (last ? '0' : '12px') + ' 8px 0;font-weight:500">' + t + '</th>';
  const rows = (S.cmp.rows || []).map((r) => { const e = causal(pay).find((x) => x.method === r.method); if (!e) return '';
    const dd = r.estimate - e.estimate, same = Math.abs(dd) < 1e-12 * Math.max(1, Math.abs(e.estimate)), lv = Math.round(pairLevel(pay) * 1000) / 10;
    return '<tr style="border-top:1px solid var(--line)"><td style="padding:8px 12px 8px 0;vertical-align:top">' + esc(MSHORT(r.method)) + '<div style="font-size:11px;color:var(--mute)">' + (r.ran ? 'Run again with defaults' : Math.abs(Number(e.ci_level || 0.95) - 0.95) > 1e-9 ? 'Same estimate, 95% interval recomputed' : 'Unchanged (its settings are the defaults)') + '</div></td>' +
      '<td class="mono" style="padding:8px 12px 8px 0;vertical-align:top">' + LB('β') + fx(e.estimate, 3) + '<div style="color:var(--mute)">' + seP(e.se) + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + '</div><div style="color:var(--mute)">P ' + fpr(e.p, e.p_resolution) + '</div></td>' +
      '<td class="mono" style="padding:8px 12px 8px 0;vertical-align:top">' + LB('β') + fx(r.estimate, 3) + '<div style="color:var(--mute)">' + seP(r.se) + '95% CI ' + fx(r.lo, 3) + ' to ' + fx(r.hi, 3) + '</div><div style="color:var(--mute)">P ' + fpr(r.p, e.p_resolution) + '</div></td>' +
      '<td class="mono" style="padding:8px 12px 8px 0;vertical-align:top;color:' + (same ? 'var(--mute)' : 'var(--warn)') + '">' + (same ? 'none' : (dd > 0 ? '+' : '') + fx(dd, 3)) + '<div style="color:var(--mute)">' + (r.n !== e.n_ivs_used ? r.n + ' variants (yours ' + e.n_ivs_used + ')' : r.n + ' variants') + '</div></td>' +
      '<td style="padding:8px 0;vertical-align:top;font-size:12px;color:var(--mute)">' + ((r.what || []).length ? r.what.map(esc).join('<br>') : 'Nothing differs') + '</td></tr>'; }).join('');
  const body = S.cmp.ok === false ? '<div style="color:var(--warn)">' + esc(S.cmp.msg || 'The comparison could not be run.') + '</div>' : (notRunText(S.cmp.left_out) ? '<div style="font-size:12px;color:var(--mute);margin-bottom:8px">' + esc(notRunText(S.cmp.left_out).replace('Not rerun in this set', 'Not possible with the default settings')) + '</div>' : '') + '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;min-width:640px;width:100%"><thead><tr style="color:var(--mute);text-align:left">' + head('Method') + head('Your settings' + KEY('β · CI · P')) + head('Default settings' + KEY('β · 95% CI · P')) + head('Change in estimate' + KEY('Δβ · variants used')) + head('What differs', 1) + '</tr></thead><tbody>' + rows + '</tbody></table></div><div style="font-size:12px;color:var(--mute);margin-top:10px">Methods whose only change is the confidence level keep the same estimate and standard error, so their default interval is recomputed from them. Every other method was run again from scratch with the default of each of its settings, in a temporary folder that is deleted afterwards. Your saved results and scripts are not changed.</div>';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:12px"><h2 style="margin:0;font-size:16px;font-weight:600">Compare with default settings</h2><button type="button" data-a="compare_close" style="border:0;background:transparent;color:var(--accent);font-weight:550">Close</button></div>' + body + '</section>';
}
// Round 45: bidirectional MR. The two directions are ordinary pairs; this panel reads them side by side.
// Round 95: the reverse of an OpenGWAS pair uses other downloads of the same two GWAS, so the two directions are matched by OpenGWAS dataset ID
function tkey(id) { if (!id || id.indexOf('lib:') !== 0) return id; const r = (S.lib || []).find((x) => x.trait === id.slice(4)), s = r && r.source; return s && (s.type === 'opengwas' || s.type === 'opengwas_vcf') && s.id ? 'ogw:' + s.id : id; }
function partnerOf(pair) { return pair ? S.pairs.find((q) => q !== pair && q.folder && !!q.rev !== !!pair.rev && tkey(q.ex) === tkey(pair.out) && tkey(q.out) === tkey(pair.ex)) : null; }
// Round 63: bidirectional constrained maximum likelihood (both directions at once), from the across-pairs script
function bcmlBlock(pair, q) {
  const fw = pair.rev ? q : pair, rows = (S.bcml || []).filter((r) => r.forward === fw.folder && r.version === 'S.DP'), er = (S.bcmlErr || {})[fw.folder];
  if (!rows.length) return er && er.error ? '<div style="font-size:13px;color:var(--warn)">Bidirectional MR-cML: ' + esc(er.error) + '</div>' : (S.bcmlMsg ? '<div style="font-size:13px;color:var(--warn)">Bidirectional MR-cML: ' + esc(S.bcmlMsg) + '</div>' : '');
  const X = fw.exName, Y = fw.outName, g = (m, d) => rows.find((r) => r.method === m && r.direction === d), f = (r) => r ? 'β ' + fx(r.estimate, 3) + ' (' + seP(r.se) + ciL(r.ci_level) + ' ' + CI(r.ci_lower, r.ci_upper, 3) + '), P ' + fp(r.p) : '–';
  return '<div style="display:flex;flex-direction:column;gap:4px;font-size:13px;border-top:1px solid var(--line);padding-top:10px"><div style="font-size:12px;color:var(--mute)">Both directions at once, robust to correlated pleiotropy (' + rows[0].variants + ' variants; with screening and data perturbation)</div>' +
    ['BiDirMRcML', 'BiDirCDcML'].map((m) => '<div><b>' + m + '</b>' + (m === 'BiDirCDcML' ? ' (per SD)' : '') + ': ' + esc(X + ' → ' + Y) + ' ' + f(g(m, 'XtoY')) + '; ' + esc(Y + ' → ' + X) + ' ' + f(g(m, 'YtoX')) + '</div>').join('') +
    (rows[0].was ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(rows[0].was) + '</div>' : '') +   // Round 134 (A-182)
    ([].concat(rows[0].scale_stale || []).length ? '<div role="alert" style="font-size:12px;color:var(--warn)"><span class="mono" style="font-size:11px">SCALE CHANGED</span> The scale of ' + esc([].concat(rows[0].scale_stale).join(' and ')) + ' changed after both directions ran. Run both pairs again before publishing.</div>' : '') + '</div>';   // Round 119 (I-296)
}
// Round 134 (A-239): the number of tests of the study, counted as mt_table() in R does
function mtCount() { return (S.pairs || []).reduce((n, p) => { const y = p.folder && !p.med && (S.payloads || {})[p.folder]; return n + (y ? (y.estimates || []).filter((e) => p.mv ? e.method === 'mvivw' && e.estimand === 'direct_effect' : e.method === 'ivw_mre' && e.estimand === 'causal_effect').length : 0); }, 0); }
function mtSay(ps, labs) { const m = mtCount(); if (m < 2 || !ps.some((p) => p < 0.05)) return ''; const a = 0.05 / m, s0 = ps.map((p) => p < 0.05), s1 = ps.map((p) => p < a), k = s1.filter(Boolean).length;
  return ' At the level corrected for the ' + m + ' tests of the study (P below ' + Number(a.toPrecision(3)) + '), ' + (!k ? 'neither direction is clear' : s0.every((x, i) => x === s1[i]) ? 'this does not change' : 'only the effect of ' + labs[s1.indexOf(true)] + ' remains clear') + '.'; }
function dirSection(pair, pay) {
  const q = partnerOf(pair), qp = q && S.payloads[q.folder]; if (!q || !qp) return '';
  const iv = (p) => (p.estimates || []).find((e) => e.method === 'ivw_mre' && e.estimand === 'causal_effect'), a = iv(pay), b = iv(qp); if (!a || !b) return '';
  const sa = below(a.p, 0.05), sb = below(b.p, 0.05), X = pair.exName, Y = pair.outName;
  const verdict = sa && !sb ? 'Clear for ' + X + ' on ' + Y + ' only' : !sa && sb ? 'Clear for ' + Y + ' on ' + X + ' only' : sa && sb ? 'Both directions' : 'Neither direction';
  const say = sa && !sb ? 'The evidence supports ' + X + ' affecting ' + Y + '. The reverse direction is not clear, which does not show that it is absent: compare the two intervals.' : !sa && sb ? 'The evidence supports ' + Y + ' affecting ' + X + '. The other direction is not clear, which does not show that it is absent: compare the two intervals. An association of ' + X + ' with ' + Y + ' may reflect reverse causation.' :
    sa && sb ? 'Both directions give P below 0.05. This can mean a feedback loop or pleiotropy shared by the two sets of instruments; neither direction is clearly causal on this evidence.' : 'Neither direction gives P below 0.05.';
  const ids = (p) => (p.variants || []).filter((v) => v.keep).map((v) => v.id), A = ids(pay), sh = ids(qp).filter((x) => A.indexOf(x) >= 0).length;
  const row = (lab, e) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:10px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + 'β ' + fx(e.estimate, 3) + ' <span style="color:var(--mute)">(' + seP(e.se) + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + ') · P ' + fp(e.p) + ' · ' + e.n_ivs_used + ' instruments</span></span></div>';
  const both = sa && sb;
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (both || (!sa && sb) ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:10px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Direction of effect, both ways</h2><span class="mono" style="font-size:11px;color:' + (both || (!sa && sb) ? 'var(--warn)' : 'var(--accent)') + '">' + esc(verdict.toUpperCase()) + '</span></div>' +
    row(X + ' → ' + Y + ' (IVW)', a) + row(Y + ' → ' + X + ' (IVW)', b) + '<div style="font-size:13px">' + esc(say + mtSay([Number(a.p), Number(b.p)], [X + ' on ' + Y, Y + ' on ' + X])) + '</div>' +
    '<div style="font-size:12px;color:var(--mute)">' + (sh ? sh + ' variant' + (sh === 1 ? ' is an instrument' : 's are instruments') + ' in both directions; such variants can create an apparent effect both ways. ' : 'No variant is an instrument in both directions. ') + 'Genetic correlation (LDSC) and LHC-MR need full summary statistics and are run separately.</div>' + bcmlBlock(pair, q) +
    '<div><button type="button" data-a="to_pair" data-v="' + esc(q.folder) + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">Open ' + esc(Y + ' → ' + X) + '</button></div></section>';
}
// Round 64: LD score regression for the pair (heritability of each trait, genetic correlation, intercepts). Needs the full GWAS of both.
function ldscSection(pair) {
  if (!pair || pair.mv || !pair.folder) return '';
  S.ldsc = S.ldsc || {}; const L = S.ldscRef, R = S.ldsc[pair.folder];
  if (R === undefined) { S.ldsc[pair.folder] = null; send('ldsc_get', { folder: pair.folder }); if (!L) send('ldsc_status', {}); }
  const X = pair.exName, Y = pair.outName, btn = (lab, a, dis) => '<button type="button" data-a="' + a + '"' + (dis ? ' disabled' : '') + ' style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  const head = '<div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Genetic correlation (LD score regression)</h2><span class="mono" style="font-size:11px;color:var(--mute)">GenomicSEM · HapMap3 variants</span></div>';
  const box = (inner) => '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + head + inner + '</section>';
  const rows = (R && R.rows) || [];
  if (rows.length) {
    const g = (q, t) => rows.find((r) => r.quantity === q && (t == null || r.trait === t)) || {}, v = (r, d) => 'estimate ' + fx(r.estimate, d) + ' <span style="color:var(--mute)">(SE ' + fx(r.se, d) + ')</span>';
    const line = (lab, val) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + val + '</span></div>';
    const rg = g('rg'), ci = g('cross_trait_intercept'), hx = g('h2', X), hy = g('h2', Y);
    return box(line('Genetic correlation, ' + X + ' and ' + Y, v(rg, 3) + ' · P ' + fp(rg.p)) + line('SNP heritability, ' + X + ' (' + (hx.scale || 'observed') + ' scale)', v(hx, 3)) + line('SNP heritability, ' + Y + ' (' + (hy.scale || 'observed') + ' scale)', v(hy, 3)) +
      line('Intercepts, ' + X + ' / ' + Y, fx(g('intercept', X).estimate, 3) + ' / ' + fx(g('intercept', Y).estimate, 3)) + line('Cross-trait intercept', v(ci, 3) + ' · P ' + fp(ci.p)) +
      '<div style="font-size:12px;color:var(--mute)">' + (below(ci.p, 0.05) ? 'The cross-trait intercept differs from 0: the two GWAS probably share participants (or confounding), so weak-instrument bias in this pair leans towards the observational association. ' : 'The cross-trait intercept is close to 0, which suggests little sample overlap between the two GWAS. ') + rows[0].snps + ' variants. A genetic correlation is not evidence of causation; it can come from pleiotropy as well as from a causal effect.</div>' +
      ldrefNote(R) + '<div style="display:flex;gap:10px">' + btn('Run again', 'ldsc_run') + '</div>');
  }
  const LR = ldrefState('ldsc', pair, R), job = L && L.job, busy = job && job.state === 'running', comp = (L && L.computed) || [], ready = L && L.hm3 && (R && R.anc ? LR.ok : (L.official || comp.length));   // Round 81
  const st = !L ? 'Checking the LD scores…' : busy ? 'Computing LD scores for ' + esc(job.pop) + ' from the 1000 Genomes panel: ' + (job.pct || 0) + '% (chromosome ' + esc(job.chr == null ? '1' : job.chr) + ' of 22).' :
    (L.official ? 'European LD scores installed. ' : 'European LD scores not installed. ') + (comp.length ? 'Computed from the panel: ' + comp.join(', ') + '. ' : '') + (job && job.state === 'error' ? 'Last computation failed: ' + esc(job.msg) : '');
  const pf = (S.facts || []).find((x) => x.ex_id === pair.ex && x.out_id === pair.out), sb = pf && pf.steiger, bx = !sb || !!sb.bin_x, by = !sb || !!sb.bin_y;   // Round 100: prevalence only for a binary trait
  const prev = (bx || by) ? '<div style="display:flex;flex-wrap:wrap;gap:12px;font-size:12px;color:var(--mute);align-items:center">Population prevalence of a binary trait, as a share between 0 and 1 (for example 0.05), for its heritability on the liability scale (optional): ' + (bx ? '<label>' + esc(X) + ' <input id="ldsc_prev_x" inputmode="decimal" style="width:70px;height:28px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);padding:0 8px"></label>' : '') + (by ? '<label>' + esc(Y) + ' <input id="ldsc_prev_y" inputmode="decimal" style="width:70px;height:28px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);padding:0 8px"></label>' : '') + '</div>' : '';
  return box('<div style="font-size:13px">Estimates the SNP heritability of ' + esc(X) + ' and ' + esc(Y) + ', their genetic correlation, and the cross-trait intercept, which shows whether the two GWAS share participants. Needs the full summary statistics of both traits (genome-wide, with rsIDs and sample size) in the Data library.</div>' +
    (R && R.msg ? '<div style="font-size:13px;color:var(--warn)">' + esc(R.msg) + '</div>' : '') + '<div style="font-size:12px;color:var(--mute)">' + st + '</div>' + LR.html + (ready ? prev : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:10px">' + (ready ? btn(R && R.busy ? 'Running…' : 'Run LD score regression', 'ldsc_run', R && R.busy) : '') + (L && !L.official ? ldscFetchUi(L) : '') +
    (L && L.official !== undefined ? btn('Compute LD scores from the 1000 Genomes panel', 'ldsc_compute', busy) : '') + '</div>');
}
// Round 81: the LD reference a genome-wide method uses for this pair. A GWAS of one ancestry uses the 1000 Genomes panel of that ancestry;
// for a GWAS labelled Mixed (or with no ancestry reported) the analyst picks an installed panel and accepts the possible bias first.
const POPN = { EUR: 'European', EAS: 'East Asian', AFR: 'African', AMR: 'Admixed American', SAS: 'South Asian' };
function ldrefState(method, pair, R) {
  const A = R && R.anc, none = { html: '', ok: true, accept: null };
  if (!A) return none;
  if (A.refused) return { html: '<div style="font-size:13px;color:var(--warn)">' + esc(A.refused) + '</div>', ok: false, accept: null };
  if (method === 'lhcmr') return none;
  if (!S.ldscRef && !S._ldrefAsk) { S._ldrefAsk = true; send('ldsc_status', {}); }
  S.ldacc = S.ldacc || {}; const k = method + '|' + pair.folder, c = S.ldacc[k] || (S.ldacc[k] = { pop: A.pop, ok: false });
  const L = S.ldscRef || {}, av = (p) => { const x = (A.avail || {})[p] || {}; return { panel: !!x.panel, official: !!x.official || (p === 'EUR' && !!L.official), scores: !!x.scores || (L.computed || []).indexOf(p) >= 0 || (p === 'EUR' && !!L.official) }; };
  const pop = A.fixed ? A.pop : c.pop, a = av(pop), nd = A.needs || {}, job = L.job, busy = job && job.state === 'running';
  const ref = (nd.scores ? (a.official ? 'the LDSC authors\' European LD scores' : pop === 'EUR' && !a.scores ? 'European LD scores (to download, see below)' : 'LD scores computed by MR Studio from the 1000 Genomes ' + POPN[pop] + ' panel') : '') + (nd.scores && nd.panel ? ' and ' : '') + (nd.panel ? 'the 1000 Genomes ' + POPN[pop] + ' panel' : '');
  let h = '';
  if (A.needs_accept) {
    const who = (A.unknown || []).map((x) => '"' + esc(x.trait) + '" is labelled ' + esc(x.label === 'not reported' ? 'with no ancestry reported' : x.label)).join('; ');
    const pick = Object.keys(POPN).filter((p) => av(p).panel).map((p) => { const on = p === pop, s2 = nd.scores && !av(p).scores;
      return '<button type="button" data-a="ldref_pop" data-v="' + esc(k + '|' + p) + '" aria-pressed="' + on + '" style="padding:6px 10px;border-radius:10px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-size:12px">' + POPN[p] + (s2 ? ' <span style="color:var(--mute)">(LD scores ' + (p === 'EUR' ? 'not downloaded or computed' : 'not computed') + ' yet)</span>' : '') + '</button>'; }).join('');
    h += '<div role="alert" style="display:flex;flex-direction:column;gap:8px;padding:12px 14px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px">' +
      '<div><b>No matching LD reference.</b> ' + who + '. ' + esc(A.name) + ' needs LD from the same population as the GWAS, and no panel matches a sample of mixed or unreported ancestry. You can run it with ' + (pick ? 'one of the installed 1000 Genomes panels below' : 'a 1000 Genomes panel once one is installed') + '; LD in these samples may differ from the panel, which can bias ' + esc(A.bias || 'the estimates') + '. Your choice and your acceptance are saved with the result, with the date, and stated in the Limitations of the draft text.</div>' +
      (pick ? '<div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center"><span style="font-size:12px;color:var(--mute)">Panel:</span>' + pick + '</div>' : '<div style="color:var(--warn)">No 1000 Genomes panel is installed (Settings, LD reference panel).</div>') +
      '<label style="display:flex;gap:8px;align-items:center"><input type="checkbox" data-a="ldref_ok" data-v="' + esc(k) + '"' + (c.ok ? ' checked' : '') + '> I accept this and take responsibility for it</label></div>';
  }
  const miss = (nd.scores && !a.scores) || (nd.panel && !a.panel);
  h += '<div style="font-size:12px;color:var(--mute)">LD reference: ' + ref + '.</div>';
  // Round 119 (I-278): "download or compute them below" was shown with no button when the panel was missing; the download of the
  // European scores does not need the panel, so it is offered; computing them does, so that says where to install it
  const panelMsg = '<div style="font-size:12px;color:var(--warn)">The 1000 Genomes ' + POPN[pop] + ' panel is not installed: install it in Settings, LD reference panel.</div>';
  const compBtn = '<button type="button" data-a="ldsc_compute" data-v="' + pop + '" style="height:30px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">Compute them (about 30 minutes, once)</button>';
  if (nd.panel && !a.panel) h += panelMsg;
  if (nd.scores && !a.scores) {
    if (busy) h += '<div style="font-size:12px;color:var(--mute)">Computing LD scores for ' + esc(job.pop) + ': ' + (job.pct || 0) + '% (chromosome ' + esc(job.chr == null ? '1' : job.chr) + ' of 22).</div>';
    else if (pop === 'EUR') h += '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center;font-size:12px;color:var(--mute)">The European LD scores are not on this computer yet. ' + ldscFetchUi(L) + (a.panel ? ' or ' + compBtn : ' (computing them here instead needs the 1000 Genomes European panel, Settings)') + '</div>';
    else if (a.panel) h += '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center;font-size:12px;color:var(--mute)">The LD scores for ' + POPN[pop] + ' have not been computed yet. ' + compBtn + '</div>';
    else if (!nd.panel) h += panelMsg;
  }
  return { html: h, ok: !miss && (!A.needs_accept || c.ok), accept: A.needs_accept ? { pop: pop, ok: !!c.ok } : (A.fixed ? null : { pop: pop }) };
}
// The LD reference recorded with a result, shown beside it
// Round 100: after a refusal for memory the status line says it is waiting, not Ready, and how to start it.
function nowStamp() { const d = new Date(), z = (v) => String(v).padStart(2, '0'); return d.getFullYear() + '-' + z(d.getMonth() + 1) + '-' + z(d.getDate()) + ' ' + z(d.getHours()) + ':' + z(d.getMinutes()) + ':' + z(d.getSeconds()); }   // Round 100: the start time, not "now"
function memWait(msg) { return /is free now/.test(msg || '') ? 'Waiting for memory: press Run again when more memory is free.' : ''; }
function ldrefNote(R) { const r = R && R.ldref; if (!r || !r.reference) return '';
  const at = r.accepted && r.accepted.at ? String(r.accepted.at).slice(0, 10) : '';
  return '<div style="font-size:12px;color:' + (at ? 'var(--warn)' : 'var(--mute)') + '">LD reference: ' + esc(r.reference) + '.' + (at ? ' Chosen for data of mixed or unreported ancestry; you accepted the possible bias on ' + esc(at) + ' (stated in the Limitations of the draft text).' : '') + '</div>'; }
// Round 65: LHC-MR for the pair (both directions and a latent heritable confounder, from the full GWAS). Runs in the background.
function lhcmrSection(pair) {
  if (!pair || pair.mv || !pair.folder) return '';
  S.lhc = S.lhc || {}; const R = S.lhc[pair.folder];
  if (R === undefined) { S.lhc[pair.folder] = null; send('lhcmr_get', { folder: pair.folder }); }
  const X = pair.exName, Y = pair.outName, st = (R && R.status) || {}, rows = (R && R.rows) || [];
  const btn = (lab, a, dis) => '<button type="button" data-a="' + a + '"' + (dis ? ' disabled' : '') + ' style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  const head = '<div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Latent heritable confounder MR (LHC-MR)</h2><span class="mono" style="font-size:11px;color:var(--mute)">lhcMR · genome-wide · both directions</span></div>';
  const box = (inner) => '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + head + inner + '</section>';
  if (rows.length) {
    const g = (p) => rows.find((r) => r.parameter === p) || {}, v = (r) => 'β ' + fx(r.estimate, 3) + ' <span style="color:var(--mute)">(' + seP(r.se) + '95% CI ' + CI(r.ci_lower, r.ci_upper, 3) + ')</span> · P ' + fp(r.p);
    const line = (lab, val) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + val + '</span></div>';
    const bi = rows.some((r) => r.bimodal === true || r.bimodal === 'TRUE');
    return box(line(X + ' → ' + Y, v(g('axy'))) + line(Y + ' → ' + X, v(g('ayx'))) + line('Confounder effect on ' + X + ' / ' + Y, fx(g('tX').estimate, 3) + ' / ' + fx(g('tY').estimate, 3)) +
      line('Direct heritability, ' + X + ' / ' + Y, fx(g('h2X').estimate, 3) + ' / ' + fx(g('h2Y').estimate, 3)) + line('Cross-trait intercept', fx(g('iXY').estimate, 3)) +
      '<div style="font-size:12px;color:' + (bi ? 'var(--warn)' : 'var(--mute)') + '">' + (bi ? 'At least one parameter had a bimodal jackknife distribution, which the authors read as two competing solutions; interpret with care. ' : '') + 'Effects are per standard deviation, from ' + rows[0].variants + ' variants (every tenth used in the fit); 95% intervals from a 200-block jackknife.</div>');
  }
  const job = st.job || {}, run = job.state === 'running', fetch = st.fetch && st.fetch.state === 'running', have = st.ld && st.rho, LR = ldrefState('lhcmr', pair, R);   // Round 81: European only, with the reason
  const msg = (R && R.msg) || (job.state === 'error' || job.state === 'stopped' ? job.msg : '') || (st.fetch && st.fetch.state === 'error' ? st.fetch.msg : '');
  const state = !R ? 'Checking…' : run ? 'Running since ' + esc(job.started || job.time) + '. This takes one hour to several days, depending on the setting and the computer; you can keep working and come back.' : fetch ? 'Downloading the LD files of the LHC-MR authors: ' + (st.fetched_mb || 0) + ' of about 524 MB.' :
    (have ? 'LD files of the LHC-MR authors installed. ' : 'Needs the LD files of the LHC-MR authors (UK10K, about 524 MB). ') + (st.ldsc_official ? '' : 'Also needs the European LD scores of LDSC (section above).');
  // Round 66: only settings that fit safely in the memory free now are offered; the engine checks again when the run starts.
  const ops = (R && R.options) || [], mem = (R && R.memory) || {}; S.lhcW = S.lhcW || {};
  if (ops.length && !ops.some((o) => o.workers === S.lhcW[pair.folder])) S.lhcW[pair.folder] = (ops.find((o) => o.workers === 2) || ops[0]).workers;
  const hrs = (h) => h == null || isNaN(h) ? '' : h < 1 ? 'under 1 hour' : h < 36 ? 'about ' + Math.round(h) + ' hour' + (Math.round(h) === 1 ? '' : 's') : 'about ' + Math.max(2, Math.round(h / 24)) + ' days';
  const choose = have && st.ldsc_official && !run ? (ops.length ? '<div style="display:flex;flex-direction:column;gap:6px"><div style="font-size:12px;color:var(--mute)">This computer: ' + fx(mem.available_gb, 1) + ' GB of memory free of ' + fx(mem.total_gb, 0) + ' GB. Settings that fit safely now (each worker holds a copy of the data):</div><div style="display:flex;flex-wrap:wrap;gap:8px">' +
      ops.map((o) => { const on = S.lhcW[pair.folder] === o.workers; return '<button type="button" data-a="lhcmr_workers" data-v="' + o.workers + '" aria-pressed="' + on + '" style="padding:8px 12px;border-radius:10px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text);text-align:left;font-size:12px"><b>' + esc(o.label) + '</b> · ' + o.workers + ' worker' + (o.workers === 1 ? '' : 's') + '<br><span style="color:var(--mute)">about ' + fx(o.memory_gb, 1) + ' GB · ' + hrs(o.hours) + '</span></button>'; }).join('') +
      '</div><div style="font-size:12px;color:var(--mute)">It runs at low priority, and stops by itself if free memory gets too low.</div></div>'
    : '<div style="font-size:13px;color:var(--warn)">Not enough free memory to run LHC-MR safely now (' + fx(mem.available_gb, 1) + ' GB free of ' + fx(mem.total_gb, 0) + ' GB). Close other programs, then check again.</div>' + btn('Check again', 'lhcmr_recheck')) : '';
  return box('<div style="font-size:13px">Estimates the effect in both directions while modelling a confounder with its own genetic basis, using all variants rather than instruments only. Needs the full summary statistics of both traits (European ancestry, with rsIDs and sample size) in the Data library.</div>' +
    (msg ? '<div style="font-size:13px;color:var(--warn)">' + esc(msg) + '</div>' : '') + '<div style="font-size:12px;color:var(--mute)">' + state + '</div>' + LR.html +
    (LR.ok ? choose : '') + '<div style="display:flex;flex-wrap:wrap;gap:10px">' + (LR.ok && have && st.ldsc_official && !run && ops.length ? btn('Run LHC-MR', 'lhcmr_start') : '') + (R && !have && !fetch ? btn('Download the LHC-MR LD files (524 MB, from the authors\' Google Drive)', 'lhcmr_fetch') : '') + '</div>');
}
function lhcPoll(folder) { clearTimeout(S._lhcT); const R = S.lhc && S.lhc[folder], st = R && R.status; if (st && ((st.job && st.job.state === 'running') || (st.fetch && st.fetch.state === 'running'))) S._lhcT = setTimeout(() => send('lhcmr_get', { folder: folder }), 30000); }
// Round 68: MRlap, IVW corrected for weak instruments, winner's curse and sample overlap (from the full GWAS of both traits).
function mrlapSection(pair) {
  if (!pair || pair.mv || !pair.folder) return '';
  S.mrlap = S.mrlap || {}; const R = S.mrlap[pair.folder];
  if (R === undefined) { S.mrlap[pair.folder] = null; send('mrlap_get', { folder: pair.folder }); }
  const X = pair.exName, Y = pair.outName, rows = (R && R.rows) || [], job = (R && R.job) || {}, run = job.state === 'running';
  const head = '<div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Bias-corrected IVW (MRlap)</h2><span class="mono" style="font-size:11px;color:var(--mute)">weak instruments · winner\'s curse · sample overlap</span></div>';
  const box = (inner) => '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + head + inner + '</section>';
  const btn = (lab, a) => '<button type="button" data-a="' + a + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  if (rows.length) {
    const g = (q) => rows.find((r) => r.quantity === q) || {}, o = g('observed_effect'), k = g('corrected_effect'), d = g('difference');
    const line = (lab, r) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + 'β ' + fx(r.estimate, 3) + ' <span style="color:var(--mute)">(' + seP(r.se) + '95% CI ' + CI(r.ci_lower, r.ci_upper, 3) + ')</span> · P ' + fp(r.p) + '</span></div>';
    return box(line('Observed IVW, ' + X + ' → ' + Y, o) + line('Corrected', k) +
      '<div style="font-size:12px;color:' + (below(d.p, 0.05) ? 'var(--warn)' : 'var(--mute)') + '">' + (below(d.p, 0.05) ? 'The corrected effect differs from the observed one (P ' + fp(d.p) + '): the corrected effect should be preferred. ' : 'The corrected effect does not differ from the observed one (P ' + fp(d.p) + '), so the IVW estimate is not materially biased by weak instruments, winner\'s curse or overlap. ') +
      o.instruments + ' instruments chosen by MRlap from the full GWAS (P < 5e-8, 500 kb apart); cross-trait intercept ' + fx(o.int_crosstrait, 3) + '.' + ' On the standardised scale (Z divided by the square root of N): in standard deviations, not comparable in size with the IVW estimate above.' + '</div>' + ldrefNote(R) + '<div>' + btn('Run again', 'mrlap_start') + '</div>');
  }
  const msg = (R && R.msg) || (job.state === 'error' || job.state === 'stopped' ? job.msg : '');
  const LR = ldrefState('mrlap', pair, R), ready = R && (R.anc ? LR.ok : R.ldsc_official);   // Round 81
  return box('<div style="font-size:13px">Corrects the IVW estimate for weak-instrument bias and winner\'s curse, allowing for overlap between the two GWAS samples. Needs the full summary statistics of both traits (with rsIDs, positions or the 1000 Genomes panel, and sample size) and LD scores of their ancestry (section above).</div>' + LR.html +
    (msg ? '<div style="font-size:13px;color:var(--warn)">' + esc(msg) + '</div>' : '') +
    '<div style="font-size:12px;color:var(--mute)">' + (!R ? 'Checking…' : run ? 'Running since ' + esc(job.time) + ' (a few minutes; you can keep working).' : ready && memWait(msg) ? memWait(msg) : ready ? 'Ready. It runs in the background at low priority, after a check that enough memory is free.' : R.anc ? '' : 'Install the European LD scores first (section above).') + '</div>' +
    (ready && !run ? '<div>' + btn('Run MRlap', 'mrlap_start') + '</div>' : ''));
}
function mrlapPoll(folder) { clearTimeout(S._mlT); const R = S.mrlap && S.mrlap[folder]; if (R && R.job && R.job.state === 'running') S._mlT = setTimeout(() => send('mrlap_get', { folder: folder }), 15000); }
// Round 69: MR-APSS, accounting for pleiotropy and sample structure (from the full GWAS of both traits). Runs in the background.
function mrapssSection(pair) {
  if (!pair || pair.mv || !pair.folder) return '';
  S.apss = S.apss || {}; const R = S.apss[pair.folder];
  if (R === undefined) { S.apss[pair.folder] = null; send('mrapss_get', { folder: pair.folder }); }
  const X = pair.exName, Y = pair.outName, rows = (R && R.rows) || [], job = (R && R.job) || {}, run = job.state === 'running';
  const head = '<div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Pleiotropy and sample structure (MR-APSS)</h2><span class="mono" style="font-size:11px;color:var(--mute)">MRAPSS · genome-wide · P &lt; 5e-5</span></div>';
  const box = (inner) => '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + head + inner + '</section>';
  const btn = (lab, a) => '<button type="button" data-a="' + a + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  if (rows.length) {
    const r = rows[0];
    return box('<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(X + ' → ' + Y) + '</span><span class="mono" style="white-space:nowrap">' + 'β ' + fx(r.estimate, 3) + ' <span style="color:var(--mute)">(' + seP(r.se) + '95% CI ' + CI(r.ci_lower, r.ci_upper, 3) + ')</span> · P ' + fp(r.p) + '</span></div>' +
      '<div style="font-size:12px;color:var(--mute)">' + r.instruments + ' instruments at P &lt; 5e-5 (more than at 5e-8, with the selection bias corrected); background from the full GWAS: sample structure (cross-trait intercept ' + fx(r.c12, 3) + ') and polygenic pleiotropy.' + ' On the standardised scale (Z divided by the square root of N): in standard deviations, not comparable in size with the IVW estimate above.' + '</div>' + ldrefNote(R) + '<div>' + btn('Run again', 'mrapss_start') + '</div>');
  }
  const msg = (R && R.msg) || (job.state === 'error' || job.state === 'stopped' ? job.msg : ''), LR = ldrefState('mrapss', pair, R), ready = R && (R.anc ? LR.ok : R.ldsc_official && R.panel);   // Round 81
  return box('<div style="font-size:13px">Estimates the effect while allowing for pleiotropy and for sample structure (population stratification, relatedness and sample overlap), using more instruments with the selection bias corrected. Needs the full summary statistics of both traits (rsIDs, sample size), LD scores and the 1000 Genomes panel of their ancestry.</div>' + LR.html +
    (msg ? '<div style="font-size:13px;color:var(--warn)">' + esc(msg) + '</div>' : '') +
    '<div style="font-size:12px;color:var(--mute)">' + (!R ? 'Checking…' : run ? 'Running since ' + esc(job.time) + ' (a few minutes; you can keep working).' : ready && memWait(msg) ? memWait(msg) : ready ? 'Ready. It runs in the background at low priority, after a check that enough memory is free.' : R.anc ? '' : (!R.ldsc_official ? 'Install the European LD scores first (LD score regression section). ' : '') + (!R.panel ? 'Install the 1000 Genomes panel (Data library).' : '')) + '</div>' +
    (ready && !run ? '<div>' + btn('Run MR-APSS', 'mrapss_start') + '</div>' : ''));
}
function causeSection(pair) {
  if (!pair || pair.mv || !pair.folder) return '';
  S.cause = S.cause || {}; const R = S.cause[pair.folder];
  if (R === undefined) { S.cause[pair.folder] = null; send('cause_get', { folder: pair.folder }); }
  const X = pair.exName, Y = pair.outName, rows = (R && R.rows) || [], job = (R && R.job) || {}, run = job.state === 'running';
  const head = '<div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Causal effect or shared factor? (CAUSE)</h2><span class="mono" style="font-size:11px;color:var(--mute)">cause · genome-wide · P &lt; 1e-3</span></div>';
  const box = (inner) => '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px">' + head + inner + '</section>';
  const btn = (lab, a) => '<button type="button" data-a="' + a + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  if (rows.length) {
    const r = rows[0];
    return box('<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(X + ' → ' + Y) + '</span><span class="mono" style="white-space:nowrap">gamma ' + 'γ ' + fx(r.gamma, 2) + ' <span style="color:var(--mute)">(95% credible interval ' + fx(r.gamma_lower, 2) + ' to ' + fx(r.gamma_upper, 2) + ')</span> · P ' + fp(r.p) + '</span></div>' +
      '<div style="font-size:12px;color:var(--mute)">' + r.instruments + ' variants at P &lt; 1e-3. P tests whether the causal model fits better than the sharing model, in which a shared heritable factor explains the association (difference in ELPD ' + fx(r.delta_elpd, 2) + ', SE ' + fx(r.se_delta_elpd, 2) + '). Gamma is the posterior median of the causal effect with its 95% credible interval.</div>' + (R.ties ? '<div role="note" style="font-size:12px;color:var(--warn)">' + esc(R.ties) + '</div>' : '')   /* Round 87: tied lead variants */ + ldrefNote(R) + '<div>' + btn('Run again', 'cause_start') + '</div>');
  }
  const msg = (R && R.msg) || (job.state === 'error' || job.state === 'stopped' ? job.msg : ''), LR = ldrefState('cause', pair, R), ready = R && (R.anc ? LR.ok : R.panel);   // Round 81
  return box('<div style="font-size:13px">Tests whether the association is better explained by a causal effect than by correlated pleiotropy, a shared heritable factor that affects both traits. Needs the full summary statistics of both traits (rsIDs) and the 1000 Genomes panel of their ancestry.</div>' + LR.html +
    (msg ? '<div style="font-size:13px;color:var(--warn)">' + esc(msg) + '</div>' : '') +
    '<div style="font-size:12px;color:var(--mute)">' + (!R ? 'Checking…' : run ? 'Running since ' + esc(job.time) + ' (often 10 to 30 minutes; you can keep working).' : ready && memWait(msg) ? memWait(msg) : ready ? 'Ready. It runs in the background at low priority on two threads, after a check that enough memory is free.' : R.anc ? '' : 'Install the 1000 Genomes panel (Data library).') + '</div>' +
    (ready && !run ? '<div>' + btn('Run CAUSE', 'cause_start') + '</div>' : ''));
}
function causePoll(folder) { clearTimeout(S._caT); const R = S.cause && S.cause[folder]; if (R && R.job && R.job.state === 'running') S._caT = setTimeout(() => send('cause_get', { folder: folder }), 15000); }
// Round 72e: LD score regression, MRlap, MR-APSS, CAUSE and LHC-MR need the complete GWAS of both traits. When the pair has only
// instruments (OpenGWAS downloads, or imported instrument tables), one box says so instead of five sections with buttons that would fail.
// Round 118 (I-103): how many traits of the pair came from OpenGWAS (not only those still needing their complete GWAS)
function ogCount(pair) { const all = ((S.cat && S.cat.exposures) || []).concat((S.cat && S.cat.outcomes) || []); return [].concat(pair.ex, pair.out).filter((id) => { const r = all.find((x) => x.id === id); return r && /opengwas/i.test(String(r.src || r.source || '')); }).length; }
function fullGwasSections(pair) {
  if (!pair || pair.mv || !pair.folder) return '';
  S.fullst = S.fullst || {}; const st = S.fullst[pair.folder];
  if (st === undefined) { S.fullst[pair.folder] = null; send('full_status', { folder: pair.folder, ex: pair.ex, out: pair.out }); return ''; }
  if (!st) return '';
  const lk = [].concat(st.linked || []).map((l) => 'the ' + l.role + ' uses the complete GWAS "' + esc(l.uses) + '"').join('; ');
  if (st.ok) return (lk ? '<div style="font-size:12px;color:var(--mute);padding:0 4px">Analyses from the complete GWAS: ' + lk + ' (the same OpenGWAS dataset as the instrument download).</div>' : '') + ldscSection(pair) + mrlapSection(pair) + mrapssSection(pair) + causeSection(pair) + lhcmrSection(pair);
  const need = [].concat(st.need || []), ogw = need.filter((x) => x.id), other = need.filter((x) => !x.id);
  const jobOf = (id) => (S.fgjobs || []).find((j) => j.id === id && j.state !== 'done');
  const rows = ogw.map((x) => { const j = jobOf(x.id); return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><span style="flex:1 1 240px;min-width:0"><span style="display:block;font-weight:550">' + esc(x.trait || x.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute)">' + esc(x.role) + ' · ' + esc(x.id) + '</span></span>' +
    (j ? '<span style="font-size:12px;color:var(--mute)">' + (j.state === 'running' ? 'Downloading, see the Data library' : 'Paused, resume it in the Data library') + '</span>' : '<button type="button" data-a="fg_open" data-v="' + esc(x.id) + '" data-trait="' + esc(x.trait || x.name) + '" style="height:36px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550;font-size:13px">Download the complete GWAS</button>') + '</div>'; }).join('');
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px"><h2 style="margin:0;font-size:16px;font-weight:600">Analyses from the complete GWAS</h2>' +
    '<div style="font-size:13px">LD score regression (genetic correlation and the sign of sample overlap), MRlap, MR-APSS, CAUSE and LHC-MR are two-sample methods that use the summary statistics of all variants in both GWAS (typically millions), not only the instruments of the main analysis. ' +
    (st.why === 'simulated' ? 'The simulated traits are instrument tables of 40 variants, not complete summary statistics, so these analyses cannot run on them. With real data they run on a complete GWAS downloaded from OpenGWAS or an imported genome-wide file.' : st.why === 'opengwas' ? (ogw.length > 1 || ogCount(pair) > 1 ? 'Both traits of this pair are OpenGWAS downloads, which hold only the instruments and their lookups.' + (ogw.length === 1 ? ' The complete GWAS of the other is already in the Data library.' : '') : 'One trait of this pair is an OpenGWAS download, which holds only the instruments or their lookup.') + (ogw.length ? ' Download the complete GWAS of ' + (ogw.length > 1 ? 'both traits' : ogCount(pair) > 1 && ogw[0] ? esc(ogw[0].trait || ogw[0].name || 'that trait') : 'this trait') + (ogw.length > 1 ? ' with the ' + ogw.length + ' buttons below (one download per dataset, each started on its own); once both are in the Data library the pair uses them for these analyses' : ' with the button below; the pair then uses it for these analyses') + ', and its instruments stay as they are.' :
      ' Its OpenGWAS dataset is not recorded with it, so it cannot be downloaded from here: in the Data library, find the trait in OpenGWAS and choose Download the complete GWAS; the pair then uses it.<div style="margin-top:8px"><button type="button" data-a="nav" data-v="library" style="' + BTN2 + '">Open the Data library</button></div>') : 'This pair uses instrument tables, not complete summary statistics, so these analyses cannot run on it.') + '</div>' + rows +
    (other.length ? '<div style="font-size:12px;color:var(--mute)">' + other.map((x) => '"' + esc(x.name) + '"').join(' and ') + (other.length > 1 ? ' are' : ' is') + ' not a complete GWAS. Import the complete summary statistics (Data library, Import a GWAS file: a genome-wide table with rsIDs and sample size, or a GWAS-VCF file) and use them in a pair.</div>' : '') + '</section>';
}
function mrapssPoll(folder) { clearTimeout(S._apT); const R = S.apss && S.apss[folder]; if (R && R.job && R.job.state === 'running') S._apT = setTimeout(() => send('mrapss_get', { folder: folder }), 15000); }
function ldscPoll() { clearTimeout(S._ldscT); const j = S.ldscRef && S.ldscRef.job, f = S.ldscRef && S.ldscRef.fetch;
  if (f && f.state === 'running') S._ldscT = setTimeout(() => send('ldsc_status', {}), 2000); else if (j && j.state === 'running') S._ldscT = setTimeout(() => send('ldsc_status', {}), 5000); }
// Round 82: the download of the European LD scores runs in the background: its progress, or the button (to continue after a stop)
function ldscFetchUi(L) { const f = L && L.fetch, mb = (b) => (Number(b || 0) / 1048576).toFixed(1);
  if (f && f.state === 'running') return '<span style="font-size:12px;color:var(--mute)">' + (f.step === 'installing' ? 'Installing the European LD scores…' : f.step === 'starting' ? 'Starting the download…' : 'Downloading the European LD scores: ' + mb(f.done_bytes) + ' of ' + mb(f.bytes) + ' MB.') + '</span>';
  const again = f && (f.state === 'error' || f.state === 'stopped');
  return (again ? '<span style="font-size:12px;color:var(--warn)">' + esc(f.msg || 'The download stopped.') + '</span> ' : '') + '<button type="button" data-a="ldsc_fetch" style="height:30px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">' + (again ? 'Continue the download' : 'Download the LDSC authors\' European LD scores (34 MB, from Zenodo)') + '</button>'; }
// Rules that need results (feasibility engine R25 to R27), shown under the summary tiles when any fired.
// Round 72e: when heterogeneity is flagged, the options a researcher has, each with a way to do it in the app. Heterogeneity is reported, never
// removed from the main result: every option below is a sensitivity analysis or a check of whether it changes the conclusion.
// Round 118 (I-102): says which of the two checks is on this page and why the other is not
function hetCheckTxt(pay) { const ran = (pay && pay.methods_run) || [], eg = ran.indexOf('egger') >= 0, st = ran.indexOf('steiger') >= 0;
  const e = 'The MR-Egger intercept' + (eg ? ' (on this page)' : ' (not run: choose MR-Egger on Methods)'), t = 'the Steiger direction test' + (st ? ' (on this page)' : ' (not run for this pair: for a binary trait it needs the prevalence, entered ' + STEIGER_WHERE + ')');
  return e + ' and ' + t + ' show whether the pleiotropy is directional and whether the effect runs as assumed.'; }
// Round 134 (A-240): the multivariable methods that lead to another conclusion than MVMR-IVW, as mv_agree() in R
function mvAgree(est, ids, nm) {
  const ok = (e) => e.ci_lower != null && e.ci_upper != null && isFinite(Number(e.ci_lower)) && isFinite(Number(e.ci_upper)), sg = (e) => Number(e.ci_lower) > 0 ? 1 : Number(e.ci_upper) < 0 ? -1 : 0, J = (L) => { const a = L.map((e) => MSHORT(e.method)); return a.length > 1 ? a.slice(0, -1).join(', ') + ' and ' + a[a.length - 1] : a[0]; };
  const out = ids.map((id) => { const E = est.filter((e) => e.exposure_id === id && ok(e)), iv = E.find((e) => e.method === 'mvivw'); if (!iv) return ''; const d = E.filter((e) => e !== iv && sg(e) !== sg(iv)); if (!d.length) return '';
    const z = d.filter((e) => sg(e) === 0), w = d.filter((e) => sg(e) !== 0), say = [];
    if (sg(iv) === 0) return nm(id) + ': the confidence interval of MVMR-IVW includes no effect, but ' + (w.length === 1 ? 'that of ' : 'those of ') + J(w) + (w.length === 1 ? ' does not.' : ' do not.');
    if (z.length) say.push('the confidence interval' + (z.length === 1 ? '' : 's') + ' of ' + J(z) + ' include' + (z.length === 1 ? 's' : '') + ' no effect'); if (w.length) say.push(J(w) + ' gave a clear effect in the other direction');
    return nm(id) + ': MVMR-IVW gave a clear direct effect, but ' + say.join(', and ') + '.'; }).filter(Boolean);
  return out.length ? '<section role="note" style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--warn);display:flex;flex-direction:column;gap:6px"><h2 style="margin:0;font-size:16px;font-weight:600">The methods do not agree</h2>' + out.map((t) => '<div style="font-size:13px">' + esc(t) + '</div>').join('') + '<div style="font-size:12px;color:var(--mute)">This conclusion depends on the method and should be interpreted with caution. All estimates are in the table above and in the report.</div></section>' : '';
}
function hetOptions(pay, kind) {
  const dq = (pay.diagnostics || []).find((d) => d.name === (kind === 'mv' ? 'mv_q' : 'cochran_q') && d.method === (kind === 'mv' ? 'mvivw' : 'ivw_mre'));
  if (!dq || !(below(dq.p, 0.05))) return '';
  const est = (pay.estimates || []).filter((e) => e.estimand === (kind === 'mv' ? 'direct_effect' : 'causal_effect') && has(e.estimate));
  const main = kind === 'mv' ? 'mvivw' : 'ivw_mre', robust = kind === 'mv' ? ['mvegger', 'mvmedian', 'mvlasso', 'mvcml'] : ['egger', 'wm', 'mode', 'presso', 'conmix', 'raps', 'cml'];
  const ex = Array.from(new Set(est.map((e) => e.exposure_id))), agree = ex.map((id) => { const m = est.find((e) => e.method === main && e.exposure_id === id); if (!m) return null;
    const r = est.filter((e) => robust.indexOf(e.method) >= 0 && e.exposure_id === id); if (!r.length) return null;
    // Round 117 (I-54): with a null main estimate (CI includes 0) its sign is noise, so agreement is judged on the confidence intervals
    const inc0 = (e) => hasCI(e) && Number(e.ci_lower) <= 0 && Number(e.ci_upper) >= 0, nul = inc0(m);
    return [nul ? r.filter(inc0).length : r.filter((e) => Math.sign(e.estimate) === Math.sign(m.estimate)).length, r.length, nul]; }).filter(Boolean);
  // Round 123 (I-499): exposures with a clear main effect (signs compared) and those whose CI includes 0 are counted apart, never added up
  const sum = (L) => L.length ? L.reduce((a, b) => [a[0] + b[0], a[1] + b[1], a[2] && b[2]], [0, 0, true]) : null, clr = agree.filter((x) => !x[2]), nul0 = agree.filter((x) => x[2]), mixed = clr.length > 0 && nul0.length > 0;
  const ag = sum(mixed ? clr : agree), agN = sum(nul0), mainLab = kind === 'mv' ? 'MVMR-IVW' : 'IVW';
  // Round 118 (I-104): names the robust methods and says what the count counts (methods times exposures)
  const rM = Array.from(new Set(est.filter((e) => robust.indexOf(e.method) >= 0).map((e) => e.method))).map(MSHORT), nEx = agree.length, nM = rM.length + (rM.length === 1 ? ' method for ' : ' methods for ');
  const rJoin = rM.length > 1 ? rM.slice(0, -1).join(', ') + ' and ' + rM[rM.length - 1] : (rM[0] || 'the robust methods');
  const agTxt = !ag ? '' : ag[2] ? mainLab + ' shows no clear effect (its CI includes 0), so the sign is not compared; ' + ag[0] + ' of ' + ag[1] + (ag[1] === 1 ? ' robust estimate' : ' robust estimates') + (nEx > 1 ? ' (' + nM + nEx + ' exposures)' : '') + (ag[1] === 1 ? ' also includes 0. ' : ' also include 0. ')
    : mixed ? ag[0] + ' of ' + ag[1] + ' estimates of ' + rJoin + ' (' + nM + 'the ' + (clr.length === 1 ? 'exposure' : clr.length + ' exposures') + ' with a clear ' + mainLab + ' effect) agree in direction with ' + mainLab + '. For the other ' + (nul0.length === 1 ? 'exposure' : nul0.length + ' exposures') + ', whose ' + mainLab + ' CI includes 0, the sign is not compared; ' + agN[0] + ' of ' + agN[1] + ' estimates also include 0. '
    : nEx > 1 ? (ag[0] === ag[1] ? rJoin + (rM.length > 1 ? ' agree' : ' agrees') + ' in direction with ' + mainLab + ' for ' + (nEx === 2 ? 'both' : 'all ' + nEx) + ' exposures (' + ag[0] + ' of ' + ag[1] + ' estimates). ' : ag[0] + ' of ' + ag[1] + ' estimates of ' + rJoin + ' (' + nM + nEx + ' exposures) agree in direction with ' + mainLab + '. ')
    : ag[0] + ' of ' + ag[1] + (ag[1] === 1 ? ' robust estimate (' : ' robust estimates (') + rJoin + (ag[1] === 1 ? ') agrees in direction' : ') agree in direction') + ' with ' + mainLab + '. ';
  const b = (lab, a, v) => '<button type="button" data-a="' + a + '"' + (v ? ' data-v="' + v + '"' : '') + ' style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  const item = (t, d, btn) => '<div style="display:flex;flex-wrap:wrap;gap:10px;justify-content:space-between;align-items:center;padding:10px 0;border-top:1px solid var(--line)"><div style="flex:1 1 360px"><div style="font-weight:550">' + t + '</div><div style="font-size:12px;color:var(--mute)">' + d + '</div></div>' + (btn || '') + '</div>';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 4px;font-size:16px;font-weight:600">Options for the heterogeneity</h2>' +
    '<div style="font-size:13px;color:var(--mute);margin-bottom:6px">Cochran\'s Q P ' + pEq(dq.p) + '. Heterogeneity is information about the variants (usually pleiotropy), so it is reported, not removed. These are the ways to check whether it changes the conclusion.</div>' +
    item('Compare the robust methods', agTxt + 'The same direction alone does not show that the conclusion stays the same: compare the size, the confidence intervals and the assumptions of these methods too.') +
    item('Find the variants that drive it and rerun without them', 'A sensitivity analysis shown next to the main result. Report both.', kind === 'mv' ? b('Show the variants', 'scroll_mvrev') : b('Find the outlying variants', 'to_outliers')) +
    item('Use a stricter instrument threshold', 'For example P < 5e-10 on the Data step, then compare with the main result. A stricter threshold gives fewer, stronger instruments and wider intervals; it does not by itself make them less pleiotropic.', b('Go to Data', 'nav', 'data')) +
    (kind === 'mv' ? item('Add the exposure that may carry the pleiotropy', 'A trait on the pathway that the variants share can be added to the model; direct effects then hold it constant.', b('Go to Data', 'nav', 'data'))
                   : item('Check directional pleiotropy and direction', hetCheckTxt(pay))) +
    item('Report it', 'Cochran\'s Q and its P value are written into the draft Results and Limitations, as the STROBE-MR guidelines ask.') + '</section>';
}
function adviceBlock(pay) {
  const a = (pay && pay.advice) || []; if (!a.length) return '';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--warn);display:flex;flex-direction:column;gap:12px"><h2 style="margin:0;font-size:16px;font-weight:600">What the results suggest</h2>' +
    a.map((r) => '<div style="display:flex;flex-direction:column;gap:3px"><div><span class="mono" style="font-size:11px;color:var(--warn);margin-right:8px">' + r.rule + '</span>' + esc(r.msg) + '</div>' + (r.recommend ? '<div style="font-size:12px;color:var(--mute)">Consider: ' + esc(r.recommend) + '</div>' : '') + '<div class="mono" style="font-size:11px;color:var(--mute)">Source: ' + esc(r.source) + '</div></div>').join('') + '</section>';
}
// Round 50: results of a multivariable pair. One direct effect per exposure and method, conditional F per exposure, heterogeneity.
function vResultsMV(pair, pay) {
  const est = (pay.estimates || []).filter((e) => e.estimand === 'direct_effect'), ids = Array.from(new Set(est.map((e) => e.exposure_id)));
  const names = (pair.exNames && pair.exNames.length === ids.length) ? pair.exNames : ids, nm = (id) => names[ids.indexOf(id)] || id;
  const mIx = (m) => { const i = METHODS.findIndex((x) => x.id === m); return i < 0 ? 999 : i; }, meth = Array.from(new Set(est.map((e) => e.method))).sort((a, b) => mIx(a) - mIx(b)), short = (m) => (METHODS.find((x) => x.id === m) || {}).short || m;
  const dg = (n) => (pay.diagnostics || []).filter((d) => d.method === 'mvivw' && d.name === n), cf = dg('mv_cond_f'), q = dg('mv_q')[0], qa = dg('mv_q_a')[0], ic = eggerIc(pay, 'mvegger');
  const lor = est[0] && est[0].scale === 'log_or', iv = est.filter((e) => e.method === 'mvivw');
  const tile = (a, b, c, border) => '<div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid ' + (border || 'var(--line)') + '"><div style="font-size:12px;color:var(--mute)">' + a + '</div>' + b + c + '</div>';
  const big = (t) => '<div class="mono" style="font-size:30px;font-weight:500;letter-spacing:-0.04em;margin:6px 0 2px">' + t + '</div>';
  const weak = cf.some((d) => d.value != null && d.value < 10);
  const tiles = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:14px">' +
    tile('Instruments', big(iv[0] ? iv[0].n_ivs_used : ''), '<div style="font-size:12px;color:var(--mute)">variants with every exposure and the outcome</div>') +
    tile('Conditional F (strength given the other exposures)', cf.length && cf.every((d) => d.value != null) ? '<div style="display:flex;flex-direction:column;gap:2px;margin:8px 0 4px">' + cf.map((d, j) => '<div style="display:flex;justify-content:space-between;gap:10px;font-size:13px"><span title="' + esc(nm(ids[j] || d.note)) + '" style="min-width:0;overflow-wrap:anywhere">' + esc(nm(ids[j] || d.note)) + '</span><span class="mono" style="font-size:18px;color:' + (below(d.value, 10) ? 'var(--warn)' : 'var(--text)') + '">' + fx(d.value, 1) + '</span></div>').join('') + '</div>' : big('n/a'), '<div style="font-size:12px;color:' + (weak ? 'var(--warn)' : 'var(--mute)') + '">' + (cf.length && cf.every((d) => d.value != null) ? (weak ? 'At least one is below 10: weak instruments can bias the direct effects.' : 'All 10 or above.') : 'Run MVMR-IVW to see it.') + '</div>', weak ? 'var(--warn)' : '') +
    tile('Heterogeneity (MVMR-IVW)', big(q ? 'P ' + fp(q.p) : 'n/a'), '<div style="font-size:12px;color:var(--mute)">' + (q ? "Cochran's Q " + fx(q.value, 1) + (qa ? ', Q_A ' + fx(qa.value, 1) + ' (P ' + fp(qa.p) + ', allowing for exposure uncertainty)' : '') + (below(q.p, 0.05) ? ': the variants disagree more than chance allows (possible pleiotropy).' : ': no excess heterogeneity.') : 'Run MVMR-IVW to see it.') + '</div>', q && below(q.p, 0.05) ? 'var(--warn)' : '') +
    tile('MVMR-Egger intercept', big(ic ? 'P ' + fp(ic.p) : 'n/a'), '<div style="font-size:12px;color:var(--mute)">' + (ic ? (below(ic.p, 0.05) ? 'Evidence of directional pleiotropy not explained by the exposures in the model.' : 'No evidence of directional pleiotropy.') : 'Run MVMR-Egger to see it.') + '</div>', ic && below(ic.p, 0.05) ? 'var(--warn)' : '') + '</div>';
  const lev = iv[0] && iv[0].ci_level, bsym = lor ? 'log OR' : 'β';
  const stk = 'position:sticky;left:0;z-index:1;background:var(--panel);', head = '<tr style="color:var(--mute);text-align:left;vertical-align:bottom"><th style="' + stk + 'padding:8px 12px 8px 0;font-weight:500">Exposure</th><th style="padding:8px 16px 8px 0;font-weight:500;text-align:right">Conditional F' + KEY('F statistic') + '</th>' + meth.map((m) => '<th style="padding:8px 12px 8px 0;font-weight:500">' + esc(short(m)) + KEY('direct effect ' + bsym + ' · ' + ciL(lev) + ' · P') + '</th>').join('') + '</tr>';
  const rows = ids.map((id, j) => '<tr style="border-top:1px solid var(--line)"><td style="' + stk + 'padding:10px 12px 10px 0;font-weight:550;min-width:140px;max-width:220px">' + esc(nm(id)) + '</td><td class="mono" style="padding:10px 16px 10px 0;text-align:right;color:' + (cf[j] && below(cf[j].value, 10) ? 'var(--warn)' : 'inherit') + '">' + (cf[j] && cf[j].value != null ? fx(cf[j].value, 1) : '') + '</td>' + meth.map((m) => { const e = est.find((x) => x.method === m && x.exposure_id === id); return '<td style="padding:10px 12px 10px 0">' + (e ? LB(bsym) + '<span class="mono" style="color:' + (below(e.p, 0.05) ? 'var(--text)' : 'var(--mute)') + '">' + fx(e.estimate, 3) + '</span><div class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">' + seP(e.se) + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + '</div><div class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">P ' + fpr(e.p, e.p_resolution) + '</div>' : '') + '</td>'; }).join('') + '</tr>').join('');
  const nav = S.pairs.length > 1 ? '<div style="display:flex;flex-wrap:wrap;gap:8px">' + S.pairs.map((p, i) => '<button type="button" data-a="rpair" data-v="' + i + '"' + (pairHas(p) ? '' : ' disabled title="' + esc(p.exName + ' → ' + p.outName) + ' has no results yet. Run the analysis from the Methods step."') + ' style="' + (pairHas(p) ? '' : 'opacity:0.6;cursor:default;') + 'padding:6px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (i === S.rp ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (i === S.rp ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (i === S.rp ? 'var(--accent)' : 'var(--line)') + '">' + (S.pairs.some((q) => !q.mv) ? 'Pair ' : 'Outcome ') + (i + 1) + (pairHas(p) ? '' : ' (not run yet)') + '</button>').join('') + '</div>' : '';
  const main = '<header style="min-width:0">' + eyebrow('STEP 6 OF 7 · RESULTS · MULTIVARIABLE · ' + (S.pairs.some((q) => !q.mv) ? 'PAIR ' : 'OUTCOME ') + (S.rp + 1) + ' OF ' + S.pairs.length) + h1pair(pair.exName, pair.outName) +
    '<div style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + sub('Direct effect of each exposure on ' + esc(pair.outName) + ', holding the other exposures constant' + (lor ? ' (log odds ratio per unit of each exposure: ' + (pair.exIds || [].concat(pair.ex)).map((id) => esc(trOf(id) || dispNm(((S.cat.exposures || []).find((x) => x.id === id) || {}).name || id)) + ' ' + perUnit(id)).join(', ') + ')' : ' (per unit of each exposure: ' + [].concat(pair.ex).map((id) => esc(trOf(id) || dispNm(((S.cat.exposures || []).find((x) => x.id === id) || {}).name || id)) + ' ' + perUnit(id)).join(', ') + ')') + '. Effects in dark text have P below 0.05.') + '</div><div style="display:flex;flex-wrap:wrap;gap:10px">' + ghost(S.lab ? 'Download the script' : 'Open in RStudio', 'open_rstudio', pair.folder) + cta('Export publication package', 'to_export', '', 'height:44px;padding:0 20px') + '</div></div></header>' + nav + tiles +
    dataNote(pay, pair) + '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Direct effects by method</h2><div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;width:100%">' + head + rows + '</table></div>' +
    '<div style="font-size:12px;color:var(--mute);margin-top:12px">' + (lor ? 'log OR: direct effect on the log odds of the outcome per unit of each exposure (units above), holding the other exposures constant (odds ratio = exp(log OR))' : 'β: direct effect on the outcome per unit of each exposure (units above), holding the other exposures constant') + '. ' + ciL(lev) + ': confidence interval. P: two-sided P value. Conditional F: strength of the exposure\'s instruments given the other exposures (10 or more is the usual threshold). MVMR-IVW is the main estimate. MVMR-Egger, the MVMR median, MVMR-Lasso and MVMR-cML allow for pleiotropy not explained by the exposures in the model; MVMR Q-min allows for weak instruments. Direct effects change if exposures are added or removed. ' + mvCovNote(pay) + '</div></section>';
  return frame('study', 'results', medSection() + main + runNotesCard(pay) + mvForest(est, ids, nm, meth, short, lor) + figsSection(pair) + mvAgree(est, ids, nm) + hetOptions(pay, 'mv') + mvReview(pair, pay, ids, nm, lor));   // Round 110: figures of the pair
}
// ---- Round 72e: which variants drive the MVMR heterogeneity, and reruns without them (sensitivity analyses) ----
// Round 72e: forest plot of the direct effects, one block per exposure, every method on one axis (odds ratios for a binary outcome are exp of these)
// Round 116 (I-8): what the conditional F actually allowed for, from the settings of the run.
function mvCovNote(pay) { const st = (pay && pay.settings) || {}, r = Object.keys(st).filter((k) => /^mv_r_\d+_\d+$/.test(k)).map((k) => Number(st[k]) || 0), diag = ((pay && pay.diagnostics) || []).find((d) => d.name === 'mv_pheno_cor'), indiv = diag && diag.note === 'individual-level data';
  return indiv ? 'Conditional F allows for the covariance between the exposures, computed from individual-level data.' : r.some((x) => x !== 0) ? 'Conditional F allows for the covariance between the exposures (correlations ' + r.filter((x) => x !== 0).map((x) => fx(x, 2)).join(', ') + (st.mv_r_source ? '; ' + esc(st.mv_r_source) : '') + ').' : 'Conditional F assumes no covariance between the exposures, which holds only if their GWAS do not share participants.'; }
function mvForest(est, ids, nm, meth, short, lor) {   // Round 120 (I-417, I-418): one axis per exposure, so a wide interval of one exposure does not hide the others; value column sized to its text
  if (!est.length) return '';
  const val = (e) => !has(e.estimate) ? 'no estimate' : fx(e.estimate, 3) + ' (' + seP(e.se) + CI(e.ci_lower, e.ci_upper, 3) + ')' + (lor ? ' · OR ' + orF(e.estimate) : '');
  const W = Math.max(24, ...est.map((e) => String(val(e)).replace(/<[^>]*>/g, '').length)) + 1, lab = lor ? 'log OR (' + ciL(est[0] && est[0].ci_level) + ') · OR' : 'β (' + ciL(est[0] && est[0].ci_level) + ')';
  const vcol = 'flex:none;width:' + Math.max(W, lab.length + 1) + 'ch;font-size:12px;text-align:right;white-space:nowrap';
  const block = (id) => {
    const es = meth.map((m) => est.find((e) => e.method === m && e.exposure_id === id)).filter(Boolean); if (!es.length) return '';
    const num = (k) => es.filter((e) => has(e[k])).map((e) => Number(e[k])), nE = num('estimate');
    let lo = Math.min(0, ...num('ci_lower'), ...nE), hi = Math.max(0, ...num('ci_upper'), ...nE); const pad = (hi - lo) * 0.06 || 0.1; lo -= pad; hi += pad;
    const P = (v) => (v - lo) / (hi - lo) * 100, z = P(0);
    const row = (e) => '<div style="display:flex;align-items:center;gap:12px;height:30px"><div style="flex:none;width:130px;font-size:12px">' + esc(short(e.method)) + '</div><div style="flex-grow:1;position:relative;height:30px;min-width:160px">' +
      '<div style="position:absolute;top:0;bottom:0;left:' + z + '%;border-left:1px dashed var(--mute)"></div>' +
      (!hasCI(e) ? '' : '<div style="position:absolute;top:14px;height:2px;left:' + P(e.ci_lower) + '%;width:' + Math.max(0.5, P(e.ci_upper) - P(e.ci_lower)) + '%;background:' + (below(e.p, 0.05) ? 'var(--accent)' : 'var(--mute)') + '"></div>') +
      (!has(e.estimate) ? '' : '<div style="position:absolute;top:10px;width:10px;height:10px;border-radius:50%;margin-left:-5px;left:' + P(e.estimate) + '%;background:' + (below(e.p, 0.05) ? 'var(--accent)' : 'var(--mute)') + '"></div>') + '</div>' +
      '<div class="mono" style="' + vcol + '">' + val(e) + '</div></div>';
    const ticks = '<div style="display:flex;gap:12px"><div style="flex:none;width:130px"></div><div class="mono" style="flex-grow:1;position:relative;height:16px;min-width:160px;font-size:11px;color:var(--mute)">' + niceTicks(lo, hi).map((v, i, T) => '<span style="position:absolute;left:' + P(v) + '%;transform:translateX(-50%)">' + tickTxt(v, T) + '</span>').join('') + '</div><div class="mono" style="' + vcol + '"></div></div>';
    return '<div style="padding:8px 0;border-top:1px solid var(--line)"><div style="font-weight:600;margin-bottom:4px">' + esc(nm(id)) + '</div>' + es.map(row).join('') + ticks + '</div>';
  };
  const hdr = '<div style="display:flex;gap:12px;font-size:11px;color:var(--mute);padding-bottom:4px"><div style="flex:none;width:130px">Method</div><div style="flex-grow:1;min-width:160px">Direct effect with its ' + ciL(est[0] && est[0].ci_level) + ' (each exposure on its own axis)</div><div class="mono" style="' + vcol + ';font-size:11px">' + lab + '</div></div>';
  return '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;gap:8px"><h2 style="margin:0 0 8px;font-size:16px;font-weight:600">Direct effects across methods</h2><span class="mono" style="font-size:11px;color:var(--mute)">' + (lor ? 'log odds ratio per unit of each exposure' : 'per unit of each exposure') + ' · dashed line = no effect · coloured = P &lt; 0.05</span></div><div style="overflow-x:auto"><div style="min-width:min-content">' + hdr + ids.map(block).join('') + '</div></div></section>';
}
function mvReview(pair, pay, ids, nm, lor) {
  if (!pair || !pair.folder) return '';   // Round 118 (I-105): the multivariable pair of a mediation study has its review too
  S.mvrev = S.mvrev || {}; const R = S.mvrev[pair.folder];
  if (R === undefined) { S.mvrev[pair.folder] = null; send('mv_review', { folder: pair.folder }); }
  const box = (inner) => '<section id="mvrev" style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:12px"><h2 style="margin:0;font-size:16px;font-weight:600">Which variants drive the heterogeneity?</h2>' + inner + '</section>';
  if (!R) return box('<div style="font-size:13px;color:var(--mute)">Working out each variant\'s contribution…</div>');
  if (R.error) return box('<div style="font-size:13px;color:var(--warn)">' + esc(R.error) + '</div>');
  // Round 75c: tick any variants and rerun without them; every rerun is compared with the main analysis in one table
  S.mvsel = S.mvsel || {}; const sel = S.mvsel[pair.folder] = S.mvsel[pair.folder] || [];
  const all = R.rows || [], shown = S.mvAll ? all : all.slice(0, 10), top = all.filter((r) => r.share >= 0.03).map((r) => r.variant_id), lasso = R.lasso || [], hasL = lasso.length > 0 || ((pay || {}).estimates || []).some((e) => e.method === 'mvlasso');   // Round 123 (I-500): MVMR-Lasso is named only when it was run
  const ck = (id) => '<input type="checkbox" data-a="mv_tick" data-v="' + esc(id) + '" aria-label="Leave out ' + esc(id) + '"' + (sel.indexOf(id) >= 0 ? ' checked' : '') + (S.sensBusy ? BZ : '') + ' style="width:18px;height:18px;accent-color:var(--accent);cursor:pointer">';
  const th = (t, k, r) => '<th style="padding:6px 12px 6px 0;font-weight:500;vertical-align:bottom' + (r ? ';text-align:right' : '') + '">' + t + (k ? KEY(k) : '') + '</th>';
  const rows = shown.map((r) => '<tr data-snp="' + esc(r.variant_id) + '" style="border-top:1px solid var(--line);background:' + (sel.indexOf(r.variant_id) >= 0 ? 'var(--panel2)' : 'transparent') + '"><td style="padding:6px 12px 6px 0;width:28px">' + ck(r.variant_id) + '</td><td class="mono" style="padding:6px 12px 6px 0">' + esc(r.variant_id) + '</td><td class="mono" style="padding:6px 12px 6px 0;text-align:right">' + fx(r.q, 1) + '</td><td class="mono" style="padding:6px 12px 6px 0;text-align:right">' + fx(100 * r.share, 1) + '%</td>' + (hasL ? '<td style="padding:6px 0">' + (r.lasso ? 'yes' : '') + '</td>' : '') + '</tr>').join('');
  const sm = (lab, v, on) => '<button type="button" data-a="mv_pick" data-v="' + v + '"' + (S.sensBusy ? BZ : !on ? ' disabled' : '') + ' style="height:32px;padding:0 12px;border-radius:999px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px;font-weight:550;opacity:' + (on ? 1 : .5) + '">' + esc(lab) + '</button>';
  const picks = '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:8px"><span style="font-size:12px;color:var(--mute)">Tick:</span>' + (hasL ? sm('the ' + lasso.length + ' MVMR-Lasso flag' + (lasso.length === 1 ? '' : 's'), 'lasso', lasso.length) : '') + sm('the ' + top.length + ' contributing 3% or more of Q', 'top', top.length) + sm('none', 'none', sel.length) +
    (all.length > 10 ? '<button type="button" data-a="mv_all" style="margin-left:auto;border:0;background:transparent;color:var(--accent);font-weight:550;font-size:12px">' + (S.mvAll ? 'Show the 10 largest' : 'Show all ' + all.length + ' variants') + '</button>' : '') + '</div>';
  const hidden = sel.filter((id) => !shown.some((r) => r.variant_id === id)).length;
  const run = '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px">' + cta(S.sensBusy ? (S.sensBusy === 'mvsens' ? 'Running…' : 'Waiting: another run is going on') : 'Rerun without the ' + sel.length + ' ticked variant' + (sel.length === 1 ? '' : 's'), 'mv_sens', 'ticked', 'height:40px;padding:0 18px;font-size:13px' + (sel.length && !S.sensBusy ? '' : ';opacity:.5;pointer-events:none')) +
    '<span style="font-size:12px;color:var(--mute)">' + (sel.length ? sel.length + ' ticked' + (hidden ? ' (' + hidden + ' not in the rows shown)' : '') + '. Every method of the main analysis is rerun without them.' : 'Tick the variants to leave out, then rerun.') + '</span></div>';
  return box('<div style="font-size:13px;color:var(--mute)">Cochran\'s Q of MVMR-IVW is ' + fx(R.q_total, 1) + ' on ' + R.df + ' degrees of freedom. Each variant\'s contribution is listed, largest first' + (hasL ? ', with whether MVMR-Lasso left it out as pleiotropic' : '') + '. Heterogeneity is reported, not removed: rerunning without chosen variants is a sensitivity analysis, compared with the main result below, never in its place.</div>' +
    picks + '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;width:100%"><tr style="color:var(--mute);text-align:left">' + th('Leave out') + th('Variant', 'rsID') + th('Contribution to Q', "Cochran's Q of the variant", 1) + th('Share', '% of the total Q', 1) + (hasL ? th('Flagged by MVMR-Lasso', 'left out as pleiotropic') : '') + '</tr>' + rows + '</table></div>' + run + (S.sensBusy && S.lives.sens && S.lives.sens.open ? vLive('Running the sensitivity analysis.', 'The comparison below will include it when it is done.', true, 'sens') : '') + mvCompare(pair, pay, ids, nm, lor));
}
// Round 119 (I-284): the sensitivity sets of a pair were not named on Results (the live test saw "1 pair" and no sign of its two sets)
function sensNote(pair) {
  const L = sensFor(pair.folder), old = oldSetsNote(pair); if (!L.length) return old;
  const row = (x) => { const e = ((S.payloads[x.folder] || {}).estimates || []).find((r) => r.method === 'ivw_mre' && r.estimand === 'causal_effect');
    return '<li>' + esc(plainLbl(x.label) || x.kind || x.folder) + (e ? ': IVW ' + fx(e.estimate, 3) + ' (' + seP(e.se) + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + ')' : '') + '</li>'; };
  return old + '<section style="margin-top:14px;padding:16px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);font-size:13px"><div style="font-weight:600;margin-bottom:6px">Sensitivity sets of this pair (' + L.length + ')</div>' +
    '<ul style="margin:0 0 10px;padding-left:18px">' + L.map(row).join('') + '</ul><div style="color:var(--mute);margin-bottom:8px">Each is a rerun with other choices, compared with this main result; it never replaces it.</div>' +
    '<button type="button" data-a="to_outliers" style="' + BTN2 + '">Compare them in Review instruments</button></section>';
}
// Round 75c: the main analysis and every rerun without chosen variants, side by side, for one method at a time
function mvCompare(pair, pay, ids, nm, lor) {
  const sens = (S.sens || []).filter((x) => x.parent === pair.folder && S.payloads[x.folder]); if (!sens.length) return '';
  const avail = Array.from(new Set((pay.estimates || []).filter((e) => e.estimand === 'direct_effect').map((e) => e.method)));
  const m = avail.indexOf(S.mvcmpM) >= 0 ? S.mvcmpM : (avail.indexOf('mvivw') >= 0 ? 'mvivw' : avail[0]);
  const qOf = (p) => (p.diagnostics || []).find((d) => d.method === 'mvivw' && d.name === 'mv_q'), lev = ((pay.estimates || [])[0] || {}).ci_level;
  const b = lor ? 'log OR' : 'β', base = {};
  (pay.estimates || []).filter((e) => e.estimand === 'direct_effect' && e.method === m).forEach((e) => { base[e.exposure_id] = e; });
  const cell = (e, ref) => { if (!e) return '<td style="padding:8px 12px 8px 0;color:var(--mute)">not run</td>';
    const d = ref && ref !== e ? e.estimate - ref.estimate : null;
    return '<td style="padding:8px 12px 8px 0;vertical-align:top"><span class="mono" style="color:' + (below(e.p, 0.05) ? 'var(--text)' : 'var(--mute)') + '">' + fx(e.estimate, 3) + '</span><div class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">' + seP(e.se) + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + ' · P ' + fp(e.p) + '</div>' +
      (d != null ? '<div class="mono" style="font-size:11px;white-space:nowrap;color:' + (Math.sign(e.estimate) !== Math.sign(ref.estimate) ? 'var(--warn)' : 'var(--mute)') + '">change ' + (d > 0 ? '+' : '') + fx(d, 3) + '</div>' : '') + '</td>'; };
  const row = (lab, note, p, ref) => { const est = (p.estimates || []).filter((e) => e.estimand === 'direct_effect' && e.method === m), q = qOf(p), n = (est[0] || {}).n_ivs_used;
    return '<tr style="border-top:1px solid var(--line)"><td style="padding:8px 12px 8px 0;vertical-align:top"><div style="font-weight:550">' + lab + '</div><div style="font-size:11px;color:var(--mute);max-width:260px">' + note + '</div></td><td class="mono" style="padding:8px 12px 8px 0;vertical-align:top;text-align:right">' + (n == null ? '' : n) + '</td>' +
      ids.map((id) => cell(est.find((e) => e.exposure_id === id), ref ? base[id] : null)).join('') + '<td class="mono" style="padding:8px 0;vertical-align:top;text-align:right;white-space:nowrap">' + (q ? fx(q.value, 1) + '<div style="font-size:11px;color:var(--mute)">P ' + fp(q.p) + '</div>' : '') + '</td></tr>'; };
  const rows = row('Main analysis', 'all instruments', pay, false) + sens.map((x) => row('Without ' + x.remove.length + ' variant' + (x.remove.length === 1 ? '' : 's'), esc(x.why ? x.why + ': ' : '') + '<span class="mono">' + esc(x.remove.slice(0, 6).join(', ') + (x.remove.length > 6 ? ', …' : '')) + '</span>', S.payloads[x.folder], true)).join('');
  const msel = avail.length > 1 ? '<label style="display:flex;align-items:center;gap:8px;font-size:12px;color:var(--mute)">Method <select data-a="mv_cmp_m" id="mv_cmp_m" style="' + selStyle + ';height:34px">' + avail.map((k) => '<option value="' + k + '"' + (k === m ? ' selected' : '') + '>' + esc(MSHORT(k)) + '</option>').join('') + '</select></label>' : '';
  const th = (t, k, r) => '<th style="padding:6px 12px 6px 0;font-weight:500;vertical-align:bottom' + (r ? ';text-align:right' : '') + '">' + t + (k ? KEY(k) : '') + '</th>';
  return '<div style="display:flex;flex-direction:column;gap:10px;margin-top:8px;padding-top:16px;border-top:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:10px"><h3 style="margin:0;font-size:15px;font-weight:600">Comparison with the main analysis</h3>' + msel + '</div>' +
    '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;width:100%;min-width:' + (300 + 170 * ids.length) + 'px"><tr style="color:var(--mute);text-align:left">' + th('Analysis', 'variants left out') + th('Variants', 'instruments used', 1) + ids.map((id) => th(esc(nm(id)), 'direct effect ' + b + ' · ' + ciL(lev) + ' · P')).join('') + th("Cochran's Q", 'MVMR-IVW, P', 1) + '</tr>' + rows + '</table></div>' +
    '<div style="font-size:12px;color:var(--mute)">Change: the difference from the main analysis (amber when the sign flips). Q and P values after leaving variants out are descriptive only, because choosing the variants after seeing them makes them optimistic. Report the main analysis, and these as sensitivity analyses with the reason each variant was left out.</div></div>';
}
// ---- Round 57: mediation summary, read from the mediation script's results table ----
// Round 118 (I-103): the indirect effect with the exposure-on-mediator effect from the weighted median, as a sensitivity row, and a
// flag when that effect differs strongly between IVW and the weighted median (the indirect effect is then sensitive to it)
function medSens(m, g, ef, td) { const a = g(m, 'two-step', 'exposure on mediator'), w = g(m, 'two-step (weighted median)', 'exposure on mediator'), iw = g(m, 'product (weighted median)', 'indirect'); if (!a || !w || !iw) return '';
  const z = Math.abs(a.estimate - w.estimate) / Math.sqrt(a.se * a.se + w.se * w.se), dif = z > 1.96 || Math.sign(a.estimate) !== Math.sign(w.estimate);
  return '<tr><td style="' + td + ';font-size:12px;color:var(--mute)">' + IC_SUB + ' sensitivity: exposure on mediator by the weighted median</td><td style="' + td + '"></td><td class="mono" style="' + td + '">' + ef(iw) + '</td><td colspan="2" style="' + td + ';font-size:12px;color:' + (dif ? 'var(--warn)' : 'var(--mute)') + '">' +
    (dif ? 'The exposure-on-mediator estimate differs strongly between methods (IVW ' + fx(Number(a.estimate), 3) + ', weighted median ' + fx(Number(w.estimate), 3) + '); the indirect effect is sensitive to it.' : 'IVW ' + fx(Number(a.estimate), 3) + ', weighted median ' + fx(Number(w.estimate), 3) + ': consistent.') + '</td></tr>'; }
function medSection() {
  if (S.kind !== 'mediation') return '';
  if (!S.mvoAsked && mvoPairs().length) setTimeout(mvoAsk, 0);   // Round 118 (I-106): the overlap answers (and any conflict) are known here too
  const miss = (S.pairs || []).filter((p) => p.med && !p.folder).map((p) => p.exName + ' \u2192 ' + p.outName);   // Round 97: say which step is missing
  if (!S.medRes) return '<section style="padding:20px;border-radius:20px;background:var(--panel);border:1px solid ' + (miss.length ? 'var(--warn)' : 'var(--line)') + ';font-size:13px;color:' + (miss.length ? 'var(--text)' : 'var(--mute)') + '">' + (miss.length ? 'Mediation cannot be computed: ' + (miss.length === 1 ? 'this step has' : 'these steps have') + ' no result: ' + esc(miss.join('; ')) + '. The Run screen and its activity log say why. Fix it and run again; the saved steps are reused.' : S.medErr ? '<span style="color:var(--warn)">' + esc(S.medErr) + '</span>' : 'Mediation: the summary appears when every step has run.') + '</section>';   // Round 119 (I-296): why the steps were not combined
  const R = S.medRes.rows, sp = S.medRes.spec || {}, lor = sp.scale === 'log_or', g = (m, me, q) => R.find((r) => r.mediator === m && r.method === me && r.quantity === q);
  const f3 = (v, d) => fx(Number(v), d);   // Round 134 (A-267): the digits of the report
  const ef = (r) => !r ? '–' : lor ? 'OR ' + f3(Math.exp(r.estimate), 2) + ' (' + ciN(r.ci_lower, r.ci_upper, 2, true) + (seP(r.se) ? '; SE of log OR ' + fx(Number(r.se), 3) : '') + ')' : 'β ' + f3(r.estimate, 3) + ' (' + seP(r.se) + ciN(r.ci_lower, r.ci_upper, 3, false) + ')';
  const cil = ciL(sp.ci_level), ek = KEY((lor ? 'odds ratio' : 'β') + ' (' + cil + ')'), pk = KEY('% of the total effect (' + cil + ')');
  const tot = R.find((r) => r.quantity === 'total'), meds = Array.from(new Set(R.map((r) => r.mediator))).filter((m) => m !== '(none)'), weak = tot && tot.ci_lower <= 0 && tot.ci_upper >= 0;
  const pc = (r) => !r ? '–' : weak ? 'not estimable' : Math.round(100 * r.estimate) + '% (' + Math.round(100 * r.ci_lower) + '% to ' + Math.round(100 * r.ci_upper) + '%)';   // Round 116 (I-29): no share of an effect that may be zero
  const odd = !weak && R.some((r) => r.quantity === 'proportion mediated' && (r.method === 'product' || r.method === 'difference') && (r.estimate < 0 || r.estimate > 1));   // Round 134 (A-238)
  const td = 'padding:8px 12px 8px 0;border-top:1px solid var(--line)', th = 'padding:8px 12px 8px 0;font-weight:500;text-align:left';
  const tn = (n) => { const t = trOf('lib:' + n) || dispNm(n); return t || n; }, dn = (n) => { const t = tn(n); return t !== n ? ' <span style="font-size:11px;color:var(--mute)">(dataset ' + esc(n) + ')</span>' : ''; };   // Round 118 (I-102): trait names; the dataset only in brackets
  const rows = meds.map((m) => '<tr><td style="' + td + '">' + (m === '(all together)' ? 'All mediators together' : esc(tn(m)) + dn(m)) + '</td><td class="mono" style="' + td + '">' + ef(g(m, 'MVMR', 'direct')) + '</td><td class="mono" style="' + td + '">' + ef(g(m, 'product', 'indirect')) + '</td><td class="mono" style="' + td + '">' + pc(g(m, 'product', 'proportion mediated')) + '</td><td class="mono" style="' + td + '">' + pc(g(m, 'difference', 'proportion mediated')) + '</td></tr>' + medSens(m, g, ef, td)).join('');
  // Round 119 (I-296): a dataset whose scale changed after the steps ran, and a binary mediator, are said on the panel
  const scl = (sp.scale_stale || []).length ? '<div role="alert" style="font-size:12px;color:var(--warn)"><span class="mono" style="font-size:11px">SCALE CHANGED</span> The scale of ' + esc([].concat(sp.scale_stale).join(' and ')) + ' changed after these steps ran (a conversion to log odds ratios or its undoing). Run the steps again before publishing.</div>' : '';
  const bmd = (sp.bin_med || []).length ? '<div style="font-size:12px;color:var(--mute)">' + esc([].concat(sp.bin_med).join(' and ')) + ([].concat(sp.bin_med).length === 1 ? ' is' : ' are') + ' binary: the exposure-on-mediator effect is on the log odds scale, so the product of coefficients is approximate and the difference in coefficients is preferred (Burgess et al. 2017).</div>' : '';
  return '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid ' + (weak ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px">' + scl + bmd + '<div style="display:flex;justify-content:space-between;align-items:baseline;flex-wrap:wrap;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Mediation: ' + esc(tn(sp.x_label || '')) + ' → ' + esc(tn(sp.y_label || '')) + '</h2><span class="mono" style="font-size:11px;color:var(--mute)">04_across_pairs/mediation/mediation.R</span></div>' +
    ovlConfNote() + '<div style="font-size:13px">Total effect (univariable MR, IVW): ' + ef(tot).replace(' (', ' (' + cil + ' ') + '.' + (weak ? ' <span style="color:var(--warn)">Its confidence interval includes no effect, so a proportion mediated is not estimable.</span>' : '') + '</div>' +
    (lor ? '<div role="note" style="font-size:12px;padding:10px 12px;border-radius:10px;background:var(--panel2)">Binary outcome: the total and direct effects are the main results. The indirect effect and the proportion mediated are approximate here, because odds ratios do not add up across paths (they are not collapsible); Burgess et al. (2017) recommend reporting the total and direct effects only for a binary outcome.</div>' : '') +
    '<div style="overflow-x:auto"><table style="width:100%;border-collapse:collapse;font-size:13px"><tr style="color:var(--mute)"><th style="' + th + '">Mediator</th><th style="' + th + '">Direct effect (MVMR)' + ek + '</th><th style="' + th + '">Indirect effect (product)' + ek + '</th><th style="' + th + '">Proportion mediated (product)' + pk + '</th><th style="' + th + '">Proportion mediated (difference)' + pk + '</th></tr>' + rows + '</table></div>' + (odd ? '<div role="note" style="font-size:12px;color:var(--warn)">A proportion mediated below 0% or above 100% is not a share of the total effect: either the direct and the indirect effect have opposite signs, or, with the product of coefficients, the two do not add up to the total effect. Report the effects instead.</div>' : '') +
    '<div style="font-size:12px;color:var(--mute)">These numbers use the main analysis of every step, with all its instruments; reruns without chosen variants are sensitivity analyses shown on their own pair, never used here. Product of coefficients: effect of the exposure on the mediator times the effect of the mediator on the outcome given the exposure (two-step MR). Difference: total minus direct effect. ' + ciL(sp.ci_level) + 's by the delta method, treating the estimates as independent (Carter et al. 2021).</div></section>';
}
// Round 119 (I-150, I-153): the rescaled and observational sentences next to the estimate, marked as rescaling only
// ---- Round 119 (I-128, L3): one variant table for every grouped list (palindromic, instrument screen, outliers, LD ties) ----
// groups: [{ name, ids: [variant ids], why: { id: reason } }]. Groups are closed by default; opened, they list every variant with its
// numbers, why it is in the group and its other flags. Ticks feed an instant IVW preview; the full method set runs only with the run button.
const isPal = (v) => { const a = String(v.ea || '').toUpperCase(), b = String(v.oa || '').toUpperCase(); return (a === 'A' && b === 'T') || (a === 'T' && b === 'A') || (a === 'C' && b === 'G') || (a === 'G' && b === 'C'); };
// Round 119 (I-335): the SE in front of the interval, everywhere an estimate is shown ('' when the method gives none)
function seP(se, d) { return se != null && se !== '' && isFinite(Number(se)) && Number(se) > 0 ? 'SE ' + fx(Number(se), d || 3) + '; ' : ''; }
// Round 134 (A-087): the instant IVW uses the IVW model and the confidence level of the analysis (it was always random effects with a floor and 95%)
function zOf(level) { const p = 1 - (1 - (Number(level) || 0.95)) / 2; let lo = 0, hi = 10;
  const cdf = (x) => { let s = x, t = x; for (let i = 1; i < 200; i++) { t *= x * x / (2 * i + 1); s += t; if (t < 1e-17 * s) break; } return 0.5 + s * Math.exp(-x * x / 2) / Math.sqrt(2 * Math.PI); };
  for (let i = 0; i < 60; i++) { const m = (lo + hi) / 2; if (cdf(m) < p) lo = m; else hi = m; } return (lo + hi) / 2; }
function quickIvw(vs, pay) {
  const k = vs.filter((v) => isFinite(v.bx) && isFinite(v.by) && v.sy > 0 && v.bx !== 0); if (k.length < 2) return null;
  let sw = 0, swb = 0; k.forEach((v) => { const w = v.bx * v.bx / (v.sy * v.sy); sw += w; swb += w * (v.by / v.bx); }); const b = swb / sw;
  let q = 0; k.forEach((v) => { const r = v.by / v.bx, s = Math.abs(v.sy / v.bx); q += ((r - b) / s) * ((r - b) / s); });
  const md = ((pay || {}).settings || {}).ivw_model || 'mre_floor', ph = Math.sqrt(q / (k.length - 1)), z = pay ? zOf(pairLevel(pay)) : 1.959964;
  const se = Math.sqrt(1 / sw) * (md === 'fixed' ? 1 : md === 'mre' ? ph : Math.max(1, ph)); return { b: b, se: se, lo: b - z * se, hi: b + z * se, n: k.length };
}
// Phase C speed: the per-variant rows (with a leave-one-out IVW each, n squared work) and the detector agreement are kept per payload until
// the payload, its kept variants, the instrument list or the detector choice change; callers only read them.
const _vgMemo = new WeakMap(), _dasMemo = new WeakMap(), _vgRsMemo = new WeakMap(), _vgInMemo = new WeakMap();
function vgRows(pay, ids) {
  const sig = (pay.variants || []).map((v) => v.keep ? 1 : 0).join(''), key = ids ? ids.join('\u0001') : '*'; let m = _vgMemo.get(pay);
  if (!m || m.sig !== sig) { m = { sig: sig, rows: {} }; _vgMemo.set(pay, m); }
  if (!m.rows[key]) m.rows[key] = vgRowsCalc(pay, ids); return m.rows[key].slice();
}
function vgRowsCalc(pay, ids) {
  const all = (pay.variants || []).filter((v) => v.keep), wsum = all.reduce((a, v) => a + (v.bx * v.bx) / (v.sy * v.sy), 0), full = quickIvw(all, pay), zl = zOf(pairLevel(pay));
  return (ids ? (pay.variants || []).filter((v) => ids.indexOf(v.id) >= 0) : all).map((v) => { const w = (v.bx * v.bx) / (v.sy * v.sy), r = v.by / v.bx, s = Math.abs(v.sy / v.bx), loo = quickIvw(all.filter((x) => x.id !== v.id), pay);
    return Object.assign({}, v, { F: (v.bx / v.sx) * (v.bx / v.sx), ratio: r, rse: s, rlo: r - zl * s, rhi: r + zl * s, wshare: v.keep && wsum ? w / wsum : 0, loo: loo, pal: isPal(v), full: full }); });
}
function vgFlags(pay, v, p) {
  const f = []; if (v.pal) f.push('palindromic'); const ds = detAgreeSets(pay).cnt[v.id]; if (ds) f.push.apply(f, ds);
  const pr = ((p && p.ledger && p.ledger.proxies) || []).find((x) => x.id === v.id); if (pr) f.push('outcome proxy ' + pr.proxy);
  if (!v.keep) f.push(v.lowf ? 'left out: F below the minimum of the settings' : 'not used in the analysis'); return f;
}
// Round 119 (I-140): nearest gene of each instrument (Ensembl VEP, cached in the study): 'GENE' inside a gene, 'GENE (12 kb)' outside
function geneMap(g) { const o = {}; Object.keys(g || {}).forEach((k) => { const x = g[k]; o[k] = x.gene + (x.kb != null && isFinite(x.kb) && Number(x.kb) > 0 ? ' (' + x.kb + ' kb)' : ''); }); return o; }
function geneBar(pay) { const ids = ((pay || {}).variants || []).map((v) => v.id).filter((id) => /^rs[0-9]+$/.test(id)); if (!ids.length) return ''; const have = ids.filter((id) => (S.genes || {})[id]).length;
  return '<div style="display:flex;gap:10px;align-items:center;font-size:12px;color:var(--mute)">' + (have === ids.length ? 'Nearest genes shown for all ' + ids.length + ' variants (Ensembl VEP, saved in the study).' : (have ? have + ' of ' + ids.length + ' variants have their nearest gene.' : 'Nearest genes not looked up yet.') + ' <button type="button" data-a="genes_lookup" ' + (S.genesBusy ? BZ : '') + ' style="height:28px;padding:0 10px;border-radius:8px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">' + (S.genesBusy ? 'Looking up\u2026' : 'Look up the nearest genes') + '</button> <span>Sends only the rsIDs to Ensembl.</span>') + '</div>'; }
// Round 119 (full speed check): variant -> names of its groups, reused while the groups are the same arrays with the same names
function vgInGroups(groups) { const k0 = groups.length && groups[0].ids, c = k0 && typeof k0 === 'object' ? _vgInMemo.get(k0) : null;
  if (c && c.ids.length === groups.length && groups.every((g, i) => g.ids === c.ids[i] && g.name === c.names[i])) return c.m;
  const m = {}; groups.forEach((g) => g.ids.forEach((id) => { (m[id] = m[id] || []).push(g.name); })); if (k0 && typeof k0 === 'object') _vgInMemo.set(k0, { ids: groups.map((g) => g.ids), names: groups.map((g) => g.name), m: m }); return m; }
function vGroups(key, groups, opts) {
  opts = opts || {}; const p = curPair(), pay = opts.pay !== undefined ? opts.pay : (curPay() || (opts.noPay ? { variants: [] } : null)); if (!pay) return ''; S.vg = S.vg || {}; S.vgDefs = S.vgDefs || {}; S.vgDefs[key] = groups; const st = S.vg[key] = S.vg[key] || { open: {}, sel: {}, sort: 'wshare', dir: -1, q: '' };
  const all = vgRows(pay), byId = {}; all.forEach((r) => { byId[r.id] = r; }); (pay.variants || []).forEach((v) => { if (!byId[v.id]) byId[v.id] = vgRows(pay, [v.id])[0]; });
  const pos = (p && p.ledger && p.ledger.pos) || {}, gene = (S.genes || {}), f3 = (x) => (x == null || !isFinite(x) ? '' : fcol(x)), pct = (x) => (100 * x).toFixed(x < 0.1 ? 1 : 0) + '%';
  const nameOnly = !!opts.noPay && !(pay.variants || []).length; if (nameOnly) groups.forEach((g) => g.ids.forEach((id) => { byId[id] = byId[id] || { id: id, keep: false, nameOnly: true }; }));   // Round 119 (I-159): before the analysis the variants are listed and ticked by name
  const strongest = all.slice().sort((a, b) => b.F - a.F)[0], inGroups = vgInGroups(groups);
  const cols = [['id', 'Variant'], ['pos', 'chr:pos'], ['gene', 'Gene'], ['alleles', 'EA/OA'], ['eafx', 'EAF'], ['bx', 'Exposure beta (SE)'], ['px', 'P exposure'], ['F', 'F'], ['by', 'Outcome beta (SE)'], ['py', 'P outcome'], ['ratio', 'Ratio (' + Math.round(1000 * pairLevel(pay)) / 10 + '% CI)'], ['wshare', 'IVW weight'], ['loo', 'IVW without it'], ['why', 'Why in this group'], ['flags', 'Other flags']];
  if (nameOnly) cols.splice(0, cols.length, ...cols.filter((c) => c[0] === 'id' || c[0] === 'why'));
  const sortv = (r, c) => c === 'loo' ? (r.loo ? r.loo.b : NaN) : (typeof r[c] === 'number' ? r[c] : String(r[c] || ''));
  const q = st.q.toLowerCase();
  const grp = groups.map((g, gi) => { const ck = st.sort + '|' + st.dir + '|' + q, present = g.ids.reduce((a, id) => a + (byId[id] ? 1 : 0), 0), c = _vgRsMemo.get(g.ids), W = g.whyAll || g.why;
    const hit = !!q && g.name.replace(/ \([^()]*\)$/, '').toLowerCase().indexOf(q) >= 0;   // Round 119 (I-322): a group whose name matches keeps all its variants
    let rs, top;   // Round 119 (full speed check): a group's sorted rows are reused while its rows, sort, search, genes and reasons are unchanged
    if (c && c.ck === ck && c.gene === gene && c.why === W && c.present === present && c.rs.every((r) => byId[r.id] === r)) { rs = c.rs.slice(); top = c.top; }
    else { rs = g.ids.map((id) => byId[id]).filter(Boolean).filter((r) => !q || hit || (r.id + ' ' + (gene[r.id] || '') + ' ' + (W && W[r.id] || '')).toLowerCase().indexOf(q) >= 0);
      rs.sort((a, b) => { const x = sortv(a, st.sort), y = sortv(b, st.sort); return (x > y ? 1 : x < y ? -1 : 0) * st.dir; });
      top = rs.filter((r) => r.keep).sort((a, b) => b.F - a.F)[0]; _vgRsMemo.set(g.ids, { ck: ck, gene: gene, why: W, present: present, rs: rs.slice(), top: top }); }
    const mk = () => { const used = rs.filter((r) => r.keep), w = used.reduce((a, r) => a + r.wshare, 0), mf = used.length ? used.reduce((a, r) => a + r.F, 0) / used.length : null;
    const allOn = rs.length && rs.every((r) => st.sel[r.id]), open = !!st.open[gi] || (!!S.selVar && st.open[gi] !== false && rs.some((r) => r.id === S.selVar)); (st._auto = st._auto || {})[gi] = open;
    const head = '<div style="display:flex;align-items:center;gap:10px;padding:10px 0;border-top:1px solid var(--line)">' + (opts.pick ? '<input type="checkbox" data-a="vg_all" data-v="' + key + '|' + gi + '" ' + (allOn ? 'checked' : '') + ' aria-label="Tick every variant of ' + esc(g.name) + '">' : '') +
      '<button type="button" data-a="vg_tog" data-v="' + key + '|' + gi + '" aria-expanded="' + open + '" style="flex:1;text-align:left;background:none;border:0;color:var(--text);font-size:13px;cursor:pointer">' + (open ? '▾ ' : '▸ ') + '<b>' + esc(g.name) + '</b>: ' + rs.length + ' variant' + (rs.length === 1 ? '' : 's') + (nameOnly ? ', numbers after the analysis' : used.length ? ', ' + pct(w) + ' of the IVW weight, mean F ' + mf.toFixed(0) + ', strongest ' + esc(top.id) : ', none used in the analysis') + '</button></div>';
    const cell = (r, c) => { switch (c) { case 'id': return (opts.pick ? '<input type="checkbox" data-a="vg_pick" data-v="' + key + '|' + esc(r.id) + '" ' + (st.sel[r.id] ? 'checked' : '') + '> ' : '') + esc(r.id); case 'pos': return esc(pos[r.id] || ''); case 'gene': return esc(gene[r.id] || ''); case 'alleles': return esc((r.ea || '') + '/' + (r.oa || ''));
      case 'eafx': return f3(r.eafx) + (r.eafy != null ? ' / ' + f3(r.eafy) : ''); case 'bx': return f3(r.bx) + ' (' + f3(r.sx) + ')'; case 'by': return f3(r.by) + ' (' + f3(r.sy) + ')'; case 'px': return r.px != null ? fp(r.px) : ''; case 'py': return r.py != null ? fp(r.py) : ''; case 'F': return r.F.toFixed(1);
      case 'ratio': return f3(r.ratio) + ' (' + f3(r.rlo) + ' to ' + f3(r.rhi) + ')'; case 'wshare': return r.keep ? pct(r.wshare) : ''; case 'loo': return r.loo ? f3(r.loo.b) + ' (' + f3(r.loo.lo) + ' to ' + f3(r.loo.hi) + ')' : '';
      case 'why': return esc(vgWhy(g, r.id, q)); case 'flags': return esc(vgFlags(pay, r, p).concat((inGroups[r.id] || []).length > 1 ? ['also in ' + inGroups[r.id].filter((n) => n !== g.name).join(', ')] : []).join('; ')); } return ''; };
    const table = open && rs.length ? '<div style="overflow-x:auto"><table class="mono" style="font-size:11px;border-collapse:collapse;width:100%"><thead><tr>' + cols.map((c) => '<th style="text-align:left;padding:4px 6px;border-bottom:1px solid var(--line)"><button type="button" data-a="vg_sort" data-v="' + key + '|' + c[0] + '" style="background:none;border:0;color:var(--mute);font-size:11px;cursor:pointer">' + c[1] + (st.sort === c[0] ? (st.dir < 0 ? ' ↓' : ' ↑') : '') + '</button></th>').join('') + '</tr></thead><tbody>' +
      rs.map((r) => '<tr data-snp="' + esc(r.id) + '"' + (r.keep ? '' : ' style="opacity:0.6"') + '>' + cols.map((c) => '<td style="padding:4px 6px;border-bottom:1px solid var(--line);white-space:nowrap">' + cell(r, c[0]) + '</td>').join('') + '</tr>').join('') + '</tbody></table></div>' : '';
    const miss = open ? g.ids.filter((id) => !byId[id]) : [];   // Round 119 (I-128): variants of a group that are not in this analysis (for example the ones a ties set would add)
    return head + table + (miss.length ? '<div style="font-size:11px;color:var(--mute);padding:4px 0 8px">' + ((pay.variants || []).length ? 'Not in this analysis, so no numbers here: ' : esc(opts.noPay || 'No numbers here: ')) + ' <span class="mono">' + esc(miss.join(', ')) + '</span></div>' : ''); };
    return { gi: gi, n: rs.length, hit: hit, html: mk }; });
  // Round 119 (I-322, I-325): with a search, groups whose name matches come first and groups without a match are hidden; at most
  // st.lim groups (100 at first) are drawn, the rest behind Show more, so a screen with thousands of traits stays quick
  const L = q ? grp.filter((o) => o.n > 0).sort((a, b) => (b.hit ? 1 : 0) - (a.hit ? 1 : 0) || a.gi - b.gi) : grp, lim = st.lim || 100;
  const grpHtml = (q ? '<div role="status" style="font-size:12px;color:var(--mute);padding:2px 0 6px">' + L.length + ' group' + (L.length === 1 ? '' : 's') + ' match "' + esc(st.q) + '"</div>' : '') + L.slice(0, lim).map((o) => o.html()).join('') +
    (L.length > lim ? '<button type="button" data-a="vg_more" data-v="' + key + '" style="margin:8px 0;height:32px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">Show more (' + (L.length - lim) + ' more group' + (L.length - lim === 1 ? '' : 's') + ')</button>' : '');
  const sel = Object.keys(st.sel).filter((id) => st.sel[id] && byId[id]), selUsed = sel.map((id) => byId[id]).filter((r) => r.keep), left = all.filter((r) => !st.sel[r.id]), pv = sel.length ? quickIvw(left, pay) : null, wsel = selUsed.reduce((a, r) => a + r.wshare, 0);
  const warn = [].concat(strongest && st.sel[strongest.id] ? ['The ticked variants include the strongest instrument (' + strongest.id + ', F ' + strongest.F.toFixed(0) + ').'] : [], wsel > 0.2 ? ['The ticked variants carry ' + pct(wsel) + ' of the IVW weight (more than 20%).'] : [],
    sel.filter((id) => (inGroups[id] || []).length > 1).length ? ['Some ticked variants are in several groups; each is counted once.'] : []);
  const prev = opts.pick && sel.length && nameOnly ? '<div role="status" style="margin-top:10px;padding:10px;border-radius:10px;background:var(--panel2);font-size:13px">' + sel.length + ' variant' + (sel.length === 1 ? '' : 's') + ' ticked. The estimate without them is shown in Instrument review, after the analysis.</div>' : opts.pick && sel.length ? '<div role="status" style="margin-top:10px;padding:10px;border-radius:10px;background:var(--panel2);font-size:13px">Without these ' + sel.length + ': IVW ' + (pv ? f3(pv.b) + ' (' + seP(pv.se) + f3(pv.lo) + ' to ' + f3(pv.hi) + '), ' + pv.n + ' variants left' : 'cannot be estimated (fewer than 2 variants left)') + ' (instant preview; all IVW ' + (all.length ? f3(all[0].full.b) : '') + '). The full set of methods runs only with the run button.' + warn.map((x) => '<div style="color:var(--warn);margin-top:4px">' + esc(x) + '</div>').join('') + '</div>' : '';
  const search = '<input data-a="vg_q" data-v="' + key + '" id="vgq_' + key + '" value="' + esc(st.q) + '" placeholder="Search variant, gene or reason" style="width:100%;box-sizing:border-box;padding:6px 8px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-size:12px;margin-bottom:6px">';
  return '<div class="vgroups">' + search + grpHtml + prev + '</div>';
}
// Round 119 (I-322): while searching, the reason shows the traits that match (from every trait of the variant, not the first 4),
// and says when the match comes only through interaction traits (for example BMI x smoking)
function vgWhy(g, id, q) { const all = g.whyAll && g.whyAll[id], first = (g.why && g.why[id]) || ''; if (!q || !all) return first;
  const m = String(all).split('; ').filter((t) => t.toLowerCase().indexOf(q) >= 0); if (!m.length) return first;
  return m.slice(0, 4).join('; ') + (m.length > 4 ? '; +' + (m.length - 4) : '') + (m.every((t) => /interaction|\s[x\u00d7]\s/i.test(t)) ? ' (only through interaction traits)' : ''); }
function vgSelected(key) { const st = (S.vg || {})[key]; return st ? Object.keys(st.sel).filter((id) => st.sel[id]) : []; }
function proxyStrip(pair, pay) {   // Round 119 (I-116)
  const px = ((pair || {}).ledger || {}).proxies || []; if (!px.length || !pay) return ''; const vs = (pay.variants || []).filter((v) => v.keep), ids = px.map((z) => z.id), hit = px.filter((z) => vs.some((v) => v.id === z.id)); if (!hit.length) return '';
  const md = ((pay.settings || {}).ivw_model || 'mre_floor'), a = quickIvw(vs, pay), w = quickIvw(vs.filter((v) => ids.indexOf(v.id) < 0), pay), f = (e) => e ? fx(e.b, 3) + ' (' + seP(e.se) + fx(e.lo, 3) + ' to ' + fx(e.hi, 3) + ')' : 'not estimable';
  return '<div style="box-sizing:border-box;padding:12px 16px;border-radius:12px;background:var(--panel);border:1px solid var(--line);font-size:13px">' + hit.length + ' instrument' + (hit.length === 1 ? '' : 's') + ' entered through an outcome proxy: ' + esc(hit.map((z) => z.id + ' via ' + z.proxy).join(', ')) + '. IVW (' + (md === 'fixed' ? 'fixed effect' : 'random effects') + ') with ' + (hit.length === 1 ? 'it' : 'them') + ' ' + f(a) + '; without ' + f(w) + (a && w && a.b ? ', ' + (100 * (w.b - a.b) / Math.abs(a.b)).toFixed(0) + '% change' : '') + '. <span style="color:var(--mute)">Quick estimate on screen; the report gives the same numbers.</span>' + (vs.length - hit.length >= 2 ? ' <button type="button" data-a="run_proxy" ' + (S.sensBusy ? BZ : '') + ' style="height:30px;padding:0 10px;border-radius:8px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">' + (S.sensBusy === 'proxy' ? 'Running\u2026' : sensFor(pair.folder).some((x) => x.kind === 'proxy') ? 'Run every method without them again' : 'Run every method without them') + '</button>' : '') + sensBox(['proxy']) + '</div>';
}
function rescaleStrip() { const p = S.pairs[S.rp] || {}, v = ((S.notes || {}).preview || {})[p.folder]; if (!v) return ''; const xs = [].concat(v.rescale || [], v.obs ? [v.obs] : []); if (!xs.length) return '';
  return '<div style="margin-top:12px;padding:14px;border-radius:14px;background:var(--panel2);font-size:13px"><div style="font-size:11px;color:var(--mute);margin-bottom:6px">RESCALED AND COMPARED (rescaling only, no new information; edit on the Publish step)</div>' + xs.map((x) => '<div style="margin-top:4px">' + esc(x) + '</div>').join('') + '</div>'; }
function vResults() {
  const pair = dispPair(curPair()), pay = curPay();   // Round 117 (I-56): trait names
  if (pair && pay && pair.mv) return vResultsMV(pair, pay);   // Round 50
  if (!pair || !pay) return frame('study', 'results', '<header>' + eyebrow('STEP 6 OF 7 · RESULTS') + h1('No results yet') + sub(!(S.pairs || []).length && (S.revFailed || []).length ? 'The data of the pairs could not be prepared. The Check step says why and lets you try again.' : Object.keys(S.payloads || {}).length && !(S.pairs || []).some((p) => p.folder) ? 'The datasets of this study were changed after the last run. Run the analysis for the new selection. To see the earlier results again, choose their datasets on the Data step and run: saved results are used again, not calculated twice.' : 'Run the analysis first.') + '</header>');
  const ce = causal(pay), iv = ce.find((e) => e.method === 'ivw_mre') || ce[0], dg = (pay.diagnostics || []).find((d) => d.method === 'ivw_mre' && d.name === 'cochran_q'), ic = eggerIc(pay);   // Round 103: the card showed MR-GRIP's intercept as MR-Egger's
  const kept = (pay.variants || []).filter((x) => x.keep), mf = kept.length ? kept.reduce((a, x) => a + (x.bx / x.sx) * (x.bx / x.sx), 0) / kept.length : null;
  const nullIv = !!iv && has(iv.p) && Number(iv.p) >= 0.05, nulls = ce.filter((e) => hasCI(e) && Number(e.ci_lower) <= 0 && Number(e.ci_upper) >= 0).length;   // Round 116 (I-29): with no clear effect, agreement is on the conclusion, not the sign
  const same = iv ? (nullIv ? nulls : ce.filter((e) => Math.sign(e.estimate) === Math.sign(iv.estimate)).length) : 0, lor = !!iv && iv.scale === 'log_or';   // Round 31: binary outcome
  const reps = iv && iv.method === 'ivw_mre' ? ce.filter((e) => e !== iv && ['presso', 'radial', 'ivw_steiger'].indexOf(e.method) >= 0 && Math.abs(e.estimate - iv.estimate) <= 1e-7 * Math.max(1e-3, Math.abs(iv.estimate))) : [];   // Round 134 (A-207): the same estimate as IVW by construction
  const oth = ce.filter((e) => e !== iv && reps.indexOf(e) < 0 && (!nullIv || hasCI(e))), exZ = (e) => hasCI(e) && (Number(e.ci_lower) > 0 || Number(e.ci_upper) < 0);   // Round 119 (I-327): the other methods, IVW not counted against itself
  const sameO = iv ? (nullIv ? oth.filter((e) => !exZ(e)).length : oth.filter((e) => Math.sign(e.estimate) === Math.sign(iv.estimate)).length) : 0, sigO = iv ? oth.filter((e) => exZ(e) && Math.sign(e.estimate) === Math.sign(iv.estimate)).length : 0;
  // Round 119 (I-353, Windows tester 21 Dec): a binary outcome on the log odds ratio scale has a known unit (log odds); the sample study said
  // "Unit not stated for the outcome" for Alzheimer disease
  const noUnit = [!unitOf([].concat(pair.ex)[0]) ? 'exposure' : '', !lor && !unitOf([].concat(pair.out)[0]) ? 'outcome' : ''].filter(Boolean);   // Round 119 (I-328)
  const het = dg && below(dg.p, 0.05), tile = (a, b, c, d, border) => '<div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid ' + (border || 'var(--line)') + '"><div style="font-size:12px;color:var(--mute)">' + a + '</div>' + b + c + (d || '') + '</div>';
  const big = (t) => '<div class="mono" style="font-size:34px;font-weight:500;letter-spacing:-0.04em;margin:6px 0 2px">' + t + '</div>';
  const tiles = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:14px">' +
    tile('Effect on ' + esc(pair.outName) + ', ' + esc(iv ? MSHORT(iv.method) : 'IVW') + (lor ? ' (log odds ratio ' + perUnit(pair.ex) + unitGap(pair.ex) + ')' : ' (beta ' + perUnit(pair.ex) + unitGap(pair.ex) + ')'), big(iv ? fx(iv.estimate, 3) : ''), iv ? '<div class="mono" style="font-size:12px;color:var(--mute)">SE ' + fx(iv.se, 3) + (lor ? ' (of log OR)' : '') + ' · ' + ciL(iv.ci_level) + ' ' + CI(iv.ci_lower, iv.ci_upper, 3) + ' · P ' + pEq(iv.p) + (lor ? ' · OR ' + orF(iv.estimate) : '') + '</div><div style="font-size:12px;color:var(--mute)">Model: ' + esc(modelTxt(iv.method, pay)) + '</div>' +
      (noUnit.length ? '<div role="status" style="font-size:12px;color:var(--warn);margin-top:4px">Unit not stated for the ' + noUnit.join(' and the ') + ' (the saved scale field is empty), so the size of this estimate cannot be read in natural units. Check the source study before interpreting it.</div>' : '') : '') +
    tile('Method agreement', big(sameO + ' / ' + oth.length), '<div style="font-size:12px;color:' + (sameO === oth.length ? 'var(--accent)' : 'var(--warn)') + '">' + (oth.length ? esc(agreeText(nullIv, sameO, oth.length, nullIv ? null : sigO)).replace(/^./, (c) => c.toUpperCase()) + '.' : (reps.length ? 'No estimate other than IVW is available.' : 'Only one method was run.')) + '</div><div style="font-size:11px;color:var(--mute);margin-top:4px">IVW is not counted against itself' + (reps.length ? ', and ' + esc(reps.map((e) => MSHORT(e.method)).join(' and ')) + (reps.length === 1 ? ' repeats' : ' repeat') + ' its estimate and ' + (reps.length === 1 ? 'is' : 'are') + ' not counted' : '') + '. The same sign does not show that heterogeneity leaves the conclusion unchanged: compare the size, precision and assumptions of each method.</div>') +
    tile('Instruments', big(kept.length), '<div class="mono" style="font-size:12px;color:var(--mute)">mean F ' + (mf == null ? '' : mf.toFixed(1)) + '</div>' + countsNote(pair, pay, kept.length)) +
    tile('Heterogeneity', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:' + (het ? 'var(--warn)' : 'var(--accent)') + '">' + (dg ? (het ? 'Present' : 'Not detected') : 'Not reported') + '</div>', '<div style="font-size:12px;color:var(--mute)">' + (dg ? "Cochran's Q " + fx(dg.value, 1) + (dg.df != null && isFinite(dg.df) ? '\u00a0on\u00a0' + dg.df + '\u00a0df' : '') + ', P ' + pEq(dg.p) + '. ' : '') + (ic ? 'MR-Egger intercept ' + fx(ic.estimate, 4) + ' (SE ' + fx(ic.se, 4) + '), P ' + pEq(ic.p) + (below(ic.p, 0.05) ? ': directional pleiotropy suggested.' : ': no evidence of directional pleiotropy (which does not show its absence).') : '') + '</div>' +
      (het ? '<div style="font-size:12px;color:var(--mute);margin-top:6px">Heterogeneity is reported, not removed. Methods with the same sign do not show that it leaves the conclusion unchanged: compare the robust estimates (size, precision, assumptions), then find the variants that drive it and rerun without them as a sensitivity analysis.</div><button type="button" data-a="to_outliers" style="margin-top:8px;height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">Find the outlying variants</button>' : ''), '', het ? 'var(--warn)' : '') + steigerTile(pay, tile, big) + looTile(pay, tile).replace('<div style="', '<div style="grid-column:1 / -1;') + '</div>' + sensNote(pair);   // Round 119 (I-283): the long leave-one-out text takes its own full row, not a narrow tall tile
  const rp = pay.replay, rpOK = rp && rp.status === 'identical';
  const R = [['Scripts that reproduce the run', 'READY', 1], ['Analysis data tables (CSV)', 'READY', 1], ['Replay check (this run reproduces itself; not a comparison with a published study)', rpOK ? 'IDENTICAL' : (rp ? 'REVIEW' : 'NOT RUN'), rpOK ? 1 : 0], ['Methods text', 'READY', 1], ['Figure legends filled with your numbers', 'READY', 1], ['Limitations paragraph', 'READY', 1], ['Pre-registration plan', S.prereg ? 'FOR YOU' : 'OFF', 0], ['Data availability statement', 'READY', 1]];
  // Round 119 (I-244): results saved by an earlier build, or whose last run dropped methods the run before had, or whose data fail the
  // checks, are not ready to publish; the items said READY (and the replay IDENTICAL, which only shows the old run reproduces itself)
  const staleWhy = pay.data_check ? 'the saved data fail the dataset checks' : pay.outdated ? 'some results were saved with a fault that has been corrected' : (pair.folder && !pair.build) ? 'these results were saved by an earlier build' : (pay.earlier && pay.earlier.dropped && pay.earlier.dropped.length) ? 'the last run dropped methods the run before it had' : '';
  if (staleWhy) { R.forEach((k) => { if (k[1] === 'READY') { k[1] = 'RE-RUN ADVISED'; k[2] = 0; } else if (k[1] === 'IDENTICAL') k[1] = 'IDENTICAL (OLD RUN)'; }); R.unshift(['Run the pair again before publishing: ' + staleWhy, 'RE-RUN ADVISED', 0]); }
  const ready = R.map((k) => '<div style="display:flex;align-items:center;gap:12px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><span style="flex:none;width:8px;height:8px;border-radius:50%;background:' + (k[2] ? 'var(--accent)' : 'var(--warn)') + '"></span><span style="flex-grow:1">' + k[0] + '</span><span class="mono" style="font-size:11px;color:' + (k[2] ? 'var(--accent)' : 'var(--warn)') + '">' + k[1] + '</span></div>').join('');
  const nav = S.pairs.length > 1 ? '<div style="display:flex;flex-wrap:wrap;gap:8px">' + S.pairs.map((p, i) => '<button type="button" data-a="rpair" data-v="' + i + '"' + (pairHas(p) ? '' : ' disabled title="' + esc(p.exName + ' → ' + p.outName) + ' has no results yet. Run the analysis from the Methods step."') + ' style="' + (pairHas(p) ? '' : 'opacity:0.6;cursor:default;') + 'padding:6px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (i === S.rp ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (i === S.rp ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (i === S.rp ? 'var(--accent)' : 'var(--line)') + '">Pair ' + (i + 1) + (pairHas(p) ? '' : ' (not run yet)') + '</button>').join('') + '</div>' : '';
  const sentence = iv ? 'The ' + (iv.method === 'ivw_mre' ? 'IVW' : esc(MSHORT(iv.method)).toLowerCase()) + ' estimate is ' + fx(iv.estimate, 3) + ' (' + (seP(iv.se) ? (lor ? 'SE of log OR ' + fx(Number(iv.se), 3) + '; ' : seP(iv.se)) : '') + ciL(iv.ci_level) + ' ' + CI(iv.ci_lower, iv.ci_upper, 3) + ') ' + (lor ? 'log odds of ' + esc(pair.outName) + ' ' + perUnit(pair.ex) + ' of ' + esc(pair.exName) + unitGap(pair.ex) + ' (odds ratio ' + orF(iv.estimate) + ')' : esc(outUnitsTxt(pair.outName, pair.out)) + ' ' + perUnit(pair.ex) + ' of ' + esc(pair.exName) + unitGap(pair.ex)) + '; ' + agreeText(nullIv, sameO, oth.length, nullIv ? null : sigO) + '.' : '';   // Round 117 (I-53): the same judgement as the Method agreement card; I-327: other methods only
  const main = '<header style="min-width:0">' + eyebrow('STEP 6 OF 7 · RESULTS · PAIR ' + (S.rp + 1) + ' OF ' + S.pairs.length) + h1pair(pair.exName, pair.outName) + '<div style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + sub(sentence) + '</div>' + '<div style="display:flex;flex-wrap:wrap;gap:10px">' + ghost('Review instruments', 'to_outliers') + ghost(S.lab ? 'Download the script' : 'Open in RStudio', 'open_rstudio', pair.folder) + cta('Export publication package', 'to_export', '', 'height:44px;padding:0 20px') + '</div></div></header>' + nav + dataNote(pay, pair) + earlierNote(pay) + cmpBanner(pay, pair) + cmpPanel(pair) + tiles + rescaleStrip() + proxyStrip(pair, pay) + adviceBlock(pay) + hetOptions(pay, 'uni') + dirSection(pair, pay) + fullGwasSections(pair) +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start"><section style="flex:1 1 820px;min-width:0;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:16px"><h2 style="margin:0;font-size:16px;font-weight:600">Forest plot across methods</h2><span class="mono" style="font-size:11px;color:var(--mute)">' + ((causal(pay)[0] || {}).scale === 'log_or' ? 'log odds ratio ' + perUnit(pair.ex) + ' (OR = exp), linear scale' : 'beta ' + perUnit(pair.ex) + ', linear scale') + '</span></div>' + forest(pay) + '</section>' +
    '<section style="flex:1 1 440px;min-width:0;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:16px"><h2 style="margin:0;font-size:16px;font-weight:600">Scatter plot with fitted lines</h2><span class="mono" style="font-size:11px;color:var(--mute)">one line per method</span></div>' + scatter(pay) + '</section></div>' +
    methodResults(pay) + figsSection(pair) + gridBlock(pair) + compareBlock(pair) +   // Round 119 (I-147): robustness grid   // Round 110a: More figures on Results (was on Review instruments)
    '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:16px"><h2 style="margin:0;font-size:16px;font-weight:600">Publication readiness</h2><span class="mono" style="font-size:12px;color:var(--mute)">STROBE-MR checklist: built with the package (Publish)</span></div><div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(260px,1fr));gap:12px">' + ready + '</div></section>' + demoNote();
  return frame('study', 'results', medSection() + main);
}
// ---- outlier review (FR-102, FR-105, FR-106): descriptive table, manual choice, sensitivity branch by the packaged methods ------------
// Round 109: Cook's distance and studentized residuals added
// Round 118 (I-72): selected by default wherever they apply; turning one off is recorded (det_off) and named in the report
const DET_IDS = ['presso', 'radial', 'radegger', 'cook', 'studres'];
function defMethods(k) { return k === 'multi' ? ['mvivw', 'mvegger', 'mvmedian'] : (k === 'mediation' ? ['ivw_mre', 'egger', 'wm', 'mvivw'] : ['ivw_mre', 'egger']).concat(DET_IDS); }
const DETECTORS = [['presso', 'MR-PRESSO', 'presso_outliers'], ['radial', 'Radial IVW', 'radial_outliers'], ['radegger', 'Radial MR-Egger', 'radial_outliers'], ['cook', "Cook's distance", 'cook_outliers'], ['studres', 'Studentized residuals', 'studres_outliers']];
function detInfo(pay, id) {
  // Round 112: Cook's distance and Studentized residuals write diagnostics only, so a diagnostics row also counts as run
  const ran = (pay.estimates || []).some((e) => e.method === id) || (pay.diagnostics || []).some((d) => d.method === id); if (!ran) return null;
  const fl = (DETECTORS.find((d) => d[0] === id) || [])[2], dg = (pay.diagnostics || []).filter((d) => d.method === id), o = dg.find((d) => d.name === fl), note = o && o.note && o.note !== 'NA' ? String(o.note) : '';
  const ids = note ? note.split(';') : [], g = dg.find((d) => d.name === 'presso_global_test'), q = dg.find((d) => d.name === 'radial_q'), dist = dg.find((d) => d.name === 'presso_distortion');
  return { ids: ids, n: o ? Number(o.value) : 0, g: g, q: q, dist: dist };
}
// Round 75g: combine the detectors. Tick the detectors to use; the variants are counted by how many of them flagged each one, and the user
// selects those flagged by any, by at least k, or by all of the ticked detectors. Agreement between detectors that rest on different
// assumptions is a stronger sign than one detector's flag; the choice stays the user's.
function detAgreeSets(pay) {
  S.detOn = S.detOn || {}; const key = JSON.stringify(S.detOn), m = _dasMemo.get(pay); if (m && m.key === key && m.inst === S.inst) return m.val;
  const on = DETECTORS.filter((d) => { const i = detInfo(pay, d[0]); return i && i.n > 0; });
  const use = on.filter((d) => S.detOn[d[0]] !== false), cnt = {}, inst = S.inst ? new Set(S.inst.map((r) => r.id)) : null;
  use.forEach((d) => detInfo(pay, d[0]).ids.forEach((x) => { if (inst && !inst.has(x)) return; (cnt[x] = cnt[x] || []).push(d[1]); }));
  const val = { on: on, use: use, cnt: cnt }; _dasMemo.set(pay, { key: key, inst: S.inst, val: val }); return val;
}
// Round 91: with fewer than two detectors there is nothing to combine (the user's study had only MR-PRESSO, the one detector the recommended
// set had). The other detectors take seconds, but adding methods runs the study's pairs again, so the time is stated.
function detMissing(n) {
  const add = DETECTORS.map((d) => d[0]).filter((id) => S.methods.indexOf(id) < 0 && METHODS.some((m) => m.id === id && m.built));
  if (!add.length) return '';
  const secs = (S.pairs || []).reduce((t, p) => t + estPairSecs(S.methods.concat(add), p), 0), min = Math.max(1, Math.round(secs / 60));
  return '<div style="display:flex;flex-direction:column;gap:10px;padding:12px;border-radius:10px;background:var(--panel2);border:1px solid var(--line)"><div style="font-weight:550;font-size:13px">Combine the detectors</div>' +
    '<div style="font-size:12px;color:var(--mute)">' + (n ? 'Only one detector was run, so there is nothing to combine.' : 'No detector was run.') + ' Variants flagged by detectors with different assumptions are stronger candidates than those flagged by one. ' +
    'The other detectors (' + add.map((id) => (DETECTORS.find((d) => d[0] === id) || [id, id])[1]).join(', ') + ') take seconds, but adding them runs ' + ((S.pairs || []).length === 1 ? 'this pair' : 'the ' + S.pairs.length + ' pairs of this study') + ' again with the same settings (about ' + min + ' min, with the replay check). The results will stay the same; the detectors will be added.</div>' +
    '<button type="button" data-a="add_detectors" style="justify-self:start;align-self:flex-start;height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">Add them and run again</button></div>';
}
// Round 119 (I-343, Windows tester 21 Dec): a detector's Select button looked the same before and after the click, so nobody could tell
// whether the variants were selected. Now the button of the set in use is filled, reads "Selected n" with a tick, says where the
// selection went, and a second click clears it.
const sameSet = (a, b) => { a = [].concat(a || []); b = [].concat(b || []); return a.length === b.length && a.every((x) => b.indexOf(x) >= 0); };
function selBtn(act, v, ids, extra) { const on = ids.length > 0 && sameSet(S.sel, ids);
  return '<span style="display:inline-flex;flex-wrap:wrap;align-items:center;gap:8px;' + (extra || '') + '"><button type="button" data-a="' + act + '" data-v="' + v + '" aria-pressed="' + on + '" title="' + (on ? 'Selected. Click again to clear the selection.' : 'Select these variants') + '" style="height:30px;padding:0 10px;border-radius:9px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';font-weight:600;font-size:12px">' + (on ? IC_OK + ' Selected ' : 'Select ') + ids.length + '</button>' +
    (on ? '<span role="status" style="font-size:11px;color:var(--accent)">Ticked in the variant list above, under Chosen to leave out; "Run without these" there reruns without them.</span>' : '') + '</span>'; }
function detAgree(pay) {
  const A = detAgreeSets(pay); if (A.on.length < 2) return detMissing(A.on.length);   // Round 91: say why there is nothing to combine, and offer the other detectors
  const ids = Object.keys(A.cnt).sort((a, b) => A.cnt[b].length - A.cnt[a].length || a.localeCompare(b)), k = A.use.length;
  const chip = (d) => { const on = S.detOn[d[0]] !== false; return '<button type="button" role="checkbox" aria-checked="' + on + '" data-a="det_on" data-v="' + d[0] + '" style="height:30px;padding:0 10px;border-radius:999px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel)' : 'transparent') + ';color:var(--text);font-size:12px;font-weight:550">' + (on ? IC_OK + ' ' : '') + esc(d[1]) + '</button>'; };
  const lev = []; for (let j = 1; j <= k; j++) { const n = ids.filter((x) => A.cnt[x].length >= j).length; lev.push('<div style="display:flex;align-items:center;gap:10px;font-size:12px"><span style="flex:1;min-width:0">' + (j === 1 ? 'Flagged by any of the ticked' : j === k ? 'Flagged by all ' + k + ' ticked' : 'Flagged by ' + j + ' or more') + '</span><span class="mono" style="color:var(--mute)">' + n + '</span>' +
    (n ? selBtn('sel_agree', j, ids.filter((x) => A.cnt[x].length >= j)) : '<span style="width:64px"></span>') + '</div>'); }
  const multi = ids.filter((x) => A.cnt[x].length >= 2);
  return '<div style="display:flex;flex-direction:column;gap:10px;padding:12px;border-radius:10px;background:var(--panel2);border:1px solid var(--line)"><div style="font-weight:550;font-size:13px">Combine the detectors</div>' +
    '<div style="font-size:11px;color:var(--mute)">Tick the detectors to use, then select the variants they agree on. A variant flagged by detectors with different assumptions is a stronger candidate than one flagged by a single detector.</div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:6px">' + A.on.map(chip).join('') + '</div>' + (k ? lev.join('') : '<div style="font-size:12px;color:var(--mute)">Tick at least one detector.</div>') +
    (multi.length ? '<details style="font-size:11px;color:var(--mute)"><summary style="cursor:pointer">Which detectors flagged each variant (' + multi.length + ' flagged by 2 or more)</summary><div style="display:flex;flex-direction:column;gap:3px;margin-top:6px">' + multi.map((x) => '<span><span class="mono" style="color:var(--text)">' + esc(x) + '</span>: ' + A.cnt[x].map(esc).join(', ') + '</span>').join('') + '</div></details>' : '') + '</div>';
}
function detWhy(pay, id) {   // Round 118 (I-72): never a bare Not run
  const m = METHODS.find((x) => x.id === id), st = m ? methodState(m) : null, f = (pay && pay.failed || []).find((x) => x.method === id);
  if (f) return 'Did not finish for this pair: ' + (f.reason || 'see the console file') + '.';
  if ((S.detOff || []).indexOf(id) >= 0) return 'Not run: you turned it off on Methods (recorded in the report).';
  // Round 119 (I-258): the checks are loaded on Check and Methods only, so on this screen notChecked() said "not checked yet" for a pair
  // that was checked and has results; that lock is not a reason, and the sentence goes on in lower case after the colon
  if (st && st.st === 'locked' && !(notChecked() && pay && (pay.estimates || []).length)) return 'Cannot run for this pair: ' + st.why.charAt(0).toLowerCase() + st.why.slice(1);
  return 'Not run: this detector was not part of the run of this pair. You can add it below (Add them and run again).'; }
function detRow(pay, d) {
  const inf = detInfo(pay, d[0]), inSet = inf ? inf.ids.filter((x) => S.inst && S.inst.some((r) => r.id === x)) : [];
  const line = !inf ? detWhy(pay, d[0]) : (inf.n === 0 ? 'No variants flagged.' : 'Flagged ' + inf.n + ': ' + inf.ids.slice(0, 6).map(esc).join(', ') + (inf.ids.length > 6 ? ' and ' + (inf.ids.length - 6) + ' more' : '') + '.') +
    (inf && inf.g ? ' Global test P ' + (inf.g.note && inf.g.note !== 'NA' ? 'below ' : '= ') + fp(inf.g.p) + '.' : '') + (inf && inf.q ? ' Q ' + fx(inf.q.value, 1) + ', P ' + fp(inf.q.p) + '.' : '') + (inf && inf.dist && inf.dist.p != null && inf.n > 0 ? ' Distortion test P ' + fp(inf.dist.p) + '.' : '') + (inf && inf.q && inf.n > 0 && inf.q.p >= 0.05 ? ' The overall Q is not significant and the level applies per variant, so these flags may be chance.' : '');
  return '<div style="display:grid;grid-template-columns:8px minmax(0,1fr);column-gap:12px;row-gap:8px;align-items:start;padding:10px 12px;border-radius:10px;background:var(--panel2)"><span style="margin-top:6px;width:8px;height:8px;border-radius:50%;box-sizing:border-box;background:' + (inf ? (inf.n ? 'var(--warn)' : 'var(--accent)') : 'transparent') + ';border:1.5px solid ' + (inf ? 'transparent' : 'var(--mute)') + '"></span><span style="min-width:0"><span style="display:block;font-weight:550;font-size:13px">' + d[1] + '</span><span style="display:block;font-size:11px;color:var(--mute)">' + line + '</span></span>' +
    (inf && inSet.length ? selBtn('sel_flag', d[0], inSet, 'grid-column:2;justify-self:start') : '<span class="mono" style="grid-column:2;white-space:nowrap;font-size:11px;color:var(--mute)">' + (inf ? 'NONE' : 'NOT RUN') + '</span>') + '</div>';
}
// Round 28: tied P values. The primary analysis keeps PLINK's choice among equal P values (the variant first in the panel), as ieugwasr and the OpenGWAS
// server do; where that decided a lead variant, a labelled sensitivity analysis keeps the variant with the larger |beta/SE| instead.
// Round 29: tie changes are counted in instruments left out and added, not in regions.
function tieN(x, plural, singular) { const n = [].concat(x || []).length; return n + ' ' + (n === 1 ? (singular || plural.replace('instruments', 'instrument')) : plural); }
function tiesText(t) {
  if (!t) return '';
  if (t.server) return t.tied > 0 ? t.tied + ' instruments share their P value with another (OpenGWAS stores P values with a limited number of digits' + (t.floor_tied ? ', and the smallest ones as the same value, ' + t.floor : '') + '). They were clumped on the OpenGWAS server, so MR Studio cannot see which of the tied variants the server kept.' : '';
  if (!(t.tied > 0)) return '';
  return t.tied + ' candidates share their P value with another. Among equal P values, PLINK kept the variant that comes first in the reference panel, as ieugwasr and the OpenGWAS server do. ' + (t.regions > 0 ? 'Keeping the variant with the larger |beta/SE| instead would leave out ' + tieN(t.out, 'of the primary instruments', 'of the primary instruments') + ' and add ' + tieN(t['in'], 'others', 'other') + ' (a stronger lead can also remove its correlated neighbours, so the two numbers can differ).' : 'No tie changed an instrument.');
}
// Round 109: the harmonisation action (TwoSampleMR action 1, 2 or 3) as a sensitivity setting: each other action runs as its own labelled pair.
const HARM_TXT = { 1: 'all alleles assumed on the forward strand', 2: 'palindromic variants aligned by allele frequency (too close to 0.5 dropped)', 3: 'every palindromic variant dropped' };
// Round 109: the further figures of the package (MendelianRandomization mr_forest, mr_funnel and mr_plot, the mode density, the MR-Egger and SIMEX plots,
// Figures 5 to 8 of mendelianrandomization), drawn by the engine with the package's own code and shown here on request.
// Round 110: draw each interactive figure (plotly JSON from the engine) into its box; render() replaces the page, so this runs after every render.
// Round 119 (I-346, Windows tester 21 Dec): the interactive figures stayed blank boxes when plotly.js was not there, and nothing said why.
// plotly.js is now loaded as a file once; until it is there each box says so, and if it cannot be loaded each box gives the reason.
function plyLoad() { if (window.Plotly || S.plyState === 'loading') return; S.plyState = 'loading';
  const sc = document.createElement('script'); sc.src = 'mrs-lib/plotly.min.js'; sc.async = true;
  sc.onload = () => { S.plyState = window.Plotly ? 'ok' : 'failed'; drawPly(); };
  sc.onerror = () => { S.plyState = 'failed'; drawPly(); }; document.head.appendChild(sc); }
function drawPly() {
  if (!window.Plotly) { const boxes = document.querySelectorAll('[data-ply-f]'); if (!boxes.length) return; if (S.plyState !== 'failed') plyLoad();
    boxes.forEach((el) => { if (el.getAttribute('data-ply-msg') === S.plyState) return; el.setAttribute('data-ply-msg', S.plyState || 'loading');
      el.innerHTML = S.plyState === 'failed' ? '<div role="alert" style="padding:16px;font-size:12px;color:var(--warn)">The interactive figures could not be loaded on this computer: the plotting library (plotly.js) did not load. The same figures are in the publication package as PDF, SVG and PNG. Restart MR Studio and try again; if it still fails, please tell us.</div>' : '<div role="status" style="padding:16px;font-size:12px;color:var(--mute)">Loading the interactive figure…</div>'; });
    return; }
  document.querySelectorAll('[data-ply-f]').forEach((el) => { const F = (S.figs || {})[el.getAttribute('data-ply-f')], x = F && F.inter && F.inter[Number(el.getAttribute('data-ply-i'))]; if (!x) return;
    // Round 119 (I-250): a plot with its own height (the row plots) gets a box of that height, not the 440 px default
    // Round 119 (I-332): a row plot taller than 760 px scrolls in a box of at most 78% of the window (its x axis is repeated at the top)
    if (el.hasAttribute('data-ply-msg')) { el.removeAttribute('data-ply-msg'); el.innerHTML = ''; }
    try { const j = JSON.parse([].concat(x.json).join('')); const H = j.layout ? Number(j.layout.height) : 0; if (H > 760) { const cap = el.previousElementSibling; if (cap && cap.tagName === 'FIGCAPTION' && !cap.querySelector('[data-more]')) cap.insertAdjacentHTML('beforeend', ' <b data-more="1">Scroll inside the figure to see all its rows.</b>');   /* Round 136 (A-492): macOS hides the scroll bar, so the last rows seemed to be missing */
      el.style.minHeight = '440px'; el.style.maxHeight = '78vh'; el.style.overflowY = 'auto'; } else if (H > 0) el.style.minHeight = (H + 12) + 'px'; const pH = H || Math.max(440, el.clientHeight), pL = plyLayout(j.layout, el.clientWidth, pH), more = pL._up; delete pL._up; if (more) { if (H > 0) { pL.height = H + more; if (H <= 760) el.style.minHeight = (H + 12 + more) + 'px'; } else el.style.minHeight = (440 + more) + 'px'; }
      window.Plotly.newPlot(el, j.data || [], pL, { responsive: true, displaylogo: false });
      if (window.ResizeObserver && !el._plyObs) { let w0 = el.clientWidth, tm = 0; el._plyObs = new ResizeObserver(() => { if (Math.abs(el.clientWidth - w0) < 24 || !el.clientWidth) return; clearTimeout(tm); tm = setTimeout(() => { w0 = el.clientWidth; if (el._fullLayout) plyRewrap(el, el._plyLay, el._plyH); }, 250); }); el._plyObs.observe(el); }
      el._plyLay = j.layout; el._plyH = pH; el._plyHome = { x: el._fullLayout.xaxis.range.slice(), y: el._fullLayout.yaxis.range.slice() }; if (x.select && el.on) { el.on('plotly_click', (ev) => { const p = ev && ev.points && ev.points[0]; if (p && typeof p.customdata === 'string') selVar(p.customdata); }); plySel(el, x); } el.addEventListener('wheel', plyPinch, { passive: false }); ['gesturestart', 'gesturechange', 'gestureend'].forEach((t) => el.addEventListener(t, plyGesture, { passive: false })); } catch (e) { el.textContent = 'The interactive figure could not be drawn: ' + e.message; } });
}
// Round 110a: a touchpad pinch zooms the plot around the pointer (macOS sends a pinch as a wheel event with ctrlKey); a two-finger scroll
// still scrolls the page (plotly's scrollZoom would take every scroll over the plot). Dragging a box still zooms; double-click resets.
// WebKit (the app's window on macOS, Safari) reports a pinch as gesturestart / gesturechange with e.scale (1 at the start), not as a
// wheel event: each change zooms by the ratio to the previous scale, around the pointer.
// Round 110a: the package's axis titles are long and large (18.6 px; the multivariable y title was cut off at the top): at most 14 px, a long
// y title on two lines, and room for it on the left.
// Round 134 (A-146): a title that is longer than its axis is written on several lines (at most 4 under the plot, 3 beside it; the caption has the full names);
// it ran past both edges of the card. The margins and the key move with the number of lines.
function plyWrap(t, n, most) { const out = []; let ln = '';
  String(t).replace(/<br ?\/?>/g, ' ').split(/\s+/).filter(Boolean).forEach((w) => { while (w.length > n) { const k = ln ? n - ln.length - 1 : n; if (k > 5) { out.push(ln ? ln + ' ' + w.slice(0, k) : w.slice(0, k)); w = w.slice(k); ln = ''; } else { out.push(ln); ln = ''; } }
    if (!w) return; if (ln && ln.length + 1 + w.length > n) { out.push(ln); ln = w; } else ln = ln ? ln + ' ' + w : w; });
  if (ln) out.push(ln); if (out.length > most) { const l = out[most - 1]; return out.slice(0, most - 1).concat((l.length > n - 3 ? l.slice(0, n - 3) : l) + '...'); } return out; }
function plyLayout(lay, width, height) {
  const L = Object.assign({}, lay || {}, { autosize: true }), m = L.margin || {}, W = width || 560, H = height || 440; let nx = 1, ny = 1;
  ['yaxis', 'xaxis'].forEach((a) => { const ax = L[a]; if (!ax || !ax.title) return; const t = typeof ax.title === 'string' ? { text: ax.title } : Object.assign({}, ax.title);
    t.font = Object.assign({}, t.font || {}, { size: Math.min(14, (t.font && t.font.size) || 14) });
    if (t.text) { const y = a === 'yaxis', room = y ? H - 110 : W - 84 - 18 * (ny - 1) - (m.r || 20), z = plyWrap(t.text, Math.max(12, Math.floor(room / 8)), y ? 3 : 4); t.text = z.join('<br>'); if (y) ny = z.length; else nx = z.length; }
    L[a] = Object.assign({}, ax, { title: t }); });
  const up = 18 * (nx - 1); L.margin = Object.assign({}, m, { l: Math.max(m.l || 0, 84) + 18 * Math.max(0, ny - 2), b: (m.b || 60) + up });
  if (up && L.legend && typeof L.legend.y === 'number' && L.legend.y < 0) L.legend = Object.assign({}, L.legend, { y: L.legend.y - up / Math.max(120, H - (m.t || 40) - (m.b || 60) - up) });
  L._up = up; return L;
}
function plyRewrap(el, lay, H) { const L = plyLayout(lay, el.clientWidth, H), u = { margin: L.margin }; ['xaxis', 'yaxis'].forEach((a) => { if (L[a] && L[a].title) u[a + '.title.text'] = L[a].title.text; }); if (L.legend && typeof L.legend.y === 'number') u['legend.y'] = L.legend.y; window.Plotly.relayout(el, u); }
function plyZoom(el, f, clientX, clientY) {
  const fl = el._fullLayout; if (!fl || !fl.xaxis || !fl.yaxis || !window.Plotly || !isFinite(f) || f <= 0) return; const xa = fl.xaxis, ya = fl.yaxis, b = el.getBoundingClientRect();
  const cx = xa.p2l(clientX - b.left - xa._offset), cy = ya.p2l(clientY - b.top - ya._offset), z = (r, c) => [c + (r[0] - c) * f, c + (r[1] - c) * f];
  window.Plotly.relayout(el, { 'xaxis.range': z(xa.range, cx), 'yaxis.range': z(ya.range, cy) });
}
function plyGesture(e) { e.preventDefault(); const el = e.currentTarget; if (e.type === 'gestureend') return; if (e.type === 'gesturestart') { el._plyScale = 1; return; } const prev = el._plyScale || 1; el._plyScale = e.scale; plyZoom(el, prev / e.scale, e.clientX, e.clientY); }
// Round 110a: touchpad gestures on the interactive plot. Pinch (Ctrl+wheel; WebKit: plyGesture) zooms around the pointer. A two-finger scroll
// pans the plot while it is zoomed in (content follows the fingers, both directions) and scrolls the page at the full view, so the page never
// gets stuck on a plot. Double-tap / double-click resets (plotly), and press-and-drag or three-finger drag draws a zoom box (plotly).
function plyZoomed(el) { const fl = el._fullLayout, h = el._plyHome; if (!fl || !h) return false; const d = (a, b) => Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]) > 1e-9 * (Math.abs(b[1] - b[0]) || 1); return d(fl.xaxis.range, h.x) || d(fl.yaxis.range, h.y); }
function plyPinch(e) {
  const el = e.currentTarget; if (e.ctrlKey) { e.preventDefault(); plyZoom(el, Math.exp(Math.max(-0.5, Math.min(0.5, e.deltaY * 0.01))), e.clientX, e.clientY); return; }
  if (!plyZoomed(el) || !window.Plotly) return; e.preventDefault(); const xa = el._fullLayout.xaxis, ya = el._fullLayout.yaxis, k = e.deltaMode === 1 ? 16 : 1;
  const sx = e.deltaX * k * (xa.range[1] - xa.range[0]) / xa._length, sy = e.deltaY * k * (ya.range[1] - ya.range[0]) / ya._length;
  window.Plotly.relayout(el, { 'xaxis.range': [xa.range[0] + sx, xa.range[1] + sx], 'yaxis.range': [ya.range[0] - sy, ya.range[1] - sy] });
}
function figIndex(F) { const all = [].concat(F.figs || [], F.inter || []); if (all.length < 3) return '';
  return '<nav aria-label="Figures" style="display:flex;flex-wrap:wrap;gap:6px;font-size:12px"><span style="color:var(--mute)">Go to:</span>' + all.map((f, i) => '<button type="button" data-a="fig_go" data-v="' + esc(f.key) + '" style="height:26px;padding:0 8px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">' + (i + 1) + '. ' + esc(String(f.caption || f.key).replace(/^(Interactive |Supplementary )/, '').split(/[(:.]/)[0].trim().replace(/^(.{0,58}\S)\s.*$/, (m, a) => m.length > 60 ? a + ' …' : m)) + '</button>').join('') + '</nav>'; }
// Round 119 (I-344, Windows tester 21 Dec): some figures were missing from More figures with no word. A figure is shown from its SVG, else
// from its PNG; one that could not be drawn keeps its place with the reason, a note at the top names them all, and they can be drawn again.
const FIG_NAME = { mr_forest_variants: 'Variant forest plot', mr_forest_methods: 'Methods forest plot', mr_funnel: 'Funnel plot', mr_plot: 'Scatter plot (mr_plot)', mr_allmethods: 'All-methods plot', mode_density: 'Mode density plot', mregger: 'MR-Egger plot', knigge: 'Figures 5 to 8 (mendelianrandomization)', knigge_mr_plot: 'MR plot (Figure 5)', knigge_forest: 'Forest plot (Figure 6)', knigge_funnel_ivw: 'IVW funnel plot (Figure 7)', knigge_funnel_egger: 'MR-Egger funnel plot (Figure 8)', mregger_simex: 'SIMEX plot', mvmr_plot: 'Multivariable scatter plot', mvmr_q: 'Contributions to Cochran\'s Q', mvmr_radial: 'Radial MVMR plots', mvmr_radial_corrected: 'Radial MVMR plot (corrected)', interactive_variants: 'Interactive per-variant figures', interactive_scatter: 'Interactive scatter plot', all: 'All figures' };
function figBody(f) { if (f.svg) return f.svg.replace(/^<\?xml[^>]*\?>\s*/, '').replace(/<svg\b/, '<svg style="width:100%;max-width:1100px;height:auto"').replace(/ id="/g, ' id="' + esc(f.key) + '-').replace(/url\(#/g, 'url(#' + esc(f.key) + '-').replace(/href="#/g, 'href="#' + esc(f.key) + '-');
  if (f.png && /^data:image\/png;base64,[A-Za-z0-9+\/=]+$/.test(f.png)) return '<img alt="' + esc(f.caption || f.key) + '" src="' + f.png + '" style="width:100%;max-width:1100px;height:auto">';
  return '<div role="alert" style="padding:16px;font-size:12px;color:var(--warn)">This figure could not be shown on this computer. Use Draw the figures again above; if it still fails, the activity log says why.</div>'; }
function figRetry() { return '<div><button type="button" data-a="pair_figs" style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">Draw the figures again</button></div>'; }
function figFailed(F) { const fl = [].concat(F.failed || []); if (!fl.length) return '';
  return '<div role="alert" style="display:flex;flex-direction:column;gap:6px;padding:10px 12px;border-radius:10px;border:1px solid var(--warn);font-size:12px"><b style="color:var(--warn)">' + fl.length + (fl.length === 1 ? ' figure' : ' figures') + ' could not be drawn on this computer</b>' +
    fl.map((x) => '<span><b>' + esc(FIG_NAME[x.key] || x.key) + '</b>: ' + esc(x.msg || 'no reason given') + '</span>').join('') + '<span style="color:var(--mute)">The other figures are below. The reasons are also in the activity log; please send them to us if drawing again does not help.</span>' + figRetry() + '</div>'; }
// Round 136 (A-504): what the window keeps for a pair belongs to the run it was asked for. After a new run Results still showed the figures of
// the run before (other intervals, other variants) beside the new numbers; the same held for the comparison with the defaults, the grid and
// the cards of the genome-wide methods. They are dropped when the new results arrive, and read or drawn again.
const RUN_CACHES = ['figs', 'fullst', 'mvrev', 'mvsel', 'ldsc', 'mrlap', 'lhc', 'cause', 'apss'];
function runDrop(f) {
  RUN_CACHES.forEach((k) => { const o = S[k], x = o && o[f]; if (!x || (k !== 'figs' && (x.busy || (x.job && x.job.state === 'running')))) return; delete o[f]; });
  if (S.grid && S.grid[f] && !S.grid[f].busy) delete S.grid[f];
  if (S.cmp && S.cmp.folder === f) S.cmp = null;
  if (S.cr && S.cr.res) S.cr.res = null;
  if (S.pkg && S.pkg.ok) S.pkg = null;
  S.inst = null;
}
// the figures that arrive are shown only when they are the ones this pair waits for
function figWanted(m) { const W = (S.figs || {})[m.folder]; return !!(W && W.busy && (!m.seq || m.seq === W.seq)); }
function figsSection(pair) {
  if (!pair || !pair.folder) return ''; const F = (S.figs || {})[pair.folder];   // Round 110: a multivariable pair too
  const body = !F ? '' : F.busy ? busyNote('Drawing the figures', F.since, 'Each figure is drawn in PDF, SVG and PNG, as in the publication package; this can take a minute. You can scroll the results or leave this page meanwhile.') : F.msg ? '<div role="alert" style="font-size:12px;color:var(--warn)">The figures could not be drawn: ' + esc(F.msg) + '</div>' + figRetry() :
    figFailed(F) +
    // Round 119 (I-332): a list of the figures to jump to; each caption above its figure; static figures fill the card (they were drawn at the
    // print width, narrow and left-aligned); a tall figure scrolls inside a box of at most 78% of the window, so its labels, axes and caption stay near
    figIndex(F) + (F.figs || []).map((f) => '<figure data-fig="' + esc(f.key) + '" style="margin:0;display:flex;flex-direction:column;gap:6px;scroll-margin-top:12px"><figcaption style="font-size:12px;color:var(--mute)">' + esc(f.caption) + '</figcaption><div style="background:#fff;border-radius:10px;padding:6px;overflow:auto;max-height:78vh;display:flex;justify-content:center">' + figBody(f) + '</div></figure>').join('') +
    (F.inter || []).map((f, i) => '<figure data-fig="' + esc(f.key) + '" style="margin:0;display:flex;flex-direction:column;gap:6px;scroll-margin-top:12px"><figcaption style="font-size:12px;color:var(--mute)">' + esc(f.caption) + '</figcaption><div data-ply-f="' + esc(pair.folder) + '" data-ply-i="' + i + '" style="background:#fff;border-radius:10px;padding:6px;min-height:440px"></div></figure>').join('');   // Round 110: interactive mr_plot (plotly)
  const what = pair.mv ? 'The multivariable scatter plot of MendelianRandomization (outcome associations against the fitted values of MVMR-IVW), each variant\'s contribution to Cochran\'s Q and, when RMVMR is installed, the radial MVMR plots without and with correction, as in the publication package, and the interactive scatter plot.' : 'Forest, funnel and scatter plots of MendelianRandomization, the mode estimates, the MR-Egger and SIMEX plots and Figures 5 to 8 of mendelianrandomization, as in the publication package, and interactive versions of the scatter, single-variant forest, funnel, leave-one-out and radial plots.';
  return '<div style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:12px"><div style="font-weight:600">More figures</div><div style="font-size:12px;color:var(--mute)">' + what + '</div>' +
    selVarPanel(S.payloads[pair.folder]) + (F && (F.figs || F.msg) ? '' : '<div><button type="button" data-a="pair_figs" ' + (F && F.busy ? BZ : '') + ' style="height:34px;padding:0 12px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">Show the figures</button></div>') + body + '</div>';
}
// Round 119 (I-127C, E): palindromic variants, before and after, in plain words (action numbers in small text)
const PAL_NAME = { 1: 'All palindromic variants kept', 2: 'Ambiguous palindromic variants dropped', 3: 'No palindromic variants' };
function palText(tab, l) { if (!tab.length) return (l.kept_palindromic || 0) + ' palindromic variants kept, ' + (l.dropped_palindromic || 0) + ' dropped.'; const cnt = {}; tab.forEach((r) => { cnt[r.why] = (cnt[r.why] || 0) + 1; });
  return tab.length + ' palindromic (A/T or C/G): ' + Object.keys(cnt).map((k) => cnt[k] + ' ' + k).join('; ') + '.'; }
// Round 119 (I-358, Windows tester 21 Dec): a sensitivity set's stored label ends in "[harmonisation: action 3]" (it names its folder); on the
// screen it is said in words
function plainLbl(t) { return String(t || '').replace(/ \[harmonisation: action ([123])\]/, (a, n) => ' (sensitivity analysis: ' + PAL_NAME[n].toLowerCase() + ')').replace(/ \[palindromic: MAF cut-off ([^\],]+)(, no-frequency forward)?\]/, (a, c, f) => ' (sensitivity analysis: palindromic variants with a MAF cut-off of ' + c + (f ? ', no-frequency forward' : '') + ')').replace(/ \[ties: strongest\]/, ' (sensitivity analysis: ties, strongest variant kept)'); }
function palLabel(x) { return x.kind === 'palcut' ? 'MAF cut-off ' + ((x.pal || {}).cut || 0.42) + ((x.pal || {}).nofreq === 'forward' ? ', no-frequency forward' : '') : PAL_NAME[x.action] + ' (action ' + x.action + ')'; }
// Round 119 (I-157): a small forest plot of comparison sets on screen (label, estimate, 95% CI, variants); the first row is the primary and sets the dashed line
function forestSvg(items, o) { o = o || {}; const fin = (v) => v !== null && v !== undefined && v !== '' && isFinite(Number(v));
  const it = items.filter((r) => r && fin(r.est) && fin(r.lo) && fin(r.hi)).map((r) => Object.assign({}, r, { est: Number(r.est), lo: Number(r.lo), hi: Number(r.hi) })); if (it.length < 2) return '';
  // Round 119 (I-257): a long label wraps onto a second line (it was cut at 34 characters: "Primary: ambiguous palindromic va...")
  const wrapL = (s) => { if (s.length <= 36) return [s]; const k = s.lastIndexOf(' ', 36); const a = k > 10 ? s.slice(0, k) : s.slice(0, 36), b = s.slice(a.length).trim(); return [a, b.length > 38 ? b.slice(0, 37) + '...' : b]; };
  const two = it.some((r) => wrapL(r.label).length > 1);
  const W = 600, L = 250, R = 96, rh = two ? 30 : 20, T = 8, H = T + it.length * rh + 30, all = [0].concat(...it.map((r) => [r.lo, r.hi, r.est])), lo = Math.min(...all), hi = Math.max(...all), pad = (hi - lo) * 0.05 || 0.1;
  const x = (v) => L + (v - (lo - pad)) / ((hi + pad) - (lo - pad)) * (W - L - R), y = (i) => T + i * rh + rh / 2, f = (v) => fx(o.log ? Math.exp(v) : Number(v), 2), pi = it.findIndex((r) => r.primary);
  let s = '<svg viewBox="0 0 ' + W + ' ' + H + '" width="100%" style="max-width:' + W + 'px;font-family:inherit" role="img" aria-label="' + esc(o.aria || 'Forest plot of the comparison sets') + '">';
  s += '<line x1="' + x(0) + '" y1="' + T + '" x2="' + x(0) + '" y2="' + (H - 26) + '" stroke="var(--mute)" stroke-width="1"/>';
  if (pi >= 0) s += '<line x1="' + x(it[pi].est) + '" y1="' + T + '" x2="' + x(it[pi].est) + '" y2="' + (H - 26) + '" stroke="var(--accent)" stroke-dasharray="3,3" stroke-width="1"/>';
  it.forEach((r, i) => { const ls = wrapL(r.label); s += '<text x="4" y="' + (y(i) - (ls.length > 1 ? 6 : 0)) + '" font-size="11" dominant-baseline="central" fill="currentColor">' + ls.map((l, j) => '<tspan x="4" dy="' + (j ? 12 : 0) + '">' + esc(l) + '</tspan>').join('') + '<title>' + esc(r.label) + '</title></text>' +
    '<line x1="' + x(r.lo) + '" y1="' + y(i) + '" x2="' + x(r.hi) + '" y2="' + y(i) + '" stroke="currentColor" stroke-width="1.4"/>' +
    '<rect x="' + (x(r.est) - 4) + '" y="' + (y(i) - 4) + '" width="8" height="8" fill="' + (i === pi ? 'var(--accent)' : 'currentColor') + '"/>' +
    '<text x="' + (W - R + 6) + '" y="' + y(i) + '" font-size="10" dominant-baseline="central" fill="var(--mute)">' + f(r.est) + ' (n=' + r.n + ')</text>'; });
  // Round 119 (I-357, Windows tester 21 Dec): ticks only at the lowest value, 0 and the highest gave two labels ("1.00" and "9.55") when the
  // lowest was 0; now an axis line with round ticks (odds ratios such as 0.5, 1, 2, 5 on the log scale)
  const a0 = lo - pad, a1 = hi + pad; let tv;
  if (o.log) tv = [0.01, 0.02, 0.05, 0.1, 0.2, 0.25, 0.5, 0.67, 0.8, 1, 1.25, 1.5, 2, 3, 4, 5, 10, 20, 50, 100, 200, 500, 1000].map(Math.log).filter((v) => v >= a0 && v <= a1);
  else { const raw = (a1 - a0) / 5, mag = Math.pow(10, Math.floor(Math.log10(raw))), st = [1, 2, 2.5, 5, 10].map((m) => m * mag).find((m) => m >= raw); tv = []; for (let v = Math.ceil(a0 / st) * st; v <= a1 + st * 1e-9; v += st) tv.push(Math.abs(v) < st * 1e-9 ? 0 : v); }
  if (tv.length < 2) tv = [lo, 0, hi];
  const ft = (v) => { const z = o.log ? Math.exp(v) : v; return String(Number(z.toPrecision(3))); };
  s += '<line x1="' + L + '" y1="' + (H - 26) + '" x2="' + (W - R) + '" y2="' + (H - 26) + '" stroke="var(--line)" stroke-width="1"/>';
  let last = -1e9; tv.sort((a, b) => a - b).forEach((v) => { const px = x(v); if (px - last < 34) return; last = px; s += '<line x1="' + px + '" y1="' + (H - 26) + '" x2="' + px + '" y2="' + (H - 22) + '" stroke="var(--mute)" stroke-width="1"/><text x="' + px + '" y="' + (H - 12) + '" font-size="10" text-anchor="middle" fill="var(--mute)">' + ft(v) + '</text>'; });
  return s + '<text x="' + ((L + W - R) / 2) + '" y="' + (H - 3) + '" font-size="10" text-anchor="middle" fill="var(--mute)">' + esc(o.xlab || 'Estimate') + '</text></svg>'; }
function palCompare(pair, pay) {
  const rows = [['Primary: ' + PAL_NAME[Number(pair.ledger.harmonise_action)].toLowerCase(), pay]].concat(sensFor(pair.folder).filter((x) => /^harm[123]$|^palcut$/.test(x.kind || '') && S.payloads[x.folder]).map((x) => [palLabel(x), S.payloads[x.folder]]));
  if (rows.length < 2) return ''; const est = (pl, m) => (causal(pl).find((e) => e.method === m) || null), base = est(pay, 'ivw_mre'), f3 = (x) => fx(x, 3);
  const cell = (e) => e ? f3(e.estimate) + ' (' + seP(e.se) + f3(e.ci_lower) + ' to ' + f3(e.ci_upper) + ')' : 'not run';
  const sig = (e) => e && (Number(e.ci_lower) > 0 || Number(e.ci_upper) < 0);
  const body = rows.map(([l, pl]) => { const iv = est(pl, 'ivw_mre'), ch = iv && base && base.estimate ? (100 * (iv.estimate - base.estimate) / Math.abs(base.estimate)).toFixed(0) + '%' : '', dirCh = iv && base && Math.sign(iv.estimate) !== Math.sign(base.estimate), sigCh = iv && base && sig(iv) !== sig(base);
    return '<tr><td style="padding:4px 6px">' + esc(l) + '</td><td>' + ((pl.variants || []).filter((v) => v.keep).length) + '</td><td>' + cell(iv) + '</td><td>' + cell(est(pl, 'egger')) + '</td><td>' + cell(est(pl, 'wm')) + '</td><td>' + ch + (dirCh ? '; direction changes' : '') + (sigCh ? '; significance changes' : '') + '</td></tr>'; }).join('');
  const any = rows.slice(1).some(([, pl]) => { const iv = est(pl, 'ivw_mre'); return iv && base && (Math.sign(iv.estimate) !== Math.sign(base.estimate) || sig(iv) !== sig(base)); });
  const lor = !!base && base.scale === 'log_or', lev = ciP((base || {}).ci_level || S.params.ci_level || 0.95);
  const fp = forestSvg(rows.map(([l, pl], i) => { const iv = est(pl, 'ivw_mre'); return iv ? { label: l, est: iv.estimate, lo: iv.ci_lower, hi: iv.ci_upper, n: (pl.variants || []).filter((v) => v.keep).length, primary: i === 0 } : null; }),
    { xlab: (lor ? 'Odds ratio (IVW, log scale)' : 'IVW estimate') + ' with ' + lev + '% CI' + (base ? ' (dashed: primary)' : ''), log: lor, aria: 'Forest plot of the IVW estimate with and without palindromic variants' });
  return (fp ? '<div style="margin-top:8px">' + fp + '</div>' : '') + '<div style="overflow-x:auto;margin-top:8px"><table class="mono" style="font-size:11px;border-collapse:separate;border-spacing:14px 3px;margin-left:-14px;width:100%"><thead><tr>' + ['Set', 'Variants', 'IVW (' + lev + '% CI)', 'MR-Egger', 'Weighted median', 'Change from primary'].map((h) => '<th style="text-align:left;padding:4px 6px;color:var(--mute)">' + h + '</th>').join('') + '</tr></thead><tbody>' + body + '</tbody></table></div>' +
    '<div style="font-size:13px;margin-top:6px">' + (any ? 'Handling the palindromic variants differently changes the direction or the significance of the IVW estimate: report the comparison and treat the conclusion with care.' : 'Keeping or dropping the palindromic variants does not change the direction or the significance of the IVW estimate.') + '</div>';
}
// Round 119 (I-118): instrument screen for other traits (PheWAS), PhenoScanner's options with today's sources. Grouped lists (I-128),
// saved choices of variants to drop, one button to compare with and without, the comparison and every table.
// Round 119 (I-130): population match (Li and Morrison 2026): grade, Fst over the instruments, closest 1000 Genomes subpopulation
const POP_GRADE = { same: 'same cohort', population: 'same continental ancestry, different cohorts', continent: 'different continental ancestries', unknown: 'not comparable from the descriptions' };
// Round 119 (I-134, I-135): instrument Manhattan and locus view on Check, SNP flow on Methods; the SVG comes from the engine's figure writer
function factName(f) { return (Array.isArray(f.exposures) ? f.exposures.join(' + ') : (f.exposure_ds || f.exposure)) + ' -> ' + (f.outcome_ds || f.outcome); }
function manhBlock() { const fs = (S.facts || []).filter((f) => f.manh_svg); if (!fs.length) return '';
  return fs.map((f, i) => { const ids = (f.variant_ids || []).filter((x) => /^rs[0-9]+$/.test(x)), L = (S.locus || {})[f.ex_id + '|' + f.out_id];
    return '<details style="font-size:12px"><summary style="cursor:pointer"><b>Instrument map</b> ' + esc(factName(f)) + '</summary><div style="max-width:640px">' + f.manh_svg + '</div><div style="color:var(--mute)">Each instrument at its position, by its exposure P value; grey open points were removed before the analysis. Gene names are added in the locus view and the package figure once the nearest genes have been looked up.</div>' +
      (ids.length ? '<div style="display:flex;gap:8px;align-items:center;margin-top:6px">Locus view around <select data-locus="' + i + '" style="height:30px;border:1px solid var(--line);border-radius:8px">' + ids.map((x) => '<option ' + (S.locusPick && S.locusPick[i] === x ? 'selected' : '') + '>' + esc(x) + '</option>').join('') + '</select><button type="button" data-a="locus_go" data-v="' + i + '" style="height:30px;padding:0 12px;border-radius:8px;border:1px solid var(--accent);background:transparent;color:var(--accent);cursor:pointer">Show (500 kb either side)</button></div>' : '') +
      (L ? '<div style="max-width:640px;margin-top:6px">' + (L.svg || '<span style="color:var(--mute)">' + esc(L.msg || '') + '</span>') + '</div>' : '') + '</details>'; }).join(''); }
function flowBlock() { const fs = (S.facts || []).filter((f) => f.flow_svg); if (!fs.length) return '';
  return '<div style="border-top:1px solid var(--line);padding-top:12px;display:flex;flex-direction:column;gap:8px"><div style="font-size:13px;font-weight:600">What happened to the variants</div>' + fs.map((f) => '<details style="font-size:12px"><summary style="cursor:pointer">' + esc(factName(f)) + (f.flow && f.flow.ok === false ? ' <span style="color:var(--bad)">(the counts do not add up to the final instruments; report this)</span>' : '') + '</summary><div style="max-width:560px">' + f.flow_svg + '</div></details>').join('') + '</div>'; }
function popBar() { const prs = (S.pairs || []).filter((p) => p.folder); if (!prs.length) return '';
  return '<div style="font-size:12px;display:flex;gap:10px;align-items:center;flex-wrap:wrap"><span style="color:var(--mute)">Population check: which 1000 Genomes subpopulation each dataset is closest to, from the instruments\' effect-allele frequencies (Fst; Ensembl, saved in the study).</span><button type="button" data-a="pop_closest" data-v="" ' + (S.popBusy ? BZ : '') + ' style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-size:12px;cursor:pointer">' + (S.popBusy ? 'Looking up' : Object.keys(S.popClose || {}).length ? 'Look again' : 'Find the closest populations') + '</button></div>'; }
function popOf(x) { return [].concat(x.popm ? [x.popm] : [], x.popm_each || []).filter(Boolean); }
function popTxt(fc) {
  const s = fc.map((x) => popOf(x).map((m) => POP_GRADE[m.grade] + (m.cohort_x || m.cohort_y ? ' (' + (m.cohort_x || 'cohort not stated') + ' and ' + (m.cohort_y || 'cohort not stated') + ')' : '') + (m.fst != null && isFinite(m.fst) ? ', Fst ' + Number(m.fst).toFixed(4) + ' over ' + m.n_snps + ' variants' : '')).join('; ')).filter(Boolean).join('; ');
  const bad = fc.some((x) => popOf(x).some((m) => m.grade === 'population' || m.grade === 'continent'));
  const pc = (S.popClose || {}), cl = Object.keys(pc).map((k) => pc[k] && pc[k].x ? ' Closest 1000 Genomes panel: exposure ' + pc[k].x.best + ' (Fst ' + Number(pc[k].x.fst).toFixed(4) + '), outcome ' + ((pc[k].y || {}).best || '?') + (pc[k].y ? ' (Fst ' + Number(pc[k].y.fst).toFixed(4) + ')' : '') + '.' : '').join('');
  return (s ? ' Population match: ' + s + '.' : '') + (bad ? ' A mismatch between the two samples biases the estimate, on average toward the null, even within one continent (Li and Morrison 2026).' : '') + cl;
}
const PHEWAS_NOTE = 'In the paper, filtering reduced heterogeneity (PheWAS-TT more than PheWAS-PVE) but did not recover the answer of the functional alcohol variant: treat it as a sensitivity analysis, not a way to isolate the direct effect.';
const SCR_CATS = [['GWAS', 'GWAS diseases and traits'], ['eQTL', 'Gene expression (eQTL)'], ['pQTL', 'Proteins (pQTL)'], ['mQTL', 'Metabolites (mQTL)'], ['methQTL', 'DNA methylation (methQTL)'], ['None', 'Variant annotation only']];
function scrKey(pair) { return pair.folder || ('check:' + [].concat(pair.ex || []).join('+') + '|' + pair.out); }
function scrOpt(k) { S.scrOpt = S.scrOpt || {}; return S.scrOpt[k] = S.scrOpt[k] || { query: 'instruments', items: '', catalogues: ['GWAS', 'eQTL', 'pQTL', 'mQTL'], p_mode: '1e-5', p: '1e-5', proxies: { on: false, pop: 'EUR', r2: '0.8' }, build: '37', sources: ['opengwas', 'gwascatalog'], tick: { traits: {}, cats: {} }, draft: { name: '', proxies: true } }; }
// Round 119 (full speed check): screen tables arrive as rows (saved state) or as columns (a data frame in an event); the card reads rows.
function colsToRows(x) { if (x == null) return []; if (Array.isArray(x)) return x; const ks = Object.keys(x); if (!ks.length) return []; const arr = ks.filter((q) => Array.isArray(x[q])); const n = arr.length ? Math.max.apply(null, arr.map((q) => x[q].length)) : 1;
  const out = new Array(n); for (let i = 0; i < n; i++) { const o = {}; ks.forEach((q) => { o[q] = Array.isArray(x[q]) ? x[q][i] : x[q]; }); out[i] = o; } return out; }
function scrNorm(X) { if (!X || !X.res) return X; const r = Object.assign({}, X.res); ['hits', 'annot', 'proxies'].forEach((q) => { if (r[q] != null) r[q] = colsToRows(r[q]); }); if (r.hits_n === 0 && !r.hits) r.hits = []; ['notes', 'variants', 'regions'].forEach((q) => { if (r[q] != null && !Array.isArray(r[q])) r[q] = [r[q]]; }); const o = Object.assign({}, X, { res: r });
  if (X.filters && X.filters.table != null) o.filters = Object.assign({}, X.filters, { table: colsToRows(X.filters.table) }); return o; }
function scrDrop(k) { const X = (S.scrRes || {})[k]; return X ? [].concat(...(X.choices || []).map((c) => [].concat(c.drop || []))) : []; }
// Round 119 (full speed check): what the card derives from the hits is worked out once per loaded screen (a new screen is a new
// object); with 150,000 hits every click on the screen redid it (150 to 190 ms). Same groups, counts and order as before.
const SCR_AGG = new WeakMap();
function scrAgg(R) { let A = SCR_AGG.get(R); if (A) return A; const H = R.hits || [], cats = {}, rel = [], ws = {};
  H.forEach((h) => { if (h.related) { rel.push(h); return; } const c = h.category || 'Other'; cats[c] = cats[c] || { traits: {}, ids: new Set() }; cats[c].ids.add(h.query_snp); const t = cats[c].traits[h.trait] = cats[c].traits[h.trait] || { ids: new Set(), p: 1, cat: h.catalogue }; t.ids.add(h.query_snp); t.p = Math.min(t.p, h.p); });
  H.forEach((h) => { (ws[h.query_snp] = ws[h.query_snp] || new Set()).add(h.trait); }); const why = {}, whyTxt = {}, whyAll = {}; Object.keys(ws).forEach((x) => { why[x] = Array.from(ws[x]); whyTxt[x] = why[x].slice(0, 4).join('; ') + (why[x].length > 4 ? '; +' + (why[x].length - 4) : ''); whyAll[x] = why[x].join('; '); });
  A = { cats: cats, rel: rel, why: why, whyTxt: whyTxt, whyAll: whyAll, cnames: Object.keys(cats).sort((a, b) => cats[b].ids.size - cats[a].ids.size), by: {}, main: {} }; SCR_AGG.set(R, A); return A; }
// Round 134 (A-119): the present instruments a saved screen did not look up, after the pair ran again
function scrMissing(R, ids) { const rs = (x) => /^rs[0-9]+$/.test(x), v = [].concat(R.variants || []); if (((R.settings || {}).query) !== 'instruments' || !ids.length || !ids.every(rs) || !v.every(rs)) return '';
  const n = ids.filter((x) => v.indexOf(x) < 0).length; return n ? '<div role="status" style="font-size:13px;color:var(--warn)">This pair was run again after this screen: ' + n + ' of its ' + ids.length + ' present instruments ' + (n === 1 ? 'was' : 'were') + ' not looked up. Screen again to include them.</div>' : ''; }
function screenCard(pair, ids) {
  S.scrCtx = S.scrCtx || {}; S.scrCtx[scrKey(pair)] = { pair: pair, ids: ids };
  const k = scrKey(pair), O = scrOpt(k), X = (S.scrRes || {})[k], R = X && X.res, busy = S.scrBusy === k, inp = 'padding:4px 6px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text)';
  // I-399: button labels stay on one line ("Screen again with these settings" wrapped on Windows)
  const btn = (a, v, txt, dis) => '<button type="button" data-a="' + a + '" data-v="' + esc(v) + '" ' + (dis ? 'disabled' : '') + ' style="height:32px;padding:0 12px;border-radius:9px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px;white-space:nowrap;flex:0 0 auto">' + txt + '</button>';
  const chk = (id, on, txt) => '<label style="display:inline-flex;gap:6px;align-items:center;margin-right:12px;white-space:nowrap"><input type="checkbox" data-scr="' + esc(k) + '" data-f="' + id + '" ' + (on ? 'checked' : '') + '> ' + txt + '</label>';
  // Round 119 (I-352, Windows tester 21 Dec): each option stays on one line ("A region" and "chr:start-end" were split)
  const qsel = [['instruments', 'The instruments of this pair (' + ids.length + ')'], ['list', 'A list of variants (rsID or chr:pos)'], ['gene', 'A gene (HGNC symbol or Ensembl ID)'], ['region', 'A region chr:start-end (up to 1 Mb)']].map((q) => '<label style="display:inline-flex;gap:4px;align-items:center;margin-right:12px;white-space:nowrap"><input type="radio" name="scrq_' + esc(k) + '" data-scr="' + esc(k) + '" data-f="query" value="' + q[0] + '" ' + (O.query === q[0] ? 'checked' : '') + '> ' + q[1] + '</label>').join('');
  const form = '<div style="display:flex;flex-direction:column;gap:8px;font-size:12px"><div><b>Look up</b> ' + qsel + '</div>' + (O.query !== 'instruments' ? '<textarea data-scr="' + esc(k) + '" data-f="items" rows="2" style="' + inp + ';width:100%" placeholder="' + (O.query === 'gene' ? 'FTO' : O.query === 'region' ? '16:53700000-54200000' : 'rs1421085, 16:53800954') + '">' + esc(O.items) + '</textarea>' : '') +
    '<div><b>Catalogues</b> ' + SCR_CATS.map((c) => chk('cat_' + c[0], O.catalogues.indexOf(c[0]) >= 0, c[1])).join('') + '</div>' +
    '<div><b>P-value threshold</b> <select data-scr="' + esc(k) + '" data-f="p_mode" style="' + inp + '">' + [['1e-5', '1e-5 (PhenoScanner default)'], ['5e-8', '5e-8 (genome-wide)'], ['bonferroni', 'Bonferroni (0.05 / number of variants)'], ['custom', 'Other']].map((x) => '<option value="' + x[0] + '" ' + (O.p_mode === x[0] ? 'selected' : '') + '>' + x[1] + '</option>').join('') + '</select>' + (O.p_mode === 'custom' ? ' <input data-scr="' + esc(k) + '" data-f="p" value="' + esc(O.p) + '" style="' + inp + ';width:80px">' : '') +
    ' <b style="margin-left:12px">Genome build</b> <select data-scr="' + esc(k) + '" data-f="build" style="' + inp + '"><option value="37" ' + (O.build === '37' ? 'selected' : '') + '>GRCh37</option><option value="38" ' + (O.build === '38' ? 'selected' : '') + '>GRCh38</option></select></div>' +
    '<div><b>Proxies</b> ' + chk('prox_on', O.proxies.on, 'use proxies') + (O.proxies.on ? 'ancestry <select data-scr="' + esc(k) + '" data-f="prox_pop" style="' + inp + '">' + ['AFR', 'AMR', 'EAS', 'EUR', 'SAS'].map((x) => '<option ' + (O.proxies.pop === x ? 'selected' : '') + '>' + x + '</option>').join('') + '</select> r2 at least <input data-scr="' + esc(k) + '" data-f="prox_r2" value="' + esc(O.proxies.r2) + '" style="' + inp + ';width:50px"> (0.5 to 1) ' +
      (S.ldlinkHas ? '<span style="color:var(--mute)">LDlink token in use for this session.</span>' : '<input type="password" id="ldtok" placeholder="LDlink token" style="' + inp + ';width:140px"> ' + btn('ldlink_set', '1', 'Use this token') + ' <span style="color:var(--mute)">Free at ldlink.nih.gov; kept in memory for this session only, never saved. It is sent only to LDlink, which wants it inside the web address, so your network may record it.</span>') : '') + '</div>' +
    '<div><b>Sources</b> ' + chk('src_opengwas', O.sources.indexOf('opengwas') >= 0, 'OpenGWAS PheWAS (GWAS, eQTL, pQTL, metabolites; needs your OpenGWAS token)') + chk('src_gwascatalog', O.sources.indexOf('gwascatalog') >= 0, 'GWAS Catalog (no token)') + '</div>' +
    (O.sources.indexOf('opengwas') >= 0 && !((S.ogw || {}).token || {}).set ? '<div role="status" style="color:var(--warn)">No OpenGWAS token in this session, so OpenGWAS PheWAS will be skipped. Paste your token in Settings first to include it.</div>' : '') +   // Round 119 (I-321)
    (busy ? vLive('Screening the instruments.', 'Each source is asked in turn; answers are saved in the study as they arrive, so an interruption loses nothing.', false, 'other') : '') + '<div style="display:flex;gap:8px;align-items:center">' + btn('scr_run', k, busy ? 'Screening…' : R && covShort(R).length ? 'Ask again for the ' + Math.max.apply(null, covShort(R).map((z) => Number(z.asked) - Number(z.answered || 0))) + ' variants not answered' : R ? 'Screen again with these settings' : 'Screen the instruments', busy || S.scrBusy) + (R ? btn('scr_refresh', k, 'Query the sources again', busy || S.scrBusy) : '') + '<span style="color:var(--mute)">Only rsIDs, positions, gene names or regions leave this computer. Answers are saved in the study, so a rerun does not query again.</span></div></div>';
  if (R && !R.hits && R.hits_n > 0) { if (!(S.scrGet || {})[k]) { S.scrGet = Object.assign({}, S.scrGet || {}); S.scrGet[k] = 1; send('screen_get', { key: k }); }
    return '<div style="box-sizing:border-box;padding:16px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);font-size:13px"><b>Instrument screen for other traits</b><div style="color:var(--mute);margin-top:6px">Loading the ' + R.hits_n + ' saved associations of this screen…</div></div>'; }
  if (!R) return '<details style="box-sizing:border-box;padding:16px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line)"><summary style="cursor:pointer;font-weight:600">Instrument screen for other traits (optional)</summary><div style="font-size:12px;color:var(--mute);margin:8px 0">Looks up every instrument in GWAS, eQTL, pQTL and metabolite catalogues, as PhenoScanner did. You then decide which traits count as other pathways; nothing is dropped for you.</div>' + form + '</details>';
  const H = R.hits || [], P = Number(R.p_used), AG = scrAgg(R), cats = AG.cats, rel = AG.rel, why = AG.why, whyTxt = AG.whyTxt, cnames = AG.cnames;
  // Round 119 (I-159): the hits as shared variant groups (I-128) by category, trait, catalogue or source; ticks are kept by variant across the four views
  const GB = { category: 'Trait category', trait: 'Trait', catalogue: 'Catalogue', source: 'Source' }, gb = GB[O.groupBy] ? O.groupBy : 'category', SRC_NAME = { opengwas: 'OpenGWAS', gwascatalog: 'GWAS Catalog' };
  const GS = { variants: 'number of variants', assoc: 'number of associations', p: 'smallest P', name: 'name' }, gs = GS[O.gsort] ? O.gsort : 'variants';   // Round 119 (I-324)
  const GSF = { variants: (a, b) => b.ids.size - a.ids.size, assoc: (a, b) => b.n - a.n, p: (a, b) => a.p - b.p, name: () => 0 };
  const byKey = (f, lab) => { const m = AG.by[gb] || (AG.by[gb] = (() => { const z = {}; H.forEach((h) => { if (h.related) return; const g = f(h); if (!g) return; const e = z[g] = z[g] || { ids: new Set(), n: 0, p: 1 }; e.ids.add(h.query_snp); e.n++; if (isFinite(h.p)) e.p = Math.min(e.p, Number(h.p)); }); return z; })()); return Object.keys(m).sort((a, b) => GSF[gs](m[a], m[b]) || (a.toLowerCase() < b.toLowerCase() ? -1 : a.toLowerCase() > b.toLowerCase() ? 1 : 0)).map((g) => ({ name: lab(g, m[g]), ids: Array.from(m[g].ids), why: whyTxt, whyAll: AG.whyAll })); };
  const nva = (z) => z.ids.size + ' variant' + (z.ids.size === 1 ? '' : 's') + ', ' + z.n + ' association' + (z.n === 1 ? '' : 's');
  const main = AG.main[gb + '|' + gs] || (AG.main[gb + '|' + gs] = gb === 'category' ? cnames.map((c) => ({ name: c + ' (' + Object.keys(cats[c].traits).length + ' traits)', ids: Array.from(cats[c].ids), why: whyTxt, whyAll: AG.whyAll }))
    : gb === 'trait' ? byKey((h) => h.trait, (g, z) => g + ' (' + nva(z) + ')') : gb === 'catalogue' ? byKey((h) => h.catalogue || 'not stated', (g, z) => g + ' (' + nva(z) + ')') : byKey((h) => SRC_NAME[h.source] || h.source || 'not stated', (g, z) => g + ' (' + nva(z) + ')'));
  const groups = main.concat(rel.length ? [{ name: 'Related to the exposure or outcome (shown apart, never counted)', ids: Array.from(new Set(rel.map((h) => h.query_snp))), why: whyTxt, whyAll: AG.whyAll }] : []);
  const gbSel = '<div style="font-size:12px;display:flex;gap:8px;align-items:center">Group the variants by <select data-scr="' + esc(k) + '" data-f="groupby" style="height:28px;border:1px solid var(--line);border-radius:8px">' + Object.keys(GB).map((x) => '<option value="' + x + '" ' + (x === gb ? 'selected' : '') + '>' + GB[x] + '</option>').join('') + '</select>' +
    (gb === 'category' ? '' : ' sorted by <select data-scr="' + esc(k) + '" data-f="gsort" style="height:28px;border:1px solid var(--line);border-radius:8px">' + Object.keys(GS).map((x) => '<option value="' + x + '" ' + (x === gs ? 'selected' : '') + '>' + GS[x] + '</option>').join('') + '</select>') + '</div>';
  const ticks = cnames.map((c) => '<details style="border-top:1px solid var(--line);padding:6px 0"><summary style="cursor:pointer"><label onclick="event.stopPropagation()"><input type="checkbox" data-scr="' + esc(k) + '" data-f="tcat" data-c="' + esc(c) + '" ' + (O.tick.cats[c] ? 'checked' : '') + '> <b>' + esc(c) + '</b></label> <span style="color:var(--mute)">' + cats[c].ids.size + ' variants</span></summary><div style="display:flex;flex-direction:column;gap:2px;margin:6px 0 0 22px">' +
    Object.keys(cats[c].traits).sort().map((t) => { const T = cats[c].traits[t]; return '<label><input type="checkbox" data-scr="' + esc(k) + '" data-f="ttrait" data-c="' + esc(t) + '" ' + (O.tick.traits[t] ? 'checked' : '') + '> ' + esc(t) + ' <span class="mono" style="color:var(--mute)">' + T.ids.size + ' variant' + (T.ids.size === 1 ? '' : 's') + ', ' + T.cat + ', min P ' + fp(T.p) + '</span></label>'; }).join('') + '</div></details>').join('');
  const sel = vgSelected('scr_' + k), D = O.draft, chs = X.choices || [];
  const prevIds = new Set(sel); H.forEach((h) => { if (!h.related && (O.tick.traits[h.trait] || O.tick.cats[h.category]) && (D.proxies || !h.proxy_snp)) prevIds.add(h.query_snp); });
  const builder = '<div style="display:flex;flex-direction:column;gap:6px;font-size:12px;border-top:1px solid var(--line);padding-top:8px"><b>Save a choice</b><div>Tick traits or categories above, or variants one by one in the groups. This choice drops <b>' + prevIds.size + '</b> of ' + R.variants.length + ' variants' + (prevIds.size ? ': <span class="mono">' + esc(Array.from(prevIds).slice(0, 12).join(', ')) + (prevIds.size > 12 ? ' …' : '') + '</span>' : '') + '.</div>' +
    '<div>Name <input data-scr="' + esc(k) + '" data-f="dname" value="' + esc(D.name) + '" placeholder="drop cognition-related" style="' + inp + ';width:220px"> ' + chk('dprox', D.proxies, 'count hits found through a proxy') + btn('scr_save', k, 'Save this choice', !prevIds.size) + '</div>' +
    (chs.length ? '<div style="display:flex;flex-direction:column;gap:4px">' + chs.map((c, i) => '<div>• <b>' + esc(c.name) + '</b>: drops ' + [].concat(c.drop || []).length + ' variant' + ([].concat(c.drop || []).length === 1 ? '' : 's') + ' <span class="mono" style="color:var(--mute)">' + esc([].concat(c.drop || []).join(', ')) + '</span> <button type="button" data-a="scr_del" data-v="' + esc(k + '|' + i) + '" style="border:0;background:none;color:var(--warn);cursor:pointer">' + (sureOn('scr_del', k + '|' + i) ? 'press again to remove it' : 'remove') + '</button></div>').join('') + '</div>' : '') + '</div>';
  const canCmp = pair.folder && chs.length, cmp = pair.folder ? screenCompare(pair) : '';
  const FL = X.filters, filt = '<div style="font-size:12px;border-top:1px solid var(--line);padding-top:8px;display:flex;flex-direction:column;gap:4px"><b>PheWAS filters (Sutton et al. 2026)</b><span style="color:var(--mute)">PheWAS-TT drops a variant if a screened trait is associated with it significantly more strongly than the exposure (Steiger test of variance explained, one-sided, Bonferroni over the traits); PheWAS-PVE drops it if it explains more variance in any screened trait (Shim 2015). Only OpenGWAS hits with beta, SE and N are compared. ' + esc(PHEWAS_NOTE) + '</span>' +
    (pair.folder ? '<span>Traits from <select data-scr="' + esc(k) + '" data-f="fbatch" style="' + inp + '"><option value="all" ' + (O.fbatch !== 'ukb-d' ? 'selected' : '') + '>every OpenGWAS batch in the screen</option><option value="ukb-d" ' + (O.fbatch === 'ukb-d' ? 'selected' : '') + '>Neale UK Biobank round 2 (ukb-d), as the paper</option></select> ' + btn('scr_filt', k, FL ? 'Apply the filters again' : 'Apply PheWAS-TT and PheWAS-PVE', !!S.scrBusy) + '</span>' : '<span style="color:var(--mute)">Available in Instrument review, once the pair has been analysed.</span>') +
    (FL ? '<span>Last applied ' + esc(FL.date) + ': PheWAS-TT drops ' + [].concat(FL.tt || []).length + ', PheWAS-PVE drops ' + [].concat(FL.pve || []).length + ' (' + FL.n_traits + ' traits). Both are saved choices below.</span>' : '') +
    '<span style="color:var(--mute)">Not offered: removing traits with genetic correlation above 0.75 with the exposure and the data-driven MVMR of the paper, because both need LDSC genetic correlations from the full summary statistics of every trait. Hits on traits named after the exposure or outcome are already left out.</span></div>';
  const tbl = (rows, heads) => '<div style="overflow-x:auto;max-height:340px"><table class="mono" style="font-size:11px;border-collapse:collapse;width:100%"><thead><tr>' + heads.map((h) => '<th style="text-align:left;padding:3px 6px;border-bottom:1px solid var(--line);color:var(--mute)">' + h + '</th>').join('') + '</tr></thead><tbody>' + rows.map((r) => '<tr>' + r.map((c) => '<td style="padding:3px 6px;border-top:1px solid var(--line)">' + esc(c == null ? '' : String(c)) + '</td>').join('') + '</tr>').join('') + '</tbody></table></div>';
  const dec = (v) => chs.filter((c) => [].concat(c.drop || []).indexOf(v) >= 0).map((c) => 'drop in "' + c.name + '"').join('; ') || 'keep';
  const hitTab = tbl(H.slice(0, 300).map((h) => [h.query_snp, h.trait, h.category, h.catalogue, fp(h.p), h.beta == null ? '' : fx(h.beta, 3), h.direction || '', h.proxy_snp ? h.proxy_snp + ' (r2 ' + fx(h.r2, 2) + ')' : '', h.source, h.related ? 'related, not counted' : dec(h.query_snp)]), ['Variant', 'Trait', 'Category', 'Catalogue', 'P', 'Beta', 'Dir.', 'Proxy', 'Source', 'Decision']) + (H.length > 300 ? '<div style="font-size:11px;color:var(--mute)">First 300 of ' + H.length + ' associations; all of them are in the package and in the pair folder.</div>' : '');
  const anTab = tbl((R.annot || []).map((a) => [a.variant, a.pos_grch37, a.pos_grch38, a.alleles, a.maf == null ? '' : fx(a.maf, 3), a.freq_AFR, a.freq_EUR, a.freq_EAS, a.consequence, a.gene, a.protein_change]), ['Variant', 'GRCh37', 'GRCh38', 'Alleles', 'MAF', 'AFR', 'EUR', 'EAS', 'Consequence', 'Gene', 'Protein']);
  return '<section style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px"><div style="font-weight:600">Instrument screen for other traits</div>' +
    scrMissing(R, ((curPay() || {}).variants || []).length ? curPay().variants.filter((v) => v.keep).map((v) => v.id) : ids) + covLine(R) + '<div style="font-size:13px">' + R.variants.length + ' variants ' + (covShort(R).length ? 'asked' : 'screened') + ' on ' + esc(R.date) + ': ' + H.filter((h) => !h.related).length + ' associations with other traits at P ≤ ' + fp(P) + ' in ' + Object.keys(why).length + ' variants' + (rel.length ? '; ' + rel.length + ' on the exposure or outcome or close relatives, shown apart' : '') + '.</div>' +
    (R.notes && R.notes.length ? '<div style="font-size:12px;color:var(--warn)">' + R.notes.map(esc).join('<br>') + '</div>' : '') + '<div style="font-size:11px;color:var(--mute)">Sources: ' + esc(Object.values(R.sources || {}).join('; ')) + '</div>' +
    '<details><summary style="cursor:pointer;font-size:12px">Settings of this screen</summary>' + form + '</details>' + (groups.length ? gbSel + vGroups('scr_' + k, groups, { pick: true, pay: (curPair() && pair.folder && curPair().folder === pair.folder && curPay()) || { variants: [] }, noPay: 'The analysis of this pair has not run yet, so only the variant names are shown; the numbers appear in Instrument review.' }) : '') + (ticks ? '<div style="font-size:12px"><b>Traits that count as other pathways</b>' + ticks + '</div>' : '') + filt + builder +
    (canCmp ? '<div>' + btn('scr_cmp', k, S.scrQueue && S.scrQueue.length ? 'Running ' + S.scrQueue.length + ' left…' : 'Compare with and without', !!S.sensBusy) + ' <span style="font-size:11px;color:var(--mute)">Runs every saved choice as its own labelled sensitivity analysis, one after another; the primary analysis never changes.</span></div>' : chs.length ? '<div style="font-size:12px;color:var(--mute)">The comparison runs from Instrument review once the pair has been analysed; your choices are kept.</div>' : '') + cmp +
    '<details><summary style="cursor:pointer;font-size:12px">Every association (' + H.length + ')</summary>' + hitTab + '</details><details><summary style="cursor:pointer;font-size:12px">Variant annotation (' + (R.annot || []).length + ')</summary>' + anTab + '</details>' +
    (pair.folder ? '<div style="font-size:11px;color:var(--mute)">Saved in the pair folder: 09_instrument_screen (screen_hits.csv, variant_annotation.csv, screen_decisions.csv, screen_settings.json).</div>' : '') + '</section>';
}
// I-398 (Windows tester, 23 Dec): both sources failed, yet the screen read "361 variants screened: 0 associations". Each source now records
// how many variants it answered; a shortfall is said first, in the warning colour (the same sentence as screen_coverage_text in R).
function covShort(R) { return [].concat(R.coverage || []).filter((z) => Number(z.answered || 0) < Number(z.asked || 0)); }
function covLine(R) {
  // I-409: a source whose "Query the sources again" did not get through: the answers saved before are shown, and the line says so
  const st = [].concat(R.coverage || []).filter((z) => z.stale === true), stl = st.length ? '<div style="font-size:13px;font-weight:600;color:var(--warn)">Querying again did not get through for ' + esc(st.map((z) => z.source).join(' and ')) + '; the answers saved before are shown. Press "Query the sources again" to retry.</div>' : '';
  const cv = covShort(R); if (!cv.length) return stl;
  const none = cv.length === [].concat(R.coverage || []).length && cv.every((z) => !Number(z.answered || 0));
  return '<div style="font-size:13px;font-weight:600;color:var(--warn)">' + (none ? 'Not screened' : 'Incomplete screen') + ': ' + esc(cv.map((z) => z.source + ' answered ' + Number(z.answered || 0) + ' of ' + Number(z.asked) + ' variants').join('; ')) + '. ' +
    (none ? 'No source could be searched, so finding no association does not mean there is none. When the connection works, press "Ask again" below; only the variants not answered are asked, and answers already received are kept.' : 'Associations of the variants not answered are missing. Press "Ask again" below to ask only for those; answers already received are kept.') + '</div>' + stl;
}
function i2gxOf(pl) { const k = (pl.variants || []).filter((v) => v.keep && v.sx > 0 && isFinite(v.bx)); if (k.length < 3) return null; let sw = 0, swb = 0; k.forEach((v) => { const w = 1 / (v.sx * v.sx); sw += w; swb += w * Math.abs(v.bx); }); const mu = swb / sw; let q = 0; k.forEach((v) => { q += (Math.abs(v.bx) - mu) * (Math.abs(v.bx) - mu) / (v.sx * v.sx); }); return q > 0 ? Math.max(0, (q - (k.length - 1)) / q) : 0; }   // Bowden 2016 I2GX
function screenCompare(pair) {
  const pay = S.payloads[pair.folder], sets = sensFor(pair.folder).filter((x) => x.kind === 'screen' && S.payloads[x.folder]); if (!pay || !sets.length) return '';
  const est = (pl, m) => causal(pl).find((e) => e.method === m), dg = (pl, m, n) => (pl.diagnostics || []).find((d) => d.method === m && d.name === n), ic = (pl) => eggerIc(pl);
  const sig = (e) => e && (Number(e.ci_lower) > 0 || Number(e.ci_upper) < 0), b0 = est(pay, 'ivw_mre'), cell = (e) => e ? fx(e.estimate, 3) + ' (' + seP(e.se) + fx(e.ci_lower, 3) + ' to ' + fx(e.ci_upper, 3) + ')' : '';
  const mf = (pl) => { const k = (pl.variants || []).filter((v) => v.keep && v.sx); return k.length ? fx(k.reduce((a, v) => a + (v.bx / v.sx) * (v.bx / v.sx), 0) / k.length, 1) : ''; };
  const rows = [['Primary: all instruments', pay, []]].concat(sets.map((x) => ['Without: ' + (x.choice || 'saved choice'), S.payloads[x.folder], [].concat(x.remove || [])]));
  let any = false; const body = rows.map(([l, pl, rm]) => { const iv = est(pl, 'ivw_mre'), q = dg(pl, 'ivw_mre', 'cochran_q'), i2 = i2gxOf(pl), it = ic(pl), ch = iv && b0 && b0.estimate ? (100 * (iv.estimate - b0.estimate) / Math.abs(b0.estimate)).toFixed(0) + '%' : '', d = iv && b0 && Math.sign(iv.estimate) !== Math.sign(b0.estimate), s = iv && b0 && sig(iv) !== sig(b0); if (rm.length && (d || s)) any = true;
    return '<tr>' + [l, (pl.variants || []).filter((v) => v.keep).length, rm.join(', '), cell(iv), cell(est(pl, 'egger')) + (it ? ' int. ' + fx(it.estimate, 3) + ' (' + seP(it.se, 4) + 'P ' + fp(it.p) + ')' : ''), cell(est(pl, 'wm')), cell(est(pl, 'mode')), cell(est(pl, 'presso')), q ? fx(q.value, 1) + ' (P ' + fp(q.p) + ')' : '', i2 != null ? fx(i2, 2) : '', mf(pl), rm.length ? ch + (d ? '; direction changes' : '') + (s ? '; significance changes' : '') : ''].map((c) => '<td style="padding:3px 6px;border-top:1px solid var(--line)">' + esc(String(c)) + '</td>').join('') + '</tr>'; }).join('');
  const lo = Math.min(0, ...rows.map(([, pl]) => (est(pl, 'ivw_mre') || {}).ci_lower).filter(isFinite)), hi = Math.max(0, ...rows.map(([, pl]) => (est(pl, 'ivw_mre') || {}).ci_upper).filter(isFinite)), W = 360, X = (x) => 150 + (x - lo) / ((hi - lo) || 1) * (W - 160);
  const forest = '<svg viewBox="0 0 ' + W + ' ' + (rows.length * 22 + 10) + '" width="' + W + '" height="' + (rows.length * 22 + 10) + '" role="img" aria-label="IVW estimate of each set"><line x1="' + X(0) + '" y1="0" x2="' + X(0) + '" y2="' + (rows.length * 22 + 10) + '" stroke="var(--line)" stroke-dasharray="3 3"/>' + rows.map(([l, pl], i) => { const e = est(pl, 'ivw_mre'); if (!e) return ''; const y = 14 + i * 22; return '<text x="0" y="' + (y + 4) + '" font-size="10" fill="var(--text)">' + esc(l.slice(0, 26)) + '</text><line x1="' + X(e.ci_lower) + '" y1="' + y + '" x2="' + X(e.ci_upper) + '" y2="' + y + '" stroke="var(--text)"/><circle cx="' + X(e.estimate) + '" cy="' + y + '" r="4" fill="' + (i ? 'var(--text)' : 'var(--accent)') + '"/>'; }).join('') + '</svg>';
  return '<div style="overflow-x:auto"><table class="mono" style="font-size:11px;border-collapse:collapse;width:100%"><thead><tr>' + ['Set', 'Variants', 'Dropped', 'IVW', 'MR-Egger', 'Weighted median', 'Weighted mode', 'MR-PRESSO', "Cochran's Q", 'I2GX', 'Mean F', 'Change'].map((h) => '<th style="text-align:left;padding:3px 6px;color:var(--mute)">' + h + '</th>').join('') + '</tr></thead><tbody>' + body + '</tbody></table></div>' + forest +
    '<div style="font-size:13px">' + (any ? 'Dropping the screened variants changes the direction or the significance of the IVW estimate: report the comparison and treat the conclusion with care.' : 'Dropping the screened variants does not change the direction or the significance of the IVW estimate.') + '</div>';
}
function vScreenCheck() {   // Step 3: the screen before the analysis, for each pair whose instruments are known
  const fc = (S.facts || []).filter((x) => !x.simulated && (x.variant_ids || []).length); if (!fc.length) return '';
  return fc.map((x) => { const pair = S.pairs.find((p) => p.exName === x.exposure && p.outName === x.outcome) || { ex: x.ex_id, out: x.out_id }; return (fc.length > 1 ? '<div style="font-size:12px;color:var(--mute);margin-top:6px">' + esc(dsX(x) + ' → ' + dsY(x)) + '</div>' : '') + screenCard(pair, x.variant_ids); }).join('');
}
function harmSection(pair) {
  const l = pair.ledger, pay = curPay(); if (l && l.mv) return '<div style="font-size:12px;color:var(--mute)">Palindromic variants (MVMR): each exposure\'s palindromic variants are listed in the package (Palindromic variants sheet). The with and without comparison and its forest plot need a univariable pair: in an MVMR each exposure has its own palindromic variants and its own strand decision, so one switch for the whole model would change different variants for different exposures and its effect could not be read. Run each exposure on its own to compare.</div>'; if (!l || !l.harmonise_action) return ''; const tab = l.pal_table || [], P = S.palOpt || { cut: '0.42', nofreq: 'drop' };
  if (!tab.length && !l.dropped_palindromic && !l.kept_palindromic) return '';
  const busy = !!S.sensBusy, b = (a, v, txt) => '<button type="button" data-a="' + a + '" data-v="' + v + '" ' + (busy ? BZ : '') + ' style="height:34px;padding:0 12px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px;white-space:nowrap;flex:0 0 auto">' + txt + '</button>';
  const groups = [{ name: 'Kept', ids: tab.filter((r) => r.keep).map((r) => r.id), why: Object.fromEntries(tab.map((r) => [r.id, r.why])) }, { name: 'Dropped', ids: tab.filter((r) => !r.keep).map((r) => r.id), why: Object.fromEntries(tab.map((r) => [r.id, r.why])) }].filter((g) => g.ids.length);
  return '<section style="box-sizing:border-box;width:100%;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:8px"><div style="font-weight:600">Palindromic variants</div>' +
    '<div style="font-size:12px;color:var(--mute)">' + esc(palText(tab, l)) + ' <span style="font-size:11px">(primary: TwoSampleMR action ' + l.harmonise_action + ')</span></div>' +
    (groups.length ? vGroups('pal_' + pair.folder, groups) : '') +
    '<div style="display:flex;gap:8px;flex-wrap:wrap;align-items:center">' + b('run_palcmp', '1', S.sensBusy === 'palcmp' ? 'Running both…' : 'Compare with and without palindromic variants') + '</div>' +
    '<details style="font-size:12px"><summary style="cursor:pointer;color:var(--mute)">Options: cut-off for ambiguous variants, datasets without frequencies</summary><div style="display:flex;gap:8px;flex-wrap:wrap;align-items:center;margin-top:8px">MAF cut-off <input id="pal_cut" value="' + esc(P.cut) + '" style="width:60px;padding:4px 6px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text)"> (0.30 to 0.49; TwoSampleMR uses 0.42; Sutton et al. 2026 dropped MAF 0.45 to 0.55, that is 0.45)' +
    '<label><input type="checkbox" id="pal_nf" ' + (P.nofreq === 'forward' ? 'checked' : '') + '> Keep palindromic variants of a dataset without allele frequencies, taking both datasets as forward strand</label><div style="font-size:11px;color:var(--mute)">There is no 1000 Genomes alignment for these variants: a reference panel tells how common an allele is in a population, not which strand a study reported it on, so without the study\'s own frequency the strand cannot be worked out. They are dropped, or kept only by assuming the forward strand.</div>' + b('run_palcut', '1', S.sensBusy === 'palcut' ? 'Running…' : 'Run with these options') + '</div>' +
    (String(P.cut) !== '0.42' ? '<div style="color:var(--warn);margin-top:4px">Not the TwoSampleMR default (0.42): say why in the methods.</div>' : '') + '</details>' +
    palCompare(pair, pay) + sensBox(['harm1', 'harm2', 'harm3', 'palcut', 'palcmp']) + '<div style="font-size:11px;color:var(--mute)">The primary analysis never changes; every run here is its own labelled sensitivity analysis.</div></section>';
}
function tiesSection(pair) {
  const t = pair.ledger && pair.ledger.ties, txt = tiesText(t); if (!txt) return '';
  const can = !t.server && t.regions > 0, done = sensFor(pair.folder).some((x) => x.kind === 'ties');
  const list = can ? '<div style="font-size:12px;color:var(--mute);display:flex;flex-direction:column;gap:4px;margin-top:4px"><span>Left out by the sensitivity analysis: <span class="mono" style="color:var(--text)">' + esc([].concat(t.out || []).join(', ')) + '</span></span><span>Added by the sensitivity analysis: <span class="mono" style="color:var(--text)">' + esc([].concat(t['in'] || []).join(', ')) + '</span></span></div>' : '';
  const tg = can ? vGroups('ties_' + pair.folder, [{ name: 'Left out by the ties sensitivity analysis', ids: [].concat(t.out || []) }, { name: 'Added by the ties sensitivity analysis', ids: [].concat(t['in'] || []) }].filter((g) => g.ids.length)) : '';   // Round 119 (I-128)
  const btn = can ? '<button type="button" class="cta" data-a="run_ties" ' + (S.sensBusy ? BZ : '') + ' style="height:40px;padding:0 16px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:13px;opacity:' + (S.sensBusy ? .5 : 1) + '">' + (S.sensBusy === 'ties' ? 'Running…' : (done ? 'Run again with the strongest variant' : 'Run with the strongest variant')) + '</button>' : '';
  const tag = t.server ? 'NOT CHECKED' : can ? 'TIES: ' + [].concat(t.out || []).length + ' OUT, ' + [].concat(t['in'] || []).length + ' IN' : 'TIES CHANGED NOTHING';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (can ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Tied P values</h2><span class="mono" style="font-size:11px;color:' + (can ? 'var(--warn)' : 'var(--mute)') + '">' + tag + '</span></div><div style="color:var(--mute);font-size:13px">' + esc(txt) + (t.server && t.tied > 0 ? ' To check, download the exposure again with clumping on this computer.' : '') + (can ? ' Your primary results stay as they are.' : '') + '</div>' + list + tg + (btn ? '<div>' + btn + '</div>' : '') + sensBox(['ties']) + '</section>';
}
// Round 34: the allele-frequency check of a pair on the Instrument review screen, with the analysis without the flagged variants.
function eafFlagged(pair) { const E = (pair && pair.ledger && pair.ledger.eaf_check) || {}; return Array.from(new Set([E.x, E.y].filter((e) => e && e.run).flatMap((e) => [].concat(e.flagged_ids || []))));
}
function eafSection(pair) {
  const E = pair && pair.ledger && pair.ledger.eaf_check; if (!E) return '';
  const ids = eafFlagged(pair), all = [E.x, E.y].filter(Boolean), ran = all.some((e) => e.run), done = sensFor(pair.folder).some((x) => x.kind === 'eaf');
  const one = (e) => !e.run ? e.trait + ': not checked. ' + e.why : e.trait + ': ' + Number(e.flagged || 0) + ' of ' + Number(e.judged || 0) + ' judged variants differ by more than ' + e.threshold + ' from the 1000 Genomes ' + e.pop + ' panel.';
  const txt = all.map(one).join(' ') + (ids.length ? ' A difference this large suggests that the frequency, and possibly the effect, belongs to the other allele. The flagged variants stay in your primary analysis; running without them shows whether they change the result.' : '');
  const can = ids.length > 0 && Number(pair.ledger.kept || 0) - ids.length >= 2;
  const btn = ids.length ? '<button type="button" class="cta" data-a="run_eaf" ' + (S.sensBusy ? BZ : can ? '' : 'disabled') + ' style="height:40px;padding:0 16px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:13px;opacity:' + (can && !S.sensBusy ? 1 : .5) + '">' + (S.sensBusy === 'eaf' ? 'Running…' : (done ? 'Run again without the flagged variants' : 'Run without the ' + ids.length + ' flagged variant' + (ids.length === 1 ? '' : 's'))) + '</button>' : '';
  const list = ids.length ? vGroups('eaf_' + pair.folder, [{ name: 'Flagged by the allele-frequency check', ids: ids }]) : '';   // Round 119 (I-128)
  const tag = !ran ? 'NOT CHECKED' : ids.length ? ids.length + ' FLAGGED' : 'NONE FLAGGED';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (ids.length ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Allele frequencies against the reference panel</h2><span class="mono" style="font-size:11px;color:' + (ids.length ? 'var(--warn)' : 'var(--mute)') + '">' + tag + '</span></div><div style="color:var(--mute);font-size:13px">' + esc(txt) + '</div>' + list + (btn ? '<div>' + btn + '</div>' : '') + sensBox(['eaf']) + '</section>';
}
// Round 42: the outlier module (FR-90 to FR-103). Every eligible set is analysed as its own labelled pair; a rule fixed in advance
// suggests one set and the analyst confirms or changes it (FR-102). The primary analysis never changes (FR-100).
function outlierSection(pair, pay) {
  const R = S.outl[pair.folder], dg = (m, n) => (pay.diagnostics || []).find((d) => d.method === m && d.name === n);
  const it = eggerIc(pay), q = dg('ivw_mre', 'cochran_q'), g = dg('presso', 'presso_global_test');
  const sigs = [["Cochran's Q", q], ['MR-Egger intercept', it], ['MR-PRESSO global test', g]], on = sigs.filter((x) => x[1] && x[1].p != null && x[1].p < 0.05);
  const sigTxt = sigs.map((x) => x[0] + ' ' + (x[1] && x[1].p != null ? 'P ' + fp(x[1].p) : 'not run')).join(' · ');
  const ran = DETECTORS.some((d) => detInfo(pay, d[0])), busy = S.outBusy, wait = !busy && !!S.sensBusy;   // Round 135 (A-435): the outlier module and the other sensitivity analyses wait for each other
  const btn = '<button type="button" class="cta" data-a="run_outliers" ' + (wait ? BZ : ran && !busy ? '' : 'disabled') + ' style="height:40px;padding:0 16px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:13px;opacity:' + (ran && !busy && !wait ? 1 : .5) + '">' + (busy ? 'Running…' : R ? 'Run the outlier analysis again' : on.length ? 'Run the outlier analysis' : 'Run it anyway') + '</button>';
  const lead = !ran ? 'No outlier detector was run for this pair. Add MR-PRESSO, radial IVW, radial MR-Egger, Cook\'s distance or Studentized residuals on the Methods screen and run again.' :
    on.length ? 'A signal is present (' + on.map((x) => x[0]).join(', ') + ' P below 0.05). The analysis removes each detector\'s variants in turn, analyses every set that passes the safeguards, and applies a rule fixed in advance.' :
    'No heterogeneity or pleiotropy signal, so no outlier handling is needed. You can still run it to see the comparison; the rule will keep all instruments.';
  let body = '';
  if (R) {
    const th = (t, r) => '<th style="padding:6px 10px 6px 0;font-weight:500' + (r ? ';text-align:right' : '') + '">' + t + '</th>', td = (t, r) => '<td class="mono" style="padding:8px 10px 8px 0' + (r ? ';text-align:right' : '') + '">' + t + '</td>';
    const s0 = (R.scenarios || [])[0] || {}, oMs = [{ id: 'egger', k: 'egger' }, { id: 'wm', k: 'wm' }].filter((m) => (R.scenarios || []).some((x) => x[m.k] != null)).concat(Object.keys(s0).filter((k) => /^m_[a-z0-9_]+$/.test(k) && !/_(lo|hi)$/.test(k)).map((k) => ({ id: k.slice(2), k: k })));   // Round 109: every method of the study
    const rows = (R.scenarios || []).map((x) => { const sel = x.set === R.selected, ch = x.set === R.chosen, aw = R.review === 'awaiting review', can = (x.eligible || x.set === 'all') && !busy && (aw ? x.set !== R.selected : !ch);
      const tag = (sel ? '<span class="mono" style="font-size:10px;color:var(--accent);margin-left:6px">RULE</span>' : '') + (ch && R.review !== 'awaiting review' ? '<span class="mono" style="font-size:10px;color:var(--accentInk);background:var(--accent);border-radius:4px;padding:1px 4px;margin-left:6px">ADOPTED</span>' : '');
      return '<tr style="border-top:1px solid var(--line);opacity:' + (x.eligible || x.set === 'all' ? 1 : .6) + '"><td style="padding:8px 10px 8px 0">' + esc(x.label) + tag + '<div style="font-size:11px;color:var(--mute)">' + esc(x.set === 'all' ? 'primary analysis' : x.eligible ? (x.ids || []).join(', ') : x.why) + '</div></td>' +
        td(x.n_removed, 1) + td(x.q != null ? fx(x.q, 1) + ' (' + fp(x.q_p) + ')' : '', 1) + td(x.i2 != null ? Math.round(x.i2 * 100) + '%' : '', 1) + td(x.set === 'all' ? '' : x.excess_reduction != null ? fx(x.excess_reduction, 1) : '', 1) + td(x.mean_f != null && (x.eligible || x.set === 'all') ? '<span style="white-space:nowrap;color:' + (x.strength_flag ? 'var(--warn)' : 'inherit') + '" title="' + esc(x.strength_flag || '') + '">' + fx(x.mean_f, 0) + ' · ' + (x.i2gx != null ? fx(x.i2gx, 2) : '') + '</span>' : '', 1) + td(fp(x.int_p), 1) + td(fp(x.presso_p), 1) +
        td(x.ivw != null ? '<span style="white-space:nowrap">' + fx(x.ivw, 3) + '</span> <span style="color:var(--mute);white-space:nowrap">(' + fx(x.ivw_lo, 3) + ' to ' + fx(x.ivw_hi, 3) + ')</span>' : '', 1) +
        oMs.map((m) => td(x[m.k] != null ? '<span style="white-space:nowrap">' + fx(x[m.k], 3) + '</span> <span style="color:var(--mute);white-space:nowrap">(' + fx(x[m.k + '_lo'], 3) + ' to ' + fx(x[m.k + '_hi'], 3) + ')</span>' : '', 1)).join('') +
        '<td style="padding:8px 0;text-align:right">' + (can ? '<button type="button" data-a="out_choose" data-v="' + esc(x.set) + '" style="white-space:nowrap;height:30px;padding:0 10px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + (x.set === 'all' ? 'Keep all' : 'Adopt') + '</button>' : '') + '</td></tr>'; }).join('');
    const selLab = ((R.scenarios || []).find((x) => x.set === R.selected) || {}).label || 'All instruments', chLab = ((R.scenarios || []).find((x) => x.set === R.chosen) || {}).label || 'All instruments';
    const og = vGroups('out_' + pair.folder, (R.scenarios || []).filter((x) => x.set !== 'all' && (x.ids || []).length).map((x) => ({ name: x.label + (x.eligible ? '' : ' (not analysed: ' + (x.why || 'failed a safeguard') + ')'), ids: [].concat(x.ids) })));   // Round 119 (I-128): what each set removes, before you choose it
    body = '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:12px;min-width:720px;width:100%"><thead><tr style="color:var(--mute);text-align:left">' + th('Set') + th('Removed' + KEY('variants'), 1) + th("Cochran's Q" + KEY('Q (P)'), 1) + th('I²' + KEY('% heterogeneity'), 1) + th('Excess reduction' + KEY('fall in Q'), 1) + th('Strength' + KEY('mean F · I²GX'), 1) + th('MR-Egger intercept' + KEY('P'), 1) + th('MR-PRESSO global test' + KEY('P'), 1) + th('IVW, shown only' + KEY('β (' + ciL(pairLevel(curPay())) + ')'), 1) + oMs.map((m) => th(esc(MSHORT(m.id)) + KEY('shown only'), 1)).join('') + th('') + '</tr></thead><tbody>' + rows + '</tbody></table></div>' + og +
      '<div style="font-size:13px;display:flex;flex-direction:column;gap:6px"><span><span style="font-weight:550">Rule\'s choice: ' + esc(selLab) + '.</span> ' + esc(R.reason) + '</span>' + (R.chosen !== R.selected ? '<span style="color:var(--warn)">You adopted ' + esc(chLab) + ' instead. The report states both.</span>' : '') +
      (R.review === 'awaiting review' ? '<span><button type="button" data-a="out_choose" data-v="' + esc(R.selected) + '" ' + (busy ? BZ : '') + ' style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">Confirm the rule\'s choice</button></span>' : '') + '</div>' +
      '<div style="font-size:11px;color:var(--mute)">Excess reduction is the fall in Q beyond the number of variants removed: removing typical variants lowers Q by about one each, so only a larger fall is evidence that real outliers were removed. Q and intercept P values after removal are descriptive only, because choosing which variants to remove makes them optimistic. The causal estimates are shown and never used by the rule. Sets may remove at most ' + Math.round((R.cap || 0.2) * 100) + '% of the instruments and must leave at least ' + (R.floor || 5) + '. Mean F and I²GX are recomputed for each set; amber means below the weak-instrument (R23) or MR-Egger dilution (R24) threshold, a warning only. MR-PRESSO and MR-Lasso have a high false-positive rate when several instruments are invalid (Burgess et al. guidelines).</div>';
  }
  const tag = !R ? (on.length ? 'SIGNAL PRESENT' : 'NO SIGNAL') : R.review === 'awaiting review' ? 'AWAITING REVIEW' : 'REVIEWED';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (on.length || (R && R.review === 'awaiting review') ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Outlier analysis</h2><span class="mono" style="font-size:11px;color:' + (R && R.review !== 'awaiting review' ? 'var(--accent)' : on.length || R ? 'var(--warn)' : 'var(--accent)') + '">' + tag + '</span></div>' +
    '<div style="font-size:13px">' + lead + '</div><div class="mono" style="font-size:11px;color:var(--mute)">' + esc(sigTxt) + '</div>' + body + (R ? lookupBlock(R) : '') + (busy && S.lives.outliers && S.lives.outliers.open ? vLive('Running the outlier analysis.', 'The comparison will appear here when it is done.', true, 'outliers') : '') + '<div>' + btn + '</div></section>';
}
// Round 49 (FR-106, FR-112): nearest gene and other-trait associations of the flagged variants, looked up on request.
function lookupBlock(R) {
  const L = R.lookup, busy = S.lkBusy, flagged = Array.from(new Set([].concat.apply([], (R.scenarios || []).filter((x) => ['presso', 'radial', 'radegger', 'cook', 'studres'].indexOf(x.set) >= 0).map((x) => x.ids || []))));
  if (!flagged.length) return '';
  const btn = '<button type="button" data-a="out_lookup" ' + (busy ? BZ : '') + ' style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + (busy ? 'Looking up…' : L ? 'Look up again' : 'Look up genes and other traits') + '</button>';
  const intro = '<div style="font-size:12px;color:var(--mute)">Sends only the rsIDs of the ' + flagged.length + ' flagged variant' + (flagged.length === 1 ? '' : 's') + ' to Ensembl (nearest gene, GRCh37) and to OpenGWAS (associations with other traits at P below 5e-8, with your token). A variant associated with many traits related to the exposure may act through the exposure (vertical pleiotropy), and removing it can distort the estimate; one associated with unrelated traits is more likely horizontally pleiotropic. MR Studio does not decide this: you judge.</div>';
  let tab = '';
  if (L) {
    const rows = (L.rows || []).map((r) => '<tr data-snp="' + esc(r.variant_id) + '" style="border-top:1px solid var(--line)"><td class="mono" style="padding:6px 10px 6px 0;white-space:nowrap">' + esc(r.variant_id) + '</td><td style="padding:6px 10px 6px 0">' + esc(r.nearest_gene || '') + '</td><td class="mono" style="padding:6px 10px 6px 0;text-align:right">' + (r.n_other_traits == null ? '' : r.n_other_traits) + '</td><td style="padding:6px 0;font-size:11px;color:var(--mute)">' + esc(r.top_other_traits || '') + '</td></tr>').join('');
    tab = '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:12px;width:100%"><thead><tr style="color:var(--mute);text-align:left"><th style="padding:6px 10px 6px 0;font-weight:500">Variant</th><th style="padding:6px 10px 6px 0;font-weight:500">Nearest gene</th><th style="padding:6px 10px 6px 0;font-weight:500;text-align:right">Other traits</th><th style="padding:6px 0;font-weight:500">Strongest associations</th></tr></thead><tbody>' + rows + '</tbody></table></div>' +
      '<div style="font-size:11px;color:var(--mute)">Looked up on ' + esc(L.date) + '. ' + [].concat(L.notes || []).map(esc).join(' ') + ([].concat(L.skipped || []).length ? ' ' + [].concat(L.skipped).length + ' flagged variant(s) have no rsID and were not looked up.' : '') + '</div>';
  }
  return '<div style="box-sizing:border-box;padding:16px;border-radius:14px;background:var(--panel2);display:flex;flex-direction:column;gap:10px"><div style="font-weight:550;font-size:13px">Which kind of pleiotropy?</div>' + intro + tab + '<div>' + btn + '</div></div>';
}
// Round 113: a sensitivity analysis shows its progress where its button is, and its result there when it is done (only the
// pressed button says Running; the others are only disabled)
const SENS_NAME = { ties: 'with the strongest variant at tied P values', harm1: 'with every palindromic variant kept (action 1)', harm2: 'with ambiguous palindromic variants dropped (action 2)', harm3: 'with no palindromic variant (action 3)', palcmp: 'with and without palindromic variants', palcut: 'with another palindromic cut-off', eaf: 'without the allele-frequency flags', screen: 'without the variants of a saved screen choice', proxy: 'without the instruments found through a proxy', sens: 'without the chosen variants' };
function sensBox(kinds) {
  if (kinds.indexOf(S.sensBusy) >= 0) return '<div style="margin-top:8px">' + vLive('Running the analysis ' + (SENS_NAME[S.sensBusy] || '') + '.', 'When the run finishes, its row will be added to the Comparison table. You can leave this screen; the work continues.', false, 'sens') + '</div>';
  // Round 114: each card keeps the last result of each of its runs, for the pair on screen, so starting another run does not hide it
  const P0 = (curPair() || {}).folder || '', LS = S.sensLast || {}, got = kinds.map((k) => LS[k + '|' + P0]).filter(Boolean);
  return got.map(sensDone).join('');
}
// Round 119 (I-119): the methods a sensitivity set did not rerun, grouped by reason (the engine's sens_method_plan gives them)
const SENS_WHY = { detector: 'outlier detector, which suggests the sensitivity analysis', steiger: 'direction test, reported for the primary instruments', loo: 'leave-one-out, reported for the primary instruments', few: 'needs at least 3 variants' };
function notRunText(left) { left = [].concat(left || []); if (!left.length) return ''; const g = {}; left.forEach((x) => { (g[x.why] = g[x.why] || []).push(x.name || x.method); });
  return 'Not rerun in this set: ' + Object.keys(g).map((w) => g[w].join(', ') + ' (' + (SENS_WHY[w] || w) + ')').join('; ') + '.'; }
function inferLeft(prim, set) { if (!prim || !set) return []; const a = [].concat(prim.methods_run || []), b = [].concat(set.methods_run || []), det = ['presso', 'radial', 'radegger'];
  return a.filter((m) => b.indexOf(m) < 0 && METHODS.some((x) => x.id === m)).map((m) => ({ method: m, name: MSHORT(m), why: det.indexOf(m) >= 0 ? 'detector' : m === 'steiger' || m === 'loo' ? m : 'few' })); }
// Round 136 (A-504): a set of the run before (the pair was run again before or after the set ended) is not compared with the present result
const SET_OLD = 'The pair was run again with other data or settings, so this set belongs to the earlier run: it is not compared with the present result and not in the report. The files are kept. Run it again to include it.';
function setOld(folder) { return (S.sens || []).some((x) => x.folder === folder && x.old); }
function sensDone(R) {
  if (R.ok && setOld(R.folder)) return '<div role="status" style="margin-top:8px;padding:12px 14px;border-radius:12px;border:1px solid var(--warn);font-size:13px;line-height:1.5">' + esc('Done: ' + (plainLbl(R.label) || 'the sensitivity analysis') + '. ' + SET_OLD) + '</div>';
  const pay = R.folder && S.payloads[R.folder], iv = (q) => q && causal(q).find((e) => e.method === 'ivw_mre'), a = iv(pay), b = iv(curPay());
  const ci = (e) => fx(Number(e.estimate), 3) + ' (' + seP(e.se) + fx(Number(e.ci_lower), 3) + ' to ' + fx(Number(e.ci_upper), 3) + ')', fl = [].concat((pay && pay.failed) || []);
  const txt = !R.ok ? R.msg : 'Done: ' + (plainLbl(R.label) || 'the sensitivity analysis') + '. ' + (a ? 'IVW ' + ci(a) + (a.n_ivs_used != null ? ' with ' + a.n_ivs_used + ' instruments' : '') + (b ? ', against ' + ci(b) + ' in the primary analysis' : '') + '. ' : '') +
    'Its row is in the Comparison table, beside the primary analysis.' + (notRunText(R.not_run) ? ' ' + notRunText(R.not_run) : '') + (fl.length ? ' Did not finish: ' + fl.map((f) => (f.method_name || f.method) + ' (' + (f.reason || 'it stopped with an error') + ')').join('; ') + '.' : '');
  return '<div role="status" style="margin-top:8px;padding:12px 14px;border-radius:12px;border:1px solid ' + (R.ok ? 'var(--accent)' : 'var(--warn)') + ';font-size:13px;line-height:1.5">' + esc(txt) + '</div>';
}
// Round 134 (A-116): the engine marks a set old when its pair has been run again with other data, settings or versions of the methods; it is named, not shown or reported
function sensFor(folder) { return S.sens.filter((x) => x.parent === folder && !x.old); }
function setsTake(sens, outl) { S.sens = sens || []; S.outl = {}; S.outlOld = {}; (outl || []).forEach((o) => { if (o.old) S.outlOld[o.parent] = true; else S.outl[o.parent] = o; }); }
function oldSetsNote(pair) {
  const L = S.sens.filter((x) => x.parent === pair.folder && x.old), o = !!(S.outlOld || {})[pair.folder]; if (!L.length && !o) return '';
  const what = (L.length ? L.length + ' sensitivity set' + (L.length === 1 ? '' : 's') + ' (' + L.map((x) => esc(plainLbl(x.label) || x.kind || x.folder)).join('; ') + ')' : '') + (L.length && o ? ' and the outlier analysis' : o ? 'The outlier analysis' : ''), many = L.length > 1 || (L.length && o);
  return '<div role="status" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">EARLIER RUN</span> ' + what + (many ? ' belong' : ' belongs') + ' to an earlier run of this pair, with other data, settings or versions of the methods, so ' + (many ? 'they are' : 'it is') + ' not compared with the present result and not in the report. The files are kept. Run ' + (many ? 'them' : 'it') + ' again under Review instruments to include ' + (many ? 'them' : 'it') + '.</div>'; }
// Round 118 (I-71, I-73, I-74): each set shows the MR-Egger intercept and Cochran's Q with its df, names why variants were left out
// (the rsIDs on hover) and opens to every method's estimate for that set, as on Results
function sumRow(label, pay, note, ids, left) {   // Round 119 (I-119): left = methods the set did not rerun, named under its label
  if (!left && pay && pay.folder && pay !== curPay()) left = inferLeft(curPay(), pay);   // sets saved before Round 119: from the methods that ran
  if (notRunText(left)) note = (note ? note + '. ' : '') + esc(notRunText(left));
  const iv = causal(pay).find((e) => e.method === 'ivw_mre'), eg = causal(pay).find((e) => e.method === 'egger'), q = (pay.diagnostics || []).find((d) => d.method === 'ivw_mre' && d.name === 'cochran_q');
  const it = eggerIc(pay);
  const cell = (e) => e ? '<span class="mono">' + fx(e.estimate, 3) + '</span> <span class="mono" style="color:var(--mute)">(' + seP(e.se) + CI(e.ci_lower, e.ci_upper, 3) + ')</span>' : '<span style="color:var(--mute)">not run</span>';
  const n = iv ? iv.n_ivs_used : '', open = (S.cmpOpen || {})[pay.folder], all = causal(pay), td = 'padding:10px 12px 10px 0;vertical-align:top';
  const more = all.length > 2 ? '<button type="button" data-a="cmp_open" data-v="' + esc(pay.folder) + '" aria-expanded="' + !!open + '" style="margin-top:4px;padding:0;border:0;background:transparent;color:var(--accent);font-size:11px;text-decoration:underline">' + (open ? 'Hide' : 'All ' + all.length + ' methods') + '</button>' : '';
  // Round 119 (I-359): "Q on df" is kept on one line with no-break spaces ("43.8 on 37 df" wrapped in the Comparison table)
  const row = '<tr style="border-top:1px solid var(--line)"><td style="' + td + '"' + (ids && ids.length ? ' title="' + esc([].concat(ids).join(', ')) + '"' : '') + '>' + label + (note ? '<div style="font-size:11px;color:var(--mute)">' + note + '</div>' : '') + more + '</td><td class="mono" style="' + td + '">' + n + '</td><td style="' + td + '">' + cell(iv) + '</td><td style="' + td + '">' + cell(eg) + '</td><td style="' + td + '">' + (it ? cell(it) + '<div class="mono" style="font-size:11px;color:var(--mute)">P ' + fp(it.p) + '</div>' : '<span style="color:var(--mute)">not run</span>') + '</td><td class="mono" style="padding:10px 0;vertical-align:top;white-space:nowrap">' + (q ? fx(q.value, 1) + (q.df != null && q.df !== 'NA' ? '\u00a0on\u00a0' + q.df + '\u00a0df' : '') + '<div style="font-size:11px;color:var(--mute)">P ' + fp(q.p) + '</div>' : '') + '</td></tr>';
  if (!open) return row;
  return row + '<tr><td colspan="6" style="padding:0 0 12px"><div style="display:flex;flex-direction:column;gap:4px;padding:10px 12px;border-radius:10px;background:var(--panel2);font-size:12px">' + (ids && ids.length ? '<div style="color:var(--mute)">Left out: <span class="mono">' + [].concat(ids).map(esc).join(', ') + '</span></div>' : '') + all.map((e) => '<div style="display:flex;gap:12px"><span style="flex:none;width:170px">' + esc(MSHORT(e.method)) + '</span><span class="mono">' + LB('β') + fx(e.estimate, 3) + ' (' + seP(e.se) + CI(e.ci_lower, e.ci_upper, 3) + '), P ' + fpr(e.p, e.p_resolution) + ', ' + e.n_ivs_used + ' variants</span></div>').join('') + '</div></td></tr>';
}
function vOutliers() {
  const pair = curPair(), pay = curPay(); if (!pair || !pay) return vResults();
  const cil = ciL(pairLevel(pay));   // Round 131 (A-027)
  const rows = S.inst ? S.inst.slice().sort((a, b) => b.share - a.share) : [], top = rows[0];
  const q = (pay.diagnostics || []).find((d) => d.method === 'ivw_mre' && d.name === 'cochran_q'), het = q && below(q.p, 0.05);
  const remain = rows.length - S.sel.length, can = S.sel.length > 0 && remain >= 2 && !S.sensBusy;
  const maxShare = top ? top.share : 1, n0 = (pay.variants || []).filter((v) => v.lowf).length;   // Round 134 (A-120)
  const body = rows.map((r) => { const on = S.sel.indexOf(r.id) >= 0;
    return '<button type="button" class="row" data-a="sel_var" data-v="' + esc(r.id) + '" aria-pressed="' + on + '" style="display:flex;align-items:center;gap:12px;width:100%;box-sizing:border-box;padding:8px 12px;border-radius:10px;color:var(--text);font-size:13px;background:' + (on ? 'var(--panel2)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'transparent') + '"><span style="flex:none;width:18px;height:18px;border-radius:5px;display:flex;align-items:center;justify-content:center;box-sizing:border-box;color:var(--accentInk);background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1.5px solid ' + (on ? 'var(--accent)' : 'var(--mute)') + '">' + (on ? svg(IC.tick, 11, 3.5) : '') + '</span><span class="mono" style="flex:1 1 130px;min-width:0;text-align:left;overflow:hidden;text-overflow:ellipsis">' + esc(r.id) + ((S.genes || {})[r.id] ? ' <span style="font-family:inherit;color:var(--mute);font-style:italic">' + esc(S.genes[r.id]) + '</span>' : '') + '</span><span class="mono" style="flex:0 0 72px;text-align:right;white-space:nowrap">' + fcol(r.bx) + '</span><span class="mono" style="flex:0 0 72px;text-align:right;white-space:nowrap">' + fcol(r.by) + '</span><span class="mono" style="flex:0 0 72px;text-align:right;white-space:nowrap">' + fcol(r.ratio) + '</span><span class="mono" style="flex:0 0 72px;text-align:right;white-space:nowrap">' + fcol(r.rse) + '</span><span style="flex:0 0 110px;display:flex;align-items:center;gap:8px"><span style="flex-grow:1;height:6px;border-radius:3px;background:var(--line)"><span style="display:block;height:6px;border-radius:3px;background:var(--accent);width:' + Math.round(r.share / maxShare * 100) + '%"></span></span><span class="mono" style="flex:0 0 38px;text-align:right;font-size:11px;color:var(--mute)">' + (r.share * 100).toFixed(1) + '%</span></span><span class="mono" style="flex:0 0 46px;text-align:right;color:' + (r.f < 10 ? 'var(--warn)' : 'var(--mute)') + '">' + r.f.toFixed(0) + '</span></button>'; }).join('');
  // Round 119 (I-355, Windows tester 21 Dec): the header lines up with the rows (the rows have a 1px border; the header names wrapped in 64px)
  const hdr = '<div style="display:flex;align-items:flex-end;gap:12px;padding:0 13px 8px;font-size:11px;line-height:1.3;color:var(--mute)"><span style="flex:none;width:18px"></span><span style="flex:1 1 130px;min-width:0">Variant</span><span style="flex:0 0 72px;text-align:right">Exposure β</span><span style="flex:0 0 72px;text-align:right">Outcome β</span><span style="flex:0 0 72px;text-align:right">Ratio</span><span style="flex:0 0 72px;text-align:right">Ratio SE</span><span style="flex:0 0 110px">Share of weight</span><span style="flex:0 0 46px;text-align:right">F</span></div>';
  const cmpRows = sumRow('All instruments', pay, 'Primary analysis, unchanged') + sensFor(pair.folder).map((x) => !S.payloads[x.folder] ? '' : /^harm[123]$|^palcut$/.test(x.kind || '') ? sumRow((x.kind === 'palcut' ? 'Palindromic variants with ' : '') + palLabel(x), S.payloads[x.folder], 'Sensitivity analysis, ' + ((x.counts || {}).dropped_palindromic || 0) + ' palindromic dropped, ' + ((x.counts || {}).flipped || 0) + ' flipped, ' + x.kept + ' kept', null, x.not_run) : x.kind === 'ties' ? sumRow('Ties: strongest variant kept', S.payloads[x.folder], 'Sensitivity analysis, ' + [].concat((x.swaps || {}).out || []).length + ' out and ' + [].concat((x.swaps || {})['in'] || []).length + ' in, ' + x.kept + ' kept', null, x.not_run) : sumRow(x.kind === 'eaf' ? 'Without the allele-frequency flags' : x.kind === 'proxy' ? 'Without the instruments found through a proxy' : x.kind === 'outlier' ? 'After outlier removal: ' + esc([].concat(x.sets || []).join(', ')) : 'Without ' + x.remove.length + ' variant' + (x.remove.length === 1 ? '' : 's') + (x.why ? ' ' + esc(x.why) : ''), S.payloads[x.folder], 'Sensitivity analysis, ' + x.remove.length + ' out, ' + x.kept + ' kept', x.remove, x.not_run)).join('');
  const tieSec = geneBar(pay) + screenCard(pair, ((pay || {}).variants || []).map((x) => x.id)) + tiesSection(pair) + harmSection(pair) + eafSection(pair) + outlierSection(pair, pay);
  const det = DETECTORS.map((d) => detRow(pay, d)).join('');
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:680px">' + eyebrow('STEP 6 OF 7 · RESULTS · INSTRUMENT REVIEW') + h1('Which instruments drive the result?') + sub('Look at how much each instrument contributes. You can leave some out and run the analysis again as a labelled sensitivity analysis. Your primary results stay as they are.') + '</div>' + ghost('Back to results', 'back_results') + '</header>' + earlierNote(curPay()) + oldSetsNote(pair) +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 560px;min-width:0;display:flex;flex-direction:column;gap:20px">' +
    '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (het ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-wrap:wrap;gap:16px;align-items:center"><span class="mono" style="font-size:11px;color:' + (het ? 'var(--warn)' : 'var(--accent)') + '">' + (het ? 'HETEROGENEITY PRESENT' : 'NO HETEROGENEITY SIGNAL') + '</span><span style="flex:1 1 320px;color:var(--mute)">' + (q ? 'Cochran Q P ' + pEq(q.p) + '. ' : '') + (het ? 'This is a signal worth looking into, not a reason to remove anything. Valid instruments can differ in their effects for real biological reasons.' : 'The instruments agree with each other about as well as chance allows. Leaving some out is optional.') + '</span></section>' +
    '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:12px"><h2 style="margin:0;font-size:16px;font-weight:600">Instruments of this pair</h2><span class="mono" style="font-size:12px;color:var(--mute)">' + rows.length + ' variants, strongest first' + (n0 ? '; ' + n0 + ' more left out by the minimum F' : '') + '</span></div>' + (S.inst ? (top ? '<div style="font-size:13px;color:var(--mute);margin-bottom:12px">The strongest instrument carries <span class="mono" style="color:var(--text)">' + (top.share * 100).toFixed(1) + '%</span> of the total weight.</div>' : '') + hdr + '<div style="max-height:440px;overflow-y:auto;display:flex;flex-direction:column;gap:2px;border-top:1px solid var(--line);border-bottom:1px solid var(--line);padding:4px 0">' + body + '</div><div style="font-size:11px;color:var(--mute);margin-top:12px">Ratio is the outcome effect divided by the exposure effect. Share of weight is the first-order inverse-variance weight.</div>' : '<div style="color:var(--mute)">Loading the instruments…</div>') + '</section>' +
    tieSec + '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Comparison</h2><div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;min-width:560px;width:100%"><thead><tr style="color:var(--mute);text-align:left"><th style="padding:0 12px 8px 0;font-weight:500">Set</th><th style="padding:0 12px 8px 0;font-weight:500">Variants' + KEY('instruments used') + '</th><th style="padding:0 12px 8px 0;font-weight:500">IVW' + KEY('β (' + cil + ')') + '</th><th style="padding:0 12px 8px 0;font-weight:500">MR-Egger' + KEY('β (' + cil + ')') + '</th><th style="padding:0 12px 8px 0;font-weight:500">MR-Egger intercept' + KEY('(' + cil + '), P') + '</th><th style="padding:0 0 8px;font-weight:500">Cochran\'s Q' + KEY('Q on df, P (IVW)') + '</th></tr></thead><tbody>' + cmpRows + '</tbody></table></div></section></div>' +
    '<aside style="flex:1 1 300px;min-width:0;display:flex;flex-direction:column;gap:16px"><div style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:16px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Chosen to leave out</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + S.sel.length + '</span><span style="color:var(--mute)">of ' + rows.length + ' variants</span></div></div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:8px"><button type="button" data-a="sel_top" style="height:38px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:13px">Pick the strongest</button><button type="button" data-a="sel_clear" style="height:38px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:13px">Clear</button></div>' +
    '<button type="button" class="cta" data-a="run_sens" ' + (can ? '' : 'disabled') + ' style="height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (can ? 1 : .5) + '">' + (S.sensBusy === 'sens' ? 'Running…' : 'Run without these') + '</button><div style="font-size:12px;color:var(--mute)">' + (remain < 2 ? 'At least 2 instruments must remain.' : 'MR-Egger needs 3 or more remaining instruments; with fewer, only IVW is run.') + '</div>' + sensBox(['sens']) + '</div>' +
    '<div style="box-sizing:border-box;padding:20px;border-radius:16px;background:var(--panel2);border:1px solid var(--line);display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">Outlier detectors (they only suggest; you choose)</div>' + det + detAgree(pay) + '</div>' +
    '<div style="font-size:12px;color:var(--mute);padding:16px;border-radius:16px;background:var(--panel2);display:flex;flex-direction:column;gap:8px"><span style="color:var(--text);font-weight:550">Read before you remove anything</span><span>Removing variants that act through other pathways than the exposure (horizontal pleiotropy) can make results more reliable. Removing variants that act through the exposure pathway itself can distort the estimate. The app cannot tell which kind a variant is, so the choice is yours.</span><span>Leaving variants out after seeing the data is a sensitivity analysis. It does not replace the primary analysis, heterogeneity can reflect real biology, and removal can shift estimates. Report it as such.</span></div></aside></div>';
  return frame('study', 'results', main);
}
function widthMm() { const jw = S.journal && (S.jpre || []).find((p) => p.name === S.journal); if (jw && jw.width_mm) return jw.width_mm; const si = SZ.findIndex((z) => z[0] === S.size); const t = (S.pub && PUB[S.pub]) ? PUB[S.pub][si] : SZ[si][1]; const n = parseFloat(String(t)); return isFinite(n) ? n : 180; }
// Round 119 (I-136, I-148, I-150, I-153): notes the report needs from the analyst, kept with the study
function notesCard() {
  const N = S.notes || {}, A = N.annot || {}, pr = N.protocol && N.protocol.at ? N.protocol : null, pv = N.preview || {}, devs = N.devs || [];
  const mxl = (id) => /^an_oq_/.test(id) ? 120 : /^an_(sc|bc|os)_/.test(id) ? 300 : 40;   // Round 134 (A-288): a longer text was cut when it was saved
    const inp = (id, v, ph, w) => '<input id="' + id + '" maxlength="' + mxl(id) + '" value="' + esc(v == null ? '' : String(v)) + '" placeholder="' + esc(ph) + '" style="width:' + (w || 120) + 'px;padding:6px 8px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-size:13px">';
  const lab = (t) => '<div style="font-size:12px;color:var(--mute);margin:8px 0 4px">' + t + '</div>';
  const pairs = S.pairs.map((p, k) => [p, k]).filter(([p]) => p.folder && !p.mv && pv[p.folder]);
  // Round 119 (I-262 to I-266): every field checked by the engine before anything is saved; a message under each field that failed, the
  // panel stays open; units from a list (or Other); a guidance line per block; Example shows example values as placeholders only
  const U = N.units || [], gl = (s) => '<div style="font-size:11px;color:var(--mute);margin:-2px 0 4px">' + s + '</div>';
  const one = ([p, k]) => { const f = p.folder, r = (A.rescale || {})[f] || {}, o = (A.obs || {})[f] || {}, v = pv[f], FE = (S.anErr || {})[f] || {}, ex = !!(S.anEx || {})[f];
    const fld = (id, val, ph, w, eph, tip) => '<label style="display:flex;flex-direction:column;gap:2px;max-width:' + Math.max(w || 120, 160) + 'px"' + (tip ? ' title="' + esc(tip) + '"' : '') + '>' + inp(id + '_' + k, val, ex && eph ? eph : ph, w) + (FE[id.replace(/^an_/, '')] ? '<span role="alert" style="color:var(--warn);font-size:11px">' + esc(FE[id.replace(/^an_/, '')]) + '</span>' : '') + '</label>';
    const sel = (id, cur, opts, fk) => '<label style="display:flex;flex-direction:column;gap:2px"><select id="' + id + '_' + k + '" style="padding:6px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text)">' + opts.map((x) => '<option value="' + esc(x[0]) + '"' + (String(cur == null ? '' : cur) === x[0] ? ' selected' : '') + '>' + esc(x[1]) + '</option>').join('') + '</select>' + (FE[fk] ? '<span role="alert" style="color:var(--warn);font-size:11px;max-width:220px">' + esc(FE[fk]) + '</span>' : '') + '</label>';
    const usel = (id, oid, cur, fk, lab) => { const known = !cur || U.indexOf(cur) >= 0; return sel(id, known ? cur : 'Other', [['', lab]].concat(U.map((u) => [u, u]), [['Other', 'Other']]), fk) + fld(oid, known ? '' : cur, 'other unit', 110); };
    const xsel = v.unit_x ? '' : sel('an_xu', r.xunit, [['', 'The exposure effects are per...'], ['SD', 'per SD'], ['natural', 'per natural unit'], ['unknown', 'not known']], 'xu');
    const tsel = sel('an_ot', o.type, [['', 'Type'], ['OR', 'OR'], ['RR', 'RR'], ['HR', 'HR'], ['beta', 'beta']], 'ot');
    const csel = sel('an_ci', o.ci_from ? (/P value/.test(o.ci_from) ? 'P' : 'SE') : 'CI', [['CI', 'CI from the paper'], ['SE', 'SE instead'], ['P', 'P value instead']], 'ci');
    const ciTip = 'Copy both limits from the paper; if the paper gives an SE or a P value instead, choose that.';
    const open = (S.anOpen || {})[f] || Object.keys(FE).length;
    return '<details' + (open ? ' open' : '') + ' style="border-top:1px solid var(--line);padding:10px 0"><summary style="cursor:pointer;font-size:13px">' + esc(v.label) + '</summary>' +
      (v.binary_x ? '<div style="font-size:12px;color:var(--mute);margin-top:6px">The exposure is binary: the report gives the estimate per doubling of the odds of the exposure, with its caution.</div>' : '') +
      '<div style="margin-top:6px"><button type="button" data-a="an_ex" data-v="' + esc(f) + '" style="' + BTN2 + ';height:26px;font-size:11px">' + (ex ? 'Hide the example' : 'Example') + '</button>' + (ex ? ' <span style="font-size:11px;color:var(--mute)">Example values are shown as grey placeholders only; nothing is filled in. Units: 1 SD = 4.5 kg/m2 per 1 kg/m2; observational OR per 5 kg/m2.</span>' : '') + '</div>' +
      lab('Rescale a per-SD exposure to a clinical unit (optional)') + gl('The SD usually comes from the GWAS paper\'s cohort table or supplement.') + '<div style="display:flex;flex-wrap:wrap;gap:6px;align-items:flex-start">' + xsel + fld('an_sd', r.sd, '1 SD = (required with a unit)', 150, '4.5') + usel('an_un', 'an_uo', r.unit, 'un', 'unit of the SD') + fld('an_pe', r.per, 'per amount (1)', 100, '1') + fld('an_sc', r.cite, 'source of the SD (required)', 230, 'Locke 2015, Supplementary Table 1') + '</div>' +
      (v.binary_y ? lab('Absolute risk example for the binary outcome (optional)') + gl('The baseline risk usually comes from a population registry or GBD estimate for your population.') + '<div style="display:flex;flex-wrap:wrap;gap:6px;align-items:flex-start">' + fld('an_br', r.baseline, 'baseline risk %', 120, '5') + fld('an_bc', r.base_cite, 'source of the baseline risk', 260, 'national registry, 2020') + '</div>' : '') +
      lab('Observational estimate from the literature, for comparison (optional)') + gl('It usually comes from a large cohort or meta-analysis, with the same exposure unit.') + '<div style="display:flex;flex-wrap:wrap;gap:6px;align-items:flex-start">' + tsel + fld('an_oe', o.est, 'estimate', 80, '1.5') + csel + fld('an_ol', o.ci_from ? '' : o.lo, 'lower CI', 80, '1.3', ciTip) + fld('an_oh', o.ci_from ? '' : o.hi, 'upper CI', 80, '1.7', ciTip) + fld('an_ose', '', 'SE or P (if chosen)', 110, '0.07', ciTip) +
        fld('an_opn', o.per_n, 'per amount', 90, '5') + usel('an_opu', 'an_opo', o.per_unit, 'opu', 'unit') + fld('an_oq', o.population, 'population', 140, 'European adults') + fld('an_os', o.cite, 'source (required with an estimate)', 230, 'first author, year, PMID') + '</div>' +
      [].concat(v.rescale || [], v.obs ? [v.obs] : []).map((x) => '<div style="font-size:12px;margin-top:8px;padding:8px;border-radius:8px;background:var(--panel2)">' + esc(x) + '</div>').join('') +
      ((S.anWarn || {})[f] || []).map((w) => '<div role="status" style="font-size:12px;margin-top:6px;color:var(--warn)">' + esc(w) + '</div>').join('') +
      (Object.keys(FE).length ? '<div role="alert" style="font-size:12px;margin-top:6px;color:var(--warn)">Nothing was saved: ' + (FE._ ? esc(FE._) : 'correct the fields marked above.') + '</div>' : '') +
      '<div style="margin-top:8px"><button type="button" data-a="an_save" data-v="' + k + '" style="' + BTN2 + '">Save notes for this pair</button></div></details>'; };
  // Round 119 (I-379): each deviation says in plain words what happened, why a reason is asked for and what a reason looks like
  const devKind = (d) => { const t = String(d.item || '');
    if (/^sensitivity set /.test(t)) return ['You ran this extra (sensitivity) analysis after the results were seen; the plan did not list it.',
      /palindromic/i.test(t) ? 'e.g. to check that the result does not depend on how palindromic variants were handled' : /left out/i.test(t) ? 'e.g. to check that the result is not driven by the outlying variant(s) left out' : /ties/i.test(t) ? 'e.g. to check that the choice among tied variants does not change the result' : 'e.g. to check that the main result is robust to this choice'];
    if (/^pair /.test(t)) return /^analysed, then taken out/.test(d.done) ? ['This pair was analysed and then taken out of the study. Its results are still in the study folder; readers need to know why they are not reported.', 'e.g. a larger GWAS of the same trait became available'] : d.done === 'not analysed' ? ['The plan listed this pair, but the study has no saved result for it.', 'e.g. too few instruments were available for this pair'] : ['This pair was analysed, but the plan did not list it.', 'e.g. the reverse direction was added to check for reverse causation'];
    if (/^methods not run for /.test(t)) return ['The plan listed these methods, but they could not run on this pair; the reason recorded by MR Studio is filled in.', 'why the methods could not run'];
    if (/^methods of /.test(t)) return ['The methods run for this pair differ from the methods in the plan.', 'e.g. MR-PRESSO was added because the heterogeneity test was significant'];
    if (/^P threshold of /.test(t)) return ['The P value threshold used to select instruments differs from the plan.', 'e.g. fewer than 10 variants reached 5e-8, so 5e-6 was used'];
    if (/^CI level of /.test(t)) return ['The confidence level of the intervals differs from the plan.', 'e.g. the journal asks for 99% intervals'];
    return ['The study differs from the plan here.', 'one short sentence: why'];
  };
  const devRows = devs.map((d, i) => { const kd = devKind(d), has = d.reason && d.reason !== 'reason not given';
    return '<div style="border-top:1px solid var(--line);padding:10px 0;font-size:13px"><div style="font-weight:550">' + esc(String(d.item || '').replace(/^sensitivity set /, 'Sensitivity analysis: ')) + '</div>' +
      '<div style="font-size:12px;color:var(--mute);margin-top:2px">' + esc(kd[0]) + ' In the plan: ' + esc(d.planned) + '. In the study: ' + esc(d.done) + '.</div>' +
      '<div style="display:flex;gap:6px;margin-top:6px;flex-wrap:wrap"><input id="an_dv_' + i + '" maxlength="500" autocomplete="off" aria-label="Reason for this deviation" value="' + esc(has ? d.reason : '') + '" placeholder="' + esc(kd[1]) + '" style="flex:1 1 320px;min-width:220px;padding:6px 8px;border-radius:8px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-size:13px">' +
      '<button type="button" data-a="an_dev" data-v="' + i + '" style="' + BTN2 + '">Save</button></div>' +
      '<div style="font-size:11px;margin-top:3px;color:' + (has ? 'var(--ok,var(--mute))' : 'var(--warn)') + '">' + (has ? 'Saved. The report prints this reason next to the deviation.' : 'No reason saved yet: the report will say "reason not given".') + '</div></div>'; }).join('');
  const devIntro = gl('The analysis plan records, before any result is seen, which pairs, methods and settings you intend to use. Each line below is a place where the saved study does something the plan did not say. That is allowed, but readers and journals (STROBE-MR) need to know why, so a change made after seeing the results is not mistaken for a planned one. Type one short sentence for each and press Save: it goes into the Methods of the report. Nothing in the analysis changes.');
  return '<section><h2 style="margin:0 0 12px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">Notes for the report</h2><div style="padding:16px;border-radius:14px;background:var(--panel);border:1px solid var(--line);font-size:13px">' +
    '<div><b>Analysis plan.</b> ' + (pr ? 'Written ' + esc(pr.at) + (pr.post_hoc ? ' after the results, so it is a post hoc plan and is labelled as such in the package (' : ' before any result (') + esc(String((pr.files || [])[0] || '').split('/').pop()) + ', SHA256 ' + esc(String((pr.sha256 || [])[0] || '').slice(0, 16)) + '). Upload it to OSF Registries and cite its identifier.' : N.has_results ? 'No plan was saved before this run. A plan written now is dated after the results and is labelled as such in the package.' : 'Not written yet. MR Studio writes it when the first pair is run, before any result; or write it now.') +
    ' <button type="button" data-a="an_prot" ' + (S.pairs.length ? '' : 'disabled') + ' style="' + BTN2 + '">' + (pr ? 'Write a new version' : 'Write the analysis plan now') + '</button></div>' +
    (devs.length ? lab('Deviations from the analysis plan (' + devs.length + '): say why for each') + devIntro + devRows : (pr ? '<div style="font-size:12px;color:var(--mute);margin-top:6px">No deviation from the analysis plan so far.</div>' : '')) +
    (S.pairs.filter((p) => p.folder).length > 1 ? '<label style="display:flex;gap:8px;align-items:center;margin-top:10px"><input type="checkbox" id="an_bh" data-a="an_bh" ' + ((A.mt || {}).bh === false ? '' : 'checked') + '> Also give Benjamini-Hochberg false discovery rate q values (Bonferroni is always given)</label>' : '') +
    (pairs.length ? lab('Per pair') + pairs.map(one).join('') : '') + (N.err ? '<div role="alert" style="color:var(--warn);margin-top:8px">' + esc(N.err) + '</div>' : '') + '</div></section>';
}
// Round 119 (I-263): one message with every field of the pair; the engine checks them all and saves all or nothing (it saved the
// rescaling and dropped the observational estimate whose source was empty, and closed the panel)
function annotPairSave(k) {
  const p = S.pairs[k]; if (!p || !p.folder) return; const g = (id) => { const e = document.getElementById(id + '_' + k); return e ? e.value.trim() : ''; };
  const v = {}; ['sd', 'un', 'uo', 'pe', 'sc', 'xu', 'br', 'bc', 'ot', 'oe', 'ci', 'ol', 'oh', 'ose', 'opn', 'opu', 'opo', 'oq', 'os'].forEach((x) => { v[x] = g('an_' + x); });
  S.anOpen = S.anOpen || {}; S.anOpen[p.folder] = true; send('annot_save', { what: 'pair', key: p.folder, value: v });
}
// Round 119 (I-154): journal presets: reference style, word limits, display items, figure resolution and format; the user's own list is editable.
const JP_STYLES = [['default', 'MR Studio default (author and year in brackets)'], ['vancouver', 'Vancouver (ICMJE), numbers in brackets'], ['ama', 'AMA, superscript numbers'], ['nature', 'Nature, superscript numbers'], ['apa', 'APA 7, author and year'], ['harvard', 'Harvard, author and year']];
function jpSection() {
  const L = S.jpre; if (!L) return '';
  const pill = (p) => { const on = S.journal === p.name; return '<button type="button" data-a="jpick" data-v="' + esc(p.name) + '" aria-pressed="' + on + '" style="padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'var(--panel2)') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + esc(p.name) + (p.user ? ' (yours)' : '') + '</button>'; };
  const jp = L.find((p) => p.name === S.journal), sty = (k) => (JP_STYLES.find((x) => x[0] === k) || ['', k])[1], lim = (v, u) => v ? v + ' ' + u : 'not set';
  const info = jp ? '<div style="font-size:13px;line-height:1.6;margin-top:10px">' + 'References: ' + esc(sty(jp.style)) + '<br>Abstract: ' + lim(jp.abstract_words, 'words') + '; main text: ' + lim(jp.main_words, 'words') + '; display items: ' + lim(jp.display_items, '') + '<br>Figures: ' + (jp.width_mm ? jp.width_mm + ' mm wide, ' : '') + 'PNG at ' + (jp.dpi && jp.dpi > 300 ? jp.dpi : 300) + ' dpi' + ((jp.formats || []).indexOf('TIFF') >= 0 ? ', plus TIFF' : '') + ((jp.formats || []).length ? '; the journal lists ' + esc(jp.formats.join(', ')) : '') +
    '<br><span style="color:var(--mute)">' + (jp.checked ? 'From ' + esc(jp.source) + ', checked ' + esc(jp.checked) + '. Check your journal\'s page before you submit.' : 'Limits entered by you or left for you to fill in.') + (jp.note ? ' ' + esc(jp.note) : '') + '</span>' +
    '<br>The package adds journal_check.txt with the word counts of the draft against these limits.</div><button type="button" data-a="jp_edit" data-v="' + esc(jp.name) + '" style="' + BTN2 + ';margin-top:8px">' + (jp.user ? 'Edit this preset' : 'Copy and edit') + '</button>' : '';
  const E = S.jpEdit; let ed = '';
  if (E) { const f = (k, lab, w) => '<label style="display:flex;flex-direction:column;gap:4px;font-size:12px;color:var(--mute)">' + lab + '<input data-jp="' + k + '" type="text"' + (k === 'name' ? '' : ' inputmode="numeric"') + ' value="' + esc(String(E[k] || '')) + '" style="width:' + w + 'px"></label>';
    ed = '<div role="group" aria-label="Edit journal preset" style="margin-top:12px;padding:14px;border-radius:12px;border:1px solid var(--line);display:flex;flex-wrap:wrap;gap:12px;align-items:flex-end">' + f('name', 'Name', 200) +
      '<label style="display:flex;flex-direction:column;gap:4px;font-size:12px;color:var(--mute)">Reference style<select data-jp="style">' + JP_STYLES.map((s) => '<option value="' + s[0] + '"' + (E.style === s[0] ? ' selected' : '') + '>' + esc(s[1]) + '</option>').join('') + '</select></label>' +
      f('abstract_words', 'Abstract words', 90) + f('main_words', 'Main text words', 90) + f('display_items', 'Display items', 70) + f('dpi', 'Figure dpi', 70) + f('width_mm', 'Figure width (mm)', 80) +
      '<label style="display:flex;gap:6px;align-items:center;font-size:13px"><input data-jp="tiff" type="checkbox"' + (E.tiff ? ' checked' : '') + '> Also TIFF</label>' +
      '<label style="display:flex;flex-direction:column;gap:4px;font-size:12px;color:var(--mute)">Figure widths<select data-jp="family"><option value="">(chosen below)</option>' + Object.keys(PUB).map((n) => '<option' + (E.family === n ? ' selected' : '') + '>' + esc(n) + '</option>').join('') + '</select></label>' +
      '<button type="button" data-a="jp_save">Save preset</button><button type="button" data-a="jp_cancel">Cancel</button>' + (E.orig ? '<button type="button" data-a="jp_del">' + (sureOn('jp_del', E.orig) ? 'Press again to delete it' : 'Delete') + '</button>' : '') +
      (S.jpErr ? '<div role="alert" style="flex-basis:100%;color:var(--warn);font-size:13px">' + esc(S.jpErr) + '</div>' : '') + '</div>'; }
  return '<section><h2 style="margin:0 0 12px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">Journal preset</h2><div style="display:flex;flex-wrap:wrap;gap:8px">' + L.map(pill).join('') +
    '<button type="button" data-a="jp_new" style="' + CHIP + '">New preset</button></div>' + info + ed + '</section>';
}
// Round 119 (I-380): the build's progress under its button: which step of how many, a bar, the time, and how it ended. The steps are the
// ones build_package announces, in its order, for the items chosen (the palindromic comparison only when a pair has palindromic variants)
function pkgSteps(items) { const has = (x) => items.indexOf(x) >= 0, s = [];
  if (has('figs') || has('report') || has('text')) s.push('figures'); if (has('tables')) s.push('workbook'); if (has('refs')) s.push('citations');
  if (has('text')) s.push('draft text'); if (has('report')) s.push('report'); if (has('pal')) s.push('palindromic'); if (has('capsule')) s.push('capsule'); if (has('strobe')) s.push('strobe');
  return s; }
function pkgProgress() {
  const L = S.lives.publish, n = L && L.lines ? L.lines.length : 0, N = Math.max(1, (S.pkgSteps || []).length, n), cur = n ? String(L.lines[n - 1].msg).split(':')[0] : '';
  const bar = (pct, col) => '<div style="height:8px;border-radius:4px;background:var(--line);overflow:hidden" role="progressbar" aria-valuemin="0" aria-valuemax="100" aria-valuenow="' + pct + '"><div style="height:8px;border-radius:4px;background:' + col + ';width:' + pct + '%;transition:width .4s"></div></div>';
  const box = (tag, col, pct, body) => '<div style="display:flex;flex-direction:column;gap:8px;padding:14px;border-radius:12px;border:1px solid ' + col + ';font-size:13px"><div style="display:flex;justify-content:space-between;gap:8px"><span class="mono" style="font-size:11px;color:' + col + '">' + tag + '</span><span class="mono" style="font-size:12px">' + pct + '%</span></div>' + bar(pct, col) + body + '</div>';
  const t = (x) => mmss(x);
  if (S.pkgBusy) { const done = Math.max(0, n - 1), pct = Math.min(95, Math.round(100 * (done + (n ? 0.5 : 0.1)) / N));
    return box('BUILDING', 'var(--accent)', pct, '<div>' + (n ? 'Step ' + Math.min(n, N) + ' of ' + N + ': ' + esc(cur) : 'Reading the saved results of every pair') + '.</div><div style="font-size:12px;color:var(--mute)">Elapsed <span class="mono" id="pkg_el">' + t(Date.now() - (L ? L.t0 : Date.now())) + '</span>. You can keep working; the details are listed at the bottom of the page.</div>'); }
  if (!S.pkg || !L || L.open) return '';
  const took = t((L.end || Date.now()) - L.t0);
  if (S.pkg.ok) return box('DONE', 'var(--accent)', 100, '<div>The package was built in ' + took + '. Press ' + (S.lab ? 'Download the package' : 'Show the package folder') + ' to open it.</div>');
  const k = Math.max(1, n), pct = Math.min(95, Math.round(100 * (k - 1) / N));
  return box('STOPPED', 'var(--warn)', pct, '<div>It stopped ' + (n ? 'at step ' + Math.min(k, N) + ' of ' + N + ' (' + esc(cur) + ')' : 'before the first step') + ', after ' + took + '. The reason is shown above; nothing was overwritten. Correct it and press Build package again.</div>');
}
function vExport() {
  const items = EXPORT_ITEMS.map((d) => { const sel = S.xsel.indexOf(d[0]) >= 0, built = d[4];
    return '<button type="button" class="row" ' + (built ? '' : 'disabled') + ' data-a="xpick" data-v="' + d[0] + '" aria-pressed="' + sel + '" style="display:flex;align-items:center;gap:14px;width:100%;box-sizing:border-box;padding:16px;border-radius:14px;color:var(--text);opacity:' + (built ? 1 : .55) + ';background:' + (sel ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (sel ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s"><span style="flex:none;width:20px;height:20px;border-radius:6px;display:flex;align-items:center;justify-content:center;box-sizing:border-box;color:var(--accentInk);background:' + (sel ? 'var(--accent)' : 'transparent') + ';border:1.5px solid ' + (sel ? 'var(--accent)' : 'var(--mute)') + '">' + (sel ? svg(IC.tick, 12, 3.5) : '') + '</span><span style="flex-grow:1;min-width:0;text-align:left"><span style="display:block;font-weight:550">' + d[1] + '</span><span style="display:block;font-size:12px;color:var(--mute);margin-top:2px">' + d[2] + '</span></span><span class="mono" style="flex:none;font-size:11px;color:var(--mute)">' + (built ? d[3] : 'NOT IN THIS VERSION') + '</span></button>'; }).join('');
  const sizes = SZ.map((z) => { const on = S.size === z[0]; return '<div class="opt"><button type="button" data-a="size" data-v="' + z[0] + '" style="padding:10px 18px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + z[0] + '</button><div class="tip" role="tooltip" style="' + z[5] + '"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:10px"><span style="font-weight:600;font-size:15px">' + z[0] + '</span><span class="mono" style="font-size:12px;color:var(--accent)">' + z[1] + '</span></div><div style="height:6px;border-radius:3px;background:var(--line);margin-bottom:14px"><div style="height:6px;border-radius:3px;background:var(--accent);width:' + z[2] + '%"></div></div><div style="font-size:12px;color:var(--mute);margin-bottom:2px">Best for</div><div style="font-size:13px;margin-bottom:10px">' + z[3] + '</div><div style="font-size:12px;color:var(--mute);margin-bottom:2px">Commonly used by</div><div style="font-size:13px;margin-bottom:10px">' + z[4] + '</div><div style="font-size:11px;color:var(--mute)">Typical widths. MR Studio does not check the guidelines of your journal: look them up before you submit.</div></div></div>'; }).join('');
  const si = SZ.findIndex((z) => z[0] === S.size), cur = SZ[si];
  const pkWait = !S.pkgBusy && (S.sensBusy || !!(S.run && S.run.state === 'running' && !(S.run.paused && S.run.busy === false)));   // Round 135 (A-438): not from results that are being written
  const pkPause = !S.pkgBusy && !!(S.run && S.run.state === 'running' && S.run.paused);   // Round 136 (A-466): and not from half a run
  const canBuild = !S.pkgBusy && !pkWait && !pkPause && !badPairs().length && S.xsel.some((x) => (EXPORT_ITEMS.find((d) => d[0] === x) || [])[4]) && S.pairs.some((p) => p.folder);
  const jw = S.journal && (S.jpre || []).find((p) => p.name === S.journal && p.width_mm);   // Round 136 (A-508): the width of the journal preset is the one used
  const sizeSel = jw ? widthMm() + ' mm, from the journal preset ' + jw.name + ' (the choices below are not used)' : S.pub && PUB[S.pub] ? S.pub + ': ' + cur[0] + ', ' + PUB[S.pub][si] : (S.pub === 'Other journal' ? 'Enter the width from your journal (in mm)' : cur[0] + ', ' + cur[1]);
  const pubs = Object.keys(PUB).concat(['Other journal']).map((n) => { const on = S.pub === n; return '<button type="button" data-a="pub" data-v="' + n + '" style="padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + n + '</button>'; }).join('');
  const chk = (a, b) => '<div style="display:flex;gap:10px;align-items:center"><span style="width:8px;height:8px;border-radius:50%;background:transparent;border:1.5px solid var(--mute);box-sizing:border-box"></span><span style="flex-grow:1">' + a + '</span><span class="mono" style="font-size:12px;color:var(--mute)">' + b + '</span></div>';
  const main = '<header style="max-width:680px">' + eyebrow('STEP 7 OF 7 · PUBLISH') + h1('Build your publication package') + sub('Everything a journal asks for, in one folder: the report, figures sized for your journal, tables, draft text and the files to reproduce the run.') + '</header>' + (() => { const ch = S.pairs.filter((p) => p.folder && S.payloads[p.folder] && earlierOf(S.payloads[p.folder])); return ch.length ? '<div style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">METHODS CHANGED</span> ' + ch.map((p) => esc(p.exName + ' → ' + p.outName) + ' no longer has ' + esc(earlierOf(S.payloads[p.folder]).names.join(', '))).join('; ') + '. The package describes the current runs only; Results offers to run the pair again with them.</div>' : ''; })() + (() => { const sc = S.pairs.filter((p) => p.folder && scaleStale(S.payloads[p.folder], p).length); return sc.length ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">SCALE CHANGED</span> ' + sc.map((p) => esc(p.exName + ' → ' + p.outName)).join('; ') + ' ran before a dataset of ' + (sc.length === 1 ? 'it' : 'them') + ' was converted to log odds ratios (or the conversion was undone), so the package would describe the earlier values. Run ' + (sc.length === 1 ? 'it' : 'them') + ' again before publishing.</div>' : ''; })() + (badPairs().length ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">NOT VALID</span> ' + badPairs().map((p) => esc(p.exName + ' → ' + p.outName)).join('; ') + ': the saved data fail the dataset checks, so the package cannot be built until the pair is run again with a checked dataset.</div>' : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 520px;min-width:0;display:flex;flex-direction:column;gap:24px"><section style="display:flex;flex-direction:column;gap:10px"><h2 style="margin:0 0 4px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">What to include</h2>' + items + '</section>' +
    notesCard() + jpSection() + '<section><h2 style="margin:0 0 12px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">Figure size for your journal</h2><div style="display:flex;flex-wrap:wrap;gap:8px">' + sizes + '</div><div style="margin-top:14px;font-size:12px;color:var(--mute)">Selected: <span class="mono" style="color:var(--text)">' + esc(sizeSel) + '</span>. Point at an option to see which journals it suits. The choice sets the width of the figure files only. It does not change the layout of the text: the Word, PDF and web reports are always written in one column.</div><div style="margin-top:20px"><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Or pick your publisher to use its exact width</div><div style="display:flex;flex-wrap:wrap;gap:8px">' + pubs + '</div><div style="margin-top:10px;font-size:11px;color:var(--mute)">' + (S.pub && PUB_SRC[S.pub] ? esc(PUB_SRC[S.pub]) + ' Check your journal\'s author guidelines before you submit.' : 'Publisher widths come from each publisher\'s author guidelines. Some journals use other widths, so check your journal\'s guidelines.') + '</div></div></section></div>' +
    '<aside style="flex:1 1 260px;min-width:240px;max-width:320px;box-sizing:border-box;padding:20px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Package</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + S.xsel.length + '</span><span style="color:var(--mute)">items selected</span></div></div>' +
    '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">Settings of the figures</div>' + chk('Figure width', widthMm() + ' mm') + chk('Fonts embedded', S.pkg && S.pkg.ok ? (S.pkg.fonts ? 'yes (Cairo PDF)' : 'no, standard PDF fonts') : 'not run') + chk('Smallest text', S.pkg && S.pkg.ok ? 'about 8 pt' : 'not run') + chk('Resolution', S.pkg && S.pkg.ok ? S.pkg.dpi + ' dpi PNG' + (S.pkg.tiff ? ' and TIFF' : '') + ', vector PDF and SVG' : 'not run') + '<div style="font-size:12px;color:var(--mute)">' + (S.pkg && S.pkg.ok ? 'Text size comes from the drawing settings. ' + (S.pkg.fonts ? 'Fonts are embedded in the PDF figures.' : 'Fonts are not embedded in the PDF figures: check your journal\'s rules.') : 'These are filled in when the package is built.') + '</div></div>' +
    (S.pkg && S.pkg.ok ? '<div role="status" style="padding:14px;border-radius:12px;background:var(--panel2);border:1px solid var(--accent);font-size:13px"><div class="mono" style="font-size:11px;color:var(--accent);margin-bottom:6px">PACKAGE BUILT</div><div>' + S.pkg.files.length + ' items in <span class="mono" style="overflow-wrap:anywhere">05_publication/' + esc(S.pkg.folder) + '</span>.</div>' + (S.pkg.simulated ? '<div style="margin-top:8px;color:var(--warn)">Contains SIMULATED data: the files say so, and nothing here is a scientific finding.</div>' : '') + (S.pkg.notes.length ? '<div style="margin-top:8px;color:var(--mute)">' + S.pkg.notes.map(esc).join(' ') + '</div>' : '') + '</div>' : '') +
    (S.pkg && S.pkg.ok === false ? '<div role="alert" style="padding:14px;border-radius:12px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn);font-size:13px">' + esc(S.pkg.msg) + '</div>' : '') +
    '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">Everything is a draft for you to check: the numbers come from the saved results, and each text is assembled from the settings recorded in the scripts. A new package never overwrites an earlier one.</div>' +
    (pkPause ? '<div role="status" style="font-size:12px;color:var(--warn)">The run is paused, so some pairs have no result yet. Press Resume on the Run step to finish it, or Stop and keep results to end it there; then build the package.</div>' : '') +
    '<button type="button" class="cta" data-a="build_package" ' + (pkWait ? BZ : canBuild ? '' : 'disabled') + ' style="height:48px;border-radius:12px;border:0;background:' + (canBuild ? 'var(--accent)' : 'var(--panel2)') + ';color:' + (canBuild ? 'var(--accentInk)' : 'var(--mute)') + ';font-weight:600;font-size:14px">' + (S.pkgBusy ? 'Building…' : 'Build package') + '</button>' +
    // Round 119 (I-270): building is the page's main action (filled); opening the folder is secondary
    (S.pkg && S.pkg.ok ? '<button type="button" data-a="open_package" style="' + BTN2 + ';height:40px">' + (S.lab ? 'Download the package (.tar.gz)' : 'Show the package folder') + '</button>' : '<button type="button" data-a="folder" style="' + BTN2 + ';height:40px">' + (S.lab ? 'Download the study (.tar.gz)' : 'Show study folder') + '</button>') + pkgProgress() + '</aside></div>' + reviewBlock() + priorBlock() + (S.pkgBusy && S.lives.publish ? vLive('Building the publication package.', 'When it is done, press Show the package folder.', false, 'publish') : '') + demoNote();
  return frame('study', 'export', main);
}
// ---- LD reference panel (Round 19): optional one-time download, kept once per computer ------------------------------------
const LD_POPS = [['EUR', 'European'], ['EAS', 'East Asian'], ['AFR', 'African'], ['AMR', 'Admixed American'], ['SAS', 'South Asian']];
const gb = (b) => (Number(b || 0) / 1e9).toFixed(2) + ' GB';   // decimal gigabytes, as download sizes are usually given
const ldBusy = () => !!(S.ld && S.ld.job && ['downloading', 'verifying', 'unpacking', 'copying'].indexOf(S.ld.job.state) >= 0);
function ldPoll() { clearTimeout(S._ldT); if (ldBusy()) S._ldT = setTimeout(() => send('ld_status', {}), 2000); }
function ldPanelCtl() {
  const L = S.ld || {}, inst = L.installed || {}, have = LD_POPS.filter((p) => inst[p[0]]), job = L.job || null, busy = ldBusy();
  const plink = L.plink_version ? '<span class="mono" style="font-size:11px;color:var(--accent)">' + esc(L.plink_version) + '</span>' : '<span class="mono" style="font-size:11px;color:var(--warn)">PLINK NOT FOUND</span>';
  const want = S.ldWant || ['EUR'], chip = (p) => { const on = want.indexOf(p[0]) >= 0, done = !!inst[p[0]]; return '<button type="button" data-a="ld_pick" data-v="' + p[0] + '" aria-pressed="' + (on && !done) + '" ' + (done ? 'disabled' : '') + ' style="padding:6px 12px;border-radius:999px;font-size:12px;font-weight:550;color:' + (on && !done ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on && !done ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on && !done ? 'var(--accent)' : 'var(--line)') + ';opacity:' + (done ? .5 : 1) + '">' + p[1] + (done ? ' (installed)' : '') + '</button>'; };
  const rows = have.map((p) => '<div style="display:flex;align-items:center;gap:10px;font-size:13px"><span style="width:8px;height:8px;border-radius:50%;background:var(--accent)"></span><span style="flex-grow:1">' + p[1] + ' (' + p[0] + ')</span>' + ((L.verified || {})[p[0]] ? '<span class="mono" title="SHA-256 identical to the pinned MRC IEU 1kg.v3 panel" style="font-size:11px;color:var(--accent)">MATCHES PUBLISHED PANEL</span>' : '<span class="mono" title="SHA-256 not identical to the pinned MRC IEU 1kg.v3 panel, or not recorded. Clumping may differ from OpenGWAS." style="font-size:11px;color:var(--warn)">NOT THE PINNED PANEL</span>') + '<span class="mono" style="font-size:11px;color:var(--mute)">' + gb((L.bytes || {})[p[0]]) + '</span>' + (busy || S.lab ? '' : '<button type="button" data-a="ld_remove" data-v="' + p[0] + '" aria-label="Remove the ' + p[1] + ' panel" style="border:0;background:transparent;color:var(--accent);font-size:12px;font-weight:550">' + (sureOn('ld_remove', p[0]) ? 'Press again to delete it' : 'Remove') + '</button>') + '</div>').join('');
  let state = '';
  if (busy) {
    const pct = job.state === 'downloading' && L.download_bytes ? Math.min(100, Math.round(100 * Number(job.bytes || 0) / L.download_bytes)) : 100;
    state = '<div style="display:flex;flex-direction:column;gap:6px"><div style="font-size:12px">' + (job.mode === 'folder' ? (job.state === 'copying' ? 'Copying the ' + esc((job.pops || []).join(', ')) + ' panel files and checking the copy…' : 'Checking your panel files…') : job.mode === 'local' && job.state === 'verifying' ? 'Checking your file (size and SHA-256)…' : job.state === 'downloading' ? 'Downloading ' + gb(job.bytes) + ' of ' + gb(L.download_bytes) + ' (' + pct + '%) for ' + esc((job.pops || []).join(', ')) + '. You can keep working. If MR Studio is closed, you can continue the download from here next time.' : job.state === 'verifying' ? 'Checking the download…' : 'Unpacking ' + esc((job.pops || []).join(', ')) + '…') + '</div><div style="height:4px;border-radius:2px;background:var(--line)"><div style="width:' + pct + '%;height:4px;border-radius:2px;background:var(--accent)"></div></div></div>';
  } else if (!have.length) state = '<div style="font-size:12px;color:var(--mute)">Not installed. Needed only to clump on this computer (your own GWAS files, or OpenGWAS downloads if you choose).</div>';
  const err = job && (job.state === 'error' || job.state === 'stopped') ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(job.msg || 'The download did not finish.') + '</div>' : '';
  const left = LD_POPS.filter((p) => !inst[p[0]]), resume = Number(L.partial_bytes || 0) > 0;
  const pick = busy || !left.length ? '' : '<div style="display:flex;flex-direction:column;gap:8px"><span style="font-size:12px;color:var(--mute)">Ancestries to install (about 2 GB on disk each after unpacking; the download is ' + gb(L.download_bytes) + ' whichever you choose)</span><div style="display:flex;flex-wrap:wrap;gap:6px">' + left.map(chip).join('') + '</div>' +
    '<button type="button" data-a="ld_download" ' + (want.some((w) => !inst[w]) ? '' : 'disabled') + ' style="align-self:flex-start;height:36px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:550;font-size:13px">' + (resume ? 'Continue the download (' + gb(L.partial_bytes) + ' of ' + gb(L.download_bytes) + ' done)' : 'Download and install (' + gb(L.download_bytes) + ')') + '</button></div>';
  const shaLine = job && job.state === 'done' && job.sha256 ? '<div class="mono" style="font-size:11px;color:var(--mute);word-break:break-all">' + (job.mode === 'folder' ? 'Copied from ' + esc(job.from || '') + '. SHA-256 of ' + esc((job.pops || [])[0] || '') + '.bed: ' + esc(job.sha256) + (job.pinned ? ' (all three files identical to the pinned MRC IEU panel; hashes in SOURCE_' : ' (differs from the pinned MRC IEU panel, so clumping may differ from OpenGWAS; hashes in SOURCE_') + esc((job.pops || [])[0] || '') + '.txt)' : 'Archive SHA-256: ' + esc(job.sha256) + (job.pinned ? ' (matches the pinned value)' : ' (recorded; no value was pinned to compare with)')) + '</div>' : '';
  return '<div style="display:flex;flex-direction:column;gap:10px"><span style="display:flex;align-items:center;gap:10px;flex-wrap:wrap"><span style="font-weight:550">LD reference panel for clumping</span>' + plink + '</span><span style="font-size:12px;color:var(--mute)">1000 Genomes Phase 3 (MRC IEU build, the same panel the OpenGWAS server uses), installed once for this computer: downloaded from the MRC IEU server (which can be slow), or taken from an archive or files you already have.</span>' + rows + shaLine + state + err + pick + (busy || !left.length ? '' : ldUnpacked() + ldOwnFile()) + '</div>';
}
// Round 23: an archive the user downloaded in a browser. Found in Downloads, Desktop or home, or given by its path; checked
// (size, SHA-256 recorded or compared, PLINK file structure) and unpacked in place for the chosen ancestries. Never moved or deleted.
const LD_URL = 'http://fileserve.mrcieu.ac.uk/ld/1kg.v3.tgz';
function ldOwnFile() {
  if (S.lab) return '';   // Round 119 (I-145): a lab server never reads files from its own disk for a user
  const F = S.ldFile || {}, found = F.items || null, pops = (S.ldWant || ['EUR']).filter((p) => !((S.ld || {}).installed || {})[p]);
  const small = 'height:32px;padding:0 12px;border-radius:9px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:550;font-size:12px';
  const list = !found ? '' : (found.length ? found.map((x, i) => '<div style="display:flex;align-items:center;gap:10px;flex-wrap:wrap;font-size:12px"><span class="mono" style="flex:1 1 220px;min-width:0;word-break:break-all">' + esc(x.path) + (x.bytes ? ' · ' + gb(x.bytes) : '') + '</span>' + (x.ok ? '<button type="button" data-a="ld_use_found" data-v="' + i + '" ' + (pops.length ? '' : 'disabled') + ' style="' + small + '">Use this file</button>' : '<span style="flex-basis:100%;color:var(--warn)">' + esc(x.why) + '</span>') + '</div>').join('') :
    '<div style="font-size:12px;color:var(--mute)">No file named 1kg.v3… in Downloads, Desktop or your home folder. Give its path below.</div>');
  return '<details style="border-top:1px solid var(--line);padding-top:10px"' + (F.open ? ' open' : '') + '><summary data-a="ld_own_toggle" style="cursor:pointer;font-size:13px;font-weight:550">Already downloaded the archive in your browser?</summary><div style="display:flex;flex-direction:column;gap:10px;margin-top:10px">' +
    '<div style="font-size:12px;color:var(--mute)">If the in-app download is slow, open this link in your browser and let it run (it can resume). Chrome may call it an insecure download because the server uses http; choose Keep. In Safari, turn off "Open safe files after downloading" first, or Safari unpacks the archive by itself.</div>' +
    '<div style="display:flex;gap:8px;align-items:center;flex-wrap:wrap"><span class="mono" style="font-size:11px;word-break:break-all">' + LD_URL + '</span><button type="button" data-a="ld_copy_url" style="' + small + '">' + (F.copied === 'no' ? 'Not copied: select the address' : F.copied ? 'Copied' : 'Copy link') + '</button></div>' +
    '<div style="font-size:12px;color:var(--mute)">When it has finished, MR Studio checks the file (exact size, SHA-256 against the pinned value, PLINK file structure) and unpacks only the ancestries chosen above' + (pops.length ? ' (' + esc(pops.join(', ')) + ')' : '') + '. Your file is not moved or deleted; you can delete it afterwards.</div>' +
    '<div><button type="button" data-a="ld_find" style="' + small + '">' + (F.busy ? 'Looking…' : 'Look in Downloads, Desktop and home') + '</button></div>' + list +
    '<div style="display:flex;gap:8px;flex-wrap:wrap"><input id="ld_path" value="' + esc(F.path || '') + '" placeholder="/Users/you/Downloads/1kg.v3.tgz" aria-label="Path of the downloaded archive" spellcheck="false" style="' + INP + ';flex:1 1 260px;min-width:0;height:36px;font-size:12px"><button type="button" data-a="ld_use_path" ' + (pops.length ? '' : 'disabled') + ' style="' + small + ';height:36px">Use this file</button></div>' +
    '<div style="font-size:12px;color:var(--mute)">On a Mac: select the file in Finder and press Option+Cmd+C to copy its path, then paste it here.</div>' +
    (F.err ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(F.err) + '</div>' : '') + '</div></details>';
}
// Round 24: panel files the user already has unpacked (EUR.bed, .bim, .fam), for example from an earlier project. They are
// checked (structure, full number of people) and copied into the panel folder; the originals are left untouched.
function ldUnpacked() {
  if (S.lab) return '';
  const U = S.ldUnp || {}, inst = (S.ld || {}).installed || {}, found = U.items || null;
  const small = 'height:32px;padding:0 12px;border-radius:9px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:550;font-size:12px';
  const list = !found ? '' : (found.length ? found.map((x, i) => '<div style="display:flex;align-items:center;gap:10px;flex-wrap:wrap;font-size:12px"><span class="mono" style="font-size:11px;padding:2px 7px;border-radius:999px;border:1px solid var(--line)">' + esc(x.pop || '?') + '</span><span class="mono" style="flex:1 1 220px;min-width:0;word-break:break-all">' + esc(x.path) + (x.icloud ? ' <span style="color:var(--mute)">(in an iCloud folder)</span>' : '') + '</span>' +
      (!x.ok ? '<span style="flex-basis:100%;color:var(--warn)">' + esc(x.why) + '</span>' : inst[x.pop] ? '<span style="color:var(--mute)">' + esc(x.pop) + ' already installed</span>' : '<button type="button" data-a="ld_copy_found" data-v="' + i + '" style="' + small + '">Copy in</button>') + '</div>').join('') :
    '<div style="font-size:12px;color:var(--mute)">No panel files (EUR.bed, EAS.bed, ...) were found. Give the path below.</div>');
  return '<details style="border-top:1px solid var(--line);padding-top:10px"' + (U.open ? ' open' : '') + '><summary data-a="ld_unp_toggle" style="cursor:pointer;font-size:13px;font-weight:550">Already have the panel unpacked (.bed, .bim, .fam)?</summary><div style="display:flex;flex-direction:column;gap:10px;margin-top:10px">' +
    '<div style="font-size:12px;color:var(--mute)">For example from an earlier project. MR Studio checks the three files (PLINK structure, and the full number of people of that 1000 Genomes ancestry, so a subset made from the panel is not taken by mistake), copies them into its own panel folder (about 1.3 GB for EUR) and records their SHA-256. Your files are not moved or changed. A copy outside iCloud folders is the safer choice.</div>' +
    '<div><button type="button" data-a="ld_find_unp" style="' + small + '">' + (U.busy ? 'Looking…' : 'Find panel files on this computer') + '</button></div>' + list +
    '<div style="display:flex;gap:8px;flex-wrap:wrap"><input id="ld_unp_path" value="' + esc(U.path || '') + '" placeholder="/Users/you/…/1000G_EUR/EUR.bed" aria-label="Path of the panel .bed file or its folder" spellcheck="false" style="' + INP + ';flex:1 1 260px;min-width:0;height:36px;font-size:12px"><button type="button" data-a="ld_copy_path" style="' + small + ';height:36px">Copy in</button></div>' +
    (U.err ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(U.err) + '</div>' : '') + '</div></details>';
}
function ldCopy(path) { S.ldUnp = Object.assign({}, S.ldUnp, { err: '', path: path }); S.ld = Object.assign({}, S.ld, { job: { state: 'verifying', mode: 'folder', pops: [] } }); render(); send('ld_copy', { path: path }); }
function ldUseFile(path) { const pops = (S.ldWant || ['EUR']).filter((p) => !((S.ld || {}).installed || {})[p]); if (!pops.length) return; S.ldFile = Object.assign({}, S.ldFile, { err: '', path: path });
  S.ld = Object.assign({}, S.ld, { job: { state: 'verifying', mode: 'local', pops: pops } }); render(); send('ld_use_file', { path: path, pops: pops }); }
// Round 119 (I-382): the studies folder control, the same in Settings and in the first-run setup (it was shown read-only there)
// Round 138 (A-595): the reason in plain words, without the code of the engine; the typed folder stays in the field
function folderWhy(t) { return 'The studies folder was not changed. ' + String(t || '').replace(/^(Error[^:]*: )?SYS_[A-Z_]+: cloud-sync folder: ([^.]+)\./, 'The folder you typed is synchronised by a cloud service ($2).').replace(/^(Error[^:]*: )?SYS_[A-Z_]+: /, ''); }
function folderCtl() {
  return S.editFolder ? '<div style="display:flex;flex-direction:column;gap:8px"><input id="folder" value="' + esc(S.folderErr && S.folderTyped ? S.folderTyped : nativePath(S.root)) + '" aria-label="Study folder" style="width:100%;box-sizing:border-box;height:44px;padding:0 14px;border-radius:12px;border:1px solid ' + (S.folderErr ? 'var(--warn)' : 'var(--line)') + ';background:var(--bg);color:var(--text);font:inherit">' + (S.folderErr ? '<div style="font-size:12px;color:var(--warn)">' + esc(S.folderErr) + '</div>' : '') + '<div style="display:flex;gap:10px;flex-wrap:wrap"><button type="button" data-a="folder_pick" style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600">Choose folder...</button><button type="button" class="cta" data-a="folder_save" style="height:38px;padding:0 16px;border-radius:10px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600">Save</button><button type="button" data-a="folder_cancel" style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Cancel</button></div></div>' :
    '<div style="display:flex;align-items:center;gap:10px;height:44px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg)"><span class="mono" style="flex-grow:1;font-size:12px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(nativePath(S.root)) + '</span>' + (S.lab ? '' : '<button type="button" data-a="folder_edit" style="border:0;background:transparent;color:var(--accent);font-weight:550">Change</button>') + '</div>' + (S.lab ? '<div style="font-size:12px;color:var(--mute);margin-top:6px"><span>Lab server user:</span> <strong>' + esc(S.lab.user || '') + '</strong><br><span>Your studies folder on the server is set by the administrator. Use the Download buttons to take files to your own computer.</span></div>' : '');
}
function vSettings() {
  const card = (k) => { const t = THEMES[k], sel = k === S.theme; return '<button type="button" class="tc" aria-pressed="' + sel + '" data-a="theme" data-v="' + k + '" style="padding:14px;border-radius:16px;box-sizing:border-box;width:100%;color:var(--text);background:var(--panel);border:' + (sel ? '2px solid var(--accent)' : '1px solid var(--line)') + ';transition:border-color .15s"><span style="display:flex;flex-direction:column;gap:6px;padding:12px;border-radius:10px;height:70px;box-sizing:border-box;background:' + t.bg + ';border:1px solid ' + t.line + '"><span style="display:block;height:6px;width:70%;border-radius:3px;background:' + t.text + '"></span><span style="display:block;height:6px;width:45%;border-radius:3px;background:' + t.mute + '"></span><span style="display:block;height:12px;width:34px;border-radius:6px;background:' + t.accent + '"></span></span><span style="display:block;margin-top:12px;font-weight:600;text-align:left">' + THEME_NAMES[k][0] + '</span><span style="display:block;font-size:12px;color:var(--mute);text-align:left">' + THEME_NAMES[k][1] + '</span></button>'; };
  const cards = THEME_GROUPS.map((g) => '<div style="display:flex;flex-direction:column;gap:10px"><div class="mono" style="font-size:11px;color:var(--mute)">' + g[0].toUpperCase() + '</div><div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(220px,1fr));gap:14px">' + g[1].map(card).join('') + '</div></div>').join('');
  const G = [['offline', 'Offline mode', 'Use only data already on this computer; MR Studio then sends nothing to the internet'], ['awake', 'Keep computer awake during runs', 'Stops sleep from interrupting an analysis'], ['notify', 'Notify me when a run finishes', 'A system notification, nothing is sent online']].filter((g) => !(S.lab && g[0] === 'notify'));   // Round 119 (I-145): no system notifications on a lab server
  const tg = G.map((g) => { const on = !!S.settings[g[0]]; return '<div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">' + g[1] + (g[0] === 'update' ? ' <span class="mono" style="font-size:10px;color:var(--mute);margin-left:6px">NOT ACTIVE YET</span>' : '') + '</span><span style="display:block;font-size:12px;color:var(--mute)">' + g[2] + '</span></span><button type="button" role="switch" aria-checked="' + on + '" aria-label="' + g[1] + '" data-a="toggle" data-v="' + g[0] + '" style="flex:none;width:44px;height:26px;border-radius:13px;border:0;padding:0;position:relative;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;width:20px;height:20px;border-radius:50%;background:' + (on ? 'var(--accentInk)' : 'var(--mute)') + ';left:' + (on ? 21 : 3) + 'px;transition:left .15s"></span></button></div>'; }).join('');
  const folder = folderCtl();
  const diag = S.diagRun ? '<div style="display:flex;flex-direction:column;gap:8px;margin-top:4px">' + S.diagRun.map((d) => '<div style="display:flex;gap:10px;align-items:flex-start"><span style="flex:none;margin-top:6px;width:8px;height:8px;border-radius:50%;background:' + (d.ok ? 'var(--accent)' : 'var(--warn)') + '"></span><span style="flex-grow:1"><span style="display:block;font-weight:550">' + esc(d.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);word-break:break-all">' + esc(d.detail) + '</span></span><span class="mono" style="font-size:11px;color:' + (d.ok ? 'var(--accent)' : 'var(--warn)') + '">' + (d.ok ? 'OK' : 'PROBLEM') + '</span></div>').join('') + '</div>' : (S.diagBusy ? '<div role="status" style="font-size:12px;color:var(--mute);margin-top:4px">Running the checks. A test background task is started and a test PDF is drawn; this takes up to 30 seconds.</div>' : '');
  const main = '<header>' + eyebrow('SETTINGS') + h1('Make it yours') + sub('Look, data and behaviour. Changes apply straight away.' + (S.version ? ' MR Studio ' + esc(S.version) + '.' : '')) + '</header>' + '<section>' + '<h2 id="appearance" style="margin:0 0 6px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">Appearance</h2><div style="font-size:13px;color:var(--mute);margin-bottom:16px">Choose a theme. It is remembered on this computer and applies straight away. You can also change it from the Theme button at the bottom of the sidebar.</div><div style="display:flex;flex-direction:column;gap:20px">' + cards + '</div></section>' +
    '<section style="display:flex;flex-wrap:wrap;gap:20px"><div style="flex:1 1 380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:18px"><h2 style="margin:0;font-size:16px;font-weight:600">Data and access</h2><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Study folder</div>' + folder + '</div>' +
    '<div style="display:flex;flex-direction:column;gap:8px"><span style="font-weight:550">OpenGWAS access token</span><span style="font-size:12px;color:var(--mute)">Used to search and download public GWAS</span>' + ogwTokenCtl() + '</div>' +
    ldPanelCtl() +
    '<div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">Studies folder</span><span style="display:block;font-size:12px;color:var(--mute)">Size on disk of your studies and the Data library, which is kept inside it</span></span><span class="mono" style="font-size:12px">' + (S.info ? S.info.size : '…') + '</span></div></div>' +
    '<div style="flex:1 1 380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:18px"><h2 style="margin:0;font-size:16px;font-weight:600">Behaviour</h2>' + tg + '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">Something not working?</span><span style="display:block;font-size:12px;color:var(--mute)">Runs a self-check of the engine, the packages and your studies folder.</span></span><button type="button" data-a="diag" style="flex:none;white-space:nowrap;height:40px;padding:0 18px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550">Run diagnostics</button></div>' + diag + '</div></div></section>';
  const help = '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-wrap:wrap;gap:12px;align-items:center"><span style="flex:1 1 300px"><span style="display:block;font-weight:600">Help</span><span style="font-size:12px;color:var(--mute)">The user guide explains every step of a study; the tutorial runs LDL cholesterol on coronary heart disease from OpenGWAS, start to finish. Opens in your browser, also without internet (the copy that came with this version).</span></span><button type="button" data-a="open_guide" style="height:40px;padding:0 16px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:13px">Open the user guide</button></section>';
  return frame('global', 'settings', main + help);
}

// ---- dialogs and engine-lost state ----------------------------------------------------------------------------------------
function vDialog() {
  const d = S.dialog; if (!d) return '';
  // Round 138 (A-601): a question that deletes or stops something had the focus on that button, so Enter did it at once; now on the harmless one
  const risk = (d.buttons || []).some((b) => b.primary && b.danger);
  const btns = (d.buttons || []).map((b) => b.primary ? '<button type="button" class="cta" data-a="' + b.a + '" data-v="' + esc(b.v || '') + '" style="height:44px;padding:0 22px;border-radius:12px;border:0;background:' + (b.danger ? 'var(--warn)' : 'var(--accent)') + ';color:var(--accentInk);font-weight:600;font-size:14px">' + b.label + '</button>' : '<button type="button"' + (risk ? ' data-focus="1"' : '') + ' data-a="' + b.a + '" data-v="' + esc(b.v || '') + '" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">' + b.label + '</button>').join('');
  return '<div class="modal-bg" data-a="dialog_bg"><div role="alertdialog" aria-modal="true" aria-label="' + esc(d.title) + '" style="width:100%;max-width:480px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid ' + (d.danger ? 'var(--warn)' : 'var(--line)') + ';color:var(--text);display:flex;flex-direction:column;gap:16px"><div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + esc(d.title) + '</div><div style="color:var(--mute);white-space:pre-wrap">' + esc(d.body) + '</div>' + (d.mono ? '<div class="mono" style="font-size:12px;padding:10px 12px;border-radius:10px;background:var(--panel2);word-break:break-all">' + esc(d.mono) + '</div>' : '') + '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:flex-end">' + btns + '</div></div></div>';
}
// Round 119 (I-216): the desktop shell restarts a stopped engine and reopens the window; the button only reloads the page, so it says so
function vLost() {
  if (!S.lost) return '';
  return '<div class="modal-bg" style="background:rgba(0,0,0,.7);z-index:40"><div role="alertdialog" aria-modal="true" aria-label="The connection to the engine was lost" style="width:100%;max-width:500px;box-sizing:border-box;padding:32px;border-radius:20px;background:var(--panel);border:1px solid var(--warn);color:var(--text);display:flex;flex-direction:column;gap:16px"><div class="mono" style="font-size:12px;color:var(--warn)">CONNECTION LOST</div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">The connection to the analysis engine was lost</div><div style="color:var(--mute);white-space:pre-wrap">' + (S.lab
    ? 'Reload the page to connect again. If it does not come back, ask the person who runs the lab server to restart it.'
    : 'If the engine stopped, MR Studio starts it again by itself and reopens this window when it is ready, usually within a minute; the time and the reason are written to engine.log. That file can hold names of folders on this computer, so look at it before you send it to anyone. If only the connection dropped (for example after sleep), Reload connects again.') +
    '\n\nEverything that finished is already saved in your study folder. A pair that was being calculated at that moment is not saved and will be calculated again.</div><div style="display:flex;justify-content:flex-end"><button type="button" class="cta" data-a="reload" style="height:44px;padding:0 22px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px">Reload</button></div></div></div>';
}

// ---- render and events -------------------------------------------------------------------------------------------------
function view() {
  switch (S.screen) {
    case 'setup': return vSetup(); case 'home': return vHome(); case 'studies': return vStudies(); case 'library': return vLibrary(); case 'settings': return vSettings();
    case 'question': return vQuestion(); case 'data': return vData(); case 'methods': return vMethods(); case 'check': return vCheck(); case 'run': return vRun(); case 'results': return vResults(); case 'outliers': return vOutliers(); case 'import': return vImport(); case 'export': return vExport();
    default: return '<div style="padding:48px;color:var(--mute)">Starting the engine…</div>';
  }
}
// Round 113: a redraw asked for while the mouse button is held waits for its release. A typed field reports its change when the
// press on a button takes the focus away; redrawing then replaced the button between press and release, so the click was lost and a
// second click was needed (Check instruments). A press held longer than 1.5 s (a drag) no longer holds redraws back.
// Round 117 (I-49): singular after a count of 1 in every sentence on screen ("1 variant was dropped", "1 instrument"), as grammar_counts in R.
// No lookbehind (older WebKit): the character before the 1 is captured and put back.
const GC_ADJ = '((?:(?:palindromic|joint|independent|candidate|weak|robust|exposure-outcome|ambiguous|flagged|outlying|other|more|further|genetic) )*)';
const GC_NOUN = '(variant|instrument|pair|method|SNP|item|dataset|estimate|exposure|mediator|cluster|row|value|cohort|trait)';
const GC_VERB = { were: 'was', are: 'is', have: 'has', show: 'shows', agree: 'agrees', differ: 'differs', give: 'gives', lie: 'lies', remain: 'remains' };
const GC_RX = Object.keys(GC_VERB).map((v) => [new RegExp('(^|[^0-9.,\\w])1 ' + GC_ADJ + GC_NOUN + 's ' + v + '\\b', 'g'), '$11 $2$3 ' + GC_VERB[v]]).concat([
  [new RegExp('(^|[^0-9.,\\w])1 ' + GC_ADJ + GC_NOUN + 's\\b', 'g'), '$11 $2$3'],
  [/(^|[^0-9.,\w])1 were\b/g, '$11 was'], [/(^|[^0-9.,\w])1 (because [^;.()<]*?)\btheir\b/g, '$11 $2its'], [/\bof 1 (candidate |independent |)(variant|instrument|pair|method)s\b/g, 'of 1 $1$2']]);
function gramCounts(h) { let x = String(h); for (const [rx, to] of GC_RX) x = x.replace(rx, to); return x; }
const PTR = { down: false, at: 0, pending: false };
// Round 119 (I-229): every render rebuilt the page, so a <details> panel the user had opened (Instrument screen, Instrument map, the
// background steps) closed again, for example after pressing Screen the instruments. Panels are keyed by screen and summary text (and
// their order among panels of the same text); a panel whose summary carries an action keeps the state the code gives it.
function detKeys(r, scr) { const seen = {}; return Array.from(r.querySelectorAll('details')).map((d) => { const s = d.querySelector('summary'), k = (scr === undefined ? S.screen : scr) + '|' + (s ? s.textContent.trim() : ''); seen[k] = (seen[k] || 0) + 1; return [d, k + '#' + seen[k], !!(s && s.hasAttribute('data-a'))]; }); }
function detState(r) { const m = {}; detKeys(r, S._rScreen === undefined ? S.screen : S._rScreen).forEach((x) => { if (!x[2]) m[x[1]] = x[0].open; }); return m; }
function detRestore(r, m) { detKeys(r).forEach((x) => { if (!x[2] && Object.prototype.hasOwnProperty.call(m, x[1])) x[0].open = m[x[1]]; }); }
// Round 119 (I-261): what each background task leaves waiting, ended when it fails (the error notice with Retry is shown for all). One
// entry per bg_go action of app.R; a test checks that none is missing. (I-260: "Looking up..." of the nearest genes stayed for ever.)
const JOB_END = {
  genes_lookup: () => { S.genesBusy = false; }, pop_closest: () => { S.popBusy = false; }, build_package: () => { S.pkgBusy = false; },
  mv_corr: (msg) => { if (S.mvoBusy) { S.mvoMsg = S.mvoMsg || {}; S.mvoMsg[S.mvoBusy] = msg || 'The calculation stopped.'; } S.mvoBusy = null; },
  screen_run: () => { S.scrBusy = null; }, screen_store_move: () => {},
  ldsc: (msg) => { Object.keys(S.ldsc || {}).forEach((f) => { const x = S.ldsc[f]; if (x === null || (x && x.busy)) S.ldsc[f] = Object.assign({}, x || {}, { rows: (x && x.rows) || [], busy: false, msg: msg || 'The LD score regression stopped.' }); }); },
  bidir_cml: () => { if (S.bcml === null) S.bcml = []; }, mediation: (msg) => { S.medErr = msg || 'The mediation could not be combined.'; },   // Round 119 (I-296): the reason was dropped
  run_pair: () => {}, run_sens: () => { S.sensBusy = false; }, run_outliers: () => { S.outBusy = false; S.sensBusy = false; }, run_ties: () => { S.sensBusy = false; }, run_harm: () => { S.sensBusy = false; },
  pair_figs: (msg) => { Object.keys(S.figs || {}).forEach((f) => { const F = S.figs[f]; if (F && F.busy) S.figs[f] = { msg: msg || 'the background task that draws them stopped before it finished' }; }); },   // Round 119 (I-344)
  prior_check: () => {}, reviewer_check: () => {}, grid_options: () => {}, grid_run: () => {}, compare_list: () => {}, compare_run: () => {}, validate: () => {}, verify_run: () => {},
  scale_convert: (msg) => { if (S.scaleBusy) S.scaleMsg = msg || 'The conversion stopped.'; S.scaleBusy = null; },
  // Round 119 (I-388): the Check step and the OpenGWAS checks and downloads run in the background too; a failed one ends its own wait only
  facts: (msg) => { S.factsBusy = false; liveEnd('check'); S.factErr = [msg || 'The checks stopped before they finished. Open Check again to repeat them.']; },
  med_prepare: (msg) => { S.medBusy = false; S.factsBusy = false; liveEnd('check'); S.factErr = [msg || 'Preparing the mediators stopped before it finished.']; },
  mv_prepare: (msg) => { S.mvBusy = false; S.factsBusy = false; liveEnd('check'); S.factErr = [msg || 'Preparing the multivariable sets stopped before it finished.']; },
  out_prepare: (msg) => { S.oprepBusy = false; S.factsBusy = false; liveEnd('check'); S.factErr = [msg || 'Looking up the outcomes stopped before it finished.']; },
  bidir_prepare: (msg) => { S.revBusy = false; S.factsBusy = false; liveEnd('check'); S.factErr = [msg || 'Preparing the reverse pairs stopped before it finished.']; },
  ogw_check_exposure: (msg) => { const P = S.ogw && S.ogw.panel; handle({ t: 'ogw_checked', ok: false, sig: P ? ogwSig(P) : '', msg: msg || 'The check stopped before it finished. Try again.' }); },
  ogw_check_outcome: (msg) => { const P = S.ogw && S.ogw.panel; handle({ t: 'ogw_checked', ok: false, sig: P ? ogwSig(P) : '', msg: msg || 'The check stopped before it finished. Try again.' }); },
  ogw_dl_exposure: (msg) => { liveEnd('ogw'); ogwDone({ ok: false, msg: msg || 'The download stopped before it finished. Nothing was saved; try again.' }); },
  ogw_dl_outcome: (msg) => { liveEnd('ogw'); ogwDone({ ok: false, msg: msg || 'The download stopped before it finished. Nothing was saved; try again.' }); },
  outlier_lookup: (msg) => { S.lkBusy = false; if (msg) S.notice = { kind: 'err', msg: msg }; },
  ogw_catalogue_update: (msg) => { handle({ t: 'ogw_cat', ok: false, msg: msg || 'The catalogue update stopped before it finished. Try again.' }); },
  fullgwas_plan: (msg) => { if (S.fg) { S.fg.busy = false; S.fg.msg = msg || 'The file size could not be read. Try again.'; } }
};
// Round 119 (I-236): the cards that wait on a background task, by the task's name; a failed task ends their wait, Retry starts it again
function jobBusy(jt, on, msg) {
  if (!on && JOB_END[jt]) JOB_END[jt](msg);
  if (jt === 'prior_check') S.prior = Object.assign(S.prior || {}, { busy: on, msg: on ? '' : (msg || '') });
  if (jt === 'reviewer_check') S.rev = Object.assign(S.rev || {}, { busy: on, msg: on ? '' : (msg || '') });
  if (jt === 'compare_run' && S.cr) S.cr.busy = on;
  // Round 119 (I-240): the sample study's check died and the page still showed the last results as if the new check had passed
  if (jt === 'validate') { if (on) S.validBusy = true; else valDone([], 'its background task stopped before it finished, so the results of an earlier check are not shown. Use Retry.', []); }
  if (jt === 'verify_run' && S.ver) { S.ver.busy = on; if (!on) S.ver.res = { msg: msg || '' }; }
  if (/^grid_/.test(jt || '') && S.grid) Object.keys(S.grid).forEach((f) => { const G = S.grid[f]; if (!G) return; if (G.busy) G.busy = on; if (!on && jt === 'grid_options' && G.open && !G.opt) G.msg = msg || 'The choices of the grid could not be read.'; });   // Round 119 (I-251)
  if (jt === 'compare_list' && S.cr && !on) { S.cr.loading = false; S.cr.msg = msg || 'The list of runs could not be read.'; }   // Round 119 (I-254)
}
// Round 119 (I-242): a render caused by the engine (a background task's news, a timer) rebuilt the page under the user: a scrolled table
// went back to the top and text typed into a field that is saved only on a button was lost. Scrolled boxes are matched by screen, tag,
// class and order; a field by its id. A typed value is put back only when the page still shows the same default for that field and
// the render did not follow the user's own click (which may have used and cleared the field).
// Round 120 (I-424, reported many times on Windows and macOS): choosing an option in a dialog (exposure overlaps, sample overlap, download
// settings, rules) made the dialog jump up or down. The page behind it changes with the answer, so counting elements over the whole page gave
// the dialog's scroll position to the wrong box. A dialog now keeps its own scroll positions, counted inside the dialog only, and the
// control just clicked (else the first one in view) stays at the same place on the screen after the redraw.
function dlgRoot(r) { const m = r && r.querySelector('[aria-modal="true"]'); return m ? (m.closest('.modal-bg') || m) : null; }
function dlgLab(M) { const m = M.matches('[aria-modal="true"]') ? M : M.querySelector('[aria-modal="true"]'); return m ? (m.getAttribute('aria-label') || m.getAttribute('aria-labelledby') || '') : ''; }
function dlgSel(e) { const q = (v) => '"' + String(v).replace(/\\/g, '\\\\').replace(/"/g, '\\"') + '"';
  for (; e && e.getAttribute; e = e.parentElement) { if (e.id) return '[id=' + q(e.id) + ']'; const a = e.getAttribute('data-a'); if (a) { const v = e.getAttribute('data-v'); return '[data-a=' + q(a) + ']' + (v != null ? '[data-v=' + q(v) + ']' : ''); }
    const n = e.getAttribute('name'); if (n && /^(INPUT|SELECT|TEXTAREA)$/.test(e.tagName)) return '[name=' + q(n) + ']' + (e.type === 'radio' || e.type === 'checkbox' ? '[value=' + q(e.value) + ']' : ''); if (e.getAttribute('aria-modal') === 'true') return null; }
  return null; }
function dlgEach(M, f) { const seen = {}; [M].concat(Array.from(M.querySelectorAll('*'))).forEach((e) => { const key = (e.getAttribute('role') || '') + e.tagName + '.' + (e.className || ''); seen[key] = (seen[key] || 0) + 1; f(e, key + '#' + seen[key]); }); }
function dlgKeep(r) {
  const M = dlgRoot(r); if (!M) return null; const k = { lab: dlgLab(M), sc: {}, anc: null };
  dlgEach(M, (e, key) => { if (e.scrollTop > 0 || e.scrollLeft > 0) k.sc[key] = [e.scrollTop, e.scrollLeft]; });
  let el = S._lastActEl && Date.now() - (S._lastAct || 0) < 1500 && M.contains(S._lastActEl) ? S._lastActEl : null, sel = el ? dlgSel(el) : null;
  if (!sel) { const box = (M.querySelector('[aria-modal="true"]') || M).getBoundingClientRect(); el = Array.from(M.querySelectorAll('[data-a],[id],input[name],select[name]')).find((e) => { const b = e.getBoundingClientRect(); return b.height > 0 && b.top >= box.top; }); sel = el ? dlgSel(el) : null; }
  if (sel) { const t = M.querySelector(sel); if (t) k.anc = { sel: sel, top: t.getBoundingClientRect().top }; }
  return k;
}
function dlgRestore(r, k) {
  const M = dlgRoot(r); if (!k || !M || dlgLab(M) !== k.lab) return;
  dlgEach(M, (e, key) => { const v = k.sc[key]; if (v) { e.scrollTop = v[0]; e.scrollLeft = v[1]; } });
  if (!k.anc) return; let t = null; try { t = M.querySelector(k.anc.sel); } catch (x) { } if (!t) return;
  const d = t.getBoundingClientRect().top - k.anc.top; if (Math.abs(d) <= 1) return;
  for (let e = t.parentElement; e; e = e.parentElement) { if (e.scrollHeight > e.clientHeight + 1 && /(auto|scroll)/.test(getComputedStyle(e).overflowY)) { e.scrollTop += d; break; } if (e === M) break; }
}
// Round 138 (A-600): only text boxes got the focus back after a redraw. Somebody who works with the keyboard was sent to the top of the page by every
// press. Now every control that had the focus visibly (so never after a click) gets it back: by its own marks, and by its place among equal ones.
function focKey(r, a) {
  if (!a || !r.contains(a) || a === r || !a.matches || !a.matches(':focus-visible')) return null;
  const q = (v) => '"' + String(v).replace(/\\/g, '\\\\').replace(/"/g, '\\"') + '"', d = (n) => a.hasAttribute(n) ? '[' + n + '=' + q(a.getAttribute(n)) + ']' : '', t = a.tagName.toLowerCase();
  const full = t + d('id') + d('data-a') + d('data-v') + d('data-f') + d('data-k') + d('name') + (a.type === 'radio' || a.type === 'checkbox' ? d('value') : ''), wide = t + d('id') + d('data-a') + d('data-f') + d('name');
  return [full, wide].map((x) => ({ sel: x, i: Array.from(r.querySelectorAll(x)).indexOf(a), n: r.querySelectorAll(x).length }));
}
function focBack(r, k, M) {
  if (!k || focusId || (document.activeElement && r.contains(document.activeElement))) return;
  for (let j = 0; j < k.length; j++) { const l = Array.from(r.querySelectorAll(k[j].sel)), e = j === 0 && l.length === 1 ? l[0] : l.length === k[j].n ? l[k[j].i] : null; if (e && (!M || M.contains(e))) { e.focus({ preventScroll: true }); return; } }
}
function uiKeep(r) {
  const k = { screen: S._rScreen, y: window.scrollY || 0, sc: {}, inp: {}, act: null, dlg: dlgKeep(r) }, seen = {}, M = dlgRoot(r);
  // Round 119 (I-384): every element is counted, as uiRestore counts them; counting only the scrolled ones gave a dialog's scroll position to
  // another element after a redraw, so an open panel jumped to its top or bottom by itself
  r.querySelectorAll('*').forEach((e) => { if (M && M.contains(e)) return; const key = e.id ? '#' + e.id : e.tagName + '.' + (e.className || ''); seen[key] = (seen[key] || 0) + 1; if (e.scrollTop > 0 || e.scrollLeft > 0) k.sc[key + '#' + seen[key]] = [e.scrollTop, e.scrollLeft]; });
  r.querySelectorAll('input[id],textarea[id]').forEach((e) => { if (e.type === 'checkbox' || e.type === 'radio' || e.type === 'file') return; if (e.value !== e.defaultValue) k.inp[e.id] = [e.value, e.defaultValue]; });
  // Round 119 (I-253): an anchor card (the one just clicked, else the first one on screen) and its place on the screen; the page height
  // changes when the plotly figures are drawn again, so a fixed scrollY moved the clicked card far away ("Choose the runs")
  const cards = Array.from(r.querySelectorAll('section,figure')).filter((e) => !(M && M.contains(e))), ce = S._lastActEl && Date.now() - (S._lastAct || 0) < 1500 && r.contains(S._lastActEl) ? S._lastActEl.closest('section,figure') : null;
  const an = ce || cards.find((e) => e.getBoundingClientRect().bottom > 0);
  if (an) { const i = cards.indexOf(an); if (i >= 0) k.anc = { i: i, n: cards.length, top: an.getBoundingClientRect().top }; }
  const a = document.activeElement; if (a && a.id && r.contains(a) && /^(INPUT|TEXTAREA|SELECT)$/.test(a.tagName)) { k.act = a.id; try { k.sel = [a.selectionStart, a.selectionEnd]; } catch (x) { } } else k.foc = focKey(r, a);
  return k;
}
function uiRestore(r, k) {
  if (!k || k.screen !== S.screen) return;
  const seen = {}, M = dlgRoot(r);
  r.querySelectorAll('*').forEach((e) => { if (M && M.contains(e)) return; const key = e.id ? '#' + e.id : e.tagName + '.' + (e.className || ''), n = (seen[key] || 0) + 1, v = k.sc[key + '#' + n]; seen[key] = n; if (v) { e.scrollTop = v[0]; e.scrollLeft = v[1]; } });
  if (Date.now() - (S._lastAct || 0) > 600) Object.keys(k.inp).forEach((id) => { const e = document.getElementById(id), v = k.inp[id]; if (e && r.contains(e) && e.value === e.defaultValue && e.defaultValue === v[1]) e.value = v[0]; });
  if (k.y && Math.abs((window.scrollY || 0) - k.y) > 1) window.scrollTo(window.scrollX || 0, k.y);
  if (k.act && !focusId) { const e = document.getElementById(k.act); if (e && r.contains(e) && document.activeElement !== e) { e.focus({ preventScroll: true }); try { if (k.sel && k.sel[0] != null) e.setSelectionRange(k.sel[0], k.sel[1]); } catch (x) { } } }
  focBack(r, k.foc, M);
}
function uiAnchor(r, k) {
  if (!k || !k.anc || k.screen !== S.screen) return; const M = dlgRoot(r), cards = Array.from(r.querySelectorAll('section,figure')).filter((e) => !(M && M.contains(e))); if (cards.length !== k.anc.n) return;
  const e = cards[k.anc.i]; if (!e) return; const d = e.getBoundingClientRect().top - k.anc.top; if (Math.abs(d) > 1) window.scrollBy(0, d);
}
// Round 135 (A-430): the page is moved to its top BEFORE the shorter step is drawn. Drawn while scrolled down, the macOS window stayed white
// until the user scrolled. The second call undoes a shift by uiAnchor.
function renderTop() { window.scrollTo(0, 0); render(); window.scrollTo(0, 0); }
// Round 136 (A-487): the same fault within one step. When a redraw made the page shorter while its end was in view (a long power result replaced by
// a one-line message), the macOS window kept the old scroll position: an empty strip at the bottom, and a click landed about 70 points
// beside what was drawn. The page keeps its height during the redraw, is moved to its new end, and only then becomes shorter.
function heightHold(r) { return (window.scrollY || 0) > 0 ? Math.ceil(r.getBoundingClientRect().height) : 0; }
function heightFree(r, h) {
  if (!h) return; const m = r.querySelector('main'), e = m && m.lastElementChild;
  if (e) { const y = Math.max(0, Math.floor(e.getBoundingClientRect().bottom + window.scrollY + (parseFloat(getComputedStyle(m).paddingBottom) || 0) - window.innerHeight)); if (window.scrollY > y) window.scrollTo(window.scrollX || 0, y); }
  r.style.minHeight = '100vh';
}
function render() {
  if (S._quiet) return;   // Round 83: a parked study's news is being filed
  try { priorAuto(); } catch (e) { }   // Round 119 (I-336)
  if (PTR.down && Date.now() - PTR.at < 1500) { PTR.pending = true; return; }
  if (S.screen === 'data' && S.study) pendApply();   // I-46: datasets saved on a trip away from this study's Data step
  const c = C(), r = $root(); if (!r) return; const hold = heightHold(r);
  r.setAttribute('style', Object.keys(c).map((k) => '--' + k + ':' + c[k] + ';').join('') + 'display:flex;flex-wrap:wrap;min-height:100vh;background:var(--bg);color:var(--text);font-family:Inter,system-ui,-apple-system,"Segoe UI",sans-serif;font-size:14px;line-height:1.45'); if (hold) r.style.minHeight = hold + 'px';
  const detOpen = detState(r);   // Round 119 (I-229): the open or closed state of every <details> panel survives a render
  const keep = uiKeep(r);   // Round 119 (I-242): and the scroll positions and the text being typed
  r.innerHTML = gramCounts(noticeIn(view() + vDialog() + vRemove() + vHidden() + vProj() + vLost() + vFgPanel() + vVcfPanel()));   // Round 117 (I-49)
  detRestore(r, detOpen); uiRestore(r, keep); S._rScreen = S.screen;
  liveFollow();   // Round 80: keep the narration list where the user left it
  drawPly();   // Round 110: the interactive figures (plotly) are drawn into their boxes after every render
  uiAnchor(r, keep);   // Round 119 (I-253): after the figures have their height
  heightFree(r, hold);
  try { markBusy(r); } catch (e) { }   // Round 119 (I-391)
  markSelVar();   // Round 119 (I-143): the selected variant is highlighted in every table and figure that lists it
  const modal = r.querySelector('[aria-modal="true"]');
  // Round 119 (I-377, Windows tester 21 Dec): a dialog opened scrolled to its bottom (the OpenGWAS download settings showed the Download
  // button and hid the clumping and P settings above it), because focusing the main button scrolls a tall dialog to it. The focus no longer
  // scrolls, and a dialog that has just opened starts at its top.
  if (modal && !focusId) { const opening = !modalOpen; if (!modal.contains(document.activeElement)) { const f = modal.querySelector('[data-focus]') || modal.querySelector('.cta:not([disabled])') || modal.querySelector('button:not([disabled]),[href],input:not([disabled]),select:not([disabled]),textarea,[tabindex="0"]'); if (f) { f.focus({ preventScroll: true }); if (f.id === 'pj_name') f.setSelectionRange(f.value.length, f.value.length); } }
    if (opening) { const dl = modal.querySelector('[role="dialog"]') || modal; dl.scrollTop = 0; } modalOpen = true; }
  else if (!modal && modalOpen) { modalOpen = false; if (lastTrig) { const q = '[data-a="' + lastTrig.a + '"]' + (lastTrig.v ? '[data-v="' + String(lastTrig.v).replace(/"/g, '\\"') + '"]' : ''); const b = r.querySelector(q); if (b) b.focus({ preventScroll: true }); } }   // Round 119 (I-384): focus never scrolls the page
  if (focusId) { const e = document.getElementById(focusId); if (e) { e.focus({ preventScroll: true }); try { e.setSelectionRange(e.value.length, e.value.length); } catch (x) { } } }
  dlgRestore(r, keep.dlg);   // Round 120 (I-424): last, after the figures, the focus and the opening of a dialog
  // Round 126: the design is kept the moment it changes, not only when the step is left. draftSave was called from go() alone, so a
  // dataset ticked on the Data step, a method picked, or a prevalence typed was held in memory until the analyst moved on, and a
  // study closed while still on that step came back without it. The call is cheap: draftSave writes nothing when the choices are
  // unchanged (S._draftKey), when a run has already made its folders, or while the window is loading (S._quiet).
  if (S.screen === 'outliers' && typeof selRemember === 'function') selRemember();
  if (typeof draftSave === 'function') draftSave();
}
// Round 83: a study opens once per click, and the engine's answer moves the screen only if the analyst is still waiting for it. A late
// answer (clicks queued while the engine was busy) reloaded the study and jumped back to Results from wherever the analyst had gone.
function openStudy(name, to) { if (S._opening && S._opening.name === name) return; S._opening = { name: name, nav: S._nav || 0 }; send('study_open', { name: name, to: to });
  // Round 139 (A-602): a study with many pairs took ten seconds to open without a sign that anything was going on
  const w = S._opening; setTimeout(() => { if (S._opening !== w || w.nav !== (S._nav || 0)) return; S.notice = { kind: 'ok', opening: true, msg: 'Opening the study "' + name + '". A study with many pairs takes some seconds.' }; render(); }, 600); }
// Round 123 (I-507): new frequencies change the outcome or an exposure of a joint set, so the joint sets are prepared again (sets that still fit are reused)
function eafStale(pairs) { (pairs || []).forEach((p) => { if (p.med) p.medReady = false; else if (p.mv) p.mvReady = false; }); }
// Round 125 (I-515): a study that has not run yet keeps the datasets, the methods and the step it reached, so closing MR Studio
// halfway through setting one up loses nothing. A study with results keeps the design its run saved, so it is left alone here.
function expSave() { if (!S.study || S._quiet) return; send('export_save', { size: S.size || null, pub: S.pub || null, journal: S.journal || null, items: S.xsel || [] }); }
// Round 126: remembers the Instrument review ticks for the pair they belong to, so they survive leaving the screen. Kept in the window
// only, like the screen's own scroll position: an unfinished selection is not a decision, and the decision itself is already on disk.
function selRemember() {
  const p = typeof curPair === 'function' ? curPair() : null; if (!p) return;
  if (!S.selKeep) S.selKeep = {};
  S.selKeep[p.folder || p.ex + '|' + p.out] = (S.sel || []).slice();
}
function leftOut() {   // Round 117 (I-61): planned pairs whose data could not be prepared, for the package; Round 134 (A-377): also kept before the first run
  return (S.revFailed || []).map((p) => ({ ex: p.ex, out: p.out, rev: !!p.rev, revOf: p.revOf || null, mv: !!p.mv, med: p.med || (p.old ? true : null), old: !!p.old, pthr: p.pthr || null, exNames: p.exNames || null, exName: p.exName, outName: p.outName, why: String(p.revFail || '') }));
}
function draftSave() {
  if (!S.study || S._quiet || !(S.pairs || []).length) return;
  if ((S.pairs || []).some((p) => p.folder)) return;
  const ms = (S.methods || []).concat(S.steiger ? ['steiger'] : []).concat(S.loo ? ['loo'] : []);
  const d = S.pairs.map((p) => ({ ex: p.ex, out: p.out, rev: !!p.rev, revOf: p.revOf || null, mv: !!p.mv, med: p.med || null, exName: p.exName, outName: p.outName, exNames: p.exNames || null, pthr: p.pthr || null, methods: ms, params: S.params }));
  // Round 125: the population prevalence typed on the Methods step was held in memory only, so a study closed before its run asked
  // for it again, and the Steiger test stayed locked until it was typed a second time. It travels with the draft now.
  const pv = S.prev && Object.keys(S.prev).length ? S.prev : null;
  const lo = leftOut(), dt = S.detOff || [], key = JSON.stringify([d, S.maxStep || 0, pv, dt, lo]);   // Round 134 (A-245): a detector turned off before the first run stays off
  if (key === S._draftKey) return;   // the same choices are not written twice
  S._draftKey = key; send('draft_save', { name: S.study.name, design: d, step: Math.max(0, S.maxStep || 0), prev: pv, det_off: dt, det_none: !dt.length, left_out: lo, left_none: !lo.length });
}
function go(screen, internal) {
  if (S._quiet) return;
  const took = selTake(screen); screen = took[0];
  if (!internal) S._nav = (S._nav || 0) + 1;   // Round 119 (I-174): only the user's moves count; a preparation result that reenters its screen does not
  if (STEPS.some((s) => s[1] === screen)) S._stepScreen = screen;   // Round 97: the step to return to in a study that is still loaded
  if (screen === 'methods' && !internal) S.mord = null;   // Round 124 (I-512): a fresh order each time the step is opened
  if (screen === 'export' && S.study) send('annot_refresh', {});
  if (screen === 'results' && S.sample && S.study) send('sample_check', {});   // Round 119 (I-141): the installation check of the sample study
  if (screen === 'export' && !S.jpre) send('journal_presets');   // Round 119 (I-154)   // Round 119: fresh rescaled and observational sentences and deviations
  if (['library', 'import', 'settings'].indexOf(screen) < 0) { S.back = null; S.backKey = null; }   // I-46: the trip from the Data step ends on any other screen
  S.screen = screen; S.notice = took[1] ? { kind: 'err', msg: took[1] } : internal && S.notice && S.study && (S.notice.stay === S.study.name || S.notice.job_t || (screen === 'results' && S.notice.add === S.study.name)) ? S.notice : null; if (S.notice && S.notice.add && !S.facts && !S.factsBusy) { if ((S.pairs || []).length) { S.factsBusy = true; factsAsk(); } else S.notice = { kind: 'err', msg: 'The data of the pairs could not be prepared: ' + String((S.revErr || [])[0] || 'no pair can be used').replace(/[.]\s*$/, '') + '. Open the Check step to try again.' }; } const i = STEPS.findIndex((s) => s[1] === screen); if (i > S.maxStep) S.maxStep = i;
  if (typeof draftSave === 'function') draftSave();   // Round 125 (I-515): the choices of a study that has not run yet are kept as each step is left
  if (typeof selKeep === 'function') selKeep();
  const hold = !!(S.run && S.run.state !== 'done');   // Round 134 (A-336): no pair is prepared again, and none leaves the study, while the pairs are analysed
  // Round 72c: a bidirectional study prepares its reverse pairs first (OpenGWAS downloads of each trait in the other role)
  const unprepared = (S.pairs || []).filter((p) => p.rev && !p.revReady);
  if ((screen === 'methods' || screen === 'check') && !hold && unprepared.length && !S.revBusy) { S.revBusy = true; S.factsBusy = true; send('bidir_prepare', { pairs: unprepared.map((p) => p.revOf), rev_p: S.revp || '' }); window.scrollTo(0, 0); render(); return; }
  // Round 72c: multivariable pairs whose exposures are OpenGWAS downloads get their joint data prepared first (looked up on OpenGWAS)
  // Round 72c: a mediation study from OpenGWAS downloads prepares each mediator in both forms and its multivariable sets first
  const medp = (S.pairs || []).filter((p) => p.med && !p.medReady && isLib(p.med.x));
  if ((screen === 'methods' || screen === 'check') && !hold && medp.length && !S.medBusy) { const f = medp[0].med; S.medBusy = true; S.factsBusy = true; send('med_prepare', { x: f.x, ms: f.ms, y: f.y }); window.scrollTo(0, 0); render(); return; }
  const mvun = (S.pairs || []).filter((p) => p.mv && !p.med && !p.mvReady && [].concat(p.ex).every(isLib));
  if ((screen === 'methods' || screen === 'check') && !hold && mvun.length && !S.mvBusy && !S.revBusy) { S.mvBusy = true; S.factsBusy = true; send('mv_prepare', { sets: mvun.map((p) => [[].concat(p.ex), p.out]) }); window.scrollTo(0, 0); render(); return; }
  // Round 88: a two-sample study picks its outcomes once; an OpenGWAS outcome downloaded for another exposure is looked up again for this one
  const outun = outUnprepared();
  if ((screen === 'methods' || screen === 'check') && !hold && outun.length && !S.oprepBusy && !S.revBusy && !S.mvBusy && !S.medBusy) { S.oprepBusy = true; S.factsBusy = true; send('out_prepare', { pairs: outun.map((p) => [p.ex, p.out]) }); window.scrollTo(0, 0); render(); return; }
  if ((screen === 'methods' || screen === 'check') && !S.facts && !S.factsBusy && !S.revBusy && !S.mvBusy && !S.medBusy && !S.oprepBusy && S.pairs && S.pairs.length) { S.factsBusy = true; factsAsk(); }
  if (screen === 'settings') send('settings_info'); if (screen === 'home' || screen === 'studies') send('studies'); if (screen === 'library') send('library');
  window.scrollTo(0, 0); render();
}
const err = (m) => { S.notice = { kind: 'err', msg: m }; render(); };
// Round 72e: mediators: imported traits usable both ways, simulated traits, and OpenGWAS downloads in either role (exposure, or outcome
// looked up at another exposure's instruments); mediation_prepare() downloads the other form a mediator needs.
// I-46: datasets saved while the analyst is away from a study's Data step (a trip from the Data step, or from the sidebar Data library
// while the study is at its Data step) are remembered per study with their role, and selected in the column of that role when the
// study's Data step is shown again, by any route. Complete GWAS downloads are added when they finish.
function pendCtx() { return S.study && S.study.name && (S.back === 'data' || S._stepScreen === 'data') ? 's:' + S.study.name : null; }
// Kept in window storage, so they survive closing the app before the Data step is shown again.
function pendLoad() { if (!S.pend) { let o = {}; try { o = JSON.parse(localStorage.getItem('mrs_pending_data') || '{}') || {}; } catch (e) { o = {}; } S.pend = o.pend || {}; S.fgFor = Object.assign(o.fgFor || {}, S.fgFor || {}); } return S.pend; }
function pendSave() { try { localStorage.setItem('mrs_pending_data', JSON.stringify({ pend: S.pend || {}, fgFor: S.fgFor || {} })); } catch (e) { /* no window storage */ } }
// Round 134 (A-382): a dataset that was removed and saved again under the same name has other data. Each open study that uses it prepares, reads and checks its
// pairs again; before, a problem found in the earlier file blocked the run for ever, and the facts of the earlier file stayed on the screen
function dsRedo(trait) {
  const id = 'lib:' + trait, has = (p) => [].concat(p.ex, p.out, p.revOf || [], p.med ? [p.med.x, p.med.y].concat(p.med.ms || []) : []).indexOf(id) >= 0;
  const L = (S.pairs || []).filter(has); if (!L.length) return false;
  if (S.run && S.run.state !== 'done') { S.dsLate = (S.dsLate || []).concat([trait]); return false; }   // (A-387) done when the run has ended
  L.forEach((p) => { if (!p.folder) p.revReady = false; p.mvReady = p.medReady = p.outReady = false; }); prepAgain(true); return true;   // (A-385) an analysed reverse pair stays as it is, as in a study that is opened again
}
function dsNew(trait) {
  Object.keys(S.parked || {}).forEach((n) => inStudy(n, () => dsRedo(trait))); if (!S.study || !dsRedo(trait)) return;
  const nm = S.study.name, n = S.notice;   // (A-384) nothing else would ask for the pairs again while this step is open, and a message that waits for them would never change
  if (n && (n.val === nm || n.add === nm)) S.notice = { kind: 'ok', stay: nm, msg: 'A dataset of this study was saved again, so its pairs are read and checked again. Press the button again to go on.' };
  dsAsk();
}
function dsAsk() {   // Round 134 (A-389): the open Check or Methods step reads the pairs again, also after a run in which a dataset was saved; (A-392) the message about it stays
  if (S._quiet || !S.study) return; const nm = S.study.name;
  setTimeout(() => { if (!S.study || S.study.name !== nm || S.facts || !(S.screen === 'check' || S.screen === 'methods')) return; go(S.screen, true); }, 0);
}
function pendPush(k, trait, role, hint, full) { if (trait) dsNew(trait); if (!k || !trait) return; pendLoad(); const id = 'lib:' + trait;
  S.pend[k] = (S.pend[k] || []).filter((x) => x.id !== id).concat([{ id: id, name: trait, role: role || 'either', hint: hint || null, full: !!full }]); pendSave(); }
function pendAdd(trait, role, hint) { pendPush(pendCtx(), trait, role, hint, false); }
function pendApply() {
  S.back = null; S.backKey = null;
  if (!S.study) return; pendLoad();
  const k = 's:' + S.study.name, L = S.pend[k]; if (!L || !L.length) return; delete S.pend[k]; pendSave();
  if (!S.med) S.med = [];
  const med = S.kind === 'mediation', inEx = (id) => (S.cat.exposures || []).some((x) => x.id === id), inOut = (id) => (S.cat.outcomes || []).some((x) => x.id === id);
  const ok = (c, id) => c === 'ex' ? inEx(id) : c === 'out' ? inOut(id) : c === 'med' ? med && (inEx(id) || inOut(id)) : false;
  const added = { ex: [], out: [], med: [] }, notes = [];
  L.forEach((p) => {
    const h = p.hint === 'med' && !med ? null : p.hint;
    let c = p.role === 'exposure' ? (h === 'med' ? 'med' : 'ex') : p.role === 'outcome' ? (h === 'med' ? 'med' : 'out') : (h || (inEx(p.id) ? 'ex' : 'out'));
    if (!ok(c, p.id) && p.role !== 'exposure' && p.role !== 'outcome') c = ['ex', 'out', 'med'].find((x) => x !== c && ok(x, p.id)) || c;
    if (!ok(c, p.id)) { notes.push(p.name + ' is in your Data library, but this study cannot use it' + (p.role === 'exposure' ? ' as an exposure' : p.role === 'outcome' ? ' as an outcome' : '') + ' (see its card in the Data library).'); return; }
    if (S[c].indexOf(p.id) >= 0) return;
    if (c === 'med' && (S.ex.indexOf(p.id) >= 0 || S.out.indexOf(p.id) >= 0)) { notes.push(p.name + ' is already the exposure or the outcome, so it was not added to the mediators.'); return; }
    if (med && (c === 'ex' || c === 'out') && S[c].length) { notes.push(p.name + ' is listed under the ' + (c === 'ex' ? 'exposure' : 'outcome') + ', but this study already has one, so it was not selected.'); return; }
    S[c] = S[c].concat([p.id]); added[c].push(p.name);
  });
  const lab = { ex: med ? 'the exposure' : 'the exposures', out: med ? 'the outcome' : 'the outcomes', med: 'the mediators' };
  const said = ['ex', 'med', 'out'].filter((c) => added[c].length).map((c) => { const n = added[c]; return (n.length === 1 ? n[0] + ' was' : n.slice(0, -1).join(', ') + ' and ' + n[n.length - 1] + ' were') + ' added to ' + lab[c] + '.'; });
  const msg = said.concat(notes).join(' ');
  if (msg) S.notice = { kind: notes.length && !said.length ? 'err' : 'ok', msg: msg };
}
function medCandidates(ex, out) {
  const ok = (r) => S.ex.indexOf(r.id) < 0 && S.out.indexOf(r.id) < 0;
  const a = ex.filter((r) => ok(r) && (!isLib(r.id) || r.src === 'OpenGWAS' || S.cat.outcomes.some((o) => o.id === r.id)));
  const b = out.filter((r) => ok(r) && isLib(r.id) && r.src === 'OpenGWAS' && !a.some((x) => x.id === r.id));
  return a.concat(b);
}
// Round 119 (I-310): a pair's folder number is given when it first runs and never changes, but the saved list kept the order the pairs
// were picked in, so Results called P02 "Pair 1". The pairs are shown in folder order; pairs not run yet keep their order after them.
function pairsByFolder(L) { const n = (p) => { const m = /^P(\d+)_/.exec((p && p.folder) || ''); return m ? Number(m[1]) : Infinity; };
  return L.map((p, i) => [p, i]).sort((a, b) => (n(a[0]) - n(b[0])) || (a[1] - b[1])).map((x) => x[0]); }
// Round 134 (A-326, A-328): the pairs were built only by "Continue to check". A selection changed on the Data or Question step and left through the
// side bar was ignored without a word: Check, Methods and the run used the datasets chosen before. Every change of screen now passes selTake.
function selSig() { return JSON.stringify([S.kind, S.ex || [], S.out || [], S.kind === 'mediation' ? S.med || [] : [], S.kind === 'bidir' ? S.revp || '' : '']); }
function selStale() { return !!S.study && S.selSig != null && S.selSig !== selSig(); }
// Round 134 (A-332): a chosen dataset that was removed from the Data library stopped the building of the pairs, and with it every button of the Question step
function selLost() {
  const C = S.cat || {}, has = (l) => (l || []).map((r) => r.id), x = has(C.exposures), y = has(C.outcomes); if (!x.length && !y.length) return false;
  return (S.ex || []).some((id) => x.indexOf(id) < 0) || (S.out || []).some((id) => y.indexOf(id) < 0) || (S.kind === 'mediation' && (S.med || []).some((id) => x.indexOf(id) < 0 && y.indexOf(id) < 0));
}
function selBad() {
  if (selLost()) return 'A chosen dataset is not in the Data library any more, or cannot be used in this column. Choose another one.';
  { const k = selKinds(); if (k.imp && k.sim) return 'A simulated trait cannot be paired with an imported one. Choose only simulated traits, or only imported ones.'; }   // Round 134 (A-340)
  if (S.kind === 'mediation') { const bad = S.ex.length !== 1 ? 'Choose exactly one exposure.' : S.out.length !== 1 ? 'Choose exactly one outcome.' : !(S.med || []).length ? 'Choose at least one mediator.' : S.med.length > 5 ? 'Choose no more than five mediators.' : S.med.indexOf(S.ex[0]) >= 0 ? 'The exposure cannot also be a mediator.' : ''; if (bad) return bad; }
  if (S.kind === 'multi' && (S.ex.length < 2 || S.ex.length > 6)) return 'Multivariable MR needs two to six exposures. Choose ' + (S.ex.length < 2 ? 'at least one more.' : 'no more than six.');
  if (S.kind === 'bidir' && revpBad()) return 'The P threshold of the reverse direction must be a number between 1e-30 and 0.001, for example 5e-8. Leave it empty to use the threshold of the forward direction.';
  return S.ex.length && S.out.length ? '' : 'Choose at least one exposure and one outcome.';
}
function selWait() { return (S.run && S.run.state !== 'done') || orphanBusy() ? 'The analysis of the earlier selection is not finished. The new selection can be used when it has ended.' : ''; }
function selTake(screen) { const r = selTake0(screen); if (screen !== 'question') planSave(); return r; }
function selTake0(screen) {   // gives the screen to open and, when the selection cannot be used, the reason
  const step = screen === 'check' || screen === 'methods', from = S.screen === 'data' || S.screen === 'question';
  if (!selStale()) return [screen, ''];
  const bad = selBad() || selWait();
  if (bad) return step ? ['data', bad] : [screen, ''];
  if (step || (from && !(S.pairs || []).some((p) => p.folder))) { buildPairs(); return [step ? 'check' : screen, '']; }
  return [screen, ''];
}
// Round 134 (A-331): the lookups for the earlier pairs may still be on their way. Their answers were matched by position, so they were taken for the new
// pairs (the datasets of one mediator for another). Every set of pairs has a number now; an answer for another number is dropped.
function buildPairs() {
  pairsMake(); S.addKeep = false; S.selSig = selSig(); S.selGen = S._genN = (S._genN || 0) + 1;
  ['revBusy', 'mvBusy', 'medBusy', 'oprepBusy', 'factsBusy', 'validBusy'].forEach((k) => { S[k] = false; }); S.facts = null; S.valid = null; S.validAsked = false;
  if (S.run && S.run.state === 'done') S.run = null;   // Round 134 (A-335): the finished run belongs to the earlier pairs
}
// Round 134 (A-334): a selection that has no pairs yet was kept nowhere and was lost without a word when another study was opened or MR Studio closed.
function selNow() { return { kind: S.kind, ex: (S.ex || []).slice(), out: (S.out || []).slice(), med: (S.med || []).slice(), revp: S.revp || '' }; }
function selKeep() {
  if (!S.study || S._quiet) return;
  const L = S.pairs || [], on = selStale() || (Object.keys(S.payloads || {}).length > 0 && L.length > 0 && !L.some((p) => p.folder) && !(S.run && S.run.state !== 'done'));
  const v = on ? selNow() : null, key = JSON.stringify(v); if (key === (S._selKey || 'null')) return;
  S._selKey = key; send('sel_save', { name: S.study.name, sel: v });
}
function selBack(so) {   // the kept selection of the study that is opened
  S._selKey = 'null'; if (!so || Array.isArray(so) || !so.kind) return;
  S.kind = so.kind; S.ex = [].concat(so.ex || []); S.out = [].concat(so.out || []); S.med = [].concat(so.med || []); S.revp = so.revp || ''; S._selKey = JSON.stringify(selNow());
  if (selStale()) { S.methods = (S.methods || []).filter((id) => kindMethods().some((m) => m.id === id)); if (!S.methods.length) S.methods = defMethods(S.kind); }
}
// Round 134 (A-333): the study type is saved with the pairs that were made for it; only looking at another type on the Question step changed the saved plan
function planKind() { return (S.pairs || []).length && S.selSig != null ? JSON.parse(S.selSig)[0] : S.kind; }
function planSave() {
  if (!S.study) return; const kd = planKind(), k = JSON.stringify([kd, S.aim, S.prereg]);
  if (S.planSig != null && S.planSig !== k) send('plan_update', { aim: S.aim, prereg: S.prereg, kind: kd }); S.planSig = k;   // Round 134 (A-327): the aim, too, was kept only by the Continue button
}
function pairsMake() { S.pairs = []; S.mvoTyped = {}; S.revErr = []; S.revNote = []; S.revFailed = [];
  if (S.kind === 'mediation') {   // Round 57: total, exposure on each mediator, MVMR of exposure and each mediator, and all together
    const nmx = (id) => ((S.cat.exposures.concat(S.cat.outcomes)).find((r) => r.id === id) || {}).name || id, x = S.ex[0], y = S.out[0], ms = S.med.slice(), pt = null, base = { x: x, ms: ms, y: y };
    S.pairs.push({ ex: x, out: y, exName: nmx(x), outName: nmx(y), folder: null, pthr: pt, med: Object.assign({ role: 'total' }, base) });
    ms.forEach((m) => S.pairs.push({ ex: x, out: m, exName: nmx(x), outName: nmx(m), folder: null, pthr: pt, med: Object.assign({ role: 'xm', m: m }, base) }));
    ms.forEach((m) => S.pairs.push({ ex: [x, m], out: y, exName: nmx(x) + ' + ' + nmx(m), exNames: [nmx(x), nmx(m)], outName: nmx(y), folder: null, pthr: pt, mv: true, med: Object.assign({ role: 'direct', m: m }, base) }));
    if (ms.length > 1) S.pairs.push({ ex: [x].concat(ms), out: y, exName: [x].concat(ms).map(nmx).join(' + '), exNames: [x].concat(ms).map(nmx), outName: nmx(y), folder: null, pthr: pt, mv: true, med: Object.assign({ role: 'joint' }, base) });
    return; }
  if (S.kind === 'multi') { const names = S.ex.map((e) => (S.cat.exposures.find((x) => x.id === e) || {}).name || e);   // Round 50: one joint model per outcome
    S.out.forEach((o) => { const b = S.cat.outcomes.find((x) => x.id === o); S.pairs.push({ ex: S.ex.slice(), out: o, exName: names.join(' + '), exNames: names, outName: b.name, folder: null, pthr: null, mv: true }); }); return; } S.ex.forEach((e) => S.out.forEach((o) => { const a = S.cat.exposures.find((x) => x.id === e), b = S.cat.outcomes.find((x) => x.id === o); S.pairs.push({ ex: e, out: o, exName: a.name, outName: b.name, folder: null, pthr: null });
  if (S.kind === 'bidir') S.pairs.push({ ex: o, out: e, exName: b.name, outName: a.name, folder: null, pthr: null, rev: true, revOf: [e, o], revReady: !isLib(e) }); })); }   // Round 45: the reverse direction of every pair
// Round 134 (A-362, A-369, A-370): a run starts only after the values of its pairs were checked, because a BLOCK row stops it. A check that could not
// finish is repeated once; when it fails again the run may start, since the pair itself then names the reason
function valWait() {
  if (!S.study || !(S.pairs || []).length) return false;
  const bad = !!(S.valid && S.valid.msg && !S.valid.again);
  if (S.validBusy || !S.valid || bad) { if (!S.validBusy) { S.valAgain = bad; valAsk(); }
    S.notice = { kind: 'ok', val: S.study.name, msg: 'The data of the pairs are being checked first. This takes a few seconds, for a complete GWAS up to some minutes. Press the button again when this message changes.' }; render(); return true; }
  const stop = valRows('BLOCK')[0];
  if (stop && selStale()) { S.notice = { kind: 'err', msg: 'A problem in the data stops the run: ' + (stop.dataset ? stop.dataset + ': ' : '') + stop.found + (stop.action ? ' ' + stop.action : '') + ' Other datasets are chosen on the Data step now, so the Check step would show those.' }; render(); return true; }   // Round 134 (A-386): Check would take the new selection
  if (stop) { S.validOpen = true; go('check'); return true; }
  return false;
}
// Round 134 (A-369): in a study that was opened again no pair has been checked yet, so every added method counted as locked and was dropped without a word.
// Round 134 (A-378, A-379): the data of the analysed pairs are read where the user is. The way through Check took a changed selection of the Data step instead of
// these pairs, and the run from Methods no longer kept every method that a pair already has
function runAdded() {
  if (!notChecked() || otherRun() || orphanBusy()) { startRun(true); return; }
  const lib = (p) => [].concat(p.ex).every(isLib), raw = S.pairs.some((p) => !p.folder && ((p.rev && !p.revReady) || (p.med && !p.medReady && isLib(p.med.x)) || (p.mv && !p.med && !p.mvReady && lib(p)))) || outUnprepared().some((p) => !p.folder);
  if (raw && selStale()) { S.notice = { kind: 'err', msg: 'The methods are added, but some pairs of this study were never analysed and other datasets are chosen on the Data step now. Open Data, choose the datasets this study should have, and run the analysis from the Methods step.' }; render(); return; }
  if (raw) { S.addKeep = true; go('check'); S.notice = { kind: 'ok', msg: 'The methods are added. Some pairs of this study were never analysed, so their data are prepared and checked first. Then choose the Methods step and Run analysis there.' }; render(); return; }
  if (!S.factsBusy) { S.factsBusy = true; factsAsk(); }
  S.notice = { kind: 'ok', add: S.study.name, msg: 'The methods are added. The data of the pairs are read first. Press the button again when this message changes.' }; render();
}
function factsAsk() { send('facts', { pairs: S.pairs.map((p) => [p.ex, p.out, p.med || null]), pthr: S.pairs[0].pthr || null, params: S.params, kind: S.kind }); }
function addedDone() {   // Round 134 (A-378): the data were read for methods added on Results; the check of the values follows with the same message
  if (S._quiet || !(S.notice && S.study && S.notice.add === S.study.name)) return false;
  if (!S.facts.length) { S.notice = { kind: 'err', msg: 'The data of the pairs could not be read: ' + ((S.factErr || [])[0] || 'no pair can be used') + '. Open the Check step to see each pair.' }; return true; }
  if (valWait()) return true;
  S.notice = { kind: 'ok', msg: 'The data of the pairs are read. Press the button again to add the methods and run.' }; return true;
}
// Round 134 (A-370): a message that asked the user to wait for that check says when it has ended
function valDone(rows, msg, scale) {
  S.validBusy = false; S.valid = { rows: rows, msg: msg, scale: scale, again: !!S.valAgain };
  if (S.validMore) { valAsk(); return false; }   // Round 134 (A-381): asked for again while it ran, so this answer may be older than the data
  S.valAgain = false; if (S._quiet || !(S.notice && S.study && S.notice.val === S.study.name)) return false;   // Round 134 (A-376): the message of another study stays as it is
  S.notice = valRows('BLOCK').length ? { kind: 'err', msg: 'The data of the pairs were checked: one or more problems stop the run. They are listed on the Check step under Data validation.' }
    : msg ? { kind: 'err', msg: 'The check of the data could not finish: ' + msg + ' Press the button again to go on; a pair whose data cannot be used then says so.' }
    : { kind: 'ok', msg: 'The data of the pairs are checked. You can start the run now.' };
  return true;
}
function startRun(keep) {
  // Round 119 (I-390): every way of starting a run (Methods, Results' "run again") waits for a run of another study, and says so
  if (otherRun()) { S.notice = { kind: 'err', msg: 'The study "' + otherRun() + '" is running. One analysis runs at a time; start this one when it ends (a message appears). Meanwhile you can keep working on this study.' }; render(); return; }
  if (orphanBusy()) { go('run'); return; }
  if (S.pkgBusy) { S.notice = { kind: 'err', msg: 'The publication package of this study is being built from the saved results. Start the run when the package is ready.' }; render(); return; }   // Round 135 (A-438)
  if (valWait()) return;
  if (S.pkg && S.pkg.ok === false) S.pkg = null;   // Round 136 (A-485): the error of a package built from the earlier results
  S.run = { keep: !!keep, tStart: Date.now(), state: 'running', paused: false, i: 0, done: 0, total: S.pairs.length, results: [], log: [], times: [], failed: 0, t0: 0, pctMax: 0 };
  S.run.units = S.pairs.map((p, i) => 2 * Math.max(1, pairSpec(i).methods.length));   // Round 118 (I-101): fixed at the start
  // Round 135 (A-434): pairs that Check already left out; the Run screen names them so, and not as failed
  S.run.lo = S.pairs.map((p) => !!(S.facts && S.facts.length) && !S.facts.some((f) => f.ex_id + ' | ' + f.out_id === [].concat(p.ex).join('|') + ' | ' + p.out));
  send('run_begin', { det_off: S.detOff || [] });   // Round 72c: keeps the computer awake (Settings)
  (S.revFailed || []).forEach((p) => { p.folder = null; });   // Round 134 (A-397): this run takes them out of the study
  go('run'); runNext();
}
// Round 75f: the engine runs the queue of pairs by itself. The window only shows progress and sends Pause and Stop, so a run continues
// when the screen is locked or the window is hidden (macOS suspends a hidden window: the run stopped after pair 5 of test 3 when the
// screen locked, because the window used to ask for each next pair).
// Round 119 (I-285): a plan written on Publish records the methods each pair ran; pairSpec reads the Methods step, whose methods all count as
// locked until the data are checked in this session, so a study opened straight on Publish gave a plan with Leave-one-out only
function planSpec(i) {
  const s = pairSpec(i), p = S.pairs[i], pay = p && p.folder ? S.payloads[p.folder] : null, ran = ((pay && pay.methods_run) || []).filter((m) => m === 'steiger' || m === 'loo' || METHODS.some((x) => x.id === m && x.built));
  if (ran.length) s.methods = Array.from(new Set(ran.concat(s.methods.filter((m) => m !== 'loo' || ran.indexOf('loo') >= 0))));
  return s;
}
function pairSpec(i) {
  const p = S.pairs[i], f = (S.facts || []).find((x) => x.ex_id === p.ex && x.out_id === p.out), withSt = !p.mv && S.steiger && S.methods.indexOf('ivw_mre') >= 0 && steigerPair(f).ok, withLoo = !p.mv && S.loo && S.methods.indexOf('ivw_mre') >= 0 && !(f && usedCount(f) < 3);
  // Round 118 (I-75, I-76): a run that only adds methods (Add them and run again) keeps every method the pair already has, with its settings
  const had = S.run && S.run.keep ? pairRan(p) : [].concat(S.addKeep ? pairRan(p).filter((m) => S.methods.indexOf(m) >= 0) : []), ms = Array.from(new Set(had.concat(S.methods.filter((m) => METHODS.find((x) => x.id === m && x.built && !!x.mv === !!p.mv && methodState(x).st !== 'locked')))));
  // Round 125 (I-517): revOf travels with the pair, so the saved record can hold it
  // Round 125 (I-524): methods, params and med are on their own line. A comment put after revOf on the line below swallowed them,
  // pairSpec returned no methods, and startRun threw on methods.length, so Run analysis did nothing at all in build 104.
  return { i: i, ex: p.ex, out: p.out, rev: !!p.rev, revOf: p.revOf || null, pthr: p.pthr || null,
    methods: ms.concat(withSt ? ['steiger'] : []).concat(withLoo ? ['loo'] : []), params: S.params, med: p.med || null,
    prev: { x: prevOk(S.prev[p.ex]) ? S.prev[p.ex] : null, y: prevOk(S.prev[p.out]) ? S.prev[p.out] : null } };
}
function runMark(i, at) { const r = S.run, p = S.pairs[i]; if (!r || !p) return; r.t0 = Date.now(); r.mk = 0; r.mn = 0; r.ph = ''; r.m1t = 0; r.rk = 0; r.rn = 0; r.fk = 0; r.s1 = 0; r.busy = true; r.log.push((at || clock24(new Date())) + '  Pair ' + (i + 1) + ': starting ' + p.exName + ' → ' + p.outName); }
function runFinish() { const r = S.run; if (!r || r.state === 'done') return; r.state = 'done'; r.tEnd = Date.now(); if (!r.stopped && !r.failed) S.addKeep = false; { const L = S.dsLate || []; S.dsLate = null; if (L.map(dsRedo).some((x) => x)) dsAsk(); } liveEnd('run'); send('annot_refresh', {}); if (S.kind === 'bidir') send('bidir_cml', {}); if (S.kind === 'mediation') send('mediation', {}); render(); }
function runNext() {   // starts the queue (or continues it after Pause); the engine sends pair_done for each pair and run_queue_done at the end
  const r = S.run; if (!r || r.state === 'done') return;
  if (r.i >= r.total) { runFinish(); return; }
  if (r.paused) { render(); return; }
  runMark(r.i); render();
  const idx = []; for (let k = r.i; k < r.total; k++) idx.push(k);
  const ms = S.methods.concat(S.steiger ? ['steiger'] : []).concat(S.loo ? ['loo'] : []);   // Round 108: the whole design is kept with the study, so pairs not yet run come back after MR Studio is closed
  const so = selStale() ? selNow() : null; S._selKey = JSON.stringify(so);   // Round 134 (A-352): running the earlier pairs again keeps a changed selection
  send('run_all', { sel_open: so, pairs: idx.map(pairSpec), study: S.name || '', total: r.total, design: S.pairs.map((p) => ({ ex: p.ex, out: p.out, rev: !!p.rev, revOf: p.revOf || null, mv: !!p.mv, med: p.med || null, exName: p.exName, outName: p.outName, exNames: p.exNames || null, pthr: p.pthr || null, methods: ms, params: S.params })),
    left_out: leftOut() });
}
function impNext() {
  const I = S.imp;
  if (I.step === 2) {
    const miss = IMP_ROLES.filter((r) => r[2] && !I.mapping[r[0]] && !(r[0] === 'snp' && I.mapping.chr && I.mapping.pos)).map((r) => r[1]);
    if (!I.mapping.beta && !I.mapping.z) miss.push('Effect size (or a Z score)');
    if (I.mapping.beta && !I.mapping.se && !I.mapping.p) miss.push('Standard error (or the P value, to derive it)');
    if (miss.length) { S.notice = { kind: 'err', msg: 'Choose a column for: ' + miss.join(', ') + '.' }; render(); return; }
    if (I.facts.frq === 'none' && I.mapping.eaf) I.facts.frq = 'eaf';
    if (!I.mapping.beta && I.mapping.z) { I.facts.scale = 'z'; if (!I.facts.unit_kind) I.facts.unit_kind = 'sd'; }
    if (!I.facts.name) I.facts.name = I.head.name.replace(/\.(gz|tsv|csv|txt|xlsx|xls)+$/ig, '').replace(/\.(gz|tsv|csv|txt)+$/ig, '');
    S.notice = null; I.step = 3; renderTop();   // Round 121 (I-429): the next step is shown from its top
  } else if (I.step === 3) {
    if (!I.facts.name.trim()) { S.notice = { kind: 'err', msg: 'Give the trait a name.' }; render(); return; }
    if (I.facts.kind !== 'continuous' && I.facts.kind !== 'binary') { S.notice = { kind: 'err', msg: 'Choose the type of trait: continuous, or binary (cases and controls).' }; render(); return; }   // Round 101: no preset, a binary trait imported as continuous went unnoticed
    if (['sd', 'stated', 'logodds', 'none'].indexOf(I.facts.unit_kind) < 0) { S.notice = { kind: 'err', msg: 'Choose the unit of the effect sizes: SD of the trait, a stated unit, log odds, or not stated.' }; render(); return; }
    if (I.facts.unit_kind === 'stated' && !String(I.facts.unit || '').trim()) { S.notice = { kind: 'err', msg: 'Write the unit of the effect sizes, for example years or mmol/L.' }; render(); return; }
    ['n', 'ncase', 'ncontrol'].forEach((k) => { const q = numIn(I.facts[k], true); if (!isNaN(q)) I.facts[k] = String(q); });
    if (I.facts.n && !(Number(I.facts.n) > 0)) { S.notice = { kind: 'err', msg: 'Sample size must be a positive number, or empty.' }; render(); return; }
    if (I.facts.pmid && !/^[0-9]{1,9}$/.test(String(I.facts.pmid).replace(/^PMID:? */i, ''))) { S.notice = { kind: 'err', msg: 'The PubMed ID must be digits only (for example 30054458), or empty.' }; render(); return; }   // Round 109
    if (I.facts.kind === 'binary' && ['ncase', 'ncontrol'].some((k) => I.facts[k] && !(Number(I.facts[k]) >= 1 && Number.isInteger(Number(I.facts[k]))))) { S.notice = { kind: 'err', msg: 'Cases and controls must be whole numbers of 1 or more, or empty.' }; render(); return; }
    if (I.facts.independent === 'clump' && I.facts.role !== 'outcome') {
      const r2 = numIn(I.facts.clump_r2 == null ? 0.001 : I.facts.clump_r2), kb = numIn(I.facts.clump_kb == null ? 10000 : I.facts.clump_kb, true), pops = ['EUR', 'EAS', 'AFR', 'AMR', 'SAS'];
      const cp = numIn(I.facts.clump_p == null ? '5e-8' : I.facts.clump_p);   // Round 113: the instrument P-value threshold is set here, not on the Data screen
      if (!(cp > 0 && cp <= 1)) { S.notice = { kind: 'err', msg: 'The instrument P-value threshold must be between 0 and 1, for example 5e-8.' }; render(); return; }
      if (!(r2 > 0 && r2 < 1)) { S.notice = { kind: 'err', msg: 'The LD threshold r² must be between 0 and 1, for example 0.001.' }; render(); return; }
      if (!(kb >= 1 && kb <= 100000)) { S.notice = { kind: 'err', msg: 'The window must be between 1 and 100,000 kb, for example 10000.' }; render(); return; }
      if (!I.mapping.snp) { S.notice = { kind: 'err', msg: 'Clumping needs a column of rsIDs (for example rs12345). Choose it on the Columns step, or answer that the file is used as an outcome only.' }; render(); return; }
      if (!I.facts.clump_pop) I.facts.clump_pop = pops.indexOf(I.facts.ancestry) >= 0 ? I.facts.ancestry : '';
      if (!I.facts.clump_pop) { S.notice = { kind: 'err', msg: 'Choose the reference panel ancestry for clumping.' }; render(); return; }
      I.facts.clump_r2 = r2; I.facts.clump_kb = kb; I.facts.clump_p = cp;
    }
    if (I.facts.kind === 'binary' && !!I.facts.ncase !== !!I.facts.ncontrol) { S.notice = { kind: 'err', msg: 'Give both the number of cases and the number of controls, or leave both empty.' }; render(); return; }
    if (I.facts.ea_ok === 'swap' && I.facts.frq === 'eaf' && I.mapping.eaf && !I.facts.eaf_side) { S.notice = { kind: 'err', msg: 'You swapped the alleles, so say which allele the frequency column is for.' }; render(); return; }
    if (I.facts.ea_ok === 'swap') { if (I.facts.eaf_side) I.facts.eaf_side = I.facts.eaf_side === 'ea' ? 'oa' : 'ea'; const a = I.mapping.ea; I.mapping.ea = I.mapping.oa; I.mapping.oa = a; I.facts.ea_ok = 'yes'; }
    S.notice = null; I.step = 4; I.report = null; I.refused = false; renderTop(); send('import_check', { mapping: I.mapping, facts: I.facts });
  }
}
function onClick(e) {
  if (S.themeMenu && !e.target.closest('#theme_menu') && !e.target.closest('[data-a="theme_menu"]')) { S.themeMenu = false; render(); }
  const t = e.target.closest('[data-a]'); if (!t || t.disabled) return;
  if (t.style && t.style.pointerEvents === 'none') return;   // Round 136 (A-449): greyed buttons took the keyboard, so a second sensitivity run could be asked for while one was going on
  const a = t.getAttribute('data-a'), v = t.getAttribute('data-v');
  // Round 138 (A-597): Escape and a click beside a window are a click on its dark background, which has a data-a of its own. It was taken for
  // the button that had opened the window, so the keyboard focus was lost when the window closed.
  if (!t.closest('[aria-modal]') && !(t.classList && t.classList.contains('modal-bg'))) lastTrig = { a: a, v: v };
  switch (a) {
    case 'ld_pick': { const w = S.ldWant || ['EUR']; S.ldWant = w.indexOf(v) >= 0 ? w.filter((x) => x !== v) : w.concat([v]); render(); break; }
    case 'ld_download': { const pops = (S.ldWant || ['EUR']).filter((p) => !((S.ld || {}).installed || {})[p]); if (!pops.length) break; S.ld = Object.assign({}, S.ld, { job: { state: 'downloading', bytes: (S.ld || {}).partial_bytes || 0, pops: pops } }); render(); send('ld_download', { pops: pops }); break; }
    case 'ld_remove': if (!sure(a, v)) break; send('ld_remove', { pop: v }); break;
    case 'ld_unp_toggle': S.ldUnp = Object.assign({}, S.ldUnp, { open: !(S.ldUnp || {}).open }); e.preventDefault(); render(); break;
    case 'ld_find_unp': S.ldUnp = Object.assign({}, S.ldUnp, { busy: true, err: '' }); render(); send('ld_find_unpacked', {}); break;
    case 'ld_copy_found': { const x = ((S.ldUnp || {}).items || [])[Number(v)]; if (x && x.ok) ldCopy(x.path); break; }
    case 'ld_copy_path': { const el = document.getElementById('ld_unp_path'), p = el ? el.value.trim() : ''; if (!p) { S.ldUnp = Object.assign({}, S.ldUnp, { err: 'Paste the path of the .bed file (or its folder) first.' }); render(); break; } ldCopy(p); break; }
    case 'ld_own_toggle': S.ldFile = Object.assign({}, S.ldFile, { open: !(S.ldFile || {}).open }); e.preventDefault(); render(); break;
    case 'ld_find': S.ldFile = Object.assign({}, S.ldFile, { busy: true, err: '' }); render(); send('ld_find', {}); break;
    case 'ld_copy_url': { const done = (x) => { S.ldFile = Object.assign({}, S.ldFile, { copied: x }); render(); }; try { navigator.clipboard.writeText(LD_URL).then(() => done(true), () => done('no')); } catch (er) { done('no'); } break; }   // Round 134 (A-307): "Copied" was also shown when copying had failed
    case 'ld_use_found': { const x = ((S.ldFile || {}).items || [])[Number(v)]; if (x && x.ok) ldUseFile(x.path); break; }
    case 'ld_use_path': { const el = document.getElementById('ld_path'), p = el ? el.value.trim() : ''; if (!p) { S.ldFile = Object.assign({}, S.ldFile, { err: 'Paste the path of the downloaded 1kg.v3.tgz file first.' }); render(); break; } ldUseFile(p); break; }
    case 'theme': S.theme = v; S.themeMenu = false; send('set', { key: 'theme', value: v }); render(); break;
    case 'theme_menu': S.themeMenu = !S.themeMenu; render(); if (S.themeMenu) { const f = $root().querySelector('#theme_menu [aria-checked="true"]'); if (f) f.focus({ preventScroll: true }); } break;
    case 'theme_more': S.themeMenu = false; go('settings'); break;
    case 'intr_methods': S.dialog = null; go('methods'); break;   // Round 119 (I-345)
    case 'nav': if (v === 'home' || v === 'studies' || v === 'library' || v === 'settings') go(v); else if (STEPS.findIndex((s) => s[1] === v) <= S.maxStep) go(v); break;
    case 'new': if (studyPark()) S.lives = {}; S.newPj = S.screen === 'studies' && S.sp && S.sp !== '~' ? S.sp : ''; S.back = null; S.med = []; S.medRes = null; S.factsBusy = false; S.study = null; S.name = ''; S.aim = ''; S.ex = []; S.out = []; S.pairs = []; S.run = null; S.payloads = {}; S.sens = []; S.outl = {}; S.outlOld = {}; S.maxStep = 0; S.facts = null; S.pkg = null; S.pkgBusy = false; S.err = null; S.prereg = false; freshSettings(); go('question'); break;
    case 'open': case 'open_results': openStudy(v, a === 'open' ? 'auto' : 'results'); break;
    case 'sfilter': S.sf = v; render(); break;
    case 'lfilter': S.lr = v; render(); break;
    case 'pick': { const i = v.indexOf('|'), k = v.slice(0, i), id = v.slice(i + 1); if (S.pick[k][id]) delete S.pick[k][id]; else S.pick[k][id] = true; render(); break; }
    case 'pick_all': (v === 'studies' ? stShown().filter((x) => x.status !== 'RUNNING').map((x) => x.name) : libShown().map((r) => r.trait)).forEach((id) => { S.pick[v][id] = true; }); render(); break;
    case 'pick_none': S.pick[v] = {}; render(); break;
    case 'sp': S.sp = v; render(); break;
    case 'sq_clear': S.sq = ''; focusId = 'sq'; render(); focusId = null; break;
    case 'sf_clear': S.sq = ''; S.sf = 'all'; S.sk = 'all'; S.sx = ''; S.so = ''; S.sd = 'any'; render(); break;
    case 'rm_open': { const names = picked(v); if (!names.length) break; S.rm = { kind: v, names: names, items: null, mode: 'app', busy: false, err: null }; send('remove_preview', { kind: v, names: names }); render(); break; }
    case 'rm_mode': if (S.rm && !S.rm.busy) { S.rm.mode = v; render(); } break;
    case 'rm_cancel': S.rm = null; render(); break;
    case 'rm_bg': if (e.target === t && S.rm && !S.rm.busy) { S.rm = null; render(); } break;
    case 'rm_go': if (S.rm && !S.rm.busy) { S.rm.busy = true; S.rm.err = null; send('remove_items', { kind: S.rm.kind, names: S.rm.names, delete: S.rm.mode === 'trash' }); render(); } break;
    case 'hid_open': S.hid = { kind: v, items: null, studies: [], library: [] }; S.pick._hid = {}; send('hidden_list'); render(); break;
    case 'hid_close': S.hid = null; render(); break;
    case 'hid_bg': if (e.target === t) { S.hid = null; render(); } break;
    case 'hid_back': { const names = picked('_hid'); if (!names.length || !S.hid) break; S.pick._hid = {}; send('unhide_items', { kind: S.hid.kind, names: names }); break; }
    case 'pj_new': S.pj = { mode: 'new', name: '', err: null, move: [] }; render(); break;
    case 'pj_rename': S.pj = { mode: 'rename', old: v, name: v, err: null }; render(); break;
    case 'pj_cancel': S.pj = null; render(); break;
    case 'pj_bg': if (e.target === t) { S.pj = null; render(); } break;
    case 'pj_save': pjSave(); break;
    case 'pj_delete': { const n = S.studies.filter((x) => x.project === v).length;
      S.dialog = n ? { title: 'The project "' + v + '" is not empty', body: 'It holds ' + plural(n, 'study', 'studies') + '. Move ' + (n === 1 ? 'it' : 'them') + ' to another project, or remove ' + (n === 1 ? 'it' : 'them') + ', then delete the project.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] } :
        { title: 'Delete the project "' + v + '"?', body: 'The empty project folder goes to the ' + binName() + '. No study is affected.', danger: true, buttons: [{ label: 'Cancel', a: 'dialog_close' }, { label: 'Delete project', a: 'pj_delete_yes', v: v, primary: true, danger: true }] }; render(); break; }
    case 'pj_delete_yes': S.dialog = null; send('project_delete', { name: v }); render(); break;
    case 'study_folder': send('study_folder', { name: v }); break;
    case 'dismiss': S.notice = null; render(); break;
    case 'job_retry': { const n = S.notice || {}; if (!n.job) break; if (n.sid != null && n.sid !== sidNow()) { S.notice = { kind: 'ok', msg: 'After this task had started, the datasets or settings were changed or another study was opened, so it is not repeated here. The Check step prepares the pairs of the open study.' }; render(); break; } jobBusy(n.job_t, true); S.notice = null; send('job_retry', { job: n.job }); render(); break; }   // Round 119 (I-225)
    case 'setup_done': send('set', { key: 'setup_done', value: true }); go('home'); break;
    case 'setup_go': S.setupStep = Number(v) || 1; renderTop(); break;   // Round 119 (I-348): the four setup steps
    case 'setup_sample': send('set', { key: 'setup_done', value: true }); go('home'); S.createNav = S._nav || 0; send('sample_create', {}); break;
    case 'setup_new': send('set', { key: 'setup_done', value: true }); go('home'); setTimeout(() => { const b = $root().querySelector('[data-a="new"]'); if (b) b.click(); }, 0); break;
    case 'kind': S.kind = v; selKeep(); if (v === 'mediation') { S.methods = defMethods(v); S.med = S.med || []; render(); break; }
      // Round 70c: only the methods of the new kind stay selected; if none is left, the kind's default set
      S.methods = S.methods.filter((id) => kindMethods().some((m) => m.id === id && m.built));
      if (!S.methods.length) S.methods = defMethods(v); render(); break;
    case 'prereg': S.prereg = !S.prereg; render(); break;
    case 'an_save': annotPairSave(Number(v)); break;   // Round 119 (I-150, I-153)
    case 'an_ex': S.anEx = S.anEx || {}; S.anEx[v] = !S.anEx[v]; S.anOpen = S.anOpen || {}; S.anOpen[v] = true; render(); break;   // Round 119 (I-266): example values as placeholders only
    case 'vg_tog': { const [k, g] = vgSplit(v); const st = S.vg[k]; st.open[g] = !((st._auto || {})[g] ?? st.open[g]); render(); break; }   // Round 119 (I-128)
    case 'vg_pick': { const [k, id] = vgSplit(v); S.vg[k].sel[id] = !S.vg[k].sel[id]; render(); break; }
    case 'vg_all': { const [k, g] = vgSplit(v); const st = S.vg[k], gr = (S.vgDefs || {})[k], ids = gr && gr[g] ? gr[g].ids : []; const on = !ids.every((id) => st.sel[id]); ids.forEach((id) => { st.sel[id] = on; }); render(); break; }
    case 'vg_more': { const st = S.vg[v]; if (st) { st.lim = (st.lim || 100) + 100; render(); } break; }   // Round 119 (I-325)
    case 'vg_sort': { const [k, c] = vgSplit(v); const st = S.vg[k]; if (st.sort === c) st.dir = -st.dir; else { st.sort = c; st.dir = -1; } render(); break; }
    case 'an_dev': { const d = ((S.notes || {}).devs || [])[Number(v)], e = document.getElementById('an_dv_' + v); if (d && e) send('annot_save', { what: 'devs', key: d.item, value: e.value.trim() || null }); break; }   // Round 119 (I-148)
    case 'an_prot': send('protocol_write', { pairs: S.pairs.map((p, i) => planSpec(i)) }); break;
    case 'an_bh': send('annot_save', { what: 'mt', value: { bh: !!(document.getElementById('an_bh') || {}).checked } }); break;   // Round 119 (I-136)
    case 'q_next': S.name = (document.getElementById('nm') || { value: S.name }).value; S.aim = (document.getElementById('aim') || { value: S.aim }).value; S.err = null;
      if (S.study) go('data'); else { if (!S.name.trim()) { S.err = 'Give the study a name.'; render(); break; } S.createNav = S._nav || 0; send('study_create', { name: S.name, aim: S.aim, prereg: S.prereg, kind: S.kind, project: S.newPj || '' }); } break;
    case 'pick_ex': case 'pick_out': case 'pick_med': { if (!S.med) S.med = []; S.selGone = null; S.notice = null; const k = a.slice(5), cur = S[k]; S[k] = cur.indexOf(v) >= 0 ? cur.filter((x) => x !== v) : cur.concat([v]); selKeep(); render(); break; }
    case 'pop': S.pop = v; render(); break;
    case 'find_online': S.back = 'data'; S.backKey = v || null; S.ogw.q = S.q.trim(); go('library'); if (S.ogw.q && S.ogw.token.set) ogwSearch(); break;   // Round 58: search online from the study and return
    case 'imp_from_data': S.back = 'data'; S.imp = impNew(); S.imp.fromKey = v; if (v === 'out') S.imp.facts.role = 'outcome'; else if (v === 'med') S.imp.facts.role = 'either'; go('import'); break;   // Round 89
    case 'back_data': { if (S.imp && S.imp.saved) S.imp = null; go('data'); break; }   // I-46: what was saved on the trip is selected by pendApply, whatever the way back
    case 'd_next': { const bad = selBad() || selWait(); if (bad) { S.notice = { kind: 'err', msg: bad }; render(); break; } buildPairs(); go('check'); break; }
    case 'mfilter': S.mfilter = v; S.mord = null; render(); break;   // Round 124 (I-512)
    case 'select_all': S.detOff = []; S.methods = kindMethods().filter((m) => m.built && methodState(m).st !== 'locked').map((m) => m.id); if (S.kind !== 'multi') { S.steiger = true; S.loo = true; } draftSave(); render(); break;   // Round 80: a full test without ticking every card
    case 'pick_method': S.methods = S.methods.indexOf(v) >= 0 ? S.methods.filter((x) => x !== v) : S.methods.concat([v]); if (DET_IDS.indexOf(v) >= 0) S.detOff = S.methods.indexOf(v) >= 0 ? (S.detOff || []).filter((x) => x !== v) : (S.detOff || []).concat([v]); draftSave(); render(); break;   // Round 125 (I-515): each tick is kept with the study
    case 'chk_inst': case 'chk_save': { const g = (id, k) => { const el = document.getElementById(id); if (!el) return String(chkOpts()[k]); const q = numIn(el.value, id === 'chk_kb'); return isNaN(q) ? el.value.trim() : String(q); }; const o = { maf_min: g('chk_maf', 'maf_min'), mv_r2: g('chk_r2', 'mv_r2'), mv_kb: g('chk_kb', 'mv_kb'), mv_inst: a === 'chk_inst' ? v : (S.chkDraft && S.chkDraft.mv_inst) || chkOpts().mv_inst }; S.chkDraft = o; if (a === 'chk_inst') { S.chkMsg = ''; render(); break; } if (Object.keys(o).some((k) => k !== 'mv_inst' && (o[k] === '' || !isFinite(Number(o[k]))))) { S.chkMsg = 'Type a number in every field.'; render(); break; } chkSend(o); break; }   // Round 121 (I-428, I-430)
    case 'chk_reset': S.chkDraft = null; chkSend(Object.assign({}, CHK_DEF)); break;
    case 'power': { const P = S.pw || {}, g = (id) => { const el = document.getElementById(id); return el ? el.value.trim() : ''; }; const nv = (z) => { const q = numIn(z); return z === '' || isNaN(q) ? z : String(q); }; P.effect = nv(g('pw_eff')); P.bols = nv(g('pw_bols')); P.alpha = nv(g('pw_alpha') || '0.05'); P.target = nv(g('pw_target') || '0.8'); P.i = Number(g('pw_i') || P.i || 0);
      const ok = (S.facts || []).filter((x) => !x.simulated && !(x.ledger && x.ledger.mv)), x = ok[Math.min(P.i, ok.length - 1)]; if (!x) break; const pr = S.pairs.find((p) => p.exName === x.exposure && p.outName === x.outcome) || {};
      // Round 119 (I-312): an empty effect box is not sent (its grey example looked like a value); the box says what to enter
      if (!P.effect) { P.msg = x.scale === 'log_or' ? 'Enter the odds ratio per SD of the exposure to detect first, for example 1.2.' : 'Enter the effect to detect first (SD of the outcome per SD of the exposure), for example 0.1.'; P.res = null; S.pw = P; render(); break; }
      if (P.bols && isNaN(numIn(P.bols))) { P.msg = 'The observational estimate must be a number, or empty.'; P.res = null; S.pw = P; render(); break; }   // Round 134 (A-280): it was left out without a word
      P.busy = true; P.msg = ''; P.res = null; render(); send('power', { ex: x.ex_id, out: x.out_id, effect: P.effect, bols: P.bols, alpha: P.alpha, target: P.target, pthr: pr.pthr || null }); break; }   // Round 109
    case 'preset': {   // the core set a two-sample MR paper reports: IVW, then estimators that each rest on a different pleiotropy assumption
      const set = presetSet(S.kind);   // Round 109: the five methods most MR papers report; Round 117 (I-52): one list for the button and its text
      S.methods = set.filter((id) => { const m = METHODS.find((x) => x.id === id); return m && m.built && methodState(m).st !== 'locked'; });
      if (S.kind !== 'multi') { S.steiger = true; S.loo = true; } render(); break; }
    case 'customise': e.stopPropagation(); S.custom = v; render(); break;
    case 'custom_close': S.custom = null; if (S.facts) send('feas', { params: S.params, kind: S.kind }); render(); break;
    case 'custom_close_bg': if (e.target === t) { S.custom = null; if (S.facts) send('feas', { params: S.params, kind: S.kind }); render(); } break;
    case 'feas_why': e.stopPropagation(); S.why = v; render(); break;
    case 'why_close': S.why = null; render(); break;
    case 'why_close_bg': if (e.target === t) { S.why = null; render(); } break;
    case 'param_set': { const kv = v.split('|'), sch = schOf(kv[0]); if (sch) { S.params[kv[0]] = sch.type === 'enum' ? kv[1] : Number(kv[1]); render(); } break; }
    case 'param_reset': { S.params[v] = schOf(v).default; render(); break; }
    case 'steiger_toggle': e.stopPropagation(); S.steiger = !S.steiger; render(); break;
    case 'loo_toggle': e.stopPropagation(); S.loo = !S.loo; render(); break;
    case 'c_next': if (!mvoReady()) { S.mvoOpen = true; render(); break; } if (valRows('BLOCK').length) { S.validOpen = true; render(); break; }   // Round 116: every pair of exposures answered, nothing blocked by the validation
      S.maxStep = Math.max(S.maxStep, 3); go('methods'); break;
    case 'scale_tick': if (!v) break; S.scaleTick = S.scaleTick || {}; S.scaleTick[v] = !S.scaleTick[v]; render(); break;   // Round 119 (I-291 tick)
    case 'scale_conv': case 'scale_undo': if (!v || S.scaleBusy) break; if (a === 'scale_conv' && !(S.scaleTick || {})[v]) break; S.scaleBusy = v; S.scaleMsg = ''; send('scale_convert', { id: v, undo: a === 'scale_undo', confirmed: a === 'scale_conv' }); if (S.scaleTick) delete S.scaleTick[v]; render(); break;   // Round 119 (I-291, option 3)
    case 'scale_counts': { if (!v || S.scaleBusy) break; const V = scaleManualVals(v); if (!V.ok) break; S.scaleBusy = v; S.scaleMsg = ''; send('scale_counts', { id: v, ncase: V.a, ncontrol: V.b, source: V.s }); render(); break; }   // Round 119 (I-294)
    case 'val_open': S.validOpen = true; render(); break;
    case 'pal_open': S.palOpen = true; render(); break;   // Round 119 (I-127B)
    case 'pal_close': S.palOpen = false; render(); break;
    case 'pal_close_bg': if (e.target === t) { S.palOpen = false; render(); } break;
    case 'val_close': S.validOpen = false; render(); break;
    case 'val_close_bg': if (e.target === t) { S.validOpen = false; render(); } break;
    case 'mvo_goto': S.mvoOpen = true; if (!S.mvoAsked) mvoAsk(); go('check'); break;   // Round 116 (I-33)
    case 'mvo_open': S.mvoOpen = true; if (!S.mvoAsked) mvoAsk(); render(); break;
    case 'mvo_close': mvoDone(); break;
    case 'mvo_close_bg': if (e.target === t) mvoDone(); break;
    case 'mvo_known': { const pr = mvoPairs().find((x) => x.k === v); if (!pr) break; const ri = document.getElementById('mvo_r_' + v), rn = document.getElementById('mvo_rn_' + v), r = numIn(ri ? ri.value : '');   // Round 134 (A-282): an empty box was saved as r = 0
      if (!(isFinite(r) && Math.abs(r) < 1)) { S.mvoMsg = Object.assign({}, S.mvoMsg || {}, { [v]: 'Type the correlation as a number between -1 and 1.' }); mvoKeep(v, { x: ri ? ri.value : '', note: rn ? rn.value : '' }); render(); break; }
      mvoKeep(v, null); if (S.mvoMsg) delete S.mvoMsg[v]; send('mv_overlap_save', { items: [{ a: pr.a, b: pr.b, answer: 'known', r: r, r_note: rn ? rn.value : '', note: S.mvoNote || '' }], pairs: mvoPairs().map((x) => [x.a, x.b]) }); break; }   // Round 118 (I-98)
    case 'mvo_conf_ok': { const c = S.mvoConf, pr = c && mvoPairs().find((x) => x.k === c.k), el = document.getElementById('mvo_cn'), nt = el ? el.value.trim() : ''; if (!pr) break; if (!nt) { S.mvoErr = 'Say why this answer differs from the Check step.'; render(); break; }
      S.mvoConf = null; S.mvov[c.k] = Object.assign({}, S.mvov[c.k] || {}, { answer: c.ans }); render(); if (c.ans !== 'known') send('mv_overlap_save', { items: [{ a: pr.a, b: pr.b, answer: c.ans, note: nt }], pairs: mvoPairs().map((x) => [x.a, x.b]) }); else S.mvoNote = nt; break; }
    case 'mvo_conf_no': S.mvoConf = null; render(); break;
    case 'mvo_ans': { const i = v.lastIndexOf('|'), k = v.slice(0, i), ans = v.slice(i + 1), pr = mvoPairs().find((x) => x.k === k); if (!pr) break;
      { const pv = (S.mvprior || {})[k]; if ((pv === 'some' && ans === 'none') || (pv === 'none' && ['some', 'zero', 'known'].indexOf(ans) >= 0)) { S.mvoConf = { k: k, ans: ans, prior: pv }; render(); break; } } S.mvov = S.mvov || {}; S.mvov[k] = Object.assign({}, S.mvov[k] || {}, { answer: ans }); mvoKeep(k, null); if (S.mvoTried) delete S.mvoTried[k]; if (S.mvoMsg) delete S.mvoMsg[k];   // Round 118 (I-106): a different answer needs a note
      render(); if (ans !== 'known') send('mv_overlap_save', { items: [{ a: pr.a, b: pr.b, answer: ans }], pairs: mvoPairs().map((x) => [x.a, x.b]) }); break; }   // a known value is saved with its number
    case 'mvo_calc': { const pr = mvoPairs().find((x) => x.k === v); if (!pr || S.mvoBusy) break; if (S.mvoMsg) delete S.mvoMsg[v]; S.mvoBusy = v; render(); const acc = (S.mvoAcc || {})[v]; send('mv_corr', Object.assign({ a: pr.a, b: pr.b, pairs: mvoPairs().map((x) => [x.a, x.b]) }, acc && acc.ok ? { accept: { pop: acc.pop, ok: true } } : {})); break; }
    case 'mvo_pop': { const i = v.lastIndexOf('|'), k = v.slice(0, i); S.mvoAcc = S.mvoAcc || {}; S.mvoAcc[k] = { pop: v.slice(i + 1), ok: false }; render(); break; }   // Round 116 (I-41); Round 136 (A-450): a new panel asks for the acceptance again, as everywhere else
    case 'mvo_acc': { S.mvoAcc = S.mvoAcc || {}; S.mvoAcc[v] = Object.assign({ pop: 'EUR' }, S.mvoAcc[v], { ok: !(S.mvoAcc[v] || {}).ok }); render(); break; }
    case 'mvo_dl': { let tr = v; Object.keys(S.mvfull || {}).forEach((k) => (S.mvfull[k].need || []).forEach((n) => { if (n.id === v) tr = n.trait || n.name || v; })); S.mvoOpen = false; fgOpen(v, tr); break; }
    case 'go_settings': go('settings'); break;   // Round 78
    case 'rev_retry': { const F = (S.revFailed || []).filter((p) => !p.old); if (!F.length) break; F.forEach((p) => { if (p.rev) p.revReady = false; if (p.mv && !p.med) p.mvReady = false; if (p.med) p.medReady = false; delete p.revFail; }); S.pairs = S.pairs.concat(F); S.revFailed = S.revFailed.filter((p) => p.old); S.revErr = []; prepAgain(true); go('check'); break; }
    case 'm_next': if (otherRun()) { render(); break; } if (orphanBusy()) { go('run'); break; } if (valWait()) break;
      if (S.facts && !mvoReady()) { S.mvoOpen = true; go('check'); S.notice = { kind: 'err', msg: 'Answer the sample overlap question for every pair of exposures on the Check screen first.' }; render(); break; }   // Round 116 (I-2)
      if (S.kind === 'mediation' && (S.methods.indexOf('ivw_mre') < 0 || S.methods.indexOf('mvivw') < 0)) { S.notice = { kind: 'err', msg: 'Mediation needs IVW (for the total effect and the effect on each mediator) and MVMR-IVW (for the direct effects). Select both.' }; render(); break; } startRun(); break;
    case 'to_check': go('check'); break;
    case 'eaf_panel': if (!v || S.eafBusy) break; S.eafBusy = v; send('eaf_fill_panel', { trait: v }); render(); break;
    case 'ovl_open': S.ovl = { items: (S.facts || []).map((x) => { const o = S.overlap[ovKey(x)] || {}; return { ex: x.ex_id, out: x.out_id, name: x.exposure + ' and ' + x.outcome, answer: o.answer || '', pct: o.pct != null ? String(o.pct) : '', note: o.note || '' }; }) }; render(); break;
    case 'ovl_ans': { const kv = v.split('|'), it = S.ovl && S.ovl.items[Number(kv[0])]; if (it) { it.answer = kv[1]; render(); } break; }
    case 'ovl_close': S.ovl = null; render(); break;
    case 'ovl_close_bg': if (e.target === t) { S.ovl = null; render(); } break;
    case 'ovl_save': { const items = S.ovl.items.filter((it) => it.answer); if (!items.length) { S.ovl = null; render(); break; } send('overlap_save', { items: items.map((it) => ({ ex: it.ex, out: it.out, answer: it.answer, pct: it.answer === 'some' && String(it.pct).trim() !== '' ? numIn(it.pct) : null, note: it.note })) }); break; }
    case 'run_toggle': S.run.paused = !S.run.paused; send('run_pause', { on: S.run.paused }); if (!S.run.paused && S.run.i < S.run.total) runMark(S.run.i); render(); break;
    case 'run_stop': S.dialog = { title: 'Stop the analysis?', body: 'Pairs that are already saved stay saved. The pair being calculated right now finishes first. The remaining pairs are not run and are not kept in the study: to run them later, pick their traits again on the Data step.', danger: true, buttons: [{ label: 'Keep running', a: 'dialog_close' }, { label: 'Stop and keep results', a: 'run_stop_yes', primary: true, danger: true }] }; render(); break;
    case 'run_stop_yes': S.dialog = null; S.run.stopped = true; send('run_stop', {}); if (S.run.paused) runFinish(); else render(); break;
    case 'dialog_close': S.dialog = null; render(); break;
    case 'dialog_bg': if (e.target === t) { S.dialog = null; render(); } break;
    case 'reload': location.reload(); break;
    case 'open_rstudio': send('open_rstudio', { folder: v }); break;
    case 'open_script': S.dialog = null; send('open_script', { folder: v }); render(); break;
    case 'compare': { const pr = curPair(); S.cmp = null; S.cmpBusy = v; render(); send('compare_default', { folder: v, ex: pr.ex, out: pr.out, pthr: pr.pthr || null, methods: pr.methods || S.methods }); break; }
    case 'compare_close': S.cmp = null; render(); break;
    case 'to_results': S.rp = 0; go('results'); break;
    case 'rpair': S.rp = Number(v); render(); break;
    case 'to_export': go('export'); break;
    case 'imp_new': S.imp = impNew(); go('import'); break;
    case 'mvc_choose': { const f = document.getElementById('mvcovfile'); if (f) { f.value = ''; f.click(); } break; }
    case 'mvc_cancel': S.mvc = null; render(); break;
    case 'mvc_none': S.notice = { kind: 'err', msg: 'Choose a different column for each exposure first.' }; render(); break;
    case 'mvc_compute': S.mvc.busy = true; S.notice = null; render(); send('mvcov_compute', { ex: S.ex, cols: S.mvc.cols }); break;
    case 'mvc_clear': send('mvcov_clear', { ex: S.ex }); break;
    case 'imp_sheet': if (S.imp && S.imp.head && v !== S.imp.head.sheet) { S.imp.busy = true; send('import_sheet', { sheet: v }); render(); } break;   // Round 77
    case 'imp_choose': { const f = document.getElementById('impfile'); if (f) { f.value = ''; f.click(); } break; }
    case 'imp_done': S.imp = null; go('library'); send('library'); break;
    case 'imp_back': S.imp.step = Math.max(1, S.imp.step - 1); S.imp.report = null; renderTop(); break;
    case 'imp_fact': { const k = t.getAttribute('data-k'); if (k === 'ukb') S.imp.facts.ukb = v === 'yes'; else S.imp.facts[k] = v; render(); break; }
    case 'imp_apply_tmpl': { const tm = S.imp.tmpl; S.imp.mapping = Object.assign({}, tm.mapping); Object.keys(S.imp.conf).forEach((k) => { S.imp.conf[k] = S.imp.mapping[k] ? 'high' : undefined; S.imp.why[k] = 'From your template'; }); S.imp.facts = Object.assign({}, S.imp.facts, tm.facts, { name: S.imp.facts.name }); render(); break; }
    case 'imp_next': impNext(); break;
    case 'imp_tmpl_toggle': S.imp.saveTmpl = !S.imp.saveTmpl; render(); break;
    case 'imp_save': { const I = S.imp; I.saving = true; render(); const m = Object.assign({}, I.mapping), f = Object.assign({}, I.facts); send('import_save', { mapping: m, facts: f, template: I.saveTmpl ? I.tmplName : '' }); break; }
    case 'library_folder': send('library_folder'); break;
    case 'tmpl_delete': S.dialog = { title: 'Remove this template?', body: 'The template "' + v + '" is deleted. Datasets you imported with it are not affected.', danger: true, buttons: [{ label: 'Keep it', a: 'dialog_close' }, { label: 'Remove', a: 'tmpl_delete_yes', v: v, primary: true, danger: true }] }; render(); break;
    case 'tmpl_delete_yes': S.dialog = null; send('template_delete', { name: v }); render(); break;
    // Round 126: the ticks of the Instrument review screen are remembered for the pair while the window is open, so that leaving the
    // screen to look at the data or the methods and coming back does not throw away a selection made variant by variant. The adopted
    // set was already written to disk (ui_state "outliers", field chosen); this is the unfinished selection, which was not kept at all.
    case 'to_outliers': { const p = curPair(); S.inst = null; S.sel = (S.selKeep || {})[p.folder || p.ex + '|' + p.out] || []; go('outliers'); send('instruments', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null }); break; }
    case 'back_results': go('results'); break;
    case 'sel_var': S.selWhy = !S.selWhy || !S.sel.length ? 'chosen by you' : /edited by you$|^chosen by you$/.test(S.selWhy) ? S.selWhy : S.selWhy + ', then edited by you'; S.sel = S.sel.indexOf(v) >= 0 ? S.sel.filter((x) => x !== v) : S.sel.concat([v]); render(); break;
    case 'sel_top': S.selWhy = 'the strongest instrument'; if (S.inst && S.inst.length) { const t0 = S.inst.slice().sort((a, b) => b.share - a.share)[0]; S.sel = [t0.id]; render(); } break;
    case 'sel_clear': S.selWhy = null; S.sel = []; selRemember(); render(); break;
    case 'det_on': S.detOn = S.detOn || {}; S.detOn[v] = S.detOn[v] === false; render(); break;   // Round 75g
    case 'sel_agree': { const pay = curPay(); if (!pay || !S.inst) break; const A = detAgreeSets(pay), j = Number(v), ids = Object.keys(A.cnt).filter((x) => A.cnt[x].length >= j); if (sameSet(S.sel, ids)) { S.sel = []; S.selWhy = null; render(); break; } S.sel = ids; S.selWhy = j === 1 ? 'flagged by any of: ' + A.use.map((d) => d[1]).join(', ') : 'flagged by ' + (j === A.use.length ? 'all of' : j + ' or more of') + ': ' + A.use.map((d) => d[1]).join(', '); render(); break; }   // Round 119 (I-343): a second click clears
    case 'sel_flag': { const pay = curPay(), inf = pay && detInfo(pay, v), ids = inf && S.inst ? inf.ids.filter((x) => S.inst.some((r) => r.id === x)) : []; if (ids.length && sameSet(S.sel, ids)) { S.sel = []; S.selWhy = null; render(); break; } S.selWhy = 'flagged by ' + ((DETECTORS.find((d) => d[0] === v) || [])[1] || v); if (inf && S.inst) { S.sel = inf.ids.filter((x) => S.inst.some((r) => r.id === x)); render(); } break; }
    case 'fig_go': { const el = document.querySelector('[data-fig="' + (window.CSS && CSS.escape ? CSS.escape(v) : v) + '"]'); if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' }); break; }   // Round 119 (I-332)
    case 'pair_figs': { const p = curPair(); if (!p) break; S.figs = S.figs || {}; S._figN = (S._figN || 0) + 1; S.figs[p.folder] = { busy: true, since: Date.now(), seq: S._figN }; render(); send('pair_figs', { folder: p.folder, have_plotly: !!window.Plotly, seq: S._figN }); break; }   // Round 109; Round 110: plotly.js is sent once
    case 'run_palcmp': { const p = curPair(); S.sensBusy = 'palcmp'; render(); send('run_harm', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, actions: [1, 3], methods: sensMethods(p), params: S.params }); break; }   // Round 119 (I-127C)
    case 'run_palcut': { const p = curPair(), c0 = (document.getElementById('pal_cut') || {}).value || '0.42', c = isNaN(numIn(c0)) ? c0 : String(numIn(c0)), nf = !!(document.getElementById('pal_nf') || {}).checked; S.palOpt = { cut: c, nofreq: nf ? 'forward' : 'drop' }; const cv = Number(c); if (!(cv >= 0.3 && cv <= 0.49)) { S.notice = { kind: 'err', msg: 'The cut-off for ambiguous palindromic variants must be between 0.30 and 0.49.' }; render(); break; } S.sensBusy = 'palcut'; render(); send('run_harm', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, pal: { cut: cv, nofreq: S.palOpt.nofreq }, methods: sensMethods(p), params: S.params }); break; }   // Round 119 (I-127E)
    case 'run_harm': { const p = curPair(); S.sensBusy = 'harm' + Number(v); render(); send('run_harm', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, action: Number(v), methods: sensMethods(p), params: S.params }); break; }   // Round 109
    case 'run_ties': { const p = curPair(); S.sensBusy = 'ties'; render(); send('run_ties', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, methods: sensMethods(p), params: S.params }); break; }
    case 'scr_run': case 'scr_refresh': { const C = (S.scrCtx || {})[v]; if (!C) break; const O = scrOpt(v); S.scrBusy = v; S.notice = null; render();   // Round 119 (I-118)
      send('screen_run', { key: v, folder: C.pair.folder || null, ex: C.pair.ex, out: C.pair.out, ids: C.pair.folder ? null : C.ids, settings: { query: O.query, items: O.items, catalogues: O.catalogues, p_mode: O.p_mode, p: O.p, proxies: { on: O.proxies.on, pop: O.proxies.pop, r2: O.proxies.r2 }, build: O.build, sources: O.sources, refresh: a === 'scr_refresh' } }); break; }
    case 'scr_save': { const O = scrOpt(v), X = (S.scrRes || {})[v]; if (!X) break; const nm = String(O.draft.name || '').trim(); if (!nm) { S.notice = { kind: 'err', msg: 'Give the choice a name, for example "drop cognition-related".' }; render(); break; }
      const ch = { name: nm, traits: Object.keys(O.tick.traits).filter((x) => O.tick.traits[x]), categories: Object.keys(O.tick.cats).filter((x) => O.tick.cats[x]), p: X.res.p_used, proxies: O.draft.proxies, variants: vgSelected('scr_' + v) };
      const all = (X.choices || []).map((c) => ({ name: c.name, traits: c.traits, categories: c.categories, catalogues: c.catalogues, p: c.p, proxies: c.proxies, variants: c.variants })).filter((c) => c.name !== nm).concat([ch]);
      O.draft = { name: '', proxies: true }; O.tick = { traits: {}, cats: {} }; if (S.vg && S.vg['scr_' + v]) S.vg['scr_' + v].sel = {}; send('screen_choices', { key: v, choices: all }); break; }
    case 'scr_del': { const i = String(v).lastIndexOf('|'), k = String(v).slice(0, i), n = Number(String(v).slice(i + 1)), X = (S.scrRes || {})[k]; if (!X || !sure(a, v)) break; send('screen_choices', { key: k, choices: (X.choices || []).filter((c, j) => j !== n).map((c) => ({ name: c.name, traits: c.traits, categories: c.categories, catalogues: c.catalogues, p: c.p, proxies: c.proxies, variants: c.variants })) }); break; }
    case 'scr_cmp': { const C = (S.scrCtx || {})[v], X = (S.scrRes || {})[v]; if (!C || !X || !C.pair.folder) break; const p = C.pair;
      S.scrQueue = (X.choices || []).filter((c) => [].concat(c.drop || []).length).map((c) => ({ folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: [].concat(c.drop), kind: 'screen', choice: c.name, why: 'dropped by the instrument screen: ' + c.name, methods: sensMethods(p), params: S.params }));
      if (!S.scrQueue.length) { S.notice = { kind: 'err', msg: 'No saved choice drops a variant.' }; render(); break; } S.sensBusy = 'screen'; render(); send('run_sens', S.scrQueue.shift()); break; }
    case 'scr_filt': { const O = scrOpt(v); send('screen_filters', { key: v, batches: [O.fbatch || 'all'] }); break; }   // Round 119 (I-131)
    case 'ldlink_set': { const el = document.getElementById('ldtok'), tk = el ? el.value.trim() : ''; if (el) el.value = ''; send('ldlink_token', { token: tk }); break; }
    case 'locus_go': { const f = (S.facts || []).filter((x) => x.manh_svg)[+v]; if (!f) break; const sel = document.querySelector('[data-locus="' + v + '"]'); const id = sel ? sel.value : (f.variant_ids || [])[0]; S.locusPick = Object.assign(S.locusPick || {}, { [v]: id }); send('locus_view', { ex: f.ex_id, out: f.out_id, id: id, pos: (f.variant_pos || {})[id] || '' }); break; }   // Round 119 (I-134); I-319: with the position the Manhattan draws
    case 'pop_closest': S.popBusy = true; render(); send('pop_closest', {}); break;   // Round 119 (I-130)
    case 'genes_lookup': { S.genesBusy = true; const k = S.genesAsk = (S.genesAsk || 0) + 1; render(); send('genes_lookup', {});   // Round 119 (I-140)
      // Round 119 (I-260): a lookup that sends nothing back within 3 minutes ends with a message (it waited for ever in build 80)
      setTimeout(() => { if (S.genesBusy && S.genesAsk === k) { S.genesBusy = false; S.notice = { kind: 'err', msg: 'The nearest-gene lookup did not answer within 3 minutes. Try again; if it fails again, the activity log says why.', job: '', job_t: 'genes_lookup' }; render(); } }, 180000); break; }
    case 'run_proxy': { const p = curPair(), pay = curPay(), ids = (((p || {}).ledger || {}).proxies || []).map((z) => z.id).filter((id) => ((pay || {}).variants || []).some((v) => v.keep && v.id === id)); if (!ids.length) break; S.sensBusy = 'proxy'; render(); send('run_sens', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: ids, kind: 'proxy', why: 'found through an outcome proxy', methods: sensMethods(p), params: S.params }); break; }   // Round 119 (I-116, L2)
    case 'run_eaf': { const p = curPair(), ids = eafFlagged(p); if (!ids.length) break; S.sensBusy = 'eaf'; render(); send('run_sens', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: ids, kind: 'eaf', methods: sensMethods(p), params: S.params }); break; }   // Round 34
    case 'ldsc_run': { const pr = S.pairs[S.rp], val = (id) => { const e = document.getElementById(id); return e && e.value.trim() ? numIn(e.value) : null; }, pv = [val('ldsc_prev_x'), val('ldsc_prev_y')];
      if (pv.some((x) => x !== null && !(x > 0 && x < 1))) { S.notice = { kind: 'err', msg: 'A population prevalence must be a share between 0 and 1, for example 0.05 for 5 percent, or empty.' }; render(); break; }   // Round 134 (A-280): another value was left out without a word
      const acc = ldrefState('ldsc', pr, S.ldsc[pr.folder]).accept; S.ldsc[pr.folder] = Object.assign({}, S.ldsc[pr.folder], { rows: [], msg: '', busy: true }); render(); send('ldsc', { folder: pr.folder, prev: pv, accept: acc }); break; }
    case 'ldsc_fetch': send('ldsc_fetch', {}); break;
    case 'cause_start': { const pr = S.pairs[S.rp]; S.cause[pr.folder] = Object.assign({}, S.cause[pr.folder], { msg: '', job: { state: 'running', time: nowStamp() } }); render(); send('cause_start', { folder: pr.folder, accept: ldrefState('cause', pr, S.cause[pr.folder]).accept }); break; }
    case 'mrapss_start': { const pr = S.pairs[S.rp]; S.apss[pr.folder] = Object.assign({}, S.apss[pr.folder], { msg: '', job: { state: 'running', time: nowStamp() } }); render(); send('mrapss_start', { folder: pr.folder, accept: ldrefState('mrapss', pr, S.apss[pr.folder]).accept }); break; }
    case 'mrlap_start': { const pr = S.pairs[S.rp]; S.mrlap[pr.folder] = Object.assign({}, S.mrlap[pr.folder], { msg: '', job: { state: 'running', time: nowStamp() } }); render(); send('mrlap_start', { folder: pr.folder, accept: ldrefState('mrlap', pr, S.mrlap[pr.folder]).accept }); break; }
    case 'lhcmr_start': case 'lhcmr_fetch': { const pr = S.pairs[S.rp]; send(a, { folder: pr.folder, workers: (S.lhcW || {})[pr.folder] }); break; }
    case 'lhcmr_workers': { const pr = S.pairs[S.rp]; S.lhcW = S.lhcW || {}; S.lhcW[pr.folder] = Number(v); render(); break; }
    case 'lhcmr_recheck': { const pr = S.pairs[S.rp]; send('lhcmr_get', { folder: pr.folder }); break; }
    case 'ldsc_compute': { const pr = S.pairs[S.rp]; send('ldsc_compute', { folder: pr && pr.folder, pop: v || undefined }); break; }
    case 'ldref_pop': { const i = v.lastIndexOf('|'), k = v.slice(0, i); S.ldacc = S.ldacc || {}; S.ldacc[k] = { pop: v.slice(i + 1), ok: false }; render(); break; }   // Round 81: a new panel asks for the acceptance again
    case 'ldref_ok': { S.ldacc = S.ldacc || {}; const c = S.ldacc[v] || {}; S.ldacc[v] = Object.assign({}, c, { ok: !c.ok }); render(); break; }
    case 'to_pair': { const k = S.pairs.findIndex((p) => p.folder === v); if (k >= 0) { S.rp = k; renderTop(); } break; }
    case 'cmp_open': S.cmpOpen = Object.assign({}, S.cmpOpen || {}, { [v]: !(S.cmpOpen || {})[v] }); render(); break;   // Round 118 (I-73)
    case 'run_outliers': { const p = curPair(); S.outBusy = true; S.sensBusy = 'outliers'; render(); send('run_outliers', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, params: S.params }); break; }
    case 'out_lookup': { const p = curPair(); S.lkBusy = true; render(); send('outlier_lookup', { folder: p.folder, ex: p.ex, out: p.out }); break; }
    case 'out_choose': { const p = curPair(); send('outlier_choose', { folder: p.folder, set: v }); break; }
    case 'scroll_mvrev': { const el = document.getElementById('mvrev'); if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' }); else { S.dialog = { title: 'The variant review is not on this screen', body: 'The table of each variant\'s contribution to the heterogeneity belongs to the results of the multivariable pair. Open that pair on Results; the table is below its estimates.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; render(); } break; }   // Round 118 (I-105): never a silent click
    case 'mv_tick': { const p = curPair(); S.mvsel = S.mvsel || {}; const L = S.mvsel[p.folder] = S.mvsel[p.folder] || []; const k = L.indexOf(v); if (k >= 0) L.splice(k, 1); else L.push(v); render(); break; }   // Round 75c
    case 'mv_pick': { const p = curPair(), R = (S.mvrev || {})[p.folder]; if (!R) break; S.mvsel = S.mvsel || {};
      S.mvsel[p.folder] = v === 'lasso' ? [].concat(R.lasso || []) : v === 'top' ? (R.rows || []).filter((r) => r.share >= 0.03).map((r) => r.variant_id) : []; S.mvWhy = v; render(); break; }
    case 'mv_all': S.mvAll = !S.mvAll; render(); break;
    case 'mv_cmp_m': break;
    case 'mv_sens': { const p = curPair(), R = (S.mvrev || {})[p.folder]; if (!R) break;   // Round 72e: MVMR sensitivity analyses; Round 75c: the ticked variants
      const rem = [].concat((S.mvsel || {})[p.folder] || []); if (!rem.length) break;
      const same = (a2, b2) => a2.length === b2.length && a2.every((x) => b2.indexOf(x) >= 0);
      const why = same(rem, R.lasso || []) ? 'flagged by MVMR-Lasso' : same(rem, (R.rows || []).filter((r) => r.share >= 0.03).map((r) => r.variant_id)) ? 'contributing 3% or more of Q' : 'chosen by you';
      S.sensBusy = 'mvsens'; render(); send('run_sens', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: rem, why: why,
        methods: [].concat(pairRan(p).length ? pairRan(p) : S.methods).filter((m) => METHODS.find((x) => x.id === m && x.built && x.mv)), params: S.params }); break; }
    case 'add_detectors': { const add = DETECTORS.map((d) => d[0]).filter((id) => S.methods.indexOf(id) < 0 && METHODS.some((m) => m.id === id && m.built)); S.methods = Array.from(new Set(S.methods.concat(pairRan(curPair())).concat(add))); runAdded(); break; }
    case 'restore_methods': { const e = earlierOf(curPay()); if (!e) break; S.methods = Array.from(new Set(S.methods.concat(pairRan(curPair())).concat(e.dropped.filter((id) => METHODS.some((m) => m.id === id && m.built))))); runAdded(); break; }   // Round 118 (I-76)   // Round 91
    case 'run_sens': { const p = curPair(); S.sensBusy = 'sens'; render(); send('run_sens', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: S.sel, why: S.selWhy || 'chosen by you', methods: sensMethods(p), params: S.params }); break; }
    case 'build_package': S.pkgBusy = true; S.pkg = null; S.pkgSteps = pkgSteps(S.xsel.filter((x) => (EXPORT_ITEMS.find((d) => d[0] === x) || [])[4])); liveOpen('publish'); render(); send('build_package', { items: S.xsel.filter((x) => (EXPORT_ITEMS.find((d) => d[0] === x) || [])[4]), width_mm: widthMm(), pub: S.pub, journal: S.journal || null }); break;
    case 'sample_study': S.createNav = S._nav || 0; send('sample_create', {}); break;   // Round 119 (I-141); I-174: the screen count when asked, see study_created
    case 'open_guide': S.notice = { kind: 'ok', msg: 'Opening the user guide in your browser (the first time, the offline copy is prepared; a few seconds).' }; render(); send('open_guide', { step: STEPS.some((s) => s[1] === v) ? v : '' }); break;   // Round 119 (I-142): the step's section of the offline guide
    case 'open_package': if (S.pkg && S.pkg.folder) send('open_package', { folder: S.pkg.folder }); break;
    case 'xpick': S.xsel = S.xsel.indexOf(v) >= 0 ? S.xsel.filter((x) => x !== v) : S.xsel.concat([v]); expSave(); render(); break;
    // Round 125: the export choices are the study's own and were held in memory only, so they were lost on close and the next
    // study opened in the same session inherited them.
    case 'size': S.size = v; expSave(); render(); break;
    case 'pub': S.pub = S.pub === v ? null : v; expSave(); render(); break;
    case 'jpick': { S.journal = S.journal === v ? null : v; const jp = (S.jpre || []).find((p) => p.name === S.journal); if (jp && jp.family && PUB[jp.family]) S.pub = jp.family; expSave(); render(); break; }   // Round 119 (I-154)
    case 'jp_new': S.jpEdit = { orig: '', name: '', style: 'vancouver', abstract_words: '', main_words: '', display_items: '', dpi: '', width_mm: '', tiff: false, family: '' }; render(); break;
    case 'jp_edit': { const p = (S.jpre || []).find((x) => x.name === v); if (p) S.jpEdit = { orig: p.user ? p.name : '', name: p.name, style: p.style, abstract_words: p.abstract_words || '', main_words: p.main_words || '', display_items: p.display_items || '', dpi: p.dpi || '', width_mm: p.width_mm || '', tiff: (p.formats || []).indexOf('TIFF') >= 0, family: p.family || '', formats: p.formats || [], note: p.note || '', source: p.source || '', checked: p.checked || '' }; render(); break; }
    case 'jp_cancel': S.jpEdit = null; S.jpErr = ''; render(); break;
    case 'jp_save': case 'jp_del': { const e = S.jpEdit; if (!e || (a === 'jp_del' && !sure(a, e.orig))) break; const own = (S.jpre || []).filter((p) => p.user && p.name !== e.orig);
      if (a === 'jp_save') { if (!e.name.trim()) { S.jpErr = 'Give the preset a name.'; render(); break; }
        const nw = ['abstract_words', 'main_words', 'display_items', 'dpi', 'width_mm'].filter((k) => { if (String(e[k] || '').trim() === '') return false; const q = numIn(e[k], true); if (!(Number.isInteger(q) && q > 0)) return true; e[k] = String(q); return false; });   // Round 134 (A-286): 82.5 mm became 82, and a number that could not be read became "not set"
        if (nw.length) { S.jpErr = 'The limits of a journal are whole numbers above 0, or empty. Nothing was saved.'; render(); break; }
        const bad = (k, lo, hi) => String(e[k] || '').trim() !== '' && !(Number(e[k]) >= lo && Number(e[k]) <= hi);   // Round 134 (A-085): the engine changed a value outside the range without a word
        if (bad('width_mm', 75, 250)) { S.jpErr = 'The figure width must be from 75 to 250 mm, or empty. Nothing was saved.'; render(); break; }
        if (bad('dpi', 72, 600)) { S.jpErr = 'The figure dpi must be from 72 to 600, or empty. Nothing was saved.'; render(); break; } const fm = (e.formats || []).filter((f) => f !== 'TIFF').concat(e.tiff ? ['TIFF'] : []);
        S.jpRename = S.journal === e.orig && e.orig ? [e.orig, e.name.trim()] : null; own.push({ name: e.name.trim(), style: e.style, abstract_words: e.abstract_words, main_words: e.main_words, display_items: e.display_items, dpi: e.dpi, width_mm: e.width_mm, formats: fm, family: e.family, note: e.note || '', source: e.source || '', checked: e.checked || '' }); }
      send('journal_presets_save', { presets: own }); break; }
    case 'folder': send('open_folder'); break;
    case 'toggle': { const nv = !S.settings[v]; S.settings[v] = nv; send('set', { key: v, value: nv }); render(); break; }
    case 'folder_edit': S.editFolder = true; S.folderErr = null; focusId = 'folder'; render(); focusId = null; break;
    case 'folder_cancel': S.editFolder = false; S.folderErr = null; render(); break;
    case 'folder_pick': send('folder_pick', { start: (document.getElementById('folder') || {}).value || S.root }); break;
    case 'folder_save': S.folderTyped = (document.getElementById('folder') || {}).value || ''; send('set', { key: 'studies_root', value: S.folderTyped }); break;
    case 'ogw_tok_save': { const el = document.getElementById('ogw_tok'); const v = el ? el.value : ''; if (el) el.value = ''; if (!v.trim()) { S.ogw.tokMsg = { ok: false, text: 'Paste the token first.' }; render(); break; } const rm = document.getElementById('ogw_remember'); send('ogw_token_save', { token: v, remember: !!(rm && rm.checked) }); break; }
    case 'ogw_tok_remember': send('ogw_token_remember', { on: v === '1' }); break;   // Round 118 (I-96)
    case 'ogw_tok_clear': send('ogw_token_clear'); break;
    case 'ogw_tok_test': S.ogw.tokBusy = true; S.ogw.tokMsg = null; render(); send('ogw_token_test'); break;
    case 'ogw_cat_update': if (!S.ogw.busyCat) { S.ogw.busyCat = true; S.notice = null; render(); send('ogw_catalogue_update'); } break;
    case 'ogw_mr': S.ogw.mr = !S.ogw.mr; render(); ogwSearch(); break;
    case 'ogw_use_ex': case 'ogw_use_out': { const row = (S.ogw.res || []).find((x) => x.id === v); if (!row) break; const ex = a === 'ogw_use_ex'; const exps = libNewest((S.lib || []).filter(instrLib));
      S.ogw.panel = { role: ex ? 'exposure' : 'outcome', row: row, p: '5e-8', r2: '0.001', kb: '10000', pop: row.pop || 'EUR', exposure: exps.length ? (studyExposure(exps) || exps[0].trait) : '', proxies: true, rsq: '0.8', maf: '0.42', name: '', msg: '', where: 'server_live', snps: '', lsrc: '', query: S.ogw.q, typed: S.ogw.typed || '', via: S.ogw.via || '' }; render(); break; }
    case 'imp_tsug': if (S.imp && S.imp.facts) { S.imp.facts.source_trait = v; S.imp.tsug = null; render(); } break;   // Round 119 (I-132)
    case 'newer_find': { const r = ((S.newer || {}).rows || []).find((x) => x.key === v); if (!r) break; S.back = null; S.ogw.q = r.new_id; go('library'); if (S.ogw.token.set) ogwSearch(); break; }   // Round 119 (I-156)
    case 'newer_dismiss': send('newer_dismiss', { key: v }); break;
    case 'newer_study': { const r = ((S.newer || {}).rows || []).find((x) => x.key === v); if (!r || !r.new_lib) break; S.newerMsg = null; send('newer_study', { study: r.study, old_lib: r.lib, new_lib: r.new_lib }); break; }
    case 'selvar_clear': S.selVar = null; render(); break;   // Round 119 (I-143)
    case 'selvar': selVar(v); break;
    case 'verify_upload': { const f = document.getElementById('verifyfile'); if (f) { f.value = ''; f.click(); } break; }   // Round 119 (I-145): lab server
    case 'verify_browse': { const pe = document.getElementById('verify_path'); S.ver = S.ver || {}; S.ver.path = pe ? pe.value : ''; send('folder_pick', { start: S.ver.path || '', purpose: 'verify' }); break; }   // Round 119 (I-149)
    case 'verify_go': { const pe = document.getElementById('verify_path'), V = S.ver = S.ver || {}; V.path = pe ? pe.value.trim() : ''; if (!V.path) { V.res = { msg: 'Choose a package folder or a .zip file first.' }; render(); break; } V.busy = true; V.res = null; V.prog = null; render(); send('verify_run', { path: V.path }); break; }
    case 'verify_stop': send('verify_stop', {}); break;
    case 'verify_report': if (S.ver && S.ver.res && S.ver.res.report) send('open_verify', { report: S.ver.res.report }); break;
    case 'cr_open': { const C = S.cr = S.cr || {}; C.open = true; C.loading = true; C.msg = ''; const k = C.ask = (C.ask || 0) + 1; render(); send('compare_list', {});   // Round 119 (I-152)
      setTimeout(() => { if (C.loading && C.ask === k) { C.loading = false; C.msg = 'The list of runs did not arrive within 3 minutes. Try again; if it fails again, the activity log says why.'; if (S.screen === 'results') render(); } }, 180000); break; }   // Round 119 (I-254)
    case 'cr_run': { const C = S.cr, pair = S.pairs[S.rp] || {}, a = C.a || pair.folder || '', find = (id) => (C.runs || []).find((r) => crId(r) === id); const ra = find(a), rb = find(C.b); if (!ra || !rb) break; C.busy = true; C.key = crId({ here: true, folder: a }) + '|' + C.b; render(); send('compare_run', { a: ra, b: rb, key: C.key }); break; }
    case 'cr_folder': if (S.cr && S.cr.res && S.cr.res.dir) send('open_compare', { dir: S.cr.res.dir.split(/[\\/]/).pop() }); break;
    case 'grid_open': { const G = gridState(t.dataset.f); G.open = true; render(); gridAsk(t.dataset.f); break; }   // Round 119 (I-147)
    case 'grid_v': { const G = gridState(t.dataset.f), k = t.dataset.k, O = G.opt; if (!O) break; const cur = G.sel[k] || [O.main[k]]; G.sel[k] = t.checked ? (cur.indexOf(v) < 0 ? cur.concat([v]) : cur) : cur.filter((x) => x !== v); if (!G.sel[k].length) G.sel[k] = [O.main[k]]; gridAsk(t.dataset.f); render(); break; }
    case 'grid_run': { const G = gridState(t.dataset.f); G.busy = true; G.msg = ''; G.prog = null; G.since = Date.now(); render(); send('grid_run', { folder: t.dataset.f, sel: G.sel }); break; }
    case 'grid_stop': send('grid_stop', { folder: t.dataset.f }); break;
    case 'reviewer_check': { const k = revKey(); S.rev = Object.assign(S.rev || {}, { busy: true, msg: '', key: k }); render(); send('reviewer_check', { key: k }); break; }   // Round 119 (I-139)
    case 'prior_pg': { const t = String(v), i = t.lastIndexOf('|'); S.priorPg = S.priorPg || {}; S.priorPg[t.slice(0, i)] = Number(t.slice(i + 1)); priorShow(t.slice(0, i), Number(t.slice(i + 1))); break; }   // Round 119 (I-336); I-404: no redraw
    case 'prior_check': { const a = priorArgs(); S.prior = Object.assign(S.prior || {}, { busy: true, msg: '' }); render(); send('prior_check', Object.assign(a, { key: S.priorKey, refresh: !!(S.prior.res && (S.prior.res.pairs || []).length && (S.prior.res.pairs || []).every((r) => r.mreve_checked && r.pubmed_checked)) })); break; }   // Round 119 (I-138)
    case 'exl_open': S.exl = Object.assign(S.exl || {}, { open: true, msg: '' }); if (!S.exl.lists) send('exl_index', { key: '' }); render(); break;   // Round 119 (I-137)
    case 'exl_close': case 'exl_close_bg': if (a === 'exl_close_bg' && t !== e.target) break; if (S.exl && !S.exl.busy) { S.exl.open = false; render(); } break;
    case 'exl_t': { const X = S.exl; X.sel = X.sel || {}; X.sel[v] = !!t.checked; X.done = null; render(); break; }
    case 'exl_all': { const X = S.exl, q = (X.q || '').trim().toLowerCase(); X.sel = X.sel || {}; (X.members || []).filter((r) => !q || (r.trait + ' ' + r.id).toLowerCase().indexOf(q) >= 0).forEach((r) => { if (v === '1') X.sel[r.id] = true; else delete X.sel[r.id]; }); X.done = null; render(); break; }
    case 'exl_more': S.exl.more = true; render(); break;
    case 'exl_stop': send('exl_stop'); break;
    case 'exl_dl': { const X = S.exl, ids = Object.keys(X.sel || {}).filter((k) => X.sel[k]); if (!ids.length || X.busy) break; if (tokenMissing()) { X.msg = 'Downloading needs your OpenGWAS token. Paste it in Settings.'; render(); break; } X.busy = true; X.i = 0; X.total = ids.length; X.cur = ''; X.done = null; X.msg = ''; render(); send('exl_dl', { key: X.key, ids: ids }); break; }
    case 'ogw_cmp_t': { const O = S.ogw; O.cmpSel = O.cmpSel || {}; O.cmpSel[v] = !!t.checked; render(); break; }   // Round 119 (I-151)
    case 'ogw_cmp_clear': S.ogw.cmpSel = {}; render(); break;
    case 'ogw_cmp_close': S.ogw.cmp = null; render(); break;
    case 'ogw_cmp_go': case 'ogw_cmp_top': { const O = S.ogw, ids = a === 'ogw_cmp_top' ? (O.res || []).slice(0, 5).map((r) => r.id) : Object.keys(O.cmpSel || {}).filter((k) => O.cmpSel[k]); if (ids.length < 2 || ids.length > 6 || O.cmpBusy) break; O.cmpBusy = true; render(); const side = S.backKey === 'out' ? 'ex' : S.backKey === 'ex' ? 'out' : '', oth = side ? (S[side] || []).map((id) => String(id).replace(/^lib:/, '')) : []; send('ogw_compare', { ids: ids, other: oth, other_role: side === 'ex' ? 'exposure' : 'outcome' }); break; }
    case 'ogw_sug': { const O = S.ogw; if (!O.typed) O.typed = O.q; O.via = t.getAttribute('data-via') || ''; O.q = v; O.aka = null; O.cmp = null; O.cmpSel = {}; ogwSearch(); render(); break; }   // Round 119 (I-132)
    case 'fg_open': { const row = (S.ogw.res || []).find((x) => x.id === v); fgOpen(v, row ? row.trait : (t.getAttribute('data-trait') || v)); break; }
    case 'fg_close': S.fg = null; render(); break;
    case 'fg_close_bg': if (e.target === t && !(S.fg && S.fg.busy && S.fg.plan)) { S.fg = null; render(); } break;
    case 'fg_keep': if (S.fg) { const el = document.getElementById('fg_name'); if (el) S.fg.name = el.value; S.fg.keep = !S.fg.keep; render(); } break;
    case 'fg_go': { const F = S.fg; if (!F || !F.plan || F.busy) break; const el = document.getElementById('fg_name'); F.name = el ? el.value.trim() : F.plan.name; if (!F.name) { F.msg = 'Give the dataset a name.'; render(); break; }
      F.busy = true; F.msg = ''; if (pendCtx()) { pendLoad(); S.fgFor[F.id] = { k: pendCtx(), hint: S.backKey || null }; pendSave(); }   // I-46: a complete GWAS is selected in the study once it is ready
      send('fullgwas_start', { id: F.id, name: F.name, keep: F.keep }); render(); break; }
    case 'fg_cancel': send('fullgwas_cancel', { key: v }); break;
    case 'fg_resume': send('fullgwas_resume', { key: v }); break;
    case 'fg_discard': send('fullgwas_discard', { key: v }); break;
    case 'vcf_close': S.vcf = null; if (S.imp) S.imp.busy = false; render(); break;
    case 'vcf_close_bg': if (e.target === t && !(S.vcf && S.vcf.busy)) { S.vcf = null; if (S.imp) S.imp.busy = false; render(); } break;
    case 'vcf_go': { const V = S.vcf; if (!V || V.busy) break; const g = (id) => { const el = document.getElementById(id); return el ? el.value.trim() : ''; };
      V.name = g('vcf_name'); V.anc = g('vcf_anc') || V.anc; V.kind = g('vcf_kind') || V.kind; if (V.kind === 'binary') { const wn = (z) => { const q = numIn(z, true); return isNaN(q) ? z : String(q); }; V.ncase = wn(g('vcf_nc')); V.ncontrol = wn(g('vcf_nn')); } if (document.getElementById('vcf_n')) V.n = g('vcf_n');
      if (!V.name) { V.msg = 'Give the dataset a name.'; render(); break; }
      if (V.kind === 'binary' && !(/^[0-9]+$/.test(V.ncase) && /^[0-9]+$/.test(V.ncontrol))) { V.msg = 'Give the numbers of cases and controls (whole numbers). The Steiger test and the liability-scale analyses need them.'; render(); break; }
      if (String(V.n || '').trim() && !(numIn(V.n, true) >= 1 && Number.isInteger(numIn(V.n, true)))) { V.msg = 'The sample size must be a whole number, or empty.'; render(); break; }
      if (String(V.n || '').trim()) V.n = String(numIn(V.n, true));
      V.busy = true; V.msg = ''; send('vcf_import', { name: V.name, ancestry: V.anc, kind: V.kind, ncase: V.ncase, ncontrol: V.ncontrol, n: V.n }); render(); break; }
    case 'ogw_hist': { const P = S.ogw.panel, h = P && !S.ogw.busyDl && (P.hist || [])[Number(v)]; if (!h) break; const el = document.getElementById('og_name'); if (el) P.name = el.value.trim();
      Object.assign(P, h.set); P.msg = ''; P.check = { sig: h.sig, ok: true, res: h.res }; render(); break; }
    case 'ogw_close': case 'ogw_close_bg': if (a === 'ogw_close_bg' && t !== e.target) break; if (!S.ogw.busyDl) { S.ogw.panel = null; render(); } else if (S.ogw.panel) { S.ogw.panel.msg = OGW_WAIT; render(); } break;
    case 'ogw_dl': { const P = S.ogw.panel; if (!P || S.ogw.busyDl) break; const q = ogwArgs(P); if (!q) break; const ex = P.role === 'exposure';
      if (ogwFresh(P) && P.check.ok) { S.ogw.busyDl = true; P.checking = false; render(); send(ex ? 'ogw_dl_exposure' : 'ogw_dl_outcome', q); break; }   // Round 111: the checked result is saved
      q.sig = ogwSig(P); S.ogw.busyDl = true; P.checking = true; render(); send(ex ? 'ogw_check_exposure' : 'ogw_check_outcome', q); break; }
    case 'diag': S.diagRun = null; S.diagBusy = true; send('diagnostics'); render(); break;
  }
}
function onInput(e) {
  if (e.target && e.target.dataset && e.target.dataset.scm) { const id = e.target.dataset.scm; S.scaleMan = S.scaleMan || {}; S.scaleMan[id] = S.scaleMan[id] || {}; S.scaleMan[id][e.target.dataset.f] = e.target.value; scaleManualCheck(id); return; }   // Round 119 (I-294)
  if (e.target && e.target.dataset && e.target.dataset.jp && S.jpEdit) { S.jpEdit[e.target.dataset.jp] = e.target.type === 'checkbox' ? e.target.checked : e.target.value; return; }   // Round 119 (I-154)
  if (e.target && e.target.id === 'verify_path') { S.ver = S.ver || {}; S.ver.path = e.target.value; return; }   // Round 119 (I-149): kept across redraws
  if (e.target && e.target.id === 'exl_q' && S.exl) { S.exl.q = e.target.value; S.exl.more = false; clearTimeout(S._exlT); S._exlT = setTimeout(() => { focusId = 'exl_q'; render(); focusId = null; }, 200); return; }   // Round 119 (I-137)
  if (e.target && e.target.dataset && e.target.dataset.scr && /^(items|p|prox_r2|dname)$/.test(e.target.dataset.f)) { const O = scrOpt(e.target.dataset.scr), f = e.target.dataset.f, v = e.target.value; if (f === 'items') O.items = v; else if (f === 'p') O.p = v; else if (f === 'prox_r2') O.proxies.r2 = v; else O.draft.name = v; return; }   // Round 119 (I-118)
  if (e.target && e.target.dataset && e.target.dataset.a === 'vg_q') { const k = e.target.dataset.v; S.vg[k].q = e.target.value; S.vg[k].lim = 100; render(); const el = document.getElementById('vgq_' + k); if (el) { el.focus({ preventScroll: true }); el.setSelectionRange(el.value.length, el.value.length); } return; }   // Round 119 (I-128): search keeps the cursor
  const t = e.target;
  if (t.id === 'f_name') S.imp.facts.name = t.value; else if (t.id === 'f_pmid') S.imp.facts.pmid = t.value.trim(); else if (t.id === 'f_strait') { S.imp.facts.source_trait = t.value.trim(); clearTimeout(S._tsT); const q = S.imp.facts.source_trait; S._tsT = setTimeout(() => { if (q.length >= 3 && S.ogw.cat && S.ogw.cat.have) send('trait_suggest', { q: q }); }, 600); } else if (t.id === 'f_unit') S.imp.facts.unit = t.value; else if (t.id === 'f_n') S.imp.facts.n = t.value; else if (t.id === 'f_ncase') S.imp.facts.ncase = t.value; else if (t.id === 'f_cr2') S.imp.facts.clump_r2 = t.value; else if (t.id === 'f_ckb') S.imp.facts.clump_kb = t.value; else if (t.id === 'f_cp') S.imp.facts.clump_p = t.value; else if (t.id === 'f_ncontrol') S.imp.facts.ncontrol = t.value; else if (t.id === 'f_tmpl') S.imp.tmplName = t.value;

  if (t.id === 'oq' || t.id === 'ogw_minn') { if (t.id === 'oq') { S.ogw.q = t.value; S.ogw.typed = ''; S.ogw.via = ''; S.ogw.cmp = null; S.ogw.cmpSel = {}; } else S.ogw.minN = t.value; clearTimeout(S._ogwT); S._ogwT = setTimeout(ogwSearch, 250); return; }
  if (t.id && t.id.indexOf('ovl_') === 0 && S.ovl) { const m = /^ovl_(pct|note)_(\d+)$/.exec(t.id), it = m && S.ovl.items[Number(m[2])]; if (it) { it[m[1]] = t.value; if (m[1] === 'pct') { focusId = t.id; render(); focusId = null; } } return; }
  if (t.id === 'nm') S.name = t.value; else if (t.id === 'aim') S.aim = t.value; else if (t.id === 'rev_p') S.revp = t.value.trim();
  else if (t.id === 'q') { S.q = t.value; focusId = 'q'; render(); focusId = null; }
  else if (t.id === 'sq') { S.sq = t.value; focusId = 'sq'; render(); focusId = null; }
  else if (t.id === 'lq') { S.lq = t.value; focusId = 'lq'; render(); focusId = null; }
  else if (t.id === 'pj_name' && S.pj) S.pj.name = t.value;
  else if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t); if (!S.parWas || S.parWas.k !== k) S.parWas = { k: k, v: S.params[k] }; if (sch && parOk(sch, val)) { S.params[k] = val; } }
  else if (t.getAttribute && t.getAttribute('data-prev')) { const id = t.getAttribute('data-prev'), v = parseFloat(String(t.value).replace(',', '.')) / 100; sameGwas(id).forEach((k) => { if (prevOk(v)) S.prev[k] = v; else delete S.prev[k]; }); }
}
function paramVal(t) { const v = numIn(t.value); return t.getAttribute('data-pct') ? Number((v / 100).toPrecision(12)) : v; }
// Round 134 (A-283): what a setting accepts; a whole number stays whole (1000.5 was shown and 1000 was used)
function parOk(p, v) { return isFinite(v) && v >= p.min && v <= p.max && (p.type !== 'integer' || Number.isInteger(v)); }
// Round 134 (A-306): Enter and Escape close the window of a method before the change event, so a refused value left the number on the way (20000 typed over 1000 left 2000).
// The value is now taken or put back first; false means that it was refused, and Enter then leaves the window open with the message.
function parCommit(t) { if (!t || !t.getAttribute || t.tagName !== 'INPUT' || !t.getAttribute('data-param')) return true; const sch = schOf(t.getAttribute('data-param')), ok = !sch || parOk(sch, paramVal(t)); onChange({ target: t }); return ok; }
// Round 134 (A-304): Escape does what a click beside the window does, so it also checks the methods again, waits while something is being removed or saved, and works in every window
function escClose(y) { const m = $root().querySelector('[aria-modal="true"]'), bg = S.dialog ? $root().querySelector('[data-a="dialog_bg"]') : m && m.closest('.modal-bg'); if (bg && bg.getAttribute('data-a')) { const back = pageStays(y); bg.click(); back(); } }
// Round 138 (A-596): a window closed with a key while the cursor was in a field left the page at its end, because the system scrolls to the field that is gone.
// The cursor leaves the field first, and the page is put back to y, where it stood before the key, unless another screen was opened.
function pageStays(y) { const a = document.activeElement, sc = S.screen; if (a && a.blur && /^(INPUT|TEXTAREA|SELECT)$/.test(a.tagName || '')) a.blur();
  return () => { const put = () => { if (S.screen === sc && Math.abs((window.scrollY || 0) - y) > 1) window.scrollTo(window.scrollX || 0, y); }; put(); requestAnimationFrame(() => { put(); requestAnimationFrame(put); }); }; }
function onChange(e) { const t = e.target;
  if (t && t.dataset && (t.dataset.f === 'cr_a' || t.dataset.f === 'cr_b')) { const C = S.cr = S.cr || {}; C[t.dataset.f === 'cr_a' ? 'a' : 'b'] = t.value; render(); return; }   // Round 119 (I-152)
  if (t && t.dataset && t.dataset.a === 'grid_custom') { const G = gridState(t.dataset.f), x = numIn(t.value); if (G.opt && isFinite(x) && x > 0 && x < 1) { const cur = G.sel.pthr || [G.opt.main.pthr]; G.sel.pthr = cur.concat([String(x)]); G.opt.values.pthr = (G.opt.values.pthr || []).concat([String(x)]); gridAsk(t.dataset.f); } else if (t.value.trim()) G.msg = 'Type a P threshold between 0 and 1, for example 1e-5.'; render(); return; }   // Round 119 (I-147)
  if (t && t.dataset && t.dataset.f === 'exl_key' && S.exl) { const X = S.exl; X.key = t.value; X.sel = {}; X.q = ''; X.more = false; X.done = null; if (t.value) send('exl_index', { key: t.value }); render(); return; }   // Round 119 (I-137)
  if (t && t.dataset && t.dataset.scr && !/^(items|p|prox_r2|dname)$/.test(t.dataset.f)) { const O = scrOpt(t.dataset.scr), f = t.dataset.f, tog = (arr, x, on) => on ? (arr.indexOf(x) < 0 ? arr.concat([x]) : arr) : arr.filter((y) => y !== x);   // Round 119 (I-118)
    if (f === 'query') O.query = t.value; else if (f === 'p_mode') O.p_mode = t.value; else if (f === 'build') O.build = t.value; else if (f === 'prox_on') O.proxies.on = t.checked; else if (f === 'prox_pop') O.proxies.pop = t.value; else if (f === 'dprox') O.draft.proxies = t.checked;
    else if (f.indexOf('cat_') === 0) O.catalogues = tog(O.catalogues, f.slice(4), t.checked); else if (f.indexOf('src_') === 0) O.sources = tog(O.sources, f.slice(4), t.checked);
    else if (f === 'fbatch') O.fbatch = t.value;
    else if (f === 'groupby') { O.groupBy = t.value; if (S.vg && S.vg['scr_' + t.dataset.scr]) { S.vg['scr_' + t.dataset.scr].open = {}; S.vg['scr_' + t.dataset.scr].q = ''; } }
    else if (f === 'gsort') { O.gsort = t.value; if (S.vg && S.vg['scr_' + t.dataset.scr]) S.vg['scr_' + t.dataset.scr].open = {}; }   // Round 119 (I-324)
    else if (f === 'tcat') O.tick.cats[t.dataset.c] = t.checked; else if (f === 'ttrait') O.tick.traits[t.dataset.c] = t.checked;
    render(); return; } if (t.getAttribute && t.getAttribute('data-mvc') != null && S.mvc) { S.mvc.cols[Number(t.getAttribute('data-mvc'))] = t.value; render(); return; } if (t.getAttribute && t.getAttribute('data-prev')) { if (String(t.value).trim() && !prevOk(S.prev[t.getAttribute('data-prev')])) S.notice = { kind: 'err', msg: 'The prevalence must be a percentage above 0 and below 100, for example 6.2.' }; render(); return; } if (t.id === 'og_where' || t.id === 'og_pop' || t.id === 'og_p' || t.id === 'og_r2' || t.id === 'og_kb' || t.id === 'og_exp' || t.id === 'og_prox' || t.id === 'og_rsq' || t.id === 'og_maf') { ogwPanelSync(); return; } if (t.id === 'ogw_pop' || t.id === 'ogw_kind') { if (t.id === 'ogw_pop') S.ogw.pop = t.value; else S.ogw.kind = t.value; ogwSearch(); return; } if (t.getAttribute && t.getAttribute('data-map')) { const r = t.getAttribute('data-map'); S.imp.mapping[r] = t.value; S.imp.conf[r] = undefined; render(); return; } if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t), was = S.parWas && S.parWas.k === k ? S.parWas : null; S.parWas = null; if (sch && !parOk(sch, val)) { if (t.defaultValue != null) t.value = t.defaultValue; /* Round 136 (A-488): the box showed the refused number beside the message that the previous one was kept */ if (was) { if (was.v === undefined) delete S.params[k]; else S.params[k] = was.v; } const pc = t.getAttribute('data-pct'); S.notice = { kind: 'err', msg: sch.label + (sch.type === 'integer' ? ' must be a whole number between ' : ' must be between ') + (pc ? sch.min * 100 + '%' : sch.min) + ' and ' + (pc ? sch.max * 100 + '%' : sch.max) + '. The previous value was kept.' }; } render(); } }
// Round 83: a study whose analyses are running is parked when another study is opened: its screen state is kept, the engine's news
// about it (tagged with its name) is filed into it while it is away, and opening it again shows it as it is, the run still going.
// Round 119 (full speed check): the saved instrument screen has its own key (it shared S.screen, the name of the screen shown).
// Round 125: the last eight keys were not swapped when another study was opened, so the next study showed the previous one's power
// inputs, screen settings, figures (keyed by folder name, so two studies collide) and export choices.
// This declaration has to stay on ONE line: a test evaluates it by reading the single line that starts with const STUDY_KEYS.
const STUDY_KEYS = ['selKeep', 'selSig', 'selGen', '_selKey', 'planSig', 'mvoTyped', 'parWas', 'study', '_draftKey', 'revp', 'notes', 'name', 'aim', 'prereg', 'kind', 'overlap', 'ovl', 'pairs', 'ex', 'out', 'med', 'medRes', 'bcml', 'bcmlErr', 'steiger', 'loo', 'methods', 'prev', 'params', 'mvcov', 'mvc', 'payloads', 'sens', 'outl', 'outlOld', 'outBusy', 'inst', 'sel', 'facts', 'factsBusy', 'run', 'pkg', 'pkgBusy', 'maxStep', 'sensBusy', 'sensLast', 'lkBusy', 'medBusy', 'revBusy', 'mvBusy', 'factErr', 'revErr', 'revNote', 'revFailed', 'feas', 'oprepBusy', 'cmp', 'cmpBusy', 'lives', 'rp', 'ldsc', 'lhc', 'lhcW', 'mrlap', 'apss', 'cause', 'fullst', 'mvrev', 'mvsel', 'ldacc', 'chk', 'chkAuto', 'chkDraft', 'chkMsg', 'chkBusy', 'scrRes', 'genes', 'popClose', '_deferred', 'valid', 'validAsked', 'validBusy', 'valAgain', 'validMore', 'dsLate', 'addKeep', 'validOpen', 'mvov', 'mvfull', 'mvoPrefilled', 'mvoConf', 'ovlConf', 'mvoAsked', 'mvoBusy', 'mvoTried', 'mvoMsg', 'mvoOpen', 'mvoAcc', 'mvoErr', 'mvoNote', 'mvprior', 'detOff', 'custom', 'selWhy', 'selGone', 'medErr', 'sample', 'sampleChk', 'eafBusy', 'scrGet', 'scrQueue', 'scaleBusy', 'scaleMan', 'scaleMsg', 'scaleTick', 'q', 'pw', 'scrOpt', 'scrCtx', 'figs', 'size', 'pub', 'journal', 'xsel'];
// Round 125: the export choices a study has none saved for; applyStudy falls back to these, so the figure width is never unset.
const EXPORT_DEF = { size: 'Double column', pub: null, journal: null, xsel: ['scripts', 'report', 'figs', 'tables', 'text', 'strobe', 'refs', 'pal', 'screen', 'capsule'] };
// Round 123 (I-492): the data validation, the overlap answers and the other choices of a study are kept with it, never shown for another one
const PAIR_CACHES = ['ldsc', 'lhc', 'lhcW', 'mrlap', 'apss', 'cause', 'fullst', 'mvrev', 'mvsel', 'ldacc'];   // keyed by pair folder: P01_... exists in many studies
function studySnap() { const o = {}; STUDY_KEYS.forEach((k) => { o[k] = S[k]; }); return o; }
function studyLoad(o) { STUDY_KEYS.forEach((k) => { S[k] = o[k]; }); }
function studyBusy() { const ld = (x) => Object.keys(x || {}).some((f) => x[f] && x[f].busy);
  return !!((S.run && S.run.state !== 'done') || S.sensBusy || S.outBusy || S.pkgBusy || S.cmpBusy || S.medBusy || S.revBusy || S.mvBusy || S.factsBusy || ld(S.ldsc)); }
// Round 123 (I-491): a study left while it works, or with chosen traits that are not saved yet, is kept as it is, also when a new study is started
function studyPark() { if (!S.study || !(studyBusy() || ((S.pairs || []).length && !S.pairs.some((p) => p.folder)))) return false; (S.parked = S.parked || {})[S.study.name] = studySnap(); return true; }
// news for a study that is not open: filed into its parked state (nothing is drawn, requests wait until it is open again)
function inStudy(name, fn) { const P = (S.parked || {})[name]; if (!P) return false; const cur = studySnap(); studyLoad(P); S._quiet = true;
  try { fn(); } finally { S.parked[name] = studySnap(); S._quiet = false; studyLoad(cur); } return true; }
function route(m) {
  if (!m || !m._study || (S.study ? m._study === S.study.name : !(S.parked || {})[m._study])) { handle(m); return; }
  if (!inStudy(m._study, () => handle(m))) return;
  const P = S.parked[m._study];
  if (m.t === 'run_queue_done') { S.notice = { kind: 'ok', msg: '"' + m._study + '": the run ' + (m.stopped ? 'was stopped' : 'finished') + ' (' + ((P.run && P.run.done) || 0) + ' of ' + ((P.run && P.run.total) || 0) + ' pairs saved). Open the study to see the results.' }; render(); }
  else if (/_done$/.test(m.t) || m.t === 'mediation' || m.t === 'bidir_cml' || m.t === 'ldsc') { if (S.screen === 'home' || S.screen === 'studies') render(); }
}
function applyStudy(m) {
  S.rev = null; S.prior = null; S.priorKey = null; S.grid = {}; S.cr = null;   // Round 119 (I-138, I-139, I-147): checks of another study are not shown for this one
  S.parked = S.parked || {};
  // Round 97: back to the study that is still loaded (via Home or Studies): keep what was chosen but not yet saved, and a Check in progress
  if (S.study && S.study.name === m.name && !(S.parked || {})[m.name] && (studyBusy() || ((S.pairs || []).length && !(S.pairs || []).some((p) => p.folder) && !(m.pairs || []).length))) { Object.assign(S.payloads, m.payloads || {}); S._kept = true; return false; }
  if (S.study && S.study.name !== m.name) studyPark();
  // Round 136 (A-504): the pair folder P01_... has the same name in many studies, so nothing kept for the pairs of another study stays
  if (!S.study || S.study.name !== m.name) { S.figs = {}; S.scrOpt = {}; S.scrCtx = {}; S.selKeep = {}; S.pw = null; S.cmp = null; S.cmpBusy = null; S.bcmlErr = {}; S.scaleTick = {}; S.scaleMsg = null; }
  const P = S.parked[m.name]; delete S.parked[m.name];
  if (P) { studyLoad(P); Object.assign(S.payloads, m.payloads || {}); S.study = { name: m.name, dir: m.dir }; const d = S._deferred || []; S._deferred = []; d.forEach((x) => send(x[0], x[1])); Object.keys(S.lives || {}).forEach((g) => { const L = S.lives[g], c = L && L.lines[L.lines.length - 1]; if (c) L.typed = c.msg.length; }); liveTick(); return true; }   // Round 90: its boxes complete and their clocks running again
  if (!S.study || S.study.name !== m.name) S.q = '';   // Round 123 (I-490): the trait search of another study is not kept
  if (!S.study || S.study.name !== m.name) prepReset();   // Round 116 (I-40)
  PAIR_CACHES.forEach((k) => { S[k] = {}; }); S.lives = {}; S.sensBusy = false; S.outBusy = false; S.lkBusy = false; S.eafBusy = null;   // Round 116 (I-5): a busy flag never follows into another study
  S.study = { name: m.name, dir: m.dir }; S.root = m.root || S.root; S.overlap = Array.isArray(m.overlap) ? {} : (m.overlap || {}); S.ovl = null;
  { const xp = (m.export_opts && !Array.isArray(m.export_opts)) ? m.export_opts : {};
    S.size = xp.size || EXPORT_DEF.size; S.pub = xp.pub || EXPORT_DEF.pub; S.journal = xp.journal || EXPORT_DEF.journal;
    S.xsel = (Array.isArray(xp.items) && xp.items.length) ? xp.items : EXPORT_DEF.xsel.slice(); }
  S.chk = m.check || null; S.chkAuto = (m.check_auto && m.check_auto.r2 != null) ? m.check_auto : null; S.chkDraft = null; S.chkMsg = ''; S.chkBusy = false;
  S.genes = geneMap(m.genes); S.popClose = m.pop_closest || {}; S.scrRes = {}; Object.keys(m.screen || {}).forEach((q) => { S.scrRes[q] = scrNorm(m.screen[q]); }); S.scrGet = {}; S.scrQueue = []; S.notes = m.notes || null;   // Round 119: notes for the report, analysis plan, deviations
  const plan = m.plan || {}; S.sample = !!plan.sample; S.sampleChk = null; S.name = m.name; S.aim = plan.aim || ''; S.prereg = !!plan.prereg; S.kind = plan.kind || 'basic'; S.revp = m.rev_p || '';
  const same = (p, d) => JSON.stringify(p.ex) === JSON.stringify(d.ex) && JSON.stringify(p.out) === JSON.stringify(d.out) && !!p.rev === !!d.rev;
  const pairs = (m.pairs || []).concat((m.design || []).filter((d) => !(m.pairs || []).some((p) => same(p, d))));   // Round 108: pairs of the last run not yet saved
    // Round 125 (I-517): a reverse pair keeps the forward pair it was made from (revOf) and counts as prepared once it has results, so reopening
  // a bidirectional study no longer asks the engine to prepare a pair of nothing, which dropped every reverse direction from the study.
S.pairs = pairs.map((p) => ({ ex: p.ex, out: p.out, exName: p.exName, outName: p.outName, folder: p.folder, pthr: p.pthr || null, rev: !!p.rev, revOf: p.revOf || (p.rev ? [[].concat(p.out)[0], [].concat(p.ex)[0]] : null), revReady: !!p.rev && (!!p.folder || !!p.revReady), mv: !!p.mv, exNames: p.exNames || null, med: p.med || null, ledger: p.ledger || null, build: p.build || null }));
  // Round 119 (I-313): the outcome is flattened like the exposures, so an outcome sent as a one-item list is never dropped by pruneSel
  S.pairs = pairsByFolder(S.pairs);   // Round 119 (I-310): Results numbers the pairs as their folders and the capsule do (P01 first)
  // Round 134 (A-371): the planned pairs that could not be prepared come back too, so the next run does not forget them; those of an older build that
  // lack the plan of a mediation study (old) are only named
  const srt = (p) => ({ ex: [].concat(p.ex).sort(), out: [].concat(p.out)[0], rev: p.rev });   // Round 134 (A-399)
  S.revFailed = [].concat(m.left_out || []).filter((p, i, L) => p && p.ex && p.out && !S.pairs.some((q) => same(srt(q), srt(p))) && L.findIndex((q) => q && same(srt(q), srt(p))) === i).map((p) => ({ ex: p.ex, out: p.out, exName: p.exName || [].concat(p.ex).join(' + '), outName: p.outName || String(p.out), exNames: p.exNames || null, folder: null, pthr: p.pthr || null,
    rev: !!p.rev, revOf: p.revOf || (p.rev ? [[].concat(p.out)[0], [].concat(p.ex)[0]] : null), mv: !!p.mv, med: p.med && typeof p.med === 'object' ? p.med : null, old: p.med === true || !!p.old, revFail: String(p.why || '') }));
  const planned = S.pairs.concat(S.revFailed).filter((p) => !p.rev);
  S.ex = Array.from(new Set([].concat.apply([], planned.map((p) => [].concat(p.ex))))); S.out = Array.from(new Set([].concat.apply([], planned.map((p) => [].concat(p.out)))));
  const md = S.pairs.find((p) => p.med); S.medRes = null; S.medErr = ''; S.med = [];   // Round 57: a mediation study is rebuilt from its steps
  S.bcml = null; if (S.kind === 'bidir' && S.pairs.some((p) => p.rev && p.folder)) send('bidir_cml', {});
  if (md) { S.ex = [md.med.x]; S.out = [md.med.y]; S.med = [].concat(md.med.ms || []); if (S.pairs.some((p) => p.folder)) send('mediation', {}); }
  if (pairs.length && pairs[0].methods) { S.steiger = pairs[0].methods.indexOf('steiger') >= 0; S.loo = pairs[0].methods.indexOf('loo') >= 0; S.methods = Array.from(new Set([].concat.apply([], pairs.map((p) => p.methods || [])))).filter((x) => x !== 'steiger' && x !== 'loo' && kindMethods().some((m) => m.id === x)); }
  else { S.steiger = true; S.loo = true; S.methods = defMethods(S.kind); }
  // Round 118 (I-72): the outlier detectors run by default in every study, older ones too, unless the analyst turned them off
  S.detOff = [].concat(m.det_off || []); if (S.kind !== 'multi') S.methods = Array.from(new Set(S.methods.concat(DET_IDS.filter((id) => S.detOff.indexOf(id) < 0))));   // Round 116: a study with no saved methods starts from the defaults
  // Round 125: the prevalence saved with the draft seeds this, so a study closed before its run keeps what was typed;
  // a pair that has run still overrides it with the value it was run with.
  S.prev = {}; if (m.prev && !Array.isArray(m.prev)) Object.keys(m.prev).forEach((k) => { if (prevOk(m.prev[k])) S.prev[k] = m.prev[k]; });
  pairs.forEach((p) => { const pv = p.prev || {}; if (prevOk(pv.x)) S.prev[p.ex] = pv.x; if (prevOk(pv.y)) S.prev[p.out] = pv.y; }); S.params = Object.assign({}, PARAM_DEFAULTS, pairs.length && pairs[0].params ? pairs[0].params : {}); if (pairs.length && !pairs[0].params && pairs[0].ci) S.params.ci_level = pairs[0].ci;   // Round 116: never the previous study's values
  S.mvcov = m.mvcov || []; S.mvc = null; S.mvov = {}; S.mvfull = {}; S.mvoPrefilled = false; S.mvoConf = null; S.ovlConf = []; S.mvoAsked = false; S.mvoBusy = null; S.mvoTried = {}; S.mvoMsg = {}; S.mvoTyped = {}; S.mvoOpen = false; S.valid = null; S.validAsked = false; S.validBusy = false; S.valAgain = false; S.dsLate = null; S.addKeep = false; S.validOpen = false; S.payloads = m.payloads || {}; if (typeof calLearn === 'function') Object.keys(S.payloads).forEach((f) => calLearn(S.payloads[f])); setsTake(m.sens, m.outliers); S.outBusy = false; S.sensLast = {}; S.inst = null; S.sel = []; S.facts = null; S.factsBusy = false; S.run = null; S.pkg = null; S.pkgBusy = false;
  // Round 125 (I-515): a draft reopens at the step it reached (saved by draftSave), never past Run, which needs results
  S.maxStep = pairs.length ? (Object.keys(S.payloads).length ? 6 : Math.max(1, Math.min(4, parseInt(m.draft_step, 10) || 1))) : 0;
  S._draftKey = null; S.selSig = selSig(); S.selGen = S._genN = (S._genN || 0) + 1; S.planSig = JSON.stringify([S.kind, S.aim, S.prereg]); S._selKey = 'null'; if (m.sel_open) selBack(m.sel_open);
}
function handle(m) {
  if (/_ready$/.test(m.t || '') && m.items) { S.lib = m.items; if (m.catalogue) S.cat = m.catalogue; }   // Round 122 (I-444): datasets the app downloaded for the checks
 
  // Round 116 (I-40): a preparation result for a study that is no longer open is dropped; a parked study prepares again when it is back
  // Round 134 (A-353): the same for the values check, which is asked again when that study is opened
  const prepErr = m.t === 'error' && m.sid != null;   // Round 134 (A-360): the failure of an earlier preparation
  if ((m.t === 'validation' || (prepErr && m.job_t === 'validate')) && m.sid != null && m.sid !== sidNow()) { const nm = String(m.sid).replace(/ #\d+$/, ''), P = (S.parked || {})[nm]; if (P && (!P.selGen || m.sid === nm + ' #' + P.selGen)) { P.validBusy = false; P.validAsked = false; P.valid = null; } return; }
  if ((PREP_EVS.indexOf(m.t) >= 0 || prepErr) && m.sid != null && m.sid !== sidNow()) { const nm = String(m.sid).replace(/ #\d+$/, ''), P = (S.parked || {})[nm] || (S.parked || {})[m.sid]; if (P && (!P.selGen || m.sid === nm + ' #' + P.selGen)) { ['revBusy', 'mvBusy', 'medBusy', 'oprepBusy', 'factsBusy'].forEach((k) => { P[k] = false; }); P.facts = null; } return; }
  switch (m.t) {
    case 'ld': S.ld = m.status; if (S.ld && S.ld.job && S.ld.job.pops != null && !Array.isArray(S.ld.job.pops)) S.ld.job.pops = [S.ld.job.pops]; ldPoll(); render(); break;   // one ancestry arrives as a string
    case 'ld_found_unpacked': S.ldUnp = Object.assign({}, S.ldUnp, { busy: false, items: m.items || [] }); render(); break;
    case 'ld_copy_err': S.ldUnp = Object.assign({}, S.ldUnp, { err: m.msg }); break;
    case 'ld_found': S.ldFile = Object.assign({}, S.ldFile, { busy: false, items: m.items || [] }); render(); break;
    case 'ld_file_err': S.ldFile = Object.assign({}, S.ldFile, { err: m.msg }); break;
    case 'init': S.version = m.version || ''; S.problems = [].concat(m.problems || []); S.lab = m.lab || null; S.ld = m.ld || null; ldPoll(); S.fgjobs = [].concat(m.fgjobs || []); fgPoll(); S.lib = m.library || []; S.tmpls = m.templates || []; S.settings = m.settings; S.theme = m.settings.theme; S.studies = m.studies; S.projects = [].concat(m.projects || []); S.hidN = m.hidden || S.hidN; S.cat = m.catalogue; S.schemas = m.schemas; S.root = m.root; S.diag = m.diag; if (typeof calInit === 'function') calInit(m.speed); go(m.settings.setup_done ? 'home' : 'setup'); break;
    case 'removed': { onLists(m); const i = m.info, bin = binName(), what = i.kind === 'studies' ? plural(i.names.length, 'study', 'studies') : plural(i.names.length, 'dataset'); S.rm = null; S.pick[i.kind] = {}; if (i.kind === 'studies') stClosed(i.names);
      toastAdd({ warn: !!i.delete, ms: (i.seconds || 10) * 1000, text: what + ' removed', sub: (sec) => i.delete ? 'The folders go to the ' + bin + ' in ' + sec + ' s' : 'Folders kept on your computer · undo within ' + sec + ' s', undo: () => send('remove_undo', { token: i.token }) }); render(); break; }
    case 'remove_undone': onLists(m); if (m.info && m.info.ok) toastAdd({ text: 'Brought back', ms: 3000 }); else S.dialog = { title: 'Too late to undo', body: 'The removal had already finished. Folders moved to the ' + binName() + ' can be put back from there.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; render(); break;
    case 'removed_done': onLists(m); if (m.info && (m.info.failed || []).length) S.dialog = { title: 'Some folders were not moved', body: (m.info.msg || []).join('\n\n') + '\n\nThey stay removed from MR Studio, and their folders are where they were.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; render(); break;
    case 'unhidden': onLists(m); toastAdd({ text: 'Brought back ' + plural((m.info.names || []).length, m.info.kind === 'studies' ? 'study' : 'dataset', m.info.kind === 'studies' ? 'studies' : 'datasets'), ms: 3000 }); render(); break;
    case 'hidden_list': if (S.hid) { S.hid.studies = m.studies || []; S.hid.library = m.library || []; S.hid.items = true; if (!((S.hid.kind === 'studies' ? S.hid.studies : S.hid.library).length)) S.hid = null; render(); } break;
    case 'remove_preview': if (S.rm && S.rm.kind === m.kind) { S.rm.items = m.items || []; render(); } break;
    case 'studies': onLists(m); onStudiesInfo(m.info); if (m.studies && S.newer) S.newer = undefined; if (m.info || S.screen === 'home' || S.screen === 'studies') render(); break;   // Round 119 (I-156): alerts are reread (a removed or new study changes them); Round 119 (I-164): this comment had hidden the render and break
    case 'study_created': pendLoad(); if (S.pend['s:' + m.name]) { delete S.pend['s:' + m.name]; pendSave(); } S.selGone = null; applyStudy(m); S.studies = m.studies || S.studies; if (S.createNav != null && (S._nav || 0) !== S.createNav) { S.createNav = null; render(); } else { S.createNav = null; go('data'); } break;   // Round 119 (I-174): a user who moved to another screen while the study was being created (the sample takes a moment) stays there; Home then offers the new study
    case 'study_opened': { const w = S._opening; S._opening = null; if (S.notice && S.notice.opening) S.notice = null; if (!w || w.name !== m.name || w.nav !== (S._nav || 0)) break; }   // not (or no longer) waited for
      // Round 119 (I-383): a run still going from before MR Studio was closed opens the Run page, which shows it; Run analysis waits for it
      S.orphan = (m.orphan || []).map((o) => Object.assign({ seen: Date.now() }, o)); S.orphanStudy = m.name;
      // Round 119 (I-345): a run cut off by a shutdown or restart said nothing, and Run stayed blocked; now it is reported once, with the way on
      if (m.interrupted && m.interrupted.length && !(m.orphan && m.orphan.length)) S.dialog = { title: 'The last run was interrupted', body: 'The pair ' + m.interrupted.map((o) => { const q = [].concat(m.pairs || []).find((x) => x && JSON.stringify([].concat(x.ex)) === JSON.stringify([].concat(o.ex)) && JSON.stringify([].concat(x.out)) === JSON.stringify([].concat(o.out))); return (q && q.exName ? q.exName + ' on ' + q.outName : o.pair || 'of this study') + ' (started at ' + o.started + ' on ' + o.day + ')'; }).join(', ') + ' was being calculated when the computer or MR Studio stopped, for example a shutdown, a restart or a closed laptop. Nothing is running now.\n\nThe pairs that finished before are saved. To finish the study, go to Methods and press Run analysis: the saved pairs are reused and only the rest are calculated.', buttons: [{ label: 'Later', a: 'dialog_close' }, { label: 'Go to Methods', a: 'intr_methods', primary: true }] };
      // Round 134 (A-163): results saved with a fault that was corrected later are named when the study is opened
      { const mf = [].concat(m.pairs || []).map((p) => p && p.folder), od = Object.keys(m.payloads || {}).filter((f) => mf.includes(f) && m.payloads[f] && m.payloads[f].outdated), ms = Array.from(new Set(od.reduce((a, f) => a.concat(m.payloads[f].outdated.methods || []), [])));
        if (od.length && !(m.interrupted && m.interrupted.length)) S.dialog = { title: 'Some saved results are outdated', body: 'This study was calculated by an earlier version of MR Studio with a fault that has been corrected. These results can be wrong: ' + ms.join(', ') + ' (' + od.length + (od.length === 1 ? ' pair' : ' pairs') + '). The other methods are not affected.\n\nGo to Methods and press Run analysis to calculate them again. Until then they are marked OUTDATED on Results and in the report.', buttons: [{ label: 'Later', a: 'dialog_close' }, { label: 'Go to Methods', a: 'intr_methods', primary: true }] }; }
      if (applyStudy(m) && S.run && S.run.state !== 'done') { go('run'); break; } if (orphanBusy()) { S.maxStep = Math.max(S.maxStep, 4); go('run'); break; } if (S._kept) { S._kept = false; go(S._stepScreen || 'data'); break; } if (m.to === 'results' || (m.to === 'auto' && Object.keys(S.payloads).length)) { S.rp = 0; go('results'); } else if (m.to === 'auto' && S.pairs.length) go(STEPS[Math.max(1, Math.min(S.maxStep, STEPS.length - 1))][1]); else go(S.pairs.length || S.ex.length || S.out.length ? 'data' : 'question'); break;
    case 'check_opts': chkApplied(m); break;   // Round 121 (I-428, I-430)
    case 'validation': if (valDone(m.rows || [], m.msg || '', m.scale || []) || S.screen === 'check') render(); break;   // Round 116 (I-23)
    case 'mv_overlap': { if (m.saved && S.facts && S.validAsked) valAsk();   // Round 122 (I-442)
      const ov = m.ov && !Array.isArray(m.ov) ? m.ov : {}; S.mvov = {}; Object.keys(ov).forEach((k) => { S.mvov[k] = ov[k]; }); Object.keys(S.mvoTyped || {}).forEach((k) => { S.mvov[k] = Object.assign({}, S.mvov[k] || {}, { answer: 'known' }); }); S.mvfull = {}; (m.full || []).forEach((f) => { S.mvfull[f.key] = f; });   // Round 116
      if (m.corr_key) { S.mvoBusy = null; S.mvoMsg = S.mvoMsg || {}; if (m.msg) S.mvoMsg[m.corr_key] = m.msg; else delete S.mvoMsg[m.corr_key]; }
      else if (m.msg) S.mvoErr = m.msg; else S.mvoErr = '';
      // Round 118 (I-106): the answer given on the Check step for the same two GWAS is the starting answer here
      S.mvprior = m.prior && !Array.isArray(m.prior) ? m.prior : {}; S.ovlConf = [].concat(m.conflicts || []);
      { const pre = mvoPairs().filter((x) => !S.mvov[x.k] && (S.mvprior[x.k] === 'some' || S.mvprior[x.k] === 'none')); if (pre.length && !S.mvoPrefilled) { S.mvoPrefilled = true; send('mv_overlap_save', { items: pre.map((x) => ({ a: x.a, b: x.b, answer: S.mvprior[x.k] })), pairs: mvoPairs().map((x) => [x.a, x.b]) }); } }
      mvoAuto(); if (S.valid && !S.validBusy) valAsk(); if (S.screen === 'check' || S.screen === 'methods') render(); break; }
    // Round 119 (full speed check): the saved hits of one screen; ignored when another study is open by now; a screen that cannot be read says so instead of loading for ever
    case 'screen_full': { if (!S.study || (m.dir && !sameDir(S.study.dir, m.dir))) break; if (S.scrGet) delete S.scrGet[m.folder]; S.scrRes = Object.assign({}, S.scrRes || {});
      if (m.data) S.scrRes[m.folder] = scrNorm(m.data); else { const R0 = S.scrRes[m.folder]; if (R0 && R0.res) S.scrRes[m.folder] = Object.assign({}, R0, { res: Object.assign({}, R0.res, { hits: [], hits_n: 0 }) }); S.notice = { kind: 'err', msg: 'The saved associations of this screen could not be read. Run the screen again.' }; }
      render(); break; }
    // Round 119 (I-118; full speed check): res_kept means a choice or the filters left the screen itself unchanged, so the loaded hits are kept;
    // a choice save sends the filters without their table (a filters run sends it), so the loaded table is kept
    case 'screen': S.scrBusy = false; if (m.dir && (!S.study || !sameDir(S.study.dir, m.dir))) break; if (m.ok && m.data && !(m.res_kept && !((S.scrRes || {})[m.folder] || {}).res)) { const old = (S.scrRes || {})[m.folder], x = scrNorm(m.data); if (m.res_kept && old) { x.res = old.res; if (x.filters && old.filters && !x.filters.table) x.filters.table = old.filters.table; } S.scrRes = Object.assign({}, S.scrRes || {}); S.scrRes[m.folder] = x; } S.notice = { kind: m.ok ? 'ok' : 'err', msg: m.msg || '' }; liveEnd('other'); render(); break;
    case 'sample_check': S.sampleChk = m.r || null; render(); break;   // Round 119 (I-141)
    case 'guide_opened': if (S.notice && /^Opening the user guide/.test(S.notice.msg || '')) { S.notice = m.ok === false ? { kind: 'warn', msg: 'The user guide could not be opened in a browser. Open this address yourself: ' + (m.url || 'the docs folder of the installation') } : null; render(); } break;   // Round 119 (I-142, I-276)
    case 'ldlink': S.ldlinkHas = !!m.has; if (!m.ok) S.notice = { kind: 'err', msg: m.msg || 'The LDlink token was not accepted.' }; render(); break;
    case 'locus': S.locus = Object.assign(S.locus || {}, { [m.key]: { svg: m.svg, msg: m.msg } }); render(); break;   // Round 119 (I-134)
    case 'popclose': S.popBusy = false; S.popClose = m.data || {}; S.notice = { kind: m.ok ? 'ok' : 'err', msg: m.msg }; render(); break;   // Round 119 (I-130)
    case 'genes': S.genesBusy = false; S.genes = geneMap(m.genes); S.notice = { kind: m.ok ? 'ok' : 'err', msg: m.msg || '' }; render(); break;   // Round 119 (I-140)
    case 'annot': S.notes = Object.assign({}, m.notes || S.notes || {}, { err: m.what === 'pair' ? null : (m.err || null) });   // Round 119 (I-263): a pair's errors are shown at its fields
      if (m.what === 'pair') { S.anErr = S.anErr || {}; S.anWarn = S.anWarn || {}; S.anErr[m.key] = m.fields || (m.err ? { _: m.err } : {}); S.anWarn[m.key] = m.err ? [] : [].concat(m.warn || []); } if (S.screen === 'export') render(); break;   // Round 119
    case 'overlap': S.overlap = Array.isArray(m.overlap) ? {} : (m.overlap || {}); S.ovl = null; if (S.facts && S.validAsked) valAsk(); if (S.facts) send('feas', { params: S.params, kind: S.kind }); if (S.screen === 'check') render(); break;
    case 'med_ready': { const r = m.r || {}; S.revErr = S.revErr || []; S.revNote = S.revNote || [];
      (S.pairs || []).forEach((p) => { if (!p.med) return; p.medReady = true; if (!r.ok) return; const ms = [].concat(p.med.ms), mo = [].concat(r.m_out || []), mi = [].concat(r.m_inst || []);
        if (p.med.m != null) { const j = ms.indexOf(p.med.m); if (j >= 0) { p.med.m_out = mo[j]; p.med.m_inst = mi[j]; } } p.med.ms_inst = mi;
        if (p.med.role === 'total' && r.y_tot && r.y_tot !== p.out) { p.out = r.y_tot; p.outName = r.y_tot.replace(/^lib:/, ''); p.med.y_tot = r.y_tot; } });   // Round 97: the total effect uses the outcome looked up for the exposure
      if (r.ok) (r.notes || []).forEach((n) => S.revNote.push('Mediation: ' + n + '.')); else { S.revErr.push(r.msg); (S.pairs || []).forEach((p) => { if (p.med) p.revFail = r.msg; }); prepFailOut(); }   // Round 78
      S.medBusy = false; S.factsBusy = false; S.facts = null; go(S.screen, true); break; }   // Round 72e: continue to the checks
    case 'mv_ready': { const un = (S.pairs || []).filter((p) => p.mv && !p.mvReady && [].concat(p.ex).every(isLib)); S.revErr = S.revErr || []; S.revNote = S.revNote || [];
      (m.rows || []).forEach((r, i) => { const p = un[i]; if (!p) return; p.mvReady = true; if (r.ok) { if (r.note) S.revNote.push(p.exName + ' → ' + p.outName + ': ' + r.note + '.'); } else { S.revErr.push(p.exName + ' → ' + p.outName + ': ' + r.msg); p.revFail = r.msg; } }); prepFailOut();   // Round 78
      S.mvBusy = false; S.factsBusy = false; S.facts = null; go(S.screen, true); break; }   // Round 72e: continue to the checks
    case 'out_ready': { const un = outUnprepared(); S.revErr = S.revErr || []; S.revNote = S.revNote || [];   // Round 88
      (m.rows || []).forEach((r, i) => { const p = un[i]; if (!p) return; p.outReady = true;
        if (r.ok) { if (r.out && r.out !== p.out) { const was = p.outName; p.out = r.out; if (r.outName) p.outName = r.outName; if (r.note) S.revNote.push(p.exName + ' → ' + was + ': ' + r.note + '.'); } }
        else { S.revErr.push(p.exName + ' → ' + p.outName + ': ' + r.msg); p.revFail = r.msg; } });
      const seen = {}; S.pairs = S.pairs.filter((p) => { if (p.rev || p.mv || p.med) return true; const k = JSON.stringify([p.ex, p.out]); if (seen[k]) { S.revNote.push(p.exName + ' → ' + p.outName + ' appeared twice after the lookup and is kept once.'); return false; } seen[k] = 1; return true; });
      prepFailOut(); S.oprepBusy = false; S.factsBusy = false; S.facts = null; go(S.screen, true); break; }
    case 'bidir_ready': { const un = (S.pairs || []).filter((p) => p.rev && !p.revReady); S.revErr = []; S.revNote = [];
      (m.rows || []).forEach((r, i) => { const p = un[i]; if (!p) return; p.revReady = true;
        if (r.ok) { p.ex = r.ex; p.out = r.out; if (r.exName) p.exName = r.exName; if (r.outName) p.outName = r.outName; if (r.note) S.revNote.push(p.exName + ' → ' + p.outName + ': ' + r.note + '.'); }
        else { S.revErr.push(p.exName + ' → ' + p.outName + ': ' + r.msg); p.revFail = r.msg; } });
      // Round 78: a reverse pair that could not be prepared leaves the study (it would otherwise run on the forward pair's datasets) until Try again
      prepFailOut();
      S.revBusy = false; S.factsBusy = false; S.facts = null; go(S.screen, true); break; }   // Round 72e: continue to the checks
    case 'feas_none': S.facts = null; if (S.screen === 'check' || S.screen === 'methods') go(S.screen, true); break;   // Round 134 (A-361): the engine has no reading of these pairs (a study opened again, a repeated task); they are read again
    case 'facts': S.factsBusy = false; liveEnd('check'); { const fe = m.facts.filter((f) => f.error).map((f) => f.error).concat(S.revErr || []); S.factErr = Array.from(new Set(fe)); S.factErr.n = fe.length; } S.facts = m.facts.filter((f) => !f.error); S.feas = m.feas || null; if (addedDone() || S.screen === 'methods' || S.screen === 'check') render(); break;   // Round 75d: narration ends; Round 78: a comment had swallowed this whole line
    case 'feas': S.feas = m.feas || null; if (S.screen === 'methods') render(); break;
    case 'pair_done': { const r = S.run; if (!r) break; const p = S.pairs[m.i]; if (!m.reused) { r.times.push(m.secs != null ? m.secs : (Date.now() - r.t0) / 1000); (r.ests = r.ests || []).push(estPairSecs(S.methods, p)); } r.results[m.i] = { ok: m.ok, finished: m.finished, secs: m.secs };   // Round 80: times measured by the engine
      if (Date.now() - (S._beat || Date.now()) > 5000) { const sl = clock24(new Date(S._beat)), wk = clock24(new Date()); r.asleep = 'The window was asleep (for example, the screen was locked) from ' + sl + ' to ' + wk + '. The engine carried on: ' + (r.asleepPairs = (r.asleepPairs || []).concat(['pair ' + (m.i + 1) + (m.ok ? ' finished at ' + m.finished : ' stopped at ' + m.finished)])).join(', ') + '.'; S._asleepUntil = Date.now() + 2000; } else if (S._asleepUntil && Date.now() < S._asleepUntil) { r.asleepPairs.push('pair ' + (m.i + 1) + (m.ok ? ' finished at ' + m.finished : ' stopped at ' + m.finished)); r.asleep = r.asleep.replace(/The engine carried on: .*$/, 'The engine carried on: ' + r.asleepPairs.join(', ') + '.'); }
      if (m.ok && !m.reused) { runDrop(m.folder); if (S.screen === 'outliers' && S.rp === m.i) send('instruments', { folder: m.folder, ex: p.ex, out: p.out, pthr: p.pthr || null }); }   // Round 136 (A-504)
      if (m.ok) { p.folder = m.folder; p.build = m.build || S.version || p.build || null; S.payloads[m.folder] = m.payload; if (typeof calLearn === 'function') calLearn(m.payload); if (!m.reused) replayLearn(r); else { r.rpT = null; r.ph = null; } if (m.sens) setsTake([].concat(m.sens), [].concat(m.outliers || [])); if (m.user_note) r.log.push('Pair ' + (m.i + 1) + ': ' + m.user_note); if (m.left_out) r.log.push('Pair ' + (m.i + 1) + ': ' + m.left_out); if (!p.ledger) { const fz = (S.facts || []).find((x) => x.ex_id === p.ex && x.out_id === p.out); if (fz && fz.ledger) p.ledger = fz.ledger; } /* Round 34: the instrument record right after a run, not only after reopening */ r.log.push((m.finished ? m.finished + '  ' : '') + 'Pair ' + (m.i + 1) + ': ' + (m.reused ? 'nothing changed, saved results reused' : 'done') + (m.payload.replay ? ', replay ' + m.payload.replay.status : '')); } else { r.failed++; r.log.push('Pair ' + (m.i + 1) + ((r.lo || [])[m.i] ? ' left out: ' : ' failed: ') + String(m.msg).replace(/\s+/g, ' ')); }
      r.done = r.results.filter((x) => x && x.ok).length; r.busy = false; r.i = r.stopped ? r.total : m.i + 1; if (r.done) S.maxStep = Math.max(S.maxStep, 6); if (!r.stopped && !r.paused && r.i < r.total) runMark(r.i, m.finished); render(); break; }
    case 'run_queue_done': if (S.run) { if (m.stopped) S.run.stopped = true; if (!m.paused) runFinish(); } if (S.sample && S.study) send('sample_check', {}); break;   // Round 75f; Round 119 (I-141): the sample study's check once its pair is saved
    case 'package_done': S.pkgBusy = false; liveEnd('publish'); S.pkg = m.ok ? { ok: true, dpi: m.dpi || 300, tiff: !!m.tiff, fonts: !!m.fonts, folder: m.folder, files: m.files || [], notes: (m.notes || []).concat(m.strobe ? ['STROBE-MR checklist: ' + m.strobe.filled + ' items filled from your study, ' + m.strobe.partly + ' partly filled, ' + m.strobe.author + ' for you to write. Add page and line numbers before submission.'] : []), simulated: !!m.simulated } : { ok: false, msg: m.msg }; render(); break;
    case 'rstudio': if (m.opened) { if (!S.rsNote) { S.rsNote = true; S.dialog = { title: 'Sent to RStudio', body: 'VERIFY_IN_R.R is opening in RStudio. Click the Source button at the top right of the script. It runs your saved scripts on a copy and tells you whether every number matches MR Studio. You do not need to copy anything or set a working folder, and your saved results are never changed.\n\nIf RStudio shows "Error while opening file", it is usually stuck after a long session: quit it with Cmd+Q (Ctrl+Q on Windows) and click the button again.', buttons: [{ label: 'Close', a: 'dialog_close', primary: true }] }; render(); } } else if (!m.opened) { S.dialog = { title: 'RStudio was not found', body: 'MR Studio looked in the usual places and did not find RStudio. The check is a normal R file (shown below), so you can open it in any editor and run it in any R: source it and it does the rest. It writes only into its own new folder, so your saved results are not changed.', mono: m.script, buttons: [{ label: 'Close', a: 'dialog_close' }, { label: 'Open the check script in a text editor', a: 'open_script', v: (curPair() || {}).folder, primary: true }] }; render(); } break;
    case 'other_window': S.notice = { kind: 'err', msg: 'The study "' + m.name + '" is also open in another window of MR Studio. Work in one window only and close the other: what you choose or write in one replaces what was chosen or written in the other.' }; render(); break;   // Round 136 (A-510)
    case 'compare': S.cmp = m; S.cmpBusy = null; render(); break;
    case 'instruments': if (curPair() && m.folder === curPair().folder) { S.inst = m.rows; if (S.screen === 'outliers') render(); } break;
    case 'outliers_done': S.outBusy = false; S.sensBusy = false; liveEnd('outliers'); if (m.ok) { S.outl[m.parent] = m.res; if (S.outlOld) delete S.outlOld[m.parent]; (m.recs || []).forEach((rec) => { S.sens = S.sens.filter((x) => !(x.parent === rec.parent && JSON.stringify(x.remove) === JSON.stringify(rec.remove))).concat([rec]); }); Object.assign(S.payloads, m.payloads || {}); if (m.sens) setsTake([].concat(m.sens), [].concat(m.outliers || [])); S.notice = (S.outlOld || {})[m.parent] ? { kind: 'ok', msg: 'The outlier analysis has ended. ' + SET_OLD.replace('this set belongs', 'it belongs') } : { kind: 'ok', msg: 'Done. Each eligible set is saved as its own sensitivity analysis with its scripts and replay check. Review the rule\'s choice below.' }; } else { S.notice = { kind: 'err', msg: m.msg }; } render(); break;
    case 'outlier_lookup_done': S.lkBusy = false; if (m.ok) S.outl[m.parent] = m.res; else S.notice = { kind: 'err', msg: m.msg }; render(); break;
    case 'outliers_chosen': S.outl[m.parent] = m.res; render(); break;
    // Round 119 (I-275): the traits to download (need) and the linked complete GWAS were dropped here, so the card said "here" with no button
    case 'full_status': S.fullst = S.fullst || {}; S.fullst[m.folder] = { ok: !!m.ok, why: m.why || '', need: [].concat(m.need || []), linked: [].concat(m.linked || []) }; render(); break;
    case 'mv_review': S.mvrev = S.mvrev || {}; S.mvrev[m.folder] = m.error ? { error: m.error } : { rows: m.rows || [], lasso: m.lasso || [], q_total: m.q_total, df: m.df, n: m.n }; render(); break;
    case 'sens_done': { const par = (m.ok && m.rec && m.rec.parent) || (curPair() || {}).folder || ''; S.sensLast = Object.assign({}, S.sensLast); const kk = (m.rec && m.rec.kind) || S.sensBusy; S.sensLast[kk + '|' + par] = { kind: kk, ok: !!m.ok, msg: m.msg || '', folder: m.ok ? m.rec.folder : null, label: m.ok ? m.rec.label : '', not_run: m.ok ? (m.rec.not_run || []) : [] }; } if (!m.more) { S.sensBusy = false; liveEnd('sens'); } if (m.ok) { S.sens = S.sens.filter((x) => !(x.parent === m.rec.parent && x.kind === m.rec.kind && JSON.stringify(x.remove) === JSON.stringify(m.rec.remove))).concat([m.rec]); S.payloads[m.rec.folder] = m.payload; calLearn(m.payload); if (m.sens) setsTake([].concat(m.sens), [].concat(m.outliers || [])); const fl = [].concat((m.payload && m.payload.failed) || []); S.notice = setOld(m.rec.folder) ? { kind: 'ok', msg: 'Done: ' + (plainLbl(m.rec.label) || 'the sensitivity analysis') + '. ' + SET_OLD } : { kind: 'ok', msg: 'Done: ' + (plainLbl(m.rec.label) || 'the sensitivity analysis') + (m.reused ? ' (the same settings had been run before, so the saved result was used)' : '') + '. It is saved in its own folder, with its scripts and replay check, and its row is in the Comparison table.' + (fl.length ? ' Did not finish: ' + fl.map((f) => (f.method_name || f.method) + ', ' + (f.reason || 'it stopped with an error')).join('; ') + '.' : '') }; } else { S.notice = { kind: 'err', msg: m.msg }; } render(); if (!m.more && S.scrQueue && S.scrQueue.length && S.screen) { S.sensBusy = 'screen'; send('run_sens', S.scrQueue.shift()); }   // Round 119 (I-118 N): the next saved choice, one after another
      break;
    case 'scale_counts_done': S.scaleBusy = null; if (m.ok) { if (S.scaleMan) delete S.scaleMan[m.id]; S.scaleMsg = ''; S.notice = { kind: 'ok', msg: 'Counts saved with their source. Check k, tick that you checked them, then convert.' }; valAsk(); } else S.scaleMsg = m.msg || 'The counts were not saved.'; render(); break;   // Round 119 (I-294)
    case 'scale_done': { const o = ((S.valid && S.valid.scale) || []).find((x) => x.id === m.id), n = o ? o.name : String(m.id || '').replace(/^lib:/, '');   // Round 119 (I-291, option 3)
      S.scaleBusy = null; S.lib = m.items || S.lib; if (m.catalogue) S.cat = m.catalogue; S.scaleMsg = m.ok ? '' : (m.msg || 'The conversion did not finish.');
      if (m.ok) { S.notice = { kind: 'ok', msg: (m.undo ? 'Conversion undone: ' + n + ' has its original 0/1-scale values again.' : n + ' was converted to log odds ratios.') + ' Pairs already run keep their results, marked on Results, until they are run again.' }; prepAgain(true); eafStale(S.pairs); if (S.screen === 'check') go('check'); valAsk(); }
      render(); break; }
    case 'eaf_filled': S.eafBusy = null; S.lib = m.items || S.lib; if (m.catalogue) S.cat = m.catalogue; prepAgain(true); eafStale(S.pairs); if (S.screen === 'check') go('check'); S.notice = { kind: 'ok', msg: m.note }; render(); break;   // Round 116 (I-26): the Check is rebuilt with the new frequencies
    case 'library': S.lib = m.items || []; if (m.problems) S.problems = [].concat(m.problems); S.tmpls = m.templates || []; if (m.catalogue) S.cat = m.catalogue; if (S.screen === 'library') render(); break;
    case 'import_head': { if (!S.imp) S.imp = impNew(); const I = S.imp; I.busy = false; I.head = { name: m.name, size: m.size, sep: m.sep, columns: m.columns, rows: m.rows }; I.mapping = {}; I.conf = {}; I.why = {};
      Object.keys(m.suggest || {}).forEach((k) => { I.mapping[k] = m.suggest[k].column; I.conf[k] = m.suggest[k].confidence; I.why[k] = m.suggest[k].why; });
      I.facts.frq = I.mapping.eaf ? 'eaf' : 'none'; I.tmpl = m.template || null; S.notice = null; I.step = 2;
      const hn = m.hints || {}; ['frq', 'p_scale', 'scale', 'build', 'eaf_fill'].forEach((k) => { if (hn[k]) I.facts[k] = hn[k]; }); I.hints = hn;   // Round 77: suggested from the headings, shown and changeable
      I.head.notes = [].concat(m.notes || []); I.head.sheets = m.sheets ? [].concat(m.sheets) : null; I.head.sheet = m.sheet || null; if (S.screen === 'import') renderTop(); else render(); break; }
    case 'import_error': if (S.imp) { S.imp.busy = false; S.imp.refused = true; } S.notice = { kind: 'err', msg: m.msg }; render(); break;
    case 'import_report': if (S.imp) { S.imp.report = { ok: m.ok, errors: [].concat(m.errors || []), warnings: [].concat(m.warnings || []), changes: [].concat(m.changes || []), stats: m.stats || {} }; render(); } break;
    case 'import_saved': if (S.imp) { S.imp.saving = false; S.imp.saved = { rec: m.rec, template: m.template }; } if (m.rec && m.rec.trait) pendAdd(m.rec.trait, m.rec.role || (m.rec.facts || {}).role, (S.imp && S.imp.fromKey) || S.backKey); S.lib = m.items || []; S.tmpls = m.templates || []; if (m.catalogue) S.cat = m.catalogue; render(); break;
    case 'study_open_failed': S._opening = null; if (S.notice && S.notice.opening) S.notice = null; S.dialog = { title: 'This study could not be opened', body: m.msg + '\n\nNothing was changed. You can look at the folder yourself, or start a new study.', mono: S.root + '/' + m.name, danger: true, buttons: [{ label: 'Close', a: 'dialog_close' }, { label: 'Show folder', a: 'study_folder', v: m.name, primary: true }] }; render(); break;
    case 'bidir_cml': liveEnd('results'); S.bcml = m.rows || []; S.bcmlErr = m.errors || {}; S.bcmlMsg = m.msg || ''; render(); break;   // Round 119 (I-276): msg was dropped
    case 'ldsc': S.ldsc = S.ldsc || {}; S.ldsc[m.folder] = { rows: m.rows || [], msg: m.msg || '', text: m.text || '', anc: m.anc || null, ldref: m.ldref || null }; render(); break;
    case 'ldsc_ref': S.ldscRef = m.status; ldscPoll(); render(); break;
    case 'cause': S.cause = S.cause || {}; S.cause[m.folder] = { rows: m.rows || [], msg: m.msg || '', job: m.job || {}, panel: !!m.panel, anc: m.anc || null, ldref: m.ldref || null, ties: m.ties || '' }; causePoll(m.folder); render(); break;
    case 'mrapss': S.apss = S.apss || {}; S.apss[m.folder] = { rows: m.rows || [], msg: m.msg || '', job: m.job || {}, ldsc_official: !!m.ldsc_official, panel: !!m.panel, anc: m.anc || null, ldref: m.ldref || null }; mrapssPoll(m.folder); render(); break;
    case 'mrlap': S.mrlap = S.mrlap || {}; S.mrlap[m.folder] = { rows: m.rows || [], msg: m.msg || '', job: m.job || {}, ldsc_official: !!m.ldsc_official, anc: m.anc || null, ldref: m.ldref || null }; mrlapPoll(m.folder); render(); break;
    case 'lhcmr': S.lhc = S.lhc || {}; S.lhc[m.folder] = { rows: m.rows || [], msg: m.msg || '', status: m.status || {}, anc: m.anc || null, text: m.text || '', options: m.options || [], memory: m.memory || {} }; lhcPoll(m.folder); render(); break;
    case 'mediation': liveEnd('results'); S.medErr = ''; S.medRes = (m.rows && m.rows.length) ? { rows: m.rows, spec: m.spec } : null; render(); break;
    case 'mvcov_head': { const cols = m.columns || [], lc = (x) => String(x).toLowerCase(); S.mvc = { name: m.name, columns: cols, busy: false,
      cols: S.ex.map((e) => { const n = lc((((S.cat && S.cat.exposures) || []).find((x) => x.id === e) || {}).name || e); return cols.find((c) => lc(c) === n || lc(c) === lc(e)) || ''; }) }; S.notice = null; render(); break; }
    case 'mvcov_error': S.mvc = null; err(m.msg); break;
    case 'mvcov_saved': S.mvcov = m.mvcov || []; S.mvc = null; render(); break;
    case 'error': if (m.job) {   // Round 119 (I-225): a background task that did not start or ended without a result; Retry starts it again
        Object.keys(S.lives).forEach((g) => { if (S.lives[g].open) S.lives[g].stopped = true; });   // Round 119 (I-230): its box says STOPPED, not DONE
        jobBusy(m.job_t, false, m.msg);   // Round 119 (I-236): every card waiting on that kind of task stops waiting, not only the earlier-studies card
        liveEndAll(S.run && S.run.state === 'running' && m.job_t === 'run_pair' ? 'run' : null); if (S.mvc) S.mvc.busy = false; S.sensBusy = false; S.outBusy = false; S.lkBusy = false; S.eafBusy = null; if (S.rm) S.rm.busy = false;
        S.notice = { kind: 'err', msg: m.msg, log: [].concat(m.log || []), job: m.retry ? m.job : '', job_t: m.job_t || '', sid: m.sid }; render(); break; }
      // Round 119 (I-389): a background task that failed names itself; only the cards waiting on it stop, and every other task, a run
      // included, carries on (before, any failure ended every progress box and every waiting card of the screen)
      if (m.job_t && JOB_END[m.job_t]) { const g = LIVE_GROUP[m.job_t]; if (g && S.lives[g] && S.lives[g].open && !(g === 'run' && S.run && S.run.state === 'running')) { S.lives[g].stopped = true; liveEnd(g); }
        jobBusy(m.job_t, false, m.msg); S.notice = { kind: 'err', msg: m.msg }; render(); break; }
      if (S.pj) { S.pj.err = m.msg; S.pj.sent = false; render(); break; } if (S.rm && S.rm.busy) { S.rm.busy = false; S.rm.err = m.msg; render(); break; }   // Round 115: shown in the open window
      if (/^A run is already going on in /.test(m.msg || '') && S.run && !(S.run.results || []).some((x) => x)) { S.run = null; liveEndAll('run'); go('methods'); err(m.msg); break; }   // Round 83: one study runs at a time
      if (S.eafBusy) window.scrollTo(0, 0);   // Round 123 (I-494): the message is at the top of the page, the button far below it
      liveEndAll(S.run && S.run.state === 'running' ? 'run' : null); if (S.mvc) S.mvc.busy = false; S.sensBusy = false; S.outBusy = false; S.lkBusy = false; S.eafBusy = null; if (S.imp) S.imp.saving = false; err(m.msg); break;
    case 'ogw_state': S.ogw.token = m.token || { set: false }; S.ogw.cat = m.catalogue || { have: false }; S.ogw.offline = !!m.offline; if (S.screen === 'library' || S.screen === 'settings' || S.screen === 'setup') render(); break;
    case 'ogw_token': S.ogw.tokBusy = false; if (m.ok) S.ogw.token = m.token || { set: false }; S.ogw.tokMsg = { ok: !!m.ok, text: m.msg }; render(); break;
    case 'pair_figs': S.figs = S.figs || {}; plyLoad();   // Round 119 (I-346): plotly.js is loaded as a file (mrs-lib/plotly.min.js), not sent over the websocket
      if (!figWanted(m)) { render(); break; }   // Round 136 (A-504)
      S.figs[m.folder] = m.ok ? { figs: m.figs || [], inter: m.inter || [], failed: [].concat(m.failed || []) } : { msg: m.msg }; render(); break;   // Round 109; Round 119 (I-344): the figures that could not be drawn
    case 'power_res': S.pw = S.pw || {}; S.pw.busy = false; if (m.ok) { S.pw.res = m.res; S.pw.msg = ''; } else S.pw.msg = m.msg; render(); break;   // Round 109
    case 'ogw_token_tested': S.ogw.tokBusy = false; S.ogw.tokMsg = { ok: !!m.ok, text: m.msg }; render(); break;
    case 'ogw_cat': S.ogw.busyCat = false; if (m.ok) { S.ogw.cat = m.status; S.newer = undefined; S.notice = { kind: 'ok', msg: 'The catalogue is saved on this computer: ' + Number(m.status.n).toLocaleString() + ' datasets.' + (m.status.n_newer > 0 ? ' ' + m.status.n_newer + (m.status.n_newer === 1 ? ' newer dataset matches' : ' newer datasets match') + ' a trait in your studies; see Home.' : '') }; ogwSearch(); } else S.notice = { kind: 'err', msg: m.msg }; render(); break;
    case 'trait_sug': if (S.imp && S.imp.facts && m.q === S.imp.facts.source_trait) { S.imp.tsug = { q: m.q, rows: m.rows || [] }; const ae = document.activeElement; focusId = ae && ae.id === 'f_strait' ? 'f_strait' : null; render(); focusId = null; } break;   // Round 119 (I-132)
    case 'newer_list': S.newer = m.data || { rows: [] }; if (S.screen === 'home') render(); break;   // Round 119 (I-156)
    case 'journal_presets': S.jpre = Array.isArray(m.data) ? m.data : []; S.jpErr = m.error || ''; if (!m.error) { S.jpEdit = null; if (S.jpRename && S.journal === S.jpRename[0]) S.journal = S.jpRename[1]; } S.jpRename = null; if (S.journal && !S.jpre.some((p) => p.name === S.journal)) S.journal = null; if (S.screen === 'export') render(); break;   // Round 119 (I-154)
    case 'newer_created': if (m.ok) { S.newerMsg = null; S.notice = { kind: 'ok', msg: 'The comparison study "' + m.name + '" is set up with the newer dataset and is ready to run. The original study is unchanged.' }; openStudy(m.name, 'auto'); } else { S.newerMsg = m.msg; render(); } break;
    case 'verify_progress': { S.ver = S.ver || {}; S.ver.prog = m; if (S.screen === 'home') render(); break; }   // Round 119 (I-149)
    case 'verify_done': { const V = S.ver = S.ver || {}; V.busy = false; V.prog = null; V.res = m.ok ? m : { msg: m.msg }; if (S.screen === 'home') render(); break; }
    case 'runs_list': { const C = S.cr = S.cr || {}; C.loading = false; C.runs = m.ok ? (m.runs || []) : []; C.msg = m.ok ? '' : m.msg; if (S.screen === 'results') render(); break; }   // Round 119 (I-152)
    case 'runs_compared': { const C = S.cr = S.cr || {}; if (m.key !== C.key) break; C.busy = false; C.res = m.ok ? m : { key: m.key, msg: m.msg }; if (S.screen === 'results') render(); break; }
    case 'grid_options': { const G = gridState(m.folder); if (m.seq !== G.seq) break; if (!m.ok) { G.msg = m.msg; G.opt = null; } else { Object.assign(G, { opt: m.opt, sel: m.sel || G.sel, labels: m.labels, n: m.n, left: m.left, secs: m.secs, max: m.max, view: m.view || G.view, stale: m.stale, msg: G.busy ? G.msg : '' }); } if (S.screen === 'results') render(); break; }   // Round 119 (I-147)
    case 'grid_progress': { const G = gridState(m.folder); G.prog = m; if (S.screen === 'results') render(); break; }
    case 'grid_options_step': { const G = gridState(m.folder); if (m.seq !== G.seq) break; G.step = m; G.heard = Date.now(); if (S.screen === 'results' && !G.opt) render(); break; }   // Round 119 (I-342)
    case 'grid_done': { const G = gridState(m.folder); G.busy = false; G.prog = null; G.msg = m.ok ? (m.stopped ? 'Stopped. The finished combinations are saved; run again to continue.' : '') : m.msg; if (m.view) G.view = m.view; gridAsk(m.folder); break; }
    case 'reviewer': if (!S.rev || m.key !== S.rev.key) break; S.rev = { busy: false, key: m.key, msg: m.ok ? '' : m.msg, rows: m.ok ? (m.rows || []) : [] }; if (S.screen === 'export') render(); break;   // Round 119 (I-139)
    // Round 119 (I-236): a result for an older selection still ends the wait (after a Retry the selection may have changed)
    case 'prior': { if (m.key && m.key !== S.priorKey) { if (S.prior && S.prior.busy) { S.prior.busy = false; render(); } break; } if (!m.ok) { S.prior = Object.assign(S.prior || {}, { busy: false, msg: m.msg }); render(); break; } S.prior = Object.assign(S.prior || {}, { busy: false, msg: '', res: m.res, key: S.priorKey }); priorAutoRun(m.res); if (['question', 'data', 'export'].indexOf(S.screen) >= 0) render(); break; }   // Round 119 (I-138); I-317: also on Data, which shows the card too
    case 'exl': { const X = S.exl = S.exl || {}; if (!m.ok) { X.msg = m.msg; render(); break; } X.lists = m.lists || []; X.version = m.version; if (m.key && m.members) { X.members = m.members; X.membersKey = m.key; } render(); break; }   // Round 119 (I-137)
    case 'exl_progress': if (S.exl) { S.exl.i = m.i; S.exl.total = m.total; S.exl.cur = m.trait; render(); } break;
    case 'exl_done': { const X = S.exl = S.exl || {}; X.busy = false; if (!m.ok) { X.msg = m.msg; render(); break; } if (m.catalogue) S.cat = m.catalogue; if (m.items) S.lib = m.items; const got = (m.got || []).map((n) => 'lib:' + n); S.ex = Array.from(new Set((S.ex || []).concat(got))); X.done = { got: got.length, failed: m.failed || [], stopped: !!m.stopped }; X.msg = m.note || ''; render(); break; }
    case 'design_dag': S.dag = { key: m.key, svg: m.svg || '', msg: m.msg || (m.svg ? '' : 'The diagram could not be drawn.') }; if (S.screen === 'question') render(); break;   // Round 119 (I-133)
    case 'ogw_cmp': S.ogw.cmpBusy = false; S.ogw.cmp = { ok: !!m.ok, res: m.res, msg: m.msg }; render(); break;   // Round 119 (I-151)
    case 'ogw_aka': if (m.q === S.ogw.q) { S.ogw.aka = { q: m.q, rows: m.aka || [], none: m.none || 0, note: m.note || '', accessed: m.accessed || '' }; const ae = document.activeElement; focusId = ae && (ae.id === 'oq' || ae.id === 'ogw_minn') ? ae.id : null; render(); focusId = null; } break;   // Round 119 (I-132)
    case 'ogw_results': if (m.q === S.ogw.q || m.q == null) { S.ogw.busySearch = false; S.ogw.res = m.rows || []; S.ogw.total = m.total || 0; S.ogw.hidMr = m.hidden_mr || 0; S.ogw.sug = m.suggest || null; clearTimeout(S._akaT); if (m.suggest && m.q) S._akaT = setTimeout(() => { if (S.ogw.q === m.q && !(S.ogw.aka && S.ogw.aka.q === m.q)) send('ogw_aka', { q: m.q, pop: S.ogw.pop, min_n: numIn(S.ogw.minN, true) || 0, mr_only: S.ogw.mr, kind: S.ogw.kind }); }, 1200); const ae = document.activeElement; focusId = ae && (ae.id === 'oq' || ae.id === 'ogw_minn') ? ae.id : null; render(); focusId = null; } break;
    case 'live': liveAdd(m.msg, m.why, m.act); render(); break;
    case 'live_end': if (LIVE_PREP.indexOf(m.act) < 0 && m.act !== 'run_all') liveEnd(LIVE_GROUP[m.act] || 'other'); break;   // Round 80: the engine marks the end of every action
    case 'fullgwas_plan': if (S.fg && S.fg.id === m.id) { S.fg.busy = false; if (m.ok) S.fg.plan = m.plan; else S.fg.msg = m.msg; render(); } break;
    case 'fullgwas_jobs': { const before = (S.fgjobs || []).filter((j) => j.state === 'done').length; S.fgjobs = [].concat(m.jobs || []);
      const was = S.fgSeen; S.fgSeen = {}; pendLoad(); S.fgjobs.forEach((j) => { if (j.state !== 'done') return; S.fgSeen[j.key] = 1; if (was && !was[j.key] && !S.fgFor[j.key]) dsNew(j.name || j.trait); });   // Round 134 (A-382)
      S.fgjobs.forEach((j) => { const f = j.state === 'done' && S.fgFor[j.key]; if (f) { delete S.fgFor[j.key]; pendPush(f.k, j.name || j.trait, 'either', f.hint, true); } });   // I-46
      if (m.items) S.lib = m.items; if (m.catalogue) S.cat = m.catalogue;
      if (S.fgjobs.filter((j) => j.state === 'done').length !== before) { S.fullst = {}; if (!m.items) send('library', {}); }
      if (S.fgjobs.filter((j) => j.state === 'done').length !== before && mvoPairs().length) mvoAsk();   // Round 116: a finished download lets the correlation be calculated   // a finished complete GWAS can change what pairs can run
      if (S.fg && S.fg.busy && S.fg.plan) { S.fg.busy = false; if (m.started) S.fg = null; else if (m.msg) S.fg.msg = m.msg; }
      else if (m.msg && !S.vcf) S.notice = { kind: 'err', msg: m.msg };
      if (S.vcf && S.vcf.busy) { S.vcf.busy = false; if (m.vcf_started) { S.vcf = null; S.imp = null; go('library'); } else if (m.msg) S.vcf.msg = m.msg; }
      fgPoll(); render(); break; }
    case 'vcf_head': { if (S.imp) S.imp.busy = false; const base = String(m.name || '').replace(/\.vcf(\.b?gz)?$/i, '');
      S.vcf = { head: m, name: base, anc: 'EUR', kind: m.kind || 'continuous', ncase: m.ncase || '', ncontrol: m.ncontrol || '', n: '', msg: '', busy: false }; render(); break; }
    case 'ogw_dl': liveEnd('ogw'); if (m.ok) S.newer = undefined; ogwDone(m); break;   // Round 119 (I-156): a download can make a comparison study possible
    case 'ogw_checked': { liveEnd('ogw'); S.ogw.busyDl = false; const P = S.ogw.panel; if (P) { P.checking = false; if (P.msg === OGW_WAIT) P.msg = ''; if (m.sig === ogwSig(P)) { P.check = { sig: m.sig, ok: !!m.ok, res: m.res, msg: m.msg };
      if (m.ok) { const set = P.role === 'exposure' ? { where: P.where, p: P.p, r2: P.r2, kb: P.kb, pop: P.pop, snps: P.snps, lsrc: P.lsrc } : { exposure: P.exposure, proxies: P.proxies, rsq: P.rsq, maf: P.maf };
        P.hist = (P.hist || []).filter((h) => h.sig !== m.sig).concat([{ sig: m.sig, res: m.res, set: set }]).slice(-6); } } } render(); break; }
    case 'name_error': S.err = m.msg; render(); break;
    case 'settings_info': S.info = m.info; if (S.screen === 'settings') render(); break;
    case 'diagnostics': S.diagRun = m.items; S.diagBusy = false; if (S.screen === 'settings') render(); break;
    case 'lab_download': { const a = document.createElement('a'); a.href = m.url; a.download = m.name || ''; document.body.appendChild(a); a.click(); a.remove(); break; }   // Round 119 (I-145)
    case 'guide_url': { const w = window.open(m.url, '_blank'); if (w) w.opener = null; else { S.notice = { kind: 'ok', msg: 'Your browser blocked the new tab. The guide is at ' + new URL(m.url, location.href).href }; render(); } break; }
    case 'folder_picked': if (m.purpose === 'verify') { S.ver = S.ver || {}; if (m.ok && m.path) { S.ver.path = m.path; S.ver.res = null; } else if (!m.ok) S.ver.res = { msg: m.msg }; render(); break; } if (m.ok && m.path) { const fe = document.getElementById('folder'); if (fe) fe.value = m.path; S.folderErr = null; send('set', { key: 'studies_root', value: m.path }); } else if (!m.ok) { S.folderErr = m.msg; render(); } break;   // Round 106: the picked path goes into the box; Round 119 (I-382): and is saved at once (the engine checks it as Save did)
    case 'bg_finished': if (S.study && S.study.name === m.study) { S.orphan = []; S.dialog = { title: 'The background analysis has finished', body: 'Its results are saved and shown on Results. If some pairs of the study were not run yet, go to Methods and press Run analysis: the pairs already saved are reused and only the rest are calculated.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; if (!S.run || S.run.state === 'done') openStudy(m.study, 'results'); else render(); } break;   // Round 107; Round 119 (I-383): the study is read again, so Results opens with the new results instead of staying locked
    case 'set_ok': S.settings = m.settings; S.root = m.root; if (m.problems) S.problems = [].concat(m.problems); S.editFolder = false; S.folderErr = null; if (S.screen === 'settings') { send('settings_info'); } render(); break;
    case 'set_err': if (m.key === 'studies_root') { S.folderErr = folderWhy(m.msg); render(); } else err(m.msg); break;
  }
}
// Round 109: a P cut point as people write it (5e-6, not 0.000005 or 5e-06); 0.05 and 0.001 stay as they are.
function fmtThr(x) { const v = Number(x); if (!isFinite(v)) return String(x == null ? '' : x); if (v > 0 && v < 1e-3) { let e = Math.floor(Math.log10(v) + 1e-9), m = Number((v / Math.pow(10, e)).toPrecision(3)); if (m >= 10) { m = m / 10; e += 1; } return m + 'e' + e; } return String(v); }
// Round 109: the publication of a dataset (author, year, PMID) for the Data library
function libPub(r) { const s = (r && r.source) || {}, f = (r && r.facts) || {}, a = String(s.author || f.author || '').split(/[ ,]/)[0], y = String(s.year || f.year || '').replace(/\.0+$/, ''), p = String(s.pmid || f.pmid || '').replace(/^PMID:? */i, '');
  return [[a, y].filter(Boolean).join(' '), /^[0-9]+$/.test(p) ? 'PMID ' + p : ''].filter(Boolean).join(', '); }
function editableTarget(t) { return !!(t && (t.isContentEditable || (t.tagName === 'TEXTAREA') || (t.tagName === 'INPUT' && !/^(button|checkbox|radio|submit|reset|file|range|color)$/i.test(t.type || '')))); }
// Round 109: Backspace or Delete outside a text field, F5, Ctrl/Cmd+R and Alt/Cmd+arrow (or [ and ]) would reload the window or go back in its history,
// which restarted the analysis engine; they now do nothing outside text fields (Backspace and Delete still edit text).
function blockNavKey(e) { const k = e.key, mod = e.ctrlKey || e.metaKey;
  const nav = ((k === 'Backspace' || k === 'Delete') && !editableTarget(e.target)) || k === 'F5' || k === 'BrowserBack' || k === 'BrowserForward' || k === 'BrowserRefresh' || (mod && (k === 'r' || k === 'R')) ||
    ((e.altKey || e.metaKey) && (k === 'ArrowLeft' || k === 'ArrowRight') && !editableTarget(e.target)) || (e.metaKey && (k === '[' || k === ']'));
  if (nav) e.preventDefault(); return nav; }
document.addEventListener('DOMContentLoaded', function () {
  // Round 119 (I-242): the time of the user's last click, for uiRestore; (I-253) and the card it was in, kept in view across the render
  const r = $root(); r.addEventListener('click', (e) => { S._lastAct = Date.now(); S._lastActEl = e.target; }, true); r.addEventListener('click', onClick); r.addEventListener('input', onInput); r.addEventListener('change', onChange);
  document.addEventListener('pointerdown', function () { PTR.down = true; PTR.at = Date.now(); }, true);   // Round 113
  const ptrUp = function () { if (!PTR.down) return; PTR.down = false; if (PTR.pending) { PTR.pending = false; setTimeout(render, 0); } };
  document.addEventListener('pointerup', ptrUp, true); document.addEventListener('pointercancel', ptrUp, true); window.addEventListener('blur', ptrUp);
  // Round 136 (A-460): a file above 2 GB, the limit of the upload in app.R, is refused here with the reason; before, the window stayed on "reading"
  document.addEventListener('change', function (e) { const t = e.target, f = t && ['impfile', 'mvcovfile', 'verifyfile'].indexOf(t.id) >= 0 && t.files && t.files[0]; if (!f || f.size <= FILE_MAX) return;
    e.stopImmediatePropagation(); e.preventDefault(); t.value = ''; if (S.imp) S.imp.busy = false; S.notice = { kind: 'err', msg: '"' + f.name + '" has ' + (f.size / 1073741824).toFixed(1) + ' GB. Files of up to 2 GB can be imported here. Compress the file (.gz), or keep only the columns that are needed, and choose it again.' }; render(); }, true);
  document.addEventListener('change', function (e) { if (e.target && e.target.id === 'impfile' && S.imp) { S.imp.busy = true; S.notice = null; render(); } });
  // Round 115: the filters of the Studies list, and "Move to" for the selected studies
  document.addEventListener('change', function (e) { const t = e.target, k = { f_sk: 'sk', f_sx: 'sx', f_so: 'so', f_sd: 'sd', f_ss: 'ss' }[t && t.id];
    if (k) { S[k] = t.value; render(); return; }
    if (t && t.id === 'mv_to' && t.value) { const ids = picked('studies'), v = t.value; t.value = ''; if (!ids.length) return; if (v === '+') { S.pj = { mode: 'new', name: '', err: null, move: ids }; render(); } else send('study_move', { ids: ids, project: v === '~' ? '' : v }); } });
  stDnD($root());
  // Round 137 (A-574): another pair in the power box redraws it; the typed effect stays when both outcomes have the same scale
  document.addEventListener('change', function (e) { if (!e.target || e.target.id !== 'pw_i') return; const P = S.pw = S.pw || {}, ok = (S.facts || []).filter((x) => !x.simulated && !(x.ledger && x.ledger.mv)), a = ok[P.i || 0], b = ok[Number(e.target.value)]; if (!b) return;
    const g = (id, k) => { const el = document.getElementById(id); if (el) P[k] = el.value; }; g('pw_eff', 'effect'); g('pw_bols', 'bols'); g('pw_alpha', 'alpha'); g('pw_target', 'target'); if (!a || a.scale !== b.scale) { P.effect = ''; P.bols = ''; } P.i = Number(e.target.value); P.msg = ''; render(); });
  document.addEventListener('change', function (e) { if (e.target && e.target.id === 'mv_cmp_m') { S.mvcmpM = e.target.value; render(); } });   // Round 75c
  document.addEventListener('keydown', function (e) {
    if (blockNavKey(e)) return;   // Round 109: keys never reload the window or go back
    if (e.key === 'Escape' && S.themeMenu) { S.themeMenu = false; render(); const b = $root().querySelector('[data-a="theme_menu"]'); if (b) b.focus({ preventScroll: true }); e.preventDefault(); return; }
    let modal = $root().querySelector('[aria-modal="true"]'); const y = window.scrollY || 0;
    if ((e.key === 'Escape' || e.key === 'Enter') && modal && !S.lost && parCommit(e.target) === false && e.key === 'Enter') { e.preventDefault(); return; }
    if (e.key === 'Escape' && modal && !S.lost) { e.preventDefault(); escClose(y); return; }
    modal = $root().querySelector('[aria-modal="true"]');
    if (e.key === 'Tab' && modal) {
      const f = Array.prototype.filter.call(modal.querySelectorAll('button,[href],input,select,textarea,[tabindex="0"]'), function (x) { return !x.disabled && x.offsetParent !== null; });
      if (!f.length) return; const first = f[0], last = f[f.length - 1];
      if (!modal.contains(document.activeElement)) { e.preventDefault(); first.focus(); }
      else if (e.shiftKey && document.activeElement === first) { e.preventDefault(); last.focus(); }
      else if (!e.shiftKey && document.activeElement === last) { e.preventDefault(); first.focus(); }
      return;
    }
    if (e.key === 'Enter' && modal && e.target && e.target.tagName === 'INPUT' && e.target.type !== 'checkbox' && e.target.type !== 'radio') {   // Round 136 (A-451): Enter on a tick box pressed the main button
      const c = modal.querySelector('.cta'); if (c) { e.preventDefault(); if (!c.disabled && c.style.pointerEvents !== 'none') { const back = e.target.getAttribute('data-param') ? pageStays(y) : null; c.click(); if (back) back(); } return; } }
    if ((e.key === 'Enter' || e.key === ' ') && e.target && e.target.getAttribute && e.target.getAttribute('role') === 'button' && e.target.tagName !== 'BUTTON') { e.preventDefault(); e.target.click(); }
  });
  jQuery(document).on('shiny:connected', function () { send('init'); });
  Shiny.addCustomMessageHandler('ev', route);   // Round 83: news tagged with another study goes to that study
  Shiny.addCustomMessageHandler('evraw', (o) => { let m; try { m = JSON.parse(o.j); } catch (e) { return; } m._study = o.s; route(m); });   // a background job's messages, as it wrote them
  jQuery(document).on('shiny:disconnected', function () { S.lost = true; render(); });
  render();
});
window.__MRS = { S: S, go: go, render: render };
})();
