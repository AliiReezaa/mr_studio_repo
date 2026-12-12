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
  { id: 'mvcml', name: 'MVMR-cML', family: 'Multivariable, pleiotropy-robust', built: true, min: 4, speed: 'seconds', short: 'MVMR-cML', mv: true },
  { id: 'mvgrapple', name: 'MVMR GRAPPLE', family: 'Multivariable, weak-instrument robust', built: true, min: 8, speed: 'seconds', short: 'MVMR GRAPPLE', mv: true },
  { id: 'mvivwme', name: 'MVMR-IVW (measurement error)', family: 'Multivariable', built: true, min: 3, speed: 'instant', short: 'MVMR-IVW (ME)', mv: true },
  { id: 'mvgmm', name: 'MVMR GMM', family: 'Multivariable, weak-instrument robust', built: true, min: 4, speed: 'instant', short: 'MVMR GMM', mv: true },
  { id: 'mvqhet', name: 'MVMR Q-minimisation', family: 'Multivariable, weak-instrument-robust', built: true, min: 4, speed: 'seconds', short: 'MVMR Q-min', mv: true },
  { id: 'ivw_mre', name: 'Inverse-variance weighted', family: 'Core estimator', built: true, min: 2, speed: 'instant', short: 'IVW' },
  { id: 'divw', name: 'Debiased IVW', family: 'Weak-instrument robust', built: true, min: 2, speed: 'instant', short: 'dIVW' },
  { id: 'bwmr', name: 'BWMR', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'BWMR' },
  { id: 'grip', name: 'MR-GRIP', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-GRIP' },
  { id: 'ivw_steiger', name: 'IVW after Steiger filtering', family: 'Sensitivity (instrument filtering)', built: true, min: 3, speed: 'instant', short: 'IVW (Steiger-filtered)' },
  { id: 'mrmix', name: 'MRMix', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'MRMix' },
  { id: 'egger_boot', name: 'MR-Egger (bootstrap)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Egger boot' },
  { id: 'pwm', name: 'Penalised weighted median', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Pen. WM' },
  { id: 'smode_nome', name: 'Simple mode (NOME)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Simple mode NOME' },
  { id: 'wmode_nome', name: 'Weighted mode (NOME)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'Weighted mode NOME' },
  { id: 'rucker', name: 'Rucker model selection', family: 'Diagnostic', built: true, min: 4, speed: 'seconds', short: 'Rucker' },
  { id: 'sign', name: 'Sign concordance test', family: 'Diagnostic', built: true, min: 6, speed: 'instant', short: 'Sign test' },
  { id: 'pivw', name: 'Penalised IVW', family: 'Weak-instrument robust', built: true, min: 3, speed: 'seconds', short: 'pIVW' },
  { id: 'grapple', name: 'GRAPPLE', family: 'Weak-instrument robust', built: true, min: 8, speed: 'seconds', short: 'GRAPPLE' },
  { id: 'ppmr', name: 'PPMR (correlated instruments)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'PPMR' },
  { id: 'gsmr', name: 'GSMR (with HEIDI-outlier)', family: 'Pleiotropy-robust', built: true, min: 10, speed: 'seconds', short: 'GSMR' },
  { id: 'mrclust', name: 'MR-Clust', family: 'Diagnostic', built: true, min: 4, speed: 'seconds', short: 'MR-Clust' },
  { id: 'cook', name: "Cook's distance (IVW)", family: 'Diagnostic', built: true, min: 3, speed: 'instant', short: "Cook's distance" },
  { id: 'studres', name: 'Studentized residuals (IVW)', family: 'Diagnostic', built: true, min: 3, speed: 'instant', short: 'Studentized residuals' },
  { id: 'egger_rob', name: 'MR-Egger (robust / penalised)', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'instant', short: 'MR-Egger (robust)' },
  { id: 'hetpen', name: 'Heterogeneity-penalised model averaging', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'HetPen' },
  { id: 'clr', name: 'Conditional likelihood ratio', family: 'Weak-instrument robust', built: true, min: 2, speed: 'instant', short: 'CLR' },
  { id: 'maxlik', name: 'Maximum likelihood', family: 'Core estimator', built: true, min: 3, speed: 'instant', short: 'Max. likelihood' },
  { id: 'cml', name: 'MR-cML', family: 'Pleiotropy-robust', built: true, min: 3, speed: 'seconds', short: 'MR-cML' },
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
const PUB = { 'Nature-family': ['89 mm', '120 to 136 mm', '183 mm'], 'Cell Press': ['85 mm', '114 mm', '174 mm'], 'Elsevier': ['90 mm', '140 mm', '190 mm'], 'Springer': ['84 mm', '129 mm', '174 mm'] };
// Sources of the PUB widths, checked against each publisher's author guidelines on PUB_CHECKED (see spec UI-3 for the links).
const PUB_SRC = { 'Nature-family': 'Nature final submission guidelines', 'Cell Press': 'Cell Press figure guidelines', 'Elsevier': 'Elsevier artwork sizing guidelines', 'Springer': 'Springer artwork guidelines for journals' };
const PUB_CHECKED = '17 November 2026';
const EXPORT_ITEMS = [['scripts', 'Scripts and data tables', 'The R scripts, the analysis data and every result table (CSV), copied for every pair', 'R · CSV', true],
  ['report', 'Full report', 'Summary table, methods, results, figures, limitations and references', 'DOCX · PDF · HTML', true], ['figs', 'Figures', 'Forest and scatter plot for every pair (multivariable: forest plot of the direct effects), at your journal width', 'PDF · SVG · PNG', true],
  ['tables', 'Supplement workbook', 'Estimates, settings and the instruments of every pair', 'XLSX', true], ['text', 'Draft Methods, Results and Limitations', 'Filled with your numbers and settings, ready to edit', 'DOCX', true],
  ['strobe', 'STROBE-MR checklist', 'All 20 items and their sub-items, each marked filled from your study, partly filled, or for you to write', 'DOCX', true], ['refs', 'Citations', 'Every method and tool named in the text, checked against PubMed', 'BibTeX · RIS', true],
  ['capsule', 'Reproducibility capsule', 'Every pair folder with scripts, data, results and the replay check, plus the R version', 'ZIP', true]];

const S = { med: [], medRes: null, screen: 'boot', overlap: {}, ovl: null, theme: 'paper', settings: {}, studies: [], cat: { exposures: [], outcomes: [] }, schemas: {}, study: null, maxStep: 0,
  kind: 'basic', name: '', aim: '', prereg: false, err: null, notice: null, q: '', pthr: '5e-8', factErr: [], ex: [], out: [], pop: 'EUR', methods: ['ivw_mre', 'egger', 'presso', 'radial', 'radegger', 'cook', 'studres'], detOff: [], steiger: true, loo: true, prev: {}, mfilter: 'all',
  params: { ci_level: 0.95, min_f: 0, ivw_model: 'mre_floor' }, outl: {}, outBusy: false, custom: null, facts: null, pairs: [], run: null, payloads: {}, rp: 0, size: 'Double column', pub: null, xsel: ['scripts', 'report', 'figs', 'tables', 'text', 'strobe', 'refs', 'capsule'], pkg: null,
  info: null, diag: null, editFolder: false, folderErr: null, root: '', dialog: null, lost: false, cmp: null, inst: null, sel: [], sens: [], sensBusy: false, lib: [], tmpls: [], imp: null, sq: '', sf: 'all',
  ogw: { token: { set: false }, cat: { have: false }, offline: false, q: '', pop: '', minN: '', kind: 'any', mr: true, res: null, total: 0, busyCat: false, busyDl: false, tokBusy: false, tokMsg: null, panel: null } };
// Round 116: the settings a new study starts with. Nothing typed in one study (Customise values, prevalence, Steiger, leave-one-out,
// methods, covariance tables) may carry into the next one; an opened study loads only its own saved settings.
const PARAM_DEFAULTS = { ci_level: 0.95, min_f: 0, ivw_model: 'mre_floor' };
// Round 116 (I-42): only datasets that hold instruments are offered for an outcome lookup; a complete GWAS (millions of variants) is not
function instrLib(x) { return !!x.usable_as_exposure && !x.complete_gwas && !(x.facts && x.facts.scope === 'genomewide') && !(x.source && x.source.type === 'opengwas_vcf'); }
function freshSettings() { prepReset(); S.valid = null; S.validAsked = false; S.validBusy = false; S.validOpen = false; S.mvov = {}; S.mvfull = {}; S.mvoPrefilled = false; S.mvoConf = null; S.ovlConf = []; S.mvoAsked = false; S.mvoBusy = null; S.mvoTried = {}; S.mvoMsg = {}; S.mvoOpen = false; S.params = Object.assign({}, PARAM_DEFAULTS); S.prev = {}; S.steiger = true; S.loo = true; S.methods = defMethods('basic'); S.detOff = []; S.kind = 'basic'; S.overlap = {}; S.mvcov = []; S.mvc = null; S.sel = []; S.selWhy = null; S.custom = null; }
// Round 116 (I-40): what the preparation and the checks found belongs to one study; it is cleared when another study opens or a new one starts
function prepReset() { S.mvoAcc = {}; S.facts = null; S.feas = null; S.factErr = []; S.revErr = []; S.revNote = []; S.revFailed = []; S.factsBusy = false; S.revBusy = false; S.mvBusy = false; S.medBusy = false; S.oprepBusy = false; }
const PREP_EVS = ['facts', 'feas', 'mv_ready', 'med_ready', 'out_ready', 'bidir_ready'];
const sidNow = () => (S.study ? S.study.name : '');
let focusId = null;
let modalOpen = false, lastTrig = null;
const $root = () => document.getElementById('root');
const esc = (x) => String(x == null ? '' : x).replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
// Round 75d: the Check screen narrates the background work live. Each step the engine reports is typed out, with a one-sentence
// explanation; a pulsing dot and two clocks (the whole check, and the current step) show that the app is still working.
const LIVE_START = ['facts', 'mv_prepare', 'med_prepare', 'bidir_prepare', 'out_prepare', 'run_pair', 'run_all', 'build_package', 'ogw_dl_exposure', 'ogw_dl_outcome', 'ogw_check_exposure', 'ogw_check_outcome', 'run_sens', 'run_ties', 'run_harm', 'mediation', 'bidir_cml', 'run_outliers'];   // Round 75e: every wait
// Round 114: a new live box is drawn at once, so a run never shows the finished box of the run before
const send = (t, p) => { if (S._quiet) { (S._deferred = S._deferred || []).push([t, p]); return; } if (LIVE_START.indexOf(t) >= 0) { const g = LIVE_GROUP[t]; if (!(S.lives[g] && S.lives[g].open)) { liveOpen(g); setTimeout(render, 0); } } Shiny.setInputValue('act', Object.assign({ t: t, nonce: Math.random() }, ['facts', 'feas', 'mv_prepare', 'med_prepare', 'out_prepare', 'bidir_prepare'].indexOf(t) >= 0 ? { sid: S.study ? S.study.name : '' } : {}, p || {}), { priority: 'event' }); };   // Round 116 (I-40): preparation requests carry the study
const C = () => THEMES[S.theme] || THEMES.paper;
const svg = (d, s, sw) => '<svg width="' + (s || 18) + '" height="' + (s || 18) + '" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="' + (sw || 1.8) + '" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="' + d + '"></path></svg>';
const cta = (label, a, v, extra) => '<button type="button" class="cta" data-a="' + a + '" data-v="' + esc(v || '') + '" style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;padding:0 24px;' + (extra || '') + '">' + label + '</button>';
const ghost = (label, a, v, extra) => '<button type="button" data-a="' + a + '" data-v="' + esc(v || '') + '" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px;' + (extra || '') + '">' + label + '</button>';
const H2 = (t) => '<h2 style="margin:0;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">' + t + '</h2>';
const eyebrow = (t) => '<div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:8px">' + t + '</div>';
const h1pair = (a, b) => { const sp = 'min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap'; return '<h1 title="' + esc(a + ' → ' + b) + '" style="margin:0 0 8px;display:flex;align-items:baseline;gap:0.3em;font-size:clamp(22px,2.4vw,32px);line-height:1.2;letter-spacing:-0.025em;font-weight:650"><span style="flex:0 1 auto;' + sp + '">' + esc(a) + '</span><span style="flex:none">→</span><span style="flex:0 1 auto;' + sp + '">' + esc(b) + '</span></h1>'; };
const h1 = (t) => '<h1 style="margin:0 0 8px;font-size:32px;line-height:1.15;letter-spacing:-0.025em;font-weight:650">' + t + '</h1>';
const sub = (t) => '<p style="margin:0;color:var(--mute)">' + t + '</p>';
const num = (x, d) => (x == null || isNaN(x)) ? '' : Number(x).toPrecision(d || 3).replace(/\.?0+$/, (m) => m.indexOf('e') >= 0 ? m : '').replace(/^(-?)0\.0+(\d)/, '$1' + '0.' + '$2');
// Round 117 (I-55, I-62): effects in fixed notation with at least two significant digits (-0.00069, not -6.92e-4; 0.00030, never 0.000);
// scientific notation only below 1e-8 or from 1e5. P values keep their own format (fp).
const fxDig = (a, d) => (a === 0 || !isFinite(a)) ? d : Math.min(8, Math.max(d, 1 - Math.floor(Math.log10(a))));
const fx = (x, d) => { if (x == null || isNaN(x)) return ''; const a = Math.abs(x); if (a !== 0 && (a < 1e-8 || a >= 1e5)) return Number(x).toExponential(2); return Number(x).toFixed(fxDig(a, d == null ? (a < 0.1 ? 4 : 3) : d)); };
// Round 110a: a confidence interval as text; a method without one (PPMR) reads 'no CI' (exp(null) was 1, so it read 1.00 to 1.00).
const CI = (lo, hi, d, ex, fixed) => { const ok = (v) => v != null && v !== '' && isFinite(Number(v)); if (!ok(lo) || !ok(hi)) return 'no CI'; const w = (v) => ex ? Math.exp(Number(v)) : Number(v);
  // Round 117 (I-55): both bounds with the same number of decimals, enough for the smaller one
  const dd = fixed ? d : Math.max(fxDig(Math.abs(w(lo)), d == null ? 3 : d), fxDig(Math.abs(w(hi)), d == null ? 3 : d)), big = (v) => { const a = Math.abs(w(v)); return a !== 0 && (a < 1e-8 || a >= 1e5); };
  const t = (v) => big(v) ? fx(w(v), d) : w(v).toFixed(dd); return t(lo) + ' to ' + t(hi); };
const fp = (p) => p == null || isNaN(p) ? '' : p > 1 || p < 0 ? 'invalid' : (p < 1e-300 ? '< 1e-300' : p < 1e-3 ? Number(p).toExponential(2) : Number(p).toFixed(3));   // Round 91: an underflowed P is '< 1e-300', never 0.00e+0
const fcol = (x) => { if (x == null || isNaN(x)) return ''; const a = Math.abs(x); if (a === 0) return '0'; if (a >= 0.001 && a < 1e5) return Number(x).toFixed(3); if (a >= 1e-6 && a < 1e5) return Number(x).toFixed(Math.min(8, 2 - Math.floor(Math.log10(a)))); return Number(x).toExponential(2); };   // Round 91: a table column stays in decimals (0.000109, not 1.09e-4 among 0.016)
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
    top = '<div><div style="font-weight:600;font-size:15px;letter-spacing:-0.01em">MR Studio</div><div style="font-size:12px;color:var(--mute);max-width:150px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(S.study ? stTitle(S.study.name) : 'New study') + '</div></div>';
  } else {
    nav = [['Home', 'home', 'home'], ['Studies', 'studies', 'studies'], ['Data library', 'library', 'library'], ['Settings', 'settings', 'settings']].map((x) => item(x[0], IC[x[1]], 'nav', x[2], x[2] === active, false, '', false)).join('');
    top = '<div style="font-weight:600;font-size:15px;letter-spacing:-0.01em">MR Studio</div>';
  }
  const back = mode === 'study' ? '<button type="button" class="nav" data-a="nav" data-v="home" style="display:flex;align-items:center;gap:8px;height:34px;padding:0 12px;border:0;border-radius:10px;font-size:13px;color:var(--mute);background:transparent">' + svg(IC.back, 16) + 'All studies</button>' : '';
  let prog = '';
  if (mode === 'study') { const ai = Math.max(0, STEPS.findIndex((s) => s[1] === active)); prog = '<div style="padding:14px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Saved in the study folder</div><div style="font-weight:600;margin-bottom:10px">Step ' + (ai + 1) + ' of 7</div><div style="height:4px;border-radius:2px;background:var(--line)"><div style="width:' + Math.round((ai + 1) / 7 * 100) + '%;height:4px;border-radius:2px;background:var(--accent)"></div></div></div>'; }
  return '<aside style="flex:1 1 248px;max-width:264px;min-width:220px;box-sizing:border-box;padding:20px 16px;display:flex;flex-direction:column;gap:18px;position:sticky;top:0;height:100vh;align-self:flex-start;overflow-y:auto;background:var(--panel);border-right:1px solid var(--line)">' +
    '<div style="display:flex;align-items:center;gap:12px;padding:0 8px"><div style="width:32px;height:32px;border-radius:10px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center;font-weight:700;font-size:13px;letter-spacing:-0.02em">MR</div>' + top + '</div>' + back +
    '<nav style="display:flex;flex-direction:column;gap:2px" aria-label="' + (mode === 'study' ? 'Study steps' : 'Main') + '">' + nav + '</nav>' +
    '<div style="margin-top:auto;display:flex;flex-direction:column;gap:16px">' + prog + '<div style="padding:0 4px">' + themeButton(true) + '</div>' +
    '<div style="display:flex;align-items:center;gap:8px;padding:0 8px;font-size:12px;color:var(--mute)"><span style="width:8px;height:8px;border-radius:50%;background:var(--accent)"></span>Built-in traits are simulated</div></div></aside>';
}
function noticeBar() {
  if (!S.notice) return '';
  const warn = S.notice.kind === 'err';
  return '<div role="alert" style="display:flex;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid ' + (warn ? 'var(--warn)' : 'var(--line)') + '"><span style="color:' + (warn ? 'var(--warn)' : 'var(--accent)') + ';display:flex">' + svg('M12 21a9 9 0 1 0 0-18 9 9 0 0 0 0 18z' + IC.info.replace('M12 8', 'M12 8'), 20, 2) + '</span><span style="flex-grow:1;white-space:pre-wrap">' + esc(S.notice.msg) + '</span><button type="button" data-a="dismiss" aria-label="Dismiss" style="border:0;background:transparent;color:var(--mute);font-size:18px">×</button></div>';
}
function frame(mode, active, main) {
  return sidebar(mode, active) + '<main style="flex:1 1 0;min-width:0;box-sizing:border-box;padding:32px clamp(20px,4vw,44px) 40px;display:flex;flex-direction:column;gap:24px">' + noticeBar() + main + '</main>';
}
const DEMO_NOTE = '<div style="font-size:12px;color:var(--mute)">The built-in demo traits are simulated. Imported traits are your own files, read exactly as you described them when you imported them.</div>';

// ---- screens ----------------------------------------------------------------------------------------------------------
function vHome() {
  const st = S.studies, last = st[0];
  const resume = last ? '<div style="flex:999 1 480px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--accent);display:flex;flex-direction:column;gap:16px"><div style="display:flex;align-items:center;gap:8px"><span style="width:8px;height:8px;border-radius:50%;background:' + (last.status === 'COMPLETE' ? 'var(--accent)' : 'var(--warn)') + '"></span><span class="mono" style="font-size:12px;color:' + (last.status === 'COMPLETE' ? 'var(--accent)' : 'var(--warn)') + '">LAST STUDY · ' + esc(last.when.toUpperCase()) + '</span></div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">' + esc(stTitle(last.name)) + '</div><div style="color:var(--mute)">' + last.pairs + ' pair' + (last.pairs === 1 ? '' : 's') + ' in this study folder. ' + (last.status === 'COMPLETE' ? 'Results are saved with their scripts.' : last.status === 'RUNNING' ? 'An analysis is running in the background. Open the study to follow it.' : 'No results yet. Pick up at the data step.') + '</div><div style="display:flex;gap:12px;flex-wrap:wrap">' + cta('Open study', 'open', last.name, 'height:44px') + (last.status === 'COMPLETE' ? ghost('View results', 'open_results', last.name) : '') + '</div></div>' : '';
  const start = '<button type="button" class="card" data-a="new" style="flex:1 1 260px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel2);border:1px dashed var(--mute);display:flex;flex-direction:column;justify-content:center;align-items:flex-start;gap:10px;color:var(--text);text-align:left"><span style="width:44px;height:44px;border-radius:12px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center">' + svg(IC.plus, 22, 2.2) + '</span><span style="font-size:18px;font-weight:600">Start a new study</span><span style="color:var(--mute)">Choose exposures, outcomes and methods in a few clicks.</span></button>';
  return frame('global', 'home', '<header>' + eyebrow('HOME') + h1(st.length ? 'Welcome back' : 'Welcome') + sub(st.length ? 'Pick up where you stopped, or start something new.' : 'Start your first study. The built-in simulated traits need no account.') + '</header>' +
    '<section style="display:flex;flex-wrap:wrap;gap:20px;align-items:stretch">' + resume + start + '</section>' + studyGrid(st.slice(0, 8), 'Recent studies') + DEMO_NOTE);
}
function studyGrid(list, title) {
  const tone = (s) => s === 'COMPLETE' ? 'var(--accent)' : (s === 'PAUSED' || s === 'RUNNING' ? 'var(--warn)' : 'var(--mute)');
  const cards = list.map((s) => '<button type="button" class="card" data-a="open" data-v="' + esc(s.name) + '" style="box-sizing:border-box;padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;align-items:flex-start;gap:8px;text-align:left;color:var(--text)"><span class="mono" style="font-size:11px;color:' + tone(s.status) + '">' + s.status + '</span><span style="font-size:16px;font-weight:600;letter-spacing:-0.01em">' + esc(stTitle(s.name)) + '</span><span style="font-size:13px;color:var(--mute)">' + s.pairs + ' pair' + (s.pairs === 1 ? '' : 's') + ' · ' + s.methods + ' method' + (s.methods === 1 ? '' : 's') + ' · ' + (s.created ? 'created ' + esc(fmtDay(s.created)) + ', changed ' : '') + esc(s.when) + '</span></button>').join('');
  return '<section><h2 style="margin:0 0 14px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">' + title + '</h2>' + (list.length ? '<div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:14px">' + cards + '</div>' : '<div style="color:var(--mute)">No studies yet. MR Studio saves your studies in a folder it made for you: <span class="mono">' + esc(S.root) + '</span>. You can change it in Settings.</div>') + '</section>';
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
function dispNm(n) { const m = /^(.+?) \((?:ieu|ebi|ukb|finn|bbj|met|prot|eqtl|ubm)-[A-Za-z0-9_.-]+\)(?: live clump| clumped here| stored clumps)?(?: for .+)?$/.exec(String(n || '')); return m ? m[1] : String(n || ''); }
function trOf(id) { const r = ((S.cat && S.cat.exposures) || []).concat((S.cat && S.cat.outcomes) || []).find((x) => x.id === id); return (r && r.trait) || ''; }
function dispPair(p) { if (!p) return p; const ids = [].concat(p.ex), names = p.exNames && p.exNames.length === ids.length ? p.exNames.slice() : ids.length > 1 ? String(p.exName || '').split(' + ') : [p.exName];
  const tr = ids.map(trOf).concat([trOf(p.out)]), nz = tr.filter(Boolean), same = nz.length !== new Set(nz).size;
  const ex = ids.map((id, i) => (!same && tr[i]) || dispNm(names[i])), out = (!same && tr[tr.length - 1]) || dispNm(p.outName);
  return Object.assign({}, p, { exName: ex.join(' + '), exNames: ids.length > 1 ? ex : p.exNames, outName: out }); }
// Round 117 (I-56): the outcome's unit as its source states it, after "units of <outcome>"
// Round 118 (I-103): the outcome's unit without nested brackets: "SD of Body mass index (kg/m2)", "units of eGFR (log eGFR)"
function outUnitsTxt(name, id) { const u = isLib(id) ? String(unitOf(id) || '').replace(/\^2/g, '2').trim() : ''; if (!u) return 'units of ' + name + (isLib(id) ? ' (unit not stated by the outcome GWAS)' : '');
  const sd = /^(SD|standard deviations?)\b\s*(?:\((.*)\))?\s*$/i.exec(u); if (sd) return 'SD of ' + name + (sd[2] ? ' (' + sd[2] + ')' : '');
  return 'units of ' + name + (/[()]/.test(u) ? ': ' + u : ' (' + u + ')'); }
function outUnitNote(id) { if (!isLib(id)) return ''; const u = unitOf(id); return u ? ' (' + u + ')' : ' (unit not stated by the outcome GWAS)'; }
function perUnit(id) { const u = unitOf([].concat(id)[0]); if (!u) return 'per unit'; if (/^SD\b|standard deviation/i.test(u)) return 'per SD'; if (/log ?odds/i.test(u)) return 'per unit of log odds'; return 'per ' + u.replace(/\s*\(.*$/, '').replace(/s$/, ''); }
function unitIn(id) { const w = perUnit(id).replace(/^per /, ''); return 'in ' + (/^[a-z]+$/i.test(w) && !/s$/.test(w) ? w + 's' : w); }   // Round 116 (I-36): "measured in years"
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
    '<span style="flex:1 1 300px;min-width:0;display:flex;flex-direction:column;gap:4px"><span style="display:flex;flex-wrap:wrap;align-items:center;gap:8px"><span class="mono" style="font-size:11px;color:' + tone + '">' + s.status + '</span><span style="font-size:16px;font-weight:600;letter-spacing:-0.01em;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;max-width:100%">' + esc(stTitle(s.name)) + '</span>' + chip(kindShort(f.kind)) + (s.project && S.sp !== s.project ? '<span class="mono" style="display:inline-flex;align-items:center;gap:5px;font-size:10.5px;padding:2px 8px;border-radius:999px;border:1px solid var(--line);color:var(--mute);white-space:nowrap"><svg width="11" height="11" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round" aria-hidden="true"><path d="M3 7a2 2 0 0 1 2-2h4l2 2h8a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2z"></path></svg>' + esc(s.project) + '</span>' : '') + '</span>' +
    '<span style="font-size:13px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + pairs + '</span>' +
    '<span style="font-size:12px;color:var(--mute)">' + (s.created ? 'Created ' + esc(fmtDay(s.created)) + ' · ' : '') + 'last changed ' + esc(s.when) + ' · ' + plural(s.pairs, 'pair') + ' · ' + plural(s.methods, 'method') + '</span></span>' +
    '<span style="display:flex;gap:10px;flex-wrap:wrap">' + (s.status === 'COMPLETE' ? ghost('Results', 'open_results', s.name, 'height:38px;padding:0 16px') : '') + ghost('Show folder', 'study_folder', s.name, 'height:38px;padding:0 16px') + cta('Open', 'open', s.name, 'height:38px;padding:0 20px') + '</span></div>';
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
  const empty = !all.length ? '<div style="display:flex;flex-direction:column;align-items:flex-start;gap:14px;padding:32px;border-radius:16px;border:1px dashed var(--mute);background:var(--panel2)"><div style="font-size:18px;font-weight:600">No studies yet</div><div style="color:var(--mute);max-width:520px">A study holds your question, the data you chose, every result and the scripts to reproduce it, in one normal folder in <span class="mono">' + esc(S.root) + '</span>.</div>' + cta('Start a new study', 'new', '', 'height:44px;padding:0 24px;display:inline-flex') + '</div>' :
    (!shown.length ? '<div style="display:flex;flex-direction:column;gap:6px;align-items:flex-start;padding:28px;border-radius:16px;border:1px dashed var(--line);color:var(--mute)"><span style="font-weight:600;color:var(--text)">No study matches</span>' + (busy ? 'Try fewer words or clear the filters.' : (S.sp && S.sp !== '~' ? 'This project is empty. Drag studies here, or start a new study in it.' : '')) + '</div>' : '');
  const hidden = S.hidN.studies ? '<button type="button" data-a="hid_open" data-v="studies" style="align-self:flex-start;border:0;background:transparent;color:var(--mute);text-decoration:underline;padding:4px">' + plural(S.hidN.studies, 'study', 'studies') + ' removed from MR Studio, folders kept. Show</button>' : '';
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + eyebrow('STUDIES') + h1(esc(where)) + sub('Every study is a normal folder in <span class="mono">' + esc(S.root) + '</span>' + (S.sp && S.sp !== '~' ? ', in the project folder <span class="mono">' + esc(S.sp) + '</span>' : '') + '.') + '</div>' + cta(S.sp && S.sp !== '~' ? 'New study in ' + esc(S.sp) : 'New study', 'new', '', 'height:44px;padding:0 20px') + '</header>' +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start">' + projRail() + '<div style="flex:1 1 520px;min-width:0;display:flex;flex-direction:column;gap:14px">' + (all.length ? search : '') + selBar('studies', ids, mv) + '<section aria-label="Studies" style="display:flex;flex-direction:column;gap:10px">' + shown.map(stRow).join('') + empty + '</section>' + hidden + '</div></div>';
  return frame('global', 'studies', main);
}
function pjSave() {
  const P = S.pj; if (!P) return; const nm = (P.name || '').trim();
  if (!nm) { P.err = 'Give the project a name.'; render(); return; }
  if (P.mode === 'new') send('project_new', { name: nm, move: P.move || [] }); else send('project_rename', { old: P.old, name: nm });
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
      (led.union != null ? led.union + ' candidates, ' + led.clumped + ' after joint clumping' + (led.clumped_where ? ' (' + esc(led.clumped_where) + ')' : '') + ', ' + led.final + ' with every exposure and the outcome' : (r.rows_kept || 0) + ' joint instruments') + (src.downloaded_at ? ' · built ' + esc(String(src.downloaded_at).slice(0, 16)) : '') + '</span><span style="display:block;font-size:12px;color:var(--mute);margin-top:2px">Built by MR Studio from your downloads and reused by the studies that use these exposures and outcome. Removing it is safe: a study that needs it builds it again on its next Check.</span></span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">JOINT SET</span></div>'; }).join('') + '</section>';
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
    '<input id="pj_name" value="' + esc(P.name) + '" placeholder="For example: Thesis" aria-label="Project name" autocomplete="off" maxlength="60" style="' + INP + '">' + (P.err ? '<div role="alert" style="color:var(--warn);font-size:13px">' + esc(P.err) + '</div>' : '') +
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
      toastAdd({ text: 'Moved ' + plural(mv.length, 'study', 'studies') + ' to ' + (i.project ? i.project : 'No project'), sub: (s) => 'Undo within ' + s + ' s', undo: () => { const g = {}; back.forEach((b) => { (g[b.to] = g[b.to] || []).push(b.id); }); Object.keys(g).forEach((p) => send('study_move', { ids: g[p], project: p, undo: true })); } }); }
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
      ghost(O.tokBusy ? 'Checking…' : 'Check with OpenGWAS', 'ogw_tok_test', '', 'height:36px;padding:0 14px;font-size:13px') + ghost('Forget token', 'ogw_tok_clear', '', 'height:36px;padding:0 14px;font-size:13px') + '</div>' + msg + '</div>';
  }
  return '<div style="display:flex;flex-direction:column;gap:8px"><div style="display:flex;gap:8px"><input id="ogw_tok" type="password" autocomplete="off" spellcheck="false" placeholder="Paste your token here" aria-label="OpenGWAS access token" style="' + INP + ';flex:1;min-width:0">' + cta('Save', 'ogw_tok_save', '', 'height:44px;padding:0 20px') + '</div>' + msg +
    (t.store ? '<label style="display:flex;gap:8px;align-items:center;font-size:12px"><input id="ogw_remember" type="checkbox"> Remember on this computer (only in the ' + (t.store === 'mac' ? 'macOS Keychain' : 'Windows Credential Manager') + ', never in a file; Forget token removes it)</label>' : '') +
    '<div style="font-size:12px;color:var(--mute)">' + (t.entered ? 'MR Studio does not save your token unless you ask it to remember it; it was cleared when MR Studio closed (last entered ' + esc(t.entered) + '). Paste it again. ' : 'Free: sign in at api.opengwas.io and copy your token. ') + 'Without Remember, it is kept in memory only and pasted again after closing MR Studio. Tokens expire after a while.</div></div>';
}
function ogF(label, hint, ctl) { return '<div style="display:flex;flex-direction:column;gap:6px"><label style="font-weight:550">' + label + '</label>' + ctl + (hint ? '<div style="font-size:12px;color:var(--mute)">' + hint + '</div>' : '') + '</div>'; }
function ogRow(r) {
  const cases = r.ncase ? ' · ' + Number(r.ncase).toLocaleString() + ' cases, ' + Number(r.ncontrol || 0).toLocaleString() + ' controls' : (r.sample_size ? ' · N ' + Number(r.sample_size).toLocaleString() : '');
  const who = [r.author, r.year].filter(Boolean).join(' ') + (r.consortium ? ' (' + r.consortium + ')' : '');
  const btn = (l, a) => '<button type="button" data-a="' + a + '" data-v="' + esc(r.id) + '" style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550;font-size:13px;white-space:nowrap">' + l + '</button>';
  return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel2)"><span style="flex:1 1 260px;min-width:0"><span style="display:block;font-weight:600">' + esc(r.trait) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px;word-break:break-word">' + esc(r.id) + cases + (who ? ' · ' + esc(who) : '') + (r.mr === 1 ? '' : ' · NOT FLAGGED FOR MR BY OPENGWAS') + '</span></span>' +
    '<span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">' + esc(r.pop || r.population || '?') + '</span>' + btn('Use as exposure', 'ogw_use_ex') + btn('Use as outcome', 'ogw_use_out') + btn('Complete GWAS', 'fg_open') + '</div>';
}
function vOgw() {
  const O = S.ogw, t = O.token || {}, c = O.cat || {};
  const tokLine = t.set ? (t.expired ? 'Your token has expired. Paste a new one in Settings.' : 'Token set (expires ' + (t.expires || 'unknown') + ').') : 'No token yet. Paste it in Settings (free, from api.opengwas.io).';
  const catLine = c.have ? Number(c.n).toLocaleString() + ' datasets saved on this computer, updated ' + String(c.fetched).slice(0, 10) + (c.age_days > 30 ? ' (over a month old)' : '') + '.' : 'The catalogue has not been downloaded yet.';
  const upd = ghost(O.busyCat ? 'Downloading the catalogue…' : (c.have ? 'Update catalogue' : 'Download the catalogue'), 'ogw_cat_update', '', 'height:38px;padding:0 16px;font-size:13px' + (O.busyCat ? ';opacity:.6' : ''));
  const sel = (id, opts, val) => '<select id="' + id + '" style="' + INP + ';height:40px;width:auto">' + opts.map((o) => '<option value="' + esc(o[0]) + '"' + (o[0] === val ? ' selected' : '') + '>' + esc(o[1]) + '</option>').join('') + '</select>';
  const form = c.have ? '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center"><input id="oq" value="' + esc(O.q) + '" placeholder="Search by trait, ID, author or consortium, for example: body mass index" aria-label="Search public GWAS" autocomplete="off" style="' + INP + ';flex:1 1 320px;min-width:0">' +
    sel('ogw_pop', [['', 'Any ancestry']].concat(OGW_POPS), O.pop) + sel('ogw_kind', [['any', 'Any type'], ['continuous', 'Continuous'], ['binary', 'Binary (cases and controls)']], O.kind) +
    '<input id="ogw_minn" value="' + esc(O.minN) + '" inputmode="numeric" placeholder="Minimum N" aria-label="Minimum sample size" style="' + INP + ';height:40px;width:120px">' +
    '<button type="button" role="switch" aria-checked="' + O.mr + '" data-a="ogw_mr" style="height:40px;padding:0 14px;border-radius:12px;border:1px solid ' + (O.mr ? 'var(--accent)' : 'var(--line)') + ';background:' + (O.mr ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-weight:550;font-size:13px">' + (O.mr ? '✓ ' : '') + 'Flagged suitable for MR</button></div>' : '';
  let res = '';
  if (c.have && O.res) {
    res = O.res.length ? '<div style="font-size:12px;color:var(--mute)">' + (O.total > O.res.length ? 'Showing the best ' + O.res.length + ' of ' + Number(O.total).toLocaleString() + ' matches. Add words to narrow it down.' : O.total + ' match' + (O.total === 1 ? '' : 'es') + '.') + '</div>' + O.res.map(ogRow).join('') :
      '<div style="color:var(--mute);padding:4px">' + (O.q.trim() ? 'No dataset matches. Try fewer words' + (O.mr ? ', or switch off "Flagged suitable for MR"' : '') + '.' : 'Type a trait to search.') + '</div>';
    if (O.mr && O.hidMr && O.q.trim()) res += '<div style="font-size:12px;color:var(--mute);padding:0 4px">' + Number(O.hidMr).toLocaleString() + ' more match' + (O.hidMr === 1 ? '' : 'es') + ' but OpenGWAS has not flagged ' + (O.hidMr === 1 ? 'it' : 'them') + ' for MR (most have no flag at all, which does not mean unsuitable). <button type="button" data-a="ogw_mr" style="border:0;background:transparent;color:var(--accent);text-decoration:underline;padding:0">Show them</button></div>';   // Round 116 (I-15)
  }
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
    const ldOk = !!(S.ld && S.ld.plink_version), popOk = !!(S.ld && S.ld.installed && S.ld.installed[P.pop]), loc = P.where === 'local', isDef = String(P.p).trim() === '5e-8' && String(P.r2).trim() === '0.001' && String(P.kb).trim() === '10000';
    const whereHelp = {
      server_live: 'Recommended. OpenGWAS clumps the variants now, with exactly the settings below, and sends the independent ones. Slower than stored clumps. On body mass index it matched clumping on this computer in 503 of its 510 instruments; the others differ only where two variants had equal P, which this computer settles by the stronger effect (|beta/SE|).',
      server: isDef ? 'Fastest. With the usual settings OpenGWAS sends clumps it stored in advance, which can keep a weaker variant as the lead of a region (on body mass index: 501 instruments, only 314 the same as live clumping). With any other setting it clumps live.' : 'With these settings OpenGWAS cannot use its stored clumps, so it clumps live (the same as the first choice).',
      local: !ldOk ? 'PLINK was not found in this installation, so this cannot run. Run diagnostics in Settings.' : (!popOk ? 'The ' + esc(P.pop) + ' reference panel is not installed on this computer. Install it in Settings > Data and access, or clump on OpenGWAS.' : 'Every variant below the threshold is downloaded (larger and slower) and clumped here with PLINK and your ' + esc(P.pop) + ' panel, the panel OpenGWAS uses. You see every candidate and why it was kept or removed.')
    }[P.where] || '';
    body = '<div style="font-size:13px;color:var(--mute)">' + (loc ? 'OpenGWAS sends every variant for this trait that reaches the P-value threshold, and MR Studio keeps one per region on this computer.' : 'OpenGWAS finds the variants for this trait that reach the P-value threshold and keeps one per region.') + ' These become the instruments.</div>' +
      ogF('Where to clump', whereHelp, '<select id="og_where" style="' + INP + (loc && !(ldOk && popOk) ? ';border-color:var(--warn)' : '') + '">' + [['server_live', 'OpenGWAS, clumped live (recommended)'], ['server', 'OpenGWAS, stored clumps (fastest)'], ['local', 'This computer (PLINK and 1000 Genomes panel)']].map((o) => '<option value="' + o[0] + '"' + (P.where === o[0] ? ' selected' : '') + '>' + o[1] + '</option>').join('') + '</select>') +
      ogF('Instrument P-value threshold', '5e-8 is the usual genome-wide standard. A less strict value (for example 5e-6) finds more variants but weaker instruments, and you should say so in the paper.', '<input id="og_p" value="' + esc(P.p) + '" style="' + INP + '">') +
      ogF('Clumping r²', '0.001 is the TwoSampleMR default. Lower means stricter independence.', '<input id="og_r2" value="' + esc(P.r2) + '" style="' + INP + '">') +
      ogF('Clumping window (kb)', '10,000 kb is the TwoSampleMR default.', '<input id="og_kb" value="' + esc(P.kb) + '" style="' + INP + '">') +
      ogF('Reference population for clumping', r.pop ? 'Taken from the dataset (' + esc(r.population || r.pop) + '). Change it only if you know why.' : 'This dataset\'s ancestry (' + esc(r.population || 'not reported') + ') has no reference panel, so you must choose one. Pick the closest and say so in the paper.', '<select id="og_pop" style="' + INP + '">' + OGW_POPS.map((o) => '<option value="' + o[0] + '"' + (o[0] === P.pop ? ' selected' : '') + '>' + o[1] + '</option>').join('') + '</select>');
  } else {
    body = '<div style="font-size:13px;color:var(--mute)">Only the instruments of the exposure you choose are looked up now. You can still pair this outcome with any other OpenGWAS exposure in a study: before Check, MR Studio looks it up again for that exposure (online, with your token). One download is enough.</div>' +
      (exps.length ? ogF('Exposure whose instruments to look up', '', '<select id="og_exp" style="' + INP + '">' + exps.map((x) => '<option value="' + esc(x.trait) + '"' + (x.trait === P.exposure ? ' selected' : '') + '>' + esc(x.trait) + '</option>').join('') + '</select>') :
        '<div style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);color:var(--text)">There is no exposure in your Data library yet. Download or import the exposure first; the outcome is looked up for its instruments.</div>') +
      ogF('If an instrument is missing, use a proxy', 'A proxy is a different variant in strong linkage with the missing one. TwoSampleMR aligns its alleles to the instrument. Turn off to keep only variants found directly.', '<select id="og_prox" style="' + INP + '"><option value="yes"' + (P.proxies ? ' selected' : '') + '>Yes, use proxies</option><option value="no"' + (P.proxies ? '' : ' selected') + '>No, direct hits only</option></select>') +
      ogF('Minimum r² of a proxy', '0.8 is the TwoSampleMR default.', '<input id="og_rsq" value="' + esc(P.rsq) + '" style="' + INP + '">') +
      ogF('Allele frequency limit for palindromic proxies', '0.42 is the cut-off TwoSampleMR uses when it harmonises palindromic variants (extract_outcome_data itself defaults to 0.3). Palindromic variants (A/T, C/G) are only accepted as proxies when their minor allele frequency is below this value, so the strand can be told from the frequency.', '<input id="og_maf" value="' + esc(P.maf) + '" style="' + INP + '">');
  }
  const facts = [r.id, r.ncase ? Number(r.ncase).toLocaleString() + ' cases, ' + Number(r.ncontrol || 0).toLocaleString() + ' controls' : (r.sample_size ? 'N ' + Number(r.sample_size).toLocaleString() : ''), r.population, r.author ? r.author + (r.year ? ' ' + r.year : '') : ''].filter(Boolean).join(' · ');
  const canGo = !busy && (ex || exps.length);
  return '<div class="modal-bg" data-a="ogw_close_bg"><div role="dialog" aria-modal="true" aria-label="Download from OpenGWAS" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:18px">' +
    '<div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">DOWNLOAD AS ' + (ex ? 'EXPOSURE' : 'OUTCOME') + '</div><div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + esc(r.trait) + '</div><div class="mono" style="font-size:11px;color:var(--mute);margin-top:4px;word-break:break-word">' + esc(facts) + '</div></div>' + body +
    ogF('Name in your Data library', 'Leave empty to use the trait name and its ID.', '<input id="og_name" value="' + esc(P.name) + '" style="' + INP + '">') +
    (busy && !P.checking ? '' : ogwCheckBox(P) + ogwHist(P)) +
    (P.msg ? '<div role="alert" style="padding:12px 14px;border-radius:12px;border:1px solid var(--warn);white-space:pre-wrap">' + esc(P.msg) + '</div>' : '') +
    // Round 116 (I-17): a dataset with few variants (a genotyping array) needs many proxy searches; long waits are explained as they happen
    (!ex && P.row && Number(P.row.nsnp) > 0 && Number(P.row.nsnp) < 1e6 ? '<div role="note" style="font-size:12px;padding:10px 12px;border-radius:10px;border:1px solid var(--warn)">This dataset holds only ' + Number(P.row.nsnp).toLocaleString() + ' variants (probably a genotyping array without imputation), so many instruments may be missing from it: they need proxy searches, the check can take several minutes, and fewer instruments may be found. An imputed copy of the same GWAS under another ID, if there is one, works better.</div>' : '') +
    (busy ? vLiveG('ogw', (P.checking ? 'Checking with OpenGWAS. ' : 'Talking to OpenGWAS. ') + 'This can take a while (' + (ex && P.where === 'local' ? 'every variant below the threshold is downloaded, then clumped on this computer' : 'clumping and proxy searches run on their server') + ').', ogwWaitNote(), true) : '') +
    '<div style="display:flex;gap:10px;justify-content:flex-end"><button type="button" data-a="ogw_close" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Cancel</button>' +
    '<button type="button" class="cta" data-a="ogw_dl" ' + (canGo ? '' : 'disabled') + ' style="height:44px;padding:0 24px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;' + (canGo ? '' : 'opacity:.6') + '">' + esc(busy ? (P.checking ? 'Checking…' : 'Downloading…') : ogwFresh(P) && P.check.ok ? (ex ? 'Download these ' + P.check.res.kept + ' instruments' : 'Download (' + P.check.res.found + ' of ' + P.check.res.requested + ' found)') : 'Check instruments') + '</button></div></div></div>';
}
function ogwPanelSync() { const P = S.ogw.panel; if (!P) return; const g = (id) => { const el = document.getElementById(id); return el ? el.value.trim() : null; };
  ['p', 'r2', 'kb', 'name', 'rsq', 'maf'].forEach((k) => { const v = g('og_' + k); if (v !== null) P[k] = v; }); const w = g('og_where'), pp = g('og_pop'), xe = g('og_exp'), pr = g('og_prox'); if (w) P.where = w; if (pp) P.pop = pp; if (xe !== null) P.exposure = xe; if (pr !== null) P.proxies = pr !== 'no'; render(); }
// Round 111: the settings a check was made with. A count is offered for download only while the settings are still the same.
function ogwSig(P) { return P.role === 'exposure' ? ['x', P.row.id, P.where, String(P.p).trim(), String(P.r2).trim(), String(P.kb).trim(), P.pop].join('|') : ['y', P.row.id, P.exposure, P.proxies ? 1 : 0, String(P.rsq).trim(), String(P.maf).trim()].join('|'); }
function ogwFresh(P) { return !!(P && P.check && P.check.sig === ogwSig(P)); }
function ogwCheckBox(P) {
  const C = P.check, ex = P.role === 'exposure', box = (bd, txt) => '<div id="og_chk" role="status" style="padding:12px 14px;border-radius:12px;border:1px solid ' + bd + ';font-size:13px;line-height:1.5;white-space:pre-wrap">' + txt + '</div>';
  if (!C) return '<div style="font-size:12px;color:var(--mute)">Check instruments first: OpenGWAS ' + (ex ? 'selects and clumps the instruments with these settings' : 'looks up the exposure\'s instruments in this outcome') + ' and MR Studio shows how many there are, before anything is saved. Each check is one request to OpenGWAS and counts toward your allowance; using the result sends no further request.</div>';
  if (!ogwFresh(P)) return box('var(--line)', '<span style="color:var(--mute)">The settings changed since the last check' + (C.ok ? ' (' + esc(ex ? C.res.kept + ' instruments' : C.res.found + ' of ' + C.res.requested + ' found') + ')' : '') + '. Press Check instruments again.</span>');
  if (!C.ok) return box('var(--warn)', esc(C.msg));
  const R = C.res, few = ex ? Number(R.kept) < OGW_FEW : Number(R.found) < OGW_FEW;
  let t;
  if (ex) {
    t = '<b>' + R.kept + ' independent instrument' + (R.kept === 1 ? '' : 's') + '</b> at P &lt; ' + esc(fmtThr(R.p)) + ', clumped at r² ' + esc(String(R.r2)) + ' within ' + Number(R.kb).toLocaleString() + ' kb (' + esc(R.pop) + ', ' + (R.where === 'local' ? 'on this computer' : R.stored ? 'stored clumps' : 'live on OpenGWAS') + ').';
    if (R.candidates != null) t += '\n' + R.candidates + ' variants passed the threshold; ' + R.clumped + (R.clumped === 1 ? ' was' : ' were') + ' removed as correlated with a stronger one' + (R.not_in_panel ? ', ' + R.not_in_panel + (R.not_in_panel === 1 ? ' was' : ' were') + ' not in the reference panel' : '') + '.';
    else if (R.rows !== R.kept) t += '\n' + (R.rows - R.kept) + ' of the ' + R.rows + ' rows OpenGWAS sent could not be used (see the warnings after download).';
    t += '\nInstrument strength, F = (beta / SE)²: mean ' + Number(R.f_mean).toFixed(1) + ', minimum ' + Number(R.f_min).toFixed(1) + '.';
    if (R.f_all != null) t += '\nVariance in the exposure explained by these instruments: R² ' + ogwPct(R.r2_total) + ' (from ' + esc(R.r2_from || 'beta, SE and N') + '); overall F ' + Number(R.f_all).toFixed(1) + ' (' + (Number(R.f_n) % 1 ? 'median N per variant ' : 'N ') + Math.round(Number(R.f_n)).toLocaleString() + '). The power of the analysis depends on R² more than on the number of instruments.';
    else if (R.f_why) t += '\nVariance explained and overall F: not available, because ' + esc(R.f_why) + '.';
  } else {
    t = '<b>' + R.found + ' of ' + R.requested + ' instruments found</b> in this outcome (' + R.direct + ' directly, ' + R.by_proxy + ' through proxies' + (R.proxies ? ', r² at least ' + esc(String(R.rsq)) : '') + ')' + (R.missing ? '; ' + R.missing + ' not available' + (R.proxies ? '' : ' (proxies are off)') : '') + '.';
  }
  t += few ? '\nThis is fewer than ' + OGW_FEW + '; most MR methods need more. ' + (ex ? 'A less strict P-value threshold (for example 5e-6) or a looser clumping r² finds more, but weaker or less independent, instruments.' : 'Turning proxies on, or a lower proxy r², can find more.') :
    (ex && R.kept < 10 ? '\nFewer than 10: MR-Egger, the median methods and the outlier detectors will be less informative.' : '');
  t += '\nIf this is enough, download it. If not, change a setting and check again.';
  return box(few ? 'var(--warn)' : 'var(--accent)', t);
}
function ogwPct(x) { const v = 100 * Number(x); return (v >= 10 ? v.toFixed(1) : v >= 0.1 ? v.toFixed(2) : v.toPrecision(2)) + '%'; }
// Round 111: earlier checks in this window, newest first; the engine keeps the last 6 per role, so going back sends no new request
function ogwHistLine(h, role) { const R = h.res, x = h.set;
  return role === 'exposure' ? 'P < ' + fmtThr(x.p) + ', r² ' + x.r2 + ', ' + Number(x.kb).toLocaleString() + ' kb, ' + x.pop + ', ' + ({ local: 'this computer', server: 'stored clumps', server_live: 'live' }[x.where] || x.where) + ': ' + R.kept + ' instruments' + (R.f_all != null ? ', R² ' + ogwPct(R.r2_total) + ', overall F ' + Number(R.f_all).toFixed(0) : '') :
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
  if (P.role === 'exposure') { P.p = g('og_p'); P.r2 = g('og_r2'); P.kb = g('og_kb'); P.pop = g('og_pop') || P.pop; P.where = ['local', 'server_live', 'server'].indexOf(g('og_where')) >= 0 ? g('og_where') : 'server_live'; const p = parseFloat(P.p), r2 = parseFloat(P.r2), kb = parseFloat(P.kb);
    if (!isFinite(p) || p < 1e-30 || p > 1e-3) return bad('The P-value threshold must be a number between 1e-30 and 0.001, for example 5e-8.');
    if (!isFinite(r2) || r2 <= 0 || r2 > 0.5) return bad('The clumping r² must be above 0 and at most 0.5.');
    if (!isFinite(kb) || kb < 10 || kb > 100000) return bad('The clumping window must be between 10 and 100,000 kb.');
    if (P.where === 'local' && !(S.ld && S.ld.plink_version)) return bad('PLINK was not found in this installation, so the variants cannot be clumped on this computer. Choose the OpenGWAS server.');
    if (P.where === 'local' && !(S.ld && S.ld.installed && S.ld.installed[P.pop])) return bad('The ' + P.pop + ' reference panel is not installed. Download it in Settings > Data and access, or choose the OpenGWAS server.');
    return { id: P.row.id, p: p, r2: r2, kb: kb, pop: P.pop, name: P.name, where: P.where, replace: (P.replace && P.replace === P.name) ? P.replace : '' }; }
  P.exposure = g('og_exp'); P.proxies = g('og_prox') !== 'no'; P.rsq = g('og_rsq'); P.maf = g('og_maf'); const rs = parseFloat(P.rsq), mf = parseFloat(P.maf);
  if (!P.exposure) return bad('Choose the exposure whose instruments should be looked up.');
  if (!isFinite(rs) || rs < 0.5 || rs > 1) return bad('The proxy r² must be between 0.5 and 1.');
  if (!isFinite(mf) || mf <= 0 || mf > 0.5) return bad('The allele frequency limit must be above 0 and at most 0.5.');
  return { id: P.row.id, exposure: P.exposure, proxies: P.proxies, rsq: rs, maf: mf, name: P.name }; }
function ogwSearch() { const O = S.ogw; send('ogw_search', { q: O.q, pop: O.pop, min_n: parseFloat(String(O.minN).replace(/,/g, '')) || 0, mr_only: O.mr, kind: O.kind }); }
function ogwNote(m) { return m.ok ? '' : m.msg; }
const OGW_FEW = 3;   // Round 109: fewer independent instruments than this keeps the download window open
function ogwDone(m) {
  const O = S.ogw; O.busyDl = false;
  if (!m.ok) { if (O.panel) O.panel.msg = m.msg; else S.notice = { kind: 'err', msg: m.msg }; render(); return; }
  const rec = m.rec, p = O.panel;
  if (rec && rec.role === 'exposure' && p && Number(rec.rows_kept) < OGW_FEW) {   // Round 109: too few instruments: the window stays open to search again with another cut point
    S.lib = m.items || S.lib; S.tmpls = m.templates || S.tmpls; if (m.catalogue) S.cat = m.catalogue; p.replace = rec.trait; p.name = rec.trait; pendAdd(rec.trait, rec.role, S.backKey);
    p.msg = 'Only ' + rec.rows_kept + ' independent instrument' + (Number(rec.rows_kept) === 1 ? '' : 's') + ' passed P < ' + fmtThr(p.p) + '. Most MR methods need at least ' + OGW_FEW + '. Change the P cut point (for example 5e-6) and press Check instruments again: a new download replaces this one. Or close the window to keep it.'; p.check = null;
    render(); return; }
  O.panel = null; S.lib = m.items || S.lib; S.tmpls = m.templates || S.tmpls; if (m.catalogue) S.cat = m.catalogue;
  if (rec && rec.trait) pendAdd(rec.trait, rec.role, S.backKey);   // I-46: selected in the study's column for its role when its Data step is shown again
  let t;
  if (rec.role === 'exposure') t = (m.reused ? 'Already in your Data library: ' : 'Downloaded: ') + rec.trait + '. ' + (rec.clump ? rec.clump.candidates + ' variants below the threshold were clumped on this computer: ' + rec.clump.clumped + ' removed as correlated with a stronger variant, ' + rec.clump.not_in_panel + ' not in the reference panel (removed), ' + rec.rows_kept + ' independent instruments kept' + (rec.rows_in_file !== rec.clump.candidates ? ' (' + (rec.rows_in_file - rec.clump.candidates) + ' unusable rows dropped before clumping, see the warnings in the library)' : '') : rec.rows_kept + ' independent instruments' + (rec.rows_in_file !== rec.rows_kept ? ' (' + (rec.rows_in_file - rec.rows_kept) + ' dropped, see the warnings in the library)' : '')) + '. It is now offered as an exposure in a new study.';
  else { const l = rec.lookup || {}; t = (m.reused ? 'Already in your Data library: ' : 'Downloaded: ') + rec.trait + '. ' + l.found + ' of ' + l.requested + ' instruments found (' + l.direct + ' directly, ' + l.by_proxy + ' through proxies)' + (l.missing ? ', ' + l.missing + ' not available in this outcome' : '') + '. It is now offered as an outcome, for that exposure only.'; }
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
function liveOpen(g) { const L = { open: true, t0: Date.now(), lines: [], typed: 0 }; S.lives[g] = L; S._pin[g] = true; liveTick(); return L; }
function liveEnd(g) { const L = S.lives[g]; if (L && L.open) { L.open = false; L.end = Date.now(); const ll = L.lines; if (ll.length) ll[ll.length - 1].done = L.end; } }
function liveEndAll(keep) { Object.keys(S.lives).forEach((g) => { if (g !== keep) liveEnd(g); }); }
// Round 113: the run's position inside the running pair, from the engine's own lines (for the time estimate)
function runTrack(msg) { const r = S.run, a = /^Method (\d+) of (\d+): /.exec(msg);
  if (a) { r.mk = Number(a[1]); r.mn = Number(a[2]); r.ph = 'run'; r.mkT = Date.now(); if (r.mk === 1 || !r.m1t) r.m1t = Date.now(); return; }
  const fin = /\((\d+) of (\d+)\)\s*$/.exec(msg); if (fin && r.ph === 'run' && !/^Replay/.test(msg)) { r.fk = Number(fin[1]); r.fkT = Date.now(); }   // Round 116 (I-4): methods finished so far
  if (/^Replay check/.test(msg)) { if (r.ph !== 'replay') { r.ph = 'replay'; r.rk = 0; r.rpT = Date.now(); r.rpTot = null; } const b = /\((\d+) of (\d+)\)\s*$/.exec(msg) || /method (\d+) of (\d+)/.exec(msg); if (b) { r.rk = Number(b[1]); r.rn = Number(b[2]); } } }
function liveAdd(msg, why, act) { const g = LIVE_GROUP[act] || 'other';
  if (act === 'run_all' && S.run && S.run.state === 'running' && typeof runTrack === 'function') runTrack(String(msg || ''));
  const L = (S.lives[g] && S.lives[g].open) ? S.lives[g] : liveOpen(g);   // news after a box closed starts a new box and clock
  const last = L.lines[L.lines.length - 1]; if (last) last.done = Date.now();
  L.lines.push({ msg: String(msg || ''), why: String(why || ''), t: Date.now() }); L.typed = S._quiet ? L.lines[L.lines.length - 1].msg.length : 0; if (!S._quiet) liveTick(); }   // Round 90: news filed into a study set aside is complete, not typed
const clock24 = (d) => [d.getHours(), d.getMinutes(), d.getSeconds()].map((v) => String(v).padStart(2, '0')).join(':');   // Round 80: one time format (the engine's)
const fmtDur = (x) => { x = Math.round(Number(x) || 0); return x < 60 ? x + ' s' : Math.floor(x / 60) + ' min ' + String(x % 60).padStart(2, '0') + ' s'; };   // Round 80
setInterval(() => { S._beat = Date.now(); }, 1000);   // Round 80: a heartbeat; a gap means the window was asleep (locked screen)
const mmss = (ms) => { const s = Math.max(0, Math.floor(ms / 1000)); return Math.floor(s / 60) + ':' + String(s % 60).padStart(2, '0'); };
// The list follows the newest line unless the user has scrolled up to read; the position is kept across redraws
function liveFollow() { Object.keys(S.lives).forEach((g) => { const el = document.getElementById('live_list_' + g); if (!el) return;
  if (!el._f) { el._f = true; el.addEventListener('scroll', () => { S._pin[g] = el.scrollTop + el.clientHeight >= el.scrollHeight - 24; S._top[g] = el.scrollTop; }); }
  if (S._pin[g] === false) el.scrollTop = S._top[g] || 0; else el.scrollTop = el.scrollHeight; }); }
function liveTick() {
  liveFollow(); clearTimeout(S._liveT); let typing = false, any = false;
  Object.keys(S.lives).forEach((g) => { const L = S.lives[g]; if (!L.open) return; any = true;
    const cur = L.lines[L.lines.length - 1], full = cur ? cur.msg : '';
    if (cur && L.typed < full.length) { typing = true; L.typed = Math.min(full.length, L.typed + 2); const el = document.getElementById('live_typing_' + g); if (el) el.textContent = full.slice(0, L.typed); if (L.typed >= full.length) { const w = document.getElementById('live_why_' + g); if (w) w.style.opacity = 1; } }
    const a = document.getElementById('live_all_' + g), b = document.getElementById('live_step_' + g); if (a) a.textContent = mmss(Date.now() - L.t0); if (b && cur) b.textContent = mmss(Date.now() - cur.t); });
  if (any) S._liveT = setTimeout(liveTick, typing ? 28 : 1000);
}
function ogwWaitNote() { const L = S.lives && S.lives.ogw, el = L && L.t0 ? (Date.now() - L.t0) / 1000 : 0;
  if (el > 600) return 'Keep this window open. It has taken over 10 minutes: OpenGWAS may be busy. You can Cancel and try again later; nothing is saved until you download, and the check counts as one request.';
  if (el > 60) return 'Keep this window open. Still working: OpenGWAS answers in one go, so progress per variant cannot be shown. Proxy searches are slow, most of all for a dataset with few variants; up to about 10 minutes is normal.';
  return 'Keep this window open.'; }
setInterval(() => { if (S.ogw && S.ogw.busyDl && S.ogw.panel && !S.dialog && S.screen === 'library') render(); }, 20000);   // Round 116 (I-17): the waiting note follows the elapsed time
function vLiveG(g, fallback, foot, compact) { return vLive(fallback, foot, compact, g); }
function vLive(fallback, foot, compact, g) {
  const L = S.lives[g] || { lines: [], t0: Date.now(), typed: 0 }, n = L.lines.length, cur = L.lines[n - 1];
  // Round 118 (I-89): a box whose job is still running is never shown as finished, and always has one live line
  const busy = (g === 'sens' && !!S.sensBusy) || (g === 'run' && !!S.run && S.run.state === 'running'), closed = L.open === false && !busy, upto = closed ? n : n - 1;   // Round 80: a finished box lists every line, with no line still being typed
  // Round 113: a method that did not finish gets a cross, on its own line and on the line that started it, instead of a check mark
  const badM = L.lines.map((x) => (/^(.+?) did not finish: /.exec(x.msg) || [])[1]).filter(Boolean), isBad = (msg) => / did not finish: /.test(msg) || (/^Method \d+ of \d+: (.+)$/.test(msg) && badM.indexOf(/^Method \d+ of \d+: (.+)$/.exec(msg)[1]) >= 0);
  const past = L.lines.slice(compact ? Math.max(0, upto - 4) : 0, upto).filter((x) => !(closed && / is still running \(/.test(x.msg))).map(   // Round 91: a finished box drops the passing 'still running' notes   // Round 80: the whole log (a scrollable list), the short tail only in compact boxes
    (x) => '<li style="display:flex;gap:10px;align-items:flex-start;color:var(--mute)">' + (isBad(x.msg) ? '<span aria-label="did not finish" style="color:var(--warn);flex:none;font-weight:700">✗</span>' : '<span aria-hidden="true" style="color:var(--accent);flex:none">✓</span>') + '<span style="flex:1;min-width:0">' + esc(x.msg) + '</span><span class="mono" style="flex:none;font-size:11px">' + mmss((x.done || Date.now()) - x.t) + '</span></li>').join('');
  const now = closed ? '' : cur ? '<li style="display:flex;gap:10px;align-items:flex-start"><span class="live-dot" aria-hidden="true"></span><span style="flex:1;min-width:0"><span id="live_typing_' + g + '" style="font-weight:550">' + esc(cur.msg.slice(0, L.typed)) + '</span><span class="live-caret" aria-hidden="true">▍</span>' +
    (cur.why ? '<div id="live_why_' + g + '" style="font-size:12px;color:var(--mute);margin-top:4px;transition:opacity .6s;opacity:' + (L.typed >= cur.msg.length ? 1 : 0) + '">' + esc(cur.why) + '</div>' : '') + '</span><span class="mono" style="flex:none;font-size:11px;color:var(--mute)" id="live_step_' + g + '">' + mmss(Date.now() - cur.t) + '</span></li>' :
    '<li style="display:flex;gap:10px;align-items:center"><span class="live-dot" aria-hidden="true"></span><span>' + esc(fallback) + '</span></li>';
  const last = cur ? Math.max(cur.t || 0, cur.done || 0) : L.t0, quiet = closed ? 0 : Date.now() - last;
  const wait = closed || !cur ? '' : (cur.done ? '<li style="display:flex;gap:10px;align-items:flex-start"><span class="live-dot" aria-hidden="true"></span><span style="flex:1;min-width:0">Preparing the next step</span><span class="mono" style="flex:none;font-size:11px;color:var(--mute)">' + mmss(Date.now() - cur.done) + '</span></li>' : '') +
    (quiet > 60000 ? '<li style="display:flex;gap:10px;align-items:center;color:var(--warn)"><span class="live-dot" aria-hidden="true"></span><span style="flex:1">Still working, no news from R for ' + Math.floor(quiet / 60000) + ' min.</span>' + (g === 'run' ? '<button type="button" data-a="run_stop" style="height:28px;padding:0 10px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">Stop</button>' : '') + '</li>' : '');
  return '<style>.live-dot{flex:none;width:10px;height:10px;margin-top:5px;border-radius:50%;background:var(--accent);animation:livepulse 1.2s ease-in-out infinite}@keyframes livepulse{0%,100%{opacity:1;transform:scale(1)}50%{opacity:.35;transform:scale(.7)}}.live-caret{color:var(--accent);animation:liveblink 1s steps(1) infinite;margin-left:1px}@keyframes liveblink{50%{opacity:0}}@media (prefers-reduced-motion:reduce){.live-dot,.live-caret{animation:none}}</style>' +
    '<div role="status" aria-live="polite" style="box-sizing:border-box;padding:20px 24px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:14px">' +
    '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px 16px"><span class="mono" style="color:var(--accent)">' + (closed ? 'DONE' : 'WORKING') + '</span><span style="flex:1 1 200px;font-size:13px;color:var(--mute)">' + esc(closed ? 'Finished.' : fallback) + '</span><span class="mono" style="font-size:12px;color:var(--mute)">elapsed <span id="live_all_' + g + '">' + mmss((L.end || Date.now()) - L.t0) + '</span></span></div>' +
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
        ogF('Name in your Data library', '', '<input id="fg_name" value="' + esc(F.name || P.name || '') + '" style="' + INP + '">') +
        '<div style="display:flex;flex-direction:column;gap:6px"><button type="button" role="switch" aria-checked="' + F.keep + '" data-a="fg_keep" style="align-self:flex-start;height:40px;padding:0 14px;border-radius:12px;border:1px solid ' + (F.keep ? 'var(--accent)' : 'var(--line)') + ';background:' + (F.keep ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-weight:550;font-size:13px">' + (F.keep ? '✓ ' : '') + 'Keep the original VCF file (' + fmtB(P.bytes) + ')</button>' +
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
    ogF('Name in your Data library', '', '<input id="vcf_name" value="' + esc(V.name) + '" style="' + INP + '">') +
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
  const mine = S.lib.length ? (shownLib.length ? '' : '<div style="color:var(--mute);padding:4px">No dataset matches. Try fewer words or another filter.</div>') + shownLib.map((r) => '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel);border:1px solid ' + (S.pick.library[r.trait] ? 'var(--accent)' : 'var(--line)') + '">' + libCheck(r) + '<span style="flex:1 1 220px;min-width:0"><span style="display:block;font-weight:600">' + esc(r.trait) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + esc(r.original.file) + (libPub(r) ? ' · ' + esc(libPub(r)) : '') + ' · ' + Number(r.rows_kept).toLocaleString() + ' variants kept of ' + Number(r.rows_in_file).toLocaleString() + ' · ' + esc(r.saved_at) + '</span>' + (r.lookup ? '<span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">Looked up ' + r.lookup.requested + ' instruments: ' + r.lookup.direct + ' directly, ' + r.lookup.by_proxy + ' by proxy, ' + r.lookup.missing + ' not available. For ' + esc(r.source.for_exposure) + ' only.</span>' : '') + (r.source && r.source.type === 'opengwas' && r.source.params && r.source.params.pval ? '<span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + (r.source.params.where === 'local' && r.clump ? 'Clumped on this computer with PLINK: P < ' + fmtThr(r.source.params.pval) + ', r² ' + r.source.params.r2 + ', ' + Number(r.source.params.kb).toLocaleString() + ' kb, 1000 Genomes ' + r.source.params.pop + ' panel. ' + Number(r.clump.candidates).toLocaleString() + ' candidates, ' + r.clump.clumped + ' removed for LD, ' + r.clump.not_in_panel + ' not in the panel, ' + r.clump.kept + ' kept (all listed in instrument_selection.csv).' : (r.source.params.where === 'server_live' ? 'Clumped live on OpenGWAS' : (String(r.source.params.pval) === '5e-08' || Number(r.source.params.pval) === 5e-8) && Number(r.source.params.r2) === 0.001 && Number(r.source.params.kb) === 10000 ? 'Stored clumps from OpenGWAS' : 'Clumped on OpenGWAS') + ': P < ' + r.source.params.pval + ', r² ' + r.source.params.r2 + ', ' + Number(r.source.params.kb).toLocaleString() + ' kb, ' + r.source.params.pop + ' panel.') + '</span>' : '') + '</span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:var(--mute);border:1px solid var(--line)">' + esc(r.role === 'outcome' ? 'OUTCOME' : (r.role === 'either' ? 'EITHER' : 'EXPOSURE')) + '</span><span class="mono" style="font-size:11px;padding:3px 8px;border-radius:999px;color:' + (r.usable_as_exposure || r.usable_as_outcome ? 'var(--accent)' : 'var(--warn)') + ';border:1px solid ' + (r.usable_as_exposure || r.usable_as_outcome ? 'var(--accent)' : 'var(--warn)') + '">' + (r.usable_as_exposure && r.usable_as_outcome ? 'USABLE AS EXPOSURE OR OUTCOME' : (r.usable_as_exposure ? 'USABLE AS EXPOSURE' : (r.usable_as_outcome ? 'USABLE AS OUTCOME' : 'NOT USABLE: NOT MARKED INDEPENDENT'))) + '</span></div>').join('') : '<div style="color:var(--mute);padding:4px">Nothing imported yet. Files you import are checked, saved with a recipe of how they were read, and listed here.</div>';
  const tm = S.tmpls.length ? S.tmpls.map((t) => '<div style="display:flex;align-items:center;gap:12px;padding:12px 16px;border-radius:14px;background:var(--panel2)"><span style="flex-grow:1"><span style="display:block;font-weight:550">' + esc(t.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute)">' + Object.keys(t.mapping || {}).length + ' columns mapped</span></span><button type="button" data-a="tmpl_delete" data-v="' + esc(t.name) + '" style="border:0;background:transparent;color:var(--mute);text-decoration:underline">Remove</button></div>').join('') : '<div style="color:var(--mute);padding:4px">No templates yet. After an import you can save the column mapping as a template for files with the same layout.</div>';
  const back = S.back === 'data' && S.study ? '<div role="status" style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--accent);font-size:13px"><span style="flex:1 1 260px">You came here from the study <b>' + esc(stTitle(S.study.name)) + '</b>. Download what you need, then go back: your selection is kept and the new traits are listed.</span><button type="button" data-a="back_data" class="cta" style="padding:8px 16px;border-radius:10px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600">Back to the study</button></div>' : '';
  return frame('global', 'library', back + '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + eyebrow('DATA LIBRARY') + h1('Traits on this computer') + sub('The built-in simulated traits, the GWAS files you import, and the public GWAS you download from OpenGWAS.') + '</div><div style="display:flex;gap:10px;flex-wrap:wrap">' + ghost('Show folder', 'library_folder') + cta('Import a GWAS file', 'imp_new', '', 'height:44px;padding:0 20px') + '</div></header>' +
    vOgw() + vFgJobs() + '<section style="display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2('Your imported and downloaded files') + '</div>' + libTools() + mine + (S.hidN.library ? '<button type="button" data-a="hid_open" data-v="library" style="align-self:flex-start;border:0;background:transparent;color:var(--mute);text-decoration:underline;padding:4px">' + plural(S.hidN.library, 'dataset') + ' removed from MR Studio, folders kept. Show</button>' : '') + '<div style="font-size:12px;color:var(--mute);padding:0 4px">Imported files are read and saved in a standard layout. In a study, an imported exposure must be independent already or set to be clumped on this computer; exposures downloaded from OpenGWAS are clumped at download, on its server or on this computer, as you choose. Any imported file can be an outcome. Alleles are aligned to the exposure when the pair is built.</div></section>' +
    mvSetRows() + '<section style="display:flex;flex-direction:column;gap:10px"><div style="padding:0 4px">' + H2('Saved column templates') + '</div>' + tm + '</section>' +
    '<div style="display:flex;flex-wrap:wrap;gap:20px">' + rows(S.cat.exposures.filter((r) => r.src === 'Demo, simulated'), 'Built-in exposures (simulated)') + rows(S.cat.outcomes.filter((r) => r.src === 'Demo, simulated'), 'Built-in outcomes (simulated)') + '</div>' + DEMO_NOTE + vOgwPanel());
}
// ---- import wizard (FR-71 to FR-78) ---------------------------------------------------------------------------------------
const IMP_ROLES = [['snp', 'Variant ID (rsID)', true], ['chr', 'Chromosome', false], ['pos', 'Position', false], ['ea', 'Effect allele', true], ['oa', 'Other allele', true], ['eaf', 'Effect allele frequency', false], ['beta', 'Effect size', false], ['se', 'Standard error', false], ['p', 'P value', false], ['n', 'Sample size', false], ['z', 'Z score', false], ['ci_lower', 'Lower 95% confidence limit', false], ['ci_upper', 'Upper 95% confidence limit', false], ['test', 'Test (PLINK 2, REGENIE: rows other than ADD are left out)', false], ['oa_alt', 'ALT allele (PLINK 2: the other allele where A1 is REF)', false]];   // Round 79   // Round 77: the effect and SE can be derived (SE from effect and P; both from a Z score)
const IMP_STEPS = ['File', 'Columns', 'Study facts', 'Check and save'];
// Round 118 (I-90, I-92): one short line for every import field and option, reviewed for accuracy, clarity and agreement with the engine (requirements_spec.md)
const IMP_HELP = {"col": {"snp": "Required unless chromosome and position are given. The variant's rsID (for example rs1421085), used to match the same variant across datasets; without it, rsIDs are added from the 1000 Genomes panel.", "chr": "Optional. The chromosome of each variant. Needed with the position when the file has no rsIDs.", "pos": "Optional. The base-pair position in the genome build you give on the next step. Needed with the chromosome when the file has no rsIDs.", "ea": "Required. The allele the effect size refers to. A wrong effect allele reverses every result, so you confirm it on the next step.", "oa": "Required. The other allele of the variant. With the effect allele, it aligns both datasets of a pair to the same effect allele.", "eaf": "Optional. The frequency of the effect allele (0 to 1). It helps align A/T and C/G variants and measure instrument strength.", "beta": "The effect of one copy of the effect allele (beta, log odds ratio or odds ratio). Required unless the effects are given as Z scores.", "se": "The standard error of the effect (for odds ratios, of the log odds ratio), needed by every MR method. If missing, it is derived from the P value or the 95% limits.", "p": "Optional. The P value of each association, used to pick instruments (variants strongly associated with the exposure). Without it, P is computed from the effect and standard error.", "n": "Optional. The number of participants per variant. Not needed for IVW and most estimates; used for instrument strength, power, the direction (Steiger) test, Z-score conversion, LDSC and MRlap.", "z": "Optional. The Z score of each association, used when the effect size is given as a Z score: effect and standard error are then derived per SD. Not for binary traits.", "ci_lower": "Optional. The lower 95% confidence limit of the effect, used only to derive a missing standard error.", "ci_upper": "Optional. The upper 95% confidence limit of the effect, used only to derive a missing standard error.", "test": "Optional, for PLINK 2 and REGENIE files only. Rows whose test is not ADD (additive) are left out, so each variant keeps one additive effect.", "oa_alt": "Optional, for PLINK 2 files only. The ALT column, used as the other allele when the A1 column holds the reference (REF) allele."}, "fact": {"file": "Required. A table of GWAS summary statistics with one row per variant. It is read on this computer, never uploaded and never changed.", "name": "Required. The name of this dataset in the Data library and, unless the source names the trait, in results and the report.", "role": "Required. Whether this dataset can be an exposure, an outcome or both. A mediator is used both ways, so choose Any role for it.", "kind": "Required. A binary trait has cases and controls, and its effects are usually log odds ratios; a continuous trait is measured on a scale.", "scale": "Required. How the effect column is written. Odds ratios are converted to log odds ratios; Z scores are converted to effects per SD.", "unit": "Required. The unit of one effect, for example per SD or per year. It is written next to every estimate, in the figures and in the report.", "p_scale": "Required when a P value column is matched. Choose -log10(P) when the values are mostly above 1, for example 7.3 for P = 5e-8.", "ea_ok": "Required. Confirms which allele the effect size refers to. A swapped allele reverses the sign of every MR estimate.", "frq": "Required when a frequency column is matched. Only an effect allele frequency can align A/T and C/G variants; a minor allele frequency (MAF) cannot.", "eaf_fill": "Optional. Without frequencies, they can be taken from the 1000 Genomes panel of the ancestry below (panel installed in Settings, rsIDs needed).", "strand": "Required. Whether the alleles are on the forward strand of the reference genome; it decides how A/T and C/G variants are aligned. Choose Not sure if the paper does not say.", "n_total": "Optional. The total number of participants (cases plus controls for a binary trait). Not needed for most MR estimates; see the rule below.", "pmid": "Optional. The PubMed ID of the GWAS paper, digits only. The report cites the paper next to this dataset.", "ncase": "Optional. The number of people with the condition. With the controls, an allele frequency and the prevalence, it allows the direction (Steiger) test of a binary trait.", "ncontrol": "Optional. The number of people without the condition. Cases plus controls give the total sample size.", "build": "Required when variants have no rsIDs. The reference genome version of the positions; GRCh38 positions are converted to GRCh37, the build MR Studio uses.", "ancestry": "Required. The ancestry of the GWAS participants. It picks the matching reference panel and lets MR Studio warn when two datasets differ in ancestry.", "scope": "Required. Whether the file holds all tested variants (a complete GWAS) or only a selection, such as a published table of lead variants.", "independent": "Required for an exposure. MR needs instruments that are not correlated with each other: say whether the variants are already independent, should be pruned here, or are not for exposure use.", "sex": "Required. The sex of the GWAS participants. A sex-specific GWAS paired with a sex-combined one is flagged for review; female with male is blocked.", "ukb": "Required. Whether the GWAS includes UK Biobank participants. Used only to warn about possible participant overlap when both datasets of a pair include it.", "template": "Optional. Saves this column matching under a name, so a file with the same headings is filled in automatically next time."}, "opt": {"role.exposure": "Offered as an exposure only: its variants can become instruments.", "role.outcome": "Offered as an outcome only: it is looked up at another trait's instruments.", "role.either": "Offered as exposure, outcome or mediator.", "kind.continuous": "Effects are read per unit of the trait; the direction (Steiger) test uses the effect, standard error and sample size.", "kind.binary": "Effects are log odds ratios; the direction (Steiger) test needs cases, controls, an allele frequency and the prevalence, entered when the test is run.", "scale.beta": "The effects are used as they are (beta, or log odds ratio for a binary trait).", "scale.or": "Each odds ratio is converted to a log odds ratio; the standard error must be that of the log odds ratio.", "scale.z": "Effect and standard error are derived per SD from the Z score, a frequency and the sample size, which are both needed. Not allowed for a binary trait.", "unit.sd": "Effects are per standard deviation (SD) of the trait.", "unit.stated": "Write the unit, for example years or mmol/L; results then read per that unit.", "unit.logodds": "Effects are log odds ratios per effect allele (a binary trait).", "unit.none": "Results read per unit of the trait, and the report says the unit is not stated.", "p_scale.p": "The column holds P values between 0 and 1.", "p_scale.mlog10": "The column holds -log10(P), which is converted back to P.", "ea_ok.yes": "The effect allele column is used as the effect allele.", "ea_ok.swap": "The two allele columns are swapped before saving.", "frq.eaf": "Used to align A/T and C/G variants, to measure instrument strength and to check frequencies against the reference panel.", "frq.maf": "Used only to convert Z scores, then removed: later steps run as if there were no frequency, so A/T and C/G variants cannot be aligned by it.", "frq.none": "A/T and C/G variants cannot be aligned by frequency and are dropped, unless both datasets of a pair are declared forward strand.", "eaf_fill.none": "Kept without frequencies; the steps that need them are skipped and reported as such.", "eaf_fill.panel": "Frequencies are taken from the 1000 Genomes panel, matched by rsID and alleles; for A/T and C/G variants only when the strand is forward. The report says so.", "strand.unknown": "A/T and C/G variants are aligned by frequency (TwoSampleMR action 2): dropped when either dataset has no frequency, or when the minor allele frequency is above 0.42.", "strand.forward": "A/T and C/G variants are kept as they are when the other dataset is also a file declared forward (action 1); with OpenGWAS data they are handled as for Not sure.", "build.37": "Positions are used as they are.", "build.38": "Positions are converted to GRCh37; variants that cannot be converted are dropped and counted.", "build.unknown": "Positions are kept as in the file and not converted; datasets are matched by rsID, and methods that need GRCh37 positions take them from the 1000 Genomes panel by rsID or are not run.", "scope.genomewide": "Treated as a complete GWAS: instruments are selected from it, and genome-wide methods are offered when it has at least 200,000 usable variants.", "scope.selected": "Treated as a set of selected variants: as an outcome, an exposure's instruments must be among them; genome-wide methods need more variants.", "independent.yes": "Every variant in the file is used as an instrument as it is, with no P value threshold and no pruning.", "independent.clump": "When a study uses it, variants below your P threshold are pruned to independent ones on this computer (PLINK and the 1000 Genomes panel).", "independent.no": "Not offered as an exposure; it can still be an outcome if its role allows.", "sex.both": "Treated as a sex-combined GWAS.", "sex.female": "Treated as female only; paired with a sex-combined GWAS it is flagged for review, and with a male-only GWAS it is blocked.", "sex.male": "Treated as male only; paired with a sex-combined GWAS it is flagged for review, and with a female-only GWAS it is blocked.", "ukb.no": "No UK Biobank overlap warning is raised for this dataset.", "ukb.yes": "A warning is raised when the other dataset of a pair also includes UK Biobank.", "ancestry.EUR": "The European 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.EAS": "The East Asian 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.AFR": "The African 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.SAS": "The South Asian 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.AMR": "The American 1000 Genomes panel is used for the allele-frequency check and LD scores; a pair with another ancestry is flagged for review.", "ancestry.Mixed": "No single 1000 Genomes panel matches: the allele-frequency check is not run, and LD score methods run only after you pick a panel and accept the possible bias."}, "n_rule": "A sample-size column gives N per variant. Without one, enter the total N (or cases and controls) from the paper. If unknown, leave it empty; F from variance explained, power, Steiger, Z-score conversion, LDSC and MRlap are not run."};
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
function impNew() { return { step: 1, busy: false, head: null, mapping: {}, conf: {}, why: {}, tmpl: null, facts: { name: '', role: 'exposure', kind: '', scale: 'beta', ea_ok: 'yes', frq: 'none', p_scale: 'p', eaf_fill: 'none', strand: 'unknown', build: 'unknown', ancestry: 'EUR', n: '', scope: 'genomewide', sex: 'both', ukb: false, independent: 'no' }, report: null, checking: false, saveTmpl: false, tmplName: '', saved: null, saving: false, err: null }; }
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
      field('Trait name', impHelp('fact', 'name'), '<input id="f_name" value="' + esc(F.name) + '" style="' + inStyle + '">') +
      field('Use it as', impHelp('fact', 'role'), chips('role', [['exposure', 'Exposure'], ['outcome', 'Outcome'], ['either', 'Any role (exposure, mediator or outcome)']], F.role)) +
      field('Type of trait', impHelp('fact', 'kind'), chips('kind', [['continuous', 'Continuous'], ['binary', 'Binary (cases and controls)']], F.kind)) +
      field('Effect size is', impHelp('fact', 'scale'), chips('scale', [['beta', 'Beta or log odds'], ['or', 'Odds ratio'], ['z', 'Z score (effect and SE derived)']], F.scale)) +
      field('Unit of the effect sizes', impHelp('fact', 'unit'), chips('unit_kind', [['sd', 'SD of the trait'], ['stated', 'A stated unit'], ['logodds', 'Log odds (binary trait)'], ['none', 'Not stated']], F.unit_kind) + (F.unit_kind === 'stated' ? '<input id="f_unit" value="' + esc(F.unit || '') + '" placeholder="For example years, mmol/L or kg/m2" aria-label="Unit of the effect sizes" style="' + inStyle + ';margin-top:8px">' : '')) +
      (F.scale === 'z' ? '<div style="grid-column:1/-1;font-size:13px;color:var(--mute)">From a Z score, the effect and its standard error are derived per standard deviation of the trait: b = z / √(2f(1 − f)(N + z²)), SE = 1 / √(2f(1 − f)(N + z²)) (Zhu et al. 2016). This needs the sample size and an allele frequency (a minor allele frequency works too). Not for binary traits, whose effects would not be log odds ratios.</div>' : '') +
      (I.mapping.p ? field('The P value column holds', (I.hints && I.hints.p_scale === 'mlog10' ? 'The heading or values suggest -log10(P). ' : '') + impHelp('fact', 'p_scale') + (!I.mapping.se && F.scale !== 'z' ? ' The standard error will be derived from the effect and this P value (SE = |b| / z, Altman and Bland 2011); P values must be two-sided.' : ''), chips('p_scale', [['p', 'P value'], ['mlog10', '-log10(P)']], F.p_scale || 'p')) : '') +
      '<div style="grid-column:1/-1;padding:16px;border-radius:14px;background:var(--panel2);border:1px solid ' + (F.ea_ok === 'yes' ? 'var(--line)' : 'var(--warn)') + '">' + field('Which allele is the effect allele?', impHelp('fact', 'ea_ok') + ' Check it against your first row.', '<div style="margin:6px 0">In your first row the file says: effect allele <b class="mono">' + esc(ea || '?') + '</b>, other allele <b class="mono">' + esc(oa || '?') + '</b>.</div>' + chips('ea_ok', [['yes', 'Yes, the effect size is for ' + esc(ea || 'the effect allele')], ['swap', 'No, it is for ' + esc(oa || 'the other allele') + ' (swap them)']], F.ea_ok)) + '</div>' +
      field('The frequency column is', I.mapping.eaf ? (I.hints && I.hints.frq === 'maf' ? 'The heading says minor allele frequency. ' : '') + impHelp('fact', 'frq') : 'No frequency column was chosen.', chips('frq', [['eaf', 'Effect allele frequency'], ['maf', 'Minor allele frequency'], ['none', 'No frequency']], F.frq)) +
      (F.frq !== 'eaf' ? field('Without an effect allele frequency', impHelp('fact', 'eaf_fill'), chips('eaf_fill', [['none', 'Leave without'], ['panel', 'Take from the 1000 Genomes panel']], F.eaf_fill || 'none')) : '') +
      field('Strand of the alleles', impHelp('fact', 'strand'), chips('strand', [['unknown', 'Not sure'], ['forward', 'Forward (+) strand of the reference genome']], F.strand || 'unknown')) +
      field('Sample size' + (I.mapping.n ? ' (the file has a column)' : ''), impHelp('fact', 'n_total') + ' ' + IMP_HELP.n_rule, '<input id="f_n" inputmode="numeric" value="' + esc(F.n) + '" placeholder="For example 250000" style="' + inStyle + '">') +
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
    else if (!R) body = '<div class="mono" style="color:var(--accent)">Checking the whole file…</div>';
    else {
      const st2 = R.stats || {}, li = (arr, c, tag) => arr.map((x) => '<div style="display:flex;gap:12px;align-items:flex-start;padding:12px 16px;border-radius:12px;background:var(--panel2);border:1px solid ' + (tag === 'ERROR' ? 'var(--warn)' : 'var(--line)') + '"><span class="mono" style="flex:none;font-size:11px;color:' + c + ';padding-top:2px">' + tag + '</span><span>' + esc(x) + '</span></div>').join('');
      body = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(160px,1fr));gap:12px">' + [['Rows read', Number(st2.rows || 0).toLocaleString()], ['Variants kept', Number(st2.kept || 0).toLocaleString()], ['Palindromic', Number(st2.palindromic || 0).toLocaleString()], ['With rsID', Number(st2.snps || 0).toLocaleString()]].map((x) => '<div style="padding:16px;border-radius:14px;background:var(--panel2)"><div style="font-size:12px;color:var(--mute)">' + x[0] + '</div><div class="mono" style="font-size:24px;font-weight:500;margin-top:4px">' + x[1] + '</div></div>').join('') + '</div>' +
        (R.errors.length ? '<div style="display:flex;flex-direction:column;gap:8px">' + li(R.errors, 'var(--warn)', 'ERROR') + '</div>' : '') + (R.changes && R.changes.length ? '<div style="display:flex;flex-direction:column;gap:8px">' + li(R.changes, 'var(--accent)', 'CHANGE') + '</div>' : '') + (R.warnings.length ? '<div style="display:flex;flex-direction:column;gap:8px">' + li(R.warnings, 'var(--warn)', 'CHECK') + '</div>' : '') + (R.ok && !R.warnings.length ? '<div style="color:var(--accent)">Nothing unusual found.</div>' : '') +
        (R.ok ? '<div style="display:flex;flex-direction:column;gap:12px;padding:16px;border-radius:14px;background:var(--panel2)"><div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">Remember this column mapping</span><span style="display:block;font-size:12px;color:var(--mute)">' + esc(impHelp('fact', 'template')) + '</span></span><button type="button" role="switch" aria-checked="' + I.saveTmpl + '" data-a="imp_tmpl_toggle" style="flex:none;width:40px;height:24px;border-radius:12px;border:0;padding:0;position:relative;background:' + (I.saveTmpl ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;width:18px;height:18px;border-radius:50%;background:' + (I.saveTmpl ? 'var(--accentInk)' : 'var(--mute)') + ';left:' + (I.saveTmpl ? 19 : 3) + 'px;transition:left .15s"></span></button></div>' + (I.saveTmpl ? '<input id="f_tmpl" value="' + esc(I.tmplName) + '" placeholder="For example: FinnGen R12" style="' + inStyle + '">' : '') + '</div>' : '');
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
  const steps = ['1 · Welcome', '2 · Look and feel', '3 · Tools and data', '4 · Ready'].map((l, i) => '<div style="flex:1"><div style="height:4px;border-radius:2px;background:' + (i <= 2 ? 'var(--accent)' : 'var(--line)') + '"></div><div class="mono" style="margin-top:8px;font-size:11px;color:' + (i === 2 ? 'var(--text)' : 'var(--mute)') + '">' + l + '</div></div>').join('');
  const tasks = K.map((k) => { const done = k[2] === 100; const bad = k[3] === 'MISSING';
    return '<div style="display:flex;align-items:center;gap:16px;padding:14px 16px;border-radius:14px;background:var(--panel2)"><span style="flex:none;width:10px;height:10px;border-radius:50%;box-sizing:border-box;background:' + (done ? 'var(--accent)' : 'transparent') + ';border:2px solid ' + (bad ? 'var(--warn)' : (done ? 'var(--accent)' : 'var(--mute)')) + '"></span><div style="flex-grow:1;min-width:0"><div style="font-weight:550">' + k[0] + '</div><div style="font-size:12px;color:var(--mute)">' + esc(k[1]) + '</div></div><div style="flex:none;width:140px"><div style="height:4px;border-radius:2px;background:var(--line)"><div style="height:4px;border-radius:2px;background:var(--accent);width:' + k[2] + '%"></div></div></div><span class="mono" style="flex:none;width:64px;text-align:right;font-size:12px;color:' + (bad ? 'var(--warn)' : (done ? 'var(--accent)' : 'var(--mute)')) + '">' + k[3] + '</span></div>'; }).join('');
  return '<div style="min-height:100vh;box-sizing:border-box;padding:28px 32px 48px;background:var(--bg);color:var(--text);display:flex;flex-direction:column;gap:32px;align-items:center;width:100%">' +
    '<div style="width:100%;max-width:960px;display:flex;flex-wrap:wrap;gap:16px;align-items:center;justify-content:space-between"><div style="display:flex;align-items:center;gap:12px"><div style="width:32px;height:32px;border-radius:10px;background:var(--accent);color:var(--accentInk);display:flex;align-items:center;justify-content:center;font-weight:700;font-size:13px">MR</div><span style="font-weight:600;font-size:15px">MR Studio</span></div><div style="width:210px">' + themeButton(false, true) + '</div></div>' +
    '<div style="width:100%;max-width:960px;display:flex;gap:8px" aria-label="Setup progress">' + steps + '</div>' +
    '<div style="width:100%;max-width:960px;box-sizing:border-box;padding:40px;border-radius:24px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:28px">' + noticeBar() +
    '<div><h1 style="margin:0 0 8px;font-size:30px;line-height:1.15;letter-spacing:-0.025em;font-weight:650">Getting your workspace ready</h1><p style="margin:0;color:var(--mute);max-width:620px">This happens once. The engine and the statistics packages are inside the app, so there is nothing to install. The items marked LATER are planned and are not part of this version.</p></div>' +
    '<div style="display:flex;flex-direction:column;gap:12px">' + tasks + '</div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;border-top:1px solid var(--line);padding-top:24px"><div style="flex:1 1 320px"><div style="font-weight:550;margin-bottom:4px">OpenGWAS access token <span style="color:var(--mute);font-weight:400">(optional now)</span></div><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Needed only to search and download public GWAS. You can add it later in Settings.</div>' + ogwTokenCtl() + '</div>' +
    '<div style="flex:1 1 320px"><div style="font-weight:550;margin-bottom:4px">Where should your studies live?</div><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Results, figures and reports are saved here. You can change it in Settings.</div><div style="display:flex;align-items:center;gap:10px;height:44px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg)"><span class="mono" style="flex-grow:1;font-size:12px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(S.root) + '</span></div></div></div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:16px;align-items:center;justify-content:space-between"><span style="font-size:12px;color:var(--mute)">The reference panel is optional and can be downloaded at any time in Settings.</span>' + cta('Continue', 'setup_done', '', 'display:inline-flex;padding:0 28px') + '</div></div></div>';
}
function vQuestion() {
  const kinds = KINDS.filter((k) => k[4]).map((k) => { const sel = S.kind === k[0], on = k[4];   // Round 116 (I-32): planned kinds (drug target, version 1.1) are not shown
    return '<button type="button" class="row" data-a="kind" data-v="' + k[0] + '" ' + (on ? '' : 'disabled') + ' aria-pressed="' + sel + '" style="display:flex;align-items:center;gap:16px;width:100%;box-sizing:border-box;padding:20px;border-radius:16px;color:var(--text);opacity:' + (on ? 1 : .55) + ';background:' + (sel ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (sel ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s"><span style="flex:none;width:20px;height:20px;border-radius:50%;box-sizing:border-box;display:flex;align-items:center;justify-content:center;border:1.5px solid ' + (sel ? 'var(--accent)' : 'var(--mute)') + '"><span style="width:10px;height:10px;border-radius:50%;background:' + (sel ? 'var(--accent)' : 'transparent') + '"></span></span><span style="flex-grow:1;min-width:0;text-align:left"><span style="display:block;font-size:16px;font-weight:600;letter-spacing:-0.01em">' + k[1] + '</span><span style="display:block;color:var(--mute);margin-top:2px">' + k[2] + '</span></span><span class="mono" style="flex:none;font-size:11px;color:var(--mute);text-align:right">' + (on ? k[3] : 'PLANNED') + '</span></button>'; }).join('');
  const locked = !!S.study;
  const toggle = '<button type="button" role="switch" aria-checked="' + S.prereg + '" data-a="prereg" style="flex:none;width:40px;height:24px;border-radius:12px;border:0;padding:0;position:relative;background:' + (S.prereg ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;width:18px;height:18px;border-radius:50%;background:' + (S.prereg ? 'var(--accentInk)' : 'var(--mute)') + ';left:' + (S.prereg ? 19 : 3) + 'px;transition:left .15s"></span></button>';
  const main = '<header style="max-width:680px">' + eyebrow('STEP 1 OF 7 · QUESTION') + h1('What do you want to find out?') + sub('Choose the kind of question. The app sets up the right analyses, and you can still change any choice later.') + '</header>' +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><section style="flex:999 1 520px;min-width:0;display:flex;flex-direction:column;gap:10px">' + kinds + '</section>' +
    '<aside style="flex:1 1 300px;max-width:400px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:18px">' +
    '<div><label for="nm" style="display:block;font-weight:550;margin-bottom:8px">Study name</label><input id="nm" value="' + esc(S.name) + '" ' + (locked ? 'disabled' : '') + ' placeholder="For example: Exposure A and outcome B" style="width:100%;box-sizing:border-box;height:44px;padding:0 14px;border-radius:12px;border:1px solid ' + (S.err ? 'var(--warn)' : 'var(--line)') + ';background:var(--bg);color:var(--text);font:inherit;' + (locked ? 'opacity:.6' : '') + '">' + (S.err ? '<div style="margin-top:8px;font-size:12px;color:var(--warn)">' + esc(S.err) + '</div>' : (locked ? '<div style="margin-top:8px;font-size:12px;color:var(--mute)">The study folder exists, so the name is fixed.</div>' : '<div style="margin-top:8px;font-size:12px;color:var(--mute)">This becomes the folder name in ' + esc(S.root) + '.</div>')) + '</div>' +
    '<div><label for="aim" style="display:block;font-weight:550;margin-bottom:4px">Your aim, in your own words</label><div style="font-size:12px;color:var(--mute);margin-bottom:8px">Used to start the Methods section of your draft.</div><textarea id="aim" rows="4" style="width:100%;box-sizing:border-box;padding:12px 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit;resize:vertical">' + esc(S.aim) + '</textarea></div>' +
    '<div style="display:flex;align-items:center;gap:12px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><span style="flex-grow:1"><span style="display:block;font-weight:550">Write a pre-registration plan</span><span style="display:block;font-size:12px;color:var(--mute)">Fixes your methods before you see results. Your choice is saved in the study and reported; you write and register the plan itself.</span></span>' + toggle + '</div>' +
    cta('Continue to data' + svg(IC.arrow, 16, 2.2), 'q_next') + '</aside></div>';
  return frame('study', 'question', main);
}
function rowItem(r, key) {
  const sel = S[key].indexOf(r.id) >= 0;
  return '<button type="button" class="row" data-a="pick_' + key + '" data-v="' + esc(r.id) + '" aria-pressed="' + sel + '" style="display:flex;align-items:center;gap:12px;width:100%;box-sizing:border-box;padding:14px;border-radius:14px;color:var(--text);background:' + (sel ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (sel ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s"><span style="flex:none;width:20px;height:20px;border-radius:6px;display:flex;align-items:center;justify-content:center;box-sizing:border-box;color:var(--accentInk);background:' + (sel ? 'var(--accent)' : 'transparent') + ';border:1.5px solid ' + (sel ? 'var(--accent)' : 'var(--mute)') + '">' + (sel ? svg(IC.tick, 12, 3.5) : '') + '</span><span style="flex-grow:1;min-width:0;text-align:left"><span style="display:block;font-weight:550;font-size:14px">' + esc(r.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);margin-top:2px">' + esc(r.src) + ' · <span title="' + esc(IMP_HELP.n_rule) + '">N ' + esc(r.n) + '</span>' + (r.pub ? ' · ' + esc(r.pub) : '') + '</span>' + (r.ready ? '<span style="display:block;font-size:12px;margin-top:4px;color:' + (r.ready_lvl === 'warn' ? 'var(--warn)' : 'var(--mute)') + '">' + esc(r.ready) + '</span>' : '') + '</span>' + (r.src === 'Imported' || r.src === 'OpenGWAS' ? '<span class="mono" style="flex:none;font-size:11px;padding:3px 8px;border-radius:999px;color:var(--accent);border:1px solid var(--accent)">' + (r.src === 'OpenGWAS' ? 'OPENGWAS' : 'IMPORTED') + '</span>' : '') + '<span class="mono" style="flex:none;font-size:11px;padding:3px 8px;border-radius:999px;color:' + (r.anc === 'Mixed' ? 'var(--warn)' : 'var(--mute)') + ';border:1px solid var(--line)">' + esc(r.anc) + '</span></button>';
}
// Round 118 (I-95): a selection that is no longer in the Data library, or no longer a valid choice for its column, is dropped and said once
function pruneSel() {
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
  // Round 116 (I-25): the chosen datasets first, then the newest saved, the built-in simulated traits last; Round 118 (I-94): each column puts its own selection first, in the order chosen
  const q = S.q.trim().toLowerCase(), flt = (l, sel) => l.filter((r) => !q || r.name.toLowerCase().indexOf(q) >= 0).map((r, i) => [r, i]).sort((a, b) => {
    const ia = sel.indexOf(a[0].id), ib = sel.indexOf(b[0].id); if ((ia >= 0) !== (ib >= 0)) return ia >= 0 ? -1 : 1; if (ia >= 0) return ia - ib;
    const da = /^Demo/.test(a[0].src || '') ? 1 : 0, db = /^Demo/.test(b[0].src || '') ? 1 : 0; if (da !== db) return da - db;
    return String(b[0].saved || '').localeCompare(String(a[0].saved || '')) || a[1] - b[1]; }).map((x) => x[0]);
  const ex = flt(S.cat.exposures, S.ex || []), out = flt(S.cat.outcomes, S.out || []), kinds = selKinds(), mixed = !!(kinds.imp && kinds.sim), anyImp = !!kinds.imp, mediation = S.kind === 'mediation', nmed = (S.med || []).length, pairs = mixed ? 0 : mediation ? (S.ex.length === 1 && S.out.length === 1 && nmed ? 1 + 2 * nmed + (nmed > 1 ? 1 : 0) : 0) : S.kind === 'multi' ? (S.ex.length >= 2 && S.ex.length <= 6 ? S.out.length : 0) : S.ex.length * S.out.length, allRows = S.cat.exposures.concat(S.cat.outcomes), selOg = (id) => (allRows.find((r) => r.id === id) || {}).src === 'OpenGWAS', impIds = S.ex.concat(S.out).filter(isLib), ogAny = impIds.some(selOg), fileAny = impIds.some((id) => !selOg(id));
  const lnk = (lab, act, v) => '<button type="button" data-a="' + act + '" data-v="' + v + '" style="padding:0;border:0;background:transparent;color:var(--accent);font-size:12px;text-decoration:underline;cursor:pointer">' + lab + '</button>';   // Round 89: add data from the study
  const sect = (t, list, key, cnt) => '<section style="flex:1 1 260px;min-width:0;display:flex;flex-direction:column;gap:10px"><div style="display:flex;justify-content:space-between;align-items:baseline;padding:0 4px">' + H2(t) + '<span class="mono" style="font-size:12px;color:var(--accent)">' + cnt + ' selected</span></div>' + (cnt ? '<div style="padding:0 4px;margin-top:-6px;font-size:12px;color:var(--mute)">Selected: ' + esc((S[key] || []).map((id) => ((S.cat.exposures.concat(S.cat.outcomes)).find((r) => r.id === id) || {}).name || String(id).replace(/^lib:/, '')).join(', ')) + '</div>' : '') + ('<div style="display:flex;flex-wrap:wrap;gap:14px;padding:0 4px;margin-top:-4px">' + lnk('Import a file', 'imp_from_data', key) + lnk('Find on OpenGWAS', 'find_online', key) + '</div>') + (list.length ? list.map((r) => rowItem(r, key)).join('') : '<div style="color:var(--mute);padding:8px 4px">No trait matches "' + esc(S.q) + '".</div>') + '</section>';
  const dot = (c) => '<span style="width:8px;height:8px;border-radius:50%;background:' + c + '"></span>';
  const rd = (a, b) => '<div style="display:flex;gap:10px;align-items:center">' + dot('var(--accent)') + '<span style="flex-grow:1">' + a + '</span><span class="mono" style="font-size:12px;color:var(--mute)">' + b + '</span></div>';
  const pops = ['EUR', 'EAS', 'AFR'].map((p) => { const on = S.pop === p, avail = p === 'EUR'; return '<button type="button" ' + (avail ? 'data-a="pop" data-v="' + p + '"' : 'disabled title="The simulated traits are European only"') + ' style="padding:6px 14px;border-radius:999px;font-size:13px;font-weight:500;opacity:' + (avail ? 1 : .5) + ';color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + p + '</button>'; }).join('');
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:620px">' + eyebrow('STEP 2 OF 7 · DATA') + (mediation ? h1('Choose the exposure, mediators and outcome') + sub('One exposure, one outcome and one to five mediators. With OpenGWAS downloads, the app prepares what each mediator needs when you continue: the mediator looked up at the exposure\'s instruments, and its own instruments for the multivariable steps.') : h1('Choose exposures and outcomes') + sub(S.kind === 'multi' ? 'Pick two to six exposures and one or more outcomes. With OpenGWAS downloads, every exposure and the outcome are looked up on OpenGWAS at the joint instruments when you continue, so any download of the outcome trait works, whichever exposure it was made for.' : 'Pick one or more of each. Every exposure is paired with every outcome, and the app checks each pair before you spend time on it.')) + '</div>' +
    '<label style="display:flex;align-items:center;gap:10px;padding:0 14px;height:44px;min-width:260px;border-radius:12px;background:var(--panel);border:1px solid var(--line);color:var(--mute)"><svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true"><circle cx="11" cy="11" r="7"></circle><path d="' + IC.search + '"></path></svg><input id="q" aria-label="Search traits" placeholder="Search ' + (S.cat.exposures.length + S.cat.outcomes.length) + ' traits" value="' + esc(S.q) + '" style="flex-grow:1;border:0;outline:0;background:transparent;color:var(--text);font:inherit"></label></header>' + (tokenMissing() && Object.values(pendLoad() || {}).some((L) => L && L.length) ? tokenAsk() : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 560px;min-width:0;display:flex;flex-wrap:wrap;gap:20px">' + selGoneNote() + (mediation ? sect('Exposure', ex, 'ex', S.ex.length) + sect('Mediators', medCandidates(ex, out).map((r, i) => [r, i]).sort((a, b) => { const ia = S.med.indexOf(a[0].id), ib = S.med.indexOf(b[0].id); if ((ia >= 0) !== (ib >= 0)) return ia >= 0 ? -1 : 1; return ia >= 0 ? ia - ib : a[1] - b[1]; }).map((x) => x[0]), 'med', nmed) + sect('Outcome', out, 'out', S.out.length) : sect('Exposures', ex, 'ex', S.ex.length) + sect('Outcomes', out, 'out', S.out.length)) + '<div style="flex:1 1 100%;display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:14px 16px;border-radius:14px;border:1px dashed var(--line);font-size:13px;color:var(--mute)"><span style="flex:1 1 260px">' + (S.q.trim() ? 'Not finding <b style="color:var(--text)">' + esc(S.q.trim()) + '</b>? ' : 'Need a trait that is not listed? ') + 'Search OpenGWAS, download it, and come back here with your selection kept.</span><button type="button" data-a="find_online" style="padding:8px 14px;border-radius:10px;font-size:13px;font-weight:550;border:1px solid var(--accent);background:transparent;color:var(--accent)">Find more on OpenGWAS</button></div>' + '</div>' +
    '<aside style="flex:1 1 300px;max-width:380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Your study</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + pairs + '</span><span style="color:var(--mute)">' + (S.kind === 'multi' ? 'multivariable model' + (pairs === 1 ? '' : 's') + (pairs ? ' (' + S.ex.length + ' exposures together on ' + (pairs === 1 ? 'the outcome' : 'each outcome') + ')' : '') : 'exposure–outcome pair' + (pairs === 1 ? '' : 's')) + (S.kind === 'bidir' && pairs ? ', analysed in both directions (' + 2 * pairs + ' analyses; the reverse is prepared at Check)' : '') + '</span></div></div>' +
    '<div><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Population</div><div style="display:flex;flex-wrap:wrap;gap:8px">' + pops + '</div><div style="font-size:12px;color:var(--mute);margin-top:10px">' + (anyImp ? (ogAny && !fileAny ? 'Ancestry is the one OpenGWAS lists for each dataset. This app does not verify it.' : ogAny ? 'Ancestry is what OpenGWAS lists for downloaded datasets, or what you declared when you imported a file. This app does not verify it.' : 'Ancestry is what you declared when you imported the file. It is not verified.') : 'Ancestry is declared, not verified, for simulated traits: <span class="mono" style="color:var(--text)">EUR</span>') + '</div></div>' +
    (mixed ? '<div role="alert" style="padding:12px;border-radius:12px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn);font-size:13px">A simulated trait cannot be paired with an imported one. Choose only simulated traits, or only imported ones.</div>' : '') +
    '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">Data readiness</div>' + (anyImp ? rd('Alleles aligned to the exposure', 'on the next step') + rd('Units', esc(unitsNow())) + rd('Sample overlap', 'not tested') + '<div style="font-size:12px;color:var(--mute)">' + (ogAny && !fileAny ? 'Sample overlap is not tested yet. The next steps show what happened to every instrument.' : 'Genome build and sample overlap are not tested yet. The next steps show what happened to every instrument.') + '</div>' : rd('Genome build harmonised', 'simulated') + rd('Units', 'simulated') + rd('Sample overlap', 'none by design') + '<div style="font-size:12px;color:var(--mute)">Simulated data pass these checks by construction. Real data will be tested.</div>') + '</div>' +
    '<button type="button" class="cta" data-a="d_next" ' + (pairs || (S.kind === 'multi' && S.ex.length && S.out.length) ? '' : 'disabled') + ' style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (pairs ? 1 : .5) + '">Continue to check' + svg(IC.arrow, 16, 2.2) + '</button></aside></div>' + DEMO_NOTE;
  return frame('study', 'data', main);
}
const isLib = (id) => String(id).indexOf('lib:') === 0;
function selKinds() { const k = {}; S.ex.concat(S.out, S.kind === 'mediation' ? (S.med || []) : []).forEach((id) => { k[isLib(id) ? 'imp' : 'sim'] = true; }); return k; }
function minInst(m) { const f = instFacts(m); return f ? Math.min.apply(null, f.map((x) => x.instruments)) : null; }
// Round 116 (I-20): a card counts the instruments of the pairs it runs on: univariable methods the single-exposure pairs, multivariable
// methods the multivariable sets (in a mediation study both exist, with different counts).
function instFacts(m) { if (!S.facts) return null; const mv = (f) => !!(f.ledger && f.ledger.mv) || Array.isArray(f.ex_id); const own = S.facts.filter((f) => !m || mv(f) === !!m.mv); return own.length ? own : S.facts; }
function instTxt(m) { const f = instFacts(m); if (!f) return '…'; const v = f.map((x) => x.instruments), lo = Math.min.apply(null, v), hi = Math.max.apply(null, v), mixed = S.facts.some((x) => !!(x.ledger && x.ledger.mv) || Array.isArray(x.ex_id)) && S.facts.some((x) => !(x.ledger && x.ledger.mv) && !Array.isArray(x.ex_id));
  return (lo === hi ? String(lo) : lo + ' to ' + hi) + (mixed ? (m && m.mv ? ' in the multivariable set' : ' in the single-exposure pairs') : ''); }
// Round 118 (I-99): the count as a phrase that reads in a sentence: "the 157 to 166 instruments of the single-exposure pairs"
function instPhrase(m) { const t = instTxt(m), x = t.match(/^(.*?) in the (multivariable set|single-exposure pairs)$/); return x ? 'the ' + x[1] + ' instruments of the ' + x[2] : t + ' instruments'; }
function notChecked() { return !(S.facts && S.facts.length); }
// Round 118 (I-72): a detector card says it runs by default and can be turned off
function methodState(m) { const r = methodState0(m); if (DET_IDS.indexOf(m.id) >= 0 && r.st !== 'locked') return Object.assign({}, r, { why: 'Runs by default as an outlier check; you can turn it off. ' + r.why }); return r; }
function methodState0(m) {
  // Round 72c: IVW after Steiger filtering needs the population prevalence of every binary trait (as the Steiger test does); without it
  // the script stops, so the card is locked with where to enter it, and the Run step never sends it (real-data test, LDL on CHD).
  if (m.id === 'ivw_steiger') { const miss = steigerBinTraits().filter((b) => !prevOk(S.prev[b.id])); if (miss.length) return { st: 'locked', why: 'Needs the population prevalence of ' + miss.map((b) => b.name).join(' and ') + ': open Customise on the Inverse-variance weighted card and enter it in percent under the direction test.' }; }
  // Round 116 (I-39): before any pair is checked there are no counts to judge by, so no method is offered yet
  if (m.built && notChecked()) return { st: 'locked', why: 'The data are not checked yet. Go back to Check first.' };
  if (m.built) {
    const fe = S.feas && S.feas.methods && S.feas.methods[m.id], mi = minInst(m), mt = instTxt(m);
    if (fe) {   // feasibility engine (feasibility_rules.csv): first blocking rule, else first warning, else the instrument count
      const rs = fe.reasons || [], own = rs.filter((r) => STUDY_RULES.indexOf(r.rule) < 0), top = own.find((r) => r.level === 'BLOCK') || own.find((r) => r.level === 'WARN');
      const base = m.min >= 3 ? 'Needs ' + m.min + ' or more instruments. You have ' + instPhrase(m) + '.' : 'Runs with ' + instPhrase(m) + '.';
      return { st: fe.state, why: top ? top.msg : base + (rs.some((r) => r.level === 'WARN') ? ' Study-wide notes apply (panel on the right).' : ''), reasons: rs };
    }
    if (mi != null && mi < m.min) return { st: 'locked', why: 'Needs ' + m.min + ' or more instruments. The smallest pair has ' + mi + '.' };
    return { st: 'ok', why: m.min >= 3 ? 'Needs ' + m.min + ' or more instruments. You have ' + instPhrase(m) + '.' : 'Runs with ' + instPhrase(m) + '.' }; }
  if (m.where) return { st: 'locked', why: m.where };
  return { st: 'locked', why: m.plan || 'Not available in this version.' };
}
// ---- Steiger direction test, as part of IVW -------------------------------------------------------------------------------------
// Binary traits of the selected pairs (they need a prevalence), as [{ id, name }], from the engine facts.
// Round 80: datasets made from the same OpenGWAS GWAS (for example its instruments and its look-up for another exposure) share one prevalence
function gwasOf(id) { const c = (S.cat && S.cat.exposures || []).concat(S.cat && S.cat.outcomes || []).find((x) => x.id === id); return c && c.gwas ? c.gwas : ''; }
function sameGwas(id) { const g = gwasOf(id); if (!g) return [id]; return Array.from(new Set([id].concat((S.cat.exposures || []).concat(S.cat.outcomes || []).filter((x) => x.gwas === g).map((x) => x.id)))); }
// Round 80: an OpenGWAS download states its population (OpenGWAS's words) and, when another panel was used for its instruments, that panel
function ancTxt(anc, gpop, og) { if (gpop && gpop !== anc) return gpop + ' (OpenGWAS); its instruments were clumped with the 1000 Genomes ' + anc + ' panel'; return (gpop || anc) + (og ? ' (from OpenGWAS)' : ' (declared at import)'); }
function steigerBinTraits() {
  const out = [], seen = {};
  (S.facts || []).forEach((f) => { if (!f.steiger) return; [[f.steiger.bin_x, f.ex_id, f.exposure], [f.steiger.bin_y, f.out_id, f.outcome]].forEach((x) => { const k = gwasOf(x[1]) || x[1]; if (x[0] && !seen[k]) { seen[k] = 1; out.push({ id: x[1], name: x[2] + (gwasOf(x[1]) ? ' (' + gwasOf(x[1]) + ')' : '') }); } }); });
  return out;
}
const prevOk = (v) => typeof v === 'number' && isFinite(v) && v > 0 && v < 1;
// Can the test run for this pair (facts f)? Returns { ok, why }.
function steigerPair(f) {
  if (!f) return { ok: false, why: 'Checking the data…' };
  if (f.instruments < STEIGER.min) return { ok: false, why: 'Needs ' + STEIGER.min + ' or more instruments; this pair has ' + f.instruments + '.' };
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
const STEIGER_TAG = { ok: ['ON', 'var(--accent)'], partial: ['PARTLY', 'var(--warn)'], needs: ['NEEDS INPUT', 'var(--warn)'], locked: ['NOT POSSIBLE', 'var(--mute)'], off: ['OFF', 'var(--mute)'] };
function steigerSwitch() {
  const ss = steigerState(), on = S.steiger, tg = STEIGER_TAG[ss.st];
  return '<button type="button" role="switch" aria-checked="' + on + '" data-a="steiger_toggle" title="' + esc(ss.why) + '" aria-label="Steiger direction test, part of IVW: ' + tg[0] + '. ' + esc(ss.why) + '" style="display:inline-flex;max-width:100%;box-sizing:border-box;align-items:center;gap:8px;padding:6px 10px 6px 6px;border-radius:999px;border:1px solid var(--line);background:var(--panel);color:var(--text);font-size:12px;font-weight:550"><span style="position:relative;flex:none;width:28px;height:16px;border-radius:999px;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:2px;left:' + (on ? '14px' : '2px') + ';width:12px;height:12px;border-radius:50%;background:' + (on ? 'var(--accentInk)' : 'var(--panel)') + '"></span></span>Direction test (Steiger)<span class="mono" style="font-size:10px;color:' + tg[1] + '">' + tg[0] + '</span></button>';
}
// Round 39: leave-one-out and single-variant analyses, part of IVW like the Steiger test (needs 3 or more instruments).
function looState() {
  if (!S.loo) return { st: 'off', why: 'Turned off. The draft text will not report a leave-one-out analysis.' };
  const k = minInst(); if (k && k < 3) return { st: 'locked', why: 'Needs 3 or more instruments in every pair.' };
  return { st: 'ok', why: 'IVW is re-estimated with each variant left out in turn, and each variant gets its own Wald ratio (leave-one-out and funnel plots).' };
}
function looSwitch() {
  const ls = looState(), on = S.loo, tg = STEIGER_TAG[ls.st];
  return '<button type="button" role="switch" aria-checked="' + on + '" data-a="loo_toggle" title="' + esc(ls.why) + '" aria-label="Leave-one-out and single-variant analyses, part of IVW: ' + tg[0] + '. ' + esc(ls.why) + '" style="display:inline-flex;max-width:100%;box-sizing:border-box;align-items:center;gap:8px;padding:6px 10px 6px 6px;border-radius:999px;border:1px solid var(--line);background:var(--panel);color:var(--text);font-size:12px;font-weight:550"><span style="position:relative;flex:none;width:28px;height:16px;border-radius:999px;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:2px;left:' + (on ? '14px' : '2px') + ';width:12px;height:12px;border-radius:50%;background:' + (on ? 'var(--accentInk)' : 'var(--panel)') + '"></span></span>Leave-one-out<span class="mono" style="font-size:10px;color:' + tg[1] + '">' + tg[0] + '</span></button>';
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
function selList(sel, all) { if (!sel.length) return '';
  const nm = (id) => { const m = all.find((x) => x.id === id) || METHODS.find((x) => x.id === id); return m ? (m.short || m.name) : id; }, sub = (t, k) => '<li style="list-style:none;margin-left:-4px;font-size:12px;color:var(--mute)">↳ ' + esc(t) + ' <span style="font-style:italic">(' + k + ')</span></li>';
  const firstEg = sel.find((x) => x === 'egger' || x === 'radegger'), fc = S.facts || [], lowI2 = fc.some((x) => x.i2gx != null && isFinite(x.i2gx) && x.i2gx < 0.9 && !(x.ledger && x.ledger.mv));
  const rows = sel.map((id) => '<li>' + esc(nm(id)) + '</li>' + (id === 'ivw_mre' ? (S.loo ? sub('Leave-one-out and single-variant analyses', 'option') : '') + (S.steiger ? sub('Steiger direction test', 'option') : '') : '') +
    (lowI2 && id === firstEg && sel.indexOf('egger_simex') < 0 ? sub('MR-Egger (SIMEX)', 'added by itself') : ''));
  return '<ol style="margin:12px 0 0;padding-left:22px;display:flex;flex-direction:column;gap:4px;font-size:13px">' + rows.join('') + '</ol>'; }
function vMethods() {
  const all = kindMethods().map((m) => Object.assign({}, m, methodState(m))), avail = all.filter((m) => m.st !== 'locked');
  const f = S.mfilter, list = all.filter((m) => f === 'all' || (f === 'ok' && m.st !== 'locked') || (f === 'locked' && m.st === 'locked'));
  const sel = S.methods.filter((id) => avail.some((m) => m.id === id));
  const cards = selFirst(list, sel).map((m) => { const locked = m.st === 'locked', chk = m.st === 'check', on = sel.indexOf(m.id) >= 0, col = locked ? 'var(--mute)' : (chk ? 'var(--warn)' : 'var(--accent)');
    const custom = (!locked && on) ? '<span role="button" tabindex="0" data-a="customise" data-v="' + m.id + '" style="margin-top:4px;font-size:12px;font-weight:550;color:var(--accent);text-decoration:underline;cursor:pointer">Customise</span>' : '';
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
    (nc && !S.factErr.length ? '<div role="status" style="padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn)">The data are not checked yet, so no method can be judged. Go back to Check: the methods open once each pair has been checked.</div>' : '') +
    (S.factErr.length ? '<div role="alert" style="padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn)">' + esc(S.factErr.join(' ')) + ' Go back to Data and change the selection.</div>' : '') + '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 560px;min-width:0;display:flex;flex-direction:column;gap:18px"><div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center">' + fl + '</div><div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:14px">' + cards + '</div></div>' +
    '<aside style="flex:1 1 300px;max-width:380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Selected</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + sel.length + '</span><span style="color:var(--mute)">of ' + avail.length + ' available methods</span></div>' + selList(sel, all) + '</div>' +
    '<button type="button" data-a="preset" style="height:44px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:14px">Use the standard publication set</button>' +
    '<button type="button" data-a="select_all" style="height:44px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">Select every available method</button>' +
    '<div style="font-size:11px;color:var(--mute);margin-top:6px">' + esc(presetText(S.kind)) + '</div>' +
    '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">' + (nc ? 'Not checked yet' : 'What the engine found for ' + head) + '</div><div style="display:flex;justify-content:space-between"><span>Instruments</span><span class="mono">' + rng('instruments') + '</span></div><div style="display:flex;justify-content:space-between"><span>Mean F-statistic</span><span class="mono" style="text-align:right">' + esc(fTxt()) + '</span></div><div style="display:flex;justify-content:space-between"><span>Ancestry match</span><span class="mono">' + (fc.length ? esc(fc.map((x) => x.exposure + ' → ' + x.outcome + ': ' + (x.gpop_x || x.anc_x) + '/' + (x.gpop_y || x.anc_y)).join('; ')) : '…') + '</span></div><div style="display:flex;justify-content:space-between"><span>Sample overlap</span><span class="mono">' + (nc ? '…' : fc.some((x) => !x.simulated) ? ovSummary(fc) : 'None (simulated)') + '</span></div></div>' +
    (nc ? '' : '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">Rough guide to the run time for your selection: <span class="mono" style="color:var(--text)">about ' + (secs >= 90 ? Math.round(secs / 60) + ' min' : secs + ' sec') + '</span> (MR-PRESSO and bootstrap methods can take much longer). The Run screen shows the time elapsed. Each pair is saved as soon as it finishes, so a closed laptop never loses finished work.</div>') +
    mvCovPanel() + studyNotes() + checkSummary() +
    '<button type="button" class="cta" data-a="m_next" ' + (sel.length ? '' : 'disabled') + ' style="display:flex;align-items:center;justify-content:center;gap:8px;height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (sel.length ? 1 : .5) + '">Run analysis' + svg(IC.run, 16, 2.2) + '</button></aside></div>' + DEMO_NOTE;
  return frame('study', 'methods', main) + (S.custom ? vCustomise() : '') + (S.why ? vWhy() : '');
}
const PRESETS = { ci_level: [[0.9, '90%'], [0.95, '95%'], [0.99, '99%']], min_f: [[0, 'Off'], [10, '10']], nboot: [[500, '500'], [1000, '1000'], [5000, '5000']], phi: [[0.25, '0.25'], [0.5, '0.5'], [1, '1']], nbdist: [[1000, '1000'], [5000, '5000'], [10000, '10000']], signif: [[0.01, '0.01'], [0.05, '0.05']], alpha: [[0.001, '0.001'], [0.01, '0.01'], [0.05, '0.05']] };
const MSHORT = (id) => { const m = METHODS.find((x) => x.id === id) || (id === 'steiger' ? STEIGER : null); return m ? m.short : id; };
const MCOL = { gsmr: '#2f7d6d', grapple: '#6a5a2f', ppmr: '#2f5a6a', ivw_steiger: '#6b7f3a', bwmr: '#5a4a8a', grip: '#9a4f2a', mrmix: '#3a7a6b', egger_boot: '#c2703a', pwm: '#5f86c4', smode_nome: '#d98fb0', wmode_nome: '#b85c8a', rucker: '#6f7d3a', maxlik: '#3f6fb5', mbe: '#a0527a', cml: '#2f8a7a', robust_ivw: '#6b5b2e', pivw: '#4a5aa0', egger_rob: '#b8743a', hetpen: '#7a5a9a', clr: '#4f7f8f', mvivwme: '#3b6fa0', mvgmm: '#8a6a3a', ivw_mre: 'var(--accent)', divw: '#8fa3c8', raps: '#c9a46b', conmix: '#86b96a', lasso: '#c98ab8', egger_simex: '#e8a873', egger: 'var(--warn)', wm: '#6aa7ff', smed: '#c58cff', mode: '#ff8fb1', smode: '#5fd0b8', presso: '#e6b422', radial: '#7bd36b', radegger: '#c9776b' };
const schOf = (k) => (S.schemas[S.custom] || {})[k] || (S.custom === 'ivw_mre' ? (S.schemas.steiger || {})[k] : undefined);
const pcur = (k, p) => (S.params[k] == null ? p.default : S.params[k]);
const pisdef = (k, p) => (p.type === 'double' ? Number(pcur(k, p)) === Number(p.default) : String(pcur(k, p)) === String(p.default));
function pshow(k, p, v) {
  if (p.type === 'enum') { const i = (p.values || []).indexOf(v); return i >= 0 && p.value_labels ? p.value_labels[v] : String(v); }
  return k === 'ci_level' ? (Math.round(Number(v) * 1000) / 10) + '%' : (k === 'min_f' && Number(v) === 0 ? 'Off' : String(v));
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
    const pct = k === 'ci_level', shown = pct ? Math.round(Number(v) * 1000) / 10 : v, lo = pct ? p.min * 100 : p.min, hi = pct ? p.max * 100 : p.max;
    const chips = (PRESETS[k] || []).map((c) => { const on = Number(v) === c[0]; return '<button type="button" data-a="param_set" data-v="' + k + '|' + c[0] + '" aria-pressed="' + on + '" style="padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + c[1] + '</button>'; }).join('');
    ctl = '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:10px">' + chips + '<span style="display:flex;align-items:center;gap:8px"><input id="p_' + k + '" data-param="' + k + '"' + (pct ? ' data-pct="1"' : '') + ' type="number" step="' + (pct ? '0.1' : (p.type === 'integer' || k === 'min_f' ? '1' : 'any')) + '" min="' + lo + '" max="' + hi + '" value="' + esc(shown) + '" aria-label="' + esc(p.label) + (pct ? ' in percent' : '') + '" style="width:110px;box-sizing:border-box;height:40px;padding:0 12px;border-radius:12px;border:1px solid var(--line);background:var(--bg);color:var(--text);font:inherit"><span style="color:var(--mute)">' + (pct ? '%' : '') + '</span></span></div><div style="display:flex;align-items:center;gap:12px">' + tag + '</div><div class="mono" style="font-size:11px;color:var(--mute)">Allowed ' + lo + (pct ? '%' : '') + ' to ' + hi + (pct ? '%' : '') + ' · default ' + pshow(k, p, p.default) + '</div>';
  }
  return '<div style="display:flex;flex-direction:column;gap:10px"><div><div style="font-weight:550;margin-bottom:4px">' + esc(p.label) + '</div><div style="font-size:12px;color:var(--mute)">' + esc(p.hint) + '</div></div>' + ctl + '</div>';
}
const NOT_ADJUSTABLE = {
  ivw_mre: 'Not adjustable here: instrument P-value threshold, clumping (r² and window) and handling of palindromic variants. They belong to data preparation and are set when the data are downloaded. Steiger filtering (removing variants by the Steiger test) is not offered: the guidelines warn against removing variants on the basis of the data. The direction test below checks the direction without removing any variant.',
  wm: 'The weighted median in TwoSampleMR has no other adjustable arguments: each variant is weighted by the inverse of the second-order variance of its single-variant ratio, as the package defines it. It needs at least 3 variants and at least half of the weight to come from valid instruments.',
  divw: 'Debiased IVW in MendelianRandomization has no other adjustable arguments. It removes the bias of IVW toward the null from weak instruments; its condition number, (mean F - 1) x the square root of the number of instruments, should exceed 20.',
  raps: 'Not adjustable here: the empirical Bayes shrinkage variant of mr.raps (a later method); MR Studio runs the published estimator (shrinkage = FALSE), as TwoSampleMR does by default.',
  conmix: 'Not adjustable here: the search range of the grid (CIMin, CIMax), which the package sets from the data. The method gives no standard error.',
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
  const ok = Number(d.value) === 1, sig = d.p != null && d.p < 0.05, wn = w && w.note && w.note !== 'NA' ? String(w.note).split(';') : [];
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
  if (sp && !sp.ok) return sp.why + ' Then run again.';
  if (!S.steiger) return 'Turn on the direction test in the IVW card on the Methods screen, then run again.';
  if (S.methods.indexOf('ivw_mre') < 0) return 'The direction test is part of IVW. Select IVW on the Methods screen, then run again.';
  return 'It was not part of this run. Check the direction test in the IVW card on the Methods screen, then run again.';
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
  const iv = ((pay && pay.estimates) || []).find((e) => e.method === 'ivw_mre' && e.estimand === 'causal_effect');
  if (!dg.length || !iv) return tile('Leave-one-out', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:var(--mute)">Not run</div>', '<div style="font-size:12px;color:var(--mute)">' + (S.loo ? 'It was not part of this run. Run again with Leave-one-out on in the IVW card.' : 'Turn on Leave-one-out in the IVW card on the Methods screen, then run again.') + '</div>');
  const v = dg.map((d) => Number(d.value)), full = Number(iv.estimate), lo = Math.min.apply(null, v), hi = Math.max.apply(null, v);
  // Round 116 (I-29): judged on the scale of the confidence interval. For an effect (P < 0.05): a change of direction or P rising to 0.05 or
  // above. For no clear effect: a variant whose removal makes the result significant or moves it outside the main CI; a change of sign
  // or a percentage of an estimate near zero says nothing, so the change is given in standard errors.
  const sig = Number(iv.p) < 0.05, se = Number(iv.se) > 0 ? Number(iv.se) : (Number(iv.ci_upper) - Number(iv.ci_lower)) / 3.92, dmax = Math.max.apply(null, v.map((x) => Math.abs(x - full)));
  const flip = sig ? v.filter((x) => Math.sign(x) !== Math.sign(full)).length : 0, lost = sig ? dg.filter((d) => d.p != null && Number(d.p) >= 0.05).length : 0;
  const gain = sig ? 0 : dg.filter((d) => d.p != null && Number(d.p) < 0.05).length, out = sig ? 0 : v.filter((x) => x < Number(iv.ci_lower) || x > Number(iv.ci_upper)).length, ok = !flip && !lost && !gain && !out;
  const chgTxt = 'largest change ' + fx(se > 0 ? dmax / se : NaN, 2) + ' standard errors' + (sig ? ' (' + fx(100 * dmax / Math.abs(full), 1) + '% of the estimate)' : '') + (out ? '' : ', all inside the 95% CI')   // Round 118 (I-103): one metric on every pair;
  return tile('Leave-one-out', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:' + (ok ? 'var(--accent)' : 'var(--warn)') + '">' + (ok ? 'Stable' : 'Depends on single variants') + '</div>',
    '<div style="font-size:12px;color:var(--mute)">IVW without each of ' + dg.length + ' variants: ' + fx(lo, 3) + ' to ' + fx(hi, 3) + ' (all: ' + fx(full, 3) + '); ' + chgTxt + '.' + (flip ? ' ' + flip + ' reverse the direction.' : '') + (lost ? ' ' + lost + ' raise P to 0.05 or above.' : '') + (gain ? ' ' + gain + ' make it significant (P < 0.05).' : '') + (out ? ' ' + out + ' move it outside the 95% CI.' : '') + subsetText(pay) + ' Plots are in the publication package.</div>');
}
function steigerTile(pay, tile, big) {
  const si = steigerInfo(pay);
  if (!si) return tile('Direction of effect (Steiger)', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:var(--mute)">Not run</div>', '<div style="font-size:12px;color:var(--mute)">' + esc(steigerNotRun()) + '</div>');
  return tile('Direction of effect (Steiger)', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:' + (si.good ? 'var(--accent)' : 'var(--warn)') + '">' + si.label + '</div>', '<div style="font-size:12px;color:var(--mute)">R² ' + fx(si.r2x, 3) + ' (exposure) vs ' + fx(si.r2y, 3) + ' (outcome), P ' + pEq(si.p) + '. ' + (si.good ? 'Consistent with the assumed direction.' : (si.ok ? 'Does not separate the two.' : 'Opposite to the assumed direction.')) + '</div>', '', si.good ? '' : 'var(--warn)');
}
// Round 33: effect-allele frequencies of both datasets against the 1000 Genomes panel of their ancestry (nothing is removed).
function eafCheckRow(fc) {
  const withE = fc.filter((x) => x.ledger && x.ledger.eaf_check);
  if (!withE.length) return null;
  const ids = (v) => [].concat(v || []);
  const side = (e) => {
    if (!e) return '';
    if (!e.run) return e.trait + ': not checked. ' + e.why;
    const f = Number(e.flagged || 0), j = Number(e.judged || 0), mx = Number(e.max_difference);
    return e.trait + ': ' + (f ? f + ' of ' + j + ' judged variant' + (j === 1 ? '' : 's') + ' differ by more than ' + e.threshold + ' from the 1000 Genomes ' + e.pop + ' panel (' + ids(e.flagged_ids).slice(0, 5).join(', ') + (f > 5 ? ', …' : '') + '): possible allele or strand errors, kept in the analysis. After the run, Instrument review can run it without them.'
      : 'none of ' + j + ' judged variant' + (j === 1 ? '' : 's') + ' differs by more than ' + e.threshold + ' from the 1000 Genomes ' + e.pop + ' panel' + (isFinite(mx) && j ? ' (largest difference ' + mx.toFixed(2) + ').' : '.'));
  };
  const all = withE.flatMap((x) => [x.ledger.eaf_check.x, x.ledger.eaf_check.y].filter(Boolean));
  const flagged = all.some((e) => e.run && Number(e.flagged) > 0), ran = all.some((e) => e.run), nRun = all.filter((e) => e.run).length, nNot = all.length - nRun;   // Round 118 (I-97): PASS only when most datasets were judged
  const txt = withE.map((x) => (withE.length > 1 ? x.exposure + ' → ' + x.outcome + '. ' : '') + [side(x.ledger.eaf_check.x), side(x.ledger.eaf_check.y)].filter(Boolean).join(' ')).join(' ') +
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
  if (sm.st === 'needs') return ['Direction of effect', 'The data allow the Steiger direction test (part of IVW), but it needs a prevalence first. ' + sm.why + ' Enter it on the next step.', 'REVIEW'];
  if (sm.st === 'partial') return ['Direction of effect', 'The Steiger direction test (part of IVW) runs for some pairs only. ' + sm.why, 'REVIEW'];
  if (sm.st === 'ok') return ['Direction of effect', 'The data allow the Steiger direction test. It runs with IVW (switch on the IVW card, next step), and its result then appears here and on the Results screen.', 'NOT RUN'];
  return ['Direction of effect', 'The Steiger direction test is off. Turn it on in the IVW card on the next step (Methods) to test whether the exposure, rather than the outcome, explains more variance in the instruments. Otherwise the draft text reports directionality as not tested.', 'NOT RUN'];
}
function ovKey(x) { return x.ex_id + ' | ' + x.out_id; }
// Round 109: power calculation of one pair (mRnd formulas, Brion 2013). N, R2xz and K come from the pair; only the effect (and beta_OLS) is asked.
function powerBox() {
  const ok = (S.facts || []).filter((x) => !x.simulated && !(x.ledger && x.ledger.mv)); if (!ok.length) return '';
  const P = S.pw = S.pw || { i: 0, effect: '', bols: '', alpha: '0.05', target: '0.8' }, x = ok[Math.min(P.i, ok.length - 1)], bin = x.scale === 'log_or', r = P.res;
  const xu = unitOf(x.ex_id), unitNote = xu && !/^SD\b|standard deviation/i.test(xu) ? '<div style="font-size:12px;color:var(--mute)">' + esc(x.exposure) + ' is measured ' + esc(unitIn(x.ex_id)) + ': the formula needs the effect per SD of the exposure, so multiply a log odds ratio or beta ' + esc(perUnit(x.ex_id)) + ' by the SD of the exposure first.</div>' : !xu && isLib(x.ex_id) ? '<div style="font-size:12px;color:var(--mute)">The unit of ' + esc(x.exposure) + ' is not stated by its source, so this formula treats its effects as per SD of the exposure; give the unit at import to be sure.</div>' : '';   // Round 116 (I-19), Round 118 (I-65)
  const inp = (id, lab, v, hint) => '<label style="display:flex;flex-direction:column;gap:4px;font-size:12px;color:var(--mute);flex:1 1 120px">' + lab + '<input id="' + id + '" class="mono" inputmode="decimal" value="' + esc(v) + '" style="' + INP + '" placeholder="' + esc(hint || '') + '"></label>';
  return '<div style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:10px"><div style="font-weight:600">Statistical power (optional)</div>' +
    '<div style="font-size:12px;color:var(--mute)">Sample size, variance explained by the instruments (R' + String.fromCharCode(178) + ') and, for a binary outcome, the share of cases in the study (K) are taken from the pair. Enter the effect you want to detect. Formulas of Brion et al. 2013 (mRnd).</div>' +
    (ok.length > 1 ? '<select id="pw_i" style="' + INP + '">' + ok.map((y, i) => '<option value="' + i + '"' + (i === P.i ? ' selected' : '') + '>' + esc(y.exposure + ' ' + String.fromCharCode(8594) + ' ' + y.outcome) + '</option>').join('') + '</select>' : '') +
    unitNote + '<div style="display:flex;flex-wrap:wrap;gap:10px">' + inp('pw_eff', bin ? 'Odds ratio per SD of the exposure' : 'Effect (SD of outcome per SD of the exposure)', P.effect, bin ? '1.2' : '0.1') + (bin ? '' : inp('pw_bols', 'beta_OLS (optional)', P.bols, 'observational')) + inp('pw_alpha', 'alpha', P.alpha) + inp('pw_target', 'Target power', P.target) + '</div>' +
    '<div><button type="button" data-a="power" ' + (P.busy ? 'disabled' : '') + ' style="height:36px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:13px">' + (P.busy ? 'Calculating' + String.fromCharCode(8230) : 'Calculate power') + '</button></div>' +
    (P.msg ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(P.msg) + '</div>' : '') + (r ? '<div style="font-size:13px">Power ' + Math.round(100 * r.power) + '% ' + String.fromCharCode(183) + ' NCP ' + fx(r.ncp, 2) + (r.f != null ? ' ' + String.fromCharCode(183) + ' F ' + fx(r.f, 1) : '') + (r.n_needed != null ? ' ' + String.fromCharCode(183) + ' N for ' + Math.round(100 * r.power_target) + '% power: ' + Number(r.n_needed).toLocaleString() : '') + '<div style="font-size:12px;color:var(--mute);margin-top:4px">' + esc(r.text) + ' This sentence goes into the draft Methods.</div></div>' : '') + '</div>';
}
function checks() {
  const fc = S.facts || []; if (!fc.length) return S.factErr.length ? [[leftOutTitle(), S.factErr.join(' ') + ' ' + (S.factErr.length === 1 ? 'This pair does' : 'These pairs do') + ' not run.', 'PAIR LEFT OUT']] : [];   // Round 117 (I-60)
  const minI = Math.min.apply(null, fc.map((x) => x.instruments)), weak = fc.reduce((a, x) => a + x.n_weak, 0), meanF = fc.reduce((a, x) => a + x.mean_f, 0) / fc.length, pal = fc.reduce((a, x) => a + x.palindromic, 0);
  const imp = fc.some((x) => !x.simulated), two = (x) => (x.gpop_x || x.anc_x) === (x.gpop_y || x.anc_y);   // Round 80: the GWAS populations where known
  const led = fc.filter((x) => x.ledger).map((x) => { const l = x.ledger, c = l.clump;
    if (l.mv) { const v = l.mv, ex = [].concat(v.exposures || []), own = [].concat(v.own || []);   // Round 75d: a multivariable pair has its own ledger (was shown as "undefined")
      return x.exposure + ' → ' + x.outcome + ': ' + (v.union != null ? v.union + ' candidate instruments (the union of ' + ex.map((e, i) => e + ' ' + (own[i] != null ? own[i] : '?')).join(', ') + ')' : 'the joint instruments') +
        (v.clumped != null ? ', ' + v.clumped + ' after joint clumping' : '') + (v.final != null ? ', ' + v.final + ' with every exposure and the outcome' : '') + '.' +
        // Round 116 (I-18): where joint instruments were lost or found only through a proxy, per exposure
        (v.missing_by_exposure ? ' Not found' + (v.exposure_proxies ? ' even through a proxy' : '') + ': ' + Object.keys(v.missing_by_exposure).map((k) => k + ' ' + v.missing_by_exposure[k]).join(', ') + '.' : '') +
        (v.found_by_proxy && [].concat(v.found_by_proxy).some((n) => n > 0) ? ' Found only through a proxy (r² of at least ' + (v.proxy_rsq || 0.8) + '): ' + ex.map((e, i) => e + ' ' + ([].concat(v.found_by_proxy)[i] || 0)).join(', ') + '.' : ''); }
    return x.exposure + ' → ' + x.outcome + ': ' + (c ? l.below_threshold + ' variants under P ' + fmtThr(l.threshold) + ' in the exposure file, clumped on this computer with PLINK and the 1000 Genomes ' + c.pop + ' panel (r² < ' + c.r2 + ' within ' + Number(c.kb).toLocaleString() + ' kb): ' + c.clumped + ' removed as correlated with a stronger variant, ' + c.not_in_panel + ' not in the reference panel (LD unknown, removed), ' + c.kept + ' independent instruments; then ' : (l.instruments != null && l.instruments < l.candidates ? l.candidates + ' variants in the exposure file, ' + l.instruments + ' of them under P ' + fmtThr(l.threshold) + ', ' : !(Number(l.threshold) < 1) ? l.candidates + ' variants in the exposure file (selected variants, no P threshold), ' : l.candidates + ' variants under P ' + fmtThr(l.threshold) + ' in the exposure file, ')) + l.missing_in_outcome + ' not found in the outcome' + (l.by_proxy ? ' (' + l.by_proxy + (l.by_proxy === 1 ? ' more was' : ' more were') + ' found only through a proxy variant)' : '') + ', ' + l.dropped_palindromic + ' palindromic dropped (ambiguous strand' + (l.dropped_palindromic && x.og_x && x.og_y ? '; TwoSampleMR\'s default action 2, used although OpenGWAS data are on the forward strand, as in most published analyses; Instrument review can compare action 1' : '') + '), ' + l.dropped_mismatch + ' dropped (alleles do not match), ' + l.flipped + ' had their alleles aligned to the exposure (swapped, or on the opposite strand), ' + l.kept + ' kept.' + (x.maf_text ? ' ' + x.maf_text : '') + (tiesText(l.ties) ? ' ' + tiesText(l.ties) + (l.ties.regions > 0 ? ' A sensitivity analysis with the strongest variant can be run on the Instrument review screen.' : '') : ''); });
  const out = [['Instrument strength', (weak === 0 ? (fc.length === 1 ? 'All variants have F above 10 (the pair has ' + minI + (minI === 1 ? ' instrument)' : ' instruments)') : 'All variants in all ' + fc.length + ' pairs have F above 10 (each pair has at least ' + minI + (minI === 1 ? ' instrument)' : ' instruments)')) + '. Mean F is ' + meanF.toFixed(1) + ', so weak-instrument bias is unlikely.' : weak + (weak === 1 ? ' variant has' : ' variants have') + ' F below 10. Weak instruments bias estimates toward the null.') + fc.filter((x) => x.f_text).map((x) => ' ' + (fc.length > 1 ? x.exposure + ' ' + String.fromCharCode(8594) + ' ' + x.outcome + ': ' : '') + x.f_text).join(''), weak === 0 ? 'PASS' : 'REVIEW']];
  if (imp) out.push(['What happened to each instrument', led.join(' '), 'PASS']);
  const lowI2 = fc.filter((x) => x.i2gx != null && isFinite(x.i2gx) && x.i2gx < 0.9 && !(x.ledger && x.ledger.mv));   // Round 109: SIMEX is added by itself for these pairs when MR-Egger is chosen
  if (lowI2.length) out.push(['Regression dilution of MR-Egger (I' + String.fromCharCode(178) + 'GX)', lowI2.map((x) => (fc.length > 1 ? x.exposure + ' ' + String.fromCharCode(8594) + ' ' + x.outcome + ': ' : '') + 'I' + String.fromCharCode(178) + 'GX = ' + Number(x.i2gx).toFixed(2) + ', below 0.9: ' + i2gxBias((S.overlap[ovKey(x)] || {}).answer)).join('. ') + ' (NOME violation; Bowden 2016' + (lowI2.some((x) => ['some', 'unknown'].indexOf((S.overlap[ovKey(x)] || {}).answer) >= 0) ? '; Burgess, Davies and Thompson 2016' : '') + '). If you choose MR-Egger or radial MR-Egger, MR-Egger with SIMEX correction is added for ' + (lowI2.length === 1 ? 'this pair' : 'these pairs') + ' by itself.', 'REVIEW']);
  out.push(imp ? ['Ancestry match', fc.map((x) => x.exposure + ' ' + ancTxt(x.anc_x, x.gpop_x, x.og_x) + ', ' + x.outcome + ' ' + ancTxt(x.anc_y, x.gpop_y, x.og_y)).join('; ') + '. This app does not verify ancestry.', fc.every(two) ? 'PASS' : 'REVIEW'] : ['Ancestry match', 'Both traits are declared European. Ancestry is not tested for simulated traits.', 'PASS']);
  if (!imp) out.push(['Sample overlap', 'The simulated traits are independent, so there is no overlap. Real data will be checked.', 'PASS']);
  else {
    const sd = (x) => x.exposure + ' and ' + x.outcome, info = fc.map((x) => ({ x: x, o: S.overlap[ovKey(x)] }));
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
  const uLine = (x) => esc(x.exposure) + ' \u2192 ' + esc(x.outcome) + ': ' + (x.scale === 'log_or' || x.scale === 'or' ? 'log odds ratio of the outcome' : 'change in the outcome (beta)') + ' ' + (Array.isArray(x.ex_id) || /\|/.test(String(x.ex_id)) ? 'per unit of each exposure' : perUnit(x.ex_id) + ' of the exposure');
  out.push(['Units', fc.map(uLine).join('; ') + '.' + (lorN ? ' For a binary outcome the odds ratio is the exponential of the log odds ratio.' : '') + (fc.some((x) => !Array.isArray(x.ex_id) && !/\|/.test(String(x.ex_id)) && !unitOf(x.ex_id)) ? ' "per unit" means the source does not state the unit of the exposure.' : ''), 'PASS']);
  // Round 95: a binary exposure (for example the reverse direction of a bidirectional study) is read per unit of its log odds
  const binX = fc.filter((x) => x.scale_x === 'log_or');
  if (binX.length) out.push(['Binary exposure', Array.from(new Set(binX.map((x) => x.exposure))).join(', ') + (binX.length === 1 ? ' is a binary exposure' : ' are binary exposures') + ': the estimate is the change in the outcome per unit increase in the log odds of the exposure (multiply by 0.693 for a doubling of its odds). It reflects the effect of the liability to the trait, not of having it, so read it with care [Burgess and Labrecque 2018].', 'REVIEW']);
  const fwd = fc.filter((x) => (x.ledger || {}).strand === 'forward'), fwdKept = fwd.reduce((a, x) => a + ((x.ledger || {}).kept_palindromic || 0), 0);   // Round 26
  out.push(imp && fwd.length ? ['Ambiguous variants', fwdKept + ' palindromic variant' + (fwdKept === 1 ? ' (A/T or C/G) was' : 's (A/T or C/G) were') + ' kept because both files' + (fwd.length < fc.length ? ' of ' + fwd.length + ' pair' + (fwd.length === 1 ? '' : 's') : '') + (fwd.every((x) => x.og_x && x.og_y) ? ' come from OpenGWAS, which harmonises its files to the forward strand of the reference genome. It is reported as a limitation.' : ' are declared to be on the forward strand. This is your statement and is not checked; it is reported as a limitation.'), fwdKept && !fwd.every((x) => x.og_x && x.og_y) ? 'REVIEW' : 'PASS']   // Round 100: OpenGWAS files
    : imp ? palRow(fc, pal) : ['Ambiguous variants', pal + ' palindromic variant' + (pal === 1 ? '' : 's') + ' found. Allele frequency is used to resolve them when real data are loaded.', 'PASS']);
  const eafRow = eafCheckRow(fc); if (eafRow) out.push(eafRow);   // Round 33
  out.push(steigerCheckRow());
  if (S.factErr.length) out.unshift([leftOutTitle(), S.factErr.join(' ') + ' ' + (S.factErr.length === 1 ? 'This pair does' : 'These pairs do') + ' not run; the other pairs continue.', 'PAIR LEFT OUT']);   // Round 31: also when other pairs pass; Round 117 (I-60): not an item to review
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
    '<div style="font-size:13px;color:var(--mute)">' + (F.length === 1 ? 'This pair is' : 'These pairs are') + ' left out of the study until the data is prepared, so nothing runs on the wrong data; any other pairs can continue. ' + (tok ? 'Paste your OpenGWAS access token in Settings, come back to this screen and choose Try again.' : 'Fix the problem and choose Try again.') + '</div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:10px">' + (tok ? cta('Open Settings', 'go_settings', '', 'height:40px;padding:0 18px') : '') + cta('Try again', 'rev_retry', '', 'height:40px;padding:0 18px') + '</div></div>';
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
function agreeText(nullIv, same, n) {
  if (n < 2) return 'only one method was run';
  if (nullIv) return same === n ? 'all ' + n + ' methods show no clear effect (confidence interval includes 0)' : same + ' of ' + n + ' methods show no clear effect (confidence interval includes 0)';
  return same === n ? 'all ' + n + ' methods agree with IVW on direction' : same + ' of ' + n + ' methods agree with IVW on direction'; }
function i2gxBias(a) {
  if (a === 'some' || a === 'unknown') return 'the MR-Egger estimate is diluted toward the null by the uncertainty in the variant-exposure associations and, because the GWAS may share participants, also pulled toward the observational association between exposure and outcome, in proportion to the share of participants in both (a few shared cohorts are close to no overlap)';
  if (a === 'all' || a === 'full' || a === 'one_sample') return 'the GWAS share their participants, so the MR-Egger estimate is pulled toward the observational association between exposure and outcome by the uncertainty in the variant-exposure associations';
  return 'the MR-Egger estimate is diluted toward the null by the uncertainty in the variant-exposure associations';
}
// Round 117 (I-60): the card of pairs whose data could not be prepared names them ("Pair left out: eGFR -> BMI"); it is not an item to review
function leftOutTitle() { const nm = (S.factErr || []).map((e) => { const m = /^(.+?) (?:->|→) (.+?): /.exec(String(e)); return m ? m[1] + ' ' + String.fromCharCode(8594) + ' ' + m[2] : null; }).filter(Boolean);
  const n = (S.factErr || []).length; return n === 1 ? 'Pair left out' + (nm.length ? ': ' + nm[0] : '') : n + ' pairs left out' + (nm.length ? ': ' + nm.join('; ') : ''); }
function palRow(fc, pal) {
  const sum = (k) => fc.reduce((a, x) => a + ((x.ledger || {})[k] || 0), 0), drop = sum('dropped_palindromic'), nx = sum('pal_no_eaf_x'), ny = sum('pal_no_eaf_y'), nm = sum('pal_maf');
  const kept = fc.reduce((a, x) => a + x.instruments, 0), noEaf = Array.from(new Set(fc.filter((x) => (x.ledger || {}).eaf_x_missing && !(x.ledger || {}).eaf_x_panel && x.ex_id && String(x.ex_id).indexOf('lib:') === 0).map((x) => String(x.ex_id).slice(4))));
  const parts = [];
  // Round 117 (I-49): singular and plural follow each count
  if (nx) parts.push(nx + ' because the exposure has no allele frequencies, so ' + (nx === 1 ? 'its' : 'their') + ' strand cannot be told (TwoSampleMR harmonisation, action 2)');
  if (ny) parts.push(ny + ' because the outcome has no allele frequency for ' + (ny === 1 ? 'it' : 'them'));
  if (nm) parts.push(nm + ' because ' + (nm === 1 ? 'its' : 'their') + ' allele frequency is too close to 50% (minor allele frequency above 0.42) to tell the strand');
  const txt = pal + ' palindromic variant' + (pal === 1 ? ' (A/T or C/G) is' : 's (A/T or C/G) are') + ' among the ' + kept + ' kept. ' + (drop ? drop + (drop === 1 ? ' was' : ' were') + ' dropped: ' + parts.join('; ') + '.' : 'None was dropped.') +
    (nx && noEaf.length ? ' That costs ' + nx + (nx === 1 ? ' instrument.' : ' instruments.') + ' You can take the missing frequencies of ' + noEaf.join(', ') + ' from the 1000 Genomes panel of its ancestry, matched by rsID and alleles; the choice is reported.' : '');
  return ['Ambiguous variants', txt, nx ? 'REVIEW' : 'PASS', nx && noEaf.length ? 'eaf_panel' : null, nx && noEaf.length ? 'Use panel frequencies for ' + noEaf[0] : null, noEaf[0] || null];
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
  if (!(S.pairs || []).length && (S.revFailed || []).length) return frame('study', 'check', '<header style="max-width:680px">' + eyebrow('STEP 3 OF 7 · CHECK') + h1('Check the data before choosing methods') + '</header>' + revFailNote());   // Round 78: nothing left to check
  const none = !!S.facts && !S.facts.length && S.factErr.length > 0;   // Round 31: every pair failed the data check
  const C6 = checks(), passed = C6.filter((c) => c[2] === 'PASS').length, rev = C6.filter((c) => c[2] === 'REVIEW').length, nb = C6.filter((c) => c[2] === 'NOT BUILT' || c[2] === 'NOT RUN' || c[2] === 'NOT CHECKED').length, lo = S.factErr.length;   // Round 117 (I-60): pairs left out, counted apart
  const items = C6.map((k) => { const w = k[2] === 'REVIEW' || k[2] === 'PAIR LEFT OUT', nbk = k[2] === 'NOT BUILT' || k[2] === 'NOT RUN' || k[2] === 'NOT CHECKED';
    return '<div style="display:flex;gap:16px;align-items:flex-start;box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid ' + (w ? 'var(--warn)' : 'var(--line)') + '"><span style="flex:none;margin-top:6px;width:10px;height:10px;border-radius:50%;background:' + (w ? 'var(--warn)' : (nbk ? 'transparent' : 'var(--accent)')) + ';border:' + (nbk ? '2px solid var(--mute)' : 'none') + ';box-sizing:border-box"></span><div style="flex-grow:1;min-width:0"><div style="font-weight:600">' + k[0] + '</div><div style="color:var(--mute);margin-top:2px">' + (k[6] || esc(k[1])) + '</div>' + (k[3] ? '<button type="button" data-a="' + k[3] + '"' + (k[5] ? ' data-v="' + esc(k[5]) + '"' : '') + ' style="flex:none;height:36px;padding:0 14px;margin-top:-4px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:13px">' + k[4] + '</button>' : '') + '</div><span class="mono" style="flex:none;font-size:11px;color:' + (w ? 'var(--warn)' : (nbk ? 'var(--mute)' : 'var(--accent)')) + '">' + k[2] + '</span></div>'; }).join('');
  const main = '<header style="max-width:680px">' + eyebrow('STEP 3 OF 7 · CHECK') + h1('Check the data before choosing methods') + sub('The app looked at your data and instruments for problems that could mislead the result. Anything unusual comes with a suggested fix. What it finds here decides which methods can run on the next step.') + '</header>' +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><section style="flex:999 1 520px;min-width:0;display:flex;flex-direction:column;gap:10px">' + items + powerBox() + '</section>' +
    '<aside style="flex:1 1 300px;max-width:380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Result of the check</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + passed + '</span><span style="color:var(--mute)">of ' + C6.length + ' passed</span></div><div style="margin-top:6px;color:' + (rev || lo ? 'var(--warn)' : 'var(--accent)') + '">' + (lo ? lo + (lo === 1 ? ' pair left out. ' : ' pairs left out. ') : '') + (rev ? rev + (rev === 1 ? ' item' : ' items') + ' to review.' : lo ? 'Nothing else to review.' : (nb ? 'Everything that can be tested is in order.' : 'Everything is in order.')) + '</div></div>' +
    (none ? '<div role="alert" style="font-size:12px;color:var(--warn);padding:12px;border-radius:12px;background:var(--panel2)">No pair can run yet. Fix the problem on the Data step: the next steps need at least one pair that passes.</div>' + cta('Back to data', 'nav', 'data')
      : '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">' + checkGate() + '</div>' +
    cta('Continue to methods' + svg(IC.arrow, 16, 2.2), 'c_next')) + '</aside></div>' + DEMO_NOTE;
  const L = S.lives.check, lsum = L && !L.open && L.lines.length ? '<details style="box-sizing:border-box;padding:14px 18px;border-radius:14px;background:var(--panel2);font-size:13px"><summary style="cursor:pointer;font-weight:550">What the app did in the background (' + L.lines.length + ' step' + (L.lines.length === 1 ? '' : 's') + ', ' + mmss((L.end || Date.now()) - L.t0) + ')</summary><ol style="margin:10px 0 0;padding-left:20px;display:flex;flex-direction:column;gap:8px">' +
    L.lines.map((x) => '<li>' + esc(x.msg) + (x.why ? '<div style="font-size:12px;color:var(--mute)">' + esc(x.why) + '</div>' : '') + '</li>').join('') + '</ol></details>' : '';
  if (!S.mvoAsked && mvoPairs().length) setTimeout(mvoAsk, 0);
  if (!S.validAsked && S.facts) setTimeout(valAsk, 0);   // Round 116 (I-23)   // Round 116: the answers and whether the complete GWAS are there
  return frame('study', 'check', revFailNote() + main + lsum) + vOverlap() + vMvo() + vVal();
}
function vOverlap() {
  const d = S.ovl; if (!d) return '';
  const opts = [['none', 'No, different cohorts'], ['some', 'Yes, some people are in both'], ['unknown', 'I do not know']];
  const inp = 'box-sizing:border-box;width:100%;height:40px;padding:0 12px;border-radius:10px;background:var(--panel);color:var(--text);border:1px solid var(--line)';
  const blocks = d.items.map((it, i) => '<div style="display:flex;flex-direction:column;gap:12px;padding:16px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><div style="font-weight:600">' + esc(it.name) + '</div>' +
    '<div role="group" aria-label="Do the studies share people? ' + esc(it.name) + '" style="display:flex;flex-wrap:wrap;gap:8px">' + opts.map((o) => { const on = o[0] === it.answer; return '<button type="button" data-a="ovl_ans" data-v="' + i + '|' + o[0] + '" aria-pressed="' + on + '" style="padding:8px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + o[1] + '</button>'; }).join('') + '</div>' +
    (it.answer === 'some' ? '<div><label for="ovl_pct_' + i + '" style="display:block;font-size:12px;color:var(--mute);margin-bottom:6px">About what share of the people is in both studies? Percent, optional</label><input id="ovl_pct_' + i + '" class="mono" inputmode="decimal" value="' + esc(it.pct) + '" style="' + inp + '"></div>' : '') +
    '<div><label for="ovl_note_' + i + '" style="display:block;font-size:12px;color:var(--mute);margin-bottom:6px">Which cohorts are involved? Optional, it goes into your draft text</label><input id="ovl_note_' + i + '" maxlength="500" value="' + esc(it.note) + '" style="' + inp + '"></div></div>').join('');
  const bad = d.items.some((it) => it.answer === 'some' && String(it.pct).trim() !== '' && !(isFinite(Number(it.pct)) && Number(it.pct) >= 0 && Number(it.pct) <= 100));
  return '<div class="modal-bg" data-a="ovl_close_bg"><div role="dialog" aria-modal="true" aria-label="Sample overlap" style="width:100%;max-width:560px;max-height:90vh;overflow:auto;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line);color:var(--text);display:flex;flex-direction:column;gap:18px"><div><div class="mono" style="font-size:12px;color:var(--accent);margin-bottom:6px">SAMPLE OVERLAP</div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">Do the two studies share people?</div></div>' +
    '<div style="color:var(--mute)">The app cannot work this out from summary statistics, so it asks you. Check the two cohorts, for example whether both include UK Biobank. Your answer is saved with the study and written into the limitations of your draft text as your statement.</div>' + blocks +
    (bad ? '<div style="color:var(--warn);font-size:13px">The share must be a number from 0 to 100.</div>' : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:flex-end"><button type="button" data-a="ovl_close" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">Cancel</button><button type="button" class="cta" data-a="ovl_save" ' + (bad ? 'disabled' : '') + ' style="height:44px;padding:0 22px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px">Save answer</button></div></div></div>';
}
// Round 116 (I-1, I-2): overlap between the exposure studies of a multivariable model (MVMR and the mediation direct/joint steps).
// Every pair of exposures must be answered: "No, different cohorts" (correlation 0) or "Yes, some people are in both" (the
// correlation is calculated from the complete GWAS of both: LDSC cross-trait intercept, else null-variant z-scores).
function mvoName(id) { return ((((S.cat && S.cat.exposures) || []).find((x) => x.id === id) || {}).name) || String(id).replace(/^lib:/, ''); }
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
  const blk = P.map((pr) => { const e = (S.mvov || {})[pr.k] || {}, f = (S.mvfull || {})[pr.k], h = mvoHand(pr), msg = (S.mvoMsg || {})[pr.k];
    const opts = [['none', 'No, different cohorts'], ['some', 'Yes, some people are in both'], ['zero', 'Yes, but do not estimate it (use 0)'], ['known', 'I know the correlation']];   // Round 118 (I-98)
    let more = '';
    if (e.answer === 'zero') more = '<div style="font-size:13px;color:var(--mute)">The correlation is set to 0, as in the standard MVMR and most published analyses. The draft text says that the exposure GWAS share participants, that their correlation was not estimated, and that the conditional F statistics and Q_A may be biased; this is listed as a limitation.</div>';
    if (e.answer === 'known') more = '<div style="display:flex;flex-direction:column;gap:8px;font-size:13px"><div style="display:flex;flex-wrap:wrap;gap:8px;align-items:flex-end"><label style="display:flex;flex-direction:column;gap:4px;flex:0 0 120px"><span style="font-size:12px;color:var(--mute)">Correlation (-1 to 1)</span><input id="mvo_r_' + esc(pr.k) + '" class="mono" inputmode="decimal" value="' + esc(e.r != null ? String(e.r) : '') + '" style="box-sizing:border-box;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--panel);color:var(--text)"></label>' +
      '<label style="display:flex;flex-direction:column;gap:4px;flex:1 1 200px"><span style="font-size:12px;color:var(--mute)">Where it comes from (for example a paper or an LD score regression run)</span><input id="mvo_rn_' + esc(pr.k) + '" maxlength="300" value="' + esc(String(e.r_source || '').replace(/^known value entered by the analyst ?\(?|\)$/g, '')) + '" style="box-sizing:border-box;height:36px;padding:0 10px;border-radius:10px;border:1px solid var(--line);background:var(--panel);color:var(--text)"></label>' +
      ghost('Use this value', 'mvo_known', pr.k, 'height:36px;padding:0 14px;font-size:13px') + '</div>' + (e.r != null && isFinite(Number(e.r)) ? '<div>Correlation used: <span class="mono">r = ' + f2(e.r) + '</span> (' + esc(e.r_source) + ').</div>' : '') + '</div>';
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
    '<div style="display:flex;justify-content:flex-end">' + cta('Done', 'mvo_close') + '</div></div></div>';
}
// Round 116 (I-23): one validator for every dataset and the study as a whole, run on the Check screen before every run
function valAsk() { if (!S.study || !(S.pairs || []).length) return; S.validAsked = true; S.validBusy = true; send('validate', { pairs: (S.pairs || []).map((p) => ({ ex: p.ex, out: p.out, med: p.med || null })) }); }
function checkGate() {   // Round 116 (I-34): the panel says what still stops the methods step
  const need = [];
  if (valRows('BLOCK').length) need.push('fix the data problems marked BLOCK in Data validation');
  if (mvoPairs().length && !mvoReady()) need.push('answer the sample overlap question for every pair of exposures');
  if (need.length) return 'Before the methods: ' + need.join(', and ') + '. Other open items will be reported as limitations in your draft text.';
  return S.factErr.length ? 'Pairs with a data problem will not run. The others can continue, and each open item will be reported as a limitation in your draft text.' : 'Nothing is blocked. You can continue, and each open item will be reported as a limitation in your draft text.';
}
function valRows(lv) { return ((S.valid && S.valid.rows) || []).filter((r) => !lv || r.level === lv); }
function valRow() {
  if (S.validBusy && !S.valid) return ['Data validation', 'Checking every dataset of the study (structure, impossible values, units, alleles) and the study as a whole. The first check of a complete GWAS reads the whole file.', 'NOT RUN'];
  if (!S.valid) return null; if (S.valid.msg) return ['Data validation', 'The validation could not finish: ' + S.valid.msg, 'REVIEW'];
  const b = valRows('BLOCK'), r = valRows('REVIEW'), i = valRows('INFO');
  // Round 118 (I-66, I-97): one line per finding, grouped by what it needs; a finding shared by several pairs names them once
  const grp = (L) => { const m = []; L.forEach((x) => { const k = x.found + '|' + (x.action || ''); let g = m.find((y) => y.k === k); if (!g) { g = { k: k, x: x, ds: [] }; m.push(g); } if (x.dataset && g.ds.indexOf(x.dataset) < 0) g.ds.push(x.dataset); }); return m; };
  const li = (g) => '<li>' + (g.ds.length ? '<b style="color:var(--text);font-weight:550">' + esc(g.ds.join('; ')) + '</b>: ' : '') + esc(g.x.found) + (g.x.action ? ' ' + esc(g.x.action) : '') + '</li>';
  const part = (t, L) => L.length ? '<div style="margin-top:4px">' + t + '</div><ul style="margin:2px 0 0;padding-left:18px">' + grp(L).map(li).join('') + '</ul>' : '';
  const tail = (!b.length && !r.length ? 'Every dataset and the study passed the checks. ' : '') + plural(i.length, 'note') + ' for the report. The full list is saved in 02_datasets/validation_summary.csv and goes into the report.';
  const txt = (b.length ? 'Must be fixed before the run: ' + grp(b).length + '. ' : '') + (r.length ? 'To review (reported as limitations): ' + grp(r).length + '. ' : '') + tail;
  const html = part('Must be fixed before the run', b) + part('To review (reported as limitations)', r) + '<div style="margin-top:4px">' + esc(tail) + '</div>';
  return ['Data validation', txt, b.length || r.length ? 'REVIEW' : 'PASS', 'val_open', 'Show all checks', null, html];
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
  const t = { gsmr: 1, mrclust: 2, grapple: 2, ppmr: 1, presso: 1.45 * k, hetpen: Math.pow(2, Math.min(k, 16) - 12) * 0.5, cml: 0.53 * k, mvcml: 0.47 * k * K, mvmedian: Math.max(9, 0.12 * k), mvgmm: 0.03 * k * K, mvgrapple: Math.max(2, 0.011 * k * K), mvqhet: 2.5 * (K - 1), mrmix: 7, mbe: 5, egger_boot: 4, egger_simex: 4, mode: 2.5, smode: 2.5, wmode_nome: 2.5, smode_nome: 2.5, divw: 2, radial: 2, maxlik: 1 };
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
function runPct() { const r = S.run; if (!r || !r.total) return 0; if (r.units && r.units.length) { const tot = r.units.reduce((a, b) => a + b, 0); let d = 0;
    r.units.forEach((u, j) => { if (r.results[j]) d += u; else if (j === r.i && r.state === 'running' && r.busy !== false) { const n = r.mn || u / 2; d += Math.min(u - 1, u / 2 * Math.min(1, (r.fk || 0) / n) + (r.ph === 'replay' ? u / 2 * Math.min(1, (r.rk || 0) / (r.rn || n)) : 0)); } });
    r.pctMax = Math.max(r.pctMax || 0, Math.min(99, Math.floor(100 * d / Math.max(1, tot)))); return r.pctMax; }
  return runPct0(); }
function runPct0() { const r = S.run; if (!r || !r.total) return 0; const spent = (r.times || []).reduce((a, b) => a + (Number(b) || 0), 0) + (r.state === 'running' && r.t0 && r.busy !== false ? (Date.now() - r.t0) / 1000 : 0);
  const left = r.state === 'running' && r.busy !== false ? Math.max(0, runLeft()) : (r.total - r.results.filter(Boolean).length) * 5; return spent + left > 0 ? Math.min(99, Math.round(100 * spent / (spent + left))) : 0; }
function etaFmt(left) { return left <= 0 ? 'taking longer than estimated' : 'about ' + (left < 60 ? Math.max(5, Math.round(left / 5) * 5) + ' sec' : Math.ceil(left / 60) + ' min'); }
setInterval(() => { if (S.screen === 'run' && S.run && S.run.state === 'running' && !S.dialog) render(); }, 5000);   // Round 72c-e: time remaining and the progress bar move between pair events   // Round 72c: the countdown moves between pair events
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
function vRun() {
  const r = S.run, done = r.state === 'done', paused = r.paused && !done, proc = r.results.filter(Boolean).length, pct = done ? 100 : runPct();   // Round 116 (I-4): the same numbers as the time remaining
  const busy = r.busy !== false, stopped = done && r.stopped && r.done + r.failed < r.total;
  const title = done ? (stopped ? 'Analysis stopped' : r.failed ? 'Finished with problems' : 'Analysis finished') : (paused ? (busy ? 'Pausing after this pair' : 'Paused. Everything so far is saved.') : 'Running your analysis');
  const subt = done ? (stopped ? r.done + ' of ' + r.total + (r.total === 1 ? ' pair is' : ' pairs are') + ' saved, each with its scripts, data tables and replay check. The other pairs were not run and are not kept in the study; to add them, pick their traits again on the Data step and run.' : r.failed ? r.failed + ' pair' + (r.failed === 1 ? '' : 's') + ' did not finish. The activity log says why.' : 'Every pair is saved with its scripts, data tables and replay check.') : (paused ? (busy ? 'The pair being calculated finishes and is saved first; then the run waits for you.' : 'Press Resume whenever you are ready. Saved pairs are kept, and the run continues with the next pair.') : 'You can leave this screen. Each pair is saved as soon as it finishes. If you close MR Studio, the pair being calculated still finishes; run again later for the rest, and saved pairs are reused.');
  const btns = done ? cta('View results', 'to_results', '', 'height:44px;display:inline-flex') : '<div style="display:flex;gap:10px"><button type="button" class="cta" data-a="run_toggle" style="height:44px;padding:0 24px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px">' + (paused ? 'Resume' : 'Pause') + '</button><button type="button" data-a="run_stop" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">Stop and keep results</button></div>';
  const note = paused ? '<div style="display:flex;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--line)"><span style="color:var(--warn);display:flex">' + svg('M12 21a9 9 0 1 0 0-18 9 9 0 0 0 0 18zM12 8v5M12 16h.01', 20, 2) + '</span><span style="flex-grow:1">' + (busy ? 'Pausing: pair ' + (r.i + 1) + ' of ' + r.total + ' is being calculated. It finishes and is saved, then the run waits.' : 'Paused with ' + r.done + ' of ' + r.total + ' pairs saved. Pair ' + (r.i + 1) + ' starts when you press Resume.') + '</span></div>' : '';
  const rows = S.pairs.map((p, i) => { const res = r.results[i], state = res ? (res.ok ? 'SAVED' : 'FAILED') : (i === r.i && !done && busy ? (paused ? 'FINISHING' : 'RUNNING') : (stopped ? 'NOT RUN' : 'QUEUED')); const dn = state === 'SAVED', run = state === 'RUNNING', pa = state === 'FINISHING', bad = state === 'FAILED';
    return '<div style="display:flex;align-items:center;gap:14px;padding:12px 0;border-top:1px solid var(--line)"><span style="flex:none;width:12px;height:12px;border-radius:50%;box-sizing:border-box;background:' + (dn ? 'var(--accent)' : 'transparent') + ';border:2px solid ' + (dn || run ? 'var(--accent)' : (pa || bad ? 'var(--warn)' : 'var(--mute)')) + '"></span><span style="flex-grow:1;color:' + (state === 'QUEUED' ? 'var(--mute)' : 'var(--text)') + '">Pair ' + (i + 1) + ': ' + esc(p.exName + ' → ' + p.outName) + '</span><span class="mono" style="font-size:12px;color:' + (dn || run ? 'var(--accent)' : (pa || bad ? 'var(--warn)' : 'var(--mute)')) + '">' + state + (res && res.finished ? ' · ' + res.finished + (res.secs != null ? ' · ' + fmtDur(res.secs) : '') : '') + '</span></div>'; }).join('');   // Round 80: finish time and duration as the engine measured them
  const sw = (label, key) => { const on = !!(S.settings && S.settings[key]); return '<div style="display:flex;justify-content:space-between;align-items:center;gap:12px"><span>' + label + '</span><button type="button" role="switch" aria-checked="' + on + '" aria-label="' + label + '" data-a="toggle" data-v="' + key + '" style="flex:none;width:44px;height:26px;border-radius:13px;border:0;padding:0;position:relative;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;left:' + (on ? '21px' : '3px') + ';width:20px;height:20px;border-radius:50%;background:#fff"></span></button></div>'; };
  const log = r.log.length ? '<div style="max-height:240px;overflow-y:auto">' + r.log.slice().reverse().map((x) => (/did not finish|failed|No method finished/.test(x) ? '<span aria-label="problem" style="color:var(--warn);font-weight:700">✗</span> ' : '') + esc(x)).join('<br>') + '</div>' : 'Waiting to start…';   // Round 80: every entry, each with its clock time; Round 98: newest first
  const asleep = r.asleep ? '<div role="status" style="padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--line);font-size:13px"><span class="mono" style="font-size:11px;color:var(--accent)">WHILE THE WINDOW WAS ASLEEP</span><div style="margin-top:6px">' + esc(r.asleep) + '</div></div>' : '';
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:620px">' + eyebrow('STEP 5 OF 7 · RUN') + h1(title) + sub(subt) + '</div>' + btns + '</header>' + note + asleep +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start"><section style="flex:999 1 480px;min-width:0;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:12px"><span class="mono" style="font-size:36px;font-weight:500;letter-spacing:-0.04em">' + pct + '%</span><span class="mono" style="font-size:12px;color:var(--mute)">' + r.done + ' of ' + r.total + ' pairs saved</span></div><div style="height:8px;border-radius:4px;background:var(--line);margin-bottom:24px"><div style="height:8px;border-radius:4px;width:' + pct + '%;background:' + (paused ? 'var(--warn)' : 'var(--accent)') + '"></div></div>' + rows + '</section>' +
    '<aside style="flex:1 1 300px;max-width:380px;display:flex;flex-direction:column;gap:16px"><div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute)">Elapsed</div>' + (() => { const e = etaParts(); return '<div id="eta" class="mono" style="font-size:28px;font-weight:500;letter-spacing:-0.03em;margin-top:4px;white-space:nowrap">' + esc(e[0]) + '</div>' + (e[1] ? '<div style="font-size:12px;color:var(--mute);margin-top:4px">' + esc(e[1]) + '</div>' : ''); })() + '</div>' +
    '<div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:14px">' + sw('Keep computer awake', 'awake') + sw('Notify me when finished', 'notify') + '<div style="font-size:12px;color:var(--mute)">Same inputs always give the same numbers, so a resumed run matches an uninterrupted one.</div></div>' +
    '<div style="padding:20px;border-radius:16px;background:var(--panel2);border:1px solid var(--line)"><div style="font-size:12px;color:var(--mute);margin-bottom:8px">Activity</div><div class="mono" style="font-size:12px;line-height:1.7;color:var(--mute)">' + log + '</div></div></aside></div>' + (S.lives.run && S.lives.run.lines.length ? '<section style="display:flex;flex-direction:column;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600;padding:0 4px">What is happening now</h2>' + vLive('Running the analysis.', 'Each pair is saved as soon as it finishes. You can leave this screen; the work continues.', false, 'run') + '</section>' : '') + DEMO_NOTE;
  return frame('study', 'run', main);
}

// ---- results ----------------------------------------------------------------------------------------------------------
function curPair() { const p = S.pairs[S.rp]; if (p && p.folder && S.payloads[p.folder]) return p; const k = S.pairs.findIndex((q) => q.folder && S.payloads[q.folder]); if (k >= 0) { S.rp = k; return S.pairs[k]; } return p; }   // Round 97: a failed first pair does not hide the saved ones
function curPay() { const p = curPair(); return p ? S.payloads[p.folder] : null; }
// Round 118 (I-75 to I-77): the methods a pair's saved results come from (not the detectors' sensitivity-only steps), so reruns and
// sensitivity sets use the primary method set and never a smaller one left on the Methods screen
function pairRan(p) { const pay = p && p.folder ? S.payloads[p.folder] : null; return ((pay && pay.methods_run) || []).filter((m) => m !== 'steiger' && m !== 'loo' && METHODS.some((x) => x.id === m && x.built && !!x.mv === !!(p && p.mv))); }
function sensMethods(p) { const r = pairRan(p); return (r.length ? r : S.methods).filter((m) => m !== 'steiger' && METHODS.find((x) => x.id === m && x.built)); }
// Round 118 (I-93): results whose saved data fail the dataset checks are marked not valid (and block the package); results saved by a
// build that did not record itself are flagged, since later fixes change some numbers
function badPairs() { return S.pairs.filter((p) => p.folder && S.payloads[p.folder] && S.payloads[p.folder].data_check); }
function dataNote(pay, pair) { const dc = pay && pay.data_check, old = pair && pair.folder && !pair.build;
  return (dc ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">NOT VALID</span> The saved data of this pair fail the dataset checks, so these results must not be used. ' + esc(dc.text) + ' Run the pair again with a checked dataset (Data, then Check).</div>' : '') +
    (old ? '<div style="padding:10px 16px;border-radius:12px;border:1px solid var(--line);font-size:12px;color:var(--mute)">These results were saved by an earlier build of MR Studio that did not record itself. Fixes since then (proxies of the joint variant sets, settings carried over between studies) can change some numbers, so run the pair again before publishing.</div>' : ''); }
function earlierNote(pay) { const e = pay && pay.earlier; if (!e || !e.dropped || !e.dropped.length) return '';
  return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px;padding:12px 16px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2)"><span class="mono" style="font-size:11px;color:var(--warn)">METHODS CHANGED</span><span style="flex:1 1 320px;font-size:13px">The last run of this pair no longer has ' + esc(e.names.join(', ')) + ', which the run before it had (kept in archive/' + esc(e.run) + '). The report and the package describe the current run only.</span><button type="button" data-a="restore_methods" style="height:32px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Run again with them</button></div>'; }
function causal(pay) { return (pay.estimates || []).filter((e) => e.estimand === 'causal_effect'); }
// Round 75b: every number in a results table names its parameter (estimate, confidence interval, P value, statistic).
const ciL = (lev) => (lev ? Math.round(lev * 1000) / 10 : 95) + '% CI';
const KEY = (t) => '<div style="font-size:11px;font-weight:400;color:var(--mute);white-space:nowrap;margin-top:2px">' + t + '</div>';
const LB = (t) => '<span style="color:var(--mute);font-size:11px">' + t + '</span> ';
// Round 118 (I-103, I-104): 3 to 5 evenly spaced round ticks inside the axis, always with 0 when 0 is in range
function niceTicks(lo, hi) { const span = hi - lo; if (!(span > 0)) return [0]; let best = null;
  [1, 2, 2.5, 5].forEach((m) => { for (let e = -6; e <= 6; e++) { const st = m * Math.pow(10, e), a = Math.ceil(lo / st - 1e-9), b = Math.floor(hi / st + 1e-9), n = b - a + 1; if (n >= 3 && n <= 5 && (!best || st < best.st)) best = { st: st, a: a, b: b }; } });
  if (!best) return [lo, 0, hi].filter((v) => v >= lo && v <= hi); const out = []; for (let k = best.a; k <= best.b; k++) out.push(Math.round(k * best.st * 1e9) / 1e9); return out; }
function tickTxt(v, T) { const st = T.length > 1 ? Number(Math.abs(T[1] - T[0]).toPrecision(6)) : 1, d = Math.max(0, Math.min(4, -Math.floor(Math.log10(st) + 1e-9) + (String(st).replace(/^0\.0*/, '').length > 1 ? 1 : 0))); return Number(v).toFixed(d); }
// Round 118 (I-103): one number of decimals for a whole table, set by its smallest standard error (from the CI width): 3, or more for
// precise estimates, so every row reads the same way
function tabDig(rows) { const se = rows.map((r) => (Number(r.ci_upper) - Number(r.ci_lower)) / 3.92).filter((v) => isFinite(v) && v > 0); if (!se.length) return 3; return Math.max(3, Math.min(6, 1 - Math.floor(Math.log10(Math.min.apply(null, se))))); }
function forest(pay) {
  const rows = causal(pay); if (!rows.length) return '<div style="color:var(--mute)">No estimates for this pair.</div>';
  let lo = Math.min(0, ...rows.map((r) => r.ci_lower)), hi = Math.max(0, ...rows.map((r) => r.ci_upper)); const pad = (hi - lo) * 0.08 || 0.1; lo -= pad; hi += pad;
  const P = (v) => (v - lo) / (hi - lo) * 100, TK = niceTicks(lo, hi), ticks = TK.map((v) => [v, P(v)]);
  const lor = rows[0] && rows[0].scale === 'log_or', lev = rows[0] && rows[0].ci_level, dT = tabDig(rows);
  const hd = '<div style="display:flex;gap:12px;font-size:11px;color:var(--mute);padding-bottom:4px;border-bottom:1px solid var(--line)"><div style="flex:none;width:120px">Method</div><div style="flex-grow:1;min-width:140px">Estimate with its ' + ciL(lev) + ' (dashed line: no effect)</div><div style="flex:none;width:380px;text-align:right">' + (lor ? 'OR (' + ciL(lev) + ') · log OR' : 'β (' + ciL(lev) + ')') + ' · P</div></div>';
  const body = hd + rows.map((r, i) => '<div style="display:flex;align-items:center;height:38px;gap:12px"><div style="flex:none;width:120px;font-size:13px">' + esc(MSHORT(r.method)) + '</div><div style="flex-grow:1;position:relative;height:38px;min-width:140px"><div style="position:absolute;top:0;bottom:0;width:0;border-left:1px dashed var(--mute);left:' + P(0) + '%"></div><div style="position:absolute;top:18px;height:2px;border-radius:1px;background:' + (MCOL[r.method] || 'var(--mute)') + ';left:' + P(r.ci_lower) + '%;width:' + (P(r.ci_upper) - P(r.ci_lower)) + '%"></div><div style="position:absolute;top:12px;width:14px;height:14px;margin-left:-7px;border-radius:50%;box-sizing:border-box;border:3px solid var(--panel);background:' + (MCOL[r.method] || 'var(--text)') + ';left:' + P(r.estimate) + '%"></div></div><div class="mono" style="flex:none;width:380px;white-space:nowrap;text-align:right;font-size:12px;color:var(--mute)">' + (lor ? '<span style="color:var(--text)">' + Number(Math.exp(r.estimate)).toFixed(dT) + '</span> (' + CI(r.ci_lower, r.ci_upper, dT, true, true) + ') · ' + Number(r.estimate).toFixed(dT) : '<span style="color:var(--text)">' + Number(r.estimate).toFixed(dT) + '</span> (' + CI(r.ci_lower, r.ci_upper, dT, false, true) + ')') + (r.p == null || isNaN(r.p) ? ' · no P value' : ' · P ' + fpr(r.p, r.p_resolution)) + '</div></div>').join('');
  const ax = '<div class="mono" style="position:relative;height:18px;margin:6px 392px 0 132px;font-size:11px;color:var(--mute)">' + ticks.map((t) => '<span style="position:absolute;left:' + t[1] + '%;transform:translateX(-50%)">' + tickTxt(t[0], TK) + '</span>').join('') + '</div>';
  return '<div style="overflow-x:auto"><div style="min-width:664px">' + body + ax + '</div></div>';
}
function scatter(pay) {
  const v = (pay.variants || []).filter((x) => x.keep); if (!v.length) return '';
  const pts = v.map((x) => { const s = x.bx < 0 ? -1 : 1; return [x.bx * s, x.by * s]; });
  const W = 440, Hh = 260, xm = Math.max(...pts.map((p) => p[0])) * 1.1, ymax = Math.max(...pts.map((p) => p[1]), 0) * 1.15, ymin = Math.min(...pts.map((p) => p[1]), 0) * 1.15;
  const X = (x) => 8 + x / xm * (W - 16), Y = (y) => Hh - 8 - (y - ymin) / (ymax - ymin) * (Hh - 16);
  const iv = causal(pay).find((e) => e.method === 'ivw_mre'), eg = causal(pay).find((e) => e.method === 'egger'), ic = (pay.estimates || []).find((e) => e.method === 'egger' && e.estimand === 'pleiotropy_intercept');   // Round 103: MR-Egger's own intercept (MR-GRIP and bootstrap MR-Egger have one too)
  const line = (a, b, st) => '<line x1="' + X(0) + '" y1="' + Y(a) + '" x2="' + X(xm) + '" y2="' + Y(a + b * xm) + '" ' + st + '/>';
  return '<div style="overflow-x:auto;padding-bottom:4px"><svg viewBox="0 0 ' + W + ' ' + Hh + '" width="' + W + '" height="' + Hh + '" role="img" aria-label="Scatter plot of variant effects with fitted lines" style="margin-left:8px"><line x1="8" y1="' + Y(0) + '" x2="' + (W - 8) + '" y2="' + Y(0) + '" stroke="var(--line)"/><line x1="8" y1="8" x2="8" y2="' + (Hh - 8) + '" stroke="var(--mute)"/>' +
    pts.map((p) => '<circle cx="' + X(p[0]) + '" cy="' + Y(p[1]) + '" r="3.5" fill="var(--text)" opacity=".8"/>').join('') + (iv ? line(0, iv.estimate, 'stroke="var(--accent)" stroke-width="3"') : '') + (eg && ic ? line(ic.estimate, eg.estimate, 'stroke="var(--warn)" stroke-width="3" stroke-dasharray="6 5"') : '') + causal(pay).filter((e) => ['ivw_mre', 'egger', 'radegger'].indexOf(e.method) < 0).map((e) => line(0, e.estimate, 'stroke="' + (MCOL[e.method] || 'var(--mute)') + '" stroke-width="2.5" stroke-dasharray="2 4" stroke-linecap="round"')).join('') + '</svg></div>';
}
// Round 103: results of the sign concordance test and Rucker's model selection, which have no row in the forest plot.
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
  if (cm && (Math.abs(cm.ci_lower - cm.estimate) < cst / 2 || Math.abs(cm.ci_upper - cm.estimate) < cst / 2)) out.push(['Contamination mixture (ConMix)', 'Its interval reaches its own estimate (' + fx(Number(cm.estimate), 3) + ', interval ' + fx(Number(cm.ci_lower), 3) + ' to ' + fx(Number(cm.ci_upper), 3) + '). This happens when its likelihood is flat or its search range is too narrow, typically with few variants. MR Studio used the package defaults, so read this estimate with caution.']);
  // Round 112: methods whose script stopped with an error; until now only the Run log named them
  const why = (f) => f.reason ? f.reason + '. ' + (f.remedy || '') : 'it stopped with an error' + (f.msg ? ': ' + f.msg : '') + '.';   // Round 113: the reason and what to do come from the engine
  const fl = [].concat(pay.failed || []);
  if (fl.length) out.push(['Did not finish', fl.map((f) => (f.method_name || f.method) + ': ' + why(f)).join(' ') + ' The full messages are in 03_console/run_all_console.txt of the pair folder.']);
  if (!out.length) return '';
  return '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Other method results</h2>' +
    out.map((x) => '<div style="display:flex;flex-direction:column;gap:2px;padding:10px 0;border-top:1px solid var(--line)"><span style="font-weight:550">' + esc(x[0]) + '</span><span style="color:var(--mute)">' + esc(x[1]) + '</span></div>').join('') +
    '<div style="font-size:12px;color:var(--mute);margin-top:8px">Every number from every method is in the Diagnostics sheet of the supplement workbook and in the pair folder (04_tables).</div></section>';
}
function pairLevel(pay) { const e = causal(pay)[0]; return e ? e.ci_level : 0.95; }
function diffSettings(pay, pair) {
  const st = pay.settings || {}, out = {}, ms0 = pair.methods || S.methods, ms = ms0.indexOf('steiger') < 0 && steigerInfo(pay) ? ms0.concat(['steiger']) : ms0;
  const show = (k, p, v) => (k === 'ci_level' ? (Math.round(Number(v) * 1000) / 10) + '%' : (p.type === 'enum' && p.value_labels && p.value_labels[v] ? p.value_labels[v] : String(v)));
  ms.forEach((m) => { const sch = S.schemas[m] || {}; Object.keys(sch).forEach((k) => { if (out[k] || st[k] == null) return; const p = sch[k], d = p.default;
    const same = p.type === 'enum' ? String(st[k]) === String(d) : Math.abs(Number(st[k]) - Number(d)) <= 1e-12 * Math.max(1, Math.abs(Number(d)));
    if (!same) out[k] = { label: p.label, now: show(k, p, st[k]), def: show(k, p, d) }; }); });
  return out;
}
function cmpBanner(pay, pair) {
  const df = diffSettings(pay, pair), ks = Object.keys(df); if (!ks.length) return '';
  const onlyCi = ks.length === 1 && ks[0] === 'ci_level', busy = S.cmpBusy === pair.folder;
  return '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:14px;padding:14px 18px;border-radius:14px;background:var(--panel2);border:1px solid var(--warn)"><span class="mono" style="font-size:11px;color:var(--warn)">CUSTOMISED</span><span style="flex:1 1 320px">This pair was run with ' + ks.map((k) => esc(df[k].label.toLowerCase()) + ' ' + esc(df[k].now) + ' (default ' + esc(df[k].def) + ')').join(', ') + '. ' + (onlyCi ? 'The point estimates are the same; only the intervals differ.' : 'These settings can change the estimates, not only the intervals. The script in the pair folder records every setting.') + '</span><button type="button" class="ghost" data-a="compare" data-v="' + esc(pair.folder) + '" ' + (busy ? 'disabled' : '') + ' style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">' + (busy ? 'Running with defaults…' : 'Compare with default') + '</button></div>';
}
function cmpPanel(pair) {
  if (!S.cmp || S.cmp.folder !== pair.folder) return '';
  const pay = curPay(), head = (t, last) => '<th style="padding:0 ' + (last ? '0' : '12px') + ' 8px 0;font-weight:500">' + t + '</th>';
  const rows = (S.cmp.rows || []).map((r) => { const e = causal(pay).find((x) => x.method === r.method); if (!e) return '';
    const dd = r.estimate - e.estimate, same = Math.abs(dd) < 1e-12 * Math.max(1, Math.abs(e.estimate)), lv = Math.round(pairLevel(pay) * 1000) / 10;
    return '<tr style="border-top:1px solid var(--line)"><td style="padding:8px 12px 8px 0;vertical-align:top">' + esc(MSHORT(r.method)) + '<div style="font-size:11px;color:var(--mute)">' + (r.ran ? 'Run again with defaults' : Math.abs(Number(e.ci_level || 0.95) - 0.95) > 1e-9 ? 'Same estimate, 95% interval recomputed' : 'Unchanged (its settings are the defaults)') + '</div></td>' +
      '<td class="mono" style="padding:8px 12px 8px 0;vertical-align:top">' + LB('β') + fx(e.estimate, 3) + '<div style="color:var(--mute)">' + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + '</div><div style="color:var(--mute)">P ' + fpr(e.p, e.p_resolution) + '</div></td>' +
      '<td class="mono" style="padding:8px 12px 8px 0;vertical-align:top">' + LB('β') + fx(r.estimate, 3) + '<div style="color:var(--mute)">95% CI ' + fx(r.lo, 3) + ' to ' + fx(r.hi, 3) + '</div><div style="color:var(--mute)">P ' + fpr(r.p, e.p_resolution) + '</div></td>' +
      '<td class="mono" style="padding:8px 12px 8px 0;vertical-align:top;color:' + (same ? 'var(--mute)' : 'var(--warn)') + '">' + (same ? 'none' : (dd > 0 ? '+' : '') + fx(dd, 3)) + '<div style="color:var(--mute)">' + (r.n !== e.n_ivs_used ? r.n + ' variants (yours ' + e.n_ivs_used + ')' : r.n + ' variants') + '</div></td>' +
      '<td style="padding:8px 0;vertical-align:top;font-size:12px;color:var(--mute)">' + ((r.what || []).length ? r.what.map(esc).join('<br>') : 'Nothing differs') + '</td></tr>'; }).join('');
  const body = S.cmp.ok === false ? '<div style="color:var(--warn)">' + esc(S.cmp.msg || 'The comparison could not be run.') + '</div>' : '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;min-width:640px;width:100%"><thead><tr style="color:var(--mute);text-align:left">' + head('Method') + head('Your settings' + KEY('β · CI · P')) + head('Default settings' + KEY('β · 95% CI · P')) + head('Change in estimate' + KEY('Δβ · variants used')) + head('What differs', 1) + '</tr></thead><tbody>' + rows + '</tbody></table></div><div style="font-size:12px;color:var(--mute);margin-top:10px">Methods whose only change is the confidence level keep the same estimate and standard error, so their default interval is recomputed from them. Every other method was run again from scratch with the default of each of its settings, in a temporary folder that is deleted afterwards. Your saved results and scripts are not changed.</div>';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:12px"><h2 style="margin:0;font-size:16px;font-weight:600">Compare with default settings</h2><button type="button" data-a="compare_close" style="border:0;background:transparent;color:var(--accent);font-weight:550">Close</button></div>' + body + '</section>';
}
// Round 45: bidirectional MR. The two directions are ordinary pairs; this panel reads them side by side.
// Round 95: the reverse of an OpenGWAS pair uses other downloads of the same two GWAS, so the two directions are matched by OpenGWAS dataset ID
function tkey(id) { if (!id || id.indexOf('lib:') !== 0) return id; const r = (S.lib || []).find((x) => x.trait === id.slice(4)), s = r && r.source; return s && (s.type === 'opengwas' || s.type === 'opengwas_vcf') && s.id ? 'ogw:' + s.id : id; }
function partnerOf(pair) { return pair ? S.pairs.find((q) => q !== pair && q.folder && !!q.rev !== !!pair.rev && tkey(q.ex) === tkey(pair.out) && tkey(q.out) === tkey(pair.ex)) : null; }
// Round 63: bidirectional constrained maximum likelihood (both directions at once), from the across-pairs script
function bcmlBlock(pair, q) {
  const fw = pair.rev ? q : pair, rows = (S.bcml || []).filter((r) => r.forward === fw.folder && r.version === 'S.DP'), er = (S.bcmlErr || {})[fw.folder];
  if (!rows.length) return er && er.error ? '<div style="font-size:13px;color:var(--warn)">Bidirectional MR-cML: ' + esc(er.error) + '</div>' : '';
  const X = fw.exName, Y = fw.outName, g = (m, d) => rows.find((r) => r.method === m && r.direction === d), f = (r) => r ? 'β ' + fx(r.estimate, 3) + ' (' + ciL(r.ci_level) + ' ' + CI(r.ci_lower, r.ci_upper, 3) + '), P ' + fp(r.p) : '–';
  return '<div style="display:flex;flex-direction:column;gap:4px;font-size:13px;border-top:1px solid var(--line);padding-top:10px"><div style="font-size:12px;color:var(--mute)">Both directions at once, robust to correlated pleiotropy (' + rows[0].variants + ' variants; with screening and data perturbation)</div>' +
    ['BiDirMRcML', 'BiDirCDcML'].map((m) => '<div><b>' + m + '</b>' + (m === 'BiDirCDcML' ? ' (per SD)' : '') + ': ' + esc(X + ' → ' + Y) + ' ' + f(g(m, 'XtoY')) + '; ' + esc(Y + ' → ' + X) + ' ' + f(g(m, 'YtoX')) + '</div>').join('') + '</div>';
}
function dirSection(pair, pay) {
  const q = partnerOf(pair), qp = q && S.payloads[q.folder]; if (!q || !qp) return '';
  const iv = (p) => (p.estimates || []).find((e) => e.method === 'ivw_mre' && e.estimand === 'causal_effect'), a = iv(pay), b = iv(qp); if (!a || !b) return '';
  const sa = a.p < 0.05, sb = b.p < 0.05, X = pair.exName, Y = pair.outName;
  const verdict = sa && !sb ? 'Effect of ' + X + ' on ' + Y + ' only' : !sa && sb ? 'Effect of ' + Y + ' on ' + X + ' only' : sa && sb ? 'Both directions' : 'Neither direction';
  const say = sa && !sb ? 'The evidence supports ' + X + ' affecting ' + Y + ', not the reverse.' : !sa && sb ? 'The evidence supports ' + Y + ' affecting ' + X + '. An association of ' + X + ' with ' + Y + ' may reflect reverse causation.' :
    sa && sb ? 'Both directions give P below 0.05. This can mean a feedback loop or pleiotropy shared by the two sets of instruments; neither direction is clearly causal on this evidence.' : 'Neither direction gives P below 0.05.';
  const ids = (p) => (p.variants || []).filter((v) => v.keep).map((v) => v.id), A = ids(pay), sh = ids(qp).filter((x) => A.indexOf(x) >= 0).length;
  const row = (lab, e) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:10px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + 'β ' + fx(e.estimate, 3) + ' <span style="color:var(--mute)">(' + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + ') · P ' + fp(e.p) + ' · ' + e.n_ivs_used + ' instruments</span></span></div>';
  const both = sa && sb;
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (both || (!sa && sb) ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:10px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Direction of effect, both ways</h2><span class="mono" style="font-size:11px;color:' + (both || (!sa && sb) ? 'var(--warn)' : 'var(--accent)') + '">' + esc(verdict.toUpperCase()) + '</span></div>' +
    row(X + ' → ' + Y + ' (IVW)', a) + row(Y + ' → ' + X + ' (IVW)', b) + '<div style="font-size:13px">' + esc(say) + '</div>' +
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
      '<div style="font-size:12px;color:var(--mute)">' + (ci.p < 0.05 ? 'The cross-trait intercept differs from 0: the two GWAS probably share participants (or confounding), so weak-instrument bias in this pair leans towards the observational association. ' : 'The cross-trait intercept is close to 0, which suggests little sample overlap between the two GWAS. ') + rows[0].snps + ' variants. A genetic correlation is not evidence of causation; it can come from pleiotropy as well as from a causal effect.</div>' +
      ldrefNote(R) + '<div style="display:flex;gap:10px">' + btn('Run again', 'ldsc_run') + '</div>');
  }
  const LR = ldrefState('ldsc', pair, R), job = L && L.job, busy = job && job.state === 'running', comp = (L && L.computed) || [], ready = L && L.hm3 && (R && R.anc ? LR.ok : (L.official || comp.length));   // Round 81
  const st = !L ? 'Checking the LD scores…' : busy ? 'Computing LD scores for ' + esc(job.pop) + ' from the 1000 Genomes panel: ' + (job.pct || 0) + '% (chromosome ' + esc(job.chr == null ? '1' : job.chr) + ' of 22).' :
    (L.official ? 'European LD scores installed. ' : 'European LD scores not installed. ') + (comp.length ? 'Computed from the panel: ' + comp.join(', ') + '. ' : '') + (job && job.state === 'error' ? 'Last computation failed: ' + esc(job.msg) : '');
  const pf = (S.facts || []).find((x) => x.ex_id === pair.ex && x.out_id === pair.out), sb = pf && pf.steiger, bx = !sb || !!sb.bin_x, by = !sb || !!sb.bin_y;   // Round 100: prevalence only for a binary trait
  const prev = (bx || by) ? '<div style="display:flex;flex-wrap:wrap;gap:12px;font-size:12px;color:var(--mute);align-items:center">Population prevalence of a binary trait, for its heritability on the liability scale (optional): ' + (bx ? '<label>' + esc(X) + ' <input id="ldsc_prev_x" inputmode="decimal" style="width:70px;height:28px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);padding:0 8px"></label>' : '') + (by ? '<label>' + esc(Y) + ' <input id="ldsc_prev_y" inputmode="decimal" style="width:70px;height:28px;border-radius:8px;border:1px solid var(--line);background:transparent;color:var(--text);padding:0 8px"></label>' : '') + '</div>' : '';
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
  const ref = (nd.scores ? (a.official ? 'the LDSC authors\' European LD scores' : pop === 'EUR' && !a.scores ? 'European LD scores (download or compute them below)' : 'LD scores computed by MR Studio from the 1000 Genomes ' + POPN[pop] + ' panel') : '') + (nd.scores && nd.panel ? ' and ' : '') + (nd.panel ? 'the 1000 Genomes ' + POPN[pop] + ' panel' : '');
  let h = '';
  if (A.needs_accept) {
    const who = (A.unknown || []).map((x) => '"' + esc(x.trait) + '" is labelled ' + esc(x.label === 'not reported' ? 'with no ancestry reported' : x.label)).join('; ');
    const pick = Object.keys(POPN).filter((p) => av(p).panel).map((p) => { const on = p === pop, s2 = nd.scores && !av(p).scores;
      return '<button type="button" data-a="ldref_pop" data-v="' + esc(k + '|' + p) + '" aria-pressed="' + on + '" style="padding:6px 10px;border-radius:10px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel2)' : 'transparent') + ';color:var(--text);font-size:12px">' + POPN[p] + (s2 ? ' <span style="color:var(--mute)">(LD scores ' + (p === 'EUR' ? 'not downloaded or computed' : 'not computed') + ' yet)</span>' : '') + '</button>'; }).join('');
    h += '<div role="alert" style="display:flex;flex-direction:column;gap:8px;padding:12px 14px;border-radius:12px;border:1px solid var(--warn);background:var(--panel2);font-size:13px">' +
      '<div><b>No matching LD reference.</b> ' + who + '. ' + esc(A.name) + ' needs LD from the same population as the GWAS, and no panel matches a sample of mixed or unreported ancestry. You can run it with one of the installed 1000 Genomes panels below; LD in these samples may differ from the panel, which can bias ' + esc(A.bias || 'the estimates') + '. Your choice and your acceptance are saved with the result, with the date, and stated in the Limitations of the draft text.</div>' +
      (pick ? '<div style="display:flex;flex-wrap:wrap;gap:8px;align-items:center"><span style="font-size:12px;color:var(--mute)">Panel:</span>' + pick + '</div>' : '<div style="color:var(--warn)">No 1000 Genomes panel is installed (Settings, LD reference panel).</div>') +
      '<label style="display:flex;gap:8px;align-items:center"><input type="checkbox" data-a="ldref_ok" data-v="' + esc(k) + '"' + (c.ok ? ' checked' : '') + '> I accept this and take responsibility for it</label></div>';
  }
  const miss = (nd.scores && !a.scores) || (nd.panel && !a.panel);
  h += '<div style="font-size:12px;color:var(--mute)">LD reference: ' + ref + '.</div>';
  if (!a.panel && (nd.panel || (nd.scores && !a.scores))) h += '<div style="font-size:12px;color:var(--warn)">The 1000 Genomes ' + POPN[pop] + ' panel is not installed: install it in Settings, LD reference panel.</div>';
  else if (nd.scores && !a.scores) h += '<div style="display:flex;flex-wrap:wrap;gap:10px;align-items:center;font-size:12px;color:var(--mute)">' + (busy ? 'Computing LD scores for ' + esc(job.pop) + ': ' + (job.pct || 0) + '% (chromosome ' + esc(job.chr == null ? '1' : job.chr) + ' of 22).' :
    (pop === 'EUR' ? 'The European LD scores are not on this computer yet. ' + ldscFetchUi(L) + ' or ' : 'The LD scores for ' + POPN[pop] + ' have not been computed yet. ') + '<button type="button" data-a="ldsc_compute" data-v="' + pop + '" style="height:30px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">Compute them (about 30 minutes, once)</button>') + '</div>';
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
    const g = (p) => rows.find((r) => r.parameter === p) || {}, v = (r) => 'β ' + fx(r.estimate, 3) + ' <span style="color:var(--mute)">(95% CI ' + CI(r.ci_lower, r.ci_upper, 3) + ')</span> · P ' + fp(r.p);
    const line = (lab, val) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + val + '</span></div>';
    const bi = rows.some((r) => r.bimodal === true || r.bimodal === 'TRUE');
    return box(line(X + ' → ' + Y, v(g('axy'))) + line(Y + ' → ' + X, v(g('ayx'))) + line('Confounder effect on ' + X + ' / ' + Y, fx(g('tX').estimate, 3) + ' / ' + fx(g('tY').estimate, 3)) +
      line('Direct heritability, ' + X + ' / ' + Y, fx(g('h2X').estimate, 3) + ' / ' + fx(g('h2Y').estimate, 3)) + line('Cross-trait intercept', fx(g('iXY').estimate, 3)) +
      '<div style="font-size:12px;color:' + (bi ? 'var(--warn)' : 'var(--mute)') + '">' + (bi ? 'At least one parameter had a bimodal jackknife distribution, which the authors read as two competing solutions; interpret with care. ' : '') + 'Effects are per standard deviation, from ' + rows[0].variants + ' variants (every tenth used in the fit); 95% intervals from a 200-block jackknife.</div>');
  }
  const job = st.job || {}, run = job.state === 'running', fetch = st.fetch && st.fetch.state === 'running', have = st.ld && st.rho, LR = ldrefState('lhcmr', pair, R);   // Round 81: European only, with the reason
  const msg = (R && R.msg) || (job.state === 'error' || job.state === 'stopped' ? job.msg : '') || (st.fetch && st.fetch.state === 'error' ? st.fetch.msg : '');
  const state = !R ? 'Checking…' : run ? 'Running since ' + esc(job.time) + '. This takes one to two hours; you can keep working and come back.' : fetch ? 'Downloading the LD files of the LHC-MR authors: ' + (st.fetched_mb || 0) + ' of about 524 MB.' :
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
    (LR.ok ? choose : '') + '<div style="display:flex;flex-wrap:wrap;gap:10px">' + (LR.ok && have && st.ldsc_official && !run && ops.length ? btn('Run LHC-MR', 'lhcmr_start') : '') + (R && !have && !fetch ? btn('Download the LHC-MR LD files (524 MB)', 'lhcmr_fetch') : '') + '</div>');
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
    const line = (lab, r) => '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(lab) + '</span><span class="mono" style="white-space:nowrap">' + 'β ' + fx(r.estimate, 3) + ' <span style="color:var(--mute)">(95% CI ' + CI(r.ci_lower, r.ci_upper, 3) + ')</span> · P ' + fp(r.p) + '</span></div>';
    return box(line('Observed IVW, ' + X + ' → ' + Y, o) + line('Corrected', k) +
      '<div style="font-size:12px;color:' + (d.p < 0.05 ? 'var(--warn)' : 'var(--mute)') + '">' + (d.p < 0.05 ? 'The corrected effect differs from the observed one (P ' + fp(d.p) + '): the corrected effect should be preferred. ' : 'The corrected effect does not differ from the observed one (P ' + fp(d.p) + '), so the IVW estimate is not materially biased by weak instruments, winner\'s curse or overlap. ') +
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
    return box('<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:space-between;padding:8px 12px;border-radius:10px;background:var(--panel2)"><span style="font-weight:550">' + esc(X + ' → ' + Y) + '</span><span class="mono" style="white-space:nowrap">' + 'β ' + fx(r.estimate, 3) + ' <span style="color:var(--mute)">(95% CI ' + CI(r.ci_lower, r.ci_upper, 3) + ')</span> · P ' + fp(r.p) + '</span></div>' +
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
    '<div style="font-size:13px">LD score regression (genetic correlation and the sign of sample overlap), MRlap, MR-APSS, CAUSE and LHC-MR are two-sample methods that use every variant of both GWAS, not only the instruments. ' +
    (st.why === 'simulated' ? 'The simulated traits are instrument tables of 40 variants, not complete summary statistics, so these analyses cannot run on them. With real data they run on a complete GWAS downloaded from OpenGWAS or an imported genome-wide file.' : st.why === 'opengwas' ? (ogw.length > 1 || ogCount(pair) > 1 ? 'Both traits of this pair are OpenGWAS downloads, which hold only the instruments and their lookups.' + (ogw.length === 1 ? ' The complete GWAS of the other is already in the Data library.' : '') : 'One trait of this pair is an OpenGWAS download, which holds only the instruments or their lookup.') + ' Download the complete GWAS of ' + (ogw.length > 1 ? 'both traits' : ogCount(pair) > 1 && ogw[0] ? esc(ogw[0].trait || ogw[0].name || 'that trait') : 'this trait') + ' here; the pair then uses it for these analyses, and its instruments stay as they are.' : 'This pair uses instrument tables, not complete summary statistics, so these analyses cannot run on it.') + '</div>' + rows +
    (other.length ? '<div style="font-size:12px;color:var(--mute)">' + other.map((x) => '"' + esc(x.name) + '"').join(' and ') + (other.length > 1 ? ' are' : ' is') + ' not a complete GWAS. Import the complete summary statistics (Data library, Import a GWAS file: a genome-wide table with rsIDs and sample size, or a GWAS-VCF file) and use them in a pair.</div>' : '') + '</section>';
}
function mrapssPoll(folder) { clearTimeout(S._apT); const R = S.apss && S.apss[folder]; if (R && R.job && R.job.state === 'running') S._apT = setTimeout(() => send('mrapss_get', { folder: folder }), 15000); }
function ldscPoll() { clearTimeout(S._ldscT); const j = S.ldscRef && S.ldscRef.job, f = S.ldscRef && S.ldscRef.fetch;
  if (f && f.state === 'running') S._ldscT = setTimeout(() => send('ldsc_status', {}), 2000); else if (j && j.state === 'running') S._ldscT = setTimeout(() => send('ldsc_status', {}), 5000); }
// Round 82: the download of the European LD scores runs in the background: its progress, or the button (to continue after a stop)
function ldscFetchUi(L) { const f = L && L.fetch, mb = (b) => (Number(b || 0) / 1048576).toFixed(1);
  if (f && f.state === 'running') return '<span style="font-size:12px;color:var(--mute)">' + (f.step === 'installing' ? 'Installing the European LD scores…' : f.step === 'starting' ? 'Starting the download…' : 'Downloading the European LD scores: ' + mb(f.done_bytes) + ' of ' + mb(f.bytes) + ' MB.') + '</span>';
  const again = f && (f.state === 'error' || f.state === 'stopped');
  return (again ? '<span style="font-size:12px;color:var(--warn)">' + esc(f.msg || 'The download stopped.') + '</span> ' : '') + '<button type="button" data-a="ldsc_fetch" style="height:30px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px">' + (again ? 'Continue the download' : 'Download the LDSC authors\' European LD scores (34 MB)') + '</button>'; }
// Rules that need results (feasibility engine R25 to R27), shown under the summary tiles when any fired.
// Round 72e: when heterogeneity is flagged, the options a researcher has, each with a way to do it in the app. Heterogeneity is reported, never
// removed from the main result: every option below is a sensitivity analysis or a check of whether it changes the conclusion.
// Round 118 (I-102): says which of the two checks is on this page and why the other is not
function hetCheckTxt(pay) { const ran = (pay && pay.methods_run) || [], eg = ran.indexOf('egger') >= 0, st = ran.indexOf('steiger') >= 0;
  const e = 'The MR-Egger intercept' + (eg ? ' (on this page)' : ' (not run: choose MR-Egger on Methods)'), t = 'the Steiger direction test' + (st ? ' (on this page)' : ' (not run for this pair: for a binary trait it needs the prevalence, entered on the Check step)');
  return e + ' and ' + t + ' show whether the pleiotropy is directional and whether the effect runs as assumed.'; }
function hetOptions(pay, kind) {
  const dq = (pay.diagnostics || []).find((d) => d.name === (kind === 'mv' ? 'mv_q' : 'cochran_q') && d.method === (kind === 'mv' ? 'mvivw' : 'ivw_mre'));
  if (!dq || !(dq.p < 0.05)) return '';
  const est = (pay.estimates || []).filter((e) => e.estimand === (kind === 'mv' ? 'direct_effect' : 'causal_effect'));
  const main = kind === 'mv' ? 'mvivw' : 'ivw_mre', robust = kind === 'mv' ? ['mvegger', 'mvmedian', 'mvlasso', 'mvcml'] : ['egger', 'wm', 'mode', 'presso', 'conmix', 'raps', 'cml'];
  const ex = Array.from(new Set(est.map((e) => e.exposure_id))), agree = ex.map((id) => { const m = est.find((e) => e.method === main && e.exposure_id === id); if (!m) return null;
    const r = est.filter((e) => robust.indexOf(e.method) >= 0 && e.exposure_id === id); if (!r.length) return null;
    // Round 117 (I-54): with a null main estimate (CI includes 0) its sign is noise, so agreement is judged on the confidence intervals
    const inc0 = (e) => Number(e.ci_lower) <= 0 && Number(e.ci_upper) >= 0, nul = inc0(m);
    return [nul ? r.filter(inc0).length : r.filter((e) => Math.sign(e.estimate) === Math.sign(m.estimate)).length, r.length, nul]; }).filter(Boolean);
  const ag = agree.length ? agree.reduce((a, b) => [a[0] + b[0], a[1] + b[1], a[2] && b[2]], [0, 0, true]) : null, mainLab = kind === 'mv' ? 'MVMR-IVW' : 'IVW';
  // Round 118 (I-104): names the robust methods and says what the count counts (methods times exposures)
  const rM = Array.from(new Set(est.filter((e) => robust.indexOf(e.method) >= 0).map((e) => e.method))).map(MSHORT), nEx = agree.length;
  const rJoin = rM.length > 1 ? rM.slice(0, -1).join(', ') + ' and ' + rM[rM.length - 1] : (rM[0] || 'the robust methods');
  const agTxt = !ag ? '' : ag[2] ? mainLab + ' shows no clear effect (its CI includes 0), so the sign is not compared; ' + ag[0] + ' of ' + ag[1] + ' robust estimates' + (nEx > 1 ? ' (' + rM.length + ' methods for ' + nEx + ' exposures)' : '') + ' also include 0. '
    : nEx > 1 ? (ag[0] === ag[1] ? rJoin + (rM.length > 1 ? ' agree' : ' agrees') + ' in direction with ' + mainLab + ' for ' + (nEx === 2 ? 'both' : 'all ' + nEx) + ' exposures (' + ag[0] + ' of ' + ag[1] + ' estimates). ' : ag[0] + ' of ' + ag[1] + ' estimates of ' + rJoin + ' (' + rM.length + ' methods for ' + nEx + ' exposures) agree in direction with ' + mainLab + '. ')
    : ag[0] + ' of ' + ag[1] + ' robust estimates (' + rJoin + ') agree in direction with ' + mainLab + '. ';
  const b = (lab, a, v) => '<button type="button" data-a="' + a + '"' + (v ? ' data-v="' + v + '"' : '') + ' style="height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + esc(lab) + '</button>';
  const item = (t, d, btn) => '<div style="display:flex;flex-wrap:wrap;gap:10px;justify-content:space-between;align-items:center;padding:10px 0;border-top:1px solid var(--line)"><div style="flex:1 1 360px"><div style="font-weight:550">' + t + '</div><div style="font-size:12px;color:var(--mute)">' + d + '</div></div>' + (btn || '') + '</div>';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 4px;font-size:16px;font-weight:600">Options for the heterogeneity</h2>' +
    '<div style="font-size:13px;color:var(--mute);margin-bottom:6px">Cochran\'s Q P ' + pEq(dq.p) + '. Heterogeneity is information about the variants (usually pleiotropy), so it is reported, not removed. These are the ways to check whether it changes the conclusion.</div>' +
    item('Compare the robust methods', agTxt + 'If methods that allow for pleiotropy agree, the heterogeneity does not change the conclusion.') +
    item('Find the variants that drive it and rerun without them', 'A sensitivity analysis shown next to the main result. Report both.', kind === 'mv' ? b('Show the variants', 'scroll_mvrev') : b('Find the outlying variants', 'to_outliers')) +
    item('Use a stricter instrument threshold', 'For example P < 5e-10 on the Data step, then compare with the main result. Stronger instruments are often less pleiotropic, but fewer of them give wider intervals.', b('Go to Data', 'nav', 'data')) +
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
  const meth = Array.from(new Set(est.map((e) => e.method))), short = (m) => (METHODS.find((x) => x.id === m) || {}).short || m;
  const dg = (n) => (pay.diagnostics || []).filter((d) => d.method === 'mvivw' && d.name === n), cf = dg('mv_cond_f'), q = dg('mv_q')[0], qa = dg('mv_q_a')[0], ic = (pay.estimates || []).find((e) => e.method === 'mvegger' && e.estimand === 'pleiotropy_intercept');
  const lor = est[0] && est[0].scale === 'log_or', iv = est.filter((e) => e.method === 'mvivw');
  const tile = (a, b, c, border) => '<div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid ' + (border || 'var(--line)') + '"><div style="font-size:12px;color:var(--mute)">' + a + '</div>' + b + c + '</div>';
  const big = (t) => '<div class="mono" style="font-size:30px;font-weight:500;letter-spacing:-0.04em;margin:6px 0 2px">' + t + '</div>';
  const weak = cf.some((d) => d.value != null && d.value < 10);
  const tiles = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:14px">' +
    tile('Instruments', big(iv[0] ? iv[0].n_ivs_used : ''), '<div style="font-size:12px;color:var(--mute)">variants with every exposure and the outcome</div>') +
    tile('Conditional F (strength given the other exposures)', cf.length && cf.every((d) => d.value != null) ? '<div style="display:flex;flex-direction:column;gap:2px;margin:8px 0 4px">' + cf.map((d, j) => '<div style="display:flex;justify-content:space-between;gap:10px;font-size:13px"><span style="overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(nm(ids[j] || d.note)) + '</span><span class="mono" style="font-size:18px;color:' + (d.value < 10 ? 'var(--warn)' : 'var(--text)') + '">' + fx(d.value, 1) + '</span></div>').join('') + '</div>' : big('n/a'), '<div style="font-size:12px;color:' + (weak ? 'var(--warn)' : 'var(--mute)') + '">' + (cf.length && cf.every((d) => d.value != null) ? (weak ? 'At least one is below 10: weak instruments can bias the direct effects.' : 'All 10 or above.') : 'Run MVMR-IVW to see it.') + '</div>', weak ? 'var(--warn)' : '') +
    tile('Heterogeneity (MVMR-IVW)', big(q ? 'P ' + fp(q.p) : 'n/a'), '<div style="font-size:12px;color:var(--mute)">' + (q ? "Cochran's Q " + fx(q.value, 1) + (qa ? ', Q_A ' + fx(qa.value, 1) + ' (P ' + fp(qa.p) + ', allowing for exposure uncertainty)' : '') + (q.p < 0.05 ? ': the variants disagree more than chance allows (possible pleiotropy).' : ': no excess heterogeneity.') : 'Run MVMR-IVW to see it.') + '</div>', q && q.p < 0.05 ? 'var(--warn)' : '') +
    tile('MVMR-Egger intercept', big(ic ? 'P ' + fp(ic.p) : 'n/a'), '<div style="font-size:12px;color:var(--mute)">' + (ic ? (ic.p < 0.05 ? 'Evidence of directional pleiotropy not explained by the exposures in the model.' : 'No evidence of directional pleiotropy.') : 'Run MVMR-Egger to see it.') + '</div>', ic && ic.p < 0.05 ? 'var(--warn)' : '') + '</div>';
  const lev = iv[0] && iv[0].ci_level, bsym = lor ? 'log OR' : 'β';
  const head = '<tr style="color:var(--mute);text-align:left;vertical-align:bottom"><th style="padding:8px 12px 8px 0;font-weight:500">Exposure</th>' + meth.map((m) => '<th style="padding:8px 12px 8px 0;font-weight:500">' + esc(short(m)) + KEY('direct effect ' + bsym + ' · ' + ciL(lev) + ' · P') + '</th>').join('') + '<th style="padding:8px 0;font-weight:500;text-align:right">Conditional F' + KEY('F statistic') + '</th></tr>';
  const rows = ids.map((id, j) => '<tr style="border-top:1px solid var(--line)"><td style="padding:10px 12px 10px 0;font-weight:550">' + esc(nm(id)) + '</td>' + meth.map((m) => { const e = est.find((x) => x.method === m && x.exposure_id === id); return '<td style="padding:10px 12px 10px 0">' + (e ? LB(bsym) + '<span class="mono" style="color:' + (e.p < 0.05 ? 'var(--text)' : 'var(--mute)') + '">' + fx(e.estimate, 3) + '</span><div class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">' + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + '</div><div class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">P ' + fpr(e.p, e.p_resolution) + '</div>' : '') + '</td>'; }).join('') +
    '<td class="mono" style="padding:10px 0;text-align:right;color:' + (cf[j] && cf[j].value < 10 ? 'var(--warn)' : 'inherit') + '">' + (cf[j] && cf[j].value != null ? fx(cf[j].value, 1) : '') + '</td></tr>').join('');
  const nav = S.pairs.length > 1 ? '<div style="display:flex;flex-wrap:wrap;gap:8px">' + S.pairs.map((p, i) => '<button type="button" data-a="rpair" data-v="' + i + '" style="padding:6px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (i === S.rp ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (i === S.rp ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (i === S.rp ? 'var(--accent)' : 'var(--line)') + '">' + (S.pairs.some((q) => !q.mv) ? 'Pair ' : 'Outcome ') + (i + 1) + '</button>').join('') + '</div>' : '';
  const main = '<header style="min-width:0">' + eyebrow('STEP 6 OF 7 · RESULTS · MULTIVARIABLE · ' + (S.pairs.some((q) => !q.mv) ? 'PAIR ' : 'OUTCOME ') + (S.rp + 1) + ' OF ' + S.pairs.length) + h1pair(pair.exName, pair.outName) +
    '<div style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + sub('Direct effect of each exposure on ' + esc(pair.outName) + ', holding the other exposures constant' + (lor ? ' (log odds ratio per unit of each exposure: ' + (pair.exIds || [].concat(pair.ex)).map((id) => esc(trOf(id) || dispNm(((S.cat.exposures || []).find((x) => x.id === id) || {}).name || id)) + ' ' + perUnit(id)).join(', ') + ')' : ' (per unit of each exposure: ' + [].concat(pair.ex).map((id) => esc(trOf(id) || dispNm(((S.cat.exposures || []).find((x) => x.id === id) || {}).name || id)) + ' ' + perUnit(id)).join(', ') + ')') + '. Effects in dark text have P below 0.05.') + '</div><div style="display:flex;flex-wrap:wrap;gap:10px">' + ghost('Open in RStudio', 'open_rstudio', pair.folder) + cta('Export publication package', 'to_export', '', 'height:44px;padding:0 20px') + '</div></div></header>' + nav + tiles +
    '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Direct effects by method</h2><div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;width:100%">' + head + rows + '</table></div>' +
    '<div style="font-size:12px;color:var(--mute);margin-top:12px">' + (lor ? 'log OR: direct effect on the log odds of the outcome per unit of each exposure (units above), holding the other exposures constant (odds ratio = e<sup>log OR</sup>)' : 'β: direct effect on the outcome per unit of each exposure (units above), holding the other exposures constant') + '. ' + ciL(lev) + ': confidence interval. P: two-sided P value. Conditional F: strength of the exposure\'s instruments given the other exposures (10 or more is the usual threshold). MVMR-IVW is the main estimate. MVMR-Egger, the MVMR median, MVMR-Lasso and MVMR-cML allow for pleiotropy not explained by the exposures in the model; MVMR Q-min allows for weak instruments. Direct effects change if exposures are added or removed. ' + mvCovNote(pay) + '</div></section>';
  return frame('study', 'results', medSection() + main + mvForest(est, ids, nm, meth, short, lor) + figsSection(pair) + hetOptions(pay, 'mv') + mvReview(pair, pay, ids, nm, lor));   // Round 110: figures of the pair
}
// ---- Round 72e: which variants drive the MVMR heterogeneity, and reruns without them (sensitivity analyses) ----
// Round 72e: forest plot of the direct effects, one block per exposure, every method on one axis (odds ratios for a binary outcome are exp of these)
// Round 116 (I-8): what the conditional F actually allowed for, from the settings of the run.
function mvCovNote(pay) { const st = (pay && pay.settings) || {}, r = Object.keys(st).filter((k) => /^mv_r_\d+_\d+$/.test(k)).map((k) => Number(st[k]) || 0), diag = ((pay && pay.diagnostics) || []).find((d) => d.name === 'mv_pheno_cor'), indiv = diag && diag.note === 'individual-level data';
  return indiv ? 'Conditional F allows for the covariance between the exposures, computed from individual-level data.' : r.some((x) => x !== 0) ? 'Conditional F allows for the covariance between the exposures (correlations ' + r.filter((x) => x !== 0).map((x) => fx(x, 2)).join(', ') + (st.mv_r_source ? '; ' + esc(st.mv_r_source) : '') + ').' : 'Conditional F assumes no covariance between the exposures, which holds only if their GWAS do not share participants.'; }
function mvForest(est, ids, nm, meth, short, lor) {
  if (!est.length) return '';
  let lo = Math.min(0, ...est.map((e) => e.ci_lower)), hi = Math.max(0, ...est.map((e) => e.ci_upper)); const pad = (hi - lo) * 0.06 || 0.1; lo -= pad; hi += pad;
  const P = (v) => (v - lo) / (hi - lo) * 100, z = P(0);
  const row = (e) => '<div style="display:flex;align-items:center;gap:12px;height:30px"><div style="flex:none;width:130px;font-size:12px">' + esc(short(e.method)) + '</div><div style="flex-grow:1;position:relative;height:30px;min-width:160px">' +
    '<div style="position:absolute;top:0;bottom:0;left:' + z + '%;border-left:1px dashed var(--mute)"></div>' +
    '<div style="position:absolute;top:14px;height:2px;left:' + P(e.ci_lower) + '%;width:' + Math.max(0.5, P(e.ci_upper) - P(e.ci_lower)) + '%;background:' + (e.p < 0.05 ? 'var(--accent)' : 'var(--mute)') + '"></div>' +
    '<div style="position:absolute;top:10px;width:10px;height:10px;border-radius:50%;margin-left:-5px;left:' + P(e.estimate) + '%;background:' + (e.p < 0.05 ? 'var(--accent)' : 'var(--mute)') + '"></div></div>' +
    '<div class="mono" style="flex:none;width:270px;font-size:12px;text-align:right;white-space:nowrap">' + fx(e.estimate, 3) + ' (' + CI(e.ci_lower, e.ci_upper, 3) + ')' + (lor ? ' · OR ' + fx(Math.exp(e.estimate), 2) : '') + '</div></div>';
  const hdr = '<div style="display:flex;gap:12px;font-size:11px;color:var(--mute);padding-bottom:4px"><div style="flex:none;width:130px">Method</div><div style="flex-grow:1;min-width:160px">Direct effect with its ' + ciL(est[0] && est[0].ci_level) + '</div><div style="flex:none;width:270px;text-align:right;white-space:nowrap">' + (lor ? 'log OR (' + ciL(est[0] && est[0].ci_level) + ') · OR' : 'β (' + ciL(est[0] && est[0].ci_level) + ')') + '</div></div>';
  const blocks = ids.map((id) => '<div style="padding:8px 0;border-top:1px solid var(--line)"><div style="font-weight:600;margin-bottom:4px">' + esc(nm(id)) + '</div>' + meth.map((m) => est.find((e) => e.method === m && e.exposure_id === id)).filter(Boolean).map(row).join('') + '</div>').join('');
  return '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;gap:8px"><h2 style="margin:0 0 8px;font-size:16px;font-weight:600">Direct effects across methods</h2><span class="mono" style="font-size:11px;color:var(--mute)">' + (lor ? 'log odds ratio per unit of each exposure' : 'per unit of each exposure') + ' · dashed line = no effect · coloured = P &lt; 0.05</span></div>' + hdr + blocks +
    '<div class="mono" style="position:relative;height:16px;margin:4px 282px 0 142px;font-size:11px;color:var(--mute)">' + niceTicks(lo, hi).map((v, i, T) => '<span style="position:absolute;left:' + P(v) + '%;transform:translateX(-50%)">' + tickTxt(v, T) + '</span>').join('') + '</div></section>';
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
  const all = R.rows || [], shown = S.mvAll ? all : all.slice(0, 10), top = all.filter((r) => r.share >= 0.03).map((r) => r.variant_id), lasso = R.lasso || [];
  const ck = (id) => '<input type="checkbox" data-a="mv_tick" data-v="' + esc(id) + '" aria-label="Leave out ' + esc(id) + '"' + (sel.indexOf(id) >= 0 ? ' checked' : '') + (S.sensBusy ? ' disabled' : '') + ' style="width:18px;height:18px;accent-color:var(--accent);cursor:pointer">';
  const th = (t, k, r) => '<th style="padding:6px 12px 6px 0;font-weight:500;vertical-align:bottom' + (r ? ';text-align:right' : '') + '">' + t + (k ? KEY(k) : '') + '</th>';
  const rows = shown.map((r) => '<tr style="border-top:1px solid var(--line);background:' + (sel.indexOf(r.variant_id) >= 0 ? 'var(--panel2)' : 'transparent') + '"><td style="padding:6px 12px 6px 0;width:28px">' + ck(r.variant_id) + '</td><td class="mono" style="padding:6px 12px 6px 0">' + esc(r.variant_id) + '</td><td class="mono" style="padding:6px 12px 6px 0;text-align:right">' + fx(r.q, 1) + '</td><td class="mono" style="padding:6px 12px 6px 0;text-align:right">' + fx(100 * r.share, 1) + '%</td><td style="padding:6px 0">' + (r.lasso ? 'yes' : '') + '</td></tr>').join('');
  const sm = (lab, v, on) => '<button type="button" data-a="mv_pick" data-v="' + v + '"' + (S.sensBusy || !on ? ' disabled' : '') + ' style="height:32px;padding:0 12px;border-radius:999px;border:1px solid var(--line);background:transparent;color:var(--text);font-size:12px;font-weight:550;opacity:' + (on ? 1 : .5) + '">' + esc(lab) + '</button>';
  const picks = '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:8px"><span style="font-size:12px;color:var(--mute)">Tick:</span>' + sm('the ' + lasso.length + ' MVMR-Lasso flags', 'lasso', lasso.length) + sm('the ' + top.length + ' contributing 3% or more of Q', 'top', top.length) + sm('none', 'none', sel.length) +
    (all.length > 10 ? '<button type="button" data-a="mv_all" style="margin-left:auto;border:0;background:transparent;color:var(--accent);font-weight:550;font-size:12px">' + (S.mvAll ? 'Show the 10 largest' : 'Show all ' + all.length + ' variants') + '</button>' : '') + '</div>';
  const hidden = sel.filter((id) => !shown.some((r) => r.variant_id === id)).length;
  const run = '<div style="display:flex;flex-wrap:wrap;align-items:center;gap:12px">' + cta(S.sensBusy ? (S.sensBusy === 'mvsens' ? 'Running…' : 'Waiting: another run is going on') : 'Rerun without the ' + sel.length + ' ticked variant' + (sel.length === 1 ? '' : 's'), 'mv_sens', 'ticked', 'height:40px;padding:0 18px;font-size:13px' + (sel.length && !S.sensBusy ? '' : ';opacity:.5;pointer-events:none')) +
    '<span style="font-size:12px;color:var(--mute)">' + (sel.length ? sel.length + ' ticked' + (hidden ? ' (' + hidden + ' not in the rows shown)' : '') + '. Every method of the main analysis is rerun without them.' : 'Tick the variants to leave out, then rerun.') + '</span></div>';
  return box('<div style="font-size:13px;color:var(--mute)">Cochran\'s Q of MVMR-IVW is ' + fx(R.q_total, 1) + ' on ' + R.df + ' degrees of freedom. Each variant\'s contribution is listed, largest first, with whether MVMR-Lasso left it out as pleiotropic. Heterogeneity is reported, not removed: rerunning without chosen variants is a sensitivity analysis, compared with the main result below, never in its place.</div>' +
    picks + '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;width:100%"><tr style="color:var(--mute);text-align:left">' + th('Leave out') + th('Variant', 'rsID') + th('Contribution to Q', "Cochran's Q of the variant", 1) + th('Share', '% of the total Q', 1) + th('Flagged by MVMR-Lasso', 'left out as pleiotropic') + '</tr>' + rows + '</table></div>' + run + (S.sensBusy && S.lives.sens && S.lives.sens.open ? vLive('Running the sensitivity analysis.', 'The comparison below will include it when it is done.', true, 'sens') : '') + mvCompare(pair, pay, ids, nm, lor));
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
    return '<td style="padding:8px 12px 8px 0;vertical-align:top"><span class="mono" style="color:' + (e.p < 0.05 ? 'var(--text)' : 'var(--mute)') + '">' + fx(e.estimate, 3) + '</span><div class="mono" style="font-size:11px;color:var(--mute);white-space:nowrap">' + ciL(e.ci_level) + ' ' + CI(e.ci_lower, e.ci_upper, 3) + ' · P ' + fp(e.p) + '</div>' +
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
  return '<tr><td style="' + td + ';font-size:12px;color:var(--mute)">↳ sensitivity: exposure on mediator by the weighted median</td><td style="' + td + '"></td><td class="mono" style="' + td + '">' + ef(iw) + '</td><td colspan="2" style="' + td + ';font-size:12px;color:' + (dif ? 'var(--warn)' : 'var(--mute)') + '">' +
    (dif ? 'The exposure-on-mediator estimate differs strongly between methods (IVW ' + Number(a.estimate).toFixed(3) + ', weighted median ' + Number(w.estimate).toFixed(3) + '); the indirect effect is sensitive to it.' : 'IVW ' + Number(a.estimate).toFixed(3) + ', weighted median ' + Number(w.estimate).toFixed(3) + ': consistent.') + '</td></tr>'; }
function medSection() {
  if (S.kind !== 'mediation') return '';
  if (!S.mvoAsked && mvoPairs().length) setTimeout(mvoAsk, 0);   // Round 118 (I-106): the overlap answers (and any conflict) are known here too
  const miss = (S.pairs || []).filter((p) => p.med && !p.folder).map((p) => p.exName + ' \u2192 ' + p.outName);   // Round 97: say which step is missing
  if (!S.medRes) return '<section style="padding:20px;border-radius:20px;background:var(--panel);border:1px solid ' + (miss.length ? 'var(--warn)' : 'var(--line)') + ';font-size:13px;color:' + (miss.length ? 'var(--text)' : 'var(--mute)') + '">' + (miss.length ? 'Mediation cannot be computed: ' + (miss.length === 1 ? 'this step has' : 'these steps have') + ' no result: ' + esc(miss.join('; ')) + '. The Run screen and its activity log say why. Fix it and run again; the saved steps are reused.' : 'Mediation: the summary appears when every step has run.') + '</section>';
  const R = S.medRes.rows, sp = S.medRes.spec || {}, lor = sp.scale === 'log_or', g = (m, me, q) => R.find((r) => r.mediator === m && r.method === me && r.quantity === q);
  const f3 = (v, d) => Number(v).toFixed(d);   // fixed decimals: a near-zero indirect effect reads as 0.001, not 1e-3
  const ef = (r) => !r ? '–' : lor ? 'OR ' + f3(Math.exp(r.estimate), 2) + ' (' + CI(r.ci_lower, r.ci_upper, 2, true, true) + ')' : 'β ' + f3(r.estimate, 3) + ' (' + CI(r.ci_lower, r.ci_upper, 3, false, true) + ')';
  const ek = KEY((lor ? 'odds ratio' : 'β') + ' (95% CI)'), pk = KEY('% of the total effect (95% CI)');
  const tot = R.find((r) => r.quantity === 'total'), meds = Array.from(new Set(R.map((r) => r.mediator))).filter((m) => m !== '(none)'), weak = tot && tot.ci_lower <= 0 && tot.ci_upper >= 0;
  const pc = (r) => !r ? '–' : weak ? 'not estimable' : Math.round(100 * r.estimate) + '% (' + Math.round(100 * r.ci_lower) + '% to ' + Math.round(100 * r.ci_upper) + '%)';   // Round 116 (I-29): no share of an effect that may be zero
  const td = 'padding:8px 12px 8px 0;border-top:1px solid var(--line)', th = 'padding:8px 12px 8px 0;font-weight:500;text-align:left';
  const tn = (n) => { const t = trOf('lib:' + n) || dispNm(n); return t || n; }, dn = (n) => { const t = tn(n); return t !== n ? ' <span style="font-size:11px;color:var(--mute)">(dataset ' + esc(n) + ')</span>' : ''; };   // Round 118 (I-102): trait names; the dataset only in brackets
  const rows = meds.map((m) => '<tr><td style="' + td + '">' + (m === '(all together)' ? 'All mediators together' : esc(tn(m)) + dn(m)) + '</td><td class="mono" style="' + td + '">' + ef(g(m, 'MVMR', 'direct')) + '</td><td class="mono" style="' + td + '">' + ef(g(m, 'product', 'indirect')) + '</td><td class="mono" style="' + td + '">' + pc(g(m, 'product', 'proportion mediated')) + '</td><td class="mono" style="' + td + '">' + pc(g(m, 'difference', 'proportion mediated')) + '</td></tr>' + medSens(m, g, ef, td)).join('');
  return '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid ' + (weak ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px"><div style="display:flex;justify-content:space-between;align-items:baseline;flex-wrap:wrap;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Mediation: ' + esc(tn(sp.x_label || '')) + ' → ' + esc(tn(sp.y_label || '')) + '</h2><span class="mono" style="font-size:11px;color:var(--mute)">04_across_pairs/mediation/mediation.R</span></div>' +
    ovlConfNote() + '<div style="font-size:13px">Total effect (univariable MR, IVW): ' + ef(tot).replace(' (', ' (95% CI ') + '.' + (weak ? ' <span style="color:var(--warn)">Its confidence interval includes no effect, so a proportion mediated is not estimable.</span>' : '') + '</div>' +
    (lor ? '<div role="note" style="font-size:12px;padding:10px 12px;border-radius:10px;background:var(--panel2)">Binary outcome: the total and direct effects are the main results. The indirect effect and the proportion mediated are approximate here, because odds ratios do not add up across paths (they are not collapsible); Burgess et al. (2017) recommend reporting the total and direct effects only for a binary outcome.</div>' : '') +
    '<div style="overflow-x:auto"><table style="width:100%;border-collapse:collapse;font-size:13px"><tr style="color:var(--mute)"><th style="' + th + '">Mediator</th><th style="' + th + '">Direct effect (MVMR)' + ek + '</th><th style="' + th + '">Indirect effect (product)' + ek + '</th><th style="' + th + '">Proportion mediated (product)' + pk + '</th><th style="' + th + '">Proportion mediated (difference)' + pk + '</th></tr>' + rows + '</table></div>' +
    '<div style="font-size:12px;color:var(--mute)">These numbers use the main analysis of every step, with all its instruments; reruns without chosen variants are sensitivity analyses shown on their own pair, never used here. Product of coefficients: effect of the exposure on the mediator times the effect of the mediator on the outcome given the exposure (two-step MR). Difference: total minus direct effect. 95% intervals by the delta method, treating the estimates as independent (Carter et al. 2021).</div></section>';
}
function vResults() {
  const pair = dispPair(curPair()), pay = curPay();   // Round 117 (I-56): trait names
  if (pair && pay && pair.mv) return vResultsMV(pair, pay);   // Round 50
  if (!pair || !pay) return frame('study', 'results', '<header>' + eyebrow('STEP 6 OF 7 · RESULTS') + h1('No results yet') + sub('Run the analysis first.') + '</header>');
  const ce = causal(pay), iv = ce.find((e) => e.method === 'ivw_mre') || ce[0], dg = (pay.diagnostics || []).find((d) => d.method === 'ivw_mre' && d.name === 'cochran_q'), ic = (pay.estimates || []).find((e) => e.method === 'egger' && e.estimand === 'pleiotropy_intercept');   // Round 103: the card showed MR-GRIP's intercept as MR-Egger's
  const kept = (pay.variants || []).filter((x) => x.keep), mf = kept.length ? kept.reduce((a, x) => a + (x.bx / x.sx) * (x.bx / x.sx), 0) / kept.length : null;
  const nullIv = !!iv && Number(iv.p) >= 0.05, nulls = ce.filter((e) => Number(e.ci_lower) <= 0 && Number(e.ci_upper) >= 0).length;   // Round 116 (I-29): with no clear effect, agreement is on the conclusion, not the sign
  const same = iv ? (nullIv ? nulls : ce.filter((e) => Math.sign(e.estimate) === Math.sign(iv.estimate)).length) : 0, lor = !!iv && iv.scale === 'log_or';   // Round 31: binary outcome
  const het = dg && dg.p < 0.05, tile = (a, b, c, d, border) => '<div style="padding:20px;border-radius:16px;background:var(--panel);border:1px solid ' + (border || 'var(--line)') + '"><div style="font-size:12px;color:var(--mute)">' + a + '</div>' + b + c + (d || '') + '</div>';
  const big = (t) => '<div class="mono" style="font-size:34px;font-weight:500;letter-spacing:-0.04em;margin:6px 0 2px">' + t + '</div>';
  const tiles = '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:14px">' +
    tile('Effect on ' + esc(pair.outName) + ', ' + esc(iv ? MSHORT(iv.method) : 'IVW') + (lor ? ' (log odds ratio ' + perUnit(pair.ex) + ')' : ' (beta ' + perUnit(pair.ex) + ')'), big(iv ? fx(iv.estimate, 3) : ''), iv ? '<div class="mono" style="font-size:12px;color:var(--mute)">' + (Math.round(iv.ci_level * 1000) / 10) + '% CI ' + CI(iv.ci_lower, iv.ci_upper, 3) + (lor ? ' · OR ' + fx(Math.exp(iv.estimate), 2) : '') + '</div>' : '') +
    tile('Method agreement', big(same + ' / ' + ce.length), '<div style="font-size:12px;color:' + (same === ce.length ? 'var(--accent)' : 'var(--warn)') + '">' + (nullIv ? (same === ce.length ? 'all show no clear effect (CI includes 0)' : (ce.length - same) + ((ce.length - same) === 1 ? ' shows' : ' show') + ' an effect, the rest do not') : (same === ce.length ? 'same direction as IVW' : 'mixed direction')) + '</div>') +
    tile('Instruments', big(kept.length), '<div class="mono" style="font-size:12px;color:var(--mute)">mean F ' + (mf == null ? '' : mf.toFixed(1)) + '</div>') +
    tile('Heterogeneity', '<div style="font-size:20px;font-weight:600;margin:12px 0 2px;color:' + (het ? 'var(--warn)' : 'var(--accent)') + '">' + (dg ? (het ? 'Present' : 'Not detected') : 'Not reported') + '</div>', '<div style="font-size:12px;color:var(--mute)">' + (dg ? 'Cochran Q P ' + pEq(dg.p) + '. ' : '') + (ic ? 'Egger intercept P ' + pEq(ic.p) + (ic.p < 0.05 ? ': directional pleiotropy suggested.' : ': no directional pleiotropy suggested.') : '') + '</div>' +
      (het ? '<div style="font-size:12px;color:var(--mute);margin-top:6px">Heterogeneity is reported, not removed: check that the robust methods agree, then find the variants that drive it and rerun without them as a sensitivity analysis.</div><button type="button" data-a="to_outliers" style="margin-top:8px;height:32px;padding:0 12px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">Find the outlying variants</button>' : ''), '', het ? 'var(--warn)' : '') + steigerTile(pay, tile, big) + looTile(pay, tile) + '</div>';
  const rp = pay.replay, rpOK = rp && rp.status === 'identical';
  const R = [['Scripts that reproduce the run', 'READY', 1], ['Analysis data tables (CSV)', 'READY', 1], ['Replay check', rpOK ? 'IDENTICAL' : (rp ? 'REVIEW' : 'NOT RUN'), rpOK ? 1 : 0], ['Methods text', 'READY', 1], ['Figure legends filled with your numbers', 'READY', 1], ['Limitations paragraph', 'READY', 1], ['Pre-registration plan', S.prereg ? 'FOR YOU' : 'OFF', 0], ['Data availability statement', 'READY', 1]];
  const ready = R.map((k) => '<div style="display:flex;align-items:center;gap:12px;padding:12px 14px;border-radius:12px;background:var(--panel2)"><span style="flex:none;width:8px;height:8px;border-radius:50%;background:' + (k[2] ? 'var(--accent)' : 'var(--warn)') + '"></span><span style="flex-grow:1">' + k[0] + '</span><span class="mono" style="font-size:11px;color:' + (k[2] ? 'var(--accent)' : 'var(--warn)') + '">' + k[1] + '</span></div>').join('');
  const nav = S.pairs.length > 1 ? '<div style="display:flex;flex-wrap:wrap;gap:8px">' + S.pairs.map((p, i) => '<button type="button" data-a="rpair" data-v="' + i + '" style="padding:6px 14px;border-radius:999px;font-size:13px;font-weight:550;color:' + (i === S.rp ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (i === S.rp ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (i === S.rp ? 'var(--accent)' : 'var(--line)') + '">Pair ' + (i + 1) + '</button>').join('') + '</div>' : '';
  const sentence = iv ? 'The ' + (iv.method === 'ivw_mre' ? 'IVW' : esc(MSHORT(iv.method)).toLowerCase()) + ' estimate is ' + fx(iv.estimate, 3) + ' (' + (Math.round(iv.ci_level * 1000) / 10) + '% CI ' + CI(iv.ci_lower, iv.ci_upper, 3) + ') ' + (lor ? 'log odds of ' + esc(pair.outName) + ' ' + perUnit(pair.ex) + ' of ' + esc(pair.exName) + ' (odds ratio ' + fx(Math.exp(iv.estimate), 2) + ')' : esc(outUnitsTxt(pair.outName, pair.out)) + ' ' + perUnit(pair.ex) + ' of ' + esc(pair.exName)) + '; ' + agreeText(nullIv, same, ce.length) + '.' : '';   // Round 117 (I-53): the same judgement as the Method agreement card
  const main = '<header style="min-width:0">' + eyebrow('STEP 6 OF 7 · RESULTS · PAIR ' + (S.rp + 1) + ' OF ' + S.pairs.length) + h1pair(pair.exName, pair.outName) + '<div style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:660px">' + sub(sentence) + '</div>' + '<div style="display:flex;flex-wrap:wrap;gap:10px">' + ghost('Review instruments', 'to_outliers') + ghost('Open in RStudio', 'open_rstudio', pair.folder) + cta('Export publication package', 'to_export', '', 'height:44px;padding:0 20px') + '</div></div></header>' + nav + dataNote(pay, pair) + earlierNote(pay) + cmpBanner(pay, pair) + cmpPanel(pair) + tiles + adviceBlock(pay) + hetOptions(pay, 'uni') + dirSection(pair, pay) + fullGwasSections(pair) +
    '<div style="display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start"><section style="flex:1 1 620px;min-width:0;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:16px"><h2 style="margin:0;font-size:16px;font-weight:600">Forest plot across methods</h2><span class="mono" style="font-size:11px;color:var(--mute)">' + ((causal(pay)[0] || {}).scale === 'log_or' ? 'log odds ratio ' + perUnit(pair.ex) + ' (OR = exp), linear scale' : 'beta ' + perUnit(pair.ex) + ', linear scale') + '</span></div>' + forest(pay) + '</section>' +
    '<section style="flex:1 1 440px;min-width:0;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:16px"><h2 style="margin:0;font-size:16px;font-weight:600">Scatter plot with fitted lines</h2><span class="mono" style="font-size:11px;color:var(--mute)">one line per method</span></div>' + scatter(pay) + '<div style="display:flex;flex-wrap:wrap;gap:16px;margin-top:14px;font-size:12px;color:var(--mute)">' + ce.filter((e) => e.method !== 'radegger').map((e) => e.method === 'ivw_mre' ? '<span style="display:flex;align-items:center;gap:6px"><span style="width:16px;height:3px;background:var(--accent)"></span>IVW</span>' : '<span style="display:flex;align-items:center;gap:6px"><span style="width:16px;height:0;border-top:3px ' + (e.method === 'egger' ? 'dashed' : 'dotted') + ' ' + MCOL[e.method] + '"></span>' + esc(MSHORT(e.method)) + '</span>').join('') + '<span>x: SNP effect on exposure · y: SNP effect on outcome, oriented to a positive exposure effect</span></div></section></div>' +
    methodResults(pay) + figsSection(pair) +   // Round 110a: More figures on Results (was on Review instruments)
    '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:16px"><h2 style="margin:0;font-size:16px;font-weight:600">Publication readiness</h2><span class="mono" style="font-size:12px;color:var(--mute)">STROBE-MR checklist: built with the package (Publish)</span></div><div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(260px,1fr));gap:12px">' + ready + '</div></section>' + DEMO_NOTE;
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
  const on = DETECTORS.filter((d) => { const i = detInfo(pay, d[0]); return i && i.n > 0; }); S.detOn = S.detOn || {};
  const use = on.filter((d) => S.detOn[d[0]] !== false), cnt = {};
  use.forEach((d) => detInfo(pay, d[0]).ids.forEach((x) => { if (S.inst && !S.inst.some((r) => r.id === x)) return; (cnt[x] = cnt[x] || []).push(d[1]); }));
  return { on: on, use: use, cnt: cnt };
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
function detAgree(pay) {
  const A = detAgreeSets(pay); if (A.on.length < 2) return detMissing(A.on.length);   // Round 91: say why there is nothing to combine, and offer the other detectors
  const ids = Object.keys(A.cnt).sort((a, b) => A.cnt[b].length - A.cnt[a].length || a.localeCompare(b)), k = A.use.length;
  const chip = (d) => { const on = S.detOn[d[0]] !== false; return '<button type="button" role="checkbox" aria-checked="' + on + '" data-a="det_on" data-v="' + d[0] + '" style="height:30px;padding:0 10px;border-radius:999px;border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + ';background:' + (on ? 'var(--panel)' : 'transparent') + ';color:var(--text);font-size:12px;font-weight:550">' + (on ? '✓ ' : '') + esc(d[1]) + '</button>'; };
  const lev = []; for (let j = 1; j <= k; j++) { const n = ids.filter((x) => A.cnt[x].length >= j).length; lev.push('<div style="display:flex;align-items:center;gap:10px;font-size:12px"><span style="flex:1;min-width:0">' + (j === 1 ? 'Flagged by any of the ticked' : j === k ? 'Flagged by all ' + k + ' ticked' : 'Flagged by ' + j + ' or more') + '</span><span class="mono" style="color:var(--mute)">' + n + '</span>' +
    (n ? '<button type="button" data-a="sel_agree" data-v="' + j + '" style="height:30px;padding:0 10px;border-radius:9px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">Select ' + n + '</button>' : '<span style="width:64px"></span>') + '</div>'); }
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
  if (st && st.st === 'locked') return 'Cannot run for this pair: ' + st.why;
  return 'Not run: this pair was run before the detectors ran by default. Add them and run again.'; }
function detRow(pay, d) {
  const inf = detInfo(pay, d[0]), inSet = inf ? inf.ids.filter((x) => S.inst && S.inst.some((r) => r.id === x)) : [];
  const line = !inf ? detWhy(pay, d[0]) : (inf.n === 0 ? 'No variants flagged.' : 'Flagged ' + inf.n + ': ' + inf.ids.slice(0, 6).map(esc).join(', ') + (inf.ids.length > 6 ? ' and ' + (inf.ids.length - 6) + ' more' : '') + '.') +
    (inf && inf.g ? ' Global test P ' + (inf.g.note && inf.g.note !== 'NA' ? 'below ' : '= ') + fp(inf.g.p) + '.' : '') + (inf && inf.q ? ' Q ' + fx(inf.q.value, 1) + ', P ' + fp(inf.q.p) + '.' : '') + (inf && inf.dist && inf.dist.p != null && inf.n > 0 ? ' Distortion test P ' + fp(inf.dist.p) + '.' : '') + (inf && inf.q && inf.n > 0 && inf.q.p >= 0.05 ? ' The overall Q is not significant and the level applies per variant, so these flags may be chance.' : '');
  return '<div style="display:grid;grid-template-columns:8px minmax(0,1fr);column-gap:12px;row-gap:8px;align-items:start;padding:10px 12px;border-radius:10px;background:var(--panel2)"><span style="margin-top:6px;width:8px;height:8px;border-radius:50%;box-sizing:border-box;background:' + (inf ? (inf.n ? 'var(--warn)' : 'var(--accent)') : 'transparent') + ';border:1.5px solid ' + (inf ? 'transparent' : 'var(--mute)') + '"></span><span style="min-width:0"><span style="display:block;font-weight:550;font-size:13px">' + d[1] + '</span><span style="display:block;font-size:11px;color:var(--mute)">' + line + '</span></span>' +
    (inf && inSet.length ? '<button type="button" data-a="sel_flag" data-v="' + d[0] + '" style="grid-column:2;justify-self:start;height:32px;padding:0 12px;border-radius:9px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">Select ' + inSet.length + '</button>' : '<span class="mono" style="grid-column:2;white-space:nowrap;font-size:11px;color:var(--mute)">' + (inf ? 'NONE' : 'NOT RUN') + '</span>') + '</div>';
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
function drawPly() {
  if (!window.Plotly) return;
  document.querySelectorAll('[data-ply-f]').forEach((el) => { const F = (S.figs || {})[el.getAttribute('data-ply-f')], x = F && F.inter && F.inter[Number(el.getAttribute('data-ply-i'))]; if (!x) return;
    try { const j = JSON.parse([].concat(x.json).join('')); window.Plotly.newPlot(el, j.data || [], plyLayout(j.layout), { responsive: true, displaylogo: false }); el._plyHome = { x: el._fullLayout.xaxis.range.slice(), y: el._fullLayout.yaxis.range.slice() }; el.addEventListener('wheel', plyPinch, { passive: false }); ['gesturestart', 'gesturechange', 'gestureend'].forEach((t) => el.addEventListener(t, plyGesture, { passive: false })); } catch (e) { el.textContent = 'The interactive figure could not be drawn: ' + e.message; } });
}
// Round 110a: a touchpad pinch zooms the plot around the pointer (macOS sends a pinch as a wheel event with ctrlKey); a two-finger scroll
// still scrolls the page (plotly's scrollZoom would take every scroll over the plot). Dragging a box still zooms; double-click resets.
// WebKit (the app's window on macOS, Safari) reports a pinch as gesturestart / gesturechange with e.scale (1 at the start), not as a
// wheel event: each change zooms by the ratio to the previous scale, around the pointer.
// Round 110a: the package's axis titles are long and large (18.6 px; the multivariable y title was cut off at the top): at most 14 px, a long
// y title on two lines, and room for it on the left.
function plyLayout(lay) {
  const L = Object.assign({}, lay || {}, { autosize: true });
  ['xaxis', 'yaxis'].forEach((a) => { const ax = L[a]; if (!ax || !ax.title) return; const t = typeof ax.title === 'string' ? { text: ax.title } : Object.assign({}, ax.title);
    t.font = Object.assign({}, t.font || {}, { size: Math.min(14, (t.font && t.font.size) || 14) });
    if (a === 'yaxis' && t.text && t.text.length > 38 && t.text.indexOf('<br>') < 0) { const k = t.text.lastIndexOf(' ', Math.ceil(t.text.length / 2)); if (k > 0) t.text = t.text.slice(0, k) + '<br>' + t.text.slice(k + 1); }
    L[a] = Object.assign({}, ax, { title: t }); });
  L.margin = Object.assign({}, L.margin || {}, { l: Math.max((L.margin && L.margin.l) || 0, 84) }); return L;
}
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
function figsSection(pair) {
  if (!pair || !pair.folder) return ''; const F = (S.figs || {})[pair.folder];   // Round 110: a multivariable pair too
  const body = !F ? '' : F.busy ? '<div style="font-size:12px;color:var(--mute)">Drawing the figures' + String.fromCharCode(8230) + '</div>' : F.msg ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(F.msg) + '</div>' :
    (F.figs || []).map((f) => '<figure data-fig="' + esc(f.key) + '" style="margin:0;display:flex;flex-direction:column;gap:6px"><div style="background:#fff;border-radius:10px;padding:6px;overflow-x:auto">' + (f.svg || '').replace(/^<\?xml[^>]*\?>\s*/, '').replace(/ id="/g, ' id="' + esc(f.key) + '-').replace(/url\(#/g, 'url(#' + esc(f.key) + '-').replace(/href="#/g, 'href="#' + esc(f.key) + '-') + '</div><figcaption style="font-size:12px;color:var(--mute)">' + esc(f.caption) + '</figcaption></figure>').join('') +
    (F.inter || []).map((f, i) => '<figure data-fig="' + esc(f.key) + '" style="margin:0;display:flex;flex-direction:column;gap:6px"><div data-ply-f="' + esc(pair.folder) + '" data-ply-i="' + i + '" style="background:#fff;border-radius:10px;padding:6px;min-height:440px"></div><figcaption style="font-size:12px;color:var(--mute)">' + esc(f.caption) + '</figcaption></figure>').join('');   // Round 110: interactive mr_plot (plotly)
  const what = pair.mv ? 'The multivariable scatter plot of MendelianRandomization (outcome associations against the fitted values of MVMR-IVW), each variant\'s contribution to Cochran\'s Q and, when RMVMR is installed, the radial MVMR plots without and with correction, as in the publication package, and the interactive scatter plot.' : 'Forest, funnel and scatter plots of MendelianRandomization, the mode estimates, the MR-Egger and SIMEX plots and Figures 5 to 8 of mendelianrandomization, as in the publication package, and the interactive scatter plot.';
  return '<div style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:12px"><div style="font-weight:600">More figures</div><div style="font-size:12px;color:var(--mute)">' + what + '</div>' +
    (F && F.figs ? '' : '<div><button type="button" data-a="pair_figs" ' + (F && F.busy ? 'disabled' : '') + ' style="height:34px;padding:0 12px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">Show the figures</button></div>') + body + '</div>';
}
function harmSection(pair) {
  const l = pair.ledger; if (!l || l.mv || !l.harmonise_action) return ''; const cur = Number(l.harmonise_action), done = sensFor(pair.folder).filter((x) => /^harm[123]$/.test(x.kind || '')).map((x) => x.action);
  const btn = (a) => '<button type="button" data-a="run_harm" data-v="' + a + '" ' + (S.sensBusy ? 'disabled' : '') + ' style="height:34px;padding:0 12px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">' + (S.sensBusy === 'harm' + a ? 'Running…' : done.indexOf(a) >= 0 ? 'Run action ' + a + ' again' : 'Run with action ' + a) + '</button>';
  return '<div style="box-sizing:border-box;padding:18px 20px;border-radius:16px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:8px"><div style="font-weight:600">Harmonisation action</div><div style="font-size:12px;color:var(--mute)">This pair used action ' + cur + ' (' + HARM_TXT[cur] + '): ' + l.flipped + ' flipped, ' + l.dropped_palindromic + ' palindromic dropped, ' + l.kept + ' kept. Each other action you run is analysed as its own labelled pair and will be compared below; the primary analysis stays as it is.</div><div style="display:flex;gap:8px;flex-wrap:wrap">' + [1, 2, 3].filter((a) => a !== cur).map(btn).join('') + '</div>' + sensBox(['harm1', 'harm2', 'harm3']) + '</div>';
}
function tiesSection(pair) {
  const t = pair.ledger && pair.ledger.ties, txt = tiesText(t); if (!txt) return '';
  const can = !t.server && t.regions > 0, done = sensFor(pair.folder).some((x) => x.kind === 'ties');
  const list = can ? '<div style="font-size:12px;color:var(--mute);display:flex;flex-direction:column;gap:4px;margin-top:4px"><span>Left out by the sensitivity analysis: <span class="mono" style="color:var(--text)">' + esc([].concat(t.out || []).join(', ')) + '</span></span><span>Added by the sensitivity analysis: <span class="mono" style="color:var(--text)">' + esc([].concat(t['in'] || []).join(', ')) + '</span></span></div>' : '';
  const btn = can ? '<button type="button" class="cta" data-a="run_ties" ' + (S.sensBusy ? 'disabled' : '') + ' style="height:40px;padding:0 16px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:13px;opacity:' + (S.sensBusy ? .5 : 1) + '">' + (S.sensBusy === 'ties' ? 'Running…' : (done ? 'Run again with the strongest variant' : 'Run with the strongest variant')) + '</button>' : '';
  const tag = t.server ? 'NOT CHECKED' : can ? 'TIES: ' + [].concat(t.out || []).length + ' OUT, ' + [].concat(t['in'] || []).length + ' IN' : 'TIES CHANGED NOTHING';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (can ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Tied P values</h2><span class="mono" style="font-size:11px;color:' + (can ? 'var(--warn)' : 'var(--mute)') + '">' + tag + '</span></div><div style="color:var(--mute);font-size:13px">' + esc(txt) + (t.server && t.tied > 0 ? ' To check, download the exposure again with clumping on this computer.' : '') + (can ? ' Your primary results stay as they are.' : '') + '</div>' + list + (btn ? '<div>' + btn + '</div>' : '') + sensBox(['ties']) + '</section>';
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
  const btn = ids.length ? '<button type="button" class="cta" data-a="run_eaf" ' + (can && !S.sensBusy ? '' : 'disabled') + ' style="height:40px;padding:0 16px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:13px;opacity:' + (can && !S.sensBusy ? 1 : .5) + '">' + (S.sensBusy === 'eaf' ? 'Running…' : (done ? 'Run again without the flagged variants' : 'Run without the ' + ids.length + ' flagged variant' + (ids.length === 1 ? '' : 's'))) + '</button>' : '';
  const list = ids.length ? '<div style="font-size:12px;color:var(--mute)">Flagged: <span class="mono" style="color:var(--text)">' + esc(ids.join(', ')) + '</span></div>' : '';
  const tag = !ran ? 'NOT CHECKED' : ids.length ? ids.length + ' FLAGGED' : 'NONE FLAGGED';
  return '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (ids.length ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-direction:column;gap:12px"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px"><h2 style="margin:0;font-size:16px;font-weight:600">Allele frequencies against the reference panel</h2><span class="mono" style="font-size:11px;color:' + (ids.length ? 'var(--warn)' : 'var(--mute)') + '">' + tag + '</span></div><div style="color:var(--mute);font-size:13px">' + esc(txt) + '</div>' + list + (btn ? '<div>' + btn + '</div>' : '') + sensBox(['eaf']) + '</section>';
}
// Round 42: the outlier module (FR-90 to FR-103). Every eligible set is analysed as its own labelled pair; a rule fixed in advance
// suggests one set and the analyst confirms or changes it (FR-102). The primary analysis never changes (FR-100).
function outlierSection(pair, pay) {
  const R = S.outl[pair.folder], dg = (m, n) => (pay.diagnostics || []).find((d) => d.method === m && d.name === n);
  const it = (pay.estimates || []).find((e) => e.method === 'egger' && e.estimand === 'pleiotropy_intercept'), q = dg('ivw_mre', 'cochran_q'), g = dg('presso', 'presso_global_test');
  const sigs = [["Cochran's Q", q], ['MR-Egger intercept', it], ['MR-PRESSO global test', g]], on = sigs.filter((x) => x[1] && x[1].p != null && x[1].p < 0.05);
  const sigTxt = sigs.map((x) => x[0] + ' ' + (x[1] && x[1].p != null ? 'P ' + fp(x[1].p) : 'not run')).join(' · ');
  const ran = DETECTORS.some((d) => detInfo(pay, d[0])), busy = S.outBusy;
  const btn = '<button type="button" class="cta" data-a="run_outliers" ' + (ran && !busy ? '' : 'disabled') + ' style="height:40px;padding:0 16px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:13px;opacity:' + (ran && !busy ? 1 : .5) + '">' + (busy ? 'Running…' : R ? 'Run the outlier analysis again' : on.length ? 'Run the outlier analysis' : 'Run it anyway') + '</button>';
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
    body = '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:12px;min-width:720px;width:100%"><thead><tr style="color:var(--mute);text-align:left">' + th('Set') + th('Removed' + KEY('variants'), 1) + th("Cochran's Q" + KEY('Q (P)'), 1) + th('I²' + KEY('% heterogeneity'), 1) + th('Excess reduction' + KEY('fall in Q'), 1) + th('Strength' + KEY('mean F · I²GX'), 1) + th('MR-Egger intercept' + KEY('P'), 1) + th('MR-PRESSO global test' + KEY('P'), 1) + th('IVW, shown only' + KEY('β (95% CI)'), 1) + oMs.map((m) => th(esc(MSHORT(m.id)) + KEY('shown only'), 1)).join('') + th('') + '</tr></thead><tbody>' + rows + '</tbody></table></div>' +
      '<div style="font-size:13px;display:flex;flex-direction:column;gap:6px"><span><span style="font-weight:550">Rule\'s choice: ' + esc(selLab) + '.</span> ' + esc(R.reason) + '</span>' + (R.chosen !== R.selected ? '<span style="color:var(--warn)">You adopted ' + esc(chLab) + ' instead. The report states both.</span>' : '') +
      (R.review === 'awaiting review' ? '<span><button type="button" data-a="out_choose" data-v="' + esc(R.selected) + '" ' + (busy ? 'disabled' : '') + ' style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600;font-size:12px">Confirm the rule\'s choice</button></span>' : '') + '</div>' +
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
  const btn = '<button type="button" data-a="out_lookup" ' + (busy ? 'disabled' : '') + ' style="height:34px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:12px">' + (busy ? 'Looking up…' : L ? 'Look up again' : 'Look up genes and other traits') + '</button>';
  const intro = '<div style="font-size:12px;color:var(--mute)">Sends only the rsIDs of the ' + flagged.length + ' flagged variant' + (flagged.length === 1 ? '' : 's') + ' to Ensembl (nearest gene, GRCh37) and to OpenGWAS (associations with other traits at P below 5e-8, with your token). A variant associated with many traits related to the exposure may act through the exposure (vertical pleiotropy), and removing it can distort the estimate; one associated with unrelated traits is more likely horizontally pleiotropic. MR Studio does not decide this: you judge.</div>';
  let tab = '';
  if (L) {
    const rows = (L.rows || []).map((r) => '<tr style="border-top:1px solid var(--line)"><td class="mono" style="padding:6px 10px 6px 0;white-space:nowrap">' + esc(r.variant_id) + '</td><td style="padding:6px 10px 6px 0">' + esc(r.nearest_gene || '') + '</td><td class="mono" style="padding:6px 10px 6px 0;text-align:right">' + (r.n_other_traits == null ? '' : r.n_other_traits) + '</td><td style="padding:6px 0;font-size:11px;color:var(--mute)">' + esc(r.top_other_traits || '') + '</td></tr>').join('');
    tab = '<div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:12px;width:100%"><thead><tr style="color:var(--mute);text-align:left"><th style="padding:6px 10px 6px 0;font-weight:500">Variant</th><th style="padding:6px 10px 6px 0;font-weight:500">Nearest gene</th><th style="padding:6px 10px 6px 0;font-weight:500;text-align:right">Other traits</th><th style="padding:6px 0;font-weight:500">Strongest associations</th></tr></thead><tbody>' + rows + '</tbody></table></div>' +
      '<div style="font-size:11px;color:var(--mute)">Looked up on ' + esc(L.date) + '. ' + (L.notes || []).map(esc).join(' ') + ((L.skipped || []).length ? ' ' + L.skipped.length + ' flagged variant(s) have no rsID and were not looked up.' : '') + '</div>';
  }
  return '<div style="box-sizing:border-box;padding:16px;border-radius:14px;background:var(--panel2);display:flex;flex-direction:column;gap:10px"><div style="font-weight:550;font-size:13px">Which kind of pleiotropy?</div>' + intro + tab + '<div>' + btn + '</div></div>';
}
// Round 113: a sensitivity analysis shows its progress where its button is, and its result there when it is done (only the
// pressed button says Running; the others are only disabled)
const SENS_NAME = { ties: 'with the strongest variant at tied P values', harm1: 'with harmonisation action 1', harm2: 'with harmonisation action 2', harm3: 'with harmonisation action 3', eaf: 'without the allele-frequency flags', sens: 'without the chosen variants' };
function sensBox(kinds) {
  if (kinds.indexOf(S.sensBusy) >= 0) return '<div style="margin-top:8px">' + vLive('Running the analysis ' + (SENS_NAME[S.sensBusy] || '') + '.', 'When the run finishes, its row will be added to the Comparison table below. You can leave this screen; the work continues.', false, 'sens') + '</div>';
  // Round 114: each card keeps the last result of each of its runs, for the pair on screen, so starting another run does not hide it
  const P0 = (curPair() || {}).folder || '', LS = S.sensLast || {}, got = kinds.map((k) => LS[k + '|' + P0]).filter(Boolean);
  return got.map(sensDone).join('');
}
function sensDone(R) {
  const pay = R.folder && S.payloads[R.folder], iv = (q) => q && causal(q).find((e) => e.method === 'ivw_mre'), a = iv(pay), b = iv(curPay());
  const ci = (e) => fx(Number(e.estimate), 3) + ' (' + fx(Number(e.ci_lower), 3) + ' to ' + fx(Number(e.ci_upper), 3) + ')', fl = [].concat((pay && pay.failed) || []);
  const txt = !R.ok ? R.msg : 'Done: ' + (R.label || 'the sensitivity analysis') + '. ' + (a ? 'IVW ' + ci(a) + (a.n_ivs_used != null ? ' with ' + a.n_ivs_used + ' instruments' : '') + (b ? ', against ' + ci(b) + ' in the primary analysis' : '') + '. ' : '') +
    'Its row is in the Comparison table below, beside the primary analysis.' + (R.kind === 'ties' ? ' The outlier detectors (MR-PRESSO, radial IVW and radial MR-Egger) are not repeated in this run: they are what suggests a sensitivity analysis.' : '') + (fl.length ? ' Did not finish: ' + fl.map((f) => (f.method_name || f.method) + ' (' + (f.reason || 'it stopped with an error') + ')').join('; ') + '.' : '');
  return '<div role="status" style="margin-top:8px;padding:12px 14px;border-radius:12px;border:1px solid ' + (R.ok ? 'var(--accent)' : 'var(--warn)') + ';font-size:13px;line-height:1.5">' + esc(txt) + '</div>';
}
function sensFor(folder) { return S.sens.filter((x) => x.parent === folder); }
// Round 118 (I-71, I-73, I-74): each set shows the MR-Egger intercept and Cochran's Q with its df, names why variants were left out
// (the rsIDs on hover) and opens to every method's estimate for that set, as on Results
function sumRow(label, pay, note, ids) {
  const iv = causal(pay).find((e) => e.method === 'ivw_mre'), eg = causal(pay).find((e) => e.method === 'egger'), q = (pay.diagnostics || []).find((d) => d.method === 'ivw_mre' && d.name === 'cochran_q');
  const it = (pay.estimates || []).find((e) => e.method === 'egger' && e.estimand === 'pleiotropy_intercept');
  const cell = (e) => e ? '<span class="mono">' + fx(e.estimate, 3) + '</span> <span class="mono" style="color:var(--mute)">(' + CI(e.ci_lower, e.ci_upper, 3) + ')</span>' : '<span style="color:var(--mute)">not run</span>';
  const n = iv ? iv.n_ivs_used : '', open = (S.cmpOpen || {})[pay.folder], all = causal(pay), td = 'padding:10px 12px 10px 0;vertical-align:top';
  const more = all.length > 2 ? '<button type="button" data-a="cmp_open" data-v="' + esc(pay.folder) + '" aria-expanded="' + !!open + '" style="margin-top:4px;padding:0;border:0;background:transparent;color:var(--accent);font-size:11px;text-decoration:underline">' + (open ? 'Hide' : 'All ' + all.length + ' methods') + '</button>' : '';
  const row = '<tr style="border-top:1px solid var(--line)"><td style="' + td + '"' + (ids && ids.length ? ' title="' + esc([].concat(ids).join(', ')) + '"' : '') + '>' + label + (note ? '<div style="font-size:11px;color:var(--mute)">' + note + '</div>' : '') + more + '</td><td class="mono" style="' + td + '">' + n + '</td><td style="' + td + '">' + cell(iv) + '</td><td style="' + td + '">' + cell(eg) + '</td><td style="' + td + '">' + (it ? cell(it) + '<div class="mono" style="font-size:11px;color:var(--mute)">P ' + fp(it.p) + '</div>' : '<span style="color:var(--mute)">not run</span>') + '</td><td class="mono" style="padding:10px 0;vertical-align:top">' + (q ? fx(q.value, 1) + (q.df != null && q.df !== 'NA' ? ' on ' + q.df + ' df' : '') + '<div style="font-size:11px;color:var(--mute)">P ' + fp(q.p) + '</div>' : '') + '</td></tr>';
  if (!open) return row;
  return row + '<tr><td colspan="6" style="padding:0 0 12px"><div style="display:flex;flex-direction:column;gap:4px;padding:10px 12px;border-radius:10px;background:var(--panel2);font-size:12px">' + (ids && ids.length ? '<div style="color:var(--mute)">Left out: <span class="mono">' + [].concat(ids).map(esc).join(', ') + '</span></div>' : '') + all.map((e) => '<div style="display:flex;gap:12px"><span style="flex:none;width:170px">' + esc(MSHORT(e.method)) + '</span><span class="mono">' + LB('β') + fx(e.estimate, 3) + ' (' + CI(e.ci_lower, e.ci_upper, 3) + '), P ' + fpr(e.p, e.p_resolution) + ', ' + e.n_ivs_used + ' variants</span></div>').join('') + '</div></td></tr>';
}
function vOutliers() {
  const pair = curPair(), pay = curPay(); if (!pair || !pay) return vResults();
  const rows = S.inst ? S.inst.slice().sort((a, b) => b.share - a.share) : [], top = rows[0];
  const q = (pay.diagnostics || []).find((d) => d.method === 'ivw_mre' && d.name === 'cochran_q'), het = q && q.p < 0.05;
  const remain = rows.length - S.sel.length, can = S.sel.length > 0 && remain >= 2 && !S.sensBusy;
  const maxShare = top ? top.share : 1;
  const body = rows.map((r) => { const on = S.sel.indexOf(r.id) >= 0;
    return '<button type="button" class="row" data-a="sel_var" data-v="' + esc(r.id) + '" aria-pressed="' + on + '" style="display:flex;align-items:center;gap:12px;width:100%;box-sizing:border-box;padding:8px 12px;border-radius:10px;color:var(--text);font-size:13px;background:' + (on ? 'var(--panel2)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'transparent') + '"><span style="flex:none;width:18px;height:18px;border-radius:5px;display:flex;align-items:center;justify-content:center;box-sizing:border-box;color:var(--accentInk);background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1.5px solid ' + (on ? 'var(--accent)' : 'var(--mute)') + '">' + (on ? svg(IC.tick, 11, 3.5) : '') + '</span><span class="mono" style="flex:1 1 130px;min-width:0;text-align:left;overflow:hidden;text-overflow:ellipsis">' + esc(r.id) + '</span><span class="mono" style="flex:0 0 64px;text-align:right">' + fcol(r.bx) + '</span><span class="mono" style="flex:0 0 64px;text-align:right">' + fcol(r.by) + '</span><span class="mono" style="flex:0 0 64px;text-align:right">' + fcol(r.ratio) + '</span><span style="flex:0 0 110px;display:flex;align-items:center;gap:8px"><span style="flex-grow:1;height:6px;border-radius:3px;background:var(--line)"><span style="display:block;height:6px;border-radius:3px;background:var(--accent);width:' + Math.round(r.share / maxShare * 100) + '%"></span></span><span class="mono" style="flex:0 0 38px;text-align:right;font-size:11px;color:var(--mute)">' + (r.share * 100).toFixed(1) + '%</span></span><span class="mono" style="flex:0 0 46px;text-align:right;color:' + (r.f < 10 ? 'var(--warn)' : 'var(--mute)') + '">' + r.f.toFixed(0) + '</span></button>'; }).join('');
  const hdr = '<div style="display:flex;align-items:center;gap:12px;padding:0 12px 8px;font-size:11px;color:var(--mute)"><span style="flex:none;width:18px"></span><span style="flex:1 1 130px">Variant</span><span style="flex:0 0 64px;text-align:right">Exposure β</span><span style="flex:0 0 64px;text-align:right">Outcome β</span><span style="flex:0 0 64px;text-align:right">Ratio</span><span style="flex:0 0 110px">Share of weight</span><span style="flex:0 0 46px;text-align:right">F</span></div>';
  const cmpRows = sumRow('All instruments', pay, 'Primary analysis, unchanged') + sensFor(pair.folder).map((x) => !S.payloads[x.folder] ? '' : /^harm[123]$/.test(x.kind || '') ? sumRow('Harmonisation action ' + x.action, S.payloads[x.folder], 'Sensitivity analysis, ' + ((x.counts || {}).dropped_palindromic || 0) + ' palindromic dropped, ' + ((x.counts || {}).flipped || 0) + ' flipped, ' + x.kept + ' kept') : x.kind === 'ties' ? sumRow('Ties: strongest variant kept', S.payloads[x.folder], 'Sensitivity analysis, ' + [].concat((x.swaps || {}).out || []).length + ' out and ' + [].concat((x.swaps || {})['in'] || []).length + ' in, ' + x.kept + ' kept') : sumRow(x.kind === 'eaf' ? 'Without the allele-frequency flags' : x.kind === 'outlier' ? 'After outlier removal: ' + esc([].concat(x.sets || []).join(', ')) : 'Without ' + x.remove.length + ' variant' + (x.remove.length === 1 ? '' : 's') + (x.why ? ' ' + esc(x.why) : ''), S.payloads[x.folder], 'Sensitivity analysis, ' + x.remove.length + ' out, ' + x.kept + ' kept', x.remove)).join('');
  const tieSec = tiesSection(pair) + harmSection(pair) + eafSection(pair) + outlierSection(pair, pay);
  const det = DETECTORS.map((d) => detRow(pay, d)).join('');
  const main = '<header style="display:flex;flex-wrap:wrap;gap:16px;align-items:flex-end;justify-content:space-between"><div style="max-width:680px">' + eyebrow('STEP 6 OF 7 · RESULTS · INSTRUMENT REVIEW') + h1('Which instruments drive the result?') + sub('Look at how much each instrument contributes. You can leave some out and run the analysis again as a labelled sensitivity analysis. Your primary results stay as they are.') + '</div>' + ghost('Back to results', 'back_results') + '</header>' + earlierNote(curPay()) +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 560px;min-width:0;display:flex;flex-direction:column;gap:20px">' +
    '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid ' + (het ? 'var(--warn)' : 'var(--line)') + ';display:flex;flex-wrap:wrap;gap:16px;align-items:center"><span class="mono" style="font-size:11px;color:' + (het ? 'var(--warn)' : 'var(--accent)') + '">' + (het ? 'HETEROGENEITY PRESENT' : 'NO HETEROGENEITY SIGNAL') + '</span><span style="flex:1 1 320px;color:var(--mute)">' + (q ? 'Cochran Q P ' + pEq(q.p) + '. ' : '') + (het ? 'This is a signal worth looking into, not a reason to remove anything. Valid instruments can differ in their effects for real biological reasons.' : 'The instruments agree with each other about as well as chance allows. Leaving some out is optional.') + '</span></section>' +
    '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><div style="display:flex;flex-wrap:wrap;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:12px"><h2 style="margin:0;font-size:16px;font-weight:600">Instruments of this pair</h2><span class="mono" style="font-size:12px;color:var(--mute)">' + rows.length + ' variants, strongest first</span></div>' + (S.inst ? (top ? '<div style="font-size:13px;color:var(--mute);margin-bottom:12px">The strongest instrument carries <span class="mono" style="color:var(--text)">' + (top.share * 100).toFixed(1) + '%</span> of the total weight.</div>' : '') + hdr + '<div style="max-height:440px;overflow-y:auto;display:flex;flex-direction:column;gap:2px;border-top:1px solid var(--line);border-bottom:1px solid var(--line);padding:4px 0">' + body + '</div><div style="font-size:11px;color:var(--mute);margin-top:12px">Ratio is the outcome effect divided by the exposure effect. Share of weight is the first-order inverse-variance weight.</div>' : '<div style="color:var(--mute)">Loading the instruments…</div>') + '</section>' +
    tieSec + '<section style="box-sizing:border-box;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line)"><h2 style="margin:0 0 12px;font-size:16px;font-weight:600">Comparison</h2><div style="overflow-x:auto"><table style="border-collapse:collapse;font-size:13px;min-width:560px;width:100%"><thead><tr style="color:var(--mute);text-align:left"><th style="padding:0 12px 8px 0;font-weight:500">Set</th><th style="padding:0 12px 8px 0;font-weight:500">Variants' + KEY('instruments used') + '</th><th style="padding:0 12px 8px 0;font-weight:500">IVW' + KEY('β (95% CI)') + '</th><th style="padding:0 12px 8px 0;font-weight:500">MR-Egger' + KEY('β (95% CI)') + '</th><th style="padding:0 12px 8px 0;font-weight:500">MR-Egger intercept' + KEY('(95% CI), P') + '</th><th style="padding:0 0 8px;font-weight:500">Cochran\'s Q' + KEY('Q on df, P (IVW)') + '</th></tr></thead><tbody>' + cmpRows + '</tbody></table></div></section></div>' +
    '<aside style="flex:1 1 300px;max-width:380px;display:flex;flex-direction:column;gap:16px"><div style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:16px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Chosen to leave out</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + S.sel.length + '</span><span style="color:var(--mute)">of ' + rows.length + ' variants</span></div></div>' +
    '<div style="display:flex;flex-wrap:wrap;gap:8px"><button type="button" data-a="sel_top" style="height:38px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:13px">Pick the strongest</button><button type="button" data-a="sel_clear" style="height:38px;padding:0 14px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:13px">Clear</button></div>' +
    '<button type="button" class="cta" data-a="run_sens" ' + (can ? '' : 'disabled') + ' style="height:48px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px;opacity:' + (can ? 1 : .5) + '">' + (S.sensBusy === 'sens' ? 'Running…' : 'Run without these') + '</button><div style="font-size:12px;color:var(--mute)">' + (remain < 2 ? 'At least 2 instruments must remain.' : 'MR-Egger needs 3 or more remaining instruments; with fewer, only IVW is run.') + '</div>' + sensBox(['sens']) + '</div>' +
    '<div style="box-sizing:border-box;padding:20px;border-radius:16px;background:var(--panel2);border:1px solid var(--line);display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">Outlier detectors (they only suggest; you choose)</div>' + det + detAgree(pay) + '</div>' +
    '<div style="font-size:12px;color:var(--mute);padding:16px;border-radius:16px;background:var(--panel2);display:flex;flex-direction:column;gap:8px"><span style="color:var(--text);font-weight:550">Read before you remove anything</span><span>Removing variants that act through other pathways than the exposure (horizontal pleiotropy) can make results more reliable. Removing variants that act through the exposure pathway itself can distort the estimate. The app cannot tell which kind a variant is, so the choice is yours.</span><span>Leaving variants out after seeing the data is a sensitivity analysis. It does not replace the primary analysis, heterogeneity can reflect real biology, and removal can shift estimates. Report it as such.</span></div></aside></div>';
  return frame('study', 'results', main);
}
function widthMm() { const si = SZ.findIndex((z) => z[0] === S.size); const t = (S.pub && PUB[S.pub]) ? PUB[S.pub][si] : SZ[si][1]; const n = parseFloat(String(t)); return isFinite(n) ? n : 180; }
function vExport() {
  const items = EXPORT_ITEMS.map((d) => { const sel = S.xsel.indexOf(d[0]) >= 0, built = d[4];
    return '<button type="button" class="row" ' + (built ? '' : 'disabled') + ' data-a="xpick" data-v="' + d[0] + '" aria-pressed="' + sel + '" style="display:flex;align-items:center;gap:14px;width:100%;box-sizing:border-box;padding:16px;border-radius:14px;color:var(--text);opacity:' + (built ? 1 : .55) + ';background:' + (sel ? 'var(--panel2)' : 'var(--panel)') + ';border:1px solid ' + (sel ? 'var(--accent)' : 'var(--line)') + ';transition:border-color .15s"><span style="flex:none;width:20px;height:20px;border-radius:6px;display:flex;align-items:center;justify-content:center;box-sizing:border-box;color:var(--accentInk);background:' + (sel ? 'var(--accent)' : 'transparent') + ';border:1.5px solid ' + (sel ? 'var(--accent)' : 'var(--mute)') + '">' + (sel ? svg(IC.tick, 12, 3.5) : '') + '</span><span style="flex-grow:1;min-width:0;text-align:left"><span style="display:block;font-weight:550">' + d[1] + '</span><span style="display:block;font-size:12px;color:var(--mute);margin-top:2px">' + d[2] + '</span></span><span class="mono" style="flex:none;font-size:11px;color:var(--mute)">' + (built ? d[3] : 'NOT IN THIS VERSION') + '</span></button>'; }).join('');
  const sizes = SZ.map((z) => { const on = S.size === z[0]; return '<div class="opt"><button type="button" data-a="size" data-v="' + z[0] + '" style="padding:10px 18px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + z[0] + '</button><div class="tip" role="tooltip" style="' + z[5] + '"><div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:10px"><span style="font-weight:600;font-size:15px">' + z[0] + '</span><span class="mono" style="font-size:12px;color:var(--accent)">' + z[1] + '</span></div><div style="height:6px;border-radius:3px;background:var(--line);margin-bottom:14px"><div style="height:6px;border-radius:3px;background:var(--accent);width:' + z[2] + '%"></div></div><div style="font-size:12px;color:var(--mute);margin-bottom:2px">Best for</div><div style="font-size:13px;margin-bottom:10px">' + z[3] + '</div><div style="font-size:12px;color:var(--mute);margin-bottom:2px">Commonly used by</div><div style="font-size:13px;margin-bottom:10px">' + z[4] + '</div><div style="font-size:11px;color:var(--mute)">Typical widths. The app checks your journal\'s current author guidelines before export.</div></div></div>'; }).join('');
  const si = SZ.findIndex((z) => z[0] === S.size), cur = SZ[si];
  const canBuild = !S.pkgBusy && !badPairs().length && S.xsel.some((x) => (EXPORT_ITEMS.find((d) => d[0] === x) || [])[4]) && S.pairs.some((p) => p.folder);
  const sizeSel = S.pub && PUB[S.pub] ? S.pub + ': ' + cur[0] + ', ' + PUB[S.pub][si] : (S.pub === 'Other journal' ? 'Enter the width from your journal (in mm)' : cur[0] + ', ' + cur[1]);
  const pubs = Object.keys(PUB).concat(['Other journal']).map((n) => { const on = S.pub === n; return '<button type="button" data-a="pub" data-v="' + n + '" style="padding:8px 16px;border-radius:999px;font-size:13px;font-weight:550;color:' + (on ? 'var(--accentInk)' : 'var(--text)') + ';background:' + (on ? 'var(--accent)' : 'transparent') + ';border:1px solid ' + (on ? 'var(--accent)' : 'var(--line)') + '">' + n + '</button>'; }).join('');
  const chk = (a, b) => '<div style="display:flex;gap:10px;align-items:center"><span style="width:8px;height:8px;border-radius:50%;background:transparent;border:1.5px solid var(--mute);box-sizing:border-box"></span><span style="flex-grow:1">' + a + '</span><span class="mono" style="font-size:12px;color:var(--mute)">' + b + '</span></div>';
  const main = '<header style="max-width:680px">' + eyebrow('STEP 7 OF 7 · PUBLISH') + h1('Build your publication package') + sub('Everything a journal asks for, in one folder: the report, figures sized for your journal, tables, draft text and the files to reproduce the run.') + '</header>' + (() => { const ch = S.pairs.filter((p) => p.folder && S.payloads[p.folder] && S.payloads[p.folder].earlier); return ch.length ? '<div style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">METHODS CHANGED</span> ' + ch.map((p) => esc(p.exName + ' → ' + p.outName) + ' no longer has ' + esc(S.payloads[p.folder].earlier.names.join(', '))).join('; ') + '. The package describes the current runs only; Results offers to run the pair again with them.</div>' : ''; })() + (badPairs().length ? '<div role="alert" style="padding:12px 16px;border-radius:12px;border:1px solid var(--warn);font-size:13px"><span class="mono" style="font-size:11px;color:var(--warn)">NOT VALID</span> ' + badPairs().map((p) => esc(p.exName + ' → ' + p.outName)).join('; ') + ': the saved data fail the dataset checks, so the package cannot be built until the pair is run again with a checked dataset.</div>' : '') +
    '<div style="display:flex;flex-wrap:wrap;gap:24px;align-items:flex-start"><div style="flex:999 1 520px;min-width:0;display:flex;flex-direction:column;gap:24px"><section style="display:flex;flex-direction:column;gap:10px"><h2 style="margin:0 0 4px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">What to include</h2>' + items + '</section>' +
    '<section><h2 style="margin:0 0 12px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">Figure size for your journal</h2><div style="display:flex;flex-wrap:wrap;gap:8px">' + sizes + '</div><div style="margin-top:14px;font-size:12px;color:var(--mute)">Selected: <span class="mono" style="color:var(--text)">' + esc(sizeSel) + '</span>. Point at an option to see which journals it suits.</div><div style="margin-top:20px"><div style="font-size:12px;color:var(--mute);margin-bottom:10px">Or pick your publisher to use its exact width</div><div style="display:flex;flex-wrap:wrap;gap:8px">' + pubs + '</div><div style="margin-top:10px;font-size:11px;color:var(--mute)">' + (S.pub && PUB_SRC[S.pub] ? 'Widths from the ' + esc(PUB_SRC[S.pub]) + ', checked ' + PUB_CHECKED + '. Some journals of this publisher use other widths, so check your journal\'s author guidelines.' : 'Publisher widths come from each publisher\'s author guidelines. Some journals use other widths, so check your journal\'s guidelines.') + '</div></div></section></div>' +
    '<aside style="flex:1 1 300px;max-width:380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:20px"><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Package</div><div style="display:flex;align-items:baseline;gap:8px"><span class="mono" style="font-size:40px;font-weight:500;letter-spacing:-0.04em">' + S.xsel.length + '</span><span style="color:var(--mute)">items selected</span></div></div>' +
    '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="font-size:12px;color:var(--mute)">Automatic figure checks</div>' + chk('Figure width', widthMm() + ' mm') + chk('Fonts embedded', S.pkg && S.pkg.ok ? (S.pkg.fonts ? 'yes (Cairo PDF)' : 'no, standard PDF fonts') : 'not run') + chk('Smallest text', S.pkg && S.pkg.ok ? 'about 8 pt' : 'not run') + chk('Resolution', S.pkg && S.pkg.ok ? '300 dpi PNG, vector PDF and SVG' : 'not run') + '<div style="font-size:12px;color:var(--mute)">' + (S.pkg && S.pkg.ok ? 'Text size comes from the drawing settings. ' + (S.pkg.fonts ? 'Fonts are embedded in the PDF figures.' : 'Fonts are not embedded in the PDF figures: check your journal\'s rules.') : 'These are filled in when the package is built.') + '</div></div>' +
    (S.pkg && S.pkg.ok ? '<div role="status" style="padding:14px;border-radius:12px;background:var(--panel2);border:1px solid var(--accent);font-size:13px"><div class="mono" style="font-size:11px;color:var(--accent);margin-bottom:6px">PACKAGE BUILT</div><div>' + S.pkg.files.length + ' items in <span class="mono">05_publication/' + esc(S.pkg.folder) + '</span>.</div>' + (S.pkg.simulated ? '<div style="margin-top:8px;color:var(--warn)">Contains SIMULATED data: the files say so, and nothing here is a scientific finding.</div>' : '') + (S.pkg.notes.length ? '<div style="margin-top:8px;color:var(--mute)">' + S.pkg.notes.map(esc).join(' ') + '</div>' : '') + '</div>' : '') +
    (S.pkg && S.pkg.ok === false ? '<div role="alert" style="padding:14px;border-radius:12px;background:var(--panel2);border:1px solid var(--warn);color:var(--warn);font-size:13px">' + esc(S.pkg.msg) + '</div>' : '') +
    '<div style="font-size:12px;color:var(--mute);padding:12px;border-radius:12px;background:var(--panel2)">Everything is a draft for you to check: the numbers come from the saved results, and each text is assembled from the settings recorded in the scripts. A new package never overwrites an earlier one.</div>' +
    (S.pkg && S.pkg.ok ? cta('Show the package folder', 'open_package') : cta('Show study folder', 'folder')) + '<button type="button" class="cta" data-a="build_package" ' + (canBuild ? '' : 'disabled') + ' style="height:44px;border-radius:12px;border:1px solid ' + (canBuild ? 'var(--accent)' : 'var(--line)') + ';background:transparent;color:' + (canBuild ? 'var(--accent)' : 'var(--mute)') + ';font-weight:550;opacity:' + (canBuild ? 1 : .7) + '">' + (S.pkgBusy ? 'Building…' : 'Build package') + '</button></aside></div>' + (S.pkgBusy && S.lives.publish ? vLive('Building the publication package.', 'When it is done, press Show the package folder.', false, 'publish') : '') + DEMO_NOTE;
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
  const rows = have.map((p) => '<div style="display:flex;align-items:center;gap:10px;font-size:13px"><span style="width:8px;height:8px;border-radius:50%;background:var(--accent)"></span><span style="flex-grow:1">' + p[1] + ' (' + p[0] + ')</span>' + ((L.verified || {})[p[0]] ? '<span class="mono" title="SHA-256 identical to the pinned MRC IEU 1kg.v3 panel" style="font-size:11px;color:var(--accent)">MATCHES PUBLISHED PANEL</span>' : '<span class="mono" title="SHA-256 not identical to the pinned MRC IEU 1kg.v3 panel, or not recorded. Clumping may differ from OpenGWAS." style="font-size:11px;color:var(--warn)">NOT THE PINNED PANEL</span>') + '<span class="mono" style="font-size:11px;color:var(--mute)">' + gb((L.bytes || {})[p[0]]) + '</span>' + (busy ? '' : '<button type="button" data-a="ld_remove" data-v="' + p[0] + '" aria-label="Remove the ' + p[1] + ' panel" style="border:0;background:transparent;color:var(--accent);font-size:12px;font-weight:550">Remove</button>') + '</div>').join('');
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
  const F = S.ldFile || {}, found = F.items || null, pops = (S.ldWant || ['EUR']).filter((p) => !((S.ld || {}).installed || {})[p]);
  const small = 'height:32px;padding:0 12px;border-radius:9px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:550;font-size:12px';
  const list = !found ? '' : (found.length ? found.map((x, i) => '<div style="display:flex;align-items:center;gap:10px;flex-wrap:wrap;font-size:12px"><span class="mono" style="flex:1 1 220px;min-width:0;word-break:break-all">' + esc(x.path) + (x.bytes ? ' · ' + gb(x.bytes) : '') + '</span>' + (x.ok ? '<button type="button" data-a="ld_use_found" data-v="' + i + '" ' + (pops.length ? '' : 'disabled') + ' style="' + small + '">Use this file</button>' : '<span style="flex-basis:100%;color:var(--warn)">' + esc(x.why) + '</span>') + '</div>').join('') :
    '<div style="font-size:12px;color:var(--mute)">No file named 1kg.v3… in Downloads, Desktop or your home folder. Give its path below.</div>');
  return '<details style="border-top:1px solid var(--line);padding-top:10px"' + (F.open ? ' open' : '') + '><summary data-a="ld_own_toggle" style="cursor:pointer;font-size:13px;font-weight:550">Already downloaded the archive in your browser?</summary><div style="display:flex;flex-direction:column;gap:10px;margin-top:10px">' +
    '<div style="font-size:12px;color:var(--mute)">If the in-app download is slow, open this link in your browser and let it run (it can resume). Chrome may call it an insecure download because the server uses http; choose Keep. In Safari, turn off "Open safe files after downloading" first, or Safari unpacks the archive by itself.</div>' +
    '<div style="display:flex;gap:8px;align-items:center;flex-wrap:wrap"><span class="mono" style="font-size:11px;word-break:break-all">' + LD_URL + '</span><button type="button" data-a="ld_copy_url" style="' + small + '">' + (F.copied ? 'Copied' : 'Copy link') + '</button></div>' +
    '<div style="font-size:12px;color:var(--mute)">When it has finished, MR Studio checks the file (exact size, SHA-256 against the pinned value, PLINK file structure) and unpacks only the ancestries chosen above' + (pops.length ? ' (' + esc(pops.join(', ')) + ')' : '') + '. Your file is not moved or deleted; you can delete it afterwards.</div>' +
    '<div><button type="button" data-a="ld_find" style="' + small + '">' + (F.busy ? 'Looking…' : 'Look in Downloads, Desktop and home') + '</button></div>' + list +
    '<div style="display:flex;gap:8px;flex-wrap:wrap"><input id="ld_path" value="' + esc(F.path || '') + '" placeholder="/Users/you/Downloads/1kg.v3.tgz" aria-label="Path of the downloaded archive" spellcheck="false" style="' + INP + ';flex:1 1 260px;min-width:0;height:36px;font-size:12px"><button type="button" data-a="ld_use_path" ' + (pops.length ? '' : 'disabled') + ' style="' + small + ';height:36px">Use this file</button></div>' +
    '<div style="font-size:12px;color:var(--mute)">On a Mac: select the file in Finder and press Option+Cmd+C to copy its path, then paste it here.</div>' +
    (F.err ? '<div role="alert" style="font-size:12px;color:var(--warn)">' + esc(F.err) + '</div>' : '') + '</div></details>';
}
// Round 24: panel files the user already has unpacked (EUR.bed, .bim, .fam), for example from an earlier project. They are
// checked (structure, full number of people) and copied into the panel folder; the originals are left untouched.
function ldUnpacked() {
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
function vSettings() {
  const card = (k) => { const t = THEMES[k], sel = k === S.theme; return '<button type="button" class="tc" aria-pressed="' + sel + '" data-a="theme" data-v="' + k + '" style="padding:14px;border-radius:16px;box-sizing:border-box;width:100%;color:var(--text);background:var(--panel);border:' + (sel ? '2px solid var(--accent)' : '1px solid var(--line)') + ';transition:border-color .15s"><span style="display:flex;flex-direction:column;gap:6px;padding:12px;border-radius:10px;height:70px;box-sizing:border-box;background:' + t.bg + ';border:1px solid ' + t.line + '"><span style="display:block;height:6px;width:70%;border-radius:3px;background:' + t.text + '"></span><span style="display:block;height:6px;width:45%;border-radius:3px;background:' + t.mute + '"></span><span style="display:block;height:12px;width:34px;border-radius:6px;background:' + t.accent + '"></span></span><span style="display:block;margin-top:12px;font-weight:600;text-align:left">' + THEME_NAMES[k][0] + '</span><span style="display:block;font-size:12px;color:var(--mute);text-align:left">' + THEME_NAMES[k][1] + '</span></button>'; };
  const cards = THEME_GROUPS.map((g) => '<div style="display:flex;flex-direction:column;gap:10px"><div class="mono" style="font-size:11px;color:var(--mute)">' + g[0].toUpperCase() + '</div><div style="display:grid;grid-template-columns:repeat(auto-fill,minmax(220px,1fr));gap:14px">' + g[1].map(card).join('') + '</div></div>').join('');
  const G = [['offline', 'Offline mode', 'Use only data already on this computer'], ['awake', 'Keep computer awake during runs', 'Stops sleep from interrupting an analysis'], ['notify', 'Notify me when a run finishes', 'A system notification, nothing is sent online']];
  const tg = G.map((g) => { const on = !!S.settings[g[0]]; return '<div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">' + g[1] + (g[0] === 'update' ? ' <span class="mono" style="font-size:10px;color:var(--mute);margin-left:6px">NOT ACTIVE YET</span>' : '') + '</span><span style="display:block;font-size:12px;color:var(--mute)">' + g[2] + '</span></span><button type="button" role="switch" aria-checked="' + on + '" aria-label="' + g[1] + '" data-a="toggle" data-v="' + g[0] + '" style="flex:none;width:44px;height:26px;border-radius:13px;border:0;padding:0;position:relative;background:' + (on ? 'var(--accent)' : 'var(--line)') + '"><span style="position:absolute;top:3px;width:20px;height:20px;border-radius:50%;background:' + (on ? 'var(--accentInk)' : 'var(--mute)') + ';left:' + (on ? 21 : 3) + 'px;transition:left .15s"></span></button></div>'; }).join('');
  const folder = S.editFolder ? '<div style="display:flex;flex-direction:column;gap:8px"><input id="folder" value="' + esc(S.root) + '" aria-label="Study folder" style="width:100%;box-sizing:border-box;height:44px;padding:0 14px;border-radius:12px;border:1px solid ' + (S.folderErr ? 'var(--warn)' : 'var(--line)') + ';background:var(--bg);color:var(--text);font:inherit">' + (S.folderErr ? '<div style="font-size:12px;color:var(--warn)">' + esc(S.folderErr) + '</div>' : '') + '<div style="display:flex;gap:10px;flex-wrap:wrap"><button type="button" data-a="folder_pick" style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--accent);font-weight:600">Choose folder...</button><button type="button" class="cta" data-a="folder_save" style="height:38px;padding:0 16px;border-radius:10px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600">Save</button><button type="button" data-a="folder_cancel" style="height:38px;padding:0 16px;border-radius:10px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550">Cancel</button></div></div>' :
    '<div style="display:flex;align-items:center;gap:10px;height:44px;padding:0 14px;border-radius:12px;border:1px solid var(--line);background:var(--bg)"><span class="mono" style="flex-grow:1;font-size:12px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + esc(S.root) + '</span><button type="button" data-a="folder_edit" style="border:0;background:transparent;color:var(--accent);font-weight:550">Change</button></div>';
  const diag = S.diagRun ? '<div style="display:flex;flex-direction:column;gap:8px;margin-top:4px">' + S.diagRun.map((d) => '<div style="display:flex;gap:10px;align-items:flex-start"><span style="flex:none;margin-top:6px;width:8px;height:8px;border-radius:50%;background:' + (d.ok ? 'var(--accent)' : 'var(--warn)') + '"></span><span style="flex-grow:1"><span style="display:block;font-weight:550">' + esc(d.name) + '</span><span class="mono" style="display:block;font-size:11px;color:var(--mute);word-break:break-all">' + esc(d.detail) + '</span></span><span class="mono" style="font-size:11px;color:' + (d.ok ? 'var(--accent)' : 'var(--warn)') + '">' + (d.ok ? 'OK' : 'PROBLEM') + '</span></div>').join('') + '</div>' : '';
  const main = '<header>' + eyebrow('SETTINGS') + h1('Make it yours') + sub('Look, data and behaviour. Changes apply straight away.' + (S.version ? ' MR Studio ' + esc(S.version) + '.' : '')) + '</header>' + '<section>' + '<h2 id="appearance" style="margin:0 0 6px;font-size:13px;font-weight:600;letter-spacing:0.04em;text-transform:uppercase;color:var(--mute)">Appearance</h2><div style="font-size:13px;color:var(--mute);margin-bottom:16px">Choose a theme. It is remembered on this computer and applies straight away. You can also change it from the Theme button at the bottom of the sidebar.</div><div style="display:flex;flex-direction:column;gap:20px">' + cards + '</div></section>' +
    '<section style="display:flex;flex-wrap:wrap;gap:20px"><div style="flex:1 1 380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:18px"><h2 style="margin:0;font-size:16px;font-weight:600">Data and access</h2><div><div style="font-size:12px;color:var(--mute);margin-bottom:6px">Study folder</div>' + folder + '</div>' +
    '<div style="display:flex;flex-direction:column;gap:8px"><span style="font-weight:550">OpenGWAS access token</span><span style="font-size:12px;color:var(--mute)">Used to search and download public GWAS</span>' + ogwTokenCtl() + '</div>' +
    ldPanelCtl() +
    '<div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">Studies folder</span><span style="display:block;font-size:12px;color:var(--mute)">Size on disk of your studies and the Data library, which is kept inside it</span></span><span class="mono" style="font-size:12px">' + (S.info ? S.info.size : '…') + '</span></div></div>' +
    '<div style="flex:1 1 380px;box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:18px"><h2 style="margin:0;font-size:16px;font-weight:600">Behaviour</h2>' + tg + '<div style="border-top:1px solid var(--line);padding-top:16px;display:flex;flex-direction:column;gap:12px"><div style="display:flex;align-items:center;gap:12px"><span style="flex-grow:1"><span style="display:block;font-weight:550">Something not working?</span><span style="display:block;font-size:12px;color:var(--mute)">Runs a self-check of the engine, the packages and your studies folder.</span></span><button type="button" data-a="diag" style="flex:none;white-space:nowrap;height:40px;padding:0 18px;border-radius:10px;border:1px solid var(--accent);background:transparent;color:var(--text);font-weight:550">Run diagnostics</button></div>' + diag + '</div></div></section>';
  const help = '<section style="box-sizing:border-box;padding:24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-wrap:wrap;gap:12px;align-items:center"><span style="flex:1 1 300px"><span style="display:block;font-weight:600">Help</span><span style="font-size:12px;color:var(--mute)">The user guide explains every step of a study; the tutorial runs LDL cholesterol on coronary heart disease from OpenGWAS, start to finish. Opens in your browser.</span></span><button type="button" data-a="open_guide" style="height:40px;padding:0 16px;border-radius:12px;border:1px solid var(--line);background:var(--panel2);color:var(--text);font-weight:550;font-size:13px">Open the user guide</button></section>';
  return frame('global', 'settings', main + help);
}

// ---- dialogs and engine-lost state ----------------------------------------------------------------------------------------
function vDialog() {
  const d = S.dialog; if (!d) return '';
  const btns = (d.buttons || []).map((b) => b.primary ? '<button type="button" class="cta" data-a="' + b.a + '" data-v="' + esc(b.v || '') + '" style="height:44px;padding:0 22px;border-radius:12px;border:0;background:' + (b.danger ? 'var(--warn)' : 'var(--accent)') + ';color:var(--accentInk);font-weight:600;font-size:14px">' + b.label + '</button>' : '<button type="button" data-a="' + b.a + '" data-v="' + esc(b.v || '') + '" style="height:44px;padding:0 20px;border-radius:12px;border:1px solid var(--line);background:transparent;color:var(--text);font-weight:550;font-size:14px">' + b.label + '</button>').join('');
  return '<div class="modal-bg" data-a="dialog_bg"><div role="alertdialog" aria-modal="true" aria-label="' + esc(d.title) + '" style="width:100%;max-width:480px;box-sizing:border-box;padding:28px;border-radius:20px;background:var(--panel);border:1px solid ' + (d.danger ? 'var(--warn)' : 'var(--line)') + ';color:var(--text);display:flex;flex-direction:column;gap:16px"><div style="font-size:20px;font-weight:600;letter-spacing:-0.02em">' + esc(d.title) + '</div><div style="color:var(--mute);white-space:pre-wrap">' + esc(d.body) + '</div>' + (d.mono ? '<div class="mono" style="font-size:12px;padding:10px 12px;border-radius:10px;background:var(--panel2);word-break:break-all">' + esc(d.mono) + '</div>' : '') + '<div style="display:flex;flex-wrap:wrap;gap:12px;justify-content:flex-end">' + btns + '</div></div></div>';
}
function vLost() {
  if (!S.lost) return '';
  return '<div class="modal-bg" style="background:rgba(0,0,0,.7);z-index:40"><div role="alertdialog" aria-modal="true" aria-label="The engine stopped" style="width:100%;max-width:500px;box-sizing:border-box;padding:32px;border-radius:20px;background:var(--panel);border:1px solid var(--warn);color:var(--text);display:flex;flex-direction:column;gap:16px"><div class="mono" style="font-size:12px;color:var(--warn)">ENGINE STOPPED</div><div style="font-size:22px;font-weight:600;letter-spacing:-0.02em">The analysis engine is no longer running</div><div style="color:var(--mute)">Everything that finished is already saved in your study folder, so no finished work is lost. A pair that was being calculated at that moment is not saved and will be calculated again.\n\nClose MR Studio and open it again to continue.</div><div style="display:flex;justify-content:flex-end"><button type="button" class="cta" data-a="reload" style="height:44px;padding:0 22px;border-radius:12px;border:0;background:var(--accent);color:var(--accentInk);font-weight:600;font-size:14px">Try to reconnect</button></div></div></div>';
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
function render() {
  if (S._quiet) return;   // Round 83: a parked study's news is being filed
  if (PTR.down && Date.now() - PTR.at < 1500) { PTR.pending = true; return; }
  if (S.screen === 'data' && S.study) pendApply();   // I-46: datasets saved on a trip away from this study's Data step
  const c = C(), r = $root(); if (!r) return;
  r.setAttribute('style', Object.keys(c).map((k) => '--' + k + ':' + c[k] + ';').join('') + 'display:flex;flex-wrap:wrap;min-height:100vh;background:var(--bg);color:var(--text);font-family:Inter,system-ui,-apple-system,"Segoe UI",sans-serif;font-size:14px;line-height:1.45');
  r.innerHTML = gramCounts(view() + vDialog() + vRemove() + vHidden() + vProj() + vLost() + vFgPanel() + vVcfPanel());   // Round 117 (I-49)
  liveFollow();   // Round 80: keep the narration list where the user left it
  drawPly();   // Round 110: the interactive figures (plotly) are drawn into their boxes after every render
  const modal = r.querySelector('[aria-modal="true"]');
  if (modal && !focusId) { if (!modal.contains(document.activeElement)) { const f = modal.querySelector('[data-focus]') || modal.querySelector('.cta') || modal.querySelector('button,[href],input,select,textarea,[tabindex="0"]'); if (f) f.focus(); } modalOpen = true; }
  else if (!modal && modalOpen) { modalOpen = false; if (lastTrig) { const q = '[data-a="' + lastTrig.a + '"]' + (lastTrig.v ? '[data-v="' + String(lastTrig.v).replace(/"/g, '\\"') + '"]' : ''); const b = r.querySelector(q); if (b) b.focus(); } }
  if (focusId) { const e = document.getElementById(focusId); if (e) { e.focus(); try { e.setSelectionRange(e.value.length, e.value.length); } catch (x) { } } }
}
// Round 83: a study opens once per click, and the engine's answer moves the screen only if the analyst is still waiting for it. A late
// answer (clicks queued while the engine was busy) reloaded the study and jumped back to Results from wherever the analyst had gone.
function openStudy(name, to) { if (S._opening && S._opening.name === name) return; S._opening = { name: name, nav: S._nav || 0 }; send('study_open', { name: name, to: to }); }
function go(screen) {
  if (S._quiet) return;
  S._nav = (S._nav || 0) + 1;
  if (STEPS.some((s) => s[1] === screen)) S._stepScreen = screen;   // Round 97: the step to return to in a study that is still loaded
  if (['library', 'import', 'settings'].indexOf(screen) < 0) { S.back = null; S.backKey = null; }   // I-46: the trip from the Data step ends on any other screen
  S.screen = screen; S.notice = null; const i = STEPS.findIndex((s) => s[1] === screen); if (i > S.maxStep) S.maxStep = i;
  // Round 72c: a bidirectional study prepares its reverse pairs first (OpenGWAS downloads of each trait in the other role)
  const unprepared = (S.pairs || []).filter((p) => p.rev && !p.revReady);
  if ((screen === 'methods' || screen === 'check') && unprepared.length && !S.revBusy) { S.revBusy = true; S.factsBusy = true; send('bidir_prepare', { pairs: unprepared.map((p) => p.revOf) }); window.scrollTo(0, 0); render(); return; }
  // Round 72c: multivariable pairs whose exposures are OpenGWAS downloads get their joint data prepared first (looked up on OpenGWAS)
  // Round 72c: a mediation study from OpenGWAS downloads prepares each mediator in both forms and its multivariable sets first
  const medp = (S.pairs || []).filter((p) => p.med && !p.medReady && isLib(p.med.x));
  if ((screen === 'methods' || screen === 'check') && medp.length && !S.medBusy) { const f = medp[0].med; S.medBusy = true; S.factsBusy = true; send('med_prepare', { x: f.x, ms: f.ms, y: f.y }); window.scrollTo(0, 0); render(); return; }
  const mvun = (S.pairs || []).filter((p) => p.mv && !p.med && !p.mvReady && [].concat(p.ex).every(isLib));
  if ((screen === 'methods' || screen === 'check') && mvun.length && !S.mvBusy && !S.revBusy) { S.mvBusy = true; S.factsBusy = true; send('mv_prepare', { sets: mvun.map((p) => [[].concat(p.ex), p.out]) }); window.scrollTo(0, 0); render(); return; }
  // Round 88: a two-sample study picks its outcomes once; an OpenGWAS outcome downloaded for another exposure is looked up again for this one
  const outun = outUnprepared();
  if ((screen === 'methods' || screen === 'check') && outun.length && !S.oprepBusy && !S.revBusy && !S.mvBusy && !S.medBusy) { S.oprepBusy = true; S.factsBusy = true; send('out_prepare', { pairs: outun.map((p) => [p.ex, p.out]) }); window.scrollTo(0, 0); render(); return; }
  if ((screen === 'methods' || screen === 'check') && !S.facts && !S.factsBusy && !S.revBusy && !S.mvBusy && !S.medBusy && !S.oprepBusy && S.pairs && S.pairs.length) { S.factsBusy = true; send('facts', { pairs: S.pairs.map((p) => [p.ex, p.out, p.med || null]), pthr: S.pairs[0].pthr || null, params: S.params, kind: S.kind }); }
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
function pendPush(k, trait, role, hint, full) { if (!k || !trait) return; pendLoad(); const id = 'lib:' + trait;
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
function buildPairs() { S.pairs = []; S.revErr = []; S.revNote = []; S.revFailed = [];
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
function startRun(keep) {
  S.run = { keep: !!keep, tStart: Date.now(), state: 'running', paused: false, i: 0, done: 0, total: S.pairs.length, results: [], log: [], times: [], failed: 0, t0: 0, pctMax: 0 };
  S.run.units = S.pairs.map((p, i) => 2 * Math.max(1, pairSpec(i).methods.length));   // Round 118 (I-101): fixed at the start
  send('run_begin', { det_off: S.detOff || [] });   // Round 72c: keeps the computer awake (Settings)
  go('run'); runNext();
}
// Round 75f: the engine runs the queue of pairs by itself. The window only shows progress and sends Pause and Stop, so a run continues
// when the screen is locked or the window is hidden (macOS suspends a hidden window: the run stopped after pair 5 of test 3 when the
// screen locked, because the window used to ask for each next pair).
function pairSpec(i) {
  const p = S.pairs[i], f = (S.facts || []).find((x) => x.ex_id === p.ex && x.out_id === p.out), withSt = !p.mv && S.steiger && S.methods.indexOf('ivw_mre') >= 0 && steigerPair(f).ok, withLoo = !p.mv && S.loo && S.methods.indexOf('ivw_mre') >= 0 && !(f && f.instruments < 3);
  // Round 118 (I-75, I-76): a run that only adds methods (Add them and run again) keeps every method the pair already has, with its settings
  const had = S.run && S.run.keep ? pairRan(p) : [], ms = Array.from(new Set(had.concat(S.methods.filter((m) => METHODS.find((x) => x.id === m && x.built && !!x.mv === !!p.mv && methodState(x).st !== 'locked')))));
  return { i: i, ex: p.ex, out: p.out, rev: !!p.rev, pthr: p.pthr || null, methods: ms.concat(withSt ? ['steiger'] : []).concat(withLoo ? ['loo'] : []), params: S.params, med: p.med || null,
    prev: { x: prevOk(S.prev[p.ex]) ? S.prev[p.ex] : null, y: prevOk(S.prev[p.out]) ? S.prev[p.out] : null } };
}
function runMark(i, at) { const r = S.run, p = S.pairs[i]; if (!r || !p) return; r.t0 = Date.now(); r.mk = 0; r.mn = 0; r.ph = ''; r.m1t = 0; r.rk = 0; r.rn = 0; r.fk = 0; r.s1 = 0; r.busy = true; r.log.push((at || clock24(new Date())) + '  Pair ' + (i + 1) + ': starting ' + p.exName + ' → ' + p.outName); }
function runFinish() { const r = S.run; if (!r || r.state === 'done') return; r.state = 'done'; liveEnd('run'); if (S.kind === 'bidir') send('bidir_cml', {}); if (S.kind === 'mediation') send('mediation', { ci: S.params.ci_level || 0.95 }); render(); }
function runNext() {   // starts the queue (or continues it after Pause); the engine sends pair_done for each pair and run_queue_done at the end
  const r = S.run; if (!r || r.state === 'done') return;
  if (r.i >= r.total) { runFinish(); return; }
  if (r.paused) { render(); return; }
  runMark(r.i); render();
  const idx = []; for (let k = r.i; k < r.total; k++) idx.push(k);
  const ms = S.methods.concat(S.steiger ? ['steiger'] : []).concat(S.loo ? ['loo'] : []);   // Round 108: the whole design is kept with the study, so pairs not yet run come back after MR Studio is closed
  send('run_all', { pairs: idx.map(pairSpec), study: S.name || '', total: r.total, design: S.pairs.map((p) => ({ ex: p.ex, out: p.out, rev: !!p.rev, mv: !!p.mv, med: p.med || null, exName: p.exName, outName: p.outName, exNames: p.exNames || null, pthr: p.pthr || null, methods: ms, params: S.params })),
    left_out: (S.revFailed || []).map((p) => ({ ex: p.ex, out: p.out, rev: !!p.rev, mv: !!p.mv, med: !!p.med, exName: p.exName, outName: p.outName, why: String(p.revFail || '') })) });   // Round 117 (I-61): planned pairs whose data could not be prepared, for the package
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
    S.notice = null; I.step = 3; render();
  } else if (I.step === 3) {
    if (!I.facts.name.trim()) { S.notice = { kind: 'err', msg: 'Give the trait a name.' }; render(); return; }
    if (I.facts.kind !== 'continuous' && I.facts.kind !== 'binary') { S.notice = { kind: 'err', msg: 'Choose the type of trait: continuous, or binary (cases and controls).' }; render(); return; }   // Round 101: no preset, a binary trait imported as continuous went unnoticed
    if (['sd', 'stated', 'logodds', 'none'].indexOf(I.facts.unit_kind) < 0) { S.notice = { kind: 'err', msg: 'Choose the unit of the effect sizes: SD of the trait, a stated unit, log odds, or not stated.' }; render(); return; }
    if (I.facts.unit_kind === 'stated' && !String(I.facts.unit || '').trim()) { S.notice = { kind: 'err', msg: 'Write the unit of the effect sizes, for example years or mmol/L.' }; render(); return; }
    if (I.facts.n && !(Number(I.facts.n) > 0)) { S.notice = { kind: 'err', msg: 'Sample size must be a positive number, or empty.' }; render(); return; }
    if (I.facts.pmid && !/^[0-9]{1,9}$/.test(String(I.facts.pmid).replace(/^PMID:? */i, ''))) { S.notice = { kind: 'err', msg: 'The PubMed ID must be digits only (for example 30054458), or empty.' }; render(); return; }   // Round 109
    if (I.facts.kind === 'binary' && ['ncase', 'ncontrol'].some((k) => I.facts[k] && !(Number(I.facts[k]) >= 1 && Number.isInteger(Number(I.facts[k]))))) { S.notice = { kind: 'err', msg: 'Cases and controls must be whole numbers of 1 or more, or empty.' }; render(); return; }
    if (I.facts.independent === 'clump' && I.facts.role !== 'outcome') {
      const r2 = Number(I.facts.clump_r2 == null ? 0.001 : I.facts.clump_r2), kb = Number(I.facts.clump_kb == null ? 10000 : I.facts.clump_kb), pops = ['EUR', 'EAS', 'AFR', 'AMR', 'SAS'];
      const cp = Number(String(I.facts.clump_p == null ? '5e-8' : I.facts.clump_p).trim().replace(',', '.'));   // Round 113: the instrument P-value threshold is set here, not on the Data screen
      if (!(cp > 0 && cp <= 1)) { S.notice = { kind: 'err', msg: 'The instrument P-value threshold must be between 0 and 1, for example 5e-8.' }; render(); return; }
      if (!(r2 > 0 && r2 < 1)) { S.notice = { kind: 'err', msg: 'The LD threshold r² must be between 0 and 1, for example 0.001.' }; render(); return; }
      if (!(kb >= 1 && kb <= 100000)) { S.notice = { kind: 'err', msg: 'The window must be between 1 and 100,000 kb, for example 10000.' }; render(); return; }
      if (!I.mapping.snp) { S.notice = { kind: 'err', msg: 'Clumping needs a column of rsIDs (for example rs12345). Choose it on the Columns step, or answer that the file is used as an outcome only.' }; render(); return; }
      if (!I.facts.clump_pop) I.facts.clump_pop = pops.indexOf(I.facts.ancestry) >= 0 ? I.facts.ancestry : '';
      if (!I.facts.clump_pop) { S.notice = { kind: 'err', msg: 'Choose the reference panel ancestry for clumping.' }; render(); return; }
      I.facts.clump_r2 = r2; I.facts.clump_kb = kb; I.facts.clump_p = cp;
    }
    if (I.facts.kind === 'binary' && !!I.facts.ncase !== !!I.facts.ncontrol) { S.notice = { kind: 'err', msg: 'Give both the number of cases and the number of controls, or leave both empty.' }; render(); return; }
    if (I.facts.ea_ok === 'swap') { const a = I.mapping.ea; I.mapping.ea = I.mapping.oa; I.mapping.oa = a; I.facts.ea_ok = 'yes'; }
    S.notice = null; I.step = 4; I.report = null; render(); send('import_check', { mapping: I.mapping, facts: I.facts });
  }
}
function onClick(e) {
  if (S.themeMenu && !e.target.closest('#theme_menu') && !e.target.closest('[data-a="theme_menu"]')) { S.themeMenu = false; render(); }
  const t = e.target.closest('[data-a]'); if (!t || t.disabled) return;
  const a = t.getAttribute('data-a'), v = t.getAttribute('data-v');
  if (!t.closest('[aria-modal]')) lastTrig = { a: a, v: v };
  switch (a) {
    case 'ld_pick': { const w = S.ldWant || ['EUR']; S.ldWant = w.indexOf(v) >= 0 ? w.filter((x) => x !== v) : w.concat([v]); render(); break; }
    case 'ld_download': { const pops = (S.ldWant || ['EUR']).filter((p) => !((S.ld || {}).installed || {})[p]); if (!pops.length) break; S.ld = Object.assign({}, S.ld, { job: { state: 'downloading', bytes: (S.ld || {}).partial_bytes || 0, pops: pops } }); render(); send('ld_download', { pops: pops }); break; }
    case 'ld_remove': send('ld_remove', { pop: v }); break;
    case 'ld_unp_toggle': S.ldUnp = Object.assign({}, S.ldUnp, { open: !(S.ldUnp || {}).open }); e.preventDefault(); render(); break;
    case 'ld_find_unp': S.ldUnp = Object.assign({}, S.ldUnp, { busy: true, err: '' }); render(); send('ld_find_unpacked', {}); break;
    case 'ld_copy_found': { const x = ((S.ldUnp || {}).items || [])[Number(v)]; if (x && x.ok) ldCopy(x.path); break; }
    case 'ld_copy_path': { const el = document.getElementById('ld_unp_path'), p = el ? el.value.trim() : ''; if (!p) { S.ldUnp = Object.assign({}, S.ldUnp, { err: 'Paste the path of the .bed file (or its folder) first.' }); render(); break; } ldCopy(p); break; }
    case 'ld_own_toggle': S.ldFile = Object.assign({}, S.ldFile, { open: !(S.ldFile || {}).open }); e.preventDefault(); render(); break;
    case 'ld_find': S.ldFile = Object.assign({}, S.ldFile, { busy: true, err: '' }); render(); send('ld_find', {}); break;
    case 'ld_copy_url': { const done = () => { S.ldFile = Object.assign({}, S.ldFile, { copied: true }); render(); }; try { navigator.clipboard.writeText(LD_URL).then(done, done); } catch (er) { done(); } break; }
    case 'ld_use_found': { const x = ((S.ldFile || {}).items || [])[Number(v)]; if (x && x.ok) ldUseFile(x.path); break; }
    case 'ld_use_path': { const el = document.getElementById('ld_path'), p = el ? el.value.trim() : ''; if (!p) { S.ldFile = Object.assign({}, S.ldFile, { err: 'Paste the path of the downloaded 1kg.v3.tgz file first.' }); render(); break; } ldUseFile(p); break; }
    case 'theme': S.theme = v; S.themeMenu = false; send('set', { key: 'theme', value: v }); render(); break;
    case 'theme_menu': S.themeMenu = !S.themeMenu; render(); if (S.themeMenu) { const f = $root().querySelector('#theme_menu [aria-checked="true"]'); if (f) f.focus(); } break;
    case 'theme_more': S.themeMenu = false; go('settings'); break;
    case 'nav': if (v === 'home' || v === 'studies' || v === 'library' || v === 'settings') go(v); else if (STEPS.findIndex((s) => s[1] === v) <= S.maxStep) { if (v === 'run' && (!S.run)) break; go(v); } break;
    case 'new': S.newPj = S.screen === 'studies' && S.sp && S.sp !== '~' ? S.sp : ''; S.back = null; S.med = []; S.medRes = null; S.factsBusy = false; S.study = null; S.name = ''; S.aim = ''; S.ex = []; S.out = []; S.pairs = []; S.run = null; S.payloads = {}; S.sens = []; S.outl = {}; S.maxStep = 0; S.facts = null; S.pkg = null; S.pkgBusy = false; S.err = null; freshSettings(); go('question'); break;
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
    case 'setup_done': send('set', { key: 'setup_done', value: true }); go('home'); break;
    case 'kind': S.kind = v; if (v === 'mediation') { S.methods = defMethods(v); S.med = S.med || []; render(); break; }
      // Round 70c: only the methods of the new kind stay selected; if none is left, the kind's default set
      S.methods = S.methods.filter((id) => kindMethods().some((m) => m.id === id && m.built));
      if (!S.methods.length) S.methods = defMethods(v); render(); break;
    case 'prereg': S.prereg = !S.prereg; render(); break;
    case 'q_next': S.name = (document.getElementById('nm') || { value: S.name }).value; S.aim = (document.getElementById('aim') || { value: S.aim }).value; S.err = null;
      if (S.study) { send('plan_update', { aim: S.aim, prereg: S.prereg, kind: S.kind }); go('data'); } else { if (!S.name.trim()) { S.err = 'Give the study a name.'; render(); break; } send('study_create', { name: S.name, aim: S.aim, prereg: S.prereg, kind: S.kind, project: S.newPj || '' }); } break;
    case 'pick_ex': case 'pick_out': case 'pick_med': { if (!S.med) S.med = []; S.selGone = null; const k = a.slice(5), cur = S[k]; S[k] = cur.indexOf(v) >= 0 ? cur.filter((x) => x !== v) : cur.concat([v]); render(); break; }
    case 'pop': S.pop = v; render(); break;
    case 'find_online': S.back = 'data'; S.backKey = v || null; S.ogw.q = S.q.trim(); go('library'); if (S.ogw.q && S.ogw.token.set) ogwSearch(); break;   // Round 58: search online from the study and return
    case 'imp_from_data': S.back = 'data'; S.imp = impNew(); S.imp.fromKey = v; if (v === 'out') S.imp.facts.role = 'outcome'; else if (v === 'med') S.imp.facts.role = 'either'; go('import'); break;   // Round 89
    case 'back_data': { if (S.imp && S.imp.saved) S.imp = null; go('data'); break; }   // I-46: what was saved on the trip is selected by pendApply, whatever the way back
    case 'd_next': if (S.kind === 'mediation') { const bad = S.ex.length !== 1 ? 'Choose exactly one exposure.' : S.out.length !== 1 ? 'Choose exactly one outcome.' : !(S.med || []).length ? 'Choose at least one mediator.' : S.med.length > 5 ? 'Choose no more than five mediators.' : S.med.indexOf(S.ex[0]) >= 0 ? 'The exposure cannot also be a mediator.' : null; if (bad) { S.notice = { kind: 'err', msg: bad }; render(); break; } } if (S.kind === 'multi' && (S.ex.length < 2 || S.ex.length > 6)) { S.notice = { kind: 'err', msg: 'Multivariable MR needs two to six exposures. Choose ' + (S.ex.length < 2 ? 'at least one more.' : 'no more than six.') }; render(); break; } buildPairs(); S.facts = null; S.factsBusy = false; go('check'); break;
    case 'mfilter': S.mfilter = v; render(); break;
    case 'select_all': S.detOff = []; S.methods = kindMethods().filter((m) => m.built && methodState(m).st !== 'locked').map((m) => m.id); if (S.kind !== 'multi') { S.steiger = true; S.loo = true; } render(); break;   // Round 80: a full test without ticking every card
    case 'pick_method': S.methods = S.methods.indexOf(v) >= 0 ? S.methods.filter((x) => x !== v) : S.methods.concat([v]); if (DET_IDS.indexOf(v) >= 0) S.detOff = S.methods.indexOf(v) >= 0 ? (S.detOff || []).filter((x) => x !== v) : (S.detOff || []).concat([v]); render(); break;
    case 'power': { const P = S.pw || {}, g = (id) => { const el = document.getElementById(id); return el ? el.value.trim() : ''; }; P.effect = g('pw_eff'); P.bols = g('pw_bols'); P.alpha = g('pw_alpha') || '0.05'; P.target = g('pw_target') || '0.8'; P.i = Number(g('pw_i') || P.i || 0);
      const ok = (S.facts || []).filter((x) => !x.simulated && !(x.ledger && x.ledger.mv)), x = ok[Math.min(P.i, ok.length - 1)]; if (!x) break; const pr = S.pairs.find((p) => p.exName === x.exposure && p.outName === x.outcome) || {};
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
    case 'val_open': S.validOpen = true; render(); break;
    case 'val_close': S.validOpen = false; render(); break;
    case 'val_close_bg': if (e.target === t) { S.validOpen = false; render(); } break;
    case 'mvo_goto': S.mvoOpen = true; if (!S.mvoAsked) mvoAsk(); go('check'); break;   // Round 116 (I-33)
    case 'mvo_open': S.mvoOpen = true; if (!S.mvoAsked) mvoAsk(); render(); break;
    case 'mvo_close': S.mvoOpen = false; render(); break;
    case 'mvo_close_bg': if (e.target === t) { S.mvoOpen = false; render(); } break;
    case 'mvo_known': { const pr = mvoPairs().find((x) => x.k === v); if (!pr) break; const ri = document.getElementById('mvo_r_' + v), rn = document.getElementById('mvo_rn_' + v), r = Number(String(ri ? ri.value : '').replace(',', '.'));
      if (!(isFinite(r) && Math.abs(r) < 1)) { S.mvoMsg = Object.assign({}, S.mvoMsg || {}, { [v]: 'Type the correlation as a number between -1 and 1.' }); render(); break; }
      if (S.mvoMsg) delete S.mvoMsg[v]; send('mv_overlap_save', { items: [{ a: pr.a, b: pr.b, answer: 'known', r: r, r_note: rn ? rn.value : '', note: S.mvoNote || '' }], pairs: mvoPairs().map((x) => [x.a, x.b]) }); break; }   // Round 118 (I-98)
    case 'mvo_conf_ok': { const c = S.mvoConf, pr = c && mvoPairs().find((x) => x.k === c.k), el = document.getElementById('mvo_cn'), nt = el ? el.value.trim() : ''; if (!pr) break; if (!nt) { S.mvoErr = 'Say why this answer differs from the Check step.'; render(); break; }
      S.mvoConf = null; S.mvov[c.k] = Object.assign({}, S.mvov[c.k] || {}, { answer: c.ans }); render(); if (c.ans !== 'known') send('mv_overlap_save', { items: [{ a: pr.a, b: pr.b, answer: c.ans, note: nt }], pairs: mvoPairs().map((x) => [x.a, x.b]) }); else S.mvoNote = nt; break; }
    case 'mvo_conf_no': S.mvoConf = null; render(); break;
    case 'mvo_ans': { const i = v.lastIndexOf('|'), k = v.slice(0, i), ans = v.slice(i + 1), pr = mvoPairs().find((x) => x.k === k); if (!pr) break;
      { const pv = (S.mvprior || {})[k]; if ((pv === 'some' && ans === 'none') || (pv === 'none' && ['some', 'zero', 'known'].indexOf(ans) >= 0)) { S.mvoConf = { k: k, ans: ans, prior: pv }; render(); break; } } S.mvov = S.mvov || {}; S.mvov[k] = Object.assign({}, S.mvov[k] || {}, { answer: ans }); if (S.mvoTried) delete S.mvoTried[k]; if (S.mvoMsg) delete S.mvoMsg[k];   // Round 118 (I-106): a different answer needs a note
      render(); if (ans !== 'known') send('mv_overlap_save', { items: [{ a: pr.a, b: pr.b, answer: ans }], pairs: mvoPairs().map((x) => [x.a, x.b]) }); break; }   // a known value is saved with its number
    case 'mvo_calc': { const pr = mvoPairs().find((x) => x.k === v); if (!pr || S.mvoBusy) break; if (S.mvoMsg) delete S.mvoMsg[v]; S.mvoBusy = v; render(); const acc = (S.mvoAcc || {})[v]; send('mv_corr', Object.assign({ a: pr.a, b: pr.b, pairs: mvoPairs().map((x) => [x.a, x.b]) }, acc && acc.ok ? { accept: { pop: acc.pop, ok: true } } : {})); break; }
    case 'mvo_pop': { const i = v.lastIndexOf('|'), k = v.slice(0, i); S.mvoAcc = S.mvoAcc || {}; S.mvoAcc[k] = Object.assign({ ok: false }, S.mvoAcc[k], { pop: v.slice(i + 1) }); render(); break; }   // Round 116 (I-41)
    case 'mvo_acc': { S.mvoAcc = S.mvoAcc || {}; S.mvoAcc[v] = Object.assign({ pop: 'EUR' }, S.mvoAcc[v], { ok: !(S.mvoAcc[v] || {}).ok }); render(); break; }
    case 'mvo_dl': { let tr = v; Object.keys(S.mvfull || {}).forEach((k) => (S.mvfull[k].need || []).forEach((n) => { if (n.id === v) tr = n.trait || n.name || v; })); S.mvoOpen = false; fgOpen(v, tr); break; }
    case 'go_settings': go('settings'); break;   // Round 78
    case 'rev_retry': { const F = S.revFailed || []; F.forEach((p) => { if (p.rev) p.revReady = false; if (p.mv && !p.med) p.mvReady = false; if (p.med) p.medReady = false; delete p.revFail; }); S.pairs = S.pairs.concat(F); S.revFailed = []; S.revErr = []; S.facts = null; go('check'); break; }
    case 'm_next': if (valRows('BLOCK').length) { S.validOpen = true; go('check'); break; }
      if (S.facts && !mvoReady()) { S.notice = { kind: 'err', msg: 'Answer the sample overlap question for every pair of exposures on the Check screen first.' }; S.mvoOpen = true; go('check'); break; }   // Round 116 (I-2)
      if (S.kind === 'mediation' && (S.methods.indexOf('ivw_mre') < 0 || S.methods.indexOf('mvivw') < 0)) { S.notice = { kind: 'err', msg: 'Mediation needs IVW (for the total effect and the effect on each mediator) and MVMR-IVW (for the direct effects). Select both.' }; render(); break; } startRun(); break;
    case 'to_check': go('check'); break;
    case 'eaf_panel': if (!v) break; S.eafBusy = v; send('eaf_fill_panel', { trait: v }); render(); break;
    case 'ovl_open': S.ovl = { items: (S.facts || []).map((x) => { const o = S.overlap[ovKey(x)] || {}; return { ex: x.ex_id, out: x.out_id, name: x.exposure + ' and ' + x.outcome, answer: o.answer || '', pct: o.pct != null ? String(o.pct) : '', note: o.note || '' }; }) }; render(); break;
    case 'ovl_ans': { const kv = v.split('|'), it = S.ovl && S.ovl.items[Number(kv[0])]; if (it) { it.answer = kv[1]; render(); } break; }
    case 'ovl_close': S.ovl = null; render(); break;
    case 'ovl_close_bg': if (e.target === t) { S.ovl = null; render(); } break;
    case 'ovl_save': { const items = S.ovl.items.filter((it) => it.answer); if (!items.length) { S.ovl = null; render(); break; } send('overlap_save', { items: items.map((it) => ({ ex: it.ex, out: it.out, answer: it.answer, pct: it.answer === 'some' && String(it.pct).trim() !== '' ? Number(it.pct) : null, note: it.note })) }); break; }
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
    case 'imp_back': S.imp.step = Math.max(1, S.imp.step - 1); S.imp.report = null; render(); break;
    case 'imp_fact': { const k = t.getAttribute('data-k'); if (k === 'ukb') S.imp.facts.ukb = v === 'yes'; else S.imp.facts[k] = v; render(); break; }
    case 'imp_apply_tmpl': { const tm = S.imp.tmpl; S.imp.mapping = Object.assign({}, tm.mapping); Object.keys(S.imp.conf).forEach((k) => { S.imp.conf[k] = S.imp.mapping[k] ? 'high' : undefined; S.imp.why[k] = 'From your template'; }); S.imp.facts = Object.assign({}, S.imp.facts, tm.facts, { name: S.imp.facts.name }); render(); break; }
    case 'imp_next': impNext(); break;
    case 'imp_tmpl_toggle': S.imp.saveTmpl = !S.imp.saveTmpl; render(); break;
    case 'imp_save': { const I = S.imp; I.saving = true; render(); const m = Object.assign({}, I.mapping), f = Object.assign({}, I.facts); send('import_save', { mapping: m, facts: f, template: I.saveTmpl ? I.tmplName : '' }); break; }
    case 'library_folder': send('library_folder'); break;
    case 'tmpl_delete': S.dialog = { title: 'Remove this template?', body: 'The template "' + v + '" is deleted. Datasets you imported with it are not affected.', danger: true, buttons: [{ label: 'Keep it', a: 'dialog_close' }, { label: 'Remove', a: 'tmpl_delete_yes', v: v, primary: true, danger: true }] }; render(); break;
    case 'tmpl_delete_yes': S.dialog = null; send('template_delete', { name: v }); render(); break;
    case 'to_outliers': { const p = curPair(); S.inst = null; S.sel = []; go('outliers'); send('instruments', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null }); break; }
    case 'back_results': go('results'); break;
    case 'sel_var': S.selWhy = !S.selWhy || !S.sel.length ? 'chosen by you' : /edited by you$|^chosen by you$/.test(S.selWhy) ? S.selWhy : S.selWhy + ', then edited by you'; S.sel = S.sel.indexOf(v) >= 0 ? S.sel.filter((x) => x !== v) : S.sel.concat([v]); render(); break;
    case 'sel_top': S.selWhy = 'the strongest instrument'; if (S.inst && S.inst.length) { const t0 = S.inst.slice().sort((a, b) => b.share - a.share)[0]; S.sel = [t0.id]; render(); } break;
    case 'sel_clear': S.selWhy = null; S.sel = []; render(); break;
    case 'det_on': S.detOn = S.detOn || {}; S.detOn[v] = S.detOn[v] === false; render(); break;   // Round 75g
    case 'sel_agree': { const pay = curPay(); if (!pay || !S.inst) break; const A = detAgreeSets(pay), j = Number(v); S.sel = Object.keys(A.cnt).filter((x) => A.cnt[x].length >= j); S.selWhy = j === 1 ? 'flagged by any of: ' + A.use.map((d) => d[1]).join(', ') : 'flagged by ' + (j === A.use.length ? 'all of' : j + ' or more of') + ': ' + A.use.map((d) => d[1]).join(', '); render(); break; }
    case 'sel_flag': { const pay = curPay(), inf = pay && detInfo(pay, v); S.selWhy = 'flagged by ' + ((DETECTORS.find((d) => d[0] === v) || [])[1] || v); if (inf && S.inst) { S.sel = inf.ids.filter((x) => S.inst.some((r) => r.id === x)); render(); } break; }
    case 'pair_figs': { const p = curPair(); if (!p) break; S.figs = S.figs || {}; S.figs[p.folder] = { busy: true }; render(); send('pair_figs', { folder: p.folder, have_plotly: !!window.Plotly }); break; }   // Round 109; Round 110: plotly.js is sent once
    case 'run_harm': { const p = curPair(); S.sensBusy = 'harm' + Number(v); render(); send('run_harm', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, action: Number(v), methods: sensMethods(p), params: S.params }); break; }   // Round 109
    case 'run_ties': { const p = curPair(); S.sensBusy = 'ties'; render(); send('run_ties', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, methods: sensMethods(p), params: S.params }); break; }
    case 'run_eaf': { const p = curPair(), ids = eafFlagged(p); if (!ids.length) break; S.sensBusy = 'eaf'; render(); send('run_sens', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: ids, kind: 'eaf', methods: sensMethods(p), params: S.params }); break; }   // Round 34
    case 'ldsc_run': { const pr = S.pairs[S.rp], val = (id) => { const e = document.getElementById(id); const x = e && e.value.trim() ? Number(e.value) : null; return x > 0 && x < 1 ? x : null; };
      const acc = ldrefState('ldsc', pr, S.ldsc[pr.folder]).accept; S.ldsc[pr.folder] = Object.assign({}, S.ldsc[pr.folder], { rows: [], msg: '', busy: true }); render(); send('ldsc', { folder: pr.folder, prev: [val('ldsc_prev_x'), val('ldsc_prev_y')], accept: acc }); break; }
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
    case 'to_pair': { const k = S.pairs.findIndex((p) => p.folder === v); if (k >= 0) { S.rp = k; render(); window.scrollTo(0, 0); } break; }
    case 'cmp_open': S.cmpOpen = Object.assign({}, S.cmpOpen || {}, { [v]: !(S.cmpOpen || {})[v] }); render(); break;   // Round 118 (I-73)
    case 'run_outliers': { const p = curPair(); S.outBusy = true; render(); send('run_outliers', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, params: S.params }); break; }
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
    case 'add_detectors': { const add = DETECTORS.map((d) => d[0]).filter((id) => S.methods.indexOf(id) < 0 && METHODS.some((m) => m.id === id && m.built)); S.methods = Array.from(new Set(S.methods.concat(pairRan(curPair())).concat(add))); startRun(true); break; }
    case 'restore_methods': { const e = (curPay() || {}).earlier; if (!e) break; S.methods = Array.from(new Set(S.methods.concat(pairRan(curPair())).concat(e.dropped.filter((id) => METHODS.some((m) => m.id === id && m.built))))); startRun(true); break; }   // Round 118 (I-76)   // Round 91
    case 'run_sens': { const p = curPair(); S.sensBusy = 'sens'; render(); send('run_sens', { folder: p.folder, ex: p.ex, out: p.out, pthr: p.pthr || null, remove: S.sel, why: S.selWhy || 'chosen by you', methods: sensMethods(p), params: S.params }); break; }
    case 'build_package': S.pkgBusy = true; S.pkg = null; render(); send('build_package', { items: S.xsel.filter((x) => (EXPORT_ITEMS.find((d) => d[0] === x) || [])[4]), width_mm: widthMm(), pub: S.pub }); break;
    case 'open_guide': send('open_guide', {}); break;
    case 'open_package': if (S.pkg && S.pkg.folder) send('open_package', { folder: S.pkg.folder }); break;
    case 'xpick': S.xsel = S.xsel.indexOf(v) >= 0 ? S.xsel.filter((x) => x !== v) : S.xsel.concat([v]); render(); break;
    case 'size': S.size = v; render(); break;
    case 'pub': S.pub = S.pub === v ? null : v; render(); break;
    case 'folder': send('open_folder'); break;
    case 'toggle': { const nv = !S.settings[v]; S.settings[v] = nv; send('set', { key: v, value: nv }); render(); break; }
    case 'folder_edit': S.editFolder = true; S.folderErr = null; focusId = 'folder'; render(); focusId = null; break;
    case 'folder_cancel': S.editFolder = false; S.folderErr = null; render(); break;
    case 'folder_pick': send('folder_pick', { start: (document.getElementById('folder') || {}).value || S.root }); break;
    case 'folder_save': send('set', { key: 'studies_root', value: (document.getElementById('folder') || {}).value || '' }); break;
    case 'ogw_tok_save': { const el = document.getElementById('ogw_tok'); const v = el ? el.value : ''; if (el) el.value = ''; if (!v.trim()) { S.ogw.tokMsg = { ok: false, text: 'Paste the token first.' }; render(); break; } const rm = document.getElementById('ogw_remember'); send('ogw_token_save', { token: v, remember: !!(rm && rm.checked) }); break; }
    case 'ogw_tok_remember': send('ogw_token_remember', { on: v === '1' }); break;   // Round 118 (I-96)
    case 'ogw_tok_clear': send('ogw_token_clear'); break;
    case 'ogw_tok_test': S.ogw.tokBusy = true; S.ogw.tokMsg = null; render(); send('ogw_token_test'); break;
    case 'ogw_cat_update': if (!S.ogw.busyCat) { S.ogw.busyCat = true; S.notice = null; render(); send('ogw_catalogue_update'); } break;
    case 'ogw_mr': S.ogw.mr = !S.ogw.mr; render(); ogwSearch(); break;
    case 'ogw_use_ex': case 'ogw_use_out': { const row = (S.ogw.res || []).find((x) => x.id === v); if (!row) break; const ex = a === 'ogw_use_ex'; const exps = libNewest((S.lib || []).filter(instrLib));
      S.ogw.panel = { role: ex ? 'exposure' : 'outcome', row: row, p: '5e-8', r2: '0.001', kb: '10000', pop: row.pop || 'EUR', exposure: exps.length ? exps[0].trait : '', proxies: true, rsq: '0.8', maf: '0.42', name: '', msg: '', where: 'server_live' }; render(); break; }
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
      V.name = g('vcf_name'); V.anc = g('vcf_anc') || V.anc; V.kind = g('vcf_kind') || V.kind; if (V.kind === 'binary') { V.ncase = g('vcf_nc'); V.ncontrol = g('vcf_nn'); } if (document.getElementById('vcf_n')) V.n = g('vcf_n');
      if (!V.name) { V.msg = 'Give the dataset a name.'; render(); break; }
      if (V.kind === 'binary' && !(/^[0-9]+$/.test(V.ncase) && /^[0-9]+$/.test(V.ncontrol))) { V.msg = 'Give the numbers of cases and controls (whole numbers). The Steiger test and the liability-scale analyses need them.'; render(); break; }
      V.busy = true; V.msg = ''; send('vcf_import', { name: V.name, ancestry: V.anc, kind: V.kind, ncase: V.ncase, ncontrol: V.ncontrol, n: V.n }); render(); break; }
    case 'ogw_hist': { const P = S.ogw.panel, h = P && !S.ogw.busyDl && (P.hist || [])[Number(v)]; if (!h) break; const el = document.getElementById('og_name'); if (el) P.name = el.value.trim();
      Object.assign(P, h.set); P.msg = ''; P.check = { sig: h.sig, ok: true, res: h.res }; render(); break; }
    case 'ogw_close': case 'ogw_close_bg': if (a === 'ogw_close_bg' && t !== e.target) break; if (!S.ogw.busyDl) { S.ogw.panel = null; render(); } break;
    case 'ogw_dl': { const P = S.ogw.panel; if (!P || S.ogw.busyDl) break; const q = ogwArgs(P); if (!q) break; const ex = P.role === 'exposure';
      if (ogwFresh(P) && P.check.ok) { S.ogw.busyDl = true; P.checking = false; render(); send(ex ? 'ogw_dl_exposure' : 'ogw_dl_outcome', q); break; }   // Round 111: the checked result is saved
      q.sig = ogwSig(P); S.ogw.busyDl = true; P.checking = true; render(); send(ex ? 'ogw_check_exposure' : 'ogw_check_outcome', q); break; }
    case 'diag': S.diagRun = null; send('diagnostics'); break;
  }
}
function onInput(e) {
  const t = e.target;
  if (t.id === 'f_name') S.imp.facts.name = t.value; else if (t.id === 'f_pmid') S.imp.facts.pmid = t.value.trim(); else if (t.id === 'f_unit') S.imp.facts.unit = t.value; else if (t.id === 'f_n') S.imp.facts.n = t.value; else if (t.id === 'f_ncase') S.imp.facts.ncase = t.value; else if (t.id === 'f_cr2') S.imp.facts.clump_r2 = t.value; else if (t.id === 'f_ckb') S.imp.facts.clump_kb = t.value; else if (t.id === 'f_cp') S.imp.facts.clump_p = t.value; else if (t.id === 'f_ncontrol') S.imp.facts.ncontrol = t.value; else if (t.id === 'f_tmpl') S.imp.tmplName = t.value;

  if (t.id === 'oq' || t.id === 'ogw_minn') { if (t.id === 'oq') S.ogw.q = t.value; else S.ogw.minN = t.value; clearTimeout(S._ogwT); S._ogwT = setTimeout(ogwSearch, 250); return; }
  if (t.id && t.id.indexOf('ovl_') === 0 && S.ovl) { const m = /^ovl_(pct|note)_(\d+)$/.exec(t.id), it = m && S.ovl.items[Number(m[2])]; if (it) { it[m[1]] = t.value; if (m[1] === 'pct') { focusId = t.id; render(); focusId = null; } } return; }
  if (t.id === 'nm') S.name = t.value; else if (t.id === 'aim') S.aim = t.value;
  else if (t.id === 'q') { S.q = t.value; focusId = 'q'; render(); focusId = null; }
  else if (t.id === 'sq') { S.sq = t.value; focusId = 'sq'; render(); focusId = null; }
  else if (t.id === 'lq') { S.lq = t.value; focusId = 'lq'; render(); focusId = null; }
  else if (t.id === 'pj_name' && S.pj) S.pj.name = t.value;
  else if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t); if (sch && isFinite(val) && val >= sch.min && val <= sch.max) { S.params[k] = val; } }
  else if (t.getAttribute && t.getAttribute('data-prev')) { const id = t.getAttribute('data-prev'), v = parseFloat(String(t.value).replace(',', '.')) / 100; sameGwas(id).forEach((k) => { if (prevOk(v)) S.prev[k] = v; else delete S.prev[k]; }); }
}
function paramVal(t) { const v = parseFloat(t.value); return t.getAttribute('data-pct') ? Math.round(v * 10) / 1000 : v; }
function onChange(e) { const t = e.target; if (t.getAttribute && t.getAttribute('data-mvc') != null && S.mvc) { S.mvc.cols[Number(t.getAttribute('data-mvc'))] = t.value; render(); return; } if (t.getAttribute && t.getAttribute('data-prev')) { if (String(t.value).trim() && !prevOk(S.prev[t.getAttribute('data-prev')])) S.notice = { kind: 'err', msg: 'The prevalence must be a percentage above 0 and below 100, for example 6.2.' }; render(); return; } if (t.id === 'og_where' || t.id === 'og_pop' || t.id === 'og_p' || t.id === 'og_r2' || t.id === 'og_kb' || t.id === 'og_exp' || t.id === 'og_prox' || t.id === 'og_rsq' || t.id === 'og_maf') { ogwPanelSync(); return; } if (t.id === 'ogw_pop' || t.id === 'ogw_kind') { if (t.id === 'ogw_pop') S.ogw.pop = t.value; else S.ogw.kind = t.value; ogwSearch(); return; } if (t.getAttribute && t.getAttribute('data-map')) { const r = t.getAttribute('data-map'); S.imp.mapping[r] = t.value; S.imp.conf[r] = undefined; render(); return; } if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t); if (sch && !(isFinite(val) && val >= sch.min && val <= sch.max)) { const pc = t.getAttribute('data-pct'); S.notice = { kind: 'err', msg: sch.label + ' must be between ' + (pc ? sch.min * 100 + '%' : sch.min) + ' and ' + (pc ? sch.max * 100 + '%' : sch.max) + '. The previous value was kept.' }; } render(); } }
// Round 83: a study whose analyses are running is parked when another study is opened: its screen state is kept, the engine's news
// about it (tagged with its name) is filed into it while it is away, and opening it again shows it as it is, the run still going.
const STUDY_KEYS = ['study', 'name', 'aim', 'prereg', 'kind', 'overlap', 'ovl', 'pairs', 'ex', 'out', 'med', 'medRes', 'bcml', 'bcmlErr', 'steiger', 'loo', 'methods', 'prev', 'params', 'mvcov', 'mvc', 'payloads', 'sens', 'outl', 'outBusy', 'inst', 'sel', 'facts', 'factsBusy', 'run', 'pkg', 'pkgBusy', 'maxStep', 'sensBusy', 'sensLast', 'lkBusy', 'medBusy', 'revBusy', 'mvBusy', 'factErr', 'revErr', 'revNote', 'revFailed', 'feas', 'oprepBusy', 'cmp', 'cmpBusy', 'lives', 'rp', 'ldsc', 'lhc', 'lhcW', 'mrlap', 'apss', 'cause', 'fullst', 'mvrev', 'mvsel', 'ldacc', '_deferred'];
const PAIR_CACHES = ['ldsc', 'lhc', 'lhcW', 'mrlap', 'apss', 'cause', 'fullst', 'mvrev', 'mvsel', 'ldacc'];   // keyed by pair folder: P01_... exists in many studies
function studySnap() { const o = {}; STUDY_KEYS.forEach((k) => { o[k] = S[k]; }); return o; }
function studyLoad(o) { STUDY_KEYS.forEach((k) => { S[k] = o[k]; }); }
function studyBusy() { const ld = (x) => Object.keys(x || {}).some((f) => x[f] && x[f].busy);
  return !!((S.run && S.run.state !== 'done') || S.sensBusy || S.outBusy || S.pkgBusy || S.cmpBusy || S.medBusy || S.revBusy || S.mvBusy || S.factsBusy || ld(S.ldsc)); }
// news for a study that is not open: filed into its parked state (nothing is drawn, requests wait until it is open again)
function inStudy(name, fn) { const P = (S.parked || {})[name]; if (!P) return false; const cur = studySnap(); studyLoad(P); S._quiet = true;
  try { fn(); } finally { S.parked[name] = studySnap(); S._quiet = false; studyLoad(cur); } return true; }
function route(m) {
  if (!m || !m._study || !S.study || m._study === S.study.name) { handle(m); return; }
  if (!inStudy(m._study, () => handle(m))) return;
  const P = S.parked[m._study];
  if (m.t === 'run_queue_done') { S.notice = { kind: 'ok', msg: '"' + m._study + '": the run ' + (m.stopped ? 'was stopped' : 'finished') + ' (' + ((P.run && P.run.done) || 0) + ' of ' + ((P.run && P.run.total) || 0) + ' pairs saved). Open the study to see the results.' }; render(); }
  else if (/_done$/.test(m.t) || m.t === 'mediation' || m.t === 'bidir_cml' || m.t === 'ldsc') { if (S.screen === 'home' || S.screen === 'studies') render(); }
}
function applyStudy(m) {
  S.parked = S.parked || {};
  // Round 97: back to the study that is still loaded (via Home or Studies): keep what was chosen but not yet saved, and a Check in progress
  if (S.study && S.study.name === m.name && !(S.parked || {})[m.name] && (studyBusy() || ((S.pairs || []).length && !(S.pairs || []).some((p) => p.folder) && !(m.pairs || []).length))) { Object.assign(S.payloads, m.payloads || {}); S._kept = true; return false; }
  if (S.study && S.study.name !== m.name && studyBusy()) S.parked[S.study.name] = studySnap();
  const P = S.parked[m.name]; delete S.parked[m.name];
  if (P) { studyLoad(P); Object.assign(S.payloads, m.payloads || {}); S.study = { name: m.name, dir: m.dir }; const d = S._deferred || []; S._deferred = []; d.forEach((x) => send(x[0], x[1])); Object.keys(S.lives || {}).forEach((g) => { const L = S.lives[g], c = L && L.lines[L.lines.length - 1]; if (c) L.typed = c.msg.length; }); liveTick(); return true; }   // Round 90: its boxes complete and their clocks running again
  if (!S.study || S.study.name !== m.name) prepReset();   // Round 116 (I-40)
  PAIR_CACHES.forEach((k) => { S[k] = {}; }); S.lives = {}; S.sensBusy = false; S.outBusy = false; S.lkBusy = false; S.eafBusy = null;   // Round 116 (I-5): a busy flag never follows into another study
  S.study = { name: m.name, dir: m.dir }; S.root = m.root || S.root; S.overlap = Array.isArray(m.overlap) ? {} : (m.overlap || {}); S.ovl = null;
  const plan = m.plan || {}; S.name = m.name; S.aim = plan.aim || ''; S.prereg = !!plan.prereg; S.kind = plan.kind || 'basic';
  const same = (p, d) => JSON.stringify(p.ex) === JSON.stringify(d.ex) && JSON.stringify(p.out) === JSON.stringify(d.out) && !!p.rev === !!d.rev;
  const pairs = (m.pairs || []).concat((m.design || []).filter((d) => !(m.pairs || []).some((p) => same(p, d))));   // Round 108: pairs of the last run not yet saved
  S.pairs = pairs.map((p) => ({ ex: p.ex, out: p.out, exName: p.exName, outName: p.outName, folder: p.folder, pthr: p.pthr || null, rev: !!p.rev, mv: !!p.mv, exNames: p.exNames || null, med: p.med || null, ledger: p.ledger || null, build: p.build || null }));
  S.ex = Array.from(new Set([].concat.apply([], S.pairs.filter((p) => !p.rev).map((p) => [].concat(p.ex))))); S.out = Array.from(new Set(S.pairs.filter((p) => !p.rev).map((p) => p.out)));
  const md = S.pairs.find((p) => p.med); S.medRes = null; S.med = [];   // Round 57: a mediation study is rebuilt from its steps
  S.bcml = null; if (S.kind === 'bidir' && S.pairs.some((p) => p.rev && p.folder)) send('bidir_cml', {});
  if (md) { S.ex = [md.med.x]; S.out = [md.med.y]; S.med = [].concat(md.med.ms || []); if (S.pairs.some((p) => p.folder)) send('mediation', { ci: 0.95 }); }
  if (pairs.length && pairs[0].methods) { S.steiger = pairs[0].methods.indexOf('steiger') >= 0; S.loo = pairs[0].methods.indexOf('loo') >= 0; S.methods = Array.from(new Set([].concat.apply([], pairs.map((p) => p.methods || [])))).filter((x) => x !== 'steiger' && x !== 'loo' && kindMethods().some((m) => m.id === x)); }
  else { S.steiger = true; S.loo = true; S.methods = defMethods(S.kind); }
  // Round 118 (I-72): the outlier detectors run by default in every study, older ones too, unless the analyst turned them off
  S.detOff = [].concat(m.det_off || []); if (S.kind !== 'multi') S.methods = Array.from(new Set(S.methods.concat(DET_IDS.filter((id) => S.detOff.indexOf(id) < 0))));   // Round 116: a study with no saved methods starts from the defaults
  S.prev = {}; pairs.forEach((p) => { const pv = p.prev || {}; if (prevOk(pv.x)) S.prev[p.ex] = pv.x; if (prevOk(pv.y)) S.prev[p.out] = pv.y; }); S.params = Object.assign({}, PARAM_DEFAULTS, pairs.length && pairs[0].params ? pairs[0].params : {}); if (pairs.length && !pairs[0].params && pairs[0].ci) S.params.ci_level = pairs[0].ci;   // Round 116: never the previous study's values
  S.mvcov = m.mvcov || []; S.mvc = null; S.mvov = {}; S.mvfull = {}; S.mvoPrefilled = false; S.mvoConf = null; S.ovlConf = []; S.mvoAsked = false; S.mvoBusy = null; S.mvoTried = {}; S.mvoMsg = {}; S.mvoOpen = false; S.valid = null; S.validAsked = false; S.validBusy = false; S.validOpen = false; S.payloads = m.payloads || {}; if (typeof calLearn === 'function') Object.keys(S.payloads).forEach((f) => calLearn(S.payloads[f])); S.sens = m.sens || []; S.outl = {}; (m.outliers || []).forEach((o) => { S.outl[o.parent] = o; }); S.outBusy = false; S.sensLast = {}; S.inst = null; S.sel = []; S.facts = null; S.factsBusy = false; S.run = null; S.pkg = null; S.pkgBusy = false;
  S.maxStep = pairs.length ? (Object.keys(S.payloads).length ? 6 : 1) : 0;
}
function handle(m) {
  // Round 116 (I-40): a preparation result for a study that is no longer open is dropped; a parked study prepares again when it is back
  if (PREP_EVS.indexOf(m.t) >= 0 && m.sid != null && m.sid !== sidNow()) { const P = (S.parked || {})[m.sid]; if (P) { ['revBusy', 'mvBusy', 'medBusy', 'oprepBusy', 'factsBusy'].forEach((k) => { P[k] = false; }); P.facts = null; } return; }
  switch (m.t) {
    case 'ld': S.ld = m.status; if (S.ld && S.ld.job && S.ld.job.pops != null && !Array.isArray(S.ld.job.pops)) S.ld.job.pops = [S.ld.job.pops]; ldPoll(); render(); break;   // one ancestry arrives as a string
    case 'ld_found_unpacked': S.ldUnp = Object.assign({}, S.ldUnp, { busy: false, items: m.items || [] }); render(); break;
    case 'ld_copy_err': S.ldUnp = Object.assign({}, S.ldUnp, { err: m.msg }); break;
    case 'ld_found': S.ldFile = Object.assign({}, S.ldFile, { busy: false, items: m.items || [] }); render(); break;
    case 'ld_file_err': S.ldFile = Object.assign({}, S.ldFile, { err: m.msg }); break;
    case 'init': S.version = m.version || ''; S.ld = m.ld || null; ldPoll(); S.fgjobs = [].concat(m.fgjobs || []); fgPoll(); S.lib = m.library || []; S.tmpls = m.templates || []; S.settings = m.settings; S.theme = m.settings.theme; S.studies = m.studies; S.projects = [].concat(m.projects || []); S.hidN = m.hidden || S.hidN; S.cat = m.catalogue; S.schemas = m.schemas; S.root = m.root; S.diag = m.diag; if (typeof calInit === 'function') calInit(m.speed); go(m.settings.setup_done ? 'home' : 'setup'); break;
    case 'removed': { onLists(m); const i = m.info, bin = binName(), what = i.kind === 'studies' ? plural(i.names.length, 'study', 'studies') : plural(i.names.length, 'dataset'); S.rm = null; S.pick[i.kind] = {}; if (i.kind === 'studies') stClosed(i.names);
      toastAdd({ warn: !!i.delete, ms: (i.seconds || 10) * 1000, text: what + ' removed', sub: (sec) => i.delete ? 'The folders go to the ' + bin + ' in ' + sec + ' s' : 'Folders kept on your computer · undo within ' + sec + ' s', undo: () => send('remove_undo', { token: i.token }) }); render(); break; }
    case 'remove_undone': onLists(m); if (m.info && m.info.ok) toastAdd({ text: 'Brought back', ms: 3000 }); else S.dialog = { title: 'Too late to undo', body: 'The removal had already finished. Folders moved to the ' + binName() + ' can be put back from there.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; render(); break;
    case 'removed_done': onLists(m); if (m.info && (m.info.failed || []).length) S.dialog = { title: 'Some folders were not moved', body: (m.info.msg || []).join('\n\n') + '\n\nThey stay removed from MR Studio, and their folders are where they were.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; render(); break;
    case 'unhidden': onLists(m); toastAdd({ text: 'Brought back ' + plural((m.info.names || []).length, m.info.kind === 'studies' ? 'study' : 'dataset', m.info.kind === 'studies' ? 'studies' : 'datasets'), ms: 3000 }); render(); break;
    case 'hidden_list': if (S.hid) { S.hid.studies = m.studies || []; S.hid.library = m.library || []; S.hid.items = true; if (!((S.hid.kind === 'studies' ? S.hid.studies : S.hid.library).length)) S.hid = null; render(); } break;
    case 'remove_preview': if (S.rm && S.rm.kind === m.kind) { S.rm.items = m.items || []; render(); } break;
    case 'studies': onLists(m); onStudiesInfo(m.info); if (m.info || S.screen === 'home' || S.screen === 'studies') render(); break;
    case 'study_created': pendLoad(); if (S.pend['s:' + m.name]) { delete S.pend['s:' + m.name]; pendSave(); } S.selGone = null; applyStudy(m); S.studies = m.studies || S.studies; go('data'); break;
    case 'study_opened': { const w = S._opening; S._opening = null; if (!w || w.name !== m.name || w.nav !== (S._nav || 0)) break; }   // not (or no longer) waited for
      if (m.orphan && m.orphan.length) S.dialog = { title: 'An analysis is still finishing', body: 'The pair ' + m.orphan.map((o) => o.pair + ' (started at ' + o.started + ')').join(', ') + ' was being calculated when MR Studio was closed. It keeps running in the background and is saved when it ends; a message appears then.\n\nPairs that had not started yet were not run. When the message appears, go to Run and press Run analysis: the pairs already saved are reused and only the rest are calculated.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] };   // Round 107
      if (applyStudy(m) && S.run && S.run.state !== 'done') { go('run'); break; } if (S._kept) { S._kept = false; go(S._stepScreen || 'data'); break; } if (m.to === 'results' || (m.to === 'auto' && Object.keys(S.payloads).length)) { S.rp = 0; go('results'); } else if (m.to === 'auto' && S.pairs.length) go('data'); else go(S.pairs.length ? 'data' : 'question'); break;
    case 'validation': S.validBusy = false; S.valid = { rows: m.rows || [], msg: m.msg || '' }; if (S.screen === 'check') render(); break;   // Round 116 (I-23)
    case 'mv_overlap': { const ov = m.ov && !Array.isArray(m.ov) ? m.ov : {}; S.mvov = {}; Object.keys(ov).forEach((k) => { S.mvov[k] = ov[k]; }); S.mvfull = {}; (m.full || []).forEach((f) => { S.mvfull[f.key] = f; });   // Round 116
      if (m.corr_key) { S.mvoBusy = null; S.mvoMsg = S.mvoMsg || {}; if (m.msg) S.mvoMsg[m.corr_key] = m.msg; else delete S.mvoMsg[m.corr_key]; }
      else if (m.msg) S.mvoErr = m.msg; else S.mvoErr = '';
      // Round 118 (I-106): the answer given on the Check step for the same two GWAS is the starting answer here
      S.mvprior = m.prior && !Array.isArray(m.prior) ? m.prior : {}; S.ovlConf = [].concat(m.conflicts || []);
      { const pre = mvoPairs().filter((x) => !S.mvov[x.k] && (S.mvprior[x.k] === 'some' || S.mvprior[x.k] === 'none')); if (pre.length && !S.mvoPrefilled) { S.mvoPrefilled = true; send('mv_overlap_save', { items: pre.map((x) => ({ a: x.a, b: x.b, answer: S.mvprior[x.k] })), pairs: mvoPairs().map((x) => [x.a, x.b]) }); } }
      mvoAuto(); if (S.valid && !S.validBusy) valAsk(); if (S.screen === 'check' || S.screen === 'methods') render(); break; }
    case 'overlap': S.overlap = Array.isArray(m.overlap) ? {} : (m.overlap || {}); S.ovl = null; if (S.facts) send('feas', { params: S.params, kind: S.kind }); if (S.screen === 'check') render(); break;
    case 'med_ready': { const r = m.r || {}; S.revErr = S.revErr || []; S.revNote = S.revNote || [];
      (S.pairs || []).forEach((p) => { if (!p.med) return; p.medReady = true; if (!r.ok) return; const ms = [].concat(p.med.ms), mo = [].concat(r.m_out || []), mi = [].concat(r.m_inst || []);
        if (p.med.m != null) { const j = ms.indexOf(p.med.m); if (j >= 0) { p.med.m_out = mo[j]; p.med.m_inst = mi[j]; } } p.med.ms_inst = mi;
        if (p.med.role === 'total' && r.y_tot && r.y_tot !== p.out) { p.out = r.y_tot; p.outName = r.y_tot.replace(/^lib:/, ''); p.med.y_tot = r.y_tot; } });   // Round 97: the total effect uses the outcome looked up for the exposure
      if (r.ok) (r.notes || []).forEach((n) => S.revNote.push('Mediation: ' + n + '.')); else { S.revErr.push(r.msg); (S.pairs || []).forEach((p) => { if (p.med) p.revFail = r.msg; }); prepFailOut(); }   // Round 78
      S.medBusy = false; S.factsBusy = false; S.facts = null; go(S.screen); break; }   // Round 72e: continue to the checks
    case 'mv_ready': { const un = (S.pairs || []).filter((p) => p.mv && !p.mvReady && [].concat(p.ex).every(isLib)); S.revErr = S.revErr || []; S.revNote = S.revNote || [];
      (m.rows || []).forEach((r, i) => { const p = un[i]; if (!p) return; p.mvReady = true; if (r.ok) { if (r.note) S.revNote.push(p.exName + ' → ' + p.outName + ': ' + r.note + '.'); } else { S.revErr.push(r.msg); p.revFail = r.msg; } }); prepFailOut();   // Round 78
      S.mvBusy = false; S.factsBusy = false; S.facts = null; go(S.screen); break; }   // Round 72e: continue to the checks
    case 'out_ready': { const un = outUnprepared(); S.revErr = S.revErr || []; S.revNote = S.revNote || [];   // Round 88
      (m.rows || []).forEach((r, i) => { const p = un[i]; if (!p) return; p.outReady = true;
        if (r.ok) { if (r.out && r.out !== p.out) { const was = p.outName; p.out = r.out; if (r.outName) p.outName = r.outName; if (r.note) S.revNote.push(p.exName + ' → ' + was + ': ' + r.note + '.'); } }
        else { S.revErr.push(r.msg); p.revFail = r.msg; } });
      const seen = {}; S.pairs = S.pairs.filter((p) => { if (p.rev || p.mv || p.med) return true; const k = JSON.stringify([p.ex, p.out]); if (seen[k]) { S.revNote.push(p.exName + ' → ' + p.outName + ' appeared twice after the lookup and is kept once.'); return false; } seen[k] = 1; return true; });
      prepFailOut(); S.oprepBusy = false; S.factsBusy = false; S.facts = null; go(S.screen); break; }
    case 'bidir_ready': { const un = (S.pairs || []).filter((p) => p.rev && !p.revReady); S.revErr = []; S.revNote = [];
      (m.rows || []).forEach((r, i) => { const p = un[i]; if (!p) return; p.revReady = true;
        if (r.ok) { p.ex = r.ex; p.out = r.out; if (r.exName) p.exName = r.exName; if (r.outName) p.outName = r.outName; if (r.note) S.revNote.push(p.exName + ' → ' + p.outName + ': ' + r.note + '.'); }
        else { S.revErr.push(r.msg); p.revFail = r.msg; } });
      // Round 78: a reverse pair that could not be prepared leaves the study (it would otherwise run on the forward pair's datasets) until Try again
      prepFailOut();
      S.revBusy = false; S.factsBusy = false; S.facts = null; go(S.screen); break; }   // Round 72e: continue to the checks
    case 'facts': S.factsBusy = false; liveEnd('check'); S.factErr = Array.from(new Set(m.facts.filter((f) => f.error).map((f) => f.error).concat(S.revErr || []))); S.facts = m.facts.filter((f) => !f.error); S.feas = m.feas || null; if (S.screen === 'methods' || S.screen === 'check') render(); break;   // Round 75d: narration ends; Round 78: a comment had swallowed this whole line
    case 'feas': S.feas = m.feas || null; if (S.screen === 'methods') render(); break;
    case 'pair_done': { const r = S.run; if (!r) break; const p = S.pairs[m.i]; if (!m.reused) { r.times.push(m.secs != null ? m.secs : (Date.now() - r.t0) / 1000); (r.ests = r.ests || []).push(estPairSecs(S.methods, p)); } r.results[m.i] = { ok: m.ok, finished: m.finished, secs: m.secs };   // Round 80: times measured by the engine
      if (Date.now() - (S._beat || Date.now()) > 5000) { const sl = clock24(new Date(S._beat)), wk = clock24(new Date()); r.asleep = 'The window was asleep (for example, the screen was locked) from ' + sl + ' to ' + wk + '. The engine carried on: ' + (r.asleepPairs = (r.asleepPairs || []).concat(['pair ' + (m.i + 1) + (m.ok ? ' finished at ' + m.finished : ' stopped at ' + m.finished)])).join(', ') + '.'; S._asleepUntil = Date.now() + 2000; } else if (S._asleepUntil && Date.now() < S._asleepUntil) { r.asleepPairs.push('pair ' + (m.i + 1) + (m.ok ? ' finished at ' + m.finished : ' stopped at ' + m.finished)); r.asleep = r.asleep.replace(/The engine carried on: .*$/, 'The engine carried on: ' + r.asleepPairs.join(', ') + '.'); }
      if (m.ok) { p.folder = m.folder; S.payloads[m.folder] = m.payload; if (typeof calLearn === 'function') calLearn(m.payload); if (!m.reused) replayLearn(r); else { r.rpT = null; r.ph = null; } if (m.left_out) r.log.push('Pair ' + (m.i + 1) + ': ' + m.left_out); if (!p.ledger) { const fz = (S.facts || []).find((x) => x.ex_id === p.ex && x.out_id === p.out); if (fz && fz.ledger) p.ledger = fz.ledger; } /* Round 34: the instrument record right after a run, not only after reopening */ r.log.push((m.finished ? m.finished + '  ' : '') + 'Pair ' + (m.i + 1) + ': ' + (m.reused ? 'nothing changed, saved results reused' : 'done') + (m.payload.replay ? ', replay ' + m.payload.replay.status : '')); } else { r.failed++; r.log.push('Pair ' + (m.i + 1) + ' failed: ' + String(m.msg).replace(/\s+/g, ' ')); }
      r.done = r.results.filter((x) => x && x.ok).length; r.busy = false; r.i = r.stopped ? r.total : m.i + 1; if (r.done) S.maxStep = Math.max(S.maxStep, 6); if (!r.stopped && !r.paused && r.i < r.total) runMark(r.i, m.finished); render(); break; }
    case 'run_queue_done': if (S.run) { if (m.stopped) S.run.stopped = true; if (!m.paused) runFinish(); } break;   // Round 75f
    case 'package_done': S.pkgBusy = false; liveEnd('publish'); S.pkg = m.ok ? { ok: true, fonts: !!m.fonts, folder: m.folder, files: m.files || [], notes: (m.notes || []).concat(m.strobe ? ['STROBE-MR checklist: ' + m.strobe.filled + ' items filled from your study, ' + m.strobe.partly + ' partly filled, ' + m.strobe.author + ' for you to write. Add page and line numbers before submission.'] : []), simulated: !!m.simulated } : { ok: false, msg: m.msg }; render(); break;
    case 'rstudio': if (m.opened) { if (!S.rsNote) { S.rsNote = true; S.dialog = { title: 'Sent to RStudio', body: 'VERIFY_IN_R.R is opening in RStudio. Click the Source button at the top right of the script. It runs your saved scripts on a copy and tells you whether every number matches MR Studio. You do not need to copy anything or set a working folder, and your saved results are never changed.\n\nIf RStudio shows "Error while opening file", it is usually stuck after a long session: quit it with Cmd+Q (Ctrl+Q on Windows) and click the button again.', buttons: [{ label: 'Close', a: 'dialog_close', primary: true }] }; render(); } } else if (!m.opened) { S.dialog = { title: 'RStudio was not found', body: 'MR Studio looked in the usual places and did not find RStudio. The check is a normal R file (shown below), so you can open it in any editor and run it in any R: source it and it does the rest. It writes only into its own new folder, so your saved results are not changed.', mono: m.script, buttons: [{ label: 'Close', a: 'dialog_close' }, { label: 'Open the check script in a text editor', a: 'open_script', v: (curPair() || {}).folder, primary: true }] }; render(); } break;
    case 'compare': S.cmp = m; S.cmpBusy = null; render(); break;
    case 'instruments': if (curPair() && m.folder === curPair().folder) { S.inst = m.rows; if (S.screen === 'outliers') render(); } break;
    case 'outliers_done': S.outBusy = false; liveEnd('outliers'); if (m.ok) { S.outl[m.parent] = m.res; (m.recs || []).forEach((rec) => { S.sens = S.sens.filter((x) => !(x.parent === rec.parent && JSON.stringify(x.remove) === JSON.stringify(rec.remove))).concat([rec]); }); Object.assign(S.payloads, m.payloads || {}); S.notice = { kind: 'ok', msg: 'Done. Each eligible set is saved as its own sensitivity analysis with its scripts and replay check. Review the rule\'s choice below.' }; } else { S.notice = { kind: 'err', msg: m.msg }; } render(); break;
    case 'outlier_lookup_done': S.lkBusy = false; if (m.ok) S.outl[m.parent] = m.res; else S.notice = { kind: 'err', msg: m.msg }; render(); break;
    case 'outliers_chosen': S.outl[m.parent] = m.res; render(); break;
    case 'full_status': S.fullst = S.fullst || {}; S.fullst[m.folder] = { ok: !!m.ok, why: m.why || '' }; render(); break;
    case 'mv_review': S.mvrev = S.mvrev || {}; S.mvrev[m.folder] = m.error ? { error: m.error } : { rows: m.rows || [], lasso: m.lasso || [], q_total: m.q_total, df: m.df, n: m.n }; render(); break;
    case 'sens_done': { const par = (m.ok && m.rec && m.rec.parent) || (curPair() || {}).folder || ''; S.sensLast = Object.assign({}, S.sensLast); S.sensLast[S.sensBusy + '|' + par] = { kind: S.sensBusy, ok: !!m.ok, msg: m.msg || '', folder: m.ok ? m.rec.folder : null, label: m.ok ? m.rec.label : '' }; } S.sensBusy = false; liveEnd('sens'); if (m.ok) { S.sens = S.sens.filter((x) => !(x.parent === m.rec.parent && x.kind === m.rec.kind && JSON.stringify(x.remove) === JSON.stringify(m.rec.remove))).concat([m.rec]); S.payloads[m.rec.folder] = m.payload; calLearn(m.payload); const fl = [].concat((m.payload && m.payload.failed) || []); S.notice = { kind: 'ok', msg: 'Done: ' + (m.rec.label || 'the sensitivity analysis') + '. It is saved in its own folder, with its scripts and replay check, and its row is in the Comparison table.' + (fl.length ? ' Did not finish: ' + fl.map((f) => (f.method_name || f.method) + ', ' + (f.reason || 'it stopped with an error')).join('; ') + '.' : '') }; } else { S.notice = { kind: 'err', msg: m.msg }; } render(); break;
    case 'eaf_filled': S.eafBusy = null; S.lib = m.items || S.lib; if (m.catalogue) S.cat = m.catalogue; S.notice = { kind: 'ok', msg: m.note }; S.facts = null; if (S.screen === 'check') go('check'); else render(); break;   // Round 116 (I-26): the Check is rebuilt with the new frequencies
    case 'library': S.lib = m.items || []; S.tmpls = m.templates || []; if (m.catalogue) S.cat = m.catalogue; if (S.screen === 'library') render(); break;
    case 'import_head': { if (!S.imp) S.imp = impNew(); const I = S.imp; I.busy = false; I.head = { name: m.name, size: m.size, sep: m.sep, columns: m.columns, rows: m.rows }; I.mapping = {}; I.conf = {}; I.why = {};
      Object.keys(m.suggest || {}).forEach((k) => { I.mapping[k] = m.suggest[k].column; I.conf[k] = m.suggest[k].confidence; I.why[k] = m.suggest[k].why; });
      I.facts.frq = I.mapping.eaf ? 'eaf' : 'none'; I.tmpl = m.template || null; S.notice = null; I.step = 2;
      const hn = m.hints || {}; ['frq', 'p_scale', 'scale', 'build', 'eaf_fill'].forEach((k) => { if (hn[k]) I.facts[k] = hn[k]; }); I.hints = hn;   // Round 77: suggested from the headings, shown and changeable
      I.head.notes = [].concat(m.notes || []); I.head.sheets = m.sheets ? [].concat(m.sheets) : null; I.head.sheet = m.sheet || null; render(); break; }
    case 'import_error': if (S.imp) S.imp.busy = false; S.notice = { kind: 'err', msg: m.msg }; render(); break;
    case 'import_report': if (S.imp) { S.imp.report = { ok: m.ok, errors: [].concat(m.errors || []), warnings: [].concat(m.warnings || []), changes: [].concat(m.changes || []), stats: m.stats || {} }; render(); } break;
    case 'import_saved': if (S.imp) { S.imp.saving = false; S.imp.saved = { rec: m.rec, template: m.template }; } if (m.rec && m.rec.trait) pendAdd(m.rec.trait, m.rec.role || (m.rec.facts || {}).role, (S.imp && S.imp.fromKey) || S.backKey); S.lib = m.items || []; S.tmpls = m.templates || []; if (m.catalogue) S.cat = m.catalogue; render(); break;
    case 'study_open_failed': S._opening = null; S.dialog = { title: 'This study could not be opened', body: m.msg + '\n\nNothing was changed. You can look at the folder yourself, or start a new study.', mono: S.root + '/' + m.name, danger: true, buttons: [{ label: 'Close', a: 'dialog_close' }, { label: 'Show folder', a: 'study_folder', v: m.name, primary: true }] }; render(); break;
    case 'bidir_cml': liveEnd('results'); S.bcml = m.rows || []; S.bcmlErr = m.errors || {}; render(); break;
    case 'ldsc': S.ldsc = S.ldsc || {}; S.ldsc[m.folder] = { rows: m.rows || [], msg: m.msg || '', text: m.text || '', anc: m.anc || null, ldref: m.ldref || null }; render(); break;
    case 'ldsc_ref': S.ldscRef = m.status; ldscPoll(); render(); break;
    case 'cause': S.cause = S.cause || {}; S.cause[m.folder] = { rows: m.rows || [], msg: m.msg || '', job: m.job || {}, panel: !!m.panel, anc: m.anc || null, ldref: m.ldref || null, ties: m.ties || '' }; causePoll(m.folder); render(); break;
    case 'mrapss': S.apss = S.apss || {}; S.apss[m.folder] = { rows: m.rows || [], msg: m.msg || '', job: m.job || {}, ldsc_official: !!m.ldsc_official, panel: !!m.panel, anc: m.anc || null, ldref: m.ldref || null }; mrapssPoll(m.folder); render(); break;
    case 'mrlap': S.mrlap = S.mrlap || {}; S.mrlap[m.folder] = { rows: m.rows || [], msg: m.msg || '', job: m.job || {}, ldsc_official: !!m.ldsc_official, anc: m.anc || null, ldref: m.ldref || null }; mrlapPoll(m.folder); render(); break;
    case 'lhcmr': S.lhc = S.lhc || {}; S.lhc[m.folder] = { rows: m.rows || [], msg: m.msg || '', status: m.status || {}, anc: m.anc || null, text: m.text || '', options: m.options || [], memory: m.memory || {} }; lhcPoll(m.folder); render(); break;
    case 'mediation': liveEnd('results'); S.medRes = (m.rows && m.rows.length) ? { rows: m.rows, spec: m.spec } : null; render(); break;
    case 'mvcov_head': { const cols = m.columns || [], lc = (x) => String(x).toLowerCase(); S.mvc = { name: m.name, columns: cols, busy: false,
      cols: S.ex.map((e) => { const n = lc((((S.cat && S.cat.exposures) || []).find((x) => x.id === e) || {}).name || e); return cols.find((c) => lc(c) === n || lc(c) === lc(e)) || ''; }) }; S.notice = null; render(); break; }
    case 'mvcov_error': S.mvc = null; err(m.msg); break;
    case 'mvcov_saved': S.mvcov = m.mvcov || []; S.mvc = null; render(); break;
    case 'error': if (S.pj) { S.pj.err = m.msg; render(); break; } if (S.rm && S.rm.busy) { S.rm.busy = false; S.rm.err = m.msg; render(); break; }   // Round 115: shown in the open window
      if (/^A run is already going on in /.test(m.msg || '') && S.run && !(S.run.results || []).some((x) => x)) { S.run = null; liveEndAll('run'); go('methods'); err(m.msg); break; }   // Round 83: one study runs at a time
      liveEndAll(S.run && S.run.state === 'running' ? 'run' : null); if (S.mvc) S.mvc.busy = false; S.sensBusy = false; S.outBusy = false; S.lkBusy = false; S.eafBusy = null; if (S.imp) S.imp.saving = false; err(m.msg); break;
    case 'ogw_state': S.ogw.token = m.token || { set: false }; S.ogw.cat = m.catalogue || { have: false }; S.ogw.offline = !!m.offline; if (S.screen === 'library' || S.screen === 'settings' || S.screen === 'setup') render(); break;
    case 'ogw_token': S.ogw.tokBusy = false; if (m.ok) S.ogw.token = m.token || { set: false }; S.ogw.tokMsg = { ok: !!m.ok, text: m.msg }; render(); break;
    case 'pair_figs': S.figs = S.figs || {}; if (m.plotly_js && !window.Plotly) { const sc = document.createElement('script'); sc.textContent = [].concat(m.plotly_js).join(''); document.head.appendChild(sc); }   // Round 110: plotly.js of the R package plotly, offline
      S.figs[m.folder] = m.ok ? { figs: m.figs || [], inter: m.inter || [] } : { msg: m.msg }; render(); break;   // Round 109
    case 'power_res': S.pw = S.pw || {}; S.pw.busy = false; if (m.ok) { S.pw.res = m.res; S.pw.msg = ''; } else S.pw.msg = m.msg; render(); break;   // Round 109
    case 'ogw_token_tested': S.ogw.tokBusy = false; S.ogw.tokMsg = { ok: !!m.ok, text: m.msg }; render(); break;
    case 'ogw_cat': S.ogw.busyCat = false; if (m.ok) { S.ogw.cat = m.status; S.notice = { kind: 'ok', msg: 'The catalogue is saved on this computer: ' + Number(m.status.n).toLocaleString() + ' datasets.' }; ogwSearch(); } else S.notice = { kind: 'err', msg: m.msg }; render(); break;
    case 'ogw_results': if (m.q === S.ogw.q || m.q == null) { S.ogw.res = m.rows || []; S.ogw.total = m.total || 0; S.ogw.hidMr = m.hidden_mr || 0; const ae = document.activeElement; focusId = ae && (ae.id === 'oq' || ae.id === 'ogw_minn') ? ae.id : null; render(); focusId = null; } break;
    case 'live': liveAdd(m.msg, m.why, m.act); render(); break;
    case 'live_end': if (LIVE_PREP.indexOf(m.act) < 0 && m.act !== 'run_all') liveEnd(LIVE_GROUP[m.act] || 'other'); break;   // Round 80: the engine marks the end of every action
    case 'fullgwas_plan': if (S.fg && S.fg.id === m.id) { S.fg.busy = false; if (m.ok) S.fg.plan = m.plan; else S.fg.msg = m.msg; render(); } break;
    case 'fullgwas_jobs': { const before = (S.fgjobs || []).filter((j) => j.state === 'done').length; S.fgjobs = [].concat(m.jobs || []);
      pendLoad(); S.fgjobs.forEach((j) => { const f = j.state === 'done' && S.fgFor[j.key]; if (f) { delete S.fgFor[j.key]; pendPush(f.k, j.name || j.trait, 'either', f.hint, true); } });   // I-46
      if (m.items) S.lib = m.items; if (m.catalogue) S.cat = m.catalogue;
      if (S.fgjobs.filter((j) => j.state === 'done').length !== before) { S.fullst = {}; if (!m.items) send('library', {}); }
      if (S.fgjobs.filter((j) => j.state === 'done').length !== before && mvoPairs().length) mvoAsk();   // Round 116: a finished download lets the correlation be calculated   // a finished complete GWAS can change what pairs can run
      if (S.fg && S.fg.busy && S.fg.plan) { S.fg.busy = false; if (m.started) S.fg = null; else if (m.msg) S.fg.msg = m.msg; }
      else if (m.msg && !S.vcf) S.notice = { kind: 'err', msg: m.msg };
      if (S.vcf && S.vcf.busy) { S.vcf.busy = false; if (m.vcf_started) { S.vcf = null; S.imp = null; go('library'); } else if (m.msg) S.vcf.msg = m.msg; }
      fgPoll(); render(); break; }
    case 'vcf_head': { if (S.imp) S.imp.busy = false; const base = String(m.name || '').replace(/\.vcf(\.b?gz)?$/i, '');
      S.vcf = { head: m, name: base, anc: 'EUR', kind: m.kind || 'continuous', ncase: m.ncase || '', ncontrol: m.ncontrol || '', n: '', msg: '', busy: false }; render(); break; }
    case 'ogw_dl': liveEnd('ogw'); ogwDone(m); break;
    case 'ogw_checked': { liveEnd('ogw'); S.ogw.busyDl = false; const P = S.ogw.panel; if (P) { P.checking = false; if (m.sig === ogwSig(P)) { P.check = { sig: m.sig, ok: !!m.ok, res: m.res, msg: m.msg };
      if (m.ok) { const set = P.role === 'exposure' ? { where: P.where, p: P.p, r2: P.r2, kb: P.kb, pop: P.pop } : { exposure: P.exposure, proxies: P.proxies, rsq: P.rsq, maf: P.maf };
        P.hist = (P.hist || []).filter((h) => h.sig !== m.sig).concat([{ sig: m.sig, res: m.res, set: set }]).slice(-6); } } } render(); break; }
    case 'name_error': S.err = m.msg; render(); break;
    case 'settings_info': S.info = m.info; if (S.screen === 'settings') render(); break;
    case 'diagnostics': S.diagRun = m.items; if (S.screen === 'settings') render(); break;
    case 'folder_picked': if (m.ok && m.path) { const fe = document.getElementById('folder'); if (fe) fe.value = m.path; S.folderErr = null; } else if (!m.ok) { S.folderErr = m.msg; render(); } break;   // Round 106: the picked path goes into the box; Save checks it as before
    case 'bg_finished': if (S.study && S.study.name === m.study) { S.dialog = { title: 'The background analysis has finished', body: 'Its results are saved. To calculate the pairs that were left, go to Run and press Run analysis; the pairs already saved are reused.', buttons: [{ label: 'OK', a: 'dialog_close', primary: true }] }; render(); } break;   // Round 107
    case 'set_ok': S.settings = m.settings; S.root = m.root; S.editFolder = false; S.folderErr = null; if (S.screen === 'settings') { send('settings_info'); } render(); break;
    case 'set_err': if (m.key === 'studies_root') { S.folderErr = m.msg; render(); } else err(m.msg); break;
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
  const r = $root(); r.addEventListener('click', onClick); r.addEventListener('input', onInput); r.addEventListener('change', onChange);
  document.addEventListener('pointerdown', function () { PTR.down = true; PTR.at = Date.now(); }, true);   // Round 113
  const ptrUp = function () { if (!PTR.down) return; PTR.down = false; if (PTR.pending) { PTR.pending = false; setTimeout(render, 0); } };
  document.addEventListener('pointerup', ptrUp, true); document.addEventListener('pointercancel', ptrUp, true); window.addEventListener('blur', ptrUp);
  document.addEventListener('change', function (e) { if (e.target && e.target.id === 'impfile' && S.imp) { S.imp.busy = true; S.notice = null; render(); } });
  // Round 115: the filters of the Studies list, and "Move to" for the selected studies
  document.addEventListener('change', function (e) { const t = e.target, k = { f_sk: 'sk', f_sx: 'sx', f_so: 'so', f_sd: 'sd', f_ss: 'ss' }[t && t.id];
    if (k) { S[k] = t.value; render(); return; }
    if (t && t.id === 'mv_to' && t.value) { const ids = picked('studies'), v = t.value; t.value = ''; if (!ids.length) return; if (v === '+') { S.pj = { mode: 'new', name: '', err: null, move: ids }; render(); } else send('study_move', { ids: ids, project: v === '~' ? '' : v }); } });
  document.addEventListener('keydown', function (e) { if (e.key === 'Enter' && e.target && e.target.id === 'pj_name') { e.preventDefault(); pjSave(); } });
  stDnD($root());
  document.addEventListener('change', function (e) { if (e.target && e.target.id === 'mv_cmp_m') { S.mvcmpM = e.target.value; render(); } });   // Round 75c
  document.addEventListener('keydown', function (e) {
    if (blockNavKey(e)) return;   // Round 109: keys never reload the window or go back
    if (e.key === 'Escape' && S.themeMenu) { S.themeMenu = false; render(); const b = $root().querySelector('[data-a="theme_menu"]'); if (b) b.focus(); e.preventDefault(); return; }
    const modal = $root().querySelector('[aria-modal="true"]');
    if (e.key === 'Escape' && modal && !S.lost) { if (S.dialog) S.dialog = null; else if (S.rm) S.rm = null; else if (S.pj) S.pj = null; else if (S.hid) S.hid = null; else if (S.why) S.why = null; else if (S.ovl) S.ovl = null; else if (S.mvoOpen) S.mvoOpen = false; else if (S.validOpen) S.validOpen = false; else if (S.custom) S.custom = null; else return; e.preventDefault(); render(); return; }
    if (e.key === 'Tab' && modal) {
      const f = Array.prototype.filter.call(modal.querySelectorAll('button,[href],input,select,textarea,[tabindex="0"]'), function (x) { return !x.disabled && x.offsetParent !== null; });
      if (!f.length) return; const first = f[0], last = f[f.length - 1];
      if (!modal.contains(document.activeElement)) { e.preventDefault(); first.focus(); }
      else if (e.shiftKey && document.activeElement === first) { e.preventDefault(); last.focus(); }
      else if (!e.shiftKey && document.activeElement === last) { e.preventDefault(); first.focus(); }
      return;
    }
    if (e.key === 'Enter' && modal && e.target && e.target.tagName === 'INPUT') { const c = modal.querySelector('.cta'); if (c) { e.preventDefault(); c.click(); return; } }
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
