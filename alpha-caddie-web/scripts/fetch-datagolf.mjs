/**
 * Pull PGA field + skill + pre-tournament probs from DataGolf (same idea as
 * round_projections.R RAW_PROJECTIONS / GOLF_RAW_PROJECTIONS=1) and write projections.json.
 * GIR and fairways use **DataGolf traditional percentages** first: preds/live-tournament-stats `gir` / `accuracy`
 * (0–1), preds/skill-ratings `driving_acc` (percentage points vs tour field), then rolling means from
 * `historical_rounds_all.csv` (`gir`, `driving_acc`). SG:APP / SG:OTT curves are fallbacks only.
 * Other counting stats blend skill + venue history from `data/historical_rounds_all.csv` when sample is large enough.
 * Scoring uses **course_par_18** from resolved hole pars (not a fixed 72). Total score and all counting
 * markets (birdies/pars/bogeys/GIR/fairways/putts) coalesce player + field history at this venue before skill fallbacks.
 * Optional **preds/pre-tournament** per-round stroke column (when present in the feed) nudges μ_sg toward that baseline.
 * Historical CSV still calibrates count curves vs (score−par); GIR uses SG:APP vs median field (no fantasy blend).
 * Hole counts: player rolling birdie/bogey rates from historical_rounds + SG:APP/PUTT/ARG/OTT/T2G
 * (counting-from-rates-sg.mjs). Good T2G + poor putting raises residual pars (missed birdie conversions).
 * Score-to-par derive is off for reconcile; light soft-align only.
 * R2–R4 rows re-derive from scaled μ_SG (default multipliers 1, 0.945, 0.885, 0.82 — override GOLF_NODE_ROUND_MU_MULT).
 * Set GOLF_SKIP_HIST_STATS_ON_FETCH=1 to skip the historical CSV calibration pass (count curves only; GIR/FW are skill-only).
 * Set GOLF_RESET_PROPS=1 so fetch:dg does not copy prior `props` from projections.json (default: preserve DK round O/U when the same week/event).
 * Usage (from alpha-caddie-web/):
 *   set DATAGOLF_API_KEY=your_key
 *   npm run fetch:dg
 * Shots (heavy): all_shots CSV is **off by default**. `mirror-model-data-to-web` does not copy
 * all_shots_*.csv unless GOLF_USE_ALL_SHOTS_CSV=1 or `npm run refresh:shots` (passes includeAllShotsCsv).
 * Set GOLF_BUILD_SHOTS_WEB_ON_FETCH=1 to run build-player-shots-web.mjs after fetch (still writes a
 * minimal JSON unless GOLF_USE_ALL_SHOTS_CSV=1 and data/all_shots_2022_2026.csv exists).
 *
 * Or copy datagolf.local.example.json -> datagolf.local.json and put "apiKey" there.
 *
 * Multi-tour field: when GOLF_DATAGOLF_TOUR is `pga`, fetches field-updates for both `pga` and `opp` and picks the feed
 * with the newest `last_updated` (and sufficient players). Override list with GOLF_FIELD_UPDATES_TOUR_CANDIDATES=pga,euro,opp.
 * Writes projections.datagolf_feed_tour so in-play + book-odds use the same tour code.
 * get-schedule (upcoming_only yes/no) picks which field-updates row matches DG’s canonical next event (best row by date when many).
 * If schedule titles don’t match field-updates labels, preds/in-play info.event_name narrows candidates before timestamp tie-break.
 * Skip anchor with GOLF_SKIP_GET_SCHEDULE_FIELD_ANCHOR=1.
 *
 * Requires Node 18+ (global fetch).
 *
 * Hole Hangout: writes hole_pars (18 ints) — prefers preds/live-hole-stats per-hole par table (same feed as
 * live-in-play.json live_hole_stats), then field-updates when course label matches resolved course_used,
 * then course_holes*.json, hole_pars_from_shots.json, CSV, else generic. Set GOLF_SKIP_LIVE_HOLE_STATS_HOLE_PARS=1 to skip.
 * Override: GOLF_HOLES_CSV=path/to.csv
 *
 * After projections: refreshes repo data/historical_rounds_all.csv via Node
 * (scripts/update-historical-rounds-node.mjs — PGA + LIV, DataGolf historical-raw-data/rounds), then rebuilds player_round_history.json
 * and writes embedded-player-round-history.js (window.__ALPHA_CADDIE_EMBEDDED_ROUND_HISTORY__).
 * Set ALPHA_CADDIE_EMBED_HISTORY=0 to skip that step. Set ALPHA_CADDIE_PGA_HISTORY=1 to run
 * the pgatouR history script after the CSV build (embed runs again after that).
 *
 * Outright EV rows use betting-tools/outrights, which backs the Finish Position Betting Tool.
 * preds/pre-tournament: GOLF_PRE_TOURNAMENT_ODDS_FORMAT defaults to decimal (docs show decimal odds; percent is ambiguous).
 */

import { spawnSync } from "child_process";
import { copyFileSync, createReadStream, existsSync, readFileSync, writeFileSync } from "fs";
import { dirname, join } from "path";
import { parse } from "csv-parse";
import { fileURLToPath } from "url";
import { findRscriptSync } from "./find-rscript.mjs";
import {
  coursesClearlyDistinct,
  eventsLikelySame,
  fieldWeekKey,
  foldComparableTitle,
  titleTokenOverlapRatio,
} from "./dg-events-align.mjs";
import { eventNameToDraftKingsSlug } from "./draftkings-league-url.mjs";
import { fieldUpdatesTourCandidates, isHistoryTour } from "./golf-tours.mjs";
import { resolveProjectionPaths } from "./projection-paths.mjs";
import { fetchDataGolfOutrightsApi } from "./datagolf-outrights-api.mjs";
import { applyOutrightSimProbsBake } from "./bake-outright-sim-probs.mjs";
import {
  applyVenueCourseFitToMu,
  applyFieldDayCountingLiftNatural,
  blendedPriorRoundCourseExcess,
  blendTowardWithinEventActuals,
  augmentEventContextWithInPlayRounds,
  buildPriorByStatForPlayer,
  buildWithinEventCountingMapFromLiveActuals,
  buildWithinEventFormMap,
  courseDifficultyStrokeShift,
  draftKingsDgIdsFromProjections,
  ensureProjectionCourseBasisComplete,
  fieldCountingMeansFromEventContext,
  fieldCountingMeansFromWithinEventMap,
  flatVenuePlayerScoreAnchorEnabled,
  withinEventCountingBlendEnabled,
  loadEventRoundContextFromHistoricalCsv,
  loadRecentVenueRoundRowsForProjections,
  loadVenueHistoricalScoring,
  loadWithinEventCountingActualsFromHistoryJson,
  mergeFieldCountingMeansPreferWithin,
  priorRoundCountingTarget,
  reconcileAllProjectionPlayerRows,
  resolveProjectionCounts,
  resolveProjectionScoreToPar,
  syncVenueScoringToProjectionBasis,
  updateProjectionBasisFromEventWeek,
  withinEventCountingBlendWeight,
} from "./course-round-adjustments.mjs";
import {
  applyHoleSgToBirdies,
  buildHoleSgAdjustmentsAsOf,
  holeSgBlendEnabled,
} from "./course-hole-sg-asof.mjs";
import {
  applyDistanceSgToBirdies,
  applyGranularSgToScoreStp,
  buildDistanceSgAdjustmentsAsOf,
  distanceSgBlendEnabled,
} from "./course-distance-sg-asof.mjs";
import { holeParsFromLiveHoleStatsPayload } from "./dg-live-hole-pars.mjs";
import { normCourseNameKey, formatCourseLabelForDisplay } from "./course-name-key.mjs";
import {
  DETROIT_NORTH_HOLE_PARS_2026,
  canonicalizeCourseName,
  histCourseKeyFromRow,
  resolveEventCourseUsed,
} from "./dual-course-venues.mjs";
import {
  loadPgaTourCourseBenchmarks,
  loadPgaTourMarketBenchmarks,
  serializePgaTourCourseBenchmarks,
  serializePgaTourMarketBenchmarks,
} from "./pga-tour-market-benchmarks.mjs";
import { resolveLiveRoundActualsByDg } from "./dg-live-tournament-stats.mjs";
import { mirrorModelDataToWeb } from "./mirror-model-data-to-web.mjs";
import { applyHistoricalRoundsMergeDefaults } from "./historical-rounds-merge-env.mjs";
import { resolveGolfModelDir } from "./resolve-golf-model-dir.mjs";
import {
  dateStartIsFuture,
  isTournamentStartDay,
  maxRoundFromFieldAndLiveHole,
} from "./dg-display-round-from-bundle.mjs";
import {
  fairwayHitsFromRate01,
  fairwayRate01FromDg,
  girHitsFromRate01,
  girRate01FromDg,
  traditionalRate01,
} from "./dg-traditional-stats.mjs";
import {
  buildRollingHoleCountRatesByDg,
  derivedStatsFromRatesAndSg,
  mergeHoleCountRatesIntoSkillRow,
  supplementHoleCountRatesFromPlayerShards,
} from "./counting-from-rates-sg.mjs";
import { blendWeightsFromHistCalib } from "./optimized-counting-blend.mjs";
import { resolveCourseTableForVenue } from "./course-adaptive-pricing.mjs";
import { applyBetspertsSgToSkillByDg } from "./betsperts-sg.mjs";
import {
  applyCourseTailoringShiftsToRow,
  computeCourseTailoringShifts,
  fieldSgMedians,
  fitVenueSgImportanceFromCsv,
  loadPlayerHistoryRoundsByDg,
  mergeSgImportance,
  serializeSgImportanceForMeta,
} from "./course-skill-tailoring.mjs";
import {
  applyPlus4CorToPlayers,
  plus4CorEnabled,
  projectionCourseFitRecipe,
} from "./plus4-cor-score.mjs";
import { makePlus4ExtrasApplicator } from "./plus4-extra-signals.mjs";
import { enrichVenueScoringWithBetsperts } from "./betsperts-course-context.mjs";

const __dirname = dirname(fileURLToPath(import.meta.url));
const ROOT = join(__dirname, "..");
const PROJECTION_PATHS = resolveProjectionPaths(ROOT);
/** Honors GOLF_MODEL_DIR env (Render / monorepo); otherwise resolve-golf-model-dir.mjs heuristics. */
const GOLF_MODEL_ROOT = resolveGolfModelDir(ROOT);

/** When no course/event match — par-71 layout (sum 71). Prefer course_holes.json or course_table.csv. */
const GENERIC_HOLE_PARS_FALLBACK = [4, 4, 3, 4, 4, 5, 4, 3, 4, 4, 4, 3, 4, 4, 5, 4, 3, 5];

/** Par-72 template (4×5, 4×3, 10×4) when course_table says 72 but no hole card is bundled. */
const STANDARD_PAR_72_FALLBACK = [4, 5, 4, 3, 4, 4, 3, 5, 4, 4, 4, 3, 5, 4, 4, 3, 5, 4];

/** Shinnecock Hills (U.S. Open) — par 70. */
const SHINNECOCK_PAR_70_FALLBACK = [4, 4, 4, 3, 5, 4, 4, 3, 4, 4, 4, 3, 4, 5, 4, 3, 4, 4];

/**
 * Realistic 18-hole template for a known total par when no real hole card exists.
 * The total par is what score math / validation depend on; the per-hole layout is a plausible mix.
 */
function genericHoleParTemplateForPar(par) {
  const templates = {
    69: [4, 4, 3, 4, 4, 3, 4, 5, 4, 4, 3, 4, 4, 3, 4, 3, 5, 4],
    70: [...SHINNECOCK_PAR_70_FALLBACK],
    71: [...GENERIC_HOLE_PARS_FALLBACK],
    72: [...STANDARD_PAR_72_FALLBACK],
    73: [4, 5, 3, 4, 4, 5, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 3, 5],
  };
  const t = templates[Math.round(num(par, NaN))];
  return t ? [...t] : null;
}

function holeParsSum(pars) {
  if (!Array.isArray(pars) || pars.length !== 18) return NaN;
  return pars.reduce((s, p) => s + Math.round(num(p, 4)), 0);
}

let courseTableRowsCache = null;

function loadCourseTableRows() {
  if (courseTableRowsCache) return courseTableRowsCache;
  const p = join(ROOT, "data", "course_table.csv");
  if (!existsSync(p)) {
    courseTableRowsCache = [];
    return courseTableRowsCache;
  }
  try {
    const lines = readFileSync(p, "utf8").split(/\r?\n/).filter(Boolean);
    if (lines.length < 2) {
      courseTableRowsCache = [];
      return courseTableRowsCache;
    }
    const header = parseCsvLine(lines[0]).map((h) => h.replace(/^"|"$/g, "").toLowerCase());
    const ci = header.indexOf("course");
    const pi = header.indexOf("par");
    if (ci < 0 || pi < 0) {
      courseTableRowsCache = [];
      return courseTableRowsCache;
    }
    courseTableRowsCache = [];
    for (let i = 1; i < lines.length; i++) {
      const row = parseCsvLine(lines[i]);
      if (row.length <= Math.max(ci, pi)) continue;
      const course = row[ci]?.replace(/^"|"$/g, "").trim() || "";
      const par = Math.round(num(row[pi]?.replace(/^"|"$/g, ""), NaN));
      if (!course || !Number.isFinite(par)) continue;
      courseTableRowsCache.push({ course, par, key: normCourseNameKey(course) });
    }
  } catch {
    courseTableRowsCache = [];
  }
  return courseTableRowsCache;
}

function findCourseTableRowForCourse(course_used) {
  const ck = normCourseNameKey(course_used);
  if (!ck) return null;
  const rows = loadCourseTableRows();
  // Exact key wins — never let "detroit golf club" steal "detroit golf club north course".
  const exact = rows.find((r) => r.key === ck);
  if (exact) return exact;
  let best = null;
  let bestScore = -1;
  for (const r of rows) {
    if (!r.key || r.key === ck) continue;
    // Only allow parent→child style containment when the row key is a prefix of the query
    // (e.g. query is more specific). Never match a shorter parent when an exact child exists
    // above; here we only run after no exact match.
    let score = 0;
    if (ck.startsWith(r.key + " ") || r.key.startsWith(ck + " ")) {
      score = 1000 + Math.min(ck.length, r.key.length);
    } else if (ck.includes(r.key) || r.key.includes(ck)) {
      score = 100 + Math.min(ck.length, r.key.length);
    } else continue;
    if (score > bestScore) {
      bestScore = score;
      best = r;
    }
  }
  return best;
}

function courseAdjFromTableJson(course_used, field) {
  const p = join(ROOT, "course-table.json");
  if (!existsSync(p)) return NaN;
  try {
    const ct = JSON.parse(readFileSync(p, "utf8"));
    const key = normCourseNameKey(course_used);
    const row = ct?.byNormKey?.[key];
    return num(row?.[field], NaN);
  } catch {
    return NaN;
  }
}

function lookupExpectedParFromCourseTable(course_used) {
  const row = findCourseTableRowForCourse(course_used);
  return row && Number.isFinite(row.par) ? row.par : NaN;
}

function lookupHoleParsFromCourseTable(course_used) {
  const row = findCourseTableRowForCourse(course_used);
  if (!row || !Number.isFinite(row.par)) return null;
  const maps = loadCourseHolesMaps();
  const fromMap = lookupHoleParsFromMaps(maps, course_used, "");
  if (fromMap && holeParsSum(fromMap.pars) === row.par) return fromMap;
  const template = genericHoleParTemplateForPar(row.par);
  if (template) return { pars: template, source: `course_table_par${row.par}` };
  return null;
}

/**
 * Last-resort par source before "generic": modal course_par for this course in
 * data/historical_rounds_all.csv. Guarantees the correct TOTAL par for any venue
 * the tour has visited before, even when no hole card is bundled anywhere.
 */
function lookupHoleParsFromHistoricalCsvPar(course_used) {
  const ck = normCourseNameKey(course_used);
  if (!ck) return null;
  const csvPath = join(GOLF_MODEL_ROOT, "data", "historical_rounds_all.csv");
  if (!existsSync(csvPath)) return null;
  let text;
  try {
    text = readFileSync(csvPath, "utf8");
  } catch {
    return null;
  }
  const nl = text.indexOf("\n");
  if (nl < 0) return null;
  const header = parseCsvLine(text.slice(0, nl).trim());
  const ci = header.indexOf("course_name");
  const pi = header.indexOf("course_par");
  if (ci < 0 || pi < 0) return null;
  const parCounts = new Map();
  let pos = nl + 1;
  while (pos < text.length) {
    let end = text.indexOf("\n", pos);
    if (end < 0) end = text.length;
    const line = text.slice(pos, end);
    pos = end + 1;
    // Cheap pre-filter: skip lines that can't contain the course name.
    if (!line) continue;
    const cells = parseCsvLine(line.trim());
    if (cells.length <= Math.max(ci, pi)) continue;
    if (normCourseNameKey(cells[ci]) !== ck) continue;
    const par = Math.round(num(cells[pi], NaN));
    if (!Number.isFinite(par) || par < 68 || par > 73) continue;
    parCounts.set(par, (parCounts.get(par) || 0) + 1);
  }
  let bestPar = NaN;
  let bestN = 0;
  for (const [par, n] of parCounts) {
    if (n > bestN) {
      bestN = n;
      bestPar = par;
    }
  }
  if (!Number.isFinite(bestPar) || bestN < 50) return null;
  const template = genericHoleParTemplateForPar(bestPar);
  if (!template) return null;
  return {
    pars: template,
    source: `historical_csv_par${bestPar}`,
    detail: `${bestN} rounds at ${ck}`,
  };
}

function lookupKnownVenueHolePars(course_used, event_name) {
  const ck = normCourseNameKey(course_used);
  const ek = normCourseNameKey(event_name);
  if (ck.includes("shinnecock") || (ek.includes("u s open") && ck.includes("shinnecock"))) {
    return { pars: [...SHINNECOCK_PAR_70_FALLBACK], source: "known_venue_shinnecock" };
  }
  // 2026 Rocket Classic restored North Course (par 70) — do not use legacy Detroit par-72 template.
  if (
    ck === "detroit golf club north course" ||
    (/\brocket\b/.test(ek) && ck.includes("detroit") && ck.includes("north"))
  ) {
    return { pars: [...DETROIT_NORTH_HOLE_PARS_2026], source: "known_venue_detroit_north_2026" };
  }
  return null;
}

function reconcileHoleParsWithCourseTable(holeRes, course_used, event_name) {
  // Live feeds are ground truth for the current setup — don't second-guess them.
  if (holeRes?.source === "live_hole_stats" || holeRes?.source === "field_updates") return holeRes;
  // Explicit known layouts (Detroit North 2026, Shinnecock, …) beat fuzzy course-table matches.
  if (String(holeRes?.source || "").startsWith("known_venue_")) return holeRes;
  let expectedPar = lookupExpectedParFromCourseTable(course_used);
  let expectedSrc = "course_table";
  if (!Number.isFinite(expectedPar)) {
    const hist = lookupHoleParsFromHistoricalCsvPar(course_used);
    if (hist) {
      expectedPar = holeParsSum(hist.pars);
      expectedSrc = "historical_csv";
    }
  }
  const sum = holeParsSum(holeRes?.pars);
  if (!Number.isFinite(expectedPar) || !Number.isFinite(sum) || sum === expectedPar) return holeRes;
  const maps = loadCourseHolesMaps();
  const candidates = [
    lookupHoleParsFromMaps(maps, course_used, event_name),
    lookupHoleParsFromCourseTable(course_used),
    (() => {
      const t = genericHoleParTemplateForPar(expectedPar);
      return t ? { pars: t, source: `${expectedSrc}_par${expectedPar}` } : null;
    })(),
  ];
  for (const alt of candidates) {
    if (alt && holeParsSum(alt.pars) === expectedPar) {
      console.warn(
        `[fetch-dg] Hole pars sum ${sum} != ${expectedSrc} par ${expectedPar} (${holeRes.source}); using ${alt.source}`,
      );
      return alt;
    }
  }
  console.warn(
    `[fetch-dg] Hole pars sum ${sum} != ${expectedSrc} par ${expectedPar} (${holeRes.source}); no correction available`,
  );
  return holeRes;
}

function normHoleKey(s) {
  return String(s || "")
    .toLowerCase()
    .replace(/\s+/g, " ")
    .trim();
}

function parseCsvLine(line) {
  const fields = [];
  let i = 0;
  while (i < line.length) {
    if (line[i] === '"') {
      i++;
      let s = "";
      while (i < line.length) {
        if (line[i] === '"' && line[i + 1] === '"') {
          s += '"';
          i += 2;
          continue;
        }
        if (line[i] === '"') {
          i++;
          break;
        }
        s += line[i++];
      }
      fields.push(s);
      if (line[i] === ",") i++;
      continue;
    }
    const j = line.indexOf(",", i);
    if (j < 0) {
      fields.push(line.slice(i).trim());
      break;
    }
    fields.push(line.slice(i, j).trim());
    i = j + 1;
  }
  return fields;
}

function eventMatchesCsvTournament(eventName, csvTournamentName) {
  const a = normHoleKey(eventName);
  const b = normHoleKey(csvTournamentName);
  if (!a || !b) return false;
  if (a === b) return true;
  if (b.includes(a) || a.includes(b)) return true;
  const words = a.split(/\s+/).filter((w) => w.length >= 4);
  return words.length > 0 && words.every((w) => b.includes(w));
}

function extractHoleParsFromCsv(csvPath, eventName) {
  if (!existsSync(csvPath)) return null;
  let text;
  try {
    text = readFileSync(csvPath, "utf8");
  } catch {
    return null;
  }
  const lines = text.split(/\r?\n/);
  if (lines.length < 2) return null;
  const header = parseCsvLine(lines[0]).map((h) => h.replace(/^"|"$/g, "").toLowerCase());
  const ti = header.indexOf("tournament_name");
  const ri = header.indexOf("round");
  const hi = header.indexOf("hole");
  const pi = header.indexOf("par");
  if (ti < 0 || ri < 0 || hi < 0 || pi < 0) return null;
  const byHole = new Map();
  const ev = String(eventName || "").trim();
  if (!ev) return null;
  for (let k = 1; k < lines.length; k++) {
    if (!lines[k].trim()) continue;
    const row = parseCsvLine(lines[k]);
    if (row.length <= pi) continue;
    const tname = row[ti]?.replace(/^"|"$/g, "") || "";
    if (!eventMatchesCsvTournament(ev, tname)) continue;
    if (num(row[ri], NaN) !== 1) continue;
    const h = Math.round(num(row[hi], NaN));
    const pr = Math.round(num(row[pi], NaN));
    if (h < 1 || h > 18) continue;
    if (pr !== 3 && pr !== 4 && pr !== 5) continue;
    if (!byHole.has(h)) byHole.set(h, pr);
  }
  if (byHole.size < 18) return null;
  const arr = [];
  for (let h = 1; h <= 18; h++) {
    if (!byHole.has(h)) return null;
    arr.push(byHole.get(h));
  }
  return arr;
}

function loadCourseHolesMaps() {
  const out = { by_course: {}, by_event: {} };
  function mergeFile(p) {
    if (!existsSync(p)) return;
    try {
      const j = JSON.parse(readFileSync(p, "utf8"));
      if (j.by_course && typeof j.by_course === "object") Object.assign(out.by_course, j.by_course);
      if (j.by_event && typeof j.by_event === "object") Object.assign(out.by_event, j.by_event);
    } catch (e) {
      console.warn("course holes JSON skipped:", p, e.message);
    }
  }
  mergeFile(join(ROOT, "course_holes.json"));
  mergeFile(join(ROOT, "course_holes.local.json"));
  return out;
}

/** Prefer longest / most specific bundled key when multiple substring matches exist (unordered JSON keys). */
function bestBundledHoleParsMatch(byMap, needleKey) {
  if (!needleKey || !byMap || typeof byMap !== "object") return null;
  let best = null;
  let bestScore = -1;
  for (const [k, v] of Object.entries(byMap)) {
    if (!k || !Array.isArray(v) || v.length !== 18) continue;
    let score = 0;
    if (k === needleKey) score = 10000;
    else if (needleKey.includes(k)) score = 1000 + k.length;
    else if (k.includes(needleKey)) score = 500 + needleKey.length;
    else continue;
    if (score > bestScore) {
      bestScore = score;
      best = v;
    }
  }
  return bestScore > 0 ? best : null;
}

function lookupHoleParsFromMaps(maps, course_used, event_name) {
  const ck = normHoleKey(course_used);
  const ek = normHoleKey(event_name);
  const bc = maps.by_course || {};
  const be = maps.by_event || {};
  if (ck && bc[ck] && Array.isArray(bc[ck]) && bc[ck].length === 18) return { pars: bc[ck], source: "bundled" };
  if (ek && be[ek] && Array.isArray(be[ek]) && be[ek].length === 18) return { pars: be[ek], source: "bundled" };
  const fuzzyC = bestBundledHoleParsMatch(bc, ck);
  if (fuzzyC) return { pars: fuzzyC, source: "bundled" };
  const fuzzyE = bestBundledHoleParsMatch(be, ek);
  if (fuzzyE) return { pars: fuzzyE, source: "bundled" };
  return null;
}

/**
 * Build pars for holes 1–18 from a DataGolf-style array.
 * APIs often return `{ hole, par }[]` in arbitrary order — never assume index i is hole i+1.
 */
function normalizeHoleParsApiArray(a) {
  if (!Array.isArray(a) || a.length < 18) return null;
  let objectKeyed = false;
  for (const x of a) {
    if (x && typeof x === "object" && !Array.isArray(x)) {
      const h = num(x.hole ?? x.hole_number ?? x.hole_num ?? x.num ?? x.n, NaN);
      if (Number.isFinite(h) && h >= 1 && h <= 18) {
        objectKeyed = true;
        break;
      }
    }
  }
  if (objectKeyed) {
    const byHole = new Map();
    for (const x of a) {
      if (!x || typeof x !== "object" || Array.isArray(x)) continue;
      const h = Math.round(num(x.hole ?? x.hole_number ?? x.hole_num ?? x.num ?? x.n, NaN));
      let p = num(x.par ?? x.par_hole ?? x.hole_par ?? x.par_for_hole, NaN);
      if (!Number.isFinite(h) || h < 1 || h > 18) continue;
      if (!Number.isFinite(p) || p < 3 || p > 5) continue;
      byHole.set(h, Math.round(p));
    }
    if (byHole.size < 18) return null;
    const arr = [];
    for (let h = 1; h <= 18; h++) {
      if (!byHole.has(h)) return null;
      arr.push(byHole.get(h));
    }
    return arr;
  }
  const arr = [];
  for (let i = 0; i < 18; i++) {
    const x = a[i];
    let p = NaN;
    if (typeof x === "number") p = x;
    else if (typeof x === "string") p = num(x.trim(), NaN);
    else if (x && typeof x === "object") p = num(x.par ?? x.par_hole ?? x.hole_par, NaN);
    if (!Number.isFinite(p) || p < 3 || p > 5) return null;
    arr.push(Math.round(p));
  }
  return arr;
}

function holeParsFromFieldUpdates(raw) {
  if (!raw || typeof raw !== "object") return null;
  const tryOneObject = (obj) => {
    if (!obj || typeof obj !== "object") return null;
    const nested =
      normalizeHoleParsApiArray(obj.holes) || normalizeHoleParsApiArray(obj.course_holes);
    if (nested) return nested;
    if (Array.isArray(obj.hole_par) && obj.hole_par.length === 18) {
      const arr = obj.hole_par.map((x) => Math.round(num(x, NaN)));
      if (arr.every((n) => n >= 3 && n <= 5)) return arr;
    }
    return null;
  };
  const roots = [raw, raw.course, raw.event, raw.info, raw.metadata, raw.tournament].filter(
    (x) => x && typeof x === "object",
  );
  for (const r of roots) {
    const hit = tryOneObject(r);
    if (hit) return hit;
  }
  return null;
}

function lookupHoleParsFromShotsExport(event_name) {
  const p = join(ROOT, "hole_pars_from_shots.json");
  if (!existsSync(p)) return null;
  let j;
  try {
    j = JSON.parse(readFileSync(p, "utf8"));
  } catch {
    return null;
  }
  const map = j && typeof j === "object" ? j.hole_pars_by_event_norm : null;
  if (!map || typeof map !== "object") return null;
  const ek = normHoleKey(event_name);
  if (!ek) return null;
  const ekCompact = ek.replace(/[^a-z0-9]+/g, " ").replace(/\s+/g, " ").trim();
  for (const [k, arr] of Object.entries(map)) {
    if (!Array.isArray(arr) || arr.length !== 18) continue;
    const kk = normHoleKey(k).replace(/[^a-z0-9]+/g, " ").replace(/\s+/g, " ").trim();
    if (!kk) continue;
    if (kk === ekCompact || ekCompact.includes(kk) || kk.includes(ekCompact)) {
      const pars = arr.map((x) => Math.round(num(x, NaN)));
      if (pars.every((n) => n >= 3 && n <= 5)) return { pars, source: "shots_csv" };
    }
  }
  return null;
}

function resolveHoleParsForEvent({ fieldRaw, course_used, event_name, field_updates_course_used, liveHoleStats }) {
  if (String(process.env.GOLF_SKIP_LIVE_HOLE_STATS_HOLE_PARS || "").trim() !== "1") {
    const fromLh = holeParsFromLiveHoleStatsPayload(liveHoleStats, course_used, fieldRaw, event_name);
    if (fromLh) return { pars: fromLh, source: "live_hole_stats" };
  }

  /** Prefer live field-updates only when hole metadata matches the resolved course (pret may relabel course_used). */
  const fromField = holeParsFromFieldUpdates(fieldRaw);
  const fuCrs = String(field_updates_course_used ?? "").trim();
  const resCrs = String(course_used ?? "").trim();
  const courseLabelsMatch =
    !resCrs ||
    !fuCrs ||
    foldComparableTitle(fuCrs) === foldComparableTitle(resCrs);
  if (fromField && courseLabelsMatch) return { pars: fromField, source: "field_updates" };
  if (fromField && !courseLabelsMatch) {
    console.warn(
      `Hole pars: ignoring field-updates holes — course label "${fuCrs}" vs resolved "${resCrs}" (using bundled/CSV)`,
    );
  }

  const maps = loadCourseHolesMaps();
  const fromMap = lookupHoleParsFromMaps(maps, course_used, event_name);
  if (fromMap) return { pars: fromMap.pars, source: fromMap.source };

  const fromShots = lookupHoleParsFromShotsExport(event_name);
  if (fromShots) return fromShots;

  const csvCandidates = [
    process.env.GOLF_HOLES_CSV,
    join(GOLF_MODEL_ROOT, "all_2026_holes.csv"),
    join(GOLF_MODEL_ROOT, "data", "all_2026_holes.csv"),
  ].filter(Boolean);
  for (const csvPath of csvCandidates) {
    const hp = extractHoleParsFromCsv(csvPath, event_name);
    if (hp) return { pars: hp, source: "csv", detail: csvPath };
  }

  // Known venue layouts (Detroit North par 70, Shinnecock, …) before generic course-table templates.
  const knownVenue = lookupKnownVenueHolePars(course_used, event_name);
  if (knownVenue) return knownVenue;

  const fromCourseTable = lookupHoleParsFromCourseTable(course_used);
  if (fromCourseTable) return fromCourseTable;

  const fromHistCsv = lookupHoleParsFromHistoricalCsvPar(course_used);
  if (fromHistCsv) return fromHistCsv;

  return { pars: [...GENERIC_HOLE_PARS_FALLBACK], source: "generic" };
}

const RAW_ROUND_SD = Number(process.env.GOLF_RAW_ROUND_SD) || 2.75;
const COURSE_PAR_18 = Number(process.env.GOLF_COURSE_PAR) || 72;
const N_FAIRWAY_HOLES = Number(process.env.GOLF_N_FAIRWAY_HOLES) || 14;
const TOUR = (process.env.GOLF_DATAGOLF_TOUR || process.env.GOLF_TOUR || "pga").trim() || "pga";

const WEEKDAYS = ["Thursday", "Friday", "Saturday", "Sunday"];

function loadApiKey() {
  const env = (process.env.DATAGOLF_API_KEY || "").trim();
  if (env) return env;
  const p = join(ROOT, "datagolf.local.json");
  if (existsSync(p)) {
    try {
      const j = JSON.parse(readFileSync(p, "utf8"));
      return String(j.apiKey || j.key || "").trim();
    } catch {
      return "";
    }
  }
  return "";
}

function asArray(x) {
  if (x == null) return [];
  if (Array.isArray(x)) return x;
  return [];
}

/** DataGolf JSON: root array, or common `{ data | players | field | rankings | rows | … }` wrappers */
function rowsFromResponse(dat) {
  if (dat == null) return [];
  if (Array.isArray(dat)) return dat;
  if (typeof dat !== "object") return [];
  for (const k of ["data", "players", "field", "baseline_history_fit", "baseline", "rankings", "results", "rows"]) {
    const v = dat[k];
    if (Array.isArray(v)) return v;
    if (v && typeof v === "object" && !Array.isArray(v) && dat.baseline_history_fit == null) {
      /* sometimes single object */
    }
  }
  if (Array.isArray(dat.baseline_history_fit)) return dat.baseline_history_fit;
  return [];
}

/** Slender export for the web Course Fit "shot bins" table (`approach_skill_ytd.json`). */
const APPROACH_SKILL_SLIM_KEYS = [
  "50_100_fw_shot_count",
  "50_100_fw_sg_per_shot",
  "100_150_fw_shot_count",
  "100_150_fw_sg_per_shot",
  "150_200_fw_shot_count",
  "150_200_fw_sg_per_shot",
  "over_200_fw_shot_count",
  "over_200_fw_sg_per_shot",
  "under_150_rgh_shot_count",
  "under_150_rgh_sg_per_shot",
  "over_150_rgh_shot_count",
  "over_150_rgh_sg_per_shot",
];

function slimApproachSkillPlayerRow(row) {
  const id = Math.round(num(row.dg_id, NaN));
  const o = { dg_id: id, player_name: String(row.player_name || "").trim() };
  for (const k of APPROACH_SKILL_SLIM_KEYS) {
    o[k] = num(row[k], NaN);
  }
  return o;
}

function parseDgTimestamp(raw) {
  if (raw == null) return 0;
  if (typeof raw === "number" && Number.isFinite(raw)) {
    const n = raw;
    return n > 1e12 ? Math.round(n) : Math.round(n * 1000);
  }
  const ms = Date.parse(String(raw).trim());
  return Number.isFinite(ms) ? ms : 0;
}

function buildFieldRowsFromFieldRaw(fieldRaw) {
  const fieldList = asArray(fieldRaw.field).length ? asArray(fieldRaw.field) : rowsFromResponse(fieldRaw);
  const fieldRows = [];
  for (const p of fieldList) {
    if (!p || typeof p !== "object") continue;
    const dg_id = num(p.dg_id ?? p.dgId, NaN);
    const player_name = String(p.player_name || p.name || p.playerName || "").trim();
    if (!Number.isFinite(dg_id) || !player_name) continue;
    fieldRows.push({
      dg_id: Math.round(dg_id),
      player_name,
      country: String(p.country || "").trim(),
    });
  }
  return fieldRows;
}

async function fetchDg(path, params, key) {
  const u = new URL(`https://feeds.datagolf.com${path}`);
  for (const [k, v] of Object.entries(params)) u.searchParams.set(k, String(v));
  u.searchParams.set("key", key);
  const res = await fetch(u.toString(), { headers: { Accept: "application/json" } });
  if (!res.ok) throw new Error(`${path} HTTP ${res.status}: ${await res.text().catch(() => "")}`);
  return res.json();
}

function flattenScheduleEventRows(raw) {
  if (!raw || typeof raw !== "object") return [];
  let events = raw.events ?? raw.schedule ?? raw.tournaments ?? raw.data ?? raw.results;
  if (Array.isArray(events)) return events;
  if (events && typeof events === "object") {
    for (const k of ["events", "data", "rows", "schedule"]) {
      if (Array.isArray(events[k])) return events[k];
    }
  }
  return [];
}

function scheduleRowStartMs(row) {
  const o = row && typeof row === "object" ? row : {};
  const cand = [
    o.start_date,
    o.date,
    o.event_date,
    o.calendar_date,
    o.week_start,
    o.first_round_date,
  ];
  for (const c of cand) {
    const ms = Date.parse(String(c ?? "").trim());
    if (Number.isFinite(ms)) return ms;
  }
  const y = Number(o.calendar_year ?? o.year ?? o.season ?? NaN);
  if (Number.isFinite(y) && y >= 1990 && y <= 2100) return Date.UTC(y, 5, 15);
  return NaN;
}

/** Prefer chronologically next row when DG returns a season-long list (not always row 0). */
function pickBestScheduleAnchor(rows, graceDays = 3) {
  const GRACE_MS = graceDays * 86400000;
  const now = Date.now();
  const enriched = [];
  for (const row of rows) {
    const o = row && typeof row === "object" ? row : {};
    const nm = String(o.event_name ?? o.name ?? o.tournament_name ?? "").trim();
    if (!nm) continue;
    const crs = String(o.course_name ?? o.course ?? o.venue ?? o.location ?? "").trim();
    let sd = scheduleRowStartMs(o);
    enriched.push({ nm, sd, crs });
  }
  if (!enriched.length) return null;
  const near = enriched.filter((x) => !Number.isFinite(x.sd) || x.sd >= now - GRACE_MS);
  const pool = near.length ? near : enriched;
  pool.sort((a, b) => {
    const ad = Number.isFinite(a.sd) ? a.sd : Infinity;
    const bd = Number.isFinite(b.sd) ? b.sd : Infinity;
    return ad - bd;
  });
  return { name: pool[0].nm, course: pool[0].crs || "" };
}

/** Same idea as round_projections.R / live_data.R — canonical upcoming vs lagging field-updates labels. */
async function fetchCanonicalScheduleAnchor(scheduleTour, key) {
  for (const upcoming of ["yes", "no"]) {
    try {
      const raw = await fetchDg(
        "/get-schedule",
        { tour: scheduleTour, upcoming_only: upcoming, file_format: "json" },
        key
      );
      const rows = flattenScheduleEventRows(raw);
      if (!rows.length) {
        if (raw && typeof raw === "object") {
          console.warn(`get-schedule (${scheduleTour} upcoming=${upcoming}) empty events; keys:`, Object.keys(raw));
        }
        continue;
      }
      const pick = pickBestScheduleAnchor(rows);
      if (pick?.name) return { name: pick.name, course: pick.course || "", upcoming_only: upcoming };
    } catch (e) {
      console.warn(`get-schedule tour=${scheduleTour} upcoming=${upcoming}:`, e.message || e);
    }
  }
  return null;
}

async function fetchInPlayEventLabel(tour, key) {
  try {
    const raw = await fetchDg("/preds/in-play", {
      tour,
      dead_heat: "no",
      odds_format: "percent",
      file_format: "json",
    }, key);
    const info = raw?.info && typeof raw.info === "object" ? raw.info : {};
    const nm = String(info.event_name ?? raw.event_name ?? "").trim();
    const rows = Array.isArray(raw.data) ? raw.data.length : 0;
    return { nm, rows };
  } catch (e) {
    console.warn(`preds/in-play tour=${tour}:`, e.message || e);
    return { nm: "", rows: 0 };
  }
}

function fieldCandidateMatchesSchedule(candidateEv, anchorName) {
  if (!anchorName || !candidateEv) return false;
  if (foldComparableTitle(candidateEv) === foldComparableTitle(anchorName)) return true;
  return eventsLikelySame(candidateEv, anchorName);
}

function firstNumCol(obj, candidates) {
  if (!obj || typeof obj !== "object") return null;
  for (const c of candidates) {
    if (c in obj && obj[c] != null && obj[c] !== "") return c;
  }
  return null;
}

function num(x, fallback = NaN) {
  const n = Number(x);
  return Number.isFinite(n) ? n : fallback;
}

/** Like browser `historyScalarOrNaN`: `Number(null) === 0` must not coerce missing history into fake stats. */
function scalarOrNaN(v) {
  if (v == null || v === "") return NaN;
  const n = Number(v);
  return Number.isFinite(n) ? n : NaN;
}

function imputeCountsFromNegMu(muSg) {
  let stp = -num(muSg, 0);
  stp = Math.max(-8, Math.min(8, stp));
  let eagles = Math.max(0, 0.15 - 0.02 * stp);
  let birdies = Math.max(0.5, 3.8 - 0.45 * stp);
  let bogeys = Math.max(0.5, 2.6 + 0.5 * stp);
  let doubles = Math.max(0.1, 0.35 + 0.05 * stp);
  let pars = Math.max(0.2, 18 - eagles - birdies - bogeys - doubles);
  const s = eagles + birdies + pars + bogeys + doubles;
  const k = 18 / s;
  return {
    eagles: eagles * k,
    birdies: birdies * k,
    pars: pars * k,
    bogeys: bogeys * k,
    doubles: doubles * k,
  };
}

/**
 * Nudge bird/bog (pars residual) toward `targetStp` without re-solving to a single narrow `pars` band for the field.
 * `strength` ∈ (0,1]: fraction of score-vs-par gap to close in one pass.
 */
function softAlignHoleCountsToStp(counts, targetStp, strength = 0.58) {
  const e = Math.max(0, num(counts.eagles, 0));
  const d = Math.max(0, num(counts.doubles, 0));
  let b = num(counts.birdies, 0);
  let p = num(counts.pars, 0);
  let bg = num(counts.bogeys, 0);
  const t = num(targetStp, 0);
  const st = Math.max(0.08, Math.min(1, strength));
  const hat = -b - 2 * e + bg + 2 * d;
  const diff = t - hat;
  const delta = (st * diff) / 2;
  b = Math.max(0.15, b - delta);
  bg = Math.max(0.15, bg + delta);
  p = 18 - e - d - b - bg;
  if (p < 0.12) {
    const need = 0.12 - p;
    const take = Math.min(need / 2, b - 0.15, bg - 0.15);
    b -= take;
    bg -= take;
    p = 18 - e - d - b - bg;
  }
  const s = e + b + p + bg + d;
  if (s > 0.01 && Math.abs(s - 18) > 0.01) {
    const k = 18 / s;
    return {
      eagles: e * k,
      birdies: b * k,
      pars: p * k,
      bogeys: bg * k,
      doubles: d * k,
    };
  }
  return { eagles: e, birdies: b, pars: Math.max(0.12, p), bogeys: bg, doubles: d };
}

function imputeCountsWithHistory(muSg, countFit) {
  const legacy = imputeCountsFromNegMu(muSg);
  const stp = -clampMuSg(muSg);
  const x = Math.max(-8, Math.min(8, stp));
  if (!countFit || countFit.n_counts < 800 || !countFit.slopes) return { ...legacy };

  /** Cap how much population OLS can override per-player legacy μ curves (large n else → one profile per μ). */
  const rawShrink = countFit.n_counts / (countFit.n_counts + 2000);
  const shrink = Math.min(0.38, rawShrink);
  /** Do not regress `pars` vs stp — it is nearly collinear with bird/bog in data and kills cross-player spread; derive from the other four after blend. */
  const keysNoPar = ["eagles", "birdies", "bogeys", "doubles"];
  /** @type {Record<string, number>} */
  const out = { pars: legacy.pars };
  for (const k of keysNoPar) {
    const c = countFit.slopes[k];
    if (!c || !Number.isFinite(c.a) || !Number.isFinite(c.b)) {
      out[k] = legacy[k];
      continue;
    }
    const pred = c.a + c.b * x;
    const lo = k === "eagles" || k === "doubles" ? 0.04 : 0.2;
    out[k] = shrink * pred + (1 - shrink) * legacy[k];
    out[k] = Math.max(lo, out[k]);
  }
  out.pars = Math.max(0.2, 18 - out.eagles - out.birdies - out.bogeys - out.doubles);
  let s = out.eagles + out.birdies + out.pars + out.bogeys + out.doubles;
  if (!(s > 0.1)) return { ...legacy };
  const kf = 18 / s;
  for (const k of ["eagles", "birdies", "pars", "bogeys", "doubles"]) out[k] *= kf;
  return {
    eagles: out.eagles,
    birdies: out.birdies,
    pars: out.pars,
    bogeys: out.bogeys,
    doubles: out.doubles,
  };
}

/** @deprecated Use fairwayRate01FromDg — skill-ratings `driving_acc` is pp vs field, not a 0–1 share. */
function fairwayRate01FromDrivingSkill(skRow, nFw = N_FAIRWAY_HOLES, liveTrad = null) {
  return fairwayRate01FromDg(skRow, liveTrad, nFw);
}

function isPlausibleDrivingDistanceYds(y) {
  const v = num(y, NaN);
  return Number.isFinite(v) && v >= 235 && v <= 380;
}

/** Yards for modeling (FW): measured carry/roll when present, else neutral + DG yards-vs-tour rating. */
function impliedDrivingYardsFromSkillRow(sk) {
  if (!sk || typeof sk !== "object") return NaN;
  const y = num(sk.driving_distance, NaN);
  if (Number.isFinite(y) && isPlausibleDrivingDistanceYds(y)) return y;
  const rt = num(sk.driving_distance_rating, NaN);
  if (Number.isFinite(rt) && rt >= -55 && rt <= 55) return 302 + rt;
  return NaN;
}

/** Expected fairways in [0, n_fw]: cannot exceed driving holes or be negative (count stat, not a tuned model cap). */
function fairwayHitsExpectation(x, nFw) {
  if (!Number.isFinite(nFw) || nFw <= 0 || !Number.isFinite(x)) return NaN;
  if (x <= 0) return 0;
  if (x >= nFw) return nFw;
  return x;
}

/**
 * Tour FW vs strokes-to-par line, evaluated at skill proxy x ≈ −μ_sg, then nudged by OTT vs field and overall μ_sg
 * (population line alone sits low for elite drivers because x is compressed vs real round score − par).
 */
function fairwaysFromHistoricalStp(mu_sg, nFw, histCalib, fieldMeanOtt, skRow) {
  const ln = histCalib?.fw_stp_line;
  if (!ln || !Number.isFinite(ln.a) || !Number.isFinite(ln.b)) return NaN;
  const x = Math.max(-10, Math.min(10, -clampMuSg(mu_sg)));
  let raw = ln.a + ln.b * x;
  const mu = clampMuSg(mu_sg);
  raw += 0.48 * Math.max(0, Math.min(2.5, mu));
  const ott = num(skRow?.sg_ott, NaN);
  const fo = num(fieldMeanOtt, NaN);
  if (Number.isFinite(ott) && Number.isFinite(fo)) {
    const edge = Math.max(-0.45, Math.min(1.15, ott - fo));
    raw += 2.05 * edge;
  }
  return fairwayHitsExpectation(raw, nFw);
}

/**
 * Fairways: SG:OTT curve + historical tour regression vs skill proxy + optional driving-field rate.
 * OTT and driving-only can both sit ~6; historical regression anchors counts to real rounds.
 */
function projectedFairwaysFromSkillOnly(
  mu_sg,
  skRow,
  nFw,
  fieldMeanOtt,
  drivingDistYds,
  fieldMeanDrive,
  histCalib,
) {
  const fromApi = fairwayHitsFromRate01(fairwayRate01FromDg(skRow, null, nFw), nFw);
  if (Number.isFinite(fromApi)) return fromApi;

  const ottFw = fairwaysExpectedFromSkill(mu_sg, skRow?.sg_ott, nFw, fieldMeanOtt, drivingDistYds, fieldMeanDrive);
  const histFw = fairwaysFromHistoricalStp(mu_sg, nFw, histCalib, fieldMeanOtt, skRow);
  let y = ottFw;
  if (Number.isFinite(histFw)) {
    y = Number.isFinite(y) ? 0.07 * y + 0.93 * histFw : histFw;
  }
  return fairwayHitsExpectation(y, nFw);
}

/**
 * Re-fetching DataGolf overwrites projections.json with `props: []` unless we carry forward prior DK / CSV rows
 * for the same event week. Set `GOLF_RESET_PROPS=1` to force an empty props array.
 */
function tryPreservePropsFromDisk(outPath, eventName, courseUsed) {
  if (String(process.env.GOLF_RESET_PROPS || "").trim() === "1") return [];
  try {
    if (!existsSync(outPath)) return [];
    const prev = JSON.parse(readFileSync(outPath, "utf8"));
    if (!Array.isArray(prev.props) || !prev.props.length) return [];
    const wk = fieldWeekKey(eventName, courseUsed);
    const prevWk = String(prev.datagolf_field_week_key || "").trim();
    const sameWeek = Boolean(wk && prevWk && wk === prevWk);
    const sameEvent =
      eventsLikelySame(String(prev.event_name || "").trim(), String(eventName || "").trim()) &&
      !coursesClearlyDistinct(String(prev.course_used || "").trim(), String(courseUsed || "").trim());
    if (sameWeek || sameEvent) {
      console.log(`[fetch-dg] preserving ${prev.props.length} props from prior projections.json`);
      return prev.props;
    }
  } catch (e) {
    console.warn("[fetch-dg] could not merge prior props:", e?.message || e);
  }
  return [];
}

/** Rolling mean GIR% / FW% per dg_id from DataGolf historical rounds CSV (`gir`, `driving_acc` columns). */
async function loadRollingTraditionalPctByDg(csvPath, dgIdSet, maxRoundsPerPlayer = 36) {
  const maxR = Math.max(8, Math.round(num(maxRoundsPerPlayer, 36)));
  const minYear = new Date().getFullYear() - 2;
  /** @type {Map<number, { gir: number[], fw: number[] }>} */
  const buf = new Map();
  if (!existsSync(csvPath) || !dgIdSet?.size) return new Map();

  await new Promise((resolve, reject) => {
    const parser = createReadStream(csvPath).pipe(
      parse({
        columns: true,
        relax_quotes: true,
        relax_column_count: true,
        skip_records_with_error: true,
      }),
    );
    parser.on("data", (row) => {
      const tour = String(row.tour || "").toLowerCase();
      if (!isHistoryTour(tour)) return;
      const yr = parseInt(row.year, 10);
      if (Number.isFinite(yr) && yr < minYear) return;
      const id = Math.round(num(row.dg_id, NaN));
      if (!Number.isFinite(id) || !dgIdSet.has(id)) return;
      let slot = buf.get(id);
      if (!slot) {
        slot = { gir: [], fw: [] };
        buf.set(id, slot);
      }
      const girR = traditionalRate01(row.gir, 18);
      if (Number.isFinite(girR) && slot.gir.length < maxR) slot.gir.push(girR);
      const fwR = traditionalRate01(row.driving_acc, N_FAIRWAY_HOLES);
      if (Number.isFinite(fwR) && slot.fw.length < maxR) slot.fw.push(fwR);
    });
    parser.on("end", resolve);
    parser.on("error", reject);
  });

  const mean = (arr) => (arr.length ? arr.reduce((s, x) => s + x, 0) / arr.length : NaN);
  /** @type {Map<number, { girRate01: number, fwRate01: number }>} */
  const out = new Map();
  for (const [id, slot] of buf) {
    const girRate01 = mean(slot.gir);
    const fwRate01 = mean(slot.fw);
    if (Number.isFinite(girRate01) || Number.isFinite(fwRate01)) {
      out.set(id, { girRate01, fwRate01 });
    }
  }
  return out;
}

/**
 * Stream `data/historical_rounds_all.csv`: OLS of hole counts vs (round_score − course_par), and R² for GIR~APP / FW~OTT.
 * Used for count-curve calibration (historical R² still logged for diagnostics).
 */
async function loadHistoricalCsvCalibration(modelRoot, courseKeyOpt) {
  const empty = {
    skipped: false,
    n_counts: 0,
    n_gir_app: 0,
    n_fw_ott: 0,
    n_fw_stp: 0,
    r2_gir_app: NaN,
    r2_fw_ott: NaN,
    slopes: null,
    fw_stp_line: null,
    w_gir_skill: 0.78,
    w_ott_skill: 0.85,
    w_ott_decomp: 0.65,
    csv_path: null,
  };
  if (String(process.env.GOLF_SKIP_HIST_STATS_ON_FETCH || "").trim() === "1") {
    return { ...empty, skipped: true };
  }
  const csvPath = join(modelRoot, "data", "historical_rounds_all.csv");
  if (!existsSync(csvPath)) return { ...empty, csv_path: csvPath };

  const ckWant = courseKeyOpt ? normCourseNameKey(courseKeyOpt) : "";
  const cy = new Date().getFullYear();

  let n = 0;
  let sx = 0;
  let sx2 = 0;
  const sy = { eagles: 0, birdies: 0, pars: 0, bogeys: 0, doubles: 0 };
  const sxy = { eagles: 0, birdies: 0, pars: 0, bogeys: 0, doubles: 0 };

  let ng = 0;
  let sga = 0;
  let sg2a = 0;
  let sgG = 0;
  let g2 = 0;
  let sgAg = 0;

  let nf = 0;
  let sgo = 0;
  let sg2o = 0;
  let sgF = 0;
  let f2 = 0;
  let sgOf = 0;

  let nFwR = 0;
  let sxFw = 0;
  let sFwR = 0;
  let sxxFw = 0;
  let sfxFw = 0;

  await new Promise((resolve, reject) => {
    const parser = createReadStream(csvPath).pipe(
      parse({
        columns: true,
        relax_quotes: true,
        relax_column_count: true,
        skip_records_with_error: true,
      }),
    );
    parser.on("data", (row) => {
      const tour = String(row.tour || "").toLowerCase();
      if (!isHistoryTour(tour)) return;
      if (ckWant) {
        const ckRow = histCourseKeyFromRow(row);
        if (!ckRow || ckRow !== ckWant) return;
        const yr = parseInt(row.year, 10);
        if (Number.isFinite(yr) && yr < cy - 8) return;
      }

      const cp = num(row.course_par, NaN);
      const rs = num(row.round_score, NaN);
      if (!Number.isFinite(cp) || cp < 63 || cp > 76) return;
      if (!Number.isFinite(rs) || rs < 55 || rs > 95) return;

      const e = num(row.eagles_or_better, NaN);
      const b = num(row.birdies, NaN);
      const p = num(row.pars, NaN);
      const bg = num(row.bogies, NaN);
      const d = num(row.doubles_or_worse, NaN);
      if (![e, b, p, bg, d].every((v) => Number.isFinite(v) && v >= 0 && v <= 18)) return;
      const sumH = e + b + p + bg + d;
      if (Math.abs(sumH - 18) > 0.51) return;

      const stpRaw = rs - cp;
      const x = Math.max(-10, Math.min(10, stpRaw));
      n++;
      sx += x;
      sx2 += x * x;
      sy.eagles += e;
      sy.birdies += b;
      sy.pars += p;
      sy.bogeys += bg;
      sy.doubles += d;
      sxy.eagles += x * e;
      sxy.birdies += x * b;
      sxy.pars += x * p;
      sxy.bogeys += x * bg;
      sxy.doubles += x * d;

      const sgApp = num(row.sg_app, NaN);
      const girR = num(row.gir, NaN);
      if (Number.isFinite(sgApp) && Number.isFinite(girR) && girR > 0.05 && girR < 0.995) {
        const gc = girR * 18;
        ng++;
        sga += sgApp;
        sg2a += sgApp * sgApp;
        sgG += gc;
        g2 += gc * gc;
        sgAg += sgApp * gc;
      }

      const sgOtt = num(row.sg_ott, NaN);
      const da = num(row.driving_acc, NaN);
      if (Number.isFinite(sgOtt) && Number.isFinite(da) && da > 0.05 && da < 0.995) {
        const fc = da * N_FAIRWAY_HOLES;
        nf++;
        sgo += sgOtt;
        sg2o += sgOtt * sgOtt;
        sgF += fc;
        f2 += fc * fc;
        sgOf += sgOtt * fc;
      }

      let fwCt = NaN;
      if (Number.isFinite(da)) {
        if (da > 0.05 && da < 0.995) fwCt = da * N_FAIRWAY_HOLES;
        else if (da > 1 && da <= N_FAIRWAY_HOLES) fwCt = da;
        else if (da > N_FAIRWAY_HOLES && da <= 100) fwCt = (da / 100) * N_FAIRWAY_HOLES;
      }
      if (Number.isFinite(fwCt) && fwCt >= 0 && fwCt <= N_FAIRWAY_HOLES + 0.01) {
        nFwR++;
        sxFw += x;
        sFwR += fwCt;
        sxxFw += x * x;
        sfxFw += x * fwCt;
      }
    });
    parser.on("end", resolve);
    parser.on("error", reject);
  });

  /** @type {typeof empty} */
  const out = { ...empty, csv_path: csvPath, n_counts: n, n_gir_app: ng, n_fw_ott: nf, n_fw_stp: nFwR };

  if (n >= 400) {
    const vx = sx2 - (sx * sx) / n;
    if (vx > 1e-6) {
      /** @type {Record<string, { a: number; b: number }>} */
      const slopes = {};
      for (const k of ["eagles", "birdies", "pars", "bogeys", "doubles"]) {
        const vy = sy[k];
        const cov = sxy[k] - (sx * vy) / n;
        const b = cov / vx;
        const a = vy / n - b * (sx / n);
        slopes[k] = { a, b };
      }
      out.slopes = slopes;
    }
  }

  if (ng >= 400) {
    const vxa = sg2a - (sga * sga) / ng;
    const vyg = g2 - (sgG * sgG) / ng;
    const cag = sgAg - (sga * sgG) / ng;
    if (vxa > 1e-8 && vyg > 1e-8) out.r2_gir_app = (cag * cag) / (vxa * vyg);
  }
  if (nf >= 400) {
    const vxo = sg2o - (sgo * sgo) / nf;
    const vyf = f2 - (sgF * sgF) / nf;
    const cof = sgOf - (sgo * sgF) / nf;
    if (vxo > 1e-8 && vyf > 1e-8) out.r2_fw_ott = (cof * cof) / (vxo * vyf);
  }

  if (nFwR >= 400) {
    const denom = nFwR * sxxFw - sxFw * sxFw;
    if (denom > 1e-6) {
      const bFw = (nFwR * sfxFw - sxFw * sFwR) / denom;
      const aFw = (sFwR - bFw * sxFw) / nFwR;
      if (Number.isFinite(aFw) && Number.isFinite(bFw) && Math.abs(bFw) < 0.65) {
        out.fw_stp_line = { a: aFw, b: bFw, n: nFwR };
      }
    }
  }

  const blendW = blendWeightsFromHistCalib(out);
  out.w_gir_skill = blendW.w_gir_skill;
  out.w_ott_skill = blendW.w_ott_skill;
  out.w_ott_decomp = blendW.w_ott_decomp;

  const venueTag = ckWant ? ` at venue "${ckWant}"` : "";
  if (n >= 400) {
    console.log(
      `[fetch-dg] historical calibration${venueTag}: n_counts=${n}, n_gir_app=${ng} (R²≈${Number.isFinite(out.r2_gir_app) ? out.r2_gir_app.toFixed(3) : "?"}), n_fw_ott=${nf} (R²≈${Number.isFinite(out.r2_fw_ott) ? out.r2_fw_ott.toFixed(3) : "?"}), n_fw_stp=${nFwR}${out.fw_stp_line ? " (FW~stp line fit)" : ""}; projections blend GIR/fairways vs historical`,
    );
  } else {
    console.log(
      `[fetch-dg] historical calibration${venueTag}: only ${n} scored rounds in CSV (need ≥400 for count regression / stable R²) — using legacy count curve`,
    );
  }

  return out;
}

function clampMuSg(m) {
  const x = num(m, 0);
  if (!Number.isFinite(x)) return 0;
  return Math.max(-4, Math.min(4, x));
}

/** Robust field center for SG pillars (mean is pulled by long left tail and jams elites on FW/GIR caps). */
function fieldSkillMedian(samples) {
  const a = (samples || []).filter((x) => Number.isFinite(x)).slice().sort((p, q) => p - q);
  if (a.length < 8) return NaN;
  const mid = Math.floor(a.length / 2);
  return a.length % 2 ? a[mid] : (a[mid - 1] + a[mid]) / 2;
}

/** Fairway opportunities = # of par-4 + par-5 holes (driving holes) when all 18 pars are valid 3–5. */
function fairwayHoleCountFromPars(pars, fallback = N_FAIRWAY_HOLES) {
  if (!Array.isArray(pars) || pars.length !== 18) return fallback;
  let n = 0;
  for (const p of pars) {
    const v = Math.round(num(p, NaN));
    if (!Number.isFinite(v) || v < 3 || v > 5) return fallback;
    if (v === 4 || v === 5) n++;
  }
  if (n < 1) return fallback;
  return n;
}

/** preds/pre-tournament baseline_history_fit: expected strokes this round for this course (column names vary). */
function pretExpectedStrokesThisRound(row) {
  if (!row || typeof row !== "object") return NaN;
  const c = firstNumCol(row, [
    "predicted_round_score",
    "predicted_score",
    "round_score",
    "avg_score",
    "average_score",
    "adjusted_round_score",
    "adj_round_score",
    "model_prediction",
    "pred_score",
  ]);
  if (!c) return NaN;
  const v = num(row[c], NaN);
  if (!Number.isFinite(v) || v < 54 || v > 95) return NaN;
  return v;
}

/** μ-only fairways fallback: linear expected count vs strokes-to-par on n_fw scale. */
function fairwaysMuImputeOnly(stpVec, nFw) {
  if (!Number.isFinite(nFw) || nFw <= 0) return NaN;
  return 0.55 * nFw - 0.15 * stpVec;
}

/**
 * Expected fairways (N_fw hole scale) from SG:OTT vs the field median + small total-SG tilt (μ-only fallback mixed in lightly).
 */
function fairwaysExpectedFromSkill(muSg, sgOtt, nFw, fieldMeanOtt, drivingDistYds, fieldMeanDrive) {
  const mu = clampMuSg(muSg);
  const stp = -mu;
  const fallback = fairwaysMuImputeOnly(stp, nFw);
  const o = num(sgOtt, NaN);
  const m = num(fieldMeanOtt, NaN);
  if (!Number.isFinite(o) || !Number.isFinite(m)) return fairwayHitsExpectation(fallback, nFw);
  let rate = 0.56 + 0.72 * (o - m) + 0.08 * mu;
  let ottFw = rate * nFw;
  if (Number.isFinite(fallback)) ottFw = 0.02 * fallback + 0.98 * ottFw;
  const dy = num(drivingDistYds, NaN);
  const my = num(fieldMeanDrive, NaN);
  if (Number.isFinite(dy) && Number.isFinite(my) && dy >= 240 && dy <= 345 && my >= 265 && my <= 315) {
    ottFw += -0.021 * (dy - my);
  }
  return fairwayHitsExpectation(ottFw, nFw);
}

/** Expected GIR count (18-hole scale) from SG:APP vs field mean + small total-SG tilt (mirrors FW/OTT path). */
function girExpectedFromSkill(muSg, sgApp, nGirHoles, fieldMeanApp) {
  const mu = clampMuSg(muSg);
  const stp = -mu;
  const fallback = Math.max(6, Math.min(16, 11.5 - 0.25 * stp));
  const a = num(sgApp, NaN);
  const m = num(fieldMeanApp, NaN);
  if (!Number.isFinite(a) || !Number.isFinite(m)) return fallback;
  let rate = 0.6 + 0.34 * (a - m) + 0.04 * mu;
  rate = Math.max(0.48, Math.min(0.82, rate));
  const appGir = Math.max(6, Math.min(16, rate * nGirHoles));
  return Math.max(6, Math.min(16, 0.14 * fallback + 0.86 * appGir));
}

/** Default widens R2–R4 vs R1 so per-round projections separate (override GOLF_NODE_ROUND_MU_MULT). */
function parseRoundMuMult() {
  const def = [1, 0.945, 0.885, 0.82];
  const raw = process.env.GOLF_NODE_ROUND_MU_MULT;
  if (raw == null || !String(raw).trim()) return def;
  const parts = String(raw)
    .split(",")
    .map((s) => num(s.trim(), NaN));
  if (parts.length < 4 || parts.some((p) => !Number.isFinite(p))) return def;
  return parts.slice(0, 4);
}

function derivedStatsFromMuSg(muRaw, nFairwayHoles, opts = {}) {
  if (opts.countingFromRatesSg !== false) {
    return derivedStatsFromRatesAndSg(muRaw, nFairwayHoles, opts);
  }
  const mu_sg = clampMuSg(muRaw);
  let im = imputeCountsWithHistory(mu_sg, opts.histCountFit);
  const stpVec = -mu_sg;
  const nGir = Number.isFinite(opts.nGirHoles) ? opts.nGirHoles : 18;
  const skR = opts.skRow;
  const liveTrad = opts.liveTrad ?? null;
  let gir = girHitsFromRate01(
    girRate01FromDg(skR, liveTrad, { muSg: mu_sg, fieldMeanApp: opts.fieldMeanApp }),
    nGir,
  );
  if (!Number.isFinite(gir) && Number.isFinite(opts.sg_app) && Number.isFinite(opts.fieldMeanApp)) {
    gir = girExpectedFromSkill(mu_sg, opts.sg_app, nGir, opts.fieldMeanApp);
  }
  if (!Number.isFinite(gir)) gir = Math.max(6, Math.min(16, 11.5 - 0.25 * stpVec));
  const distFw = isPlausibleDrivingDistanceYds(opts.driving_distance) ? opts.driving_distance : NaN;
  let fairways = fairwayHitsFromRate01(fairwayRate01FromDg(skR, liveTrad, nFairwayHoles), nFairwayHoles);
  if (!Number.isFinite(fairways)) {
    fairways = projectedFairwaysFromSkillOnly(
      mu_sg,
      skR,
      nFairwayHoles,
      opts.fieldMeanOtt,
      distFw,
      opts.fieldMeanDrive,
      opts.histCountFit,
    );
  }
  const putts = Math.max(22, Math.min(35, 28.5 + 0.32 * stpVec - 0.1 * (gir - 11)));
  return {
    mu_sg,
    implied_mu_sg: mu_sg,
    eagles: im.eagles,
    birdies: im.birdies,
    pars: im.pars,
    bogeys: im.bogeys,
    doubles: im.doubles,
    gir,
    fairways,
    putts,
  };
}

/** Lowercase / hyphen-normalized keys + compact (no underscore) aliases for column lookup. */
function normalizedScalarBag(row) {
  /** @type {Record<string, unknown>} */
  const bag = Object.create(null);
  if (!row || typeof row !== "object") return bag;
  for (const [k0, v] of Object.entries(row)) {
    const k = String(k0).trim().toLowerCase().replace(/-/g, "_");
    if (bag[k] == null) bag[k] = v;
    const compact = k.replace(/_/g, "");
    if (compact && bag[compact] == null) bag[compact] = v;
  }
  return bag;
}

function pickFromBag(bag, keys) {
  for (const key of keys) {
    const lk = String(key).trim().toLowerCase().replace(/-/g, "_");
    for (const cand of [lk, lk.replace(/_/g, "")]) {
      if (!cand || !(cand in bag) || bag[cand] == null) continue;
      const v = num(bag[cand], NaN);
      if (Number.isFinite(v)) return v;
    }
  }
  return NaN;
}

/**
 * Strokes-gained pillars from preds/skill-ratings merged with preds/player-decompositions (same dg_id).
 * Both endpoints may use different column names; we resolve via aliases + normalized keys.
 */
function skillPillarsFromSkillRow(row) {
  if (!row || typeof row !== "object") return null;
  const bag = normalizedScalarBag(row);
  const pick = (keys) => pickFromBag(bag, keys);

  const sg_total = pick(["sg_total", "total", "overall", "strokes_gained_total", "total_sg", "true_sg_total"]);
  let sg_ott = pick([
    "sg_ott",
    "ott",
    "off_the_tee",
    "off_the_tee_sg",
    "strokes_gained_ott",
    "sg_ot",
    "sg_off_the_tee",
    "true_sg_ott",
  ]);
  let sg_app = pick([
    "sg_app",
    "app",
    "approach",
    "strokes_gained_app",
    "sg_approach",
    "true_sg_app",
  ]);
  let sg_arg = pick([
    "sg_arg",
    "arg",
    "around_the_green",
    "around_green",
    "strokes_gained_arg",
    "sg_around_the_green",
    "true_sg_arg",
  ]);
  let sg_putt = pick([
    "sg_putt",
    "putt",
    "putting",
    "strokes_gained_putt",
    "sg_putting",
    "true_sg_putt",
  ]);
  let sg_t2g = pick(["sg_t2g", "t2g", "strokes_gained_t2g", "sg_teetogreen", "true_sg_t2g"]);
  if (!Number.isFinite(sg_t2g) && [sg_ott, sg_app, sg_arg].every(Number.isFinite)) {
    sg_t2g = sg_ott + sg_app + sg_arg;
  }
  return {
    sg_total,
    sg_ott,
    sg_app,
    sg_arg,
    sg_putt,
    sg_t2g,
  };
}

/** Driving distance + accuracy from preds/skill-ratings (+ decompositions). Distance may be absolute yards (≈235–380) or DG "yards vs tour average" (≈±50). */
function drivingAttrsFromSkillBag(row) {
  const empty = {
    driving_distance: NaN,
    driving_accuracy: NaN,
    driving_dist: NaN,
    driving_acc: NaN,
    driving_distance_rating: NaN,
  };
  if (!row || typeof row !== "object") return empty;
  const bag = normalizedScalarBag(row);
  const distRatingOnly = pickFromBag(bag, [
    "driving_distance_rating",
    "driving_distance_skill",
    "driving_dist_skill",
    "distance_skill",
    "distance_vs_avg",
    "driving_distance_vs_avg",
    "dd_skill",
  ]);
  const dist = pickFromBag(bag, [
    "avg_driving_distance",
    "average_driving_distance",
    "mean_driving_distance",
    "avg_drive_distance",
    "avg_drive_dist",
    "driving_dist",
    "predicted_driving_distance",
    "predicted_avg_driving_distance",
    "driving_distance",
    "drive_distance",
    "distance",
    "dd",
    "ott_distance",
  ]);
  let acc = pickFromBag(bag, [
    "driving_accuracy",
    "driving_acc",
    "fairway_pct",
    "fw_pct",
    "fairways_hit_pct",
    "driving_accuracy_pct",
    "accuracy_ot",
    "accuracy_off_the_tee",
    "predicted_fw_pct",
    "fairway_accuracy",
    "fw_accuracy",
  ]);
  const accRating = Number.isFinite(acc) && acc > 0 && acc <= 1 ? acc * 100 : acc;
  let driving_distance = NaN;
  let driving_dist = NaN;
  let driving_distance_rating = NaN;
  if (Number.isFinite(distRatingOnly) && distRatingOnly >= -55 && distRatingOnly <= 55) {
    driving_distance_rating = distRatingOnly;
  }
  if (Number.isFinite(dist)) {
    if (isPlausibleDrivingDistanceYds(dist)) {
      driving_distance = dist;
      driving_dist = dist;
    } else if (!Number.isFinite(driving_distance_rating) && dist >= -55 && dist <= 55) {
      driving_distance_rating = dist;
    }
  }
  return {
    driving_distance,
    driving_accuracy: accRating,
    driving_dist,
    driving_acc: accRating,
    driving_distance_rating,
  };
}

function mergeSkillDrivingProfile(mergedRow) {
  const pillars = skillPillarsFromSkillRow(mergedRow) || {};
  const drv = drivingAttrsFromSkillBag(mergedRow);
  return { ...pillars, ...drv };
}

/**
 * Normalize preds/pre-tournament placement fields to implied probability (0–1).
 * odds_format from API: percent (default), decimal (fair odds 1/p), american (+/−).
 */
function normProb01(v, oddsFormat = "percent") {
  const x = num(v, NaN);
  if (!Number.isFinite(x)) return NaN;
  const fmt = String(oddsFormat || "percent").toLowerCase();
  if (fmt === "decimal") {
    if (x > 1 && x < 2000) return 1 / x;
    if (x > 0 && x <= 1) return x;
    return NaN;
  }
  if (fmt === "american") {
    if (x > 0) return 100 / (x + 100);
    if (x < 0) return Math.abs(x) / (Math.abs(x) + 100);
    return NaN;
  }
  if (x > 1.5) return x / 100;
  return x;
}

/** `current_round`: max(field-updates, live-hole-stats) — field can lag after a round ends. */
function dgCurrentRoundFromFieldOrLiveHole(fieldRaw, liveHoleStats) {
  return maxRoundFromFieldAndLiveHole(fieldRaw, liveHoleStats);
}

/** Export `display_round`: DataGolf `current_round` only; default **1** if absent (calendar day ≠ on-course round). */
function exportDisplayRoundFromDgField(fieldRaw, liveHoleStats) {
  const ds = String(fieldRaw?.date_start ?? fieldRaw?.dateStart ?? "").trim();
  if (dateStartIsFuture(ds)) return 1;
  if (isTournamentStartDay(ds)) {
    const fieldR = Math.round(num(fieldRaw?.current_round ?? fieldRaw?.CurrentRound, NaN));
    if (Number.isFinite(fieldR) && fieldR >= 1 && fieldR <= 4) return fieldR;
    return 1;
  }
  const api = dgCurrentRoundFromFieldOrLiveHole(fieldRaw, liveHoleStats);
  if (Number.isFinite(api) && api >= 1 && api <= 4) return Math.round(api);
  return 1;
}

function displayRoundLabel(r, tz) {
  const lab =
    r === 1 ? "R1 — next Thursday" : r === 2 ? "R2 — Friday" : r === 3 ? "R3 — Saturday" : r === 4 ? "R4 — Sunday" : `R${r}`;
  return `${lab} (auto, ${tz})`;
}

async function main() {
  const buildShotsWebOnFetch = process.env.GOLF_BUILD_SHOTS_WEB_ON_FETCH === "1";

  const key = loadApiKey();
  if (!key) {
    console.error(
      "Missing API key. Set DATAGOLF_API_KEY or create datagolf.local.json (see datagolf.local.example.json)."
    );
    process.exit(1);
  }

  const euroFieldSource = String(process.env.GOLF_EURO_FIELD_SOURCE || "")
    .trim()
    .toLowerCase()
    .replace(/[_-]+/g, "");
  const useInplayField =
    (TOUR === "euro" || TOUR === "dp") && (euroFieldSource === "inplay" || euroFieldSource === "live");

  let tourForFeeds = TOUR;
  /** @type {any} */
  let fieldRaw = null;
  /** @type {Array<{dg_id:number,player_name:string,country:string}>} */
  let fieldRows = [];
  let event_name = "";
  let course_used = "";
  let field_updates_course_used = "";
  let skipSchedule =
    String(process.env.GOLF_SKIP_GET_SCHEDULE_FIELD_ANCHOR || "").trim() === "1" || useInplayField;
  let anchor = null;

  if (useInplayField) {
    /**
     * Concurrent DP World weeks: /field-updates?tour=euro is one event while preds/in-play
     * can still be the other. Build a synthetic field from in-play for slot B publishes.
     */
    console.log("[fetch-dg] GOLF_EURO_FIELD_SOURCE=inplay — building field from preds/in-play…");
    const ipRaw = await fetchDg(
      "/preds/in-play",
      {
        tour: "euro",
        dead_heat: process.env.GOLF_IN_PLAY_DEAD_HEAT || "no",
        odds_format: process.env.GOLF_IN_PLAY_ODDS_FORMAT || "percent",
        file_format: "json",
      },
      key,
    );
    const ipInfo = ipRaw?.info && typeof ipRaw.info === "object" ? ipRaw.info : {};
    event_name = String(ipInfo.event_name || ipRaw?.event_name || "").trim();
    const ipRows = Array.isArray(ipRaw?.data) ? ipRaw.data : [];
    if (!event_name || ipRows.length < 8) {
      console.error(
        `[fetch-dg] in-play euro field unusable (event="${event_name}", n=${ipRows.length})`,
      );
      process.exit(1);
    }
    let holeStats = null;
    try {
      holeStats = await fetchDg("/preds/live-hole-stats", { tour: "euro", file_format: "json" }, key);
    } catch (e) {
      console.warn("[fetch-dg] live-hole-stats (inplay field):", e.message || e);
    }
    const holeCourse = String(
      (Array.isArray(holeStats?.courses) &&
        (holeStats.courses[0]?.course_name || holeStats.courses[0]?.name)) ||
        holeStats?.course_name ||
        "",
    ).trim();
    const rowCourse = String(ipRows.find((r) => r?.course)?.course || "").trim();
    // preds/in-play often uses short course codes ("LK"); prefer schedule venue when available.
    let scheduleCourse = "";
    try {
      const sched = await fetchDg("/get-schedule", { tour: "euro", upcoming_only: "no", file_format: "json" }, key);
      const rows = flattenScheduleEventRows(sched);
      const hit = rows.find((r) => {
        const nm = String(r?.event_name || r?.name || "").trim();
        return nm && fieldCandidateMatchesSchedule(nm, event_name);
      });
      scheduleCourse = String(hit?.course || hit?.course_name || "").trim();
    } catch (e) {
      console.warn("[fetch-dg] schedule course lookup (inplay field):", e.message || e);
    }
    const shortCode = rowCourse.length > 0 && rowCourse.length <= 4;
    course_used = scheduleCourse || holeCourse || (shortCode ? "" : rowCourse) || rowCourse;
    fieldRows = [];
    for (const p of ipRows) {
      const dg_id = Math.round(num(p.dg_id ?? p.dgId, NaN));
      const player_name = String(p.player_name || p.name || "").trim();
      if (!Number.isFinite(dg_id) || !player_name) continue;
      fieldRows.push({
        dg_id,
        player_name,
        country: String(p.country || "").trim(),
      });
    }
    tourForFeeds = "euro";
    fieldRaw = {
      event_name,
      event_id: ipInfo.event_id ?? ipRaw?.event_id ?? null,
      course_name: course_used,
      current_round: ipInfo.current_round ?? ipRaw?.current_round ?? null,
      field: fieldRows.map((r) => ({ ...r })),
      tour: "euro",
      last_updated: ipInfo.last_update || ipRaw?.last_update || null,
      _synthetic_from: "preds/in-play",
    };
    field_updates_course_used = course_used;
    course_used = resolveEventCourseUsed({
      eventName: event_name,
      courseUsed: course_used,
      fieldRaw,
    });
    console.log(
      `[fetch-dg] in-play field tour=euro "${event_name}" (${fieldRows.length} players, course="${course_used}")`,
    );
  } else {
  console.log("Fetching field-updates (comparing tours)…");
  const toursTry = fieldUpdatesTourCandidates(TOUR);
  const minPlayers = Math.max(8, Number(process.env.GOLF_FIELD_UPDATES_MIN_PLAYERS || "30"));
  const scored = [];
  for (const tour of toursTry) {
    try {
      const raw = await fetchDg("/field-updates", { tour, file_format: "json" }, key);
      const fieldRowsTry = buildFieldRowsFromFieldRaw(raw);
      const lu = raw.last_updated ?? raw.last_update ?? raw.updated_at;
      const ts = parseDgTimestamp(lu);
      const ev = String(raw.event_name || raw.eventName || "").trim();
      const crs = String(raw.course_name || raw.courseName || raw.course || "").trim();
      scored.push({ tour, raw, fieldRowsTry, ts, n: fieldRowsTry.length, ev, crs });
    } catch (e) {
      console.warn(`field-updates tour=${tour}:`, e.message || e);
    }
  }
  const viable = scored.filter((s) => s.n >= minPlayers);
  const pool = viable.length ? viable : scored.filter((s) => s.n > 0);
  if (!pool.length) {
    console.error("No field-updates from tours:", toursTry.join(", "));
    process.exit(1);
  }

  if (!skipSchedule) {
    anchor = await fetchCanonicalScheduleAnchor(TOUR, key);
    if (anchor) {
      const ac = anchor.course ? ` @ ${anchor.course}` : "";
      console.log(`[get-schedule] canonical upcoming: "${anchor.name}"${ac} (upcoming_only=${anchor.upcoming_only})`);
    } else {
      console.warn("[get-schedule] could not resolve upcoming event — preds/in-play fallback may decide.");
    }
  }

  let poolUse = pool;
  let narrowedBySchedule = false;
  if (!skipSchedule && anchor?.name) {
    const matched = pool.filter((s) => fieldCandidateMatchesSchedule(s.ev, anchor.name));
    if (matched.length) {
      poolUse = matched;
      narrowedBySchedule = true;
      console.log("[field-updates] schedule anchor matched:", matched.map((m) => `${m.tour}("${m.ev}")`).join(", "));
    } else {
      console.warn(
        "[field-updates] schedule anchor matched none — candidates:",
        pool.map((s) => `${s.tour}:${s.ev}`).join(" | ")
      );
    }
  }

  if (!narrowedBySchedule) {
    const ipLabels = Object.fromEntries(
      await Promise.all(toursTry.map(async (t) => [t, await fetchInPlayEventLabel(t, key)]))
    );
    for (const t of toursTry) {
      const ip = ipLabels[t];
      if (ip?.nm) console.log(`[preds/in-play] tour=${t} info="${ip.nm}" rows=${ip.rows}`);
    }
    const matchedIp = pool.filter((s) => {
      const ip = ipLabels[s.tour];
      return ip?.nm && fieldCandidateMatchesSchedule(s.ev, ip.nm);
    });
    if (matchedIp.length) {
      poolUse = matchedIp;
      console.log("[field-updates] preds/in-play anchor matched:", matchedIp.map((m) => `${m.tour}("${m.ev}")`).join(", "));
    } else if (!narrowedBySchedule) {
      console.warn(
        "[field-updates] preds/in-play matched none — picking field-updates by timestamp/order; tours:",
        pool.map((s) => `${s.tour}:${s.ev}`).join(" | ")
      );
    }
  }

  /* Timestamp-only picks can grab the wrong tour (e.g. LIV / opposite-field with newer last_updated).
   * If get-schedule anchored an event and any viable feed matches it, restrict to those feeds before sorting. */
  if (!skipSchedule && anchor?.name) {
    const anchorHits = pool.filter((s) => fieldCandidateMatchesSchedule(s.ev, anchor.name));
    if (anchorHits.length) {
      poolUse = anchorHits;
      console.log(
        "[field-updates] final schedule-anchor pool:",
        anchorHits.map((m) => `${m.tour}("${m.ev}", ts=${m.ts})`).join(", ")
      );
    }
  }

  poolUse.sort((a, b) => {
    const score = (s) => {
      let v = s.ts || 0;
      if (anchor?.name && fieldCandidateMatchesSchedule(s.ev, anchor.name)) v += 1e15;
      if (anchor?.course && s.crs) {
        const ac = foldComparableTitle(anchor.course);
        const sc = foldComparableTitle(s.crs);
        if (ac && sc && ac === sc) v += 1e14;
        else if (coursesClearlyDistinct(anchor.course, s.crs)) v -= 1e14;
      }
      return v;
    };
    const d = score(b) - score(a);
    if (d !== 0) return d;
    return toursTry.indexOf(a.tour) - toursTry.indexOf(b.tour);
  });
  const win = poolUse[0];
  tourForFeeds = win.tour;
  fieldRaw = win.raw;
  fieldRows = win.fieldRowsTry;
  event_name = String(fieldRaw.event_name || fieldRaw.eventName || "").trim();
  course_used = String(fieldRaw.course_name || fieldRaw.courseName || fieldRaw.course || "").trim();
  /** Before preds/pre-tournament may relabel `course_used`, remember field-updates’ course for hole-par validation. */
  field_updates_course_used = course_used;
  if (!skipSchedule && anchor?.name && fieldCandidateMatchesSchedule(event_name, anchor.name)) {
    event_name = anchor.name;
  }
  course_used = resolveEventCourseUsed({
    eventName: event_name,
    courseUsed: course_used,
    fieldRaw,
  });
  if (course_used !== field_updates_course_used) {
    console.log(
      `[fetch-dg] Course label resolved for dual-course venue: "${field_updates_course_used}" → "${course_used}"`,
    );
  }

  console.log(
    `[field-updates] chose tour=${tourForFeeds} "${event_name || "(unnamed)"}" (${fieldRows.length} players, ts=${win.ts}); scanned:`,
    scored.map((s) => `${s.tour}:${s.n}`).join(", ")
  );
  }

  const byDg = new Map(fieldRows.map((r) => [r.dg_id, r]));

  console.log("Fetching player-decompositions (SG pillars)…");
  /** @type {Map<number, object>} */
  const decompByDgRaw = new Map();
  async function fetchPlayerDecompositions(tourCode) {
    return fetchDg("/preds/player-decompositions", { tour: tourCode, display: "value", file_format: "json" }, key);
  }
  try {
    let decompJson = await fetchPlayerDecompositions(tourForFeeds);
    let decompList = rowsFromResponse(decompJson);
    if (!decompList.length && tourForFeeds && String(tourForFeeds).toLowerCase() !== "pga") {
      decompJson = await fetchPlayerDecompositions("pga");
      decompList = rowsFromResponse(decompJson);
    }
    for (const row of decompList) {
      const id = num(row.dg_id ?? row.dgId, NaN);
      if (!Number.isFinite(id)) continue;
      decompByDgRaw.set(Math.round(id), row);
    }
    console.log(`player-decompositions: ${decompByDgRaw.size} player rows`);
  } catch (e) {
    console.warn("player-decompositions skipped — pillar SG may only come from skill-ratings:", e.message || e);
  }

  console.log("Fetching skill-ratings…");
  let skillJson = {};
  try {
    skillJson = await fetchDg("/preds/skill-ratings", { display: "value", file_format: "json" }, key);
  } catch (e) {
    console.warn("skill-ratings failed — continuing with mu_sg≈0 fallback so projections.json still refresh:", e.message || e);
  }
  const skillList = rowsFromResponse(skillJson);
  const skillByDg = new Map();
  for (const row of skillList) {
    const id = num(row.dg_id ?? row.dgId, NaN);
    if (!Number.isFinite(id)) continue;
    const rid = Math.round(id);
    const merged = { ...(decompByDgRaw.get(rid) || {}), ...row };
    skillByDg.set(rid, mergeSkillDrivingProfile(merged));
  }
  for (const fr of fieldRows) {
    const fid = Math.round(num(fr.dg_id, NaN));
    if (!Number.isFinite(fid) || skillByDg.has(fid)) continue;
    const rawOnly = decompByDgRaw.get(fid);
    if (rawOnly) skillByDg.set(fid, mergeSkillDrivingProfile(rawOnly));
    else skillByDg.set(fid, mergeSkillDrivingProfile({ dg_id: fid }));
  }

  let betspertsSgApplied = 0;
  try {
    const bp = applyBetspertsSgToSkillByDg(skillByDg);
    betspertsSgApplied = bp.applied;
    console.log(
      `[fetch-dg] Betsperts SG overlay: ${bp.applied}/${bp.available} players (sg_total/ott/app/arg/putt/t2g)`,
    );
  } catch (e) {
    console.warn("[fetch-dg] Betsperts SG overlay skipped:", e.message || e);
  }

  console.log("Fetching preds/approach-skill (YTD → approach_skill_ytd.json for Course Fit shot bins)…");
  try {
    const asJson = await fetchDg("/preds/approach-skill", { period: "ytd", file_format: "json" }, key);
    const asList = rowsFromResponse(asJson);
    const slimPlayers = [];
    for (const row of asList) {
      const id = Math.round(num(row.dg_id, NaN));
      if (!Number.isFinite(id)) continue;
      slimPlayers.push(slimApproachSkillPlayerRow(row));
    }
    const approachPayload = {
      period: String(asJson.time_period || "ytd"),
      last_updated: asJson.last_updated ? String(asJson.last_updated) : new Date().toISOString(),
      players: slimPlayers,
    };
    writeFileSync(join(ROOT, "approach_skill_ytd.json"), JSON.stringify(approachPayload, null, 2), "utf8");
    console.log(`approach-skill: ${slimPlayers.length} players -> approach_skill_ytd.json`);
  } catch (e) {
    console.warn(
      "approach-skill skipped — Course Fit shot table needs `npm run fetch:dg` with a valid key:",
      e.message || e,
    );
  }

  /** event_avg traditional stats from preds/live-tournament-stats (GIR%, accuracy%, distance). */
  let liveTraditionalByDg = new Map();
  try {
    const statsParam =
      String(process.env.GOLF_PROJECTIONS_MERGE_LIVE_STATS || "distance,accuracy,gir").trim() ||
      "distance,accuracy,gir";
    const roundParam = String(process.env.GOLF_LIVE_TOURNAMENT_STATS_ROUND || "event_avg").trim() || "event_avg";
    const liveTsJson = await fetchDg(
      "/preds/live-tournament-stats",
      { stats: statsParam, round: roundParam, display: "value", file_format: "json" },
      key,
    );
    const lst = Array.isArray(liveTsJson?.live_stats)
      ? liveTsJson.live_stats
      : rowsFromResponse(liveTsJson);
    const evLive = String(liveTsJson?.event_name ?? liveTsJson?.eventName ?? "").trim();
    let overlapOk = false;
    if (lst.length && fieldRows.length) {
      const liveIds = new Set();
      for (const row of lst) {
        const lid = Math.round(num(row.dg_id ?? row.dgId, NaN));
        if (Number.isFinite(lid)) liveIds.add(lid);
      }
      let inter = 0;
      for (const fr of fieldRows) {
        if (liveIds.has(fr.dg_id)) inter++;
      }
      overlapOk = inter / fieldRows.length >= 0.72;
    }
    const titlesAlign =
      !evLive ||
      !event_name ||
      foldComparableTitle(evLive) === foldComparableTitle(event_name) ||
      eventsLikelySame(evLive, event_name);
    if (lst.length && (titlesAlign || overlapOk)) {
      for (const row of lst) {
        const pid = Math.round(num(row.dg_id ?? row.dgId, NaN));
        if (!Number.isFinite(pid)) continue;
        const dist = num(row.distance, NaN);
        const acc = num(row.accuracy, NaN);
        const gir = num(row.gir, NaN);
        liveTraditionalByDg.set(pid, { distance: dist, accuracy: acc, gir });
      }
      console.log(
        `live-tournament-stats: merged traditional stats for ${liveTraditionalByDg.size} players (round=${roundParam}${titlesAlign ? "" : ", title mismatch but field overlap OK"})`,
      );
    } else if (lst.length && evLive && event_name && !titlesAlign && !overlapOk) {
      console.warn(`live-tournament-stats event "${evLive}" vs field "${event_name}" — skip driving merge`);
    }
  } catch (e) {
    console.warn("live-tournament-stats merge skipped:", e.message || e);
  }

  const pretDeadHeat = (process.env.GOLF_PRE_TOURNAMENT_DEAD_HEAT || "yes").trim().toLowerCase();
  const pretOddsFormat = (process.env.GOLF_PRE_TOURNAMENT_ODDS_FORMAT || "decimal").trim().toLowerCase();
  const pretAddPos = (process.env.GOLF_PRE_TOURNAMENT_ADD_POSITION || "").trim();
  console.log("Fetching preds/pre-tournament…");
  let pretRaw = null;
  let pretList = [];
  try {
    const pretParams = {
      tour: tourForFeeds,
      dead_heat: pretDeadHeat === "no" ? "no" : "yes",
      odds_format: pretOddsFormat,
      file_format: "json",
    };
    if (pretAddPos) pretParams.add_position = pretAddPos;
    pretRaw = await fetchDg("/preds/pre-tournament", pretParams, key);
    pretList = asArray(pretRaw.baseline_history_fit).length
      ? asArray(pretRaw.baseline_history_fit)
      : asArray(pretRaw.baseline).length
        ? asArray(pretRaw.baseline)
        : rowsFromResponse(pretRaw);
  } catch (e) {
    console.warn("Pre-tournament skipped:", e.message);
  }

  /**
   * field-updates labels sometimes lag preds/pre-tournament; align titles when baseline covers the same field.
   * Never replace field-updates names from pret when titles/course disagree — high dg_id overlap alone can occur across
   * wrong-week or mismatched API metadata (e.g. stale pret event_name vs correct field-updates week).
   */
  const alignTitleFromPret =
    String(process.env.GOLF_ALIGN_EVENT_TITLE_FROM_PRETOURNAMENT || "0").trim() === "1";
  if (alignTitleFromPret && pretRaw && typeof pretRaw === "object" && pretList.length && fieldRows.length) {
    const row0 = pretList[0] && typeof pretList[0] === "object" ? pretList[0] : {};
    const pretEvt = String(
      pretRaw.event_name ||
        pretRaw.event ||
        pretRaw.Event ||
        row0.event_name ||
        row0.tournament_name ||
        row0.event ||
        "",
    ).trim();
    const pretCrs = String(
      pretRaw.course_name ||
        pretRaw.course ||
        pretRaw.course_used ||
        row0.course_name ||
        row0.course ||
        "",
    ).trim();
    const pretIds = new Set();
    for (const row of pretList) {
      const id = Math.round(num(row.dg_id ?? row.id ?? row.dgId, NaN));
      if (Number.isFinite(id)) pretIds.add(id);
    }
    let inter = 0;
    for (const fr of fieldRows) {
      if (pretIds.has(fr.dg_id)) inter++;
    }
    const cov = inter / fieldRows.length;
    const titlesComparable =
      pretEvt &&
      event_name &&
      (foldComparableTitle(pretEvt) === foldComparableTitle(event_name) ||
        eventsLikelySame(pretEvt, event_name) ||
        titleTokenOverlapRatio(pretEvt, event_name) >= 0.55);
    if (cov >= 0.92 && pretEvt && titlesComparable) {
      if (foldComparableTitle(pretEvt) !== foldComparableTitle(event_name)) {
        console.warn(
          `Using preds/pre-tournament event (${(cov * 100).toFixed(0)}% field dg_ids in baseline): "${pretEvt}" (field-updates had "${event_name}")`,
        );
        event_name = pretEvt;
      }
      if (
        pretCrs &&
        course_used &&
        foldComparableTitle(pretCrs) !== foldComparableTitle(course_used) &&
        !coursesClearlyDistinct(pretCrs, course_used)
      ) {
        console.warn(
          `Using preds/pre-tournament course (${(cov * 100).toFixed(0)}% overlap): "${pretCrs}" (field-updates had "${course_used}")`,
        );
        course_used = pretCrs;
      }
    } else if (cov >= 0.92 && pretEvt && foldComparableTitle(pretEvt) !== foldComparableTitle(event_name)) {
      console.warn(
        `Skipping preds/pre-tournament title "${pretEvt}" vs field "${event_name}" (${(cov * 100).toFixed(
          0,
        )}% dg overlap) — titles not comparable; keeping field-updates labels.`,
      );
    }
  }

  // Re-assert dual-course labels after pret may overwrite with parent club name.
  course_used = resolveEventCourseUsed({
    eventName: event_name,
    courseUsed: course_used,
    fieldRaw,
  });

  const pretByDg = new Map();
  for (const row of pretList) {
    const id = num(row.dg_id ?? row.id ?? row.dgId, NaN);
    if (!Number.isFinite(id)) continue;
    pretByDg.set(Math.round(id), {
      win: normProb01(row.win, pretOddsFormat),
      top_5: normProb01(row.top_5, pretOddsFormat),
      top_10: normProb01(row.top_10, pretOddsFormat),
      top_20: normProb01(row.top_20, pretOddsFormat),
      make_cut: normProb01(row.make_cut, pretOddsFormat),
    });
  }

  let liveHoleStatsForPars = null;
  if (String(process.env.GOLF_SKIP_LIVE_HOLE_STATS_HOLE_PARS || "").trim() !== "1") {
    try {
      console.log("Fetching preds/live-hole-stats (hole pars + course par for projections)…");
      liveHoleStatsForPars = await fetchDg(
        "/preds/live-hole-stats",
        { tour: tourForFeeds, file_format: "json" },
        key,
      );
    } catch (e) {
      console.warn("preds/live-hole-stats skipped:", e.message || e);
    }
  }

  let holeRes = resolveHoleParsForEvent({
    fieldRaw,
    course_used,
    event_name,
    field_updates_course_used,
    liveHoleStats: liveHoleStatsForPars,
  });
  holeRes = reconcileHoleParsWithCourseTable(holeRes, course_used, event_name);
  const hole_pars = holeRes.pars.map((x) => Math.round(num(x, 4)));
  const course_par_18 =
    hole_pars.length === 18 ? hole_pars.reduce((sum, p) => sum + Math.round(num(p, 4)), 0) : COURSE_PAR_18;
  const fairwayHolesThisCourse = fairwayHoleCountFromPars(hole_pars, N_FAIRWAY_HOLES);
  const hole_pars_source = holeRes.source;
  if (hole_pars_source === "generic") {
    console.warn(
      "Hole pars: no course/event match in course_holes*.json or CSV — using generic layout; add course_holes.local.json for this venue.",
    );
  } else {
    console.log(
      `Hole pars: ${hole_pars_source}${holeRes.detail ? ` (${holeRes.detail})` : ""} — course_par_18=${course_par_18}, fairway hole scale=${fairwayHolesThisCourse}`,
    );
  }

  course_used = formatCourseLabelForDisplay(course_used);
  const courseKeyHist = normCourseNameKey(course_used);
  if (courseKeyHist) {
    console.log(`[fetch-dg] Venue-scoped history/calibration: ${courseKeyHist}`);
  }
  const histCsvPath = join(GOLF_MODEL_ROOT, "data", "historical_rounds_all.csv");
  const histCalibPromise = loadHistoricalCsvCalibration(GOLF_MODEL_ROOT, courseKeyHist);
  let venueLiveActuals = {};
  for (const lipPath of [join(ROOT, "live-in-play.json"), join(GOLF_MODEL_ROOT, "alpha-caddie-web", "live-in-play.json")]) {
    if (!existsSync(lipPath)) continue;
    try {
      const lip = JSON.parse(readFileSync(lipPath, "utf8"));
      venueLiveActuals = resolveLiveRoundActualsByDg(lip, {
        roundPar: course_par_18,
        fairwayHoles: fairwayHolesThisCourse,
      });
      break;
    } catch {
      /* stale or missing live bundle */
    }
  }
  const recentVenueRows = courseKeyHist
    ? loadRecentVenueRoundRowsForProjections(ROOT, {
        courseKey: courseKeyHist,
        coursePar18: course_par_18,
        fairwayHoles: fairwayHolesThisCourse,
        actualsByDg: venueLiveActuals,
        eventName: event_name,
      })
    : [];
  if (recentVenueRows.length) {
    console.log(`[fetch-dg] Venue history: merging ${recentVenueRows.length} recent round row(s) at course`);
  }
  const venueScoringPromise = loadVenueHistoricalScoring(histCsvPath, courseKeyHist, course_used, {
    extraRows: recentVenueRows,
  });
  const pgaBenchMinYear = Math.round(num(process.env.GOLF_PGA_TOUR_BENCHMARK_MIN_YEAR, 2025)) || 2025;
  const pgaBenchMaxYear = Math.round(num(process.env.GOLF_PGA_TOUR_BENCHMARK_MAX_YEAR, 2026)) || 2026;
  const pgaBenchOpts = { minYear: pgaBenchMinYear, maxYear: pgaBenchMaxYear };
  const pgaBenchPromise = loadPgaTourMarketBenchmarks(GOLF_MODEL_ROOT, pgaBenchOpts);
  const pgaCourseBenchPromise = loadPgaTourCourseBenchmarks(GOLF_MODEL_ROOT, { recentYears: 12 });

  const pretStrokesByDg = new Map();
  for (const row of pretList) {
    const pid = Math.round(num(row.dg_id ?? row.id ?? row.dgId, NaN));
    if (!Number.isFinite(pid)) continue;
    const ex = pretExpectedStrokesThisRound(row);
    if (Number.isFinite(ex)) pretStrokesByDg.set(pid, ex);
  }
  if (pretStrokesByDg.size >= Math.min(40, Math.max(12, Math.floor(fieldRows.length * 0.25)))) {
    console.log(
      `[fetch-dg] preds/pre-tournament expected round strokes for ${pretStrokesByDg.size}/${fieldRows.length} players (course-aware μ_sg nudge)`,
    );
  } else if (pretList.length) {
    console.log(
      `[fetch-dg] preds/pre-tournament: ${pretList.length} rows — placement-only baseline (no per-round stroke column); μ_sg uses skill ratings.`,
    );
  }

  const fieldDgIds = new Set(
    fieldRows.map((fr) => Math.round(num(fr.dg_id, NaN))).filter((id) => Number.isFinite(id)),
  );
  const rollingTradByDg = await loadRollingTraditionalPctByDg(histCsvPath, fieldDgIds);
  const rollingCountByDg = await buildRollingHoleCountRatesByDg(histCsvPath, fieldDgIds);
  // Web mirror often has invitee/qualifier rounds missing from repo data/historical_rounds_all.csv.
  const webHistCsv = join(ROOT, "data", "historical_rounds_all.csv");
  if (webHistCsv !== histCsvPath && existsSync(webHistCsv)) {
    const webRates = await buildRollingHoleCountRatesByDg(webHistCsv, fieldDgIds);
    let filled = 0;
    for (const [id, rates] of webRates) {
      if (rollingCountByDg.has(id)) continue;
      rollingCountByDg.set(id, rates);
      filled++;
    }
    if (filled) {
      console.log(
        `[fetch-dg] Hole-count rates: filled ${filled} player(s) from alpha-caddie-web/data/historical_rounds_all.csv`,
      );
    }
  }
  const shardFilled = supplementHoleCountRatesFromPlayerShards(
    rollingCountByDg,
    fieldDgIds,
    join(ROOT, "player-history", "by-dg"),
  );
  if (shardFilled) {
    console.log(
      `[fetch-dg] Hole-count rates: filled ${shardFilled} player(s) from player-history/by-dg shards`,
    );
  }
  if (rollingTradByDg.size) {
    console.log(
      `[fetch-dg] Rolling DataGolf traditional GIR/FW rates: ${rollingTradByDg.size} players (historical_rounds_all.csv)`,
    );
    for (const [id, sk] of skillByDg) {
      const roll = rollingTradByDg.get(id);
      if (!roll) continue;
      if (Number.isFinite(roll.girRate01) && !Number.isFinite(girRate01FromDg(sk, null, { fieldMeanApp: NaN }))) {
        sk.dg_gir_pct = roll.girRate01;
      }
      if (Number.isFinite(roll.fwRate01) && !Number.isFinite(fairwayRate01FromDg(sk, null, N_FAIRWAY_HOLES))) {
        sk.dg_fairway_pct = roll.fwRate01;
      }
    }
  }
  if (rollingCountByDg.size) {
    console.log(
      `[fetch-dg] Rolling hole-count rates (bird/bog): ${rollingCountByDg.size} players (historical_rounds_all.csv)`,
    );
    for (const [id, sk] of skillByDg) {
      mergeHoleCountRatesIntoSkillRow(sk, rollingCountByDg.get(id));
    }
  }

  const ottSamples = [];
  for (const fr of fieldRows) {
    const sid = Math.round(num(fr.dg_id, NaN));
    if (!Number.isFinite(sid)) continue;
    const sk = skillByDg.get(sid);
    const o = num(sk?.sg_ott, NaN);
    if (Number.isFinite(o)) ottSamples.push(o);
  }
  /** Median SG:OTT in this field (mean is too low vs elite cluster and pins FW rate at the cap). */
  const fieldMeanOtt = fieldSkillMedian(ottSamples);

  const appSamples = [];
  for (const fr of fieldRows) {
    const sid = Math.round(num(fr.dg_id, NaN));
    if (!Number.isFinite(sid)) continue;
    const sk = skillByDg.get(sid);
    const a = num(sk?.sg_app, NaN);
    if (Number.isFinite(a)) appSamples.push(a);
  }
  /** Median SG:APP in this field (same robustness as OTT for GIR rate). */
  const fieldMeanApp = fieldSkillMedian(appSamples);

  const puttSamples = [];
  const argSamples = [];
  for (const fr of fieldRows) {
    const sid = Math.round(num(fr.dg_id, NaN));
    if (!Number.isFinite(sid)) continue;
    const sk = skillByDg.get(sid);
    const p = num(sk?.sg_putt, NaN);
    const a = num(sk?.sg_arg, NaN);
    if (Number.isFinite(p)) puttSamples.push(p);
    if (Number.isFinite(a)) argSamples.push(a);
  }
  const fieldMeanPutt = fieldSkillMedian(puttSamples);
  const fieldMeanArg = fieldSkillMedian(argSamples);

  const t2gSamples = [];
  for (const fr of fieldRows) {
    const sid = Math.round(num(fr.dg_id, NaN));
    if (!Number.isFinite(sid)) continue;
    const sk = skillByDg.get(sid);
    const t = num(sk?.sg_t2g, NaN);
    if (Number.isFinite(t)) t2gSamples.push(t);
  }
  const fieldMeanT2g = fieldSkillMedian(t2gSamples);

  const distSamples = [];
  for (const fr of fieldRows) {
    const sid = Math.round(num(fr.dg_id, NaN));
    if (!Number.isFinite(sid)) continue;
    const sk = skillByDg.get(sid);
    const d = impliedDrivingYardsFromSkillRow(sk);
    if (Number.isFinite(d) && d >= 240 && d <= 345) distSamples.push(d);
  }
  const fieldMeanDrive =
    distSamples.length >= 8 ? distSamples.reduce((a, b) => a + b, 0) / distSamples.length : NaN;

  const [histCalib, venueScoring, pgaTourBenchRaw, pgaTourCourseBenchRaw] = await Promise.all([
    histCalibPromise,
    venueScoringPromise,
    pgaBenchPromise,
    pgaCourseBenchPromise,
  ]);
  const pga_tour_market_benchmarks = serializePgaTourMarketBenchmarks(pgaTourBenchRaw);
  const pga_tour_course_benchmarks = serializePgaTourCourseBenchmarks(pgaTourCourseBenchRaw);
  const courseFairwayRate01 = courseAdjFromTableJson(course_used, "adj_driving_accuracy");
  const courseGirRate01 = courseAdjFromTableJson(course_used, "adj_gir");
  const courseAdjDrivingDistance = courseAdjFromTableJson(course_used, "adj_driving_distance");
  const courseFwWidth = courseAdjFromTableJson(course_used, "fw_width");
  const courseFwDifficulty = courseAdjFromTableJson(course_used, "fw_diff");
  const courseAdjScoreToPar = courseAdjFromTableJson(course_used, "adj_score_to_par");
  const courseFwWidthNorm = Number.isFinite(courseFwWidth)
    ? Math.max(0, Math.min(1, (courseFwWidth - 23.5) / (71.9 - 23.5)))
    : NaN;
  const courseBirdieEase = Number.isFinite(courseAdjScoreToPar) ? -0.12 * courseAdjScoreToPar : 0;
  const courseCountOpts = {
    courseFairwayRate01,
    courseGirRate01,
    courseFwWidthNorm,
    courseAdjDrivingDistance,
    courseFwDifficulty,
    courseBirdieEase,
  };
  if (!pgaTourBenchRaw?.meta?.skipped) {
    const b = pga_tour_market_benchmarks["Total score"];
    console.log(
      `[fetch-dg] PGA Tour market benchmarks (${pgaTourBenchRaw.meta?.min_year || "?"}–${pgaTourBenchRaw.meta?.max_year || "?"}): score μ=${b?.mean} σ=${b?.sd}`,
    );
  }
  if (Number.isFinite(venueScoring.venueAvgStp)) {
    console.log(
      `[fetch-dg] Venue scoring baseline: ${venueScoring.venueAvgStp >= 0 ? "+" : ""}${venueScoring.venueAvgStp.toFixed(2)} vs par (${venueScoring.source}, n=${venueScoring.nVenueRounds} rounds)`,
    );
  }

  const betspertsVenueMeta = enrichVenueScoringWithBetsperts(venueScoring, courseKeyHist || course_used, {
    nFw: fairwayHolesThisCourse,
  });
  if (betspertsVenueMeta.applied) {
    console.log(
      `[fetch-dg] Betsperts course metrics filled: ${betspertsVenueMeta.fills.join(",")} (${betspertsVenueMeta.facts?.name || "?"})`,
    );
  } else if (betspertsVenueMeta.facts) {
    console.log(
      `[fetch-dg] Betsperts course facts loaded: ${betspertsVenueMeta.facts.name} (grass=${betspertsVenueMeta.facts.green_grass || "—"}, correlated=${betspertsVenueMeta.facts.correlated?.length || 0})`,
    );
  }

  const base = [];
  for (const fr of fieldRows) {
    const id = fr.dg_id;
    const skRow = skillByDg.get(id);
    let mu_sg = skRow && Number.isFinite(skRow.sg_total) ? skRow.sg_total : 0;
    if (!Number.isFinite(mu_sg)) mu_sg = 0;

    if (pretStrokesByDg.size) {
      const dgS = pretStrokesByDg.get(id);
      if (Number.isFinite(dgS) && Number.isFinite(course_par_18)) {
        const modelS = course_par_18 - mu_sg;
        if (Number.isFinite(modelS)) mu_sg = clampMuSg(mu_sg - 0.45 * (dgS - modelS));
      }
    }

    const liveTrad = liveTraditionalByDg.get(id) ?? null;
    let driving_distance =
      skRow && Number.isFinite(skRow.driving_distance) && isPlausibleDrivingDistanceYds(skRow.driving_distance)
        ? skRow.driving_distance
        : liveTrad && Number.isFinite(liveTrad.distance) && isPlausibleDrivingDistanceYds(liveTrad.distance)
          ? liveTrad.distance
          : NaN;

    const im = imputeCountsWithHistory(mu_sg, histCalib);
    let eagles = im.eagles;
    let birdies = im.birdies;
    let pars = im.pars;
    let bogeys = im.bogeys;
    let doubles = im.doubles;

    const stpVec = -mu_sg;
    const girRate01 = girRate01FromDg(skRow, liveTrad, { muSg: mu_sg, fieldMeanApp });
    let gir = girHitsFromRate01(girRate01, 18);
    if (!Number.isFinite(gir)) gir = girExpectedFromSkill(mu_sg, skRow?.sg_app, 18, fieldMeanApp);

    const distForFw = isPlausibleDrivingDistanceYds(driving_distance)
      ? driving_distance
      : impliedDrivingYardsFromSkillRow(skRow);
    const fwRate01 = fairwayRate01FromDg(skRow, liveTrad, fairwayHolesThisCourse);
    let fairways = fairwayHitsFromRate01(fwRate01, fairwayHolesThisCourse);
    if (!Number.isFinite(fairways)) {
      fairways = projectedFairwaysFromSkillOnly(
        mu_sg,
        skRow,
        fairwayHolesThisCourse,
        fieldMeanOtt,
        distForFw,
        fieldMeanDrive,
        histCalib,
      );
    }
    const driving_accuracy = Number.isFinite(fwRate01) ? fwRate01 * 100 : NaN;

    const putts = Math.max(22, Math.min(35, 28.5 + 0.32 * stpVec - 0.1 * (gir - 11)));

    const pt = pretByDg.get(id) || {};
    const rowOut = {
      dg_id: id,
      player_name: fr.player_name,
      country: fr.country || undefined,
      mu_sg,
      implied_mu_sg: mu_sg,
      eagles,
      birdies,
      pars,
      bogeys,
      doubles,
      gir,
      fairways,
      putts,
      win: pt.win,
      top_5: pt.top_5,
      top_10: pt.top_10,
      top_20: pt.top_20,
      make_cut: pt.make_cut,
    };
    if (skRow) {
      for (const k of ["sg_total", "sg_ott", "sg_app", "sg_arg", "sg_putt", "sg_t2g"]) {
        if (Number.isFinite(skRow[k])) rowOut[k] = skRow[k];
      }
      if (Number.isFinite(skRow.driving_dist)) rowOut.driving_dist = skRow.driving_dist;
      if (Number.isFinite(skRow.driving_acc)) rowOut.driving_acc = skRow.driving_acc;
      if (Number.isFinite(skRow.driving_distance_rating)) {
        rowOut.driving_distance_rating = skRow.driving_distance_rating;
      }
    }
    if (isPlausibleDrivingDistanceYds(driving_distance)) {
      const dyInt = Math.round(driving_distance);
      rowOut.driving_distance = dyInt;
      rowOut.avg_driving_distance = dyInt;
    }
    if (Number.isFinite(driving_accuracy)) rowOut.driving_accuracy = Math.round(driving_accuracy * 10) / 10;
    if (Number.isFinite(fwRate01)) rowOut.dg_fairway_pct = Math.round(fwRate01 * 1000) / 1000;
    if (Number.isFinite(girRate01)) rowOut.dg_gir_pct = Math.round(girRate01 * 1000) / 1000;
    base.push(rowOut);
  }

  const fieldMeanMu =
    base.length > 0 ? base.reduce((s, r) => s + num(r.mu_sg, 0), 0) / base.length : 0;
  const courseFitRecipe = projectionCourseFitRecipe();
  let plus4CorMeta = null;
  const ctRowTailor = resolveCourseTableForVenue(course_used);
  const venueSgFit = await fitVenueSgImportanceFromCsv(histCsvPath, courseKeyHist);
  const sgImportance = mergeSgImportance(venueSgFit, ctRowTailor);
  const historyByDgTailor = loadPlayerHistoryRoundsByDg(join(ROOT, "player_round_history.json"), fieldDgIds);

  if (plus4CorEnabled()) {
    plus4CorMeta = applyPlus4CorToPlayers(base, {
      venueKey: courseKeyHist || course_used,
      courseUsed: course_used,
      historyPath: join(ROOT, "player_round_history.json"),
      applyExtras: makePlus4ExtrasApplicator(courseKeyHist || course_used),
    });
    console.log(
      `[fetch-dg] Plus4 COR course-fit: venue=${plus4CorMeta.venue || "?"} cor_courses=${plus4CorMeta.cor_courses?.length || 0} applied=${plus4CorMeta.applied}`,
    );
  } else {
    for (const row of base) {
      row.mu_sg = applyVenueCourseFitToMu(row.mu_sg, row.dg_id, venueScoring, fieldMeanMu);
      row.implied_mu_sg = row.mu_sg;
    }
    const tailoringMedians = fieldSgMedians(base);
    for (const row of base) {
      const shifts = computeCourseTailoringShifts({
        row,
        rounds: historyByDgTailor.get(Math.round(num(row.dg_id, NaN))) || [],
        sgImportance,
        fieldMedians: tailoringMedians,
        venueScoring,
        ctRow: ctRowTailor,
        teeWaveShift: 0,
      });
      applyCourseTailoringShiftsToRow(row, shifts, course_par_18);
    }
    if (sgImportance?.dominant) {
      console.log(
        `[fetch-dg] Course-tailored projections: dominant ${sgImportance.dominant} (${sgImportance.source}${sgImportance.n ? `, n=${sgImportance.n}` : ""}); recent-form window ${8}–${12} rds`,
      );
    }
  }
  const fieldMeanMuAdj =
    base.length > 0 ? base.reduce((s, r) => s + num(r.mu_sg, 0), 0) / base.length : fieldMeanMu;
  const fieldMeanDgFairways14 =
    base.length > 0 ? base.reduce((s, r) => s + num(r.fairways, 0), 0) / base.length : NaN;

  const tz = process.env.GOLF_OU_TZ || "America/New_York";
  const fieldDateStart = String(fieldRaw?.date_start ?? fieldRaw?.dateStart ?? "").trim();
  const preTournamentWeek = dateStartIsFuture(fieldDateStart);
  let fieldApiRound = dgCurrentRoundFromFieldOrLiveHole(fieldRaw, liveHoleStatsForPars);
  if (preTournamentWeek) fieldApiRound = 1;
  const dr = exportDisplayRoundFromDgField(fieldRaw, liveHoleStatsForPars);
  const roundMuMult = parseRoundMuMult();

  const applyPriorRoundAdj =
    !flatVenuePlayerScoreAnchorEnabled() &&
    String(process.env.GOLF_COURSE_PRIOR_ROUND_DIFFICULTY ?? "1").trim() !== "0";
  const flatVenueScore = flatVenuePlayerScoreAnchorEnabled();
  const formK = flatVenueScore ? 0 : num(process.env.GOLF_WITHIN_EVENT_FORM_CARRY, 0.025);
  if (flatVenueScore) {
    console.log("[fetch-dg] Flat venue player score: same all-time course average R1–R4; round separation from weather / pin / tee wave");
  }
  const formCap = num(process.env.GOLF_WITHIN_EVENT_FORM_CAP, 0.15);
  const formRuntimeK = num(process.env.GOLF_WITHIN_EVENT_FORM_RUNTIME_CARRY, 0.06);
  const formRuntimeCap = num(process.env.GOLF_WITHIN_EVENT_FORM_RUNTIME_CAP, 0.45);
  let histEventCtx = null;
  if (applyPriorRoundAdj && event_name && histCalib.csv_path && existsSync(histCalib.csv_path)) {
    histEventCtx = await loadEventRoundContextFromHistoricalCsv(
      histCalib.csv_path,
      event_name,
      courseKeyHist,
    );
  }
  if (histEventCtx) {
    const lipPaths = [
      join(ROOT, "live-in-play.json"),
      join(GOLF_MODEL_ROOT, "alpha-caddie-web", "live-in-play.json"),
    ];
    for (const lipPath of lipPaths) {
      if (!existsSync(lipPath)) continue;
      try {
        const lip = JSON.parse(readFileSync(lipPath, "utf8"));
        const rows = Array.isArray(lip?.data) ? lip.data : [];
        if (rows.length) {
          augmentEventContextWithInPlayRounds(
            histEventCtx,
            rows,
            course_par_18,
            base.map((r) => ({ dg_id: r.dg_id, mu_sg: r.mu_sg })),
          );
          console.log(`[fetch-dg] Within-event form: merged ${rows.length} in-play rows for current-week R1–R3`);
          break;
        }
      } catch (e) {
        console.warn("live-in-play.json within-event form:", e.message || e);
      }
    }
  }
  const projectionsOutPathEarly = PROJECTION_PATHS.projectionsPath;
  const dkPropsEarly = tryPreservePropsFromDisk(projectionsOutPathEarly, event_name, course_used);
  const dkFieldEarly = draftKingsDgIdsFromProjections({ props: dkPropsEarly });
  const useDkFieldEarly = dkFieldEarly.size >= 8;
  const dkFieldFilterEarly = useDkFieldEarly ? dkFieldEarly : null;
  const fieldMeanOptsEarly = useDkFieldEarly ? { minPlayers: 8, dgFilter: dkFieldEarly } : { minPlayers: 28 };
  if (useDkFieldEarly) {
    console.log(`[fetch-dg] Within-event field scope: DraftKings (${dkFieldEarly.size} golfers)`);
  }
  const withinFormMap =
    formK !== 0 && histEventCtx
      ? buildWithinEventFormMap(
          histEventCtx,
          base.map((r) => ({ dg_id: r.dg_id, mu_sg: r.mu_sg })),
          formK,
          formCap,
          undefined,
          dkFieldFilterEarly,
        )
      : new Map();
  let withinEventCountingMap = new Map();
  const historyJsonPath = join(ROOT, "player_round_history.json");
  if (event_name && existsSync(historyJsonPath)) {
    withinEventCountingMap = loadWithinEventCountingActualsFromHistoryJson(
      historyJsonPath,
      event_name,
      courseKeyHist,
      new Date().getFullYear(),
      course_par_18,
      venueScoring?.venueAvgBirdies,
      venueScoring?.venueAvgBogeys,
    );
    if (withinEventCountingMap.size) {
      console.log(
        `[fetch-dg] Within-event counting actuals: ${withinEventCountingMap.size} player(s) from player_round_history.json`,
      );
    }
  }
  const lipPath = join(ROOT, "live-in-play.json");
  if (event_name && existsSync(lipPath)) {
    try {
      const lip = JSON.parse(readFileSync(lipPath, "utf8"));
      const actualsByDg = resolveLiveRoundActualsByDg(lip, {
        roundPar: course_par_18,
        fairwayHoles: fairwayHolesThisCourse,
      });
      const liveCountingMap = buildWithinEventCountingMapFromLiveActuals(
        actualsByDg,
        course_par_18,
        venueScoring?.venueAvgBirdies,
        venueScoring?.venueAvgBogeys,
      );
      if (liveCountingMap.size > withinEventCountingMap.size) {
        withinEventCountingMap = liveCountingMap;
        console.log(
          `[fetch-dg] Within-event counting actuals: ${withinEventCountingMap.size} player(s) from live-in-play.json`,
        );
      }
    } catch (e) {
      console.warn("[fetch-dg] live-in-play counting actuals:", e.message || e);
    }
  }
  const fieldCountingFromEvent = histEventCtx ? fieldCountingMeansFromEventContext(histEventCtx) : null;
  const fieldCountingFromHistory =
    withinEventCountingMap.size > 0
      ? fieldCountingMeansFromWithinEventMap(withinEventCountingMap, fieldMeanOptsEarly)
      : null;
  const fieldCountingMeans = mergeFieldCountingMeansPreferWithin(
    fieldCountingFromHistory,
    fieldCountingFromEvent,
  );
  if (fieldCountingMeans) {
    const basisStub = {
      venue_avg_birdies: venueScoring.venueAvgBirdies,
      venue_avg_bogeys: venueScoring.venueAvgBogeys,
      venue_avg_gir: venueScoring.venueAvgGir,
      venue_avg_fairways: venueScoring.venueAvgFairways,
      venue_avg_pars: venueScoring.venueAvgPars,
    };
    updateProjectionBasisFromEventWeek(basisStub, fieldCountingMeans);
    if (Number.isFinite(basisStub.venue_avg_birdies)) venueScoring.venueAvgBirdies = basisStub.venue_avg_birdies;
    if (Number.isFinite(basisStub.venue_avg_bogeys)) venueScoring.venueAvgBogeys = basisStub.venue_avg_bogeys;
    if (Number.isFinite(basisStub.venue_avg_gir)) venueScoring.venueAvgGir = basisStub.venue_avg_gir;
    if (Number.isFinite(basisStub.venue_avg_fairways)) venueScoring.venueAvgFairways = basisStub.venue_avg_fairways;
    if (Number.isFinite(basisStub.venue_avg_pars)) venueScoring.venueAvgPars = basisStub.venue_avg_pars;
  }
  const priorCourseExcessByRound = {};
  const priorCourseStrokeShiftByRound = {};
  if (applyPriorRoundAdj) {
    for (let r = 1; r <= 4; r++) {
      const ex = blendedPriorRoundCourseExcess(
        liveHoleStatsForPars,
        histEventCtx,
        r,
        event_name,
        course_used,
      );
      priorCourseExcessByRound[r] = Number.isFinite(ex) ? Math.round(ex * 1000) / 1000 : null;
      priorCourseStrokeShiftByRound[r] = Number.isFinite(ex)
        ? Math.round(courseDifficultyStrokeShift(ex) * 1000) / 1000
        : 0;
    }
    const parts = [2, 3, 4]
      .filter((r) => Number.isFinite(priorCourseExcessByRound[r]))
      .map((r) => `R${r}:${priorCourseExcessByRound[r]}`);
    if (parts.length) {
      console.log(
        `[fetch-dg] Prior-round course scoring vs par (excess strokes, + = harder): ${parts.join(", ")} → applied to μ_SG / total_score for that round`,
      );
    }
  }

  function stripGirFairwaysPuttsIfTiny(o) {
    if (!o || typeof o !== "object") return;
    for (const k of ["gir", "fairways", "putts"]) {
      const v = o[k];
      if (v === 0 || v === 1) delete o[k];
    }
  }

  const histBlendW = blendWeightsFromHistCalib(histCalib);
  const players = [];
  const scoreSourceCounts = {
    player_venue_hist: 0,
    player_venue_skill_blend: 0,
    pret_tournament: 0,
    skill_around_venue_mean: 0,
    skill_around_round_venue_mean: 0,
    skill_rating: 0,
  };
  if (Number.isFinite(courseFairwayRate01)) {
    console.log(
      `[fetch-dg] Skill-specific FW/GIR: course adj_driving_accuracy=${courseFairwayRate01.toFixed(3)}, adj_gir=${Number.isFinite(courseGirRate01) ? courseGirRate01.toFixed(3) : "—"}`,
    );
  }
  const withinEventLiveWeek = dr >= 2 || withinEventCountingMap.size > 0;

  /** @type {Map<number, Map<number, object>>} */
  const holeSgByRound = new Map();
  /** @type {Map<number, Map<number, object>>} */
  const distSgByRound = new Map();
  if ((holeSgBlendEnabled() || distanceSgBlendEnabled()) && courseKeyHist) {
    const eventYearLive = (() => {
      const y = Math.round(
        num(
          fieldRaw?.year ?? fieldRaw?.season ?? fieldRaw?.event_year,
          NaN,
        ),
      );
      if (Number.isFinite(y) && y >= 2015 && y <= 2100) return y;
      return new Date().getUTCFullYear();
    })();
    const cutoffLive = Date.now();
    for (let rr = 1; rr <= 4; rr++) {
      const opts = {
        webRoot: ROOT,
        courseKey: courseKeyHist,
        courseName: course_used,
        cutoffMs: cutoffLive,
        eventName: event_name,
        eventYear: eventYearLive,
        targetRound: rr,
        fieldDgIds,
      };
      const [holeM, distM] = await Promise.all([
        holeSgBlendEnabled() ? buildHoleSgAdjustmentsAsOf(opts) : Promise.resolve(new Map()),
        distanceSgBlendEnabled() ? buildDistanceSgAdjustmentsAsOf(opts) : Promise.resolve(new Map()),
      ]);
      holeSgByRound.set(rr, holeM);
      distSgByRound.set(rr, distM);
    }
    const coveredHole = holeSgByRound.get(dr)?.size || 0;
    const coveredDist = distSgByRound.get(dr)?.size || 0;
    if (coveredHole || coveredDist) {
      console.log(
        `[fetch-dg] Granular SG blend R${dr}: hole=${coveredHole} players, distance(app/putt)=${coveredDist} players (course-focused)`,
      );
    }
  }

  for (let r = 1; r <= 4; r++) {
    const mult = flatVenueScore
      ? 1
      : withinEventLiveWeek && r >= 2
        ? 1
        : num(roundMuMult[r - 1], 1);
    const strokeShiftPrior = applyPriorRoundAdj ? num(priorCourseStrokeShiftByRound[r], 0) : 0;
    const fieldMeanMuRound = (() => {
      const samples = [];
      for (const row of base) {
        const formShift = formK !== 0 ? num(withinFormMap.get(`${row.dg_id}|${r}`), 0) : 0;
        let mu = r === 1 ? row.mu_sg : row.mu_sg * mult;
        if (applyPriorRoundAdj) mu = mu - strokeShiftPrior + formShift;
        samples.push(clampMuSg(mu));
      }
      return samples.length
        ? samples.reduce((s, v) => s + v, 0) / samples.length
        : fieldMeanMuAdj;
    })();
    /** @type {typeof players} */
    const roundRows = [];
    for (const row of base) {
      const formShift = formK !== 0 ? num(withinFormMap.get(`${row.dg_id}|${r}`), 0) : 0;
      let muForRound = r === 1 ? row.mu_sg : row.mu_sg * mult;
      if (applyPriorRoundAdj) {
        muForRound = muForRound - strokeShiftPrior + formShift;
      }
      muForRound = clampMuSg(muForRound);

      let st;
      const skRowR = skillByDg.get(row.dg_id);
      const distR = isPlausibleDrivingDistanceYds(row.driving_distance) ? row.driving_distance : NaN;
      const countingLiveTrad =
        !preTournamentWeek && (withinEventLiveWeek || fieldApiRound >= 2)
          ? (liveTraditionalByDg.get(row.dg_id) ?? null)
          : null;
      st = derivedStatsFromMuSg(muForRound, fairwayHolesThisCourse, {
        sg_ott: row.sg_ott,
        fieldMeanOtt,
        sg_app: row.sg_app,
        fieldMeanApp,
        fieldMeanPutt,
        fieldMeanArg,
        fieldMeanT2g,
        nGirHoles: 18,
        driving_distance: distR,
        fieldMeanDrive,
        histCountFit: histCalib,
        skRow: skRowR,
        liveTrad: countingLiveTrad,
        venueBird: venueScoring.venueAvgBirdies,
        venueBog: venueScoring.venueAvgBogeys,
        venuePars: venueScoring.venueAvgPars,
        venueGir: venueScoring.venueAvgGir,
        venueFairways: venueScoring.venueAvgFairways,
        venuePutts: venueScoring.venueAvgPutts,
        courseFairwayRate01,
        courseGirRate01,
        fieldMeanDgFairways14,
        makeCut: row.make_cut,
        hasSkillRatings: Number.isFinite(num(row.sg_total, NaN)),
        ...courseCountOpts,
      });
      const pretScore = pretStrokesByDg.get(row.dg_id);
      const scoreRes = resolveProjectionScoreToPar({
        dg_id: row.dg_id,
        round: r,
        muForRound,
        course_par_18,
        venueScoring,
        pretRoundScore: pretScore,
        fieldMeanMu: fieldMeanMuRound,
        courseAdjStp: courseAdjScoreToPar,
      });
      const holeAdj = holeSgByRound.get(r)?.get(Math.round(num(row.dg_id, NaN)));
      const distAdj = distSgByRound.get(r)?.get(Math.round(num(row.dg_id, NaN)));
      const scored = applyGranularSgToScoreStp(scoreRes.stp, holeAdj, distAdj, scoreRes.source);
      if (scored.source in scoreSourceCounts) scoreSourceCounts[scored.source]++;
      else if (scoreRes.source in scoreSourceCounts) scoreSourceCounts[scoreRes.source]++;
      const stp = scored.stp;
      const ts = course_par_18 + stp;

      const venueCounts = resolveProjectionCounts({
        dg_id: row.dg_id,
        round: r,
        muForRound,
        skillCounts: {
          eagles: st.eagles,
          birdies: st.birdies,
          pars: st.pars,
          bogeys: st.bogeys,
          doubles: st.doubles,
          gir: st.gir,
          fairways: st.fairways,
          putts: st.putts,
        },
        venueScoring,
        targetStp: stp,
        nFairwayHoles: fairwayHolesThisCourse,
        courseSkillAnchor: Number.isFinite(courseFairwayRate01) || Number.isFinite(courseGirRate01),
      });
      st.eagles = venueCounts.eagles;
      st.birdies = applyDistanceSgToBirdies(applyHoleSgToBirdies(venueCounts.birdies, holeAdj), distAdj);
      st.pars = venueCounts.pars;
      st.bogeys = venueCounts.bogeys;
      st.doubles = venueCounts.doubles;
      st.gir = venueCounts.gir;
      st.fairways = venueCounts.fairways;
      st.putts = venueCounts.putts;
      if (r >= 2 && withinEventCountingBlendEnabled() && withinEventCountingMap.size) {
        const priorByStat = buildPriorByStatForPlayer(withinEventCountingMap, row.dg_id, r);
        if (priorByStat) {
          const skillBeforeBlend = {
            eagles: st.eagles,
            birdies: st.birdies,
            pars: st.pars,
            bogeys: st.bogeys,
            doubles: st.doubles,
            gir: st.gir,
            fairways: st.fairways,
            putts: st.putts,
          };
          const blended = blendTowardWithinEventActuals(
            { ...skillBeforeBlend },
            priorByStat,
            r,
            { playerRow: row, skillCounts: skillBeforeBlend, fieldMeans: fieldCountingMeans },
          );
          st.eagles = blended.eagles;
          st.birdies = blended.birdies;
          st.pars = blended.pars;
          st.bogeys = blended.bogeys;
          st.doubles = blended.doubles;
          st.gir = blended.gir;
          st.fairways = blended.fairways;
          st.putts = blended.putts;
        }
      }
      if (r >= 2 && withinEventCountingBlendEnabled() && fieldCountingMeans) {
        applyFieldDayCountingLiftNatural(st, r, fieldCountingMeans, venueScoring);
      }
      const pl = {
        dg_id: row.dg_id,
        player_name: row.player_name,
        country: row.country,
        round: r,
        round_label: `R${r} (${WEEKDAYS[r - 1]})`,
        next_round: r,
        position: 0,
        mu_sg: Math.round(st.mu_sg * 1000) / 1000,
        implied_mu_sg: Math.round(st.implied_mu_sg * 1000) / 1000,
        ...(applyPriorRoundAdj && (strokeShiftPrior !== 0 || formShift !== 0)
          ? {
              prior_round_course_stroke_shift: Math.round(strokeShiftPrior * 1000) / 1000,
              within_event_form_shift: Math.round(formShift * 1000) / 1000,
            }
          : {}),
        score_to_par: Math.round(stp * 100) / 100,
        total_score: Math.round(ts * 100) / 100,
        course_par: course_par_18,
        score_source: scored.source,
        round_sd: RAW_ROUND_SD,
        gir: Math.round(st.gir * 100) / 100,
        fairways: Math.round(st.fairways * 100) / 100,
        putts: Math.round(st.putts * 100) / 100,
        eagles: Math.round(st.eagles * 1000) / 1000,
        birdies: Math.round(st.birdies * 100) / 100,
        pars: Math.round(st.pars * 100) / 100,
        bogeys: Math.round(st.bogeys * 100) / 100,
        doubles: Math.round(st.doubles * 1000) / 1000,
        win: Number.isFinite(row.win) ? Math.round(row.win * 10000) / 10000 : null,
        top_5: Number.isFinite(row.top_5) ? Math.round(row.top_5 * 10000) / 10000 : null,
        top_10: Number.isFinite(row.top_10) ? Math.round(row.top_10 * 10000) / 10000 : null,
        top_20: Number.isFinite(row.top_20) ? Math.round(row.top_20 * 10000) / 10000 : null,
        make_cut: Number.isFinite(row.make_cut) ? Math.round(row.make_cut * 10000) / 10000 : null,
        course_used: course_used || undefined,
      };
      stripGirFairwaysPuttsIfTiny(pl);
      for (const k of ["sg_total", "sg_ott", "sg_app", "sg_arg", "sg_putt", "sg_t2g"]) {
        if (Number.isFinite(row[k])) pl[k] = Math.round(row[k] * 1000) / 1000;
      }
      if (Number.isFinite(row.driving_distance)) {
        const dy = Math.round(row.driving_distance);
        pl.avg_driving_distance = dy;
        pl.driving_distance = dy;
      }
      if (Number.isFinite(row.driving_distance_rating)) {
        pl.driving_distance_rating = Math.round(row.driving_distance_rating * 100) / 100;
      }
      if (Number.isFinite(row.dg_gir_pct)) pl.dg_gir_pct = row.dg_gir_pct;
      if (Number.isFinite(row.dg_fairway_pct)) pl.dg_fairway_pct = row.dg_fairway_pct;
      if (Number.isFinite(row.driving_acc)) {
        pl.driving_acc = Math.round(row.driving_acc * 1000) / 1000;
      }
      const fw = st.fairways;
      if (Number.isFinite(fw) && fw > 1.02) {
        pl.driving_accuracy = Math.round(((fw / fairwayHolesThisCourse) * 100) * 10) / 10;
        pl.dg_fairway_pct = Math.round((fw / fairwayHolesThisCourse) * 1000) / 1000;
      }
      roundRows.push(pl);
    }
    roundRows.sort((a, b) => num(a.total_score, NaN) - num(b.total_score, NaN));
    for (let i = 0; i < roundRows.length; i++) roundRows[i].position = i + 1;
    players.push(...roundRows);
  }
  const srcParts = Object.entries(scoreSourceCounts)
    .filter(([, n]) => n > 0)
    .map(([k, n]) => `${k}:${n}`);
  if (srcParts.length) {
    console.log(`[fetch-dg] Round score sources (all rounds): ${srcParts.join(", ")}`);
  }

  let outrights = {};
  const skipDgOutrights =
    String(process.env.GOLF_SKIP_DG_OUTRIGHTS || "").trim() === "1" || useInplayField;
  if (skipDgOutrights) {
    console.log(
      "[datagolf-outrights] skipped (GOLF_SKIP_DG_OUTRIGHTS or in-play euro slot — DG euro outrights follow field-updates event)",
    );
  } else {
    try {
      console.log("Fetching DataGolf betting-tools/outrights for finish-position EV data…");
      const dgOutrights = await fetchDataGolfOutrightsApi({
        apiKey: key,
        tour: tourForFeeds,
        oddsFormat: "percent",
      });
      for (const msg of dgOutrights.logs || []) console.log("[datagolf-outrights]", msg);
      outrights = dgOutrights.outrights || {};
    } catch (e) {
      console.warn(
        "[datagolf-outrights] skipped; fetch:book-odds can merge sportsbook lines later:",
        e.message || e,
      );
    }
  }

  /** betting-tools/matchups — same markets as Shiny (decimal odds); stored raw for browser (no CORS). */
  const matchupMarkets = ["tournament_matchups", "round_matchups", "3_balls"];
  const matchups = {};
  for (const m of matchupMarkets) {
    try {
      console.log(`Fetching betting-tools/matchups (${m})…`);
      const raw = await fetchDg(
        "/betting-tools/matchups",
        { tour: tourForFeeds, market: m, odds_format: "decimal", file_format: "json" },
        key
      );
      if (raw && typeof raw === "object") matchups[m] = raw;
    } catch (e) {
      console.warn(`Matchups ${m} skipped:`, e.message);
    }
  }

  const projectionsOutPath = PROJECTION_PATHS.projectionsPath;
  const preservedProps = tryPreservePropsFromDisk(projectionsOutPath, event_name, course_used);

  const payload = {
    event_name,
    course_used,
    dk_league_slug: eventNameToDraftKingsSlug(event_name) || undefined,
    /** Betting tools + preds feeds must use this tour (may be `opp` while env says `pga`). */
    datagolf_feed_tour: tourForFeeds,
    /** Which upcoming event get-schedule used to choose amongst field-updates feeds (debug). */
    datagolf_schedule_anchor_event: anchor?.name || undefined,
    /** Stable compare for fetch-book-odds vs `/field-updates` (surpasses fuzzy-only title bugs). */
    datagolf_field_week_key: fieldWeekKey(event_name, course_used),
    ...(fieldDateStart ? { datagolf_field_date_start: fieldDateStart } : {}),
    ...(Number.isFinite(fieldApiRound) && fieldApiRound >= 1 && fieldApiRound <= 4
      ? { datagolf_field_current_round: Math.round(fieldApiRound) }
      : {}),
    display_round: dr,
    display_round_label: displayRoundLabel(dr, tz),
    updated_at: new Date().toISOString().replace(/\.\d{3}Z$/, "Z"),
    source:
      "DataGolf API (field-updates, preds/live-hole-stats hole pars, skill-ratings, player-decompositions, preds/live-tournament-stats when available, preds/pre-tournament, betting-tools/outrights, betting-tools/matchups)",
    /** Strokes-gained pillars (sg_total/ott/app/arg/putt/t2g) prefer Betsperts Rabbit Hole when mapped. */
    sg_source: betspertsSgApplied > 0 ? "betsperts" : "datagolf",
    betsperts_sg_n: betspertsSgApplied,
    /** App + nightly overlays treat Betsperts as primary for SG, course facts, RH trad, form windows. */
    prefer_betsperts: true,
    /** Web app: book columns are implied % (0–100); convert to American in UI like Shiny pct_to_american */
    outrights_odds_format: "percent",
    /** Stored raw from betting-tools/matchups with odds_format=decimal */
    matchups_odds_format: "decimal",
    /** Same-origin browser polls only; set >0 to enable silent projections reload (or ?poll=sec). */
    projections_poll_interval_sec: 0,
    datagolf_live_poll_interval_sec: 0,
    poll_datagolf_live_predictions: false,
    /** +EV / outrights: raw export probs (no model↔consensus blend line; no live-board nudges unless enabled). */
    outrights_model_blend_weight: 1,
    outright_win_score_blend: 0,
    outright_live_score_placement_nudge: false,
    outright_ev_live_leaderboard_model: false,
    outright_use_dg_placement_probs: false,
    outright_model_mc_sims_browser: 280,
    outright_model_mc_in_browser: false,
    course_par_18,
    hole_pars,
    hole_pars_source,
    prior_round_course_excess_strokes: priorCourseExcessByRound,
    prior_round_course_stroke_shift: priorCourseStrokeShiftByRound,
    projection_round_adjustments: {
      flat_venue_player_score: flatVenueScore,
      course_prior_round_difficulty: applyPriorRoundAdj,
      /** app.js must not add course_table static overlay when this is true (see courseProjectionDifficultyBakedInExport). */
      skip_runtime_course_overlay: applyPriorRoundAdj,
      within_event_form_carry: formK,
      within_event_form_cap: formCap,
      within_event_form_runtime_carry: formRuntimeK,
      within_event_form_runtime_cap: formRuntimeCap,
      within_event_counting_from_actuals: withinEventCountingMap.size > 0,
    },
    projection_course_basis: {
      fairway_holes_modeled: fairwayHolesThisCourse,
      course_adj_fairway_rate: Number.isFinite(courseFairwayRate01)
        ? Math.round(courseFairwayRate01 * 10000) / 10000
        : null,
      course_adj_gir_rate: Number.isFinite(courseGirRate01)
        ? Math.round(courseGirRate01 * 10000) / 10000
        : null,
      course_adj_score_to_par: Number.isFinite(courseAdjScoreToPar)
        ? Math.round(courseAdjScoreToPar * 1000) / 1000
        : null,
      course_birdie_ease: Number.isFinite(courseBirdieEase)
        ? Math.round(courseBirdieEase * 1000) / 1000
        : null,
      course_sg_importance: serializeSgImportanceForMeta(sgImportance),
      course_fit_recipe: courseFitRecipe,
      cor_method: plus4CorMeta?.method || null,
      cor_courses: plus4CorMeta?.cor_courses || null,
      betsperts_course: betspertsVenueMeta?.facts || null,
      betsperts_fills: betspertsVenueMeta?.fills?.length ? betspertsVenueMeta.fills : null,
      fairway_skill_spread_keep: Math.round(histBlendW.fairways.spreadKeep * 1000) / 1000,
      gir_skill_spread_keep: Math.round(histBlendW.gir.spreadKeep * 1000) / 1000,
      pret_expected_round_strokes_players: pretStrokesByDg.size,
      venue_avg_score_to_par: Number.isFinite(venueScoring.venueAvgStp)
        ? Math.round(venueScoring.venueAvgStp * 1000) / 1000
        : null,
      venue_avg_round_score:
        Number.isFinite(venueScoring.venueAvgStp) && Number.isFinite(course_par_18)
          ? Math.round((course_par_18 + venueScoring.venueAvgStp) * 100) / 100
          : null,
      venue_scoring_source: venueScoring.source,
      venue_historical_rounds: venueScoring.nVenueRounds,
      field_avg_score_by_round: Object.fromEntries(
        [...(venueScoring.fieldByRound || new Map()).entries()]
          .filter(([, v]) => v?.n >= 25 && Number.isFinite(v.avgScore))
          .map(([rnd, v]) => [String(rnd), Math.round(v.avgScore * 100) / 100]),
      ),
      event_week_field_avg_score_by_round: histEventCtx?.byRound
        ? Object.fromEntries(
            [...histEventCtx.byRound.entries()]
              .filter(([, v]) => v?.n >= 25 && v.n > 0 && Number.isFinite(v.sumStp))
              .map(([rnd, v]) => [
                String(rnd),
                Math.round((course_par_18 + v.sumStp / v.n) * 100) / 100,
              ]),
          )
        : {},
      field_counting_means_by_round: fieldCountingMeans || null,
      venue_avg_birdies: Number.isFinite(venueScoring.venueAvgBirdies)
        ? Math.round(venueScoring.venueAvgBirdies * 100) / 100
        : null,
      venue_avg_eagles: Number.isFinite(venueScoring.venueAvgEagles)
        ? Math.round(venueScoring.venueAvgEagles * 1000) / 1000
        : null,
      historical_venue_avg_birdies: Number.isFinite(venueScoring.historicalVenueAvgBirdies)
        ? Math.round(venueScoring.historicalVenueAvgBirdies * 1000) / 1000
        : null,
      historical_venue_avg_eagles: Number.isFinite(venueScoring.historicalVenueAvgEagles)
        ? Math.round(venueScoring.historicalVenueAvgEagles * 1000) / 1000
        : null,
      venue_avg_pars: Number.isFinite(venueScoring.venueAvgPars)
        ? Math.round(venueScoring.venueAvgPars * 100) / 100
        : null,
      venue_avg_bogeys: Number.isFinite(venueScoring.venueAvgBogeys)
        ? Math.round(venueScoring.venueAvgBogeys * 100) / 100
        : null,
      venue_avg_gir: Number.isFinite(venueScoring.venueAvgGir)
        ? Math.round(venueScoring.venueAvgGir * 100) / 100
        : null,
      venue_avg_fairways: Number.isFinite(venueScoring.venueAvgFairways)
        ? Math.round(venueScoring.venueAvgFairways * 100) / 100
        : null,
      venue_avg_putts: Number.isFinite(venueScoring.venueAvgPutts)
        ? Math.round(venueScoring.venueAvgPutts * 100) / 100
        : null,
    },
    pga_tour_market_benchmarks,
    pga_tour_course_benchmarks,
    historical_projection_calibration: {
      skipped: !!histCalib.skipped,
      csv_path: histCalib.csv_path || undefined,
      n_counts: histCalib.n_counts,
      n_gir_app: histCalib.n_gir_app,
      n_fw_ott: histCalib.n_fw_ott,
      n_fw_stp: histCalib.n_fw_stp,
      fw_stp_line: histCalib.fw_stp_line
        ? {
            a: Math.round(histCalib.fw_stp_line.a * 10000) / 10000,
            b: Math.round(histCalib.fw_stp_line.b * 10000) / 10000,
            n: histCalib.fw_stp_line.n,
          }
        : null,
      r2_gir_app: Number.isFinite(histCalib.r2_gir_app) ? Math.round(histCalib.r2_gir_app * 10000) / 10000 : null,
      r2_fw_ott: Number.isFinite(histCalib.r2_fw_ott) ? Math.round(histCalib.r2_fw_ott * 10000) / 10000 : null,
      w_gir_skill: Math.round(histCalib.w_gir_skill * 1000) / 1000,
      w_ott_skill: Math.round(histCalib.w_ott_skill * 1000) / 1000,
      w_ott_decomp: Math.round(histCalib.w_ott_decomp * 1000) / 1000,
      counting_blend_weights: (() => {
        const bw = blendWeightsFromHistCalib(histCalib);
        return {
          gir_spread_keep: Math.round(bw.gir.spreadKeep * 1000) / 1000,
          fairway_spread_keep: Math.round(bw.fairways.spreadKeep * 1000) / 1000,
        };
      })(),
    },
    players,
    props: preservedProps,
    outrights,
    matchups,
  };

  const dkFieldCal = draftKingsDgIdsFromProjections({ props: preservedProps });
  payload.projection_course_basis = ensureProjectionCourseBasisComplete(
    payload.projection_course_basis || {},
    payload,
  );
  const calResult = reconcileAllProjectionPlayerRows(payload, {
    minField: 8,
    venueScoring,
  });
  if (calResult?.venueScoreCalibrated?.rounds) {
    console.log(
      `[fetch-dg] Venue total-score calibration: ${calResult.venueScoreCalibrated.rounds} round(s) for players without course history`,
    );
  }
  if (calResult?.histVenueCalibrated?.rounds) {
    console.log(
      `[fetch-dg] Field venue anchor: ${calResult.histVenueCalibrated.rounds} round(s) toward historical scoring`,
    );
  }
  if (calResult?.calibrated?.rounds) {
    const pb = calResult.calibrated.pooled?.birdies;
    console.log(
      `[fetch-dg] Field market calibration: ${calResult.calibrated.rounds} round(s)${Number.isFinite(pb) ? `, pooled birdies≈${pb.toFixed(2)}` : ""}`,
    );
  }
  if (calResult?.eventPropBookAlignment?.applied) {
    const parts = Object.entries(calResult.eventPropBookAlignment.markets || {}).map(
      ([m, v]) => `${m} shift ${v.mu_shift} (n=${v.n_pairs}, Δ=${v.mean_delta})`,
    );
    if (parts.length) {
      console.log(`[fetch-dg] Event DK prop alignment: ${parts.join("; ")}`);
    }
  }

  const skipOutrightBake = String(process.env.GOLF_SKIP_OUTRIGHT_BAKE_ON_FETCH_DG || "").trim() === "1";
  if (skipOutrightBake) {
    console.log("[fetch-dg] Skipping outright_sim_probs bake (GOLF_SKIP_OUTRIGHT_BAKE_ON_FETCH_DG=1; refresh:live bakes after weather/pin).");
  } else {
    const outrightBake = applyOutrightSimProbsBake(payload);
    if (outrightBake) {
      console.log(
        `[fetch-dg] Baked outright sim probs for ${Object.keys(outrightBake.by_dg).length} players (${outrightBake.n_sims} sims).`,
      );
    } else {
      console.warn("[fetch-dg] outright_sim_probs bake skipped (empty MC field).");
    }
  }

  writeFileSync(projectionsOutPath, JSON.stringify(payload, null, 2), "utf8");
  if (PROJECTION_PATHS.tour === "pga" && projectionsOutPath !== PROJECTION_PATHS.legacyProjectionsPath) {
    copyFileSync(projectionsOutPath, PROJECTION_PATHS.legacyProjectionsPath);
  }
  if (!preservedProps.length) {
    console.log(
      "[fetch-dg] props[] empty — run `npm run fetch:book-odds` (DraftKings round O/U) after fetch:dg unless you set GOLF_RESET_PROPS=1 and intentionally cleared lines.",
    );
  }
  console.log(
    `Wrote ${players.length} projection rows (${fieldRows.length} players × 4 rounds), outrights: ${Object.keys(outrights).join(", ")}, matchups: ${Object.keys(matchups).join(", ")} -> ${projectionsOutPath}`
  );

  const rscriptCmd = findRscriptSync();
  const renderHost = String(process.env.RENDER || "").toLowerCase() === "true";
  const skipHistoryEnv = String(process.env.GOLF_SKIP_HISTORY_ON_FETCH_DG ?? "").trim();
  const skipHistoryOnFetchDg =
    skipHistoryEnv === "0"
      ? false
      : skipHistoryEnv === "1" || skipHistoryEnv === "" || (renderHost && skipHistoryEnv !== "0");
  const updateRoundsNode = join(__dirname, "update-historical-rounds-node.mjs");
  if (skipHistoryOnFetchDg) {
    console.log(
      "Skipping fetch:dg history rebuild — keeping existing player_round_history.json / historical_rounds_all.csv."
    );
  } else if (existsSync(updateRoundsNode) && key) {
    console.log("Updating data/historical_rounds_all.csv (DataGolf, Node: PGA + LIV) …");
    const ur = spawnSync(process.execPath, [updateRoundsNode], {
      cwd: ROOT,
      stdio: "inherit",
      env: applyHistoricalRoundsMergeDefaults({
        ...process.env,
        GOLF_MODEL_DIR: GOLF_MODEL_ROOT,
        DATAGOLF_API_KEY: key,
      }),
    });
    if (ur.status !== 0) {
      console.warn(
        "update-historical-rounds-node.mjs exited with code",
        ur.status,
        "— continuing with existing historical_rounds_all.csv."
      );
    }
  }

  const historyScript = join(__dirname, "build-player-history.mjs");
  const embedHistoryScript = join(__dirname, "embed-player-history.mjs");
  if (!skipHistoryOnFetchDg && existsSync(historyScript)) {
    console.log("Rebuilding player_round_history.json from historical_rounds_all.csv (+ hole_data) …");
    const r = spawnSync(process.execPath, [historyScript], {
      cwd: ROOT,
      stdio: "inherit",
      env: { ...process.env, GOLF_MODEL_DIR: GOLF_MODEL_ROOT },
    });
    if (r.status !== 0) console.warn("build-player-history.mjs exited with code", r.status);
    else if (existsSync(embedHistoryScript)) {
      const er = spawnSync(process.execPath, [embedHistoryScript], {
        cwd: ROOT,
        stdio: "inherit",
        env: process.env,
      });
      if (er.status !== 0) console.warn("embed-player-history.mjs exited with code", er.status);
    }
  }

  const pgaHistoryR = join(GOLF_MODEL_ROOT, "scripts", "build_alpha_caddie_web_history_pga.R");
  if (
    process.env.ALPHA_CADDIE_PGA_HISTORY === "1" &&
    existsSync(pgaHistoryR) &&
    rscriptCmd
  ) {
    console.log("ALPHA_CADDIE_PGA_HISTORY=1: overwriting player_round_history.json from pgatouR …");
    const rr = spawnSync(rscriptCmd, [pgaHistoryR, GOLF_MODEL_ROOT], {
      cwd: ROOT,
      stdio: "inherit",
      env: { ...process.env, GOLF_MODEL_DIR: GOLF_MODEL_ROOT },
    });
    if (rr.status !== 0) {
      console.warn("build_alpha_caddie_web_history_pga.R exited with code", rr.status);
    } else if (existsSync(embedHistoryScript)) {
      const er2 = spawnSync(process.execPath, [embedHistoryScript], {
        cwd: ROOT,
        stdio: "inherit",
        env: process.env,
      });
      if (er2.status !== 0) console.warn("embed-player-history.mjs exited with code", er2.status);
    }
  }

  const shotsWebScript = join(__dirname, "build-player-shots-web.mjs");
  if (buildShotsWebOnFetch && existsSync(shotsWebScript)) {
    console.log(
      "Running build-player-shots-web.mjs (full shot rows only if GOLF_USE_ALL_SHOTS_CSV=1 and CSV exists) …",
    );
    const sr = spawnSync(process.execPath, [shotsWebScript], {
      cwd: ROOT,
      stdio: "inherit",
      env: { ...process.env, GOLF_MODEL_DIR: GOLF_MODEL_ROOT },
    });
    if (sr.status !== 0) console.warn("build-player-shots-web.mjs exited with code", sr.status);
  } else if (!buildShotsWebOnFetch) {
    console.log(
      "Skipping player_shots_web.json rebuild and all_shots CSV mirror (set GOLF_BUILD_SHOTS_WEB_ON_FETCH=1 to enable)."
    );
  }

  mirrorModelDataToWeb(GOLF_MODEL_ROOT, ROOT);

  const buildCourseTable = join(__dirname, "build-course-table-json.mjs");
  if (existsSync(buildCourseTable)) {
    const bt = spawnSync(process.execPath, [buildCourseTable], {
      cwd: ROOT,
      stdio: "inherit",
      env: process.env,
    });
    if (bt.status !== 0) {
      console.warn("build-course-table-json.mjs exited with code", bt.status, "— continuing.");
    }
  }
}

main().catch((e) => {
  console.error(e);
  process.exit(1);
});
