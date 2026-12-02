/**
 * Precompute Course Key Stats (finish correlations + field fit) for the active venue.
 *
 * Reads course-history shards, Rabbit Hole betting viz, course facts, approach skill,
 * and projections field — writes data/course_key_stats.json for instant UI paint.
 *
 *   node scripts/build-course-key-stats.mjs
 *   node scripts/build-course-key-stats.mjs --tour=euro
 *   node scripts/build-course-key-stats.mjs --all-courses
 */
import { existsSync, mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { normCourseNameKey } from "./course-name-key.mjs";

const __dirname = dirname(fileURLToPath(import.meta.url));
const WEB = join(__dirname, "..");
const ROOT = join(WEB, "..");
/** Last N tournaments at the venue for finish-correlation course history (~N years when annual). */
const COURSE_HISTORY_EVENTS = 3;
const APPROACH_BINS = [
  { sgKey: "50_100_fw_sg_per_shot", countKey: "50_100_fw_shot_count", label: "Proximity 50–100" },
  { sgKey: "100_150_fw_sg_per_shot", countKey: "100_150_fw_shot_count", label: "Proximity 100–150" },
  { sgKey: "150_200_fw_sg_per_shot", countKey: "150_200_fw_shot_count", label: "Proximity 150–200" },
  { sgKey: "over_200_fw_sg_per_shot", countKey: "over_200_fw_shot_count", label: "Proximity 200+" },
  { sgKey: "under_150_rgh_sg_per_shot", countKey: "under_150_rgh_shot_count", label: "Proximity Rough <150" },
  { sgKey: "over_150_rgh_sg_per_shot", countKey: "over_150_rgh_shot_count", label: "Proximity Rough 150+" },
];

/** Venue approach mix % from course-table long/short + rough (not field YTD counts). */
function venueApproachMixShares(courseRow) {
  const shares = new Map();
  if (!courseRow) return shares;
  const g150 = Math.max(0, num(courseRow.greater_150_sg, 0));
  const l150 = Math.max(0, num(courseRow.less_150_sg, 0));
  const tot = g150 + l150;
  if (!(tot > 1e-6)) return shares;
  const rgh = Math.max(0, num(courseRow.rgh_diff, 0));
  const rghShare = Math.min(0.28, 0.08 + rgh * 0.35);
  const fwShare = 1 - rghShare;
  const weights = [
    fwShare * (l150 / tot) * 0.28,
    fwShare * (l150 / tot) * 0.72,
    fwShare * (g150 / tot) * 0.58,
    fwShare * (g150 / tot) * 0.42,
    rghShare * (0.55 * (l150 / tot) + 0.2),
    rghShare * (0.55 * (g150 / tot) + 0.2),
  ];
  const sum = weights.reduce((a, b) => a + b, 0) || 1;
  APPROACH_BINS.forEach((def, i) => shares.set(def.sgKey, (weights[i] / sum) * 100));
  return shares;
}

function resolveCourseTableRow(venueRaw, tableJson) {
  const want = normCourseNameKey(venueRaw);
  if (!want) return null;
  const rows = Array.isArray(tableJson?.courses)
    ? tableJson.courses
    : Array.isArray(tableJson?.rows)
      ? tableJson.rows
      : Array.isArray(tableJson)
        ? tableJson
        : [];
  let best = null;
  let bestScore = 0;
  for (const row of rows) {
    const key = normCourseNameKey(row.course || row.course_name || row.name || "");
    if (!key) continue;
    if (key === want) return row;
    if (want.includes(key) || key.includes(want)) {
      const score = Math.min(key.length, want.length);
      if (score > bestScore) {
        bestScore = score;
        best = row;
      }
    }
  }
  return best;
}

const ALL_COURSES = process.argv.includes("--all-courses");
const TOUR_ARG = (() => {
  const raw = process.argv.find((a) => String(a).startsWith("--tour="));
  const v = String(raw || "").split("=")[1] || "";
  return v.trim().toLowerCase() === "euro" ? "euro" : "pga";
})();
const EURO_SLOT = (() => {
  const raw = process.argv.find((a) => String(a).startsWith("--slot="));
  const v = String(raw || "").split("=")[1] || "a";
  return v.trim().toLowerCase() === "b" ? "b" : "a";
})();
const CKS_OUT_NAME =
  TOUR_ARG === "euro"
    ? EURO_SLOT === "b"
      ? "course_key_stats-euro-b.json"
      : "course_key_stats-euro.json"
    : "course_key_stats.json";

function num(v, d = NaN) {
  const n = Number(v);
  return Number.isFinite(n) ? n : d;
}

function readJson(path) {
  if (!existsSync(path)) return null;
  try {
    return JSON.parse(readFileSync(path, "utf8"));
  } catch {
    return null;
  }
}

function pearson(xs, ys) {
  const n = xs.length;
  if (n < 8) return NaN;
  let sx = 0;
  let sy = 0;
  let sxx = 0;
  let syy = 0;
  let sxy = 0;
  for (let i = 0; i < n; i++) {
    sx += xs[i];
    sy += ys[i];
    sxx += xs[i] * xs[i];
    syy += ys[i] * ys[i];
    sxy += xs[i] * ys[i];
  }
  const nume = n * sxy - sx * sy;
  const den = Math.sqrt((n * sxx - sx * sx) * (n * syy - sy * sy));
  return den > 0 ? nume / den : NaN;
}

function meanSd(vals) {
  const xs = vals.filter((v) => Number.isFinite(v));
  if (!xs.length) return { mean: NaN, sd: NaN };
  const mean = xs.reduce((a, b) => a + b, 0) / xs.length;
  const sd = Math.sqrt(xs.reduce((a, b) => a + (b - mean) ** 2, 0) / Math.max(1, xs.length)) || 1;
  return { mean, sd };
}

function parseFinishRank(finText) {
  const s = String(finText || "").trim().toUpperCase();
  if (!s || s === "CUT" || s === "WD" || s === "DQ" || s === "MDF") return NaN;
  const m = s.match(/T?(\d+)/);
  return m ? Math.round(num(m[1], NaN)) : NaN;
}

/**
 * Win-weighted success score from finish rank.
 * Linear -finish overweights T30 vs T40 noise; this keeps wins / top finishes dominant.
 */
function finishSuccessScore(finish) {
  const f = num(finish, NaN);
  if (!Number.isFinite(f) || f <= 0) return NaN;
  // ~1.00 win, ~0.48 5th, ~0.32 10th, ~0.20 20th, ~0.12 40th
  return Math.pow(Math.max(1, f), -0.7);
}

function yardsToLengthLabel(yards) {
  const y = num(yards, NaN);
  if (!Number.isFinite(y) || y <= 0) return null;
  if (y < 6800) return "Very Short";
  if (y < 7000) return "Short";
  if (y < 7200) return "Average";
  if (y < 7400) return "Long";
  return "Very Long";
}

function shardFileName(courseKey) {
  const safe = String(courseKey || "")
    .replace(/[^a-z0-9]+/g, "-")
    .replace(/^-+|-+$/g, "")
    .slice(0, 96);
  return `${safe || "unknown"}.json`;
}

function displayName(raw) {
  const s = String(raw || "").trim();
  if (!s) return "";
  if (s.includes(",")) {
    const [last, first] = s.split(",").map((x) => x.trim());
    if (first && last) return `${first} ${last}`;
  }
  return s;
}

function courseKeysForVenue(venueRaw, manifestCourses) {
  const raw = String(venueRaw || "").trim();
  const keys = new Set();
  if (!raw) return [];
  const full = normCourseNameKey(raw);
  if (full) keys.add(full);
  const parts = raw.includes(" · ") || raw.includes(";") ? raw.split(/\s*[·;]\s*/) : [raw];
  for (const part of parts) {
    const k = normCourseNameKey(part);
    if (!k) continue;
    keys.add(k);
    const tokens = k.split(/\s+/).filter(Boolean);
    for (let i = tokens.length - 1; i >= 2; i--) keys.add(tokens.slice(0, i).join(" "));
  }
  for (const c of manifestCourses || []) {
    const ck = normCourseNameKey(c.course_key || "");
    if (!ck) continue;
    if (full.includes(ck) || [...keys].some((k) => k.includes(ck) || ck.includes(k))) keys.add(ck);
  }
  return [...keys];
}

function loadEntriesForKeys(keys, manifestCourses) {
  const dir = join(WEB, "player-history", "by-course");
  const files = new Set();
  for (const k of keys) {
    files.add(shardFileName(k));
    for (const c of manifestCourses || []) {
      const ck = normCourseNameKey(c.course_key || "");
      if (ck === k && c.file) files.add(String(c.file));
    }
  }
  const seen = new Set();
  const entries = [];
  for (const file of files) {
    const j = readJson(join(dir, file));
    if (!j?.entries?.length) continue;
    for (const e of j.entries) {
      const row = e.row && typeof e.row === "object" ? e.row : e;
      const dgId = Math.round(num(e.dg_id ?? row?.dg_id, NaN));
      if (!Number.isFinite(dgId)) continue;
      const sk = Math.round(num(row?.sortKey, NaN));
      const dk = Number.isFinite(sk) && sk > 0
        ? `${dgId}|${sk}`
        : `${dgId}|${row?.year}|${row?.round_num}|${String(row?.event_name || "").toLowerCase()}`;
      if (seen.has(dk)) continue;
      seen.add(dk);
      entries.push({ dgId, row });
    }
  }
  return entries;
}

/**
 * DP World / missing by-course shards: pull venue rounds from player-history/by-dg.
 * Also returns a rounds-by-dg map for nearby-year form hydration when ShotLink splits are zero.
 *
 * STRICT: only keep rounds whose course_name matches the venue. Event-name matching alone
 * polluted shards (e.g. Albany filled with Jumeirah/Doral/WGC junk) and killed ARG signal.
 */
function loadEntriesFromByDg(venueRaw, eventName = "") {
  const dir = join(WEB, "player-history", "by-dg");
  if (!existsSync(dir)) return { entries: [], roundsByDg: new Map() };
  const venueKeys = courseKeysForVenue(venueRaw, []).filter(Boolean);
  void eventName;
  const roundsByDg = new Map();
  const seen = new Set();
  const entries = [];
  for (const file of readdirSync(dir)) {
    if (!file.endsWith(".json")) continue;
    const dgId = Math.round(num(file.replace(/\.json$/i, ""), NaN));
    if (!Number.isFinite(dgId)) continue;
    const j = readJson(join(dir, file));
    const rounds = Array.isArray(j) ? j : Array.isArray(j?.rounds) ? j.rounds : [];
    if (!rounds.length) continue;
    roundsByDg.set(dgId, rounds);
    for (const row of rounds) {
      const courseKey = normCourseNameKey(row?.course_name || "");
      const eventKey = normCourseNameKey(row?.event_name || "");
      const courseHit =
        courseKey &&
        venueKeys.some((k) => {
          if (!k || k.length < 5) return false;
          // Require real overlap — not tiny token collisions.
          return courseKey === k || courseKey.includes(k) || (k.length >= 8 && k.includes(courseKey));
        });
      if (!courseHit) continue;
      const sk = Math.round(num(row?.sortKey, NaN));
      const dk = Number.isFinite(sk) && sk > 0
        ? `${dgId}|${sk}`
        : `${dgId}|${row?.year}|${row?.round_num}|${eventKey}`;
      if (seen.has(dk)) continue;
      seen.add(dk);
      entries.push({
        dgId,
        row: {
          ...row,
          dg_id: dgId,
          course_name: row.course_name || venueRaw,
        },
      });
    }
  }
  return { entries, roundsByDg };
}

/** When venue rounds lack SG component splits (common on euro), use ±1y form off-site. */
function nearbyFormSkills(rounds, year, venueKeys, eventTokens) {
  const y0 = Math.round(num(year, NaN));
  if (!Number.isFinite(y0) || !Array.isArray(rounds) || !rounds.length) return null;
  const acc = {
    sg_app: 0,
    sg_ott: 0,
    sg_arg: 0,
    sg_putt: 0,
    sg_total: 0,
    gir: 0,
    fairways: 0,
    birdies: 0,
    bogeys: 0,
    nComp: 0,
    nTot: 0,
    nBird: 0,
  };
  for (const r of rounds) {
    const y = Math.round(num(r.year, NaN));
    if (!Number.isFinite(y) || Math.abs(y - y0) > 1) continue;
    const courseKey = normCourseNameKey(r?.course_name || "");
    const eventKey = normCourseNameKey(r?.event_name || "");
    if (venueKeys.some((k) => courseKey.includes(k) || k.includes(courseKey))) continue;
    if (eventTokens.some((t) => eventKey.includes(t))) continue;
    const st = num(r.sg_total, NaN);
    if (Number.isFinite(st)) {
      acc.sg_total += st;
      acc.nTot += 1;
    }
    const a = num(r.sg_app, NaN);
    const o = num(r.sg_ott, NaN);
    const g = num(r.sg_arg, NaN);
    const p = num(r.sg_putt, NaN);
    const bird = num(r.birdies, NaN);
    if (Number.isFinite(bird)) {
      acc.birdies += bird;
      acc.nBird += 1;
    }
    if (!(a || o || g || p)) continue;
    acc.sg_app += a || 0;
    acc.sg_ott += o || 0;
    acc.sg_arg += g || 0;
    acc.sg_putt += p || 0;
    const gir = num(r.gir, NaN);
    const fw = num(r.fairways, NaN);
    const bog = num(r.bogeys ?? r.bogies, NaN);
    if (Number.isFinite(gir) && gir > 0) acc.gir += gir;
    if (Number.isFinite(fw) && fw > 0) acc.fairways += fw;
    if (Number.isFinite(bog)) acc.bogeys += bog;
    acc.nComp += 1;
  }
  if (acc.nComp < 8 && acc.nTot < 8 && acc.nBird < 8) return null;
  const out = {};
  if (acc.nComp >= 8) {
    out.sg_app = acc.sg_app / acc.nComp;
    out.sg_ott = acc.sg_ott / acc.nComp;
    out.sg_arg = acc.sg_arg / acc.nComp;
    out.sg_putt = acc.sg_putt / acc.nComp;
    if (acc.gir > 0) out.gir = acc.gir / acc.nComp;
    if (acc.fairways > 0) out.fairways = acc.fairways / acc.nComp;
    out.bogeys = acc.bogeys / acc.nComp;
  }
  if (acc.nTot >= 8) out.sg_total = acc.sg_total / acc.nTot;
  if (acc.nBird >= 8) out.birdies = acc.birdies / acc.nBird;
  return out;
}

function hydrateSampleSkillsFromNearbyForm(sample, roundsByDg, venueRaw, eventName = "") {
  if (!sample?.length || !roundsByDg?.size) return { sample, hydrated: 0 };
  const venueKeys = courseKeysForVenue(venueRaw, []).filter(Boolean);
  const eventNeedle = normCourseNameKey(eventName);
  const eventTokens = eventNeedle
    .split(/\s+/)
    .filter((t) => t.length >= 4 && !["golf", "challenge", "open", "championship", "honour", "hosted"].includes(t));
  let hydrated = 0;
  for (const ev of sample) {
    const compMag =
      Math.abs(num(ev.sg_app, 0)) +
      Math.abs(num(ev.sg_ott, 0)) +
      Math.abs(num(ev.sg_arg, 0)) +
      Math.abs(num(ev.sg_putt, 0));
    if (compMag > 1e-6) continue;
    const rounds = roundsByDg.get(ev.dgId);
    const year = Math.round(num(ev.year, NaN));
    // year may be absent on aggregated sample — recover from first matching finish event key if present
    const form = nearbyFormSkills(rounds, Number.isFinite(year) ? year : new Date().getFullYear(), venueKeys, eventTokens);
    if (!form) continue;
    if (Number.isFinite(form.sg_app)) ev.sg_app = form.sg_app;
    if (Number.isFinite(form.sg_ott)) ev.sg_ott = form.sg_ott;
    if (Number.isFinite(form.sg_arg)) ev.sg_arg = form.sg_arg;
    if (Number.isFinite(form.sg_putt)) ev.sg_putt = form.sg_putt;
    if (Number.isFinite(form.gir)) ev.gir = form.gir;
    if (Number.isFinite(form.fairways)) ev.fairways = form.fairways;
    if (Number.isFinite(form.sg_total)) ev.sg_total = form.sg_total;
    if (Number.isFinite(form.birdies)) ev.birdies = form.birdies;
    if (Number.isFinite(form.bogeys)) ev.bogeys = form.bogeys;
    ev.skillSource = "form-history";
    hydrated += 1;
  }
  return { sample, hydrated };
}

/** Map Betsperts Course Facts demand labels → severity boost for skill ranking. */
function betspertsDemandBoost(label) {
  const s = String(label || "")
    .trim()
    .toLowerCase();
  if (!s) return 0;
  if (s.includes("very difficult") || s === "high" || s === "very high") return 0.085;
  if (s.includes("difficult") || s === "long" || s === "fast" || s === "narrow") return 0.05;
  if (s.includes("above average") || s === "elevated") return 0.025;
  return 0;
}

/**
 * Niche Course Facts categories → player skill keys we can correlate to finish.
 * Several niche labels share a strokes-gained proxy; boosts stack (capped later).
 */
const BETSPERTS_NICHE_SKILL_MAP = Object.freeze([
  { factKey: "ott", metricKey: "sg_ott", label: "SG: Off-the-Tee" },
  { factKey: "app", metricKey: "sg_app", label: "SG: Approach" },
  { factKey: "arg", metricKey: "sg_arg", label: "SG: Around-the-Green" },
  { factKey: "putt", metricKey: "sg_putt", label: "SG: Putting" },
  { factKey: "fwy_accuracy", metricKey: "driving_acc", label: "Driving Accuracy" },
  { factKey: "gir_accuracy", metricKey: "gir", label: "GIR" },
  { factKey: "missed_fairway_penalty", metricKey: "driving_acc", label: "Driving Accuracy" },
  { factKey: "rough_penalty", metricKey: "sg_arg", label: "SG: Around-the-Green" },
  { factKey: "scrambling_rough", metricKey: "sg_arg", label: "SG: Around-the-Green" },
  { factKey: "scrambling_short_grass", metricKey: "sg_arg", label: "SG: Around-the-Green" },
  { factKey: "sand_saves", metricKey: "sg_arg", label: "SG: Around-the-Green" },
  { factKey: "putt_inside_15", metricKey: "sg_putt", label: "SG: Putting" },
  { factKey: "putt_outside_15", metricKey: "sg_putt", label: "SG: Putting" },
  { factKey: "three_putt_avd", metricKey: "sg_putt", label: "SG: Putting" },
  { factKey: "par3_scoring", metricKey: "sg_app", label: "SG: Approach" },
  { factKey: "par4_scoring", metricKey: "sg_app", label: "SG: Approach" },
  { factKey: "par5_scoring", metricKey: "sg_ott", label: "SG: Off-the-Tee" },
]);

function betspertsNicheBoostByMetric(skillLabels) {
  const sk = skillLabels || {};
  const byMetric = new Map();
  const hard = [];
  for (const row of BETSPERTS_NICHE_SKILL_MAP) {
    const boost = betspertsDemandBoost(sk[row.factKey]);
    if (!(boost > 0)) continue;
    byMetric.set(row.metricKey, Math.max(byMetric.get(row.metricKey) || 0, boost));
    hard.push({
      factKey: row.factKey,
      metricKey: row.metricKey,
      label: row.label,
      demand: sk[row.factKey],
      boost,
    });
  }
  return { byMetric, hard };
}

/**
 * Josh-style venue characteristics used as predictive filters (RH splits + proxies).
 * Overrides fill gaps when Betsperts Course Facts are missing (Nedbank / Hero).
 */
const VENUE_TRAIT_OVERRIDES = Object.freeze({
  "gary player cc": {
    lengthLabel: "Long",
    greens: "Bent",
    courseTypes: ["Parkland"],
    missedFwyPenalty: "High",
    roughPenalty: "High",
    treelined: true,
    windy: true,
  },
  "gary player country club": {
    lengthLabel: "Long",
    greens: "Bent",
    courseTypes: ["Parkland"],
    missedFwyPenalty: "High",
    roughPenalty: "High",
    treelined: true,
    windy: true,
  },
  "albany golf club": {
    lengthLabel: "Long",
    greens: "Bermuda",
    courseTypes: ["Parkland"],
    windy: true,
    treelined: true,
  },
});

function aliasVenueTraitKey(raw) {
  const ck = normCourseNameKey(raw);
  if (!ck) return "";
  if (ck === "albany gc" || ck === "albany golf club" || ck === "albany" || ck === "albany golf") {
    return "albany golf club";
  }
  if (ck.includes("gary player")) return "gary player cc";
  return ck;
}

/** Build the characteristic profile that should drive “what wins here”. */
function buildVenueTraits(ctx, courseRow, venueRaw) {
  const override = VENUE_TRAIT_OVERRIDES[aliasVenueTraitKey(venueRaw)] || {};
  const sk = ctx?.skillLabels || {};
  const fact = ctx?.facts?.[0] || null;
  const yards = num(courseRow?.yardage, num(fact?.yards, NaN));
  let lengthLabel = override.lengthLabel || ctx?.lengthLabel || null;
  if (!lengthLabel && Number.isFinite(yards)) {
    if (yards >= 7500) lengthLabel = "Very Long";
    else if (yards >= 7200) lengthLabel = "Long";
  }
  const greens = override.greens || ctx?.greens || null;
  const courseTypes = override.courseTypes || fact?.course_types || [];
  const missedFwyPenalty = override.missedFwyPenalty || sk.missed_fairway_penalty || null;
  const roughPenalty = override.roughPenalty || sk.rough_penalty || null;
  const fwyAccuracy = sk.fwy_accuracy || null;
  const treelined =
    override.treelined === true ||
    courseTypes.some((t) => /parkland|tree|woodland/i.test(String(t || "")));
  const windy = override.windy === true;
  const difficulty = ctx?.difficulty || fact?.difficulty || null;
  const chips = [];
  if (lengthLabel) chips.push(lengthLabel);
  if (treelined) chips.push("Treelined");
  if (/high/i.test(String(missedFwyPenalty || ""))) chips.push("High Missed FW Penalty");
  else if (/difficult/i.test(String(fwyAccuracy || ""))) chips.push("FW Accuracy Demand");
  if (/high/i.test(String(roughPenalty || ""))) chips.push("High Rough Penalty");
  if (greens) chips.push(String(greens));
  if (windy) chips.push("Windy");
  if (difficulty && /difficult/i.test(String(difficulty))) chips.push(String(difficulty));
  return {
    lengthLabel,
    greens,
    courseTypes,
    missedFwyPenalty,
    roughPenalty,
    fwyAccuracy,
    treelined,
    windy,
    difficulty,
    chips: [...new Set(chips)].slice(0, 8),
  };
}

/** Characteristic → player skill candidates (RH historical splits preferred). */
function characteristicSkillCandidates(traits) {
  const out = [];
  if (!traits) return out;
  if (traits.lengthLabel) {
    out.push({
      key: `rh_length:${traits.lengthLabel}`,
      label: `${traits.lengthLabel} courses`,
      venueBoost: 0.1,
      trait: true,
    });
  }
  if (traits.greens) {
    out.push({
      key: `rh_green:${traits.greens}`,
      label: `${traits.greens} greens`,
      venueBoost: 0.09,
      trait: true,
    });
  }
  if (traits.difficulty && /difficult/i.test(String(traits.difficulty))) {
    out.push({
      key: `rh_condition:${traits.difficulty}`,
      label: `${traits.difficulty} scoring`,
      venueBoost: 0.08,
      trait: true,
    });
  }
  if (/high/i.test(String(traits.missedFwyPenalty || ""))) {
    out.push({
      key: "proxy_mfw_acc",
      label: "High Missed-FW penalty",
      venueBoost: 0.11,
      trait: true,
    });
  } else if (/difficult/i.test(String(traits.fwyAccuracy || ""))) {
    out.push({
      key: "proxy_mfw_acc",
      label: "Fairway accuracy demand",
      venueBoost: 0.08,
      trait: true,
    });
  }
  if (/high/i.test(String(traits.roughPenalty || ""))) {
    out.push({
      key: "proxy_rough_arg",
      label: "High rough penalty (ARG)",
      venueBoost: 0.1,
      trait: true,
    });
  }
  if (traits.treelined) {
    out.push({
      key: "proxy_tree_acc",
      label: "Treelined accuracy",
      venueBoost: 0.08,
      trait: true,
    });
  }
  if (traits.windy) {
    out.push({
      key: "proxy_wind_t2g",
      label: "Windy ballstriking",
      venueBoost: 0.09,
      trait: true,
    });
  }
  return out;
}

function venueContext(factsByKey, venueRaw) {
  const parts = String(venueRaw || "").includes(" · ") || String(venueRaw || "").includes(";")
    ? String(venueRaw).split(/\s*[·;]\s*/)
    : [venueRaw];
  const facts = [];
  const seen = new Set();
  for (const part of parts) {
    const k = normCourseNameKey(part);
    const f = factsByKey?.[k];
    if (f?.key && !seen.has(f.key)) {
      seen.add(f.key);
      facts.push(f);
    }
  }
  const f = facts[0] || null;
  const yardsList = facts.map((x) => num(x?.yards, NaN)).filter((y) => y > 0);
  const yards = yardsList.length ? yardsList.reduce((a, b) => a + b, 0) / yardsList.length : num(f?.yards, NaN);
  const lengthLabel = yardsToLengthLabel(yards);
  const greens = f?.grass?.greens?.[0] || null;
  const difficulty = f?.difficulty || null;
  const skillLabels = f?.skill_labels || null;
  const niche = betspertsNicheBoostByMetric(skillLabels);
  const correlated = Array.isArray(f?.correlated)
    ? f.correlated
        .map((c) => ({
          name: String(c?.name || "").trim(),
          key: normCourseNameKey(c?.key || c?.name || ""),
        }))
        .filter((c) => c.key)
    : (f?.correlated_names || []).map((n) => ({ name: String(n), key: normCourseNameKey(n) })).filter((c) => c.key);
  return {
    facts,
    greens,
    fairways: f?.grass?.fairways?.[0] || null,
    difficulty,
    lengthLabel,
    skillLabels,
    nicheBoostByMetric: niche.byMetric,
    nicheHard: niche.hard,
    correlated,
    venueRaw: String(venueRaw || "").trim(),
    preferredRhKeys: new Set(
      [
        greens ? `green:${String(greens).toLowerCase()}` : "",
        difficulty ? `condition:${String(difficulty).toLowerCase()}` : "",
        lengthLabel ? `length:${String(lengthLabel).toLowerCase()}` : "",
      ].filter(Boolean),
    ),
  };
}

function rhSplit(vizByDg, dgId, kind, label) {
  const viz = vizByDg?.[String(dgId)];
  if (!viz || !label) return NaN;
  if (kind === "green") {
    const hit = (viz.greenGrass || []).find((r) => String(r.surface || "").toLowerCase() === String(label).toLowerCase());
    return num(hit?.sg, NaN);
  }
  if (kind === "length") {
    const hit = (viz.courseLength || []).find((r) => String(r.label || "").toLowerCase() === String(label).toLowerCase());
    return num(hit?.sg, NaN);
  }
  if (kind === "condition") {
    const hit = (viz.scoringCondition || []).find((r) => String(r.label || "").toLowerCase() === String(label).toLowerCase());
    return num(hit?.sg, NaN);
  }
  return NaN;
}

function playerFormMetric(dgId, key, ctx, deps) {
  const id = Math.round(num(dgId, NaN));
  const row = deps.playersByDg.get(id);
  const rh = deps.rhByDg.get(id);
  const sg = deps.sgByDg.get(id);
  const win = row?.betsperts_form_windows?.average || deps.vizByDg?.[String(id)]?.windows?.average;
  const l50 = win?.["round-50"] || win?.["round-24"] || win?.["round-12"];
  if (key === "sg_app") return num(rh?.sg_app ?? sg?.sg_app ?? l50?.sg_app ?? row?.sg_app, NaN);
  if (key === "sg_ott") return num(rh?.sg_ott ?? sg?.sg_ott ?? l50?.sg_ott ?? row?.sg_ott, NaN);
  if (key === "sg_arg") return num(rh?.sg_arg ?? sg?.sg_arg ?? l50?.sg_arg ?? row?.sg_arg, NaN);
  if (key === "sg_putt") {
    const greenSplit = ctx?.greens ? rhSplit(deps.vizByDg, id, "green", ctx.greens) : NaN;
    if (Number.isFinite(greenSplit)) return greenSplit;
    return num(rh?.sg_putt ?? sg?.sg_putt ?? l50?.sg_putt ?? row?.sg_putt, NaN);
  }
  if (key === "sg_t2g") return num(rh?.sg_t2g ?? sg?.sg_t2g ?? row?.sg_t2g, NaN);
  if (key === "sg_total") return num(rh?.sg_total ?? sg?.sg_total ?? l50?.sg_tot ?? row?.sg_total, NaN);
  if (key === "driving_dist") {
    return num(row?.driving_distance ?? row?.avg_driving_distance ?? row?.adj_driving_distance, NaN);
  }
  if (key === "driving_acc") return num(rh?.dr_accuracy ?? row?.driving_accuracy, NaN);
  if (key === "gir") return num(rh?.gir_pct ?? row?.gir, NaN);
  if (key === "app_proximity") {
    const skill = deps.approachByDg.get(id);
    if (!skill) return NaN;
    const vals = [];
    for (const def of APPROACH_BINS) {
      const v = num(skill[def.sgKey], NaN);
      if (Number.isFinite(v)) vals.push(v);
    }
    return vals.length ? vals.reduce((a, b) => a + b, 0) / vals.length : NaN;
  }
  if (key.startsWith("appbin:")) return num(deps.approachByDg.get(id)?.[key.slice(7)], NaN);
  if (key.startsWith("rh_green:")) return rhSplit(deps.vizByDg, id, "green", key.slice(9));
  if (key.startsWith("rh_length:")) return rhSplit(deps.vizByDg, id, "length", key.slice(10));
  if (key.startsWith("rh_condition:")) return rhSplit(deps.vizByDg, id, "condition", key.slice(13));
  // Characteristic proxies (Josh-style filters without a dedicated RH viz slice).
  if (key === "proxy_mfw_acc" || key === "proxy_tree_acc") {
    return num(rh?.dr_accuracy ?? row?.driving_accuracy, NaN);
  }
  if (key === "proxy_rough_arg") {
    return num(rh?.sg_arg ?? sg?.sg_arg ?? l50?.sg_arg ?? row?.sg_arg, NaN);
  }
  if (key === "proxy_wind_t2g") {
    const t2g = num(rh?.sg_t2g ?? sg?.sg_t2g ?? row?.sg_t2g, NaN);
    if (Number.isFinite(t2g)) return t2g;
    const ott = num(rh?.sg_ott ?? sg?.sg_ott ?? l50?.sg_ott ?? row?.sg_ott, NaN);
    const app = num(rh?.sg_app ?? sg?.sg_app ?? l50?.sg_app ?? row?.sg_app, NaN);
    if (Number.isFinite(ott) && Number.isFinite(app)) return ott + app;
    return Number.isFinite(ott) ? ott : app;
  }
  return NaN;
}

function courseTournamentKey(r) {
  const y = Math.round(num(r?.year, NaN));
  const id = String(r?.event_id || "").trim();
  const name = String(r?.event_name || "").trim().toLowerCase();
  if (!Number.isFinite(y) && !id && !name) return "";
  return `${Number.isFinite(y) ? y : ""}|${id}|${name}`;
}

/** Normalize course-history dates (ISO or M/D/YYYY) to sortable YYYY-MM-DD. */
function tournamentSortDate(r) {
  const play = String(r?.play_date || "").trim();
  if (/^\d{4}-\d{2}-\d{2}/.test(play)) return play.slice(0, 10);
  const completed = String(r?.event_completed || "").trim();
  if (/^\d{4}-\d{2}-\d{2}/.test(completed)) return completed.slice(0, 10);
  const mdy = completed.match(/^(\d{1,2})\/(\d{1,2})\/(\d{4})$/);
  if (mdy) {
    const mm = String(mdy[1]).padStart(2, "0");
    const dd = String(mdy[2]).padStart(2, "0");
    return `${mdy[3]}-${mm}-${dd}`;
  }
  const y = Math.round(num(r?.year, NaN));
  return Number.isFinite(y) ? `${y}-12-31` : "";
}

function selectRecentTournamentKeys(entries, limit = COURSE_HISTORY_EVENTS) {
  const meta = new Map();
  for (const e of entries || []) {
    const r = e.row || e;
    const key = courseTournamentKey(r);
    if (!key) continue;
    const y = Math.round(num(r.year, NaN));
    const sortDate = tournamentSortDate(r);
    const prev = meta.get(key);
    if (!prev || sortDate > prev.sortDate) meta.set(key, { year: y, sortDate });
  }
  return new Set(
    [...meta.entries()]
      .sort(
        (a, b) =>
          (b[1].year || 0) - (a[1].year || 0) ||
          String(b[1].sortDate || "").localeCompare(String(a[1].sortDate || "")),
      )
      .slice(0, Math.max(1, limit))
      .map(([k]) => k),
  );
}

const COURSE_HISTORY_SKILL_KEYS = Object.freeze([
  { key: "sg_app", label: "SG: Approach" },
  { key: "sg_ott", label: "SG: Off-the-Tee" },
  { key: "sg_arg", label: "SG: Around-the-Green" },
  { key: "sg_putt", label: "SG: Putting" },
  { key: "gir", label: "GIR" },
  { key: "fairways", label: "Fairways Hit" },
]);
/** Form-only counting skills (in-event birdies are tautological with finish). */
const FORM_HISTORY_EXTRA_SKILL_KEYS = Object.freeze([{ key: "birdies", label: "Birdies" }]);

/** Player-event sample from last N tournaments at one course. */
function buildCourseHistorySample(entries, eventLimit = COURSE_HISTORY_EVENTS) {
  const recentTournaments = selectRecentTournamentKeys(entries, eventLimit);
  const eventMap = new Map();
  let nRounds = 0;
  for (const e of entries || []) {
    const r = e.row || e;
    const dgId = Math.round(num(e.dgId ?? e.dg_id ?? r.dg_id, NaN));
    if (!Number.isFinite(dgId)) continue;
    if (recentTournaments.size && !recentTournaments.has(courseTournamentKey(r))) continue;
    nRounds += 1;
    const y = Math.round(num(r.year, NaN));
    const finish = parseFinishRank(r.fin_text);
    const evKey = `${dgId}|${y}|${String(r.event_id || r.event_name || "").trim().toLowerCase()}`;
    let ev = eventMap.get(evKey);
    if (!ev) {
      ev = {
        dgId,
        year: y,
        finish: NaN,
        n: 0,
        sg_app: 0,
        sg_ott: 0,
        sg_arg: 0,
        sg_putt: 0,
        sg_t2g: 0,
        sg_total: 0,
        gir: 0,
        fairways: 0,
        birdies: 0,
        bogeys: 0,
      };
      eventMap.set(evKey, ev);
    }
    if (Number.isFinite(finish)) ev.finish = finish;
    const bump = (key, v) => {
      if (Number.isFinite(v)) ev[key] += v;
    };
    ev.n += 1;
    bump("sg_app", num(r.sg_app, NaN));
    bump("sg_ott", num(r.sg_ott, NaN));
    bump("sg_arg", num(r.sg_arg, NaN));
    bump("sg_putt", num(r.sg_putt, NaN));
    bump("sg_t2g", num(r.sg_t2g, NaN));
    bump("sg_total", num(r.sg_total, NaN));
    bump("gir", num(r.gir, NaN));
    bump("fairways", num(r.fairways, NaN));
    bump("birdies", num(r.birdies, NaN));
    bump("bogeys", num(r.bogeys ?? r.bogies, NaN));
  }

  const events = [];
  for (const ev of eventMap.values()) {
    if (ev.n < 1) continue;
    const avg = (sum) => sum / ev.n;
    const hasFinish = Number.isFinite(ev.finish);
    // Win-weight for form/predictive blends; raw -finish for on-course ShotLink
    // (win-weight was crushing ARG at venues like Albany: 0.55 → 0.40).
    const perf = hasFinish ? finishSuccessScore(ev.finish) : avg(ev.sg_total);
    const perfRank = hasFinish ? -ev.finish : perf;
    if (!Number.isFinite(perf) && !Number.isFinite(perfRank)) continue;
    events.push({
      dgId: ev.dgId,
      year: ev.year,
      finish: ev.finish,
      perf: Number.isFinite(perf) ? perf : perfRank,
      perfRank: Number.isFinite(perfRank) ? perfRank : perf,
      hasFinish,
      sg_app: avg(ev.sg_app),
      sg_ott: avg(ev.sg_ott),
      sg_arg: avg(ev.sg_arg),
      sg_putt: avg(ev.sg_putt),
      sg_t2g: avg(ev.sg_t2g),
      sg_total: avg(ev.sg_total),
      gir: avg(ev.gir),
      fairways: avg(ev.fairways),
      birdies: avg(ev.birdies || 0),
      bogeys: avg(ev.bogeys || 0),
    });
  }
  const finishEvents = events.filter((e) => e.hasFinish);
  const sample = finishEvents.length >= 12 ? finishEvents : events;
  return { sample, nRounds, nEvents: recentTournaments.size };
}

/** Finish correlations for core on-course skills (includes non-positive r for tour means). */
function courseHistorySkillCorrelations(
  sample,
  { requirePositive = true, keys = COURSE_HISTORY_SKILL_KEYS, useRankPerf = false } = {},
) {
  const out = [];
  for (const c of keys) {
    const xs = [];
    const ys = [];
    for (const ev of sample || []) {
      const x = ev[c.key];
      const y = useRankPerf ? ev.perfRank ?? ev.perf : ev.perf;
      if (!Number.isFinite(x) || !Number.isFinite(y)) continue;
      xs.push(x);
      ys.push(y);
    }
    const r = pearson(xs, ys);
    if (!Number.isFinite(r)) continue;
    if (requirePositive && r <= 0) continue;
    out.push({ key: c.key, label: c.label, r, n: xs.length, source: "course-history", venueBoost: 0 });
  }
  return out;
}

function corrLiftPct(venueR, tourR) {
  if (!Number.isFinite(venueR) || !Number.isFinite(tourR) || !(Math.abs(tourR) >= 0.05)) return NaN;
  return (venueR - tourR) / Math.abs(tourR);
}

/**
 * Tour baseline = mean venue finish-correlation across courses (each using last 3 events).
 */
function computeTourBaselines(manifestCourses) {
  const buckets = new Map();
  for (const c of COURSE_HISTORY_SKILL_KEYS) buckets.set(c.key, []);
  let nCourses = 0;
  for (const course of manifestCourses || []) {
    const file = String(course.file || "").trim();
    if (!file) continue;
    const j = readJson(join(WEB, "player-history", "by-course", file));
    if (!j?.entries?.length || j.entries.length < 80) continue;
    const entries = [];
    for (const e of j.entries) {
      const row = e.row && typeof e.row === "object" ? e.row : e;
      const dgId = Math.round(num(e.dg_id ?? row?.dg_id, NaN));
      if (!Number.isFinite(dgId)) continue;
      entries.push({ dgId, row });
    }
    const { sample } = buildCourseHistorySample(entries, COURSE_HISTORY_EVENTS);
    if ((sample?.length || 0) < 20) continue;
    nCourses += 1;
    for (const row of courseHistorySkillCorrelations(sample, { requirePositive: false, useRankPerf: true })) {
      buckets.get(row.key)?.push(row.r);
    }
  }
  const byKey = {};
  for (const c of COURSE_HISTORY_SKILL_KEYS) {
    const xs = buckets.get(c.key) || [];
    if (xs.length < 8) continue;
    const mean = xs.reduce((a, b) => a + b, 0) / xs.length;
    byKey[c.key] = {
      r: Math.round(mean * 1000) / 1000,
      nVenues: xs.length,
      label: c.label,
    };
  }
  return { byKey, nCourses, historyEvents: COURSE_HISTORY_EVENTS };
}

function attachTourBaseline(metrics, tourBaselines) {
  const byKey = tourBaselines?.byKey || {};
  return (metrics || []).map((m) => {
    const key = String(m.key || "");
    const baseKey = key.startsWith("appbin:") ? "" : key.replace(/^rh_green:.*/, "sg_putt");
    const tour = byKey[key] || byKey[baseKey] || null;
    const tourR = num(tour?.r, NaN);
    const lift = corrLiftPct(num(m.r, NaN), tourR);
    return {
      ...m,
      tourR: Number.isFinite(tourR) ? tourR : null,
      lift: Number.isFinite(lift) ? Math.round(lift * 1000) / 1000 : null,
      tourN: tour?.nVenues || null,
    };
  });
}

function applyBetspertsNicheBoosts(rows, ctx) {
  const boostMap = ctx?.nicheBoostByMetric;
  if (!boostMap || !(boostMap instanceof Map) || !boostMap.size) return rows || [];
  return (rows || []).map((row) => {
    const key = String(row?.key || "");
    const boost = num(boostMap.get(key), 0);
    if (!(boost > 0)) return row;
    return {
      ...row,
      venueBoost: Math.min(0.12, num(row.venueBoost, 0) + boost),
      betspertsDemand: true,
    };
  });
}

/** Player success on Betsperts correlated courses → correlate with this venue's finishes. */
function correlatedCourseFormMetric(byPlayerVenue, analogSample) {
  if (!byPlayerVenue?.size || !analogSample?.length) return null;
  const analogByDg = new Map();
  for (const ev of analogSample) {
    const id = Math.round(num(ev.dgId, NaN));
    if (!Number.isFinite(id) || !Number.isFinite(ev.perf)) continue;
    const prev = analogByDg.get(id) || { n: 0, sum: 0 };
    prev.n += 1;
    prev.sum += ev.perf;
    analogByDg.set(id, prev);
  }
  const xs = [];
  const ys = [];
  for (const [dgId, venueAgg] of byPlayerVenue) {
    const a = analogByDg.get(dgId);
    if (!a || a.n < 1) continue;
    xs.push(a.sum / a.n);
    ys.push(venueAgg.sum / venueAgg.n);
  }
  const r = pearson(xs, ys);
  if (!Number.isFinite(r) || r <= 0.05 || xs.length < 12) return null;
  return {
    key: "corr_course_form",
    label: "Correlated-course form",
    r,
    n: xs.length,
    source: "betsperts-correlated",
    venueBoost: 0.06,
  };
}

function computeKeyStats(entries, ctx, deps, tourBaselines = null, opts = {}) {
  const { sample: rawSample, nRounds, nEvents } = buildCourseHistorySample(entries, COURSE_HISTORY_EVENTS);
  const { sample, hydrated } = hydrateSampleSkillsFromNearbyForm(
    rawSample,
    opts.roundsByDg || new Map(),
    opts.venueRaw || "",
    opts.eventName || "",
  );
  if (hydrated) {
    console.log(`[course-key-stats] hydrated ${hydrated}/${sample.length} player-events with nearby form skills`);
  }

  // Pool Betsperts correlated-course history so niche SG ↔ finish r isn't starved on thin venues.
  const corrKeys = (ctx.correlated || []).map((c) => c.key).filter(Boolean).slice(0, 12);
  let analogSample = [];
  if (corrKeys.length) {
    const analogEntries = loadEntriesForKeys(corrKeys, deps.manifestCourses || []);
    if (analogEntries.length) {
      const built = buildCourseHistorySample(analogEntries, COURSE_HISTORY_EVENTS);
      analogSample = built.sample || [];
      if (analogSample.length) {
        console.log(
          `[course-key-stats] Betsperts correlated courses: ${corrKeys.length} keys → ${analogSample.length} player-events`,
        );
      }
    }
  }
  const pooledSample = analogSample.length ? [...sample, ...analogSample] : sample;

  const puttLabel = ctx.greens ? `SG: Putting (${ctx.greens})` : "SG: Putting";
  const formHeavy = hydrated >= Math.max(8, Math.floor((sample?.length || 0) * 0.5));
  // Real ShotLink on-course: correlate vs finish rank (−finish). Win-weight for form-only.
  const histCorrOpts = { requirePositive: true, useRankPerf: !formHeavy };
  const out = courseHistorySkillCorrelations(pooledSample, histCorrOpts).map((row) => {
    const labeled = row.key === "sg_putt" ? { ...row, label: puttLabel } : { ...row };
    if (formHeavy) {
      labeled.source = "form-history";
      // Don't compare form-r to ShotLink venue baselines — lift would be nonsense.
      labeled.tourR = null;
      labeled.lift = null;
    } else if (analogSample.length) {
      labeled.source = "course+correlated";
    }
    return labeled;
  });
  if (formHeavy) {
    for (const row of courseHistorySkillCorrelations(pooledSample, {
      requirePositive: true,
      keys: FORM_HISTORY_EXTRA_SKILL_KEYS,
      useRankPerf: false,
    })) {
      out.push({ ...row, source: "form-history", tourR: null, lift: null });
    }
  }
  // Euro / sparse ShotLink: SG: Total form is often the strongest honest finish predictor.
  if (formHeavy || out.length < 3) {
    const xs = [];
    const ys = [];
    for (const ev of pooledSample || []) {
      const x = num(ev.sg_total, NaN);
      if (!Number.isFinite(x) || !Number.isFinite(ev.perf)) continue;
      xs.push(x);
      ys.push(ev.perf);
    }
    const r = pearson(xs, ys);
    if (Number.isFinite(r) && r > 0.05) {
      out.push({
        key: "sg_total",
        label: "SG: Total",
        r,
        n: xs.length,
        source: formHeavy ? "form-history" : analogSample.length ? "course+correlated" : "course-history",
        venueBoost: 0,
        tourR: null,
        lift: null,
      });
    }
  }

  const byPlayer = new Map();
  for (const ev of sample) {
    const prev = byPlayer.get(ev.dgId) || { n: 0, sum: 0 };
    prev.n += 1;
    prev.sum += ev.perf;
    byPlayer.set(ev.dgId, prev);
  }

  const corrForm = correlatedCourseFormMetric(byPlayer, analogSample);
  if (corrForm) out.push(corrForm);

  const traits = buildVenueTraits(ctx, deps.courseRow, opts.venueRaw || ctx.venueRaw || "");

  // Characteristic filters first (Long / Treelined / High MFW / Bent / Windy / …).
  const playerCandidates = [...characteristicSkillCandidates(traits)];
  const seenCand = new Set(playerCandidates.map((c) => c.key));
  const addCand = (c) => {
    if (!c?.key || seenCand.has(c.key)) return;
    seenCand.add(c.key);
    playerCandidates.push(c);
  };

  // Venue-matched RH splits (fallback labels if traits already added the same key).
  if (ctx.greens) {
    addCand({
      key: `rh_green:${ctx.greens}`,
      label: `${ctx.greens} greens`,
      venueBoost: 0.04,
    });
  }
  if (ctx.lengthLabel) {
    addCand({
      key: `rh_length:${ctx.lengthLabel}`,
      label: `${ctx.lengthLabel} courses`,
      venueBoost: 0.04,
    });
  }
  if (ctx.difficulty) {
    addCand({
      key: `rh_condition:${ctx.difficulty}`,
      label: `${ctx.difficulty} scoring`,
      venueBoost: 0.035,
    });
  }
  const mixShares = venueApproachMixShares(deps.courseRow);

  // Score every approach window with RAW r; pick using venue mix × r.
  // Hard APP demand from Betsperts nudges proximity windows.
  const appBoost = num(ctx.nicheBoostByMetric?.get?.("sg_app"), 0);
  for (const def of APPROACH_BINS) {
    const mixPct = num(mixShares.get(def.sgKey), 0);
    addCand({
      key: `appbin:${def.sgKey}`,
      label: def.label,
      venueBoost: appBoost > 0 ? appBoost * 0.5 : 0,
      mixPct,
    });
  }
  addCand({
    key: "driving_dist",
    label: "Driving Distance",
    venueBoost: num(ctx.nicheBoostByMetric?.get?.("sg_ott"), 0) * 0.35,
    mixPct: 0,
  });
  addCand({
    key: "driving_acc",
    label: "Driving Accuracy",
    venueBoost: num(ctx.nicheBoostByMetric?.get?.("driving_acc"), 0),
    mixPct: 0,
  });
  addCand({
    key: "gir",
    label: "GIR",
    venueBoost: num(ctx.nicheBoostByMetric?.get?.("gir"), 0),
    mixPct: 0,
  });

  for (const c of playerCandidates) {
    const xs = [];
    const ys = [];
    for (const [dgId, agg] of byPlayer) {
      const x = playerFormMetric(dgId, c.key, ctx, deps);
      if (!Number.isFinite(x) || agg.n < 1) continue;
      xs.push(x);
      ys.push(agg.sum / agg.n);
    }
    const rRaw = pearson(xs, ys);
    if (!Number.isFinite(rRaw) || rRaw <= 0) continue;
    out.push({
      key: c.key,
      label: c.label,
      r: rRaw,
      n: xs.length,
      source: c.trait
        ? "course-trait"
        : c.key.startsWith("rh_")
          ? "rabbit-hole"
          : c.key.startsWith("appbin:")
            ? "approach-skill"
            : "player-form",
      venueBoost: c.venueBoost || 0,
      mixPct: c.mixPct || 0,
      trait: !!c.trait,
    });
  }

  let attached = attachTourBaseline(applyBetspertsNicheBoosts(out, ctx), tourBaselines);
  if (formHeavy) {
    attached = attached.map((row) =>
      row.source === "form-history"
        ? { ...row, tourR: null, lift: null, tourN: null }
        : row,
    );
  }
  // Always one proximity bucket — never bypass pickSkillMetrics for form-history.
  // Course tab shows exactly 3 “what wins here” skills.
  const picked = pickSkillMetrics(attached, 3, { formHeavy }).map((row) => ({
    key: row.key,
    label: row.label,
    r: Math.round(row.r * 1000) / 1000,
    n: row.n,
    source: row.source,
    tourR: row.tourR,
    lift: row.lift,
    tourN: row.tourN,
  }));
  return {
    metrics: picked,
    nRounds,
    nPlayers: byPlayer.size,
    nEvents,
    historyEvents: COURSE_HISTORY_EVENTS,
    source: formHeavy ? "form-history" : analogSample.length ? "course+correlated" : "course-history",
    correlated: (ctx.correlated || []).slice(0, 12).map((c) => c.name || c.key).filter(Boolean),
    nicheDemand: (ctx.nicheHard || [])
      .filter((x) => x.boost >= 0.05)
      .slice(0, 8)
      .map((x) => ({ skill: x.label, demand: x.demand })),
    traits: traits?.chips || [],
  };
}

function skillBucket(m, { formHeavy = false } = {}) {
  const k = String(m?.key || "");
  // On form-history venues SG: Total is often the strongest real signal — treat as category.
  if (k === "sg_total" && (formHeavy || String(m?.source || "") === "form-history")) return "category";
  if (k === "sg_t2g" || k === "sg_total") return "composite";
  if (
    k === "app_proximity" ||
    k === "corr_course_form" ||
    k.startsWith("appbin:") ||
    k.startsWith("rh_") ||
    k.startsWith("proxy_") ||
    k === "driving_dist" ||
    k === "driving_acc" ||
    k === "gir" ||
    k === "fairways"
  ) {
    return "specific";
  }
  if (k.startsWith("sg_")) return "category";
  return "specific";
}

function isProximityMetric(m) {
  const k = String(m?.key || "");
  const lab = String(m?.label || "");
  return k === "app_proximity" || k.startsWith("appbin:") || /proximity|approach \d|approach rough/i.test(lab);
}

/** Rank by finish signal + Betsperts demand boost. Exactly one proximity bucket (only if it earns a slot). */
function pickSkillMetrics(rows, limit = 8, opts = {}) {
  const formHeavy = !!opts.formHeavy;
  const bucketOpts = { formHeavy };
  const scoreRow = (row) =>
    skillImportanceWeight(row) + Math.max(0, num(row?.venueBoost, 0)) * 1.35;
  const sorted = [...(rows || [])].sort(
    (a, b) =>
      scoreRow(b) - scoreRow(a) ||
      (b.r || 0) - (a.r || 0) ||
      (b.venueBoost || 0) - (a.venueBoost || 0),
  );
  const proxSorted = [...(rows || [])]
    .filter((r) => isProximityMetric(r) && (r.r || 0) > 0)
    .sort(
      (a, b) =>
        scoreRow(b) - scoreRow(a) ||
        (b.mixPct || 0) * (b.r || 0) - (a.mixPct || 0) * (a.r || 0) ||
        (b.r || 0) - (a.r || 0),
    );
  const preferredProx = proxSorted[0] || null;
  const bestNonProxR = Math.max(
    0,
    ...sorted.filter((r) => !isProximityMetric(r)).map((r) => num(r.r, 0)),
  );
  // Only take proximity when competitive with the best strokes-gained / form skill.
  const proxEarnsSlot =
    preferredProx &&
    num(preferredProx.r, 0) > 0 &&
    (num(preferredProx.r, 0) >= Math.max(0.12, bestNonProxR * 0.72) ||
      num(preferredProx.mixPct, 0) >= 28);
  const seen = new Set();
  const top = [];
  let hasProximity = false;
  const add = (row) => {
    const lk = String(row.label || row.key || "")
      .trim()
      .toLowerCase();
    if (!lk || seen.has(lk)) return false;
    if (isProximityMetric(row)) {
      if (!proxEarnsSlot) return false;
      if (hasProximity) return false;
      if (preferredProx && row.key !== preferredProx.key) return false;
      hasProximity = true;
    }
    seen.add(lk);
    top.push(row);
    return true;
  };
  // Prefer course characteristics (Long / Treelined / High MFW / grass / wind) when present —
  // that's the Josh-style predictiveness layer. Strong course-history skills (e.g. ARG r>>trait)
  // still clear the bar via scoreRow.
  const traitRows = sorted.filter((r) => r.trait || r.source === "course-trait");
  const nonTrait = sorted.filter((r) => !(r.trait || r.source === "course-trait"));
  const strongHistory = nonTrait.filter((r) => num(r.r, 0) >= 0.28);
  for (const row of strongHistory) {
    if (top.length >= limit) break;
    add(row);
  }
  for (const row of traitRows) {
    if (top.length >= limit) break;
    if (num(row.r, 0) > 0.03) add(row);
  }
  for (const row of sorted) {
    if (top.length >= limit) break;
    add(row);
  }
  if (proxEarnsSlot && preferredProx && !hasProximity && top.length < limit) add(preferredProx);
  if (top.length < limit) {
    for (const row of sorted) {
      if (top.length >= limit) break;
      if (skillBucket(row, bucketOpts) === "composite") add(row);
    }
  }
  top.sort((a, b) => (b.r || 0) - (a.r || 0));
  return top;
}

function percentileRanks(vals) {
  const indexed = vals.map((v, i) => ({ v, i })).filter((x) => Number.isFinite(x.v));
  indexed.sort((a, b) => a.v - b.v);
  const out = vals.map(() => null);
  const n = indexed.length;
  for (let r = 0; r < n; r++) {
    out[indexed[r].i] = Math.round((r / Math.max(1, n - 1)) * 99);
  }
  return out;
}

/** Fit weight: venue r amplified by lift vs tour baseline. */
function skillImportanceWeight(m) {
  const r = Math.max(0, num(m?.r, 0));
  if (!(r > 0)) return 0;
  const lift = Number.isFinite(m?.lift) ? num(m.lift, 0) : corrLiftPct(r, num(m?.tourR, NaN));
  if (!Number.isFinite(lift)) return r;
  const boost = 1 + Math.max(-0.35, Math.min(1.75, lift));
  return r * Math.max(0.25, boost);
}

/** Tour-wide mean/sd for each skill key (all RH/SG/approach players — not this week's field). */
function buildGlobalSkillBaselines(deps, metricKeys, ctx = {}) {
  const ids = new Set([
    ...deps.rhByDg.keys(),
    ...deps.sgByDg.keys(),
    ...deps.approachByDg.keys(),
    ...deps.playersByDg.keys(),
  ]);
  const byKey = {};
  for (const key of metricKeys || []) {
    const vals = [];
    for (const id of ids) {
      const v = playerFormMetric(id, key, ctx, deps);
      if (Number.isFinite(v)) vals.push(v);
    }
    if (vals.length < 20) continue;
    const { mean, sd } = meanSd(vals);
    byKey[key] = {
      mean: Math.round(mean * 1e6) / 1e6,
      sd: Math.round((sd || 0) * 1e6) / 1e6,
      n: vals.length,
    };
  }
  return byKey;
}

function globalSkillZ(v, base) {
  if (!Number.isFinite(v) || !base || !(num(base.sd, 0) > 1e-9)) return 0;
  return (v - base.mean) / base.sd;
}

/** Map tour-relative blended z → continuous fit index (50 ≈ tour avg; not field-ranked). */
function fitIndexFromTourZ(blendedZ) {
  const z = Math.max(-3, Math.min(3, num(blendedZ, 0)));
  return Math.round(50 + 15 * z);
}

/**
 * Score field players on a tour-global scale.
 * Metric cells = absolute form values; fit = tour-calibrated index (not best-in-field → 99).
 */
function scoreFieldFits(metrics, ctx, deps, fieldPlayers, skillBaselines = null) {
  if (!metrics.length || !fieldPlayers.length) return [];
  const baselines =
    skillBaselines ||
    buildGlobalSkillBaselines(
      deps,
      metrics.map((m) => m.key),
      ctx,
    );
  const metricVals = metrics.map((m) => fieldPlayers.map((f) => playerFormMetric(f.dgId, m.key, ctx, deps)));
  const weights = metrics.map((m) => skillImportanceWeight(m));
  const wSum = weights.reduce((a, w) => a + w, 0) || 1;
  const scored = fieldPlayers.map((f, i) => {
    let score = 0;
    const absByKey = {};
    const zByKey = {};
    metrics.forEach((m, mi) => {
      const v = metricVals[mi][i];
      const z = globalSkillZ(v, baselines[m.key]);
      score += (weights[mi] / wSum) * z;
      absByKey[m.key] = Number.isFinite(v) ? v : null;
      zByKey[m.key] = Number.isFinite(v) ? Math.round(z * 100) / 100 : null;
    });
    return {
      dgId: f.dgId,
      name: f.name,
      raw: score,
      fit: fitIndexFromTourZ(score),
      absByKey,
      // Keep pctByKey as tour-z proxy for older UI; paint uses absByKey.
      pctByKey: zByKey,
    };
  });
  scored.sort((a, b) => b.fit - a.fit || b.raw - a.raw);
  return scored.map(({ dgId, name, fit, absByKey, pctByKey, raw }) => ({
    dgId,
    name,
    fit,
    raw: Math.round(raw * 1000) / 1000,
    absByKey,
    pctByKey,
  }));
}

function loadProjections() {
  if (TOUR_ARG === "euro") {
    const primary =
      EURO_SLOT === "b"
        ? readJson(join(WEB, "projections-euro-b.json"))
        : readJson(join(WEB, "projections-euro.json"));
    return primary || readJson(join(WEB, "projections-euro.json")) || readJson(join(WEB, "projections.json")) || {};
  }
  return (
    readJson(join(WEB, "projections-pga.json")) ||
    readJson(join(WEB, "projections.json")) ||
    readJson(join(ROOT, "website", "public", "data", "projections.json")) ||
    {}
  );
}

function main() {
  const t0 = Date.now();
  const proj = loadProjections();
  const venueRaw = String(proj.course_used || proj.meta?.course_used || "").trim();
  const eventName = String(proj.event_name || proj.meta?.event_name || "").trim();

  const manifest = readJson(join(WEB, "player-history", "courses-manifest.json")) || { courses: [] };
  const facts = readJson(join(WEB, "data", "betsperts_course_facts.json")) || {};
  const viz = readJson(join(WEB, "data", "betsperts_betting_viz.json")) || {};
  const rhOu = readJson(join(WEB, "data", "betsperts_rh_ou_stats.json")) || {};
  const sg = readJson(join(WEB, "data", "betsperts_sg_by_dg.json")) || {};
  const approach =
    readJson(join(WEB, "approach_skill_ytd.json")) ||
    readJson(join(WEB, "approach_skill_l12.json")) ||
    { players: [] };
  const courseTable =
    readJson(join(WEB, "course-table.json")) ||
    readJson(join(ROOT, "data", "course_table.json")) ||
    {};

  const playersByDg = new Map();
  for (const p of proj.players || []) {
    const id = Math.round(num(p.dg_id, NaN));
    if (!Number.isFinite(id)) continue;
    const round = Math.round(num(p.round, NaN));
    const prev = playersByDg.get(id);
    if (!prev || round === 1) playersByDg.set(id, p);
  }
  const rhByDg = new Map();
  for (const [k, v] of Object.entries(rhOu.players || {})) {
    const id = Math.round(num(v?.dg_id ?? k, NaN));
    if (Number.isFinite(id)) rhByDg.set(id, v);
  }
  const sgByDg = new Map();
  for (const [k, v] of Object.entries(sg.players || {})) {
    const id = Math.round(num(v?.dg_id ?? k, NaN));
    if (Number.isFinite(id)) sgByDg.set(id, v);
  }
  const approachByDg = new Map();
  for (const p of approach.players || []) {
    const id = Math.round(num(p.dg_id, NaN));
    if (Number.isFinite(id)) approachByDg.set(id, p);
  }

  const deps = {
    playersByDg,
    rhByDg,
    sgByDg,
    approachByDg,
    vizByDg: viz.playersByDg || {},
    courseRow: resolveCourseTableRow(venueRaw, courseTable),
    manifestCourses: manifest.courses || [],
  };

  const fieldPlayers = [];
  const seenField = new Set();
  for (const p of proj.players || []) {
    const dgId = Math.round(num(p.dg_id, NaN));
    if (!Number.isFinite(dgId) || seenField.has(dgId)) continue;
    const hasR1 = (proj.players || []).some(
      (x) => Math.round(num(x.dg_id, NaN)) === dgId && Math.round(num(x.round, NaN)) === 1,
    );
    if (hasR1 && Math.round(num(p.round, NaN)) !== 1) continue;
    seenField.add(dgId);
    fieldPlayers.push({
      dgId,
      name: displayName(p.player_name) || String(p.player_name || ""),
    });
  }

  const venuesToBuild = [];
  if (venueRaw) venuesToBuild.push({ venueRaw, primary: true });
  if (ALL_COURSES) {
    for (const c of manifest.courses || []) {
      const label = String(c.course_key || "").trim();
      if (!label) continue;
      if (venuesToBuild.some((v) => normCourseNameKey(v.venueRaw) === normCourseNameKey(label))) continue;
      venuesToBuild.push({ venueRaw: label, primary: false });
    }
  }

  console.log("[course-key-stats] computing tour baselines across course history…");
  const tourBaselines = computeTourBaselines(manifest.courses || []);
  console.log(
    `[course-key-stats] tour baselines from ${tourBaselines.nCourses} venues: ` +
      Object.entries(tourBaselines.byKey || {})
        .map(([k, v]) => `${k}=${v.r}`)
        .join(" · "),
  );

  const skillBaselineKeys = [
    ...COURSE_HISTORY_SKILL_KEYS.map((c) => c.key),
    ...APPROACH_BINS.map((b) => `appbin:${b.sgKey}`),
    "driving_dist",
    "driving_acc",
  ];
  const primaryCtx = venueContext(facts.byKey || {}, venueRaw);
  const skillBaselines = buildGlobalSkillBaselines(deps, skillBaselineKeys, primaryCtx);
  console.log(
    `[course-key-stats] global skill baselines for ${Object.keys(skillBaselines).length} metrics`,
  );

  const byCourseKey = {};
  let current = null;

  for (const item of venuesToBuild) {
    const keys = courseKeysForVenue(item.venueRaw, manifest.courses);
    let entries = loadEntriesForKeys(keys, manifest.courses);
    let roundsByDg = new Map();
    if (!entries.length || item.primary) {
      const fromDg = loadEntriesFromByDg(item.venueRaw, eventName);
      roundsByDg = fromDg.roundsByDg;
      if ((fromDg.entries?.length || 0) > (entries?.length || 0)) {
        console.log(
          `[course-key-stats] by-dg venue history for "${item.venueRaw}": ${fromDg.entries.length} rounds (by-course had ${entries.length})`,
        );
        entries = fromDg.entries;
        // Persist a by-course shard so the live app can load the same archive.
        if (item.primary && entries.length >= 40) {
          const shardKey = keys[0] || normCourseNameKey(item.venueRaw);
          const shardPath = join(WEB, "player-history", "by-course", shardFileName(shardKey));
          try {
            mkdirSync(dirname(shardPath), { recursive: true });
            writeFileSync(
              shardPath,
              `${JSON.stringify({
                meta: {
                  updated_at: new Date().toISOString(),
                  source: "by-dg-venue-fallback",
                  course_key: shardKey,
                  venue: item.venueRaw,
                },
                entries: entries.map((e) => ({ dg_id: e.dgId, row: e.row })),
              })}\n`,
              "utf8",
            );
            console.log(`[course-key-stats] wrote by-course shard ${shardFileName(shardKey)} (${entries.length} entries)`);
          } catch (err) {
            console.warn("[course-key-stats] by-course shard write failed:", err?.message || err);
          }
        }
      }
    }
    const ctx = venueContext(facts.byKey || {}, item.venueRaw);
    const { metrics, nRounds, nPlayers, nEvents, correlated, nicheDemand, source, traits } = computeKeyStats(
      entries,
      ctx,
      deps,
      tourBaselines,
      {
        roundsByDg,
        venueRaw: item.venueRaw,
        eventName,
      },
    );
    const primaryKey = keys.find((k) => byCourseKey[k] == null) || normCourseNameKey(item.venueRaw) || keys[0];
    const block = {
      venue: item.venueRaw,
      courseKeys: keys,
      greens: ctx.greens,
      difficulty: ctx.difficulty,
      lengthLabel: ctx.lengthLabel,
      metrics,
      nRounds,
      nPlayers,
      nEvents,
      historyEvents: COURSE_HISTORY_EVENTS,
      correlated: correlated || [],
      nicheDemand: nicheDemand || [],
      traits: traits || [],
      source: source || null,
    };
    for (const k of keys) {
      if (!byCourseKey[k] || (metrics.length && (byCourseKey[k].metrics?.length || 0) < metrics.length)) {
        byCourseKey[k] = block;
      }
    }
    if (item.primary) {
      const fits = scoreFieldFits(metrics, ctx, deps, fieldPlayers, skillBaselines);
      current = {
        ...block,
        eventName,
        venueLabel: item.venueRaw,
        fits: fits.slice(0, 80),
        bestFit: fits[0] || null,
      };
    }
  }

  // Attach venue predictiveness + course-history ranks when precomputed.
  try {
    const ranksPath = join(WEB, "data", "course_venue_ranks.json");
    if (existsSync(ranksPath)) {
      const ranks = JSON.parse(readFileSync(ranksPath, "utf8"));
      const byKey = ranks?.byKey || {};
      const aliasKey = (raw) => {
        const ck = normCourseNameKey(raw);
        if (!ck) return "";
        if (ck === "albany gc" || ck === "albany golf club" || ck === "albany" || ck === "albany golf") {
          return "albany golf club";
        }
        if (ck.includes("gary player")) return "gary player cc";
        return ck;
      };
      const lookup = (raw) => {
        const want = aliasKey(raw);
        if (want && byKey[want]) return byKey[want];
        for (const [k, v] of Object.entries(byKey)) {
          if (want && (want.includes(k) || k.includes(want))) return v;
        }
        return null;
      };
      const attachRanks = (block, hint) => {
        if (!block) return;
        const hit = lookup(hint || block.venue || block.venueLabel || "");
        if (!hit) return;
        if (hit.predictiveness) block.predictiveness = hit.predictiveness;
        if (hit.courseHistory) block.courseHistory = hit.courseHistory;
      };
      attachRanks(current, venueRaw);
      for (const [k, block] of Object.entries(byCourseKey)) attachRanks(block, block?.venue || k);
    }
  } catch (err) {
    console.warn("[course-key-stats] venue ranks attach failed:", err?.message || err);
  }

  const payload = {
    generatedAt: new Date().toISOString(),
    historyEvents: COURSE_HISTORY_EVENTS,
    tourBaselines,
    skillBaselines,
    eventName,
    venue: venueRaw,
    current,
    byCourseKey,
  };

  const outWeb = join(WEB, "data", CKS_OUT_NAME);
  const outRoot = join(ROOT, "data", CKS_OUT_NAME);
  mkdirSync(dirname(outWeb), { recursive: true });
  const json = `${JSON.stringify({ ...payload, tour: TOUR_ARG })}\n`;
  writeFileSync(outWeb, json, "utf8");
  try {
    mkdirSync(dirname(outRoot), { recursive: true });
    writeFileSync(outRoot, json, "utf8");
  } catch {
    /* optional root mirror */
  }

  const m = current?.metrics || [];
  console.log(
    `[course-key-stats] tour=${TOUR_ARG} venue="${venueRaw || "—"}" metrics=${m.length} fits=${current?.fits?.length || 0} courses=${Object.keys(byCourseKey).length} in ${Date.now() - t0}ms → data/${CKS_OUT_NAME}`,
  );
  if (m.length) console.log(`[course-key-stats] top: ${m.map((x) => `${x.label} ${x.r}`).join(" · ")}`);
  if (current?.bestFit) console.log(`[course-key-stats] best fit: ${current.bestFit.name} (${current.bestFit.fit})`);
}

main();
