/**
 * Precompute Course Key Stats (finish correlations + field fit) for the active venue.
 *
 * Reads course-history shards, Rabbit Hole betting viz, course facts, approach skill,
 * and projections field — writes data/course_key_stats.json for instant UI paint.
 *
 *   node scripts/build-course-key-stats.mjs
 *   node scripts/build-course-key-stats.mjs --all-courses
 */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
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
  return {
    facts,
    greens,
    fairways: f?.grass?.fairways?.[0] || null,
    difficulty,
    lengthLabel,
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
  }

  const events = [];
  for (const ev of eventMap.values()) {
    if (ev.n < 1) continue;
    const avg = (sum) => sum / ev.n;
    const hasFinish = Number.isFinite(ev.finish);
    const perf = hasFinish ? -ev.finish : avg(ev.sg_total);
    if (!Number.isFinite(perf)) continue;
    events.push({
      dgId: ev.dgId,
      perf,
      hasFinish,
      sg_app: avg(ev.sg_app),
      sg_ott: avg(ev.sg_ott),
      sg_arg: avg(ev.sg_arg),
      sg_putt: avg(ev.sg_putt),
      sg_t2g: avg(ev.sg_t2g),
      gir: avg(ev.gir),
      fairways: avg(ev.fairways),
    });
  }
  const finishEvents = events.filter((e) => e.hasFinish);
  const sample = finishEvents.length >= 12 ? finishEvents : events;
  return { sample, nRounds, nEvents: recentTournaments.size };
}

/** Finish correlations for core on-course skills (includes non-positive r for tour means). */
function courseHistorySkillCorrelations(sample, { requirePositive = true } = {}) {
  const out = [];
  for (const c of COURSE_HISTORY_SKILL_KEYS) {
    const xs = [];
    const ys = [];
    for (const ev of sample || []) {
      const x = ev[c.key];
      if (!Number.isFinite(x) || !Number.isFinite(ev.perf)) continue;
      xs.push(x);
      ys.push(ev.perf);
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
    for (const row of courseHistorySkillCorrelations(sample, { requirePositive: false })) {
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

function computeKeyStats(entries, ctx, deps, tourBaselines = null) {
  const { sample, nRounds, nEvents } = buildCourseHistorySample(entries, COURSE_HISTORY_EVENTS);
  const puttLabel = ctx.greens ? `SG: Putting (${ctx.greens})` : "SG: Putting";
  const out = courseHistorySkillCorrelations(sample, { requirePositive: true }).map((row) =>
    row.key === "sg_putt" ? { ...row, label: puttLabel } : row,
  );

  const byPlayer = new Map();
  for (const ev of sample) {
    const prev = byPlayer.get(ev.dgId) || { n: 0, sum: 0 };
    prev.n += 1;
    prev.sum += ev.perf;
    byPlayer.set(ev.dgId, prev);
  }

  // Venue-matched RH splits only (not every grass/length/condition in the field).
  const playerCandidates = [];
  if (ctx.greens) {
    playerCandidates.push({
      key: `rh_green:${ctx.greens}`,
      label: `SG: Putting (${ctx.greens})`,
      venueBoost: 0.025,
    });
  }
  if (ctx.lengthLabel) {
    playerCandidates.push({
      key: `rh_length:${ctx.lengthLabel}`,
      label: `Course Length (${ctx.lengthLabel})`,
      venueBoost: 0.025,
    });
  }
  if (ctx.difficulty) {
    playerCandidates.push({
      key: `rh_condition:${ctx.difficulty}`,
      label: `Scoring (${ctx.difficulty})`,
      venueBoost: 0.025,
    });
  }
  const mixShares = venueApproachMixShares(deps.courseRow);

  // Score every approach window with RAW r; pick using venue mix × r.
  for (const def of APPROACH_BINS) {
    const mixPct = num(mixShares.get(def.sgKey), 0);
    playerCandidates.push({
      key: `appbin:${def.sgKey}`,
      label: def.label,
      venueBoost: 0,
      mixPct,
    });
  }
  playerCandidates.push(
    { key: "driving_dist", label: "Driving Distance", venueBoost: 0, mixPct: 0 },
    { key: "driving_acc", label: "Driving Accuracy", venueBoost: 0, mixPct: 0 },
  );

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
      source: c.key.startsWith("rh_")
        ? "rabbit-hole"
        : c.key.startsWith("appbin:")
          ? "approach-skill"
          : "player-form",
      venueBoost: c.venueBoost || 0,
      mixPct: c.mixPct || 0,
    });
  }

  const picked = pickSkillMetrics(attachTourBaseline(out, tourBaselines), 8).map((row) => ({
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
  };
}

function skillBucket(m) {
  const k = String(m?.key || "");
  if (k === "sg_t2g" || k === "sg_total") return "composite";
  if (
    k === "app_proximity" ||
    k.startsWith("appbin:") ||
    k.startsWith("rh_") ||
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

/** Prefer venue-specific skills over broad composites like SG: T2G. */
function pickSkillMetrics(rows, limit = 8) {
  const sorted = [...(rows || [])].sort(
    (a, b) =>
      skillImportanceWeight(b) - skillImportanceWeight(a) ||
      (b.r || 0) - (a.r || 0) ||
      (b.venueBoost || 0) - (a.venueBoost || 0),
  );
  const proxSorted = [...(rows || [])]
    .filter((r) => isProximityMetric(r) && (r.r || 0) > 0)
    .sort(
      (a, b) =>
        (b.mixPct || 0) * (b.r || 0) - (a.mixPct || 0) * (a.r || 0) ||
        (b.mixPct || 0) - (a.mixPct || 0) ||
        (b.r || 0) - (a.r || 0),
    );
  const preferredProx = proxSorted[0] || null;
  const seen = new Set();
  const top = [];
  let hasProximity = false;
  const add = (row) => {
    const lk = String(row.label || row.key || "")
      .trim()
      .toLowerCase();
    if (!lk || seen.has(lk)) return false;
    if (isProximityMetric(row)) {
      if (hasProximity) return false;
      if (preferredProx && row.key !== preferredProx.key) return false;
      hasProximity = true;
    }
    seen.add(lk);
    top.push(row);
    return true;
  };
  if (preferredProx) add(preferredProx);
  for (const row of sorted) {
    if (top.length >= limit) break;
    if ((row.venueBoost || 0) > 0 && skillBucket(row) === "specific") add(row);
  }
  for (const row of sorted) {
    if (top.length >= limit) break;
    if (skillBucket(row) === "specific") add(row);
  }
  let cats = 0;
  for (const row of sorted) {
    if (top.length >= limit) break;
    if (skillBucket(row) !== "category") continue;
    // Prefer the specific proximity window over broad SG: Approach.
    if (hasProximity && String(row.key || "") === "sg_app") continue;
    if (cats >= 2) continue;
    if (add(row)) cats += 1;
  }
  if (top.length < 3) {
    for (const row of sorted) {
      if (top.length >= limit) break;
      if (skillBucket(row) === "composite") add(row);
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
    const entries = loadEntriesForKeys(keys, manifest.courses);
    const ctx = venueContext(facts.byKey || {}, item.venueRaw);
    const { metrics, nRounds, nPlayers, nEvents } = computeKeyStats(entries, ctx, deps, tourBaselines);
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

  const outWeb = join(WEB, "data", "course_key_stats.json");
  const outRoot = join(ROOT, "data", "course_key_stats.json");
  mkdirSync(dirname(outWeb), { recursive: true });
  const json = `${JSON.stringify(payload)}\n`;
  writeFileSync(outWeb, json, "utf8");
  try {
    mkdirSync(dirname(outRoot), { recursive: true });
    writeFileSync(outRoot, json, "utf8");
  } catch {
    /* optional root mirror */
  }

  const m = current?.metrics || [];
  console.log(
    `[course-key-stats] venue="${venueRaw || "—"}" metrics=${m.length} fits=${current?.fits?.length || 0} courses=${Object.keys(byCourseKey).length} in ${Date.now() - t0}ms → data/course_key_stats.json`,
  );
  if (m.length) console.log(`[course-key-stats] top: ${m.map((x) => `${x.label} ${x.r}`).join(" · ")}`);
  if (current?.bestFit) console.log(`[course-key-stats] best fit: ${current.bestFit.name} (${current.bestFit.fit})`);
}

main();
