/**
 * Rolling lead-in correlation for the upcoming tournament.
 *
 * For each of the last N calendar weeks before historical editions of this
 * event (or same venue), correlate players' skill overperformance that week
 * with how they finished the target event. Cumulative sum week-by-week
 * (far → near) mirrors the Plus4 Masters lead-in chart — but target rolls
 * with the current slate instead of Augusta.
 *
 *   node scripts/build-lead-in-correlation.mjs
 *   node scripts/build-lead-in-correlation.mjs --tour=euro
 *   → data/lead_in_correlation.json | lead_in_correlation-euro.json
 */
import { existsSync, mkdirSync, readdirSync, readFileSync, writeFileSync } from "fs";
import { dirname, join } from "path";
import { fileURLToPath } from "url";
import { normCourseNameKey } from "./course-name-key.mjs";

const WEB = join(dirname(fileURLToPath(import.meta.url)), "..");
const HISTORY = join(WEB, "player_round_history.json");
const BY_DG_DIR = join(WEB, "player-history", "by-dg");
const TOUR_ARG = (() => {
  const raw = process.argv.find((a) => String(a).startsWith("--tour="));
  const v = String(raw || "").split("=")[1] || "";
  return v.trim().toLowerCase() === "euro" ? "euro" : "pga";
})();
const OUT = join(
  WEB,
  "data",
  TOUR_ARG === "euro" ? "lead_in_correlation-euro.json" : "lead_in_correlation.json",
);
const WEEKS = Math.max(8, Math.min(20, Number(process.env.GOLF_LEADIN_WEEKS || 16) || 16));
const MIN_YEAR = Math.round(Number(process.env.GOLF_LEADIN_MIN_YEAR || 2019) || 2019);
/** Inclusive upper bound — through “now” (not a fixed end season). */
const MAX_MS = (() => {
  const raw = String(process.env.GOLF_LEADIN_MAX_MS || "").trim();
  if (raw && Number.isFinite(Number(raw))) return Number(raw);
  return Date.now();
})();
const MIN_PAIR = 12;
const BASELINE_N = 24;

const SKILLS = [
  { key: "sg_ott", label: "Off Tee", short: "OTT" },
  { key: "sg_app", label: "Approach", short: "APP" },
  { key: "sg_arg", label: "Around Green", short: "ARG" },
  { key: "sg_putt", label: "Putting", short: "PUTT" },
  { key: "sg_total", label: "Total", short: "TOT" },
];

function num(v, fb = NaN) {
  const n = Number(v);
  return Number.isFinite(n) ? n : fb;
}

function readJson(path) {
  if (!existsSync(path)) return null;
  try {
    return JSON.parse(readFileSync(path, "utf8"));
  } catch {
    return null;
  }
}

function parseMs(raw) {
  const s = String(raw || "").trim();
  if (!s) return NaN;
  const mdy = s.match(/^(\d{1,2})\/(\d{1,2})\/(\d{4})/);
  if (mdy) return Date.UTC(Number(mdy[3]), Number(mdy[1]) - 1, Number(mdy[2]));
  const iso = s.match(/^(\d{4})-(\d{2})-(\d{2})/);
  if (iso) return Date.UTC(Number(iso[1]), Number(iso[2]) - 1, Number(iso[3]));
  const t = Date.parse(s);
  return Number.isFinite(t) ? t : NaN;
}

function pearson(xs, ys) {
  const n = Math.min(xs.length, ys.length);
  if (n < MIN_PAIR) return NaN;
  let sx = 0;
  let sy = 0;
  for (let i = 0; i < n; i++) {
    sx += xs[i];
    sy += ys[i];
  }
  const mx = sx / n;
  const my = sy / n;
  let nume = 0;
  let dx = 0;
  let dy = 0;
  for (let i = 0; i < n; i++) {
    const a = xs[i] - mx;
    const b = ys[i] - my;
    nume += a * b;
    dx += a * a;
    dy += b * b;
  }
  if (dx <= 0 || dy <= 0) return NaN;
  return nume / Math.sqrt(dx * dy);
}

function normEvent(name) {
  return String(name || "")
    .toLowerCase()
    .replace(/^(the|a)\s+/i, "")
    .replace(/[^a-z0-9]+/g, " ")
    .replace(/\s+/g, " ")
    .trim();
}

function eventMatches(a, b) {
  const x = normEvent(a);
  const y = normEvent(b);
  if (!x || !y) return false;
  if (x === y) return true;
  if (x.includes(y) || y.includes(x)) return true;
  // RSM Classic vs The RSM Classic #2
  const strip = (s) => s.replace(/\s*#\d+\s*$/, "").replace(/\s+tournament of champions$/, " sentry");
  return strip(x) === strip(y);
}

function courseKeysFromVenue(venue) {
  const parts = String(venue || "").split(/\s*[·;|]\s*/);
  const out = new Set();
  for (const p of parts) {
    const k = normCourseNameKey(p);
    if (!k) continue;
    out.add(k);
    // History shards often shorten "Gary Player Country Club" → "gary player cc".
    out.add(k.replace(/\bcountry club\b/g, "cc").replace(/\bgolf club\b/g, "gc").replace(/\s+/g, " ").trim());
    const tokens = k.split(/\s+/).filter(Boolean);
    if (tokens.length >= 2) out.add(tokens.slice(0, 2).join(" "));
  }
  return [...out].filter(Boolean);
}

function cleanRoundsFromBag(rounds) {
  const cleaned = [];
  for (const r of rounds || []) {
    const ms = parseMs(r.play_date || r.event_completed);
    if (!Number.isFinite(ms) || ms > MAX_MS) continue;
    const y = Math.round(num(r.year, NaN)) || new Date(ms).getUTCFullYear();
    if (y < MIN_YEAR) continue;
    cleaned.push({
      ms,
      year: y,
      event_name: String(r.event_name || ""),
      event_id: String(r.event_id || ""),
      course_key: normCourseNameKey(r.course_name || r.course || ""),
      course_name: String(r.course_name || ""),
      fin: num(String(r.fin_text || "").replace(/[^0-9.]/g, ""), NaN),
      sg_ott: num(r.sg_ott, NaN),
      sg_app: num(r.sg_app, NaN),
      sg_arg: num(r.sg_arg, NaN),
      sg_putt: num(r.sg_putt, NaN),
      sg_total: num(r.sg_total, NaN),
    });
  }
  cleaned.sort((a, b) => a.ms - b.ms);
  return cleaned;
}

function loadPlayerRounds(history) {
  /** @type {Map<number, object[]>} */
  const byDg = new Map();
  for (const [idRaw, bag] of Object.entries(history?.byDgId || {})) {
    const dg = Math.round(num(idRaw, NaN));
    if (!Number.isFinite(dg)) continue;
    const rounds = Array.isArray(bag) ? bag : bag?.rounds || [];
    const cleaned = cleanRoundsFromBag(rounds);
    if (cleaned.length) byDg.set(dg, cleaned);
  }
  // Offline stub history is empty — fall back to player-history/by-dg shards.
  if (!byDg.size && existsSync(BY_DG_DIR)) {
    const files = readdirSync(BY_DG_DIR).filter((f) => f.endsWith(".json"));
    console.log(`[lead-in] history stub empty — loading ${files.length} by-dg shards…`);
    for (const f of files) {
      const dg = Math.round(num(f.replace(/\.json$/i, ""), NaN));
      if (!Number.isFinite(dg)) continue;
      try {
        const j = JSON.parse(readFileSync(join(BY_DG_DIR, f), "utf8"));
        const rounds = Array.isArray(j) ? j : j?.rounds || [];
        const cleaned = cleanRoundsFromBag(rounds);
        if (cleaned.length) byDg.set(dg, cleaned);
      } catch {
        /* skip bad shard */
      }
    }
  }
  return byDg;
}

function findEditions(byDg, eventName, courseKeys) {
  /** @type {Map<string, { year: number, event_name: string, startMs: number, course_name: string, players: Map<number, { outcome: number, sg: number }> }>} */
  const editions = new Map();
  for (const [dg, rounds] of byDg) {
    for (const r of rounds) {
      if (r.year < MIN_YEAR) continue;
      const byEvent = eventMatches(r.event_name, eventName);
      const byCourse = courseKeys.length && courseKeys.some((k) => r.course_key.includes(k) || k.includes(r.course_key));
      if (!byEvent && !byCourse) continue;
      // Prefer event-name match when available.
      if (!byEvent && eventName && !byCourse) continue;
      if (eventName && !byEvent) {
        // Course-only fallback when event name is sparse — still allow.
      }
      const key = `${r.year}|${normEvent(r.event_name) || r.course_key}`;
      let ed = editions.get(key);
      if (!ed) {
        ed = {
          year: r.year,
          event_name: r.event_name,
          startMs: r.ms,
          course_name: r.course_name,
          players: new Map(),
        };
        editions.set(key, ed);
      }
      if (r.ms < ed.startMs) ed.startMs = r.ms;
      let pl = ed.players.get(dg);
      if (!pl) {
        pl = { outcome: NaN, sg: 0, n: 0, fin: NaN };
        ed.players.set(dg, pl);
      }
      if (Number.isFinite(r.sg_total)) {
        pl.sg += r.sg_total;
        pl.n += 1;
      }
      if (Number.isFinite(r.fin)) pl.fin = r.fin;
    }
  }
  const out = [];
  for (const ed of editions.values()) {
    if (ed.players.size < MIN_PAIR) continue;
    for (const pl of ed.players.values()) {
      // Higher outcome = better. Prefer finish (event success); mean SG only as fallback.
      // Using mean SG as the primary target made pillar cors look inverted/noisy on DP World
      // weeks where total SG and finish can diverge across thin samples.
      if (Number.isFinite(pl.fin)) pl.outcome = -pl.fin;
      else if (pl.n > 0) pl.outcome = pl.sg / pl.n;
      else pl.outcome = NaN;
    }
    out.push(ed);
  }
  out.sort((a, b) => a.year - b.year);
  return out;
}

/** Expand DG stub names ("delhi gc", "gary player cc") into display labels. */
function prettyCourseName(raw) {
  let s = String(raw || "").trim();
  if (!s) return "";
  s = s
    .replace(/\bg\s*&\s*cc\b/gi, "Golf & Country Club")
    .replace(/\bgcc\b/gi, "Golf & Country Club")
    .replace(/\bgc\b/gi, "Golf Club")
    .replace(/\bcc\b/gi, "Country Club");
  s = s.replace(/\b\w+/g, (w) => {
    const lower = w.toLowerCase();
    if (["de", "del", "da", "do", "dos", "das", "of", "at", "and", "the", "la", "le", "los", "las"].includes(lower)) {
      return lower;
    }
    if (lower === "tpc") return "TPC";
    return w.charAt(0).toUpperCase() + w.slice(1).toLowerCase();
  });
  // Keep leading article capitalized.
  return s.replace(/^(de|del|da|do|dos|das|of|at|and|the|la|le|los|las)\b/i, (m) => m.charAt(0).toUpperCase() + m.slice(1).toLowerCase());
}

function meanSkill(rounds, skill, loMs, hiMs) {
  let s = 0;
  let n = 0;
  for (const r of rounds) {
    if (r.ms < loMs || r.ms >= hiMs) continue;
    const v = num(r[skill], NaN);
    if (!Number.isFinite(v)) continue;
    s += v;
    n += 1;
  }
  return n ? s / n : NaN;
}

function baselineSkill(rounds, skill, beforeMs) {
  const prior = [];
  for (let i = rounds.length - 1; i >= 0; i--) {
    const r = rounds[i];
    if (r.ms >= beforeMs) continue;
    const v = num(r[skill], NaN);
    if (!Number.isFinite(v)) continue;
    prior.push(v);
    if (prior.length >= BASELINE_N) break;
  }
  if (prior.length < 4) return NaN;
  return prior.reduce((a, b) => a + b, 0) / prior.length;
}

function meanSkillAtCourse(rounds, skill, courseKey, loMs, hiMs) {
  let s = 0;
  let n = 0;
  for (const r of rounds) {
    if (r.ms < loMs || r.ms >= hiMs) continue;
    if (r.course_key !== courseKey) continue;
    const v = num(r[skill], NaN);
    if (!Number.isFinite(v)) continue;
    s += v;
    n += 1;
  }
  return n ? s / n : NaN;
}

/**
 * Avg COR by lead-in course × skill — years combined.
 * Left column = courses played in the lead-in window (correlated / lead-in venues).
 */
function computeByCourseCors(editions, byDg) {
  /** courseKey → { name, skills: { sg_*: number[] }, years: Set } */
  const bag = new Map();

  for (const ed of editions) {
    const lo = ed.startMs - WEEKS * 7 * 86400000;
    const hi = ed.startMs;
    /** courseKey → display name seen this edition */
    const coursesThisEd = new Map();
    for (const [dg] of ed.players) {
      const rounds = byDg.get(dg);
      if (!rounds) continue;
      for (const r of rounds) {
        if (r.ms < lo || r.ms >= hi) continue;
        if (!r.course_key) continue;
        if (!coursesThisEd.has(r.course_key)) {
          coursesThisEd.set(r.course_key, prettyCourseName(r.course_name || r.course_key) || r.course_key);
        }
      }
    }

    for (const [courseKey, courseName] of coursesThisEd) {
      let row = bag.get(courseKey);
      if (!row) {
        row = { key: courseKey, name: courseName, years: new Set(), skills: {} };
        for (const s of SKILLS) row.skills[s.key] = [];
        bag.set(courseKey, row);
      }
      row.years.add(ed.year);
      const pretty = prettyCourseName(courseName) || courseName;
      if (pretty && pretty.length >= String(row.name || "").length) row.name = pretty;

      for (const s of SKILLS) {
        const xs = [];
        const ys = [];
        for (const [dg, pl] of ed.players) {
          if (!Number.isFinite(pl.outcome)) continue;
          const rounds = byDg.get(dg);
          if (!rounds) continue;
          const raw = meanSkillAtCourse(rounds, s.key, courseKey, lo, hi);
          if (!Number.isFinite(raw)) continue;
          const base = baselineSkill(rounds, s.key, lo);
          if (!Number.isFinite(base)) continue;
          xs.push(raw - base);
          ys.push(pl.outcome);
        }
        const r = pearson(xs, ys);
        if (Number.isFinite(r)) row.skills[s.key].push(r);
      }
    }
  }

  const rows = [];
  for (const row of bag.values()) {
    const avg = {};
    let any = false;
    let tot = null;
    for (const s of SKILLS) {
      const arr = row.skills[s.key];
      if (!arr.length) {
        avg[s.short] = null;
        continue;
      }
      // Years combined into one average — do not surface year lists in the UI.
      const v = Math.round((arr.reduce((a, b) => a + b, 0) / arr.length) * 100) / 100;
      avg[s.short] = v;
      any = true;
      if (s.key === "sg_total") tot = v;
    }
    if (!any) continue;
    rows.push({
      course: prettyCourseName(row.name || row.key) || row.name || row.key,
      course_key: row.key,
      nYears: row.years.size,
      avg,
      tot: tot,
    });
  }
  // Strongest total lead-in signal first; courses with no TOT fall by |best skill|.
  rows.sort((a, b) => {
    const at = num(a.tot, -Infinity);
    const bt = num(b.tot, -Infinity);
    if (Number.isFinite(at) || Number.isFinite(bt)) return bt - at;
    const aMax = Math.max(...Object.values(a.avg).map((v) => Math.abs(num(v, 0))));
    const bMax = Math.max(...Object.values(b.avg).map((v) => Math.abs(num(v, 0))));
    return bMax - aMax;
  });

  return {
    fromYear: MIN_YEAR,
    asOf: new Date(MAX_MS).toISOString().slice(0, 10),
    rows: rows.slice(0, 24),
  };
}

function computeWeekCors(editions, byDg) {
  /** weekIndex 1..WEEKS (1 = week immediately before event) → skill → cors[] */
  const bucket = Array.from({ length: WEEKS + 1 }, () => {
    /** @type {Record<string, number[]>} */
    const o = {};
    for (const s of SKILLS) o[s.key] = [];
    return o;
  });

  for (const ed of editions) {
    for (let w = 1; w <= WEEKS; w++) {
      const hi = ed.startMs - (w - 1) * 7 * 86400000;
      const lo = ed.startMs - w * 7 * 86400000;
      for (const s of SKILLS) {
        const xs = [];
        const ys = [];
        for (const [dg, pl] of ed.players) {
          if (!Number.isFinite(pl.outcome)) continue;
          const rounds = byDg.get(dg);
          if (!rounds) continue;
          const raw = meanSkill(rounds, s.key, lo, hi);
          if (!Number.isFinite(raw)) continue;
          const base = baselineSkill(rounds, s.key, lo);
          if (!Number.isFinite(base)) continue;
          xs.push(raw - base);
          ys.push(pl.outcome);
        }
        const r = pearson(xs, ys);
        if (Number.isFinite(r)) bucket[w][s.key].push(r);
      }
    }
  }

  /** Average cor per week × skill, then cumulative from far → near. */
  const weekly = [];
  for (let w = WEEKS; w >= 1; w--) {
    const row = { weekBefore: w, cors: {} };
    for (const s of SKILLS) {
      const arr = bucket[w][s.key];
      row.cors[s.key] = arr.length
        ? Math.round((arr.reduce((a, b) => a + b, 0) / arr.length) * 1000) / 1000
        : null;
      row[`n_${s.key}`] = arr.length;
    }
    weekly.push(row);
  }

  const cumulative = [];
  /** @type {Record<string, number>} */
  const run = {};
  for (const s of SKILLS) run[s.key] = 0;
  for (const row of weekly) {
    const point = { weekBefore: row.weekBefore, cum: {} };
    for (const s of SKILLS) {
      const v = row.cors[s.key];
      if (Number.isFinite(v)) run[s.key] += v;
      point.cum[s.key] = Math.round(run[s.key] * 1000) / 1000;
    }
    cumulative.push(point);
  }

  const endpoint = cumulative[cumulative.length - 1]?.cum || {};
  const ranked = SKILLS.map((s) => ({
    key: s.key,
    label: s.label,
    short: s.short,
    cum: num(endpoint[s.key], 0),
  })).sort((a, b) => b.cum - a.cum);

  const byCourse = computeByCourseCors(editions, byDg);

  return { weekly, cumulative, ranked, byCourse };
}

function resolveTarget() {
  const proj =
    TOUR_ARG === "euro"
      ? readJson(join(WEB, "projections-euro.json")) || readJson(join(WEB, "projections.json")) || {}
      : readJson(join(WEB, "projections-pga.json")) || readJson(join(WEB, "projections.json")) || {};
  const eventName = String(proj.event_name || proj.meta?.event_name || "").trim();
  const venue = String(proj.course_used || proj.meta?.course_used || "").trim();
  const start =
    String(proj.meta?.datagolf_field_date_start || proj.datagolf_field_date_start || "").trim() ||
    null;
  return { eventName, venue, start, courseKeys: courseKeysFromVenue(venue) };
}

function main() {
  const t0 = Date.now();
  const history = existsSync(HISTORY) ? JSON.parse(readFileSync(HISTORY, "utf8")) : { byDgId: {} };
  const target = resolveTarget();
  if (!target.eventName && !target.courseKeys.length) {
    throw new Error("No event/venue on projections — cannot build lead-in correlation");
  }

  console.log(
    `[lead-in] tour=${TOUR_ARG} target="${target.eventName || "—"}" venue="${target.venue || "—"}" weeks=${WEEKS} minYear=${MIN_YEAR}`,
  );
  const byDg = loadPlayerRounds(history);
  const editions = findEditions(byDg, target.eventName, target.courseKeys);
  // Prefer editions that match event name when we have enough; else course-matched.
  const named = editions.filter((e) => eventMatches(e.event_name, target.eventName));
  const use = named.length >= 3 ? named : editions;
  console.log(`[lead-in] editions=${use.length} (named=${named.length}) playersInHist=${byDg.size}`);

  const { weekly, cumulative, ranked, byCourse } = computeWeekCors(use, byDg);
  const top = ranked[0] || null;

  const out = {
    generated_at: new Date().toISOString(),
    tour: TOUR_ARG,
    target: {
      event_name: target.eventName,
      venue: target.venue,
      start: target.start,
      course_keys: target.courseKeys,
    },
    params: {
      weeks: WEEKS,
      min_year: MIN_YEAR,
      as_of: new Date(MAX_MS).toISOString().slice(0, 10),
      min_pair: MIN_PAIR,
      baseline_n: BASELINE_N,
    },
    editions: use.map((e) => ({
      year: e.year,
      event: e.event_name,
      course: e.course_name,
      start: new Date(e.startMs).toISOString().slice(0, 10),
      n: e.players.size,
    })),
    skills: SKILLS,
    weekly,
    cumulative,
    ranked,
    topSkill: top,
    /** Courses on the left; years combined into one avg cor per skill. */
    byCourse,
    note:
      "Each line is the running sum of week-level correlations between lead-in skill overperformance and target-event success. Steep rise near the right = signal strengthens in the final weeks.",
  };

  mkdirSync(dirname(OUT), { recursive: true });
  writeFileSync(OUT, `${JSON.stringify(out)}\n`);
  console.log(
    `[lead-in] top=${top?.label || "—"} cum=${top?.cum ?? "—"} → ${OUT} in ${Date.now() - t0}ms`,
  );
}

main();
