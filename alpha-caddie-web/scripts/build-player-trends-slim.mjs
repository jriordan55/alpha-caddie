#!/usr/bin/env node
/**
 * Slim field history for Player Trends cards — last N rounds per field golfer,
 * counting fields only. Lets Research paint instantly without field-YYYY.json (8MB+)
 * or hundreds of by-dg fetches.
 *
 *   node scripts/build-player-trends-slim.mjs
 *   node scripts/build-player-trends-slim.mjs --tour=euro
 *   node scripts/build-player-trends-slim.mjs --tour=euro --slot=b
 */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const __dirname = dirname(fileURLToPath(import.meta.url));
const WEB = join(__dirname, "..");
const SHARD_DIR = join(WEB, "player-history", "by-dg");
const KEEP_ROUNDS = Math.max(24, Math.round(Number(process.env.GOLF_PT_SLIM_ROUNDS || 48)) || 48);

const TOUR_ARG = (() => {
  const raw = process.argv.find((a) => String(a).startsWith("--tour="));
  const fromArg = String(raw || "").split("=")[1] || "";
  const fromEnv = String(process.env.GOLF_TOUR || process.env.GOLF_DATAGOLF_TOUR || "").trim();
  const v = (fromArg || fromEnv).toLowerCase();
  return v === "euro" || v === "dp" ? "euro" : "pga";
})();
const EURO_SLOT = (() => {
  const raw = process.argv.find((a) => String(a).startsWith("--slot="));
  const fromArg = String(raw || "").split("=")[1] || "";
  const projEnv = String(process.env.GOLF_PROJECTIONS_FILE || "").toLowerCase();
  if (projEnv.includes("euro-b")) return "b";
  const v = fromArg.trim().toLowerCase() || "a";
  return v === "b" ? "b" : "a";
})();

const OUT_NAME =
  TOUR_ARG === "euro"
    ? EURO_SLOT === "b"
      ? "player_trends_slim-euro-b.json"
      : "player_trends_slim-euro.json"
    : "player_trends_slim.json";

const PROJ_FILE = (() => {
  const fromEnv = String(process.env.GOLF_PROJECTIONS_FILE || "").trim();
  if (fromEnv) return fromEnv;
  if (TOUR_ARG === "euro") return EURO_SLOT === "b" ? "projections-euro-b.json" : "projections-euro.json";
  return "projections-pga.json";
})();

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

function chronoKey(r) {
  const sk = num(r?.sortKey, NaN);
  if (Number.isFinite(sk) && sk > 0) return sk;
  const t = String(r?.event_completed || r?.play_date || "").trim();
  const iso = t.match(/^(\d{4})-(\d{2})-(\d{2})/);
  if (!iso) return 0;
  const base = parseInt(iso[1], 10) * 10000 + parseInt(iso[2], 10) * 100 + parseInt(iso[3], 10);
  const rn = num(r?.round_num, 1);
  return base * 10 + (Number.isFinite(rn) && rn > 0 ? rn : 1);
}

function slimRound(r) {
  if (!r || typeof r !== "object") return null;
  const score = num(r.round_score ?? r.score, NaN);
  const birdies = num(r.birdies, NaN);
  const pars = num(r.pars, NaN);
  const bogies = num(r.bogies ?? r.bogeys, NaN);
  if (!Number.isFinite(score) && !Number.isFinite(birdies) && !Number.isFinite(pars) && !Number.isFinite(bogies)) {
    return null;
  }
  return {
    sortKey: chronoKey(r) || undefined,
    year: Math.round(num(r.year, NaN)) || undefined,
    course_name: String(r.course_name || "").trim() || undefined,
    event_name: String(r.event_name || "").trim() || undefined,
    event_completed: String(r.event_completed || "").trim() || undefined,
    play_date: String(r.play_date || "").trim() || undefined,
    round_num: Math.round(num(r.round_num, NaN)) || undefined,
    round_score: Number.isFinite(score) ? score : undefined,
    birdies: Number.isFinite(birdies) ? birdies : undefined,
    pars: Number.isFinite(pars) ? pars : undefined,
    bogies: Number.isFinite(bogies) ? bogies : undefined,
    gir: Number.isFinite(num(r.gir, NaN)) ? num(r.gir) : undefined,
    fairways: Number.isFinite(num(r.fairways, NaN)) ? num(r.fairways) : undefined,
    putts: Number.isFinite(num(r.putts, NaN)) ? num(r.putts) : undefined,
    eagles_or_better: Number.isFinite(num(r.eagles_or_better, NaN)) ? num(r.eagles_or_better) : undefined,
    doubles_or_worse: Number.isFinite(num(r.doubles_or_worse, NaN)) ? num(r.doubles_or_worse) : undefined,
    course_par: Number.isFinite(num(r.course_par, NaN)) ? num(r.course_par) : undefined,
    _from_dg_historical_rounds: true,
  };
}

function fieldDgIds(proj) {
  const ids = [];
  const seen = new Set();
  for (const p of proj?.players || []) {
    const id = Math.round(num(p.dg_id, NaN));
    if (!Number.isFinite(id) || seen.has(id)) continue;
    seen.add(id);
    ids.push(id);
  }
  return ids;
}

const proj = readJson(join(WEB, PROJ_FILE)) || readJson(join(WEB, "projections.json")) || {};
const ids = fieldDgIds(proj);
const byDgId = {};
let roundCount = 0;
let withRounds = 0;

for (const dg of ids) {
  const shard = readJson(join(SHARD_DIR, `${dg}.json`));
  const raw = Array.isArray(shard?.rounds) ? shard.rounds : [];
  const slimmed = raw
    .map(slimRound)
    .filter(Boolean)
    .sort((a, b) => (b.sortKey || 0) - (a.sortKey || 0))
    .slice(0, KEEP_ROUNDS);
  if (!slimmed.length) continue;
  withRounds += 1;
  roundCount += slimmed.length;
  byDgId[String(dg)] = {
    dg_id: dg,
    player_name: String(shard?.player_name || "").trim(),
    rounds: slimmed,
    _ptSlim: true,
  };
}

const outDir = join(WEB, "data");
mkdirSync(outDir, { recursive: true });
const payload = {
  generatedAt: new Date().toISOString(),
  tour: TOUR_ARG,
  slot: TOUR_ARG === "euro" ? EURO_SLOT : "a",
  keepRounds: KEEP_ROUNDS,
  meta: {
    event_name: String(proj?.meta?.event_name || proj?.event_name || "").trim(),
    course_used: String(proj?.meta?.course_used || proj?.course_used || "").trim(),
    players: Object.keys(byDgId).length,
    field: ids.length,
    rounds: roundCount,
  },
  byDgId,
};
const outPath = join(outDir, OUT_NAME);
writeFileSync(outPath, `${JSON.stringify(payload)}\n`, "utf8");
const mb = (Buffer.byteLength(JSON.stringify(payload)) / 1e6).toFixed(2);
console.log(
  `[player-trends-slim] tour=${TOUR_ARG}${TOUR_ARG === "euro" ? ` slot=${EURO_SLOT}` : ""} ` +
    `field=${ids.length} withRounds=${withRounds} rounds=${roundCount} ${mb}MB → data/${OUT_NAME}`,
);
