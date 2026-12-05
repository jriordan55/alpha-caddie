/**
 * PGA shot paths for the live event, with an expected-strokes value on each shot.
 * Writes alpha-caddie-web/data/live-shots.json for the Live Stats tab.
 *
 * Usage: node scripts/fetch-live-shots.mjs
 */
import fs from "fs";
import path from "path";
import zlib from "zlib";
import { fileURLToPath } from "url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const WEB = path.resolve(__dirname, "..");
const MODEL = path.resolve(WEB, "..");
const OUT = path.join(WEB, "data", "live-shots.json");
const MAP_CSV = path.join(MODEL, "data", "pga_datagolf_player_map.csv");

const FAIRWAY = [
  [1, 2.05],
  [5, 2.28],
  [10, 2.4],
  [20, 2.53],
  [30, 2.6],
  [50, 2.7],
  [75, 2.78],
  [100, 2.85],
  [125, 2.92],
  [150, 2.99],
  [175, 3.1],
  [200, 3.22],
  [225, 3.38],
  [250, 3.55],
  [275, 3.7],
  [300, 3.82],
  [350, 4.0],
  [400, 4.15],
  [450, 4.28],
  [500, 4.42],
  [560, 4.58],
];
const PUTT = [
  [0.5, 1.0],
  [2, 1.01],
  [3, 1.04],
  [4, 1.13],
  [5, 1.23],
  [6, 1.34],
  [8, 1.5],
  [10, 1.61],
  [12, 1.68],
  [15, 1.78],
  [20, 1.89],
  [25, 1.98],
  [30, 2.06],
  [40, 2.17],
  [50, 2.26],
  [60, 2.34],
  [75, 2.45],
  [90, 2.55],
];

function lerp(table, x) {
  if (!Number.isFinite(x)) return NaN;
  if (x <= table[0][0]) return table[0][1];
  for (let i = 1; i < table.length; i++) {
    const [x1, y1] = table[i];
    const [x0, y0] = table[i - 1];
    if (x <= x1) return y0 + ((y1 - y0) * (x - x0)) / (x1 - x0);
  }
  const [xn, yn] = table[table.length - 1];
  const [xp, yp] = table[table.length - 2];
  const slope = (yn - yp) / (xn - xp);
  return yn + slope * (x - xn);
}

function expectedStrokes(lie, yards, feet) {
  if (lie === "hole") return 0;
  if (lie === "green") return lerp(PUTT, feet);
  const base = lerp(FAIRWAY, yards);
  if (lie === "tee" || lie === "fairway") return base;
  if (lie === "fringe") return base + 0.08;
  if (lie === "rough") return base + (yards < 40 ? 0.28 : 0.18);
  if (lie === "sand") return base + (yards < 40 ? 0.4 : 0.25);
  if (lie === "recovery") return base + 0.55;
  return base + 0.2;
}

function parseDist(raw) {
  const t = String(raw || "").toLowerCase().trim();
  if (!t) return null;
  if (t.includes("in the hole") || t === "hole") return { kind: "hole", yards: 0, feet: 0 };
  const ft = t.match(/(\d+(?:\.\d+)?)\s*ft/);
  const inch = t.match(/(\d+(?:\.\d+)?)\s*in/);
  if (ft || inch) {
    const feet = (ft ? Number(ft[1]) : 0) + (inch ? Number(inch[1]) / 12 : 0);
    return { kind: "ft", feet, yards: feet / 3 };
  }
  const yds = t.match(/(\d+(?:\.\d+)?)\s*yd/);
  if (yds) {
    const yards = Number(yds[1]);
    return { kind: "yd", yards, feet: yards * 3 };
  }
  return null;
}

function endLie(text, dist) {
  const s = String(text || "").toLowerCase();
  if (s.includes("in the hole") || dist?.kind === "hole") return "hole";
  if (/\bgreen\b/.test(s)) return "green";
  if (s.includes("fringe") || s.includes("collar")) return "fringe";
  if (s.includes("bunker") || s.includes("sand")) return "sand";
  if (s.includes("fairway")) return "fairway";
  if (s.includes("water") || s.includes("native") || s.includes("waste") || s.includes("tree") || s.includes("penalty")) {
    return "recovery";
  }
  if (s.includes("rough")) return "rough";
  if (dist?.kind === "ft") return "green";
  return "rough";
}

function parseCsvLine(line) {
  const out = [];
  let cur = "";
  let q = false;
  for (let i = 0; i < line.length; i++) {
    const c = line[i];
    if (q) {
      if (c === '"') {
        if (line[i + 1] === '"') {
          cur += '"';
          i++;
        } else q = false;
      } else cur += c;
    } else if (c === '"') q = true;
    else if (c === ",") {
      out.push(cur);
      cur = "";
    } else cur += c;
  }
  out.push(cur);
  return out;
}

function pgaIdByDg() {
  const text = fs.readFileSync(MAP_CSV, "utf8");
  const lines = text.split(/\r?\n/).filter(Boolean);
  const head = parseCsvLine(lines[0]);
  const iPga = head.indexOf("pga_player_id");
  const iDg = head.indexOf("dg_id");
  const iMethod = head.indexOf("match_method");
  const iRounds = head.indexOf("n_rounds_hist");
  /** @type {Map<number, { id: string, score: number }>} */
  const best = new Map();
  for (const line of lines.slice(1)) {
    const cols = parseCsvLine(line);
    const dg = Math.round(Number(cols[iDg]));
    const pga = String(cols[iPga] || "").trim();
    if (!Number.isFinite(dg) || !pga) continue;
    const exact = cols[iMethod] === "last_first_exact" ? 10 : 0;
    const rounds = Number(cols[iRounds]) || 0;
    const score = exact + Math.min(rounds, 50) / 100;
    const prev = best.get(dg);
    if (!prev || score > prev.score) best.set(dg, { id: pga, score });
  }
  return best;
}

async function graphql(query, variables) {
  const res = await fetch("https://orchestrator.pgatour.com/graphql", {
    method: "POST",
    headers: {
      "content-type": "application/json",
      "x-api-key": "da2-gsrx5bibzbb4njvhl7t37wqyl4",
      "x-pgat-platform": "web",
      origin: "https://www.pgatour.com",
    },
    body: JSON.stringify({ query, variables }),
  });
  if (!res.ok) throw new Error(`HTTP ${res.status}`);
  const j = await res.json();
  if (j.errors?.length) throw new Error(j.errors[0].message || "graphql");
  return j.data;
}

const SHOT_QUERY =
  "query shotDetailsV4Compressed($tournamentId: ID!, $playerId: ID!, $round: Int!, $includeRadar: Boolean) { shotDetailsV4Compressed(tournamentId: $tournamentId, playerId: $playerId, round: $round, includeRadar: $includeRadar) { id payload } }";

async function fetchRound(tournamentId, playerId, round) {
  const data = await graphql(SHOT_QUERY, {
    tournamentId,
    playerId,
    round,
    includeRadar: false,
  });
  const payload = data?.shotDetailsV4Compressed?.payload;
  if (!payload) return [];
  const raw = zlib.gunzipSync(Buffer.from(payload, "base64")).toString("utf8");
  const parsed = JSON.parse(raw);
  return Array.isArray(parsed.holes) ? parsed.holes : [];
}

function holedLabel(stroke, startLie, startFeet) {
  const made = parseDist(stroke.distance);
  const feet = made?.kind === "ft" ? made.feet : startLie === "green" ? startFeet : NaN;
  if (made?.kind === "yd" && made.yards >= 8) return `${Math.round(made.yards)} yds, holed`;
  if (Number.isFinite(feet) && feet > 0 && feet < 140) {
    const whole = Math.floor(feet + 1e-6);
    const inches = Math.round((feet - whole) * 12);
    if (whole >= 1 && inches) return `${whole} ft ${inches} in. putt, made`;
    if (whole >= 1) return `${whole} ft putt, made`;
    return `${Math.max(1, inches)} in. putt, made`;
  }
  return "In the hole";
}

function valueShots(holes) {
  const shots = [];
  for (const hole of holes) {
    const holeNum = Math.round(Number(hole.holeNumber));
    const yardage = Number(hole.yardage);
    const strokes = Array.isArray(hole.strokes) ? hole.strokes : [];
    let lie = "tee";
    let yards = Number.isFinite(yardage) ? yardage : NaN;
    let feet = Number.isFinite(yardage) ? yardage * 3 : NaN;
    for (const stroke of strokes) {
      const rawText = String(stroke.playByPlay || "").trim();
      const text = /^in the hole$/i.test(rawText) ? holedLabel(stroke, lie, feet) : rawText;
      const dist = parseDist(stroke.distanceRemaining);
      const nextLie = endLie(rawText, dist);
      const startE = expectedStrokes(lie, yards, feet);
      let endE = 0;
      let endYards = 0;
      let endFeet = 0;
      if (nextLie !== "hole" && dist) {
        endYards = dist.yards;
        endFeet = dist.feet;
        endE = expectedStrokes(nextLie, endYards, endFeet);
      } else if (nextLie !== "hole") {
        endE = NaN;
      }
      const sg = Number.isFinite(startE) && Number.isFinite(endE) ? startE - endE - 1 : NaN;
      if (text && Number.isFinite(sg)) {
        shots.push({
          hole: holeNum,
          n: Math.round(Number(stroke.strokeNumber) || shots.length + 1),
          text,
          sg: Math.round(sg * 100) / 100,
        });
      }
      if (nextLie === "hole") {
        lie = "hole";
        yards = 0;
        feet = 0;
      } else if (dist) {
        lie = nextLie;
        yards = dist.yards;
        feet = dist.feet;
      }
    }
  }
  return shots;
}

async function mapPool(items, limit, fn) {
  const out = new Array(items.length);
  let cursor = 0;
  async function worker() {
    while (cursor < items.length) {
      const i = cursor++;
      out[i] = await fn(items[i], i);
    }
  }
  await Promise.all(Array.from({ length: limit }, () => worker()));
  return out;
}

function pgaTournamentId(live) {
  const fu = live?.field_updates || {};
  const raw = String(fu.event_id ?? live?.event_id ?? "").trim();
  if (/^R\d{5,}$/i.test(raw)) return raw.toUpperCase();
  const yearMatch = String(fu.date_start || fu.date_end || "").match(/(20\d{2})/);
  const year = yearMatch ? yearMatch[1] : String(new Date().getFullYear());
  const n = Math.round(Number(raw));
  if (!Number.isFinite(n) || n <= 0) throw new Error("live-in-play-pga.json has no PGA event_id");
  return `R${year}${String(n).padStart(3, "0")}`;
}

if (process.env.GOLF_SKIP_LIVE_SHOTS === "1") {
  console.log("[live-shots] GOLF_SKIP_LIVE_SHOTS=1 — skip.");
  process.exit(0);
}

const livePath = path.join(WEB, "live-in-play-pga.json");
const live = JSON.parse(fs.readFileSync(livePath, "utf8"));
const field = Array.isArray(live.data) ? live.data : [];
const eventId = pgaTournamentId(live);
const eventName = String(live?.info?.event_name || live?.field_updates?.event_name || "PGA").trim();
const rounds = [];
for (let r = 1; r <= 4; r++) {
  if (field.some((row) => Number.isFinite(Number(row[`R${r}`])) && Number(row[`R${r}`]) > 0)) rounds.push(r);
}
if (!rounds.length) {
  console.warn("[live-shots] no posted rounds in live-in-play-pga.json");
}
const map = pgaIdByDg();

const byRound = {};
for (const round of rounds) {
  const players = await mapPool(field, 4, async (row) => {
    const dg = Math.round(Number(row.dg_id));
    const mapped = map.get(dg);
    const candidates = [];
    if (mapped?.id) {
      candidates.push(mapped.id);
      if (mapped.id.length < 5) candidates.push(mapped.id.padStart(5, "0"));
    }
    let holes = [];
    let used = "";
    for (const pid of candidates) {
      try {
        holes = await fetchRound(eventId, pid, round);
      } catch (err) {
        console.warn("shot fetch", dg, pid, err.message || err);
        holes = [];
      }
      if (holes.length) {
        used = pid;
        break;
      }
    }
    const shots = valueShots(holes);
    console.log(`${row.player_name} r${round} pga=${used || "—"} shots=${shots.length}`);
    return { dg, name: row.player_name, shots };
  });
  const byDg = {};
  for (const p of players) {
    if (!p.shots.length) continue;
    byDg[String(p.dg)] = { player_name: p.name, shots: p.shots };
  }
  byRound[String(round)] = { byDg, players: Object.keys(byDg).length };
}

const out = {
  updated_at: new Date().toISOString(),
  tournament_id: eventId,
  event_name: eventName,
  source: "pga-shot-details",
  rounds: byRound,
};
fs.writeFileSync(OUT, JSON.stringify(out));
console.log("wrote", OUT, "bytes", fs.statSync(OUT).size);
