/**
 * Supplement data/pga_datagolf_player_map.csv with Betsperts Rabbit Hole / player-DB ids
 * that map cleanly onto DataGolf dg_ids (name match). Unlocks DP World Tour regulars who
 * appear in Betsperts RH (ShotLink/co-sanctioned rounds) but were missing from the PGA map.
 *
 *   node scripts/supplement-betsperts-dg-map.mjs
 *   npm run supplement:betsperts-dg-map
 */
import { existsSync, readFileSync, writeFileSync } from "fs";
import { dirname, join, resolve } from "path";
import { fileURLToPath } from "url";
import { parse } from "csv-parse/sync";

const __dirname = dirname(fileURLToPath(import.meta.url));
const WEB = resolve(__dirname, "..");
const ROOT = resolve(WEB, "..");
const MAP = join(ROOT, "data", "pga_datagolf_player_map.csv");
const PLAYERS_INDEX = join(ROOT, "data", "betsperts", "players", "index.json");
const RH_ALL = join(
  ROOT,
  "data",
  "betsperts",
  "rabbit-hole",
  "matrix",
  "by-slice",
  "strokes-gained__average__all.json",
);
const DG_LOCAL = join(WEB, "datagolf.local.json");

function foldName(s) {
  return String(s || "")
    .replace(/ß/g, "ss")
    .replace(/[æÆ]/g, "ae")
    .replace(/[øØ]/g, "o")
    .replace(/[åÅ]/g, "a")
    .normalize("NFD")
    .replace(/\p{M}/gu, "")
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, " ")
    .trim()
    .replace(/\s+/g, " ");
}

function nameKey(s) {
  return foldName(s).split(" ").filter(Boolean).sort().join(" ");
}

function lastFirstVariants(name) {
  const folded = foldName(name);
  const parts = folded.split(" ").filter(Boolean);
  const out = new Set();
  if (!parts.length) return out;
  out.add(folded);
  out.add(nameKey(folded));
  if (parts.length >= 2) {
    out.add(`${parts[parts.length - 1]} ${parts.slice(0, -1).join(" ")}`);
    out.add(`${parts.slice(0, -1).join(" ")} ${parts[parts.length - 1]}`);
    out.add(nameKey(`${parts[parts.length - 1]}, ${parts.slice(0, -1).join(" ")}`));
    // Drop middle names: "Niklas Norgaard Moller" → also try "Niklas Norgaard".
    out.add(`${parts[0]} ${parts[parts.length - 1]}`);
    out.add(`${parts[parts.length - 1]} ${parts[0]}`);
    out.add(nameKey(`${parts[parts.length - 1]}, ${parts[0]}`));
  }
  return out;
}

function dgApiKey() {
  try {
    const j = JSON.parse(readFileSync(DG_LOCAL, "utf8"));
    return String(j.apiKey || j.key || "").trim();
  } catch {
    /* ignore */
  }
  return String(process.env.DATAGOLF_API_KEY || "").trim();
}

async function loadDgPlayers(key) {
  /** @type {Map<string, {dg_id:number, player_name:string, country:string}>} */
  const byKey = new Map();
  const addLocal = (arr) => {
    for (const p of arr || []) {
      const dg = Math.round(Number(p.dg_id));
      const name = String(p.player_name || "").trim();
      if (!Number.isFinite(dg) || !name) continue;
      const rec = { dg_id: dg, player_name: name, country: String(p.country || "") };
      for (const k of lastFirstVariants(name)) {
        if (k && !byKey.has(k)) byKey.set(k, rec);
      }
    }
  };

  for (const pf of ["projections-euro.json", "projections-pga.json", "projections.json"]) {
    const p = join(WEB, pf);
    if (!existsSync(p)) continue;
    try {
      const j = JSON.parse(readFileSync(p, "utf8"));
      addLocal(j.players || j.data || []);
    } catch {
      /* ignore */
    }
  }

  if (key) {
    const url =
      "https://feeds.datagolf.com/get-player-list?file_format=json&key=" + encodeURIComponent(key);
    const res = await fetch(url);
    if (res.ok) {
      const arr = await res.json();
      addLocal(arr);
      console.log(`[supplement-betsperts-dg-map] DataGolf player-list ${arr?.length || 0}`);
    } else {
      console.warn(`[supplement-betsperts-dg-map] DataGolf player-list HTTP ${res.status}`);
    }
  } else {
    console.warn("[supplement-betsperts-dg-map] No DataGolf API key — using projections names only");
  }
  return byKey;
}

function collectBetspertsPlayers() {
  /** @type {Map<string, string>} pga -> display name */
  const out = new Map();
  // Prefer Rabbit Hole display names (usually First Last without middle names),
  // then fill gaps from the full players index.
  if (existsSync(RH_ALL)) {
    try {
      const j = JSON.parse(readFileSync(RH_ALL, "utf8"));
      for (const r of j?.rows || j?.data || []) {
        const pga = String(r.player_num || r.playerID || "").replace(/\D/g, "");
        const nm = String(r.playerName || "").trim();
        if (pga && nm) out.set(pga, nm);
      }
    } catch {
      /* ignore */
    }
  }
  if (existsSync(PLAYERS_INDEX)) {
    try {
      const j = JSON.parse(readFileSync(PLAYERS_INDEX, "utf8"));
      for (const p of j?.data || []) {
        const pga = String(p.PlayerID || p.player_num || "").replace(/\D/g, "");
        const nm = String(p.PlayerName || p.playerName || "").trim();
        if (pga && nm && !out.has(pga)) out.set(pga, nm);
      }
    } catch {
      /* ignore */
    }
  }
  return out;
}

function loadExistingMap() {
  if (!existsSync(MAP)) return { header: null, rows: [], byPga: new Map() };
  const text = readFileSync(MAP, "utf8");
  const rows = parse(text, { columns: true, skip_empty_lines: true, relax_column_count: true, bom: true });
  const header = text.split(/\r?\n/).find((l) => l.trim()) || "";
  /** @type {Map<string, object>} */
  const byPga = new Map();
  for (const r of rows) {
    const pga = String(r.pga_player_id || "").replace(/\D/g, "");
    if (pga) byPga.set(pga, r);
  }
  return { header, rows, byPga };
}

function csvEscape(v) {
  const s = String(v ?? "");
  if (/[",\n\r]/.test(s)) return `"${s.replace(/"/g, '""')}"`;
  return s;
}

const dgByKey = await loadDgPlayers(dgApiKey());
const betsperts = collectBetspertsPlayers();
const { rows, byPga } = loadExistingMap();

let added = 0;
const additions = [];
for (const [pga, nm] of betsperts) {
  if (byPga.has(pga)) continue;
  /** @type {Set<object>} */
  const hits = new Set();
  for (const k of lastFirstVariants(nm)) {
    const rec = dgByKey.get(k);
    if (rec) hits.add(rec);
  }
  if (hits.size !== 1) continue;
  const rec = [...hits][0];
  const row = {
    pga_player_id: pga,
    pga_display_name: nm,
    pga_first_name: "",
    pga_last_name: "",
    pga_country: "",
    dg_id: String(rec.dg_id),
    dg_player_name: rec.player_name,
    dg_country: rec.country || "",
    n_rounds_hist: "",
    match_method: "betsperts_rh_name",
    confidence: "0.9",
  };
  rows.push(row);
  byPga.set(pga, row);
  additions.push(row);
  added += 1;
}

const cols = [
  "pga_player_id",
  "pga_display_name",
  "pga_first_name",
  "pga_last_name",
  "pga_country",
  "dg_id",
  "dg_player_name",
  "dg_country",
  "n_rounds_hist",
  "match_method",
  "confidence",
];
const lines = [cols.join(",")];
for (const r of rows) {
  lines.push(cols.map((c) => csvEscape(r[c])).join(","));
}
writeFileSync(MAP, lines.join("\n") + "\n", "utf8");

console.log(
  `[supplement-betsperts-dg-map] betsperts players=${betsperts.size} map_now=${rows.length} added=${added}`,
);
for (const r of additions.slice(0, 25)) {
  console.log(`  + ${r.pga_player_id} ${r.pga_display_name} → dg ${r.dg_id} (${r.dg_player_name})`);
}
if (additions.length > 25) console.log(`  … ${additions.length - 25} more`);
