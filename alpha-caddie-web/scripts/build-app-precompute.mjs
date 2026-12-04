/**
 * Bake the week’s static app payload so the browser paints from cache, not live work.
 *
 * Writes:
 *   data/app_week_precompute.json | app_week_precompute-euro.json
 *   data/course_key_stats.json | course_key_stats-euro.json — via build-course-key-stats.mjs
 *
 *   node scripts/build-app-precompute.mjs
 *   node scripts/build-app-precompute.mjs --tour=euro
 */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { spawnSync } from "node:child_process";
import { normCourseNameKey } from "./course-name-key.mjs";

const __dirname = dirname(fileURLToPath(import.meta.url));
const WEB = join(__dirname, "..");
const ROOT = join(WEB, "..");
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
const PRECOMPUTE_OUT_NAME =
  TOUR_ARG === "euro"
    ? EURO_SLOT === "b"
      ? "app_week_precompute-euro-b.json"
      : "app_week_precompute-euro.json"
    : "app_week_precompute.json";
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

function writeJson(path, obj) {
  mkdirSync(dirname(path), { recursive: true });
  writeFileSync(path, `${JSON.stringify(obj)}\n`, "utf8");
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

function fieldPlayers(players) {
  const seen = new Set();
  const rows = [];
  for (const p of players || []) {
    const id = Math.round(num(p.dg_id, NaN));
    if (!Number.isFinite(id) || seen.has(id)) continue;
    const round = Math.round(num(p.round, NaN));
    const hasR1 = (players || []).some(
      (x) => Math.round(num(x.dg_id, NaN)) === id && Math.round(num(x.round, NaN)) === 1,
    );
    if (hasR1 && round !== 1) continue;
    seen.add(id);
    rows.push(p);
  }
  return rows;
}

/** Field SG pillar spread → Course Breakdown impact segments. */
function fieldSgImpact(players) {
  const rows = fieldPlayers(players);
  const pillars = [
    { key: "sg_ott", label: "Off the Tee" },
    { key: "sg_app", label: "Approach" },
    { key: "sg_arg", label: "Around the Green" },
    { key: "sg_putt", label: "Putting" },
  ];
  const spreads = pillars.map((p) => {
    const vals = rows.map((r) => num(r[p.key], NaN)).filter((v) => Number.isFinite(v));
    if (vals.length < 4) return { ...p, spread: 0, pct: 0 };
    const mean = vals.reduce((a, b) => a + b, 0) / vals.length;
    const spread = Math.sqrt(vals.reduce((a, b) => a + (b - mean) ** 2, 0) / vals.length);
    return { ...p, spread, pct: 0 };
  });
  const tot = spreads.reduce((a, s) => a + s.spread, 0) || 1;
  for (const s of spreads) s.pct = Math.round((s.spread / tot) * 1000) / 10;
  spreads.sort((a, b) => b.pct - a.pct);
  return spreads;
}

function approachBinLeaders(players, approachJson) {
  const byDg = new Map();
  for (const p of approachJson?.players || []) {
    const id = Math.round(num(p.dg_id, NaN));
    if (Number.isFinite(id)) byDg.set(id, p);
  }
  const fieldIds = new Set(fieldPlayers(players).map((p) => Math.round(num(p.dg_id, NaN))));
  const bins = [
    { sgKey: "100_150_fw_sg_per_shot", countKey: "100_150_fw_shot_count", label: "100-150 yards (fairway)", short: "100-150 fw" },
    { sgKey: "150_200_fw_sg_per_shot", countKey: "150_200_fw_shot_count", label: "150-200 yards (fairway)", short: "150-200 fw" },
    { sgKey: "50_100_fw_sg_per_shot", countKey: "50_100_fw_shot_count", label: "50-100 yards (fairway)", short: "50-100 fw" },
    { sgKey: "over_200_fw_sg_per_shot", countKey: "over_200_fw_shot_count", label: "200+ yards (fairway)", short: "200+ fw" },
    { sgKey: "under_150_rgh_sg_per_shot", countKey: "under_150_rgh_shot_count", label: "Rough < 150 yards", short: "Rgh <150" },
    { sgKey: "over_150_rgh_sg_per_shot", countKey: "over_150_rgh_shot_count", label: "Rough 150+ yards", short: "Rgh 150+" },
  ];
  const out = [];
  for (const bin of bins) {
    const scored = [];
    for (const id of fieldIds) {
      const skill = byDg.get(id);
      if (!skill) continue;
      const sg = num(skill[bin.sgKey], NaN);
      const n = num(skill[bin.countKey], NaN);
      if (!Number.isFinite(sg) || !Number.isFinite(n) || n < 15) continue;
      const nameRow = (players || []).find((p) => Math.round(num(p.dg_id, NaN)) === id);
      scored.push({ dgId: id, name: displayName(nameRow?.player_name), sg, n });
    }
    scored.sort((a, b) => b.sg - a.sg);
    if (!scored.length) continue;
    out.push({ label: bin.label, short: bin.short, leaders: scored.slice(0, 3) });
  }
  return out;
}

function yardsToLengthLabel(yards) {
  const y = num(yards, NaN);
  if (!Number.isFinite(y) || y <= 0) return null;
  if (y < 6900) return "Very Short";
  if (y < 7100) return "Short";
  if (y < 7300) return "Average";
  if (y < 7500) return "Long";
  return "Very Long";
}

function venueFacts(factsByKey, venue) {
  if (!factsByKey || !venue) return [];
  const parts = venue.includes(" · ") || venue.includes(";") ? venue.split(/\s*[·;]\s*/) : [venue];
  const out = [];
  const seen = new Set();
  for (const part of parts) {
    const key = normCourseNameKey(part);
    let hit = factsByKey[key];
    if (!hit) {
      hit = Object.values(factsByKey).find((f) => {
        const fk = normCourseNameKey(f.key || f.name || "");
        return fk && (fk.includes(key) || key.includes(fk));
      });
    }
    if (!hit?.key || seen.has(hit.key)) continue;
    seen.add(hit.key);
    out.push(hit);
  }
  return out;
}

function bakeChips(facts) {
  const chips = [];
  const add = (lab, val, kind = "") => {
    if (val == null || val === "" || (Array.isArray(val) && !val.length)) return;
    const text = Array.isArray(val) ? val.filter(Boolean).join(", ") : String(val);
    if (!text) return;
    chips.push({ lab, val: text, kind });
  };
  for (const f of facts || []) {
    const prefix = (facts || []).length > 1 ? `${String(f.name || "").replace(/^Sea Island GC\s*/i, "").slice(0, 18)}: ` : "";
    add(`${prefix}Difficulty`, f.difficulty);
    add(`${prefix}Type`, f.course_types, "type");
    add(`${prefix}Yards`, Number.isFinite(num(f.yards, NaN)) ? Math.round(num(f.yards)).toLocaleString() : "");
    add(`${prefix}Greens`, f.grass?.greens, "grass");
    add(`${prefix}Fairways`, f.grass?.fairways, "grass");
    add(`${prefix}Rough`, f.grass?.rough, "grass");
    const sk = f.skill_labels || {};
    add(`${prefix}OTT`, sk.ott, "skill");
    add(`${prefix}APP`, sk.app, "skill");
    add(`${prefix}ARG`, sk.arg, "skill");
    add(`${prefix}Putt`, sk.putt, "skill");
    if (Number.isFinite(num(f.rates?.fwy_pct, NaN))) add(`${prefix}FIR`, `${num(f.rates.fwy_pct).toFixed(1)}%`);
    if (Number.isFinite(num(f.rates?.gir_pct, NaN))) add(`${prefix}GIR`, `${num(f.rates.gir_pct).toFixed(1)}%`);
  }
  return chips;
}

/** Compact per-course cards for Research header (replaces chip wall). */
function bakeResearchCourseCards(facts) {
  return (facts || []).map((f) => {
    const sk = f.skill_labels || {};
    const name =
      String(f.name || "")
        .replace(/^Sea Island Golf Club\s*/i, "")
        .replace(/^Sea Island GC\s*/i, "")
        .replace(/^\(|\)$/g, "")
        .trim() || String(f.name || "Course");
    return {
      name,
      difficulty: f.difficulty || "",
      yards: Number.isFinite(num(f.yards, NaN)) ? Math.round(num(f.yards)) : null,
      types: (f.course_types || []).slice(0, 4),
      greens: (f.grass?.greens || [])[0] || "",
      fairways: (f.grass?.fairways || [])[0] || "",
      rough: (f.grass?.rough || [])[0] || "",
      ott: sk.ott || "",
      app: sk.app || "",
      arg: sk.arg || "",
      putt: sk.putt || "",
      fir: Number.isFinite(num(f.rates?.fwy_pct, NaN)) ? num(f.rates.fwy_pct) : null,
      gir: Number.isFinite(num(f.rates?.gir_pct, NaN)) ? num(f.rates.gir_pct) : null,
    };
  });
}

function researchExpectedClimate(facts) {
  const f = facts?.[0] || {};
  const types = (f.course_types || []).map((t) => String(t).toLowerCase());
  const coastal = types.some((t) => /coastal|ocean|island|links/.test(t));
  const month = new Date().getMonth(); // 0=Jan
  let temp = "Warm";
  if (month <= 2 || month >= 10) temp = "Cool";
  else if (month >= 5 && month <= 8) temp = "Hot";
  return {
    wind: coastal ? "Moderate" : "Light",
    temp,
    turf: "Dry",
  };
}

function bakeNeed(sgImpact, facts, courseRow = null, tourMeans = {}) {
  const bars = [];
  const means = tourMeans || {};
  const row = courseRow || {};
  const sk = facts?.[0]?.skill_labels || {};
  const skillDefs = [
    { key: "ott_sg", label: "Off the Tee", rh: "ott" },
    { key: "app_sg", label: "Approach", rh: "app" },
    { key: "arg_sg", label: "Around the Green", rh: "arg" },
    { key: "putt_sg", label: "Putting", rh: "putt" },
  ];
  for (const d of skillDefs) {
    const venue = num(row[d.key], NaN);
    const tour = num(means[d.key], NaN);
    if (!Number.isFinite(venue) && !Number.isFinite(tour)) continue;
    const rhLab = String(sk[d.rh] || "");
    const delta = Number.isFinite(venue) && Number.isFinite(tour) ? venue - tour : NaN;
    bars.push({
      label: d.label,
      venue: Number.isFinite(venue) ? venue : NaN,
      tour: Number.isFinite(tour) ? tour : NaN,
      fmt: "num3",
      tone: "need",
      sort: Number.isFinite(delta) ? delta : num(venue, 0),
      note: /difficult|very difficult/i.test(rhLab)
        ? `RH: ${rhLab}`
        : Number.isFinite(delta) && delta > 0.01
          ? "Above tour demand"
          : "Venue vs tour skill weight",
    });
  }
  // Fallback: field SG spread if course coeffs missing.
  if (!bars.length) {
    for (const s of sgImpact || []) {
      if (!Number.isFinite(s.pct) || s.pct < 8) continue;
      bars.push({
        label: s.label,
        venue: s.pct,
        tour: NaN,
        fmt: "pct0",
        tone: "need",
        sort: s.pct,
        note: `${s.pct.toFixed(0)}% of field SG spread`,
      });
    }
  }
  bars.sort((a, b) => num(b.sort, 0) - num(a.sort, 0));
  return bars.slice(0, 6);
}

function bakeProblems(facts, courseRow = null, tourMeans = {}) {
  const rows = [];
  const f = facts?.[0];
  const rates = f?.rates || {};
  const means = tourMeans || {};

  const push = (label, venue, tour, fmt, note, sortBoost = 0) => {
    if (!Number.isFinite(venue) && !Number.isFinite(tour)) return;
    rows.push({
      label,
      venue: Number.isFinite(venue) ? venue : NaN,
      tour: Number.isFinite(tour) ? tour : NaN,
      fmt,
      tone: "warn",
      sort: (Number.isFinite(venue) && Number.isFinite(tour) ? Math.abs(venue - tour) : num(venue, 0)) + sortBoost,
      note: note || "",
    });
  };

  if (courseRow && num(courseRow.miss_fw_pen_frac, 0) > num(means.miss_fw_pen_frac, 0) + 0.002) {
    push(
      "Missed fairway",
      num(courseRow.miss_fw_pen_frac, NaN),
      num(means.miss_fw_pen_frac, NaN),
      "num3",
      "Miss is punished here",
      0.5,
    );
  }
  if (courseRow && num(courseRow.fw_diff, 0) > num(means.fw_diff, 0) + 0.15) {
    push("Fairway width", num(courseRow.fw_diff, NaN), num(means.fw_diff, NaN), "num2", "Harder fairway profile vs tour");
  }
  if (courseRow && num(courseRow.rgh_diff, 0) > num(means.rgh_diff, 0) + 0.05) {
    push("Rough penalty", num(courseRow.rgh_diff, NaN), num(means.rgh_diff, NaN), "num2", "Above-tour rough difficulty");
  }
  if (courseRow && num(courseRow.ott_sg, 0) > num(means.ott_sg, 0) + 0.02) {
    push("Tee-ball demand", num(courseRow.ott_sg, NaN), num(means.ott_sg, NaN), "num3", "OTT weight above tour");
  }
  if (courseRow && num(courseRow.app_sg, 0) > num(means.app_sg, 0) + 0.02) {
    push("Iron demand", num(courseRow.app_sg, NaN), num(means.app_sg, NaN), "num3", "Approach weight above tour");
  }
  if (courseRow && num(courseRow.arg_sg, 0) > Math.max(0.04, num(means.arg_sg, 0) + 0.02)) {
    push("Short game", num(courseRow.arg_sg, NaN), num(means.arg_sg, NaN), "num3", "ARG weight elevated");
  }
  if (Number.isFinite(num(rates.fwy_pct, NaN)) && rates.fwy_pct < 58) {
    push("Fairway hit rate", num(rates.fwy_pct, NaN), 61.5, "pct", "Tight landing zones vs tour");
  }
  if (Number.isFinite(num(rates.gir_pct, NaN)) && rates.gir_pct < 62) {
    push("GIR rate", num(rates.gir_pct, NaN), 65.5, "pct", "Missed greens pile up");
  }
  if (Number.isFinite(num(f?.grass?.rough_length_in, NaN)) && f.grass.rough_length_in >= 2.5) {
    push("Rough length", num(f.grass.rough_length_in, NaN), 2.0, "num1", "Thick lies off the short grass");
  }

  const seen = new Set();
  const uniq = [];
  for (const r of rows) {
    const k = String(r.label || "").toLowerCase();
    if (!k || seen.has(k)) continue;
    seen.add(k);
    uniq.push(r);
  }
  uniq.sort((a, b) => num(b.sort, 0) - num(a.sort, 0));
  return uniq.slice(0, 6);
}

function fmtLeaderVal(v, key = "") {
  const x = num(v, NaN);
  if (!Number.isFinite(x)) return "—";
  const k = String(key || "");
  if (/gir|fairways|driving_acc|accuracy|pct/i.test(k)) {
    let pct = x;
    if (Math.abs(x) <= 1.5) pct = x * 100;
    else if (/^(gir|fairways)$/i.test(k) && x > 1.5 && x <= 18.5) pct = (x / 18) * 100;
    return `${Math.round(pct)}%`;
  }
  if (Math.abs(x) >= 10) return x.toFixed(1);
  return `${x >= 0 ? "+" : ""}${x.toFixed(2)}`;
}

function corrLift(venueR, tourR) {
  if (!Number.isFinite(venueR) || !Number.isFinite(tourR)) return NaN;
  if (Math.abs(tourR) >= 0.02) return (venueR - tourR) / Math.abs(tourR);
  return venueR - tourR;
}

function tourBaselineForKey(key, byKey = {}) {
  const k = String(key || "");
  if (byKey[k]) return byKey[k];
  if (k.startsWith("rh_green:")) return byKey.sg_putt || null;
  if (k.startsWith("appbin:") || k === "app_proximity") return byKey.sg_app || null;
  if (k === "driving_acc" || k === "fairways") return byKey.fairways || byKey.driving_acc || null;
  if (k === "driving_dist") return byKey.sg_ott || null;
  if (k === "gir") return byKey.gir || null;
  return null;
}

function attachTourBaselines(metrics, tourBaselines = null) {
  const byKey = tourBaselines?.byKey || {};
  return (metrics || []).map((m) => {
    const tour = tourBaselineForKey(m.key, byKey);
    const tourR = Number.isFinite(m.tourR) ? num(m.tourR, NaN) : num(tour?.r, NaN);
    const venueR = num(m.r, NaN);
    let lift = Number.isFinite(m.lift) ? num(m.lift, NaN) : corrLift(venueR, tourR);
    if (!Number.isFinite(lift) && Number.isFinite(venueR) && Number.isFinite(tourR)) {
      lift = Math.abs(tourR) >= 0.02 ? (venueR - tourR) / Math.abs(tourR) : venueR - tourR;
    }
    return {
      ...m,
      tourR: Number.isFinite(tourR) ? tourR : null,
      lift: Number.isFinite(lift) ? Math.round(lift * 1000) / 1000 : null,
    };
  });
}

function bakeCorrelate(cksMetrics, field, vizByDg, ouPlayers, approachByDg = null, tourBaselines = null) {
  const out = [];
  const metrics = attachTourBaselines(
    (cksMetrics || []).filter((m) => !/^(sg_t2g|sg_total)$/i.test(String(m.key || ""))).slice(0, 3),
    tourBaselines,
  );
  for (const m of metrics) {
    const scored = [];
    for (const p of field) {
      const id = Math.round(num(p.dg_id, NaN));
      const ou = ouPlayers?.[String(id)];
      const viz = vizByDg?.[String(id)];
      let v = NaN;
      const key = String(m.key || "");
      if (key.startsWith("rh_length:")) {
        const lab = key.slice("rh_length:".length);
        const hit = (viz?.courseLength || []).find((r) => String(r.label || "").toLowerCase() === lab.toLowerCase());
        v = num(hit?.sg, NaN);
      } else if (key.startsWith("rh_condition:")) {
        const lab = key.slice("rh_condition:".length);
        const hit = (viz?.scoringCondition || []).find((r) => String(r.label || "").toLowerCase() === lab.toLowerCase());
        v = num(hit?.sg, NaN);
      } else if (key.startsWith("rh_green:") || (key.includes("putt") && /bermuda|bent|poa/i.test(m.label || ""))) {
        const grass =
          key.startsWith("rh_green:") ? key.slice("rh_green:".length) : String(m.label || "").match(/\(([^)]+)\)/)?.[1];
        if (grass) {
          const hit = (viz?.greenGrass || []).find((r) => String(r.surface || "").toLowerCase() === grass.toLowerCase());
          v = num(hit?.sg, NaN);
        }
        if (!Number.isFinite(v) && key === "sg_putt") v = num(ou?.sg_putt ?? p.sg_putt, NaN);
      } else if (key === "app_proximity") {
        const skill = approachByDg?.[String(id)];
        if (skill) {
          const keys = [
            "50_100_fw_sg_per_shot",
            "100_150_fw_sg_per_shot",
            "150_200_fw_sg_per_shot",
            "over_200_fw_sg_per_shot",
            "under_150_rgh_sg_per_shot",
            "over_150_rgh_sg_per_shot",
          ];
          const vals = keys.map((k) => num(skill[k], NaN)).filter(Number.isFinite);
          v = vals.length ? vals.reduce((a, b) => a + b, 0) / vals.length : NaN;
        }
      } else if (key.startsWith("appbin:")) {
        const sgKey = key.slice("appbin:".length);
        v = num(approachByDg?.[String(id)]?.[sgKey], NaN);
      } else if (key === "driving_dist") {
        v = num(p.driving_distance ?? p.avg_driving_distance ?? p.adj_driving_distance, NaN);
      } else if (key === "driving_acc") {
        v = num(ou?.dr_accuracy ?? p.driving_accuracy ?? p.fairway_gain, NaN);
      } else if (key === "gir") v = num(ou?.gir_pct ?? p.gir, NaN);
      else if (key === "fairways") v = num(ou?.dr_accuracy ?? p.fairways, NaN);
      else if (key === "sg_ott") v = num(ou?.sg_ott ?? p.sg_ott, NaN);
      else if (key === "sg_app") v = num(ou?.sg_app ?? p.sg_app, NaN);
      else if (key === "sg_arg") v = num(ou?.sg_arg ?? p.sg_arg, NaN);
      else if (key === "sg_putt") v = num(ou?.sg_putt ?? p.sg_putt, NaN);
      if (!Number.isFinite(v)) continue;
      scored.push({ name: displayName(p.player_name), v });
    }
    scored.sort((a, b) => b.v - a.v);
    const top = scored.slice(0, 3);
    if (!top.length) continue;
    const venueR = num(m.r, NaN);
    const tourR = num(m.tourR, NaN);
    const lift = Number.isFinite(m.lift) ? num(m.lift, NaN) : corrLift(venueR, tourR);
    out.push({
      label: m.label || m.key,
      key: m.key,
      corr: venueR,
      tourR: Number.isFinite(tourR) ? tourR : null,
      lift: Number.isFinite(lift) ? lift : null,
      why:
        m.source === "rabbit-hole"
          ? "Venue-matched Rabbit Hole split vs finish"
          : m.source === "approach-skill"
            ? "Approach window skill vs finish at this course"
            : "Course-history finish correlation",
      leaders: top.map((x) => ({ name: x.name, value: fmtLeaderVal(x.v, m.key), v: x.v })),
      leadersText: top.map((x) => `${x.name} (${fmtLeaderVal(x.v, m.key)})`).join(" · "),
    });
  }
  return out;
}

function bakeRhScreener(field, facts, vizByDg) {
  const f = facts?.[0];
  const yards =
    (facts || []).reduce((a, x) => a + num(x?.yards, 0), 0) /
      Math.max(1, (facts || []).filter((x) => num(x?.yards, 0) > 0).length) || num(f?.yards, NaN);
  const targets = {
    green: f?.grass?.greens?.[0] || null,
    length: yardsToLengthLabel(yards),
    condition: f?.difficulty || null,
  };
  const rank = (split) => {
    const target = targets[split];
    const rows = [];
    for (const p of field) {
      const id = Math.round(num(p.dg_id, NaN));
      const viz = vizByDg?.[String(id)];
      if (!viz) continue;
      let hit = null;
      let label = target;
      if (split === "green") {
        const list = viz.greenGrass || [];
        hit = target
          ? list.find((r) => String(r.surface || "").toLowerCase() === String(target).toLowerCase())
          : list[0];
        label = hit?.surface || target || "—";
      } else if (split === "length") {
        const list = viz.courseLength || [];
        hit = target
          ? list.find((r) => String(r.label || "").toLowerCase() === String(target).toLowerCase())
          : list[0];
        label = hit?.label || target || "—";
      } else {
        const list = viz.scoringCondition || [];
        hit = target
          ? list.find((r) => String(r.label || "").toLowerCase() === String(target).toLowerCase())
          : list[0];
        label = hit?.label || target || "—";
      }
      const sg = num(hit?.sg, NaN);
      if (!Number.isFinite(sg)) continue;
      rows.push({
        name: displayName(p.player_name),
        label,
        sg,
        n: Math.round(num(hit?.n, 0)),
      });
    }
    rows.sort((a, b) => b.sg - a.sg);
    return rows;
  };
  return {
    targets,
    chips: bakeChips(facts),
    bySplit: {
      green: rank("green"),
      length: rank("length"),
      condition: rank("condition"),
    },
  };
}

function bakeFieldForm(field, ouPlayers, vizByDg) {
  const rows = [];
  for (const p of field) {
    const id = Math.round(num(p.dg_id, NaN));
    const ou = ouPlayers?.[String(id)];
    const vizAvg = vizByDg?.[String(id)]?.windows?.average;
    const src = ou || vizAvg || null;
    if (!src) continue;
    rows.push({
      name: displayName(p.player_name),
      sg: num(src.sg_total ?? src.sg, NaN),
      ott: num(src.sg_ott, NaN),
      app: num(src.sg_app, NaN),
      arg: num(src.sg_arg, NaN),
      putt: num(src.sg_putt, NaN),
      gir: num(src.gir_pct, NaN),
      fw: num(src.dr_accuracy ?? src.fairway_pct, NaN),
      bob: num(src.bob_pct, NaN),
    });
  }
  rows.sort((a, b) => (Number.isFinite(b.sg) ? b.sg : -999) - (Number.isFinite(a.sg) ? a.sg : -999));
  return rows;
}

function bakeHoleBoard(field, holeLive, holeDk) {
  const fieldIds = new Set(field.map((p) => Math.round(num(p.dg_id, NaN))).filter(Number.isFinite));
  /** @type {object[]} */
  let rows = [];

  // Prefer full 1–18 model board (with DK overlay) from live_hole_props.
  const scoreBoard = Array.isArray(holeLive?.score_board) ? holeLive.score_board : [];
  if (scoreBoard.length) {
    for (const r of scoreBoard) {
      const id = Math.round(num(r.dgId ?? r.dg_id, NaN));
      if (fieldIds.size && Number.isFinite(id) && !fieldIds.has(id)) continue;
      rows.push({
        name: displayName(r.name || r.player) || r.name || r.player || "—",
        dgId: id,
        hole: Math.round(num(r.hole, NaN)),
        round: Math.round(num(r.round, NaN)),
        bob: num(r.bob, NaN),
        par: num(r.par, NaN),
        bogey: num(r.bogey, NaN),
        bobProb: num(r.bobProb, NaN),
        parProb: num(r.parProb, NaN),
        bogeyProb: num(r.bogeyProb, NaN),
        source: r.source || "model",
        mu: num(r.mu, NaN),
      });
    }
  } else {
    const props = Array.isArray(holeDk?.props)
      ? holeDk.props
      : Array.isArray(holeLive?.props)
        ? holeLive.props
        : [];
    for (const p of props) {
      const id = Math.round(num(p.dg_id, NaN));
      if (fieldIds.size && Number.isFinite(id) && !fieldIds.has(id)) continue;
      if (!(String(p.market || "").toLowerCase().includes("hole score") || Array.isArray(p.score_outcomes))) {
        continue;
      }
      const outcomes = {};
      for (const o of p.score_outcomes || []) {
        const lab = String(o.label || "");
        if (/birdie/i.test(lab)) outcomes.bob = num(o.american, NaN);
        else if (/^par$/i.test(lab)) outcomes.par = num(o.american, NaN);
        else if (/bogey/i.test(lab)) outcomes.bogey = num(o.american, NaN);
      }
      rows.push({
        name: displayName(p.player_name) || p.player_name || "—",
        dgId: id,
        hole: Math.round(num(p.hole, NaN)),
        round: Math.round(num(p.round_num, NaN)),
        bob: outcomes.bob,
        par: outcomes.par,
        bogey: outcomes.bogey,
        source: "dk",
      });
    }
  }

  rows.sort(
    (a, b) =>
      (a.round || 0) - (b.round || 0) ||
      (a.hole || 0) - (b.hole || 0) ||
      String(a.name).localeCompare(String(b.name)),
  );
  const rounds = [...new Set(rows.map((r) => r.round).filter(Number.isFinite))].sort((a, b) => a - b);
  const holes = [...new Set(rows.map((r) => r.hole).filter((h) => h >= 1 && h <= 18))].sort((a, b) => a - b);
  return {
    source: scoreBoard.length ? "score_board" : holeDk?.source || holeLive?.source || null,
    generatedAt: holeLive?.generated_at || holeDk?.generated_at || null,
    rounds,
    holes: holes.length ? holes : Array.from({ length: 18 }, (_, i) => i + 1),
    rows,
  };
}

function bakeRoundStacks(parlay) {
  const bag = parlay?.same_player || {};
  return Object.entries(bag)
    .map(([key, v]) => {
      const parts = String(key).split("+");
      return {
        a: parts[0] || key,
        b: parts[1] || "",
        rho: num(v?.rho, NaN),
        lift: num(v?.lift, NaN),
        n: Math.round(num(v?.n, 0)),
      };
    })
    .filter((x) => Number.isFinite(x.rho) && x.n >= 200)
    .sort((a, b) => Math.abs(b.rho) - Math.abs(a.rho))
    .slice(0, 40)
    .map((row) => ({
      ...row,
      read:
        row.rho <= -0.35
          ? "Hedge / avoid same ticket"
          : row.rho >= 0.2
            ? "Positive co-hit — stack carefully"
            : row.rho >= 0.05
              ? "Mild positive"
              : "Near independent / slight fade",
    }));
}

function bakeFitLists(cksFits) {
  const ranked = (Array.isArray(cksFits) ? cksFits : [])
    .filter((x) => x?.name && Number.isFinite(num(x.fit, NaN)))
    .sort((a, b) => num(b.fit, 0) - num(a.fit, 0) || num(b.raw, 0) - num(a.raw, 0));
  const top = ranked.slice(0, 5).map((x) => {
    const fit = Math.round(num(x.fit, 0));
    return { name: x.name, skillZ: fit, fit, cat: "Fit", dgId: x.dgId };
  });
  const topNames = new Set(top.map((x) => x.name));
  // Weak = lowest tour-relative fits; never overlap the Fit list (JT 4th ≠ weak).
  const bottom = [...ranked]
    .reverse()
    .filter((x) => !topNames.has(x.name))
    .slice(0, 5)
    .map((x) => {
      const fit = Math.round(num(x.fit, 0));
      return { name: x.name, skillZ: fit, fit, cat: "Weak", dgId: x.dgId };
    });
  return { fits: top, struggles: bottom };
}

function fmtSg(v) {
  const x = num(v, NaN);
  if (!Number.isFinite(x)) return "—";
  return `${x >= 0 ? "+" : ""}${x.toFixed(2)}`;
}

/** Map course-key-stat key → Research / RH counting row field. */
function cksMetricRowField(key) {
  const k = String(key || "");
  if (k === "sg_t2g") return "t2g";
  if (k === "sg_app") return "app";
  if (k === "sg_ott") return "ott";
  if (k === "sg_arg") return "arg";
  if (k === "sg_putt") return "putt";
  if (k === "sg_total") return "sg";
  if (k === "gir") return "gir";
  if (k === "fairways" || k === "driving_acc") return "fw";
  return null;
}

/**
 * Top 10 risers / fallers on the venue's #1 course-success predictor (L12 vs baseline).
 * Prefers Research snapshots; falls back to SG:TOT form windows when the key isn't in RH rows.
 */
function bakeKeyStatMovers(topMetric, snapshots, field) {
  const metric = topMetric && typeof topMetric === "object" ? topMetric : null;
  const label = metric?.label || "SG: Total";
  const key = metric?.key || "sg_total";
  const fieldKey = cksMetricRowField(key);
  const l12Rows = snapshots?.["tf:L12"] || snapshots?.["tf:l12"] || [];
  const baseRows = snapshots?.all || snapshots?.["tf:L50"] || [];
  /** @type {object[]} */
  let movers = [];

  if (fieldKey && l12Rows.length && baseRows.length) {
    const baseMap = new Map();
    for (const r of baseRows) {
      const id = Math.round(num(r.dg_id, NaN));
      const nameKey = String(r.name || "").trim().toLowerCase();
      if (Number.isFinite(id)) baseMap.set(`id:${id}`, r);
      if (nameKey) baseMap.set(`n:${nameKey}`, r);
    }
    for (const r of l12Rows) {
      const id = Math.round(num(r.dg_id, NaN));
      const nameKey = String(r.name || "").trim().toLowerCase();
      const base =
        (Number.isFinite(id) ? baseMap.get(`id:${id}`) : null) ||
        (nameKey ? baseMap.get(`n:${nameKey}`) : null);
      if (!base) continue;
      const l12 = num(r[fieldKey], NaN);
      const baseV = num(base[fieldKey], NaN);
      if (!Number.isFinite(l12) || !Number.isFinite(baseV)) continue;
      movers.push({
        name: r.name || displayName(base.name),
        dgId: id,
        l12,
        base: baseV,
        delta: l12 - baseV,
      });
    }
  }

  // Fallback: SG:TOT form windows when RH pillar snapshots aren't available for this key.
  if (!movers.length) {
    for (const p of field || []) {
      const win = p.betsperts_form_windows?.average || {};
      const l12 = num(win["round-12"]?.sg_tot ?? p.betsperts_sg_l12, NaN);
      const base = num(win["round-50"]?.sg_tot ?? win.all?.sg_tot, NaN);
      if (!Number.isFinite(l12) || !Number.isFinite(base)) continue;
      movers.push({
        name: displayName(p.player_name),
        dgId: Math.round(num(p.dg_id, NaN)),
        l12,
        base,
        delta: l12 - base,
        fallbackTot: true,
      });
    }
  }

  movers.sort((a, b) => b.delta - a.delta);
  const r = num(metric?.r, NaN);
  const usingTotFallback = Boolean(movers[0]?.fallbackTot) && fieldKey && fieldKey !== "sg";
  return {
    key,
    label,
    r: Number.isFinite(r) ? r : null,
    fieldKey: fieldKey || "sg",
    note: usingTotFallback
      ? `${label} is #1 for course finishes (r=${Number.isFinite(r) ? r.toFixed(2) : "—"}) — showing SG:TOT form until pillar L12 loads.`
      : `${label} is the strongest finish predictor here${Number.isFinite(r) ? ` (r=${r.toFixed(2)})` : ""} · L12 vs baseline.`,
    risers: movers.slice(0, 10).map(({ fallbackTot, ...row }) => row),
    fallers: [...movers]
      .reverse()
      .slice(0, 10)
      .map(({ fallbackTot, ...row }) => row),
  };
}

function bakeDashboard(field, facts, vizByDg, opts = {}) {
  const form = [];
  for (const p of field) {
    const id = Math.round(num(p.dg_id, NaN));
    const win = p.betsperts_form_windows?.average || {};
    const l12 = num(win["round-12"]?.sg_tot ?? p.betsperts_sg_l12, NaN);
    const base = num(win["round-50"]?.sg_tot ?? win.all?.sg_tot, NaN);
    if (!Number.isFinite(l12)) continue;
    form.push({
      name: displayName(p.player_name),
      dgId: id,
      l12,
      delta: Number.isFinite(base) ? l12 - base : l12,
      ott: num(p.sg_ott, NaN),
      app: num(p.sg_app, NaN),
      arg: num(p.sg_arg, NaN),
      putt: num(p.sg_putt, NaN),
    });
  }
  const byDelta = [...form].sort((a, b) => b.delta - a.delta);
  const sgCategories = [
    { cat: "OTT", key: "ott" },
    { cat: "Approach", key: "app" },
    { cat: "ARG", key: "arg" },
    { cat: "Putting", key: "putt" },
  ].map(({ cat, key }) => {
    const ranked = [...form].filter((x) => Number.isFinite(x[key])).sort((a, b) => b[key] - a[key]);
    return {
      cat,
      hot: ranked.slice(0, 3).map((x) => `${x.name} (${fmtSg(x[key])})`).join(" · ") || "—",
      cold: [...ranked].reverse().slice(0, 3).map((x) => `${x.name} (${fmtSg(x[key])})`).join(" · ") || "—",
    };
  });

  const f = facts?.[0];
  const green = f?.grass?.greens?.[0] || null;
  const typeRows = [];
  if (green) {
    for (const p of field) {
      const id = Math.round(num(p.dg_id, NaN));
      const viz = vizByDg?.[String(id)];
      const hit = (viz?.greenGrass || []).find(
        (r) => String(r.surface || "").toLowerCase() === String(green).toLowerCase(),
      );
      const sg = num(hit?.sg, NaN);
      if (!Number.isFinite(sg)) continue;
      typeRows.push({
        name: displayName(p.player_name),
        dgId: id,
        label: hit?.surface || green,
        sg,
        n: Math.round(num(hit?.n, 0)),
      });
    }
    typeRows.sort((a, b) => b.sg - a.sg);
  }

  const correlated = [];
  for (const fact of facts || []) {
    for (const c of fact.correlated || []) {
      const name = c.name || c.key;
      if (name && !correlated.includes(name)) correlated.push(name);
    }
  }

  const keyStat = bakeKeyStatMovers(opts.topMetric, opts.snapshots, field);

  return {
    hot: byDelta.filter((r) => r.delta > 0.005).slice(0, 10),
    cold: [...byDelta].reverse().filter((r) => r.delta < -0.005).slice(0, 10),
    sgCategories,
    courseTypeLabel: green || (f?.course_types || []).slice(0, 2).join(" · ") || "",
    courseType: typeRows.slice(0, 15),
    correlated: correlated.slice(0, 12),
    keyStat,
    leadIn: opts.leadIn || null,
  };
}

function researchRowFromOu(p, ou) {
  const bob = num(ou?.bob_pct, NaN);
  const bogey = num(ou?.bogey_pct, NaN);
  const dbl = num(ou?.double_bogey_pct, NaN);
  const pars =
    Number.isFinite(bob) && Number.isFinite(bogey)
      ? Math.max(0, Math.round((100 - bob - bogey - (Number.isFinite(dbl) ? dbl : 0)) * 10) / 10)
      : NaN;
  return {
    name: displayName(p.player_name),
    dg_id: Math.round(num(p.dg_id, NaN)),
    bob,
    bogey,
    pars,
    gir: num(ou?.gir_pct, NaN),
    fw: num(ou?.dr_accuracy, NaN),
    dbl,
    sg: num(ou?.sg_total, NaN),
    ott: num(ou?.sg_ott, NaN),
    app: num(ou?.sg_app, NaN),
    arg: num(ou?.sg_arg, NaN),
    putt: num(ou?.sg_putt, NaN),
    t2g: num(ou?.sg_t2g, NaN),
  };
}

function researchCountingFromOuMap(field, ouPlayers) {
  const counting = [];
  for (const p of field) {
    const id = Math.round(num(p.dg_id, NaN));
    const ou = ouPlayers?.[String(id)];
    if (!ou) continue;
    counting.push(researchRowFromOu(p, ou));
  }
  counting.sort((a, b) => (Number.isFinite(b.bob) ? b.bob : -1) - (Number.isFinite(a.bob) ? a.bob : -1));
  // Keep full field — Dashboard key-stat risers/fallers and Research both need coverage.
  return counting;
}

function researchMean(rows, key) {
  const vals = (rows || []).map((r) => num(r[key], NaN)).filter(Number.isFinite);
  if (!vals.length) return null;
  return Math.round((vals.reduce((a, b) => a + b, 0) / vals.length) * 1000) / 1000;
}

/** Course / field baselines for Research cell coloring. */
function bakeResearchBaselines(facts, rows) {
  const fwy = [];
  const gir = [];
  for (const f of facts || []) {
    const fw = num(f.rates?.fwy_pct, NaN);
    const g = num(f.rates?.gir_pct, NaN);
    if (Number.isFinite(fw) && fw > 0) fwy.push(fw <= 1.5 ? fw * 100 : fw);
    if (Number.isFinite(g) && g > 0) gir.push(g <= 1.5 ? g * 100 : g);
  }
  const avg = (arr) =>
    arr.length ? Math.round((arr.reduce((a, b) => a + b, 0) / arr.length) * 10) / 10 : null;
  return {
    source: "course rates + field means; SG vs 0",
    fw: avg(fwy) ?? researchMean(rows, "fw"),
    gir: avg(gir) ?? researchMean(rows, "gir"),
    bob: researchMean(rows, "bob"),
    pars: researchMean(rows, "pars"),
    bogey: researchMean(rows, "bogey"),
    // Strokes gained is already vs field — 0 is the course/field baseline.
    sg: 0,
    ott: 0,
    app: 0,
    arg: 0,
    putt: 0,
    t2g: 0,
  };
}

function researchElevLabel(ft) {
  const x = num(ft, NaN);
  if (!Number.isFinite(x)) return null;
  if (x < 500) return "Sea Level";
  if (x < 2500) return "Average";
  return "High";
}

function researchGreenSizeLabel(sqft) {
  const x = num(sqft, NaN);
  if (!Number.isFinite(x) || x <= 0) return null;
  if (x >= 7500) return "Large";
  if (x <= 5500) return "Small";
  return "Average";
}

function researchSpeedLabel(stimp) {
  const x = num(stimp, NaN);
  if (!Number.isFinite(x) || x <= 0) return null;
  if (x >= 12.5) return "Fast";
  if (x <= 10.5) return "Slow";
  return "Average";
}

function researchWaterDangerLabel(holes) {
  const x = num(holes, NaN);
  if (!Number.isFinite(x)) return null;
  if (x >= 10) return "High";
  if (x <= 3) return "Low";
  return "Average";
}

function researchBunkerDangerLabel(n) {
  const x = num(n, NaN);
  if (!Number.isFinite(x)) return null;
  if (x >= 70) return "High";
  if (x <= 30) return "Low";
  return "Average";
}

function researchSnapshotKeyFromIds(filterIds = [], wave = "") {
  const parts = [...filterIds].filter(Boolean);
  if (wave === "AM" || wave === "PM") parts.push(`wave:${wave}`);
  return parts.length ? [...new Set(parts)].sort().join("|") : "all";
}

/** Exclusive option scale helper. */
function researchAddScale(defs, { exclusive, dimLabel, apiField, values, venueValue, group, short }) {
  for (const value of values) {
    const v = String(value).trim();
    if (!v) continue;
    const id = `${exclusive}:${v}`;
    if (defs.some((d) => d.id === id)) continue;
    const isVenue = venueValue != null && String(venueValue) === v;
    defs.push({
      id,
      label: short ? short(v) : v,
      dimLabel,
      apiField,
      value: v,
      group,
      exclusive,
      venue: isVenue,
    });
  }
}

/** Venue-tied + granular Rabbit Hole filters for Research chips + snapshot bake. */
function buildResearchFilterDefs(facts) {
  const f = facts?.[0] || {};
  const grass = f.grass || {};
  const skill = f.skill_labels || {};
  const defs = [];
  const add = (id, label, apiField, value, group = "course", extra = {}) => {
    const v = value == null ? "" : String(value).trim();
    if (!v || defs.some((d) => d.id === id)) return;
    defs.push({ id, label, apiField, value: v, group, ...extra });
  };

  // Sticky venue match toggles (on/off).
  add("surface", "Greens", "green", grass.greens?.[0], "course", { dimLabel: "Match", venue: true });
  add("fairway", "Fairways", "fairwaySurface", grass.fairways?.[0], "course", { dimLabel: "Match", venue: true });
  add("roughSurf", "Rough", "roughSurface", grass.rough?.[0], "course", { dimLabel: "Match", venue: true });
  add("ctype", "Type", "ctype", (f.course_types || [])[0], "course", { dimLabel: "Match", venue: true });
  add("region", "Region", "region", (f.locations || [])[0], "course", { dimLabel: "Match", venue: true });

  researchAddScale(defs, {
    exclusive: "length",
    dimLabel: "Length",
    apiField: "clength",
    values: ["Very Short", "Short", "Average", "Long", "Very Long"],
    venueValue: yardsToLengthLabel(f.yards),
    group: "course",
    short: (v) => ({ "Very Short": "V.Short", "Very Long": "V.Long" }[v] || v),
  });
  researchAddScale(defs, {
    exclusive: "elevation",
    dimLabel: "Elevation",
    apiField: "elevation",
    values: ["Sea Level", "Average", "High"],
    venueValue: researchElevLabel(f.elevation_ft),
    group: "course",
  });

  researchAddScale(defs, {
    exclusive: "scoring",
    dimLabel: "Scoring",
    apiField: "condition",
    values: ["Very Easy", "Easy", "Average", "Difficult", "Very Difficult"],
    venueValue: f.difficulty,
    group: "setup",
    short: (v) => ({ "Very Easy": "V.Easy", "Very Difficult": "V.Hard" }[v] || v),
  });
  researchAddScale(defs, {
    exclusive: "greenSize",
    dimLabel: "Green size",
    apiField: "greenSize",
    values: ["Small", "Average", "Large"],
    venueValue: researchGreenSizeLabel(grass.green_size_sqft),
    group: "setup",
  });
  researchAddScale(defs, {
    exclusive: "speed",
    dimLabel: "Stimp",
    apiField: "speed",
    values: ["Slow", "Average", "Fast"],
    venueValue: researchSpeedLabel(grass.green_stimp),
    group: "setup",
  });
  researchAddScale(defs, {
    exclusive: "roughLen",
    dimLabel: "Rough len",
    apiField: "rough",
    values: ["Short", "Average", "Long"],
    venueValue: (() => {
      const inches = num(grass.rough_length_in, NaN);
      if (!Number.isFinite(inches)) return null;
      if (inches <= 1.75) return "Short";
      if (inches >= 3) return "Long";
      return "Average";
    })(),
    group: "setup",
  });
  researchAddScale(defs, {
    exclusive: "water",
    dimLabel: "Water",
    apiField: "waterDanger",
    values: ["Low", "Average", "High"],
    venueValue: researchWaterDangerLabel(f.water_holes),
    group: "setup",
  });
  researchAddScale(defs, {
    exclusive: "bunker",
    dimLabel: "Bunkers",
    apiField: "bunkerDanger",
    values: ["Low", "Average", "High"],
    venueValue: researchBunkerDangerLabel(f.bunkers),
    group: "setup",
  });
  researchAddScale(defs, {
    exclusive: "ottCond",
    dimLabel: "OTT",
    apiField: "gainOTT",
    values: ["Very Easy", "Easy", "Average", "Difficult", "Very Difficult"],
    venueValue: skill.ott,
    group: "setup",
    short: (v) => ({ "Very Easy": "V.Easy", "Very Difficult": "V.Hard" }[v] || v),
  });
  researchAddScale(defs, {
    exclusive: "fwyAcc",
    dimLabel: "FIR setup",
    apiField: "fwyAccuracy",
    values: ["Easy", "Average", "Difficult"],
    venueValue: skill.fwy_accuracy,
    group: "setup",
  });
  researchAddScale(defs, {
    exclusive: "girAcc",
    dimLabel: "GIR setup",
    apiField: "GIRAccuracy",
    values: ["Easy", "Average", "Difficult"],
    venueValue: skill.gir_accuracy,
    group: "setup",
  });

  const climate = researchExpectedClimate(facts);
  researchAddScale(defs, {
    exclusive: "wind",
    dimLabel: "Wind",
    apiField: "wind",
    values: ["Light", "Moderate", "Windy"],
    venueValue: climate.wind,
    group: "climate",
  });
  researchAddScale(defs, {
    exclusive: "temp",
    dimLabel: "Temp",
    apiField: "TempAVG",
    values: ["Cold", "Cool", "Warm", "Hot"],
    venueValue: climate.temp,
    group: "climate",
  });
  researchAddScale(defs, {
    exclusive: "turf",
    dimLabel: "Turf",
    apiField: "GrassCondition",
    values: ["Wet", "Dry"],
    venueValue: climate.turf,
    group: "climate",
  });

  // Sample-size windows (Rabbit Hole rolling rounds).
  for (const n of [12, 24, 36, 50]) {
    defs.push({
      id: `tf:L${n}`,
      label: `L${n}`,
      dimLabel: "Sample",
      apiField: "",
      value: `Last ${n}`,
      timeframe: `round:${n}`,
      group: "sample",
      exclusive: "timeframe",
      venue: n === 24,
    });
  }

  // Boot defaults = expected week profile (not every available chip).
  const defaultFamilies = new Set([
    "length",
    "elevation",
    "scoring",
    "speed",
    "water",
    "wind",
    "temp",
    "turf",
    "timeframe",
  ]);
  const defaultMatch = new Set(["surface", "fairway"]);
  for (const d of defs) {
    d.defaultOn = Boolean(
      defaultMatch.has(d.id) || (d.venue && d.exclusive && defaultFamilies.has(d.exclusive)),
    );
  }

  return defs;
}

function researchFiltersFromIds(filterDefs, ids = [], wave = "") {
  const out = {};
  const byId = new Map((filterDefs || []).map((d) => [d.id, d]));
  for (const id of ids) {
    const d = byId.get(id);
    if (!d) continue;
    if (d.timeframe) out.timeframe = d.timeframe;
    if (d.apiField && d.value) out[d.apiField] = d.value;
  }
  if (wave === "AM" || wave === "PM") out.teeTime = wave;
  return out;
}

async function bakeResearchSnapshots(field, { filterDefs, ouPlayers }) {
  const snapshots = {
    all: researchCountingFromOuMap(field, ouPlayers),
  };
  let fetchRhOuStatsBundle = null;
  let resolveBetspertsSessionKey = null;
  try {
    const mod = await import("./betsperts-rh-ou.mjs");
    fetchRhOuStatsBundle = mod.fetchRhOuStatsBundle;
    resolveBetspertsSessionKey = mod.resolveBetspertsSessionKey;
  } catch (err) {
    console.warn("[app-precompute] research snapshots: cannot load RH OU module", err?.message || err);
    return { snapshots, pulled: 0 };
  }
  const sessionKey = resolveBetspertsSessionKey?.() || "";
  if (!sessionKey || !fetchRhOuStatsBundle) {
    console.warn("[app-precompute] research snapshots: no Betsperts session — baseline only");
    return { snapshots, pulled: 0 };
  }

  const defs = [];
  const push = (ids, wave = "") => {
    const key = researchSnapshotKeyFromIds(ids, wave);
    if (defs.some((d) => d.key === key)) return;
    defs.push({ key, filters: researchFiltersFromIds(filterDefs, ids, wave) });
  };

  push([], ""); // baseline + SG pillars
  push([], "AM");
  push([], "PM");

  // Every option as a single snapshot (granular). Wave combos only for venue + climate + sample.
  for (const d of filterDefs || []) {
    push([d.id], "");
  }
  const waveWorthy = (filterDefs || []).filter(
    (d) => d.venue || d.group === "climate" || d.group === "sample",
  );
  for (const d of waveWorthy) {
    push([d.id], "AM");
    push([d.id], "PM");
  }

  // High-value 2-way combos using venue defaults + climate.
  const known = new Set((filterDefs || []).map((d) => d.id));
  const venueId = (exclusive) => (filterDefs || []).find((d) => d.exclusive === exclusive && d.venue)?.id;
  const pairBudget = [
    ["surface", venueId("scoring")],
    ["surface", venueId("length")],
    ["fairway", venueId("scoring")],
    ["roughSurf", venueId("scoring")],
    [venueId("length"), venueId("scoring")],
    ["ctype", venueId("scoring")],
    ["surface", venueId("speed")],
    ["surface", venueId("ottCond")],
    ["surface", "wind:Windy"],
    ["surface", "wind:Light"],
    ["surface", "wind:Moderate"],
    ["surface", "temp:Warm"],
    ["surface", "temp:Cool"],
    ["wind:Windy", "temp:Warm"],
    ["wind:Moderate", "temp:Warm"],
    ["wind:Light", "temp:Cool"],
    ["wind:Windy", "turf:Dry"],
    [venueId("scoring"), "wind:Windy"],
    [venueId("scoring"), "temp:Warm"],
    [venueId("scoring"), "tf:L24"],
    ["surface", "tf:L24"],
    ["wind:Windy", "tf:L24"],
  ].filter(([a, b]) => a && b);
  for (const [a, b] of pairBudget) {
    if (!known.has(a) || !known.has(b)) continue;
    push([a, b], "");
  }

  // Full expected-week profile (defaults stack) — used when Research boots.
  const defaultIds = (filterDefs || []).filter((d) => d.defaultOn).map((d) => d.id);
  if (defaultIds.length) {
    push(defaultIds, "");
    // Also bake a lean core profile that is more likely to return dense samples.
    const core = defaultIds.filter((id) =>
      /^(surface|scoring:|length:|wind:|temp:|tf:)/.test(id),
    );
    if (core.length >= 2) push(core, "");
  }

  const CONCURRENCY = 4;
  let pulled = 0;
  for (let i = 0; i < defs.length; i += CONCURRENCY) {
    const batch = defs.slice(i, i + CONCURRENCY);
    const results = await Promise.all(
      batch.map(async (d) => {
        try {
          const bundle = await fetchRhOuStatsBundle({ timeframe: "all", ...d.filters }, { sessionKey });
          if (!bundle?.ok || !bundle.players) {
            console.warn(`[app-precompute] research snap ${d.key}: ${bundle?.error || "empty"}`);
            return { key: d.key, rows: [] };
          }
          return { key: d.key, rows: researchCountingFromOuMap(field, bundle.players) };
        } catch (err) {
          console.warn(`[app-precompute] research snap ${d.key} failed`, err?.message || err);
          return { key: d.key, rows: [] };
        }
      }),
    );
    for (const r of results) {
      if (r.rows?.length) {
        snapshots[r.key] = r.rows;
        pulled += 1;
      } else if (r.key && r.key !== "all") {
        console.warn(`[app-precompute] research snap ${r.key}: no field overlap`);
      }
    }
  }
  console.log(
    `[app-precompute] research snapshots pulled=${pulled}/${defs.length} keys=${Object.keys(snapshots).length}`,
  );
  return { snapshots, pulled };
}

async function bakeResearch(field, facts, vizByDg, ouPlayers, proj) {
  const counting = researchCountingFromOuMap(field, ouPlayers);
  const filterDefs = buildResearchFilterDefs(facts);
  const green = filterDefs.find((d) => d.id === "surface")?.value || facts?.[0]?.grass?.greens?.[0] || null;
  const difficulty =
    filterDefs.find((d) => d.exclusive === "scoring" && d.venue)?.value ||
    facts?.[0]?.difficulty ||
    null;

  const surface = [];
  if (green) {
    for (const p of field) {
      const id = Math.round(num(p.dg_id, NaN));
      const viz = vizByDg?.[String(id)];
      const hit = (viz?.greenGrass || []).find(
        (r) => String(r.surface || "").toLowerCase() === String(green).toLowerCase(),
      );
      const sg = num(hit?.sg, NaN);
      if (!Number.isFinite(sg)) continue;
      surface.push({
        name: displayName(p.player_name),
        label: green,
        sg,
        n: Math.round(num(hit?.n, 0)),
      });
    }
    surface.sort((a, b) => b.sg - a.sg);
  }

  const meta = proj.meta || proj;
  const morning = meta.forecast_wave_morning_summary || meta.morning_weather_summary || "";
  const afternoon = meta.forecast_wave_afternoon_summary || meta.afternoon_weather_summary || "";
  const summary =
    meta.forecast_weather_banner ||
    meta.weather_banner ||
    (meta.forecast_weather_updated_at ? "Forecast weather is baked on this week's projections." : "");

  const { snapshots } = await bakeResearchSnapshots(field, { filterDefs, ouPlayers });
  const filterLabels = Object.fromEntries(filterDefs.map((d) => [d.id, d.value]));
  const baselineRows = snapshots.all?.length ? snapshots.all : counting;
  const baselines = bakeResearchBaselines(facts, baselineRows);
  const defaultFilterIds = filterDefs.filter((d) => d.defaultOn).map((d) => d.id);
  const climate = researchExpectedClimate(facts);

  return {
    chips: bakeChips(facts),
    courseCards: bakeResearchCourseCards(facts),
    counting: counting.slice(0, 40),
    snapshots,
    baselines,
    filterDefs,
    filterLabels,
    defaultFilterIds,
    expectedClimate: climate,
    surfaceLabel: green || "",
    weatherLabel: difficulty || "",
    surface: surface.slice(0, 15),
    weather: {
      summary: String(summary || ""),
      morning: String(morning || ""),
      afternoon: String(afternoon || ""),
      surface: green || "",
      note: difficulty
        ? `Venue scoring ${difficulty} · expected ${climate.temp} / ${climate.wind} wind / ${climate.turf} turf`
        : "",
    },
  };
}

async function main() {
  const t0 = Date.now();

  const cksArgs = [join(__dirname, "build-course-key-stats.mjs")];
  if (TOUR_ARG === "euro") {
    cksArgs.push("--tour=euro");
    if (EURO_SLOT === "b") cksArgs.push("--slot=b");
  }
  const cks = spawnSync(process.execPath, cksArgs, {
    cwd: WEB,
    stdio: "inherit",
  });
  if (cks.status !== 0) {
    console.warn("[app-precompute] WARN: course-key-stats build failed — continuing with prior file if any");
  }

  const proj =
    TOUR_ARG === "euro"
      ? readJson(join(WEB, EURO_SLOT === "b" ? "projections-euro-b.json" : "projections-euro.json")) ||
        readJson(join(WEB, "projections-euro.json")) ||
        readJson(join(WEB, "projections.json")) ||
        {}
      : readJson(join(WEB, "projections-pga.json")) || readJson(join(WEB, "projections.json")) || {};
  const cksPayload = readJson(join(WEB, "data", CKS_OUT_NAME)) || {};
  const approach =
    readJson(join(WEB, "approach_skill_ytd.json")) ||
    readJson(join(WEB, "approach_skill_l12.json")) ||
    { players: [] };
  const factsJson = readJson(join(WEB, "data", "betsperts_course_facts.json")) || {};
  const vizJson = readJson(join(WEB, "data", "betsperts_betting_viz.json")) || {};
  const ouJson = readJson(join(WEB, "data", "betsperts_rh_ou_stats.json")) || {};
  const holeLive = readJson(join(WEB, "data", "live_hole_props.json"));
  const holeDk = readJson(join(WEB, "data", "dk_hole_props.json"));
  const parlay = readJson(join(WEB, "data", "parlay_correlations.json")) || {};

  const venue = String(proj.course_used || proj.meta?.course_used || cksPayload.venue || "").trim();
  const eventName = String(proj.event_name || proj.meta?.event_name || cksPayload.eventName || "").trim();
  const seasonYear = (() => {
    const ds = String(proj.meta?.datagolf_field_date_start || proj.datagolf_field_date_start || "").match(/^(\d{4})-/);
    if (ds) return parseInt(ds[1], 10);
    return new Date().getFullYear();
  })();

  const field = fieldPlayers(proj.players || []);
  const facts = venueFacts(factsJson.byKey || {}, venue);
  const courseTable =
    readJson(join(WEB, "course-table.json")) ||
    readJson(join(ROOT, "data", "course_table.json")) ||
    {};
  const courseRows = Array.isArray(courseTable.courses)
    ? courseTable.courses
    : Array.isArray(courseTable.rows)
      ? courseTable.rows
      : Array.isArray(courseTable)
        ? courseTable
        : [];
  const venueKeyNorm = normCourseNameKey(venue);
  const courseRow =
    courseRows.find((r) => normCourseNameKey(r.course || r.course_name || r.name || "") === venueKeyNorm) ||
    courseRows.find((r) => {
      const k = normCourseNameKey(r.course || r.course_name || r.name || "");
      return k && venueKeyNorm && (k.includes(venueKeyNorm) || venueKeyNorm.includes(k));
    }) ||
    null;
  const tourMeans = courseTable.means || {};
  const vizByDg = vizJson.playersByDg || {};
  const ouPlayers = ouJson.players || {};
  const approachByDg = Object.fromEntries(
    (approach.players || [])
      .map((p) => {
        const id = Math.round(num(p?.dg_id, NaN));
        return Number.isFinite(id) ? [String(id), p] : null;
      })
      .filter(Boolean),
  );
  const sgImpact = fieldSgImpact(proj.players || []);
  const approachLeaders = approachBinLeaders(proj.players || [], approach);
  const cksCurrent = cksPayload.current || null;
  const chips = bakeChips(facts);

  // Small, paint-ready sidecars only — never field-*.json (17MB+) on boot.
  const prefetch = [
    `data/${PRECOMPUTE_OUT_NAME}`,
    `data/${CKS_OUT_NAME}`,
    "data/betsperts_rh_ou_stats.json",
    "data/player_headshots.json",
    "data/parlay_correlations.json",
    "live-in-play.json",
    "live-in-play-pga.json",
    "course-table.json",
    "approach_skill_ytd.json",
  ];

  const manifest = readJson(join(WEB, "player-history", "courses-manifest.json")) || { courses: [] };
  const venueKey = normCourseNameKey(venue);
  const parts = venue.includes(" · ") || venue.includes(";") ? venue.split(/\s*[·;]\s*/) : [venue];
  const courseKeys = new Set([venueKey, ...parts.map((p) => normCourseNameKey(p)).filter(Boolean)].filter(Boolean));
  for (const k of [...courseKeys]) {
    const tokens = String(k).split(/\s+/).filter(Boolean);
    for (let i = tokens.length - 1; i >= 2; i--) courseKeys.add(tokens.slice(0, i).join(" "));
  }
  for (const c of manifest.courses || []) {
    const ck = normCourseNameKey(c.course_key || "");
    if (!ck) continue;
    if ([...courseKeys].some((k) => k.includes(ck) || ck.includes(k))) {
      if (c.file) prefetch.push(`player-history/by-course/${c.file}`);
    }
  }

  const fitLists = bakeFitLists(cksCurrent?.fits || []);
  const research = await bakeResearch(field, facts, vizByDg, ouPlayers, proj);
  // Prefer freshly built lead-in JSON when present (npm run build:lead-in [--tour=euro]).
  const leadIn = readJson(
    join(WEB, "data", TOUR_ARG === "euro" ? "lead_in_correlation-euro.json" : "lead_in_correlation.json"),
  );
  const leadTop = leadIn?.topSkill
    ? { key: leadIn.topSkill.key, label: `Lead-in ${leadIn.topSkill.label}`, r: leadIn.topSkill.cum }
    : null;
  const dashboard = bakeDashboard(field, facts, vizByDg, {
    topMetric: leadTop || cksCurrent?.metrics?.[0] || null,
    snapshots: research?.snapshots || {},
    leadIn: leadIn
      ? {
          target: leadIn.target,
          params: leadIn.params,
          skills: leadIn.skills,
          cumulative: leadIn.cumulative,
          ranked: leadIn.ranked,
          topSkill: leadIn.topSkill,
          byCourse: leadIn.byCourse,
          note: leadIn.note,
          editions: leadIn.editions,
        }
      : null,
  });
  const payload = {
    generatedAt: new Date().toISOString(),
    tour: TOUR_ARG,
    eventName,
    venue,
    venueKey,
    seasonYear,
    displayRound: proj.display_round ?? proj.meta?.display_round ?? null,
    weatherBaked: Boolean(
      proj.meta?.forecast_weather_updated_at ||
        proj.forecast_weather_updated_at ||
        (proj.players || []).some((p) => p.dg_auto_weather),
    ),
    prefetch: [...new Set(prefetch)],
    courseKeyStats: cksCurrent,
    courseBreakdown: {
      chips,
      need: bakeNeed(sgImpact, facts, courseRow, tourMeans),
      problems: bakeProblems(facts, courseRow, tourMeans),
      correlate: bakeCorrelate(
        cksCurrent?.metrics || [],
        field,
        vizByDg,
        ouPlayers,
        approachByDg,
        cksPayload?.tourBaselines || null,
      ),
      approachLeaders: approachLeaders.map((b) => ({ window: b.label, leaders: b.leaders })),
      fits: fitLists.fits,
      struggles: fitLists.struggles,
      sgImpact,
      nField: field.length,
    },
    desk: {
      holeBoard: bakeHoleBoard(field, holeLive, holeDk),
      roundStacks: bakeRoundStacks(parlay),
      rhScreener: bakeRhScreener(field, facts, vizByDg),
      fieldForm: bakeFieldForm(field, ouPlayers, vizByDg),
    },
    dashboard,
    research,
  };

  const outWeb = join(WEB, "data", PRECOMPUTE_OUT_NAME);
  const outRoot = join(ROOT, "data", PRECOMPUTE_OUT_NAME);
  writeJson(outWeb, payload);
  try {
    writeJson(outRoot, payload);
  } catch {
    /* optional */
  }

  const sizeMb = (Buffer.byteLength(JSON.stringify(payload)) / 1e6).toFixed(2);
  console.log(
    `[app-precompute] tour=${TOUR_ARG} ${eventName || "—"} @ ${venue || "—"} ` +
      `prefetch=${payload.prefetch.length} cks=${payload.courseKeyStats?.metrics?.length || 0} ` +
      `hole=${payload.desk.holeBoard.rows.length} stacks=${payload.desk.roundStacks.length} ` +
      `rh=${payload.desk.rhScreener.bySplit.green.length} form=${payload.desk.fieldForm.length} ` +
      `${sizeMb}MB in ${Date.now() - t0}ms → data/${PRECOMPUTE_OUT_NAME}`,
  );
}

main().catch((err) => {
  console.error("[app-precompute] fatal", err);
  process.exit(1);
});
