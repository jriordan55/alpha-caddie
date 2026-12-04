/**
 * Tour-scoped course profiles for the Course tab.
 * PGA rounds are only compared with PGA courses. DP World (euro) rounds
 * are only compared with DP World courses. LIV is kept out of both.
 *
 *   bun scripts/build-course-tour-profiles.mjs
 */
import fs from "fs";
import path from "path";
import { createReadStream } from "fs";
import { parse } from "csv-parse";
import { fileURLToPath } from "url";
import { formatCourseLabelForDisplay, normCourseNameKey } from "./course-name-key.mjs";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const WEB = path.resolve(__dirname, "..");
const ROOT = path.resolve(WEB, "..");
const CSV = path.join(ROOT, "data", "historical_rounds_all.csv");
const OUT = path.join(WEB, "data", "course-tour-profiles.json");

const TOURS = ["pga", "euro"];
const MIN_COURSE_ROUNDS = 24;
const MIN_TOUR_MEAN_ROUNDS = 80;
const MIN_PROX_N = 30;
const MIN_DNA_EVENTS = 20;
const MIN_DNA_COURSES = 8;

function num(v) {
  if (v == null || v === "") return NaN;
  const n = Number(v);
  return Number.isFinite(n) ? n : NaN;
}

function mean(xs) {
  const v = (xs || []).filter((x) => Number.isFinite(x));
  if (!v.length) return null;
  return v.reduce((a, b) => a + b, 0) / v.length;
}

function sd(xs) {
  const v = (xs || []).filter((x) => Number.isFinite(x));
  if (v.length < 12) return null;
  const m = v.reduce((a, b) => a + b, 0) / v.length;
  let ss = 0;
  for (const x of v) ss += (x - m) ** 2;
  return Math.sqrt(ss / v.length);
}

function roundTo(v, d) {
  if (!Number.isFinite(v)) return null;
  const p = 10 ** d;
  return Math.round(v * p) / p;
}

function pctRate(v) {
  if (!Number.isFinite(v) || v <= 0) return NaN;
  if (v <= 1) return v * 100;
  if (v <= 100) return v;
  return NaN;
}

function parseFinish(fin) {
  const m = String(fin || "").match(/(\d+)/);
  if (!m) return NaN;
  return Number(m[1]);
}

function pearson(xs, ys) {
  const n = xs.length;
  if (n < 12 || n !== ys.length) return NaN;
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
  const cov = sxy - (sx * sy) / n;
  const vx = sxx - (sx * sx) / n;
  const vy = syy - (sy * sy) / n;
  if (vx <= 1e-9 || vy <= 1e-9) return NaN;
  return cov / Math.sqrt(vx * vy);
}

function emptyBucket() {
  return {
    name: "",
    scores: [],
    stp: [],
    dist: [],
    acc: [],
    gir: [],
    fw: [],
    rgh: [],
    swings: new Map(),
    events: new Map(),
  };
}

function daySwing(swings) {
  const deltas = [];
  for (const list of swings.values()) {
    list.sort((a, b) => a.rn - b.rn);
    for (let i = 1; i < list.length; i++) {
      if (list[i].rn !== list[i - 1].rn + 1) continue;
      deltas.push(Math.abs(list[i].s - list[i - 1].s));
    }
  }
  if (deltas.length < 8) return null;
  return mean(deltas);
}

function dnaR(events) {
  const out = { ott: null, app: null, arg: null, putt: null };
  const skills = [
    ["ott", "sg_ott"],
    ["app", "sg_app"],
    ["arg", "sg_arg"],
    ["putt", "sg_putt"],
  ];
  for (const [short, key] of skills) {
    const xs = [];
    const ys = [];
    for (const ev of events.values()) {
      const n = ev.n[key] || 0;
      if (n < 1 || !Number.isFinite(ev.finish)) continue;
      xs.push(ev.sum[key] / n);
      ys.push(-ev.finish);
    }
    if (xs.length < MIN_DNA_EVENTS) continue;
    const r = pearson(xs, ys);
    if (Number.isFinite(r)) out[short] = r;
  }
  return out;
}

function summarize(bucket) {
  const swing = daySwing(bucket.swings);
  return {
    nRounds: bucket.scores.length,
    scoreToPar: roundTo(mean(bucket.stp), 2),
    scoreSd: roundTo(sd(bucket.scores), 2),
    daySwing: roundTo(swing, 2),
    driving: roundTo(mean(bucket.dist), 1),
    fairwayPct: roundTo(mean(bucket.acc), 1),
    girPct: roundTo(mean(bucket.gir), 1),
    proxFw: roundTo(mean(bucket.fw), 1),
    proxRgh: roundTo(mean(bucket.rgh), 1),
    nProxFw: bucket.fw.length,
    nProxRgh: bucket.rgh.length,
    dna: dnaR(bucket.events),
  };
}

function pushFinite(arr, v) {
  if (Number.isFinite(v)) arr.push(v);
}

async function main() {
  if (!fs.existsSync(CSV)) {
    console.error("[course-tour-profiles] missing", CSV);
    process.exit(1);
  }
  /** @type {Map<string, ReturnType<emptyBucket>>} */
  const buckets = new Map();
  let rows = 0;
  let kept = 0;
  const parser = createReadStream(CSV).pipe(
    parse({
      columns: true,
      relax_quotes: true,
      relax_column_count: true,
      skip_records_with_error: true,
    }),
  );

  for await (const row of parser) {
    rows += 1;
    const tour = String(row.tour || "").trim().toLowerCase();
    if (!TOURS.includes(tour)) continue;
    const score = num(row.round_score);
    if (!Number.isFinite(score) || score < 55 || score > 100) continue;
    const courseRaw = String(row.course_name || "").trim();
    const ck = normCourseNameKey(courseRaw);
    if (!ck) continue;
    const id = `${tour}|${ck}`;
    let b = buckets.get(id);
    if (!b) {
      b = emptyBucket();
      buckets.set(id, b);
    }
    if (!b.name) b.name = formatCourseLabelForDisplay(courseRaw) || courseRaw;
    kept += 1;
    b.scores.push(score);
    const par = num(row.course_par);
    if (Number.isFinite(par) && par >= 68 && par <= 76) b.stp.push(score - par);

    const dist = num(row.driving_dist);
    if (dist >= 240 && dist <= 380) b.dist.push(dist);
    const acc = pctRate(num(row.driving_acc));
    if (acc >= 20 && acc <= 95) b.acc.push(acc);
    const gir = pctRate(num(row.gir));
    if (gir >= 20 && gir <= 95) b.gir.push(gir);
    const fw = num(row.prox_fw);
    if (fw >= 8 && fw <= 80) b.fw.push(fw);
    const rgh = num(row.prox_rgh);
    if (rgh >= 8 && rgh <= 90) b.rgh.push(rgh);

    const dg = Math.round(num(row.dg_id));
    const year = Math.round(num(row.year));
    const rn = Math.round(num(row.round_num));
    const evName = String(row.event_name || "").trim().toLowerCase();
    if (Number.isFinite(dg) && Number.isFinite(rn)) {
      const swingKey = `${dg}|${evName}|${year}`;
      if (!b.swings.has(swingKey)) b.swings.set(swingKey, []);
      b.swings.get(swingKey).push({ rn, s: score });
    }

    const finish = parseFinish(row.fin_text);
    const sg = {
      sg_ott: num(row.sg_ott),
      sg_app: num(row.sg_app),
      sg_arg: num(row.sg_arg),
      sg_putt: num(row.sg_putt),
    };
    const anySg = Object.values(sg).some((v) => Number.isFinite(v) && Math.abs(v) > 0.001);
    if (anySg && Number.isFinite(dg) && Number.isFinite(finish)) {
      const evKey = `${dg}|${evName}|${year}`;
      let ev = b.events.get(evKey);
      if (!ev) {
        ev = {
          finish,
          n: { sg_ott: 0, sg_app: 0, sg_arg: 0, sg_putt: 0 },
          sum: { sg_ott: 0, sg_app: 0, sg_arg: 0, sg_putt: 0 },
        };
        b.events.set(evKey, ev);
      }
      if (Number.isFinite(finish)) ev.finish = finish;
      for (const key of Object.keys(sg)) {
        if (!Number.isFinite(sg[key]) || Math.abs(sg[key]) <= 0.001) continue;
        ev.n[key] += 1;
        ev.sum[key] += sg[key];
      }
    }
  }

  const courses = {};
  const tourAcc = {
    pga: emptyTourAcc(),
    euro: emptyTourAcc(),
  };

  for (const [id, bucket] of buckets) {
    const [tour, ck] = id.split("|");
    const summary = summarize(bucket);
    bucket.swings.clear();
    bucket.events.clear();
    if (summary.nRounds < MIN_COURSE_ROUNDS) continue;
    if (!courses[ck]) {
      courses[ck] = { name: bucket.name, primaryTour: tour, tours: [], byTour: {} };
    }
    const rec = courses[ck];
    if (bucket.name && bucket.name.length > (rec.name || "").length) rec.name = bucket.name;
    if (!rec.tours.includes(tour)) rec.tours.push(tour);
    const { dna, ...publicStats } = summary;
    rec.byTour[tour] = publicStats;
    const prevN = rec.byTour[rec.primaryTour]?.nRounds || 0;
    if (summary.nRounds >= prevN) rec.primaryTour = tour;

    if (summary.nRounds < MIN_TOUR_MEAN_ROUNDS) continue;
    const acc = tourAcc[tour];
    acc.nCourses += 1;
    acc.nRounds += summary.nRounds;
    pushFinite(acc.scoreToPar, summary.scoreToPar);
    pushFinite(acc.scoreSd, summary.scoreSd);
    pushFinite(acc.daySwing, summary.daySwing);
    pushFinite(acc.driving, summary.driving);
    pushFinite(acc.fairwayPct, summary.fairwayPct);
    pushFinite(acc.girPct, summary.girPct);
    if (summary.nProxFw >= MIN_PROX_N) pushFinite(acc.proxFw, summary.proxFw);
    if (summary.nProxRgh >= MIN_PROX_N) pushFinite(acc.proxRgh, summary.proxRgh);
    for (const short of ["ott", "app", "arg", "putt"]) {
      if (Number.isFinite(dna[short])) acc.dna[short].push(dna[short]);
    }
  }

  const tours = {};
  for (const tour of TOURS) {
    const acc = tourAcc[tour];
    const dnaR = {};
    for (const short of ["ott", "app", "arg", "putt"]) {
      dnaR[short] = acc.dna[short].length >= MIN_DNA_COURSES ? roundTo(mean(acc.dna[short]), 3) : null;
    }
    tours[tour] = {
      label: tour === "euro" ? "DP World" : "PGA Tour",
      nCourses: acc.nCourses,
      nRounds: acc.nRounds,
      scoreToPar: roundTo(mean(acc.scoreToPar), 2),
      scoreSd: roundTo(mean(acc.scoreSd), 2),
      daySwing: roundTo(mean(acc.daySwing), 2),
      driving: roundTo(mean(acc.driving), 1),
      fairwayPct: roundTo(mean(acc.fairwayPct), 1),
      girPct: roundTo(mean(acc.girPct), 1),
      proxFw: roundTo(mean(acc.proxFw), 1),
      proxRgh: roundTo(mean(acc.proxRgh), 1),
      nProxCourses: acc.proxFw.length,
      dnaR,
      dnaCourses: {
        ott: acc.dna.ott.length,
        app: acc.dna.app.length,
        arg: acc.dna.arg.length,
        putt: acc.dna.putt.length,
      },
    };
  }

  const payload = {
    generatedAt: new Date().toISOString(),
    source: "data/historical_rounds_all.csv",
    note: "Each tour block is computed only from that tour's rounds. PGA and DP World are never pooled.",
    tours,
    courses,
  };
  fs.writeFileSync(OUT, JSON.stringify(payload));
  const gp = courses["gary player country club"];
  console.log(
    `[course-tour-profiles] rows=${rows.toLocaleString()} kept=${kept.toLocaleString()} courses=${Object.keys(courses).length}`,
  );
  console.log("[course-tour-profiles] PGA", JSON.stringify(tours.pga));
  console.log("[course-tour-profiles] DP World", JSON.stringify(tours.euro));
  console.log("[course-tour-profiles] Gary Player", JSON.stringify(gp || null));
  console.log("[course-tour-profiles] wrote", OUT);
}

function emptyTourAcc() {
  return {
    nCourses: 0,
    nRounds: 0,
    scoreToPar: [],
    scoreSd: [],
    daySwing: [],
    driving: [],
    fairwayPct: [],
    girPct: [],
    proxFw: [],
    proxRgh: [],
    dna: { ott: [], app: [], arg: [], putt: [] },
  };
}

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
