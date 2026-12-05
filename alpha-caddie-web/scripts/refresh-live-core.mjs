#!/usr/bin/env node
/**
 * Lean live publish — what push:live actually needs:
 *   1) projections.json (field, μ, display round)
 *   2) sportsbook odds in projections + paper-book-lines.json
 *   3) prior-round / live tab data (live-in-play, Trends shards, projection tracker CSV, PGA shot values)
 *
 * Full depth (weather archive, hole props, ROI backtests, full history rebuild):
 *   npm run refresh:live:full
 */
import { existsSync, mkdirSync, readFileSync } from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { spawnSync } from "child_process";
import { dkOuScrapeEnv, liveProjectionPipelineEnv, requireDkOuEnv } from "./projection-pipeline-env.mjs";
import { resolveOuIncrementalSinceIso } from "./tracker-incremental.mjs";
import {
  euroLiveInPlayFilename,
  euroProjectionsFilename,
  liveInPlayFilename,
  liveProjectionToursFromEnv,
  projectionsFilename,
} from "./golf-tours.mjs";
import { robustMirrorPairs } from "./robust-copy-file.mjs";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const WEB_ROOT = path.resolve(__dirname, "..");
const REPO_ROOT = path.resolve(WEB_ROOT, "..");

function envTruthy(name, defaultVal) {
  const raw = process.env[name];
  if (raw === undefined || String(raw).trim() === "") return defaultVal;
  const s = String(raw).trim().toLowerCase();
  return s === "1" || s === "true" || s === "yes";
}

function buildBaseEnv() {
  const pipeline = liveProjectionPipelineEnv();
  const e = {
    ...process.env,
    ...pipeline,
    ...dkOuScrapeEnv(),
    ...requireDkOuEnv(),
    GOLF_MODEL_DIR: process.env.GOLF_MODEL_DIR?.trim() || REPO_ROOT,
    GOLF_SKIP_HISTORY_ON_FETCH_DG: "1",
    GOLF_SKIP_OUTRIGHT_BAKE_ON_FETCH_DG: "1",
    GOLF_SKIP_SPORTSBOOK_OUTRIGHT_SCRAPE: "1",
    GOLF_DEFER_DK_ROUND_AUDIT_UNTIL_REPAIR: "1",
    GOLF_SKIP_ROUND_PROJECTION_VS_ACTUAL_XLSX: "1",
    GOLF_SKIP_MARKET_BOOK_CALIBRATION: "1",
    GOLF_SKIP_PAPER_BOOK_BAKE: "0",
  };
  for (const key of Object.keys(pipeline)) {
    if (process.env[key] !== undefined && String(process.env[key]).trim() !== "") {
      e[key] = process.env[key];
    }
  }
  delete e.GOLF_HISTORICAL_ROUNDS_FULL_HISTORY;
  return e;
}

/**
 * @param {string} rel
 * @param {string} label
 * @param {Record<string, string>} [extraEnv]
 * @param {{ optional?: boolean, args?: string[] }} [opts]
 */
function run(rel, label, extraEnv = {}, opts = {}) {
  const optional = !!opts.optional;
  const script = path.join(WEB_ROOT, "scripts", rel);
  const args = Array.isArray(opts.args) ? opts.args : [];
  console.log(`\n[refresh:live] ${label}…\n`);
  const t0 = Date.now();
  const r = spawnSync(process.execPath, [script, ...args], {
    cwd: WEB_ROOT,
    stdio: "inherit",
    env: { ...buildBaseEnv(), ...extraEnv },
  });
  const elapsed = ((Date.now() - t0) / 1000).toFixed(1);
  const code = r.status;
  if (code !== 0) {
    if (optional) {
      console.warn(`[refresh:live] WARN: ${label} failed (exit ${code}) after ${elapsed}s — continuing.`);
      return false;
    }
    console.error(`[refresh:live] ${label} failed (exit ${code}) after ${elapsed}s`);
    process.exit(code || 1);
  }
  console.log(`[refresh:live] ${label} — ${elapsed}s`);
  return true;
}

async function mirrorPublishArtifacts() {
  const destDir = path.join(REPO_ROOT, "website", "public", "data");
  mkdirSync(destDir, { recursive: true });
  const pairs = [
    [path.join(WEB_ROOT, "live-in-play.json"), path.join(destDir, "live-in-play.json")],
    [path.join(WEB_ROOT, "projections.json"), path.join(destDir, "projections.json")],
    [path.join(WEB_ROOT, "live-in-play-pga.json"), path.join(destDir, "live-in-play-pga.json")],
    [path.join(WEB_ROOT, "projections-pga.json"), path.join(destDir, "projections-pga.json")],
    [path.join(WEB_ROOT, "live-in-play-euro.json"), path.join(destDir, "live-in-play-euro.json")],
    [path.join(WEB_ROOT, "projections-euro.json"), path.join(destDir, "projections-euro.json")],
    [path.join(WEB_ROOT, "live-in-play-euro-b.json"), path.join(destDir, "live-in-play-euro-b.json")],
    [path.join(WEB_ROOT, "projections-euro-b.json"), path.join(destDir, "projections-euro-b.json")],
    [path.join(WEB_ROOT, "data", "euro-events.json"), path.join(destDir, "euro-events.json")],
    [path.join(WEB_ROOT, "course-table.json"), path.join(destDir, "course-table.json")],
    [path.join(WEB_ROOT, "approach_skill_ytd.json"), path.join(destDir, "approach_skill_ytd.json")],
    [
      path.join(WEB_ROOT, "data", "course_key_stats.json"),
      path.join(destDir, "course_key_stats.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "course_key_stats-euro.json"),
      path.join(destDir, "course_key_stats-euro.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "course_key_stats-euro-b.json"),
      path.join(destDir, "course_key_stats-euro-b.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "app_week_precompute.json"),
      path.join(destDir, "app_week_precompute.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "app_week_precompute-euro.json"),
      path.join(destDir, "app_week_precompute-euro.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "app_week_precompute-euro-b.json"),
      path.join(destDir, "app_week_precompute-euro-b.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "player_trends_slim.json"),
      path.join(destDir, "player_trends_slim.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "player_trends_slim-euro.json"),
      path.join(destDir, "player_trends_slim-euro.json"),
    ],
    [
      path.join(WEB_ROOT, "data", "player_trends_slim-euro-b.json"),
      path.join(destDir, "player_trends_slim-euro-b.json"),
    ],
    [
      path.join(WEB_ROOT, "paper-book", "paper-book-lines.json"),
      path.join(REPO_ROOT, "website", "public", "paper-book", "paper-book-lines.json"),
    ],
    [path.join(WEB_ROOT, "data", "live-shots.json"), path.join(destDir, "live-shots.json")],
  ];
  console.log("\n[refresh:live] Mirroring publish artifacts …\n");
  // Soft: OneDrive/editor locks on website/public must never abort push:live.
  // Source of truth already lives under alpha-caddie-web/; PowerShell retries the mirror next.
  const { failed } = await robustMirrorPairs(pairs, {
    soft: true,
    attempts: 12,
    log: (msg) => console.log(`[refresh:live]   ${msg}`),
  });
  if (failed) {
    console.warn(
      `[refresh:live] WARN: ${failed} website mirror(s) stayed locked — publish continues with alpha-caddie-web sources.`,
    );
  }
}

const liveWeekSoft = envTruthy("GOLF_LIVE_WEEK_SOFT", true);
const softOpt = liveWeekSoft ? { optional: true } : {};
const ouInc = resolveOuIncrementalSinceIso({ overlapDays: 2, fallbackDays: 14 });
const rebuildPriorVsActual = envTruthy("GOLF_REBUILD_PRIOR_BACKTEST_PROJECTIONS", false);
const tours = liveProjectionToursFromEnv();
const singleTour = tours.length === 1 ? tours[0] : "";

/** Point shared tab steps at this tour's files. PGA keeps the legacy projections.json alias. */
function tourArtifactEnv() {
  if (!singleTour) return {};
  if (singleTour === "pga") {
    return {
      GOLF_DATAGOLF_TOUR: "pga",
      GOLF_TOUR: "pga",
      GOLF_PROJECTIONS_FILE: "projections.json",
      GOLF_LIVE_IN_PLAY_FILE: "live-in-play.json",
    };
  }
  return {
    GOLF_DATAGOLF_TOUR: singleTour,
    GOLF_TOUR: singleTour,
    GOLF_PROJECTIONS_FILE: projectionsFilename(singleTour),
    GOLF_LIVE_IN_PLAY_FILE: liveInPlayFilename(singleTour),
  };
}

console.log(
  "\n[refresh:live] Core live publish: projections + book odds + prior-round tab data.\n" +
    `  Tours: ${tours.join(", ")}\n` +
    "  (Full pipeline: npm run refresh:live:full)\n",
);

// DP World seasons back to 2017, then the recent merge for the tours in this run.
if (!envTruthy("GOLF_REFRESH_LIVE_SKIP_POST_CSV_MERGE", false) && tours.includes("euro")) {
  run(
    "ensure-dp-world-history.mjs",
    "DP World historical rounds from 2017 (missing seasons only)",
  );
}
if (!envTruthy("GOLF_REFRESH_LIVE_SKIP_POST_CSV_MERGE", false)) {
  const years = String(process.env.GOLF_HISTORICAL_ROUNDS_RECENT_FETCH_YEARS || "2").trim();
  const historyTours = singleTour || "";
  run(
    "merge-recent-historical-rounds.mjs",
    `Recent rounds into historical_rounds_all.csv (last ${years} calendar years; ${historyTours || "pga,liv,euro"}; older rows kept)`,
    {
      GOLF_HISTORICAL_ROUNDS_RECENT_FETCH_YEARS: years,
      ...(historyTours ? { GOLF_HISTORICAL_ROUNDS_TOURS: historyTours } : {}),
    },
  );
}

// —— Per-tour projections ——
for (const tour of tours) {
  run(
    "refresh-live-tour.mjs",
    `Live projections (${tour})`,
    { GOLF_DATAGOLF_TOUR: tour, GOLF_TOUR: tour },
    // Euro stays soft; PGA is hard so weather/coords failures abort the 9pm publish.
    // Local OneDrive locks: set GOLF_LIVE_WEEK_SOFT=1 to soften PGA too.
    tour === "euro" || (tour !== "pga" && liveWeekSoft) || (tour === "pga" && envTruthy("GOLF_LIVE_WEEK_SOFT_PGA", false))
      ? softOpt
      : {},
  );
}

// Concurrent DP World: discover slot B (distinct in-play or same-week schedule) and publish it.
if (tours.includes("euro") && !envTruthy("GOLF_SKIP_EURO_CONCURRENT_SLOT_B", false)) {
  run("discover-euro-concurrent-events.mjs", "Discover concurrent DP World events", {}, softOpt);
  const euroEventsPath = path.join(WEB_ROOT, "data", "euro-events.json");
  let slotB = null;
  try {
    if (existsSync(euroEventsPath)) {
      const catalog = JSON.parse(readFileSync(euroEventsPath, "utf8"));
      slotB = (catalog.events || []).find((e) => e && e.slot === "b" && e.available);
    }
  } catch (e) {
    console.warn("[refresh:live] WARN: could not read euro-events.json:", e.message || e);
  }
  if (slotB) {
    const src = String(slotB.source || "").toLowerCase();
    const inplay = src.includes("in-play") || src.includes("inplay");
    console.log(
      `\n[refresh:live] DP World slot B: "${slotB.name}" (source=${slotB.source}) → ${euroProjectionsFilename("b")}\n`,
    );
    run(
      "refresh-live-tour.mjs",
      `Live projections (euro slot B: ${slotB.short_name || slotB.name})`,
      {
        GOLF_DATAGOLF_TOUR: "euro",
        GOLF_TOUR: "euro",
        GOLF_PROJECTIONS_FILE: euroProjectionsFilename("b"),
        GOLF_LIVE_IN_PLAY_FILE: euroLiveInPlayFilename("b"),
        GOLF_EURO_FIELD_SOURCE: inplay ? "inplay" : "field",
        GOLF_SKIP_GET_SCHEDULE_FIELD_ANCHOR: inplay ? "1" : "0",
        // DG euro outrights/pret follow field-updates (slot A); don't overwrite slot B.
        GOLF_SKIP_DG_OUTRIGHTS: inplay ? "1" : process.env.GOLF_SKIP_DG_OUTRIGHTS || "0",
        GOLF_SKIP_PAPER_BOOK_BAKE: "1",
      },
      softOpt,
    );
    run("discover-euro-concurrent-events.mjs", "Refresh euro-events.json after slot B", {}, softOpt);
  } else {
    console.log("\n[refresh:live] No available DP World slot B event this week.\n");
  }
}

// Absolute weather gate for the primary projections.json (never soft).
run("bake-weather-into-projections.mjs", "Open-Meteo weather publish gate (required)", {
  ...tourArtifactEnv(),
  GOLF_ALLOW_MISSING_WEATHER_COORDS: process.env.GOLF_ALLOW_MISSING_WEATHER_COORDS || "0",
});

// —— Tab data: projection tracker O/U CSV ——
if (!envTruthy("GOLF_SKIP_ROUND_PROJECTION_VS_ACTUAL", false)) {
  run(
    "export-round-projection-vs-actual-csv.mjs",
    rebuildPriorVsActual
      ? "Projection tracker O/U CSV (full prior rebuild + current week)"
      : `Projection tracker O/U CSV (incremental since ${ouInc.sinceIso})`,
    {
      ...tourArtifactEnv(),
      GOLF_REBUILD_PRIOR_BACKTEST_PROJECTIONS: rebuildPriorVsActual ? "1" : "0",
      GOLF_OU_BACKTEST_SINCE: rebuildPriorVsActual ? "" : ouInc.sinceIso,
    },
    softOpt,
  );
  run(
    "promote-round-projection-vs-actual-csv.mjs",
    "Promote round_projection_vs_actual.csv",
    {},
    softOpt,
  );
  run("grade-paper-book-history.mjs", "Grade paper book open bets (paper-book-history.json)", {}, softOpt);
}

// —— Tab data: Historical Trends prior-round shards (field only, not full rebuild) ——
if (!envTruthy("GOLF_REFRESH_LIVE_SKIP_HISTORY_SHARDS", false)) {
  run("sync-field-history-from-csv.mjs", "CSV → field player-history shards", tourArtifactEnv(), softOpt);
  run("patch-current-event-history-shards.mjs", "Patch live rows into field history shards", tourArtifactEnv(), softOpt);
  run("rebuild-field-season-bundle.mjs", "Rebuild field-{year}.json for Trends", tourArtifactEnv(), softOpt);
  run("build-ou-season-avgs.mjs", "Slim season avgs for Round projections Average column", tourArtifactEnv(), softOpt);
  run("build-player-trends-slim.mjs", "Slim Player Trends (PGA)", {}, { ...softOpt, args: ["--tour=pga"] });
  run("build-player-trends-slim.mjs", "Slim Player Trends (DP World A)", {}, { ...softOpt, args: ["--tour=euro"] });
  run("build-player-trends-slim.mjs", "Slim Player Trends (DP World B)", {}, { ...softOpt, args: ["--tour=euro", "--slot=b"] });
}

run(
  "validate-projections-for-publish.mjs",
  "Validate projections before publish",
  liveWeekSoft
    ? { ...tourArtifactEnv(), GOLF_LIVE_VALIDATE_SOFT: "1", GOLF_SKIP_DK_OU_VALIDATE: "1" }
    : tourArtifactEnv(),
  softOpt,
);

// Betsperts Rabbit Hole player + course DB (data/betsperts). Soft: never block 9pm publish.
// Uses alpha-caddie-web/betsperts.local.json sessionKey when present for gated hole/RH pulls.
if (!envTruthy("GOLF_SKIP_BETSPERTS", false)) {
  run(
    "fetch-betsperts-db.mjs",
    "Betsperts player + course DB (force refresh → data/betsperts; all-time course history + metrics)",
    {
      GOLF_BETSPERTS_FORCE: "1",
      GOLF_BETSPERTS_WITH_AUTH: "1",
      // Matrix runs as its own step below (once) so 9pm doesn't pull it twice.
      GOLF_SKIP_BETSPERTS_RH_MATRIX: "1",
    },
    softOpt,
  );
} else {
  console.log("[refresh:live] Skipping Betsperts pull (GOLF_SKIP_BETSPERTS=1).\n");
}

run(
  "build-betsperts-course-context.mjs",
  "Betsperts course facts/metrics index → betsperts_course_facts.json + course_event_context grass",
  {},
  softOpt,
);

run(
  "overlay-course-table-betsperts.mjs",
  "Prefer Betsperts facts/metrics as primary course-table (CSV fallback)",
  {},
  softOpt,
);

// Full RH matrix before betting-viz so player form windows bake into the sidecar.
if (!envTruthy("GOLF_SKIP_BETSPERTS", false) && !envTruthy("GOLF_SKIP_BETSPERTS_RH_MATRIX", false)) {
  run(
    "fetch-betsperts-rh-matrix.mjs",
    "Rabbit Hole matrix: all views × Average/Total × all seasons + rolling rounds (all players)",
    {},
    softOpt,
  );
}

if (!envTruthy("GOLF_SKIP_BETSPERTS", false) && !envTruthy("GOLF_SKIP_BETSPERTS_RH_FILTERS", false)) {
  run(
    "fetch-betsperts-rh-filters.mjs",
    "Rabbit Hole Filter-by-Conditions catalog + slices (all views × Avg/Tot × all+L50)",
    {},
    softOpt,
  );
}

run(
  "build-betsperts-sg.mjs",
  "Betsperts SG → data/betsperts_sg_by_dg.json + overlay projections sg_* (primary pillars)",
  {},
  softOpt,
);

run(
  "build-betsperts-rh-ou-stats.mjs",
  "Rabbit Hole OU market stats (SG/BoB/DrAcc/GIR/Bogey) → data/betsperts_rh_ou_stats.json",
  {},
  softOpt,
);

run(
  "build-betsperts-betting-viz.mjs",
  "Betsperts betting visuals sidecar → data/betsperts_betting_viz.json (after RH matrix)",
  {},
  softOpt,
);

run(
  "overlay-projections-betsperts-trad.mjs",
  "Prefer Betsperts RH traditional stats + form windows on projections players",
  {},
  softOpt,
);

run("build-player-headshots.mjs", "PGA/Betsperts player headshot map → data/player_headshots.json", {}, softOpt);

run(
  "build-app-precompute.mjs",
  "App week precompute (CKS + prefetch manifest + breakdown) → data/app_week_precompute.json",
  {},
  softOpt,
);
if (tours.includes("euro")) {
  run(
    "build-app-precompute.mjs",
    "App week precompute (euro) → data/app_week_precompute-euro.json",
    {
      GOLF_DATAGOLF_TOUR: "euro",
      GOLF_TOUR: "euro",
      GOLF_PROJECTIONS_FILE: euroProjectionsFilename("a"),
      GOLF_LIVE_IN_PLAY_FILE: euroLiveInPlayFilename("a"),
    },
    { ...softOpt, args: ["--tour=euro"] },
  );
  if (existsSync(path.join(WEB_ROOT, euroProjectionsFilename("b")))) {
    run(
      "build-app-precompute.mjs",
      "App week precompute (euro slot B) → data/app_week_precompute-euro-b.json",
      {
        GOLF_DATAGOLF_TOUR: "euro",
        GOLF_TOUR: "euro",
        GOLF_PROJECTIONS_FILE: euroProjectionsFilename("b"),
        GOLF_LIVE_IN_PLAY_FILE: euroLiveInPlayFilename("b"),
      },
      { ...softOpt, args: ["--tour=euro", "--slot=b"] },
    );
  }
}


if (tours.includes("pga") && !envTruthy("GOLF_SKIP_LIVE_SHOTS", false)) {
  run(
    "fetch-live-shots.mjs",
    "PGA shot-by-shot values → data/live-shots.json (Live Stats most/least valuable)",
    {},
    softOpt,
  );
} else if (!tours.includes("pga")) {
  console.log("\n[refresh:live] Skipping live shots (this publish is not PGA).\n");
}

await mirrorPublishArtifacts();

console.log("\n[refresh:live] Done — projections, sportsbook odds, and prior-round tab data updated.");
console.log("[refresh:live] Publish: npm run push:live (or git push if already committed)\n");
