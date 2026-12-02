#!/usr/bin/env node
/**
 * Discover concurrent DP World (euro) events and write data/euro-events.json.
 *
 * DataGolf only returns one euro /field-updates feed at a time. When preds/in-play
 * points at a different live event (common on dual-event weeks), slot B uses that
 * in-play field. Same-week schedule rows without a live feed are listed as pending.
 *
 * Env:
 *   DATAGOLF_API_KEY / datagolf.local.json
 *   GOLF_EURO_EVENTS_OUT — override output path
 */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "fs";
import { dirname, join } from "path";
import { fileURLToPath } from "url";
import {
  euroLiveInPlayFilename,
  euroProjectionsFilename,
  euroWeekPrecomputeFilename,
  euroCourseKeyStatsFilename,
} from "./golf-tours.mjs";
import { eventsLikelySame, foldComparableTitle } from "./dg-events-align.mjs";

const __dirname = dirname(fileURLToPath(import.meta.url));
const WEB = join(__dirname, "..");

function loadApiKey() {
  const env = String(process.env.DATAGOLF_API_KEY || "").trim();
  if (env) return env;
  const p = join(WEB, "datagolf.local.json");
  if (!existsSync(p)) return "";
  try {
    const j = JSON.parse(readFileSync(p, "utf8"));
    return String(j.apiKey || j.key || "").trim();
  } catch {
    return "";
  }
}

async function fetchDg(path, params, key) {
  const u = new URL(`https://feeds.datagolf.com${path}`);
  for (const [k, v] of Object.entries(params)) u.searchParams.set(k, String(v));
  u.searchParams.set("key", key);
  u.searchParams.set("file_format", "json");
  const res = await fetch(u.toString(), { headers: { Accept: "application/json" } });
  if (!res.ok) throw new Error(`${path} HTTP ${res.status}`);
  return res.json();
}

function shortLabel(name) {
  const s = String(name || "").trim();
  if (!s) return "Event";
  return s
    .replace(/\s+in honour of Gary Player$/i, "")
    .replace(/\s+Championship$/i, " Champ.")
    .replace(/\s+Presented by.*$/i, "")
    .trim() || s;
}

function eventSlug(name, eventId) {
  const id = String(eventId || "").trim();
  if (id) return `e${id}`;
  return (
    foldComparableTitle(name)
      .replace(/[^a-z0-9]+/g, "-")
      .replace(/^-|-$/g, "")
      .slice(0, 48) || "event"
  );
}

function scheduleRows(raw) {
  const rows = raw?.schedule ?? raw?.events ?? raw?.data;
  return Array.isArray(rows) ? rows : [];
}

function startMs(row) {
  const d = Date.parse(String(row?.start_date || row?.date || "").trim());
  return Number.isFinite(d) ? d : NaN;
}

function sameWeek(aMs, bMs) {
  if (!Number.isFinite(aMs) || !Number.isFinite(bMs)) return false;
  return Math.abs(aMs - bMs) <= 4 * 86400000;
}

function readProjMeta(file) {
  const p = join(WEB, file);
  if (!existsSync(p)) return null;
  try {
    const j = JSON.parse(readFileSync(p, "utf8"));
    return {
      event_name: String(j.event_name || j?.meta?.event_name || "").trim(),
      course_used: String(j.course_used || j?.meta?.course_used || "").trim(),
      event_id: String(j.event_id || j.datagolf_event_id || j?.meta?.event_id || "").trim(),
      players: Array.isArray(j.players) ? j.players.length : 0,
      display_round: j.display_round ?? j?.meta?.display_round ?? null,
    };
  } catch {
    return null;
  }
}

function makeEvent({
  slot,
  name,
  course,
  eventId,
  startDate,
  source,
  available,
  reason,
}) {
  const slotNorm = slot === "b" ? "b" : "a";
  return {
    id: eventSlug(name, eventId),
    slot: slotNorm,
    name: String(name || "").trim(),
    short_name: shortLabel(name),
    course: String(course || "").trim(),
    event_id: eventId != null && String(eventId).trim() !== "" ? String(eventId).trim() : null,
    start_date: startDate || null,
    source,
    available: !!available,
    reason: reason || null,
    projections_file: euroProjectionsFilename(slotNorm),
    live_in_play_file: euroLiveInPlayFilename(slotNorm),
    week_precompute_file: `data/${euroWeekPrecomputeFilename(slotNorm)}`,
    course_key_stats_file: `data/${euroCourseKeyStatsFilename(slotNorm)}`,
  };
}

async function main() {
  const key = loadApiKey();
  if (!key) {
    console.error("[euro-events] Missing DATAGOLF_API_KEY / datagolf.local.json");
    process.exit(1);
  }

  let field = null;
  let inPlay = null;
  let holeStats = null;
  let schedule = [];
  try {
    field = await fetchDg("/field-updates", { tour: "euro" }, key);
  } catch (e) {
    console.warn("[euro-events] field-updates:", e.message || e);
  }
  try {
    inPlay = await fetchDg(
      "/preds/in-play",
      { tour: "euro", dead_heat: "no", odds_format: "percent" },
      key,
    );
  } catch (e) {
    console.warn("[euro-events] in-play:", e.message || e);
  }
  try {
    holeStats = await fetchDg("/preds/live-hole-stats", { tour: "euro" }, key);
  } catch (e) {
    console.warn("[euro-events] live-hole-stats:", e.message || e);
  }
  for (const upcoming of ["yes", "no"]) {
    try {
      const raw = await fetchDg("/get-schedule", { tour: "euro", upcoming_only: upcoming }, key);
      const rows = scheduleRows(raw);
      if (rows.length) {
        schedule = rows;
        break;
      }
    } catch (e) {
      console.warn(`[euro-events] get-schedule upcoming=${upcoming}:`, e.message || e);
    }
  }

  const fieldName = String(field?.event_name || "").trim();
  const fieldCourse = String(field?.course_name || field?.course || "").trim();
  const fieldId = field?.event_id != null ? String(field.event_id).trim() : "";
  const fieldStart = String(field?.date_start || "").trim() || null;
  const fieldN = Array.isArray(field?.field) ? field.field.length : 0;

  const ipInfo = inPlay?.info && typeof inPlay.info === "object" ? inPlay.info : {};
  const ipName = String(ipInfo.event_name || inPlay?.event_name || "").trim();
  const ipRound = ipInfo.current_round ?? inPlay?.current_round ?? null;
  const ipN = Array.isArray(inPlay?.data) ? inPlay.data.length : 0;
  const ipCourse =
    String(holeStats?.event_name && Array.isArray(holeStats?.courses) && holeStats.courses[0]?.course_name
      ? holeStats.courses[0].course_name
      : "").trim() ||
    String((inPlay?.data || []).find((r) => r?.course)?.course || "").trim();

  const events = [];
  if (fieldName && fieldN > 0) {
    events.push(
      makeEvent({
        slot: "a",
        name: fieldName,
        course: fieldCourse,
        eventId: fieldId,
        startDate: fieldStart,
        source: "field-updates",
        available: true,
      }),
    );
  }

  const inPlayDistinct =
    ipName &&
    ipN > 0 &&
    (!fieldName ||
      (!eventsLikelySame(ipName, fieldName) &&
        foldComparableTitle(ipName) !== foldComparableTitle(fieldName)));

  if (inPlayDistinct) {
    events.push(
      makeEvent({
        slot: "b",
        name: ipName,
        course: ipCourse || String(holeStats?.courses?.[0]?.course_name || "").trim(),
        eventId: ipInfo.event_id != null ? String(ipInfo.event_id).trim() : null,
        startDate: null,
        source: "in-play",
        available: true,
        reason: `Live R${ipRound || "?"} via preds/in-play (distinct from field-updates)`,
      }),
    );
  }

  const primaryStart = startMs({ start_date: fieldStart }) || Date.now();
  const listedNames = events.map((e) => e.name);
  const concurrentPending = [];
  for (const row of schedule) {
    const nm = String(row.event_name || row.name || "").trim();
    if (!nm) continue;
    if (listedNames.some((x) => eventsLikelySame(x, nm) || foldComparableTitle(x) === foldComparableTitle(nm))) {
      continue;
    }
    const sd = startMs(row);
    const rowDay = String(row.start_date || "").slice(5, 10); // MM-DD
    const fieldDay = String(fieldStart || "").slice(5, 10);
    const nowDay = new Date().toISOString().slice(5, 10);
    // DG schedule years can be off vs field date_start; match by week, exact date, or MM-DD near field/now.
    const dayNear = (a, b) => {
      if (!a || !b) return false;
      if (a === b) return true;
      const [am, ad] = a.split("-").map(Number);
      const [bm, bd] = b.split("-").map(Number);
      if (![am, ad, bm, bd].every(Number.isFinite)) return false;
      const ay = 2026;
      const da = Date.UTC(ay, am - 1, ad);
      const db = Date.UTC(ay, bm - 1, bd);
      return Math.abs(da - db) <= 2 * 86400000;
    };
    if (
      !sameWeek(sd, primaryStart) &&
      !(fieldStart && String(row.start_date || "").slice(0, 10) === String(fieldStart).slice(0, 10)) &&
      !dayNear(rowDay, fieldDay) &&
      !dayNear(rowDay, nowDay)
    ) {
      continue;
    }
    concurrentPending.push(
      makeEvent({
        slot: events.some((e) => e.slot === "b") ? "pending" : "b",
        name: nm,
        course: String(row.course || row.course_name || "").trim(),
        eventId: row.event_id,
        startDate: String(row.start_date || "").trim() || null,
        source: "schedule",
        available: false,
        reason: "On DP World schedule this week; DataGolf live field feed not published yet",
      }),
    );
  }

  // Prefer promoting a pending same-week event into slot b only when in-play did not claim it.
  if (!events.some((e) => e.slot === "b") && concurrentPending.length) {
    const first = { ...concurrentPending.shift(), slot: "b" };
    first.projections_file = euroProjectionsFilename("b");
    first.live_in_play_file = euroLiveInPlayFilename("b");
    first.week_precompute_file = `data/${euroWeekPrecomputeFilename("b")}`;
    first.course_key_stats_file = `data/${euroCourseKeyStatsFilename("b")}`;
    events.push(first);
  }

  // Overlay disk projection metadata when files already exist.
  for (const ev of events) {
    if (ev.slot !== "a" && ev.slot !== "b") continue;
    const meta = readProjMeta(ev.projections_file);
    if (!meta?.event_name) continue;
    if (!ev.available && meta.players > 0) {
      ev.available = true;
      ev.reason = null;
    }
    if (meta.course_used) ev.course = meta.course_used;
    if (meta.event_id) ev.event_id = meta.event_id;
    ev.players = meta.players;
    ev.display_round = meta.display_round;
  }

  const out = {
    tour: "euro",
    updated_at: new Date().toISOString(),
    primary_slot: "a",
    events: events.filter((e) => e.slot === "a" || e.slot === "b"),
    pending: concurrentPending,
    notes:
      "Filter between events[]. Slot a = field-updates euro. Slot b = distinct in-play euro event when present, else first same-week schedule event once a feed exists.",
  };

  const outPath =
    String(process.env.GOLF_EURO_EVENTS_OUT || "").trim() || join(WEB, "data", "euro-events.json");
  mkdirSync(dirname(outPath), { recursive: true });
  writeFileSync(outPath, JSON.stringify(out, null, 2), "utf8");
  console.log(
    `[euro-events] Wrote ${out.events.length} event(s)` +
      (out.pending.length ? ` + ${out.pending.length} pending` : "") +
      ` → ${outPath}`,
  );
  for (const e of out.events) {
    console.log(
      `  slot=${e.slot} available=${e.available} source=${e.source} "${e.name}" → ${e.projections_file}`,
    );
  }
  for (const e of out.pending) {
    console.log(`  pending source=${e.source} "${e.name}" (${e.reason})`);
  }
}

main().catch((e) => {
  console.error(e);
  process.exit(1);
});
