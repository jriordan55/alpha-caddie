/**
 * Odds Screen markets from the same book APIs as round projections.
 * Win / Top 5 / Top 10, round matchups, tournament matchups, and 3-balls.
 *
 * FanDuel sbapi, Onyx mainLines, Courtside mainLines, Kalshi golf series.
 * DraftKings and Caesars outright/matchup prices stay on the DataGolf feed
 * the same job already merges; this adds the books whose own APIs post the board.
 *
 *   GOLF_SKIP_BOOK_SCREEN=1 — skip
 *   GOLF_SKIP_FD_OU / OX / CS / KL — skip that book (same switches as round props)
 */
import { matchPlayerByGolferLabel, golferNameMatchParts } from "./golfer-name-match.mjs";

const FD_AK = String(process.env.FD_API_KEY || "FhMFpcPWXMeyZxOx").trim();
const FD_LOC = String(process.env.FD_LOCATION || "nj").trim() || "nj";
const ONYX_API = String(process.env.ONYX_API_BASE || "https://api.onyxodds.com").replace(/\/$/, "");
const COURTSIDE_API = String(process.env.COURTSIDE_API_BASE || "https://api.courtside.app").replace(/\/$/, "");
const KL_API = String(process.env.KL_API_BASE || "https://api.elections.kalshi.com/trade-api/v2").replace(/\/$/, "");

const GENERIC_EVENT_WORDS = new Set([
  "the",
  "golf",
  "tour",
  "tours",
  "open",
  "championship",
  "challenge",
  "invitational",
  "classic",
  "tournament",
  "honour",
  "honor",
  "pga",
  "in",
  "of",
  "and",
  "with",
  "for",
]);

function envSkip(name) {
  return String(process.env[name] || "").trim() === "1";
}

function num(v, d = NaN) {
  const n = Number(v);
  return Number.isFinite(n) ? n : d;
}

function norm(s) {
  return String(s || "")
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, " ")
    .trim();
}

function eventTokens(eventName) {
  return norm(eventName)
    .split(/\s+/)
    .filter((w) => w.length >= 4 && !GENERIC_EVENT_WORDS.has(w));
}

/** True when a title is this week's event, not another tournament on the same site. */
export function eventTitleMatches(blob, eventName) {
  const tokens = eventTokens(eventName);
  if (!tokens.length) return false;
  const b = norm(blob);
  const hits = tokens.filter((t) => b.includes(t));
  return hits.length >= Math.min(2, tokens.length);
}

function decimalFromAmerican(am) {
  const n = num(am, NaN);
  if (!Number.isFinite(n) || n === 0) return NaN;
  return n > 0 ? 1 + n / 100 : 1 + 100 / Math.abs(n);
}

function percentFromAmerican(am) {
  const n = num(am, NaN);
  if (!Number.isFinite(n) || n === 0) return NaN;
  const pct = n > 0 ? (100 / (n + 100)) * 100 : (Math.abs(n) / (Math.abs(n) + 100)) * 100;
  return pct > 0 && pct < 100 ? pct : NaN;
}

function percentFromProb(p) {
  const x = num(p, NaN);
  if (!(x > 0 && x < 1)) return NaN;
  return x * 100;
}

function roundFromText(text) {
  const s = String(text || "");
  const m = s.match(/\bround\s+(\d)\b/i) || s.match(/\b(\d)(?:st|nd|rd|th)_round\b/i);
  if (!m) return NaN;
  const r = Math.round(Number(m[1]));
  return r >= 1 && r <= 4 ? r : NaN;
}

function fieldIndex(players) {
  const byId = new Map();
  for (const p of Array.isArray(players) ? players : []) {
    const id = Math.round(num(p?.dg_id, NaN));
    if (!Number.isFinite(id) || id <= 0 || byId.has(id)) continue;
    byId.set(id, p);
  }
  return [...byId.values()];
}

function matchLabel(players, label) {
  const hit = matchPlayerByGolferLabel(players, label);
  if (hit) return hit;
  const rawParts = norm(label).split(/\s+/).filter(Boolean);
  const initial = rawParts.length === 2 && rawParts[0].length === 1;
  const lastOnly = rawParts.length === 1;
  if (!initial && !lastOnly) return null;
  const last = golferNameMatchParts(rawParts[rawParts.length - 1]).last;
  if (!last) return null;
  const same = [];
  const seen = new Set();
  for (const p of players) {
    const id = Math.round(num(p?.dg_id, NaN));
    if (!Number.isFinite(id) || seen.has(id)) continue;
    if (golferNameMatchParts(p.player_name).last !== last) continue;
    seen.add(id);
    same.push(p);
  }
  return same.length === 1 ? same[0] : null;
}

function createBoard() {
  return {
    outrights: { win: new Map(), top_5: new Map(), top_10: new Map() },
    outrightRank: { win: new Map(), top_5: new Map(), top_10: new Map() },
    matchups: { round_matchups: [], tournament_matchups: [], "3_balls": [] },
  };
}

function putOutright(board, market, book, player, pct, rank = 1) {
  if (!board.outrights[market]) return;
  const id = Math.round(num(player?.dg_id, NaN));
  if (!Number.isFinite(id) || !(pct > 0 && pct < 100)) return;
  const key = `${book}|${id}`;
  const prev = board.outrightRank[market].get(key) || 0;
  if (rank < prev) return;
  board.outrightRank[market].set(key, rank);
  board.outrights[market].set(key, {
    dg_id: id,
    player_name: String(player.player_name || "").trim(),
    book,
    pct,
  });
}

function putMatch(board, market, book, playersOrdered, decimals) {
  if (!board.matchups[market]) return;
  const ids = playersOrdered.map((p) => Math.round(num(p?.dg_id, NaN)));
  if (ids.some((id) => !Number.isFinite(id) || id <= 0)) return;
  if (new Set(ids).size !== ids.length) return;
  if (decimals.some((d) => !(d > 1))) return;
  board.matchups[market].push({ book, players: playersOrdered, decimals });
}

function classifyOutrightKey(text) {
  const s = norm(text);
  if (!s || /without| hole |make cut|miss cut|end of round|round leader/.test(` ${s} `)) return "";
  if (/top 5/.test(s)) return "top_5";
  if (/top 10/.test(s)) return "top_10";
  if (/\bwin(?:ner|s)?\b/.test(s) || /outright/.test(s)) return "win";
  return "";
}

function classifyMatchKey(text) {
  const s = norm(text);
  if (!s) return "";
  if (/3 ball|three ball/.test(s)) return "3_balls";
  if (/72 hole|tournament match/.test(s)) return "tournament_matchups";
  if (/18 hole|2 ball|two ball|round head|head to head|moneyline|matchbet|match bet/.test(s)) return "round_matchups";
  return "";
}

function tieRank(text) {
  return /tie/.test(norm(text)) ? 2 : 1;
}

function acceptRound(text, wantRound) {
  const r = roundFromText(text);
  if (!Number.isFinite(r) || !Number.isFinite(wantRound)) return true;
  return r === wantRound;
}

function applyRunnerOutrights(board, book, marketName, runners, players) {
  const market = classifyOutrightKey(marketName);
  if (!market) return 0;
  const rank = tieRank(marketName);
  let n = 0;
  for (const runner of runners) {
    const player = matchLabel(players, runner.name);
    const pct = Number.isFinite(runner.pct) ? runner.pct : percentFromAmerican(runner.american);
    if (!player || !Number.isFinite(pct)) continue;
    putOutright(board, market, book, player, pct, rank);
    n += 1;
  }
  return n;
}

function applyRunnerMatch(board, book, marketName, runners, players, wantRound) {
  const market = classifyMatchKey(marketName);
  if (!market) return 0;
  if (market === "round_matchups" && !acceptRound(marketName, wantRound)) return 0;
  const sides = [];
  for (const runner of runners) {
    if (/^(tie|draw|void)$/i.test(String(runner.name || "").trim())) continue;
    const player = matchLabel(players, runner.name);
    const dec = Number.isFinite(runner.decimal) ? runner.decimal : decimalFromAmerican(runner.american);
    if (!player || !(dec > 1)) continue;
    sides.push({ player, dec });
  }
  const need = market === "3_balls" ? 3 : 2;
  if (sides.length !== need) return 0;
  putMatch(
    board,
    market,
    book,
    sides.map((s) => s.player),
    sides.map((s) => s.dec),
  );
  return 1;
}

function fixturesFromBoard(board) {
  if (!board || typeof board !== "object") return [];
  const data = board.data && typeof board.data === "object" && !Array.isArray(board.data) ? board.data : board;
  return Object.values(data).filter((g) => g && typeof g === "object" && g.markets);
}

function selectionsOf(marketObj) {
  return Object.values(marketObj || {}).filter((s) => s && typeof s === "object" && !s.isLocked);
}

function ingestExchangeBoard(apiBoard, acc, book, payload, wantRound, eventName) {
  const players = fieldIndex(payload.players);
  let n = 0;
  for (const game of fixturesFromBoard(apiBoard)) {
    const gameBlob = `${game.awayTeam || ""} ${game.homeTeam || ""} ${game.league || ""}`;
    for (const [mktKey, sels] of Object.entries(game.markets || {})) {
      const pretty = mktKey.replace(/_/g, " ");
      const outright = classifyOutrightKey(pretty);
      const match = classifyMatchKey(pretty);
      if (outright && !eventTitleMatches(`${pretty} ${gameBlob}`, eventName)) continue;
      if (match === "round_matchups" && !acceptRound(mktKey, wantRound)) continue;
      const runners = selectionsOf(sels).map((s) => ({
        name: s.selection || s.name,
        american: num(s.lastPrice, NaN),
      }));
      if (outright) n += applyRunnerOutrights(acc, book, pretty, runners, players);
      else if (match) n += applyRunnerMatch(acc, book, `${pretty} ${gameBlob}`, runners, players, wantRound);
    }
  }
  return n;
}

async function fetchJson(url, headers, opts = {}) {
  const res = await fetch(url, { ...opts, headers: { Accept: "application/json", ...headers, ...(opts.headers || {}) } });
  const text = await res.text();
  let body = null;
  try {
    body = JSON.parse(text);
  } catch {
    body = null;
  }
  return { ok: res.ok, status: res.status, body };
}

function fdHeaders() {
  return {
    "User-Agent": "Mozilla/5.0",
    Referer: "https://sportsbook.fanduel.com/",
    Origin: "https://sportsbook.fanduel.com",
  };
}

function fdAmerican(runner) {
  const am = num(
    runner?.winRunnerOdds?.americanDisplayOdds?.americanOdds ??
      runner?.winRunnerOdds?.americanDisplayOdds?.americanOddsInt,
    NaN,
  );
  if (Number.isFinite(am) && am !== 0) return am;
  const dec = num(runner?.winRunnerOdds?.trueOdds?.decimalOdds?.decimalOdds, NaN);
  if (!(dec > 1)) return NaN;
  return dec >= 2 ? Math.round((dec - 1) * 100) : Math.round(-100 / (dec - 1));
}

function isForeignFdEvent(name, eventName) {
  const n = String(name || "").trim();
  if (!n) return false;
  if (eventTitleMatches(n, eventName)) return false;
  if (/^(2 balls|3 balls|matchups|round head to heads)$/i.test(n)) return false;
  return true;
}

async function fetchFanduelScreen(board, payload, wantRound, eventName, tour) {
  const pages = [];
  const pageIds = tour === "euro" ? ["european-tour", "dp-world-tour", "european", "golf"] : ["pga"];
  const paths = pageIds.map(
    (id) =>
      `content-managed-page?page=CUSTOM&customPageId=${encodeURIComponent(id)}&pbHorizontal=false&_ak=${FD_AK}&timezone=America%2FNew_York`,
  );
  paths.push(
    `content-managed-page?page=SPORT&eventTypeId=3&pbHorizontal=false&_ak=${FD_AK}&timezone=America%2FNew_York`,
  );
  for (const path of paths) {
    const hit = await fetchJson(`https://sbapi.${FD_LOC}.sportsbook.fanduel.com/api/${path}`, fdHeaders());
    if (hit.ok && hit.body?.layout) pages.push(hit.body);
  }
  if (!pages.length) return "FanDuel content page unavailable";

  const eventIds = new Set();
  const cardRe = /2 balls|3 balls|head to head|match bet|finishing position|matchups|winner|outright/i;
  for (const page of pages) {
    const events = page.attachments?.events || {};
    for (const ev of Object.values(events)) {
      if (eventTitleMatches(ev?.name || "", eventName)) eventIds.add(String(ev.eventId || ev.id));
    }
    for (const card of Object.values(page.layout?.cards || {})) {
      if (!cardRe.test(String(card.title || "")) && !eventTitleMatches(card.title || "", eventName)) continue;
      for (const ref of card.coupons || []) {
        const coupon = page.layout?.coupons?.[String(ref.id)];
        const ev = events[String(coupon?.eventId)];
        if (!coupon?.eventId || isForeignFdEvent(ev?.name, eventName)) continue;
        eventIds.add(String(coupon.eventId));
      }
    }
  }

  const ids = [...eventIds].filter(Boolean).slice(0, 12);
  let markets = 0;
  const players = fieldIndex(payload.players);
  for (const page of pages) {
    const events = page.attachments?.events || {};
    for (const m of Object.values(page.attachments?.markets || {})) {
      const evName = events[String(m.eventId)]?.name || "";
      if (isForeignFdEvent(evName, eventName)) continue;
      const name = String(m.marketName || "");
      const runners = (m.runners || []).map((r) => ({ name: r.runnerName, american: fdAmerican(r) }));
      const outright = classifyOutrightKey(name);
      if (outright && evName && !eventTitleMatches(evName, eventName) && !eventTitleMatches(name, eventName)) continue;
      markets += applyRunnerOutrights(board, "fanduel", name, runners, players);
      markets += applyRunnerMatch(board, "fanduel", name, runners, players, wantRound);
    }
  }
  for (const eventId of ids) {
    const qs = `eventId=${encodeURIComponent(eventId)}&_ak=${FD_AK}&includePrices=true&pbHorizontal=false`;
    const hit = await fetchJson(`https://sbapi.${FD_LOC}.sportsbook.fanduel.com/api/event-page?${qs}`, fdHeaders());
    if (!hit.ok) continue;
    const evName = Object.values(hit.body?.attachments?.events || {})[0]?.name || "";
    if (isForeignFdEvent(evName, eventName)) continue;
    for (const m of Object.values(hit.body?.attachments?.markets || {})) {
      const name = String(m.marketName || "");
      const runners = (m.runners || []).map((r) => ({ name: r.runnerName, american: fdAmerican(r) }));
      const outright = classifyOutrightKey(name);
      if (outright && evName && !eventTitleMatches(evName, eventName) && !eventTitleMatches(name, eventName)) continue;
      markets += applyRunnerOutrights(board, "fanduel", name, runners, players);
      markets += applyRunnerMatch(board, "fanduel", name, runners, players, wantRound);
    }
  }
  return `FanDuel events ${ids.length}, priced rows ${markets}`;
}

async function fetchOnyxScreen(board, payload, wantRound, eventName) {
  const leagues = ["PGA", "GOLF"];
  let n = 0;
  let last = "Onyx board empty";
  for (const league of leagues) {
    const hit = await fetchJson(`${ONYX_API}/api/odds/mainLines/${encodeURIComponent(league)}`, {
      "User-Agent": "Mozilla/5.0",
      Origin: "https://app.onyxodds.com",
      Referer: "https://app.onyxodds.com/",
    });
    if (!hit.ok) {
      last = `Onyx ${league} HTTP ${hit.status}`;
      continue;
    }
    const added = ingestExchangeBoard(hit.body, board, "onyx", payload, wantRound, eventName);
    n += added;
    if (added) break;
  }
  return n ? `Onyx rows ${n}` : last;
}

async function fetchCourtsideScreen(board, payload, wantRound, eventName) {
  const hit = await fetchJson(`${COURTSIDE_API}/api/odds/mainLines?league=PGA`, {
    "User-Agent": "Mozilla/5.0",
    "x-platform": "web",
    Origin: "https://pick.courtside.app",
    Referer: "https://pick.courtside.app/",
  });
  if (!hit.ok) return `Courtside HTTP ${hit.status}`;
  const n = ingestExchangeBoard(hit.body, board, "courtside", payload, wantRound, eventName);
  return `Courtside rows ${n}`;
}

const klEventTitleCache = new Map();

async function kalshiEventTitle(eventTicker) {
  const key = String(eventTicker || "").trim();
  if (!key) return "";
  if (klEventTitleCache.has(key)) return klEventTitleCache.get(key);
  const hit = await fetchJson(`${KL_API}/events/${encodeURIComponent(key)}`, {});
  const title = String(hit.body?.event?.title || hit.body?.title || "").trim();
  klEventTitleCache.set(key, title);
  return title;
}

async function fetchKalshiSeries(series) {
  const out = [];
  let cursor = "";
  for (let i = 0; i < 6; i++) {
    const qs = new URLSearchParams({ series_ticker: series, status: "open", limit: "200" });
    if (cursor) qs.set("cursor", cursor);
    const hit = await fetchJson(`${KL_API}/markets?${qs}`, {});
    if (!hit.ok) break;
    out.push(...(hit.body?.markets || []));
    cursor = String(hit.body?.cursor || "").trim();
    if (!cursor) break;
  }
  return out;
}

async function fetchKalshiScreen(board, payload, eventName, tour) {
  const series = tour === "euro" ? ["KXDPWORLDTOUR", "KXDPWORLDTOP5", "KXDPWORLDTOP10"] : ["KXPGATOUR", "KXPGATOP5", "KXPGATOP10"];
  const players = fieldIndex(payload.players);
  let n = 0;
  for (const s of series) {
    const markets = await fetchKalshiSeries(s);
    const titles = new Map();
    for (const m of markets) {
      const et = String(m.event_ticker || "");
      if (!titles.has(et)) titles.set(et, await kalshiEventTitle(et));
      const blob = `${titles.get(et) || ""} ${m.title || ""} ${m.rules_primary || ""}`;
      if (!eventTitleMatches(blob, eventName)) continue;
      const kind = classifyOutrightKey(`${m.title || ""} ${s}`);
      if (!kind) continue;
      const player = matchLabel(players, m.yes_sub_title || m.title);
      const bid = num(m.yes_bid_dollars, NaN);
      const ask = num(m.yes_ask_dollars, NaN);
      const mid = Number.isFinite(bid) && Number.isFinite(ask) && bid > 0 && ask > 0 ? (bid + ask) / 2 : Number.isFinite(ask) ? ask : bid;
      const pct = percentFromProb(mid);
      if (!player || !Number.isFinite(pct)) continue;
      putOutright(board, kind, "kalshi", player, pct, 2);
      n += 1;
    }
  }
  return `Kalshi rows ${n}`;
}

function mergeOutrights(outrights, board) {
  const next = { ...(outrights && typeof outrights === "object" ? outrights : {}) };
  for (const market of ["win", "top_5", "top_10"]) {
    const pack = next[market] && typeof next[market] === "object" ? { ...next[market] } : { rows: [], bookKeys: [] };
    const rows = Array.isArray(pack.rows) ? pack.rows.map((r) => ({ ...r })) : [];
    const bookKeys = new Set(Array.isArray(pack.bookKeys) ? pack.bookKeys : []);
    const byId = new Map(rows.map((r) => [Math.round(num(r.dg_id, NaN)), r]));
    for (const hit of board.outrights[market].values()) {
      bookKeys.add(hit.book);
      let row = byId.get(hit.dg_id);
      if (!row) {
        row = { dg_id: hit.dg_id, player_name: hit.player_name };
        rows.push(row);
        byId.set(hit.dg_id, row);
      }
      row[hit.book] = hit.pct;
    }
    pack.rows = rows;
    pack.bookKeys = [...bookKeys];
    next[market] = pack;
  }
  return next;
}

function matchIdSet(m) {
  return [m?.p1_dg_id, m?.p2_dg_id, m?.p3_dg_id]
    .map((id) => Math.round(num(id, NaN)))
    .filter((id) => Number.isFinite(id) && id > 0)
    .sort((a, b) => a - b)
    .join("|");
}

function mergeMatchups(matchups, board, eventName) {
  const next = { ...(matchups && typeof matchups === "object" ? matchups : {}) };
  for (const market of ["round_matchups", "tournament_matchups", "3_balls"]) {
    const prev = next[market] && typeof next[market] === "object" ? next[market] : {};
    let list = Array.isArray(prev.match_list) ? prev.match_list.map((m) => ({ ...m, odds: { ...(m.odds || {}) } })) : [];
    const index = new Map(list.map((m) => [matchIdSet(m), m]));
    for (const hit of board.matchups[market]) {
      const ids = hit.players.map((p) => Math.round(num(p.dg_id, NaN))).sort((a, b) => a - b);
      const key = ids.join("|");
      let row = index.get(key);
      if (!row) {
        row = { odds: {}, ties: "void" };
        hit.players.forEach((p, i) => {
          const slot = i + 1;
          row[`p${slot}_dg_id`] = Math.round(num(p.dg_id, NaN));
          row[`p${slot}_player_name`] = String(p.player_name || "").trim();
        });
        list.push(row);
        index.set(key, row);
      }
      const sides = {};
      hit.players.forEach((p, i) => {
        const id = Math.round(num(p.dg_id, NaN));
        const slot = [1, 2, 3].find((n) => Math.round(num(row[`p${n}_dg_id`], NaN)) === id);
        if (slot) sides[`p${slot}`] = hit.decimals[i];
      });
      if (Object.keys(sides).length === hit.players.length) row.odds[hit.book] = sides;
    }
    next[market] = {
      ...prev,
      event_name: String(prev.event_name || eventName || "").trim(),
      market,
      last_updated: new Date().toISOString().replace("T", " ").replace(/\.\d{3}Z$/, " UTC"),
      match_list: list,
    };
  }
  return next;
}

/**
 * Pull Odds Screen markets and merge them onto the DataGolf outright/matchup packs.
 * @param {{ outrights?: object, matchups?: object, payload?: object, tour?: string }} opts
 */
export async function applyBookScreenMarkets(opts = {}) {
  const payload = opts.payload || {};
  const eventName = String(payload.event_name || "").trim();
  const tour = String(opts.tour || payload.datagolf_feed_tour || "pga").trim().toLowerCase() === "euro" ? "euro" : "pga";
  const wantRound = Math.round(num(payload.display_round ?? payload.datagolf_field_current_round, NaN));
  const logs = [];
  if (envSkip("GOLF_SKIP_BOOK_SCREEN")) {
    return { outrights: opts.outrights, matchups: opts.matchups, logs: ["skipped (GOLF_SKIP_BOOK_SCREEN=1)"] };
  }
  if (!eventName || !Array.isArray(payload.players) || !payload.players.length) {
    return { outrights: opts.outrights, matchups: opts.matchups, logs: ["skipped (no event field)"] };
  }

  const board = createBoard();
  const jobs = [];
  if (!envSkip("GOLF_SKIP_FD_OU")) jobs.push(["FanDuel", () => fetchFanduelScreen(board, payload, wantRound, eventName, tour)]);
  if (!envSkip("GOLF_SKIP_OX_OU")) jobs.push(["Onyx", () => fetchOnyxScreen(board, payload, wantRound, eventName)]);
  if (!envSkip("GOLF_SKIP_CS_OU")) jobs.push(["Courtside", () => fetchCourtsideScreen(board, payload, wantRound, eventName)]);
  if (!envSkip("GOLF_SKIP_KL_OU")) jobs.push(["Kalshi", () => fetchKalshiScreen(board, payload, eventName, tour)]);

  for (const [label, fn] of jobs) {
    try {
      logs.push(await fn());
    } catch (e) {
      logs.push(`${label} skipped: ${e?.message || e}`);
    }
  }

  return {
    outrights: mergeOutrights(opts.outrights, board),
    matchups: mergeMatchups(opts.matchups, board, eventName),
    logs,
  };
}
