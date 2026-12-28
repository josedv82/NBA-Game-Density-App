/* Saves the server's answers as files next to the app, so it opens at once.
   node tools/build-data.mjs [output folder, normally web/data]
   A file that cannot be refreshed keeps its last good version. */
import fs from "node:fs";
import path from "node:path";
import { createRequire } from "node:module";
const M = createRequire(import.meta.url)("../web/app.js");
import { espnFinals, applyScores, pendingDates } from "./scores.mjs";
const OUT = process.argv[2] || "web/data", API = process.env.API_BASE || "https://airball-api.onrender.com";
const now = new Date(), made = now.toISOString().slice(0, 19) + "Z";
const season = now.getMonth() >= 9 ? now.getFullYear() : now.getFullYear() - 1; // same rule as the app
const TEAMS = Object.keys(M.CONFERENCE);
fs.mkdirSync(OUT, { recursive: true });
const file = (n) => path.join(OUT, n), kept = [];
const sleep = (s) => new Promise((ok) => setTimeout(ok, s * 1000));

async function get(url, tries = 4) {
  for (let i = 1; ; i++) {
    try {
      const r = await fetch(API + url, { signal: AbortSignal.timeout(180000) });
      if (!r.ok) throw new Error("HTTP " + r.status);
      return await r.json();
    } catch (e) { if (i >= tries) throw e; await sleep(15 * i); }
  }
}
const list = (p, key) => Array.isArray(p) ? p : p[key] || (Array.isArray(p.data) ? p.data : (p.data || {})[key]);
const save = (name, data) => fs.writeFileSync(file(name), JSON.stringify({ made, data }));
const read = (name) => JSON.parse(fs.readFileSync(file(name), "utf8")).data;
const used = new Set(["made.json"]); // files that belong here, see step 7
async function step(name, work) {
  used.add(name);
  try { await work(); } catch (e) {
    if (!fs.existsSync(file(name))) throw new Error(name + ": " + e.message); // nothing older to keep: stop, the old site stays
    kept.push(name + " (" + e.message + ")");
  }
}

/* 1. This season's schedule. */
await step("schedule-" + season + ".json", async () => {
  const games = list(await get("/v1/schedule?season=" + season), "games");
  if (!games || games.length < 2000) throw new Error("only " + (games || []).length + " rows");
  save("schedule-" + season + ".json", { games });
});
/* 1b. Scores the season cache has not caught up with. The cache rebuilds
   twice a day, so last night's finals can be missing all afternoon.
   Fill only blanks, only from games ESPN calls final, matched by game
   id and teams. If ESPN cannot be reached the schedule goes out as it
   is, exactly as before this step existed. */
try {
  const sched = read("schedule-" + season + ".json");
  const dates = pendingDates(sched.games, now);
  if (dates.length) {
    const finals = new Map();
    for (const d of dates) {
      const r = await fetch("https://site.api.espn.com/apis/site/v2/sports/basketball/nba/scoreboard?dates=" + d + "&limit=50",
        { signal: AbortSignal.timeout(30000) });
      if (!r.ok) throw new Error("ESPN HTTP " + r.status);
      espnFinals(await r.json()).forEach((v, k) => finals.set(k, v));
    }
    const filled = applyScores(sched.games, finals);
    if (filled) { save("schedule-" + season + ".json", sched); console.log("Scores filled from ESPN: " + filled + " team rows"); }
  }
} catch (e) { console.log("Score overlay skipped (" + e.message + ")"); }

/* Before opening night there are no player games and no injury reports. */
const begun = read("schedule-" + season + ".json").games.some((g) => g.score_for != null);

/* 2. The four seasons before it. Once a day, in case one got a correction. */
for (let y = season - 1; y >= season - 4; y--) {
  const name = "schedule-" + y + ".json";
  used.add(name);
  const age = fs.existsSync(file(name)) ? now - new Date(JSON.parse(fs.readFileSync(file(name), "utf8")).made) : Infinity;
  if (age > 864e5) await step(name, async () => {
    const old = list(await get("/v1/schedule?season=" + y), "games");
    if (!old || old.length < 2000) throw new Error("only " + (old || []).length + " rows");
    save(name, { games: old });
  });
}

/* One request for the whole season, split into one file per team. */
const perTeam = (kind, work) => { TEAMS.forEach((t) => used.add(kind + "-" + t + ".json")); return step(kind + "-ATL.json", work); };

/* 3. Player games. */
await perTeam("logs", async () => {
  const logs = begun ? list(await get("/v1/players/game-logs?season=" + season), "logs") : [];
  if (!Array.isArray(logs)) throw new Error("no logs in the answer");
  TEAMS.forEach((t) => save("logs-" + t + ".json", { logs: logs.filter((l) => (l.team || l.team_tricode) === t) }));
});

/* 4. The official injury report: for every game the last version before tip-off. */
await perTeam("injuries", async () => {
  const p = begun ? (await get("/v1/injuries?season=" + season)).data : { games: [] };
  if (!Array.isArray(p.games) || (begun && !p.games.length)) throw new Error("no reports in the answer");
  TEAMS.forEach((t) => save("injuries-" + t + ".json", { report_time: p.report_time, games: p.games.filter((g) => g.team === t) }));
});

/* 5. Who is just back from a short injury, and who changed teams. Worked out
      from the files above, so it needs no request. */
await step("back.json", async () => {
  const logs = TEAMS.flatMap((t) => read("logs-" + t + ".json").logs);
  const reports = Object.fromEntries(TEAMS.map((t) => [t, read("injuries-" + t + ".json").games]));
  save("back.json", M.justBack(logs, reports, made.slice(0, 10)));
});

/* 6. Each player's injury history and the timeline of his absences, five
      seasons back. The four past seasons are asked for once and then kept.
      A season that fails is asked for again next time, the rest goes on. */
["past-absences.json", "injury-history.json", "absences.json"].forEach((n) => used.add(n));
try {
  const PAST = [4, 3, 2, 1].map((n) => season - n);
  const past = fs.existsSync(file("past-absences.json")) ? read("past-absences.json") : {};
  Object.keys(past).forEach((y) => { if (!PAST.includes(+y)) delete past[y]; });
  const byTeam = (games) => { const by = {}; games.forEach((g) => { (by[g.team] = by[g.team] || []).push(g); }); return by; };
  const failed = [];
  for (const y of PAST.filter((y) => !past[y]).reverse()) {
    try {
      const old = list(await get("/v1/players/game-logs?season=" + y), "logs"), reports = (await get("/v1/injuries?season=" + y)).data.games;
      if (!old || old.length < 20000 || !reports || reports.length < 2000) throw new Error("not a whole season");
      past[y] = M.injuryAbsences(old, byTeam(reports));
      save("past-absences.json", past);
    } catch (e) { failed.push(y + " (" + e.message + ")"); }
  }
  const logs = TEAMS.flatMap((t) => read("logs-" + t + ".json").logs), today = made.slice(0, 10);
  const now = M.injuryAbsences(logs, Object.fromEntries(TEAMS.map((t) => [t, read("injuries-" + t + ".json").games])));
  const ids = [...new Set(logs.map((l) => String(l.player_id)))];
  if (past[season - 1]) {
    const players = {};
    ids.forEach((id) => {
      const h = M.injuryHistory(now[id], today, (past[season - 1][id] || []).filter(M.isLongInjury).length);
      if (h.recent || h.season || h.last) players[id] = h;
    });
    save("injury-history.json", { players });
  }
  if (!failed.length) {
    const players = {}, row = (y) => (a) => [y, a.last || "", a.first, a.back || "", a.seen, a.games, a.reason];
    ids.forEach((id) => {
      const rows = PAST.flatMap((y) => (past[y][id] || []).map(row(y))).concat((now[id] || []).map(row(season)));
      if (rows.length) players[id] = rows;
    });
    save("absences.json", { players });
  } else kept.push("absences.json (" + failed.join(", ") + ")");
} catch (e) { kept.push("injury history (" + e.message + ")"); }

/* 7. Files of an older version of this script or an older season go. */
fs.readdirSync(OUT).filter((f) => !used.has(f)).forEach((f) => fs.unlinkSync(file(f)));

fs.writeFileSync(file("made.json"), JSON.stringify({ made, season, kept }) + "\n");
console.log("Saved " + fs.readdirSync(OUT).length + " files, made " + made + (kept.length ? "\nKept older: " + kept.join(", ") : ""));
