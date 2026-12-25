/* Saves the server's answers as files next to the app, so it opens at once.
   node tools/build-data.mjs [output folder, normally web/data]
   A file that cannot be refreshed keeps its last good version. */
import fs from "node:fs";
import path from "node:path";
import { createRequire } from "node:module";
const M = createRequire(import.meta.url)("../web/app.js");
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
async function step(name, work) {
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

/* 2. The four seasons before it. They no longer change, so they are fetched once. */
for (let y = season - 1; y >= season - 4; y--) {
  const name = "schedule-" + y + ".json";
  if (!fs.existsSync(file(name))) await step(name, async () => {
    const old = list(await get("/v1/schedule?season=" + y), "games");
    if (!old || old.length < 2000) throw new Error("only " + (old || []).length + " rows");
    save(name, { games: old });
  });
}

/* 3. Player games: one request, split into one file per team. */
await step("logs-ATL.json", async () => {
  const logs = list(await get("/v1/players/game-logs?season=" + season), "logs");
  if (!Array.isArray(logs)) throw new Error("no logs in the answer");
  TEAMS.forEach((t) => save("logs-" + t + ".json", { logs: logs.filter((l) => (l.team || l.team_tricode) === t) }));
});

/* 4. Injury lists of the last 31 days, one team at a time to be kind to a small server. */
const from = new Date(Date.parse(made.slice(0, 10)) - 30 * 86400000).toISOString().slice(0, 10);
for (const t of TEAMS) await step("out-" + t + ".json", async () => {
  const p = await get("/v1/teams/" + t + "/players/road-trip?from=" + from + "&days=31");
  save("out-" + t + ".json", p.data || p);
});

/* 5. Who is just back from a short injury, and who changed teams. Worked out
      from the files above, so it needs no request. */
await step("back.json", async () => {
  const read = (n) => JSON.parse(fs.readFileSync(file(n), "utf8")).data;
  const logs = TEAMS.flatMap((t) => read("logs-" + t + ".json").logs);
  const events = Object.fromEntries(TEAMS.map((t) => [t, M.injuryEvents(read("out-" + t + ".json"))]));
  save("back.json", M.justBack(logs, events, made.slice(0, 10)));
});

fs.writeFileSync(file("made.json"), JSON.stringify({ made, season, kept }) + "\n");
console.log("Saved " + fs.readdirSync(OUT).length + " files, made " + made + (kept.length ? "\nKept older: " + kept.join(", ") : ""));
