/* Score overlay: ESPN finals fill blanks the season cache has not
   caught up with. Run with: node --test web/tests/*.test.js */
const test = require("node:test"), assert = require("node:assert");

const event = (id, status, home, homeScore, away, awayScore) => ({
  id, status: { type: { name: status, completed: status === "STATUS_FINAL" } },
  competitions: [{ competitors: [
    { homeAway: "home", team: { abbreviation: home }, score: String(homeScore) },
    { homeAway: "away", team: { abbreviation: away }, score: String(awayScore) },
  ] }],
});
const row = (team, opponent, extra) => Object.assign(
  { game_id: "401910202", game_id_espn: "401910202", team, opponent,
    tipoff_utc: "2026-12-28T00:00:00Z", game_date_local: "2026-12-27",
    score_for: null, score_against: null, margin: null, result: null }, extra);

test("scores: a final fills both team rows, ESPN abbreviations translated", async () => {
  const { espnFinals, applyScores } = await import("../../tools/scores.mjs");
  const finals = espnFinals({ events: [event("401910202", "STATUS_FINAL", "SA", 132, "ATL", 96)] });
  const games = [row("SAS", "ATL"), row("ATL", "SAS")];
  assert.equal(applyScores(games, finals), 2);
  assert.deepEqual([games[0].score_for, games[0].score_against, games[0].margin, games[0].result], [132, 96, 36, "W"]);
  assert.deepEqual([games[1].score_for, games[1].score_against, games[1].margin, games[1].result], [96, 132, -36, "L"]);
});

test("scores: only finals count, never a game still to play or in progress", async () => {
  const { espnFinals, applyScores } = await import("../../tools/scores.mjs");
  for (const status of ["STATUS_SCHEDULED", "STATUS_IN_PROGRESS", "STATUS_POSTPONED"]) {
    const finals = espnFinals({ events: [event("401910202", status, "SA", 0, "ATL", 0)] });
    const games = [row("SAS", "ATL")];
    assert.equal(applyScores(games, finals), 0, status);
    assert.equal(games[0].score_for, null, status);
  }
});

test("scores: a score the cache already has is never overwritten", async () => {
  const { espnFinals, applyScores } = await import("../../tools/scores.mjs");
  const finals = espnFinals({ events: [event("401910202", "STATUS_FINAL", "SA", 132, "ATL", 96)] });
  const games = [row("SAS", "ATL", { score_for: 130, score_against: 96, margin: 34, result: "W" })];
  assert.equal(applyScores(games, finals), 0);
  assert.equal(games[0].score_for, 130);
});

test("scores: teams must match, so a wrong id cannot put a score on a game", async () => {
  const { espnFinals, applyScores } = await import("../../tools/scores.mjs");
  const finals = espnFinals({ events: [event("401910202", "STATUS_FINAL", "SA", 132, "ATL", 96)] });
  const games = [row("SAS", "MEM"), row("DEN", "IND", { game_id: "999", game_id_espn: "999" })];
  assert.equal(applyScores(games, finals), 0);
  assert.equal(games[0].score_for, null);
});

test("scores: only recent tipped-off blanks are asked about", async () => {
  const { pendingDates } = await import("../../tools/scores.mjs");
  const now = new Date("2026-12-28T13:00:00Z");
  const games = [
    row("SAS", "ATL"),                                                        // last night, blank
    row("DEN", "IND", { game_date_local: "2026-12-27" }),                     // same date again
    row("LAL", "MEM", { tipoff_utc: "2026-12-30T01:00:00Z", game_date_local: "2026-12-29" }), // not yet
    row("NYK", "BKN", { tipoff_utc: "2026-12-20T00:00:00Z", game_date_local: "2026-12-19" }), // too old
    row("MIA", "CHA", { score_for: 123 }),                                    // already scored
  ];
  assert.deepEqual(pendingDates(games, now), ["20261227"]);
});
