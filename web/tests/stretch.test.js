"use strict";
/* Next stretch and Win chance. Lakers figures checked against the Road
   Trip Report and airball_api on 24 December 2026. */
const test = require("node:test");
const assert = require("node:assert");
const fs = require("node:fs");
const path = require("node:path");
const a = require("../app.js");
const F = JSON.parse(fs.readFileSync(path.join(__dirname, "fixture-2026-12-24.json")));
const games = a.regularSeasonOnly(F.rows.map(r => ({ team: r[0], opponent: r[1],
  game_date_local: r[2], is_home: !!r[3], is_neutral_site: !!r[4], venue_city: r[5],
  venue_lat: r[6], venue_lon: r[7], venue_elevation_m: r[8], score_for: r[9],
  score_against: r[10], travel_distance_km: r[11], tz_offset_change_hours: r[12],
  season_phase: "regular" })));
const season = a.computeSeason(games, a.CLASSIC_WEIGHTS, 7);
const LAL = season.byTeam.LAL, day = a.parseDate;

test("stretch: Lakers, 24 Dec, 14 days", () => {
  const s = a.stretchSummary(LAL, "2026-12-24", 14);
  assert.deepEqual([s.games, s.home, s.away, s.travelKm, s.b2b, s.daysOff, s.to, s.travelMissing],
    [7, 3, 4, 5300, 1, 7, "2027-01-06", 0]);
  assert.equal(a.stretchSummary(LAL, "2026-12-10", 14).travelKm, 6810);
  assert.equal(a.stretchSummary(LAL, "2027-01-07", 14).travelKm, 6961);
});
test("stretch: ranks against the league, ties share the better rank", () => {
  const L = a.stretchLeague(season.byTeam, "LAL", "2026-12-24", 14);
  assert.equal(L.travelKm.rank, 16);
  assert.equal(L.avgIndex.rank, 19);
  assert.equal(L.games.rank, 1);
  assert.equal(L.games.tied, true);
  assert.equal(L.travelKm.of, 30);
});
test("stretch: an empty window has no average and no rank", () => {
  const s = a.stretchSummary(LAL, "2027-08-01", 14);
  assert.equal(s.games, 0); assert.equal(s.avgIndex, null);
  assert.equal(a.stretchLeague(season.byTeam, "LAL", "2027-08-01", 14).avgIndex.rank, null);
  assert.equal(a.stretchVerdict({ games: 0, days: 14 }), "No games in these 14 days.");
});
test("road trip: next run of two or more games away from base", () => {
  const t = a.nextRoadTrip(LAL, day("2026-12-24"));
  assert.deepEqual([t.from, t.to, t.days, t.games, t.back.opponent],
    ["2026-12-31", "2027-01-05", 6, 4, "BOS"]);
  assert.equal(a.nextRoadTrip(LAL, day("2027-08-01")), null);
});
test("away from base: Lakers at Clippers is not a trip", () => {
  const lac = LAL.find(r => r.opponent === "LAC" && !r.is_home);
  assert.equal(a.awayFromBase(lac), false);
  assert.equal(a.awayFromBase(LAL.find(r => r.opponent === "TOR" && !r.is_home)), true);
});
test("sleep: flies on, next city's clock", () => {
  const s = a.sleepEstimate({ tipoff_utc: "2026-12-30T03:30:00Z", venue_tz: "America/Los_Angeles",
    venue_city: "Los Angeles" }, { travel_distance_km: 2687.9, venue_tz: "America/Chicago",
    venue_city: "New Orleans" });
  assert.deepEqual([s.time, s.city, s.flies, s.late, s.night], ["05:20", "New Orleans", true, true, true]);
});
test("sleep: stays put, afternoon game, missing tip-off", () => {
  const g = { tipoff_utc: "2026-12-25T22:00:00Z", venue_tz: "America/Los_Angeles", venue_city: "Los Angeles" };
  const s = a.sleepEstimate(g, { travel_distance_km: 0 });
  assert.deepEqual([s.time, s.flies, s.late, s.night], ["17:30", false, false, false]);
  assert.equal(a.sleepEstimate({ venue_tz: "America/Denver" }, null), null);
});
test("sleep: 01:00 is later than 23:00", () => {
  const at = t => a.sleepEstimate({ tipoff_utc: t, venue_tz: "UTC", venue_city: "X" }, null).minutes;
  assert.ok(at("2027-01-01T21:30:00Z") > at("2027-01-01T19:30:00Z"));
});
test("pinch points: Lakers, 24 Dec, 14 days, without tip-off times", () => {
  const p = a.pinchPoints(LAL, "2026-12-24", 14)
    .map(x => x.row.game_date_local + " " + x.why.map(w => w.type).join("+"));
  assert.deepEqual(p, ["2026-12-31 east+long_trip",
    "2027-01-03 b2b+three_in_four+four_in_six", "2027-01-05 three_in_four+four_in_six"]);
});
test("season for a date", () => {
  assert.equal(a.seasonForDate("2026-12-24"), 2026);
  assert.equal(a.seasonForDate("2027-04-01"), 2026);
  assert.equal(a.seasonForDate("2027-10-20"), 2027);
});
const P = { made: "2026-12-24T09:00:00Z", factors: [["Home Elo", "m", 0], ["Away 4-in-6", "m", 1],
  ["Elo difference", "m", 0]], games: [
  { id: "1", d: "2027-01-03", h: "TOR", a: "LAL", p: 0.471, r: 0,
    x: [[2, -111.328, -0.3233], [1, 1, 0.0254], [0, null, 0.0683]] },
  { id: null, d: "2026-12-23", h: "LAL", a: "DEN", p: 0.70, r: 1, x: [] }] };
test("win chance: found by game id, then by date and teams", () => {
  const ix = a.indexPredictions(P);
  assert.equal(a.predictionFor(ix, { game_id: "1", team: "LAL", opponent: "TOR" }).p, 0.471);
  assert.equal(a.predictionFor(ix, { game_id: "9", game_date_local: "2026-12-23", team: "DEN",
    opponent: "LAL", is_home: false }).p, 0.70);
  assert.equal(a.predictionFor(ix, { game_id: "9", game_date_local: "2026-12-26", team: "DEN",
    opponent: "LAL" }), null);
  assert.equal(a.predictionFor(null, {}), null);
});
test("win chance: played games and the next game only", () => {
  const next = { _ms: day("2026-12-25") };
  const on = (d, s) => a.winAllowed({ _ms: day(d), score_for: s }, next);
  assert.equal(on("2026-12-25", null), true);
  assert.equal(on("2026-12-27", null), false);
  assert.equal(on("2026-12-19", 114), true);
  assert.equal(on("2026-12-24", null), true); // played, result still to come
});
test("win chance: both teams add to 100, never 0 or 100", () => {
  P.games.forEach(p => assert.equal(a.winPct(p, true) + a.winPct(p, false), 100));
  assert.equal(a.winPct({ p: 0.999 }, true), 99);
  assert.equal(a.winPct({ p: 0.999 }, false), 1);
});
test("arrows: highest SHAP first, lowest last, plain values", () => {
  const rows = a.forceRows(P.factors, P.games[0]);
  assert.deepEqual(rows.map(r => r.shap), [0.0683, 0.0254, -0.3233]);
  assert.deepEqual(rows.map(r => r.name + " = " + r.value),
    ["Home Elo (model) = not listed", "Away 4-in-6 = yes", "Elo difference = -111"]);
  assert.match(rows[0].meaning, /restarts at 1500 every season/);
});
test("game list: next, then coming up in order, then played newest first", () => {
  const next = LAL.find(r => r.game_date_local === "2026-12-25");
  const g = a.gameGroups(LAL, next);
  assert.deepEqual([g.next.length, g.later.length, g.played.length], [1, 51, 30]);
  assert.equal(g.later[0].game_date_local, "2026-12-27");
  assert.equal(g.played[0].game_date_local, "2026-12-23");
  assert.equal(g.played[29].game_date_local, "2026-10-21");
  assert.equal(a.gameGroups(LAL, null).played.length, 82); // a finished season
});

test("pinch modal: count, rows and thresholds", () => {
  const p = a.pinchPoints(LAL, "2027-01-03", 1)[0];
  const html = a.pinchModalHtml(p);
  assert.match(html, /3 pinch points/);
  assert.match(html, /Back-to-back/);
  assert.match(html, /Third game in four days/);
  assert.match(html, /Fourth game in six days/);
  assert.equal((html.match(/pinch-row"/g) || []).length, 3);
});
