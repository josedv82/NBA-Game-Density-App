"use strict";
/* The default weights since 25 December 2026, on the frozen fixture. */
const test = require("node:test"), assert = require("node:assert");
const fs = require("node:fs"), path = require("node:path");
const A = require("../app.js");
const rows = JSON.parse(fs.readFileSync(path.join(__dirname, "fixture-2026-12-24.json"), "utf8")).rows.map(r => ({
  team:r[0], opponent:r[1], game_date_local:r[2], is_home:!!r[3], is_neutral_site:!!r[4], venue_city:r[5],
  venue_lat:r[6], venue_lon:r[7], venue_elevation_m:r[8], score_for:r[9], score_against:r[10],
  travel_distance_km:r[11], tz_offset_change_hours:r[12], season_phase:"regular" }));
const run = w => A.computeSeason(A.regularSeasonOnly(rows), w, 7);
const now = run(A.DEFAULT_WEIGHTS), old = run(A.CLASSIC_WEIGHTS);
const game = (c, team, date) => c.byTeam[team].find(r => r.game_date_local === date).index;

test("both sets have the same 25 settings, on the slider scale", () => {
  assert.deepEqual(Object.keys(A.DEFAULT_WEIGHTS), Object.keys(A.CLASSIC_WEIGHTS));
  Object.values(A.DEFAULT_WEIGHTS).forEach(v => assert.ok(v >= 1 && v <= 9 && v * 2 === Math.round(v * 2)));
});
test("a third-in-four back-to-back is denser than a day off after one short flight", () => {
  assert.equal(game(old, "DEN", "2026-12-28"), 52); assert.equal(game(old, "DEN", "2027-01-02"), 67);
  assert.equal(game(now, "DEN", "2026-12-28"), 62); assert.equal(game(now, "DEN", "2027-01-02"), 29);
});
test("order of the pieces: rest first, east above west, more zones never easier", () => {
  const w = A.DEFAULT_WEIGHTS;
  assert.ok(w.G3in4b2b > w.Gb2b && w.Gb2b > w.G3in4 && w.G3in4 > w.G1d && w.G1d > w.G2d);
  assert.ok(w["1day"] > w["2day"] && w["2day"] > w["3day"] && w["3day"] > w["4day"] && w["4day"] > w["5day"]);
  [1,2,3].forEach(z => assert.ok(w.east + w[z + "east"] > w.west + w[z + "west"]));
  [1,2].forEach(z => { assert.ok(w[z + "east"] < w[(z + 1) + "east"]); assert.ok(w[z + "west"] < w[(z + 1) + "west"]); });
});
test("season scale: the middle game and the share at 80 and up", () => {
  assert.equal(A.setDensityMid(now.rows), 38);
  assert.equal(A.tileColor(38), "rgb(240,232,216)");
  const top = c => c.rows.filter(r => r.index >= 80).length / c.rows.length;
  assert.ok(top(now) > 0.05 && top(now) < 0.1); assert.ok(top(old) > 0.05 && top(old) < 0.1);
  assert.equal(A.setDensityMid(old.rows), 52);
});
test("Denver under the default weights", () => {
  const s = A.seasonSummary(now.byTeam.DEN);
  assert.equal(s.avgIndex, 39.9); assert.equal(s.b2b, 14); assert.equal(s.tight, 10); assert.equal(s.east, 19);
});
test("a borrowed scale: last season on this season's range", () => {
  const raws = now.rows.map(r => r.rawIndex), mn = Math.min(...raws), mx = Math.max(...raws);
  const same = A.computeSeason(A.regularSeasonOnly(rows), A.DEFAULT_WEIGHTS, 7, { mn, mx });
  assert.deepEqual(same.rows.map(r => r.index), now.rows.map(r => r.index));
  const wide = A.computeSeason(A.regularSeasonOnly(rows), A.DEFAULT_WEIGHTS, 7, { mn, mx: mx + 1 });
  assert.ok(A.seasonSummary(wide.byTeam.DEN).avgIndex < A.seasonSummary(now.byTeam.DEN).avgIndex);
});
test("presets: each is found again by its own values", () => {
  assert.deepEqual(A.presetWeights("Classic"), A.CLASSIC_WEIGHTS);
  const r = A.presetWeights("Rest-heavy"), d = A.DEFAULT_WEIGHTS;
  ["G3in4b2b","G3in4","Gb2b","1day"].forEach(k => assert.ok(r[k] > d[k], k));
});
test("a game taken apart adds up to its score", () => {
  [now, old].forEach(c => c.rows.forEach(r => {
    const p = A.densityParts(r, c.rows); assert.equal(p.rest + p.venue + p.trip, r.index); }));
  const p = A.densityParts(now.byTeam.DEN.find(r => r.game_date_local === "2026-12-28"), now.rows);
  assert.equal(p.total, 62); assert.ok(p.rest > 50 && p.venue === 0 && p.trip === 0);
});
test("the numbers in How density works", () => {
  const s = A.densitySpread(now.rows);
  assert.equal(s.mid, 38); assert.ok(s.low < s.mid && s.mid < s.high); assert.equal(s.oneIn, 14);
  A.EVIDENCE.forEach(e => assert.ok(e[2] < e[1] && e[1] < e[3], e[0]));
});
