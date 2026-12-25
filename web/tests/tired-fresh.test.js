const { test } = require("node:test");
const assert = require("node:assert/strict");
const A = require("../app.js");
const fs = require("node:fs"), path = require("node:path");
const rows = JSON.parse(fs.readFileSync(path.join(__dirname, "fixture-2026-12-24.json"), "utf8")).rows.map(r => ({
  team:r[0], opponent:r[1], game_date_local:r[2], is_home:!!r[3], is_neutral_site:!!r[4], venue_city:r[5],
  venue_lat:r[6], venue_lon:r[7], venue_elevation_m:r[8], score_for:r[9], score_against:r[10],
  travel_distance_km:r[11], tz_offset_change_hours:r[12], season_phase:"regular" }));
const season = A.computeSeason(A.regularSeasonOnly(rows), A.DEFAULT_WEIGHTS, 7);

test("tired and fresh: only the day before counts", () => {
  assert.deepEqual(["3IN4-B2B","B2B","3IN4","1","2","3+"].map(A.isTired), [true, true, false, false, false, false]);
  assert.equal(A.nightOf({ profile:"B2B", oppProfile:"3+" }), "tired");
  assert.equal(A.nightOf({ profile:"3IN4", oppProfile:"3IN4-B2B" }), "fresh");
  assert.equal(A.nightOf({ profile:"B2B", oppProfile:"3IN4-B2B" }), null);
  assert.equal(A.nightOf({ profile:"1", oppProfile:"3+" }), null);
  assert.equal(A.nightOf({ profile:"B2B", oppProfile:null }), null);
});
test("the cost comes from the results table", () => {
  assert.equal(A.nightCost("3IN4-B2B"), 2.7); assert.equal(A.nightCost("B2B"), 2); assert.equal(A.nightCost("3IN4"), 0);
});
test("one team's tired night is the other team's fresh night", () => {
  const t = A.nightTable(season.byTeam, "all"), sum = k => t.reduce((s, r) => s + r[k], 0);
  assert.equal(t.length, 30); assert.equal(sum("tired"), sum("fresh")); assert.ok(Math.abs(sum("points")) < 0.01);
});
test("played and still to come add up to the season", () => {
  Object.keys(season.byTeam).forEach(t => {
    const [a, p, l] = ["all", "played", "left"].map(s => A.nightCounts(season.byTeam[t], s));
    assert.equal(a.tired, p.tired + l.tired); assert.equal(a.fresh, p.fresh + l.fresh);
    assert.ok(Math.abs(a.points - p.points - l.points) < 0.01);
  });
});
test("signs", () => { assert.deepEqual([A.signed(3.2), A.signed(-2), A.signed(-0.3)], ["+3", "\u22122", "0"]); });

/* Just back. Team DEN plays every second day from 1 December. */
const days = Array.from({ length: 12 }, (_, i) => "2026-12-" + String(1 + 2 * i).padStart(2, "0"));
const logs = (id, name, skip, minutes = 30, team = () => "DEN") => days.filter((d, i) => !skip.includes(i))
  .map(d => ({ player_id: id, player_name: name, team: team(d), date: d, minutes }));
const out = (player, first, last, reason, status = "Out") => ({ player, status, reason, first_seen: first, last_seen: last });
const base = logs("0", "Always There", []);
test("just back: missed two games with an injury, then played", () => {
  const r = A.justBack([...base, ...logs("1", "José Ankle Jr.", [6, 7])],
    { DEN: [out("Jose Ankle", days[6], days[7], "Injury/Illness - Left Ankle Sprain")] }, "2026-12-24");
  assert.deepEqual(r.players, [{ player_id: "1", player: "José Ankle Jr.", team: "DEN", reason: "Left Ankle Sprain",
    missed: 2, back: days[8], games: 4, times: 1 }]);
});
test("not just back: illness, rest, few minutes, not listed, over a week, still away", () => {
  const e = (n, reason, status) => out(n, days[6], days[7], reason, status);
  const events = { DEN: [e("Ill", "Injury/Illness - Illness"), e("Managed", "Injury/Illness - Left Knee Injury Management"),
    e("Bench", "Injury/Illness - Left Ankle Sprain"), e("Doubt", "Injury/Illness - Left Ankle Sprain", "Doubtful"),
    out("Long", days[4], days[8], "Injury/Illness - Left Ankle Sprain"), out("Away", days[8], days[8], "Injury/Illness - Left Ankle Sprain")] };
  const all = [...base, ...logs("1", "Ill", [6, 7]), ...logs("2", "Managed", [6, 7]), ...logs("3", "Bench", [6, 7], 9),
    ...logs("4", "Doubt", [6, 7]), ...logs("5", "Nobody Listed", [6, 7]), ...logs("6", "Long", [4, 5, 6, 7, 8]),
    ...logs("7", "Away", [8, 10, 11])];
  assert.deepEqual(A.justBack(all, events, "2026-12-24").players, []);
});
test("just back: gone after four weeks", () => {
  const all = [...base, ...logs("1", "Ankle", [2])], ev = { DEN: [out("Ankle", days[2], days[2], "Injury/Illness - Left Ankle Sprain")] };
  assert.equal(A.justBack(all, ev, "2026-12-31").players.length, 1);
  assert.equal(A.justBack(all, ev, "2027-01-01").players.length, 0);
});
test("a traded player belongs to the team of his last game", () => {
  const r = A.justBack([...base, ...logs("1", "Moved", [], 30, d => d < "2026-12-10" ? "DEN" : "LAC")], { DEN: [], LAC: [] }, "2026-12-24");
  assert.deepEqual(r.movedTo, { 1: { team: "LAC", name: "Moved" } });
});
test("one player, two spellings", () => {
  [["Jimmy Butler", "Jimmy Butler III"], ["Luka Doncic", "Luka Dončić"], ["Yang Hansen", "Hansen Yang"], ["Nicolas Claxton", "Nic Claxton"],
   ["Shai Gilgeous Alexander", "Shai Gilgeous-Alexander"], ["R.J. Barrett", "RJ Barrett"]].forEach(p => assert.equal(A.playerKey(p[0]), A.playerKey(p[1]), p[0]));
});
