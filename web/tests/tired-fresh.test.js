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
test("what a tired night is worth depends on the teams", () => {
  const row = (tired, kind) => [-8, -4, 0, 4, 8].map(g => Math.round(A.chanceBy(g, tired, kind)));
  assert.deepEqual(row("away", "3IN4-B2B"), [38, 50, 63, 74, 83]);
  assert.deepEqual(row(null), [31, 43, 56, 68, 78]);
  assert.deepEqual(row("home", "3IN4-B2B"), [25, 36, 49, 61, 73]);
  assert.equal(A.tiredSwing(0, "home", "3IN4-B2B"), 7); assert.equal(A.tiredSwing(0, "away", "B2B"), 5);
  assert.equal(A.tiredSwing(20, "home", "B2B"), 1); // a big favourite loses little
});
test("signs", () => { assert.deepEqual([A.signed(3.2), A.signed(-2), A.signed(-0.3)], ["+3", "\u22122", "0"]); });

/* Just back. Team DEN plays every second day from 1 December. */
const days = Array.from({ length: 12 }, (_, i) => "2026-12-" + String(1 + 2 * i).padStart(2, "0"));
const logs = (id, name, skip, minutes = 30, team = () => "DEN") => days.filter((d, i) => !skip.includes(i))
  .map(d => ({ player_id: id, player_name: name, team: team(d), date: d, minutes }));
/* The report of every Denver game: who[i] lists the players of game i. */
const reports = who => ({ DEN: days.map((date, i) => ({ date, filed: true, players: (who[i] || []).map(([player_id, reason, status = "Out", type = "injury"]) =>
  ({ player_id, player: "x", status, reason, type })) })) });
const base = logs("0", "Always There", []);
test("just back: missed two games with an injury, then played", () => {
  const ankle = [["1", "Left Ankle Sprain"]], r = A.justBack([...base, ...logs("1", "José Ankle Jr.", [6, 7])], reports({ 6: ankle, 7: ankle }), "2026-12-24");
  assert.deepEqual(r.players, [{ player_id: "1", player: "José Ankle Jr.", team: "DEN", reason: "Left Ankle Sprain",
    missed: 2, back: days[8], games: 4, times: 1 }]);
});
test("not just back: illness, rest, few minutes, not listed, over a week, still away", () => {
  const sprain = "Left Ankle Sprain", six = [["1", "Illness"], ["2", "Left Knee Injury Management"], ["3", sprain], ["4", sprain, "Doubtful"],
    ["8", "Rest", "Out", "rest"]];
  const all = [...base, ...logs("1", "Ill", [6, 7]), ...logs("2", "Managed", [6, 7]), ...logs("3", "Bench", [6, 7], 9),
    ...logs("4", "Doubt", [6, 7]), ...logs("5", "Nobody Listed", [6, 7]), ...logs("6", "Long", [4, 5, 6, 7, 8]),
    ...logs("7", "Away", [8, 10, 11]), ...logs("8", "Rested", [6])];
  assert.deepEqual(A.justBack(all, reports({ 4: [["6", sprain]], 6: six, 7: six, 8: [["7", sprain]] }), "2026-12-24").players, []);
});
test("just back: gone after four weeks", () => {
  const all = [...base, ...logs("1", "Ankle", [2])], list = reports({ 2: [["1", "Left Ankle Sprain"]] });
  assert.equal(A.justBack(all, list, "2026-12-31").players.length, 1);
  assert.equal(A.justBack(all, list, "2027-01-01").players.length, 0);
});
test("a traded player belongs to the team of his last game", () => {
  const r = A.justBack([...base, ...logs("1", "Moved", [], 30, d => d < "2026-12-10" ? "DEN" : "LAC")], { DEN: [], LAC: [] }, "2026-12-24");
  assert.deepEqual(r.movedTo, { 1: { team: "LAC", name: "Moved" } });
});
