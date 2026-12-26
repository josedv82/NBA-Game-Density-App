const { test } = require("node:test");
const assert = require("node:assert/strict");
const A = require("../app.js");

/* Golden State, December 2026, shortened. */
const p = (player_id, player, status, more = {}) => ({ player_id, player, status, reason: "Knee Surgery",
  type: "injury", out_since: status === "Out" ? "2026-10-21" : null, missed_before: status === "Out" ? 0 : null, ...more });
const report = (date, players, more = {}) => ({ date, team: "GSW", filed: true, report_time: date + "T23:30:00Z", players, ...more });
const moody = (n) => p("11", "Moses Moody", "Out", { missed_before: n });
const reports = [
  report("2026-12-18", [moody(27), p("30", "Stephen Curry", "Out", { reason: "Right Elbow", out_since: "2026-12-18" })]),
  report("2026-12-20", [moody(28), p("30", "Stephen Curry", "Out", { reason: "Right Elbow", out_since: "2026-12-18", missed_before: 1 })]),
  report("2026-12-23", [moody(29), p("30", "Stephen Curry", "Available"), p("77", "Two Way", "Out", { type: "g_league" })]),
  report("2026-12-25", [], { filed: false })];
const names = (list) => list.map((x) => x.player);

test("a player who is out all season is on every list", () => {
  reports.slice(0, 3).forEach((r) => assert.ok(names(A.listedPlayers(r)).includes("Moses Moody")));
});
test("questionable in the morning, played at night: not out", () => {
  assert.deepEqual(names(A.listedPlayers(reports[2])), ["Moses Moody"]);
});
test("the list of a game that has not been filed is the one before, and says so", () => {
  const f = A.reportFor(reports, "2026-12-25", false);
  assert.equal(f.own, false); assert.equal(f.report.date, "2026-12-23");
  assert.equal(A.reportFor(reports).report.date, "2026-12-23");
});
test("a played game only has its own list", () => {
  assert.equal(A.reportFor(reports, "2026-12-20", true).own, true);
  assert.equal(A.reportFor(reports, "2026-12-22", true), null);
  assert.equal(A.reportFor([], "2026-12-22", false), null);
});
test("order: out before in doubt, the longest absence first", () => {
  const r = report("2026-12-25", [p("1", "A", "Probable"), p("2", "B", "Questionable"), p("3", "C", "Out", { missed_before: 2 }),
    p("4", "D", "Out", { missed_before: 9 }), p("5", "E", "Doubtful"), p("6", "F", "Available")]);
  assert.deepEqual(names(A.listedPlayers(r)), ["D", "C", "E", "B", "A"]);
  assert.equal(A.availabilityTotal(A.listedPlayers(r)), 3.5); // probable counts nothing
});
test("absences: runs of games, without the G League", () => {
  assert.deepEqual(A.absences(reports).map((a) => [a.player, a.first, a.last, a.games]),
    [["Moses Moody", "2026-12-18", "2026-12-23", 3], ["Stephen Curry", "2026-12-18", "2026-12-20", 2]]);
});
test("back in the last 31 days: only absences that are over", () => {
  assert.deepEqual(names(A.recentAbsences(reports, reports[2])), ["Stephen Curry"]);
  assert.deepEqual(A.recentAbsences(reports, reports[1]), []);
});
test("a newer version of the same game replaces the old one", () => {
  const fresh = report("2026-12-25", [moody(30)], { report_time: "2026-12-25T20:00:00Z" });
  const now = A.withNewer(reports, fresh);
  assert.equal(now.length, 4); assert.equal(A.reportFor(now, "2026-12-25").own, true);
  assert.equal(A.withNewer(now, { ...fresh, report_time: "2026-12-25T18:00:00Z" }), now); // older: nothing changes
  assert.equal(A.withNewer(now, reports[3]), now); // not filed: nothing changes
  assert.equal(A.withNewer(now, undefined), now);
});
test("only the team's own games of this season", () => {
  const rows = [{ game_date_local: "2026-12-20" }, { game_date_local: "2026-12-23" }];
  assert.deepEqual(A.teamReports([...reports].reverse(), rows).map((r) => r.date), ["2026-12-20", "2026-12-23"]);
});
test("season over: every game is in the past", () => {
  const rows = [{ game_date_local: "2026-04-10" }, { game_date_local: "2026-04-12" }];
  assert.equal(A.seasonOver(rows, "2026-12-26"), true);
  assert.equal(A.seasonOver(rows, "2026-04-12"), false);
  assert.equal(A.seasonOver([], "2026-04-12"), false);
});
