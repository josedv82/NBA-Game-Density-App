/* Injury history: which absences count and for how long.
   Run with: node --test web/tests/*.test.js */
const test = require("node:test"), assert = require("node:assert");
const a = require("../app.js");

/* DEN plays every second day in November and December 2026 */
const days = Array.from({ length: 30 }, (_, i) => new Date(Date.UTC(2026, 10, 1 + 2 * i)).toISOString().slice(0, 10));
const play = (id, skip) => days.filter((d) => !skip.includes(d)).map((date) => ({ player_id: id, player: "P" + id, team: "DEN", date, minutes: 30 }));
const out = (id, on, reason) => ({ DEN: on.map((date) => ({ date, filed: true, players: [{ player_id: id, player: "P" + id, status: "Out", type: "injury", reason: reason || "Left Ankle Sprain" }] })) });
const run = (skip, reason) => a.injuryAbsences(play(1, skip).concat(play(2, [])), out(1, skip, reason));

test("history: an absence goes from the last game before it to the day he plays again", () => {
  const r = run(days.slice(10, 12));
  assert.deepEqual(r, { 1: [{ last: days[9], first: days[10], back: days[12], seen: days[11], games: 2, reason: "Left Ankle Sprain" }] });
  assert.equal(a.isLongInjury(r[1][0]), false);
  assert.equal(a.isLongInjury(run(days.slice(10, 14))[1][0]), true);
});
test("history: a player who starts the season out, or never plays, counts too", () => {
  const r = run(days.slice(0, 8));
  assert.deepEqual([r[1][0].last, r[1][0].first, r[1][0].back], [null, days[0], days[8]]);
  assert.equal(a.isLongInjury(r[1][0]), true);
  const never = a.injuryAbsences(play(2, []), out(1, days));
  assert.equal(never[1].length, 1);
  assert.equal(a.isLongInjury(never[1][0]), true);
});
test("history: illness never counts, injury management only when it is long", () => {
  assert.deepEqual(run(days.slice(10, 20), "Illness"), {});
  assert.deepEqual(run(days.slice(10, 12), "Left Knee Injury Management"), {});
  assert.equal(run(days.slice(10, 20), "Left Achilles Tendon Injury Recovery")[1].length, 1);
});
test("history: short ones for four weeks, long ones for the season", () => {
  const short = { last: "2026-11-27", first: "2026-11-29", back: "2026-12-01" }, long = { last: "2026-11-01", first: "2026-11-03", back: "2026-11-20" };
  assert.deepEqual(a.injuryHistory([long, short], "2026-12-25", 2), { recent: 1, season: 1, last: 2 });
  assert.deepEqual(a.injuryHistory([long, short], "2026-12-26"), { recent: 0, season: 1, last: 0 });
  assert.deepEqual(a.injuryHistory(undefined, "2026-12-26", 0), { recent: 0, season: 0, last: 0 });
});
test("history: a player who is out now counts once it is more than a week", () => {
  const now = (seen) => a.injuryHistory([{ last: "2026-12-10", first: "2026-12-12", back: null, seen }], "2026-12-19", 0);
  assert.deepEqual(now("2026-12-17"), { recent: 0, season: 0, last: 0 });
  assert.deepEqual(now("2026-12-18"), { recent: 0, season: 1, last: 0 });
});
test("absences: the words the report used most, and injury management only if there is nothing else", () => {
  const skip = days.slice(10, 15), words = ["Left Knee Injury Management", "Left Knee Soreness", "Left Knee Bone Bruise", "Left Knee Bone Bruise", "Left Knee Injury Management"];
  const reports = { DEN: skip.map((d, i) => out(1, [d], words[i]).DEN[0]) };
  const x = a.injuryAbsences(play(1, skip).concat(play(2, [])), reports)[1][0];
  assert.deepEqual([x.reason, x.games], ["Left Knee Bone Bruise", 5]);
});
test("absences: traded while he was out, the games of both teams count", () => {
  const skip = days.slice(10, 16), other = play(3, []).map((l) => Object.assign({}, l, { team: "UTA" }));
  const mine = play(1, skip).map((l) => l.date > skip[5] ? Object.assign({}, l, { team: "UTA" }) : l);
  const r = a.injuryAbsences(mine.concat(play(2, []), other), { DEN: out(1, skip.slice(0, 3)).DEN, UTA: out(1, skip.slice(3)).DEN });
  assert.equal(r[1].length, 1);
  assert.equal(r[1][0].games, 6);
});
test("body: the report's words go to the right part and side", () => {
  const p = (r) => { const x = a.bodyPart(r); return x && x.part + x.side; };
  assert.deepEqual(["Left Hamstring Strain", "Right Achilles Tendon Tear", "Right Patellofemoral Pain Syndrome", "Left Soleus Strain", "Right Oblique Tear", "Low Back Spasms",
    "Mid / Upper Back Spasm", "Bilateral Knee Soreness", "Right Lower Leg Fracture", "Concussion Protocol", "Left Thumb Sprain", "Left Groin Strain", "Surgical Recovery"].map(p),
  ["hamstringL", "achillesR", "kneeR", "calfL", "abdomen", "lowback", "upperback", "knee", "shinR", "head", "handL", "hipL", null]);
});
test("body: without a side it counts for both, and every part is on the map", () => {
  const row = (reason, games) => a.readAbsence([2026, "2026-11-01", "2026-11-03", "2026-11-05", "2026-11-03", games, reason]);
  const both = row("Bilateral Knee Soreness", 1), left = row("Left Knee Sprain", 4);
  assert.deepEqual(a.byPart([both, left, row("Low Back Spasms", 2)]), { kneeL: { games: 5, times: 2 }, kneeR: { games: 1, times: 1 }, lowback: { games: 2, times: 1 } });
  assert.ok(a.aboutPart(both, "kneeR") && a.aboutPart(left, "kneeL") && !a.aboutPart(left, "kneeR"));
  assert.equal(left.long, false);
  assert.equal(a.readAbsence([2026, "2026-11-01", "2026-11-03", "2026-11-09", "2026-11-07", 3, "Left Knee Sprain"]).long, true);
});
