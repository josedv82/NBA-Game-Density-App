/* Win chance, what if: other minutes for the players and what that does to the
   win chance. Run with: node --test web/tests/*.test.js */
const test = require("node:test"), assert = require("node:assert");
const a = require("../app.js");

/* id, name, score, likely range, usual minutes, weight, value, out, samples */
const row = (id, usual, value, out) => [id, "Player " + id, 75, 74, 76, usual, usual, value, out ? 1 : 0, [value - 1, value + 1]];
const team = (s, star) => [star, 0, 0, 0, 0, 0, 0, 0].map((v, i) => a.readPlayer(row(s + i, 30, v, i === 7)));
const names = ["Home minutes unavailable", "Away minutes unavailable", "Availability advantage (minutes)", "Players out, difference",
  "Elo difference (incl. home advantage)", "Elo difference x availability advantage"];
const model = { start: 0.24, trees: [[0, 50, 1, 0.1, -0.1]] };
const game = [0, [30, 30, 0, 0, 100, 0], 0.3, [0, 0, 0, 0], []];
const file = () => ({ slope: 0.1, slopes: [0.09, 0.11], games: { g: { low: -3, home: team("h", 8), away: team("a", 0) } } });
const near = (x, y) => assert.ok(Math.abs(x - y) < 1e-9, x + " is not " + y);
const odds = (p) => Math.log(p / (1 - p));

test("what if: with nothing changed it is the win chance of the model", () => {
  const r = a.whatIfChance(names, model, game, file(), "g", {});
  near(odds(r.chance), 0.4);
  assert.equal(r.draws.length, 2);
  r.draws.forEach((d) => near(d, r.chance));
});
test("what if: a lineup is the average of the players by minutes, times five", () => {
  /* seven players of 30 minutes, the eighth is out */
  near(a.lineupStrength(team("h", 8), -3, {}), 5 * 8 * 30 / 210);
  /* without the star: 180 minutes left, so 20 for the bench */
  near(a.lineupStrength(team("h", 8), -3, { h0: 0 }), 5 * 20 * -3 / 200);
});
test("what if: less of the star always lowers the lineup, and his usual minutes change nothing", () => {
  const p = team("h", 8), at = (m) => a.lineupStrength(p, -3, { h0: m });
  for (let m = 2; m <= 44; m += 2) assert.ok(at(m) > at(m - 2), m + " minutes");
  near(at(30), a.lineupStrength(p, -3, {}));
});
test("what if: minutes that are lost count as missing in the model's own inputs", () => {
  const teams = file().games.g;
  const v = a.whatIfValues(names, game[1], teams, { h0: 0 });
  assert.deepEqual(v, [60, 30, -30, -1, 100, -3]);
  assert.deepEqual(a.whatIfValues(names, game[1], teams, { h0: 20 }).slice(0, 4), [40, 30, -10, 0]);
  /* the player who was out comes back */
  assert.deepEqual(a.whatIfValues(names, game[1], teams, { h7: 30 }).slice(0, 4), [0, 30, 30, 1]);
  assert.deepEqual(game[1], [30, 30, 0, 0, 100, 0]);
});
test("what if: the star out costs the home team, and the samples are around it", () => {
  const r = a.whatIfChance(names, model, game, file(), "g", { h0: 0 });
  near(odds(r.chance), 0.3 - 0.1 + 0.1 * (-1.5 - 5 * 8 * 30 / 210));
  assert.ok(Math.min(...r.draws) < r.chance && Math.max(...r.draws) > r.chance);
});
test("the ring of a score is an arc that starts at the top", () => {
  assert.equal(a.ringArc(24, 20, 0, 25), "M24.00 4.00A20 20 0 0 1 44.00 24.00");
  assert.match(a.ringArc(24, 20, 0, 80), / 0 1 1 /);
});
