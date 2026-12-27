/* Win chance, step by step: the walk through the model and its questions in
   plain words. Run with: node --test web/tests/*.test.js */
const test = require("node:test"), assert = require("node:assert");
const a = require("../app.js");

/* A model of two steps. Input 0 is home rest, input 1 the scoring margin. */
const factors = [["Home rest (days)", "", 0], ["Scoring margin difference", "", 0]];
const file = { models: [{ start: 0, trees: [
  [0, 1, 1, [1, -2.5, 0, -0.3, -0.1], [1, 4, 0, 0.1, 0.4]],
  [1, 0, 0, -0.2, 0.2]] }],
  games: { played: [0, [2, 5.5]], opener: [0, [null, null]] } };

test("steps: every step adds its answer to the chance", () => {
  const w = a.walkSteps(file, factors, "played");
  assert.equal(w.start, 0.5);
  assert.equal(w.steps.length, 2);
  assert.equal(w.steps[0].asked.length, 2);
  assert.equal(w.steps[1].asked.length, 1);
  assert.ok(Math.abs(w.steps[0].chance - 1 / (1 + Math.exp(-0.4))) < 1e-12);
  assert.ok(Math.abs(w.steps[1].chance - 1 / (1 + Math.exp(-0.6))) < 1e-12);
});
test("steps: a number that is not known goes to the side the model uses", () => {
  const w = a.walkSteps(file, factors, "opener");
  assert.ok(Math.abs(w.steps[0].chance - 1 / (1 + Math.exp(0.1))) < 1e-12);
  const q = a.stepWords(w.steps[0].asked[0], "Denver", "Utah");
  assert.equal(q.yes, null);
  assert.equal(q.fact, "Not known yet");
});
test("steps: no file or no game gives nothing", () => {
  assert.equal(a.walkSteps(null, factors, "played"), null);
  assert.equal(a.walkSteps(file, factors, "other"), null);
});
const say = (key, limit, value) => a.stepWords({ key, limit, value, below: value < limit }, "Atlanta", "Detroit");
test("steps: the question names the right team and the fact fits the answer", () => {
  assert.deepEqual(say("Scoring margin difference", -7.05, -2), { q: "Is Detroit’s scoring margin over 7.0 points better?", yes: false, fact: "Detroit by 2.0 points" });
  assert.deepEqual(say("Scoring margin difference", 5, 5.9), { q: "Is Atlanta’s scoring margin at least 5.0 points better?", yes: true, fact: "Atlanta by 5.9 points" });
  /* this one is away minus home */
  assert.deepEqual(say("Availability advantage (minutes)", -17, -51), { q: "Are Atlanta’s absences worth over 17 min a game more?", yes: true, fact: "Atlanta by 51 min" });
  assert.deepEqual(say("Away 3-in-4", 1, 1), { q: "Is this Detroit’s third game in four days?", yes: true, fact: "" });
  assert.deepEqual(say("Home win % before", 0.38, 0.61), { q: "Has Atlanta won 38% or more of its games?", yes: true, fact: "61%" });
  assert.deepEqual(say("Rest advantage (days)", 0, 0), { q: "Has Atlanta had as much rest, or more?", yes: true, fact: "The same" });
});
test("steps: a No never stands next to the same number", () => {
  assert.deepEqual(a.roundPair(14.67, 9.2), [15, 9, 0]);
  const [limit, value] = a.roundPair(14.67, 14.55);
  assert.ok(value < limit);
});
test("steps: the same question twice in a step says how the second differs", () => {
  const ask = (limit) => ({ key: "Elo difference x availability advantage", limit, value: 1, below: 1 < limit });
  const w = a.askedWords([ask(1.5), ask(0.6)], "Atlanta", "Detroit");
  assert.deepEqual(w.map((x) => [x.q, x.yes]), [["Is the stronger team missing clearly less?", false], ["Or by a smaller margin?", true]]);
});
test("steps: an input without words of its own still gets a question", () => {
  assert.equal(say("Something new", 3, 4).q, "Something new: 3 or more?");
});
