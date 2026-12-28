/* Win chance, step by step: the walk through the model and its questions in
   plain words. Run with: node --test web/tests/*.test.js */
const test = require("node:test"), assert = require("node:assert");
const a = require("../app.js");

/* A model of two steps. Input 0 is home rest, input 1 the scoring margin. */
const factors = [["Home rest (days)", "", 0], ["Scoring margin difference", "", 0]];
const file = { models: [{ start: 0, trees: [
  [0, 1, 1, [1, -2.5, 0, -0.3, -0.1], [1, 4, 0, 0.1, 0.4]],
  [1, 0, 0, -0.2, 0.2]] }],
  /* which model, inputs, start of the small steps, four big questions, topics */
  games: { played: [0, [2, 5.5], 0.5, [0.2, 0.4, 0, -0.1], [0, 0.6, 0, 0, 0, 0, 0]],
    opener: [0, [null, null], 0, [0, 0, 0, 0], [0, 0, 0, 0, 0, 0, 0]], old: [0, [2, 5.5]] } };

test("steps: every step adds its answer to the chance", () => {
  const w = a.walkSteps(file, factors, "played");
  assert.equal(w.start, 0.5);
  assert.equal(w.steps.length, 2);
  assert.equal(w.steps[0].asked.length, 2);
  assert.equal(w.steps[1].asked.length, 1);
  assert.ok(Math.abs(w.steps[0].chance - 1 / (1 + Math.exp(-0.9))) < 1e-12);
  assert.ok(Math.abs(w.steps[1].chance - 1 / (1 + Math.exp(-1.1))) < 1e-12);
});
test("steps: the big questions come first and end where the small steps begin", () => {
  const w = a.walkSteps(file, factors, "played");
  assert.equal(w.first.length, 4);
  assert.ok(Math.abs(w.first[1] - 1 / (1 + Math.exp(-0.6))) < 1e-12);
  assert.ok(Math.abs(w.first[3] - 1 / (1 + Math.exp(-0.5))) < 1e-12);
  /* a file from before the big questions: the card then says there are no steps */
  assert.equal(a.walkSteps(file, factors, "old").first.length, 0);
});
test("steps: the big questions in words", () => {
  const names = ["Players available, difference (points)", "Scoring margin difference", "Home back-to-back", "Away back-to-back", "Home Elo (model)", "Away Elo (model)"];
  const say = (values) => a.moveWords(names, [0, values], "Denver", "Utah").map((w) => w[2]);
  assert.deepEqual(say([-1.24, 3, 0, 1, 1550, 1500]), ["Denver is stronger, by 50 Elo.",
    "Utah has the better players available, by 1.2 points a game.", "Denver has the better scoring margin, by 3.0 points a game.", "Only Utah did."]);
  assert.deepEqual(say([null, null, 1, 1, 1500, 1500]), ["Both teams are the same here.", "Not known yet. The model then leans a little to the home team.", "Not known yet.", "Both teams did."]);
});
test("steps: the corrections add up the steps by the topic of their first question", () => {
  const w = a.walkSteps(file, factors, "played"), c = a.stepCorrections(w, 5), end = w.steps[1].chance;
  assert.deepEqual(c.all.map((x) => [x.name, x.times]), [["rest", 1], ["past results", 1]]);
  assert.ok(Math.abs(c.all[0].push - 0.4) < 1e-9 && Math.abs(c.all[1].push - 0.2) < 1e-9);
  assert.ok(Math.abs(c.list[1].chance - end) < 1e-12);
  /* one place, the other is added up in "rest"; the end stays the same */
  const s = a.stepCorrections(w, 1).list;
  assert.equal(s.length, 2);
  assert.equal(s[1].rest, 1);
  assert.ok(Math.abs(s[1].chance - end) < 1e-12);
});
test("steps: a repeated question counts once, with the closest limit on each side", () => {
  const tree = (limit, no, yes) => [1, limit, 0, no, yes];
  const m = { models: [{ start: 0, trees: [tree(17, -0.1, 0.1), tree(30, -0.1, 0.1), tree(2, -0.1, 0.3), tree(-4, 0, 0.1)] }], games: { g: [0, [2, 5.5], 0, [0, 0, 0, 0], []] } };
  const c = a.stepCorrections(a.walkSteps(m, factors, "g"), 5).all;
  assert.equal(c.length, 1);
  assert.equal(c[0].times, 4);
  assert.ok(Math.abs(c[0].push - 0.2) < 1e-9);
  assert.deepEqual(c[0].asked.map((x) => [x.limit, x.below]), [[2, false], [17, true]]);
});
test("steps: every input has the topic it has in the model repo", () => {
  const t = (k) => a.stepTopic(k);
  assert.deepEqual(["Availability advantage (minutes)", "Players out, difference", "Elo difference x availability advantage", "Home minutes unavailable"].map(t), Array(4).fill("missing players"));
  assert.deepEqual(["Home rest (days)", "Rest advantage (days)", "Away back-to-back", "Elo difference x rest advantage", "Win % difference x rest advantage"].map(t), Array(5).fill("rest"));
  assert.deepEqual(["Travel advantage (1,000 km)", "Home time-zone change (hrs)", "Travel previous 7 days, difference (1,000 km)", "Rest advantage x travel advantage"].map(t), Array(4).fill("travel"));
  assert.deepEqual(["Games previous 7 days, difference", "Back-to-backs previous 14 days, difference", "Away 3-in-4"].map(t), Array(3).fill("recent games"));
  assert.deepEqual(["Win % difference", "Home streak", "Last-10 win % difference", "Scoring margin difference", "Win % difference x streak difference"].map(t), Array(5).fill("past results"));
  assert.deepEqual(["Home Elo (model)", "Elo difference (incl. home advantage)"].map(t), Array(2).fill("team strength"));
  assert.deepEqual(["Venue elevation (1,000 m)", "High-altitude venue", "Neutral site"].map(t), Array(3).fill("the arena"));
});
test("steps: small changes are never called zero", () => {
  assert.equal(a.moveWord(51.78, 51.76, "San Antonio"), "So San Antonio goes down by less than 0.1 points.");
  assert.equal(a.moveWord(47.8, 53.04, "San Antonio"), "So San Antonio goes up from 47.8% to 53.0%.");
  assert.equal(a.moveWord(53, 53, "San Antonio"), "So nothing changes.");
  assert.equal(a.pointsWords(-0.02), "less than 0.1 points");
  assert.equal(a.pointsWords(1.02), "1.0 point");
});
test("steps: the game in short", () => {
  const facts = ["San Antonio is stronger, by 40 Elo.", "Both teams are the same here.", "San Antonio has the better scoring margin, by 3.1 points a game.", "Neither team did."];
  assert.deepEqual(a.winStory({ start: 44, moves: [2.2, 0.1, 5.4, 0], facts, fix: -1.9, about: "absences", end: 50 }, "San Antonio", "New York", "New York"), [
    "New York starts at 56% and San Antonio at 44%, because the home team wins more often.",
    "What counts most after that: San Antonio has the better scoring margin, by 3.1 points a game. That adds 5 points to San Antonio’s win chance.",
    "Team strength adds 2 points.",
    "The small corrections at the end give New York 2 points, and the biggest one is about absences.",
    "That makes 50% for San Antonio."]);
});
test("steps: in short, a back-to-back costs the team that played", () => {
  const s = a.winStory({ start: 56, moves: [0.1, 1, 0, 6], facts: ["", "", "", "Only Golden State did."], fix: 0.1, about: "rest", end: 63 }, "Phoenix", "Golden State", "Phoenix");
  assert.equal(s[1], "What counts most after that: only Golden State played yesterday. That adds 6 points to Phoenix’s win chance.");
  const t = a.winStory({ start: 56, moves: [-9, 0, 0, 6], facts: ["Golden State is stronger, by 90 Elo.", "", "", "Only Golden State did."], fix: 0.1, about: "rest", end: 53 }, "Phoenix", "Golden State", "Phoenix");
  assert.equal(t[2], "The back-to-back costs Golden State 6 points.");
  assert.equal(t[3], "The small corrections at the end change almost nothing.");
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
  assert.deepEqual(say("Availability advantage (minutes)", -17, -51), { q: "Do Atlanta’s missing players usually play over 17 min more than Detroit’s?", yes: true, fact: "Atlanta by 51 min" });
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
