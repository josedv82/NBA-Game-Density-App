/* The comparison marks, the win-chance reasons in plain words, and the
   files the page loads. Run with: node --test web/tests/*.test.js */
const test = require("node:test"), assert = require("node:assert"), fs = require("fs"), path = require("path");
const a = require("../app.js");
const L = a.COMPARE_LEVEL;

test("comparison: small differences are level", () => {
  assert.equal(a.compareHarder(556, 560, { level: L.travel }), null);
  assert.equal(a.compareHarder(0, 1521, { level: L.travel }), "b");
  assert.equal(a.compareHarder(7, 8, { level: L.fortnight }), null);
  assert.equal(a.compareHarder(6, 8, { level: L.fortnight }), "b");
  assert.equal(a.compareHarder(1520, 1496, { level: L.elo }), null);
  assert.equal(a.compareHarder(0.571, 0.5, { level: L.winRate }), "a");
  assert.equal(a.compareHarder(0, 1, { level: L.rest, lowerBetter: true }), "a");
});
const say = (name, v) => a.plainFactor(name, v, "Golden State", "Denver");
test("reasons: the words name the right team", () => {
  assert.deepEqual(say("Availability advantage (minutes)", -116.6), ["Golden State has more absences", "117 min a game more"]);
  assert.deepEqual(say("Availability advantage (minutes)", 20), ["Denver has more absences", "20 min a game more"]);
  assert.deepEqual(say("Elo difference (incl. home advantage)", -72.67), ["Denver is stronger", "73 Elo, with home court"]);
  assert.deepEqual(say("Scoring margin difference", 1), ["Golden State has the better margin", "1 point a game"]);
  assert.deepEqual(say("Travel advantage (1,000 km)", 1.2), ["Denver travelled further", "1,200 km more"]);
  assert.deepEqual(say("Rest advantage (days)", 0), ["Same rest", ""]);
  assert.deepEqual(say("Away rest (days)", 0), ["Denver\u2019s rest", "played the day before"]);
  assert.deepEqual(say("Away time-zone change (hrs)", -3), ["Denver changed time zone", "3 hours west"]);
  assert.deepEqual(say("Home Elo (model)", null), ["Golden State\u2019s strength", "not known yet"]);
  assert.equal(say("Something new", 1), null); // keeps the name of the feed
  assert.equal(a.plainFactor("Home rest (days)", 2, "LA Lakers", "Denver")[0], "LA Lakers\u2019 rest");
});
test("reasons: every factor of the model has words, for any value", () => {
  const names = ["Rest advantage (days)", "Home rest (days)", "Away rest (days)", "Home back-to-back", "Away back-to-back",
    "Home travel into game (1,000 km)", "Away travel into game (1,000 km)", "Travel advantage (1,000 km)", "Home time-zone change (hrs)",
    "Away time-zone change (hrs)", "Time-zone advantage (hrs)", "Games previous 7 days, difference", "Games previous 14 days, difference",
    "Back-to-backs previous 14 days, difference", "Travel previous 7 days, difference (1,000 km)", "Travel previous 14 days, difference (1,000 km)",
    "Home 3-in-4", "Away 3-in-4", "Home 4-in-6", "Away 4-in-6", "Venue elevation (1,000 m)", "Home elevation change (1,000 m)",
    "Away elevation change (1,000 m)", "High-altitude venue", "Neutral site", "Home win % before", "Away win % before", "Win % difference",
    "Home streak", "Away streak", "Streak difference", "Last-10 win % difference", "Scoring margin difference", "Home Elo (model)",
    "Away Elo (model)", "Elo difference (incl. home advantage)", "Home minutes unavailable", "Away minutes unavailable",
    "Availability advantage (minutes)", "Players out, difference", "Elo difference x rest advantage", "Win % difference x rest advantage",
    "Elo difference x availability advantage", "Rest advantage x travel advantage", "Win % difference x streak difference"];
  assert.equal(names.length, 45);
  for (const n of names) for (const v of [null, 0, 1, -1, 0.5, -2.4, 140]) {
    const w = say(n, v);
    assert.ok(w && w[0] && typeof w[1] === "string", n);
    assert.ok(w[0].length <= 40 && w[1].length <= 28, "too long for the left column: " + w); // two short lines on a phone
    assert.doesNotMatch(w.join(" "), /undefined|NaN|null|difference| x /, n + " " + v);
  }
});
test("reasons: the five longest arrows, whatever the direction", () => {
  const rows = [0.3, 0.1, 0.02, 0.01, -0.01, -0.05, -0.2, -0.4].map(shap => ({ shap }));
  assert.deepEqual(a.mainFactors(rows).map(r => r.shap), [-0.4, 0.3, -0.2, 0.1, -0.05]);
  assert.equal(a.mainFactors(rows.slice(0, 3)).length, 3);
});
test("colours: no team, line or bar uses red or blue as its own colour", () => {
  const css = fs.readFileSync(path.join(__dirname, "../style.css"), "utf8");
  for (const cls of [".force-mine", ".force-theirs", ".win-mine", ".map-route-mine", ".map-route-theirs", ".chart-team", ".chart-opp", ".bar-dark", ".bar-mid"]) {
    const rule = css.slice(css.indexOf(cls + "{")).split("}")[0];
    assert.ok(css.includes(cls + "{"), cls); assert.doesNotMatch(rule, /--red|--blue|a93a26|245a7a/i, cls);
  }
});
