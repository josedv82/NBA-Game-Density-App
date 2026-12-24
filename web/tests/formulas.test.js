"use strict";
const test = require("node:test");
const assert = require("node:assert");
const { deriveProfile, rawIndex, movingIndex, computeSeason,
        restIndex, annotatePlayerLoads, DEFAULT_WEIGHTS, parseDate } =
  require("../app.js");

const D = (...days) => days.map(d => parseDate("2026-01-" + String(d).padStart(2, "0")));

test("profile: opener is 3+", () => {
  assert.equal(deriveProfile(D(1, 3), 0), "3+");
});
test("profile: B2B is rest 0 (next day)", () => {
  assert.equal(deriveProfile(D(1, 2), 1), "B2B");
});
test("profile: 1 / 2 / 3+ rest days", () => {
  assert.equal(deriveProfile(D(1, 3), 1), "1");   // one day off
  assert.equal(deriveProfile(D(1, 4), 1), "2");
  assert.equal(deriveProfile(D(1, 5), 1), "3+");
  assert.equal(deriveProfile(D(1, 10), 1), "3+");
});
test("profile: 3IN4 without B2B (games on days 1, 3, 4 -> rest pattern)", () => {
  // third game day 4, previous day 3 is B2B, so use 1,2,4: rest 1 before game 3
  assert.equal(deriveProfile(D(1, 2, 4), 2), "3IN4");
  assert.equal(deriveProfile(D(1, 3, 4), 2), "3IN4-B2B");
});
test("profile: 3IN4-B2B when third in four is also back-to-back", () => {
  assert.equal(deriveProfile(D(1, 2, 3), 2), "3IN4-B2B");
  assert.equal(deriveProfile(D(1, 3, 4), 2), "3IN4-B2B");
});
test("profile: three games spread over five days is not 3IN4", () => {
  assert.equal(deriveProfile(D(1, 3, 5), 2), "1");
  assert.equal(deriveProfile(D(1, 2, 5), 2), "2");
});

test("raw index sums the six audited factors with default weights", () => {
  const prev = { _ms: parseDate("2026-01-01"), venue_city: "Boston" };
  const g = { _ms: parseDate("2026-01-02"), venue_city: "New York",
              is_home: false, tz_offset_change_hours: 0 };
  // away 2.5 + B2B 4 + elapsed1 5 + travel 2.5 + shift0 1 + neutral 1 = 16
  const f = rawIndex(g, prev, "B2B", DEFAULT_WEIGHTS);
  assert.equal(f.raw, 16);
  assert.equal(f.travelled, true);
});
test("raw index: eastbound 3 zones, home, 3+ rest, no travel", () => {
  const prev = { _ms: parseDate("2026-01-01"), venue_city: "Los Angeles" };
  const g = { _ms: parseDate("2026-01-06"), venue_city: "Los Angeles",
              is_home: true, tz_offset_change_hours: 3 };
  // home 1 + G3d 2 + 5day 1 + travelno 1 + 3east 4 + east 2 = 11
  assert.equal(rawIndex(g, prev, "3+", DEFAULT_WEIGHTS).raw, 11);
});
test("raw index: Brooklyn -> New York is no travel (legacy city)", () => {
  const prev = { _ms: parseDate("2026-01-01"), venue_city: "Brooklyn" };
  const g = { _ms: parseDate("2026-01-03"), venue_city: "New York",
              is_home: false, tz_offset_change_hours: 0 };
  assert.equal(rawIndex(g, prev, "1", DEFAULT_WEIGHTS).travelled, false);
});
test("raw index: opener uses neutral values, shift clamped to 3", () => {
  const g = { _ms: parseDate("2026-01-01"), venue_city: "London",
              is_home: false, tz_offset_change_hours: 5 };
  const prev = { _ms: parseDate("2025-12-28"), venue_city: "Boston" };
  assert.equal(rawIndex(g, prev, "3+", DEFAULT_WEIGHTS).shift, 3);
  const opener = rawIndex(g, null, "3+", DEFAULT_WEIGHTS);
  // away 2.5 + G3d 2 + 5day 1 + travelno 1 + 0neutral 1 + neutral 1
  assert.equal(opener.raw, 8.5);
});

test("moving index: 0-fill then right-aligned mean", () => {
  assert.deepEqual(movingIndex([10, 20, 30, 40], 3), [0, 0, 20, 30]);
  assert.deepEqual(movingIndex([10, 20], 1), [10, 20]);
  assert.deepEqual(movingIndex([10, 20, 25], 2), [0, 15, 22.5]);
});

function game(team, opp, date, home, sf, sa) {
  return { team, opponent: opp, team_name: team, opponent_name: opp,
    game_date_local: date, is_home: home, venue_city: home ? team : opp,
    venue_name: "Arena", venue_lat: 40, venue_lon: -75,
    rest_days_calendar: null, opponent_rest_days: null,
    score_for: sf, score_against: sa,
    travel_distance_km: 0, travel_distance_mi: 0, tz_offset_change_hours: 0 };
}
test("computeSeason normalises 0-100 over the season and mirrors opponent", () => {
  const games = [
    game("AAA", "BBB", "2026-01-01", true, 100, 90),
    game("BBB", "AAA", "2026-01-01", false, 90, 100),
    game("AAA", "BBB", "2026-01-02", false, 95, 99),  // B2B for both
    game("BBB", "AAA", "2026-01-02", true, 99, 95)
  ];
  const { rows } = computeSeason(games, DEFAULT_WEIGHTS, 2);
  const idx = rows.map(r => r.index);
  assert.equal(Math.min(...idx), 0);
  assert.equal(Math.max(...idx), 100);
  const a2 = rows.find(r => r.team === "AAA" && r.game_date_local === "2026-01-02");
  assert.equal(a2.profile, "B2B");
  assert.equal(a2.outcome, "L");
  assert.equal(a2.oppProfile, "B2B");
  assert.equal(a2.oppIndex, rows.find(r => r.team === "BBB" &&
    r.game_date_local === "2026-01-02").index);
  // moving with n=2: first game 0-filled
  const a1 = rows.find(r => r.team === "AAA" && r.game_date_local === "2026-01-01");
  assert.equal(a1.movIndex, 0);
  assert.equal(a2.movIndex, Math.round((a1.index + a2.index) / 2 * 10) / 10);
});

test("restIndex mapping", () => {
  assert.equal(restIndex(0), 5);
  assert.equal(restIndex(1), 4);
  assert.equal(restIndex(2), 3.5);
  assert.equal(restIndex(3), 2);
  assert.equal(restIndex(4), 1.5);
  assert.equal(restIndex(5), 1);
  assert.equal(restIndex(null), 1);
});

test("player load = RestIndex x minutes, normalised 0-100", () => {
  const logs = [
    { player_id: "1", player: "A", game_date: "2026-01-01", minutes: 40, player_rest_days: 0 },
    { player_id: "2", player: "B", game_date: "2026-01-01", minutes: 20, player_rest_days: 2 },
    { player_id: "3", player: "C", game_date: "2026-01-01", minutes: 10, player_rest_days: 5 }
  ];
  annotatePlayerLoads(logs);
  // raw: 200, 70, 10 -> normalised 100, round(60/190,2)*100=32, 0
  assert.equal(logs[0].load, 100);
  assert.equal(logs[1].load, 32);
  assert.equal(logs[2].load, 0);
});
test("player rest derived from previous appearance when absent", () => {
  const logs = [
    { player_id: "1", player: "A", game_date: "2026-01-01", minutes: 30, player_rest_days: null },
    { player_id: "1", player: "A", game_date: "2026-01-02", minutes: 30, player_rest_days: null },
    { player_id: "2", player: "B", game_date: "2026-01-02", minutes: 10, player_rest_days: 3 }
  ];
  annotatePlayerLoads(logs);
  assert.equal(logs[1].player_rest_days, 0);
  assert.equal(logs[1].load, 100); // 5 x 30 is the max raw load
});

const { watchFlags, seasonSummary, calendarWeeks } = require("../app.js");
test("watchFlags: B2B and rest deficit, future only", () => {
  const rows=[
   {_ms:parseDate("2026-01-02"),game_date_local:"2026-01-02",opponent:"BOS",profile:"B2B",restDays:0,oppRestDays:2,index:80},
   {_ms:parseDate("2026-01-05"),game_date_local:"2026-01-05",opponent:"NYK",profile:"1",restDays:1,oppRestDays:3,index:60},
   {_ms:parseDate("2026-01-08"),game_date_local:"2026-01-08",opponent:"MIA",profile:"2",restDays:2,oppRestDays:2,index:40}];
  const f=watchFlags(rows,parseDate("2026-01-03"));
  assert.equal(f.length,1); assert.equal(f[0].restDiff,-2);
});
test("seasonSummary + calendarWeeks", () => {
  const rows=[{_ms:parseDate("2026-01-05"),game_date_local:"2026-01-05",profile:"B2B",restDays:0,oppRestDays:2,index:80,travel_distance_km:100,outcome:"W"},
              {_ms:parseDate("2026-01-07"),game_date_local:"2026-01-07",profile:"1",restDays:1,oppRestDays:1,index:40,travel_distance_km:50,outcome:"L"}];
  const s=seasonSummary(rows); assert.equal(s.avgIndex,60); assert.equal(s.b2b,1); assert.equal(s.travelKm,150);
  const w=calendarWeeks(rows); assert.equal(w.length,1); assert.equal(w[0][0].game.opponent,undefined);
  assert.equal(w[0].filter(d=>d.game).length,2);
});

const { loadMetrics, travelDirection, returnRamp } = require("../app.js");
test("loadMetrics weighted index, ACWR, altitude", () => {
  const logs=[{_ms:parseDate("2026-01-01"),game_date:"2026-01-01",minutes:20},
    {_ms:parseDate("2026-01-29"),game_date:"2026-01-29",minutes:40},
    {_ms:parseDate("2026-02-02"),game_date:"2026-02-02",minutes:30}];
  const rows=[{game_date_local:"2026-01-01",index:50,venue_elevation_m:100},
    {game_date_local:"2026-01-29",index:100,venue_elevation_m:1609},
    {game_date_local:"2026-02-02",index:0,venue_elevation_m:100}];
  const m=loadMetrics(logs,rows);
  assert.equal(m.minutesWeightedIndex,55.6); assert.equal(m.highAltitudeGames,1);
  assert.equal(m.acute7,70);
});
test("travelDirection + returnRamp", () => {
  const td=travelDirection([{tz_offset_change_hours:2,travel_distance_km:1000,tipoff_utc:"2026-01-02T03:00:00Z",venue_lon:-75},
    {tz_offset_change_hours:-1,travel_distance_km:500}]);
  assert.equal(td.eastKm,1000); assert.equal(td.westKm,500); assert.equal(td.netShift,1);
  const logs=[{_ms:parseDate("2026-01-01"),minutes:30},{_ms:parseDate("2026-02-01"),minutes:10},
    {_ms:parseDate("2026-02-03"),minutes:20}];
  const rr=returnRamp(logs,parseDate("2026-02-01"));
  assert.equal(rr.games14,2); assert.equal(rr.mpg14,15); assert.equal(rr.baselineMpg,30);
});

const { annotateEloForm } = require("../app.js");
test("Elo/form prior games only, no leakage", () => {
  const rows=[
   {_ms:parseDate("2026-01-01"),game_date_local:"2026-01-01",team:"AAA",opponent:"BBB",is_home:true,score_for:110,score_against:100},
   {_ms:parseDate("2026-01-01"),game_date_local:"2026-01-01",team:"BBB",opponent:"AAA",is_home:false,score_for:100,score_against:110},
   {_ms:parseDate("2026-01-03"),game_date_local:"2026-01-03",team:"BBB",opponent:"AAA",is_home:true,score_for:null,score_against:null},
   {_ms:parseDate("2026-01-03"),game_date_local:"2026-01-03",team:"AAA",opponent:"BBB",is_home:false,score_for:null,score_against:null}];
  annotateEloForm(rows);
  assert.equal(rows[0].eloBefore,1500); assert.equal(rows[0].winPctBefore,null);
  assert.ok(rows[2].eloBefore<1500); assert.ok(rows[3].eloBefore>1500);
  assert.equal(rows[3].formW,1); assert.equal(rows[3].winPctBefore,1);
});

const { gameDifficulty } = require("../app.js");
test("difficulty factors plain +/-", () => {
  const hard=gameDifficulty({eloDiff:-200,eloBefore:1400,oppEloBefore:1600,formW:2,oppFormW:8,
    restDays:0,oppRestDays:2,is_home:false,travel_distance_km:3000,profile:"B2B",venue_elevation_m:1609},2);
  assert.ok(hard.score>65); assert.equal(hard.band,"Very hard");
  const easy=gameDifficulty({eloDiff:200,eloBefore:1600,oppEloBefore:1400,formW:8,oppFormW:2,
    restDays:3,oppRestDays:0,is_home:true,travel_distance_km:0,profile:"3+",venue_elevation_m:100},-1);
  assert.ok(easy.score<35); assert.equal(easy.band,"Easier");
});
