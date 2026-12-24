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
  // fixed scale raw/240: 200, 70, 10 -> 83.3, 29.2, 4.2 (never shifts with loaded teams)
  assert.equal(logs[0].load, 83.3);
  assert.equal(logs[1].load, 29.2);
  assert.equal(logs[2].load, 4.2);
});
test("player rest derived from previous appearance when absent", () => {
  const logs = [
    { player_id: "1", player: "A", game_date: "2026-01-01", minutes: 30, player_rest_days: null },
    { player_id: "1", player: "A", game_date: "2026-01-02", minutes: 30, player_rest_days: null },
    { player_id: "2", player: "B", game_date: "2026-01-02", minutes: 10, player_rest_days: 3 }
  ];
  annotatePlayerLoads(logs);
  assert.equal(logs[1].player_rest_days, 0);
  assert.equal(logs[1].load, 62.5); // 5 x 30 / 240 fixed scale
});

const { injuryWindow } = require("../app.js");
test("injury window: future selected game anchors to today, not latest played", () => {
  const rows=[{game_date_local:"2026-12-21",outcome:"W",score_for:110},
              {game_date_local:"2027-04-04",outcome:null,score_for:null}];
  const w=injuryWindow("2027-04-04",rows,"2026-12-24");
  assert.equal(w.to,"2026-12-24"); assert.equal(w.from,"2026-11-24");
  assert.equal(w.capped,true);
});
test("injury window: past selected game unchanged", () => {
  const rows=[{game_date_local:"2026-12-23",outcome:"W",score_for:110}];
  const w=injuryWindow("2026-11-23",rows,"2026-12-24");
  assert.equal(w.to,"2026-11-23"); assert.equal(w.capped,false);
});

const { gameDifficulty, regularSeasonOnly, nextGame, defaultGameDate, splitAvailability, twoPoint } = require("../app.js");
test("altitude: home team at altitude gets no penalty, visitor does", () => {
  const base={eloDiff:0,oppEloBefore:1500,eloBefore:1500,formW:5,oppFormW:5,restDays:1,oppRestDays:1,travel_distance_km:0,profile:"1",venue_elevation_m:1609};
  const home=gameDifficulty({...base,is_home:true},null);
  const away=gameDifficulty({...base,is_home:false},null);
  const altHome=home.factors.find(f=>f.label.startsWith("Altitude"));
  const altAway=away.factors.find(f=>f.label.startsWith("Altitude"));
  assert.equal(altHome.value,0); assert.equal(altAway.value,5);
});
test("opener: travel from home city counts", () => {
  const games=[
    {game_date_local:"2026-10-23",team:"DEN",opponent:"OKC",is_home:false,venue_city:"Oklahoma City",venue_lat:35.46,venue_lon:-97.51,venue_elevation_m:360,score_for:100,score_against:110},
    {game_date_local:"2026-10-25",team:"DEN",opponent:"PHX",is_home:true,venue_city:"Denver",venue_lat:39.74,venue_lon:-105.0,venue_elevation_m:1609,score_for:110,score_against:100},
    {game_date_local:"2026-10-23",team:"OKC",opponent:"DEN",is_home:true,venue_city:"Oklahoma City",venue_lat:35.46,venue_lon:-97.51,venue_elevation_m:360,score_for:110,score_against:100},
    {game_date_local:"2026-10-25",team:"PHX",opponent:"DEN",is_home:false,venue_city:"Denver",venue_lat:39.74,venue_lon:-105.0,venue_elevation_m:1609,score_for:100,score_against:110}
  ];
  const out=computeSeason(games,DEFAULT_WEIGHTS,7);
  const opener=out.byTeam.DEN[0];
  assert.equal(opener.travelled,true);
  assert.ok(opener.travel_distance_km>700, "Denver to Oklahoma City estimated");
  assert.equal(opener.prevCity,"Denver");
});
test("finished season: no next game, default is last game", () => {
  const rows=[{_ms:parseDate("2026-01-10"),game_date_local:"2026-01-10",outcome:"W"},
              {_ms:parseDate("2026-01-20"),game_date_local:"2026-01-20",outcome:null,tipoff_utc:"2026-01-20T00:00:00Z"}];
  const now=parseDate("2026-12-24");
  assert.equal(nextGame(rows,now),null);
  assert.equal(defaultGameDate(rows,now),"2026-01-20");
});
test("next game uses tip-off, not yesterday no-result", () => {
  const rows=[{_ms:parseDate("2026-12-23"),game_date_local:"2026-12-23",outcome:null,tipoff_utc:"2026-12-23T02:00:00Z"},
              {_ms:parseDate("2026-12-26"),game_date_local:"2026-12-26",outcome:null,tipoff_utc:"2026-12-26T02:00:00Z"}];
  assert.equal(nextGame(rows,Date.parse("2026-12-24T12:00:00Z")).game_date_local,"2026-12-26");
});
test("regular season only filters playoffs", () => {
  assert.equal(regularSeasonOnly([{season_phase:"regular"},{season_phase:"playoffs"},{}]).length,2);
});
test("availability split current vs recent", () => {
  const groups=[{player:"A",latest:{status:"Out",last:"2026-12-23"}},{player:"B",latest:{status:"Out",last:"2026-11-30"}}];
  const split=splitAvailability(groups,parseDate("2026-12-24"));
  assert.equal(split.current.length,1); assert.equal(split.recent.length,1);
});

test("out now: only players on the newest report (Denver, 24 Dec)", () => {
  const groups=[
    {player:"Trevon Brazile",latest:{status:"Out",last:"2026-12-23"}},
    {player:"Spencer Jones",latest:{status:"Out",last:"2026-12-17"}},
    {player:"Jamal Murray",latest:{status:"Out",last:"2026-11-30"}}];
  const split=splitAvailability(groups,parseDate("2026-12-24"));
  assert.deepEqual(split.current.map(g=>g.player),["Trevon Brazile"]);
  assert.equal(split.recent.length,2);
});
test("out now: Minnesota gives Hyland, Beringer and Shannon", () => {
  const groups=["Bones Hyland","Joan Beringer","Terrence Shannon Jr"].map(player=>
    ({player,latest:{status:"Out",last:"2026-12-23"}}))
    .concat([{player:"LaMelo Ball",latest:{status:"Out",last:"2026-12-14"}}]);
  const split=splitAvailability(groups,parseDate("2026-12-24"));
  assert.equal(split.current.length,3);
});
test("out now: listed a week ago is not current; stale report means nobody out", () => {
  const groups=[{player:"A",latest:{status:"Out",last:"2026-12-17"}}];
  assert.equal(splitAvailability(groups,parseDate("2026-12-24")).current.length,0);
});
test("out now: team with no listings, and a past game anchor", () => {
  assert.deepEqual(splitAvailability([],parseDate("2026-12-24")),{current:[],recent:[]});
  const groups=[{player:"A",latest:{status:"Out",last:"2026-11-20"}},
                {player:"B",latest:{status:"Out",last:"2026-11-10"}}];
  const split=splitAvailability(groups,parseDate("2026-11-21"));
  assert.deepEqual(split.current.map(g=>g.player),["A"]);
});
test("two-point shooting is field goals minus threes", () => {
  assert.deepEqual(twoPoint(10,19,3,7),{made:7,attempted:12});
  assert.equal(twoPoint(null,19,3,7),null);
});
test("regular season only drops the Cup final for 83-game teams", () => {
  const games=[];
  for(let i=0;i<82;i++){ games.push({team:"BOS",opponent:"NYK",season_phase:"regular"});
                         games.push({team:"SAS",opponent:"NYK",season_phase:"regular"}); }
  games.push({team:"BOS",opponent:"SAS",season_phase:"regular",is_neutral_site:true});
  games.push({team:"SAS",opponent:"BOS",season_phase:"regular",is_neutral_site:true});
  const out=regularSeasonOnly(games);
  assert.equal(out.filter(g=>g.team==="BOS").length,82);
  assert.equal(out.filter(g=>g.team==="SAS").length,82);
  // a neutral-site regular game for 82-game teams stays
  const intl=[{team:"DEN",opponent:"IND",season_phase:"regular",is_neutral_site:true},
              {team:"IND",opponent:"DEN",season_phase:"regular",is_neutral_site:true}];
  assert.equal(regularSeasonOnly(intl).length,2);
});
