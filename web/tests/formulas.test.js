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
test("Cup final stays for rest/travel/density, out of the 82 totals", () => {
  const games=[];
  for(let i=0;i<82;i++){ games.push({team:"BOS",opponent:"NYK",season_phase:"regular"});
                         games.push({team:"SAS",opponent:"NYK",season_phase:"regular"}); }
  games.push({team:"BOS",opponent:"SAS",season_phase:"regular",is_neutral_site:true,
              game_date_local:"2026-12-11",venue_city:"Indianapolis"});
  games.push({team:"SAS",opponent:"BOS",season_phase:"regular",is_neutral_site:true,
              game_date_local:"2026-12-11",venue_city:"Indianapolis"});
  const out=regularSeasonOnly(games);
  // kept in the list, marked as not counting towards the 82
  assert.equal(out.filter(g=>g.team==="BOS").length,83);
  assert.equal(out.filter(g=>g.team==="BOS"&&g.counts_regular).length,82);
  const finals=out.filter(g=>g.is_cup_final);
  assert.equal(finals.length,2);
  assert.ok(finals.every(g=>g.is_cup_game&&!g.counts_regular));
  // a neutral-site regular game for 82-game teams still counts
  const intl=[{team:"DEN",opponent:"IND",season_phase:"regular",is_neutral_site:true,
               game_date_local:"2026-11-07",venue_city:"Mexico City"},
              {team:"IND",opponent:"DEN",season_phase:"regular",is_neutral_site:true,
               game_date_local:"2026-11-07",venue_city:"Mexico City"}];
  const intlOut=regularSeasonOnly(intl);
  assert.equal(intlOut.length,2);
  assert.ok(intlOut.every(g=>g.counts_regular&&!g.is_cup_final));
});

test("Cup flags from the API win over the heuristic", () => {
  const { cupLabel, countsRegular } = require("../app.js");
  const flagged=regularSeasonOnly([
    {team:"BOS",opponent:"SAS",season_phase:"regular",is_cup_final:true,
     game_date_local:"2026-12-11",venue_city:"Las Vegas"},
    {team:"SAS",opponent:"BOS",season_phase:"regular",counts_regular:false,
     game_date_local:"2026-12-11",venue_city:"Las Vegas"},
    {team:"BOS",opponent:"NYK",season_phase:"regular",is_cup_game:true,
     game_date_local:"2026-11-14",venue_city:"Boston"}]);
  assert.equal(cupLabel(flagged[0]),"Cup final");
  assert.equal(cupLabel(flagged[1]),"Cup final");
  assert.equal(cupLabel(flagged[2]),"Cup game");
  assert.equal(countsRegular(flagged[0]),false);
  assert.equal(countsRegular(flagged[2]),true); // earlier Cup games count
});

test("DTD is Questionable and counts half in difficulty", () => {
  const { statusLabel, availabilityWeight, availabilityTotal } =
    require("../app.js");
  assert.equal(statusLabel("DTD"),"Questionable");
  assert.equal(statusLabel("Day-To-Day"),"Questionable");
  assert.equal(statusLabel("Questionable"),"Questionable");
  assert.equal(availabilityWeight("Out"),1);
  assert.equal(availabilityWeight("Doubtful"),1);
  assert.equal(availabilityWeight("DTD"),0.5);
  assert.equal(availabilityWeight("Available"),0);
  const groups=[{latest:{status:"Out"}},{latest:{status:"DTD"}},
                {latest:{status:"Questionable"}}];
  assert.equal(availabilityTotal(groups),2);
  // shown under Out now, not pushed to Listed recently
  const split=splitAvailability(
    [{player:"A",latest:{status:"DTD",last:"2026-12-23"}},
     {player:"B",latest:{status:"Out",last:"2026-12-23"}}],
    parseDate("2026-12-24"));
  assert.deepEqual(split.current.map(g=>g.player),["A","B"]);
});

test("missing venue city never reads as None or already there", () => {
  const { cleanPlace, venueLabel } = require("../app.js");
  assert.equal(cleanPlace("None"),null);
  assert.equal(cleanPlace(null),null);
  assert.equal(cleanPlace(""),null);
  assert.equal(venueLabel({venue_city:"None",venue_name:"Hinkle Fieldhouse",
    is_neutral_site:true}),"Hinkle Fieldhouse");
  assert.equal(venueLabel({venue_city:null,is_neutral_site:true}),
    "a neutral site");
  assert.equal(venueLabel({venue_city:"Indianapolis"}),"Indianapolis");
  const out=regularSeasonOnly([{team:"BOS",opponent:"SAS",
    season_phase:"regular",venue_city:"None",venue_name:"None"}]);
  assert.equal(out[0].venue_city,null);
  assert.equal(out[0].venue_name,null);
  // unknown travel is not zero in the difficulty factors
  const d=gameDifficulty({eloDiff:0,oppEloBefore:1500,eloBefore:1500,
    formW:5,oppFormW:5,restDays:1,oppRestDays:1,travel_distance_km:null,
    profile:"1",venue_elevation_m:0,is_home:false},null);
  assert.match(d.factors.find(f=>f.label.startsWith("Travel")).label,
    /not listed/);
});

test("per-screen document titles", () => {
  const { documentTitle } = require("../app.js");
  assert.equal(documentTitle("team",{team:"Boston Celtics"}),
    "Boston Celtics \u00b7 NBA Schedule Density");
  assert.equal(documentTitle("players",{team:"Boston Celtics"}),
    "Boston Celtics players \u00b7 NBA Schedule Density");
  assert.equal(documentTitle("game",{game:"San Antonio v Boston, Fri 11 Dec, Cup final"}),
    "San Antonio v Boston, Fri 11 Dec, Cup final \u00b7 NBA Schedule Density");
  assert.equal(documentTitle("league",{}),"League \u00b7 NBA Schedule Density");
});

const { teamVerdict, gameVerdict, playersVerdict, leagueVerdict, mapOldAddress,
        presetWeights, applyQuickSliders, quickGroupForKey, inverseQuickWeight,
        compareHarder, exampleScores, weightsSentence,
        tileColor, stripColor, ordinal, seasonSummary, travelDirection } = require("../app.js");

test("team verdict: rank bands and rest-typical reason", () => {
  const base = { b2b:14, b2bMedian:14, threeInFour:21, threeMedian:21, tzChanges:40 };
  assert.equal(teamVerdict({ ...base, rank:1 }),
    "The hardest schedule in the league. Rest is typical, so travel and 40 time zone changes are what push it up.");
  assert.match(teamVerdict({ ...base, rank:5 }), /^The 5th hardest schedule/);
  assert.match(teamVerdict({ ...base, rank:15 }), /^A middling schedule, 15th of 30\. Rest is typical.*push it up\.$/);
  assert.match(teamVerdict({ ...base, rank:16 }), /keep it down\.$/);
  assert.match(teamVerdict({ ...base, rank:25 }), /^One of the easier schedules, 25th of 30\./);
});
test("team verdict: furthest count from its median", () => {
  assert.match(teamVerdict({ rank:3, b2b:18, b2bMedian:14, threeInFour:21, threeMedian:21, tzChanges:30 }),
    /It has 18 back-to-backs against a usual 14\./);
  assert.match(teamVerdict({ rank:3, b2b:14, b2bMedian:14, threeInFour:26, threeMedian:21, tzChanges:30 }),
    /26 lots of three games in four days against a usual 21\./);
});
test("game verdict: each branch", () => {
  const base = { home:"Denver", away:"Minnesota", homeB2B:false, awayB2B:false,
    homeRest:1, awayRest:1, homeTravelKm:0, awayTravelKm:0,
    homeDensity:52, awayDensity:89, played:false };
  assert.equal(gameVerdict({ ...base, homeB2B:true, awayB2B:true, awayTravelKm:1521 }),
    "Both teams are on the second night of a back-to-back, but only Minnesota has to fly in for it. The schedule favours Denver.");
  assert.match(gameVerdict({ ...base, awayB2B:true, homeDensity:60, awayDensity:62 }),
    /^Minnesota is on the second night.*about even\.$/);
  assert.match(gameVerdict({ ...base, homeRest:3, awayRest:1 }),
    /^Denver is fresher, with 3 rest days against 1\./);
  assert.match(gameVerdict({ ...base, awayTravelKm:900 }),
    /^Minnesota has the long trip in, 900 km\./);
  assert.match(gameVerdict({ ...base, homeDensity:55, awayDensity:57 }),
    /^Even on rest and travel\. The schedule is about even\.$/);
  assert.match(gameVerdict({ ...base, played:true, winner:"Denver", margin:19 }),
    /Denver won by 19\.$/);
});
test("players verdict: out count and regular above usual week", () => {
  assert.equal(playersVerdict({ outCount:1, top:{ name:"Jamal Murray", acute:137, usual:90, ratio:1.52 } }),
    "One player is out. Jamal Murray has played 137 minutes in his last seven days against a usual 90, the biggest jump among the regulars.");
  assert.equal(playersVerdict({ outCount:0, top:null }),
    "Nobody is out on the latest report. Nobody is far above his usual week.");
  assert.match(playersVerdict({ outCount:3, top:{ name:"A", acute:100, usual:90, ratio:1.11 } }),
    /^3 players are out\. Nobody is far above/);
});
test("league verdict: conference split and gap", () => {
  assert.match(leagueVerdict({ top10West:8, gap:6.8 }),
    /^8 of the ten hardest schedules are in the West\. First and last are under 7 points apart/);
  assert.match(leagueVerdict({ top10West:5, gap:9.2 }), /split five and five/);
  assert.match(leagueVerdict({ top10West:3, gap:4.1 }), /^7 of the ten hardest schedules are in the East\./);
});
test("old addresses open the right screen", () => {
  assert.deepEqual(mapOldAddress("overview"), { view:"team", tab:"trend", panel:null });
  assert.deepEqual(mapOldAddress("schedule"), { view:"team", tab:"table", panel:null });
  assert.deepEqual(mapOldAddress("matchup"), { view:"game", tab:null, panel:null });
  assert.deepEqual(mapOldAddress("players"), { view:"players", tab:null, panel:null });
  assert.deepEqual(mapOldAddress("league"), { view:"league", tab:"schedule", panel:null });
  assert.deepEqual(mapOldAddress("settings"), { view:"team", tab:"trend", panel:"weights" });
  assert.deepEqual(mapOldAddress("team","calendar"), { view:"team", tab:"calendar", panel:null });
  assert.deepEqual(mapOldAddress(null,"heatmap"), { view:"league", tab:"schedule", panel:null });
});
test("quick sliders: at 1.0 every weight equals its preset", () => {
  for (const name of ["Default","Travel-heavy","Rest-heavy"]) {
    const preset = presetWeights(name);
    assert.deepEqual(applyQuickSliders(preset, { rest:1, travel:1, zones:1, homeAway:1 }), preset);
  }
  const doubled = applyQuickSliders(DEFAULT_WEIGHTS,
    { rest:2, travel:1, zones:1, homeAway:1 });
  assert.equal(doubled.G3in4b2b, 8);   // floor 2 + (5-2)*2
  assert.equal(doubled["1day"], 9);    // floor 1 + (5-1)*2
  assert.equal(doubled.home, DEFAULT_WEIGHTS.home);
  const zeroed = applyQuickSliders(DEFAULT_WEIGHTS,
    { rest:0, travel:0, zones:0, homeAway:0 });
  assert.equal(zeroed.Gb2b, 2); assert.equal(zeroed.home, 1);
});
test("density colours blend from pale at 52", () => {
  assert.equal(tileColor(52), "rgb(240,232,216)");
  assert.equal(tileColor(92), "rgb(222,128,106)");
  assert.equal(tileColor(12), "rgb(132,176,199)");
  assert.equal(stripColor(73), "rgb(179,64,42)");
  assert.equal(stripColor(31), "rgb(36,90,122)");
  assert.equal(ordinal(1), "1st"); assert.equal(ordinal(11), "11th");
  assert.equal(ordinal(23), "23rd");
});
test("example games match handoff section 13", () => {
  const def = exampleScores(DEFAULT_WEIGHTS, 7, 20.5).map(s => s.score);
  assert.deepEqual(def, [30,44,52,52,67,67,78]);
  // Rest-heavy renormalises on its own season range (7 to 21), as the
  // old app did; the handoff's fixed-scale figures were wrong.
  const rest = exampleScores(presetWeights("Rest-heavy"), 7, 21).map(s => s.score);
  assert.deepEqual(rest, [29,50,50,50,71,64,75]);
  assert.match(weightsSentence(exampleScores(DEFAULT_WEIGHTS, 7, 20.5)),
    /home back-to-back scores 44 and a routine road game scores 52\. Rest counts for less/);
});

/* Denver figures, handoff section 13, against the frozen 24 Dec fixture. */
const fs = require("node:fs"), path = require("node:path");
const fixture = JSON.parse(fs.readFileSync(
  path.join(__dirname, "fixture-2026-12-24.json"), "utf8"));
const fixtureGames = fixture.rows.map(r => ({
  team:r[0], opponent:r[1], game_date_local:r[2], is_home:!!r[3],
  is_neutral_site:!!r[4], venue_city:r[5], venue_lat:r[6], venue_lon:r[7],
  venue_elevation_m:r[8], score_for:r[9], score_against:r[10],
  travel_distance_km:r[11], tz_offset_change_hours:r[12], season_phase:"regular" }));
test("Denver 2026-27 figures (frozen 24 Dec 2026)", () => {
  const comp = computeSeason(regularSeasonOnly(fixtureGames), DEFAULT_WEIGHTS, 7);
  const den = comp.byTeam.DEN, sum = seasonSummary(den);
  assert.equal(sum.games, 82);
  assert.equal(sum.avgIndex, 55.3);
  assert.equal(sum.b2b, 14); assert.equal(sum.threeInFour, 21);
  assert.equal(sum.restDeficit2, 4); assert.equal(sum.travelKm, 76545);
  const avgs = Object.keys(comp.byTeam).map(t => ({
    t, avg: comp.byTeam[t].reduce((a,r) => a + r.index, 0) / comp.byTeam[t].length
  })).sort((a,b) => b.avg - a.avg);
  assert.equal(avgs[0].t, "DEN");
  assert.equal(Math.round(avgs[avgs.length-1].avg * 10) / 10, 48.5);
  assert.equal(Math.round(((avgs[14].avg + avgs[15].avg) / 2) * 10) / 10, 51.8);
  const td = travelDirection(den);
  assert.equal(td.eastGames, 19); assert.equal(td.westGames, 21);
  const months = [...new Set(den.map(r => r.game_date_local.slice(0,7)))].map(m => {
    const a = den.filter(r => r.game_date_local.startsWith(m));
    return Math.round(a.reduce((s,r) => s + r.index, 0) / a.length);
  });
  assert.deepEqual(months, [54,50,55,53,56,61,61]);
  assert.deepEqual(["3IN4-B2B","3IN4","B2B","1","2","3+"]
    .map(p => den.filter(r => r.profile === p).length), [10,11,4,42,10,5]);
  const hi = den.slice().sort((a,b) => b.movIndex - a.movIndex)[0];
  assert.equal(hi.movIndex, 70.9); assert.equal(hi.game_date_local, "2027-04-02");
  // Boston and San Antonio: the Cup final stays in the list for
  // rest, travel and density, but the 82-game totals leave it out
  assert.equal(comp.byTeam.BOS.length, 83);
  assert.equal(comp.byTeam.SAS.length, 83);
  assert.equal(seasonSummary(comp.byTeam.BOS).games, 82);
  assert.equal(seasonSummary(comp.byTeam.SAS).games, 82);
  assert.equal(seasonSummary(comp.byTeam.BOS).wins, 21); // final win excluded
  // 13 Dec density counts the final two days earlier: 1 rest day
  // after Indianapolis, not 4 after Atlanta/Memphis
  const bos13 = comp.byTeam.BOS.find(r => r.game_date_local === "2026-12-13");
  const sas13 = comp.byTeam.SAS.find(r => r.game_date_local === "2026-12-13");
  assert.equal(bos13.index, 52); assert.equal(bos13.restDays, 1);
  assert.equal(bos13.prevCity, "Indianapolis");
  assert.equal(sas13.index, 67); assert.equal(sas13.restDays, 1);
  assert.equal(sas13.prevCity, "Indianapolis");
  const final = comp.byTeam.BOS.find(r => r.is_cup_final);
  assert.equal(final.game_date_local, "2026-12-11");
  assert.equal(final.counts_regular, false);
});
test("Denver at home to Minnesota, 28 Dec (frozen fixture)", () => {
  const comp = computeSeason(regularSeasonOnly(fixtureGames), DEFAULT_WEIGHTS, 7);
  const g = comp.byTeam.DEN.find(r => r.game_date_local === "2026-12-28");
  const o = comp.byTeam.MIN.find(r => r.game_date_local === "2026-12-28");
  assert.equal(g.index, 52); assert.equal(o.index, 89);
  assert.equal(g.movIndex, 53.7); assert.equal(o.movIndex, 52.6);
  assert.equal(g.eloBefore, 1513); assert.equal(o.eloBefore, 1535);
  assert.equal(g.formW, 4); assert.equal(o.formW, 6);
  assert.equal(Math.round(o.travel_distance_km), 1521);
  assert.equal(gameDifficulty(g, null).score, 59);
  assert.equal(gameDifficulty(o, null).score, 65);
  assert.equal(gameDifficulty(g, 1 - 3).score, 55);
  assert.equal(gameDifficulty(o, 3 - 1).score, 69);
  const rest = computeSeason(regularSeasonOnly(fixtureGames),
    presetWeights("Rest-heavy"), 7);
  assert.equal(seasonSummary(rest.byTeam.DEN).avgIndex, 54.1);
  const travel = computeSeason(regularSeasonOnly(fixtureGames),
    presetWeights("Travel-heavy"), 7);
  assert.equal(seasonSummary(travel.byTeam.DEN).avgIndex, 56.8);
  const at100 = travel.rows.filter(r => r.index >= 100).length / travel.rows.length;
  assert.ok(at100 < 0.05, "Travel-heavy games at 100: " + at100);
});

test("rest days mark the team with less rest", () => {
  // 19 Dec: Denver 1 rest day, Lakers 0. The Lakers side is harder.
  assert.equal(compareHarder(1, 0, { lowerBetter: true }), "b");
  assert.equal(compareHarder(0, 1, { lowerBetter: true }), "a");
  assert.equal(compareHarder(2, 2, { lowerBetter: true }), null);
  assert.equal(compareHarder(89, 52), "a");
  assert.equal(compareHarder(52, 89), "b");
  assert.equal(compareHarder(55, 54, { level: 2 }), null);
  assert.equal(compareHarder(null, 1, { lowerBetter: true }), null);
});
test("fine-tuning survives a quick slider move", () => {
  assert.equal(quickGroupForKey("Gb2b"), "rest");
  assert.equal(quickGroupForKey("home"), "homeAway");
  assert.equal(quickGroupForKey("nope"), null);
  // Quick rest at 1.5x, then fine-tune Gb2b (floor 2, default 5) to 8:
  // the base it folds back to is 2 + (8-2)/1.5 = 6.
  assert.equal(inverseQuickWeight("Gb2b", 8, 1.5), 6);
  assert.equal(inverseQuickWeight("1day", 5, 1), 5);
  assert.equal(inverseQuickWeight("Gb2b", 8, 0), 8);
  const base = { ...DEFAULT_WEIGHTS };
  base.Gb2b = inverseQuickWeight("Gb2b", 8, 1.5);
  const at15 = applyQuickSliders(base, { rest:1.5, travel:1, zones:1, homeAway:1 });
  assert.equal(at15.Gb2b, 8);
  const at20 = applyQuickSliders(base, { rest:2, travel:1, zones:1, homeAway:1 });
  assert.equal(at20.Gb2b, 10); // fine edit scaled, not reset to preset 8
});

const { availabilityAnchor, filterLogsToSchedule } = require("../app.js");
test("availability anchor: today in season, final date when finished", () => {
  const running = [{ game_date_local: "2026-10-21" },
                   { game_date_local: "2027-04-11" }];
  assert.deepEqual(availabilityAnchor(running, "2026-12-24"),
    { date: "2026-12-24", finished: false });
  const finished = [{ game_date_local: "2025-10-21" },
                    { game_date_local: "2026-04-12" }];
  assert.deepEqual(availabilityAnchor(finished, "2026-12-24"),
    { date: "2026-04-12", finished: true });
  assert.deepEqual(availabilityAnchor([], "2026-12-24"),
    { date: "2026-12-24", finished: false });
});
test("player logs: playoff games outside the schedule are left out", () => {
  const rows = [{ game_date_local: "2026-04-12", opponent: "SAS" },
                { game_date_local: "2026-04-10", opponent: "LAL" }];
  const logs = [
    { game_date: "2026-04-10", opponent: "LAL", minutes: 30 },
    { game_date: "2026-04-12", opponent: "SAS", minutes: 32 },
    { game_date: "2026-04-18", opponent: "MIN", minutes: 36 }, // playoff
    { game_date: "2026-04-20", opponent: "MIN", minutes: 34 }  // playoff
  ];
  assert.equal(filterLogsToSchedule(logs, rows).length, 2);
  // a log naming a different opponent on a schedule date is not that game
  assert.equal(filterLogsToSchedule(
    [{ game_date: "2026-04-12", opponent: "MIN" }], rows).length, 0);
  // no schedule loaded yet: keep logs rather than blanking the screen
  assert.equal(filterLogsToSchedule(logs, []).length, 4);
});

test("Play-in stays for rest/travel/density, out of the 82 totals", () => {
  const { cupLabel, countsRegular, extraGamesLabel } = require("../app.js");
  const games=[];
  for(let i=0;i<82;i++) games.push({team:"ATL",opponent:"NYK",season_phase:"regular"});
  games.push({team:"ATL",opponent:"ORL",season_phase:"play_in",
              game_date_local:"2025-04-15",venue_city:"Orlando"});
  games.push({team:"ATL",opponent:"MIA",season_phase:"play_in",
              game_date_local:"2025-04-18",venue_city:"Atlanta"});
  games.push({team:"ATL",opponent:"BOS",season_phase:"playoffs",
              game_date_local:"2025-04-20",venue_city:"Boston"});
  const out=regularSeasonOnly(games);
  assert.equal(out.length,84);              // playoffs dropped, play-in kept
  assert.equal(out.filter(g=>g.counts_regular).length,82);
  const pi=out.filter(g=>g.is_play_in);
  assert.equal(pi.length,2);
  assert.ok(pi.every(g=>!countsRegular(g)&&cupLabel(g)==="Play-in"));
  assert.equal(extraGamesLabel(out)," plus 2 play-in games");
  assert.equal(extraGamesLabel(out.slice(0,82)),"");
});
