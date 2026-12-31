"use strict";
/* NBA Schedule Density — static rebuild of the Shiny app (see AUDIT.md).
   Data: airball_api /v1. No sample data: failures are shown, not hidden. */
var API_BASE = "https://airball-api.onrender.com";

var TEAMS = [
  ["ATL","Atlanta Hawks"],["BOS","Boston Celtics"],["BKN","Brooklyn Nets"],
  ["CHA","Charlotte Hornets"],["CHI","Chicago Bulls"],["CLE","Cleveland Cavaliers"],
  ["DAL","Dallas Mavericks"],["DEN","Denver Nuggets"],["DET","Detroit Pistons"],
  ["GSW","Golden State Warriors"],["HOU","Houston Rockets"],["IND","Indiana Pacers"],
  ["LAC","Los Angeles Clippers"],["LAL","Los Angeles Lakers"],["MEM","Memphis Grizzlies"],
  ["MIA","Miami Heat"],["MIL","Milwaukee Bucks"],["MIN","Minnesota Timberwolves"],
  ["NOP","New Orleans Pelicans"],["NYK","New York Knicks"],["OKC","Oklahoma City Thunder"],
  ["ORL","Orlando Magic"],["PHI","Philadelphia 76ers"],["PHX","Phoenix Suns"],
  ["POR","Portland Trail Blazers"],["SAC","Sacramento Kings"],["SAS","San Antonio Spurs"],
  ["TOR","Toronto Raptors"],["UTA","Utah Jazz"],["WAS","Washington Wizards"]
];
var TEAM_NAME = {}; TEAMS.forEach(function (t) { TEAM_NAME[t[0]] = t[1]; });
var TEAM_COLOR={ATL:"#c8102e",BOS:"#007a33",BKN:"#222222",CHA:"#00788c",CHI:"#ce1148",CLE:"#860038",DAL:"#00538c",DEN:"#0e2240",DET:"#c8102e",GSW:"#1d428a",HOU:"#ce1148",IND:"#002d62",LAC:"#c8102e",LAL:"#552583",MEM:"#5d76a9",MIA:"#98002e",MIL:"#00471b",MIN:"#0c2340",NOP:"#0c2340",NYK:"#f58426",OKC:"#007ac1",ORL:"#0077c0",PHI:"#006bb6",PHX:"#e56020",POR:"#e03a3e",SAC:"#5a2d81",SAS:"#222222",TOR:"#ce1148",UTA:"#002b5c",WAS:"#002b5c"};
var ESPN_LOGO = { GSW:"gs", NOP:"no", NYK:"ny", SAS:"sa", UTA:"utah", WAS:"wsh" };
function logoUrl(tri) {
  return "https://a.espncdn.com/i/teamlogos/nba/500/" +
    (ESPN_LOGO[tri] || String(tri).toLowerCase()) + ".png";
}
var PROFILES = ["3IN4-B2B","3IN4","B2B","1","2","3+"];
var PROFILE_LABEL = {"3IN4-B2B":"3 in 4, back-to-back","3IN4":"3 in 4","B2B":"Back-to-back",
  "1":"1 rest day","2":"2 rest days","3+":"3+ rest days"};

/* Default weights since 25 Dec 2026: the classic set, moved as far as
   nine seasons of results support (see README, "Where the weights come
   from"). Back-to-backs count most, a trip counts less than before. */
var DEFAULT_WEIGHTS = {
  home:1, away:2.5, travelyes:1.5, travelno:1, east:1.5, west:1, neutral:1,
  "0neutral":1, "1east":2, "2east":2.5, "3east":3, "1west":1.5, "2west":2, "3west":2.5,
  "1day":5, "2day":3, "3day":2.5, "4day":2, "5day":1.5,
  G3in4b2b:5.5, G3in4:3.5, Gb2b:4, G1d:3, G2d:2.5, G3d:2.5
};
/* The weights the app shipped with until then (AUDIT §3). */
var CLASSIC_WEIGHTS = {
  home:1, away:2.5, travelyes:2.5, travelno:1, east:2, west:3, neutral:1,
  "0neutral":1, "1east":2, "2east":3, "3east":4, "1west":2.5, "2west":3.5, "3west":4.5,
  "1day":5, "2day":3.5, "3day":2, "4day":1.5, "5day":1,
  G3in4b2b:5, G3in4:4.5, Gb2b:4, G1d:3.5, G2d:3, G3d:2
};

/* ---------- pure formulas (unit-tested in tests/) ---------- */
function parseDate(s) { // "YYYY-MM-DD" -> UTC ms, or null
  if (!s) return null;
  var m = String(s).slice(0,10).match(/^(\d{4})-(\d{2})-(\d{2})$/);
  return m ? Date.UTC(+m[1], +m[2]-1, +m[3]) : null;
}
function dayDiff(a, b) { return Math.round((a - b) / 86400000); }

/* Density profile, derived from the team's own game dates.
   The original app expected these categories but its loader only ever
   produced raw rest days, so B2B/3IN4 never matched (AUDIT §1.2). Fix:
   - rest = calendar days between games minus 1 (played yesterday = 0).
   - B2B: rest 0 (elapsed 1 day).
   - 3IN4: this game is the team's 3rd game within a 4-day span, i.e.
     the game two back was at most 3 days ago (dates d-3..d inclusive).
   - 3IN4-B2B: both of the above.
   - otherwise "1" / "2" / "3+" by rest days.
   - season opener (no previous game): "3+" — long rest by definition;
     the original produced NA and blanked the whole index (AUDIT §1.3). */
function deriveProfile(sortedDatesMs, i) {
  if (i <= 0) return "3+";
  var elapsed = dayDiff(sortedDatesMs[i], sortedDatesMs[i-1]);
  var rest = elapsed - 1;
  var b2b = rest === 0;
  var threeInFour = i >= 2 && dayDiff(sortedDatesMs[i], sortedDatesMs[i-2]) <= 3;
  if (threeInFour && b2b) return "3IN4-B2B";
  if (threeInFour) return "3IN4";
  if (b2b) return "B2B";
  if (rest <= 1) return "1";
  if (rest === 2) return "2";
  return "3+";
}

function cleanPlace(c) { // a missing venue arrives as null, "", "None"...
  if (c == null) return null;
  c = String(c).trim();
  return (!c || /^(none|null|undefined|n\/a|[-\u2013\u2014])$/i.test(c)) ? null : c;
}
function normCity(c) { // legacy city labels: Knicks/Nets both "New York"
  c = cleanPlace(c);
  if (!c) return "";
  if (c === "Brooklyn") return "New York";
  return c;
}
/* Where a game is, in words: the city when it is known, else the
   venue name, else a plain neutral-site / not-listed label. Never
   "None", and never a guess. */
function venueLabel(g) {
  if (!g) return "venue not listed";
  return cleanPlace(g.venue_city) || cleanPlace(g.venue_name) ||
    (g.is_neutral_site ? "a neutral site" : "venue not listed");
}

/* Six additive factors (AUDIT §5.1). Opener: neutral slider values
   (5+ days, no travel, no zone change) instead of the original NA/1s.
   Zone shift beyond ±3 (international games) is clamped to ±3 instead
   of the original sentinel 100. */
function rawIndex(g, prev, profile, w) {
  var location = g.is_home ? w.home : w.away;
  var rest = {"3+":w.G3d,"2":w.G2d,"1":w.G1d,"B2B":w.Gb2b,
              "3IN4":w.G3in4,"3IN4-B2B":w.G3in4b2b}[profile];
  var elapsedDays = prev ? dayDiff(g._ms, prev._ms) : null;
  var elapsed = elapsedDays === null ? w["5day"]
    : elapsedDays <= 1 ? w["1day"] : elapsedDays === 2 ? w["2day"]
    : elapsedDays === 3 ? w["3day"] : elapsedDays === 4 ? w["4day"] : w["5day"];
  /* Travelled only when both cities are known and differ: an unknown
     venue city is not proof of a trip, nor of staying put. */
  var fromCity = prev ? normCity(prev.venue_city) : normCity(g.homeCity);
  var toCity = normCity(g.venue_city);
  var travelled = !!(fromCity && toCity && fromCity !== toCity);
  var travel = travelled ? w.travelyes : w.travelno;
  var shift = 0;
  if (prev && g.tz_offset_change_hours != null && isFinite(+g.tz_offset_change_hours))
    shift = Math.max(-3, Math.min(3, Math.round(+g.tz_offset_change_hours)));
  var shiftW = shift === 0 ? w["0neutral"]
    : shift > 0 ? w[shift + "east"] : w[(-shift) + "west"];
  var direction = shift > 0 ? w.east : shift < 0 ? w.west : w.neutral;
  return { raw: location + rest + elapsed + travel + shiftW + direction,
           parts: { rest: rest + elapsed, venue: location, trip: travel + shiftW + direction },
           travelled: travelled, shift: shift, elapsedDays: elapsedDays };
}

/* Right-aligned rolling mean, 0-fill for the first n-1 games (AUDIT §5.2). */
function movingIndex(values, n) {
  return values.map(function (_, i) {
    if (i < n - 1) return 0;
    var s = 0; for (var j = i - n + 1; j <= i; j++) s += values[j];
    return Math.round((s / n) * 10) / 10;
  });
}

/* Annotate every team-game row of a season: profile, Index (0-100,
   min-max normalised over all team-games in the season, rounded to
   2dp then ×100 as audited), MovIndex, and opponent mirrors. `scale`
   {mn, mx} borrows another season's range, to compare two seasons. */
function computeSeason(games, weights, rolling, scale) {
  var rows = games.map(function (g) {
    var r = Object.assign({}, g);
    r._ms = parseDate(g.game_date_local);
    return r;
  }).filter(function (r) { return r._ms !== null; });
  var byTeam = {};
  rows.forEach(function (r) { (byTeam[r.team] = byTeam[r.team] || []).push(r); });
  Object.keys(byTeam).forEach(function (tri) {
    var list = byTeam[tri].sort(function (a,b) { return a._ms - b._ms; });
    var dates = list.map(function (r) { return r._ms; });
    var homeRow=list.filter(function(r){return r.is_home;})[0];
    list.forEach(function (r, i) {
      r._seq = i + 1;
      r.homeCity = homeRow?homeRow.venue_city:null;
      r.homeLat = homeRow?homeRow.venue_lat:null;
      r.homeLon = homeRow?homeRow.venue_lon:null;
      r.profile = deriveProfile(dates, i);
      r.restDays = i === 0 ? null : dayDiff(r._ms, list[i-1]._ms) - 1;
      if(i===0 && r.travel_distance_km==null && r.homeLat!=null && r.venue_lat!=null && normCity(r.homeCity)!==normCity(r.venue_city)){
        var rad=Math.PI/180, dLa=(r.venue_lat-r.homeLat)*rad, dLo=(r.venue_lon-r.homeLon)*rad;
        var hv=Math.sin(dLa/2)*Math.sin(dLa/2)+Math.cos(r.homeLat*rad)*Math.cos(r.venue_lat*rad)*Math.sin(dLo/2)*Math.sin(dLo/2);
        r.travel_distance_km=Math.round(6371*2*Math.atan2(Math.sqrt(hv),Math.sqrt(1-hv)));
        r.travelEstimated=true;
      }
      var f = rawIndex(r, i ? list[i-1] : null, r.profile, weights);
      r.rawIndex = f.raw; r.rawParts = f.parts; r.travelled = f.travelled; r.shift = f.shift;
      r.prevCity = i ? list[i-1].venue_city : r.homeCity;
      r.prevLat = i ? list[i-1].venue_lat : r.homeLat;
      r.prevLon = i ? list[i-1].venue_lon : r.homeLon;
      r.isOpener = i===0;
    });
  });
  var raws = rows.map(function (r) { return r.rawIndex; });
  /* The old app's scaling, restored after review: every set of weights
     renormalises across all team-games in the season under those same
     weights. A fixed default-weight scale pushed a third of games to
     100 under Travel-heavy; renormalising keeps about 2% there and
     gives Denver 54.1 under Rest-heavy. */
  var mn = scale ? scale.mn : Math.min.apply(null, raws);
  var mx = scale ? scale.mx : Math.max.apply(null, raws);
  rows.forEach(function (r) {
    r.index = mx > mn ? Math.round(((r.rawIndex - mn) / (mx - mn)) * 100) / 100 * 100 : 0;
    r.index = Math.max(0, Math.min(100, Math.round(r.index)));
  });
  Object.keys(byTeam).forEach(function (tri) {
    var list = byTeam[tri];
    var mov = movingIndex(list.map(function (r) { return r.index; }), rolling);
    list.forEach(function (r, i) { r.movIndex = mov[i]; });
  });
  var key = {};
  rows.forEach(function (r) { key[r.game_date_local + "|" + r.team + "|" + r.opponent] = r; });
  rows.forEach(function (r) {
    var o = key[r.game_date_local + "|" + r.opponent + "|" + r.team];
    r.oppProfile = o ? o.profile : null;
    r.oppIndex = o ? o.index : null;
    r.oppMovIndex = o ? o.movIndex : null;
    r.oppRestDays = o ? o.restDays : null;
    r.outcome = (r.score_for == null || r.score_against == null) ? null
      : (+r.score_for > +r.score_against ? "W" : "L");
  });
  var eloState=annotateEloForm(rows);
  rows.forEach(function(r){var d=gameDifficulty(r,null); r.difficulty=d.score; r.difficultyBand=d.band;});
  return { rows: rows, byTeam: byTeam, elo: eloState.elo };
}

/* Player Load (AUDIT §5.3): RestIndex × minutes, min-max normalised
   0-100 over the supplied logs. Rest is the player's own days rest;
   when the API does not send it, it is derived from the player's
   previous appearance. First/unknown rest uses RestIndex 1 (as 5+). */
function restIndex(rest) {
  if (rest === null || rest === undefined || !isFinite(+rest)) return 1;
  rest = +rest;
  return rest === 0 ? 5 : rest === 1 ? 4 : rest === 2 ? 3.5
       : rest === 3 ? 2 : rest === 4 ? 1.5 : 1;
}
function annotatePlayerLoads(logs) {
  var byPlayer = {};
  logs.forEach(function (l) {
    l._ms = parseDate(l.game_date);
    (byPlayer[l.player_id || l.player] = byPlayer[l.player_id || l.player] || []).push(l);
  });
  Object.keys(byPlayer).forEach(function (k) {
    var list = byPlayer[k].sort(function (a,b) { return a._ms - b._ms; });
    list.forEach(function (l, i) {
      if (l.player_rest_days == null && i > 0)
        l.player_rest_days = dayDiff(l._ms, list[i-1]._ms) - 1;
      l._rawLoad = (l.minutes == null || !isFinite(+l.minutes)) ? null
        : restIndex(l.player_rest_days) * (+l.minutes);
    });
  });
  /* Fixed scale: rest index max 5 x 48 minutes = 240, so a player's
     load never shifts when more teams are loaded. */
  logs.forEach(function (l) {
    l.load = l._rawLoad === null ? null
      : Math.round(Math.min(100, l._rawLoad / 240 * 100) * 10) / 10;
  });
  return logs;
}


/* Watchlist flags + season summary + calendar (pure, tested). */
function watchFlags(rows, todayMs) {
  return rows.filter(function(r){
    var b2b = r.profile==="B2B"||r.profile==="3IN4-B2B";
    var deficit = r.restDays!=null && r.oppRestDays!=null && (r.restDays-r.oppRestDays)<=-2;
    return (b2b||deficit) && (todayMs==null || r._ms>=todayMs);
  }).map(function(r){ return {date:r.game_date_local, opponent:r.opponent,
    profile:r.profile, restDays:r.restDays, oppRestDays:r.oppRestDays,
    restDiff:(r.restDays!=null&&r.oppRestDays!=null)?r.restDays-r.oppRestDays:null,
    index:r.index}; });
}
function seasonSummary(rows) {
  if(!rows.length) return null;
  /* The Cup final is in rows so rest, travel and density count it,
     but the 82-game totals and rankings leave it out. Season travel
     keeps its kilometres: the trip to the final really happened. */
  var regular=rows.filter(countsRegular);
  var idx=regular.map(function(r){return r.index;}).filter(function(v){return v!=null;});
  function n(f){return regular.filter(f).length;}
  return {games:regular.length,
    avgIndex: idx.length?Math.round(10*idx.reduce(function(a,b){return a+b;},0)/idx.length)/10:null,
    b2b:n(function(r){return r.profile==="B2B"||r.profile==="3IN4-B2B";}),
    tight:n(function(r){return r.profile==="3IN4-B2B";}),
    east:n(function(r){return r.shift>0;}),
    threeInFour:n(function(r){return r.profile==="3IN4"||r.profile==="3IN4-B2B";}),
    restDeficit2:n(function(r){return r.restDays!=null&&r.oppRestDays!=null&&(r.restDays-r.oppRestDays)<=-2;}),
    travelKm:Math.round(rows.reduce(function(a,r){return a+(+r.travel_distance_km||0);},0)),
    wins:n(function(r){return r.outcome==="W";}), losses:n(function(r){return r.outcome==="L";}),
    cupFinals:rows.length-regular.length};
}
/* Elo + form, prior games only (no leakage). K=10, home +40,
   matching the schedule model. Ratings start 1500 each season. */
function annotateEloForm(rows){
  var elo={}, history={};
  var games=rows.filter(function(r){return r.is_home;})
    .sort(function(a,b){return a._ms-b._ms;});
  var byKey={};
  rows.forEach(function(r){byKey[r.game_date_local+"|"+r.team+"|"+r.opponent]=r;});
  games.forEach(function(g){
    var h=g.team,a=g.opponent;
    if(elo[h]==null)elo[h]=1500; if(elo[a]==null)elo[a]=1500;
    [h,a].forEach(function(t){ if(!history[t])history[t]=[]; });
    function stamp(row,team,opp){
      row.eloBefore=Math.round(elo[team]); row.oppEloBefore=Math.round(elo[opp]);
      row.eloDiff=row.eloBefore-row.oppEloBefore;
      var last=history[team].slice(-10);
      row.formW=last.filter(function(x){return x==="W";}).length;
      row.formL=last.length-row.formW;
      var olast=history[opp].slice(-10);
      row.oppFormW=olast.filter(function(x){return x==="W";}).length;
      row.winPctBefore=history[team].length?
        Math.round(1000*history[team].filter(function(x){return x==="W";}).length/history[team].length)/1000:null;
    }
    stamp(g,h,a);
    var away=byKey[g.game_date_local+"|"+a+"|"+h]; if(away)stamp(away,a,h);
    /* The Cup final does not move Elo, form or win rate: those are
       regular-season measures. Its rest and travel still count. */
    if(countsRegular(g)&&g.score_for!=null&&g.score_against!=null){
      var expH=1/(1+Math.pow(10,-((elo[h]+40)-elo[a])/400));
      var resH=+g.score_for>+g.score_against?1:0;
      elo[h]+=10*(resH-expH); elo[a]+=10*((1-resH)-(1-expH));
      history[h].push(resH?"W":"L"); history[a].push(resH?"L":"W");
    }
  });
  return {elo:elo,history:history};
}

/* Per-game difficulty: model-free index, base 50, plain factors.
   Positive = harder for the selected team. Not a win probability. */
function gameDifficulty(g, injDiff){
  function clamp(v,lo,hi){return Math.max(lo,Math.min(hi,v));}
  function r1(v){return Math.round(v*10)/10;}
  var f=[];
  var elo=clamp(-(g.eloDiff||0)/10,-20,20);
  f.push({label:"Opponent strength (Elo "+(g.oppEloBefore||"—")+" vs "+(g.eloBefore||"—")+")",value:r1(elo)});
  var form=clamp(((g.oppFormW!=null?g.oppFormW:5)-(g.formW||0)),-10,10);
  f.push({label:"Recent form (last 10)",value:r1(form)});
  var restDiff=(g.restDays!=null&&g.oppRestDays!=null)?g.restDays-g.oppRestDays:0;
  f.push({label:"Rest difference ("+(restDiff>0?"+":"")+restDiff+" days)",value:r1(clamp(-restDiff*4,-12,12))});
  f.push({label:g.is_home?"Home game":"Away game",value:g.is_home?-3:3});
  var travelKnown=g.travel_distance_km!=null&&isFinite(+g.travel_distance_km);
  var travel=travelKnown?clamp((+g.travel_distance_km)/500,0,8):0;
  f.push({label:travelKnown
    ? "Travel into game ("+Math.round(+g.travel_distance_km)+" km)"
    : "Travel into game (not listed)",value:r1(travel)});
  var b2b=(g.profile==="B2B"||g.profile==="3IN4-B2B")?8:(g.profile==="3IN4"?5:0);
  f.push({label:"Density profile ("+g.profile+")",value:b2b});
  var alt=+g.venue_elevation_m||0;
  var altVal=g.is_home?0:(alt>=1500?5:alt>=1000?2:0);
  f.push({label:"Altitude ("+Math.round(alt)+" m"+(g.is_home?", home team — no penalty":"")+")",value:altVal});
  if(injDiff!=null) f.push({label:"Injury listings difference",value:r1(clamp(injDiff*2,-8,8))});
  var score=Math.round(clamp(50+f.reduce(function(a,x){return a+x.value;},0),0,100));
  var band=score<35?"Easier":score<45?"Manageable":score<55?"Even":score<65?"Hard":"Very hard";
  return {score:score,band:band,factors:f};
}

/* Load analysis (factual exposure, no risk probability). */
function loadMetrics(logs, teamRowsList) {
  var byDate={}, end=null; (teamRowsList||[]).forEach(function(r){byDate[r.game_date_local]=r;
    if(r.outcome) end=Math.max(end||0,r._ms);});
  var played=logs.filter(function(l){return +l.minutes>0;});
  var mins=played.reduce(function(a,l){return a+(+l.minutes||0);},0);
  var wIndex=0,wMins=0,altMins=0,altGames=0,highAltMins=0;
  played.forEach(function(l){ var r=byDate[l.game_date]; if(!r) return;
    if(r.index!=null){wIndex+=(+l.minutes)*r.index; wMins+=+l.minutes;}
    if(r.venue_elevation_m!=null){altMins+=(+l.minutes)*(+r.venue_elevation_m);
      if(+r.venue_elevation_m>=1500){altGames++; highAltMins+=+l.minutes;}} });
  /* The last seven days end at the team's last game, so a player who is
     out for three weeks shows 0 minutes and not those of his last week. */
  var last=end||(played.length?played[played.length-1]._ms:null);
  function minsBetween(a,b){return played.filter(function(l){return l._ms>a&&l._ms<=b;})
    .reduce(function(s,l){return s+(+l.minutes||0);},0);}
  var acute=last?minsBetween(last-7*86400000,last):0;
  var chronicWeekly=last?minsBetween(last-35*86400000,last-7*86400000)/4:0;
  return {minutes:Math.round(mins),
    minutesWeightedIndex:wMins?Math.round(10*wIndex/wMins)/10:null,
    end:last, acute7:Math.round(acute), chronicWeekly:Math.round(chronicWeekly),
    altitudeWeightedM:wMins?Math.round(altMins/Math.max(1,played.reduce(function(a,l){var r=byDate[l.game_date];return a+(r&&r.venue_elevation_m!=null?+l.minutes:0);},0))):null,
    highAltitudeGames:altGames, highAltitudeMinutes:Math.round(highAltMins)};
}
function travelDirection(rows){
  var east={games:0,km:0},west={games:0,km:0},net=0;
  rows.forEach(function(r){ var sh=+r.tz_offset_change_hours||0; net+=sh;
    var km=+r.travel_distance_km||0;
    if(sh>0){east.games++;east.km+=km;} else if(sh<0){west.games++;west.km+=km;} });
  return {eastGames:east.games,eastKm:Math.round(east.km),westGames:west.games,
    westKm:Math.round(west.km),netShift:Math.round(net*10)/10};
}
/* Nights the team could not sleep before 02:00, of the games played.
   rows: the whole season, because the next game says where they sleep. */
function lateFinishes(rows){
  var late=0,nights=0;
  rows.forEach(function(r,i){ if(!r.outcome) return;
    var s=sleepEstimate(r,rows[i+1]); if(!s) return;
    nights++; if(s.late) late++; });
  return {late:late,nights:nights};
}
function returnRamp(logs, returnMs){
  var after=logs.filter(function(l){return l._ms>=returnMs&&l._ms<returnMs+14*86400000&&+l.minutes>0;});
  var before=logs.filter(function(l){return l._ms<returnMs&&+l.minutes>0;});
  function mpg(list){return list.length?Math.round(10*list.reduce(function(a,l){return a+(+l.minutes||0);},0)/list.length)/10:null;}
  return {games14:after.length, mpg14:mpg(after), baselineMpg:mpg(before)};
}

/* Games that are real but not regular season: the NBA Cup final
   and play-in games. Group and knockout Cup games count as
   regular-season games; the final and play-in games do not. The
   API flags them by season_phase (cup_final / play_in); for old
   cached data without phases, the Cup final is the neutral-site
   December game between the two teams showing 83 regular games
   (international neutral-site games still count). Both stay in
   the list, marked counts_regular false, so rest, travel and
   density count them while the 82-game totals leave them out. */
function cupLabel(g) {
  if (!g) return null;
  if (g.is_play_in || g.season_phase === "play_in") return "Play-in";
  if (g.is_cup_final || g.cup_final) return "Cup final";
  if (g.is_cup_game || g.cup_game || g.is_cup) return "Cup game";
  return null;
}
function countsRegular(g) {
  return !(g && (g.is_cup_final || g.cup_final || g.is_play_in ||
    g.season_phase === "play_in" || g.season_phase === "cup_final" ||
    g.counts_regular === false || g.counts_as_regular === false));
}
/* " plus the Cup final", " plus 2 play-in games", or both. */
function extraGamesLabel(rows) {
  var cup = rows.some(function (r) { return r.is_cup_final; });
  var pi = rows.filter(function (r) { return r.is_play_in; }).length;
  var parts = [];
  if (cup) parts.push("the Cup final");
  if (pi) parts.push(pi + " play-in game" + (pi === 1 ? "" : "s"));
  return parts.length ? " plus " + parts.join(" and ") : "";
}
function regularSeasonOnly(games){
  var phases = { regular:1, cup:1, nba_cup:1, cup_final:1, play_in:1 };
  var regular=(games||[]).filter(function(g){
    return !g.season_phase || phases[g.season_phase];
  }).map(function(g){
    var r = Object.assign({}, g);
    r.venue_city = cleanPlace(r.venue_city);
    r.venue_name = cleanPlace(r.venue_name);
    var label = String(r.game_type || r.game_label || r.label || "");
    r.is_cup_final = !!(r.is_cup_final || r.cup_final ||
      r.is_cup_final_game || r.counts_regular === false ||
      r.counts_as_regular === false || r.season_phase === "cup_final" ||
      /cup final/i.test(label));
    r.is_cup_game = !!(r.is_cup_game || r.cup_game || r.is_cup ||
      r.is_cup_final || /cup/i.test(label));
    r.is_play_in = !!(r.is_play_in || r.play_in ||
      r.season_phase === "play_in" || /play-?in/i.test(label));
    r.counts_regular = !(r.is_cup_final || r.is_play_in);
    return r;
  });
  var counts={}; regular.forEach(function(g){counts[g.team]=(counts[g.team]||0)+1;});
  regular.forEach(function(g){
    if (g.is_cup_final || g.is_play_in) return;
    var month = String(g.game_date_local || "").slice(5,7);
    if (g.is_neutral_site && counts[g.team]>82 && counts[g.opponent]>82 &&
        (!month || month === "12")) {
      g.is_cup_final = true; g.is_cup_game = true; g.counts_regular = false;
    }
  });
  return regular;
}
/* What one player on the injury report counts for in difficulty: Out and
   Doubtful a whole player, Questionable half of one. */
var OUT_WEIGHT = { Out: 1, Doubtful: 1, Questionable: 0.5 };
function availabilityTotal(players) {
  return (players || []).reduce(function (sum, p) { return sum + (OUT_WEIGHT[p.status] || 0); }, 0);
}
function documentTitle(view, ctx) {
  ctx = ctx || {};
  var base = "NBA Schedule Density";
  if (view === "team" && ctx.team) return ctx.team + " \u00b7 " + base;
  if (view === "players" && ctx.team) return ctx.team + " players \u00b7 " + base;
  if (view === "game" && ctx.game) return ctx.game + " \u00b7 " + base;
  if (view === "league") return "League \u00b7 " + base;
  return base;
}
/* Two-point shooting: the API sends no two-point figures, so work them
   out as field goals minus threes, made and attempted. */
function twoPoint(fgMade, fgAtt, fg3Made, fg3Att){
  if(fgMade==null||fgAtt==null||fg3Made==null||fg3Att==null) return null;
  return { made:+fgMade-+fg3Made, attempted:+fgAtt-+fg3Att };
}
function nextGame(rows, nowMs){
  var sorted=(rows||[]).slice().sort(function(a,b){return a._ms-b._ms;});
  var last=sorted[sorted.length-1];
  if(!last) return null;
  if(last._ms < nowMs-86400000) return null; /* finished season */
  for(var i=0;i<sorted.length;i++){ var r=sorted[i];
    if(r.outcome) continue;
    var tip=r.tipoff_utc?Date.parse(r.tipoff_utc):null;
    if(tip!=null&&isFinite(tip)){ if(tip>=nowMs-3*3600000) return r; continue; }
    if(r._ms>=nowMs-86400000) return r;
  }
  return null;
}
function defaultGameDate(rows, nowMs){
  var sorted=(rows||[]).slice().sort(function(a,b){return a._ms-b._ms;});
  if(!sorted.length) return null;
  var ng=nextGame(sorted,nowMs);
  if(ng) return ng.game_date_local;
  var past=sorted.filter(function(r){return r._ms<=nowMs;});
  return (past[past.length-1]||sorted[sorted.length-1]).game_date_local;
}
/* Has the team played its last game? Then "Out now" becomes "Out at
   season end". */
function seasonOver(rows, today) {
  return !!(rows || []).length && rows.every(function (r) { return r.game_date_local < today; });
}
/* Player logs can include playoff games the regular-season schedule
   leaves out. Keep only logs that match a schedule game (date, and
   opponent where the log names one). */
function filterLogsToSchedule(logs, rows) {
  if (!rows || !rows.length) return logs || [];
  var byDate = {};
  rows.forEach(function (r) { byDate[r.game_date_local] = r.opponent; });
  return (logs || []).filter(function (l) {
    if (!(l.game_date in byDate)) return false;
    return !l.opponent || !byDate[l.game_date] ||
      l.opponent === byDate[l.game_date];
  });
}

/* ---------- redesign pure helpers (unit-tested) ---------- */
var CONFERENCE = {
  ATL:"East",BOS:"East",BKN:"East",CHA:"East",CHI:"East",CLE:"East",
  DET:"East",IND:"East",MIA:"East",MIL:"East",NYK:"East",ORL:"East",
  PHI:"East",TOR:"East",WAS:"East",
  DAL:"West",DEN:"West",GSW:"West",HOU:"West",LAC:"West",LAL:"West",
  MEM:"West",MIN:"West",NOP:"West",OKC:"West",PHX:"West",POR:"West",
  SAC:"West",SAS:"West",UTA:"West"
};
function ordinal(n) {
  var s = ["th","st","nd","rd"], v = n % 100;
  return n + (s[(v - 20) % 10] || s[v] || s[0]);
}
/* The middle of the colour scale is the season's median game under the
   weights in use: 38 with the default, 52 with Classic. */
var densityMid = 38, HOT = 80, DENSE = 60;
function setDensityMid(rows) {
  var v = rows.map(function (r) { return r.index; }).sort(function (a, b) { return a - b; });
  if (v.length) densityMid = v[Math.floor((v.length - 1) / 2)];
  return densityMid;
}
/* Density colour: blend from pale rgb(240,232,216) at the median to an
   end colour; amount = distance from the median / reach, max 1. */
function densityBlend(v, reach, easier, harder) {
  if (v == null || !isFinite(+v)) return "rgb(240,232,216)";
  var pale = [240,232,216], end = +v < densityMid ? easier : harder;
  var t = Math.min(1, Math.abs(+v - densityMid) / reach);
  var c = pale.map(function (p, i) { return Math.round(p + (end[i] - p) * t); });
  return "rgb(" + c[0] + "," + c[1] + "," + c[2] + ")";
}
function tileColor(v) { /* tiles, calendar, table: reach 40 */
  return densityBlend(v, 40, [132,176,199], [222,128,106]);
}
function stripColor(v) { /* league strips: reach 21 */
  return densityBlend(v, 21, [36,90,122], [179,64,42]);
}
/* Verdict sentences: fixed rules (handoff section 4), pure + tested. */
function teamVerdict(x) {
  var head;
  if (x.rank === 1) head = "The hardest schedule in the league.";
  else if (x.rank <= 10) head = "The " + ordinal(x.rank) + " hardest schedule in the league.";
  else if (x.rank <= 20) head = "A middling schedule, " + ordinal(x.rank) + " of 30.";
  else head = "One of the easier schedules, " + ordinal(x.rank) + " of 30.";
  /* The reason is the count that moves density most in the direction of
     the rank: at least two games from the usual, times the raw points
     one such game adds under the default weights. */
  var up = x.rank <= 15, best = null;
  [["tight", 1.5, " back-to-backs that are also a third game in four days"],
   ["b2b", 3, " back-to-backs"], ["threeInFour", 0.5, " games that are the third in four days"],
   ["east", 2, " trips east across time zones"]].forEach(function (d) {
    var gap = (x[d[0]] - x[d[0] + "Median"]) * (up ? 1 : -1), push = gap * d[1];
    if (gap >= 2 && (!best || push > best.push)) best = { push: push, key: d[0], text: d[2] };
  });
  return best
    ? head + " It has " + (up ? "" : "only ") + x[best.key] + best.text + ", against a usual " +
      Math.round(x[best.key + "Median"]) + "."
    : head + " No single thing stands out: rest and trips east are close to the usual.";
}
function gameVerdict(x) {
  /* x: {home, away, homeB2B, awayB2B, homeRest, awayRest,
         homeTravelKm, awayTravelKm, homeDensity, awayDensity,
         homeCourt, played, winner, margin} names are short team names.
     homeCourt: how much of the gap in density is only the venue. */
  var first, EVEN = "Even on rest and travel.";
  if (x.homeB2B && x.awayB2B) {
    var flew = x.awayTravelKm > x.homeTravelKm ? x.away
      : x.homeTravelKm > x.awayTravelKm ? x.home : null;
    first = "Both teams are on the second night of a back-to-back" +
      (flew ? ", but only " + flew + " has to fly in for it." : ".");
  } else if (x.homeB2B || x.awayB2B) {
    first = (x.homeB2B ? x.home : x.away) +
      " is on the second night of a back-to-back.";
  } else if (x.homeRest != null && x.awayRest != null &&
             Math.abs(x.homeRest - x.awayRest) >= 1) {
    first = (x.homeRest > x.awayRest ? x.home : x.away) + " has more rest, " +
      Math.max(x.homeRest, x.awayRest) + " rest days against " +
      Math.min(x.homeRest, x.awayRest) + ".";
  } else if (Math.abs((x.homeTravelKm || 0) - (x.awayTravelKm || 0)) >= 500) {
    first = (x.awayTravelKm > x.homeTravelKm ? x.away : x.home) +
      " has the long trip in, " +
      Math.round(Math.max(x.homeTravelKm || 0, x.awayTravelKm || 0)).toLocaleString("en-GB") + " km.";
  } else {
    first = EVEN;
  }
  /* above 0: the home team has it easier */
  var gap = x.awayDensity - x.homeDensity, rest = gap - (x.homeCourt || 0);
  var second = Math.abs(rest) >= 10 ? "The schedule favours " + (rest > 0 ? x.home : x.away) + "."
    : gap >= 10 ? (first === EVEN ? "Only home court favours " : "With home court added, the schedule favours ") + x.home + "."
    : "The schedule is about even.";
  var out = first + " " + second;
  if (x.played && x.winner)
    out += " " + x.winner + " won by " + x.margin + ".";
  return out;
}
function playersVerdict(x) {
  /* x: {out: number or null without a report, doubt, back: [names] | null} */
  var first = x.out == null ? "There is no injury report to show."
    : (x.out === 0 ? "Nobody is out" : x.out === 1 ? "One player is out" : x.out + " players are out") +
      (x.doubt ? ", and " + (x.doubt === 1 ? "one is" : x.doubt + " are") + " in doubt." : ".");
  if (!x.back) return first;
  var n = x.back.length;
  return first + (!n ? " No regular is just back from a short injury."
    : n > 3 ? " " + n + " regulars are just back from short injuries."
    : " " + nameList(x.back) + (n === 1 ? " is just back from a short injury."
      : " are just back from short injuries."));
}
function leagueVerdict(x) {
  /* x: {top10West, gap} gap = first minus last average density. */
  var west = x.top10West, east = 10 - west;
  var who = west === east ? "The ten hardest schedules split five and five between the conferences."
    : (west > east ? west : east) + " of the ten hardest schedules are in the " +
      (west > east ? "West" : "East") + ".";
  return who + " First and last are under " + (Math.floor(x.gap) + 1) +
    " points apart, so when the hard weeks fall matters more than the average.";
}
/* Old addresses -> new screens (handoff section 4). */
function mapOldAddress(view, tab) {
  var byTab = { gamecard:["game",null], playerload:["players",null],
    density:["team","table"], scheduletable:["team","table"],
    rollingdensity:["team","trend"], outcome:["team","trend"],
    densityall:["league","schedule"], densitycounts:["league","rest"],
    heatmap:["league","schedule"], flightroutes:["league","travel"],
    playerloads:["league","loads"] };
  if (view === "overview") return { view:"team", tab:"trend", panel:null };
  if (view === "schedule") return { view:"team", tab:"table", panel:null };
  if (view === "matchup") return { view:"game", tab:null, panel:null };
  if (view === "players") return { view:"players", tab:null, panel:null };
  if (view === "league") return { view:"league",
    tab:["schedule","rest","luck","travel","loads","model"].indexOf(tab) >= 0 ? tab : "schedule",
    panel:null };
  if (view === "settings") return { view:"team", tab:"trend", panel:"weights" };
  if (["team","game","players","league"].indexOf(view) >= 0)
    return { view:view, tab:tab || null, panel:null };
  if (tab && byTab[tab]) return { view:byTab[tab][0], tab:byTab[tab][1], panel:null };
  return { view:"team", tab:"trend", panel:null };
}
/* Weight presets. Travel-heavy and Rest-heavy start from the default. */
var PRESETS = [["Default","Balanced on nine seasons of results."],
  ["Classic","Travel counts more, rest less."],
  ["Travel-heavy","Travel and time-zone factors well above the default."],
  ["Rest-heavy","Back-to-backs and short rest well above the default."]];
function presetNote(name) {
  for (var i = 0; i < PRESETS.length; i++) if (PRESETS[i][0] === name) return PRESETS[i][1];
  return "Your own mix.";
}
function presetWeights(name) {
  if (name === "Classic") return Object.assign({}, CLASSIC_WEIGHTS);
  var w = Object.assign({}, DEFAULT_WEIGHTS);
  if (name === "Travel-heavy")
    ["travelyes","east","west","1east","2east","3east","1west","2west","3west"]
      .forEach(function (k) { w[k] = 5; });
  if (name === "Rest-heavy")
    { w.G3in4b2b = 8; w.G3in4 = 5; w.Gb2b = 7; w["1day"] = 8; }
  return w;
}
var QUICK_GROUPS = {
  rest: ["1day","2day","3day","4day","5day",
         "G3in4b2b","G3in4","Gb2b","G1d","G2d","G3d"],
  travel: ["travelyes","travelno"],
  zones: ["east","west","neutral","0neutral","1east","2east","3east",
          "1west","2west","3west"],
  homeAway: ["home","away"]
};
/* Quick slider m: floor + (preset value - floor) * m, floor 2 for the
   crowded-schedule settings (keys starting G), 1 for all others. */
function applyQuickSliders(base, mult) {
  var w = Object.assign({}, base);
  Object.keys(QUICK_GROUPS).forEach(function (group) {
    var m = mult && mult[group] != null ? +mult[group] : 1;
    QUICK_GROUPS[group].forEach(function (k) {
      var floor = k.charAt(0) === "G" ? 2 : 1;
      w[k] = Math.round((floor + (base[k] - floor) * m) * 100) / 100;
    });
  });
  return w;
}
function quickGroupForKey(key) {
  var groups = Object.keys(QUICK_GROUPS);
  for (var i = 0; i < groups.length; i++)
    if (QUICK_GROUPS[groups[i]].indexOf(key) >= 0) return groups[i];
  return null;
}
/* Inverse of the quick transform for one setting, so a fine-tune edit
   can be folded back into the quick-slider base at the current
   multiplier. Moving a quick slider afterwards then scales the
   fine-tuned value instead of wiping it back to the preset. At a
   multiplier of 0 every weight sits on its floor and the base value
   cannot be recovered, so the edited value becomes the base. */
function inverseQuickWeight(key, value, mult) {
  var floor = key.charAt(0) === "G" ? 2 : 1;
  var m = mult == null ? 1 : +mult;
  if (!m) return value;
  return Math.round((floor + (value - floor) / m) * 100) / 100;
}
/* Which side of a comparison row is marked. Schedule rows mark the
   harder side, strength rows the better team; rest days are the one
   schedule row where lower is harder. Returns "a", "b" or null. */
function compareHarder(a, b, opts) {
  opts = opts || {};
  if (a == null || b == null || !isFinite(+a) || !isFinite(+b)) return null;
  if (Math.abs(+a - +b) <= (opts.level || 0)) return null;
  var aWins = opts.lowerBetter ? +a < +b : +a > +b;
  return aWins ? "a" : "b";
}
/* Game, the comparison: differences up to this size count as level, so
   neither side is marked. */
var COMPARE_LEVEL = { travel:150, zones:0, rest:0, sleep:30, week:0, fortnight:1,
  density:2, elo:25, lastTen:1, winRate:0.05 };
/* Seven typical situations, scored with rawIndex on fixed inputs and
   scaled with the season minimum and maximum under the same weights,
   matching how the season itself is renormalised. */
var EXAMPLE_GAMES = [
  { label:"Home, one rest day", home:true, profile:"1", elapsed:2, travelled:false, shift:0 },
  { label:"Home back-to-back", home:true, profile:"B2B", elapsed:1, travelled:false, shift:0, secondNight:true },
  { label:"Home, second night and third in four", home:true, profile:"3IN4-B2B", elapsed:1, travelled:false, shift:0, secondNight:true },
  { label:"Away, one rest day, same zone", home:false, profile:"1", elapsed:2, travelled:true, shift:0 },
  { label:"Away back-to-back, same zone", home:false, profile:"B2B", elapsed:1, travelled:true, shift:0, secondNight:true },
  { label:"Away, one rest day, one zone east", home:false, profile:"1", elapsed:2, travelled:true, shift:1 },
  { label:"Away, one rest day, one zone west", home:false, profile:"1", elapsed:2, travelled:true, shift:-1 }
];
function exampleScores(weights, mn, mx) {
  return EXAMPLE_GAMES.map(function (e) {
    var g = { is_home:e.home, venue_city:e.travelled ? "Elsewhere" : "Home",
              homeCity:"Home", _ms:parseDate("2026-12-10"),
              tz_offset_change_hours:e.shift };
    var prev = { _ms:parseDate("2026-12-10") - e.elapsed * 86400000,
                 venue_city:"Home" };
    var raw = rawIndex(g, prev, e.profile, weights).raw;
    return { label:e.label, secondNight:!!e.secondNight,
             score: mx > mn ? Math.round((raw - mn) / (mx - mn) * 100) : 0 };
  });
}
/* One game's density taken apart: how many of its points come from rest,
   from playing away and from the trip, counted from the easiest game of
   the season. The three always add up to the score on the screen. */
function densityParts(row, rows) {
  var easy = rows.reduce(function (a, b) { return b.rawIndex < a.rawIndex ? b : a; });
  var hard = rows.reduce(function (a, b) { return b.rawIndex > a.rawIndex ? b : a; });
  var span = hard.rawIndex - easy.rawIndex;
  var part = function (k) {
    return span ? (row.rawParts[k] - easy.rawParts[k]) / span * 100 : 0; };
  var venue = Math.round(part("venue")), trip = Math.round(part("trip"));
  return { rest: row.index - venue - trip, venue: venue, trip: trip, total: row.index };
}
/* What a season's scores look like: the middle, the middle half, and how
   many games reach the red mark. */
function densitySpread(rows) {
  var v = rows.map(function (r) { return r.index; }).sort(function (a, b) { return a - b; });
  var at = function (q) { return v[Math.floor((v.length - 1) * q)]; };
  var top = v.filter(function (x) { return x >= HOT; }).length;
  return { mid: at(0.5), low: at(0.25), high: at(0.75), top: top,
           oneIn: top ? Math.round(v.length / top) : null };
}
/* Nine seasons of results, 9,754 games: points a team lost in each
   situation against a game after one rest day without a trip, with the
   95% range. Fixed numbers: they only change when the weights are worked
   out again. */
var EVIDENCE = [
  ["Back-to-back and third game in four days", 2.7, 2.0, 3.3],
  ["Other back-to-back", 2.0, 1.0, 2.9],
  ["Trip three time zones east", 1.6, -0.4, 3.5],
  ["Trip one time zone east", 0.9, 0.3, 1.6],
  ["Trip two time zones east", 0.4, -0.7, 1.5],
  ["Third game in four days, after a rest day", 0.4, -0.3, 1.0],
  ["Trip one time zone west", 0.1, -0.6, 0.8],
  ["Travelling at all", -0.1, -0.7, 0.5]
];
function weightsSentence(scores) {
  var homeB2B = scores[1].score, road = scores[3].score;
  var tail = homeB2B < road ? "Rest counts for less than the trip."
    : homeB2B > road ? "Rest counts for more than the trip."
    : "Rest and the trip count the same.";
  return "With these weights, a home back-to-back scores " + homeB2B +
    " and a routine road game scores " + road + ". " + tail;
}
/* ---------- Stretch: 3 to 31 days of one team's schedule (pure, tested) ---------- */
function addDays(iso, n) {
  return new Date(parseDate(iso) + n * 86400000).toISOString().slice(0, 10);
}
/* The season a date belongs to: August onwards is the new season. */
function seasonForDate(iso) {
  var y = +String(iso).slice(0, 4), m = +String(iso).slice(5, 7);
  return m >= 8 ? y : y - 1;
}
function distanceKm(lat1, lon1, lat2, lon2) {
  var rad = Math.PI / 180;
  var a = Math.pow(Math.sin((lat2 - lat1) * rad / 2), 2) +
    Math.cos(lat1 * rad) * Math.cos(lat2 * rad) *
    Math.pow(Math.sin((lon2 - lon1) * rad / 2), 2);
  return 6371 * 2 * Math.asin(Math.sqrt(a));
}
/* Away from base: more than 80 km from the home arena. Lakers at
   Clippers or Nets at Knicks is an away game but not a trip. */
function awayFromBase(r) {
  if (r.homeLat != null && r.homeLon != null && r.venue_lat != null && r.venue_lon != null)
    return distanceKm(+r.homeLat, +r.homeLon, +r.venue_lat, +r.venue_lon) > 80;
  return !r.is_home;
}
function stretchRows(rows, from, days) {
  var a = parseDate(from), b = a + (days - 1) * 86400000;
  return rows.filter(function (r) { return r._ms >= a && r._ms <= b; });
}
/* One team, one window. A trip with no listed distance is counted in
   travelMissing, never silently treated as 0 km. */
function stretchSummary(rows, from, days) {
  var w = stretchRows(rows, from, days);
  function n(f) { return w.filter(f).length; }
  function known(v) { return v != null && isFinite(+v); }
  return {
    from: from, to: addDays(from, days - 1), days: days,
    games: w.length,
    home: n(function (r) { return r.is_home; }),
    away: n(function (r) { return !r.is_home; }),
    daysOff: days - w.length,
    travelKm: Math.round(w.reduce(function (s, r) {
      return s + (known(r.travel_distance_km) ? +r.travel_distance_km : 0); }, 0)),
    travelMissing: n(function (r) { return !known(r.travel_distance_km) && !r.isOpener; }),
    b2b: n(function (r) { return r.profile === "B2B" || r.profile === "3IN4-B2B"; }),
    lessRest: n(function (r) {
      return r.restDays != null && r.oppRestDays != null && r.restDays < r.oppRestDays; }),
    avgIndex: w.length ? Math.round(10 * w.reduce(function (s, r) {
      return s + r.index; }, 0) / w.length) / 10 : null
  };
}
/* The same dates for all 30 teams. Rank 1 is the most (hardest);
   ties share the better rank. */
function stretchLeague(byTeam, tri, from, days) {
  var all = {};
  Object.keys(byTeam).forEach(function (t) {
    all[t] = stretchSummary(byTeam[t], from, days); });
  var out = {};
  ["games", "travelKm", "b2b", "avgIndex", "lessRest"].forEach(function (k) {
    var vals = Object.keys(all).map(function (t) { return all[t][k]; })
      .filter(function (v) { return v != null; }).sort(function (a, b) { return a - b; });
    var mine = all[tri] ? all[tri][k] : null, mid = vals.length / 2;
    out[k] = { value: mine, of: vals.length, lo: vals[0], hi: vals[vals.length - 1],
      median: vals.length % 2 ? vals[Math.floor(mid)] : (vals[mid - 1] + vals[mid]) / 2,
      tied: vals.filter(function (v) { return v === mine; }).length > 1,
      rank: mine == null ? null
        : 1 + vals.filter(function (v) { return v > mine; }).length };
  });
  return out;
}
/* Earliest realistic sleep:
   2.5 h game + 1 h afterwards; if the next game is more than 50 km
   away they fly straight after, at 750 km/h plus 0.75 h on the ground,
   and the time is shown in the next city's time zone. */
var SLEEP = { game: 2.5, after: 1, kmh: 750, ground: 0.75, minKm: 50 };
function sleepEstimate(g, next) {
  if (!g || !g.tipoff_utc || isNaN(new Date(g.tipoff_utc))) return null;
  var km = next && next.travel_distance_km != null ? +next.travel_distance_km : 0;
  var flies = km > SLEEP.minKm;
  var hours = SLEEP.game + SLEEP.after + (flies ? km / SLEEP.kmh + SLEEP.ground : 0);
  var at = new Date(new Date(g.tipoff_utc).getTime() + hours * 3600000);
  var tz = flies ? next.venue_tz : g.venue_tz;
  if (!tz) return null;
  var time = new Intl.DateTimeFormat("en-GB", { timeZone: tz, hour: "2-digit",
    minute: "2-digit", hourCycle: "h23" }).format(at);
  var hour = +time.slice(0, 2);
  return { time: time, city: cleanPlace(flies ? next.venue_city : g.venue_city),
    flies: flies, late: hour >= 2 && hour < 6,
    /* An afternoon game says nothing about sleep: only 22:00 onwards is shown. */
    night: hour >= 22 || hour < 12,
    /* minutes after noon, so 01:00 sorts later than 23:00 */
    minutes: ((hour + 12) % 24) * 60 + (+time.slice(3, 5)) };
}
/* Pinch points: one entry per game, every reason listed. `rows` is
   the team's whole season so the next leg and earlier games are known. */
function pinchPoints(rows, from, days) {
  var a = parseDate(from), b = a + (days - 1) * 86400000, out = [];
  rows.forEach(function (r, i) {
    if (r._ms < a || r._ms > b) return;
    var why = [];
    function add(type, value) { why.push({ type: type, value: value }); }
    if (r.restDays != null && r.oppRestDays != null && r.oppRestDays - r.restDays >= 2)
      add("less_rest", r.oppRestDays - r.restDays);
    if (r.profile === "B2B" || r.profile === "3IN4-B2B") add("b2b", 1);
    if (r.profile === "3IN4" || r.profile === "3IN4-B2B") add("three_in_four", 3);
    if (rows.filter(function (x) {
      return x._ms <= r._ms && x._ms >= r._ms - 5 * 86400000; }).length >= 4)
      add("four_in_six", 4);
    if (awayFromBase(r) && +r.venue_elevation_m >= 1500)
      add("altitude", Math.round(+r.venue_elevation_m));
    if (+r.tz_offset_change_hours >= 2) add("east", +r.tz_offset_change_hours);
    if (+r.travel_distance_km >= 2500) add("long_trip", Math.round(+r.travel_distance_km));
    var s = sleepEstimate(r, rows[i + 1]);
    if (s && s.late) add("late_sleep", s.time + (s.city ? " in " + s.city : ""));
    if (why.length) out.push({ row: r, why: why });
  });
  return out;
}
function pinchEsc(s) { return String(s == null ? "" : s)
  .replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;")
  .replace(/"/g, "&quot;"); }
/* One visual row per pinch point: label, this game's value, and a bar
   against the threshold that makes it a pinch point. */
function pinchRowHtml(x, r) {
  var opp = r.opponent, v = x.value;
  /* Binary reasons get no bar: a bar that always ends in the same place
     says nothing. Only graded reasons show value against threshold. */
  var rows = {
    less_rest: ["Less rest than " + opp, v + " fewer rest days", v, 2, "pinch at 2"],
    b2b: ["Back-to-back", "Second night in a row", null],
    three_in_four: ["Third game in four days", "3 games in 4 days", null],
    four_in_six: ["Fourth game in six days", "4 games in 6 days", null],
    altitude: ["Altitude", Math.round(v).toLocaleString("en-GB") + " m", v, 1500, "pinch at 1,500 m"],
    east: ["Time zones east", v + " zones east", v, 2, "pinch at 2"],
    long_trip: ["Long trip in", Math.round(v).toLocaleString("en-GB") + " km", v, 2500, "pinch at 2,500 km"],
    late_sleep: ["Late earliest sleep", "About " + v, null]
  };
  var d = rows[x.type]; if (!d) return "";
  var head = '<div class="pinch-row-head"><strong>' + pinchEsc(d[0]) +
    '</strong><span>' + pinchEsc(d[1]) + "</span></div>";
  if (d[2] == null) return '<div class="pinch-row">' + head + "</div>";
  var pct = Math.min(100, Math.round(100 * d[2] / (d[3] * 1.6)));
  var mark = Math.round(100 / 1.6);
  return '<div class="pinch-row">' + head +
    '<div class="pinch-bar" role="img" aria-label="' +
    pinchEsc(d[0] + ": " + d[1] + ", " + d[4]) +
    '"><i style="width:' + pct + '%"></i><em style="left:' + mark + '%"></em></div>' +
    '<div class="pinch-threshold" style="left:' + mark + '%">' + pinchEsc(d[4]) + "</div></div>";
}
function pinchModalHtml(p, header) {
  var r = p.row, n = p.why.length;
  return '<h2 class="modal-title">' + n + (n === 1 ? " pinch point" : " pinch points") +
    "</h2><p class=\"muted\">" + pinchEsc(header || (r.game_date_local + ", " +
    (r.is_home ? "vs " : "at ") + r.opponent)) +
    ".</p>" +
    p.why.map(function (x) { return pinchRowHtml(x, r); }).join("");
}
/* The next run of two or more games away from base, today onwards. */
function nextRoadTrip(rows, todayMs) {
  var run = [];
  for (var i = 0; i <= rows.length; i++) {
    var r = rows[i];
    if (r && r._ms < todayMs) continue;
    if (r && awayFromBase(r)) { run.push(r); continue; }
    if (run.length >= 2) {
      var first = run[0], last = run[run.length - 1];
      return { from: first.game_date_local, to: last.game_date_local,
        days: Math.min(31, Math.max(3, dayDiff(last._ms, first._ms) + 1)),
        games: run.length, back: r || null };
    }
    run = [];
  }
  return null;
}
/* "Seven games in 14 days, three at home and four away. A middling..." */
function stretchVerdict(x) {
  var words = ["No","One","Two","Three","Four","Five","Six","Seven","Eight","Nine","Ten"];
  function w(n) { return words[n] || String(n); }
  if (!x.games) return "No games in these " + x.days + " days.";
  var head = w(x.games) + (x.games === 1 ? " game in " : " games in ") + x.days + " days, " +
    (x.home && x.away ? w(x.home).toLowerCase() + " at home and " + w(x.away).toLowerCase() + " away."
      : x.home ? "all at home." : "all away.");
  if (x.rank == null) return head;
  return head + (x.rank <= 10
    ? " The " + (x.rank === 1 ? "" : ordinal(x.rank) + " ") + "hardest stretch in the league on density."
    : x.rank <= 20 ? " A middling stretch on density, " + ordinal(x.rank) + " of 30."
    : " One of the easier stretches on density, " + ordinal(x.rank) + " of 30.");
}

/* The game list in three groups: the next game, the ones after it in
   date order, and played games with the newest first. */
function gameGroups(rows, next) {
  var out = { next: [], later: [], played: [] };
  rows.forEach(function (r) {
    if (next && r === next) out.next.push(r);
    else if (r.score_for == null && next && r._ms > next._ms) out.later.push(r);
    else out.played.push(r);
  });
  out.played.reverse();
  return out;
}

/* ---------- Win chance: reads the file the model publishes (pure, tested) ---------- */
function indexPredictions(file) {
  var byId = {}, byDate = {};
  ((file && file.games) || []).forEach(function (p) {
    if (p.id) byId[p.id] = p;
    byDate[p.d + "|" + p.h + "|" + p.a] = p;
  });
  return { byId: byId, byDate: byDate, made: file && file.made, report: file && file.report,
    factors: (file && file.factors) || [] };
}
function predictionFor(index, r) {
  if (!index || !r) return null;
  var home = r.is_home ? r.team : r.opponent, away = r.is_home ? r.opponent : r.team;
  return index.byId[r.game_id] || index.byDate[r.game_date_local + "|" + home + "|" + away] || null;
}
/* Only played games and the team's next game have a win chance. After
   the next game, form, strength and injuries will all have changed. */
function winAllowed(r, next) {
  return r.score_for != null || !next || r._ms <= next._ms;
}
function winPct(p, isHome) { /* whole percent, never 0 or 100 */
  var home = Math.max(1, Math.min(99, Math.round(100 * p.p)));
  return isHome ? home : 100 - home;
}
function factorValue(v, isFlag) {
  if (v == null) return "not listed";
  if (isFlag) return v ? "yes" : "no";
  var a = Math.abs(v);
  return String(+(+v).toFixed(a >= 100 ? 0 : a >= 10 ? 1 : a >= 1 ? 2 : 3));
}
/* The factors of the win chance in plain words. H is the home team, A the
   away team, v the value the model saw. Returns [words, detail]. The names
   are the ones in the feed; a name that is not here keeps its own. */
function possessive(name) { return name + (/s$/.test(name) ? "\u2019" : "\u2019s"); }
function plainFactor(name, v, H, A) {
  name = name.replace(/ \((model|incl\. home advantage)\)$/, "");
  var a = Math.abs(v == null ? 0 : v), zero = a < 0.0005;
  function num(x, one, many) {
    var n = +x.toFixed(x >= 10 ? 0 : 1);
    return n.toLocaleString("en-GB") + " " + (n === 1 ? one : many);
  }
  function km(x) { return Math.round(x * 1000).toLocaleString("en-GB") + " km"; }
  function metres(x) { return Math.round(x * 1000).toLocaleString("en-GB") + " m"; }
  function pct(x) { return Math.round(100 * x) + "%"; }
  /* a difference, home minus away: who has more, or both the same */
  function more(words, same, detail) {
    return zero ? [same, ""] : [(v > 0 ? H : A) + " " + words, detail];
  }
  function side(home, rest) { return (home ? H : A) + " " + rest; }
  function rest(home) { return [possessive(home ? H : A) + " rest", a === 0 ? "played the day before" : num(a, "day off", "days off")]; }
  function trip(home) { return zero ? [side(home, "did not travel"), ""] : [possessive(home ? H : A) + " trip in", km(a)]; }
  function zone(home) { return zero ? [side(home, "kept its time zone"), ""] : [side(home, "changed time zone"), num(a, "hour", "hours") + (v > 0 ? " east" : " west")]; }
  function climb(home) { return zero ? [side(home, "kept its altitude"), ""] : [side(home, "changed altitude"), metres(a) + (v > 0 ? " up" : " down")]; }
  function yes(home, words, not) { return [side(home, v ? words : not), ""]; }
  function record(home) { return [possessive(home ? H : A) + " record", pct(a) + " of games won"]; }
  function streak(home) { return Math.round(a) < 1 ? [possessive(home ? H : A) + " current run", "no streak"] : [side(home, v > 0 ? "is on a winning run" : "is on a losing run"), num(a, "game", "games") + " in a row"]; }
  function elo(home) { return [possessive(home ? H : A) + " strength", Math.round(a).toLocaleString("en-GB") + " Elo in the model"]; }
  function out(home) { return [possessive(home ? H : A) + " absences", zero ? "none" : num(a, "min", "min") + " a game"]; }
  var F = {
    "Players available, difference (points)": ["Players available", function () { return more("has the stronger players available", "Players available", num(a, "point", "points") + " a game better"); }],
    "Rest advantage (days)": ["Rest compared", function () { return more("had more rest", "Same rest", num(a, "day", "days") + " more"); }],
    "Home rest (days)": [possessive(H) + " rest", function () { return rest(true); }],
    "Away rest (days)": [possessive(A) + " rest", function () { return rest(false); }],
    "Home back-to-back": [possessive(H) + " back-to-back", function () { return yes(true, "played yesterday", "did not play yesterday"); }],
    "Away back-to-back": [possessive(A) + " back-to-back", function () { return yes(false, "played yesterday", "did not play yesterday"); }],
    "Home travel into game (1,000 km)": [possessive(H) + " trip in", function () { return trip(true); }],
    "Away travel into game (1,000 km)": [possessive(A) + " trip in", function () { return trip(false); }],
    "Travel advantage (1,000 km)": ["Travel compared", function () { return zero ? ["Same travel", ""] : [(v > 0 ? A : H) + " travelled further", km(a) + " more"]; }],
    "Home time-zone change (hrs)": [possessive(H) + " time zones", function () { return zone(true); }],
    "Away time-zone change (hrs)": [possessive(A) + " time zones", function () { return zone(false); }],
    "Time-zone advantage (hrs)": ["Time zones compared", function () { return ["Time zones compared", zero ? "the same" : num(a, "hour", "hours") + " apart"]; }],
    "Games previous 7 days, difference": ["Games in the last 7 days", function () { return more("played more", "Same games in 7 days", num(a, "game", "games") + " more in 7 days"); }],
    "Games previous 14 days, difference": ["Games in the last 14 days", function () { return more("played more", "Same games in 14 days", num(a, "game", "games") + " more in 14 days"); }],
    "Back-to-backs previous 14 days, difference": ["Back-to-backs in the last 14 days", function () { return more("had more back-to-backs", "Same back-to-backs", num(a, "", "").trim() + " more in 14 days"); }],
    "Travel previous 7 days, difference (1,000 km)": ["Travel in the last 7 days", function () { return more("travelled more", "Same travel in 7 days", km(a) + " more in 7 days"); }],
    "Travel previous 14 days, difference (1,000 km)": ["Travel in the last 14 days", function () { return more("travelled more", "Same travel in 14 days", km(a) + " more in 14 days"); }],
    "Home 3-in-4": [possessive(H) + " 3 in 4", function () { return yes(true, "plays 3 in 4 days", "is not on 3 in 4"); }],
    "Away 3-in-4": [possessive(A) + " 3 in 4", function () { return yes(false, "plays 3 in 4 days", "is not on 3 in 4"); }],
    "Home 4-in-6": [possessive(H) + " 4 in 6", function () { return yes(true, "plays 4 in 6 days", "is not on 4 in 6"); }],
    "Away 4-in-6": [possessive(A) + " 4 in 6", function () { return yes(false, "plays 4 in 6 days", "is not on 4 in 6"); }],
    "Venue elevation (1,000 m)": ["Altitude of the arena", function () { return ["Altitude of the arena", metres(a)]; }],
    "Home elevation change (1,000 m)": [possessive(H) + " change in altitude", function () { return climb(true); }],
    "Away elevation change (1,000 m)": [possessive(A) + " change in altitude", function () { return climb(false); }],
    "High-altitude venue": ["High-altitude arena", function () { return [v ? "High-altitude arena" : "Normal altitude", ""]; }],
    "Neutral site": ["Neutral arena", function () { return [v ? "Played at a neutral arena" : "Not at a neutral arena", ""]; }],
    "Home win % before": [possessive(H) + " record", function () { return record(true); }],
    "Away win % before": [possessive(A) + " record", function () { return record(false); }],
    "Win % difference": ["Record compared", function () { return more("wins more often", "Same record", pct(a) + " more games won"); }],
    "Home streak": [possessive(H) + " current run", function () { return streak(true); }],
    "Away streak": [possessive(A) + " current run", function () { return streak(false); }],
    "Streak difference": ["Current run compared", function () { return more("is on the better run", "A similar run", ""); }],
    "Last-10 win % difference": ["Last ten games compared", function () { return more("has the better last ten", "Same last ten games", pct(a) + " more won"); }],
    "Scoring margin difference": ["Scoring margin", function () { return more("has the better margin", "Same scoring margin", num(a, "point", "points") + " a game"); }],
    "Home Elo": [possessive(H) + " strength", function () { return elo(true); }],
    "Away Elo": [possessive(A) + " strength", function () { return elo(false); }],
    "Elo difference": ["Strength compared", function () { return more("is stronger", "Equal on strength", Math.round(a) + " Elo, with home court"); }],
    "Home minutes unavailable": [possessive(H) + " absences", function () { return out(true); }],
    "Away minutes unavailable": [possessive(A) + " absences", function () { return out(false); }],
    "Availability advantage (minutes)": ["Absences compared", function () { return zero ? ["Same absences", ""] : [(v > 0 ? A : H) + " has more absences", num(a, "min", "min") + " a game more"]; }],
    "Players out, difference": ["Players out", function () { return zero ? ["Same number of players out", ""] : [(v > 0 ? A : H) + " has more players out", num(a, "player", "players") + " more"]; }],
    "Elo difference x rest advantage": ["Strength and rest", null],
    "Win % difference x rest advantage": ["Record and rest", null],
    "Elo difference x availability advantage": ["Strength and absences", null],
    "Rest advantage x travel advantage": ["Rest and travel", null],
    "Win % difference x streak difference": ["Record and current run", null]
  }[name];
  if (!F) return null;
  if (!F[1]) return [F[0], "the two together"];
  return v == null ? [F[0], "not known"] : F[1]();
}
/* ---------- Step by step (pure, tested) ---------- */
/* One game walked through the model. file is steps-<season>.json, made by
   generate_predictions.py in the model's repo: four big questions, then 250 small
   trees, each of them one or two questions. Returns null when the file has no
   steps for this game, else the home team's chance
   start: in a game of two equal teams, first: after each big question, and
   steps: [{ chance, asked: [{ key, limit, value, below }] }] */
function walkSteps(file, factors, id) {
  var game = file && file.games && file.games[id];
  if (!game) return null;
  var model = file.models[game[0]], values = game[1], sum = game[2] == null ? model.start : game[2];
  function chance() { return 1 / (1 + Math.exp(-sum)); }
  /* game[3]: the big questions of the first estimate, before the small steps */
  var sofar = model.start, out = { start: game[3] ? 1 / (1 + Math.exp(-model.start)) : chance(), first: (game[3] || []).map(function (x) {
    sofar += x; return 1 / (1 + Math.exp(-sofar)); }), steps: [] };
  model.trees.forEach(function (node) {
    var asked = [];
    while (Array.isArray(node)) {
      var v = values[node[0]], below = v == null ? !!node[2] : v < node[1];
      asked.push({ key: factors[node[0]][0], limit: node[1], value: v, below: below });
      node = below ? node[3] : node[4];
    }
    sum += node;
    out.steps.push({ chance: chance(), asked: asked });
  });
  return out;
}
/* The fewest decimals at which the limit and the value still show which of
   the two is larger, so that a "No" never stands next to "15 or more, 15". */
function roundPair(limit, value, dp) {
  for (var d = dp || 0; d < 5; d++) {
    var l = +limit.toFixed(d), v = +(+value).toFixed(d);
    if ((value < limit) === (v < l)) return [l, v, d];
  }
  return [limit, value, 5];
}
/* A question of the model in plain words, for home team H and away team A.
   Returns { q: the question, yes: true, false or null when not known yet,
   fact: what is true of this game }. */
function stepWords(ask, H, A) {
  var key = ask.key.replace(/ \((model|incl\. home advantage)\)$/, "");
  var T = ask.limit, known = ask.value != null, v = known ? ask.value : 0, below = ask.below;
  function out(q, yes, fact) { return { q: q, yes: known ? yes : null, fact: known ? fact || "" : "Not known yet" }; }
  function n(x, d) { return Math.abs(x).toLocaleString("en-GB", { minimumFractionDigits: d, maximumFractionDigits: d }); }
  function many(x, d, one, more) { return n(x, d) + " " + (n(x, d) === "1" ? one : more); }
  /* one team's own number. unit(x, decimals) writes it */
  function own(before, after, unit, scale, dp, fact) {
    var p = roundPair(T * scale, v * scale, dp);
    return out(before + unit(p[0], p[2]) + " or more" + after + "?", !below, fact || unit(p[1], p[2]));
  }
  /* a difference. P is ahead when it is above zero, N when it is below */
  function gap(P, N, verb, unit, end, scale, dp, level) {
    var p = roundPair(T * scale, v * scale, dp), size = unit(p[1], p[2]);
    var fact = Math.abs(p[1]) < 1e-9 ? "The same" : (v > 0 ? P : N) + " by " + size;
    if (Math.abs(T) < 1e-6) return out(level, !below, fact);
    if (T > 0) return out(verb(P) + " at least " + unit(p[0], p[2]) + end + "?", !below, fact);
    return out(verb(N) + " over " + unit(p[0], p[2]) + end + "?", below, fact);
  }
  /* two things multiplied: above zero when they point to the same team */
  function pair(same, opposite) {
    var up = T > 1e-6, yes = up ? !below : below, right = up ? v > 0 : v < 0;
    return out(up ? same : opposite, yes, yes ? "" : right ? "Only a little" : Math.abs(v) < 1e-6 ? "No difference" : "The opposite");
  }
  function flag(q) { return out(q, !below, ""); }
  function streak(x) { return Math.abs(x) < 0.5 ? "No run" : (x > 0 ? "Won " : "Lost ") + (Math.abs(x) < 1.5 ? "the last one" : "the last " + Math.round(Math.abs(x))); }
  function plain(x, d) { return n(x, d); }
  function pct(x, d) { return n(x, d) + "%"; }
  function km(x, d) { return n(x, d) + " km"; }
  function metres(x, d) { return n(x, d) + " m"; }
  function mins(x, d) { return n(x, d) + " min"; }
  function days(x, d) { return many(x, d, "day", "days"); }
  function games(x, d) { return many(x, d, "game", "games"); }
  function points(x, d) { return many(x, d, "point", "points"); }
  function hours(x, d) { return many(x, d, "hour", "hours"); }
  function players(x, d) { return many(x, d, "player", "players"); }
  function does(words) { return function (t) { return "Did " + t + " " + words; }; }
  function has(words) { return function (t) { return "Has " + t + " " + words; }; }

  var home = /^Home/.test(key), X = home ? H : A;
  function rest() {
    var fact = v < 0.5 ? "Played the day before" : days(v, 0) + " off";
    return T <= 1 ? out("Did " + X + " have a day off before this?", !below, fact) : own("Did " + X + " have ", " off", days, 1, 0, fact);
  }
  function climb() {
    var fact = Math.abs(v) < 0.0005 ? "No change" : metres(v * 1000, 0) + (v > 0 ? " up" : " down"), p = roundPair(T * 1000, v * 1000, 0);
    return T > 0 ? out("Did " + X + " go up " + metres(p[0], p[2]) + " or more to get here?", !below, fact)
      : out("Did " + X + " come down over " + metres(p[0], p[2]) + " to get here?", below, fact);
  }
  function zone() {
    var fact = Math.abs(v) < 0.25 ? "Same time zone" : hours(v, v % 1 ? 1 : 0) + (v > 0 ? " east" : " west");
    if (Math.abs(T) < 1e-6) return out("Did " + X + " fly west to get here?", below, fact);
    return T > 0 ? out("Did " + X + " cross " + n(T, T % 1 ? 1 : 0) + " or more time zones going east?", !below, fact)
      : out("Did " + X + " cross over " + n(T, T % 1 ? 1 : 0) + " going west?", below, fact);
  }
  function run() {
    return T > 0 ? out("Has " + X + " won " + n(Math.ceil(T), 0) + " or more in a row?", !below, streak(v))
      : out("Has " + X + " lost over " + n(T, 0) + " in a row?", below, streak(v));
  }
  function record() { return own("Has " + X + " won ", " of its games", pct, 100, 0); }
  function strength() { return own("Is " + possessive(X) + " strength (Elo) ", "", plain, 1, 0); }
  function trip() { return own("Did " + X + " travel ", " to get here", km, 1000, 0, v < 0.0005 ? "No travel" : null); }
  function outs() { return own("Do " + possessive(X) + " missing players usually play ", " in total", mins, 1, 0, v < 0.05 ? "Nobody out" : null); }
  function played(d) { return gap(H, A, has("played"), function (x, k) { return n(x, k); }, " more in " + d + " days", 1, 0, "Has " + H + " played as many games in " + d + " days, or more?"); }
  function travelled(d) { return gap(H, A, has("travelled"), km, " more in " + d + " days", 1000, 0, "Has " + H + " travelled as far in " + d + " days, or further?"); }

  var W = {
    "Rest advantage (days)": function () { return gap(H, A, has("had"), days, " more rest", 1, 0, "Has " + H + " had as much rest, or more?"); },
    "Home rest (days)": rest, "Away rest (days)": rest,
    "Home back-to-back": function () { return flag("Did " + H + " play the day before?"); },
    "Away back-to-back": function () { return flag("Did " + A + " play the day before?"); },
    "Home travel into game (1,000 km)": trip, "Away travel into game (1,000 km)": trip,
    "Travel advantage (1,000 km)": function () { return gap(A, H, does("travel"), km, " further", 1000, 0, "Did " + A + " travel as far, or further?"); },
    "Home time-zone change (hrs)": zone, "Away time-zone change (hrs)": zone,
    "Time-zone advantage (hrs)": function () { return gap(H, A, has("got"), hours, " less time change", 1, 0, "Has " + H + " got as little time change, or less?"); },
    "Games previous 7 days, difference": function () { return played(7); },
    "Games previous 14 days, difference": function () { return played(14); },
    "Back-to-backs previous 14 days, difference": function () { return gap(H, A, has("had"), function (x, k) { return many(x, k, "back-to-back", "back-to-backs"); }, " more in 14 days", 1, 0, "Has " + H + " had as many back-to-backs in 14 days, or more?"); },
    "Travel previous 7 days, difference (1,000 km)": function () { return travelled(7); },
    "Travel previous 14 days, difference (1,000 km)": function () { return travelled(14); },
    "Home 3-in-4": function () { return flag("Is this " + possessive(H) + " third game in four days?"); },
    "Away 3-in-4": function () { return flag("Is this " + possessive(A) + " third game in four days?"); },
    "Home 4-in-6": function () { return flag("Is this " + possessive(H) + " fourth game in six days?"); },
    "Away 4-in-6": function () { return flag("Is this " + possessive(A) + " fourth game in six days?"); },
    "Venue elevation (1,000 m)": function () { return own("Is the arena ", " above sea level", metres, 1000, 0); },
    "Home elevation change (1,000 m)": climb, "Away elevation change (1,000 m)": climb,
    "High-altitude venue": function () { return flag("Is the arena at high altitude?"); },
    "Neutral site": function () { return flag("Is it a neutral arena?"); },
    "Home win % before": record, "Away win % before": record,
    "Win % difference": function () { return gap(H, A, has("won"), pct, " more of its games", 100, 0, "Has " + H + " won as many of its games, or more?"); },
    "Home streak": run, "Away streak": run,
    "Streak difference": function () { return gap(H, A, function (t) { return "Is " + possessive(t) + " run"; }, games, " better", 1, 0, "Is " + possessive(H) + " run as good, or better?"); },
    "Last-10 win % difference": function () { return gap(H, A, has("won"), pct, " more of its last ten", 100, 0, "Has " + H + " won as many of its last ten, or more?"); },
    "Scoring margin difference": function () { return gap(H, A, function (t) { return "Is " + possessive(t) + " scoring margin"; }, points, " better", 1, 1, "Is " + possessive(H) + " scoring margin as good, or better?"); },
    "Home Elo": strength, "Away Elo": strength,
    "Elo difference": function () { return gap(H, A, function (t) { return "With home court, is " + t; }, plain, " Elo stronger", 1, 0, "With home court, is " + H + " as strong, or stronger?"); },
    "Home minutes unavailable": outs, "Away minutes unavailable": outs,
    "Availability advantage (minutes)": function () { return gap(A, H, function (t) { return "Do " + possessive(t) + " missing players usually play"; }, mins, " more than " + possessive(T > 0 ? H : A), 1, 0, "Do " + possessive(A) + " missing players usually play as much as " + possessive(H) + ", or more?"); },
    "Players out, difference": function () { return gap(A, H, function (t) { return "Is " + t + " missing"; }, players, " more", 1, 0, "Is " + A + " missing as many players, or more?"); },
    "Elo difference x rest advantage": function () { return pair("Is the stronger team clearly more rested?", "Is the stronger team clearly less rested?"); },
    "Win % difference x rest advantage": function () { return pair("Is the team with the better record more rested?", "Is the team with the better record less rested?"); },
    "Elo difference x availability advantage": function () { return pair(T < 0.5 ? "Is the stronger team missing less?" : T < 5 ? "Is the stronger team missing clearly less?" : "Is the stronger team missing far less?", T > -8 ? "Is the stronger team missing clearly more?" : "Is the stronger team missing far more?"); },
    "Rest advantage x travel advantage": function () { return pair("Did the more rested team also travel " + (T < 0.8 ? "less?" : "clearly less?"), "Did the more rested team travel further?"); },
    "Win % difference x streak difference": function () { return pair("Is the team with the better record also on the better run?", "Is the team with the better record on the worse run?"); }
  }[key];
  if (W) return W();
  var p = roundPair(T, v, 2); /* a new input without words yet */
  return out(key + ": " + p[0] + " or more?", !below, String(p[1]));
}
/* The questions of one step. The inputs without a number can come twice in a
   step with another limit; the second one then says only how it differs. */
function askedWords(asked, H, A) {
  var words = asked.map(function (a) { return stepWords(a, H, A); });
  if (words.length > 1 && words[0].q === words[1].q)
    words[1].q = Math.abs(asked[1].limit) > Math.abs(asked[0].limit) ? "And by an even bigger margin?" : "Or by a smaller margin?";
  return words;
}
/* The five factors that pushed most, whatever the direction. */
function mainFactors(rows, n) {
  return rows.slice().sort(function (a, b) { return Math.abs(b.shap) - Math.abs(a.shap); }).slice(0, n || 5);
}
/* The arrows, exactly as in the prediction app: SHAP values for a home
   win, highest at the top, lowest at the bottom. x is [factor, value, SHAP]. */
function forceRows(factors, p) {
  return p.x.map(function (x) {
    var f = factors[x[0]], name = f[0], meaning = f[1];
    /* The model's Elo carries over between seasons; the Elo in the
       comparison above restarts at 1500 each season. Same name, different
       number (typically ~80 points apart), so label and explain it. */
    if (name === "Home Elo" || name === "Away Elo") {
      name += " (model)";
      /* feeds made before the wording fix still carry this phrase */
      meaning = meaning.replace(" (pulled part-way back to 1500)", "");
      if (meaning.indexOf("restarts") < 0) meaning +=
        " This is the model's Elo: it carries over from last season" +
        ", while the Elo in the comparison" +
        " above restarts at 1500 every season, so the two numbers differ," +
        " typically by about 80 points. Both are right; they are not the" +
        " same rating.";
    }
    return { key: f[0], raw: x[1], name: name, meaning: meaning, value: factorValue(x[1], f[2]), shap: x[2] };
  }).sort(function (a, b) { return b.shap - a.shap; });
}

/* The four big questions in words: [title, one word for the chart, what the model
   saw]. game is one game of steps-<season>.json:
   [which model, the inputs, start of the small steps, the four big questions, topics] */
function moveWords(names, game, H, A) {
  function v(n) { return game[1][names.indexOf(n)]; }
  function by(x, unit, dp, words) {
    var n = x == null ? null : Math.abs(x).toFixed(dp);
    return n == null ? "Not known yet." : +n === 0 ? "Both teams are the same here." : (x > 0 ? H : A) + " " + words + ", by " + n + " " + (unit || (+n === 1 ? "point" : "points") + " a game") + ".";
  }
  var h = v("Home back-to-back"), a = v("Away back-to-back"), eh = v("Home Elo (model)"), ea = v("Away Elo (model)");
  return [["How strong are the teams?", "Strength", by(eh == null || ea == null ? null : eh - ea, "Elo", 0, "is stronger")],
    ["Who can play?", "Players", (v("Players available, difference (points)") == null ? "Not known yet. The model then leans a little to the home team." : by(v("Players available, difference (points)"), "", 1, "has the better players available"))],
    ["Who wins by more?", "Margin", by(v("Scoring margin difference"), "", 1, "has the better scoring margin")],
    ["Who played yesterday?", "B2B", h && a ? "Both teams did." : h || a ? "Only " + (h ? H : A) + " did." : "Neither team did."]];
}
/* ---------- The corrections of Step by step (pure, tested) ----------
   The model corrects itself in 250 small steps and comes back to the same
   questions many times. Here the steps are added up by the topic of their first
   question, biggest first. show: how many get a place of their own; the others are
   added up in one last place. The end is always the same win chance. */
/* The topic of an input, as in TOPICS in generate_predictions.py. */
var STEP_TOPICS = [[/unavailable|availability|Players out/i, "missing players"], [/^(Rest advantage x travel|.*(travel|time-zone))/i, "travel"], [/previous|3-in-4|4-in-6/, "recent games"],
  [/rest|back-to-back/i, "rest"], [/win %|streak|margin/i, "past results"], [/Elo/, "team strength"], [/elevation|altitude|Neutral/, "the arena"]];
function stepTopic(key) {
  for (var i = 0; i < STEP_TOPICS.length; i++) if (STEP_TOPICS[i][0].test(key)) return STEP_TOPICS[i][1];
  return key;
}
function logOdds(p) { return Math.log(p / (1 - p)); }
function stepCorrections(walk, show) {
  var at = logOdds(walk.first.length ? walk.first[walk.first.length - 1] : walk.start), sum = at, by = {}, all = [];
  walk.steps.forEach(function (s, i) {
    var now = logOdds(s.chance), id = s.asked.length ? stepTopic(s.asked[0].key) : "the average game", c = by[id];
    if (!c) all.push(c = by[id] = { name: id, asked: [], also: {}, times: 0, push: 0, steps: [] });
    c.times++; c.push += now - at; c.steps.push([i, now - at]); at = now;
    s.asked.forEach(function (a) { var t = stepTopic(a.key); if (t === id) c.asked.push(a); else c.also[t] = (c.also[t] || 0) + 1; });
  });
  all.forEach(function (c) { c.asked = mainAsked(c.asked); });
  all.sort(function (a, b) { return Math.abs(b.push) - Math.abs(a.push); });
  var list = all.slice(0, show), rest = all.slice(show);
  if (rest.length) list.push({ rest: rest.length, times: rest.reduce(function (n, c) { return n + c.times; }, 0), push: rest.reduce(function (n, c) { return n + c.push; }, 0) });
  list.forEach(function (c) { sum += c.push; c.chance = 1 / (1 + Math.exp(-sum)); });
  return { all: all, list: list };
}
/* The questions to show for a correction, three at most: what it asked most,
   and first the ones with a number of their own. The same thing is asked with
   several limits; the closest one on each side of the value says it all: a
   team with 5 that is under 17 is under 30 too. */
function mainAsked(asked) {
  var n = {}, near = {}, keys = [], first = [], more = [];
  asked.forEach(function (a) {
    if (!n[a.key]) { n[a.key] = 0; near[a.key] = {}; keys.push(a.key); }
    n[a.key]++;
    var side = a.below || a.value == null ? "under" : "over", now = near[a.key][side];
    if (!now || (side === "under" ? a.limit < now.limit : a.limit > now.limit)) near[a.key][side] = a;
  });
  function both(k) { return / x /.test(k) ? 1 : 0; } /* two inputs multiplied */
  keys.sort(function (a, b) { return both(a) - both(b) || n[b] - n[a]; }).forEach(function (k) {
    var two = [near[k].under, near[k].over].filter(Boolean).sort(function (a, b) { return Math.abs(a.limit - a.value) - Math.abs(b.limit - b.value); });
    first.push(two[0]); if (two[1]) more.push(two[1]);
  });
  return first.concat(more).slice(0, 3).sort(function (a, b) { return keys.indexOf(a.key) - keys.indexOf(b.key); });
}
function capital(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
function pointsWords(d) {
  var a = Math.abs(d), n = a.toFixed(1);
  return a < 0.05 ? "less than 0.1 points" : n + (n === "1.0" ? " point" : " points");
}
/* What a stop did to the chance of team T, in percent before and after. */
function moveWord(before, after, T) {
  var d = after - before, a = before.toFixed(1), b = after.toFixed(1);
  if (Math.abs(d) < 0.005) return "So nothing changes.";
  if (a === b || Math.abs(d) < 0.05) return "So " + T + " goes " + (d > 0 ? "up" : "down") + " by less than 0.1 points.";
  return "So " + T + " goes " + (d > 0 ? "up" : "down") + " from " + a + "% to " + b + "%.";
}
/* The whole game in a few sentences. o: { start, moves: [4 changes], facts,
   fix, about, end }, all in points for T; home: the home team. */
function winStory(o, T, O, home) {
  var nouns = [["Team strength", "gives"], ["The available players", "give"], ["The scoring margin", "gives"], ["The back-to-back", "costs"]];
  function who(d) { return d > 0 ? T : O; }
  function pts(d) { var n = Math.round(Math.abs(d)); return n + (n === 1 ? " point" : " points"); }
  var by = o.moves.map(function (d, i) { return [d, i]; }).filter(function (x) { return Math.abs(x[0]) >= 0.5; }).sort(function (a, b) { return Math.abs(b[0]) - Math.abs(a[0]); });
  var s = [home + " starts at " + Math.round(home === T ? o.start : 100 - o.start) + "%" + (home === T ? "" : " and " + T + " at " + Math.round(o.start) + "%") + ", because the home team wins more often."];
  if (!by.length) s.push("The four big questions change very little, because the teams are so close.");
  else {
    var i = by[0][1], fact = /^Not known/.test(o.facts[i]) ? "it is not known yet how good the available players are, and then the model leans a little to the home team" : i === 3 ? o.facts[3].replace(/ did\.$/, " played yesterday").replace(/^Only/, "only") : o.facts[i].replace(/\.$/, "");
    s.push("What counts most after that: " + fact.replace(/^Both/, "both") + ". That adds " + pts(by[0][0]) + " to " + possessive(who(by[0][0])) + " win chance.");
    var last = who(by[0][0]), more = by.slice(1).map(function (x, j) {
      var n = nouns[x[1]], team = who(x[0]), same = team === last; last = team;
      if (x[1] === 3) return (j ? "the" : "The") + " back-to-back costs " + (team === T ? O : T) + " " + pts(x[0]);
      return (j ? n[0].charAt(0).toLowerCase() + n[0].slice(1) : n[0]) + " " + (same ? n[1].replace("give", "add") : n[1] + " " + team) + " " + pts(x[0]);
    });
    if (more.length) s.push((more.length > 1 ? more.slice(0, -1).join(", ") + " and " : "") + more[more.length - 1] + ".");
  }
  s.push(Math.abs(o.fix) < 0.5 ? "The small corrections at the end change almost nothing."
    : "The small corrections at the end give " + who(o.fix) + " " + pts(o.fix) + ", and the biggest one is about " + o.about + ".");
  s.push("That makes " + o.end + "% for " + T + ".");
  return s;
}
/* ---------- What if (pure, tested) ----------
   The win chance again with other minutes for the players. It uses the same
   trees as Step by step, so it needs nothing from a server. */
function treesSum(model, values) {
  return model.trees.reduce(function (sum, node) {
    while (Array.isArray(node)) {
      var v = values[node[0]];
      node = (v == null ? !!node[2] : v < node[1]) ? node[3] : node[4];
    }
    return sum + node;
  }, 0);
}
/* A player of players-<season>.json as an object. weight is his part of the
   team's minutes, value his points a game against an average player, draws
   the same value worked out from other samples of past games. */
function readPlayer(r) {
  return { id: r[0], name: r[1], score: r[2], lo: r[3], hi: r[4], usual: r[5], weight: r[6], value: r[7], out: !!r[8], draws: r[9] };
}
/* How strong a team is with these minutes. minutes: { id: minutes } for the
   players someone changed. Everyone else shares what is left as usual, and
   a team with too few players fills up with bench players (low). */
function lineupStrength(players, low, minutes, draw) {
  var full = 0, rest = 0, sum = 0, used = 0, fixed = [];
  players.forEach(function (p) {
    var m = minutes[p.id], v = draw == null ? p.value : p.draws[draw];
    if (m == null ? p.out : p.out && !m) return;
    full += p.weight;
    if (m == null) { rest += p.weight; sum += p.weight * v; }
    else { var w = p.weight * m / p.usual; used += w; fixed.push([w, v]); }
  });
  full = Math.max(200, full);
  var bench = Math.max(0, 200 - rest - used), share = Math.min(0.98, used / full);
  var others = rest + bench ? (sum + bench * low) / (rest + bench) : low;
  return 5 * (fixed.reduce(function (s, f) { return s + (used ? f[0] / used : 0) * share * f[1]; }, 0) + (1 - share) * others);
}
/* The model's inputs with other minutes. A player with fewer minutes counts
   as partly out, a player with none as out. */
function whatIfValues(names, values, teams, minutes) {
  var v = values.slice(), at = {};
  names.forEach(function (n, i) { at[n] = i; });
  [["home", "Home", -1], ["away", "Away", 1]].forEach(function (s) {
    var lost = 0, n = 0, k = at[s[1] + " minutes unavailable"], some = false;
    teams[s[0]].forEach(function (p) {
      var m = minutes[p.id];
      if (m == null) return;
      some = true;
      lost += p.out ? -Math.min(m, p.usual) : p.usual - Math.min(m, p.usual);
      n += p.out ? (m ? -1 : 0) : (m ? 0 : 1);
    });
    if (!some) return;
    v[k] = Math.max(0, (v[k] || 0) + lost);
    v[at["Players out, difference"]] += s[2] * n;
    var gap = v[at["Away minutes unavailable"]] - v[at["Home minutes unavailable"]];
    v[at["Availability advantage (minutes)"]] = gap;
    v[at["Elo difference x availability advantage"]] = v[at["Elo difference (incl. home advantage)"]] / 100 * gap / 10;
  });
  return v;
}
/* The home team's chance with these minutes, and the same from each sample
   of past games, so that the app can say how sure the change is. */
function whatIfChance(names, model, game, file, id, minutes) {
  var teams = file.games[id], trees = treesSum(model, whatIfValues(names, game[1], teams, minutes));
  function chance(x) { return 1 / (1 + Math.exp(-x)); }
  function moved(draw) {
    return lineupStrength(teams.home, teams.low, minutes, draw) - lineupStrength(teams.home, teams.low, {}, draw) -
      lineupStrength(teams.away, teams.low, minutes, draw) + lineupStrength(teams.away, teams.low, {}, draw);
  }
  return { chance: chance(game[2] + file.slope * moved() + trees),
    draws: file.slopes.map(function (s, i) { return chance(game[2] + s * moved(i) + trees); }) };
}
/* The path of an arc on a ring of radius r, from and to between 0 and 100. */
function ringArc(c, r, from, to) {
  function at(x) { var a = (x / 50 - 0.5) * Math.PI; return (c + r * Math.cos(a)).toFixed(2) + " " + (c + r * Math.sin(a)).toFixed(2); }
  return "M" + at(from) + "A" + r + " " + r + " 0 " + (to - from > 50 ? 1 : 0) + " 1 " + at(Math.min(to, from + 99.9));
}

/* ---------- Tired and fresh (pure, tested) ---------- */
/* Tired: the team played the day before. Fresh: it did not. */
function isTired(profile) { return profile === "B2B" || profile === "3IN4-B2B"; }
/* "tired" when this team is the only tired one, "fresh" when it is the
   only fresh one, null when both teams are the same. */
function nightOf(r) {
  if (!r || !r.profile || !r.oppProfile) return null;
  var mine = isTired(r.profile), theirs = isTired(r.oppProfile);
  return mine === theirs ? null : mine ? "tired" : "fresh";
}
/* Points a back-to-back costs, from the results in EVIDENCE. */
function nightCost(profile) {
  return profile === "3IN4-B2B" ? EVIDENCE[0][1] : profile === "B2B" ? EVIDENCE[1][1] : 0;
}
/* One team's one-sided nights. span: "all", "played" or "left". The Cup
   final and play-in games stay out, as in the other season totals. */
function nightCounts(rows, span) {
  var out = { tired: 0, fresh: 0, points: 0, tiredRows: [], freshRows: [] };
  (rows || []).filter(countsRegular).forEach(function (r) {
    var left = r.outcome == null, kind = nightOf(r);
    if (!kind || (span === "played" && left) || (span === "left" && !left)) return;
    out[kind]++; out[kind + "Rows"].push(r);
    out.points += kind === "fresh" ? nightCost(r.oppProfile) : -nightCost(r.profile);
  });
  out.points = Math.round(out.points * 10) / 10;
  return out;
}
/* All teams, worst balance first. Ties: more nights as the tired team
   first, then the alphabet. */
function nightTable(byTeam, span) {
  return Object.keys(byTeam).map(function (t) {
    var c = nightCounts(byTeam[t], span);
    return { tri: t, tired: c.tired, fresh: c.fresh, points: c.points };
  }).sort(function (a, b) {
    return a.points - b.points || b.tired - a.tired || (a.tri < b.tri ? -1 : 1); });
}
function signed(v, dp) {
  var t = Math.abs(v).toFixed(dp == null ? 0 : dp);
  return (+t === 0 ? "" : v > 0 ? "+" : "\u2212") + t;
}
/* The home team's win chance when you only know how good both teams are
   and who is tired. Fitted on 9,718 regular-season games from October 2018
   to 23 December 2026. Fixed numbers, like EVIDENCE. gap: how many points
   better the home team is; perElo: points for one Elo of difference. */
var TIRED_FIT = { home: 0.2388, point: 0.1296, perElo: 0.0423, "3IN4-B2B": 0.2918, "B2B": 0.2143 };
/* tired: "home", "away" or null (nobody or both). profile: of that team. */
function chanceBy(gap, tired, profile) {
  var cost = tired ? TIRED_FIT[profile] : 0;
  return 100 / (1 + Math.exp(-(TIRED_FIT.home + TIRED_FIT.point * gap + (tired === "home" ? -cost : cost))));
}
/* Points of win chance that a one-sided night takes from the tired team. */
function tiredSwing(gap, tired, profile) {
  return Math.round(Math.abs(chanceBy(gap, tired, profile) - chanceBy(gap, null)));
}
/* What changes in the box score of a tired team, points per 100
   possessions with the 95% range, same games. */
var TIRED_BOX = [["They score fewer", 1.1, 0.7, 1.5], ["They give up more", 1.3, 0.9, 1.7]];

/* ---------- Injury report (pure, tested) ----------
   One team's part of the server's /v1/injuries: for every game the last
   version of the official report before tip-off, oldest first. Each has
   date, filed (has the team sent it), report_time and players with
   player_id, player, status, reason, type, out_since and missed_before.
   Players with the G League team are listed as out by the league, but
   they are not injured, so they are only counted. */
function playerId(p) { return String(p.player_id || p.player); }
function notGLeague(p) { return p.type !== "g_league"; }
/* Only the team's own games of this season, in order. */
function teamReports(games, rows) {
  var dates = {};
  rows.forEach(function (r) { dates[r.game_date_local] = 1; });
  return (games || []).filter(function (g) { return dates[g.date]; })
    .sort(function (a, b) { return a.date < b.date ? -1 : 1; });
}
/* The newest list, or the one for the game on `date`. A team that has not
   sent its list for a coming game is unknown, not healthy: then it is the
   list of its last game, and own is false. A played game only has its own. */
function reportFor(reports, date, played) {
  var filed = reports.filter(function (r) { return r.filed && (!date || r.date <= date); });
  var last = filed[filed.length - 1];
  if (!last || (played && last.date !== date)) return null;
  return { report: last, own: !date || last.date === date };
}
/* Who is out or in doubt on one list: Out first, longest absence first. */
var LISTED = ["Out", "Doubtful", "Questionable", "Probable"];
function listedPlayers(report) {
  return report.players.filter(function (p) { return notGLeague(p) && LISTED.indexOf(p.status) >= 0; })
    .sort(function (a, b) {
      return LISTED.indexOf(a.status) - LISTED.indexOf(b.status) ||
        (b.missed_before || 0) - (a.missed_before || 0) || (a.player < b.player ? -1 : 1); });
}
function leagueDuty(report) {
  return report.players.filter(function (p) { return p.status === "Out" && !notGLeague(p); }).length;
}
/* Every absence: a run of the team's games one player was out for. */
function absences(reports) {
  var open = {}, all = [];
  reports.forEach(function (r) {
    if (!r.filed) return;
    var still = {};
    r.players.forEach(function (p) {
      if (p.status !== "Out" || !notGLeague(p)) return;
      var k = playerId(p), run = open[k];
      if (!run) all.push(run = { player_id: p.player_id, player: p.player, first: r.date, games: 0, type: p.type });
      run.last = r.date; run.games++; run.reason = p.reason; still[k] = run;
    });
    open = still;
  });
  return all;
}
/* Absences that ended in the 31 days before one list, newest first. */
function recentAbsences(reports, report) {
  var from = addDays(report.date, -31), out = {};
  listedPlayers(report).forEach(function (p) { out[playerId(p)] = 1; });
  return absences(reports.filter(function (r) { return r.date <= report.date; }))
    .filter(function (a) { return a.last < report.date && a.last >= from && !out[playerId(a)]; }).reverse();
}
/* Puts a newer version of a game's list in its place. Gives back the same
   lists when there is nothing newer. */
function withNewer(reports, fresh) {
  if (!fresh || !fresh.filed) return reports;
  var old = reports.filter(function (r) { return r.date === fresh.date; })[0];
  if (old && old.filed && old.report_time >= fresh.report_time) return reports;
  return reports.filter(function (r) { return r !== old; }).concat([fresh])
    .sort(function (a, b) { return a.date < b.date ? -1 : 1; });
}

/* ---------- Injury history (pure, tested) ----------
   Every time a player missed games of his team with a new injury on the
   report. Injury management or recovery counts too when it kept him out for
   more than a week, because some long injuries are never listed otherwise.
   { player id: [{ last, first, back, seen, games, reason }] }. last: his last game
   before it, null when he started the season out. first: the first game he
   missed. back: the day he played again, or null. seen: the last
   report with him on it. games: how many his team played without him. */
var ONGOING_INJURY = /manag|maint|recover|rehab/i, ILLNESS = /illness|flu|covid|virus|sick|infection|health and safety|protocols/i;
function injuryAbsences(logs, reports) {
  var teamDays = {}, byPlayer = {}, listed = {}, out = {};
  logs.forEach(function (l) {
    var d = String(l.date || l.game_date).slice(0, 10), t = l.team || l.team_tricode;
    if (!(+l.minutes > 0)) return;
    (teamDays[t] = teamDays[t] || {})[d] = 1;
    (byPlayer[l.player_id] = byPlayer[l.player_id] || []).push({ date: d, team: t });
  });
  Object.keys(teamDays).forEach(function (t) { teamDays[t] = Object.keys(teamDays[t]).sort(); });
  Object.keys(reports).forEach(function (t) {
    reports[t].forEach(function (r) { r.players.forEach(function (p) {
      var fresh = isNewInjury(p);
      if (!fresh && !(p.status === "Out" && p.type === "injury" && ONGOING_INJURY.test(p.reason) && !ILLNESS.test(p.reason))) return;
      var id = playerId(p);
      (listed[id] = listed[id] || {})[r.date] = { reason: p.reason, fresh: fresh, team: t };
    }); });
  });
  /* The absence between two days, if it was an injury. */
  function add(id, t, last, back) {
    function between(d) { return (!last || d > last) && (!back || d < back); }
    var lists = Object.keys(listed[id]).filter(between).sort();
    if (!lists.length) return;
    var first = (teamDays[t] || []).filter(between)[0], end = back || lists[lists.length - 1] + "z", games = 0;
    /* Traded while he was out: from the first list of the new team on, its games count. */
    var moves = [[last || "", t || listed[id][lists[0]].team]];
    lists.forEach(function (d) { var now = listed[id][d].team; if (now !== moves[moves.length - 1][1]) moves.push([d, now]); });
    moves.forEach(function (m, i) {
      var to = i + 1 < moves.length ? moves[i + 1][0] : end;
      games += (teamDays[m[1]] || []).filter(function (d) { return (i ? d >= m[0] : d > m[0]) && d < to; }).length;
    });
    /* The report changes its words from day to day: the one used most often. */
    var fresh = lists.filter(function (d) { return listed[id][d].fresh; }), count = {};
    (fresh.length ? fresh : lists).forEach(function (d) { var why = listed[id][d].reason; count[why] = (count[why] || 0) + 1; });
    var reason = Object.keys(count).sort(function (x, y) { return count[y] - count[x]; })[0];
    var a = { last: last, first: first && first < lists[0] ? first : lists[0], back: back, seen: lists[lists.length - 1], games: Math.max(1, games), reason: reason };
    if (fresh.length || isLongInjury(a)) (out[id] = out[id] || []).push(a);
  }
  Object.keys(listed).forEach(function (id) {
    var g = (byPlayer[id] || []).sort(function (a, b) { return a.date < b.date ? -1 : 1; });
    if (!g.length) return add(id, null, null, null);
    add(id, g[0].team, null, g[0].date);
    g.forEach(function (x, i) { add(id, x.team, x.date, g[i + 1] ? g[i + 1].date : null); });
  });
  return out;
}
/* Longer than a week. While he is not back, up to the last report with him. */
function isLongInjury(a) {
  return parseDate(a.back || a.seen) - parseDate(a.last || a.first) > JUST_BACK.daysOut * 86400000;
}
/* What a player had by one day. absences: this season's, last: how many long
   injuries he had last season. */
function injuryHistory(absences, day, last) {
  var before = (absences || []).filter(function (a) { return a.first <= day; }), from = parseDate(day) - JUST_BACK.daysAgo * 86400000;
  return { recent: before.filter(function (a) { return a.back && !isLongInjury(a) && parseDate(a.last || a.first) >= from; }).length,
    season: before.filter(function (a) { return isLongInjury(a); }).length, last: last || 0 };
}
/* Players in 100 who got injured for more than a week in their next ten games,
   and the 95% range, by how many of these injuries they had: none, one or two,
   three or more, at most two of each kind. Regulars since 2019-20. */
var INJURY_RATES = [["None", 11, 10, 12], ["1 or 2", 17, 16, 18], ["3 or more", 25, 24, 27]];
/* ---------- Parts of the body (pure, tested) ----------
   [key, name, words in the report]. The first that fits counts, so the more
   exact ones come first. */
var BODY_PARTS = [["achilles", "Achilles", /achil/], ["calf", "Calf", /calf|soleus|gastroc/], ["hamstring", "Hamstring", /hamstr/], ["quad", "Thigh", /quad|thigh|femur\b/],
  ["knee", "Knee", /knee|patel|\bacl\b|\bmcl\b|\bpcl\b|\blcl\b|menisc|poplit|condyle/], ["ankle", "Ankle", /ankl?e/], ["foot", "Foot", /foot|toe\b|toes|plantar|heel|metatars|navicular|jones|calcan|\bmtp\b/],
  ["shin", "Lower leg", /tibia|shin|fibula|tib.fib|leg\b|peroneal/], ["hip", "Hip and groin", /groin|adductor|hip\b|glute|pelvi|hernia|abductor|glut|pubal|ischial|iliac/],
  ["upperback", "Upper back", /(mid|upper)[ /a-z]*back|thoracic|scapul|rhomboid/], ["lowback", "Lower back", /back\b|lumbar|sacr|spin|disc\b|sciatic|tailbone|\bsi\b/], ["neck", "Neck", /neck|cervical|trap/],
  ["forearm", "Forearm", /forearm|radius/], ["shoulder", "Shoulder", /shoulder|rotator|clavic|\bac joint|labr/], ["elbow", "Elbow", /elbow|ulnar|\bucl\b|olecran/], ["hand", "Hand and wrist", /hand\b|wrist|finger|thumb|scaph|knuckle|metacarp/], ["arm", "Upper arm", /bicep|tricep|arm\b|humer/],
  ["chest", "Chest", /rib|chest|pector|pec\b|stern|costal/], ["abdomen", "Abdomen", /obliq|abdom|abdominal|core\b/], ["head", "Head", /head|concus|nose|nasal|eye|face|facial|orbit|jaw|ear\b|skull|sinus/]];
var MIDDLE_PARTS = ["lowback", "upperback", "neck", "chest", "abdomen", "head"]; /* no left and right */
/* The part in a reason of the report: { part, name, side }, or null when it
   names none. side: "L", "R", or "" for the middle, both sides or not said. */
function bodyPart(reason) {
  var t = String(reason).toLowerCase().replace("injury/illness", ""), hit = BODY_PARTS.filter(function (p) { return p[2].test(t); })[0];
  if (!hit) return null;
  var mid = MIDDLE_PARTS.indexOf(hit[0]) >= 0, l = /\bleft\b|\bl\b/.test(t), r = /\bright\b|\br\b/.test(t);
  return { part: hit[0], name: hit[1], side: mid || l === r ? "" : l ? "L" : "R" };
}
/* One row of absences.json: season, last game before it, first game missed,
   back, last report with him, games missed, reason. */
function readAbsence(r) {
  var p = bodyPart(r[6]) || { part: "", side: "" };
  var a = { season: r[0], last: r[1], first: r[2], back: r[3], seen: r[4], games: r[5], reason: r[6], part: p.part, side: p.side };
  a.key = a.part ? a.part + a.side : "";
  a.days = Math.round((parseDate(a.back || a.seen) - parseDate(a.last || a.first)) / 86400000);
  a.long = a.days > 7;
  return a;
}
/* Is this absence about part k of the map, "kneeL"? Without a side in the
   report it counts for both. */
function aboutPart(a, k) { return !!a.part && (a.key === k || !a.side && (a.part + "L" === k || a.part + "R" === k)); }
/* Games missed and times out for each part of the map. */
function byPart(list) {
  var o = {};
  list.forEach(function (a) {
    (!a.part ? [] : a.side || MIDDLE_PARTS.indexOf(a.part) >= 0 ? [a.key] : [a.part + "L", a.part + "R"]).forEach(function (k) { o[k] = o[k] || { games: 0, times: 0 }; o[k].games += a.games; o[k].times++; });
  });
  return o;
}
/* ---------- Just back (pure, tested) ---------- */
/* Injuries on the report that are not new ones. */
var NOT_NEW_INJURY = new RegExp("illness|flu|covid|virus|sick|infection|manag|maint|recondition|" +
  "conditioning|recover|rehab|gastro|migraine|dental|tooth|health and safety|protocols|headache|" +
  "stomach|respir|appendi|allerg|fever", "i");
function isNewInjury(p) {
  return p.status === "Out" && p.type === "injury" && !NOT_NEW_INJURY.test(p.reason);
}
var JUST_BACK = { minutes: 15, games: 5, daysOut: 7, daysAgo: 28 };
/* Regulars who missed up to a week with an injury in the last four weeks
   and have played again, and the team each traded player is with now.
   logs: this season's player games, all teams. reports: { DEN: [...] },
   the injury reports of each team. today: "YYYY-MM-DD". */
function justBack(logs, reports, today) {
  var DAY = 86400000, now = parseDate(today), teamDays = {}, byPlayer = {}, listed = {};
  logs.forEach(function (l) {
    if (!(+l.minutes > 0)) return;
    var d = String(l.date || l.game_date).slice(0, 10), t = l.team || l.team_tricode;
    (teamDays[t] = teamDays[t] || {})[d] = 1;
    (byPlayer[l.player_id] = byPlayer[l.player_id] || []).push(
      { date: d, team: t, minutes: +l.minutes, name: l.player_name || l.player });
  });
  Object.keys(teamDays).forEach(function (t) { teamDays[t] = Object.keys(teamDays[t]).sort(); });
  Object.keys(reports).forEach(function (t) {
    reports[t].forEach(function (r) { r.players.forEach(function (p) {
      if (isNewInjury(p)) listed[t + "|" + r.date + "|" + playerId(p)] = p; }); });
  });
  var players = [], movedTo = {};
  Object.keys(byPlayer).forEach(function (id) {
    var g = byPlayer[id].sort(function (a, b) { return a.date < b.date ? -1 : 1; });
    var last = g[g.length - 1], hit = null;
    if (g.some(function (x) { return x.team !== last.team; })) movedTo[id] = { team: last.team, name: last.name };
    var usual = g.reduce(function (s, x) { return s + x.minutes; }, 0) / g.length;
    /* Playing again: he was in one of his team's last two games. */
    if (last.date < teamDays[last.team].slice(-2)[0]) return;
    if (g.length < JUST_BACK.games || usual < JUST_BACK.minutes) return;
    for (var i = 0; i < g.length - 1; i++) {
      var a = g[i], b = g[i + 1];
      if (a.team !== b.team || now - parseDate(a.date) > JUST_BACK.daysAgo * DAY ||
          parseDate(b.date) - parseDate(a.date) > JUST_BACK.daysOut * DAY) continue;
      var missed = teamDays[a.team].filter(function (d) { return d > a.date && d < b.date; });
      var why = missed.length && listed[a.team + "|" + missed[0] + "|" + id];
      if (why) hit = { player_id: id, player: last.name, team: last.team, reason: why.reason,
        missed: missed.length, back: b.date, games: g.length - 1 - i,
        times: (hit ? hit.times : 0) + 1 };
    }
    if (hit) players.push(hit);
  });
  players.sort(function (a, b) { return a.back < b.back ? 1 : a.back > b.back ? -1 : a.player < b.player ? -1 : 1; });
  return { players: players, movedTo: movedTo };
}
/* "A", "A and B", "A, B and C" */
function nameList(names) {
  return names.length < 2 ? names.join("") : names.slice(0, -1).join(", ") + " and " + names[names.length - 1];
}

if (typeof module !== "undefined" && module.exports) {
  module.exports = { deriveProfile, rawIndex, movingIndex, computeSeason,
    restIndex, annotatePlayerLoads, DEFAULT_WEIGHTS, CLASSIC_WEIGHTS, setDensityMid, parseDate, watchFlags,
    seasonSummary, loadMetrics, travelDirection, lateFinishes, returnRamp,
    annotateEloForm, gameDifficulty, regularSeasonOnly,
    nextGame, defaultGameDate, seasonOver,
    filterLogsToSchedule, twoPoint, PROFILE_LABEL,
    cupLabel, countsRegular, extraGamesLabel, cleanPlace, venueLabel,
    availabilityTotal, documentTitle,
    CONFERENCE, ordinal, densityBlend, tileColor, stripColor,
    teamVerdict, gameVerdict, playersVerdict, leagueVerdict,
    mapOldAddress, presetWeights, QUICK_GROUPS, applyQuickSliders,
    quickGroupForKey, inverseQuickWeight, compareHarder,
    EXAMPLE_GAMES, exampleScores, weightsSentence, densityParts, densitySpread, EVIDENCE,
    addDays, seasonForDate, awayFromBase, stretchRows, stretchSummary, stretchLeague,
    sleepEstimate, pinchPoints, pinchModalHtml, nextRoadTrip, stretchVerdict,
    indexPredictions, predictionFor, winPct, winAllowed, factorValue, forceRows, gameGroups,
    COMPARE_LEVEL, plainFactor, mainFactors, walkSteps, roundPair, stepWords, askedWords,
    moveWords, stepCorrections, stepTopic, pointsWords, moveWord, winStory, treesSum, readPlayer, lineupStrength, whatIfValues, whatIfChance, ringArc,
    isTired, nightOf, nightCost, nightCounts, nightTable, signed, chanceBy, tiredSwing,
    teamReports, reportFor, listedPlayers, absences, recentAbsences, withNewer, justBack, injuryAbsences, isLongInjury, injuryHistory, bodyPart, readAbsence, aboutPart, byPart, nameList };
}

/* ---------- browser app: four screens (handoff sections 4-10) ---------- */
if (typeof document !== "undefined") (function () {
var $ = function (id) { return document.getElementById(id); };
function esc(s) { return String(s == null ? "" : s)
  .replace(/&/g,"&amp;").replace(/</g,"&lt;").replace(/>/g,"&gt;")
  .replace(/"/g,"&quot;"); }
function fmt(v, dp) { return v == null || !isFinite(+v) ? "—" : (+v).toFixed(dp == null ? 0 : dp); }
function fmtInt(v) { return v == null || !isFinite(+v) ? "—" : Math.round(+v).toLocaleString("en-GB"); }
function monthName(ms) { return ["January","February","March","April","May","June",
  "July","August","September","October","November","December"][new Date(ms).getUTCMonth()]; }
function nickname(name) {
  var last = String(name || "").split(" ").pop();
  return {"Cavaliers":"Cavs","Mavericks":"Mavs","Timberwolves":"Wolves"}[last] || last;
}
var CITY_NAME = { ATL:"Atlanta",BOS:"Boston",BKN:"Brooklyn",CHA:"Charlotte",
  CHI:"Chicago",CLE:"Cleveland",DAL:"Dallas",DEN:"Denver",DET:"Detroit",
  GSW:"Golden State",HOU:"Houston",IND:"Indiana",LAC:"LA Clippers",
  LAL:"LA Lakers",MEM:"Memphis",MIA:"Miami",MIL:"Milwaukee",MIN:"Minnesota",
  NOP:"New Orleans",NYK:"New York",OKC:"Oklahoma City",ORL:"Orlando",
  PHI:"Philadelphia",PHX:"Phoenix",POR:"Portland",SAC:"Sacramento",
  SAS:"San Antonio",TOR:"Toronto",UTA:"Utah",WAS:"Washington" };
function shortName(tri) { return CITY_NAME[tri] || nickname(TEAM_NAME[tri] || tri); }
function fmtDate(iso) { var ms = parseDate(iso); if (ms == null) return esc(iso || "");
  var d = new Date(ms);
  return ["Sun","Mon","Tue","Wed","Thu","Fri","Sat"][d.getUTCDay()] + " " + d.getUTCDate() + " " +
    ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"][d.getUTCMonth()]; }
function fmtDateLong(iso) { var ms = parseDate(iso); if (ms == null) return esc(iso || "");
  var d = new Date(ms);
  return ["Sunday","Monday","Tuesday","Wednesday","Thursday","Friday","Saturday"][d.getUTCDay()] +
    " " + d.getUTCDate() + " " + monthName(ms) + " " + d.getUTCFullYear(); }
/* Today in New York, because game dates are American dates. For a reader in
   Dubai the games of the 25th are still to come on the morning of the 26th. */
function todayIso() {
  return new Intl.DateTimeFormat("en-CA", { timeZone: "America/New_York" }).format(new Date()); }
function median(vals) { var a = vals.filter(function(v){return v!=null&&isFinite(+v);})
    .map(Number).sort(function(x,y){return x-y;});
  if (!a.length) return null;
  return a.length % 2 ? a[(a.length-1)/2] : (a[a.length/2-1] + a[a.length/2]) / 2; }
function restLabel(r) {
  if (!r) return "—";
  if (r.isOpener) return "Season opener";
  return PROFILE_LABEL[r.profile] || r.profile || "—";
}
function fixtureLabel(r) {
  var base = (r.is_home ? "vs " : "at ") + (r.opponent_name || TEAM_NAME[r.opponent] || r.opponent);
  var cup = cupLabel(r);
  if (cup) base += ", " + cup;
  if (r.is_neutral_site)
    base += cleanPlace(r.venue_city) ? ", in " + cleanPlace(r.venue_city)
      : cleanPlace(r.venue_name) ? ", at " + cleanPlace(r.venue_name)
      : ", at a neutral site";
  return base;
}
function cupTag(r) {
  var cup = cupLabel(r);
  return cup ? '<span class="cup-tag">' + esc(cup) + "</span>" : "";
}
function resultLabel(r) {
  if (r.score_for != null && r.score_against != null)
    return (+r.score_for > +r.score_against ? "Won " : "Lost ") +
      r.score_for + "-" + r.score_against;
  var played = r._ms < parseDate(todayIso());
  return played ? "Result pending" : "Upcoming";
}
function logoHtml(tri, cls) {
  return '<span class="badge ' + (cls || "") + '" style="background:' +
    (TEAM_COLOR[tri] || "#1d2422") + '"><span class="badge-letters">' + esc(tri) + "</span>" +
    '<img src="' + logoUrl(tri) + '" alt="" loading="lazy" ' +
    'onload="this.parentNode.classList.add(\'has-logo\')" onerror="this.remove()"></span>';
}
function infoBtn(key, label) {
  return '<button class="info-btn" type="button" data-info="' + key +
    '" aria-label="About ' + esc(label) + '" title="About ' + esc(label) + '">i</button>';
}

var now = new Date();
var latestSeason = now.getMonth() >= 9 ? now.getFullYear() : now.getFullYear() - 1;
var state = {
  season: latestSeason, team: "DEN", date: null, view: "team",
  scope: "season", from: null, days: 14,
  predictions: null, winStatus: "none",
  tabTeam: "trend", tabLeague: "schedule", month: null, panel: null,
  weights: Object.assign({}, DEFAULT_WEIGHTS), rolling: 7,
  preset: "Default", quick: { rest:1, travel:1, zones:1, homeAway:1 },
  quickBase: Object.assign({}, DEFAULT_WEIGHTS),
  games: [], gamesVersion: 0, computed: null,
  defaultRawMin: null, defaultRawMax: null,
  currentRawMin: null, currentRawMax: null,
  logsByTeam: {}, logsLoading: {}, reports: {}, reportsLoading: {},
  player: null, lastN: 82, measure: "min",
  conf: "All", whose: "own", restLoc: "All", luckSpan: "all", luckSort: null, back: null, travelTeam: null,
  whyTeam: null, boxTeam: null, restView: "summary",
  opponents: false, allFactors: false, winView: "arrows", steps: null, stepsStatus: null, folds: {},
  tableFilter: "All", tableSearch: "", tableSort: null,
  leagueSort: null, restSort: null,
  prevSeason: null, prevLoading: null, prevLoadingKey: null,
  prevGamesCache: {}, prevGamesLoading: {},
  loadError: null, loading: true
};
/* Async guards. renderSeq rises on every screen render; a callback
   that captured an older value belongs to a screen the user has
   already left (quick Next clicks, team/season switches) and must
   not write into the reused DOM ids. seasonSeq does the same for
   whole-season loads, whose success path is what renders. */
var renderSeq = 0, seasonSeq = 0;
function weightsKey() {
  return Object.keys(DEFAULT_WEIGHTS)
    .map(function (k) { return state.weights[k]; }).join(",");
}
var watchlist = [];
try { watchlist = JSON.parse(localStorage.getItem("gd-watchlist") || "[]"); } catch (e) {}
function saveWatch() { try { localStorage.setItem("gd-watchlist", JSON.stringify(watchlist)); } catch (e) {} }

/* The team chosen last, kept in this browser. A link with a team wins. */
function savedTeam() {
  try { var t = localStorage.getItem("gd-team"); return TEAM_NAME[t] ? t : null; } catch (e) { return null; }
}
function saveTeam(tri) { try { localStorage.setItem("gd-team", tri); } catch (e) {} }

/* ----- addresses (section 4): every choice in the URL ----- */
function readAddress() {
  var q = new URLSearchParams(location.search);
  if (q.get("season")) state.season = +q.get("season") || state.season;
  if (q.get("team") && TEAM_NAME[q.get("team").toUpperCase()])
    state.team = q.get("team").toUpperCase();
  else state.team = savedTeam() || state.team;
  var mapped = mapOldAddress(q.get("view"), q.get("tab"));
  state.view = mapped.view;
  /* Stretch. Old stretch links (?team=&from=&days=) have no
     view, so a from date on its own also opens it. */
  var from = parseDate(q.get("from")) != null ? q.get("from").slice(0, 10) : null;
  state.scope = q.get("scope") === "stretch" || (from && !q.get("view")) ? "stretch" : "season";
  state.from = from;
  state.days = Math.min(31, Math.max(3, Math.round(+q.get("days")) || 14));
  if (from && !q.get("season")) state.season = seasonForDate(from);
  if (state.view === "team")
    state.tabTeam = ["trend","calendar","table"].indexOf(mapped.tab) >= 0 ? mapped.tab : "trend";
  if (!WIN_LIVE && mapped.tab === "model") mapped.tab = "schedule";
  if (state.view === "league")
    state.tabLeague = ["schedule","rest","luck","travel","loads","model"].indexOf(mapped.tab) >= 0 ? mapped.tab : "schedule";
  state.panel = q.get("panel") === "weights" ? "weights" : mapped.panel;
  state.help = q.get("help") === "density";
  state.month = /^\d{4}-\d{2}$/.test(q.get("month") || "") ? q.get("month") : null;
  state.date = q.get("date") || null;
  state.winView = ["steps", "whatif"].indexOf(q.get("win")) >= 0 ? q.get("win") : "arrows";
  state.player = q.get("player") || null;
  state.lastN = Math.max(1, +q.get("n") || 82);
  state.measure = q.get("measure") === "load" ? "load" : "min";
  state.weights = Object.assign({}, DEFAULT_WEIGHTS);
  state.rolling = 7; state.preset = "Default";
  state.quick = { rest:1, travel:1, zones:1, homeAway:1 };
  /* A link stores only what differs from the default. Links made before
     25 Dec 2026 have no wv and differ from the classic weights. */
  if (q.get("w")) { try { var wObj = JSON.parse(q.get("w"));
    if (q.get("wv") !== "2") state.weights = Object.assign({}, CLASSIC_WEIGHTS);
    Object.keys(wObj).forEach(function (k) {
      if (k in DEFAULT_WEIGHTS) state.weights[k] = +wObj[k]; });
  } catch (e) {} }
  if (q.get("rolling")) state.rolling = Math.min(31, Math.max(1, +q.get("rolling") || 7));
  state.preset = presetNameFor(state.weights);
  /* Quick sliders start at 1x, so the base they scale is the weights
     as loaded, fine-tuning included. */
  state.quickBase = Object.assign({}, state.weights);
}
function presetNameFor(w) {
  for (var i = 0; i < PRESETS.length; i++) {
    var p = presetWeights(PRESETS[i][0]);
    if (Object.keys(DEFAULT_WEIGHTS).every(function (k) { return w[k] === p[k]; }))
      return PRESETS[i][0];
  }
  return null;
}
function weightsLabel() {
  var p = presetNameFor(state.weights);
  if (p === "Default" && state.rolling === 7) return "default";
  if (p && p !== "Default") return p;
  return "custom";
}
function weightsCustom() { return weightsLabel() !== "default"; }
function syncURL(push) {
  var p = new URLSearchParams();
  p.set("view", state.view); p.set("team", state.team); p.set("season", state.season);
  if (state.view === "team") {
    if (state.scope === "stretch") {
      p.set("scope", "stretch");
      if (state.from) p.set("from", state.from);
      p.set("days", state.days);
    } else {
      p.set("tab", state.tabTeam);
      if (state.month) p.set("month", state.month);
    }
  }
  if (state.view === "league") p.set("tab", state.tabLeague);
  if (state.view === "game" && state.date) p.set("date", state.date);
  if (state.view === "game" && state.winView !== "arrows") p.set("win", state.winView);
  if (state.view === "players") {
    if (state.player) p.set("player", state.player);
    if (state.lastN !== 82) p.set("n", state.lastN);
    if (state.measure !== "min") p.set("measure", state.measure);
  }
  var diff = {};
  Object.keys(DEFAULT_WEIGHTS).forEach(function (k) {
    if (state.weights[k] !== DEFAULT_WEIGHTS[k]) diff[k] = state.weights[k]; });
  if (Object.keys(diff).length) { p.set("w", JSON.stringify(diff)); p.set("wv", "2"); }
  if (state.rolling !== 7) p.set("rolling", state.rolling);
  if (state.panel) p.set("panel", state.panel);
  var url = location.pathname + "?" + p.toString();
  if (push && url !== location.pathname + location.search) history.pushState(null, "", url);
  else history.replaceState(null, "", url);
}
function seasonLabel(y) { return y + "-" + String((y + 1) % 100).padStart(2, "0"); }

/* ----- data ----- */
/* Files saved next to the app six times a day by
   .github/workflows/publish.yml, in the same shape as the server's
   answers. They open at once; the server may have to wake up first. */
var DATA_BASE = "data/", dataMade = null;
function loadSaved(file, url) {
  return fetchJSON(DATA_BASE + file, 15000).catch(function () { return fetchJSON(url); });
}
function finishedGames(games) {
  return (games || []).filter(function (g) { return g.score_for != null; }).length;
}
/* Saved files over 14 hours old mean a run was missed. Then ask the
   server too, quietly, and redraw only if it knows more games. */
function refreshIfOld(payload, season, url) {
  dataMade = (payload && payload.made) || null;
  renderMade();
  if (season !== latestSeason || !dataMade || Date.now() - Date.parse(dataMade) < 14 * 3600000) return;
  fetchJSON(url).then(function (p) {
    var games = unwrap(p, "games");
    if (season !== state.season || !games || finishedGames(games) <= finishedGames(state.rawGames)) return;
    var y = window.scrollY;
    applyGames(games); dataMade = (p.meta && p.meta.generated_at) || new Date().toISOString();
    renderHeader(); renderScreen(); window.scrollTo(0, y);
  }).catch(function () { /* the saved numbers stay */ });
}
function applyGames(games) {
  state.rawGames = games;
  state.games = regularSeasonOnly(games);
  state.gamesVersion++;
  state.logsByTeam = {}; state.logsLoading = {};
  state.reports = {}; state.reportsLoading = {};
  state.prevSeason = null; state.prevLoading = null; state.prevLoadingKey = null;
  /* prevGamesCache is keyed by season and survives: last season's schedule is downloaded once, not on
     every weights-slider step. */
  state.defaultRawMin = null; state.defaultRawMax = null;
  computeCache = {}; summaryCache = {};
  recompute();
}
function fetchJSON(url, timeoutMs) {
  var ctrl = ("AbortController" in window) ? new AbortController() : null;
  var timer = ctrl ? setTimeout(function () { ctrl.abort(); }, timeoutMs || 180000) : null;
  return fetch(url, ctrl ? { signal: ctrl.signal } : {})
    .then(function (res) {
      if (timer) clearTimeout(timer);
      if (!res.ok) throw new Error("HTTP " + res.status + " from " + url);
      return res.json();
    })
    .catch(function (e) {
      if (timer) clearTimeout(timer);
      if (e && e.name === "AbortError")
        throw new Error("Timed out waiting for " + url + ". The data server may still be waking up.");
      throw new Error("Could not load " + url + " (" + (e && e.message || e) + ")");
    });
}
function unwrap(payload, key) {
  if (Array.isArray(payload)) return payload;
  if (payload && Array.isArray(payload[key])) return payload[key];
  if (payload && payload.data) {
    if (Array.isArray(payload.data)) return payload.data;
    if (Array.isArray(payload.data[key])) return payload.data[key];
  }
  return null;
}
var computeCache = {};
function computeCached(games, weights, rolling) {
  var key = state.gamesVersion + "|" + rolling + "|" +
    Object.keys(DEFAULT_WEIGHTS).map(function (k) { return weights[k]; }).join(",");
  if (!computeCache[key]) {
    computeCache = {};
    computeCache[key] = computeSeason(games, weights, rolling);
  }
  return computeCache[key];
}
function rawRange(rows) {
  var raws = rows.map(function (r) { return r.rawIndex; });
  return { mn: Math.min.apply(null, raws), mx: Math.max.apply(null, raws) };
}
function recompute() {
  if (!state.games.length) { state.computed = null; return; }
  if (state.defaultRawMin == null) {
    var base = computeSeason(state.games, DEFAULT_WEIGHTS, 7);
    var range = rawRange(base.rows);
    state.defaultRawMin = range.mn; state.defaultRawMax = range.mx;
  }
  state.computed = computeCached(state.games, state.weights, state.rolling);
  var current = rawRange(state.computed.rows);
  setDensityMid(state.computed.rows);
  state.currentRawMin = current.mn; state.currentRawMax = current.mx;
  var mine = teamRows();
  if (!mine.some(function (r) { return r.game_date_local === state.date; }))
    state.date = defaultGameDate(mine, Date.now());
}
function teamRows(tri) {
  return state.computed ? (state.computed.byTeam[tri || state.team] || []).slice() : [];
}
function selectedGame() {
  return teamRows().filter(function (r) { return r.game_date_local === state.date; })[0] || null;
}
function oppRow(g) {
  return teamRows(g.opponent).filter(function (r) {
    return r.game_date_local === g.game_date_local; })[0] || null;
}
var summaryCache = {};
function allSummaries() {
  var key = state.gamesVersion + "|" + weightsKey();
  if (summaryCache.key !== key) {
    var out = {};
    TEAMS.forEach(function (t) { out[t[0]] = seasonSummary(teamRows(t[0])); });
    summaryCache = { key: key, data: out };
  }
  return summaryCache.data;
}
function leagueRanks() {
  var sums = allSummaries();
  var avgs = TEAMS.map(function (t) {
    return { team: t[0], avg: sums[t[0]] ? sums[t[0]].avgIndex : null }; })
    .filter(function (x) { return x.avg != null; })
    .sort(function (a, b) { return b.avg - a.avg; });
  avgs.forEach(function (x, i) { x.rank = i + 1; });
  return avgs;
}
function loadSeason() {
  var season = state.season, seq = ++seasonSeq;
  state.loading = true; state.loadError = null;
  loadPredictions();
  renderScreen();
  var url = API_BASE + "/v1/schedule?season=" + season;
  return loadSaved("schedule-" + season + ".json", url).then(function (payload) {
    /* A slower earlier season must not land on top of a newer choice. */
    if (seq !== seasonSeq || season !== state.season) return;
    var games = unwrap(payload, "games");
    if (!games || !games.length)
      throw new Error("The API returned no games for season " + season +
        ". Nothing has been substituted.");
    applyGames(games);
    state.loading = false;
    renderHeader(); renderScreen();
    if (state.panel === "weights") openWeights(false);
    refreshIfOld(payload, season, url);
  }).catch(function (e) {
    if (seq !== seasonSeq || season !== state.season) return;
    state.loading = false; state.loadError = e.message;
    renderHeader(); renderScreen();
  });
}
function fetchPrevGames(season) {
  if (state.prevGamesCache[season])
    return Promise.resolve(state.prevGamesCache[season]);
  if (state.prevGamesLoading[season]) return state.prevGamesLoading[season];
  state.prevGamesLoading[season] =
    loadSaved("schedule-" + season + ".json", API_BASE + "/v1/schedule?season=" + season)
    .then(function (p) {
      var games = unwrap(p, "games");
      if (!games || !games.length) throw new Error("No previous-season games returned.");
      var regular = regularSeasonOnly(games);
      state.prevGamesCache[season] = regular;
      delete state.prevGamesLoading[season];
      return regular;
    }).catch(function (e) {
      delete state.prevGamesLoading[season];
      throw e;
    });
  return state.prevGamesLoading[season];
}
function loadPrevSeason() {
  /* Keyed by season, weights and rolling window: a weights change must
     recompute last season too, not keep the old weights until reload.
     The download itself is cached by fetchPrevGames, so slider steps
     only recalculate. */
  var season = state.season - 1, weights = Object.assign({}, state.weights);
  var rolling = state.rolling;
  /* Last season is scored on this season's scale. On its own scale, one
     extreme game would shift every number and look like a real change. */
  var scale = { mn: state.currentRawMin, mx: state.currentRawMax };
  var key = season + "|" + rolling + "|" + scale.mn + "|" + scale.mx + "|" +
    Object.keys(DEFAULT_WEIGHTS).map(function (k) { return weights[k]; }).join(",");
  if (state.prevSeason && state.prevSeason.key === key)
    return Promise.resolve(state.prevSeason);
  if (state.prevLoading && state.prevLoadingKey === key)
    return state.prevLoading;
  var promise = fetchPrevGames(season)
    .then(function (games) {
      var comp = computeSeason(games, weights, rolling, scale);
      var result = { season: season, byTeam: comp.byTeam, key: key };
      if (state.prevLoadingKey === key) {
        state.prevSeason = result;
        state.prevLoading = null; state.prevLoadingKey = null;
      }
      return result;
    }).catch(function (e) {
      if (state.prevLoadingKey === key) {
        state.prevLoading = null; state.prevLoadingKey = null;
      }
      throw e;
    });
  state.prevLoading = promise; state.prevLoadingKey = key;
  return promise;
}

/* player logs */
function normaliseLog(l, tri) {
  function pick() { for (var i = 0; i < arguments.length; i++)
    if (l[arguments[i]] != null) return l[arguments[i]]; return null; }
  var pid = pick("player_id","person_id","id");
  return {
    player_id: pid != null ? String(pid) : null,
    player: pick("player","player_name","name") || "Unknown player",
    headshot_url: pick("headshot_url","photo","Photo","image_url") ||
      (pid != null ? "https://cdn.nba.com/headshots/nba/latest/260x190/" + pid + ".png" : null),
    game_date: String(pick("game_date","game_date_local","date") || "").slice(0,10),
    team: pick("team","team_tricode") || tri,
    opponent: pick("opponent","opponent_tricode"),
    is_home: pick("is_home"),
    minutes: pick("minutes","mins","MINS","min"),
    player_rest_days: pick("player_rest_days","rest_days","rest","Rest"),
    team_rest_days: pick("team_rest_days","Team_Rest"),
    points: pick("points","pts","PTS"),
    fg_made: pick("fg_made","fgm","FG_M"), fg_attempted: pick("fg_attempted","fga","FG_A"),
    fg2_made: pick("fg2_made","FG2_M"), fg2_attempted: pick("fg2_attempted","FG2_A"),
    fg3_made: pick("fg3_made","fg3m","FG3_M"), fg3_attempted: pick("fg3_attempted","fg3a","FG3_A"),
    ft_made: pick("ft_made","ftm","FT_M"), ft_attempted: pick("ft_attempted","fta","FT_A"),
    rebounds_offensive: pick("rebounds_offensive","oreb","OffReb"),
    rebounds_defensive: pick("rebounds_defensive","dreb","DeffReb"),
    rebounds_total: pick("rebounds_total","reb","TotalReb"),
    assists: pick("assists","ast","AST"), steals: pick("steals","stl","STL"),
    blocks: pick("blocks","blk","BLK"), turnovers: pick("turnovers","tov","TOV"),
    fouls_personal: pick("fouls_personal","personal_fouls","pf","PF"),
    plus_minus: pick("plus_minus","plusMinus","+/-")
  };
}
function logsFor(tri, season) {
  return state.logsByTeam[(season == null ? state.season : season) + "|" + tri] || null;
}
function loadLogs(tri) {
  var season = state.season, key = season + "|" + tri;
  /* Snapshot this season's schedule now: logs still in flight across
     a season switch must be filtered against their own season. */
  var scheduleRows = state.computed ? (state.computed.byTeam[tri] || []) : [];
  if (state.logsByTeam[key]) return Promise.resolve(state.logsByTeam[key]);
  if (state.logsLoading[key]) return state.logsLoading[key];
  var url = API_BASE + "/v1/players/game-logs?season=" + season + "&team=" + tri;
  state.logsLoading[key] = (season === latestSeason
    ? loadSaved("logs-" + tri + ".json", url) : fetchJSON(url)).then(function (payload) {
    var logs = unwrap(payload, "logs");
    if (!logs) throw new Error("Unexpected player-log response from " + url);
    var mine = filterLogsToSchedule(
      logs.map(function (l) { return normaliseLog(l, tri); }), scheduleRows);
    /* Keyed by season, so a fetch still in flight across a season
       switch cannot repopulate the new season with old logs. */
    state.logsByTeam[key] = mine;
    var all = [];
    Object.keys(state.logsByTeam).forEach(function (k) {
      if (k.indexOf(season + "|") === 0) all = all.concat(state.logsByTeam[k]);
    });
    annotatePlayerLoads(all);
    delete state.logsLoading[key];
    return mine;
  }).catch(function (e) { delete state.logsLoading[key]; throw e; });
  return state.logsLoading[key];
}

/* The injury reports of one team, one for each game of the season. */
function loadReports(tri) {
  var season = state.season, key = season + "|" + tri, rows = teamRows(tri);
  if (state.reports[key]) return Promise.resolve(state.reports[key]);
  if (state.reportsLoading[key]) return state.reportsLoading[key];
  var url = API_BASE + "/v1/injuries?season=" + season + "&team=" + tri;
  state.reportsLoading[key] = (season === latestSeason
    ? loadSaved("injuries-" + tri + ".json", url) : fetchJSON(url)).then(function (p) {
    var games = unwrap(p, "games");
    if (!games) throw new Error("Unexpected injury report from " + url);
    delete state.reportsLoading[key];
    return (state.reports[key] = teamReports(games, rows));
  }).catch(function (e) { delete state.reportsLoading[key]; throw e; });
  return state.reportsLoading[key];
}
/* Teams change their report until tip-off, so the day before a game and on
   the day itself the app also asks the server, at most every ten minutes.
   changed() runs only when the NBA has published something newer. */
var newestReports = { at: 0, teams: null };
function refreshReports(tris, changed) {
  var season = state.season;
  var soon = tris.some(function (tri) {
    var next = nextGame(teamRows(tri), Date.now());
    return next && next._ms - parseDate(todayIso()) <= 86400000; });
  if (season !== latestSeason || !soon) return;
  if (Date.now() - newestReports.at > 600000)
    newestReports = { at: Date.now(), teams: fetchJSON(API_BASE + "/v1/injuries/current")
      .then(function (p) { return unwrap(p, "teams") || []; })
      .catch(function () { newestReports.at = 0; return []; /* the saved lists stay */ }) };
  newestReports.teams.then(function (teams) {
    var newer = tris.filter(function (tri) {
      var key = season + "|" + tri, old = state.reports[key];
      if (!old) return false;
      state.reports[key] = withNewer(old, teamReports(
        teams.filter(function (t) { return t.team === tri; }), teamRows(tri))[0]);
      return state.reports[key] !== old;
    });
    if (newer.length) changed();
  });
}
/* back.json: who is just back and who changed teams, made with the other
   saved files. Only for this season. Without it both parts stay away. */
var backLoading = null;
function loadBack() {
  if (state.season !== latestSeason) return Promise.resolve(null);
  if (!backLoading) backLoading = fetchJSON(DATA_BASE + "back.json", 15000)
    .then(function (p) { return p && p.data && p.data.players ? p.data : null; })
    .catch(function () { return null; });
  return backLoading;
}
/* The body of the map, seen from the front and the back: one path for each
   part, his left ends in L. c: where the number goes. Drawn from the MakeHuman
   base mesh, which is in the public domain (CC0). */
var BODY_SHAPE = {"w":191.5,"h":436.8,"front":{"head":"M92.7 9.5L87.4 11.2L85.4 12.6L83.2 15.4L80.9 21.3L80.1 31.6L77.3 33.6L77.3 35.8L79.0 43.1L81.2 44.0L82.6 46.5L84.0 51.5L84.0 56.6L91.6 61.9L96.6 62.7L101.1 61.3L107.5 56.6L107.5 51.5L109.8 44.5L112.6 43.1L114.0 37.8L114.2 33.6L111.4 31.6L110.9 23.0L110.0 19.0L108.4 15.4L106.7 13.2L104.2 11.2L98.8 9.5Z","neck":"M75.6 67.5L79.8 71.1L83.2 72.2L87.6 71.7L94.1 69.4L97.4 69.4L103.9 71.7L108.4 72.2L111.7 71.1L115.9 67.8L112.8 66.4L110.6 64.4L108.6 61.6L107.5 58.8L102.2 62.7L100.0 63.8L96.6 64.7L91.6 63.8L89.3 62.7L84.0 58.8L82.9 61.6L80.9 64.4L78.7 66.4Z","chest":"M61.3 71.1L61.0 73.6L61.6 84.8L62.7 87.6L65.5 91.3L65.5 94.1L61.3 99.7L57.1 108.1L60.2 122.4L63.6 130.2L65.0 134.7L66.1 142.5L125.4 142.5L126.6 134.7L128.0 130.2L131.3 122.4L134.4 108.1L131.0 101.1L126.0 94.1L126.0 91.3L128.8 87.6L129.9 84.8L130.5 71.4L119.0 68.3L117.9 68.3L112.8 72.5L108.4 74.2L103.9 73.6L97.4 71.4L94.1 71.4L87.6 73.6L83.2 74.2L78.7 72.5L73.6 68.3Z","shoulderR":"M59.1 72.0L55.2 73.1L47.9 76.4L42.0 81.2L39.8 84.6L37.8 89.3L36.7 95.5L36.4 101.4L55.7 106.4L59.4 99.1L63.6 93.5L63.6 91.8L60.8 88.2L59.6 85.4Z","shoulderL":"M132.4 72.0L131.9 85.4L130.8 88.2L128.0 91.8L128.0 93.5L132.2 99.1L135.8 106.4L155.1 101.4L154.8 95.5L153.7 89.3L151.8 84.6L149.5 81.2L143.6 76.4L136.4 73.1Z","armR":"M36.1 103.3L35.3 108.6L29.7 129.1L28.0 138.3L44.5 143.4L48.2 131.9L52.1 122.4L54.6 113.4L55.7 111.7L55.2 108.4L48.7 106.4Z","armL":"M155.4 103.3L142.8 106.4L136.4 108.4L135.8 111.7L136.9 113.4L139.4 122.4L143.4 131.9L147.0 143.4L163.5 138.3L161.8 129.1L158.2 116.5Z","elbowR":"M27.4 140.3L24.9 148.1L31.6 149.2L35.0 150.9L40.0 154.6L43.7 145.0L34.4 142.0Z","elbowL":"M164.1 140.3L157.1 142.0L147.8 145.0L151.5 154.6L156.5 150.9L159.9 149.2L166.6 148.1Z","abdomen":"M66.4 144.5L66.4 152.9L64.7 161.3L63.8 171.9L61.6 184.5L91.3 184.8L95.2 185.9L100.5 184.8L129.9 184.5L127.7 171.9L126.8 161.3L125.2 152.9L124.9 144.2Z","forearmR":"M24.4 150.1L23.5 151.8L15.7 182.0L19.3 182.6L23.5 184.8L24.1 184.5L26.0 180.9L32.8 171.1L37.0 163.0L39.5 156.5L36.4 154.0L31.6 151.2Z","forearmL":"M166.3 150.1L159.9 151.2L155.1 154.0L152.0 156.5L154.6 163.0L158.8 171.1L165.5 180.9L167.4 184.5L168.0 184.8L172.2 182.6L175.8 182.0L168.0 151.8L167.4 150.4Z","handR":"M15.1 184.0L12.3 196.6L11.2 210.8L14.0 217.3L17.4 220.1L24.4 223.2L26.9 219.2L26.3 213.6L28.0 210.0L28.0 208.9L26.3 205.2L26.3 202.7L27.7 199.6L30.8 196.8L28.3 194.0L25.8 192.6L22.1 189.3L22.1 188.2L23.0 186.8L22.7 186.2L19.3 184.5Z","handL":"M176.4 184.0L172.2 184.5L168.8 186.2L168.6 186.8L169.1 187.3L169.4 189.3L165.8 192.6L163.2 194.0L160.7 196.8L163.8 199.6L165.2 202.7L165.2 205.2L163.5 208.9L163.5 210.0L165.2 213.6L164.6 219.2L167.2 223.2L168.6 222.9L176.1 218.7L177.5 217.3L180.3 210.8L179.2 196.6Z","hipR":"M61.3 186.5L59.4 200.5L55.7 213.9L87.4 214.2L90.4 214.8L93.5 216.2L94.9 215.6L94.9 187.6L91.3 186.8Z","hipL":"M130.2 186.5L100.5 186.8L96.9 187.6L96.9 215.6L97.7 216.2L101.1 214.8L104.2 214.2L135.8 213.9L132.2 200.5Z","quadR":"M55.2 215.6L54.0 220.6L52.9 230.2L52.1 250.6L52.4 262.9L52.9 270.5L54.0 277.2L54.0 285.6L67.8 286.2L78.1 288.1L80.4 275.8L87.4 248.4L91.6 220.6L92.4 217.6L87.4 216.2L58.5 216.2Z","quadL":"M136.4 215.6L133.0 216.2L104.2 216.2L99.1 217.6L100.0 220.6L104.2 248.4L111.2 275.8L113.4 288.1L123.8 286.2L137.5 285.6L137.5 277.2L138.6 270.5L139.2 262.9L139.4 250.6L138.6 230.2L137.5 220.6Z","kneeR":"M54.0 287.6L52.6 300.7L50.4 312.5L49.6 314.7L58.0 316.1L69.7 317.0L71.1 310.8L75.6 297.6L77.6 289.8L65.0 287.8Z","kneeL":"M137.5 287.6L126.6 287.8L114.0 289.8L115.9 297.6L120.4 310.8L121.8 317.0L133.6 316.1L142.0 314.7L141.1 312.5L138.9 300.7Z","shinR":"M49.3 316.4L44.8 332.6L42.8 346.6L42.8 364.6L44.2 378.0L44.8 396.5L54.9 397.3L56.0 389.2L58.5 379.4L66.9 351.7L68.3 341.0L68.6 323.4L69.4 318.9L58.0 318.1Z","shinL":"M142.2 316.4L135.8 317.8L122.1 318.9L122.9 323.4L123.2 341.0L124.6 351.7L133.0 379.4L135.5 389.2L136.6 397.3L146.7 396.5L147.3 378.0L148.7 364.6L148.7 346.6L146.7 332.6Z","ankleR":"M44.8 398.4L44.2 402.9L42.3 409.9L42.6 412.7L47.3 409.9L50.1 409.1L51.8 409.1L56.0 410.2L54.9 403.5L54.9 399.3Z","ankleL":"M146.7 398.4L136.6 399.3L136.6 403.5L135.5 410.2L139.7 409.1L141.4 409.1L144.2 409.9L149.0 412.7L149.2 409.9L147.3 402.9Z","footR":"M56.3 412.4L53.2 411.3L50.1 411.0L47.3 411.9L44.0 414.1L42.3 414.7L41.2 419.7L38.4 424.2L38.6 426.2L40.9 427.3L58.2 427.0L59.6 424.8L59.6 422.2L56.8 417.2Z","footL":"M135.2 412.4L134.7 417.2L131.9 422.2L131.9 424.8L133.3 427.0L150.6 427.3L152.9 426.2L153.2 424.2L150.4 419.7L149.2 414.7L147.6 414.1L144.2 411.9L141.4 411.0L138.3 411.3Z"},"back":{"head":"M87.4 11.2L84.8 13.2L82.3 17.1L80.6 23.0L80.1 31.6L77.3 33.6L77.8 39.5L79.0 43.1L81.2 44.0L82.6 46.8L87.6 43.7L91.8 42.8L101.9 43.1L106.1 44.8L108.9 46.8L109.8 44.5L112.6 43.1L114.0 37.8L114.2 33.6L111.4 31.6L110.6 21.3L108.4 15.4L106.7 13.2L104.2 11.2L98.8 9.5L92.7 9.5Z","neck":"M77.8 66.6L82.9 66.6L92.4 63.8L99.1 63.8L108.6 66.6L113.7 66.6L112.0 65.8L110.6 64.4L108.6 61.6L107.5 58.8L107.2 54.0L108.4 48.4L103.9 45.6L99.7 44.8L89.6 45.1L86.5 46.2L83.2 48.4L84.3 54.0L84.0 58.8L82.9 61.6L80.9 64.4L79.5 65.8Z","upperback":"M60.8 71.4L61.0 75.0L60.5 77.6L59.4 79.5L53.2 85.4L52.6 87.9L58.5 102.8L58.5 106.7L58.0 108.9L58.8 117.3L60.5 123.2L63.6 130.2L65.2 135.8L66.4 144.5L66.4 150.4L125.2 150.4L125.2 144.5L126.3 135.8L128.0 130.2L131.0 123.2L132.7 117.3L133.6 108.9L133.0 106.7L133.0 102.8L138.9 87.9L138.3 85.4L132.2 79.5L131.0 77.6L130.5 75.0L130.8 71.4L116.8 67.8L112.8 68.9L110.3 68.9L99.1 65.8L92.4 65.8L81.2 68.9L78.7 68.9L74.8 67.8Z","shoulderL":"M58.8 72.0L55.2 73.1L47.9 76.4L42.0 81.2L39.8 84.6L37.8 89.3L36.1 101.6L40.6 102.5L56.3 107.0L56.6 103.3L53.8 95.5L51.2 90.4L50.7 86.2L52.4 83.4L58.0 78.1L59.1 74.5Z","shoulderR":"M132.7 72.0L132.4 74.5L133.6 78.1L139.2 83.4L140.8 86.2L140.3 90.4L137.8 95.5L135.0 103.3L135.2 107.0L150.9 102.5L155.4 101.6L153.7 89.3L151.8 84.6L149.5 81.2L143.6 76.4L136.4 73.1Z","armL":"M36.1 103.6L35.3 108.6L30.2 126.8L27.7 138.6L44.5 143.4L48.2 131.9L52.1 122.4L54.6 113.4L56.3 111.4L56.3 109.8L55.4 108.6L40.6 104.4Z","armR":"M155.4 103.6L150.9 104.4L136.1 108.6L135.2 109.8L135.2 111.4L136.9 113.4L139.4 122.4L143.4 131.9L147.0 143.4L163.8 138.6L161.3 126.8L156.2 108.6Z","elbowL":"M27.4 140.3L22.1 156.8L25.8 159.6L29.1 161.3L37.2 162.1L41.2 152.3L43.4 145.0Z","elbowR":"M164.1 140.3L148.1 145.0L150.4 152.3L154.3 162.1L162.4 161.3L165.8 159.6L169.4 156.8Z","lowback":"M66.4 152.3L64.4 163.2L63.8 171.9L61.6 184.5L91.0 184.8L95.8 186.2L98.3 185.1L100.2 184.8L129.9 184.5L127.7 171.9L127.1 163.2L125.2 152.3Z","forearmL":"M36.4 163.8L32.2 163.8L29.1 163.2L26.0 161.8L21.6 158.8L14.0 188.7L16.8 189.6L20.4 189.6L22.1 189.0L22.4 187.3L24.1 184.2L32.8 171.1Z","forearmR":"M155.1 163.8L158.8 171.1L167.4 184.2L169.1 187.3L169.4 189.0L171.1 189.6L174.7 189.6L177.5 188.7L170.0 158.8L165.5 161.8L162.4 163.2L159.3 163.8Z","hipL":"M61.3 186.5L59.4 200.5L55.7 213.9L80.1 214.2L84.3 215.0L92.1 217.6L94.6 215.6L94.6 187.6L91.0 186.8Z","hipR":"M130.2 186.5L100.2 186.8L96.6 187.6L96.6 215.6L98.0 216.2L99.4 217.6L107.2 215.0L111.4 214.2L135.8 213.9L132.2 200.5Z","handL":"M13.7 190.7L12.3 196.6L11.2 210.8L14.0 217.3L17.4 220.1L24.4 223.2L26.9 219.2L26.3 213.6L28.0 210.0L28.0 208.9L26.3 205.2L26.3 202.7L27.7 199.6L30.8 196.8L28.3 194.0L25.8 192.6L23.8 190.7L20.4 191.5L16.8 191.5Z","handR":"M177.8 190.7L174.7 191.5L171.1 191.5L167.7 190.7L165.8 192.6L163.2 194.0L160.7 196.8L163.8 199.6L165.2 202.7L165.2 205.2L163.5 208.9L163.5 210.0L165.2 213.6L164.6 219.2L167.2 223.2L168.6 222.9L176.1 218.7L177.5 217.3L180.3 210.8L179.5 198.8Z","hamstringL":"M55.2 215.6L54.0 220.6L52.9 230.2L52.1 250.6L52.4 262.9L52.9 270.5L54.0 277.2L54.0 286.7L65.5 288.1L77.8 289.0L80.4 275.8L87.4 248.4L91.8 219.2L80.1 216.2L58.5 216.2Z","hamstringR":"M136.4 215.6L133.0 216.2L111.4 216.2L99.7 219.2L104.2 248.4L111.2 275.8L113.7 289.0L126.0 288.1L137.5 286.7L137.5 277.2L138.6 270.5L139.2 262.9L139.4 250.6L138.6 230.2L137.5 220.6Z","kneeL":"M53.8 288.7L52.6 300.7L49.8 313.9L69.7 316.4L71.1 310.8L76.4 294.8L77.3 290.9Z","kneeR":"M137.8 288.7L114.2 290.9L115.1 294.8L120.4 310.8L121.8 316.4L141.7 313.9L138.9 300.7Z","calfL":"M49.3 315.8L44.8 332.6L42.8 346.6L43.1 367.6L53.2 367.9L59.1 368.8L61.6 369.6L66.9 351.7L68.3 341.0L68.6 323.4L69.4 318.4L63.0 317.2Z","calfR":"M142.2 315.8L130.8 317.0L122.1 318.4L122.9 323.4L123.2 341.0L124.6 351.7L129.9 369.6L132.4 368.8L138.3 367.9L148.4 367.6L148.7 346.6L146.7 332.6Z","achillesL":"M43.4 369.6L44.8 387.5L44.8 395.9L54.9 396.8L56.0 389.2L61.0 371.3L50.4 369.6Z","achillesR":"M148.1 369.6L141.1 369.6L130.5 371.3L135.5 389.2L136.6 396.8L146.7 395.9L146.7 387.5Z","ankleL":"M44.8 397.9L44.2 402.9L42.3 409.9L42.6 413.6L42.0 415.2L56.3 415.2L56.0 409.1L54.9 403.5L54.9 398.7Z","ankleR":"M146.7 397.9L136.6 398.7L136.6 403.5L135.5 409.1L135.2 415.2L149.5 415.2L149.0 413.6L149.2 409.9L147.3 402.9Z","footL":"M59.6 422.2L56.8 416.9L53.5 417.5L41.7 417.2L41.2 419.7L38.6 423.4L38.4 425.6L39.2 426.7L40.9 427.3L57.4 427.3L58.2 427.0L59.4 425.6Z","footR":"M131.9 422.2L132.2 425.6L133.3 427.0L134.1 427.3L150.6 427.3L152.3 426.7L153.2 425.6L152.9 423.4L150.4 419.7L149.8 417.2L138.0 417.5L134.7 416.9Z"},"c":{"front":{"head":[95.8,35.2],"neck":[95.8,66.8],"chest":[95.8,106.5],"shoulderR":[50.1,90.5],"shoulderL":[141.4,90.5],"armR":[41.4,122.8],"armL":[150.1,122.8],"elbowR":[34.5,146.6],"elbowL":[157.0,146.6],"abdomen":[95.8,165.1],"forearmR":[26.9,166.2],"forearmL":[164.6,166.2],"handR":[19.8,203.7],"handL":[171.7,203.7],"hipR":[76.9,201.0],"hipL":[114.7,200.9],"quadR":[69.8,248.7],"quadL":[121.7,248.7],"kneeR":[63.1,301.7],"kneeL":[128.5,301.7],"shinR":[54.5,352.7],"shinL":[137.0,352.7],"ankleR":[49.0,404.9],"ankleL":[142.5,404.9],"footR":[49.5,420.3],"footL":[142.1,420.3]},"back":{"head":[95.8,28.6],"neck":[95.8,55.8],"upperback":[95.8,107.4],"shoulderL":[47.3,90.9],"shoulderR":[144.2,90.9],"armL":[41.4,123.1],"armR":[150.1,123.1],"elbowL":[32.5,151.6],"elbowR":[159.0,151.6],"lowback":[95.8,169.0],"forearmL":[23.8,174.1],"forearmR":[167.8,174.1],"hipL":[77.0,201.2],"hipR":[114.4,201.2],"handL":[20.0,205.7],"handR":[171.5,205.7],"hamstringL":[69.6,249.5],"hamstringR":[121.9,249.5],"kneeL":[63.0,302.1],"kneeR":[128.5,302.1],"calfL":[55.7,342.4],"calfR":[135.8,342.4],"achillesL":[51.1,381.9],"achillesR":[140.4,381.9],"ankleL":[49.3,407.4],"ankleR":[142.2,407.4],"footL":[49.3,422.5],"footR":[142.2,422.5]}}};
/* ----- Injury history, opened ----- */
/* absences.json: { player id: rows } for the players of this season, five
   seasons back. Loaded when someone opens the card, about 50 KB. */
var INJ = { all: null, pick: null, open: false, more: false };
function loadAbsences() {
  if (INJ.all) return Promise.resolve(INJ.all);
  return fetchJSON(DATA_BASE + "absences.json", 15000).then(function (p) { return (INJ.all = p.data.players); });
}
var INJ_SHADES = ["#ebcfb8", "#dc9f82", "#c4664c", "#9c2f1e"];
function injShade(games) { return INJ_SHADES[games >= 30 ? 3 : games >= 15 ? 2 : games >= 5 ? 1 : 0]; }
function partName(k) {
  var side = /[LR]$/.test(k) ? k.slice(-1) : "", part = side ? k.slice(0, -1) : k, hit = BODY_PARTS.filter(function (p) { return p[0] === part; })[0];
  return !hit ? "" : side ? (side === "L" ? "Left " : "Right ") + hit[1].toLowerCase() : hit[1];
}
function bodyHtml(list) {
  var parts = byPart(list);
  return '<div class="body-map">' + ["front", "back"].map(function (v) {
    var s = BODY_SHAPE[v], c = BODY_SHAPE.c[v];
    return '<figure><svg viewBox="8 4 ' + (BODY_SHAPE.w - 16) + " " + (BODY_SHAPE.h - 6) + '" role="group" aria-label="' + (v === "front" ? "Front" : "Back") + ' of the body">' +
      Object.keys(s).map(function (k) {
        var p = parts[k];
        return p ? '<path class="hit" data-part="' + k + '" tabindex="0" role="button" aria-label="' + esc(partName(k) + ", out " + p.times + (p.times === 1 ? " time, " : " times, ") + gamesWord(p.games) + " missed") + '" d="' + s[k] + '" style="fill:' + injShade(p.games) + '"/>' : '<path d="' + s[k] + '"/>';
      }).join("") +
      Object.keys(s).map(function (k) { var p = parts[k]; return p && p.times > 1 ? '<text x="' + c[k][0] + '" y="' + (c[k][1] + 4.5) + '" class="' + (p.games >= 15 ? "on" : "") + '">' + p.times + "</text>" : ""; }).join("") +
      "</svg><figcaption>" + (v === "front" ? "<span>Right</span><b>Front</b><span>Left</span>" : "<span>Left</span><b>Back</b><span>Right</span>") + "</figcaption></figure>"; }).join("") + "</div>" +
    '<p class="body-key"><span>Games missed</span>' + [["1 to 4", 0], ["5 to 14", 1], ["15 to 29", 2], ["30 or more", 3]].map(function (x) { return '<span><i style="background:' + INJ_SHADES[x[1]] + '"></i>' + x[0] + "</span>"; }).join("") + "</p>";
}
function timelineHtml(list) {
  var seasons = [], y; for (y = latestSeason; y > latestSeason - 5; y--) seasons.push(y);
  var today = new Date(Date.now()).toISOString().slice(0, 10);
  return '<div class="inj-time"><div class="tl-months"><span></span><div>' + ["Oct", "Nov", "Dec", "Jan", "Feb", "Mar", "Apr", "May", "Jun"].map(function (m) { return "<i>" + m + "</i>"; }).join("") + "</div></div>" + seasons.map(function (s) {
    var a = parseDate(s + "-10-01"), z = parseDate((s + 1) + "-07-01");
    function at(d) { return Math.max(0, Math.min(100, 100 * (parseDate(d) - a) / (z - a))); }
    var mine = list.filter(function (x) { return x.season === s; });
    return '<div class="tl-row"><span>' + seasonLabel(s) + '</span><div class="inj-track">' + (s === latestSeason ? '<u style="left:' + at(today) + '%"></u>' : "") + mine.map(function (x) {
      var l = at(x.first), w = Math.max(1.4, at(x.back || x.seen) - l);
      return '<button type="button" class="inj-bar' + (x.long ? " is-long" : "") + '" data-abs="' + x.first + '" style="left:' + l.toFixed(2) + "%;width:" + w.toFixed(2) + '%" aria-label="' + esc(x.reason + ", " + dayMonth(x.first) + ", " + gamesWord(x.games) + " missed") + '"></button>'; }).join("") + "</div></div>"; }).join("") +
    '<p class="body-key"><span><i style="background:#c4664c"></i>Out more than a week</span><span><i style="background:#d9b48f"></i>A week or less</span></p></div>';
}
function weeksWord(x) {
  var n = Math.max(1, Math.round((parseDate(x.back || x.seen) - parseDate(x.first)) / 604800000));
  return n + (n === 1 ? " week" : " weeks");
}
function absenceLine(x) {
  var when = dayMonth(x.first) + " " + x.first.slice(0, 4);
  return '<li data-row="' + x.first + '"><i style="background:' + (x.long ? "#c4664c" : "#d9b48f") + '"></i><div><strong>' + esc(x.reason) + "</strong><small>" + when +
    (x.back ? ", back on " + dayMonth(x.back) : x.season === latestSeason ? ", still out" : ", did not play again that season") + "</small></div><span>" + gamesWord(x.games) + (x.long ? "<small>" + weeksWord(x) + "</small>" : "") + "</span></li>";
}
function openedHtml(all) {
  if (!all.length) return '<p class="muted">Never listed as out with an injury since ' + seasonLabel(latestSeason - 4) + ".</p>";
  var list = INJ.pick ? all.filter(function (a) { return a.first === INJ.pick || aboutPart(a, INJ.pick); }) : all;
  var games = all.reduce(function (s, a) { return s + a.games; }, 0), parts = byPart(all);
  var top = Object.keys(parts).sort(function (a, b) { return parts[b].games - parts[a].games; })[0];
  var few = !INJ.pick && !INJ.more && list.length > 5;
  return '<div class="inj-sum"><div><strong>' + all.length + "</strong><span>" + (all.length === 1 ? "time" : "times") + " out injured</span></div><div><strong>" + games + "</strong><span>games missed</span></div>" +
      (top ? "<div><strong>" + esc(partName(top)) + "</strong><span>most games missed, " + parts[top].games + "</span></div>" : "") + "</div>" +
    "<h5>Season by season</h5>" + timelineHtml(all) +
    '<div class="inj-two"><div><h5>Where</h5>' + bodyHtml(all) + '</div><div><div class="inj-listhead"><h5>' + (INJ.pick ? esc(partName(INJ.pick) || "This absence") : "Every absence") + "</h5>" + (INJ.pick ? '<button type="button" class="link-btn" data-inj="all">Show all</button>' : "") + "</div>" +
      '<ul class="inj-list">' + (few ? list.slice(0, 5) : list).map(absenceLine).join("") + "</ul>" + (few ? '<button type="button" class="btn btn-ghost" data-inj="more">Show all ' + list.length + "</button>" : "") + "</div></div>" +
    '<p class="note">From the NBA’s official injury report since ' + seasonLabel(latestSeason - 4) + ". Illness and rest are not in it. A number on the body is how many times he was out with it. The report does not say how bad an injury was.</p>";
}
function drawHistory(id) {
  var box = $("inj-open"), all = (INJ.all[id] || []).map(readAbsence).sort(function (a, b) { return a.first < b.first ? 1 : -1; });
  if (!box) return;
  box.innerHTML = openedHtml(all);
  function pick(k) {
    INJ.pick = INJ.pick === k ? null : k; drawHistory(id);
    /* the keyboard stays where it was */
    var same = $("inj-open").querySelector('[data-part="' + k + '"], [data-abs="' + k + '"]');
    if (same) same.focus({ preventScroll: true });
  }
  box.querySelectorAll(".hit").forEach(function (p) {
    var k = p.getAttribute("data-part");
    p.classList.toggle("is-on", INJ.pick === k);
    p.addEventListener("click", function () { pick(k); });
    p.addEventListener("keydown", function (e) { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); pick(k); } });
  });
  var on = INJ.pick && all.filter(function (a) { return a.first === INJ.pick || aboutPart(a, INJ.pick); }).map(function (a) { return a.first; });
  box.querySelectorAll(".inj-bar").forEach(function (b) {
    var f = b.getAttribute("data-abs");
    b.classList.toggle("is-off", !!on && on.indexOf(f) < 0);
    b.addEventListener("click", function () { pick(f); });
  });
  box.querySelectorAll("[data-inj]").forEach(function (b) { b.addEventListener("click", function () { if (b.getAttribute("data-inj") === "all") INJ.pick = null; else INJ.more = true; drawHistory(id); }); });
}
function bindHistory(id) {
  var b = $("inj-toggle");
  if (!b) return;
  INJ.pick = null; INJ.more = false;
  function show() {
    b.setAttribute("aria-expanded", INJ.open); b.querySelector("span").textContent = INJ.open ? "Close" : "Show timeline"; $("inj-open").hidden = !INJ.open;
    if (INJ.open) { if (!INJ.all) $("inj-open").innerHTML = '<p class="muted">Loading…</p>'; loadAbsences().then(function () { drawHistory(id); }).catch(function () {
      if (!$("inj-open")) return;
      $("inj-open").innerHTML = '<p class="muted">The timeline could not be loaded.</p><button type="button" class="btn btn-ghost">Try again</button>';
      $("inj-open").querySelector("button").addEventListener("click", show);
    }); }
  }
  b.closest(".history").querySelector(".history-top").addEventListener("click", function (e) { if (e.target.closest(".info-btn")) return; INJ.open = !INJ.open; show(); });
  show();
}
/* ----- Injury history ----- */
/* injury-history.json: { player id: injuryHistory } for everyone who had an
   injury that counts, made with the other saved files. */
var historyLoading = null;
function loadHistory() {
  if (state.season !== latestSeason) return Promise.resolve(null);
  if (!historyLoading) historyLoading = fetchJSON(DATA_BASE + "injury-history.json", 15000)
    .then(function (p) { return p && p.data && p.data.players ? p.data.players : null; })
    .catch(function () { return null; });
  return historyLoading;
}
function historyWords(h) {
  function n(x, kind) { return x + " " + kind + (x === 1 ? " injury" : " injuries"); }
  var w = [];
  if (h && h.recent) w.push(n(h.recent, "short") + " in the last four weeks");
  if (h && h.season) w.push(n(h.season, "long") + " this season");
  if (h && h.last) w.push(n(h.last, "long") + " last season");
  return (w.length ? w.join(", ") : "No short injury in the last four weeks and no long one this season or last") + ".";
}
function historyHtml(h) {
  return '<div class="history"><div class="history-top"><div><h4>Injury history ' + infoBtn("Injury history", "injury history") + "</h4><p>" + esc(historyWords(h)) + '</p><p class="note">From the official injury report. Long is more than a week.</p></div>' +
    '<button type="button" id="inj-toggle" aria-expanded="false" aria-controls="inj-open"><span>Show timeline</span></button></div><div id="inj-open" hidden></div></div>';
}
function helpHistory() {
  function box(title, text) { return "<div><strong>" + title + "</strong><p>" + text + "</p></div>"; }
  return { lead: "How often a player was out injured lately, from the NBA’s official injury report.",
    html: "<h3>What counts</h3>" + '<div class="hp-tiles hp-three">' + box("Last four weeks", "Short injuries: out for a week or less and playing again.") +
      box("This season", "Long injuries: out for more than a week.") + box("Last season", "Long injuries.") + "</div>" +
      "<h3>Does it matter?</h3><p>Across the league, yes. This is how many players in 100 had a long injury in their next ten games, by how many injuries they had behind them:</p>" +
      '<div class="rate-rows">' + INJURY_RATES.map(function (v) {
        return '<div class="rate-row"><span>' + v[0] + '</span><span class="rate-track"><u style="left:' + v[2] / 0.3 + "%;width:" + (v[3] - v[2]) / 0.3 + '%"></u><i style="left:' + v[1] / 0.3 + '%"></i></span><strong>' + v[1] + " in 100</strong></div>"; }).join("") + "</div>" +
      '<p class="note">The line is the result, the darker band its likely range. Players with 15 minutes a game or more, since 2019-20. At most two of each kind are counted.</p>' +
      "<h3>Good to know</h3><ul><li>This is about players in general. Even with three or more, 75 of 100 got through those ten games without a long injury.</li>" +
      "<li>Most long injuries happened to players with fewer than three. That is why the app does not put a risk on a player.</li><li>Illness and rest do not count. Injury management or recovery counts when it lasts more than a week.</li></ul>" };
}
/* One player on the report, and since when. played: is the game of this
   list over, so that it counts as missed too? */
function injuryRowHtml(p, played, opener) {
  var out = p.status === "Out" && p.out_since, missed = out ? p.missed_before + (played ? 1 : 0) : 0;
  return '<li class="inj-row"><span class="status-pill st-' + p.status.toLowerCase() + '">' + esc(p.status) +
    '</span><span class="inj-main"><strong>' + esc(p.player) + "</strong><small>" + esc(p.reason) + "</small></span>" +
    (out ? '<span class="inj-since">' + (missed > 1 && p.out_since === opener ? "All season" : "Since " + dayMonth(p.out_since)) +
      (missed ? "<small>" + gamesWord(missed) + " missed</small>" : "") + "</span>" : "") + "</li>";
}
function absenceRowHtml(a) {
  return '<li class="inj-row"><span class="status-pill st-past">Was out</span><span class="inj-main"><strong>' + esc(a.player) +
    "</strong><small>" + esc(a.reason) + '</small></span><span class="inj-since">' + dayMonth(a.first) +
    (a.last !== a.first ? " to " + dayMonth(a.last) : "") + "<small>" + gamesWord(a.games) + " missed</small></span></li>";
}
function gamesWord(n) { return n + (n === 1 ? " game" : " games"); }
function dayMonth(iso) { return fmtDate(iso).replace(/^\w+ /, ""); }
/* The list itself, the players with the G League team and who came back
   lately. moved: players who changed teams, from back.json. */
function reportHtml(tri, reports, report, moved) {
  var rows = listedPlayers(report), duty = leagueDuty(report), games = teamRows(tri), opener = games[0].game_date_local;
  var played = games.some(function (r) { return r.game_date_local === report.date && r.outcome; });
  var back = recentAbsences(reports, report).filter(function (a) {
    var m = moved && moved[a.player_id]; return !m || m.team === tri; });
  return (rows.length ? '<ul class="injury-list">' + rows.map(function (p) {
      return injuryRowHtml(p, played, opener); }).join("") + "</ul>"
      : '<p class="muted">Nobody is out.</p>') +
    (duty ? '<p class="note">' + (duty === 1 ? "One more player is" : duty + " more players are") + " with the G League team.</p>" : "") +
    (back.length ? '<details class="listed-month"><summary>Back in the last 31 days (' + back.length +
      ')</summary><ul class="injury-list">' + back.map(absenceRowHtml).join("") + "</ul></details>" : "");
}

/* "Data from Fri 25 Dec, 07:00" in the footer, in the reader's own time */
function renderMade() {
  var el = $("data-made");
  if (!el) return;
  var d = dataMade ? new Date(dataMade) : null;
  el.textContent = d && !isNaN(d) ? "Data from " + d.toLocaleString("en-GB",
    { weekday: "short", day: "numeric", month: "short", hour: "2-digit", minute: "2-digit" }) + "." : "";
}

/* ----- toast, modal, glossary ----- */
var toastTimer = null;
function toast(msg) {
  var t = $("toast"); t.textContent = msg; t.classList.remove("hidden");
  clearTimeout(toastTimer);
  toastTimer = setTimeout(function () { t.classList.add("hidden"); }, 3000);
}
function copyLink(btn) {
  syncURL();
  var done = function () {
    if (btn) { var old = btn.textContent; btn.textContent = "Link copied";
      setTimeout(function () { btn.textContent = old; }, 2000); }
    toast("Link copied");
  };
  if (navigator.clipboard && navigator.clipboard.writeText)
    navigator.clipboard.writeText(location.href).then(done, done);
  else done();
}
var lastFocus = null;
function openModal(html, label) {
  if ($("modal-backdrop").classList.contains("hidden")) lastFocus = document.activeElement;
  $("modal-content").innerHTML = html;
  $("modal").setAttribute("aria-label", label || "Dialog");
  $("modal-backdrop").classList.remove("hidden");
  setTimeout(function () { $("modal-close").focus(); }, 0);
}
function closeModal() {
  $("modal-backdrop").classList.add("hidden");
  if (lastFocus && lastFocus.focus) lastFocus.focus();
}
var GLOSSARY = [
  ["Density","Schedule hardness per game, 0 to 100. Higher is harder. Built from rest, back-to-backs, home or away, travel and time zones, then rescaled across all team-games in the season. A typical game is about 38, and about one game in fourteen reaches 80."],
  ["Seven-game density","The average density over the last seven games (or the window you choose, 1 to 31). Before a full window exists there is no line."],
  ["Back-to-back","A game the day after the previous game, with no rest day between. B2B where space is short."],
  ["Tired and fresh","Tired: the team played the day before, so this is the second night of a back-to-back. Fresh: the team had at least one day off before the game. We only look at the calendar, not at how anyone feels. It matters most when only one of the two teams is tired."],
  ["Schedule luck","Nights as the only fresh team against nights as the only tired team, turned into points: 2.7 for a back-to-back that is also a third game in four days, 2.0 for any other. A plus means the schedule helped. About 30 points over a season is one win."],
  ["Just back","A regular (15 minutes a game or more) who missed up to a week with an injury in the last four weeks and is playing again. Illness, rest and injury management do not count. A fact from the injury report and the box scores, not a prediction."],
  ["3 in 4","The third game within a four-day span. A game can be both 3 in 4 and a back-to-back."],
  ["Two or more days less rest","Games where the opponent had at least two more rest days than this team."],
  ["Difficulty","How hard one game is for one team, base 50. Opponent strength and form, rest difference, home or away, travel, density profile, altitude, and who is out when listings are counted. Out and Doubtful count as a whole player, Questionable as half a player. Not a win probability."],
  ["Win chance","The model's estimate that this team wins, from 1 to 99%. Only for each team's next game, because form, strength and injuries change after every game. It uses team strength, who is out and the schedule, and is worked out again seven times a day. Changing Weights does not change it."],
  ["SHAP contribution","How far one factor pushed this prediction. Under Biggest factors on Game, right helps the home team and left helps the away team; longer means it mattered more. Select an arrow to see its SHAP number. It shows what the model leaned on, not proof that the factor caused the result."],
  ["Step by step","The route of the model to its win chance, from left to right. Above the middle line your team is the favourite, below it the opponent. Every game starts from two equal teams. Four big questions follow: how strong the teams are, how good the available players are, their scoring margins and who played yesterday. Then the model corrects itself in 250 small steps. The app adds up the steps with the same topic and shows the biggest first. The line ends at the win chance on the card."],
  ["Player score","A player's impact on winning, from his box scores and from how his team did when he played, this season and last. 75 is an average player and 99 is the top. The light end of the ring is the likely range: the score again with other samples of past games. Box scores miss most of what a player does on defence, so good defenders can score too low."],
  ["What if","The win chance again with other minutes for the players. When a player plays less, his teammates share his minutes. The likely range comes from working out the player scores and the model again with other samples of past games. It is an estimate for one game, and it does not know what rest does for the next ones."],
  ["Injury history","From the NBA's official report: short injuries (a week or less) in the last four weeks, and long ones this season and last. Across the league, players with more of them get injured more often. It does not say what will happen to one player."],
  ["Next stretch","Any 3 to 31 days of one team's schedule, compared with the other 29 teams over the same dates. The NBA Cup final counts as a game here."],
  ["Pinch point","A game with at least one of these: two or more fewer rest days than the opponent, a back-to-back, third game in four days, fourth game in six days, away at 1,500 m or higher, two or more time zones east, a trip of 2,500 km or more, or an earliest sleep between 02:00 and 05:59."],
  ["Sleep from","An estimate of the earliest realistic sleep after a game: 2.5 hours of game, one hour afterwards, then a flight straight to the next city at 750 km/h plus 45 minutes on the ground. Shown in the time of the city where they sleep. Not a record of when anyone slept."],
  ["Elo","Team strength from prior results only. 1500 is average; the home team gets a small edge in the update. The Elo in the Game comparison restarts at 1500 every season. The win-chance model carries its Elo over from last season, so the strength rating in its arrows differs, typically by about 80 points."],
  ["Player load","Exposure in one game, 0 to 100: minutes played multiplied by a rest factor, divided by 240 and multiplied by 100, capped at 100. The rest is the player's own rest days before the game, not the team's: no rest day (back-to-back) counts 5, one day 4, two days 3.5, three days 2, four days 1.5, five or more days 1. So 36 minutes on a back-to-back scores 75, and the same 36 minutes after two rest days scores 52.5. A score of 100 means 48 minutes with no rest day. Travel, time zones and injuries do not enter it. Exposure, not risk."],
  ["Usual week","The minutes of the four weeks before the last seven days, divided by four. The last seven days end at the team's last game, so a player who is out shows no minutes. It is exposure, not risk."],
  ["Injury report","The NBA's official report. For every game the app takes the last version before tip-off, the one that says who really played. Out means out. Doubtful and Questionable players can still play. Until a team has sent its report for a game, the app shows the list of its last game and says so. Players with the G League team are only counted. No injury-risk probability anywhere in this app."],
  ["NBA Cup final","The Cup final does not count in the 82-game totals, rankings, Elo or form, but it is a real game, so rest, travel and density count it. Earlier Cup games count as regular-season games and are labelled Cup game."],
  ["Play-in","Play-in games do not count in the 82-game totals, rankings, Elo or form, but rest, travel and density count them, so a team that came through the play-in does not look rested before its playoff opener."],
  ["Travel","Venue to venue distance into the game, not the actual flight routing. Trips east and west count games where the time zone shifted that way."],
  ["Altitude","Venue elevation in metres. Denver, at about 1,600 m, is the only regular venue above 1,500 m."],
  ["Weights","How much each factor counts towards density. Presets are Default, Classic, Travel-heavy and Rest-heavy. The default follows nine seasons of results: a back-to-back counts most, a trip east more than a trip west, and distance alone very little. Classic counts travel more and rest less; quick sliders move whole groups; fine-tune has all 25 settings. Changing weights rescales every game, so figures are not comparable across settings."]
];
function openGlossary(term) {
  openModal('<h2 class="modal-title">Glossary</h2>' +
    '<div class="controls-row"><label class="sr-only" for="glossary-search">Search terms</label>' +
    '<input type="search" id="glossary-search" placeholder="Search terms, e.g. rest, Elo, load"></div>' +
    '<dl class="glossary-list" id="glossary-list"></dl>', "Glossary");
  function draw() {
    var q = ($("glossary-search").value || "").toLowerCase();
    var rows = GLOSSARY.filter(function (g) {
      return (WIN_LIVE || !/^(Win chance|SHAP|Step by step)/.test(g[0])) && (!q || (g[0] + " " + g[1]).toLowerCase().indexOf(q) >= 0); });
    $("glossary-list").innerHTML = rows.length ? rows.map(function (g) {
      return '<div class="gloss-row' + (term && g[0] === term ? " gloss-hit" : "") +
        '"><dt>' + esc(g[0]) + "</dt><dd>" + esc(g[1]) + (g[0] === "Density" || g[0] === "Weights"
          ? ' <button type="button" class="link-btn inline gloss-see" data-see="Density">How density works</button>'
          : g[0] === "Tired and fresh" || HELP[HELP_FOR[g[0]] || g[0]] ? ' <button type="button" class="link-btn inline gloss-see" data-see="' + esc(g[0]) + '">See it in a picture</button>' : "") + "</dd></div>";
    }).join("") : '<p class="empty-state">No term matches. Try a shorter search.</p>';
  }
  $("glossary-search").addEventListener("input", draw);
  $("glossary-list").addEventListener("click", function (e) {
    var see = e.target.closest("[data-see]");
    if (!see) return;
    if (see.getAttribute("data-see") === "Tired and fresh") openTiredHelp(); else openHelp(see.getAttribute("data-see"));
  });
  draw();
  if (term) {
    var hit = document.querySelector(".gloss-hit");
    if (hit) hit.scrollIntoView({ block: "center" });
  }
}
/* The five days up to a game for one team, as a row of squares. The day
   before is marked: a game there makes the team tired. */
function tfDaysHtml(r) {
  var tired = isTired(r.profile), byDate = {}, cells = "", said = [];
  teamRows(r.team).forEach(function (x) { byDate[x.game_date_local] = x; });
  for (var n = 4; n >= 0; n--) {
    var iso = addDays(r.game_date_local, -n), g = byDate[iso];
    var cls = n === 0 ? "now" : n === 1 ? (g ? "before hit" : "before") : g ? "past" : "";
    if (g && n) said.push(fmtDate(iso));
    cells += '<i class="' + cls + (g ? " game" : "") + '"><small>' + (n === 1 ? "Day before" : fmtDate(iso).replace(/ \w+$/, "")) + "</small><b>" +
      (g ? (n ? "Game" : "This game") : "Off") + "</b></i>";
  }
  return '<div class="tf-team"><p><strong>' + esc(shortName(r.team)) + '</strong> <span class="tf-pill tf-' + (tired ? "tired" : "fresh") + '">' +
    (tired ? "Tired" : "Fresh") + '</span></p><div class="tf-days" role="img" aria-label="' + esc(shortName(r.team) + ", four days before this game: " +
    (said.length ? "played on " + said.join(", ") : "no games")) + '">' + cells + "</div></div>";
}
/* ---------- Info windows: one picture for each term ----------
   Every "i" opens its own window. The picture uses the game on the screen
   when there is one, with numbers on it that the list below explains. */
var HELP = {
  "Win chance": helpWin, "Biggest factors": helpMoved, "Step by step": helpSteps, "Why it repeats": helpRepeat, "All corrections": helpAll, "What if": helpWhatIf,
  "Player score": helpScore, "Difficulty": helpDifficulty, "Player load": helpLoad, "Minutes chart": helpMinutes,
  "Season chart": helpSeason, "Pinch point": helpPinch, "Injury report": helpReport, "Just back": helpBack, "Injury history": helpHistory
};
/* Glossary terms that open a window under another name. */
var HELP_FOR = { "SHAP contribution": "Biggest factors", "Usual week": "Minutes chart", "Seven-game density": "Season chart" };
/* Text on a picture, and a number that points at a part of it. */
function hpText(x, y, text, cls, anchor) {
  return '<text x="' + x.toFixed(1) + '" y="' + y.toFixed(1) + '"' + (cls ? ' class="' + cls + '"' : "") + ' text-anchor="' + (anchor || "middle") + '">' + esc(text) + "</text>";
}
function hpMark(x, y, n) {
  return '<g class="hp-mark"><circle cx="' + x.toFixed(1) + '" cy="' + y.toFixed(1) + '" r="11"/><text x="' + x.toFixed(1) + '" y="' + (y + 4.5).toFixed(1) + '" text-anchor="middle">' + n + "</text></g>";
}
function hpRect(x, y, w, h, style, r) {
  return '<rect x="' + x.toFixed(1) + '" y="' + y.toFixed(1) + '" width="' + Math.max(0, w).toFixed(1) + '" height="' + Math.max(0, h).toFixed(1) + '" rx="' + (r || 0) + '" style="' + style + '"/>';
}
function hpLine(x1, y1, x2, y2, cls) { return '<line x1="' + x1 + '" y1="' + y1 + '" x2="' + x2 + '" y2="' + y2 + '" class="' + cls + '"/>'; }
function hpSvg(W, H, label, body) { return '<svg width="' + W + '" height="' + H + '" viewBox="0 0 ' + W + " " + H + '" role="img" aria-label="' + esc(label) + '">' + body + "</svg>"; }
function helpKey(list) {
  return '<ol class="hp-key">' + list.map(function (t) { return "<li><p><b>" + esc(t[0]) + "</b> " + esc(t[1]) + "</p></li>"; }).join("") + "</ol>";
}
/* The game the pictures use: the one on the screen in Game, otherwise the
   team's next one. p is its prediction, if there is one. */
function helpCtx() {
  if (!state.computed) return {};
  var g = helpGame(); if (!g) return {};
  var p = winFor(g);
  return { g: g, p: p, us: shortName(g.team), them: shortName(g.opponent) };
}
/* w: { title, lead, html, pics: [function (width) -> svg], extra } */
function openHelp(key) {
  key = HELP_FOR[key] || key;
  if (key === "Density") return openDensityHelp();
  if (!HELP[key]) return openGlossary(key);
  var w = HELP[key](helpCtx());
  openModal('<div class="help hp"><h2 class="modal-title">' + esc(w.title || key) + '</h2><p class="lead">' + esc(w.lead) + "</p>" + w.html +
    '<div class="help-actions">' + (w.extra ? '<button type="button" class="btn" id="hp-extra">' + esc(w.extra[0]) + "</button>" : "") +
    '<button type="button" class="btn btn-ghost" id="hp-terms">All terms</button></div></div>', w.title || key);
  $("modal").scrollTop = 0;
  $("hp-terms").addEventListener("click", function () { openGlossary(); });
  if (w.extra) $("hp-extra").addEventListener("click", w.extra[1]);
  (w.pics || []).forEach(function (draw, i) {
    var el = document.querySelector('.hp-pic[data-pic="' + i + '"]');
    if (el) el.innerHTML = draw(Math.floor(el.clientWidth));
  });
  if (w.after) w.after();
}
function hpPic(i) { return '<div class="hp-pic" data-pic="' + i + '"></div>'; }

/* ----- Win chance ----- */
function helpWin(c) {
  var mine = c.p ? winPct(c.p, c.g.is_home) : 60, us = c.p ? c.us : "Your team", them = c.p ? c.them : "the other team", low = Math.min(mine, 100 - mine);
  var under = mine >= 50 ? them : us;
  return { lead: "If this game were played 100 times, " + us + " would win about " + mine + " of them.",
    html: hpPic(0) + '<p class="hp-legend"><span><i style="background:var(--text)"></i>' + esc(us) + " wins " + mine + '</span><span><i style="background:var(--tan)"></i>' + esc(them) + " wins " + (100 - mine) + "</span></p>" +
      "<p>" + esc(low >= 45 ? "That is close to a coin flip." : low >= 30 ? "So a win for " + under + " would not be a big surprise. It happens about " + Math.round(low / 10) + " times in 10."
        : "It still leaves " + under + " about " + low + " wins in 100.") + "</p>" +
      "<h3>Is it right as often as it says?</h3>" + '<div class="hp-pic" id="hp-cal"><p class="muted">Loading…</p></div>' +
      "<h3>Good to know</h3><ul><li>It is only for each team’s next game, because form and injuries change after every game.</li>" +
      "<li>It uses how strong the teams are, which players are available and the schedule.</li><li>It is worked out again seven times a day. Changing Weights does not change it.</li></ul>",
    pics: [function (W) {
      var cols = 20, gap = W < 420 ? 3 : 5, s = (W - gap * (cols - 1)) / cols, b = "";
      for (var i = 0; i < 100; i++) b += hpRect(Math.floor(i / 5) * (s + gap), (i % 5) * (s + gap), s, s, "fill:" + (i < mine ? "var(--text)" : "var(--tan)"), 2);
      return hpSvg(W, 5 * s + 4 * gap, us + " wins " + mine + " of 100 games", b);
    }],
    extra: ["How good is it?", function () { closeModal(); if ($("model-link")) $("model-link").click(); }],
    after: function () {
      if (!$("model-link")) $("hp-extra").remove();
      fetchJSON(WIN_BASE + "model-card.json", 15000).then(function (card) {
        var el = $("hp-cal"); if (!el) return;
        el.innerHTML = calPicture(card.calibration, Math.floor(el.clientWidth));
        el.insertAdjacentHTML("afterend", helpKey([["Each dot is a group of past games", "with a similar win chance."],
          ["On the line,", "the model was right as often as it said. When it says 70%, the home team wins about 7 times in 10."]]));
      }).catch(function () { if ($("hp-cal")) $("hp-cal").innerHTML = '<p class="muted">This picture could not be loaded.</p>'; });
    } };
}
function calPicture(rows, W) {
  var H = 250, L = 44, R = 14, T = 16, B = 44, lo = 10, hi = 90;
  function x(v) { return L + (W - L - R) * (v - lo) / (hi - lo); }
  function y(v) { return H - B - (H - T - B) * (v - lo) / (hi - lo); }
  var b = "", last = rows[rows.length - 2];
  [10, 30, 50, 70, 90].forEach(function (v) { b += hpLine(L, y(v), W - R, y(v), "hp-grid") + hpText(L - 8, y(v) + 4, v + "%", "", "end") + hpText(x(v), H - B + 19, v + "%"); });
  b += hpLine(x(lo), y(lo), x(hi), y(hi), "hp-dash") + hpText((L + W - R) / 2, H - 6, "The model said") + hpText(L + 8, T + 2, "The home team won", "", "start");
  rows.forEach(function (r) { b += '<circle cx="' + x(100 * r.said) + '" cy="' + y(100 * r.was) + '" r="7" style="fill:var(--text)"/>'; });
  b += hpMark(x(100 * rows[1].said) + 22, y(100 * rows[1].was) + 16, 1) + hpMark(x(80), y(80) - 24 < T + 12 ? T + 26 : y(80) - 24, 2);
  return hpSvg(W, H, "What the model said against what happened, " + rows.map(function (r) { return Math.round(100 * r.said) + "% said, " + Math.round(100 * r.was) + "% won"; }).join("; "), b);
}

/* ----- Biggest factors ----- */
function helpMoved(c) {
  var rows, H = "The home team", A = "The visitors", mineUp = true, real = c.p && state.predictions;
  if (real) {
    H = shortName(c.g.is_home ? c.g.team : c.g.opponent); A = shortName(c.g.is_home ? c.g.opponent : c.g.team); mineUp = c.g.is_home;
    rows = mainFactors(forceRows(state.predictions.factors, c.p), 3).map(function (r) {
      return { words: plainFactor(r.key, r.raw, H, A) || [r.name, r.value], v: r.shap }; });
  } else rows = [{ words: [H + " is stronger", "80 Elo"], v: 0.4 }, { words: [H + " played yesterday", ""], v: -0.2 }];
  var max = Math.max.apply(null, rows.map(function (r) { return Math.abs(r.v); }).concat([1e-4])), top = rows[0];
  var two = '<i class="hn">2</i>';
  function side(name, isHome) { return real ? twoLabels("Helps " + name, isHome === c.g.is_home ? c.g.team : c.g.opponent) : "Helps " + esc(name.toLowerCase()); }
  return { lead: "Which facts pushed the win chance the most, and towards which team.",
    html: '<div class="force hp-force" role="img" aria-label="' + esc(rows.map(function (r) { return r.words[0] + ", helps " + (r.v >= 0 ? H : A); }).join("; ")) + '">' + rows.map(function (r, i) {
        var up = r.v >= 0, w = 50 * Math.abs(r.v) / max;
        return '<div class="force-row"><span class="force-name">' + (i ? "" : '<b class="hn">1</b> ') + esc(r.words[0]) + (r.words[1] ? "<small>" + esc(r.words[1]) + "</small>" : "") + "</span>" +
          '<span class="force-track"><i class="force-arrow ' + (up ? "force-up " : "force-down ") + (up === mineUp ? "force-mine" : "force-theirs") + '" style="width:' + w.toFixed(1) + '%"></i>' +
          (i ? "" : '<b class="hn" style="' + (up ? "right" : "left") + ':16px;">3</b>') + "</span></div>";
      }).join("") + '<div class="force-axis"><span></span><span class="force-ends"><b>' + (top.v < 0 ? two : "") + "← " + side(A, false) + "</b><b>" + side(H, true) + " →" + (top.v < 0 ? "" : two) + "</b></span></div></div>" +
      helpKey([["What the model saw.", (real ? "Here: " : "For example: ") + top.words[0] + (top.words[1] ? ", " + top.words[1] : "") + "."],
        ["The side of the arrow", "is the team it helps. Right is always the home team, left the visitors."],
        ["The length", "is how much it mattered. The longest arrow mattered most in this game."]]) +
      "<h3>Good to know</h3><ul><li>Black is your team and tan is the opponent.</li><li>Tap an arrow to see its exact number, called a SHAP value.</li>" +
      "<li>The arrows show what the model used. They do not prove that it decides the game.</li></ul>" };
}

/* ----- Step by step ----- */
function stepsOnScreen(c) { return !!(STEP.path && STEP.stops && c.p && STEP.id === c.p.id && state.view === "game" && state.winView === "steps"); }
function helpSteps(c) {
  var k = 4, us = c.us || "Your team", them = c.them || "The opponent", real = stepsOnScreen(c), all = real ? STEP.stops : [44, 47, 52, 58, 58, 57, 56.2, 55.6, 55.2, 54.9, 54];
  if (real) k = STEP.path.first.length;
  var end = Math.round(all[all.length - 1]), n = all.length - 1;
  return { lead: "How the model got to its win chance, one thing at a time. Read it from left to right.",
    html: hpPic(0) + helpKey([["Above the middle line", us + " is the favourite. Below it, " + them + " is."],
      ["Four big questions", "come first: how strong the teams are, who can play, who wins by more and who played yesterday."],
      ["Then the corrections.", "The model takes 250 small steps. Each one asks one or two questions and moves the chance a little. The app adds up the steps with the same topic and shows the biggest first."],
      ["The end of the line", "is the win chance on the card" + (real ? ", " + end + "%." : ".")]]) +
      "<h3>Why a chance can move when the answer is No</h3><p>A No is information too. If a team is not missing many players, that is good for that team. The model knows from past games how often teams with the same answers won.</p>" +
      "<h3>Good to know</h3><ul><li>Every game starts from two equal teams, where the home team wins a bit more than half the time.</li>" +
      "<li>Press Play to go through it, or tap a point on the line.</li><li>With another order each move would be slightly different, but the end would be the same.</li>" +
      "<li>The model shows what went with winning in past games. It does not prove what decides a game.</li></ul>",
    extra: ["Why does it repeat questions?", function () { openHelp("Why it repeats"); }],
    pics: [function (W) {
      var H = 210, L = 8, R = 16, T = 8, B = 8, far = Math.max.apply(null, all.map(function (v) { return Math.abs(v - 50); })), half = Math.max(9, far * 1.35);
      function x(i) { return L + (W - L - R) * (i <= k ? i * MOVE_WIDTH : k * MOVE_WIDTH + (1 - k * MOVE_WIDTH) * (i - k) / (n - k)); }
      function y(v) { return T + (H - T - B) * (50 + half - v) / (2 * half); }
      var pts = [[x(0), y(all[0])]], mid = y(50);
      for (var i = 1; i <= n; i++) for (var t = 1; t <= 12; t++) { var u = t / 12; pts.push([x(i - 1) + (x(i) - x(i - 1)) * u, y(all[i - 1] + (all[i] - all[i - 1]) * u * u * (3 - 2 * u))]); }
      var d = pts.map(function (q) { return q[0].toFixed(1) + " " + q[1].toFixed(1); }).join("L");
      var b = '<defs><clipPath id="hp-up"><rect width="' + W + '" height="' + mid + '"/></clipPath><clipPath id="hp-down"><rect y="' + mid + '" width="' + W + '" height="' + (H - mid) + '"/></clipPath></defs>' +
        hpRect(L, T, W - L - R, mid - T, "fill:#f7f3ea") + hpRect(L, mid, W - L - R, H - B - mid, "fill:#f3ead9") + hpLine(x(k), T, x(k), H - B, "hp-dash");
      ["up", "down"].forEach(function (s) { b += '<g clip-path="url(#hp-' + s + ')" class="walk-' + s + '"><path class="walk-area" d="M' + x(0) + " " + mid + "L" + d + "L" + x(n) + " " + mid + 'Z"/><path class="walk-line" d="M' + d + '"/></g>'; });
      b += hpLine(L, mid, W - R, mid, "walk-mid");
      for (i = 0; i < n; i++) b += '<circle class="walk-dot" cx="' + x(i) + '" cy="' + y(all[i]) + '" r="' + (i <= k ? 4.5 : 3.5) + '"/>';
      b += '<circle class="walk-end ' + (all[n] < 50 ? "theirs" : "mine") + '" cx="' + x(n) + '" cy="' + y(all[n]) + '" r="6.5"/>';
      function off(i, dy) { var at = y(all[i]) + (all[i] >= 50 ? -dy : dy); return at < T + 12 ? y(all[i]) + dy : at > H - B - 12 ? y(all[i]) - dy : at; }
      var m = Math.round((k + n) / 2);
      return hpSvg(W, H, "The line of the win chance, from " + Math.round(all[0]) + "% to " + end + "%", b + hpText(L + 36, T + 22, us, "hp-strong", "start") + hpText(L + 36, H - B - 12, them, "hp-strong", "start") +
        hpMark(L + 18, T + 17, 1) + hpMark(x(2), off(2, 24), 2) + hpMark(x(m), off(m, 24), 3) + hpMark(x(n) - 6, off(n, 27), 4));
    }] };
}

/* ----- Why the model asks the same thing many times ----- */
function helpRepeat(c) {
  var real = stepsOnScreen(c), k, fix = null, H, A, name, T = c.us, O = c.them, n;
  if (real) {
    k = STEP.path.first.length; H = c.g.is_home ? T : O; A = c.g.is_home ? O : T; n = STEP.n == null ? 0 : STEP.n - k - 1;
    fix = STEP.fixes.list[n] && !STEP.fixes.list[n].rest && n >= 0 ? STEP.fixes.list[n] : STEP.fixes.list[0]; name = capital(fix.name);
  }
  var at = [52]; while (at.length < 9) at.push(at[at.length - 1] + (56 - at[at.length - 1]) * 0.24);
  /* the steps in the order of the model, in points of the chance here */
  var slope = real ? 100 * STEP.path.steps[249 < STEP.path.steps.length ? 249 : STEP.path.steps.length - 1].chance : 50; slope = slope * (100 - slope) / 100;
  var total = fix ? Math.abs(fix.push * slope) : 0, helps = fix ? (fix.push > 0 ? H : A) : "";
  return { title: "Why the model repeats a question", lead: "It learns in 250 very small steps, so that no single question decides too much. If a question still helps, the model asks it again.",
    html: "<h3>Small steps towards what really happened</h3>" + '<p class="note">Example. The real steps are much smaller.</p>' + hpPic(0) +
      helpKey([["The dashed line", "is what happened in past games with the same answer: the home team won 56 of 100."], ["The model said 52,", "so it was too low. It asks the question and moves up a little."],
        ["It asks again.", "Same question, same answer, one more small step. That is why the chance keeps moving."], ["The gap is almost closed.", "This question has little left to add, so the model looks at other things."]]) +
      (fix ? "<h3>In this game</h3><p><b>" + esc(name) + "</b>: " + fix.times + " of the " + STEP.path.steps.length + " steps start with a question about this. Each dark line is one of them.</p>" + hpPic(1) +
        "<p>" + esc("Each step gives " + helps + " only about " + (total / fix.times).toFixed(total / fix.times < 0.0095 ? 3 : 2) + " points. All " + fix.times + " together give about " + pointsWords(total) + ".") + "</p>" : "") +
      "<h3>Why not one big step?</h3><p>A model that makes big steps learns its past games by heart and does worse on new ones. With small steps it only keeps what holds up in many games.</p>",
    extra: real ? ["See all corrections", function () { openHelp("All corrections"); }] : null,
    pics: [function (W) {
      var H = 210, L = 44, R = 14, T = 30, B = 34, b = "", lo = 51.4, hi = 56.6;
      function x(i) { return L + 16 + (W - L - R - 34) * i / (at.length - 1); }
      function y(v) { return H - B - (H - T - B) * (v - lo) / (hi - lo); }
      [52, 54, 56].forEach(function (v) { b += hpLine(L, y(v), W - R, y(v), v === 56 ? "hp-dash" : "hp-grid") + hpText(L - 7, y(v) + 4, v + "%", "", "end"); });
      b += '<path class="hp-avg" d="M' + at.map(function (v, i) { return (i ? "H" + x(i).toFixed(1) + "V" : x(i).toFixed(1) + " ") + y(v).toFixed(1); }).join("") + '"/>';
      at.forEach(function (v, i) { b += '<circle class="walk-dot" cx="' + x(i) + '" cy="' + y(v) + '" r="4.5"/>'; });
      return hpSvg(W, H, "Example: from 52% the model moves in small steps towards 56%, what happened in past games", b + hpText((L + W - R) / 2, H - 8, "Every dot: the same question, asked again") +
        hpText(L + 30, y(56) - 9, "What really happened", "hp-strong", "start") + hpMark(L + 13, y(56) - 14, 1) + hpMark(x(0), y(at[0]) - 24, 2) + hpMark(x(2.5), y(at[2]) + 22, 3) + hpMark(x(8), y(at[8]) + 27, 4));
    }].concat(fix ? [function (W) {
      var H = 158, L = 4, R = 4, T = 26, base = 100, N = STEP.path.steps.length, b = "", sum = 0, d = "M" + L + " " + base, big = 0, run = [];
      function x(i) { return L + (W - L - R) * i / N; }
      fix.steps.forEach(function (s) { sum += s[1]; run.push([s[0], sum]); big = Math.max(big, Math.abs(sum)); });
      function y(v) { return base - (base - T) * Math.abs(v) / (big || 1); }
      run.forEach(function (r) { d += "H" + x(r[0] + 0.5).toFixed(1) + "V" + y(r[1]).toFixed(1); });
      d += "H" + (W - R);
      for (var i = 0; i < N; i++) b += hpLine(x(i + 0.5).toFixed(1), 112, x(i + 0.5).toFixed(1), 132, "fix-tick");
      run.forEach(function (r) { b += hpLine(x(r[0] + 0.5).toFixed(1), 107, x(r[0] + 0.5).toFixed(1), 137, "fix-tick on"); });
      return hpSvg(W, H, name + " in " + fix.times + " of " + N + " steps, together " + pointsWords(total) + " for " + helps, '<path d="' + d + "V" + base + 'H4Z" style="fill:#f3ead9"/><path class="hp-avg" d="' + d + '"/>' + hpLine(L, base, W - R, base, "walk-mid") + b +
        hpText(L, 153, "Step 1", "", "start") + hpText(W - R, 153, "Step " + N, "", "end") + hpText(L, 16, "Added up for " + helps + ": " + pointsWords(total), "hp-strong", "start"));
    }] : []) };
}

/* ----- All the corrections of one game ----- */
function helpAll(c) {
  if (!stepsOnScreen(c)) return helpSteps(c);
  var T = c.us, O = c.them, end = STEP.stops[stepLast()], from = STEP.stops[STEP.path.first.length];
  /* every row in points of the chance; the rows add up to the total */
  var total = end - from, sum = STEP.fixes.all.reduce(function (n, x) { return n + x.push; }, 0), sign = c.g.is_home ? 1 : -1, one = Math.abs(sum) < 1e-9 ? end * (100 - end) / 100 : total / (sign * sum);
  var rows = STEP.fixes.all.map(function (x) { var also = Object.keys(x.also).sort(function (a, b) { return x.also[b] - x.also[a]; }).slice(0, 2); return { name: capital(x.name), times: x.times, also: also, d: sign * x.push * one }; }), max = Math.max.apply(null, rows.map(function (r) { return Math.abs(r.d); }).concat([0.01]));
  return { title: "All the corrections in this game", lead: "The 250 small steps of the model, added up by their first question. Numbers are points of win chance for " + T + ".",
    html: '<p class="hp-legend"><span><i style="background:var(--text)"></i>Helps ' + esc(T) + '</span><span><i style="background:var(--tan)"></i>Helps ' + esc(O) + "</span></p>" +
      '<div class="fix-list">' + rows.map(function (r) {
        return '<div class="fix-row"><span>' + esc(r.name) + "<small>" + (r.times === 1 ? "1 step" : r.times + " steps") + esc(r.also.length && r.times > 1 ? ", some also about " + r.also.join(" and ") : "") + '</small></span><span class="fix-bar"><i class="' + (r.d >= 0 ? "mine" : "theirs") + '" style="width:' + (50 * Math.abs(r.d) / max).toFixed(1) + '%"></i></span><strong>' + signedPoints(r.d) + "</strong></div>"; }).join("") +
      '<div class="fix-row fix-total"><span>All together<small>' + STEP.path.steps.length + " steps</small></span><span></span><strong>" + signedPoints(total) + "</strong></div></div>",
    extra: ["Why does it repeat questions?", function () { openHelp("Why it repeats"); }] };
}

/* ----- What if ----- */
function helpWhatIf(c) {
  return { lead: "Change a player’s minutes and see what the model expects from that game.",
    html: "<h3>His teammates share the minutes</h3>" + hpPic(0) + '<p>A game has 240 minutes for each team. When one player plays less, the others play more. If they are not as good, the chance goes down.</p>' +
      "<h3>How to read the result</h3>" + hpPic(1) + helpKey([["The black bar", "is the new win chance, here 52%."], ["The white line", "is the chance with the usual minutes, here 60%."],
        ["The grey band", "is where the new chance most likely is. A wide band means the model is less sure."]]) +
      "<h3>Good to know</h3><ul><li>A change of one or two points means little.</li><li>It is about this game only. It does not know what rest does for the next ones.</li>" +
      "<li>It assumes that every minute counts the same. Real games do not always work like that.</li></ul>",
    pics: [function (W) {
      var L = W < 420 ? 82 : 110, full = W - L - 4, H = 116, b = "";
      function row(y, name, star, label) {
        var a = full * star / 80;
        b += hpText(0, y + 23, name, "hp-strong", "start") + hpRect(L, y, a, 36, "fill:var(--text)", 4) + hpRect(L + a + 3, y, full - a - 3, 36, "fill:var(--tan)", 4) +
          hpText(L + a / 2, y + 23, String(star), "hp-on") + hpText(L + a + (full - a) / 2, y + 23, label);
      }
      row(0, "Usually", 32, "Teammates"); row(50, "What if", 24, "Teammates, 8 more");
      b += hpText(L, 108, "The star’s minutes", "", "start");
      return hpSvg(W, H, "A star goes from 32 to 24 minutes and his teammates play the other 8", b);
    }, function (W) {
      function x(v) { return W * v / 100; }
      var b = hpRect(0, 34, W, 18, "fill:var(--tan)", 5) + hpRect(0, 34, x(52), 18, "fill:var(--text)", 5) + hpRect(x(47), 39, x(8), 8, "fill:#8b8a80", 4) +
        hpRect(x(60) - 2, 28, 4, 30, "fill:var(--card);stroke:var(--text);stroke-width:1.5", 2);
      return hpSvg(W, 92, "New chance 52%, usual chance 60%, likely range 47 to 55%", b + hpMark(x(22), 43, 1) + hpMark(x(60), 13, 2) + hpMark(x(51), 76, 3) + hpLine(x(51), 54, x(51), 65, "hp-lead"));
    }] };
}

/* ----- Player score ----- */
function helpScore(c) {
  if (WHAT.status !== "ready" && WHAT.status !== "failed" && c.p) loadPlayers();
  var file = WHAT.status === "ready" ? WHAT.file : null, game = file && c.p ? file.games[c.p.id] : null, all = [], who = null, mine = [], theirs = [];
  if (file) Object.keys(file.games).forEach(function (id) { ["home", "away"].forEach(function (s) { all = all.concat(shownPlayers(file.games[id][s])); }); });
  if (game) {
    mine = shownPlayers(game[c.g.is_home ? "home" : "away"]); theirs = shownPlayers(game[c.g.is_home ? "away" : "home"]);
    who = mine.concat(theirs).filter(function (p) { return p.usual >= 24 && p.score < 95 && p.hi - p.score >= 1 && p.score - p.lo >= 1; }).sort(function (a, b) { return b.score - a.score; })[0] || mine[0];
  }
  var ex = who || { name: "a player", score: 85, lo: 82, hi: 88 }, v = all.map(function (p) { return p.score; }).sort(function (a, b) { return a - b; });
  function q(f) { return v[Math.floor((v.length - 1) * f)]; }
  return { lead: "One number for how much a player helps his team win. 75 is an average player and 99 is the top.",
    html: hpPic(0) + helpKey([["The number", "is his score" + (who ? ". This is " + who.name + ", " + who.score + "." : ".")],
        ["The dark ring", "fills up with the score, like a battery."],
        ["The light end", "is the likely range, here " + ex.lo + " to " + ex.hi + ". It is shorter for players we have seen in many games."]]) +
      (v.length ? "<h3>Where players land</h3>" + hpPic(1) + "<p>Most players score between " + q(0.1) + " and " + q(0.9) + ". Ten points more is worth about 5 points on the scoreboard over a full game.</p>" : "") +
      '<h3>What goes into it</h3><div class="hp-tiles hp-three"><div><b>Box scores</b><p>Points, shots, rebounds, assists, steals, blocks, fouls and turnovers, for each minute he plays.</p></div>' +
      "<div><b>His team’s results</b><p>How the games went when he played a lot and when he did not, and who he played with and against.</p></div>" +
      "<div><b>Newer games first</b><p>This season counts more than last season. With few games, the score stays closer to a bench player.</p></div></div>" +
      '<h3>What it misses</h3><p class="help-flag">Box scores show little of what a player does on defence, so good defenders can score too low. It is his impact on winning, not a full verdict on how good he is.</p>',
    pics: [function (W) {
      var H = 178, cx = W / 2, cy = 89, r = 68;
      function arc(a, b, cls) { return '<path class="' + cls + '" d="' + ringArc(0, r, a, b) + '" transform="translate(' + cx + " " + cy + ')"/>'; }
      function at(p, rr) { var a = (p / 50 - 0.5) * Math.PI; return [cx + rr * Math.cos(a), cy + rr * Math.sin(a)]; }
      var m3 = at((ex.lo + ex.hi) / 2, r + 24), m2 = at(35, r + 24);
      return hpSvg(W, H, "Score " + ex.score + ", likely " + ex.lo + " to " + ex.hi, '<g class="hp-ring"><circle cx="' + cx + '" cy="' + cy + '" r="' + r + '"/>' + arc(ex.lo - 0.5, ex.hi, "ring-maybe") + arc(0, ex.lo, "") + "</g>" +
        hpText(cx, cy + 18, String(ex.score), "hp-big") + hpMark(cx, cy - 36, 1) + hpMark(m2[0], m2[1], 2) + hpMark(m3[0], m3[1], 3));
    }, function (W) {
      /* one small dot for each player, stacked by score */
      var lo = Math.min(48, v[0]), step = (W - 24) / (100 - lo), dot = Math.min(4, step / 2 - 0.4), n = {}, top = 0, b = "", ids = {};
      v.forEach(function (s) { n[s] = (n[s] || 0) + 1; top = Math.max(top, n[s]); });
      var gap = Math.min(2 * dot + 1, 110 / top), base = 44 + top * gap, x = function (s) { return 12 + (s - lo) * step; };
      mine.forEach(function (p) { ids[p.id] = 1; }); theirs.forEach(function (p) { ids[p.id] = 2; }); n = {};
      all.slice().sort(function (a, z) { return (ids[z.id] || 0) - (ids[a.id] || 0); }).forEach(function (p) {
        n[p.score] = (n[p.score] || 0) + 1;
        b += '<circle cx="' + x(p.score).toFixed(1) + '" cy="' + (base - (n[p.score] - 0.5) * gap).toFixed(1) + '" r="' + dot.toFixed(1) + '" style="fill:' + (ids[p.id] === 1 ? "var(--text)" : ids[p.id] === 2 ? "var(--theirs)" : "#e0d5c2") + '"/>'; });
      b += hpLine(4, base + 2, W - 4, base + 2, "walk-mid") + hpLine(x(75), 22, x(75), base + 2, "hp-dash") + hpText(x(75) - 8, 30, "Average, 75", "hp-strong", "end");
      [50, 60, 70, 80, 90, 99].forEach(function (s) { b += hpText(Math.min(W - 10, x(s)), base + 20, String(s)); });
      var best = mine.concat(theirs).sort(function (a, z) { return z.score - a.score; })[0];
      if (best) b += hpText(W - 4, 30, (W < 420 ? best.name.replace(/^\S+ /, "") : best.name) + ", " + best.score, "hp-strong", "end") + hpLine(x(best.score), 38, x(best.score), base - n[best.score] * gap - 3, "hp-lead");
      return hpSvg(W, base + 28, "Scores of " + v.length + " players", b) + (mine.length ? '<p class="hp-legend"><span><i class="round" style="background:var(--text)"></i>' + esc(c.us) + '</span><span><i class="round" style="background:var(--theirs)"></i>' + esc(c.them) + '</span><span><i class="round" style="background:#e0d5c2"></i>Other teams</span></p>' : "");
    }].slice(0, v.length ? 2 : 1),
    after: function () {
      if (file || WHAT.status === "failed" || !c.p) return;
      var tries = 0; (function wait() {
        if ($("modal-backdrop").classList.contains("hidden") || !document.querySelector(".hp-ring") || tries++ > 60) return;
        if (WHAT.status === "loading") return setTimeout(wait, 150);
        if (WHAT.status === "ready") openHelp("Player score");
      })();
    } };
}

/* ----- Difficulty ----- */
function helpDifficulty(c) {
  var tri = state.view === "game" && state.whyTeam, row = c.g;
  if (!row) return { lead: "How hard one game is for one team. 50 is an average game.", html: "" };
  if (tri && tri === c.g.opponent) row = oppRow(c.g) || row;
  var d = gameDifficulty(row, null), up = 0, down = 0, big = null, ease = null;
  d.factors.forEach(function (f) { if (f.value > 0) { up += f.value; if (!big || f.value > big.value) big = f; } if (f.value < 0) { down -= f.value; if (!ease || f.value < ease.value) ease = f; } });
  function n(v) { return fmt(v, Math.round(v * 10) % 10 ? 1 : 0); }
  return { lead: "How hard one game is for one team. 50 is an average game, and higher is harder.",
    html: "<h3>Example: " + esc(shortName(row.team)) + " " + esc(fixtureLabel(row)) + "</h3>" + hpPic(0) +
      '<div class="hp-sum"><span><b>50</b>average game</span><i>+</i><span class="hard"><b>' + n(up) + '</b>makes it harder</span><i>\u2212</i><span class="easy"><b>' + n(down) + "</b>makes it easier</span><span class=\"hp-eq\"><i>=</i><span><b>" + d.score + "</b>" + esc(d.band.toLowerCase()) + "</span></span></div>" +
      "<h3>How to read the bars</h3>" + '<div class="factor-list hp-bars">' + [[big, "bar-hard", 1], [ease, "bar-easy", 2]].filter(function (x) { return x[0]; }).map(function (x) {
        return '<div class="factor-row"><span><b class="hn">' + x[2] + "</b> " + esc(x[1] === "bar-hard" ? "Harder" : "Easier") + '</span><span class="factor-track"><i class="' + x[1] + '" style="width:' + Math.min(100, Math.abs(x[0].value) * 9) + '%"></i></span><strong>' + (x[0].value > 0 ? "+" : "\u2212") + n(Math.abs(x[0].value)) + "</strong></div>"; }).join("") + "</div>" +
      helpKey([["Red bars", "add to the difficulty: a stronger opponent, less rest, playing away, a long trip or altitude."], ["Blue bars", "take away from it. The longer the bar, the bigger the effect."]]) +
      "<h3>Density or difficulty?</h3>" + '<div class="hp-tiles"><div><b>Density</b><p>Only the schedule: rest, home or away, and travel. It does not know the opponent.</p></div><div><b>Difficulty</b><p>The schedule and the opponent: how strong they are and how they are playing.</p></div></div>' +
      '<p class="note">It is not a win probability. The points for each part are set by hand, not learned from results.</p>',
    pics: [function (W) {
      var lo = 20, hi = 80, y = 46;
      function x(v) { return 8 + (W - 16) * (Math.max(lo, Math.min(hi, v)) - lo) / (hi - lo); }
      var b = '<defs><linearGradient id="hp-hard"><stop offset="0" stop-color="#84b0c7"/><stop offset=".5" stop-color="#f3ead9"/><stop offset="1" stop-color="#de806a"/></linearGradient></defs>' +
        hpRect(8, y, W - 16, 16, "fill:url(#hp-hard);stroke:var(--border)", 8) + hpLine(x(50), y - 3, x(50), y + 24, "walk-mid") + hpText(x(50), y + 40, "50, average") + hpText(8, y + 40, "Easier", "", "start") + hpText(W - 8, y + 40, "Harder", "", "end");
      var at = Math.max(56, Math.min(W - 56, x(d.score)));
      return hpSvg(W, 92, "Difficulty " + d.score + " on a scale where 50 is average", b + '<circle cx="' + x(d.score) + '" cy="' + (y + 8) + '" r="11" style="fill:var(--text);stroke:var(--card);stroke-width:3"/>' + hpText(at, 24, d.score + ", " + d.band.toLowerCase(), "hp-mid"));
    }] };
}

/* ----- Player load ----- */
function helpLoad() {
  var rest = [["0 days", 5], ["1 day", 4], ["2", 3.5], ["3", 2], ["4", 1.5], ["5+", 1]];
  return { lead: "How much a player did in one game, given how much rest he had before it. 0 to 100.",
    html: "<h3>The same 36 minutes</h3>" + hpPic(0) + helpKey([["On a back-to-back", "36 minutes score 75."], ["After five days off or more,", "the same 36 minutes score 15."]]) +
      '<h3>How it is worked out</h3><div class="hp-sum"><span><b>36</b>minutes</span><i>\u00d7</i><span><b>5</b>for no rest day</span><i>\u00f7</i><span><b>240</b>the most it can be</span><span class="hp-eq"><i>=</i><span><b>75%</b>load 75</span></span></div>' +
      "<h3>Good to know</h3><ul><li>It counts the player’s own rest days, not the team’s. If he sat out the last game, he had more rest.</li>" +
      "<li>100 means 48 minutes with no rest day.</li><li>Travel and injuries are not in it. It is how much he played, not his injury risk.</li></ul>",
    pics: [function (W) {
      var H = 210, B = 40, T = 24, w = W / rest.length, b = hpLine(0, H - B, W, H - B, "walk-mid");
      rest.forEach(function (r, i) {
        var v = 36 * r[1] / 240 * 100, h = (H - B - T) * v / 75, x = i * w + w * 0.14;
        b += hpRect(x, H - B - h, w * 0.72, h, "fill:" + (i ? "var(--tan)" : "var(--text)"), 3) + hpText(x + w * 0.36, H - B - h - 7, fmt(v, v % 1 ? 1 : 0), "hp-strong") + hpText(x + w * 0.36, H - B + 17, r[0]);
      });
      return hpSvg(W, H, "Load of 36 minutes by rest days: 75, 60, 52.5, 30, 22.5 and 15", b + hpText(W / 2, H - 4, "Rest days before the game") + hpMark(w * 0.5, H - B - 22, 1) + hpMark(w * 5.5, H - B - (H - B - T) * 0.2 - 38, 2));
    }] };
}

/* ----- The chart of one player's minutes ----- */
function helpMinutes() {
  var m = [31, 35, 28, 33, 36, 30, 34, 27, 35, 32, 37, 38, 36, 39], tired = { 3: 1, 7: 1, 12: 1 };
  return { title: "Minutes", lead: "Every bar is one game. It shows if a player is doing more than he usually does.",
    html: '<p class="note">Example</p>' + hpPic(0) + helpKey([["Dark bars", "are the last seven days."], ["The grey band", "is close to his average. A bar above it is more than usual, a bar below it is less."], ["A red dot", "means he also played the day before."]]) +
      "<h3>Last seven days against his usual week</h3>" + hpPic(1) + "<p>His usual week is the four weeks before that, divided by four. A longer dark bar means he is playing more than he is used to.</p>" +
      '<p class="note">A player who is out shows no minutes in the last seven days. This is how much he played, not his injury risk.</p>',
    pics: [function (W) {
      var H = 200, L = 30, T = 22, B = 10, w = (W - L) / m.length, b = "";
      function y(v) { return H - B - (H - B - T) * v / 48; }
      [0, 24, 48].forEach(function (v) { b += hpLine(L, y(v), W, y(v), "hp-grid") + hpText(L - 7, y(v) + 4, String(v), "", "end"); });
      b += hpRect(L, y(35.5), W - L, y(32) - y(35.5), "fill:#d9d6cc;opacity:.75");
      m.forEach(function (v, i) { b += hpRect(L + i * w + 2, y(v), w - 4, y(0) - y(v), "fill:" + (i > 9 ? "var(--text)" : "var(--tan)"), 2) + (tired[i] ? '<circle cx="' + (L + (i + 0.5) * w) + '" cy="' + (y(v) - 8) + '" r="4" style="fill:var(--red)"/>' : ""); });
      return hpSvg(W, H, "Minutes in 14 games, the last four in the last seven days", b + hpMark(L + 11.5 * w, y(14), 1) + hpMark(L + 13, y(33.5), 2) + hpMark(L + 7.5 * w, y(27) - 27, 3));
    }, function (W) {
      var L = W < 420 ? 112 : 130, f = W - L - 62;
      return hpSvg(W, 62, "Last seven days 150 minutes, usual week 129", hpText(0, 19, "Last seven days", "hp-strong", "start") + hpRect(L, 4, f, 20, "fill:var(--text)", 4) + hpText(W, 19, "150 min", "hp-strong", "end") +
        hpText(0, 51, "Usual week", "hp-strong", "start") + hpRect(L, 36, f * 129 / 150, 20, "fill:var(--tan)", 4) + hpText(W, 51, "129 min", "hp-strong", "end"));
    }] };
}

/* ----- The season chart ----- */
function helpSeason(c) {
  var rows = c.g ? teamRows().slice().sort(function (a, b) { return a._ms - b._ms; }) : [], n = state.rolling || 7, i = c.g ? rows.indexOf(c.g) : -1;
  /* sixteen games with the hardest one near the middle, so there is something to see */
  var hard = rows.reduce(function (a, r, j) { return j >= n + 6 && j < rows.length - 7 && (a < 0 || r.index > rows[a].index) ? j : a; }, -1);
  if (hard < 0) hard = Math.max(0, i);
  var from = Math.max(0, Math.min(rows.length - 16, hard - 8)), cut = rows.slice(from, from + 16);
  function mean(j) { if (j < n - 1) return null; var s = 0; for (var k = 0; k < n; k++) s += rows[j - k].index; return s / n; }
  return { title: "How the season builds", lead: "Every bar is one game. High red bars are hard nights on the schedule, low blue bars are easy ones.",
    html: '<p class="note">Sixteen games of ' + esc(c.us || "a team") + ", " + (cut.length ? fmtDate(cut[0].game_date_local) + " to " + fmtDate(cut[cut.length - 1].game_date_local) : "") + "</p>" + hpPic(0) +
      helpKey([["The height and the colour", "are the density of that game, 0 to 100. A typical game is about 38. Games of " + HOT + " or more show their number."], ["The black line", "is the average of the last " + n + " games. When it climbs, the schedule is getting harder."],
        ["A black square", "means the team also played the day before."]]) +
      '<p class="note">It is only the schedule. It does not know who the opponent is or how tired a player feels.</p>',
    extra: ["How density works", function () { openDensityHelp(); }],
    pics: [function (W) {
      var H = 236, L = 32, T = 26, B = 30, w = (W - L) / cut.length, b = "";
      function y(v) { return H - B - (H - B - T) * v / 100; }
      [0, 50, 100].forEach(function (v) { b += hpLine(L, y(v), W, y(v), "hp-grid") + hpText(L - 7, y(v) + 4, String(v), "", "end"); });
      var line = [], tired = -1;
      cut.forEach(function (r, j) {
        b += hpRect(L + j * w + 2, y(r.index), w - 4, y(0) - y(r.index), "fill:" + tileColor(r.index), 2);
        if (r.index >= HOT) b += hpText(L + (j + 0.5) * w, y(r.index) - 6, String(r.index), "hp-strong");
        if (isTired(r.profile)) { if (tired < 0) tired = j; b += hpRect(L + (j + 0.5) * w - 4, H - B + 7, 8, 8, "fill:var(--text)"); }
        var m = mean(from + j); if (m != null) line.push([L + (j + 0.5) * w, y(m)]);
      });
      b += '<path d="M' + line.map(function (q) { return q[0].toFixed(1) + " " + q[1].toFixed(1); }).join("L") + '" class="hp-avg"/>';
      var h = hard - from, top = cut[h].index, two = line[line.length - 3] || line[0];
      b += hpMark(L + (h + 0.5) * w, y(top / 2), 1) + (two ? hpMark(two[0], two[1] - 22, 2) : "");
      /* the number goes next to a square that has room on its right */
      cut.forEach(function (r, j) { if (isTired(r.profile) && j < cut.length - 2) tired = j; });
      if (tired >= 0) b += hpMark(L + (tired + 0.5) * w + (tired < cut.length - 2 ? 19 : -19), H - B + 11, 3);
      return hpSvg(W, H, "Density of sixteen games with the average of " + n, b);
    }] };
}

/* ----- Pinch points ----- */
function helpPinch() {
  function days(s) { return '<span class="hp-days">' + s.split("").map(function (d) { return '<i class="' + (d === "x" ? "on" : "") + '"></i>'; }).join("") + "</span>"; }
  var t = [[days("xx"), "Back-to-back", "A game the day after a game."], [days("xx.x"), "Third game in four days", "It can also be a back-to-back."], [days("x.xx.x"), "Fourth game in six days", ""],
    ["<strong>2+ days</strong>", "Less rest than them", "The opponent had at least two more rest days."], ["<strong>2,500 km</strong>", "A long trip in", "This far or more."],
    ["<strong>2+ hours</strong>", "Time zones east", "The clock jumps forward, so nights get shorter."], ["<strong>1,500 m</strong>", "Altitude", "Away at this height or higher. In practice, Denver."],
    ["<strong>02:00</strong>", "A late night", "The earliest sleep is 02:00 or later, after the flight."]];
  return { lead: "A game where the schedule makes things harder in at least one of these eight ways.",
    html: '<div class="hp-tiles hp-pinch">' + t.map(function (x) { return '<div><div class="hp-top">' + x[0] + "</div><b>" + x[1] + "</b>" + (x[2] ? "<p>" + x[2] + "</p>" : "") + "</div>"; }).join("") + "</div>" +
      '<p class="hp-legend"><span><i style="background:var(--text)"></i>Game</span><span><i style="background:var(--line);border:1px solid var(--tan)"></i>Day off</span></p>' +
      '<p class="note">One game can have several of these. They describe the schedule, not how a player feels.</p>' };
}

/* ----- Injury report ----- */
function helpReport() {
  function row(fill, name, text) {
    return '<div class="hp-status"><svg width="34" height="34" viewBox="0 0 34 34" aria-hidden="true"><circle cx="17" cy="17" r="15" style="fill:var(--card);stroke:var(--red);stroke-width:2"/>' +
      (fill === 1 ? '<circle cx="17" cy="17" r="15" style="fill:var(--red)"/>' : '<path d="M17 2A15 15 0 0 0 17 32Z" style="fill:var(--red)"/>') + "</svg><p><b>" + name + "</b> " + text + "</p></div>";
  }
  return { lead: "The NBA’s official list of who may miss a game. Teams can change it until tip-off.",
    html: "<h3>Which version the app uses</h3>" + hpPic(0) + "<p>Before the game you see the newest list. After it, the app keeps the last one before tip-off, because that one says who really played.</p>" +
      "<h3>What each word means</h3>" + row(1, "Out.", "He does not play.") + row(1, "Doubtful.", "He probably does not play. Difficulty counts him as a missing player.") + row(0, "Questionable.", "It could go either way. Difficulty counts him as half a player.") +
      '<p class="note">Win chance counts only players who are Out. Until a team sends its list for a game, the app shows the one of its last game and says so.</p>',
    pics: [function (W) {
      var y = 52, L = 14, R = W - 14, tip = L + (R - L) * 0.82, b = hpLine(L, y, R, y, "walk-mid");
      [0.06, 0.3, 0.54, 0.72].forEach(function (f, i) { var x = L + (R - L) * f, on = i === 3; b += '<circle cx="' + x + '" cy="' + y + '" r="' + (on ? 10 : 7) + '" style="fill:' + (on ? "var(--red)" : "var(--tan)") + '"/>'; if (on) b += hpText(x, y - 22, "The app keeps this one", "hp-strong", W < 420 ? "end" : "middle"); });
      b += hpLine(tip, y - 26, tip, y + 26, "hp-tip") + hpText(tip, y + 44, "Tip-off", "hp-strong") + hpText(L, y + 30, "Earlier versions", "", "start");
      return hpSvg(W, 102, "Several versions of the report; the last one before tip-off is kept", b);
    }] };
}

/* ----- Just back ----- */
function helpBack() {
  /* 28 days: o played, x missed, . no game */
  var s = "o..o.o..oo..o.xx.x.o..o.o.oo".split(""), a = s.indexOf("x"), z = s.lastIndexOf("x"), back = s.indexOf("o", z);
  return { lead: "A regular who missed up to a week with an injury in the last four weeks and is playing again.",
    html: '<p class="note">Example: four weeks of one player</p>' + hpPic(0) + '<p class="hp-legend"><span><i class="round" style="background:var(--text)"></i>Played</span><span><i class="round" style="background:var(--card);border:2px solid var(--red)"></i>Missed, injured</span><span><i class="round" style="background:var(--line)"></i>No game</span></p>' +
      helpKey([["He misses games with an injury,", "for a week or less."], ["He plays again.", "From here the app lists him as just back, until four weeks have gone by."]]) +
      "<h3>Who counts</h3><ul><li>Players who usually play 15 minutes a game or more.</li><li>Only injuries. Illness, rest and injury management do not count.</li></ul>" +
      "<h3>Why it is here</h3>" + hpPic(1) + "<p>Across the league, players who are just back picked up a longer injury twice as often as the rest. That does not tell you what will happen to any one player.</p>",
    pics: [function (W) {
      var w = W / 14, r = Math.min(9, w / 2 - 2), b = "";
      function p(i) { return [(i % 14 + 0.5) * w, 40 + Math.floor(i / 14) * 62]; }
      s.forEach(function (d, i) { var q = p(i); b += '<circle cx="' + q[0] + '" cy="' + q[1] + '" r="' + (d === "." ? 4 : r) + '" style="' + (d === "o" ? "fill:var(--text)" : d === "x" ? "fill:var(--card);stroke:var(--red);stroke-width:2.5" : "fill:var(--tan);opacity:.6") + '"/>'; });
      b += hpMark(p(a)[0], p(a)[1] - 26, 1) + hpMark(p(back)[0], p(back)[1] - 26, 2) + hpText(p(27)[0] + r, p(27)[1] + 28, "Today", "hp-strong", "end");
      return hpSvg(W, 136, "A player misses three games in four days, then plays again", b);
    }, function (W) {
      var L = W < 420 ? 82 : 110, f = W - L - 46;
      return hpSvg(W, 84, "A longer injury in 3 of 100 games against 1.5", hpText(0, 21, "Just back", "hp-strong", "start") + hpRect(L, 5, f, 22, "fill:var(--red)", 4) + hpText(W, 21, "3", "hp-strong", "end") +
        hpText(0, 53, "The rest", "hp-strong", "start") + hpRect(L, 37, f / 2, 22, "fill:var(--tan)", 4) + hpText(W, 53, "1.5", "hp-strong", "end") + hpText(0, 80, "Longer injuries for every 100 games", "", "start"));
    }] };
}
/* What tired and fresh mean, opened by a tag. r: the game it belongs to,
   seen from one team. Without one, the next night with one tired team is
   the example. */
function openTiredHelp(r) {
  if (!state.computed) return openGlossary("Tired and fresh");
  var example = !r;
  if (!r) {
    var mine = teamRows().filter(nightOf);
    r = mine.filter(function (x) { return x.outcome == null; })[0] || mine[mine.length - 1] || helpGame();
  }
  var o = oppRow(r), home = r.is_home ? r : o, away = r.is_home ? o : r;
  var done = r.outcome != null, night = nightOf(r), hit = night === "fresh" ? o : r, name = esc(shortName(hit.team));
  var said = night ? "Only " + name + (done ? " was" : " is") + " tired. That usually costs a team about " +
      fmt(nightCost(hit.profile), 1) + " points."
    : "Both teams " + (done ? "were " : "are ") + (isTired(r.profile) ? "tired, so it evens out." : "fresh, so neither has an edge.");
  /* line: a dot with its range on a line of 0 to 4 points */
  var line = function (text, e, on) {
    return '<div class="' + (on ? "tf-this" : "") + '"><span>' + text + '</span><span class="tf-range" aria-hidden="true"><i style="left:' +
      e[2] * 25 + "%;width:" + (e[3] - e[2]) * 25 + '%"></i><u style="left:' + e[1] * 25 + '%"></u></span><strong>' + fmt(e[1], 1) +
      '</strong><small class="sr-only">points, between ' + e[2] + " and " + e[3] + "</small></div>"; };
  var cost = function (text, e, profile) { return line(text, e, night && hit.profile === profile); };
  var axis = '<div class="tf-axis" aria-hidden="true"><span></span><span><em>0</em><em>1</em><em>2</em><em>3</em><em>4</em></span></div></div>';
  /* the grid: who is tired by how good the teams are, this game marked */
  var kind = night ? hit.profile : "3IN4-B2B", who = !night ? null : hit.is_home ? "home" : "away";
  var gaps = [[-8, "Visitors much better"], [-4, "Visitors better"], [0, "Even teams"], [4, "Home better"], [8, "Home much better"]];
  var gap = (home.eloBefore - away.eloBefore) * TIRED_FIT.perElo;
  var near = gaps.reduce(function (a, b) { return Math.abs(b[0] - gap) < Math.abs(a[0] - gap) ? b : a; })[0];
  var grid = '<div class="table-wrap"><table class="tf-grid"><thead><tr><td></td>' + gaps.map(function (c) { return "<th scope=col>" + c[1] + "</th>"; }).join("") +
    "</tr></thead><tbody>" + [["Only the visitors are tired", "away"], ["Both tired or both fresh", null], ["Only the home team is tired", "home"]].map(function (w) {
      return "<tr><th scope=row>" + w[0] + "</th>" + gaps.map(function (c) {
        var v = Math.round(chanceBy(c[0], w[1], kind)), on = w[1] === who && c[0] === near;
        return '<td class="' + (on ? "tf-here" : "") + '" style="background:rgba(94,72,38,' + (0.05 + 0.5 * Math.max(0, v - 25) / 60).toFixed(2) + ')">' + v + "%" +
          (on ? '<span class="sr-only">, ' + (example ? "the example" : "this game") + "</span>" : "") + "</td>"; }).join("") + "</tr>"; }).join("") +
    "</tbody></table></div>";
  openModal('<div class="help"><h2 class="modal-title">Tired and fresh</h2>' +
    '<p class="tf-game">' + (example ? "Example: " : "") + esc(shortName(away.team)) + " at " + esc(shortName(home.team)) + ", " + fmtDate(r.game_date_local) + "</p>" +
    '<div class="tf-pic">' + tfDaysHtml(r) + tfDaysHtml(o) + "</div>" +
    '<p class="tf-said">' + said + "</p>" +
    '<dl class="tf-terms"><div><dt><span class="tf-pill tf-tired">Tired</span></dt><dd>They played the day before, so this is the second night of a back-to-back.</dd></div>' +
    '<div><dt><span class="tf-pill tf-fresh">Fresh</span></dt><dd>They had at least one day off before this game.</dd></div></dl>' +
    "<h3>What it usually costs, in points</h3>" +
    '<div class="tf-chart">' + cost("Back-to-back and third game in four days", EVIDENCE[0], "3IN4-B2B") + cost("Any other back-to-back", EVIDENCE[1], "B2B") + axis +
    '<p class="note">The dot is our best estimate. The real number is probably somewhere on the bar.</p>' +
    "<h3>What they do worse</h3>" +
    "<p>They shoot a little worse and the other team shoots a little better. In points per 100 possessions:</p>" +
    '<div class="tf-chart">' + TIRED_BOX.map(function (e) { return line(e[0], e, false); }).join("") + axis +
    '<p class="note">Turnovers, free throws and how many threes they take stay the same.</p>' +
    "<h3>How often the home team wins</h3>" +
    "<p>It depends on how good both teams are. Being tired moves it by about seven points between even teams" + (kind === "B2B" ? ", or five on this kind of back-to-back" : "") + ".</p>" + grid +
    '<p class="note">' + (example ? "The example" : "This game") + " is the marked box. Better is about 4 points a game, much better about 8. " +
    "The table knows nothing else about a game: not who is out, for example. All of this comes from about 9,700 regular-season games since October 2018. " +
    "The points also take home court and the strength of both teams into account.</p>" +
    "<h3>This doesn’t mean:</h3>" +
    "<ul><li>The players feel tired. We only look at the calendar.</li>" +
    "<li>More days off is always better. Two or three days gave no clear extra over one.</li>" +
    "<li>The fresh team will win. These are averages over thousands of games.</li></ul></div>", "Tired and fresh");
  $("modal").scrollTop = 0;
}
/* The game used as the example: the one on screen in Game, otherwise the
   team's next game, otherwise its last. */
function helpGame() {
  if (state.view === "game" && selectedGame()) return selectedGame();
  var rows = teamRows(), today = todayIso();
  return rows.filter(function (r) { return r.game_date_local >= today && r.score_for == null; })[0] ||
    rows[rows.length - 1];
}
function evidenceHtml() {
  var pos = function (v) { return ((v + 1) / 5 * 100).toFixed(1); };
  return '<div class="evidence" role="list">' + EVIDENCE.map(function (e) {
    var clear = e[2] > 0;
    return '<div class="ev-row" role="listitem"><span>' + esc(e[0]) + "</span>" +
      '<span class="ev-track" aria-hidden="true"><b style="left:' + pos(0) + '%"></b>' +
      '<i class="' + (clear ? "clear" : "") + '" style="left:' + pos(e[2]) + "%;width:" +
      (pos(e[3]) - pos(e[2])).toFixed(1) + '%"></i><u class="' + (clear ? "clear" : "") +
      '" style="left:' + pos(e[1]) + '%"></u></span>' +
      "<strong>" + fmt(e[1], 1).replace("-", "\u2212") + '</strong><small class="sr-only">points, between ' +
      e[2] + " and " + e[3] + (clear ? ", clear" : ", not certain") + "</small></div>";
  }).join("") + "</div>";
}
/* The three parts of one game's density on a bar from 0 to 100. */
function partsHtml(part, total) {
  var list = [["Rest", part.rest, "#de806a"], ["Venue", part.venue, "#e9b9a6"], ["Trip", part.trip, "#cbbfa9"]];
  if (list.some(function (x) { return x[1] < 0; })) return "";
  return '<div class="dparts" role="img" aria-label="Density ' + total + ': ' + list.map(function (x) { return x[0] + " " + x[1]; }).join(", ") + '">' +
    list.map(function (x) { return x[1] ? '<i style="width:' + x[1] + "%;background:" + x[2] + '">' + (x[1] > 5 ? x[1] : "") + "</i>" : ""; }).join("") + "</div>" +
    '<p class="hp-legend">' + list.map(function (x) { return '<span><i style="background:' + x[2] + '"></i>' + x[0] + " " + x[1] + "</span>"; }).join("") + "<span><b>Density " + total + "</b></span></p>";
}
function openDensityHelp() {
  if (!state.computed) return openGlossary("Density");
  var all = state.computed.rows, g = helpGame(), spread = densitySpread(all);
  var part = densityParts(g, all), preset = presetNameFor(state.weights);
  var trip = !g.travelled ? "No trip"
    : (g.travel_distance_km ? fmtInt(g.travel_distance_km) + " km" : "Trip") +
      (g.shift ? ", " + Math.abs(g.shift) + " time zone" + (Math.abs(g.shift) > 1 ? "s" : "") +
        (g.shift > 0 ? " east" : " west") : ", same time zone");
  var line = function (name, what, v) {
    return "<tr><th scope=row>" + name + "</th><td>" + esc(what) + "</td><td><strong>" +
      (v > 0 ? "+" : v < 0 ? "\u2212" : "") + Math.abs(v) + "</strong></td></tr>"; };
  var stops = [0, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100].map(function (v) {
    return tileColor(v) + " " + v + "%"; }).join(",");
  var mark = function (v, label, below) {
    return '<span class="dscale-mark' + (below ? " below" : "") + (v > 80 ? " end" : v < 20 ? " start" : "") +
      '" style="left:' + v + '%"><b>' + v + "</b> " + label + "</span>"; };
  var usual = exampleScores(state.weights, state.currentRawMin, state.currentRawMax)
    .sort(function (a, b) { return a.score - b.score; });
  openModal('<div class="help"><h2 class="modal-title">How density works</h2>' +
    '<p class="lead">Density says how tight the schedule is for one team in one game. ' +
    "0 is the easiest spot of the season, 100 the hardest. It counts rest, playing away and travel. " +
    "It does not know the opponent: that is what Difficulty adds.</p>" +
    (preset === "Default" ? "" : '<p class="help-flag">You are using ' +
      (preset ? "the " + preset + " weights" : "your own weights") +
      ". The example and the scale below follow them.</p>") +
    "<h3>Example: " + esc(shortName(g.team)) + " " + esc(fixtureLabel(g)) + ", " + fmtDate(g.game_date_local) + "</h3>" +
    partsHtml(part, g.index) +
    '<table class="help-table"><tbody>' +
    line("Rest", restLabel(g), part.rest) +
    line("Venue", g.is_home ? "Home" : g.is_neutral_site ? "Neutral site" : "Away", part.venue) +
    line("Trip", trip, part.trip) + "</tbody></table>" +
    '<p class="note">Points above the easiest game of the season.</p>' +
    "<h3>What a score means</h3>" +
    '<div class="dscale"><div class="dscale-bar" style="background:linear-gradient(90deg,' + stops + ')"></div>' +
    mark(spread.mid, "typical game") + mark(g.index, "this example", true) + "</div>" +
    "<p>Half of all games score between " + spread.low + " and " + spread.high + "." +
    (spread.oneIn ? " About one game in " + spread.oneIn + " reaches " + HOT + "; the season chart writes the number above those bars." : "") + "</p>" +
    "<h3>Usual games</h3>" + usual.map(function (x) {
      return '<div class="usual-row"><span>' + esc(x.label) + '</span><span><i style="width:' + x.score + "%;background:" + tileColor(x.score) + '"></i></span><strong>' + x.score + "</strong></div>"; }).join("") +
    "<h3>Where the default weights come from</h3>" +
    "<p>From results. We compared 9,754 regular-season games from 2018-19 to December 2026, allowing for home court and for how strong both teams were. " +
    "This is how many points on the scoreboard each situation cost, against a game after one rest day without a trip:</p>" +
    evidenceHtml() +
    '<p class="note">The dot is the best estimate, the line is the range it can plausibly be in. ' +
    "Red: the cost is clear. Grey: the line crosses zero, so it may be nothing.</p>" +
    "<p>So back-to-backs count most, a trip east counts more than a trip west, and distance counts little. " +
    "Travel keeps a small weight, because a hard trip can tire a team without changing the score of the game. " +
    "In Weights you can change how much each part counts.</p>" +
    "<h3>What density cannot tell you</h3>" +
    "<ul><li>Who will win. That is Win chance, which does not use density.</li>" +
    "<li>How tired a player is, or his injury risk.</li>" +
    "<li>What happens on one night. These are averages over thousands of games.</li></ul>" +
    '<div class="help-actions"><button type="button" class="btn" id="help-weights">Open Weights</button></div></div>',
    "How density works");
  $("modal").scrollTop = 0;
  $("help-weights").addEventListener("click", function () { closeModal(); openWeights(true); });
}
function openAbout() {
  openModal('<h2 class="modal-title">About this app</h2>' +
    "<p>NBA Schedule Density looks at how hard each team's schedule is: rest days, " +
    "back-to-backs, three games in four days, travel, time-zone changes, and how those " +
    "stack up against the opponent. Player load sits alongside as a fact: minutes " +
    "in a game, weighted by the player's own rest days before it (see Glossary). " +
    "Injury listings are shown as reported. " + (WIN_LIVE ? "Win chance comes from a separate model, explained under League, " +
    "Model. There is no injury-risk score.</p>"
      : "There is no injury-risk score and no win probability.</p>") +
    '<p><button type="button" class="link-btn inline" id="about-density">How density works</button></p>' +
    '<p>Schedule, travel and injury data come from <a href="https://github.com/josedv82/airball" ' +
    'target="_blank" rel="noopener">airball</a>, served by ' +
    '<a href="https://github.com/josedv82/airball_api" target="_blank" rel="noopener">airball_api</a>. ' +
    "Density profiles come from each team's own " +
    "game dates; a season opener counts as 3+ rest days. The NBA Cup final and " +
    "play-in games are left out of the 82-game totals and rankings, but rest, " +
    "travel and density count them, because the teams still played them.</p>" +
    "<p>This app is part of a small suite Jose Fernandez builds in public:</p>" +
    "<ul>" +
    '<li><a href="https://github.com/josedv82/airball" target="_blank" rel="noopener">airball</a> — the R package that works out schedule, rest and travel.</li>' +
    '<li><a href="https://github.com/josedv82/airball_api" target="_blank" rel="noopener">airball_api</a> — the API that serves that data to this app.</li>' +
    '<li><a href="https://github.com/josedv82/NBA-Game-Density-App" target="_blank" rel="noopener">NBA Schedule Density</a> — this app.</li>' +
    '<li><a href="https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier" target="_blank" rel="noopener">NBA Schedule XGBoost Classifier</a> — the win-chance model behind the Game card and League, Model.</li>' +
    '<li><a href="https://josedv82.github.io/nba_schedule_meta_display/" target="_blank" rel="noopener">Schedule Density for Meta Ray-Ban Display</a> — the glasses version (<a href="https://github.com/josedv82/nba_schedule_meta_display" target="_blank" rel="noopener">code</a>).</li>' +
    '<li><a href="https://airball-mcp.vercel.app/" target="_blank" rel="noopener">airball-mcp</a> — ask Claude or another AI questions about the NBA schedule and get answers from the same numbers as this app (<a href="https://github.com/josedv82/airball-mcp" target="_blank" rel="noopener">code</a>).</li>' +
    "</ul>" +
    '<p><a href="https://x.com/the_hidden_game" target="_blank" rel="noopener">Jose Fernandez on X</a></p>',
    "About");
  $("about-density").addEventListener("click", openDensityHelp);
}

/* ----- header ----- */
function renderHeader() {
  document.querySelectorAll("[data-nav]").forEach(function (b) {
    var active = b.getAttribute("data-nav") === state.view;
    b.classList.toggle("active", active);
    if (active) b.setAttribute("aria-current", "page");
    else b.removeAttribute("aria-current");
  });
  var teamSel = $("team-filter");
  if (teamSel) {
    teamSel.value = state.team;
    teamSel.style.display = state.view === "league" ? "none" : "";
  }
  renderMade();
  var seasonSel = $("season-filter");
  if (seasonSel) seasonSel.value = state.season;
  var wb = $("watching-btn");
  if (wb) wb.textContent = "Watching " + watchlist.length;
  var weightsBtn = $("weights-btn");
  if (weightsBtn) {
    weightsBtn.textContent = "Weights: " + weightsLabel();
    weightsBtn.classList.toggle("weights-custom", weightsCustom());
    /* On a phone the button lives under More, which then gets the red edge. */
    $("more-btn").classList.toggle("weights-custom", weightsCustom() && window.innerWidth < 700);
  }
}
function closeHeaderPanel() {
  var p = $("header-panel");
  p.classList.add("hidden"); p.innerHTML = "";
  $("watching-btn").setAttribute("aria-expanded", "false");
  $("more-btn").setAttribute("aria-expanded", "false");
}
function flagLabel(f) {
  var bits = [];
  if (f.profile === "B2B") bits.push("Back-to-back");
  else if (f.profile === "3IN4-B2B") bits.push("Back-to-back, 3 in 4");
  else if (f.profile === "3IN4") bits.push("3 in 4");
  if (f.restDiff != null && f.restDiff <= -2)
    bits.push(Math.abs(f.restDiff) + " days less rest");
  return bits.join(", ") || PROFILE_LABEL[f.profile] || f.profile;
}
function openWatching() {
  var p = $("header-panel");
  if (!p.classList.contains("hidden") && p.dataset.kind === "watching") {
    closeHeaderPanel(); return;
  }
  p.dataset.kind = "watching";
  $("watching-btn").setAttribute("aria-expanded", "true");
  $("more-btn").setAttribute("aria-expanded", "false");
  var today = parseDate(todayIso());
  var h;
  if (!watchlist.length) {
    h = "<h3>Watching</h3><p class=\"muted\">No teams watched yet. Open a game and " +
      "use Watch in its title row. Flagged games are second nights, and games with " +
      "two or more days less rest than the opponent. Saved in this browser only.</p>";
  } else {
    h = watchlist.map(function (tri) {
      var flags = state.computed ? watchFlags(teamRows(tri), today).slice(0, 6) : [];
      return '<div class="watch-team"><h3>' + esc(TEAM_NAME[tri] || tri) +
        ", next flagged games</h3>" +
        '<p class="muted">Second nights, and games where the other team has two or more extra days of rest.</p>' +
        (flags.length ? '<ul class="watch-list">' + flags.map(function (f) {
            var row = teamRows(tri).filter(function (r) {
              return r.game_date_local === f.date; })[0];
            return '<li><button type="button" data-watch-game="' + tri + "|" + f.date + '">' +
              "<span>" + esc(row && !row.is_home ? "at " : "") + esc(shortName(f.opponent)) +
              "<small>" + esc(flagLabel(f)) + "</small></span><span>" + fmtDate(f.date) +
              "</span></button></li>";
          }).join("") + "</ul>"
        : '<p class="muted">No flagged games left this season.</p>') +
        '<button type="button" class="btn btn-ghost btn-wide" data-unwatch="' + tri +
        '">Stop watching ' + esc(shortName(tri)) + "</button></div>";
    }).join("");
  }
  p.innerHTML = h;
  p.classList.remove("hidden");
  p.querySelectorAll("[data-unwatch]").forEach(function (b) {
    b.addEventListener("click", function () {
      toggleWatch(b.getAttribute("data-unwatch")); openWatchingForce();
    });
  });
  p.querySelectorAll("[data-watch-game]").forEach(function (b) {
    b.addEventListener("click", function () {
      var parts = b.getAttribute("data-watch-game").split("|");
      state.team = parts[0]; state.date = parts[1];
      closeHeaderPanel(); goTo("game", true);
    });
  });
}
function openWatchingForce() {
  $("header-panel").classList.add("hidden");
  openWatching();
}
function openMore() {
  var p = $("header-panel");
  if (!p.classList.contains("hidden") && p.dataset.kind === "more") {
    closeHeaderPanel(); return;
  }
  p.dataset.kind = "more";
  $("more-btn").setAttribute("aria-expanded", "true");
  $("watching-btn").setAttribute("aria-expanded", "false");
  p.innerHTML =
    '<div class="more-phone"><label for="more-season">Season</label>' +
    '<select id="more-season">' + seasonOptions() + "</select>" +
    '<button type="button" class="more-item" data-more="watching">Watching ' +
    watchlist.length + "</button>" +
    '<button type="button" class="more-item" data-more="weights">Weights: ' +
    weightsLabel() + "</button></div>" +
    '<button type="button" class="more-item" data-more="density">How density works</button>' +
    '<button type="button" class="more-item" data-more="glossary">Glossary</button>' +
    '<button type="button" class="more-item" data-more="about">About</button>' +
    '<a class="more-item" href="https://github.com/josedv82/NBA-Game-Density-App" target="_blank" rel="noopener">Code on GitHub</a>' +
    '<a class="more-item" href="https://x.com/the_hidden_game" target="_blank" rel="noopener">Jose Fernandez on X</a>';
  p.classList.remove("hidden");
  var ms = $("more-season");
  if (ms) ms.addEventListener("change", function () {
    closeHeaderPanel(); changeSeason(+ms.value);
  });
  bindMoreItems(p);
}
function seasonOptions() {
  var h = "";
  for (var y = latestSeason; y >= latestSeason - 4; y--)
    h += '<option value="' + y + '"' + (y === state.season ? " selected" : "") +
      ">" + seasonLabel(y) + "</option>";
  return h;
}
function bindMoreItems(root) {
  root.querySelectorAll("[data-more]").forEach(function (b) {
    b.addEventListener("click", function () {
      var kind = b.getAttribute("data-more");
      closeHeaderPanel();
      if (kind === "glossary") openGlossary();
      else if (kind === "density") openDensityHelp();
      else if (kind === "about") openAbout();
      else if (kind === "watching") openWatchingForce();
      else if (kind === "weights") openWeights(true);
    });
  });
}
function toggleWatch(tri) {
  var i = watchlist.indexOf(tri);
  if (i >= 0) watchlist.splice(i, 1); else watchlist.push(tri);
  saveWatch(); renderHeader();
  if (state.view === "game") renderScreen();
}
function changeSeason(y) {
  state.season = y; state.date = null; state.from = null; state.player = null; state.month = null;
  syncURL(true); loadSeason();
}
function changeTeam(tri) {
  state.team = tri; state.player = null; state.whyTeam = null; state.boxTeam = null;
  saveTeam(tri);
  if (state.computed) {
    var rows = teamRows();
    if (!rows.some(function (r) { return r.game_date_local === state.date; }))
      state.date = defaultGameDate(rows, Date.now());
  }
  syncURL(true); renderHeader(); renderScreen();
  if (state.panel === "weights") renderWeightsPanel();
}
function goTo(view, push) {
  state.view = view;
  closeHeaderPanel();
  syncURL(push !== false);
  renderHeader(); renderScreen();
  window.scrollTo(0, 0);
}
function openGame(tri, date) {
  if (tri) state.team = tri;
  state.date = date; state.whyTeam = null; state.boxTeam = null;
  goTo("game", true);
}

/* ----- map (embedded simplified North America outline) ----- */
function mapSvg(routes, points, labels, height, aria) {
  /* Phone: draw at phone width, like the trend chart, so the 14px
     city labels stay readable instead of shrinking to about 7px. */
  var phone = window.innerWidth < 700;
  var W = phone ? 380 : 760;
  var H = phone ? Math.round((height || 380) * 0.62) : (height || 380);
  var minLon = -130, maxLon = -65, minLat = 21, maxLat = 50;
  var kx = Math.cos(37 * Math.PI / 180);
  var scale = Math.min(W / ((maxLon - minLon) * kx), H / (maxLat - minLat));
  var ox = (W - (maxLon - minLon) * kx * scale) / 2;
  var oy = (H - (maxLat - minLat) * scale) / 2;
  function X(lon) { return ox + (lon - minLon) * kx * scale; }
  function Y(lat) { return oy + (maxLat - lat) * scale; }
  function arc(a, b) {
    var x1 = X(a[1]), y1 = Y(a[0]), x2 = X(b[1]), y2 = Y(b[0]);
    var mx = (x1 + x2) / 2, my = (y1 + y2) / 2 - Math.hypot(x2 - x1, y2 - y1) * 0.12;
    return "M" + x1.toFixed(1) + "," + y1.toFixed(1) + " Q" + mx.toFixed(1) + "," +
      my.toFixed(1) + " " + x2.toFixed(1) + "," + y2.toFixed(1);
  }
  var land = MAP_LAND.split(";").map(function (ring) {
    return "M" + ring.split(" ").map(function (pair) {
      var p = pair.split(",");
      return X(+p[0]).toFixed(1) + "," + Y(+p[1]).toFixed(1);
    }).join("L") + "Z";
  }).join("");
  var h = '<svg class="map" viewBox="0 0 ' + W + " " + H + '" role="img" aria-label="' +
    esc(aria || "Travel map") + '"><path class="map-land" d="' + land + '"/>';
  routes.forEach(function (r) {
    if (r.from[0] == null || r.to[0] == null) return;
    h += '<path class="' + (r.cls || "map-route") + '" d="' + arc(r.from, r.to) + '"/>';
  });
  points.forEach(function (p) {
    if (p[0] == null) return;
    h += '<circle class="map-point' + (p[3] ? " " + p[3] : "") + '" cx="' +
      X(p[1]).toFixed(1) + '" cy="' + Y(p[0]).toFixed(1) + '" r="' + (p[2] || 3) + '"/>';
  });
  var seenLabel = {}, placedLabels = [];
  (labels || []).forEach(function (l) {
    var text = cleanPlace(l.text);
    if (l.lat == null || !text || seenLabel[text]) return;
    /* Nearby labels (Los Angeles / Inglewood) draw over each other:
       keep the first, which is the venue city. */
    if (placedLabels.some(function (q) {
      return Math.abs(q.x - X(l.lon)) < 46 && Math.abs(q.y - Y(l.lat)) < 18;
    })) return;
    seenLabel[text] = 1;
    placedLabels.push({ x: X(l.lon), y: Y(l.lat) });
    /* West-coast labels (San Francisco) sit below the point: above it
       they cover the route arcing east out of the city. */
    var west = X(l.lon) < W * 0.3;
    var lx = Math.max(8, Math.min(
      W - 8 - text.length * 8, X(l.lon) + (west ? -4 : 8)));
    var ly = Math.max(18, Math.min(H - 8, Y(l.lat) + (west ? 22 : -8)));
    h += '<text class="map-label" x="' + lx.toFixed(1) + '" y="' + ly.toFixed(1) +
      '">' + esc(text) + "</text>";
  });
  return h + "</svg>";
}
function routesFor(tri) {
  var routes = [], points = [], seen = {};
  teamRows(tri).forEach(function (r) {
    if (r.prevLat != null && r.venue_lat != null &&
        normCity(r.prevCity) !== normCity(r.venue_city))
      routes.push({ from: [+r.prevLat, +r.prevLon], to: [+r.venue_lat, +r.venue_lon],
        cls: "map-route-grey", date: r.game_date_local });
    if (r.venue_lat != null && cleanPlace(r.venue_city) && !seen[r.venue_city]) {
      seen[r.venue_city] = 1;
      points.push([+r.venue_lat, +r.venue_lon, 3]);
    }
  });
  return { routes: routes, points: points };
}
/* Standalone export: the on-page SVG has no namespace, no size and
   only CSS classes, so as an image it failed to load at all and the
   success toast lied. Embed literal styles, size it, download via a
   blob, and only claim success once the file is on its way. */
function exportSvgPng(svgString, name) {
  if (!svgString) { toast("No chart to export yet"); return; }
  var styles = "<style>" +
    ".chart-grid{stroke:#efe7d9}" +
    ".chart-peak{stroke:#1d2422;stroke-width:1.5;fill:none}.chart-tired{fill:#1d2422}" +
    ".chart-month{fill:rgba(29,36,34,.07)}" +
    ".chart-today{stroke:#56605b;stroke-dasharray:4 3}" +
    ".chart-team{fill:none;stroke:#1d2422;stroke-width:2}" +
    ".chart-opp{fill:none;stroke:#8a7650;stroke-width:2;stroke-dasharray:6 4}" +
    ".chart-hit{fill:transparent}.svg-strong{font-size:13px;font-weight:700;fill:#1d2422;font-family:Inter,system-ui,sans-serif}" +
    ".svg-label{font-size:13px;fill:#56605b;font-family:Inter,system-ui,sans-serif}" +
    "</style>";
  var standalone = svgString.replace(/<svg([^>]*)>/,
    '<svg$1 xmlns="http://www.w3.org/2000/svg" width="760" height="300">' +
    styles);
  var url = URL.createObjectURL(
    new Blob([standalone], { type: "image/svg+xml;charset=utf-8" }));
  var img = new Image();
  img.onload = function () {
    try {
      var c = document.createElement("canvas"); c.width = 1520; c.height = 600;
      var x = c.getContext("2d");
      x.fillStyle = "#fffdf8"; x.fillRect(0, 0, c.width, c.height);
      x.drawImage(img, 0, 0, c.width, c.height);
      var a = document.createElement("a");
      a.download = name; a.href = c.toDataURL("image/png");
      document.body.appendChild(a); a.click(); a.remove();
      toast("Chart exported");
    } catch (e) {
      toast("Chart export failed");
    }
    URL.revokeObjectURL(url);
  };
  img.onerror = function () {
    URL.revokeObjectURL(url);
    toast("Chart export failed");
  };
  img.src = url;
}
var MAP_LAND = "-122.84,49.00 -125.62,50.42 -127.44,50.83 -127.99,51.72 -127.85,52.33 -129.13,52.76 -129.31,53.56 -130.51,54.29 -130.54,54.80 -129.98,55.28 -130.01,55.92 -131.71,56.55 -133.36,58.41 -134.94,59.27 -135.48,59.79 -136.48,59.46 -137.45,58.91 -139.04,60.00 -140.01,60.28 -141.00,60.31 -140.99,69.71 -139.12,69.47 -137.55,68.99 -136.50,68.90 -135.63,69.32 -134.41,69.63 -132.93,69.51 -131.43,69.94 -129.79,70.19 -129.11,69.78 -128.36,70.01 -128.14,70.48 -127.45,70.38 -125.76,69.48 -124.42,70.16 -124.29,69.40 -123.06,69.56 -122.68,69.86 -121.47,69.80 -119.94,69.38 -117.60,69.01 -116.23,68.84 -115.25,68.91 -113.90,68.40 -115.30,67.90 -113.50,67.69 -110.80,67.81 -109.95,67.98 -108.88,67.38 -107.79,67.89 -108.81,68.31 -108.17,68.65 -106.15,68.80 -105.34,68.56 -104.34,68.02 -103.22,68.10 -101.45,67.65 -99.90,67.81 -98.44,67.78 -98.56,68.40 -97.67,68.58 -96.12,68.24 -96.13,67.29 -95.49,68.09 -94.69,68.06 -94.23,69.07 -95.30,69.69 -96.47,70.09 -96.39,71.19 -95.21,71.92 -93.89,71.76 -92.88,71.32 -91.52,70.19 -92.41,69.70 -90.55,69.50 -90.55,68.47 -89.22,69.26 -88.02,68.62 -88.32,67.87 -87.35,67.20 -86.31,67.92 -85.58,68.78 -85.52,69.88 -82.62,69.66 -81.28,69.16 -81.22,68.67 -81.96,68.13 -81.26,67.60 -81.39,67.11 -83.34,66.41 -84.74,66.26 -85.77,66.56 -86.07,66.06 -87.03,65.21 -87.32,64.78 -88.48,64.10 -89.91,64.03 -90.70,63.61 -90.77,62.96 -91.93,62.84 -93.16,62.02 -94.24,60.90 -94.63,60.11 -94.68,58.95 -93.22,58.78 -92.30,57.09 -90.90,57.28 -89.04,56.85 -88.04,56.47 -87.32,56.00 -86.07,55.72 -85.01,55.30 -82.27,55.15 -82.44,54.28 -82.13,53.28 -81.40,52.16 -79.91,51.21 -79.14,51.53 -78.60,52.56 -79.12,54.14 -79.83,54.67 -78.23,55.14 -77.10,55.84 -76.54,56.53 -76.62,57.20 -77.30,58.05 -78.52,58.80 -77.34,59.85 -77.77,60.76 -78.11,62.32 -77.41,62.55 -74.67,62.18 -73.84,62.44 -71.68,61.53 -71.37,61.14 -69.59,61.06 -69.62,60.22 -69.29,58.96 -68.37,58.80 -67.65,58.21 -66.20,58.77 -65.25,59.87 -64.58,60.34 -61.40,56.97 -61.80,56.34 -60.47,55.78 -59.57,55.20 -57.98,54.95 -57.33,54.63 -56.94,53.78 -56.16,53.65 -55.76,53.27 -55.68,52.15 -57.13,51.42 -58.77,51.06 -60.03,50.24 -61.72,50.08 -63.86,50.29 -66.40,50.23 -67.24,49.51 -68.51,49.07 -71.10,46.82 -70.26,46.99 -68.65,48.30 -66.55,49.13 -65.06,49.23 -64.17,48.74 -65.12,48.07 -64.47,46.24 -63.17,45.74 -61.52,45.88 -60.52,47.01 -60.45,46.28 -59.80,45.92 -61.04,45.27 -63.25,44.67 -64.25,44.27 -65.36,43.55 -66.12,43.62 -66.16,44.47 -64.43,45.29 -67.14,45.14 -67.79,45.70 -67.79,47.07 -68.23,47.35 -68.91,47.19 -69.24,47.45 -70.00,46.69 -70.31,45.91 -70.66,45.46 -71.41,45.26 -71.51,45.01 -74.87,45.00 -75.32,44.82 -76.50,44.02 -76.82,43.63 -78.72,43.63 -79.17,43.47 -79.01,43.27 -78.94,42.86 -80.25,42.37 -81.28,42.21 -82.44,41.68 -82.69,41.68 -83.03,41.83 -83.12,42.08 -82.43,42.98 -82.14,43.57 -82.55,45.35 -83.59,45.82 -83.47,45.99 -83.62,46.12 -83.89,46.12 -84.09,46.28 -84.14,46.51 -84.34,46.41 -84.60,46.44 -84.54,46.54 -84.78,46.64 -84.88,46.90 -88.38,48.30 -89.27,48.02 -90.83,48.27 -91.64,48.14 -92.61,48.45 -94.33,48.67 -94.64,48.84 -94.82,49.39 -95.16,49.38 -95.16,49.00 -120.00,49.00;-55.60,51.32 -56.80,49.81 -56.14,50.15 -55.47,49.94 -55.82,49.59 -54.94,49.31 -54.47,49.56 -53.48,49.25 -53.79,48.52 -53.09,48.69 -52.65,47.54 -53.07,46.66 -53.52,46.62 -54.18,46.81 -53.96,47.63 -54.24,47.75 -55.40,46.88 -56.00,46.92 -55.29,47.39 -56.25,47.63 -59.27,47.60 -59.42,47.90 -58.80,48.25 -59.23,48.52 -58.39,49.13 -57.36,50.72 -56.74,51.29 -55.87,51.63 -55.41,51.59;-123.51,48.51 -124.01,48.37 -125.66,48.83 -125.95,49.18 -126.85,49.53 -127.03,49.81 -128.06,49.99 -128.44,50.54 -128.36,50.77 -125.76,50.30 -124.92,49.48 -123.92,49.06;-64.52,49.87 -64.17,49.96 -62.86,49.71 -61.84,49.29 -61.81,49.11 -62.29,49.09 -63.59,49.40;-64.01,47.04 -63.66,46.55 -62.94,46.42 -62.01,46.44 -62.50,46.03 -62.87,45.97 -64.14,46.39 -64.39,46.73;-122.84,49.00 -95.16,49.00 -95.16,49.38 -94.82,49.39 -94.64,48.84 -94.33,48.67 -92.61,48.45 -91.64,48.14 -90.83,48.27 -89.27,48.02 -88.38,48.30 -84.88,46.90 -84.78,46.64 -84.54,46.54 -84.60,46.44 -84.34,46.41 -84.14,46.51 -84.09,46.28 -83.89,46.12 -83.62,46.12 -83.47,45.99 -83.59,45.82 -82.55,45.35 -82.14,43.57 -82.43,42.98 -83.12,42.08 -83.03,41.83 -82.69,41.68 -82.44,41.68 -81.28,42.21 -80.25,42.37 -78.94,42.86 -79.01,43.27 -79.17,43.47 -78.72,43.63 -76.82,43.63 -76.50,44.02 -75.32,44.82 -74.87,45.00 -71.51,45.01 -71.41,45.26 -70.66,45.46 -70.31,45.91 -70.00,46.69 -69.24,47.45 -68.91,47.19 -68.23,47.35 -67.79,47.07 -67.79,45.70 -67.14,45.14 -66.96,44.81 -68.03,44.33 -70.12,43.68 -70.81,42.87 -70.83,42.34 -70.50,41.80 -70.08,41.78 -70.19,42.15 -69.88,41.92 -69.97,41.64 -72.88,41.22 -73.71,40.93 -72.24,41.12 -71.94,40.93 -73.34,40.63 -73.98,40.63 -73.95,40.75 -74.26,40.47 -73.96,40.43 -74.18,39.71 -74.91,38.94 -74.98,39.20 -75.53,39.50 -75.32,38.96 -75.07,38.78 -75.06,38.40 -75.94,37.22 -76.03,37.26 -75.72,37.94 -76.23,38.32 -76.35,39.15 -76.54,38.72 -76.33,38.08 -76.99,38.24 -76.30,37.92 -76.26,36.97 -75.97,36.90 -75.73,35.55 -76.36,34.81 -77.40,34.51 -78.05,33.93 -78.55,33.86 -79.06,33.49 -79.20,33.16 -80.30,32.51 -80.86,32.03 -81.34,31.44 -81.49,30.73 -81.31,30.04 -80.98,29.18 -80.54,28.47 -80.53,28.04 -80.06,26.88 -80.13,25.82 -80.38,25.21 -80.68,25.08 -81.17,25.20 -81.33,25.64 -81.71,25.87 -82.71,27.50 -82.86,27.89 -82.65,28.55 -82.93,29.10 -83.71,29.94 -84.10,30.09 -85.11,29.64 -85.29,29.69 -85.77,30.15 -86.40,30.40 -87.53,30.27 -88.42,30.38 -89.18,30.32 -89.59,30.16 -89.41,29.89 -89.43,29.49 -89.22,29.29 -89.41,29.16 -89.78,29.31 -90.15,29.12 -90.88,29.15 -91.63,29.68 -92.50,29.55 -93.23,29.78 -94.69,29.48 -95.60,28.74 -96.59,28.31 -97.14,27.83 -97.37,27.38 -97.38,26.69 -97.33,26.21 -97.14,25.87 -97.53,25.84 -99.02,26.37 -99.30,26.84 -99.52,27.54 -100.11,28.11 -100.96,29.38 -101.66,29.78 -102.48,29.76 -103.11,28.97 -103.94,29.27 -104.46,29.57 -105.04,30.64 -106.51,31.75 -108.24,31.75 -108.24,31.34 -111.02,31.33 -114.81,32.53 -114.72,32.72 -117.13,32.54 -117.30,33.05 -117.94,33.62 -118.41,33.74 -118.52,34.03 -119.08,34.08 -119.44,34.35 -120.37,34.45 -120.62,34.61 -120.74,35.16 -121.71,36.16 -122.55,37.55 -122.51,37.78 -123.73,38.95 -123.87,39.77 -124.40,40.31 -124.18,41.14 -124.21,42.00 -124.53,42.77 -124.14,43.71 -123.90,45.52 -124.08,46.86 -124.40,47.72 -124.69,48.18 -124.57,48.38 -123.12,48.04 -122.59,47.10 -122.34,47.36 -122.50,48.18;-117.13,32.54 -114.72,32.72 -114.81,32.53 -111.02,31.33 -108.24,31.34 -108.24,31.75 -106.51,31.75 -105.04,30.64 -104.46,29.57 -103.94,29.27 -103.11,28.97 -102.48,29.76 -101.66,29.78 -100.96,29.38 -100.11,28.11 -99.52,27.54 -99.30,26.84 -99.02,26.37 -97.53,25.84 -97.14,25.87 -97.53,24.99 -97.70,24.27 -97.87,22.44 -97.70,21.90 -97.39,21.41 -97.19,20.64 -96.53,19.89 -96.29,19.32 -95.90,18.83 -94.84,18.56 -94.43,18.14 -91.41,18.88 -90.77,19.28 -90.53,19.87 -90.45,20.71 -90.28,21.00 -88.54,21.49 -87.05,21.54 -86.81,21.33 -86.85,20.85 -87.38,20.26 -87.62,19.65 -87.44,19.47 -87.84,18.26 -88.09,18.52 -88.49,18.49 -88.85,17.88 -89.03,18.00 -89.15,17.96 -89.14,17.81 -91.00,17.82 -91.00,17.25 -91.45,17.25 -90.44,16.41 -90.46,16.07 -91.75,16.07 -92.23,15.25 -92.09,15.06 -92.23,14.54 -93.36,15.62 -93.88,15.94 -94.69,16.20 -95.25,16.13 -96.05,15.75 -96.56,15.65 -98.01,16.11 -98.95,16.57 -99.70,16.71 -100.83,17.17 -101.67,17.65 -101.92,17.92 -102.48,17.98 -103.50,18.29 -103.92,18.75 -104.99,19.32 -105.49,19.95 -105.73,20.43 -105.40,20.53 -105.50,20.82 -105.27,21.08 -105.27,21.42 -105.60,21.87 -105.69,22.27 -106.03,22.77 -106.91,23.77 -107.92,24.55 -108.40,25.17 -109.26,25.58 -109.44,25.82 -109.29,26.44 -109.80,26.68 -110.39,27.16 -110.64,27.86 -111.18,27.94 -112.23,28.95 -112.27,29.27 -112.81,30.02 -113.16,30.79 -113.15,31.17 -113.87,31.57 -114.21,31.52 -114.78,31.80 -114.94,31.39 -114.67,30.16 -113.27,28.75 -113.14,28.41 -112.96,28.43 -112.76,27.78 -112.24,27.17 -111.62,26.66 -111.28,25.73 -110.71,24.83 -110.66,24.30 -110.17,24.27 -109.41,23.36 -109.43,23.19 -109.85,22.82 -110.03,22.82 -110.30,23.43 -110.95,24.00 -112.18,24.74 -112.15,25.47 -112.30,26.01 -113.46,26.77 -113.60,26.64 -113.85,26.90 -114.47,27.14 -115.06,27.72 -114.98,27.80 -114.57,27.74 -114.20,28.12 -114.16,28.57 -114.93,29.28 -115.52,29.56 -116.72,31.64";

/* ----- shared screen pieces ----- */
function skeletonHtml() {
  return '<div class="skeleton" role="status" aria-label="Loading">' +
    '<div class="sk sk-title"></div><div class="sk sk-line"></div>' +
    '<div class="sk sk-body"></div><div class="sk sk-body"></div>' +
    '<p class="muted" id="waking-note"></p></div>';
}
function errorHtml(msg) {
  return '<div class="card error-card" role="alert"><h2>That did not load</h2>' +
    "<p>" + esc(msg) + '</p><button type="button" class="btn" id="retry-load">Try again</button></div>';
}
function bindCommon(root) {
  root.querySelectorAll("[data-pinch]").forEach(function (b) {
    b.addEventListener("click", function (e) {
      e.stopPropagation(); e.preventDefault();
      openPinch(b.getAttribute("data-pinch"));
    });
    b.addEventListener("keydown", function (e) {
      if (e.key === "Enter" || e.key === " ") {
        e.stopPropagation(); e.preventDefault();
        openPinch(b.getAttribute("data-pinch"));
      }
    });
  });
  root.querySelectorAll("[data-open-game]").forEach(function (b) {
    b.addEventListener("click", function () {
      openGame(state.team, b.getAttribute("data-open-game"));
    });
    b.addEventListener("keydown", function (e) {
      if ((e.key === "Enter" || e.key === " ") && b.tagName !== "BUTTON") {
        e.preventDefault(); openGame(state.team, b.getAttribute("data-open-game"));
      }
    });
  });
  root.querySelectorAll("[data-info]").forEach(function (b) {
    b.addEventListener("click", function () {
      openHelp(b.getAttribute("data-info"));
    });
  });
  root.querySelectorAll("[data-tf]").forEach(function (b) {
    b.addEventListener("click", function () {
      var at = b.getAttribute("data-tf").split("|");
      openTiredHelp(teamRows(at[0]).filter(function (r) { return at[1] && r.game_date_local === at[1]; })[0]);
    });
  });
  root.querySelectorAll("[data-fold]").forEach(function (b) {
    b.addEventListener("click", function () {
      var card = b.parentNode, on = !card.classList.contains("fold-open");
      state.folds[b.getAttribute("data-fold")] = on;
      card.classList.toggle("fold-open", on); b.setAttribute("aria-expanded", on);
      if (on) markSwipe(card);
    });
  });
  markSwipe(root);
  var retry = root.querySelector("#retry-load");
  if (retry) retry.addEventListener("click", loadSeason);
}
/* A column title with a short form for the phone. */
function twoLabels(label, short) {
  return short ? '<span class="wide-only">' + esc(label) + '</span><span class="short-only">' + esc(short) + "</span>" : esc(label);
}
/* A card that is one line on a phone until it is tapped. On a wider screen
   it is a normal card: the line is hidden and the content always shows. */
function foldHtml(key, title, line, inner, cls, open) {
  var on = state.folds[key] != null ? state.folds[key] : !!open;
  return '<section class="card fold' + (cls ? " " + cls : "") + (on ? " fold-open" : "") + '"><button type="button" class="fold-head" data-fold="' + key +
    '" aria-expanded="' + on + '" aria-controls="fold-' + key + '"><span><strong>' + esc(title) + "</strong><small>" + esc(line) +
    '</small></span></button><div class="fold-body" id="fold-' + key + '">' + inner + "</div></section>";
}
/* Fades the right edge of a table that is wider than the screen, and says
   so above it, until the user has reached the end. */
function markSwipe(root) {
  root.querySelectorAll(".table-wrap,.heatmap-wrap").forEach(function (w) {
    var tip = w.previousElementSibling;
    if (!tip || !tip.classList.contains("swipe-tip")) {
      tip = document.createElement("p"); tip.className = "swipe-tip"; tip.textContent = "Swipe the table for more ›";
      w.parentNode.insertBefore(tip, w);
      w.addEventListener("scroll", check, { passive: true });
    }
    function check() { w.classList.toggle("has-more", w.scrollWidth - w.clientWidth - w.scrollLeft > 4); }
    check(); tip.hidden = !w.classList.contains("has-more");
  });
}
/* A Tired or Fresh tag. It is a button: it opens the explanation, and
   starts with this game when a game row is given. */
function tfTag(kind, r, text) {
  text = text || kind.charAt(0).toUpperCase() + kind.slice(1);
  return '<button type="button" class="tf-pill tf-' + kind + '" data-tf="' + (r ? r.team + "|" + r.game_date_local : "") +
    '" aria-haspopup="dialog" aria-label="' + esc(text) + ', what this means">' + esc(text) + "</button>";
}
/* A tile or day card with an "Only tired" or "Only fresh" tag on it. The
   card is a button too, so the tag sits beside it and not inside it. */
function withNightTag(r, card) {
  var kind = nightOf(r);
  return kind ? '<div class="tf-cell">' + card + tfTag(kind, r, "Only " + kind) + "</div>" : card;
}
function segHtml(name, options, current) {
  return '<div class="seg" role="group" aria-label="' + esc(name) + '">' +
    options.map(function (o) {
      return '<button type="button" data-seg="' + esc(name) + '" data-value="' +
        esc(o[0]) + '" class="' + (o[0] === current ? "active" : "") +
        '" aria-pressed="' + (o[0] === current) + '">' + esc(o[1]) + "</button>";
    }).join("") + "</div>";
}

/* ----- Stretch view (inside Team) ----- */
function stretchDefaultFrom(rows) {
  var t = todayIso(), first = rows[0].game_date_local,
      last = rows[rows.length - 1].game_date_local;
  return t < first || t > last ? first : t;
}
function setStretch(from, days) {
  if (from) state.from = from;
  if (days) state.days = Math.min(31, Math.max(3, days));
  syncURL(true); renderScreen();
}
function openPinch(iso) {
  var rows = teamRows(state.team);
  var p = pinchPoints(rows, iso, 1)[0];
  if (p) openModal(pinchModalHtml(p, fmtDate(p.row.game_date_local) + ", " +
    (p.row.is_home ? "vs " : "at ") + shortName(p.row.opponent)), "Pinch points");
}
function pinchText(x, r) {
  var opp = shortName(r.opponent), v = x.value;
  return { less_rest: v + " fewer rest days than " + opp,
    b2b: "Back-to-back", three_in_four: "Third game in four days",
    four_in_six: "Fourth game in six days", altitude: "Played at " + fmtInt(v) + " m",
    east: v + " time zones east", long_trip: fmtInt(v) + " km trip in",
    late_sleep: "Earliest sleep about " + v }[x.type];
}
/* The prediction for this row, or null when none should be shown. */
function winFor(r) {
  return winAllowed(r, nextGame(teamRows(r.team), Date.now()))
    ? predictionFor(state.predictions, r) : null;
}
function winLabel(r) { /* "Win chance 57%" or null */
  var p = winFor(r);
  return p ? "Win chance " + winPct(p, r.is_home) + "%" : null;
}
function favouriteText(r) { /* r is the home row */
  var home = winPct(winFor(r), true);
  return home === 50 ? "Even, 50% each"
    : esc(shortName(home > 50 ? r.team : r.opponent)) + " " + Math.max(home, 100 - home) + "% to win";
}
function stretchDaysHtml(rows, from, days, pinched) {
  var byDate = {};
  rows.forEach(function (r, i) { byDate[r.game_date_local] = { r: r, next: rows[i + 1] }; });
  var h = '<div class="days">';
  for (var i = 0; i < days; i++) {
    var iso = addDays(from, i), hit = byDate[iso];
    var today = iso === todayIso() ? " day-today" : "";
    if (!hit) {
      h += '<div class="day day-off' + today + '"><small>' + fmtDate(iso) +
        "</small><span>Day off</span></div>";
      continue;
    }
    var r = hit.r, s = sleepEstimate(r, hit.next), win = winLabel(r);
    var km = r.travel_distance_km;
    h += withNightTag(r, '<button type="button" class="day day-game' + today + '" data-open-game="' + iso +
      '" style="background:' + tileColor(r.index) + '"><small>' + fmtDate(iso) +
      (pinched[iso] ? '<span class="pinch-badge" role="button" tabindex="0" data-pinch="' + iso +
        '" title="' + pinched[iso] + (pinched[iso] === 1 ? " pinch point" : " pinch points") +
        ' — tap for detail" aria-label="' + pinched[iso] +
        (pinched[iso] === 1 ? " pinch point" : " pinch points") + ', show detail">' +
        pinched[iso] + "</span>" : "") +
      "</small><span>" + (r.is_home ? "vs " : "at ") + esc(shortName(r.opponent)) + "</span>" +
      "<strong>" + r.index + "</strong>" +
      "<small>" + (r.restDays == null ? "Opener"
        : r.restDays + " rest, they have " + (r.oppRestDays == null ? "?" : r.oppRestDays)) + "</small>" +
      "<small>" + (km == null ? "Travel not listed" : +km ? fmtInt(km) + " km in" : "No travel") + "</small>" +
      (s && s.night ? "<small" + (s.late ? ' class="late"' : "") + ">Sleep from " + s.time + "</small>" : "") +
      (win ? "<small>" + win + "</small>" : "") +
      (cupLabel(r) ? "<small>" + esc(cupLabel(r)) + "</small>" : "") + "</button>");
  }
  return h + "</div>";
}
function stretchTotalsHtml(sum, league) {
  function km(v) { return fmtInt(v) + " km"; }
  var defs = [
    ["Games", "games", String(sum.games), sum.home + " home, " + sum.away + " away", fmt],
    ["Travel", "travelKm", km(sum.travelKm), sum.travelMissing
      ? sum.travelMissing + (sum.travelMissing === 1 ? " trip" : " trips") + " not listed, so the real total is higher" : "", km],
    ["Back-to-backs", "b2b", String(sum.b2b), "", fmt],
    ["Average density", "avgIndex", fmt(sum.avgIndex, 1), "",
      function (v) { return fmt(v, 1); }],
    ["Games with less rest", "lessRest", String(sum.lessRest), "", fmt]
  ];
  return '<div class="totals">' + defs.map(function (d) {
    var x = league[d[1]], span = x.hi - x.lo;
    function at(v) { return span > 0 ? 100 * (v - x.lo) / span : 50; }
    return '<div class="total"><span class="total-label">' + d[0] + "</span>" +
      '<strong class="total-figure">' + d[2] + "</strong>" +
      '<span class="scale" role="img" aria-label="' + esc(d[0] + " " + d[2] + ", league " +
        d[4](x.lo) + " to " + d[4](x.hi)) + '"><i class="scale-line"></i>' +
      '<i class="scale-median" style="left:' + at(x.median) + '%"></i>' +
      (x.value == null ? "" : '<i class="scale-dot" style="left:' + at(x.value) + '%"></i>') + "</span>" +
      "<small>" + (x.rank ? (x.tied ? "Joint " : "") + ordinal(x.rank) + " of " + x.of + ". " : "") +
      "League " + d[4](x.lo) + " to " + d[4](x.hi) + "." +
      (d[3] ? " " + esc(d[3].charAt(0).toUpperCase() + d[3].slice(1)) + "." : "") +
      "</small></div>";
  }).join("") + "</div>";
}
function stretchRouteHtml(rows, from, days) {
  var win = stretchRows(rows, from, days);
  if (!win.length) return '<p class="muted">No games to map.</p>';
  var routes = [], points = [], stops = [];
  win.forEach(function (r) {
    if (r.prevLat != null && r.venue_lat != null &&
        normCity(r.prevCity) !== normCity(r.venue_city))
      routes.push({ from: [+r.prevLat, +r.prevLon], to: [+r.venue_lat, +r.venue_lon],
        cls: "map-route-mine" });
    var last = stops[stops.length - 1];
    if (last && last.city === venueLabel(r)) last.rows.push(r);
    else stops.push({ city: venueLabel(r), rows: [r] });
    if (r.venue_lat != null) points.push([+r.venue_lat, +r.venue_lon, 4]);
  });
  var labels = stops.map(function (s, i) {
    var r = s.rows[0];
    return { lat: r.venue_lat == null ? null : +r.venue_lat, lon: +r.venue_lon,
      text: (i + 1) + " " + s.city };
  });
  var after = rows[rows.indexOf(win[win.length - 1]) + 1];
  return mapSvg(routes, points, labels, 340, "Route for these dates") +
    '<ol class="stops">' + stops.map(function (s) {
      var km = s.rows[0].travel_distance_km;
      return "<li><strong>" + esc(s.city) + "</strong><span>" + s.rows.map(function (r) {
        return fmtDate(r.game_date_local).replace(/^\w+ /, "") + " " + esc(r.opponent);
      }).join(", ") + "</span><small>" + (km == null ? "Not listed" : +km ? fmtInt(km) + " km" : "none") +
      "</small></li>";
    }).join("") + "</ol>" +
    (after && +after.travel_distance_km > SLEEP.minKm
      ? '<p class="note">Next after this: ' + fmtInt(after.travel_distance_km) + " km to " +
        esc(venueLabel(after)) + " for " + esc(shortName(after.opponent)) + " on " +
        fmtDate(after.game_date_local) + ".</p>" : "");
}
function stretchHtml(rows) {
  var from = state.from, days = state.days, byTeam = state.computed.byTeam;
  var sum = stretchSummary(rows, from, days);
  var pinch = pinchPoints(rows, from, days), pinched = {};
  pinch.forEach(function (p) { pinched[p.row.game_date_local] = p.why.length; });
  var trip = nextRoadTrip(rows, parseDate(todayIso()));
  var onTrip = trip && trip.from === from && trip.days === days;

  var h = '<div class="stretch-tools"><label>From <input type="date" id="stretch-from" value="' +
    from + '" min="' + rows[0].game_date_local + '" max="' +
    rows[rows.length - 1].game_date_local + '"></label>' +
    segHtml("stretch-days", [["7","7 days"],["14","14"],["21","21"],["31","31"]], String(days)) +
    (trip ? '<button type="button" class="btn ' + (onTrip ? "" : "btn-ghost") + '" id="stretch-trip"' +
      (onTrip ? ' aria-pressed="true"' : "") + ">Next road trip</button>" : "") +
    '<span class="stretch-move"><button type="button" class="btn btn-ghost" id="stretch-back">‹ Earlier</button>' +
    '<button type="button" class="btn btn-ghost" id="stretch-on">Later ›</button></span></div>';

  h += '<section class="card"><div class="block-head"><h3>Day by day, ' +
    fmtDate(from).replace(/^\w+ /, "") + " to " + fmtDate(sum.to).replace(/^\w+ /, "") + "</h3>" +
    '<p class="chart-key"><span><span class="pinch-badge pinch-badge-key">3</span>Number is pinch points affecting the game — tap it for detail</span>' +
    "<span>Colour is density, red is harder</span></p></div>" +
    stretchDaysHtml(rows, from, days, pinched) + "</section>";

  h += '<section class="card"><h3>Against the league, same dates</h3>' +
    stretchTotalsHtml(sum, stretchLeague(byTeam, state.team, from, days)) + "</section>";

  h += '<div class="stretch-two"><section class="card"><h3>Pinch points ' +
    infoBtn("Pinch point", "pinch points") + "</h3>" +
    (pinch.length ? '<ul class="pinch-list">' + pinch.map(function (p) {
      return '<li><button type="button" data-open-game="' + p.row.game_date_local + '"><strong>' +
        fmtDate(p.row.game_date_local) + ", " + (p.row.is_home ? "vs " : "at ") +
        esc(shortName(p.row.opponent)) + "</strong><span>" +
        p.why.map(function (x) { return esc(pinchText(x, p.row)); }).join(". ") +
        ".</span></button></li>";
    }).join("") + "</ul>" : '<p class="muted">None in these ' + days + " days.</p>") +
    '</section><section class="card"><h3>The route</h3>' +
    stretchRouteHtml(rows, from, days) + "</section></div>";

  function around(title, start, current) {
    var s = stretchSummary(rows, start, days);
    var body = "<span>" + title + "</span><strong>" + fmtInt(s.travelKm) + " km</strong><small>" +
      s.games + (s.games === 1 ? " game, " : " games, ") + s.b2b +
      (s.b2b === 1 ? " back-to-back" : " back-to-backs") + ", density " + fmt(s.avgIndex, 1) +
      "</small><small>" + fmtDate(s.from).replace(/^\w+ /, "") + " to " +
      fmtDate(s.to).replace(/^\w+ /, "") + "</small>";
    return current ? '<div class="around around-now">' + body + "</div>"
      : '<button type="button" class="around" data-stretch-from="' + start + '">' + body + "</button>";
  }
  h += '<section class="card"><h3>Before and after</h3><div class="arounds">' +
    around(days + " days before", addDays(from, -days)) + around("These " + days + " days", from, true) +
    around(days + " days after", addDays(from, days)) + "</div></section>";
  return h + '<p class="note stretch-note">Travel is the straight line between arenas. “Sleep from” is ' +
    "an estimate: a 2.5 hour game, one hour afterwards, then a flight straight to the next city, " +
    "in the time of the city where they sleep. It is left out when it is before 22:00.</p>";
}
function bindStretch(el) {
  $("stretch-from").addEventListener("change", function () {
    if (parseDate(this.value) != null) setStretch(this.value); });
  if ($("stretch-trip")) $("stretch-trip").addEventListener("click", function () {
    var t = nextRoadTrip(teamRows(), parseDate(todayIso()));
    if (t) setStretch(t.from, t.days); });
  $("stretch-back").addEventListener("click", function () {
    setStretch(addDays(state.from, -state.days)); });
  $("stretch-on").addEventListener("click", function () {
    setStretch(addDays(state.from, state.days)); });
  el.querySelectorAll("[data-stretch-from]").forEach(function (b) {
    b.addEventListener("click", function () {
      setStretch(b.getAttribute("data-stretch-from")); window.scrollTo(0, 0); });
  });
}

/* ----- Game picker: one line until it is clicked, then a floating
   panel over the page with two tabs, Coming up and Played ----- */
function gameName(r) {
  return fmtDate(r.game_date_local) + ", " + (r.is_home ? "vs " : "at ") + esc(shortName(r.opponent));
}
function gamePickerHtml(g) {
  return '<div class="pick"><button type="button" class="pick-open" id="game-pick" ' +
    'aria-haspopup="dialog" aria-expanded="false" aria-label="Choose a game, now ' + gameName(g) + '">' +
    "<span>" + gameName(g) + "</span></button>" +
    '<div class="pick-menu hidden" id="game-menu" role="dialog" aria-label="Choose a game"></div></div>';
}
function gameMenuHtml(rows, tab) {
  var groups = gameGroups(rows, nextGame(rows, Date.now()));
  var coming = groups.next.concat(groups.later);
  function tabHtml(name, label, n) {
    return '<button type="button" data-pick-tab="' + name + '" class="' + (tab === name ? "active" : "") +
      '" aria-pressed="' + (tab === name) + '"' + (n ? "" : " disabled") + ">" + label + " " + n + "</button>";
  }
  return '<div class="seg pick-tabs">' + tabHtml("coming", "Coming up", coming.length) +
    tabHtml("played", "Played", groups.played.length) + '</div><div class="pick-list">' +
    (tab === "coming" ? coming : groups.played).map(function (r) {
      var won = r.score_for == null ? null : +r.score_for > +r.score_against;
      return '<button type="button" data-pick="' + r.game_date_local + '"' +
        (r.game_date_local === state.date ? ' class="active" aria-current="true"' : "") + "><span>" +
        fmtDate(r.game_date_local) + "</span><span>" + (r.is_home ? "vs " : "at ") +
        esc(shortName(r.opponent)) + (cupLabel(r) ? " <small>" + cupLabel(r) + "</small>" : "") + "</span>" +
        (won != null ? '<b class="' + (won ? "pick-won" : "pick-lost") + '">' + (won ? "W " : "L ") +
            r.score_for + "-" + r.score_against + "</b>"
          : tab === "played" ? "<small>Result pending</small>"
          : r === groups.next[0] ? '<b class="pick-next">Next game</b>'
          : '<small>Density ' + r.index + "</small>") + "</button>";
    }).join("") + "</div>";
}
function bindGamePicker(rows, g) {
  var open = $("game-pick"), menu = $("game-menu");
  function draw(tab) {
    menu.innerHTML = gameMenuHtml(rows, tab);
    menu.querySelectorAll("[data-pick-tab]").forEach(function (b) {
      b.addEventListener("click", function (e) {
        e.stopPropagation(); draw(b.getAttribute("data-pick-tab"));
        menu.querySelector("[data-pick-tab].active").focus(); });
    });
    menu.querySelectorAll("[data-pick]").forEach(function (b) {
      b.addEventListener("click", function () {
        state.date = b.getAttribute("data-pick"); state.whyTeam = null; state.boxTeam = null;
        syncURL(true); renderScreen(); $("game-pick").focus(); });
    });
    /* Bring the chosen game into view inside the panel only. */
    var list = menu.querySelector(".pick-list"), on = menu.querySelector(".pick-list .active");
    if (on) list.scrollTop = on.offsetTop - list.clientHeight / 2;
  }
  function close(focus) {
    menu.classList.add("hidden"); open.setAttribute("aria-expanded", "false");
    document.removeEventListener("click", outside);
    if (focus) open.focus();
  }
  function outside(e) {
    if (!menu.isConnected || !(menu.contains(e.target) || open.contains(e.target))) close(false);
  }
  open.addEventListener("click", function () {
    if (!menu.classList.contains("hidden")) return close(true);
    var next = nextGame(rows, Date.now());
    draw(next && g._ms >= next._ms && g.score_for == null ? "coming" : "played");
    menu.classList.remove("hidden"); open.setAttribute("aria-expanded", "true");
    var list = menu.querySelector(".pick-list"), on = menu.querySelector(".pick-list .active");
    if (on) { list.scrollTop = on.offsetTop - list.clientHeight / 2; on.focus({ preventScroll: true }); }
    document.addEventListener("click", outside);
  });
  menu.addEventListener("keydown", function (e) {
    if (e.key === "Escape") { e.stopPropagation(); close(true); }
    if (e.key !== "ArrowDown" && e.key !== "ArrowUp") return;
    e.preventDefault();
    var all = [].slice.call(menu.querySelectorAll("[data-pick]"));
    var to = all[all.indexOf(document.activeElement) + (e.key === "ArrowDown" ? 1 : -1)];
    if (to) to.focus();
  });
}
function gameTagHtml(g) {
  var next = nextGame(teamRows(), Date.now());
  var tag = g.score_for != null ? ["played", resultLabel(g)]
    : next && next.game_date_local === g.game_date_local ? ["next", "Next game"]
    : next && g._ms > next._ms ? ["later", "Coming up"] : ["played", "Result pending"];
  return '<span class="game-tag game-' + tag[0] + '">' + esc(tag[1]) + "</span>";
}

/* ----- Win chance ----- */
/* True since release 2 (24 Dec 2026): the files at WIN_BASE are live.
   False hides every trace of win chance. */
var WIN_LIVE = true;
/* A static file on this same site, so it never waits for the data
   server and a failure never blocks the schedule. */
var WIN_BASE = "https://josedv82.github.io/NBA_Schedule_XGBoost_Classifier/app/";
var WIN_FIRST_SEASON = 2022;
function loadPredictions() {
  var season = state.season;
  state.predictions = null; state.winStatus = "none";
  state.steps = null; state.stepsStatus = null;
  if (!WIN_LIVE || season < WIN_FIRST_SEASON) return;
  state.winStatus = "loading";
  var hour = new Date().toISOString().slice(0, 13); /* a fresh copy each hour */
  fetchJSON(WIN_BASE + "win-chance-" + season + ".json?h=" + hour, 15000).then(function (file) {
    if (season !== state.season) return;
    state.predictions = indexPredictions(file); state.winStatus = "ready";
    if (state.computed && state.view !== "players") renderScreen();
  }).catch(function () {
    if (season !== state.season) return;
    state.winStatus = "failed";
    if (state.computed && state.view === "game") renderScreen();
  });
}
function madeLabel(iso) {
  var d = new Date(iso);
  return new Intl.DateTimeFormat("en-GB", { day: "numeric", month: "short",
    hour: "2-digit", minute: "2-digit" }).format(d);
}
function winCardHtml(g, o) {
  var head = '<div class="block-head"><h3>Win chance ' + infoBtn("Win chance", "win chance") + "</h3>" +
    '<button type="button" class="link-btn" id="model-link">How good is it?</button></div>';
  var p = predictionFor(state.predictions, g);
  var played = g.score_for != null && g.score_against != null;
  if (state.winStatus === "none")
    return head + '<p class="muted">Win chance starts with 2022-23. Earlier seasons were used to teach the model.</p>';
  if (state.winStatus === "loading") return head + '<p class="muted">Loading…</p>';
  if (state.winStatus === "failed")
    return head + '<p class="muted">Win chance could not be loaded. Everything else on this page still works.</p>' +
      '<button type="button" class="btn btn-ghost" id="win-retry">Try again</button>';
  var next = nextGame(teamRows(), Date.now());
  if (!winAllowed(g, next))
    return head + '<p class="muted">Win chance is only for the next game. ' + esc(shortName(g.team)) +
      (g._ms > next._ms ? " play " + esc(shortName(next.opponent)) + " first, on " +
        fmtDate(next.game_date_local) : "") + ".</p>";
  if (!p) return head + '<p class="muted">' + (played ? "There is no win chance for this game."
    : "Win chance arrives with the next update, within a few hours.") + "</p>";

  var mine = winPct(p, g.is_home), made = madeLabel(state.predictions.made);
  var home = g.is_home ? g : o, away = g.is_home ? o : g;
  var picked = mine === 50 ? "The model had it even. "
    : "The model picked " + shortName(mine > 50 ? g.team : g.opponent) + ". ";
  var note = played
    ? picked + shortName(+g.score_for > +g.score_against ? g.team : g.opponent) + " won."
    : Date.now() - new Date(state.predictions.made) > 36 * 3600000
    ? "This has not updated since " + made + ", so treat it with care."
    : "Updated " + made + (state.predictions.report ? ", with the injury report of " + madeLabel(state.predictions.report) : "") + "." +
      (p.r ? "" : " At least one of the teams had not sent its list yet, so for that team it uses the one of its last game.");
  var night = nightOf(g), tired = night === "tired" ? g : o;
  var swing = night && tiredSwing((home.eloBefore - away.eloBefore) * TIRED_FIT.perElo, tired.is_home ? "home" : "away", tired.profile);
  return head + '<div class="win-bar" role="img" aria-label="' + esc(shortName(g.team) + " " + mine +
      "%, " + shortName(g.opponent) + " " + (100 - mine) + "%") + '">' +
    '<span class="win-mine" style="width:' + mine + '%"></span></div>' +
    '<div class="win-ends"><span>' + logoHtml(g.team, "badge-sm") + "<strong>" + mine + "%</strong><em>" + esc(shortName(g.team)) +
    "</em></span><span><em>" + esc(shortName(g.opponent)) + "</em><strong>" + (100 - mine) + "%</strong>" + logoHtml(g.opponent, "badge-sm") + "</span></div>" +
    '<p class="note">' + esc(note) + "</p>" +
    (night ? '<p class="win-tired">Only ' + esc(shortName(tired.team)) + (played ? " was " : " is ") + tfTag("tired", tired) +
      ". Between two teams like these that usually takes about " + swing + " points off their win chance.</p>" : "") +
    '<div class="win-switch">' + segHtml("win-view", [["arrows", "Biggest factors"], ["steps", "Step by step"], ["whatif", "What if"]], state.winView) +
      '<button class="info-btn" type="button" id="win-info" aria-label="About this picture" title="About this picture">i</button></div>' +
    '<div id="win-detail"></div>'; /* filled by showWinDetail */
}
/* The force plot. Right always helps the home team, left the away team.
   Black is the chosen team, tan the opponent. The five longest arrows show;
   the button brings in the rest at their place in the order. */
function forceHtml(p, home, away, chosen) {
  var rows = forceRows(state.predictions.factors, p), big = mainFactors(rows, 5), small = rows.length - big.length;
  var max = Math.max.apply(null, rows.map(function (r) { return Math.abs(r.shap); }).concat([0.0001]));
  var side = { up: home.team === chosen ? "force-mine" : "force-theirs",
               down: away.team === chosen ? "force-mine" : "force-theirs" };
  var H = shortName(home.team), A = shortName(away.team);
  return '<div class="force' + (state.allFactors ? " force-all" : "") + '" id="force">' + rows.map(function (r) {
      var up = r.shap >= 0, words = plainFactor(r.key, r.raw, H, A) || [r.name, r.value];
      var tip = "It pushed the prediction towards " + (up ? H : A) + ".";
      var model = "In the model: " + r.name + " = " + r.value + ", SHAP " + (up ? "+" : "") + r.shap.toFixed(3) + ".";
      return '<button type="button" class="force-row' + (big.indexOf(r) < 0 ? " force-small" : "") + '" data-title="' + esc(words[0]) + '" data-tip="' + esc(tip) +
        '" data-model="' + esc(model) + '" data-meaning="' + esc(r.meaning) + '"><span class="force-name">' + esc(words[0]) + (words[1] ? "<small>" + esc(words[1]) + "</small>" : "") +
        '<span class="sr-only">, helps ' + esc(up ? H : A) + "</span></span>" +
        '<span class="force-track"><i class="force-arrow ' + (up ? "force-up " + side.up
          : "force-down " + side.down) + '" style="width:' +
        (50 * Math.abs(r.shap) / max).toFixed(1) + '%"></i></span></button>';
    }).join("") +
    '<div class="force-axis"><span></span><span class="force-ends"><b>← ' + twoLabels("Helps " + A, away.team) + "</b><b>" + twoLabels("Helps " + H, home.team) + " →</b></span></div></div>" +
    (small ? '<button type="button" class="btn btn-ghost force-more" id="force-more" aria-expanded="' + state.allFactors + '" aria-controls="force" data-n="' + small + '">' +
      forceMoreText(small) + "</button>" : "") +
    '<p class="force-tip" id="force-tip" aria-live="polite" hidden></p>';
}
/* ----- Win chance, step by step ----- */
/* Loaded only when someone opens it: about 60 KB for this season. */
var STEP = { x: null, y: null, n: null, path: null, mine: null, fixes: null, stops: null, words: null, id: null };
function loadSteps() {
  var season = state.season;
  if (state.stepsStatus === "loading") return;
  state.stepsStatus = "loading";
  var hour = new Date().toISOString().slice(0, 13);
  fetchJSON(WIN_BASE + "steps-" + season + ".json?h=" + hour, 15000).then(function (file) {
    if (season !== state.season) return;
    state.steps = file; state.stepsStatus = "ready"; showWinDetail();
  }).catch(function () {
    if (season !== state.season) return;
    state.stepsStatus = "failed"; showWinDetail();
  });
}
/* ----- Win chance, what if ----- */
/* minutes: what was changed in the game on the screen, { player id: minutes } */
var WHAT = { id: null, minutes: {}, file: null, status: null, season: null };
function loadPlayers() {
  var season = state.season;
  if (WHAT.season === season && (WHAT.status === "loading" || WHAT.status === "ready")) return;
  WHAT.season = season; WHAT.status = "loading"; WHAT.file = null;
  fetchJSON(WIN_BASE + "players-" + season + ".json?h=" + new Date().toISOString().slice(0, 13), 15000).then(function (file) {
    if (season !== state.season) return;
    Object.keys(file.games).forEach(function (id) { ["home", "away"].forEach(function (s) { file.games[id][s] = file.games[id][s].map(readPlayer); }); });
    WHAT.file = file; WHAT.status = "ready"; if (state.winView === "whatif") showWinDetail();
  }).catch(function () {
    if (season !== state.season) return;
    WHAT.status = "failed"; if (state.winView === "whatif") showWinDetail();
  });
}
function scoreRing(p) {
  return '<svg class="ring" viewBox="0 0 48 48" role="img" aria-label="Score ' + p.score + ", likely " + p.lo + " to " + p.hi + '">' +
    '<circle cx="24" cy="24" r="21"/>' + (p.hi > p.lo ? '<path class="ring-maybe" d="' + ringArc(24, 21, p.lo - 1, p.hi) + '"/>' : "") +
    '<path d="' + ringArc(24, 21, 0, p.lo) + '"/><text x="24" y="30" text-anchor="middle">' + p.score + "</text></svg>";
}
/* The players people can change: ten minutes a game or more. */
function shownPlayers(list) { return list.filter(function (p) { return p.usual >= 10; }); }
function whatIfHtml(p, g) {
  if (state.stepsStatus === "failed" || WHAT.status === "failed")
    return '<p class="muted">What if could not be loaded.</p><button type="button" class="btn btn-ghost" id="what-retry">Try again</button>';
  if (g.score_for != null) return '<p class="muted">What if is only for the next game.</p>';
  loadPlayers();
  if (state.stepsStatus !== "ready" || WHAT.status !== "ready") return '<p class="muted">Loading…</p>';
  var game = state.steps.games[p.id], teams = WHAT.file.games[p.id];
  if (!game || !teams) return '<p class="muted">There is no what if for this game.</p>';
  if (WHAT.id !== p.id) { WHAT.id = p.id; WHAT.minutes = {}; }
  var order = g.is_home ? ["home", "away"] : ["away", "home"];
  return '<div class="what"><div class="what-now" id="what-now"></div>' +
    '<p class="what-how">Change a player\u2019s minutes with \u2212 and +. Tap the number to sit him out or bring him back. His teammates share the rest.</p>' +
    '<div class="what-teams">' + order.map(function (s, i) {
      var tri = i ? g.opponent : g.team;
      return '<div class="what-team' + (i ? " what-theirs" : "") + '"><h4>' + logoHtml(tri, "badge-sm") + esc(shortName(tri)) + "</h4>" +
        '<div class="what-head"><span>Score ' + infoBtn("Player score", "the player score") + '</span><span>Minutes</span></div>' +
        shownPlayers(teams[s]).map(function (q) {
          return '<div class="what-row" data-what="' + esc(q.id) + '">' + scoreRing(q) + "<p><b>" + esc(q.name) + "</b><small></small></p>" +
            '<span class="what-min"><button type="button" data-add="-2" aria-label="' + esc("Fewer minutes for " + q.name) + '">\u2212</button>' +
            '<button type="button" data-add="0"></button><button type="button" data-add="2" aria-label="' + esc("More minutes for " + q.name) + '">+</button></span></div>';
        }).join("") + "</div>";
    }).join("") + "</div>" +
    '<p class="note">The score is a player\u2019s impact on winning. 75 is an average player and 99 is the top. The light end of the ring is the likely range. Box scores miss most of what a player does on defence. ' +
    "All of this is an estimate for this game only. It does not know what rest does for the next ones.</p></div>";
}
function drawWhat(p, g) {
  var names = state.predictions.factors.map(function (f) { return f[0]; }), game = state.steps.games[p.id], teams = WHAT.file.games[p.id];
  var r = whatIfChance(names, state.steps.models[game[0]], game, WHAT.file, p.id, WHAT.minutes);
  var now = winPct(p, g.is_home), then = winPct({ p: r.chance }, g.is_home), d = then - now, sign = g.is_home ? 100 : -100;
  var changed = false;
  shownPlayers(teams.home).concat(shownPlayers(teams.away)).forEach(function (q) {
    var row = $("win-detail").querySelector('[data-what="' + q.id + '"]'), m = WHAT.minutes[q.id], b = row.querySelectorAll("button");
    var mins = m == null ? (q.out ? 0 : Math.round(q.usual)) : m;
    if (m != null) changed = true;
    row.classList.toggle("is-out", !mins); row.classList.toggle("is-changed", m != null);
    b[1].textContent = mins || "Out"; b[1].setAttribute("aria-label", q.name + (mins ? ", " + mins + " minutes. Sit him out" : ", out. Bring him back"));
    b[0].disabled = !mins; b[2].disabled = mins >= 44;
    row.querySelector("small").textContent = m != null || q.out ? "Usually " + Math.round(q.usual) + " min" : q.lo + " to " + q.hi;
  });
  var all = r.draws.map(function (c) { return sign * (c - p.p); }).sort(function (a, b) { return a - b; }), n = all.length;
  var lo = Math.min(d, Math.round(all[Math.floor(n * 0.1)])), hi = Math.max(d, Math.round(all[Math.ceil(n * 0.9) - 1]));
  function pts(x) { return (x > 0 ? "+" : x < 0 ? "\u2212" : "") + Math.abs(x); }
  function pin(x) { return Math.max(0, Math.min(100, now + x)); }
  $("what-now").innerHTML = '<div class="what-line"><strong>' + then + "%</strong><p><b>" + esc(shortName(g.team)) + "</b>" +
    (!changed ? "With the usual minutes" : d === 0 ? "No change from " + now + "%" : Math.abs(d) + (Math.abs(d) === 1 ? " point " : " points ") + (d > 0 ? "more" : "less") + " than " + now + "%") +
    (changed && lo !== hi ? "<small>Likely " + pts(lo) + " to " + pts(hi) + "</small>" : "") + "</p>" +
    '<button type="button" class="btn btn-ghost" id="what-reset"' + (changed ? "" : " disabled") + ">Reset</button></div>" +
    '<div class="what-bar"><span style="width:' + then + '%"></span>' + (changed && lo !== hi ? '<u style="left:' + pin(lo) + "%;width:" + (pin(hi) - pin(lo)) + '%"></u>' : "") + '<i style="left:' + now + '%"></i></div>';
  $("what-reset").addEventListener("click", function () { WHAT.minutes = {}; drawWhat(p, g); });
}
function bindWhat(p, g) {
  var teams = WHAT.file.games[p.id], by = {};
  teams.home.concat(teams.away).forEach(function (q) { by[q.id] = q; });
  $("what-now").style.setProperty("--what-top", $("topbar").offsetHeight + "px");
  drawWhat(p, g);
  $("win-detail").querySelectorAll("[data-add]").forEach(function (b) {
    var q = by[b.closest("[data-what]").getAttribute("data-what")], add = +b.getAttribute("data-add"), usual = Math.round(q.usual), timer = null, held = false;
    function change() {
      var m = WHAT.minutes[q.id], mins = m == null ? (q.out ? 0 : usual) : m;
      var next = add ? Math.max(0, Math.min(44, mins + add)) : mins ? 0 : usual;
      if (next === (q.out ? 0 : usual)) delete WHAT.minutes[q.id]; else WHAT.minutes[q.id] = next;
      drawWhat(p, g);
    }
    function stop() { clearTimeout(timer); timer = null; }
    b.addEventListener("click", function () { if (!held) change(); held = false; });
    if (!add) return;
    /* held down: keeps going, about ten steps a second */
    b.addEventListener("pointerdown", function () {
      held = false; stop();
      timer = setTimeout(function again() { held = true; if (b.disabled || !b.isConnected) return stop(); change(); timer = setTimeout(again, 110); }, 450);
    });
    ["pointerup", "pointerleave", "pointercancel"].forEach(function (e) { b.addEventListener(e, stop); });
  });
}
/* The lower half of the Win chance card: the arrows, the steps or what if. */
function winDetailHtml(p, g, o) {
  if (state.winView === "whatif") return whatIfHtml(p, g);
  if (state.winView !== "steps") return forceHtml(p, g.is_home ? g : o, g.is_home ? o : g, g.team);
  if (state.stepsStatus === "failed")
    return '<p class="muted">The steps could not be loaded.</p><button type="button" class="btn btn-ghost" id="steps-retry">Try again</button>';
  if (state.stepsStatus !== "ready") return '<p class="muted">Loading…</p>';
  var walk = walkSteps(state.steps, state.predictions.factors, p.id);
  /* The two files are saved together, but one can be an hour older in the
     browser. Never show steps that end somewhere else than the win chance. */
  if (!walk || !walk.first.length || Math.abs(walk.steps[walk.steps.length - 1].chance - p.p) > 0.002)
    return '<p class="muted">There are no steps for this game.</p>';
  STEP.path = walk; STEP.mine = winPct(p, g.is_home); STEP.n = null; STEP.id = p.id;
  return stepsHtml(p, g);
}
function showWinDetail() {
  if ($("win-info")) $("win-info").onclick = function () { openHelp(state.winView === "steps" ? "Step by step" : state.winView === "whatif" ? "What if" : "Biggest factors"); };
  var box = $("win-detail"), g = selectedGame();
  if (!box || !g) return;
  var p = predictionFor(state.predictions, g);
  if (!p) return;
  if (state.winView !== "arrows" && !state.stepsStatus) loadSteps();
  box.innerHTML = winDetailHtml(p, g, oppRow(g));
  bindForce(box);
  if ($("what-retry")) $("what-retry").addEventListener("click", function () { if (state.stepsStatus === "failed") loadSteps(); WHAT.status = null; showWinDetail(); });
  if ($("steps-retry")) $("steps-retry").addEventListener("click", function () { loadSteps(); showWinDetail(); });
  if ($("steps-plot")) bindSteps(g);
  if ($("what-now")) bindWhat(p, g);
  box.querySelectorAll("[data-info]").forEach(function (b) { b.addEventListener("click", function () { openHelp(b.getAttribute("data-info")); }); });
}
/* The stops: 0 is where every game starts, then the four big questions, then
   the corrections. The chance is the chosen team's, in percent. */
var FIXES = 3; /* corrections with a stop of their own */
function stepStops(walk, fixes, isHome) {
  return [walk.start].concat(walk.first, fixes.list.map(function (c) { return c.chance; })).map(function (c) { return isHome ? 100 * c : 100 - 100 * c; });
}
function stepChance(n) { return STEP.stops[n]; }
function stepLast() { return STEP.stops.length - 1; }
/* Where n is from left to right, 0 to 1. Each big question takes 17% of the
   width and the corrections share the rest. */
var MOVE_WIDTH = 0.17;
function stepAt(n) { var k = STEP.path.first.length; return n <= k ? n * MOVE_WIDTH : k * MOVE_WIDTH + (1 - k * MOVE_WIDTH) * (n - k) / (stepLast() - k); }
function stepFrom(u) {
  for (var n = 0, best = 0; n <= stepLast(); n++) if (Math.abs(stepAt(n) - u) < Math.abs(stepAt(best) - u)) best = n;
  return best;
}
/* Never "0.0" next to a number that moves. */
function signedPoints(d) { return Math.abs(d) < 0.005 ? "0.0" : Math.abs(d) < 0.05 ? "<0.1" : (d > 0 ? "+" : "\u2212") + Math.abs(d).toFixed(1); }
function stepsHtml(p, g) {
  var H = shortName(g.is_home ? g.team : g.opponent), A = shortName(g.is_home ? g.opponent : g.team);
  STEP.words = moveWords(state.predictions.factors.map(function (f) { return f[0]; }), state.steps.games[p.id], H, A);
  STEP.fixes = stepCorrections(STEP.path, FIXES); STEP.stops = stepStops(STEP.path, STEP.fixes, g.is_home);
  return '<div class="walk"><div id="steps-plot" tabindex="0" role="slider" aria-label="Steps of the model" aria-valuemin="0" aria-valuemax="' + stepLast() + '" aria-valuenow="0"></div>' +
    '<div class="walk-tabs" id="walk-tabs">' + STEP.words.map(function (w, i) { return '<button type="button" data-move="' + (i + 1) + '">' + w[1] + "</button>"; }).join("") +
    '<button type="button" data-move="' + (STEP.words.length + 1) + '">Corrections</button></div>' +
    '<div class="walk-card"><div class="walk-text" id="walk-text" aria-live="polite"></div>' +
    '<div class="walk-tools"><button type="button" class="steps-btn" data-step="-1" aria-label="Back">\u2039</button>' +
    '<button type="button" class="btn" id="walk-play">Play</button>' +
    '<button type="button" class="steps-btn" data-step="1" aria-label="Forward">\u203a</button></div></div></div>';
}
/* Like a win probability graph: above the middle the chosen team is the
   favourite, below it the opponent. */
function drawSteps(g) {
  var plot = $("steps-plot"), last = stepLast(), k = STEP.path.first.length, all = [], i, t;
  for (i = 0; i <= last; i++) all.push(stepChance(i, g.is_home));
  /* a phone gets the whole width, with the numbers inside */
  var W = plot.clientWidth, small = W < 480, H = small ? 230 : 290, L = small ? 7 : 38, R = small ? 9 : 58, T = 10, B = small ? 4 : 10;
  var far = Math.max.apply(null, all.map(function (v) { return Math.abs(v - 50); })), half = far <= 9 ? 10 : far <= 18 ? 20 : far <= 27 ? 30 : 50;
  var x = STEP.x = function (n) { return L + (W - L - R) * stepAt(n); };
  var y = STEP.y = function (v) { return T + (H - T - B) * (50 + half - v) / (2 * half); };
  $("walk-tabs").style.cssText = "margin-left:" + L + "px;margin-right:" + R + "px;grid-template-columns:repeat(" + k + "," + 100 * MOVE_WIDTH + "%) minmax(0,1fr)";
  /* every stop is one jump, drawn as a smooth curve */
  var line = [[x(0), y(all[0])]];
  for (i = 1; i <= last; i++) for (t = 1; t <= 20; t++) {
    var u = t / 20, e = u * u * (3 - 2 * u);
    line.push([x(i - 1) + (x(i) - x(i - 1)) * u, y(all[i - 1] + (all[i] - all[i - 1]) * e)]);
  }
  var pts = line.map(function (q) { return q[0].toFixed(1) + " " + q[1].toFixed(1); }).join("L"), mid = y(50), end = all[last];
  /* on a phone the last number sits over or under the line, off the shaded part */
  var room = end >= 50 ? y(end) > T + 34 : y(end) > H - B - 40;
  var endY = !small ? Math.max(20, Math.min(H - 6, y(end) + 8)) : y(end) + (room ? -15 : 33);
  function name(tri, at) { return '<text class="walk-team" x="' + (L + 10) + '" y="' + at + '">' + esc(small ? tri + " " + (50 + half) + "%" : shortName(tri)) + "</text>"; }
  var s = '<svg width="' + W + '" height="' + H + '" viewBox="0 0 ' + W + " " + H + '" role="img" aria-label="' +
    esc(possessive(shortName(g.team)) + " chance went from " + Math.round(all[0]) + "% at the start to " + Math.round(all[k]) + "% after the four big questions and " + STEP.mine + "% after the corrections") + '">' +
    '<defs><clipPath id="walk-up"><rect x="0" y="0" width="' + W + '" height="' + mid + '"/></clipPath><clipPath id="walk-down"><rect x="0" y="' + mid + '" width="' + W + '" height="' + (H - mid) + '"/></clipPath></defs>' +
    '<rect class="walk-top" x="' + L + '" y="' + T + '" width="' + (W - L - R) + '" height="' + (mid - T) + '"/><rect class="walk-bottom" x="' + L + '" y="' + mid + '" width="' + (W - L - R) + '" height="' + (H - B - mid) + '"/>';
  for (i = 1; i <= k; i++) s += '<line class="walk-split" x1="' + x(i) + '" x2="' + x(i) + '" y1="' + T + '" y2="' + (H - B) + '"/>';
  s += name(g.team, T + 22) + name(g.opponent, H - B - 11) +
    (small ? "" : '<text x="' + (L - 7) + '" y="' + (T + 11) + '" text-anchor="end">' + (50 + half) + '%</text><text x="' + (L - 7) + '" y="' + (mid + 4) + '" text-anchor="end">50%</text><text x="' + (L - 7) + '" y="' + (H - B) + '" text-anchor="end">' + (50 + half) + "%</text>") +
    '<g class="path-draw">';
  ["up", "down"].forEach(function (d) {
    s += '<g clip-path="url(#walk-' + d + ')" class="walk-' + d + '"><path class="walk-area" d="M' + x(0) + " " + mid + "L" + pts + "L" + x(last) + " " + mid + 'Z"/><path class="walk-line" d="M' + pts + '"/></g>'; });
  s += '<line class="walk-mid" x1="' + L + '" x2="' + (W - R) + '" y1="' + mid + '" y2="' + mid + '"/>';
  for (i = 0; i < last; i++) s += '<circle class="walk-dot" cx="' + x(i) + '" cy="' + y(all[i]) + '" r="' + (i <= k ? 4.5 : 3.5) + '"/>';
  s += "</g>" + '<rect id="walk-later" x="' + (W - R) + '" y="' + T + '" width="0" height="' + (H - T - B) + '"/>' +
    '<circle class="walk-end ' + (end < 50 ? "theirs" : "mine") + '" cx="' + x(last) + '" cy="' + y(end) + '" r="6.5"/>' +
    '<text class="walk-final" x="' + (small ? W - R - 2 : W - R + 12) + '" y="' + endY + '"' + (small ? ' text-anchor="end"' : "") + ">" + STEP.mine + "%</text>" +
    '<g id="steps-mark" style="display:none"><line y1="' + T + '" y2="' + (H - B) + '"/><circle r="8"/></g></svg>';
  plot.innerHTML = s;
}
/* The one explanation under the picture. n is a stop, or null for the whole
   game in short. */
function walkText(n, g) {
  var k = STEP.path.first.length, last = stepLast(), T = shortName(g.team), O = shortName(g.opponent), H = g.is_home ? T : O, A = g.is_home ? O : T;
  var over, title, body, d = n ? stepChance(n) - stepChance(n - 1) : null;
  if (n == null) {
    var story = winStory({ start: stepChance(0), moves: STEP.words.map(function (w, i) { return stepChance(i + 1) - stepChance(i); }), facts: STEP.words.map(function (w) { return w[2]; }),
      fix: stepChance(last) - stepChance(k), about: STEP.fixes.all[0].name, end: STEP.mine }, T, O, H);
    return '<div class="walk-head"><h4>In short</h4></div><p class="walk-story">' + esc(story.join(" ")) + "</p>";
  }
  if (!n) {
    over = "The start"; title = "Two equal teams";
    body = "<p>Every game starts here. Between two equal teams the home team wins " + Math.round(100 * STEP.path.start) + "% of the time, so " + esc(T) + (g.is_home ? " starts" : ", away, starts") + " at " + Math.round(stepChance(0)) + "%.</p>";
  } else if (n <= k) {
    over = "Big question " + n + " of " + k; title = STEP.words[n - 1][0];
    body = "<p>" + esc(STEP.words[n - 1][2] + (n === 1 && Math.abs(d) >= 0.005 ? " Elo is a score for how strong a team is, from its past results." : "") + " " + moveWord(stepChance(n - 1), stepChance(n), T)) + "</p>";
  } else {
    var c = STEP.fixes.list[n - k - 1];
    if (c.rest) {
      over = "The other corrections"; title = c.rest === 1 ? "One smaller one" : c.rest + " smaller ones, added up";
      body = "<p>" + (c.rest === 1 ? "It counts" : "Each of them counts") + " less than the ones before. " + esc(moveWord(stepChance(n - 1), stepChance(n), T)) + "</p>" +
        '<p class="walk-more"><button type="button" class="link-btn" data-help="All corrections">See all corrections</button></p>';
    } else {
      over = "Correction " + (n - k) + " of " + Math.min(FIXES, STEP.fixes.all.length) + ", biggest first"; title = capital(c.name);
      body = '<div class="walk-two"><div>' + askedWords(c.asked, H, A).map(function (w) {
          return '<p class="walk-ask"><b>' + (w.yes == null ? "?" : w.yes ? "Yes" : "No") + "</b><span>" + esc(w.q) + (w.fact ? "<small>" + esc(w.fact) + "</small>" : "") + "</span></p>"; }).join("") +
        '</div><div><p class="walk-why"><b>What it does</b> ' + esc("In past games with answers like these, the home team" + (H === T ? "" : ", here " + H + ",") + " won " + (Math.abs(d) < 2 ? "a bit " : "") + (c.push > 0 ? "more" : "less") + " often than the model had said so far. " + moveWord(stepChance(n - 1), stepChance(n), T)) + "</p>" +
        '<p class="walk-more">' + (c.times === 1 ? "One" : c.times) + " of the " + STEP.path.steps.length + " small steps " + (c.times === 1 ? "starts" : "start") + " with this." + (c.times > 1 ? ' <button type="button" class="link-btn" data-help="Why it repeats">Why does it ask again?</button>' : "") + "</p></div></div>";
    }
  }
  return '<p class="walk-over">' + esc(over) + '</p><div class="walk-head"><h4>' + esc(title) + '</h4><span class="walk-now">' + (d == null ? "" : "<em>" + signedPoints(d) + "</em>") + "<b>" + stepChance(n).toFixed(1) + "%</b></span></div>" + body;
}
function setStep(n, g) {
  var k = STEP.path.first.length, last = stepLast(), plot = $("steps-plot"), mark = $("steps-mark"), later = $("walk-later");
  STEP.n = n = n == null || n < 0 ? null : Math.min(last, Math.round(n));
  mark.style.display = n == null ? "none" : "";
  if (n == null) later.setAttribute("width", 0);
  else {
    var now = stepChance(n), at = STEP.x(n);
    mark.setAttribute("class", now < 50 ? "theirs" : "mine");
    mark.firstChild.setAttribute("x1", at); mark.firstChild.setAttribute("x2", at);
    mark.lastChild.setAttribute("cx", at); mark.lastChild.setAttribute("cy", STEP.y(now));
    later.setAttribute("x", at); later.setAttribute("width", Math.max(0, STEP.x(last) - at));
    plot.setAttribute("aria-valuenow", n);
    plot.setAttribute("aria-valuetext", (n > k ? "Correction " + (n - k) : n ? STEP.words[n - 1][0] : "Start") + ", " + shortName(g.team) + " " + now.toFixed(1) + "%");
  }
  document.querySelectorAll("[data-move]").forEach(function (b) { b.classList.toggle("is-on", n != null && +b.dataset.move === Math.min(n, k + 1)); });
  document.querySelector('[data-step="-1"]').disabled = n == null; document.querySelector('[data-step="1"]').disabled = n === last;
  $("walk-text").innerHTML = walkText(n, g);
}
function stopWalk() {
  clearTimeout(STEP.playing); STEP.playing = null;
  if ($("walk-play")) $("walk-play").textContent = "Play";
}
/* Play: from stop to stop, with time to read. */
function playWalk(g) {
  var k = STEP.path.first.length, last = stepLast(), plot = $("steps-plot");
  STEP.n = STEP.n == null || STEP.n >= last ? -1 : STEP.n;
  $("walk-play").textContent = "Pause";
  (function next() {
    if (!plot.isConnected) { STEP.playing = null; return; }
    var n = STEP.n + 1;
    STEP.playing = setTimeout(next, n <= k ? 3000 : 5000);
    if (n === last) stopWalk();
    setStep(n, g);
  })();
}
function bindSteps(g) {
  var plot = $("steps-plot"), text = $("walk-text"), down = false, box = document.querySelector(".walk");
  stopWalk(); drawSteps(g);
  plot.querySelector(".path-draw").classList.add("walk-in");
  setStep(null, g);
  function go(n) { stopWalk(); setStep(n, g); }
  function at(e) {
    var r = plot.getBoundingClientRect(), a = STEP.x(0), b = STEP.x(stepLast());
    go(stepFrom((e.clientX - r.left - a) / (b - a)));
  }
  plot.addEventListener("pointerdown", function (e) { down = true; plot.setPointerCapture(e.pointerId); at(e); });
  plot.addEventListener("pointermove", function (e) { if (down) at(e); });
  ["pointerup", "pointercancel"].forEach(function (k) { plot.addEventListener(k, function () { down = false; }); });
  function by(d) { go(STEP.n == null ? (d > 0 ? 0 : null) : STEP.n + d); }
  plot.addEventListener("keydown", function (e) {
    var d = { ArrowRight: 1, ArrowUp: 1, ArrowLeft: -1, ArrowDown: -1 }[e.key];
    if (d) { e.preventDefault(); by(d); }
  });
  text.addEventListener("click", function (e) { var b = e.target.closest("[data-help]"); if (b) { stopWalk(); openHelp(b.dataset.help); } });
  $("walk-play").addEventListener("click", function () { if (STEP.playing) stopWalk(); else playWalk(g); });
  box.querySelectorAll("[data-move]").forEach(function (b) { b.addEventListener("click", function () { go(+b.dataset.move); }); });
  box.querySelectorAll("[data-step]").forEach(function (b) { b.addEventListener("click", function () { by(+b.dataset.step); }); });
}
window.addEventListener("resize", function () {
  var plot = $("steps-plot"), g = plot && selectedGame();
  if (!g || !plot.firstChild || +plot.firstChild.getAttribute("width") === plot.clientWidth) return;
  drawSteps(g);
  if (STEP.n != null) setStep(STEP.n, g);
});
function forceMoreText(n) {
  return state.allFactors ? "Show only the biggest" : n === 1 ? "Show 1 smaller one" : "Show the " + n + " smaller ones";
}
function bindForce(el) {
  var mouse = window.matchMedia("(hover:hover)").matches, open = null;
  el.querySelectorAll(".force-row").forEach(function (b) {
    function show() {
      var tip = $("force-tip");
      tip.hidden = false;
      tip.innerHTML = "<strong>" + esc(b.dataset.title) + "</strong> " + esc(b.dataset.tip) + "<small>" + esc(b.dataset.model) +
        '<span class="wide-only"> ' + esc(b.dataset.meaning) + "</span></small>";
    }
    if (mouse) { b.addEventListener("mouseenter", show); b.addEventListener("focus", show); }
    b.addEventListener("click", function () {
      if (mouse) return show();
      var again = open === b; open = again ? null : b; /* on a touch screen a second tap closes it */
      if (again) $("force-tip").hidden = true; else show();
    });
  });
  var more = $("force-more");
  if (more) more.addEventListener("click", function () {
    state.allFactors = !state.allFactors;
    $("force").classList.toggle("force-all", state.allFactors);
    more.setAttribute("aria-expanded", state.allFactors);
    more.textContent = forceMoreText(+more.dataset.n);
  });
}

/* ----- League, Model tab ----- */
function modelHtml() {
  return '<div id="model-body"><p class="muted">Loading…</p></div>';
}
function loadModelCard() {
  var seq = renderSeq;
  fetchJSON(WIN_BASE + "model-card.json", 15000).then(function (c) {
    if (seq !== renderSeq || !$("model-body")) return;
    var A = c.all, N = c.this_season, S = c.seasons;
    function pct(v) { return fmt(100 * v) + "%"; }
    var h = '<section class="card"><div class="totals model-totals">' +
      [["Picked the winner", pct(A.right), "In " + fmtInt(A.games) + " games it had never seen, " + A.label],
       ["Always picking the stronger team", pct(A.stronger), "By Elo. Always the home team: " + pct(A.home)],
       ["This season so far", pct(N.right), "Of " + fmtInt(N.games) + " games. The stronger team won " + pct(N.stronger)]]
      .map(function (d) { return '<div class="total"><span class="total-label">' + d[0] +
        '</span><strong class="total-figure">' + d[1] + "</strong><small>" + d[2] + "</small></div>"; })
      .join("") + "</div></section>";
    h += '<div class="stretch-two"><section class="card"><h3>When it says 65%, is it 65%?</h3>' +
      '<p class="note">' + A.label + ", games grouped by the home team's win chance.</p>" +
      '<div class="cal-row cal-headrow"><span>Model said</span><span></span><span>Home won</span></div>' +
      c.calibration.map(function (b) {
        return '<div class="cal-row"><span>' + pct(b.said) + "<small>" + fmtInt(b.games) + " games</small></span>" +
          '<span class="cal-track"><i class="cal-said" style="left:' + 100 * b.said + '%"></i>' +
          '<i class="cal-was" style="left:' + 100 * b.was + '%"></i></span><strong>' + pct(b.was) + "</strong></div>";
      }).join("") + '<p class="chart-key"><span><i class="cal-key-said"></i>Model said</span>' +
      '<span><i class="cal-key-was"></i>What happened</span></p></section>';
    h += '<section class="card"><h3>What the model learns from</h3>' +
      '<p class="note">How well each version separates winners from losers. 50 is a coin flip, 100 is perfect.</p>' +
      c.versions.map(function (v) {
        return '<div class="ver-row"><span>' + esc(v.name) + '</span><span class="factor-track"><i class="bar-mine" style="width:' +
          Math.max(1, (100 * v.auc - 50) * 2) + '%"></i></span><strong>' + fmt(100 * v.auc) + "</strong></div>";
      }).join("") + '<p class="model-point">On its own, the schedule is close to a coin flip. ' +
      "It matters for how tired a team is, but it rarely decides who wins.</p></section></div>";
    /* season by season, on a line from 50 to 75% */
    var at = function (v) { return (Math.max(0, Math.min(25, 100 * v - 50)) * 4).toFixed(1); };
    var best = Math.max.apply(null, S.map(function (x) { return x.right; })), worst = Math.min.apply(null, S.map(function (x) { return x.right; }));
    h += '<section class="card"><h3>Season by season</h3>' +
      '<p class="note">How often it picked the winner. Each season was predicted by a model that had only seen the seasons before it.</p>' +
      '<div class="cal-row cal-headrow"><span>Season</span><span class="cal-axis"><em>50%</em><em>75%</em></span><span>Model</span></div>' +
      S.concat([N]).map(function (x) {
        return '<div class="cal-row"><span>' + esc(x.label) + "<small>" + fmtInt(x.games) + ' games</small></span><span class="cal-track">' +
          '<i class="cal-said" style="left:' + at(x.stronger) + '%"></i><i class="cal-was" style="left:' + at(x.right) + '%"></i></span><strong>' + pct(x.right) +
          '</strong><span class="sr-only">the stronger team ' + pct(x.stronger) + "</span></div>";
      }).join("") + '<p class="chart-key"><span><i class="cal-key-was"></i>Model</span>' +
      '<span><i class="cal-key-said"></i>Always the stronger team</span></p>' +
      '<p class="note">A season can be kind or not: from ' + pct(worst) + " to " + pct(best) + ". One season says little, all of them say more.</p></section>";
    h += '<section class="card"><h3>The model, in plain terms</h3>' +
      '<p><strong>Type:</strong> two parts. A logistic regression makes a first estimate from four things: ' +
      'team strength, the players available, scoring margins and back-to-backs. Then XGBoost, a gradient-boosted decision-tree model, ' +
      'corrects it a little in 250 small steps, so that no single question decides too much. Both learn from past games what tended to go with a home win.</p>' +
      '<p><strong>Players:</strong> each one has a value, from his box scores this season and last and from how his team did when he played in the last two years. ' +
      'The model adds up the values of the players available, by their usual minutes.</p>' +
      '<p><strong>Predicts:</strong> the home team\'s chance of winning, shown as win chance for both ' +
      'teams adding to 100. Only each team\'s next game and games already played; never a later game. ' +
      'Once a game starts, its number is frozen.</p>' +
      '<p><strong>Inputs, all known before tip-off:</strong> team strength (model Elo carried over ' +
      'from last season, win percentage, recent form and scoring margin), who is listed out, how ' +
      'many minutes they usually play and how good the available players are, and the schedule for both teams: rest, travel, time-zone shift, ' +
      'games in the previous 7 and 14 days, back-to-backs, 3-in-4 and 4-in-6, altitude and neutral site.</p>' +
      '<p><strong>Does not use:</strong> betting lines, player tracking, or anything from the game itself. ' +
      'The arrows under Biggest factors on the Game screen are SHAP values: how much each of the 12 largest factors pushed ' +
      'this game\'s chance up or down.</p></section>';
    h += '<section class="card"><h3>How it works</h3><p>The model has studied every game from ' +
      esc(c.train) + ". For each new game it looks at team strength, who can play and how good they are, and the schedule, and gives " +
      "a win chance for each team's next game only. It updates seven times a day, more often towards tip-off, because teams keep changing their injury report. " +
      "Who is out comes from the last version of the NBA's official report for each game. If a team has not sent one yet, the model uses the list of its last game. " +
      "It does not know about trades until results show them. Weights do not change it.</p>" +
      '<p class="note">Updated ' + madeLabel(c.made) + '. <a href="https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier" ' +
      'target="_blank" rel="noopener">Code and method</a></p></section>';
    $("model-body").innerHTML = h;
  }).catch(function () {
    if (seq !== renderSeq || !$("model-body")) return;
    $("model-body").innerHTML = '<section class="card"><p>The model page could not be loaded.</p>' +
      '<button type="button" class="btn" id="model-retry">Try again</button></section>';
    $("model-retry").addEventListener("click", renderScreen);
  });
}

/* ----- Team screen ----- */
function teamMonths(rows) {
  var months = {};
  rows.filter(countsRegular).forEach(function (r) {
    var m = r.game_date_local.slice(0, 7);
    (months[m] = months[m] || []).push(r.index);
  });
  return Object.keys(months).sort().map(function (m) {
    var vals = months[m];
    return { key: m, label: monthName(parseDate(m + "-01")).slice(0, 3),
      avg: vals.reduce(function (a, b) { return a + b; }, 0) / vals.length,
      games: vals.length };
  });
}
/* One bar per game, 0 to 100, in the colours of the tiles. The line is
   the average of the last games, the squares below are the tired nights. */
function trendSvg(rows, opts) {
  opts = opts || {};
  if (!rows.length) return "";
  /* Drawn at phone width on a phone, so that the labels keep their size;
     export passes width 760. */
  var W = opts.width || (window.innerWidth < 700 ? 380 : 760);
  var H = 300, padL = 32, padR = 6, padT = 40, padB = 48, slot = (W - padL - padR) / rows.length;
  function X(i) { return padL + (i + 0.5) * slot; }
  function Y(v) { return padT + (100 - v) / 100 * (H - padT - padB); }
  var h = "";
  [0, 25, 50, 75, 100].forEach(function (v) {
    h += '<line x1="' + padL + '" y1="' + Y(v) + '" x2="' + (W - padR) + '" y2="' + Y(v) +
      '" class="chart-grid"/><text x="' + (padL - 7) + '" y="' + (Y(v) + 4) +
      '" text-anchor="end" class="svg-label">' + v + "</text>";
  });
  var bottom = H - padB;
  if (state.month) {
    var inMonth = rows.map(function (r, i) { return r.game_date_local.slice(0, 7) === state.month ? i : -1; })
      .filter(function (i) { return i >= 0; });
    if (inMonth.length)
      h += '<rect x="' + (X(inMonth[0]) - slot / 2).toFixed(1) + '" y="' + padT + '" width="' +
        (inMonth.length * slot).toFixed(1) + '" height="' + (bottom - padT) + '" class="chart-month"/>';
  }
  var gap = slot > 6 ? 1.5 : 0.8;
  rows.forEach(function (r, i) {
    var y = Math.min(Y(r.index), bottom - 2), x = X(i) - slot / 2 + gap / 2, w = slot - gap;
    h += '<rect x="' + x.toFixed(1) + '" y="' + y.toFixed(1) + '" width="' + w.toFixed(1) + '" height="' +
      (bottom - y).toFixed(1) + '" fill="' + tileColor(r.index) + '"/>';
    if (isTired(r.profile))
      h += '<rect x="' + x.toFixed(1) + '" y="' + (bottom + 5) + '" width="' + w.toFixed(1) + '" height="7" class="chart-tired"/>';
  });
  function line(field) {
    return rows.map(function (r, i) { return r[field] > 0 ? X(i).toFixed(1) + "," + Y(r[field]).toFixed(1) : null; })
      .filter(Boolean).join(" ");
  }
  if (state.opponents) h += '<polyline points="' + line("oppMovIndex") + '" class="chart-opp"/>';
  h += '<polyline points="' + line("movIndex") + '" class="chart-team"/>';
  /* the games at 80 and up carry their number */
  var lastHot = -99;
  rows.forEach(function (r, i) {
    if (r.index < HOT || X(i) - lastHot < 18) return;
    lastHot = X(i);
    h += '<text x="' + X(i).toFixed(1) + '" y="' + (Y(r.index) - 5).toFixed(1) + '" text-anchor="middle" class="svg-strong">' + r.index + "</text>";
  });
  /* the hardest run of games: a line above the bars, with its name */
  var hiIdx = -1, hiVal = 0;
  rows.forEach(function (r, i) { if (r.movIndex > hiVal) { hiVal = r.movIndex; hiIdx = i; } });
  if (hiIdx >= 0) {
    var x1 = X(Math.max(0, hiIdx - state.rolling + 1)) - slot / 2, x2 = X(hiIdx) + slot / 2;
    var words = "Hardest " + state.rolling + " games", half = words.length * 3.5;
    h += '<path d="M' + x1.toFixed(1) + " 22v-5H" + x2.toFixed(1) + 'v5" class="chart-peak"/><text x="' +
      Math.max(padL + half, Math.min(W - padR - half, (x1 + x2) / 2)).toFixed(1) +
      '" y="12" text-anchor="middle" class="svg-label">' + words + "</text>";
  }
  var todayMs = parseDate(todayIso());
  var todayIdx = rows.findIndex(function (r) { return r._ms >= todayMs; });
  if (todayIdx >= 0 && rows[0]._ms <= todayMs) {
    var tx0 = X(todayIdx) - slot / 2;
    h += '<line x1="' + tx0.toFixed(1) + '" y1="' + (padT - 12) + '" x2="' + tx0.toFixed(1) + '" y2="' + bottom +
      '" class="chart-today"/><text x="' + (tx0 + (tx0 > W - 60 ? -5 : 5)).toFixed(1) + '" y="' + (padT - 3) + '"' +
      (tx0 > W - 60 ? ' text-anchor="end"' : "") + ' class="svg-label">Today</text>';
  }
  var seen = {}, lastX = -999;
  rows.forEach(function (r, i) {
    var m = r.game_date_local.slice(0, 7);
    if (seen[m]) return; seen[m] = 1;
    if (X(i) - lastX < 36) return;
    lastX = X(i);
    h += '<text x="' + (X(i) - slot / 2).toFixed(1) + '" y="' + (H - 10) + '" class="svg-label">' + monthName(r._ms).slice(0, 3) + "</text>";
  });
  h += '<rect id="bar-pick" class="chart-pick" x="0" y="' + padT + '" width="' + slot.toFixed(1) + '" height="' + (bottom - padT) + '" visibility="hidden"/>';
  return '<svg class="chart-svg" id="trend-chart" viewBox="0 0 ' + W + " " + H + '" data-left="' + padL + '" data-slot="' + slot + '" aria-hidden="true">' + h + "</svg>";
}
function barText(r) {
  return fmtDate(r.game_date_local) + ", " + fixtureLabel(r) + ". Density " + r.index + ", " + restLabel(r).toLowerCase() +
    (isTired(r.profile) ? " (tired)" : "") + ".";
}
/* Pointing at a bar, dragging a finger or the arrow keys pick a game. A
   mouse click or Enter opens it; on a touch screen the button does. */
function bindBars(rows) {
  var box = $("season-bars"), svg = $("trend-chart"), read = $("bar-read"), at = -1;
  if (!box || !svg) return;
  var mouse = window.matchMedia("(hover:hover)").matches, left = +svg.dataset.left, slot = +svg.dataset.slot;
  function pick(i) {
    at = Math.max(0, Math.min(rows.length - 1, i));
    var r = rows[at], mark = $("bar-pick");
    mark.setAttribute("x", (left + at * slot).toFixed(1)); mark.setAttribute("visibility", "visible");
    box.setAttribute("aria-valuenow", at + 1); box.setAttribute("aria-valuetext", barText(r));
    read.innerHTML = "<span>" + esc(barText(r)) + '</span><button type="button" class="link-btn" id="bar-open">Open game ›</button>';
    $("bar-open").addEventListener("click", open);
  }
  function open() { if (at >= 0) openGame(state.team, rows[at].game_date_local); }
  function under(e) {
    var q = svg.getBoundingClientRect();
    return Math.floor(((e.clientX - q.left) / q.width * svg.viewBox.baseVal.width - left) / slot);
  }
  box.addEventListener("pointermove", function (e) { var i = under(e); if (i !== at) pick(i); });
  box.addEventListener("pointerdown", function (e) { pick(under(e)); });
  box.addEventListener("click", function () { if (mouse) open(); });
  box.addEventListener("keydown", function (e) {
    var from = at < 0 ? Math.max(0, rows.findIndex(function (r) { return r._ms >= parseDate(todayIso()); })) : at;
    var to = { ArrowRight: at < 0 ? from : from + 1, ArrowLeft: at < 0 ? from : from - 1, Home: 0, End: rows.length - 1 }[e.key];
    if (to != null) { e.preventDefault(); pick(to); }
    else if (e.key === "Enter") open();
  });
}
function calendarHtml(rows) {
  var month = state.month;
  if (!month) {
    var todayM = todayIso().slice(0, 7);
    var keys = teamMonths(rows).map(function (m) { return m.key; });
    month = keys.indexOf(todayM) >= 0 ? todayM : keys[keys.length - 1];
  }
  var first = parseDate(month + "-01");
  var start = first - ((new Date(first).getUTCDay() + 6) % 7) * 86400000;
  var byDate = {};
  rows.forEach(function (r) { byDate[r.game_date_local] = r; });
  var h = '<div class="cal-head"><strong>' + monthName(first) + " " + month.slice(0, 4) +
    '</strong><span class="muted">Blue is easier, red harder. B2B marks the second night. ' +
    "Today has the dark outline.</span></div>";
  h += '<div class="cal-grid" role="grid" aria-label="Calendar for ' +
    esc(monthName(first)) + '">' +
    ["Mon","Tue","Wed","Thu","Fri","Sat","Sun"].map(function (d) {
      return '<span class="cal-dow">' + d + "</span>"; }).join("");
  for (var i = 0; i < 42; i++) {
    var ms = start + i * 86400000;
    var iso = new Date(ms).toISOString().slice(0, 10);
    if (i >= 35 && iso.slice(0, 7) !== month) break;
    var r = byDate[iso];
    var inMonth = iso.slice(0, 7) === month;
    if (!r) {
      h += '<span class="cal-cell' + (inMonth ? "" : " cal-out") +
        (iso === todayIso() ? " cal-today" : "") + '"><small>' +
        new Date(ms).getUTCDate() + "</small></span>";
    } else {
      var b2b = r.profile === "B2B" || r.profile === "3IN4-B2B";
      h += '<button type="button" class="cal-cell cal-game' +
        (inMonth ? "" : " cal-out") + (iso === todayIso() ? " cal-today" : "") +
        '" data-open-game="' + iso + '" style="background:' + tileColor(r.index) +
        '" title="' + esc(fmtDate(iso) + " " + fixtureLabel(r) + " · density " + r.index) +
        '"><small>' + new Date(ms).getUTCDate() + "</small><strong>" +
        (r.is_home ? "" : "at ") + esc(r.opponent) + "</strong><span>" + r.index +
        (b2b ? " B2B" : "") + "</span>" +
        (cupLabel(r) ? '<span class="cal-cup">' + esc(cupLabel(r) === "Play-in" ? "Play-in" : "Cup") + "</span>" : "") +
        "</button>";
    }
  }
  return h + "</div>";
}
function shortRestLabel(profile, isOpener) {
  if (isOpener) return "Opener";
  return { "3IN4-B2B":"3 in 4 + B2B", "3IN4":"3 in 4", "B2B":"Back-to-back",
    "1":"1 rest day", "2":"2 rest days", "3+":"3+ rest days" }[profile] ||
    PROFILE_LABEL[profile] || profile || "—";
}
function scheduleTableHtml(rows) {
  var shown = rows.slice();
  if (state.month)
    shown = shown.filter(function (r) { return r.game_date_local.slice(0, 7) === state.month; });
  if (state.tableFilter === "Upcoming")
    shown = shown.filter(function (r) { return r.score_for == null && r._ms >= parseDate(todayIso()); });
  else if (state.tableFilter === "Back-to-backs")
    shown = shown.filter(function (r) { return r.profile === "B2B" || r.profile === "3IN4-B2B"; });
  else if (state.tableFilter === DENSE + " and up")
    shown = shown.filter(function (r) { return r.index >= DENSE; });
  if (state.tableSearch) {
    var q = state.tableSearch.toLowerCase();
    shown = shown.filter(function (r) {
      return (TEAM_NAME[r.opponent] + " " + r.opponent).toLowerCase().indexOf(q) >= 0;
    });
  }
  if (state.tableSort) {
    var key = state.tableSort.key, dir = state.tableSort.dir;
    shown.sort(function (a, b) {
      var x = key === "date" ? a._ms : a[key], y = key === "date" ? b._ms : b[key];
      if (x == null) return 1; if (y == null) return -1;
      return (x - y) * dir;
    });
  }
  function th(key, label) {
    var active = state.tableSort && state.tableSort.key === key;
    return '<th><button type="button" class="th-sort" data-table-sort="' + key +
      '" aria-label="Sort by ' + esc(label) + '">' + esc(label) +
      (active ? (state.tableSort.dir > 0 ? " ▲" : " ▼") : "") + "</button></th>";
  }
  var h = '<div class="table-tools"><label class="sr-only" for="table-search">Search a team</label>' +
    '<input type="search" id="table-search" placeholder="Search a team" value="' +
    esc(state.tableSearch) + '">' +
    segHtml("table-filter", [["All","All"],["Upcoming","Upcoming"],
      ["Back-to-backs","Back-to-backs"],[DENSE + " and up",DENSE + " and up"]], state.tableFilter) +
    '<span class="muted">' + shown.filter(countsRegular).length + " games" +
    extraGamesLabel(shown) + "</span></div>";
  h += '<div class="table-wrap tall"><table class="data schedule-table"><thead><tr>' +
    th("date","Date") + "<th>Game</th><th>Result</th><th>Rest</th><th>Their rest</th>" +
    th("difficulty","Difficulty") + th("index","Density") + th("movIndex","Average") +
    "</tr></thead><tbody>";
  h += shown.map(function (r) {
    return '<tr><td class="nowrap">' + fmtDate(r.game_date_local) + "</td>" +
      '<td><button type="button" class="link-btn" data-open-game="' + r.game_date_local +
      '" title="' + esc(fixtureLabel(r)) + '">' +
      esc((r.is_home ? "vs " : "at ") + shortName(r.opponent)) + "</button>" +
      cupTag(r) + "</td>" +
      "<td>" + esc(resultLabel(r)) + "</td>" +
      "<td>" + esc(shortRestLabel(r.profile, r.isOpener)) + "</td>" +
      "<td>" + esc(r.oppProfile ? shortRestLabel(r.oppProfile) : "—") + "</td>" +
      "<td>" + r.difficulty + "</td>" +
      '<td class="density-cell" style="background:' + tileColor(r.index) + '">' + r.index + "</td>" +
      "<td>" + (r.movIndex > 0 ? fmt(r.movIndex, 1) : "—") + "</td></tr>";
  }).join("");
  if (!shown.length)
    h += '<tr><td colspan="8" class="empty-state">No games match. Clear the search or the month.</td></tr>';
  return h + "</tbody></table></div>";
}
function totalsHtml(rows) {
  var sums = allSummaries();
  var mine = sums[state.team];
  var defs = [
    ["Season density", "avgIndex", fmt(mine.avgIndex, 1), 1],
    ["Back-to-backs", "b2b", mine.b2b, 0],
    ["Three games in four days", "threeInFour", mine.threeInFour, 0],
    ["Two or more days less rest", "restDeficit2", mine.restDeficit2, 0],
    ["Travel", "travelKm", fmtInt(mine.travelKm) + " km", 0]
  ];
  var ranks = leagueRanks();
  var myRank = (ranks.filter(function (x) { return x.team === state.team; })[0] || {}).rank;
  return '<div class="totals">' + defs.map(function (d) {
    var vals = TEAMS.map(function (t) { return sums[t[0]] ? sums[t[0]][d[1]] : null; })
      .filter(function (v) { return v != null; });
    var lo = Math.min.apply(null, vals), hi = Math.max.apply(null, vals);
    var med = median(vals), val = mine[d[1]];
    var pct = hi > lo ? 100 * (val - lo) / (hi - lo) : 50;
    var medPct = hi > lo ? 100 * (med - lo) / (hi - lo) : 50;
    var rank = 1 + vals.filter(function (v) { return v > val; }).length;
    var note;
    if (d[1] === "avgIndex")
      note = ordinal(myRank) + " of 30. League " + fmt(lo, 1) + " to " + fmt(hi, 1) +
        ", median " + fmt(med, 1) + ".";
    else if (d[1] === "travelKm")
      note = ordinal(rank) + " of 30. League " + fmtInt(lo) + " to " + fmtInt(hi) + " km.";
    else if (d[1] === "restDeficit2")
      note = "Games where the opponent had more rest. League " + lo + " to " + hi + ".";
    else
      note = "League " + lo + " to " + hi + ", median " + fmt(med, med % 1 ? 1 : 0) + ".";
    return '<div class="total"><span class="total-label">' + esc(d[0]) + "</span>" +
      '<strong class="total-figure">' + esc(d[2]) + "</strong>" +
      '<span class="scale" role="img" aria-label="' + esc(d[0] + " " + d[2] +
        ", league range " + fmt(lo, d[3]) + " to " + fmt(hi, d[3])) + '">' +
      '<i class="scale-line"></i><i class="scale-median" style="left:' + medPct + '%"></i>' +
      '<i class="scale-dot" style="left:' + pct + '%"></i></span>' +
      '<small>' + esc(note) + "</small></div>";
  }).join("") + "</div>";
}
/* Team: the nights when only one of the two teams is tired. */
function tiredFreshHtml(rows) {
  var name = shortName(state.team);
  var all = nightCounts(rows, "all"), left = nightCounts(rows, "left"), past = nightCounts(rows, "played");
  var over = !rows.some(function (r) { return countsRegular(r) && r.outcome == null; });
  function side(kind, text) {
    var list = (over ? past : left)[kind + "Rows"];
    var show = list.length > 5 ? 4 : 5;
    function chip(r) {
      return '<button type="button" class="tf-chip" data-open-game="' + r.game_date_local + '"><strong>' +
        dayMonth(r.game_date_local) + "</strong> " + (r.is_home ? "vs " : "at ") + esc(shortName(r.opponent)) + "</button>";
    }
    return '<div class="tf-side tf-side-' + kind + '"><p class="tf-figure"><strong>' + list.length + "</strong><span>" +
      (over ? "nights " : list.length === 1 ? "night to come " : "nights to come ") + "as the only " + kind + " team<small>" + text +
      (over ? "" : " So far: " + past[kind] + ".") + "</small></span></p>" +
      (list.length ? '<div class="tf-chips">' + list.slice(0, show).map(chip).join("") + "</div>" : "") +
      (list.length > show ? '<details class="listed-month"><summary>Show the other ' + (list.length - show) +
        '</summary><div class="tf-chips">' + list.slice(show).map(chip).join("") + "</div></details>" : "") + "</div>";
  }
  var pts = Math.round(all.points);
  return '<div class="block-head"><h3>Tired against fresh</h3>' +
    '<button type="button" class="link-btn" id="open-luck">Compare all 30 teams ›</button></div>' +
    '<p class="note tf-line">' + tfTag("tired") + " played the day before. " + tfTag("fresh") +
      " had a day off. The schedule hurts most when only one team is tired.</p>" +
    '<div class="tf-sides">' + side("tired", esc(name) + " played the day before, the other team had a day off.") +
    side("fresh", "The other team played the day before, " + esc(name) + " had a day off.") + "</div>" +
    '<p class="note">Over the whole season that makes ' + all.tired + " tired nights and " + all.fresh + " fresh ones, worth about " +
    (pts === 0 ? "nothing either way" : signed(pts) + (Math.abs(pts) === 1 ? " point" : " points") + " to " + esc(name)) + ".</p>";
}
function restResultsHtml(rows) {
  rows = rows.filter(countsRegular);
  var head = '<div class="block-head"><h3>Rest and results</h3>' +
    segHtml("rest-view", [["summary","Summary"],["matrix","By their rest"]], state.restView) +
    "</div>";
  if (state.restView === "matrix") {
    var h = head + '<div class="table-wrap"><table class="data matrix"><thead><tr><th>' +
      esc(shortName(state.team)) + " / them</th>" +
      PROFILES.map(function (p) { return "<th>" + esc(PROFILE_LABEL[p]) + "</th>"; }).join("") +
      "</tr></thead><tbody>";
    h += PROFILES.map(function (p) {
      return "<tr><th>" + esc(PROFILE_LABEL[p]) + "</th>" + PROFILES.map(function (q) {
        var games = rows.filter(function (r) {
          return r.profile === p && r.oppProfile === q && r.outcome; });
        if (!games.length) return '<td class="matrix-blank"></td>';
        var w = games.filter(function (r) { return r.outcome === "W"; }).length;
        return "<td>" + w + "-" + (games.length - w) + "</td>";
      }).join("") + "</tr>";
    }).join("");
    var played = rows.filter(function (r) { return r.outcome; }).length;
    return h + '</tbody></table></div><p class="note">' + played +
      " games played. Too few to prove anything.</p>";
  }
  var counts = PROFILES.map(function (p) {
    return rows.filter(function (r) { return r.profile === p; }).length; });
  var cmax = Math.max.apply(null, counts.concat([1]));
  var h2 = head + '<div class="rest-rows"><div class="rest-row rest-head"><span>Rest before</span>' +
    "<span></span><span>All</span><span>So far</span></div>";
  h2 += PROFILES.map(function (p, i) {
    var playedGames = rows.filter(function (r) { return r.profile === p && r.outcome; });
    var w = playedGames.filter(function (r) { return r.outcome === "W"; }).length;
    var wl = playedGames.length ? w + " to " + (playedGames.length - w) : "none yet";
    var hard = p === "3IN4-B2B" || p === "3IN4" || p === "B2B";
    return '<div class="rest-row"><span>' + esc(PROFILE_LABEL[p]) + "</span>" +
      '<span class="rest-track"><i class="' + (hard ? "bar-hard" : "bar-easy") +
      '" style="width:' + Math.round(100 * counts[i] / cmax) + '%"></i></span>' +
      "<strong>" + counts[i] + "</strong><span>" + wl + "</span></div>";
  }).join("");
  [["Home", true], ["Away", false]].forEach(function (loc) {
    var games = rows.filter(function (r) { return r.is_home === loc[1]; });
    var playedGames = games.filter(function (r) { return r.outcome; });
    var w = playedGames.filter(function (r) { return r.outcome === "W"; }).length;
    h2 += '<div class="rest-row rest-loc"><span>' + loc[0] + "</span><span></span>" +
      "<strong>" + games.length + "</strong><span>" +
      (playedGames.length ? w + " to " + (playedGames.length - w) : "none yet") +
      "</span></div>";
  });
  var played2 = rows.filter(function (r) { return r.outcome; }).length;
  return h2 + '</div><p class="note">' + played2 +
    " games played. Too few to prove anything.</p>";
}
function againstLastHtml(rows) {
  var holder = '<div class="block-head"><h3>Against last season</h3></div>' +
    '<div id="against-last"><p class="muted">Loading last season…</p></div>';
  var seq = renderSeq, team = state.team, season = state.season;
  var wKey = weightsKey() + "|" + state.rolling;
  function stillCurrent() {
    return seq === renderSeq && team === state.team &&
      season === state.season && wKey === weightsKey() + "|" + state.rolling;
  }
  setTimeout(function () {
    var el = $("against-last");
    if (!el || !stillCurrent()) return;
    loadPrevSeason().then(function (prev) {
      var el2 = $("against-last"); if (!el2 || !stillCurrent()) return;
      var cur = seasonSummary(rows);
      var old = seasonSummary((prev.byTeam[team] || []).slice());
      if (!cur || !old) { el2.innerHTML = '<p class="muted">Not enough data.</p>'; return; }
      function per82(v, g) { return Math.round(10 * v * 82 / Math.max(1, g)) / 10; }
      var metrics = [
        ["Average density", cur.avgIndex, old.avgIndex, 1,
          fmt(cur.avgIndex, 1) + " now, " + fmt(old.avgIndex, 1) + " last season"],
        ["Back-to-backs", per82(cur.b2b, cur.games), per82(old.b2b, old.games), 1,
          cur.b2b + " now, " + fmt(per82(old.b2b, old.games), 1) + " last season"],
        ["Three games in four days", per82(cur.threeInFour, cur.games),
          per82(old.threeInFour, old.games), 1,
          cur.threeInFour + " now, " + fmt(per82(old.threeInFour, old.games), 1) + " last season"],
        ["Two or more days less rest", per82(cur.restDeficit2, cur.games),
          per82(old.restDeficit2, old.games), 1,
          cur.restDeficit2 + " now, " + fmt(per82(old.restDeficit2, old.games), 1) + " last season"],
        ["Travel per game", Math.round(cur.travelKm / Math.max(1, cur.games)),
          Math.round(old.travelKm / Math.max(1, old.games)), 0,
          fmtInt(cur.travelKm / Math.max(1, cur.games)) + " km now, " +
          fmtInt(old.travelKm / Math.max(1, old.games)) + " km last season"]
      ];
      var easier = metrics.filter(function (m) { return m[1] < m[2]; }).length;
      var harder = metrics.filter(function (m) { return m[1] > m[2]; }).length;
      var lead = easier > harder ? "Slightly easier on most counts."
        : harder > easier ? "Slightly harder on most counts." : "About the same as last season.";
      el2.innerHTML = '<p class="note">' + lead + "</p>" + metrics.map(function (m) {
        var d = Math.round(10 * (m[1] - m[2])) / 10;
        var cls = d > 0 ? "change-hard" : d < 0 ? "change-easy" : "";
        return '<div class="hist-row"><span><strong>' + esc(m[0]) + "</strong><small>" +
          esc(m[4]) + '</small></span><strong class="' + cls + '">' +
          (d > 0 ? "+" : "") + fmt(d, m[3]) + (m[0] === "Travel per game" ? " km" : "") +
          "</strong></div>";
      }).join("") + '<p class="note">Counts are per 82 games. Last season finished ' +
        old.wins + "-" + old.losses + ".</p>";
    }).catch(function (e) {
      var el2 = $("against-last");
      if (!stillCurrent()) return;
      if (el2) el2.innerHTML = '<p class="muted">Last season unavailable: ' +
        esc(e.message) + ' <button type="button" class="link-btn" id="retry-prev">Try again</button></p>';
      var b = $("retry-prev");
      if (b) b.addEventListener("click", function () { renderScreen(); });
    });
  }, 0);
  return holder;
}
function renderTeam(el) {
  var rows = teamRows();
  if (!rows.length) {
    el.innerHTML = '<div class="card"><h2>No games for this team and season.</h2></div>';
    return;
  }
  var sums = allSummaries(), mine = sums[state.team];
  var ranks = leagueRanks();
  var myRank = (ranks.filter(function (x) { return x.team === state.team; })[0] || {}).rank;
  var counts = { rank: myRank };
  ["tight","b2b","threeInFour","east"].forEach(function (k) {
    counts[k] = mine[k];
    counts[k + "Median"] = median(TEAMS.map(function (t) { return sums[t[0]][k]; }));
  });
  var verdict = teamVerdict(counts);
  var elo = Math.round(state.computed.elo[state.team] || 1500);
  var next = nextGame(rows, Date.now());
  var nextSeven = next ? rows.filter(function (r) { return r._ms >= next._ms; }).slice(0, 7) : [];
  var densest = rows.filter(function (r) { return r.index >= HOT; })
    .sort(function (a, b) { return b.index - a.index; }).slice(0, 7);
  if (!densest.length)
    densest = rows.slice().sort(function (a, b) { return b.index - a.index; }).slice(0, 5);
  var months = teamMonths(rows), monthBase = Math.max(0, Math.round((densityMid - 12) / 5) * 5);

  var stretch = state.scope === "stretch";
  if (stretch) {
    if (!state.from) { state.from = stretchDefaultFrom(rows); syncURL(); }
    var part = stretchSummary(rows, state.from, state.days);
    verdict = stretchVerdict({ games: part.games, days: part.days, home: part.home, away: part.away,
      rank: stretchLeague(state.computed.byTeam, state.team, state.from, state.days).avgIndex.rank });
  }
  var h = '<div class="title-row">' + logoHtml(state.team, "badge-lg") +
    '<div class="title-main"><h1>' + esc(TEAM_NAME[state.team]) + "</h1>" +
    '<p class="verdict">' + esc(verdict) + "</p>" +
    '<p class="title-sub">Won ' + mine.wins + ", lost " + mine.losses + ". Elo " + elo +
    ". Season density " + fmt(mine.avgIndex, 1) + ", " + ordinal(myRank) + " of 30.</p></div>" +
    '<div class="title-actions"><button type="button" class="btn btn-ghost" id="copy-link">Copy link</button>' +
    (stretch ? '<button type="button" class="btn btn-ghost" id="print-stretch">Print or save PDF</button>'
      : '<button type="button" class="btn btn-ghost" id="export-chart">Export chart</button>') +
    "</div></div>" + '<div class="scope-row">' +
    segHtml("scope", [["season","Season"],["stretch","Next stretch"]], state.scope) + "</div>";
  if (stretch) {
    el.innerHTML = h + stretchHtml(rows);
    bindCommon(el); bindStretch(el);
    $("copy-link").addEventListener("click", function () { copyLink(this); });
    $("print-stretch").addEventListener("click", function () { window.print(); });
    el.querySelectorAll("[data-seg]").forEach(function (b) {
      b.addEventListener("click", function () {
        var value = b.getAttribute("data-value");
        if (b.getAttribute("data-seg") === "scope") { state.scope = value; syncURL(true); renderScreen(); }
        else setStretch(null, +value);
      });
    });
    return;
  }

  /* next game + next seven */
  h += '<div class="next-row">';
  if (next) {
    var when = next.game_date_local === todayIso() ? "Today"
      : next.game_date_local === new Date(parseDate(todayIso()) + 86400000)
          .toISOString().slice(0, 10) ? "Tomorrow" : fmtDate(next.game_date_local);
    var oppMov = next.oppMovIndex, myMov = next.movIndex;
    var weekLine = (myMov > 0 && oppMov > 0)
      ? (Math.abs(myMov - oppMov) < 1
          ? "Both teams arrive off a similar week, " + state.rolling + "-game density " +
            fmt(myMov, 1) + " against " + fmt(oppMov, 1) + "."
          : shortName(myMov > oppMov ? state.team : next.opponent) +
            " arrives with the harder week, a " + state.rolling + "-game density of " +
            fmt(Math.max(myMov, oppMov), 1) + " against " + fmt(Math.min(myMov, oppMov), 1) + ".")
      : "Not enough games yet for a " + state.rolling + "-game density.";
    h += '<button type="button" class="next-card" data-open-game="' + next.game_date_local + '">' +
      "<h3>" + esc(when) + ", " + esc(fixtureLabel(next)) + "</h3>" +
      '<p class="next-sub">' + fmtDate(next.game_date_local) + ", " +
      esc(venueLabel(next)) + ". " + esc(restLabel(next)) +
      (cupLabel(next) ? ". " + esc(cupLabel(next)) : "") + ".</p>" +
      '<div class="next-figures"><span><strong>' + next.index + "</strong><small>density</small></span>" +
      (winLabel(next)
        ? "<span><strong>" + winPct(winFor(next), next.is_home) +
          "%</strong><small>win chance</small></span></div>"
        : "<span><strong>" + next.difficulty + "</strong><small>difficulty, " +
          esc(next.difficultyBand.toLowerCase()) + "</small></span></div>") +
      '<div class="next-meta"><span>' +
      (next.travel_distance_km == null ? "Not listed"
        : fmtInt(next.travel_distance_km) + " km") +
      "<small>travel in</small></span>" +
      "<span>" + fmt(next.oppEloBefore) + "<small>" + esc(shortName(next.opponent)) +
      " Elo</small></span></div>" +
      '<p class="next-week">' + esc(weekLine) + "</p>" +
      '<span class="btn btn-light">Open game</span></button>';
  } else {
    h += '<div class="next-card"><h3>Season finished</h3><p class="next-sub">Won ' +
      mine.wins + ", lost " + mine.losses + ".</p></div>";
  }
  h += '<section class="card next-seven"><div class="block-head"><h3>The next seven games</h3>' +
    '<button type="button" class="link-btn" id="open-stretch">See the next 14 days ›</button></div>';
  if (nextSeven.length) {
    var hardestNext = nextSeven.slice().sort(function (a, b) { return b.index - a.index; })[0];
    h += '<p class="note">' + esc(shortName(hardestNext.opponent)) + " on " +
      fmtDate(hardestNext.game_date_local) + " is the densest night of the seven. " +
      "Big number: density, how tight the schedule is. Difficulty adds the opponent, form and altitude; " +
      "50 is an even game. " + infoBtn("Difficulty", "difficulty") + "</p>" +
      '<div class="tiles">' + nextSeven.map(function (r) {
        var b2b = r.profile === "B2B" || r.profile === "3IN4-B2B";
        return withNightTag(r, '<button type="button" class="tile' + (b2b ? " tile-b2b" : "") +
          '" data-open-game="' + r.game_date_local + '" style="background:' +
          tileColor(r.index) + '"><small>' + fmtDate(r.game_date_local) + "</small>" +
          '<span>' + (r.is_home ? '<i class="short-only">vs </i>' : "at ") + '<i class="wide-only">' + esc(r.opponent) +
          '</i><i class="short-only">' + esc(shortName(r.opponent)) + "</i></span>" +
          "<strong>" + r.index + '</strong><small class="short-only">' + esc(restLabel(r)) + ", " +
          (r.travel_distance_km == null ? "travel not listed" : +r.travel_distance_km ? fmtInt(r.travel_distance_km) + " km in" : "no travel") +
          "</small><small>Difficulty " + r.difficulty + "</small>" +
          '<small class="wide-only">' + esc(restLabel(r)) + '</small><small class="wide-only">' +
          (r.travel_distance_km == null ? "Travel not listed"
            : r.travel_distance_km ? fmtInt(r.travel_distance_km) + " km" : "No travel") +
          "</small>" + (cupLabel(r)
            ? "<small>" + esc(cupLabel(r)) + "</small>" : "") + "</button>");
      }).join("") + "</div>";
  } else {
    h += '<p class="muted">No games left this season.</p>';
  }
  h += "</section></div>";

  h += '<section class="card tf-card">' + tiredFreshHtml(rows) + "</section>";

  h += foldHtml("totals", "Season totals", ordinal(myRank) + " hardest of 30, " + mine.b2b + " back-to-backs", totalsHtml(rows));

  /* season block */
  var seasonTitle = state.tabTeam === "trend" ? "How the season builds"
    : state.tabTeam === "calendar"
      ? (state.month ? monthName(parseDate(state.month + "-01")) + " " +
          state.month.slice(0, 4) + ", day by day" : "The season, day by day")
      : (state.month ? "Games in " + monthName(parseDate(state.month + "-01"))
          : "All " + rows.filter(countsRegular).length + " games" +
            extraGamesLabel(rows));
  var part2 = h; h = "";
  h += '<div class="block-head"><h3>' +
    esc(seasonTitle) + " " + infoBtn("Season chart", "this chart") + "</h3>" +
    segHtml("team-tab", [["trend","Trend"],["calendar","Calendar"],["table","Table"]],
      state.tabTeam) + "</div>";
  h += '<div class="season-grid"><div class="months" role="group" aria-label="Filter by month">' +
    '<button type="button" class="month-row' + (!state.month ? " active" : "") +
    '" data-month=""><span>' + twoLabels("Season", "All") + '</span><span class="month-track"><i style="width:100%"></i></span>' +
    "<strong>" + fmt(mine.avgIndex) + "</strong></button>" +
    months.map(function (m) {
      var w = Math.max(4, Math.min(100, (m.avg - monthBase) / 25 * 100));
      return '<button type="button" class="month-row' +
        (state.month === m.key ? " active" : "") + '" data-month="' + m.key +
        '"><span>' + m.label + '</span><span class="month-track"><i style="width:' +
        w + '%"></i></span><strong>' + fmt(m.avg) + "</strong></button>";
    }).join("") +
    '<p class="note">Average density. Bars start at ' + monthBase + '.</p></div><div class="season-main">';
  if (state.tabTeam === "trend") {
    var peakRow = rows.slice().sort(function (a, b) { return b.movIndex - a.movIndex; })[0];
    h += '<div class="trend-tools"><p class="note">' +
      (peakRow && peakRow.movIndex > 0
        ? "The toughest stretch peaks on " + fmtDate(peakRow.game_date_local) +
          " at " + fmt(peakRow.movIndex, 1) + "."
        : "Starts after game " + state.rolling + ".") +
      '</p><span class="trend-set"><label class="opp-label"><input type="checkbox" id="opp-line"' + (state.opponents ? " checked" : "") +
      '> Show opponents</label><label class="rolling-label">Average over ' +
      '<select id="rolling-select" aria-label="Average over how many games">' +
      [2,3,4,5,6,7,8,9,10,14,21,31].map(function (n) {
        return '<option value="' + n + '"' + (n === state.rolling ? " selected" : "") +
          ">" + n + " games</option>"; }).join("") +
      ( [2,3,4,5,6,7,8,9,10,14,21,31].indexOf(state.rolling) < 0
        ? '<option value="' + state.rolling + '" selected>' + state.rolling + " games</option>" : "") +
      "</select></label></span></div>";
    h += '<div id="season-bars" class="season-bars" tabindex="0" role="slider" aria-label="Density of every game of ' + esc(TEAM_NAME[state.team]) +
      '. Use the arrow keys, Enter opens the game." aria-valuemin="1" aria-valuemax="' + rows.length + '" aria-valuenow="1" aria-valuetext="No game selected">' +
      trendSvg(rows) + "</div>";
    h += '<p class="bar-read" id="bar-read" aria-live="polite"><span>' + (window.matchMedia("(hover:hover)").matches
      ? "Point at a bar to see the game, click to open it." : "Tap a bar to see the game.") + "</span></p>";
    h += '<p class="chart-key"><span>One bar per game, easier <i class="key-tiles"></i> harder</span><span><i class="key-tired"></i>Tired, played the day before</span>' +
      '<span><i class="key-team"></i>Average of ' + state.rolling + " games</span>" +
      (state.opponents ? '<span><i class="key-opp"></i>The same for the opponent of the day</span>' : "") + "</p>";
  } else if (state.tabTeam === "calendar") {
    h += calendarHtml(rows);
  } else {
    h += scheduleTableHtml(rows);
  }
  h += "</div></div>";
  h = part2 + foldHtml("season", "The season, game by game", "Chart, calendar and table", h, "season-card",
    state.tabTeam !== "trend" || !!state.month);

  /* last row */
  h += '<div class="three-col">';
  h += foldHtml("densest", "Densest nights", "Highest: " + densest[0].index + ", " + fixtureLabel(densest[0]), '<h3>Densest nights</h3><p class="note">' +
    (rows.some(function (r) { return r.index >= HOT; })
      ? "All games at " + HOT + " and up, densest first."
      : "No game reaches " + HOT + ", so these are the five densest.") + "</p>" +
    '<ul class="dense-list">' + densest.map(function (r) {
      return '<li><button type="button" data-open-game="' + r.game_date_local + '">' +
        "<span><strong>" + esc(fixtureLabel(r)) + "</strong><small>" +
        fmtDate(r.game_date_local) + ", " + esc(restLabel(r).toLowerCase()) + "</small></span>" +
        '<span class="dense-score" style="background:' + tileColor(r.index) + '">' +
        r.index + "</span></button></li>";
    }).join("") + "</ul>");
  h += foldHtml("rest", "Rest and results", "Games won and lost by days of rest", restResultsHtml(rows));
  h += foldHtml("last", "Against last season", "Harder or easier than " + seasonLabel(state.season - 1), againstLastHtml(rows));
  h += "</div>";

  el.innerHTML = h;
  bindCommon(el);
  bindBars(rows);
  if ($("opp-line")) $("opp-line").addEventListener("change", function () {
    state.opponents = this.checked; renderScreen(); if ($("opp-line")) $("opp-line").focus();
  });
  $("copy-link").addEventListener("click", function () { copyLink(this); });
  if ($("open-stretch")) $("open-stretch").addEventListener("click", function () {
    state.scope = "stretch"; state.from = todayIso(); state.days = 14;
    syncURL(true); renderScreen(); window.scrollTo(0, 0);
  });
  $("open-luck").addEventListener("click", function () { state.tabLeague = "luck"; goTo("league", true); });
  $("export-chart").addEventListener("click", function () {
    exportSvgPng(trendSvg(rows, { width: 760 }), state.team + "-density.png");
  });
  el.querySelectorAll("[data-seg]").forEach(function (b) {
    b.addEventListener("click", function () {
      var name = b.getAttribute("data-seg"), value = b.getAttribute("data-value");
      if (name === "scope") { state.scope = value; syncURL(true); renderScreen(); }
      else if (name === "team-tab") { state.tabTeam = value; syncURL(true); renderScreen(); }
      else if (name === "rest-view") { state.restView = value; renderScreen(); }
      else if (name === "table-filter") { state.tableFilter = value; renderScreen(); }
    });
  });
  el.querySelectorAll("[data-month]").forEach(function (b) {
    b.addEventListener("click", function () {
      state.month = b.getAttribute("data-month") || null;
      syncURL(true); renderScreen();
    });
  });
  var rollingSel = $("rolling-select");
  if (rollingSel) rollingSel.addEventListener("change", function () {
    state.rolling = +rollingSel.value;
    recompute(); syncURL(); renderHeader(); renderScreen();
  });
  var search = $("table-search");
  if (search) search.addEventListener("input", function () {
    state.tableSearch = search.value;
    var pos = search.selectionStart;
    renderScreen();
    var again = $("table-search");
    if (again) { again.focus(); again.setSelectionRange(pos, pos); }
  });
  el.querySelectorAll("[data-table-sort]").forEach(function (b) {
    b.addEventListener("click", function () {
      var key = b.getAttribute("data-table-sort");
      if (state.tableSort && state.tableSort.key === key)
        state.tableSort.dir = -state.tableSort.dir;
      else state.tableSort = { key: key, dir: 1 };
      renderScreen();
    });
  });
}

/* ----- Game screen ----- */
function tipoffLabel(g) {
  if (!g.tipoff_utc || isNaN(new Date(g.tipoff_utc))) return fmtDateLong(g.game_date_local);
  var at = new Date(g.tipoff_utc);
  function clock(tz, day) {
    return new Intl.DateTimeFormat("en-GB", Object.assign({ timeZone: tz, hour: "2-digit", minute: "2-digit" },
      day ? { weekday: "short", day: "numeric", month: "short" } : {})).format(at); }
  var there = clock(g.venue_tz || undefined, true), here = clock(undefined, true);
  return there + (g.venue_tz && here !== there
    ? " (" + (here.replace(/,.*/, "") === there.replace(/,.*/, "") ? clock(undefined) : here) + " your time)" : "");
}
/* One row of the comparison. The bars show the numbers as they are. The
   marked side gets a red number when it is the harder one, a black number
   when it is the stronger team. No mark: about the same. */
function compareRow(label, a, b, opts) {
  opts = opts || {};
  var base = opts.base || 0;
  var av = a == null ? null : +a, bv = b == null ? null : +b;
  var marked = compareHarder(av, bv, opts), mark = opts.better ? "cmp-best" : "cmp-hard";
  var max = Math.max((av || 0) - base, (bv || 0) - base, 0.001);
  function side(v, shown, where) {
    var on = marked === (where === "left" ? "a" : "b");
    var w = v == null || shown === "Opener" ? 0 : Math.max(0, Math.round(100 * (v - base) / max));
    var val = '<span class="cmp-val cmp-' + where + '"><b' + (on ? ' class="' + mark + '"' : "") + ">" +
      esc(shown) + (on ? '<span class="sr-only">, ' + (opts.better ? "stronger" : "harder") + "</span>" : "") + "</b></span>";
    var bar = '<span class="cmp-bar cmp-' + where + '"><i' + (on ? ' class="' + mark + '"' : "") + ' style="width:' + w + '%"></i></span>';
    return where === "left" ? val + bar : bar + val;
  }
  function text(v, shown) { return shown != null ? shown : opts.format ? opts.format(v) : fmt(v); }
  return '<div class="cmp-row">' + side(av, text(a, opts.displayA), "left") +
    '<span class="cmp-label">' + esc(label) + "</span>" + side(bv, text(b, opts.displayB), "right") + "</div>";
}
function whyHtml(g, o) {
  var tri = state.whyTeam || g.team;
  var row = tri === g.team ? g : o;
  var diff = gameDifficulty(row, null);
  var factors = diff.factors.slice().sort(function (a, b) { return b.value - a.value; });
  var h = '<div class="block-head"><h3>Why it is hard ' + infoBtn("Difficulty", "difficulty") +
    "</h3>" + segHtml("why-team", [[g.team, shortName(g.team)],
      [g.opponent, shortName(g.opponent)]], tri) + "</div>";
  h += '<p class="why-score"><strong>' + diff.score + "</strong> out of 100 for " +
    esc(shortName(tri)) + ", " + esc(diff.band.toLowerCase()) +
    ". An average game is 50.</p>";
  h += '<div class="factor-list">' + factors.map(function (f) {
    var w = Math.min(100, Math.abs(f.value) * 9);
    var label = f.label
      .replace(/Density profile \(3IN4-B2B\)/, "Back-to-back, 3 in 4")
      .replace(/Density profile \(3IN4\)/, "3 in 4")
      .replace(/Density profile \(B2B\)/, "Back-to-back")
      .replace(/Density profile \(1\)/, "1 rest day")
      .replace(/Density profile \(2\)/, "2 rest days")
      .replace(/Density profile \(3\+\)/, "3+ rest days")
      .replace(/Opponent strength \(Elo (\d+) vs (\d+)\)/, "Opponent strength, Elo $1 against $2")
      .replace(/Rest difference \(([+-]?\d+) days\)/, "Rest compared with them ($1 days)")
      .replace("Travel into game (not listed)", "Travel in, not listed")
      .replace(/Travel into game \(0 km\)/, "Travel in, none")
      .replace(/Travel into game \((\d+) km\)/, "Travel in, $1 km")
      .replace(/Altitude \((\d+) m, home team — no penalty\)/, "Altitude, home team")
      .replace(/Altitude \((\d+) m\)/, "Altitude, $1 m")
      .replace("Home game", "Playing at home").replace("Away game", "Playing away")
      .replace("Recent form (last 10)", "Recent form, last ten games");
    return '<div class="factor-row' + (f.value === 0 ? " factor-zero" : "") +
      '"><span>' + esc(label) + '</span><span class="factor-track"><i class="' +
      (f.value > 0 ? "bar-hard" : f.value < 0 ? "bar-easy" : "") +
      '" style="width:' + w + '%"></i></span><strong>' +
      (f.value > 0 ? "+" : "") + fmt(f.value, f.value % 1 ? 1 : 0) + "</strong></div>";
  }).join("") + "</div>";
  h += '<p class="note" id="with-out">Checking who is out…</p>';
  if (g.score_for != null)
    h += '<p class="note">Final score: ' + esc(shortName(g.team)) + " " + g.score_for +
      ", " + esc(shortName(g.opponent)) + " " + g.score_against +
      ". The report on the day adds who was out.</p>";
  return h;
}
function shotCell(made, att) {
  if (made == null || att == null) return "—";
  return made + "/" + att;
}
function boxScoreHtml(g, o) {
  return '<div class="block-head"><h3>Box score and load ' +
    infoBtn("Player load", "player load") + '</h3><div id="box-switch"></div></div>' +
    '<div id="box-body"><p class="muted">Loading player game logs…</p></div>';
}
function loadBoxScore(g) {
  var tri = state.boxTeam || g.team;
  var seq = renderSeq, season = state.season;
  function stillCurrent() {
    return seq === renderSeq && season === state.season &&
      state.view === "game" && state.team === g.team &&
      state.date === g.game_date_local &&
      (state.boxTeam || g.team) === tri;
  }
  var sw = $("box-switch");
  if (sw) {
    sw.innerHTML = '<button type="button" class="btn btn-ghost" id="box-toggle">Show ' +
      esc(shortName(tri === g.team ? g.opponent : g.team)) + "</button>";
    $("box-toggle").addEventListener("click", function () {
      state.boxTeam = tri === g.team ? g.opponent : g.team;
      loadBoxScore(g);
    });
  }
  Promise.all([loadLogs(g.team), loadLogs(g.opponent)]).then(function () {
    var body = $("box-body"); if (!body || !stillCurrent()) return;
    var rows = (logsFor(tri, season) || [])
      .filter(function (l) { return l.game_date === g.game_date_local; })
      .sort(function (a, b) { return (+b.minutes || 0) - (+a.minutes || 0); });
    if (!rows.length) {
      body.innerHTML = '<p class="empty-state">Box score not published yet.</p>';
      return;
    }
    var sortKey = null, sortDir = -1;
    var cols = [
      ["player","Player"],["player_rest_days","Rest"],["minutes","Min"],["load","Load"],
      ["points","Pts"],["fg","FG"],["fg2","2PT"],["fg3","3PT"],["ft","FT"],
      ["rebounds_offensive","Off"],["rebounds_defensive","Def"],["rebounds_total","Reb"],
      ["assists","Ast"],["steals","Stl"],["blocks","Blk"],["turnovers","TO"],
      ["fouls_personal","PF"],["plus_minus","+/-"]
    ];
    function value(r, key) {
      if (key === "fg") return r.fg_made;
      if (key === "fg3") return r.fg3_made;
      if (key === "ft") return r.ft_made;
      if (key === "fg2") {
        var t = twoPoint(r.fg_made, r.fg_attempted, r.fg3_made, r.fg3_attempted);
        return t ? t.made : null;
      }
      return r[key];
    }
    function draw() {
      var shown = rows.slice();
      if (sortKey) shown.sort(function (a, b) {
        var x = value(a, sortKey), y = value(b, sortKey);
        if (x == null) return 1; if (y == null) return -1;
        return (typeof x === "number" ? x - y : String(x).localeCompare(String(y))) * sortDir;
      });
      var maxLoad = Math.max.apply(null, rows.map(function (r) { return r.load || 0; }).concat([1]));
      body.innerHTML = '<p class="note">' + esc(shortName(tri)) +
        ", most minutes first. Every column sorts.</p>" +
        '<div class="table-wrap"><table class="data box-table"><thead><tr>' +
        cols.map(function (c) {
          return '<th><button type="button" class="th-sort" data-box-sort="' + c[0] +
            '" aria-label="Sort by ' + esc(c[1]) + '">' + esc(c[1]) +
            (sortKey === c[0] ? (sortDir > 0 ? " ▲" : " ▼") : "") + "</button></th>";
        }).join("") + "</tr></thead><tbody>" +
        shown.map(function (r) {
          var t2 = (r.fg2_made != null && r.fg2_attempted != null)
            ? { made: r.fg2_made, attempted: r.fg2_attempted }
            : twoPoint(r.fg_made, r.fg_attempted, r.fg3_made, r.fg3_attempted);
          return "<tr><td class=\"box-player\">" +
            (r.headshot_url ? '<img class="headshot-sm" src="' + esc(r.headshot_url) +
              '" alt="" loading="lazy" onerror="this.remove()">' : "") +
            esc(r.player) + "</td><td>" + fmt(r.player_rest_days) + "</td><td>" +
            fmt(r.minutes) + '</td><td><span class="load-cell"><strong>' + fmt(r.load) +
            '</strong><i style="width:' + Math.round(100 * (r.load || 0) / maxLoad) +
            '%"></i></span></td><td>' + fmt(r.points) + "</td><td>" +
            shotCell(r.fg_made, r.fg_attempted) + "</td><td>" +
            (t2 ? shotCell(t2.made, t2.attempted) : "—") + "</td><td>" +
            shotCell(r.fg3_made, r.fg3_attempted) + "</td><td>" +
            shotCell(r.ft_made, r.ft_attempted) + "</td><td>" +
            fmt(r.rebounds_offensive) + "</td><td>" + fmt(r.rebounds_defensive) +
            "</td><td>" + fmt(r.rebounds_total) + "</td><td>" + fmt(r.assists) +
            "</td><td>" + fmt(r.steals) + "</td><td>" + fmt(r.blocks) + "</td><td>" +
            fmt(r.turnovers) + "</td><td>" + fmt(r.fouls_personal) + "</td><td>" +
            fmt(r.plus_minus) + "</td></tr>";
        }).join("") + "</tbody></table></div>" +
        '<p class="note">Two-point shooting is worked out from field goals less threes, ' +
        "because the API does not send it.</p>";
      body.querySelectorAll("[data-box-sort]").forEach(function (b) {
        b.addEventListener("click", function () {
          var key = b.getAttribute("data-box-sort");
          if (sortKey === key) sortDir = -sortDir;
          else { sortKey = key; sortDir = key === "player" ? 1 : -1; }
          draw();
        });
      });
    }
    draw();
  }).catch(function (e) {
    var body = $("box-body");
    if (!stillCurrent()) return;
    if (body) body.innerHTML = '<p class="empty-state">Box score unavailable: ' +
      esc(e.message) + ' <button type="button" class="link-btn" id="box-retry">Try again</button></p>';
    var b = $("box-retry");
    if (b) b.addEventListener("click", function () { loadBoxScore(g); });
  });
}
function alsoPlayingHtml(g) {
  var rows = state.computed.rows.filter(function (r) {
    return r.game_date_local === g.game_date_local && r.is_home &&
      r.team !== g.team && r.opponent !== g.team;
  }).sort(function (a, b) { return a.team_name.localeCompare(b.team_name); });
  var h = "<h3>Also playing on " + fmtDate(g.game_date_local).replace(/^\w+ /, "") + "</h3>";
  if (!rows.length) return h + '<p class="muted">No other games on this date.</p>';
  return h + '<div class="also-grid">' + rows.map(function (r) {
    return '<button type="button" class="also-game" data-also="' + r.team + '">' +
      "<strong>" + esc(shortName(r.opponent)) + " at " + esc(shortName(r.team)) + "</strong>" +
      "<small>" + esc(shortName(r.team)) + " " + esc(restLabel(r).toLowerCase()) + ", " +
      esc(shortName(r.opponent)) + " " +
      esc((r.oppProfile ? PROFILE_LABEL[r.oppProfile] : "—").toLowerCase()) +
      "</small>" + (winLabel(r) ? '<small class="also-win">' +
        favouriteText(r) + "</small>" : "") +
      "</button>";
  }).join("") + "</div>";
}
function whoIsOutHtml() {
  return "<h3>Who is out " + infoBtn("Injury report", "the injury report") +
    '</h3><div id="who-out"><p class="muted">Loading the injury report…</p></div>';
}
function loadWhoIsOut(g, o) {
  var seq = renderSeq, season = state.season, played = g.score_for != null, tris = [g.team, g.opponent];
  function draw() {
    var el = $("who-out");
    if (!el || seq !== renderSeq || season !== state.season) return;
    var found = tris.map(function (tri) {
      var reports = state.reports[season + "|" + tri];
      return reports && reportFor(reports, g.game_date_local, played); });
    drawWithOut(g, o, found);
    var times = found.filter(function (f) { return f && f.own; }).map(function (f) { return f.report.report_time; }).sort();
    loadBack().then(function (back) {
      if (seq !== renderSeq) return;
      el.innerHTML = (times.length ? '<p class="note">' + (played ? "The last official report before the game."
          : "Official report of " + madeLabel(times[times.length - 1]) + ". Teams can change it until tip-off.") + "</p>" : "") +
        '<div class="injury-cols">' + tris.map(function (tri, i) {
          var reports = state.reports[season + "|" + tri], f = found[i];
          return "<div><h4>" + esc(shortName(tri)) + "</h4>" +
            (!reports ? '<p class="empty-state">The injury report did not load. <button type="button" class="link-btn" data-report-retry>Try again</button></p>'
            : !f ? '<p class="muted">There is no report for this game.</p>'
            : (f.own ? "" : '<p class="note">' + esc(shortName(tri)) + " has not sent a report for this game yet. This is the list of its last one, " +
                fmtDate(f.report.date) + ".</p>") + reportHtml(tri, reports, f.report, back && back.movedTo)) + "</div>";
        }).join("") + "</div>";
      el.querySelectorAll("[data-report-retry]").forEach(function (b) { b.addEventListener("click", load); });
    });
  }
  function load() {
    Promise.all(tris.map(function (tri) { return loadReports(tri).catch(function () { return null; }); }))
      .then(function () { draw(); if (!played) refreshReports(tris, draw); });
  }
  load();
}
/* Difficulty again, now with the players who are out. */
function drawWithOut(g, o, found) {
  var el = $("with-out"), tri = state.whyTeam || g.team, mine = tri === g.team ? 0 : 1;
  if (!el) return;
  if (!found[0] || !found[1]) {
    el.textContent = "Without the injury report of both teams this score leaves out who is out.";
    return;
  }
  var lists = found.map(function (f) { return listedPlayers(f.report); }), n = lists.map(availabilityTotal);
  function players(v) { return fmt(v, v % 1 ? 1 : 0) + " player" + (v === 1 ? "" : "s"); }
  el.innerHTML = "<strong>With who is out counted, " + players(n[mine]) + " against " + players(n[1 - mine]) + ", it is " +
    gameDifficulty(mine ? o : g, n[mine] - n[1 - mine]).score + " for " + esc(shortName(tri)) + ".</strong>" +
    (lists[0].concat(lists[1]).some(function (p) { return p.status === "Questionable"; })
      ? " Questionable players count as half a player." : "");
}
function renderGame(el) {
  var rows = teamRows(), g = selectedGame();
  if (!rows.length || !g) {
    el.innerHTML = '<div class="card"><h2>No games for this team and season.</h2></div>';
    return;
  }
  var o = oppRow(g);
  var gi = rows.findIndex(function (r) { return r.game_date_local === state.date; });
  var prev = rows[gi - 1], next = rows[gi + 1];
  var home = g.is_home ? g : o, away = g.is_home ? o : g;
  var played = g.score_for != null && g.score_against != null;
  var winner = played ? (+g.score_for > +g.score_against ? g.team : g.opponent) : null;
  var verdict = gameVerdict({
    home: shortName(home.team), away: shortName(away.team),
    homeB2B: home.profile === "B2B" || home.profile === "3IN4-B2B",
    awayB2B: away.profile === "B2B" || away.profile === "3IN4-B2B",
    homeRest: home.restDays, awayRest: away.restDays,
    homeTravelKm: +home.travel_distance_km || 0,
    awayTravelKm: +away.travel_distance_km || 0,
    homeDensity: home.index, awayDensity: away.index,
    homeCourt: densityParts(away, state.computed.rows).venue - densityParts(home, state.computed.rows).venue,
    played: played, winner: winner ? shortName(winner) : null,
    margin: played ? Math.abs(+g.score_for - +g.score_against) : null
  });
  var watched = watchlist.indexOf(state.team) >= 0;

  var h = '<div class="picker-row">' +
    '<button type="button" class="btn btn-ghost picker-btn" id="game-prev"' +
    (prev ? "" : " disabled") + ' aria-label="Previous game"><span class="picker-arrow">‹</span><span class="picker-word">Previous</span>' +
    (prev ? '<span class="picker-detail">: ' + fmtDate(prev.game_date_local) + ", " +
      esc(shortName(prev.opponent)) + "</span>" : "") +
    "</button>" +
    gamePickerHtml(g) +
    '<button type="button" class="btn btn-ghost picker-btn" id="game-next"' +
    (next ? "" : " disabled") + ' aria-label="Next game"><span class="picker-word">Next</span>' +
    (next ? '<span class="picker-detail">: ' + fmtDate(next.game_date_local) + ", " +
      esc(shortName(next.opponent)) + "</span>" : "") +
    "<span class=\"picker-arrow\">›</span></button></div>";

  h += '<div class="title-row"><div class="title-main">' + gameTagHtml(g) + "<h1>" +
    esc(TEAM_NAME[away.team]) + " at " + esc(TEAM_NAME[home.team]) + "</h1>" +
    '<p class="verdict">' + esc(verdict) + "</p>" +
    '<p class="title-sub">' + esc(tipoffLabel(g)) +
    (g.venue_name ? ", " + esc(g.venue_name) : "") +
    (g.venue_elevation_m != null ? ", " + fmtInt(g.venue_elevation_m) +
      " m above sea level" : "") +
    (g.is_neutral_site
      ? (cleanPlace(g.venue_city) ? ", in " + esc(cleanPlace(g.venue_city))
         : cleanPlace(g.venue_name) ? "" : ", at a neutral site") : "") +
    (cupLabel(g) === "Cup final"
      ? ". NBA Cup final: left out of the 82-game totals and rankings, " +
        "but rest, travel and density count it"
      : cupLabel(g) === "Play-in"
        ? ". Play-in game: left out of the 82-game totals and rankings, " +
          "but rest, travel and density count it"
        : cupLabel(g) ? ". NBA Cup game" : "") +
    (played ? "" : g._ms < parseDate(todayIso()) ? ". Result pending" : "") +
    ".</p></div>" +
    '<div class="title-actions"><button type="button" class="btn btn-ghost" id="watch-btn">' +
    (watched ? "Watching " + esc(shortName(state.team)) : "Watch " + esc(shortName(state.team))) +
    '</button><button type="button" class="btn btn-ghost" id="copy-link">Copy link</button></div></div>';

  /* comparison: chosen team left, opponent right */
  function gamesInCount(tri, days) {
    return teamRows(tri).filter(function (r) {
      return r._ms <= g._ms && r._ms > g._ms - days * 86400000; }).length;
  }
  function tiredPill(row) { return " " + tfTag(isTired(row.profile) ? "tired" : "fresh", row); }
  /* On a phone the win chance and who is out come first (style.css). */
  var hasWin = predictionFor(state.predictions, g) && winAllowed(g, nextGame(rows, Date.now()));
  h += '<div class="game-flow' + (hasWin ? " has-win" : "") + '"><section class="card compare-card"><div class="compare-head">' +
    '<div class="compare-team">' + logoHtml(g.team, "badge-md") +
    "<span><strong>" + esc(shortName(g.team)) + "</strong><small>" +
    (g.is_home ? "Home" : "Away") + tiredPill(g) + '</small></span><strong class="compare-density" style="background:' + tileColor(g.index) + '">' +
    g.index + "</strong></div>" +
    '<span class="compare-mid">Density ' + infoBtn("Density", "density") + "</span>" +
    '<div class="compare-team compare-away"><strong class="compare-density" style="background:' + tileColor(o.index) + '">' +
    o.index + "</strong><span><strong>" + esc(shortName(g.opponent)) + "</strong><small>" +
    (g.is_home ? "Away" : "Home") + tiredPill(o) + "</small></span>" + logoHtml(g.opponent, "badge-md") +
    "</div></div>";
  if (played)
    h += '<p class="compare-score">' + esc(shortName(g.team)) + " " + g.score_for +
      " · " + esc(shortName(g.opponent)) + " " + g.score_against + " · " +
      esc(shortName(winner)) + " won</p>";
  h += '<h4 class="cmp-group">Schedule</h4>';
  h += compareRow("Travel that day",
    g.travel_distance_km == null ? null : +g.travel_distance_km,
    o.travel_distance_km == null ? null : +o.travel_distance_km,
    { level: COMPARE_LEVEL.travel, format: function (v) {
        return v == null ? "Not listed" : v ? fmtInt(v) + " km" : "No travel"; } });
  h += compareRow("Time zones crossed", Math.abs(g.shift || 0), Math.abs(o.shift || 0));
  h += compareRow("Rest days",
    g.restDays == null ? 3 : g.restDays,
    o.restDays == null ? 3 : o.restDays,
    { lowerBetter: true,
      displayA: g.restDays == null ? "Opener" : fmt(g.restDays),
      displayB: o.restDays == null ? "Opener" : fmt(o.restDays) });
  function sleepOf(row) {
    var list = teamRows(row.team), i = list.indexOf(row);
    return sleepEstimate(row, list[i + 1]);
  }
  var sleepA = sleepOf(g), sleepB = sleepOf(o);
  if (sleepA && sleepB && (sleepA.night || sleepB.night))
    h += compareRow("Sleep from, about", sleepA.minutes, sleepB.minutes,
      { displayA: sleepA.time, displayB: sleepB.time, level: COMPARE_LEVEL.sleep });
  h += compareRow("Games in 7 days", gamesInCount(g.team, 7), gamesInCount(g.opponent, 7));
  h += compareRow("Games in 14 days", gamesInCount(g.team, 14), gamesInCount(g.opponent, 14), { level: COMPARE_LEVEL.fortnight });
  h += compareRow(state.rolling + "-game density",
    g.movIndex > 0 ? g.movIndex : null, o.movIndex > 0 ? o.movIndex : null,
    { format: function (v) { return v == null ? "—" : fmt(v, 1); }, level: COMPARE_LEVEL.density });
  h += '<h4 class="cmp-group">Strength</h4>';
  h += compareRow("Elo", g.eloBefore, o.eloBefore, { base: 1300, level: COMPARE_LEVEL.elo, better: true });
  h += compareRow("Last ten", g.formW, o.formW,
    { format: function (v) {
        var row = v === g.formW ? g : o;
        return row.formW + " to " + row.formL; }, level: COMPARE_LEVEL.lastTen, better: true });
  h += compareRow("Win rate", g.winPctBefore, o.winPctBefore,
    { format: function (v) { return v == null ? "—" : fmt(v, 3).replace(/^0/, ""); },
      level: COMPARE_LEVEL.winRate, better: true });
  h += '<p class="note cmp-key"><span><b class="cmp-hard">Red</b> has it harder</span><span><b class="cmp-best">Black</b> is the stronger team</span>' +
    "<span>No mark: about the same</span></p></section>";

  if (WIN_LIVE) h += '<section class="card win-card">' + winCardHtml(g, o) + "</section>";

  /* why + map */
  var mine = routesFor(g.team);
  var routes = mine.routes.map(function (r) {
    return { from: r.from, to: r.to, cls: "map-route-grey" }; });
  function tripRoute(row, cls) {
    if (row.prevLat != null && row.venue_lat != null &&
        normCity(row.prevCity) !== normCity(row.venue_city))
      routes.push({ from: [+row.prevLat, +row.prevLon],
        to: [+row.venue_lat, +row.venue_lon], cls: cls });
  }
  tripRoute(o, "map-route-theirs");
  tripRoute(g, "map-route-mine");
  var labels = [{ lat: g.venue_lat != null ? +g.venue_lat : null,
    lon: g.venue_lon != null ? +g.venue_lon : null,
    text: cleanPlace(g.venue_city) }];
  [g, o].forEach(function (row) {
    if (cleanPlace(row.prevCity) && normCity(row.prevCity) !== normCity(row.venue_city))
      labels.push({ lat: row.prevLat != null ? +row.prevLat : null,
        lon: row.prevLon != null ? +row.prevLon : null, text: row.prevCity });
  });
  function tripLine(row) {
    if (row.travel_distance_km == null)
      return esc(shortName(row.team)) + "'s travel in is not listed.";
    var sameCity = normCity(row.prevCity) &&
      normCity(row.prevCity) === normCity(row.venue_city);
    if (!row.travel_distance_km && sameCity)
      return esc(shortName(row.team)) + " is already " +
        (row.is_home ? "home" : "there") + ".";
    if (!row.travel_distance_km)
      return esc(shortName(row.team)) + " has no travel listed into " +
        esc(venueLabel(row)) + ".";
    return esc(shortName(row.team)) + " " + fmtInt(row.travel_distance_km) + " km (" +
      fmtInt(+row.travel_distance_km * 0.621371) + " miles) from " +
      esc(cleanPlace(row.prevCity) || "the last game") + ".";
  }
  var mapBlock = '<section class="card"><h3>How they got here</h3><p class="note">' +
    tripLine(g) + " " + tripLine(o) + "</p>" +
    mapSvg(routes, mine.points, labels, 340,
      "Map of both teams' trips into this game") +
    '<p class="chart-key"><span><i class="key-team"></i>' + esc(shortName(g.team)) +
    '</span><span><i class="key-opp-line"></i>' + esc(shortName(g.opponent)) +
    "</span><span>Grey lines are " + esc(shortName(g.team)) +
    "'s other trips this season.</span></p></section>";
  var whyBlock = '<section class="card">' + whyHtml(g, o) + "</section>";
  h += '<div class="why-map">' + whyBlock + mapBlock + "</div>";

  if (played) {
    h += '<section class="card">' + boxScoreHtml(g, o) + "</section>";
  }
  h += '<section class="card out-card">' + whoIsOutHtml() + "</section>";
  h += '<section class="card">' + alsoPlayingHtml(g) + "</section></div>";

  el.innerHTML = h;
  bindCommon(el);
  $("copy-link").addEventListener("click", function () { copyLink(this); });
  $("watch-btn").addEventListener("click", function () { toggleWatch(state.team); });
  bindGamePicker(rows, g);
  if (prev) $("game-prev").addEventListener("click", function () {
    state.date = prev.game_date_local; state.whyTeam = null; state.boxTeam = null;
    syncURL(true); renderScreen();
  });
  if (next) $("game-next").addEventListener("click", function () {
    state.date = next.game_date_local; state.whyTeam = null; state.boxTeam = null;
    syncURL(true); renderScreen();
  });
  el.querySelectorAll("[data-seg]").forEach(function (b) {
    b.addEventListener("click", function () {
      if (b.getAttribute("data-seg") === "why-team") {
        state.whyTeam = b.getAttribute("data-value");
        renderScreen();
      }
      if (b.getAttribute("data-seg") === "win-view") {
        state.winView = b.getAttribute("data-value");
        b.parentNode.querySelectorAll("button").forEach(function (x) {
          x.classList.toggle("active", x === b); x.setAttribute("aria-pressed", x === b); });
        syncURL(); showWinDetail();
      }
    });
  });
  el.querySelectorAll("[data-also]").forEach(function (b) {
    b.addEventListener("click", function () {
      openGame(b.getAttribute("data-also"), g.game_date_local);
    });
  });
  if ($("model-link")) $("model-link").addEventListener("click", function () {
    state.tabLeague = "model"; goTo("league", true); });
  showWinDetail();
  if ($("win-retry")) $("win-retry").addEventListener("click", function () {
    loadPredictions(); renderScreen(); });
  loadWhoIsOut(g, o);
  if (played) loadBoxScore(g);
}

/* ----- Players screen ----- */
function justBackHtml(p) {
  return '<li class="inj-row"><span class="status-pill st-back">Back</span><span class="inj-main"><strong>' + esc(p.player) +
    "</strong><small>" + esc(p.reason) + ", missed " + p.missed + (p.missed === 1 ? " game" : " games") +
    (p.times > 1 ? ", " + p.times + " absences in four weeks" : "") + '</small></span><span class="inj-since">since ' +
    fmtDate(p.back) + "</span></li>";
}
/* His last seven days next to a usual week, as two bars on one scale. */
function weekHtml(lm, enough, over) {
  var max = Math.max(lm.acute7, lm.chronicWeekly, 1);
  function bar(label, mins, cls) {
    return '<div class="week-row"><span>' + label + '</span><span class="week-track"><i class="' + cls + '" style="width:' +
      (100 * mins / max).toFixed(1) + '%"></i></span><strong>' + mins + " min</strong></div>";
  }
  return '<div class="week-bars">' + bar(over ? "Last seven days of the season" : "Last seven days", lm.acute7, "bar-mine") +
    (enough ? bar("Usual week", lm.chronicWeekly, "bar-tan") +
      '<p class="note">Usual week: the four weeks before, divided by four. Exposure, not risk.</p>'
      : '<p class="note">Not enough weeks of games yet to call a usual week.</p>') + "</div>";
}
function participation(logs) {
  var teamDates = {}, byPlayer = {};
  logs.forEach(function (l) {
    teamDates[l.game_date] = 1;
    var k = l.player_id || l.player;
    (byPlayer[k] = byPlayer[k] || {})[l.game_date] = 1;
  });
  var total = Object.keys(teamDates).length, out = {};
  Object.keys(byPlayer).forEach(function (k) {
    out[k] = total ? Math.round(100 * Object.keys(byPlayer[k]).length / total) : null;
  });
  return out;
}
/* end: the team's last game, so the dark bars are the week in weekHtml. */
function playerChartSvg(mine, measure, end) {
  var W = window.innerWidth < 700 ? 380 : 760;
  var H = 260, padL = 36, padR = 10, padT = 22, padB = 30;
  var max = measure === "min" ? 48 : 100;
  var vals = mine.map(function (l) { return measure === "min" ? +l.minutes : l.load; })
    .filter(function (v) { return v != null && isFinite(v); });
  if (!vals.length) return '<p class="empty-state">No games to chart.</p>';
  var mean = vals.reduce(function (a, b) { return a + b; }, 0) / vals.length;
  var sd = Math.sqrt(vals.reduce(function (s, v) {
    return s + (v - mean) * (v - mean); }, 0) / vals.length);
  function Y(v) { return padT + (max - Math.min(max, v)) / max * (H - padT - padB); }
  var bw = Math.max(2, (W - padL - padR) / Math.max(1, mine.length) - 2);
  var h = "";
  [0, max / 2, max].forEach(function (v) {
    h += '<line x1="' + padL + '" y1="' + Y(v) + '" x2="' + (W - padR) + '" y2="' +
      Y(v) + '" class="chart-grid"/><text x="' + (padL - 6) + '" y="' + (Y(v) + 4) +
      '" text-anchor="end" class="svg-label">' + v + "</text>";
  });
  var bandTop = Y(Math.min(max, mean + 0.5 * sd)), bandBot = Y(Math.max(0, mean - 0.5 * sd));
  h += '<rect x="' + padL + '" y="' + bandTop.toFixed(1) + '" width="' +
    (W - padL - padR) + '" height="' + Math.max(1, bandBot - bandTop).toFixed(1) +
    '" class="chart-band"/>';
  mine.forEach(function (l, i) {
    var v = measure === "min" ? +l.minutes : l.load;
    if (v == null || !isFinite(v)) return;
    var x = padL + i / Math.max(1, mine.length) * (W - padL - padR);
    var recent = l._ms > end - 7 * 86400000;
    var b2b = i > 0 && dayDiff(l._ms, mine[i - 1]._ms) === 1;
    var barLabel = fmtDate(l.game_date) + " " + (l.is_home ? "vs" : "at") + " " +
      (l.opponent || "") + " · " + fmt(l.minutes) + " minutes · load " + fmt(l.load);
    h += '<rect x="' + x.toFixed(1) + '" y="' + Y(v).toFixed(1) + '" width="' +
      bw.toFixed(1) + '" height="' + Math.max(1, Y(0) - Y(v)).toFixed(1) +
      '" class="' + (recent ? "bar-dark" : "bar-mid") +
      '" tabindex="0" role="button" data-open-game="' + esc(l.game_date) +
      '" aria-label="' + esc(barLabel + ". Open that game.") + '"><title>' +
      esc(barLabel) + "</title></rect>";
    if (b2b)
      h += '<circle cx="' + (x + bw / 2).toFixed(1) + '" cy="' + (Y(v) - 6).toFixed(1) +
        '" r="3" class="chart-hot" pointer-events="none"/>';
  });
  var seen = {}, lastX = -999;
  mine.forEach(function (l, i) {
    var m = String(l.game_date).slice(0, 7);
    if (seen[m]) return; seen[m] = 1;
    var x = padL + i / Math.max(1, mine.length) * (W - padL - padR);
    if (x - lastX < (W < 700 ? 42 : 60)) return; lastX = x;
    h += '<text x="' + x.toFixed(1) + '" y="' + (H - 8) + '" class="svg-label">' +
      monthName(l._ms).slice(0, 3) + "</text>";
  });
  return '<svg class="chart-svg" viewBox="0 0 ' + W + " " + H + '" role="img" ' +
    'aria-label="' + (measure === "min" ? "Minutes" : "Load") +
    ' per game. Dark bars are the last seven days, the band is the usual range, ' +
    'red dots mark second nights.">' + h + "</svg>" +
    '<p class="note">Dark bars: last seven days. Grey band: his usual range (the average, plus and minus half a ' +
    "standard deviation). Red dot: he played the day before. Tap a bar for the game.</p>";
}
function renderPlayers(el) {
  var rows = teamRows(), over = seasonOver(rows, todayIso());
  var outTitle = over ? "Out at season end" : "Out now " + infoBtn("Injury report", "the injury report");
  el.innerHTML =
    '<div class="title-row">' + logoHtml(state.team, "badge-lg") +
    '<div class="title-main"><h1>' + esc(TEAM_NAME[state.team]) + " players</h1>" +
    '<p class="verdict" id="players-verdict">Checking who is available…</p></div></div>' +
    '<section class="card" id="players-availability"><h3>' +
    outTitle + "</h3>" +
    '<p class="muted">Loading the injury report…</p></section>' +
    '<div id="players-body"><div class="card"><p class="muted">Loading player game logs for ' +
    esc(TEAM_NAME[state.team]) + "…</p></div></div>";
  bindCommon(el);
  var seq = renderSeq, team = state.team, season = state.season;
  function stillCurrent() {
    return seq === renderSeq && team === state.team &&
      season === state.season && state.view === "players";
  }
  /* Out now is the newest report the team has sent, whatever game was open
     before this screen. Null: the report did not load. */
  var repPromise = loadReports(team).catch(function () { return null; }), backPromise = loadBack();
  function newest() {
    var reports = state.reports[season + "|" + team], found = reports && reportFor(reports);
    return found && found.report;
  }
  function drawOut() {
    backPromise.then(function (back) {
      var holder = $("players-availability"), report = newest();
      if (!holder || !stillCurrent()) return;
      if (!report) {
        holder.innerHTML = "<h3>" + outTitle + '</h3><p class="empty-state">' + (state.reports[season + "|" + team]
          ? "There is no injury report yet this season."
          : 'The injury report did not load. <button type="button" class="link-btn" id="inj-retry">Try again</button>') + "</p>";
        if ($("inj-retry")) $("inj-retry").addEventListener("click", function () { renderScreen(); });
        bindCommon(holder); showVerdict();
        return;
      }
      var row = rows.filter(function (r) { return r.game_date_local === report.date; })[0], here = backHere(back, report);
      holder.innerHTML = '<div class="injury-cols"><div><h3>' + outTitle + "</h3>" +
        reportHtml(team, state.reports[season + "|" + team], report, back && back.movedTo) +
        '<p class="note">' + (over ? "From the last official report of " + seasonLabel(season)
          : "From the official report of " + madeLabel(report.report_time)) + ", for the game " +
        (row.is_home ? "against " : "at ") + esc(shortName(row.opponent)) + " on " + fmtDate(report.date) + ".</p></div>" +
        (here ? "<div><h3>Just back " + infoBtn("Just back", "just back") + "</h3>" +
          (here.length ? '<ul class="injury-list">' + here.map(justBackHtml).join("") + "</ul>"
            : '<p class="muted">No regular is just back from a short injury.</p>') +
          '<p class="note">Regulars who missed up to a week with an injury in the last four weeks and are playing again. ' +
          "Across the league, players in this spot picked up a longer injury twice as often as the rest: in 3 of every 100 games, " +
          "against 1.5. That doesn’t tell you what will happen to any one player.</p></div>" : "") + "</div>";
      bindCommon(holder);
      showVerdict();
    });
  }
  /* Just back: with this team now, and not out again on the newest report. */
  function backHere(back, report) {
    if (!back) return null;
    var out = report ? listedPlayers(report).filter(function (p) { return p.status === "Out"; }).map(playerId) : [];
    return back.players.filter(function (p) { return p.team === team && out.indexOf(playerId(p)) < 0; });
  }
  function showVerdict() {
    backPromise.then(function (back) {
      var v = $("players-verdict"), report = newest(), here = backHere(back, report);
      if (!v || !stillCurrent()) return;
      var listed = report ? listedPlayers(report) : [], out = listed.filter(function (p) { return p.status === "Out"; }).length;
      v.textContent = playersVerdict({ out: report ? out : null,
        doubt: listed.filter(function (p) { return OUT_WEIGHT[p.status]; }).length - out,
        back: here && here.map(function (p) { return p.player; }) });
    });
  }
  repPromise.then(function () { drawOut(); refreshReports([team], drawOut); });
  Promise.all([loadLogs(team), backPromise, loadHistory()]).then(function (loaded) {
    var logs = loaded[0], movedTo = (loaded[1] && loaded[1].movedTo) || {};
    /* Played here this season, plays for another team now. */
    function gone(p) { var m = movedTo[p.player_id]; return m && m.team !== team ? m.team : null; }
    var body = $("players-body");
    if (!body || !stillCurrent()) return;
    if (!logs.length) {
      body.innerHTML = '<div class="card"><p class="empty-state">No player logs have ' +
        "been published for " + esc(TEAM_NAME[team]) + " in " +
        seasonLabel(season) + " yet.</p></div>";
      return;
    }
    var players = [], seen = {};
    logs.forEach(function (l) {
      var k = l.player_id || l.player;
      if (!seen[k]) { seen[k] = l; players.push(l); }
    });
    var recentMins = {};
    logs.forEach(function (l) {
      var k = l.player_id || l.player;
      (recentMins[k] = recentMins[k] || []).push(l);
    });
    Object.keys(recentMins).forEach(function (k) {
      recentMins[k] = recentMins[k].sort(function (a, b) { return a._ms - b._ms; })
        .slice(-10).reduce(function (s, l) { return s + (+l.minutes || 0); }, 0);
    });
    players.sort(function (a, b) {
      if (!gone(a) !== !gone(b)) return gone(a) ? 1 : -1;
      return (recentMins[b.player_id || b.player] || 0) -
             (recentMins[a.player_id || a.player] || 0);
    });
    if (!state.player || !seen[state.player])
      state.player = players[0].player_id || players[0].player;
    var mineAll = logs.filter(function (l) {
      return (l.player_id || l.player) === state.player;
    }).sort(function (a, b) { return a._ms - b._ms; });
    var me = seen[state.player];
    var playedAll = mineAll.filter(function (l) { return +l.minutes > 0; });

    /* who is carrying more */
    var byMinutes = state.measure === "min", perGame = byMinutes ? "minutes" : "load";
    var roster = players.filter(function (p) { return !gone(p); }).map(function (p) {
      var k = p.player_id || p.player;
      var list = logs.filter(function (l) {
        return (l.player_id || l.player) === k && +l.minutes > 0;
      }).sort(function (a, b) { return a._ms - b._ms; });
      var half = Math.max(1, Math.floor(list.length / 2));
      function mean(a) {
        return a.length ? a.reduce(function (s, l) { return s + (+l[perGame] || 0); }, 0) / a.length : 0;
      }
      var change = mean(list.slice(half)) - mean(list.slice(0, half));
      var mins = list.slice(-12).map(function (l) { return +l.minutes || 0; });
      var mx = Math.max.apply(null, mins.concat([1]));
      var pts = mins.map(function (v, i) {
        return (i * 8) + "," + (26 - 22 * v / mx).toFixed(1); }).join(" ");
      return { player: p.player, key: k, games: list.length,
        change: Math.round(change * 10) / 10,
        spark: '<svg class="spark" viewBox="0 0 96 30" role="img" aria-label="Minutes, last 12 games, ' +
          esc(p.player) + '"><polyline points="' + pts + '"/></svg>' };
    }).filter(function (r) { return r.games >= 10; })
      .sort(function (a, b) { return b.change - a.change; });
    var rosterHtml = '<section class="card roster-card"><h3>Who is carrying more</h3>' +
      '<p class="note">' + (byMinutes ? "Minutes a game" : "Average load") +
      ", second half of their games against the first. Tap a name to open that player.</p>" +
      '<div class="roster-head"><span>Player</span><span>Games</span>' +
      "<span>Minutes, last 12</span><span>" + (byMinutes ? "Minutes" : "Load") + "</span></div>" +
      roster.map(function (r) {
        return '<button type="button" class="roster-row' +
          (r.key === state.player ? " active" : "") + '" data-roster-player="' +
          esc(r.key) + '"><span>' + esc(r.player) + "</span><span>" + r.games +
          "</span><span>" + r.spark + '</span><span class="roster-change">' +
          '<i class="' + (r.change > 0 ? "bar-hard" : "bar-easy") + '" style="width:' +
          Math.min(44, Math.abs(r.change) * 6) + 'px"></i><strong>' +
          (r.change > 0 ? "+" : "") + fmt(r.change, 1) + "</strong></span></button>";
      }).join("") +
      '<p class="note">The line shows minutes in the last 12 games. Players with ' +
      "fewer than ten games are in the menu only.</p></section>";

    /* player panel */
    var lm = loadMetrics(playedAll, rows);
    var spanWeeks = playedAll.length > 1
      ? (playedAll[playedAll.length - 1]._ms - playedAll[0]._ms) / (7 * 86400000) : 0;
    var initials = me.player.split(" ").map(function (w) { return w[0]; })
      .slice(0, 2).join("");
    var lastN = mineAll.slice(-Math.max(1, state.lastN));
    var playedN = lastN.filter(function (l) { return +l.minutes > 0; });
    var totalMinsN = playedN.reduce(function (s, l) { return s + (+l.minutes || 0); }, 0);
    var meanLoadN = playedN.length
      ? playedN.reduce(function (s, l) { return s + (l.load || 0); }, 0) / playedN.length : 0;
    var spanN = lastN.length > 1 ? dayDiff(lastN[lastN.length - 1]._ms, lastN[0]._ms) : 0;
    function sumRest(field) {
      if (field === "team_rest_days") {
        var byDate = {};
        rows.forEach(function (r) { byDate[r.game_date_local] = r.restDays; });
        return lastN.reduce(function (s, l) { return s + (byDate[l.game_date] || 0); }, 0);
      }
      return lastN.reduce(function (s, l, i) {
        return s + (i === 0 ? 0 : (+l[field] || 0)); }, 0);
    }
    var td = travelDirection(rows.filter(function (r) { return r.outcome; })), nights = lateFinishes(rows);
    var part = participation(logs)[state.player];
    var facts = [
      ["Minutes", fmtInt(totalMinsN) + (playedN.length ?
        ", " + fmt(totalMinsN / playedN.length) + " a game" : "")],
      ["Average load", fmt(meanLoadN)],
      ["Period covered", spanN + " days"],
      ["His rest days", Math.trunc(sumRest("player_rest_days"))],
      ["Team rest days", Math.trunc(sumRest("team_rest_days"))],
      ["Share of team games", part == null ? "—" : part + "%"],
      ["Average density of his games", fmt(lm.minutesWeightedIndex, 1)],
      ["Games above 1,500 m", lm.highAltitudeGames + ", " + fmtInt(lm.highAltitudeMinutes) + " min"],
      ["Team trips east", td.eastGames + ", " + fmtInt(td.eastKm) + " km"],
      ["Team trips west", td.westGames + ", " + fmtInt(td.westKm) + " km"],
      ["Net time zone shift", td.netShift === 0 ? "None"
        : Math.abs(td.netShift) + (Math.abs(td.netShift) === 1 ? " hour " : " hours ") +
          (td.netShift > 0 ? "east" : "west")],
      ["Sleep from 02:00 or later", nights.late + " of " + nights.nights + " nights"]
    ];
    var panelHtml = '<section class="card player-panel">' +
      '<div class="player-head"><span class="headshot-wrap"><span class="initials">' +
      esc(initials) + "</span>" +
      (me.headshot_url ? '<img class="headshot" src="' + esc(me.headshot_url) +
        '" alt="' + esc(me.player) + '" ' +
        'onload="this.parentNode.classList.add(\'has-photo\')" ' +
        'onerror="this.remove()">' : "") + "</span>" +
      "<div><h3>" + esc(me.player) + "</h3><p class=\"note\">" + playedAll.length +
      " of " + rows.filter(function (r) { return r.outcome; }).length +
      ' games played</p></div>' +
      '<label class="sr-only" for="player-filter">Player</label>' +
      '<select id="player-filter">' + [false, true].map(function (left) {
        var list = players.filter(function (p) { return !!gone(p) === left; }).map(function (p) {
          var k = p.player_id || p.player;
          return '<option value="' + esc(k) + '"' + (k === state.player ? " selected" : "") +
            ">" + esc(p.player) + "</option>";
        }).join("");
        return left && list ? '<optgroup label="No longer with ' + esc(shortName(team)) + '">' + list + "</optgroup>" : list;
      }).join("") + "</select></div>" +
      (gone(me) ? '<p class="note player-gone">Now with ' + esc(shortName(gone(me))) + ". These are his games for " +
        esc(shortName(team)) + ".</p>" : "") +
      weekHtml(lm, spanWeeks >= 5, over) + (loaded[2] ? historyHtml(loaded[2][playerId(me)]) : "") +
      '<div class="player-tools">' +
      segHtml("measure", [["min","Minutes"],["load","Load"]], state.measure) +
      (state.measure === "load" ? infoBtn("Player load", "player load") : infoBtn("Minutes chart", "this chart")) +
      '<span class="lastn"><label for="lastn">Last</label>' +
      '<input type="number" id="lastn" min="1" max="200" value="' + state.lastN + '">' +
      "<span>games</span>" +
      [5, 10].map(function (n) {
        return '<button type="button" class="chip' + (state.lastN === n ? " active" : "") +
          '" data-lastn="' + n + '">' + n + "</button>"; }).join("") +
      '<button type="button" class="chip' + (state.lastN >= 82 ? " active" : "") +
      '" data-lastn="82">All</button></span></div>' +
      playerChartSvg(lastN, state.measure, lm.end) +
      '<div class="facts">' + facts.map(function (f) {
        return '<div class="fact"><span>' + esc(f[0]) + "</span><strong>" +
          esc(f[1]) + "</strong></div>";
      }).join("") + "</div>" +
      '<div id="back-from-injury"></div></section>';

    /* whole roster heatmap */
    var dates = Array.from(new Set(logs.map(function (l) { return l.game_date; }))).sort();
    var byPD = {};
    logs.forEach(function (l) { byPD[(l.player_id || l.player) + "|" + l.game_date] = l; });
    var heatHtml = '<section class="card"><div class="block-head"><h3>Whole roster, ' +
      'game by game</h3><span class="note">' + (byMinutes ? 'Few minutes <i class="heat-key"></i> many' : 'Light load <i class="heat-key"></i> heavy') + "</span></div>" +
      '<p class="note">' + (byMinutes ? "Minutes" : "Load") + " in each of " + esc(shortName(state.team)) +
      "'s games. Pale means he did not play. Tap a name to open that player.</p>" +
      '<div class="heatmap-wrap"><table class="heat"><tbody>' +
      players.map(function (p) {
        var k = p.player_id || p.player;
        return "<tr" + (gone(p) ? ' class="heat-gone"' : "") + '><th><button type="button" class="link-btn" data-roster-player="' +
          esc(k) + '">' + esc(p.player) + "</button>" + (gone(p) ? "<small>now " + esc(gone(p)) + "</small>" : "") + "</th>" + dates.map(function (d) {
            var l = byPD[k + "|" + d];
            if (!l || l.load == null || !(+l.minutes > 0)) return "<td></td>";
            return '<td title="' + esc(p.player + " " + fmtDate(d) + " · " + fmt(l.minutes) + " min · load " + fmt(l.load)) +
              '" style="background:rgba(94,72,38,' +
              (0.08 + (byMinutes ? Math.min(48, l.minutes) / 55 : l.load / 115)).toFixed(2) + ')"></td>';
          }).join("") + "</tr>";
      }).join("") + "</tbody></table></div>" +
      (dates.length ? '<p class="note">' + fmtDate(dates[0]) + " to " +
        fmtDate(dates[dates.length - 1]) + ".</p>" : "") + "</section>";

    body.innerHTML = '<div class="players-grid">' + rosterHtml + panelHtml + "</div>" + heatHtml;
    bindCommon(body); bindHistory(playerId(me));
    body.querySelectorAll("[data-roster-player]").forEach(function (b) {
      b.addEventListener("click", function () {
        state.player = b.getAttribute("data-roster-player");
        syncURL(true); renderScreen();
        if (window.innerWidth < 700) window.scrollTo(0, 0);
      });
    });
    $("player-filter").addEventListener("change", function (e) {
      state.player = e.target.value; syncURL(true); renderScreen();
    });
    body.querySelectorAll("[data-seg]").forEach(function (b) {
      b.addEventListener("click", function () {
        state.measure = b.getAttribute("data-value");
        syncURL(); renderScreen();
      });
    });
    body.querySelectorAll("[data-lastn]").forEach(function (b) {
      b.addEventListener("click", function () {
        state.lastN = +b.getAttribute("data-lastn");
        syncURL(); renderScreen();
      });
    });
    $("lastn").addEventListener("change", function (e) {
      state.lastN = Math.max(1, +e.target.value || 82);
      syncURL(); renderScreen();
    });

    /* Back from injury: his last absence with an injury, once he plays again.
       A night off to manage an old one is not a return. */
    repPromise.then(function (reports) {
      var holder = $("back-from-injury");
      if (!holder || !stillCurrent()) return;
      var a = absences(reports || []).filter(function (x) {
        return playerId(x) === playerId(me) && x.type === "injury" && !/manage|illness/i.test(x.reason); }).pop();
      var after = a ? playedAll.filter(function (l) { return l.game_date > a.last; }) : [];
      if (!after.length) return;
      var rr = returnRamp(mineAll, after[0]._ms), first = after.filter(function (l) {
        return l._ms < after[0]._ms + 14 * 86400000; });
      var mx = Math.max.apply(null, first.map(function (l) { return +l.minutes; }).concat([rr.baselineMpg || 0, 1]));
      holder.innerHTML = '<div class="back-box"><h4>Back from injury</h4>' +
        '<p class="note">' + esc(a.reason) + ": out for " + gamesWord(a.games) + ", " + dayMonth(a.first) +
        (a.last !== a.first ? " to " + dayMonth(a.last) : "") + ". In his first 14 days back he played " + gamesWord(rr.games14) +
        ", " + fmt(rr.mpg14, 1) + " minutes a game" + (rr.baselineMpg == null ? "" : " against " + fmt(rr.baselineMpg, 1) + " before") +
        '.</p><div class="ramp-bars">' + first.map(function (l) {
          return '<span class="ramp-bar" title="' + esc(fmtDate(l.game_date) + " · " +
            fmt(l.minutes) + " min") + '"><i style="height:' +
            Math.round(56 * (+l.minutes) / mx) + 'px"></i><small>' +
            fmt(l.minutes) + "</small></span>";
        }).join("") + "</div></div>";
    });
  }).catch(function (e) {
    var body = $("players-body");
    if (!stillCurrent()) return;
    if (body) body.innerHTML = '<div class="card error-card" role="alert">' +
      "<h3>Player logs did not load</h3><p>" + esc(e.message) + "</p>" +
      '<button type="button" class="btn" id="logs-retry">Try again</button></div>';
    var b = $("logs-retry");
    if (b) b.addEventListener("click", function () { renderScreen(); });
  });
}

/* ----- League screen ----- */
function leagueHead(tab) {
  var sums = allSummaries();
  var ranks = leagueRanks();
  var title, sentence;
  if (tab === "schedule") {
    title = "Who has it hardest";
    var top10West = ranks.slice(0, 10)
      .filter(function (x) { return CONFERENCE[x.team] === "West"; }).length;
    sentence = leagueVerdict({ top10West: top10West,
      gap: ranks[0].avg - ranks[ranks.length - 1].avg });
  } else if (tab === "rest") {
    title = "Who gets the least rest";
    var counts = TEAMS.map(function (t) {
      return { tri: t[0], n: teamRows(t[0]).filter(function (r) {
        return countsRegular(r) &&
          (r.profile === "3IN4" || r.profile === "3IN4-B2B"); }).length };
    }).sort(function (a, b) { return b.n - a.n; });
    sentence = shortName(counts[0].tri) + " plays three games in four days " +
      counts[0].n + " times. " + shortName(counts[counts.length - 1].tri) +
      " does it " + counts[counts.length - 1].n + " times.";
  } else if (tab === "luck") {
    title = "Who gets the lucky nights";
    var luck = nightTable(state.computed.byTeam, state.luckSpan), worst = luck[0], best = luck[29];
    var span = { all: "Over the season", played: "So far", left: "In the games to come" }[state.luckSpan];
    sentence = worst.points === best.points ? "No games in this part of the season."
      : span + ", " + shortName(best.tri) + " has the best balance, the only fresh team " + best.fresh +
        " times and the only tired one " + best.tired + ". " + shortName(worst.tri) + " has the worst, " +
        worst.fresh + " and " + worst.tired + ".";
  } else if (tab === "travel") {
    title = "Who flies the furthest";
    var km = TEAMS.map(function (t) {
      return { tri: t[0], km: sums[t[0]].travelKm }; })
      .sort(function (a, b) { return b.km - a.km; });
    sentence = shortName(km[0].tri) + " covers " + fmtInt(km[0].km) + " km, " +
      fmt(km[0].km / Math.max(1, km[km.length - 1].km), 1) + " times " +
      shortName(km[km.length - 1].tri) + "'s " + fmtInt(km[km.length - 1].km) + " km.";
  } else if (tab === "model") {
    title = "How good is the win chance?";
    sentence = "What the model gets right, what it misses, and what it learns from.";
  } else {
    title = "Who is carrying the most";
    sentence = "Total player load across the league, from the game logs. " +
      "Bars start at zero, so they look alike: the leaders are close.";
  }
  return '<div class="title-row"><div class="title-main"><h1>' + esc(title) +
    '</h1><p class="verdict" id="league-sentence">' + esc(sentence) + "</p></div></div>";
}
function leagueTabsHtml() {
  var tabs = [["schedule","Schedule"],["rest","Rest patterns"],
    ["luck","Schedule luck"],["travel","Travel"],["loads","Player loads"]]
    .concat(WIN_LIVE ? [["model","Model"]] : []);
  var h = '<div class="league-tools"><div class="seg league-seg" role="group" aria-label="League view">' +
    tabs.map(function (t) {
      return '<button type="button" data-league-tab="' + t[0] + '" class="' +
        (state.tabLeague === t[0] ? "active" : "") + '" aria-pressed="' +
        (state.tabLeague === t[0]) + '">' + t[1] + "</button>";
    }).join("") + "</div>" +
    '<label class="league-select-label sr-only" for="league-select">League view</label>' +
    '<select id="league-select" class="league-select">' +
    tabs.map(function (t) {
      return '<option value="' + t[0] + '"' +
        (state.tabLeague === t[0] ? " selected" : "") + ">" + t[1] + "</option>";
    }).join("") +
    (state.tabLeague === "schedule"
      ? '<option value="sort-density">Sort by density</option>' +
        '<option value="sort-b2b">Sort by back-to-backs</option>' +
        '<option value="sort-3in4">Sort by 3 in 4</option>' : "") +
    "</select>";
  if (["schedule","rest","luck"].indexOf(state.tabLeague) >= 0)
    h += segHtml("conf", [["All","All 30"],["West","West"],["East","East"]], state.conf);
  return h + "</div>";
}
function leagueScheduleHtml() {
  var sums = allSummaries();
  var rowsData = TEAMS.map(function (t) {
    var rows = teamRows(t[0]);
    var stripVals = rows.slice(state.rolling - 1).map(function (r) {
      return state.whose === "own" ? r.movIndex : r.oppMovIndex; });
    var stripAvg = stripVals.filter(function (v) { return v > 0; });
    return { tri: t[0], name: t[1], rows: rows,
      avg: sums[t[0]].avgIndex, b2b: sums[t[0]].b2b,
      three: sums[t[0]].threeInFour,
      stripAvg: stripAvg.length
        ? stripAvg.reduce(function (a, b) { return a + b; }, 0) / stripAvg.length : 0 };
  }).filter(function (r) {
    return state.conf === "All" || CONFERENCE[r.tri] === state.conf;
  });
  var sortKey = state.leagueSort ? state.leagueSort.key
    : state.whose === "own" ? "avg" : "stripAvg";
  var sortDir = state.leagueSort ? state.leagueSort.dir : -1;
  rowsData.sort(function (a, b) { return (a[sortKey] - b[sortKey]) * sortDir; });
  function th(key, label, short) {
    var active = sortKey === key;
    return '<th><button type="button" class="th-sort" data-league-sort="' + key +
      '" aria-label="Sort by ' + esc(label) + '">' + twoLabels(label, short) +
      (active ? (sortDir > 0 ? " ▲" : " ▼") : "") + "</button></th>";
  }
  var h = '<section class="card"><div class="block-head">' +
    segHtml("whose", [["own","Their own schedule"],["face","Teams they face"]], state.whose) +
    '<span class="note strip-key">Easier week <i class="strip-gradient"></i> harder week</span></div>';
  h += '<div class="table-wrap"><table class="data league-table"><thead><tr><th>' + twoLabels("Rank", "#") + '</th><th>Team</th>' +
    (state.whose === "face"
      ? th("stripAvg", "Opponents' density")
      : th("avg", "Density")) +
    th("b2b","Back-to-backs","B2B") + th("three","3 in 4") +
    "<th>Game " + state.rolling + "</th><th>" + state.rolling +
    '-game density through the season</th><th>Game 82</th></tr></thead><tbody>';
  h += rowsData.map(function (r, i) {
    var cells = r.rows.slice(state.rolling - 1).map(function (row) {
      var v = state.whose === "own" ? row.movIndex : row.oppMovIndex;
      if (!(v > 0)) return '<span class="strip-cell strip-blank"></span>';
      return '<button type="button" class="strip-cell" data-strip="' + r.tri + "|" +
        row.game_date_local + '" style="background:' + stripColor(v) + '" title="' +
        esc(TEAM_NAME[r.tri] + " " + fmtDate(row.game_date_local) + " " +
          fixtureLabel(row) + " · " + state.rolling + "-game density " + fmt(v, 1)) +
        '" aria-label="' + esc(TEAM_NAME[r.tri] + ", " + fmtDate(row.game_date_local) +
          ", density " + fmt(v, 1)) + '"></button>';
    }).join("");
    return '<tr class="' + (r.tri === state.team ? "row-chosen" : "") + '"><td>' +
      (i + 1) + '</td><td><button type="button" class="link-btn league-team" data-league-team="' +
      r.tri + '">' + logoHtml(r.tri, "badge-sm") + esc(shortName(r.tri)) + "</button></td>" +
      "<td><strong>" + fmt(state.whose === "face" ? r.stripAvg : r.avg, 1) +
      "</strong></td><td>" + r.b2b + "</td><td>" +
      r.three + '</td><td colspan="3" class="strip-td"><span class="strip">' + cells +
      "</span></td></tr>";
  }).join("");
  return h + "</tbody></table></div>" +
    '<p class="note">One cell per game from game ' + state.rolling +
    ", plus the Cup final for the two finalists and play-in games " +
    "for the teams that played them. " +
    (state.whose === "face"
      ? "Ranked by the opponents' " + state.rolling +
        "-game density shown in the Opponents' density column. "
      : "") +
    "Tap a team to open it, tap a cell to open that game.</p></section>";
}
function leagueRestHtml() {
  var order = ["3IN4-B2B","3IN4","B2B","1","2","3+"];
  var rowsData = TEAMS.map(function (t) {
    var games = teamRows(t[0]).filter(function (r) {
      return countsRegular(r) && (state.restLoc === "All" ||
        (state.restLoc === "Home") === !!r.is_home);
    });
    var row = { tri: t[0], name: t[1] };
    order.forEach(function (p) {
      row[p] = games.filter(function (r) { return r.profile === p; }).length;
    });
    return row;
  }).filter(function (r) {
    return state.conf === "All" || CONFERENCE[r.tri] === state.conf;
  });
  var sortKey = state.restSort ? state.restSort.key : "3IN4-B2B";
  var sortDir = state.restSort ? state.restSort.dir : -1;
  rowsData.sort(function (a, b) {
    return ((a[sortKey] || 0) - (b[sortKey] || 0)) * sortDir ||
      a.name.localeCompare(b.name);
  });
  var scales = {};
  order.forEach(function (p) {
    var vals = rowsData.map(function (r) { return r[p]; });
    scales[p] = { lo: Math.min.apply(null, vals), hi: Math.max.apply(null, vals) };
  });
  function shade(p, v) {
    var s = scales[p], t = s.hi > s.lo ? (v - s.lo) / (s.hi - s.lo) : 0;
    var hard = p === "3IN4-B2B" || p === "3IN4" || p === "B2B";
    return hard ? "background:rgba(222,128,106," + (0.08 + t * 0.75).toFixed(2) + ")"
      : "background:rgba(132,176,199," + (0.08 + t * 0.75).toFixed(2) + ")";
  }
  var h = '<section class="card"><div class="block-head">' +
    segHtml("rest-loc", [["All","All games"],["Home","Home"],["Away","Away"]], state.restLoc) +
    "</div>" + '<div class="table-wrap"><table class="data rest-table"><thead><tr><th>Team</th>' +
    order.map(function (p) {
      return '<th><button type="button" class="th-sort" data-rest-sort="' + p +
        '" aria-label="Sort by ' + esc(PROFILE_LABEL[p]) + '">' +
        twoLabels(PROFILE_LABEL[p], { "3IN4-B2B":"3 in 4 B2B", "3IN4":"3 in 4", "B2B":"B2B", "1":"1 day", "2":"2 days", "3+":"3+ days" }[p]) + (sortKey === p ? (sortDir > 0 ? " ▲" : " ▼") : "") +
        "</button></th>";
    }).join("") + "</tr></thead><tbody>";
  h += rowsData.map(function (r) {
    return '<tr class="' + (r.tri === state.team ? "row-chosen" : "") +
      '"><td><button type="button" class="link-btn league-team" data-league-team="' +
      r.tri + '">' + logoHtml(r.tri, "badge-sm") + esc(shortName(r.tri)) + "</button></td>" +
      order.map(function (p) {
        return '<td style="' + shade(p, r[p]) + '">' + r[p] + "</td>";
      }).join("") + "</tr>";
  }).join("");
  return h + "</tbody></table></div>" +
    '<p class="note">Each column is shaded on its own scale, so the darkest cell ' +
    'is the most of that kind. Every column sorts.<span class="short-only"> B2B is a back-to-back, 3 in 4 is three games in four days, ' +
    "and the days are rest days before a game.</span></p></section>";
}
/* League: who is the only tired team, and who is the only fresh one. */
function leagueLuckHtml() {
  var span = state.luckSpan, byTeam = state.computed.byTeam;
  var ranked = nightTable(byTeam, span);
  var reach = Math.max.apply(null, ranked.map(function (r) { return Math.abs(r.points); }).concat([1]));
  ranked.forEach(function (r, i) { r.rank = i + 1; });
  var shown = ranked.filter(function (r) { return state.conf === "All" || CONFERENCE[r.tri] === state.conf; });
  var sort = state.luckSort || { key: "points", dir: 1 };
  if (state.luckSort) shown.sort(function (a, b) { return (a[sort.key] - b[sort.key]) * sort.dir || a.rank - b.rank; });
  function th(key, label) {
    return '<th><button type="button" class="th-sort" data-luck-sort="' + key + '" aria-label="Sort by ' + esc(label) + '">' +
      esc(label) + (sort.key === key ? (sort.dir > 0 ? " ▲" : " ▼") : "") + "</button></th>";
  }
  var h = '<section class="card"><p class="note tf-line luck-terms">' + tfTag("tired") + " played the day before. " + tfTag("fresh") +
    " had a day off. We only count the nights when one team is tired and the other is not.</p>" +
    '<div class="block-head luck-tools">' + segHtml("luck-span", [["all","Whole season"],["played","So far"],["left","Still to come"]], span) +
    '<span class="note strip-key"><i class="luck-key luck-tired"></i>Only tired team <i class="luck-key luck-fresh"></i>Only fresh team</span></div>' +
    '<div class="table-wrap"><table class="data luck-table"><thead><tr><th>Team</th>' + th("tired", "Only tired") +
    th("fresh", "Only fresh") + th("points", "Points") + '<th class="luck-season">Every game, October to April</th></tr></thead><tbody>';
  h += shown.map(function (r) {
    var w = Math.abs(r.points) / reach * 50;
    var cells = byTeam[r.tri].filter(countsRegular).map(function (g) {
      var kind = nightOf(g), off = (span === "played" && g.outcome == null) || (span === "left" && g.outcome != null);
      return '<button type="button" tabindex="-1" class="strip-cell ' + (kind && !off ? "luck-" + kind : "strip-blank") +
        '" data-strip="' + r.tri + "|" + g.game_date_local + '" title="' + esc(TEAM_NAME[r.tri] + " " + fmtDate(g.game_date_local) +
          " " + fixtureLabel(g) + (kind ? " · only " + kind + " team" : "")) + '"></button>';
    }).join("");
    return '<tr class="' + (r.tri === state.team ? "row-chosen" : "") + '"><td><button type="button" class="link-btn league-team" data-league-team="' +
      r.tri + '">' + logoHtml(r.tri, "badge-sm") + esc(shortName(r.tri)) + "</button></td><td>" + r.tired + "</td><td>" + r.fresh +
      '</td><td><span class="luck-points"><span class="luck-track" aria-hidden="true"><i class="' + (r.points < 0 ? "bar-hard" : "bar-easy") +
      '" style="' + (r.points < 0 ? "right:50%" : "left:50%") + ";width:" + w.toFixed(1) + '%"></i></span><strong>' + signed(r.points) +
      '</strong></span></td><td class="luck-season"><span class="strip">' + cells + "</span></td></tr>";
  }).join("");
  return h + '</tbody></table></div><p class="note">Points are an estimate from nine seasons of results: ' + fmt(nightCost("3IN4-B2B"), 1) +
    " for a back-to-back that is also a third game in four days, " + fmt(nightCost("B2B"), 1) + " for any other. A plus means the schedule helped. " +
    "Don’t read too much into it: about 30 points over a season is one win. Tap a team to open it, tap a cell to open that game.</p></section>";
}
function leagueTravelHtml() {
  var sums = allSummaries();
  var ranked = TEAMS.map(function (t) {
    return { tri: t[0], km: sums[t[0]].travelKm };
  }).sort(function (a, b) { return b.km - a.km; });
  var chosen = state.travelTeam || state.team;
  var rank = ranked.findIndex(function (r) { return r.tri === chosen; }) + 1;
  var td = travelDirection(teamRows(chosen));
  var neutral = teamRows(chosen).filter(function (r) { return r.is_neutral_site; });
  var maxKm = ranked[0].km;
  var list = '<div class="travel-list"><p class="note">Kilometres this season, venue to venue.</p>' +
    ranked.map(function (r, i) {
      return '<button type="button" class="travel-row' +
        (r.tri === chosen ? " active" : "") + '" data-travel-team="' + r.tri + '">' +
        "<span>" + (i + 1) + "</span><span>" + esc(shortName(r.tri)) + "</span>" +
        '<span class="travel-track"><i class="' +
        (r.tri === chosen ? "bar-mine" : "bar-tan") + '" style="width:' +
        Math.round(100 * r.km / maxKm) + '%"></i></span><strong>' +
        fmtInt(r.km) + "</strong></button>";
    }).join("") + "</div>";
  var data = routesFor(chosen);
  var homeRow = teamRows(chosen).filter(function (r) { return r.is_home; })[0];
  var map = '<div class="travel-map"><h3>' + esc(shortName(chosen)) + ", " +
    fmtInt(sums[chosen].travelKm) + ' km</h3><p class="note">Number ' + rank +
    " of 30. " + td.eastGames + " trips east (" + fmtInt(td.eastKm) + " km), " +
    td.westGames + " west (" + fmtInt(td.westKm) + " km)" +
    (neutral.length ? ", and " + neutral.length + " neutral-site game" +
      (neutral.length === 1 ? "" : "s") + " in " +
      neutral.map(function (r) { return venueLabel(r); }).join(", ") : "") + ".</p>" +
    mapSvg(data.routes.map(function (r) {
      return { from: r.from, to: r.to, cls: "map-route-mine" }; }),
      data.points,
      homeRow ? [{ lat: +homeRow.venue_lat, lon: +homeRow.venue_lon,
        text: cleanPlace(homeRow.venue_city) }] : [], 380,
      "Travel map for " + TEAM_NAME[chosen]) +
    '<p class="note">Lines join consecutive game cities. They are estimates, ' +
    "not real flight plans.</p></div>";
  return '<section class="card"><div class="travel-grid">' + list + map + "</div></section>";
}
var plState = { search: "", metric: "Last 7 days", team: "All", month: "All",
  week: "All", limit: 20 };
function leagueLoadsHtml() {
  return '<section class="card" id="league-loads"><p class="muted" id="pl-status">' +
    "Loading player logs…</p></section>";
}
function loadLeagueLoads() {
  var holder = $("league-loads");
  if (!holder) return;
  var seq = renderSeq, season = state.season;
  function stillCurrent() {
    return seq === renderSeq && season === state.season &&
      state.view === "league" && state.tabLeague === "loads";
  }
  var done = 0, failed = [];
  Promise.all(TEAMS.map(function (t) {
    return loadLogs(t[0]).then(function () {
      done++;
      var s = $("pl-status");
      if (s && stillCurrent())
        s.textContent = "Loading player logs… " + done + " of 30 teams.";
    }).catch(function () { done++; failed.push(t[0]); });
  })).then(function () {
    var holder2 = $("league-loads");
    if (!holder2 || !stillCurrent()) return;
    var all = [];
    TEAMS.forEach(function (t) {
      all = all.concat(logsFor(t[0], season) || []);
    });
    if (!all.length) {
      holder2.innerHTML = '<p class="empty-state">' +
        (failed.length === TEAMS.length
          ? "Player logs did not load for any team."
          : "No player logs have been published for " +
            seasonLabel(season) + " yet.") +
        ' <button type="button" class="link-btn" id="pl-retry">Try again</button></p>';
      var rb = $("pl-retry");
      if (rb) rb.addEventListener("click", function () { renderScreen(); });
      return;
    }
    var months = Array.from(new Set(all.map(function (l) {
      return String(l.game_date).slice(0, 7); }))).sort();
    var weeks = Array.from(new Set(all.map(function (l) {
      var d = new Date(l._ms), start = Date.UTC(d.getUTCFullYear(), 0, 1);
      return Math.floor((l._ms - start) / 604800000) + 1;
    }))).sort(function (a, b) { return a - b; });
    var partByTeam = {};
    TEAMS.forEach(function (t) {
      partByTeam[t[0]] = participation(logsFor(t[0], season) || []);
    });
    var metrics = ["Last 7 days","More than usual","Total minutes","Average minutes",
      "Total load","Average load","Games","Back-to-backs","Participation"];
    var failedNote = failed.length
      ? '<p class="note pl-failed" role="alert">Player data did not load for ' +
        esc(failed.map(function (tri) { return TEAM_NAME[tri]; }).join(", ")) +
        ", so " + (failed.length === 1 ? "that team is" : "those teams are") +
        " missing from this ranking. " +
        '<button type="button" class="link-btn" id="pl-retry">Try again</button></p>'
      : "";
    holder2.innerHTML = failedNote +
      '<div class="pl-tools">' +
      '<span><label for="pl-search">Search</label><input type="search" id="pl-search" ' +
      'placeholder="Player or team" value="' + esc(plState.search) + '"></span>' +
      '<span><label for="pl-metric">Rank by</label><select id="pl-metric">' +
      metrics.map(function (m) {
        return "<option" + (m === plState.metric ? " selected" : "") + ">" + m + "</option>";
      }).join("") + "</select></span>" +
      '<span><label for="pl-team">Team</label><select id="pl-team">' +
      '<option value="All">All teams</option>' + TEAMS.map(function (t) {
        return '<option value="' + t[0] + '"' +
          (plState.team === t[0] ? " selected" : "") + ">" + esc(t[1]) + "</option>";
      }).join("") + "</select></span>" +
      '<span><label for="pl-month">Month</label><select id="pl-month">' +
      '<option value="All">All months</option>' + months.map(function (m) {
        return '<option value="' + m + '"' + (plState.month === m ? " selected" : "") +
          ">" + monthName(parseDate(m + "-01")) + "</option>";
      }).join("") + "</select></span>" +
      '<span><label for="pl-week">Week</label><select id="pl-week">' +
      '<option value="All">All weeks</option>' + weeks.map(function (w) {
        return '<option value="' + w + '"' + (+plState.week === w ? " selected" : "") +
          ">Week " + w + "</option>";
      }).join("") + "</select></span>" +
      '<span><label for="pl-limit">Show</label><select id="pl-limit">' +
      [[20,"Top 20"],[50,"Top 50"],[0,"All"]].map(function (o) {
        return '<option value="' + o[0] + '"' +
          (plState.limit === o[0] ? " selected" : "") + ">" + o[1] + "</option>";
      }).join("") + "</select></span></div><div id=\"pl-table\"></div>";
    function draw() {
      var filtered = all.filter(function (l) {
        if (plState.team !== "All" && l.team !== plState.team) return false;
        if (plState.month !== "All" &&
            String(l.game_date).slice(0, 7) !== plState.month) return false;
        if (plState.week !== "All") {
          var d = new Date(l._ms), start = Date.UTC(d.getUTCFullYear(), 0, 1);
          if (Math.floor((l._ms - start) / 604800000) + 1 !== +plState.week) return false;
        }
        return true;
      });
      var groups = {};
      filtered.forEach(function (l) {
        var k = l.team + "|" + (l.player_id || l.player);
        (groups[k] = groups[k] || []).push(l);
      });
      /* The last seven days of the games shown, the same dates for everyone. */
      var end = filtered.reduce(function (a, l) { return Math.max(a, l._ms); }, 0), DAY = 86400000;
      function minsIn(list, from, to) {
        return list.reduce(function (s, l) {
          return s + (l._ms > end - from * DAY && l._ms <= end - to * DAY ? +l.minutes || 0 : 0); }, 0);
      }
      var days = [6,5,4,3,2,1,0].map(function (n) { return end - n * DAY; });
      var teamDays = {};
      all.forEach(function (l) { teamDays[l.team + l._ms] = true; });
      var rows = Object.keys(groups).map(function (k) {
        var list = groups[k].sort(function (a, b) { return a._ms - b._ms; });
        var first = list[0];
        var totalMins = list.reduce(function (s, l) { return s + (+l.minutes || 0); }, 0);
        var totalLoad = list.reduce(function (s, l) { return s + (l.load || 0); }, 0);
        var b2b = list.filter(function (l, i) {
          return i > 0 && dayDiff(l._ms, list[i - 1]._ms) === 1; }).length;
        var last7 = Math.round(minsIn(list, 7, 0)), usual = Math.round(minsIn(list, 35, 7) / 4);
        return { photo: first.headshot_url, player: first.player, tri: first.team,
          totalLoad: Math.round(totalLoad * 10) / 10,
          avgLoad: Math.round(totalLoad / list.length * 10) / 10,
          totalMins: Math.round(totalMins),
          avgMins: Math.round(totalMins / list.length * 10) / 10,
          games: list.length, b2b: b2b,
          participation: (partByTeam[first.team] || {})[first.player_id || first.player] || 0,
          last7: last7, usual: usual, more: last7 - usual,
          nights: days.map(function (ms) {
            var i = list.findIndex(function (l) { return l._ms === ms; });
            return { mins: i < 0 ? 0 : Math.round(+list[i].minutes || 0),
              tired: i > 0 && dayDiff(ms, list[i - 1]._ms) === 1,
              missed: i < 0 && !!teamDays[first.team + ms] };
          }) };
      });
      var metricKey = { "Total load":"totalLoad", "Average load":"avgLoad",
        "Total minutes":"totalMins", "Average minutes":"avgMins", "Games":"games",
        "Back-to-backs":"b2b", "Participation":"participation",
        "Last 7 days":"last7", "More than usual":"more" }[plState.metric];
      rows.sort(function (a, b) { return (b[metricKey] || 0) - (a[metricKey] || 0); });
      if (rows[0] && plState.metric === "Last 7 days" && $("league-sentence"))
        $("league-sentence").textContent = rows[0].player + " (" + shortName(rows[0].tri) + ") played the most in the last seven days" +
          (failed.length ? " of the " + (30 - failed.length) + " teams that loaded" : "") + ": " + rows[0].last7 + " minutes, against a usual week of " +
          rows[0].usual + ".";
      var q = plState.search.toLowerCase();
      if (q) rows = rows.filter(function (r) {
        return r.player.toLowerCase().indexOf(q) >= 0 ||
          (TEAM_NAME[r.tri] || "").toLowerCase().indexOf(q) >= 0;
      });
      if (plState.limit > 0) rows = rows.slice(0, plState.limit);
      var table = $("pl-table");
      if (!rows.length) {
        table.innerHTML = '<p class="empty-state">No players match. Clear the search ' +
          "or widen the filters.</p>";
        return;
      }
      /* His last seven days, night by night. The days are the same for everyone,
         so the columns line up from one player to the next. */
      var tall = Math.max.apply(null, rows.map(function (r) {
        return Math.max.apply(null, r.nights.map(function (n) { return n.mins; })); }).concat([40]));
      function shown(r) {
        var v = r[metricKey] || 0;
        return plState.metric === "More than usual" ? signed(v) + " min"
          : /minutes|days/.test(plState.metric) ? fmtInt(v) + " min"
          : plState.metric === "Participation" ? v + "%" : /load/.test(plState.metric) ? fmt(v, 1) : fmtInt(v);
      }
      function against(r) {
        return plState.metric === "Last 7 days" ? "usual week " + r.usual
          : plState.metric === "More than usual" ? r.last7 + ", usual " + r.usual : r.last7 + " in 7 days";
      }
      function strip(r) {
        return '<span class="pl-nights" role="img" aria-label="' + esc(r.nights.map(function (n, i) {
          return n.mins ? fmtDate(new Date(days[i]).toISOString().slice(0, 10)) + ": " + n.mins + " minutes" +
            (n.tired ? ", second night of a back-to-back" : "") : ""; }).filter(Boolean).join(". ") || "No games in these seven days") + '">' +
          r.nights.map(function (n) {
            return "<span>" + (n.mins ? "<b>" + n.mins + '</b><i class="' + (n.tired ? "bar-mine" : "bar-tan") +
              '" style="height:' + (30 * n.mins / tall).toFixed(1) + 'px"></i>'
              : n.missed ? '<i class="pl-missed"></i>' : "") + "</span>";
          }).join("") + "</span>";
      }
      table.innerHTML = '<p class="chart-key pl-key"><span><i class="bar-tan"></i>Minutes that night</span>' +
        '<span><i class="bar-mine"></i>Second night of a back-to-back</span>' +
        (rows.some(function (r) { return r.nights.some(function (n) { return n.missed; }); })
          ? '<span><i class="pl-missed"></i>His team played, he did not</span>' : "") + "</p>" +
        '<div class="pl-head"><span>Rank</span><span>Player</span><span>' + esc(plState.metric) + "</span>" +
        '<span class="pl-nights pl-days">' + days.map(function (ms) {
          var d = new Date(ms); return "<span>" + "SMTWTFS"[d.getUTCDay()] + "<b>" + d.getUTCDate() + "</b></span>"; }).join("") + "</span>" +
        "<span>Minutes a game</span><span>Load a game</span><span>Games</span><span>Back-to-backs</span></div>" +
        rows.map(function (r, i) {
          return '<div class="pl-row' + (r.tri === state.team ? " row-chosen" : "") +
            '"><span>' + (i + 1) + '</span><span class="pl-player">' +
            (r.photo ? '<img class="headshot-sm" src="' + esc(r.photo) +
              '" alt="" loading="lazy" onerror="this.remove()">' : "") +
            "<span><strong>" + esc(r.player) + "</strong><small>" +
            esc(shortName(r.tri)) + '<span class="pl-share">, ' + r.participation + "% of games</span></small></span></span>" +
            '<span class="pl-value"><strong>' + shown(r) + "</strong><small>" + against(r) + "</small></span>" + strip(r) +
            "<span>" + fmt(r.avgMins, 1) + "</span><span>" + fmt(r.avgLoad, 1) +
            "</span><span>" + r.games + "</span><span>" + r.b2b + "</span></div>";
        }).join("") +
        '<p class="note">' + "Usual week: the four weeks before, divided by four. The last seven days end on " + fmtDate(new Date(end).toISOString().slice(0, 10)) +
        ". Load combines minutes with how little rest the player had.</p>";
    }
    $("pl-search").addEventListener("input", function (e) {
      plState.search = e.target.value; draw();
    });
    $("pl-metric").addEventListener("change", function (e) {
      plState.metric = e.target.value; draw();
    });
    $("pl-team").addEventListener("change", function (e) {
      plState.team = e.target.value; draw();
    });
    $("pl-month").addEventListener("change", function (e) {
      plState.month = e.target.value; draw();
    });
    $("pl-week").addEventListener("change", function (e) {
      plState.week = e.target.value; draw();
    });
    $("pl-limit").addEventListener("change", function (e) {
      plState.limit = +e.target.value; draw();
    });
    draw();
    var retry = $("pl-retry");
    if (retry) retry.addEventListener("click", function () { renderScreen(); });
  }).catch(function (e) {
    var holder2 = $("league-loads");
    if (!stillCurrent()) return;
    if (holder2) holder2.innerHTML = '<p class="empty-state">Player logs unavailable: ' +
      esc(e.message) + ' <button type="button" class="link-btn" id="pl-retry">Try again</button></p>';
    var b = $("pl-retry");
    if (b) b.addEventListener("click", loadLeagueLoads);
  });
}
function renderLeague(el) {
  var h = leagueHead(state.tabLeague) + leagueTabsHtml();
  if (state.tabLeague === "schedule") h += leagueScheduleHtml();
  else if (state.tabLeague === "rest") h += leagueRestHtml();
  else if (state.tabLeague === "luck") h += leagueLuckHtml();
  else if (state.tabLeague === "travel") h += leagueTravelHtml();
  else if (state.tabLeague === "model") h += modelHtml();
  else h += leagueLoadsHtml();
  el.innerHTML = h;
  bindCommon(el);
  el.querySelectorAll("[data-league-tab]").forEach(function (b) {
    b.addEventListener("click", function () {
      state.tabLeague = b.getAttribute("data-league-tab");
      syncURL(true); renderScreen();
    });
  });
  var sel = $("league-select");
  if (sel) sel.addEventListener("change", function () {
    var v = sel.value;
    if (v.indexOf("sort-") === 0) {
      var key = { "sort-density":"avg", "sort-b2b":"b2b", "sort-3in4":"three" }[v];
      state.leagueSort = { key: key, dir: -1 };
      renderScreen();
    } else {
      state.tabLeague = v; syncURL(true); renderScreen();
    }
  });
  el.querySelectorAll("[data-seg]").forEach(function (b) {
    b.addEventListener("click", function () {
      var name = b.getAttribute("data-seg"), value = b.getAttribute("data-value");
      if (name === "conf") state.conf = value;
      else if (name === "whose") { state.whose = value; state.leagueSort = null; }
      else if (name === "rest-loc") state.restLoc = value;
      else if (name === "luck-span") { state.luckSpan = value; state.luckSort = null; }
      renderScreen();
    });
  });
  el.querySelectorAll("[data-league-sort]").forEach(function (b) {
    b.addEventListener("click", function () {
      var key = b.getAttribute("data-league-sort");
      if (state.leagueSort && state.leagueSort.key === key)
        state.leagueSort.dir = -state.leagueSort.dir;
      else state.leagueSort = { key: key, dir: -1 };
      renderScreen();
    });
  });
  el.querySelectorAll("[data-luck-sort]").forEach(function (b) {
    b.addEventListener("click", function () {
      var key = b.getAttribute("data-luck-sort");
      var cur = state.luckSort || { key: "points", dir: 1 };
      state.luckSort = { key: key, dir: cur.key === key ? -cur.dir : -1 };
      renderScreen();
    });
  });
  el.querySelectorAll("[data-rest-sort]").forEach(function (b) {
    b.addEventListener("click", function () {
      var key = b.getAttribute("data-rest-sort");
      if (state.restSort && state.restSort.key === key)
        state.restSort.dir = -state.restSort.dir;
      else state.restSort = { key: key, dir: -1 };
      renderScreen();
    });
  });
  el.querySelectorAll("[data-league-team]").forEach(function (b) {
    b.addEventListener("click", function () {
      state.team = b.getAttribute("data-league-team");
      state.travelTeam = state.team;
      goTo("team", true);
    });
  });
  el.querySelectorAll("[data-strip]").forEach(function (b) {
    b.addEventListener("click", function () {
      var parts = b.getAttribute("data-strip").split("|");
      openGame(parts[0], parts[1]);
    });
  });
  el.querySelectorAll("[data-travel-team]").forEach(function (b) {
    b.addEventListener("click", function () {
      state.travelTeam = b.getAttribute("data-travel-team");
      renderScreen();
    });
  });
  if (state.tabLeague === "loads") loadLeagueLoads();
  if (state.tabLeague === "model") loadModelCard();
}

/* ----- Weights panel ----- */
var FINE_GROUPS = [
  { title: "Home and away", settings: [["home","Home games"],["away","Away games"]] },
  { title: "Travel and direction", settings: [
    ["travelyes","Game with travel"],["travelno","Game without travel"],
    ["east","Direction eastbound"],["west","Direction westbound"],
    ["neutral","Within same zone"]] },
  { title: "Time zones crossed", settings: [
    ["0neutral","No zone change"],["1east","1 zone east"],["2east","2 zones east"],
    ["3east","3 zones east"],["1west","1 zone west"],["2west","2 zones west"],
    ["3west","3 zones west"]] },
  { title: "Days since the last game", settings: [
    ["1day","1 day"],["2day","2 days"],["3day","3 days"],["4day","4 days"],
    ["5day","5+ days"]] },
  { title: "Crowded schedule", settings: [
    ["G3in4b2b","3 games in 4 days, back-to-back"],["G3in4","3 games in 4 days"],
    ["Gb2b","Back-to-back"],["G1d","1 rest day"],["G2d","2 rest days"],
    ["G3d","3+ rest days"]] }
];
var QUICK_LABELS = [
  ["rest","Rest","Days off, back-to-backs, three games in four days"],
  ["travel","Travel","Whether the team had to travel for the game"],
  ["zones","Time zones","Zones crossed, and east or west"],
  ["homeAway","Home or away","Where the game is played"]
];
var weightsTimer = null, weightsOpenGroups = {};
/* While a slider is being dragged its DOM node must survive: the
   screen behind re-renders, the panel only refreshes in place. */
var keepWeightsPanel = false;
function scheduleWeightsRender() {
  clearTimeout(weightsTimer);
  weightsTimer = setTimeout(function () {
    recompute(); syncURL(); renderHeader();
    keepWeightsPanel = true;
    renderScreen();
    keepWeightsPanel = false;
    updateWeightsPanelInPlace();
  }, 120);
}
function updateWeightsPanelInPlace() {
  var root = $("weights-root");
  if (!root || state.panel !== "weights") return;
  var examples = $("weights-examples");
  if (examples) examples.outerHTML = weightsExamplesHtml();
  var preset = presetNameFor(state.weights);
  state.preset = preset;
  root.querySelectorAll("[data-preset]").forEach(function (b) {
    var on = b.getAttribute("data-preset") === preset;
    b.classList.toggle("active", on);
    b.setAttribute("aria-pressed", String(on));
  });
  var note = $("preset-note");
  if (note) note.textContent =
    presetNote(preset);
  root.querySelectorAll("[data-weight]").forEach(function (input) {
    if (document.activeElement === input) return;
    var key = input.getAttribute("data-weight");
    input.value = state.weights[key];
    var val = $("val-" + key);
    if (val) val.textContent =
      fmt(state.weights[key], state.weights[key] % 1 ? 2 : 0);
  });
}
function weightsExamplesHtml() {
  if (!state.computed) return "";
  /* Each set of weights is scored on its own season range, matching
     the renormalising scale the app itself uses. */
  var scores = exampleScores(state.weights,
    state.currentRawMin, state.currentRawMax);
  var defaults = exampleScores(DEFAULT_WEIGHTS,
    state.defaultRawMin, state.defaultRawMax);
  var sums = allSummaries();
  var mine = sums[state.team];
  var baseComp = computeSeason(state.games, DEFAULT_WEIGHTS, state.rolling);
  var baseAvg = seasonSummary(baseComp.byTeam[state.team]).avgIndex;
  var ranks = leagueRanks();
  var myRank = (ranks.filter(function (x) { return x.team === state.team; })[0] || {}).rank;
  var delta = Math.round(10 * (mine.avgIndex - baseAvg)) / 10;
  return '<div class="weights-examples" id="weights-examples"><h2>What a hard game looks like</h2>' +
    '<p class="verdict">' + esc(weightsSentence(scores)) + "</p>" +
    '<div class="example-list">' + scores.map(function (s, i) {
      return '<div class="example-row"><span>' + esc(s.label) + "</span>" +
        '<span class="example-track"><i class="' +
        (s.secondNight ? "bar-hard" : "bar-easy") + '" style="width:' + s.score +
        '%"></i><b class="example-default" style="left:' + defaults[i].score +
        '%" title="Default ' + defaults[i].score + '"></b></span>' +
        "<strong>" + s.score + '</strong><small>default ' + defaults[i].score +
        "</small></div>";
    }).join("") + "</div>" +
    '<p class="note">Red bars are second nights. The black mark is the default score.</p>' +
    '<div class="weights-team"><span><strong>' + fmt(mine.avgIndex, 1) + "</strong>" +
    "<small>" + esc(shortName(state.team)) + "'s season density, " +
    ordinal(myRank) + ' of 30</small></span><span><strong>' +
    (delta > 0 ? "+" : "") + fmt(delta, 1) + "</strong><small>against default</small></span>" +
    '<p class="note">All 30 teams are recalculated under these weights, ' +
    "so the rank moves too.</p></div></div>";
}
function renderWeightsPanel() {
  var root = $("weights-root");
  if (!root || state.panel !== "weights") return;
  var preset = presetNameFor(state.weights);
  var h = '<div class="weights-backdrop" id="weights-backdrop"></div>' +
    '<div class="weights-layout">' + weightsExamplesHtml() +
    '<aside class="weights-panel" role="dialog" aria-modal="true" aria-label="Weights">' +
    '<div class="block-head"><h3>Weights</h3>' +
    '<button type="button" class="btn btn-ghost" id="weights-close">Close</button></div>' +
    '<div class="seg preset-seg" role="group" aria-label="Presets">' +
    PRESETS.map(function (x) {
      var p = x[0];
      return '<button type="button" data-preset="' + p + '" class="' +
        (preset === p ? "active" : "") + '" aria-pressed="' + (preset === p) + '">' +
        p + "</button>";
    }).join("") + "</div>" +
    '<p class="note" id="preset-note">' +
    presetNote(preset) + ' <button type="button" class="link-btn inline" id="weights-help">How density works</button></p>' +
    QUICK_LABELS.map(function (q) {
      return '<div class="quick-row"><label for="quick-' + q[0] + '"><strong>' +
        q[1] + '</strong><span class="quick-val" id="quick-val-' + q[0] + '">' +
        fmt(state.quick[q[0]], 1) + '×</span></label><small>' + q[2] + "</small>" +
        '<input type="range" id="quick-' + q[0] + '" data-quick="' + q[0] +
        '" min="0" max="2" step="0.1" value="' + state.quick[q[0]] +
        '" aria-label="' + q[1] + ' quick slider"></div>';
    }).join("") +
    '<div class="quick-row"><label for="rolling-range"><strong>Rolling average</strong>' +
    '<span class="quick-val" id="rolling-val">' + state.rolling + " games</span></label>" +
    '<input type="range" id="rolling-range" min="1" max="31" step="1" value="' +
    state.rolling + '" aria-label="Rolling average games"></div>' +
    "<h4>Fine-tune all 25 settings</h4>" +
    FINE_GROUPS.map(function (group, gi) {
      return '<details class="fine-group" data-fine="' + gi + '"' +
        (weightsOpenGroups[gi] ? " open" : "") + "><summary>" + esc(group.title) +
        "<span>" + group.settings.length + " settings</span></summary>" +
        group.settings.map(function (s) {
          return '<div class="slider-row"><label for="w-' + s[0] + '"><span>' +
            esc(s[1]) + '</span><span class="weight-val" id="val-' + s[0] + '">' +
            fmt(state.weights[s[0]], state.weights[s[0]] % 1 ? 2 : 0) +
            '</span></label><input type="range" id="w-' + s[0] + '" data-weight="' +
            s[0] + '" min="1" max="9" step="0.5" value="' + state.weights[s[0]] +
            '" aria-label="' + esc(s[1]) + ' weight"></div>';
        }).join("") + "</details>";
    }).join("") +
    '<div class="weights-actions"><button type="button" class="btn btn-ghost" id="weights-reset">Reset</button>' +
    '<button type="button" class="btn" id="weights-copy">Copy link with these weights</button></div>' +
    "</aside></div>";
  root.innerHTML = h;
  document.body.classList.add("panel-open");
  $("weights-backdrop").addEventListener("click", closeWeights);
  $("weights-close").addEventListener("click", closeWeights);
  $("weights-help").addEventListener("click", openDensityHelp);
  root.querySelectorAll("[data-preset]").forEach(function (b) {
    b.addEventListener("click", function () {
      var p = b.getAttribute("data-preset");
      state.weights = presetWeights(p);
      state.quickBase = presetWeights(p);
      state.preset = p;
      state.quick = { rest:1, travel:1, zones:1, homeAway:1 };
      if (p === "Default") state.rolling = 7;
      recompute(); syncURL(); renderHeader(); renderScreen(); renderWeightsPanel();
    });
  });
  root.querySelectorAll("[data-quick]").forEach(function (input) {
    input.addEventListener("input", function () {
      var group = input.getAttribute("data-quick");
      state.quick[group] = +input.value;
      /* Scale the base the fine-tuning was folded into, not the
         preset, so fine edits survive a quick move. */
      state.weights = applyQuickSliders(state.quickBase, state.quick);
      var val = $("quick-val-" + group);
      if (val) val.textContent = fmt(+input.value, 1) + "×";
      scheduleWeightsRender();
    });
  });
  $("rolling-range").addEventListener("input", function (e) {
    state.rolling = +e.target.value;
    var val = $("rolling-val");
    if (val) val.textContent = state.rolling + " games";
    scheduleWeightsRender();
  });
  root.querySelectorAll("[data-weight]").forEach(function (input) {
    input.addEventListener("input", function () {
      var key = input.getAttribute("data-weight");
      state.weights[key] = +input.value;
      var group = quickGroupForKey(key);
      if (group) state.quickBase[key] =
        inverseQuickWeight(key, +input.value, state.quick[group]);
      var val = $("val-" + key);
      if (val) val.textContent = input.value;
      scheduleWeightsRender();
    });
  });
  root.querySelectorAll(".fine-group").forEach(function (d) {
    d.addEventListener("toggle", function () {
      weightsOpenGroups[d.getAttribute("data-fine")] = d.open;
    });
  });
  $("weights-reset").addEventListener("click", function () {
    state.weights = Object.assign({}, DEFAULT_WEIGHTS);
    state.quickBase = Object.assign({}, DEFAULT_WEIGHTS);
    state.rolling = 7; state.preset = "Default";
    state.quick = { rest:1, travel:1, zones:1, homeAway:1 };
    recompute(); syncURL(); renderHeader(); renderScreen(); renderWeightsPanel();
  });
  $("weights-copy").addEventListener("click", function () { copyLink(this); });
}
function openWeights(focusPanel) {
  state.panel = "weights";
  syncURL();
  renderWeightsPanel();
  if (focusPanel !== false) {
    var close = $("weights-close");
    if (close) close.focus();
  }
}
function closeWeights() {
  state.panel = null;
  syncURL();
  $("weights-root").innerHTML = "";
  document.body.classList.remove("panel-open");
  var btn = $("weights-btn");
  if (btn) (btn.offsetParent ? btn : $("more-btn")).focus();
}

/* ----- screen router ----- */
var wakingTimer = null;
function renderScreen() {
  renderSeq++;
  var el = $("screen");
  var titleGame = state.view === "game" && state.computed
    ? selectedGame() : null;
  document.title = documentTitle(state.view, {
    team: TEAM_NAME[state.team],
    game: titleGame ? shortName(titleGame.opponent) +
      (titleGame.is_home ? " at " : " v ") + shortName(titleGame.team) +
      ", " + fmtDate(titleGame.game_date_local) +
      (cupLabel(titleGame) ? ", " + cupLabel(titleGame) : "") : null
  });
  clearTimeout(wakingTimer);
  if (state.loading) {
    el.innerHTML = skeletonHtml();
    wakingTimer = setTimeout(function () {
      var note = $("waking-note");
      if (note) note.textContent = "Waking the data server, this can take a minute.";
    }, 8000);
    return;
  }
  if (state.loadError) {
    el.innerHTML = errorHtml(state.loadError);
    bindCommon(el);
    return;
  }
  if (!state.computed) { el.innerHTML = skeletonHtml(); return; }
  if (state.view === "team") renderTeam(el);
  else if (state.view === "game") renderGame(el);
  else if (state.view === "players") renderPlayers(el);
  else renderLeague(el);
  if (state.panel === "weights" && !keepWeightsPanel) renderWeightsPanel();
  /* A link with ?help=density opens the explanation, once. */
  if (state.help) { state.help = false; openDensityHelp(); }
}

/* ----- init ----- */
function init() {
  readAddress();
  var teamSel = $("team-filter");
  TEAMS.forEach(function (t) {
    var o = document.createElement("option");
    o.value = t[0]; o.textContent = t[1]; teamSel.appendChild(o);
  });
  var seasonSel = $("season-filter");
  seasonSel.innerHTML = seasonOptions();
  teamSel.addEventListener("change", function () { changeTeam(teamSel.value); });
  seasonSel.addEventListener("change", function () { changeSeason(+seasonSel.value); });
  document.querySelectorAll("[data-nav]").forEach(function (b) {
    b.addEventListener("click", function (e) {
      e.preventDefault();
      goTo(b.getAttribute("data-nav"), true);
    });
  });
  $("watching-btn").addEventListener("click", openWatching);
  $("more-btn").addEventListener("click", openMore);
  $("weights-btn").addEventListener("click", function () { openWeights(true); });
  bindMoreItems($("footer"));
  $("modal-close").addEventListener("click", closeModal);
  $("modal-backdrop").addEventListener("click", function (e) {
    if (e.target === this) closeModal();
  });
  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") {
      if (!$("modal-backdrop").classList.contains("hidden")) closeModal();
      else if (state.panel === "weights") closeWeights();
      else closeHeaderPanel();
    }
    if (e.key === "Tab" && state.panel === "weights" && $("modal-backdrop").classList.contains("hidden")) {
      var panel = document.querySelector(".weights-panel");
      if (!panel) return;
      var focusables = panel.querySelectorAll(
        "button, input, select, summary, [tabindex]");
      if (!focusables.length) return;
      var first = focusables[0], last = focusables[focusables.length - 1];
      if (e.shiftKey && document.activeElement === first) {
        e.preventDefault(); last.focus();
      } else if (!e.shiftKey && document.activeElement === last) {
        e.preventDefault(); first.focus();
      }
    }
  });
  document.addEventListener("click", function (e) {
    var panel = $("header-panel");
    if (panel.classList.contains("hidden")) return;
    /* The click that opens Watching replaces the panel contents, so
       by the time this runs the original target is detached and
       panel.contains() says outside. composedPath remembers the
       path the click actually took. */
    var path = e.composedPath ? e.composedPath() : [];
    if (path.indexOf(panel) >= 0 || panel.contains(e.target) ||
        e.target === $("watching-btn") || e.target === $("more-btn") ||
        (e.target && !document.contains(e.target)))
      return;
    closeHeaderPanel();
  });
  window.addEventListener("popstate", function () {
    var oldSeason = state.season;
    readAddress();
    renderHeader();
    if (state.season !== oldSeason || !state.computed) {
      loadSeason();
    } else {
      recompute();
      if (state.panel !== "weights") {
        $("weights-root").innerHTML = "";
        document.body.classList.remove("panel-open");
      }
      renderScreen();
    }
  });
  renderHeader();
  syncURL();
  loadSeason();
}
init();
})();
