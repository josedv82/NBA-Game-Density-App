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

/* Right-controlbar weights: defaults exactly as audited (AUDIT §3). */
var DEFAULT_WEIGHTS = {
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

function normCity(c) { // legacy city labels: Knicks/Nets both "New York"
  if (!c) return "";
  c = String(c).trim();
  if (c === "Brooklyn") return "New York";
  return c;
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
  var travelled = prev ? normCity(g.venue_city) !== normCity(prev.venue_city)
    : !!(g.homeCity && normCity(g.venue_city) !== normCity(g.homeCity));
  var travel = travelled ? w.travelyes : w.travelno;
  var shift = 0;
  if (prev && g.tz_offset_change_hours != null && isFinite(+g.tz_offset_change_hours))
    shift = Math.max(-3, Math.min(3, Math.round(+g.tz_offset_change_hours)));
  var shiftW = shift === 0 ? w["0neutral"]
    : shift > 0 ? w[shift + "east"] : w[(-shift) + "west"];
  var direction = shift > 0 ? w.east : shift < 0 ? w.west : w.neutral;
  return { raw: location + rest + elapsed + travel + shiftW + direction,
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
   2dp then ×100 as audited), MovIndex, and opponent mirrors. */
function computeSeason(games, weights, rolling) {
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
      r.rawIndex = f.raw; r.travelled = f.travelled; r.shift = f.shift;
      r.prevCity = i ? list[i-1].venue_city : r.homeCity;
      r.prevLat = i ? list[i-1].venue_lat : r.homeLat;
      r.prevLon = i ? list[i-1].venue_lon : r.homeLon;
      r.isOpener = i===0;
    });
  });
  var raws = rows.map(function (r) { return r.rawIndex; });
  var mn = Math.min.apply(null, raws), mx = Math.max.apply(null, raws);
  rows.forEach(function (r) {
    r.index = mx > mn ? Math.round(((r.rawIndex - mn) / (mx - mn)) * 100) / 100 * 100 : 0;
    r.index = Math.round(r.index);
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
  var idx=rows.map(function(r){return r.index;}).filter(function(v){return v!=null;});
  function n(f){return rows.filter(f).length;}
  return {games:rows.length,
    avgIndex: idx.length?Math.round(10*idx.reduce(function(a,b){return a+b;},0)/idx.length)/10:null,
    b2b:n(function(r){return r.profile==="B2B"||r.profile==="3IN4-B2B";}),
    threeInFour:n(function(r){return r.profile==="3IN4"||r.profile==="3IN4-B2B";}),
    restDeficit2:n(function(r){return r.restDays!=null&&r.oppRestDays!=null&&(r.restDays-r.oppRestDays)<=-2;}),
    travelKm:Math.round(rows.reduce(function(a,r){return a+(+r.travel_distance_km||0);},0)),
    wins:n(function(r){return r.outcome==="W";}), losses:n(function(r){return r.outcome==="L";})};
}
function calendarWeeks(rows) {
  if(!rows.length) return [];
  var byDate={}; rows.forEach(function(r){byDate[r.game_date_local]=r;});
  var first=rows[0]._ms, last=rows[rows.length-1]._ms;
  var start=first-((new Date(first).getUTCDay()+6)%7)*86400000;
  var weeks=[];
  for(var w=start; w<=last; w+=7*86400000){ var days=[];
    for(var d=0; d<7; d++){ var ms=w+d*86400000;
      var iso=new Date(ms).toISOString().slice(0,10);
      days.push({date:iso, game:byDate[iso]||null}); }
    weeks.push(days); }
  return weeks;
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
    if(g.score_for!=null&&g.score_against!=null){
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
  var travel=clamp((+g.travel_distance_km||0)/500,0,8);
  f.push({label:"Travel into game ("+Math.round(+g.travel_distance_km||0)+" km)",value:r1(travel)});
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
  var byDate={}; (teamRowsList||[]).forEach(function(r){byDate[r.game_date_local]=r;});
  var played=logs.filter(function(l){return +l.minutes>0;});
  var mins=played.reduce(function(a,l){return a+(+l.minutes||0);},0);
  var wIndex=0,wMins=0,altMins=0,altGames=0,highAltMins=0;
  played.forEach(function(l){ var r=byDate[l.game_date]; if(!r) return;
    if(r.index!=null){wIndex+=(+l.minutes)*r.index; wMins+=+l.minutes;}
    if(r.venue_elevation_m!=null){altMins+=(+l.minutes)*(+r.venue_elevation_m);
      if(+r.venue_elevation_m>=1500){altGames++; highAltMins+=+l.minutes;}} });
  var last=played.length?played[played.length-1]._ms:null;
  function minsBetween(a,b){return played.filter(function(l){return l._ms>a&&l._ms<=b;})
    .reduce(function(s,l){return s+(+l.minutes||0);},0);}
  var acute=last?minsBetween(last-7*86400000,last):0;
  var chronicWeekly=last?minsBetween(last-35*86400000,last-7*86400000)/4:0;
  return {minutes:Math.round(mins),
    minutesWeightedIndex:wMins?Math.round(10*wIndex/wMins)/10:null,
    acute7:Math.round(acute), chronicWeekly:Math.round(chronicWeekly),
    acuteChronic:chronicWeekly>0?Math.round(100*acute/chronicWeekly)/100:null,
    altitudeWeightedM:wMins?Math.round(altMins/Math.max(1,played.reduce(function(a,l){var r=byDate[l.game_date];return a+(r&&r.venue_elevation_m!=null?+l.minutes:0);},0))):null,
    highAltitudeGames:altGames, highAltitudeMinutes:Math.round(highAltMins)};
}
function travelDirection(rows){
  var east={games:0,km:0},west={games:0,km:0},net=0,late=0,sleepN=0;
  rows.forEach(function(r){ var sh=+r.tz_offset_change_hours||0; net+=sh;
    var km=+r.travel_distance_km||0;
    if(sh>0){east.games++;east.km+=km;} else if(sh<0){west.games++;west.km+=km;}
    if(r.tipoff_utc){ var t=new Date(r.tipoff_utc);
      if(!isNaN(t)){ var localHour=(t.getUTCHours()+t.getUTCMinutes()/60+(+r.venue_lon||0)/15+24)%24;
        var sleep=(localHour+3.5)%24; sleepN++;
        if(sleep>=2&&sleep<6) late++; } } });
  return {eastGames:east.games,eastKm:Math.round(east.km),westGames:west.games,
    westKm:Math.round(west.km),netShift:Math.round(net*10)/10,
    lateSleepGames:late,sleepGames:sleepN};
}
function returnRamp(logs, returnMs){
  var after=logs.filter(function(l){return l._ms>=returnMs&&l._ms<returnMs+14*86400000&&+l.minutes>0;});
  var before=logs.filter(function(l){return l._ms<returnMs&&+l.minutes>0;});
  function mpg(list){return list.length?Math.round(10*list.reduce(function(a,l){return a+(+l.minutes||0);},0)/list.length)/10:null;}
  return {games14:after.length, minutes14:Math.round(after.reduce(function(a,l){return a+(+l.minutes||0);},0)),
    mpg14:mpg(after), baselineMpg:mpg(before)};
}


/* Injury listings anchor (handoff section 2): cap at today, never at
   the last played game, so reports newer than that game still count. */
function injuryWindow(selected, rows, today) {
  var to = selected && selected < today ? selected : today;
  var d = new Date(to + "T00:00:00Z"); d.setUTCDate(d.getUTCDate() - 30);
  return { from: d.toISOString().slice(0,10), to: to,
           capped: !!(selected && selected > today) };
}

function regularSeasonOnly(games){
  var regular=(games||[]).filter(function(g){return !g.season_phase||g.season_phase==="regular";});
  /* NBA Cup final: the API marks it regular, but it does not count as a
     regular-season game. Both finalists then show 83 games. Drop a
     neutral-site game only when both teams have more than 82 regular
     games, which identifies the final and nothing else (international
     neutral-site games still count). */
  var counts={}; regular.forEach(function(g){counts[g.team]=(counts[g.team]||0)+1;});
  return regular.filter(function(g){
    return !(g.is_neutral_site && counts[g.team]>82 && counts[g.opponent]>82);
  });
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
function splitAvailability(groups, anchorMs) {
  var DAY = 86400000, current = [], recent = [];
  function last(g) { return parseDate(g.latest && g.latest.last); }
  function listed(g) {
    return /out|doubt|quest/i.test(g.latest && g.latest.status || "");
  }
  var newest = (groups || []).map(last)
    .filter(function (t) { return t != null && t <= anchorMs + DAY; })
    .reduce(function (a, b) { return Math.max(a, b); }, 0);
  var fresh = anchorMs - newest <= 2 * DAY; // older than two days: nobody is out
  (groups || []).forEach(function (g) {
    (fresh && listed(g) && last(g) >= newest ? current : recent).push(g);
  });
  return { current: current, recent: recent };
}
if (typeof module !== "undefined" && module.exports) {
  module.exports = { deriveProfile, rawIndex, movingIndex, computeSeason,
                     restIndex, annotatePlayerLoads, DEFAULT_WEIGHTS, parseDate, watchFlags, seasonSummary, calendarWeeks, loadMetrics, travelDirection, returnRamp, annotateEloForm, gameDifficulty, injuryWindow, regularSeasonOnly, nextGame, defaultGameDate, splitAvailability, twoPoint, PROFILE_LABEL };
}

/* ---------- browser app ---------- */
if (typeof document !== "undefined") (function () {
var $ = function (id) { return document.getElementById(id); };
function sectionHead(eyebrow,title,desc){return '<div class="section-head"><span>'+esc(eyebrow)+'</span><h3>'+esc(title)+'</h3>'+(desc?'<p class="muted">'+esc(desc)+'</p>':"")+'</div>';}
function esc(s) { return String(s == null ? "" : s)
  .replace(/&/g,"&amp;").replace(/</g,"&lt;").replace(/>/g,"&gt;")
  .replace(/"/g,"&quot;"); }
function fmt(v, dp) { return v == null || !isFinite(+v) ? "—" : (+v).toFixed(dp == null ? 0 : dp); }
function monthName(ms) { return ["January","February","March","April","May","June",
  "July","August","September","October","November","December"][new Date(ms).getUTCMonth()]; }
function nickname(name) {
  var last = String(name).split(" ").pop();
  return {"Cavaliers":"Cavs","Mavericks":"Mavs","Timberwolves":"Wolves"}[last] || last;
}
function profileChip(p) {
  if (!p) return '<span class="profile p-unknown">Density Unknown</span>';
  return '<span class="profile p-' + p.replace("+","p") + '">' + esc(PROFILE_LABEL[p]||p) + "</span>";
}
function indexColor(v) { // blue -> pale -> red, centred on league median ~52
  if (v == null) return "";
  var t = Math.max(-1, Math.min(1, (v - 52) / 18));
  var c = t < 0 ? [36+Math.round(190*(1+t)),90+Math.round(140*(1+t)),122+Math.round(110*(1+t))]
                : [226+Math.round(20*t),230-Math.round(165*t),232-Math.round(180*t)];
  return "background:rgb(" + c[0] + "," + c[1] + "," + c[2] + ");color:#17202a";
}
function fmtDate(iso){ var ms=parseDate(iso); if(ms==null) return esc(iso||"");
  var d=new Date(ms); return ["Sun","Mon","Tue","Wed","Thu","Fri","Sat"][d.getUTCDay()]+" "+d.getUTCDate()+" "+
   ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"][d.getUTCMonth()]; }

var now = new Date();
var latestSeason = now.getMonth() >= 9 ? now.getFullYear() : now.getFullYear() - 1;
var state = {
  season: latestSeason, team: "ATL", date: null,
  weights: Object.assign({}, DEFAULT_WEIGHTS), rolling: 7,
  games: [], computed: null, section: "teambyteam", view: "overview",
  logsByTeam: {}, logsLoading: {}, allLogsLoaded: false,
  player: null, lastN: 82, prevSeason: null, prevLoading: false
};
var watchlist=[]; try{watchlist=JSON.parse(localStorage.getItem("gd-watchlist")||"[]");}catch(e){}
function saveWatch(){try{localStorage.setItem("gd-watchlist",JSON.stringify(watchlist));}catch(e){}}

/* Shareable URL state: ?team=DEN&season=2026&tab=heatmap&section=allteams */
var urlParams = new URLSearchParams(location.search);
if (urlParams.get("season")) state.season = +urlParams.get("season") || state.season;
if (urlParams.get("team")) state.team = urlParams.get("team").toUpperCase();
if (urlParams.get("section")) state.section = urlParams.get("section");
if (urlParams.get("date")) state.date = urlParams.get("date");
if (urlParams.get("player")) state.player = urlParams.get("player");
if (urlParams.get("w")) { try { var wObj=JSON.parse(urlParams.get("w"));
  Object.keys(wObj).forEach(function(k){ if(k in DEFAULT_WEIGHTS) state.weights[k]=+wObj[k]; });
  if(urlParams.get("rolling")) state.rolling=+urlParams.get("rolling")||7; } catch(e){} }
state.tab = urlParams.get("tab") || null;
state.view = urlParams.get("view") || null;
if (!state.view) { /* old links: section/tab -> view */
  var tabView = {gamecard:"matchup", playerload:"players", density:"schedule",
    scheduletable:"schedule", rollingdensity:"schedule", outcome:"schedule",
    densityall:"league", densitycounts:"league", heatmap:"league",
    flightroutes:"league", playerloads:"league"};
  state.view = tabView[state.tab] || (state.section === "allteams" ? "league" : "overview");
}
function weightsCustom(){ return Object.keys(DEFAULT_WEIGHTS).some(function(k){return state.weights[k]!==DEFAULT_WEIGHTS[k];})||state.rolling!==7; }
function syncURL(push) {
  var p = new URLSearchParams();
  p.set("team", state.team); p.set("season", state.season);
  p.set("view", state.view || "overview");
  if (state.date) p.set("date", state.date);
  if (state.player) p.set("player", state.player);
  if (weightsCustom()) { var diff={}; Object.keys(DEFAULT_WEIGHTS).forEach(function(k){
    if(state.weights[k]!==DEFAULT_WEIGHTS[k]) diff[k]=state.weights[k]; });
    p.set("w", JSON.stringify(diff)); p.set("rolling", state.rolling); }
  var url = location.pathname + "?" + p.toString();
  if (push && url !== location.pathname + location.search) history.pushState(null, "", url);
  else history.replaceState(null, "", url);
  var vb=$("verdict"); if(vb&&weightsCustom()&&vb.innerHTML.indexOf("Custom weights")<0)
    vb.innerHTML += ' · <strong>Custom weights</strong>';
}
function seasonLabel(y) { return y + "-" + String((y + 1) % 100).padStart(2, "0"); }

/* Loader with progress + visible errors. No silent sample fallback. */
var loaderTimer = null;
function showLoader(status, pct) {
  $("loader").classList.remove("hidden");
  $("loader-retry").classList.add("hidden");
  $("loader-status").textContent = status;
  if (pct != null) $("loader-bar").style.width = pct + "%";
  var started = Date.now();
  clearInterval(loaderTimer);
  loaderTimer = setInterval(function () {
    var s = Math.round((Date.now() - started) / 1000);
    $("loader-note").textContent = s > 8
      ? "Still loading (" + s + "s). The API can take a minute to wake up after being idle."
      : "";
    var bar = $("loader-bar"), w = parseFloat(bar.style.width) || 5;
    if (w < 92) bar.style.width = (w + 1.5) + "%";
  }, 1000);
}
function hideLoader() { clearInterval(loaderTimer); $("loader").classList.add("hidden"); }
function showError(msg) {
  var b = $("error-banner"); b.textContent = msg; b.classList.remove("hidden");
}
function clearError() { $("error-banner").classList.add("hidden"); }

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
        throw new Error("Timed out waiting for " + url + ". The API may still be waking up — try Retry.");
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

function loadSeason() {
  clearError(); syncURL(); var sk=$("skeleton"); if(sk) sk.classList.remove("hidden");
  showLoader("Loading " + seasonLabel(state.season) + " schedule from airball_api…", 15);
  var url = API_BASE + "/v1/schedule?season=" + state.season;
  return fetchJSON(url).then(function (payload) {
    var games = unwrap(payload, "games");
    if (!games || !games.length)
      throw new Error("The API returned no games for season " + state.season +
        " (" + url + "). Nothing has been substituted.");
    state.games = regularSeasonOnly(games);
    state.logsByTeam = {}; state.allLogsLoaded = false; state.player = null;
    recompute();
    $("loader-bar").style.width = "100%";
    hideLoader(); var sk2=$("skeleton"); if(sk2) sk2.classList.add("hidden"); renderAll();
  }).catch(function (e) {
    $("loader-status").textContent = "Loading failed.";
    $("loader-note").textContent = e.message;
    $("loader-retry").classList.remove("hidden");
    showError(e.message);
  });
}
function recompute() {
  state.computed = computeSeason(state.games, state.weights, state.rolling);
  var mine = teamRows();
  if (!mine.some(function (r) { return r.game_date_local === state.date; }))
    state.date = defaultGameDate(mine, Date.now());
}
function teamRows(tri) {
  return (state.computed.byTeam[tri || state.team] || []).slice();
}
function selectedGame() {
  return teamRows().filter(function (r) {
    return r.game_date_local === state.date; })[0] || null;
}
function oppRow(g) {
  return teamRows(g.opponent).filter(function (r) {
    return r.game_date_local === g.game_date_local; })[0] || null;
}

/* Player logs, fetched per team on demand and cached for the season. */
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
function loadLogs(tri) {
  if (state.logsByTeam[tri]) return Promise.resolve(state.logsByTeam[tri]);
  if (state.logsLoading[tri]) return state.logsLoading[tri];
  var url = API_BASE + "/v1/players/game-logs?season=" + state.season + "&team=" + tri;
  state.logsLoading[tri] = fetchJSON(url).then(function (payload) {
    var logs = unwrap(payload, "logs");
    if (!logs) throw new Error("Unexpected player-log response from " + url);
    state.logsByTeam[tri] = logs.map(function (l) { return normaliseLog(l, tri); });
    reannotateLoads();
    delete state.logsLoading[tri];
    return state.logsByTeam[tri];
  }).catch(function (e) { delete state.logsLoading[tri]; throw e; });
  return state.logsLoading[tri];
}
/* Load is normalised over every log loaded so far this season; once
   Player Loads has fetched all 30 teams that is the full season,
   matching the original. The scope is stated wherever Load is shown. */
function reannotateLoads() {
  var all = [];
  Object.keys(state.logsByTeam).forEach(function (t) {
    all = all.concat(state.logsByTeam[t]); });
  annotatePlayerLoads(all);
  state.allLogsLoaded = Object.keys(state.logsByTeam).length >= 30;
}
function loadScopeNote() {
  return "Load is on a fixed 0–100 scale (rest index x minutes, capped at 5 x 48 minutes), so figures do not change as more teams load.";
}

/* ---------- generic sortable/searchable table ---------- */
var tableSeq = 0;
function dataTable(opts) {
  var id = "tbl" + (++tableSeq);
  var rows = opts.rows.slice();
  var sortKey = null, sortDir = 1, query = "";
  var wrap = document.createElement("div");
  function cellHtml(col, row) {
    var v = row[col.key];
    if (col.html) return col.html(row);
    return esc(v == null ? "" : v);
  }
  function draw() {
    var shown = rows.filter(function (r) {
      if (!query) return true;
      return opts.columns.some(function (c) {
        return String(r[c.key] == null ? "" : r[c.key]).toLowerCase()
          .indexOf(query) >= 0; });
    });
    if (sortKey) shown.sort(function (a, b) {
      var x = a[sortKey], y = b[sortKey];
      if (x == null) return 1; if (y == null) return -1;
      return (typeof x === "number" && typeof y === "number" ? x - y
        : String(x).localeCompare(String(y))) * sortDir;
    });
    var h = "";
    if (opts.caption) h += "<caption>" + esc(opts.caption) + "</caption>";
    h += "<thead><tr>" + opts.columns.map(function (c) {
      return '<th data-key="' + c.key + '" tabindex="0" role="button" aria-label="Sort by ' + esc(c.label) + '">' + esc(c.label) +
        (sortKey === c.key ? (sortDir > 0 ? " ▲" : " ▼") : "") + "</th>";
    }).join("") + "</tr></thead><tbody>";
    var lastGroup=null;
    h += shown.map(function (r) {
      var gh="";
      if(opts.groupBy && r[opts.groupBy]!==lastGroup){ lastGroup=r[opts.groupBy];
        gh='<tr class="group-row"><th colspan="'+opts.columns.length+'">'+esc(lastGroup)+'</th></tr>'; }
      return gh+"<tr>" + opts.columns.map(function (c) {
        var style = c.style ? ' style="' + c.style(r) + '"' : "";
        return "<td" + style + ">" + cellHtml(c, r) + "</td>";
      }).join("") + "</tr>";
    }).join("");
    if (!shown.length)
      h += '<tr><td colspan="' + opts.columns.length + '">' +
        esc(opts.empty || "No rows.") + "</td></tr>";
    h += "</tbody>";
    wrap.querySelector("table").innerHTML = h;
    wrap.querySelectorAll("th[data-key]").forEach(function (th) {
      th.addEventListener("keydown", function(e){ if(e.key==="Enter"||e.key===" "){e.preventDefault(); th.click();} });
      th.addEventListener("click", function () {
        var k = th.getAttribute("data-key");
        if (sortKey === k) sortDir = -sortDir; else { sortKey = k; sortDir = 1; }
        draw();
      });
    });
    var count = wrap.querySelector(".tbl-count");
    if (count) count.textContent = shown.length + " of " + rows.length + " rows";
  }
  wrap.innerHTML =
    (rows.length>20 ? '<div class="table-tools"><input type="search" placeholder="Search table…" ' +
    'aria-label="Search table"><span class="tbl-count muted"></span></div>' : '') +
    '<div class="table-wrap"><table class="data" id="' + id + '"></table></div>';
  var searchInput=wrap.querySelector("input");
  if(searchInput) searchInput.addEventListener("input", function (e) {
    query = e.target.value.toLowerCase(); draw();
  });
  draw();
  return wrap;
}

/* ---------- modal + toast ---------- */
function openModal(html, wide) {
  $("modal-content").innerHTML = html;
  setTimeout(function(){ var c=$("modal-close"); if(c)c.focus(); },0);
  $("modal").className = wide ? "wide" : "";
  $("modal-backdrop").classList.remove("hidden");
}
function closeModal() { $("modal-backdrop").classList.add("hidden"); }
$("modal-close").addEventListener("click", closeModal);
$("modal-backdrop").addEventListener("click", function (e) {
  if (e.target === this) closeModal();
});
document.addEventListener("keydown", function (e) {
  if (e.key === "Escape") closeModal();
});
var toastTimer = null;
function toast(msg) {
  var t = $("toast"); t.textContent = msg; t.classList.remove("hidden");
  clearTimeout(toastTimer);
  toastTimer = setTimeout(function () { t.classList.add("hidden"); }, 3000);
}
function infoBtn(key, tooltip) {
  return '<button class="info-btn" type="button" data-info="' + key +
    '" title="' + esc(tooltip) + '" aria-label="' + esc(tooltip) + '">ⓘ</button>';
}
function bindInfo(root) {
  root.querySelectorAll("[data-info]").forEach(function (b) {
    b.addEventListener("click", function () {
      openModal(INFO[b.getAttribute("data-info")]);
    });
  });
}
var INFO = {
  about: "<h2>NBA Game Density App</h2>" +
    '<p><span class="lead">NBA Schedule Density</span> — The density of the schedule is different for each team and it may be influenced by different factors, such as travel, travel distance, rest days, etc.</p>' +
    '<p><span class="lead">Accumulated Games</span> — NBA teams play various games within a week. For example, 3 games in 4 days including a Back to Back (3IN4-B2B). 3 games in 4 days (3IN4). Back to Back (B2B). 1 day rest (1). Two days rest (2). 3 or more rest days (3+). <a href="https://www.nbastuffer.com/2019-2020-nba-schedule-rest-days-analysis/" target="_blank" rel="noopener">For more information on those categories visit NBAstuffer.</a></p>' +
    '<p><span class="lead">Density Index</span> — When using this app, you can adjust the various factors involved in calculating the density index such as game location, travel, time shift, direction of travel, density, days since last game, etc. You can adjust how much weight you give to each of these factors on the right side menu (the cogs icon).</p>' +
    '<p><span class="lead">Teams Comparison</span> — There are various options throughout the app to compare a team density index vs the rivals.</p>' +
    '<p><span class="lead">Player Load</span> — Information about individual player loads accounting for factors including rest days and minutes played.</p>' +
    '<p>Density profiles are derived from each team\'s game dates: B2B is a game the day after the previous game (0 rest days); 3IN4 is a third game within a 4-day span; 3IN4-B2B is both. Otherwise the profile is the rest days: 1, 2 or 3+. A season opener counts as 3+.</p>' +
    '<p>If you have any feedback please get in touch via <a href="https://twitter.com/NBAGameDensity" target="_blank" rel="noopener">Twitter</a>.</p>',
  gamecard: "<h2>Game Dashboard</h2><p>After selecting a season and a team of interest, the date filter will allow users to select specific games.</p><p>This dashboard provides the following metrics for each team:</p>" +
    '<p><span class="lead">Team Names:</span> Teams taking part in the game.</p>' +
    '<p><span class="lead">Winning %:</span> Overall winning % for each team on the selected season, up to and including the selected date.</p>' +
    '<p><span class="lead">Location:</span> Home and Away.</p>' +
    '<p><span class="lead">Game Score:</span> Including a green dynamic tag highlighting the game winner.</p>' +
    '<p><span class="lead">Game Profile:</span> Type of game for each team based on rest days, i.e: 1 Rest Day, 2 Rest Days, 3 Rest Days, B2B, 3in4 or 3in4-B2B.</p>' +
    '<p><span class="lead">Game Index:</span> A schedule density score accounting for different factors. (see schedule density tab for more info).</p>' +
    '<p><span class="lead">Moving Index:</span> A rolling average of the game index. Users can decide the number of rolling games.</p>' +
    "<p>The game index factors described above can be adjusted by users using the sliders in Factors &amp; settings.</p>" +
    "<h3>Further Functionalities:</h3>" +
    '<p><span class="lead">Box Scores Button:</span> Basic game stats. Also includes information on Game Loads for each player.</p>' +
    '<p><span class="lead">Travel Route:</span> Visual display highlighting travel routes for the selected team prior to a game.</p>',
  index: "<h2>How is Game Density Index Calculated?</h2>" +
    "<p>Game index is a schedule density score that ranges between 0 - 100. The higher the number, the more 'schedule stress' for a given game.</p>" +
    "<p>Game index accounts for the following parameters:</p>" +
    '<p><span class="lead">Location:</span> Home or Away.</p>' +
    '<p><span class="lead">Prior Travel:</span> Did the team travel prior to a game?</p>' +
    '<p><span class="lead">Travel Direction:</span> Eastbound, Westbound or Neutral (North/South without time zone changes).</p>' +
    '<p><span class="lead">Time Shift Factor:</span> Number of time zones crossed.</p>' +
    '<p><span class="lead">Elapsed Days:</span> Days since last game.</p>' +
    '<p><span class="lead">Game Type:</span> Game profile based on 1 Rest Day, 2 Rest Days, 3 Rest Days, B2B, 3in4 or 3in4-B2B.</p>' +
    "<p>The six factor weights are added together for every team-game, then rescaled 0–100 across all team-games in the selected season. Changing any slider rescales every game, so values are not comparable across seasons or weight settings.</p>" +
    "<p>Users can adjust any of the above factors by using the sliders in Factors &amp; settings.</p>" +
    "<h3>Moving Index</h3><p>Moving Index is a rolling average of the Game Index score. It is set to seven games by default, but users are able to adjust this parameter between 1 and 31 games. The first games of a season, before a full window exists, show 0.</p>",
  rolling: "<h2>Moving Density Plot</h2><p>A comparison of the moving index for the selected team as well as the opponent.</p><p>There are 3 different elements in this chart:</p>" +
    '<p><span class="lead">Line Chart:</span> Game to game rolling index for the selected team (orange) vs the opponent teams (blue).</p>' +
    '<p><span class="lead">Season Boxplots:</span> A boxplot chart showing the distribution of the rolling density index for the whole season, comparing the selected team vs its opponents.</p>' +
    '<p><span class="lead">Game Outcome Ticks:</span> The ticks at the bottom of the chart will be green if the selected team wins that game, red if it loses.</p>' +
    "<p>The chart updates every time the user changes the length of the moving window on the right sidebar menu.</p>",
  outcome: "<h2>Count Tables</h2><p>These tables provide summary counts for different situations in the season for the selected team. Where appropriate, counts are split by game outcomes.</p>",
  playerload: "<h2>How is Load calculated?</h2><p>Load is an arbitrary number that ranges from 0 to 100. The higher the number the higher the load.</p><p>The load parameter is a product of the number of rest days for each individual player and total minutes played.</p><p>For example, 0 Rest Days X 20mins will result in a higher load than 2 Rest Days x 20mins.</p>",
  heatmap: "<h2>Moving Density Heat Maps</h2><p>These heatmaps enable users to visualize all team's moving density scores at once.</p><p>This makes it easier to spot patterns and identify periods of higher and lower schedule density for each team.</p><p>Lower scores are displayed as green, while colours become more red as the schedule density increases.</p><p>The length of the moving window can be adjusted using the appropriate input on the right side bar.</p>",
  flight: "<h2>What are flight routes?</h2><p>Flight routes are estimations of what travel routes and flight paths may look like for each team.</p><p>These are just estimations based on the location of each city and the time elapsed between games.</p><p>It is important to note that these routes may not be accurate representations of how teams actually managed their travel plans.</p>",
  playerloads: "<h2>Overall Player Load Summary</h2><p>This table provides a summary of different load related metrics. Several drill-down menus are provided for users to slice and explore the data in different ways.</p><p>The main load parameters shown on the table are:</p>" +
    '<p><span class="lead">Total Load:</span> The sum of the Load for each game the player participated in during the selected period.</p>' +
    '<p><span class="lead">avg Load:</span> The average of the Load for each game the player participated in during the selected period.</p>' +
    '<p><span class="lead">Total Mins:</span> Total minutes played during the selected period.</p>' +
    '<p><span class="lead">avg Mins:</span> Minutes played per game in the selected period.</p>' +
    '<p><span class="lead">Games:</span> Total number of games the player took part in during the period selected.</p>' +
    '<p><span class="lead">B2B:</span> Games of type B2B in the selected period.</p>' +
    '<p><span class="lead">Participation (%):</span> Percentage of games the player took part in during the selected season.</p>'
};

/* ---------- right controlbar: 5 factor tabs ---------- */
var CB_TABS = [
  { icon:"✈", title:"Travel",desc:"Where the game is and how the team got there.", groups:[
    ["Game Location",[["home","Home Games"],["away","Away Games"]]],
    ["Travel",[["travelyes","Game with travel"],["travelno","Game without travel"]]],
    ["Direction",[["east","Direction Eastbound"],["west","Direction Westbound"],
                  ["neutral","Within same zone"]]]] },
  { icon:"◐", title:"Time zones",desc:"How many time zones the trip crossed, and which way.", groups:[
    ["Time Zones Crossed",[["0neutral","No zone change"],["1east","1 Zone East"],
      ["2east","2 Zones East"],["3east","3 Zones East"],["1west","1 Zone West"],
      ["2west","2 Zone West"],["3west","3 Zone West"]]]] },
  { icon:"◷", title:"Rest days",desc:"Days since the previous game.", groups:[
    ["Days since last game",[["1day","1 Day"],["2day","2 Days"],["3day","3 Days"],
      ["4day","4 Days"],["5day","5+ Days"]]]] },
  { icon:"▤", title:"Game density",desc:"How crowded the recent schedule has been.", groups:[
    ["Accumulated games",[["G3in4b2b","3 Games in 4 Days + B2B"],
      ["G3in4","3 Games in 4 Days"],["Gb2b","Back to Back"],["G1d","1 Rest Day"],
      ["G2d","2 Rest Days"],["G3d","3+ Rest Days"]]]] },
  { icon:"◎", title:"Rolling average",desc:"How many games the rolling index averages over.", rolling:true }
];
var cbActive = 0, recomputeTimer = null;
function renderControlbar() {
  $("cb-tabs").innerHTML = CB_TABS.map(function (t, i) {
    return '<button type="button" data-cb="' + i + '" title="' + esc(t.title) +
      '" class="' + (i === cbActive ? "active" : "") +
      '">' + t.icon + ' ' + esc(t.title) + "</button>";
  }).join("");
  $("cb-tabs").querySelectorAll("[data-cb]").forEach(function (b) {
    b.addEventListener("click", function () {
      cbActive = +b.getAttribute("data-cb"); renderControlbar();
    });
  });
  var presetWhy={"Default":"Balanced weights, as shipped.","Travel-heavy":"Travel and time-zone factors at maximum.","Rest-heavy":"Back-to-backs and short rest at maximum.","Reset":"Back to default weights and 7-game rolling window."};
  var presets = '<div class="presets"><span>Presets:</span>'+
   ["Default","Travel-heavy","Rest-heavy"].map(function(p){
     return '<button type="button" class="preset-btn'+(((state.preset||"Default")===p)?" active":"")+'" aria-pressed="'+(((state.preset||"Default")===p)?"true":"false")+'" data-preset="'+p+'" title="'+presetWhy[p]+'">'+p+'</button>';}).join("")+
   '<span class="muted preset-why" id="preset-why">Hover a preset for what it does. Changes apply everywhere straight away.</span></div>'+
   '<p class="live-preview" id="live-preview" aria-live="polite"></p>';
  var tab = CB_TABS[cbActive], h = presets + '<div class="cb-intro"><h3 class="cb-title">' + esc(tab.title) + '</h3><p class="muted">'+esc(tab.desc||"")+' Higher weight means this counts more towards the density index. Weights run 1 to 5.</p></div>';
  if (tab.rolling) {
    h += "<p>The rolling index averages the density index over the last few games, so one hard night does not dominate. Choose how many games to average.</p>" +
      '<div class="knob-wrap"><div class="knob" id="knob-value">' + state.rolling +
      '</div><label for="rolling-knob">Games</label>' +
      '<input type="range" id="rolling-knob" min="1" max="31" step="1" value="' +
      state.rolling + '" style="width:100%;accent-color:#b3402a"></div>';
  } else {
    tab.groups.forEach(function (g) {
      h += '<div class="cb-group"><h4 class="cb-head">' + esc(g[0]) + "</h4>";
      g[1].forEach(function (s) {
        h += '<div class="slider-row"><label><span>' + esc(s[1]) + '</span>' +
          '<span class="weight-val" id="val-' + s[0] + '">' + state.weights[s[0]] + "</span></label>" +
          '<input type="range" min="1" max="5" step="0.5" data-weight="' + s[0] +
          '" value="' + state.weights[s[0]] + '" aria-label="' + esc(s[1]) + ' weight">' +
          '<div class="slider-scale"><span>Counts less</span><span>Counts more</span></div></div>';
      });
      h += "</div>";
    });
  }
  $("cb-body").innerHTML = h;
  $("cb-body").querySelectorAll("[data-preset]").forEach(function(b){
    b.addEventListener("click", function(){
      state.weights = Object.assign({}, DEFAULT_WEIGHTS); state.rolling = 7;
      var p=b.getAttribute("data-preset"); state.preset=p; syncURL(true);
      if(p==="Travel-heavy"){ ["travelyes","east","west","1east","2east","3east","1west","2west","3west"].forEach(function(k){state.weights[k]=5;}); }
      if(p==="Rest-heavy"){ ["G3in4b2b","G3in4","Gb2b","1day"].forEach(function(k){state.weights[k]=5;}); }
      renderControlbar(); recompute(); renderAll(); toast(p+" preset applied.");
    }); });
  $("cb-body").querySelectorAll("[data-weight]").forEach(function (input) {
    input.addEventListener("input", function () {
      state.weights[input.getAttribute("data-weight")] = +input.value; state.preset=null; syncURL();
      $("val-" + input.getAttribute("data-weight")).textContent = input.value;
      var pv=$("live-preview"); if(pv&&state.computed){ var before=leagueRanks().avg;
        pv.textContent="Preview: "+TEAM_NAME[state.team]+" density index was "+fmt(before,1)+" — updating…"; }
      clearTimeout(recomputeTimer);
      recomputeTimer = setTimeout(function () { recompute(); renderAll();
        var pv2=$("live-preview"); if(pv2) pv2.textContent="Now: "+TEAM_NAME[state.team]+" density index "+fmt(leagueRanks().avg,1)+", "+leagueRanks().rank+" of "+leagueRanks().of+" hardest."; }, 120);
    });
  });
  var knob = $("rolling-knob");
  if (knob) {
    knob.addEventListener("input", function () { $("knob-value").textContent = knob.value; });
    knob.addEventListener("change", function () {
      state.rolling = +knob.value;
      recompute(); renderAll();
      toast("Moving Index Set to last " + state.rolling + " Games.");
    });
  }
}

/* ---------- map (embedded simplified North America outline) ---------- */
/* Simplified outline reused from the Road Trip Report: Natural Earth
   1:110m (public domain), simplified and embedded. Rings "lon,lat ...;..." */
var MAP_LAND = "-122.84,49.00 -125.62,50.42 -127.44,50.83 -127.99,51.72 -127.85,52.33 -129.13,52.76 -129.31,53.56 -130.51,54.29 -130.54,54.80 -129.98,55.28 -130.01,55.92 -131.71,56.55 -133.36,58.41 -134.94,59.27 -135.48,59.79 -136.48,59.46 -137.45,58.91 -139.04,60.00 -140.01,60.28 -141.00,60.31 -140.99,69.71 -139.12,69.47 -137.55,68.99 -136.50,68.90 -135.63,69.32 -134.41,69.63 -132.93,69.51 -131.43,69.94 -129.79,70.19 -129.11,69.78 -128.36,70.01 -128.14,70.48 -127.45,70.38 -125.76,69.48 -124.42,70.16 -124.29,69.40 -123.06,69.56 -122.68,69.86 -121.47,69.80 -119.94,69.38 -117.60,69.01 -116.23,68.84 -115.25,68.91 -113.90,68.40 -115.30,67.90 -113.50,67.69 -110.80,67.81 -109.95,67.98 -108.88,67.38 -107.79,67.89 -108.81,68.31 -108.17,68.65 -106.15,68.80 -105.34,68.56 -104.34,68.02 -103.22,68.10 -101.45,67.65 -99.90,67.81 -98.44,67.78 -98.56,68.40 -97.67,68.58 -96.12,68.24 -96.13,67.29 -95.49,68.09 -94.69,68.06 -94.23,69.07 -95.30,69.69 -96.47,70.09 -96.39,71.19 -95.21,71.92 -93.89,71.76 -92.88,71.32 -91.52,70.19 -92.41,69.70 -90.55,69.50 -90.55,68.47 -89.22,69.26 -88.02,68.62 -88.32,67.87 -87.35,67.20 -86.31,67.92 -85.58,68.78 -85.52,69.88 -82.62,69.66 -81.28,69.16 -81.22,68.67 -81.96,68.13 -81.26,67.60 -81.39,67.11 -83.34,66.41 -84.74,66.26 -85.77,66.56 -86.07,66.06 -87.03,65.21 -87.32,64.78 -88.48,64.10 -89.91,64.03 -90.70,63.61 -90.77,62.96 -91.93,62.84 -93.16,62.02 -94.24,60.90 -94.63,60.11 -94.68,58.95 -93.22,58.78 -92.30,57.09 -90.90,57.28 -89.04,56.85 -88.04,56.47 -87.32,56.00 -86.07,55.72 -85.01,55.30 -82.27,55.15 -82.44,54.28 -82.13,53.28 -81.40,52.16 -79.91,51.21 -79.14,51.53 -78.60,52.56 -79.12,54.14 -79.83,54.67 -78.23,55.14 -77.10,55.84 -76.54,56.53 -76.62,57.20 -77.30,58.05 -78.52,58.80 -77.34,59.85 -77.77,60.76 -78.11,62.32 -77.41,62.55 -74.67,62.18 -73.84,62.44 -71.68,61.53 -71.37,61.14 -69.59,61.06 -69.62,60.22 -69.29,58.96 -68.37,58.80 -67.65,58.21 -66.20,58.77 -65.25,59.87 -64.58,60.34 -61.40,56.97 -61.80,56.34 -60.47,55.78 -59.57,55.20 -57.98,54.95 -57.33,54.63 -56.94,53.78 -56.16,53.65 -55.76,53.27 -55.68,52.15 -57.13,51.42 -58.77,51.06 -60.03,50.24 -61.72,50.08 -63.86,50.29 -66.40,50.23 -67.24,49.51 -68.51,49.07 -71.10,46.82 -70.26,46.99 -68.65,48.30 -66.55,49.13 -65.06,49.23 -64.17,48.74 -65.12,48.07 -64.47,46.24 -63.17,45.74 -61.52,45.88 -60.52,47.01 -60.45,46.28 -59.80,45.92 -61.04,45.27 -63.25,44.67 -64.25,44.27 -65.36,43.55 -66.12,43.62 -66.16,44.47 -64.43,45.29 -67.14,45.14 -67.79,45.70 -67.79,47.07 -68.23,47.35 -68.91,47.19 -69.24,47.45 -70.00,46.69 -70.31,45.91 -70.66,45.46 -71.41,45.26 -71.51,45.01 -74.87,45.00 -75.32,44.82 -76.50,44.02 -76.82,43.63 -78.72,43.63 -79.17,43.47 -79.01,43.27 -78.94,42.86 -80.25,42.37 -81.28,42.21 -82.44,41.68 -82.69,41.68 -83.03,41.83 -83.12,42.08 -82.43,42.98 -82.14,43.57 -82.55,45.35 -83.59,45.82 -83.47,45.99 -83.62,46.12 -83.89,46.12 -84.09,46.28 -84.14,46.51 -84.34,46.41 -84.60,46.44 -84.54,46.54 -84.78,46.64 -84.88,46.90 -88.38,48.30 -89.27,48.02 -90.83,48.27 -91.64,48.14 -92.61,48.45 -94.33,48.67 -94.64,48.84 -94.82,49.39 -95.16,49.38 -95.16,49.00 -120.00,49.00;-55.60,51.32 -56.80,49.81 -56.14,50.15 -55.47,49.94 -55.82,49.59 -54.94,49.31 -54.47,49.56 -53.48,49.25 -53.79,48.52 -53.09,48.69 -52.65,47.54 -53.07,46.66 -53.52,46.62 -54.18,46.81 -53.96,47.63 -54.24,47.75 -55.40,46.88 -56.00,46.92 -55.29,47.39 -56.25,47.63 -59.27,47.60 -59.42,47.90 -58.80,48.25 -59.23,48.52 -58.39,49.13 -57.36,50.72 -56.74,51.29 -55.87,51.63 -55.41,51.59;-123.51,48.51 -124.01,48.37 -125.66,48.83 -125.95,49.18 -126.85,49.53 -127.03,49.81 -128.06,49.99 -128.44,50.54 -128.36,50.77 -125.76,50.30 -124.92,49.48 -123.92,49.06;-64.52,49.87 -64.17,49.96 -62.86,49.71 -61.84,49.29 -61.81,49.11 -62.29,49.09 -63.59,49.40;-64.01,47.04 -63.66,46.55 -62.94,46.42 -62.01,46.44 -62.50,46.03 -62.87,45.97 -64.14,46.39 -64.39,46.73;-122.84,49.00 -95.16,49.00 -95.16,49.38 -94.82,49.39 -94.64,48.84 -94.33,48.67 -92.61,48.45 -91.64,48.14 -90.83,48.27 -89.27,48.02 -88.38,48.30 -84.88,46.90 -84.78,46.64 -84.54,46.54 -84.60,46.44 -84.34,46.41 -84.14,46.51 -84.09,46.28 -83.89,46.12 -83.62,46.12 -83.47,45.99 -83.59,45.82 -82.55,45.35 -82.14,43.57 -82.43,42.98 -83.12,42.08 -83.03,41.83 -82.69,41.68 -82.44,41.68 -81.28,42.21 -80.25,42.37 -78.94,42.86 -79.01,43.27 -79.17,43.47 -78.72,43.63 -76.82,43.63 -76.50,44.02 -75.32,44.82 -74.87,45.00 -71.51,45.01 -71.41,45.26 -70.66,45.46 -70.31,45.91 -70.00,46.69 -69.24,47.45 -68.91,47.19 -68.23,47.35 -67.79,47.07 -67.79,45.70 -67.14,45.14 -66.96,44.81 -68.03,44.33 -70.12,43.68 -70.81,42.87 -70.83,42.34 -70.50,41.80 -70.08,41.78 -70.19,42.15 -69.88,41.92 -69.97,41.64 -72.88,41.22 -73.71,40.93 -72.24,41.12 -71.94,40.93 -73.34,40.63 -73.98,40.63 -73.95,40.75 -74.26,40.47 -73.96,40.43 -74.18,39.71 -74.91,38.94 -74.98,39.20 -75.53,39.50 -75.32,38.96 -75.07,38.78 -75.06,38.40 -75.94,37.22 -76.03,37.26 -75.72,37.94 -76.23,38.32 -76.35,39.15 -76.54,38.72 -76.33,38.08 -76.99,38.24 -76.30,37.92 -76.26,36.97 -75.97,36.90 -75.73,35.55 -76.36,34.81 -77.40,34.51 -78.05,33.93 -78.55,33.86 -79.06,33.49 -79.20,33.16 -80.30,32.51 -80.86,32.03 -81.34,31.44 -81.49,30.73 -81.31,30.04 -80.98,29.18 -80.54,28.47 -80.53,28.04 -80.06,26.88 -80.13,25.82 -80.38,25.21 -80.68,25.08 -81.17,25.20 -81.33,25.64 -81.71,25.87 -82.71,27.50 -82.86,27.89 -82.65,28.55 -82.93,29.10 -83.71,29.94 -84.10,30.09 -85.11,29.64 -85.29,29.69 -85.77,30.15 -86.40,30.40 -87.53,30.27 -88.42,30.38 -89.18,30.32 -89.59,30.16 -89.41,29.89 -89.43,29.49 -89.22,29.29 -89.41,29.16 -89.78,29.31 -90.15,29.12 -90.88,29.15 -91.63,29.68 -92.50,29.55 -93.23,29.78 -94.69,29.48 -95.60,28.74 -96.59,28.31 -97.14,27.83 -97.37,27.38 -97.38,26.69 -97.33,26.21 -97.14,25.87 -97.53,25.84 -99.02,26.37 -99.30,26.84 -99.52,27.54 -100.11,28.11 -100.96,29.38 -101.66,29.78 -102.48,29.76 -103.11,28.97 -103.94,29.27 -104.46,29.57 -105.04,30.64 -106.51,31.75 -108.24,31.75 -108.24,31.34 -111.02,31.33 -114.81,32.53 -114.72,32.72 -117.13,32.54 -117.30,33.05 -117.94,33.62 -118.41,33.74 -118.52,34.03 -119.08,34.08 -119.44,34.35 -120.37,34.45 -120.62,34.61 -120.74,35.16 -121.71,36.16 -122.55,37.55 -122.51,37.78 -123.73,38.95 -123.87,39.77 -124.40,40.31 -124.18,41.14 -124.21,42.00 -124.53,42.77 -124.14,43.71 -123.90,45.52 -124.08,46.86 -124.40,47.72 -124.69,48.18 -124.57,48.38 -123.12,48.04 -122.59,47.10 -122.34,47.36 -122.50,48.18;-117.13,32.54 -114.72,32.72 -114.81,32.53 -111.02,31.33 -108.24,31.34 -108.24,31.75 -106.51,31.75 -105.04,30.64 -104.46,29.57 -103.94,29.27 -103.11,28.97 -102.48,29.76 -101.66,29.78 -100.96,29.38 -100.11,28.11 -99.52,27.54 -99.30,26.84 -99.02,26.37 -97.53,25.84 -97.14,25.87 -97.53,24.99 -97.70,24.27 -97.87,22.44 -97.70,21.90 -97.39,21.41 -97.19,20.64 -96.53,19.89 -96.29,19.32 -95.90,18.83 -94.84,18.56 -94.43,18.14 -91.41,18.88 -90.77,19.28 -90.53,19.87 -90.45,20.71 -90.28,21.00 -88.54,21.49 -87.05,21.54 -86.81,21.33 -86.85,20.85 -87.38,20.26 -87.62,19.65 -87.44,19.47 -87.84,18.26 -88.09,18.52 -88.49,18.49 -88.85,17.88 -89.03,18.00 -89.15,17.96 -89.14,17.81 -91.00,17.82 -91.00,17.25 -91.45,17.25 -90.44,16.41 -90.46,16.07 -91.75,16.07 -92.23,15.25 -92.09,15.06 -92.23,14.54 -93.36,15.62 -93.88,15.94 -94.69,16.20 -95.25,16.13 -96.05,15.75 -96.56,15.65 -98.01,16.11 -98.95,16.57 -99.70,16.71 -100.83,17.17 -101.67,17.65 -101.92,17.92 -102.48,17.98 -103.50,18.29 -103.92,18.75 -104.99,19.32 -105.49,19.95 -105.73,20.43 -105.40,20.53 -105.50,20.82 -105.27,21.08 -105.27,21.42 -105.60,21.87 -105.69,22.27 -106.03,22.77 -106.91,23.77 -107.92,24.55 -108.40,25.17 -109.26,25.58 -109.44,25.82 -109.29,26.44 -109.80,26.68 -110.39,27.16 -110.64,27.86 -111.18,27.94 -112.23,28.95 -112.27,29.27 -112.81,30.02 -113.16,30.79 -113.15,31.17 -113.87,31.57 -114.21,31.52 -114.78,31.80 -114.94,31.39 -114.67,30.16 -113.27,28.75 -113.14,28.41 -112.96,28.43 -112.76,27.78 -112.24,27.17 -111.62,26.66 -111.28,25.73 -110.71,24.83 -110.66,24.30 -110.17,24.27 -109.41,23.36 -109.43,23.19 -109.85,22.82 -110.03,22.82 -110.30,23.43 -110.95,24.00 -112.18,24.74 -112.15,25.47 -112.30,26.01 -113.46,26.77 -113.60,26.64 -113.85,26.90 -114.47,27.14 -115.06,27.72 -114.98,27.80 -114.57,27.74 -114.20,28.12 -114.16,28.57 -114.93,29.28 -115.52,29.56 -116.72,31.64";
function mapSvg(routes, points, labels, height) {
  var W = 760, H = height || 420, minLon = -130, maxLon = -65, minLat = 21, maxLat = 50;
  var kx = Math.cos(37 * Math.PI / 180);
  var scale = Math.min(W / ((maxLon - minLon) * kx), H / (maxLat - minLat));
  var ox = (W - (maxLon - minLon) * kx * scale) / 2;
  var oy = (H - (maxLat - minLat) * scale) / 2;
  function X(lon) { return ox + (lon - minLon) * kx * scale; }
  function Y(lat) { return oy + (maxLat - lat) * scale; }
  function arc(a, b) { // quadratic curve standing in for a great circle
    var x1=X(a[1]), y1=Y(a[0]), x2=X(b[1]), y2=Y(b[0]);
    var mx=(x1+x2)/2, my=(y1+y2)/2 - Math.hypot(x2-x1,y2-y1)*0.12;
    return "M"+x1.toFixed(1)+","+y1.toFixed(1)+" Q"+mx.toFixed(1)+","+my.toFixed(1)+
           " "+x2.toFixed(1)+","+y2.toFixed(1);
  }
  var land = MAP_LAND.split(";").map(function (ring) {
    return "M" + ring.split(" ").map(function (pair) {
      var p = pair.split(","); return X(+p[0]).toFixed(1) + "," + Y(+p[1]).toFixed(1);
    }).join("L") + "Z";
  }).join("");
  var h = '<svg class="map" viewBox="0 0 ' + W + " " + H + '" role="img">' +
    '<path class="map-land" d="' + land + '"/>';
  routes.forEach(function (r) {
    if (r.from[0] == null || r.to[0] == null) return;
    h += '<path class="' + (r.selected ? "map-route-sel" : "map-route") +
      '" ' + (r.color ? 'style="stroke:' + r.color + ';opacity:.8"' : "") +
      ' d="' + arc(r.from, r.to) + '"/>';
  });
  points.forEach(function (p) {
    if (p[0] == null) return;
    h += '<circle class="map-point" cx="' + X(p[1]).toFixed(1) + '" cy="' +
      Y(p[0]).toFixed(1) + '" r="' + (p[2] || 3) + '"' +
      (p[3] ? ' style="fill:' + p[3] + '"' : "") + "/>";
  });
  (labels || []).forEach(function (l) {
    if (l.lat == null || !l.text || /^[-–—\s]+$/.test(String(l.text))) return;
    var lx=Math.max(8,Math.min(W-120,X(l.lon)+8)), ly=Math.max(18,Math.min(H-8,Y(l.lat)-8));
    h += '<text class="map-label" x="' + lx.toFixed(1) + '" y="' +
      ly.toFixed(1) + '">' + esc(l.text) + "</text>";
  });
  return h + "</svg>";
}

/* ---------- sidebar daily games ---------- */
function renderDailyGames() {
  var el = $("daily-games");
  if (!state.computed || !state.date) { el.innerHTML = ""; return; }
  var rows = state.computed.rows.filter(function (r) {
    return r.game_date_local === state.date && r.is_home &&
      r.team !== state.team && r.opponent !== state.team;
  }).sort(function (a,b) { return a.team_name.localeCompare(b.team_name); });
  var h = '<p class="muted">All games on ' + fmtDate(state.date) + ":</p>";
  if (!rows.length) {
    el.innerHTML = h + '<p class="muted">No other games are played on this date</p>';
    return;
  }
  h += '<ul class="daily-list">';
  rows.forEach(function (r) {
    h += '<li><button type="button" data-daily="' + esc(r.team) + '" title="Open ' + esc(TEAM_NAME[r.team]) + '">' +
      '<span class="daily-names">' + esc(nickname(r.team_name || TEAM_NAME[r.team])) + " vs " +
      esc(nickname(r.opponent_name || TEAM_NAME[r.opponent] || r.opponent)) + '</span>' +
      '<span class="daily-rest">' + profileChip(r.profile) + profileChip(r.oppProfile) + "</span></button></li>";
  });
  el.innerHTML = h + "</ul>";
  el.querySelectorAll("[data-daily]").forEach(function(b){ b.addEventListener("click",function(){
    state.team=b.getAttribute("data-daily"); var sel=$("team-filter"); if(sel)sel.value=state.team;
    syncURL(); recompute(); renderAll(); showView("matchup"); }); });
}

/* ---------- Game Card ---------- */
function winPct(tri, upToMs) {
  var w = 0, l = 0;
  teamRows(tri).forEach(function (r) {
    if (r._ms <= upToMs && r.outcome) { if (r.outcome === "W") w++; else l++; }
  });
  return (w + l) ? (w / (w + l)).toFixed(3).replace(/^0/, "") : "—";
}
function teamColumn(g, isSelected) {
  var tri = isSelected ? g.team : g.opponent;
  var name = isSelected ? (g.team_name || TEAM_NAME[tri])
                        : (g.opponent_name || TEAM_NAME[tri] || tri);
  var home = isSelected ? g.is_home : !g.is_home;
  var pts = isSelected ? g.score_for : g.score_against;
  var oppPts = isSelected ? g.score_against : g.score_for;
  var winner = pts != null && oppPts != null && +pts > +oppPts;
  var profile = isSelected ? g.profile : g.oppProfile;
  var index = isSelected ? g.index : g.oppIndex;
  var otherIndex = isSelected ? g.oppIndex : g.index;
  var mov = isSelected ? g.movIndex : g.oppMovIndex;
  var otherMov = isSelected ? g.oppMovIndex : g.movIndex;
  var movHtml;
  if (mov == null || mov === 0)
    movHtml = "Not enough games for moving index.";
  else movHtml = fmt(mov, 1) + (otherMov != null && mov > otherMov
    ? ' <span class="caret">▲</span>' : "");
  return '<div class="team-col">' +
    '<img class="team-logo" src="' + logoUrl(tri) + '" alt="' + esc(name) +
      ' logo" onerror="this.style.visibility=\'hidden\'">' +
    "<h3>" + esc(name) + "</h3>" +
    '<div class="' + (home ? "loc-home" : "loc-away") + '">' + (home ? "Home" : "Away") + "</div>" +
    (pts == null ? "" : '<div class="team-score">' + esc(pts) + " pts" + (winner ? ' <span class="winner-tag">Winner</span>' : "") + "</div>") +
    "<div>" + (profile
      ? '<span class="profile p-' + profile.replace("+","p") + '">' + esc(PROFILE_LABEL[profile]) + "</span>"
      : profileChip(null)) + "</div>" +
    '<div class="team-index"><span>Game index</span><strong>' + fmt(index) +
      (otherIndex != null && index > otherIndex ? ' <span class="caret">▲</span>' : "") + "</strong></div>" +
    '<div class="muted">Rolling index ' + movHtml + "</div>" +
    '<div class="muted">Elo ' + fmt(isSelected?g.eloBefore:g.oppEloBefore) + " · Last 10 " +
      (isSelected?g.formW+"–"+g.formL:((oppRow(g)||{}).formW||0)+"–"+((oppRow(g)||{}).formL||0)) +
      " · Win % before " + (isSelected?fmt(g.winPctBefore,3):fmt((oppRow(g)||{}).winPctBefore,3)) + "</div>" +
    "</div>";
}
function renderGameCard() {
  var el = $("tab-gamecard");
  var mine = teamRows(), g = selectedGame();
  var h = infoBtn("gamecard", "About This Dashboard") +
    '<div class="controls-row"><div><label for="date-filter">Select Date</label>' +
    '<select id="date-filter">' + mine.map(function (r) {
      return '<option value="' + r.game_date_local + '"' +
        (r.game_date_local === state.date ? " selected" : "") + ">" +
        fmtDate(r.game_date_local) + " — " + esc(TEAM_NAME[r.team]) + (r.is_home?" vs ":" at ") +
        esc(r.opponent_name || TEAM_NAME[r.opponent] || r.opponent) + "</option>";
    }).join("") + '</select></div><div class="game-nav"><button type="button" class="btn btn-ghost" id="game-prev">‹ Previous game</button>' +
    '<button type="button" class="btn btn-ghost" id="game-next">Next game ›</button></div></div>';
  if (!g) { el.innerHTML = h + '<p class="empty-state">No games for this team and season.</p>'; return; }
  var routeHtml, distHtml;
  if (!g.prevCity || normCity(g.prevCity) === normCity(g.venue_city)) {
    routeHtml = '<span class="travel-tag"> No pre-game travel </span>';
    distHtml = "-";
  } else {
    routeHtml = "✈ " + esc(g.prevCity) + " → " + esc(g.venue_city) + (g.isOpener ? " (from home city, season opener)" : "");
    distHtml = g.travel_distance_mi != null ? fmt(g.travel_distance_mi) + " miles"
      : g.travel_distance_km != null
        ? fmt(+g.travel_distance_km * 0.621371) + " miles" : "-";
  }
  var routes = [], points = [], seenCity = {};
  mine.forEach(function (r) {
    if (r.prevLat != null && r.venue_lat != null &&
        normCity(r.prevCity) !== normCity(r.venue_city))
      routes.push({ from:[+r.prevLat,+r.prevLon], to:[+r.venue_lat,+r.venue_lon],
                    selected: r.game_date_local === g.game_date_local });
    var k = r.venue_city;
    if (r.venue_lat != null && !seenCity[k]) {
      seenCity[k] = 1; points.push([+r.venue_lat, +r.venue_lon, 3]);
    }
  });
  var labels = [{ lat: g.venue_lat != null ? +g.venue_lat : null,
                  lon: g.venue_lon != null ? +g.venue_lon : null, text: g.venue_city }];
  if (g.prevCity && normCity(g.prevCity) !== normCity(g.venue_city))
    labels.push({ lat: g.prevLat != null ? +g.prevLat : null,
                  lon: g.prevLon != null ? +g.prevLon : null, text: g.prevCity });
  h += sectionHead("The game","Matchup and travel into it","") + '<div class="box"><div class="gamecard-grid">' + teamColumn(g, true) +
    "<div><h1>" + esc(g.venue_city || "") + "</h1><h5>" + esc(g.venue_name || "") +
    "</h5><div>" + routeHtml + "</div><div>" + distHtml + "</div>" +
    '<div class="icon-actions">' +
    '<button type="button" id="btn-gamestats" title="Game stats" aria-label="Game stats">Game stats</button>' +
    "</div>" + mapSvg(routes, points, labels) + "</div>" +
    teamColumn(g, false) + "</div></div>";

  h += opponentCompare(g);
  el.innerHTML = h;
  bindInfo(el);
  var wb=$("watch-btn"); if(wb) wb.addEventListener("click",function(){ toggleWatch(state.team); });
  loadCompareInjuries(g);
  $("date-filter").addEventListener("change", function (e) {
    state.date = e.target.value; syncURL(true); renderGameCard(); renderDailyGames();
  });
  var gi=mine.findIndex(function(r){return r.game_date_local===state.date;});
  [["game-prev",gi-1],["game-next",gi+1]].forEach(function(pair){ var b=$(pair[0]); if(!b)return;
    if(pair[1]<0||pair[1]>=mine.length){b.disabled=true;return;}
    b.addEventListener("click",function(){ state.date=mine[pair[1]].game_date_local; syncURL(true); renderGameCard(); renderDailyGames(); }); });
  $("btn-gamestats").addEventListener("click", function () { openGameStats(g); });
}

function shotCell(made, att) {
  if (made == null || att == null) return "—";
  var pct = +att ? (+made / +att).toFixed(2) : "0.00";
  return made + "/" + att + " (" + pct + ")";
}
function openGameStats(g) {
  openModal("<h2>Game Stats</h2><p>Loading player game logs…</p>", true);
  Promise.all([loadLogs(g.team), loadLogs(g.opponent)]).then(function () {
    function tableFor(tri) {
      var rows = (state.logsByTeam[tri] || []).filter(function (l) {
        return l.game_date === g.game_date_local;
      }).sort(function (a,b) { return (b.load||0) - (a.load||0); });
      if (!rows.length)
        return '<p class="empty-state">No player game logs for ' +
          esc(TEAM_NAME[tri] || tri) + " on " + esc(g.game_date_local) +
          " (unplayed game, or logs not published yet).</p>";
      return dataTable({ rows: rows, columns: [
        { key:"player", label:"Player", html:function (r) {
            return (r.headshot_url ? '<img class="team-logo-sm" src="' +
              esc(r.headshot_url) + '" alt="" onerror="this.remove()">' : "") +
              esc(r.player); } },
        { key:"player_rest_days", label:"Rest (days)" },
        { key:"minutes", label:"MINS" },
        { key:"load", label:"Load", html:function (r) { return fmt(r.load); },
          style:function (r) { return r.load == null ? "" :
            "background:rgba(255,0,0," + (r.load/130).toFixed(2) + ")"; } },
        { key:"fg", label:"FG (%)", html:function (r) { return shotCell(r.fg_made, r.fg_attempted); } },
        { key:"fg2", label:"FG2 (%)", html:function (r) {
            var t = (r.fg2_made != null && r.fg2_attempted != null)
              ? { made:r.fg2_made, attempted:r.fg2_attempted }
              : twoPoint(r.fg_made, r.fg_attempted, r.fg3_made, r.fg3_attempted);
            return t ? shotCell(t.made, t.attempted) : "—"; } },
        { key:"fg3", label:"FG3 (%)", html:function (r) { return shotCell(r.fg3_made, r.fg3_attempted); } },
        { key:"ft", label:"FT (%)", html:function (r) { return shotCell(r.ft_made, r.ft_attempted); } },
        { key:"rebounds_offensive", label:"OffReb" },
        { key:"rebounds_defensive", label:"DeffReb" },
        { key:"rebounds_total", label:"TotalReb" },
        { key:"assists", label:"AST" }, { key:"steals", label:"STL" },
        { key:"blocks", label:"BLK" }, { key:"turnovers", label:"TOV" },
        { key:"fouls_personal", label:"PF" }, { key:"points", label:"PTS" },
        { key:"plus_minus", label:"+/-" }
      ]});
    }
    var holder = document.createElement("div");
    holder.innerHTML = "<h2>Game Stats</h2>" +
      '<p><span class="lead">Load</span> is an arbitrary number that ranges from 0 to 100. ' +
      "The higher the number the higher the load. The load parameter is a product of " +
      "the number of rest days for each individual player and total minutes played. " +
      "For example, 0 Rest Days X 20mins will have higher load than 2 Rest Days x 20mins.</p>" +
      '<div class="controls-row"><div><label for="gs-team">Select Team</label>' +
      '<select id="gs-team"><option value="' + g.team + '">' +
      esc(g.team_name || TEAM_NAME[g.team]) + '</option><option value="' + g.opponent +
      '">' + esc(g.opponent_name || TEAM_NAME[g.opponent]) + "</option></select></div></div>" +
      '<p class="muted">' + esc(loadScopeNote()) + '</p><div id="gs-table"></div>';
    $("modal-content").innerHTML = "";
    $("modal-content").appendChild(holder);
    function draw() {
      var t = holder.querySelector("#gs-table"); t.innerHTML = "";
      t.appendChild(tableFor(holder.querySelector("#gs-team").value));
    }
    holder.querySelector("#gs-team").addEventListener("change", draw);
    draw();
  }).catch(function (e) {
    openModal("<h2>Game Stats</h2><p>Could not load player game logs: " +
      esc(e.message) + "</p>", true);
  });
}


function toggleWatch(tri){ var i=watchlist.indexOf(tri);
  if(i>=0) watchlist.splice(i,1); else watchlist.push(tri);
  saveWatch(); renderAll(); }
function gamesIn(rows, ms, days){ return rows.filter(function(r){return r._ms<=ms && r._ms>ms-days*86400000;}).length; }
function divergingBars(g,o){
  var items=[["Elo",g.eloBefore,o.eloBefore,1300],["Rest days",g.restDays,o.restDays,0],
   ["Travel km",+g.travel_distance_km||0,+o.travel_distance_km||0,0],
   ["Games last 7",gamesIn(teamRows(g.team),g._ms,7),gamesIn(teamRows(g.opponent),g._ms,7),0]];
  return '<div class="diverge" aria-label="Opponent comparison bars">'+items.map(function(it){
    var a=+it[1]||0,b=+it[2]||0,base=it[3]||0,m=Math.max(a-base,b-base,1);
    return '<div class="diverge-row" title="'+esc(it[0])+': '+esc(TEAM_NAME[g.team])+' '+fmt(a)+' vs '+esc(TEAM_NAME[g.opponent])+' '+fmt(b)+'">'+
     '<span class="diverge-left"><i style="width:'+Math.max(2,Math.round(100*(a-base)/m))+'%"></i></span><span class="diverge-label">'+esc(it[0])+'<small>'+fmt(a)+' · '+fmt(b)+'</small></span>'+
     '<span class="diverge-right"><i style="width:'+Math.max(2,Math.round(100*(b-base)/m))+'%"></i></span></div>';}).join("")+
   '<p class="muted diverge-key"><span>'+esc(TEAM_NAME[g.team])+'</span><span>'+esc(TEAM_NAME[g.opponent]||g.opponent)+'</span></p></div>';
}
function statusClass(st){ st=String(st||"").toLowerCase();
  return st.indexOf("out")>=0?"status-out":st.indexOf("doubt")>=0?"status-doubt":st.indexOf("quest")>=0?"status-quest":"status-listed"; }
function opponentCompare(g){
  var o=oppRow(g); if(!o) return "";
  function row(label,a,b){ return "<tr><th>"+label+"</th><td>"+a+"</td><td>"+b+"</td></tr>"; }
  function travel(r){ return r.travel_distance_km!=null?fmt(r.travel_distance_km)+" km":(r.travelled?"Travelled":"No travel"); }
  var watched=watchlist.indexOf(state.team)>=0;
  var diff=gameDifficulty(g,null);
  return sectionHead("Difficulty","How hard this game is","")+'<div class="box compare-box"><h3>Game difficulty: '+diff.score+'/100 — '+diff.band+'</h3>'+
   '<p class="muted">Model-free difficulty index for '+esc(TEAM_NAME[g.team])+'. Base 50. Positive factors make it harder, negative easier. Not a win probability.</p>'+
   diff.factors.slice().sort(function(a,b){return b.value-a.value;}).map(function(x){ var w=Math.min(100,Math.abs(x.value)*5);
     var tip=x.label+": "+(x.value>0?"adds "+x.value+" difficulty points":x.value<0?"removes "+Math.abs(x.value)+" difficulty points":"no effect")+". Base is 50; higher is harder.";
     return '<div class="factor-row" tabindex="0" title="'+esc(tip)+'"><span>'+esc(x.label)+'</span><span class="factor-bar"><i style="width:'+w+'%" class="'+(x.value>0?"harder":x.value<0?"easier":"")+'"></i></span><strong>'+(x.value>0?"+":"")+x.value+'</strong></div>';}).join("")+
   '<p class="muted" id="diff-injuries">Injury listings loading — difficulty will update with availability difference.</p></div>'+
   '<div class="box compare-box"><h3>Opponent side by side — '+esc(g.game_date_local)+'</h3>'+
   '<button type="button" id="watch-btn" class="preset-btn">'+(watched?"★ Watching "+esc(state.team)+" — remove":"☆ Watch "+esc(state.team))+'</button>'+
   divergingBars(g,o)+
   '<div class="table-wrap"><table class="data compare"><thead><tr><th></th><th>'+esc(TEAM_NAME[g.team])+'</th><th>'+esc(TEAM_NAME[g.opponent]||g.opponent)+'</th></tr></thead><tbody>'+
   row("Elo difference",fmt(g.eloDiff),fmt(o.eloDiff))+
   row("Form last 10",g.formW+"–"+g.formL,o.formW+"–"+o.formL)+
   row("Win % before",fmt(g.winPctBefore,3),fmt(o.winPctBefore,3))+
   row("Rest difference",fmt(g.restDays!=null&&o.restDays!=null?g.restDays-o.restDays:null),fmt(o.restDays!=null&&g.restDays!=null?o.restDays-g.restDays:null))+
   row("Density profile",profileChip(g.profile),profileChip(o.profile))+
   row("Moving index",fmt(g.movIndex,1),fmt(o.movIndex,1))+
   row("Time-zone shift",fmt(g.shift)+"h",fmt(o.shift)+"h")+
   row("Games last 14 days",gamesIn(teamRows(g.team),g._ms,14),gamesIn(teamRows(g.opponent),g._ms,14))+
   row("Out now (latest listings)",'<span id="cmp-inj-home">…</span>','<span id="cmp-inj-opp">…</span>')+
   '</tbody></table></div><p class="muted">Factual schedule and availability context. No win or injury-risk prediction.</p></div>'+
   sectionHead("Availability","Who is listed","One row per player, latest status first.")+'<div class="box"><h3>Availability both teams</h3><div class="injury-cols" id="cmp-injuries"><p class="muted">Loading injury listings…</p></div></div>';
}
/* API shape: events live per player (data.players[].injuries[]), each with
   date + description ("Out — Injury/Illness - ... (official NBA injury
   report; first seen ..., last seen ...)"). data.injuries is metadata only
   (source/coverage/caveats), it has no events array. */
function injuryEvents(data){
  var inj=(data&&data.injuries)||{};
  if(Array.isArray(inj.events)&&inj.events.length) return inj.events;
  if(Array.isArray(inj.spells)&&inj.spells.length) return inj.spells;
  var out=[];
  ((data&&data.players)||[]).forEach(function(pl){
    (pl.injuries||[]).forEach(function(e){
      var desc=String(e.description||"");
      var m=desc.match(/last seen (\d{4}-\d{2}-\d{2})/);
      var clean=desc.replace(/\s*\(official NBA injury report;.*\)\s*$/,"");
      var parts=clean.split(" — ");
      out.push({player:pl.player, date:e.date, first_seen:e.date,
        last_seen:m?m[1]:e.date,
        status:e.status||(parts.length>1?parts[0]:"Listed"),
        reason:parts.length>1?parts.slice(1).join(" — "):clean,
        ongoing_at_window_start:!!e.ongoing_at_window_start});
    });
  });
  out.sort(function(a,b){return String(b.date).localeCompare(String(a.date));});
  return out;
}
function cleanReason(r){ return String(r||"").replace(/^\s*Injury\/Illness\s*[-—:]\s*/i,"").replace(/^\s*Injury\/Illness\s+/i,"").trim(); }
function groupInjuries(events){
  var by={};
  (events||[]).forEach(function(e){
    var player=e.player||e.Player||"Unknown player";
    var item={player:player,status:e.status||e.Status||"Listed",
      reason:cleanReason(e.reason||e.Reason||e.notes||""),
      first:e.first_seen||e.FirstSeen||e.date||"",last:e.last_seen||e.LastSeen||e.date||""};
    (by[player]=by[player]||[]).push(item);
  });
  return Object.keys(by).map(function(player){
    var hist=by[player].sort(function(a,b){return String(b.last||b.first).localeCompare(String(a.last||a.first));});
    // collapse exact duplicate spells
    hist=hist.filter(function(h,i){return i===0||JSON.stringify(h)!==JSON.stringify(hist[i-1]);});
    return {player:player,latest:hist[0],history:hist,count:hist.length};
  }).sort(function(a,b){return String(b.latest.last).localeCompare(String(a.latest.last));});
}
function injuryGroupHtml(g){
  var e=g.latest;
  var main='<span class="status-pill '+statusClass(e.status)+'">'+esc(e.status)+'</span> <strong>'+esc(g.player)+'</strong> · '+esc(e.reason)+
    ' <span class="muted">'+esc(e.first)+(e.last&&e.last!==e.first?' → '+esc(e.last):"")+'</span>';
  if(g.count<2) return '<li>'+main+'</li>';
  return '<li><details class="injury-group"><summary>'+main+' <span class="muted">· '+g.count+' listings, expand history</span></summary>'+
    '<ul class="injury-history">'+g.history.map(function(h){
      return '<li>'+esc(h.first)+(h.last&&h.last!==h.first?' → '+esc(h.last):"")+' · '+esc(h.status)+' · '+esc(h.reason)+'</li>';}).join("")+'</ul></details></li>';
}
function injuryCount(tri, date){
  var win=injuryWindow(date,teamRows(tri),new Date().toISOString().slice(0,10));
  return fetchJSON(API_BASE+"/v1/teams/"+tri+"/players/road-trip?from="+win.from+"&days=31")
   .then(function(p){return splitAvailability(groupInjuries(injuryEvents(p.data||p)),parseDate(win.to)).current.length;});
}
function availabilityHtml(groups, anchorMs){
  var split=splitAvailability(groups,anchorMs);
  function list(gs){ return gs.length?'<ul class="injury-list">'+gs.map(injuryGroupHtml).join("")+'</ul>':'<p class="empty-state">None.</p>'; }
  return '<h4>Out now ('+split.current.length+')</h4>'+list(split.current)+
   '<h4>Listed recently ('+split.recent.length+')</h4><p class="muted">Listed in the last 31 days but not in the latest report window; may have returned.</p>'+list(split.recent);
}
function injuryListHtml(tri,events,anchorMs){
  var groups=groupInjuries(events);
  return '<div><h4>'+esc(TEAM_NAME[tri]||tri)+'</h4>'+
   (groups.length?availabilityHtml(groups,anchorMs||Date.now())
    :'<p class="empty-state">No listings in this window.</p>')+'</div>';
}
function loadCompareInjuries(g){
  var win=injuryWindow(g.game_date_local,teamRows(g.team),new Date().toISOString().slice(0,10));
  Promise.all([g.team,g.opponent].map(function(tri){
    return fetchJSON(API_BASE+"/v1/teams/"+tri+"/players/road-trip?from="+win.from+"&days=31")
      .then(function(p){return injuryEvents(p.data||p);}).catch(function(){return null;});
  })).then(function(lists){ var el=$("cmp-injuries"); if(!el)return;
    el.innerHTML=lists.map(function(ev,i){ return ev==null?'<div><h4>'+esc(TEAM_NAME[i?g.opponent:g.team])+'</h4><p class="empty-state">Listings unavailable.</p></div>':injuryListHtml(i?g.opponent:g.team,ev,parseDate(win.to)); }).join("");
  });
  Promise.all([injuryCount(g.team,g.game_date_local),injuryCount(g.opponent,g.game_date_local)])
   .then(function(ns){ var el=$("diff-injuries"); if(!el)return;
     var d=gameDifficulty(g,ns[0]-ns[1]);
     el.textContent="With injury listings ("+ns[0]+" vs "+ns[1]+"): difficulty "+d.score+"/100 — "+d.band+".";
   }).catch(function(){ var el=$("diff-injuries"); if(el)el.textContent="Injury listings unavailable; difficulty excludes availability."; });
  injuryCount(g.team,g.game_date_local).then(function(n){var e=$("cmp-inj-home"); if(e)e.textContent=n;})
   .catch(function(){var e=$("cmp-inj-home"); if(e)e.textContent="unavailable";});
  injuryCount(g.opponent,g.game_date_local).then(function(n){var e=$("cmp-inj-opp"); if(e)e.textContent=n;})
   .catch(function(){var e=$("cmp-inj-opp"); if(e)e.textContent="unavailable";});
}
function renderWatchlist(){
  var el=$("watchlist"); if(!el||!state.computed) return;
  if(!watchlist.length){ el.innerHTML='<h3>Watchlist</h3><p class="muted">No teams watched. Use ☆ Watch on the Game Card. Stored only in this browser.</p>'; return; }
  var today=Date.UTC(new Date().getFullYear(),new Date().getMonth(),new Date().getDate());
  el.innerHTML='<h3>Watchlist flags</h3>'+watchlist.map(function(tri){
    var flags=watchFlags(teamRows(tri),today).slice(0,6);
    return '<div class="watch-team"><strong>'+esc(TEAM_NAME[tri]||tri)+'</strong> '+
     '<button type="button" class="preset-btn" data-unwatch="'+tri+'">Remove</button>'+
     (flags.length?'<ul class="injury-list">'+flags.map(function(f){
       return '<li>'+esc(f.date)+' vs '+esc(f.opponent)+' · '+esc(f.profile)+
        (f.restDiff!=null&&f.restDiff<=-2?' · rest '+f.restDiff+'d':'')+' · index '+fmt(f.index)+'</li>';}).join("")+'</ul>'
      :'<p class="muted">No upcoming back-to-back or 2+ day rest-deficit games in this season.</p>')+'</div>';
  }).join("");
  el.querySelectorAll("[data-unwatch]").forEach(function(b){
    b.addEventListener("click",function(){toggleWatch(b.getAttribute("data-unwatch"));});});
}
var calMonth=null;
function calendarHtml(){
  var allWeeks=calendarWeeks(teamRows());
  if(!allWeeks.length) return "";
  var months=[]; allWeeks.forEach(function(w){var m=w[0].date.slice(0,7); if(months.indexOf(m)<0)months.push(m);});
  if(!calMonth||months.indexOf(calMonth)<0){ var todayM=new Date().toISOString().slice(0,7);
    calMonth=months.indexOf(todayM)>=0?todayM:months[0]; }
  var weeks=allWeeks.filter(function(w){return w.some(function(d){return d.date.slice(0,7)===calMonth;});});
  var mi=months.indexOf(calMonth), todayStr=new Date().toISOString().slice(0,10);
  var h='<div class="box"><div class="cal-head"><h3>Season calendar — density by day</h3>'+
   '<div class="cal-nav"><button type="button" class="btn btn-ghost" data-cal-month="-1"'+(mi<=0?" disabled":"")+' aria-label="Previous month">‹</button>'+
   '<strong>'+monthName(parseDate(calMonth+"-01"))+" "+calMonth.slice(0,4)+'</strong>'+
   '<button type="button" class="btn btn-ghost" data-cal-month="1"'+(mi>=months.length-1?" disabled":"")+' aria-label="Next month">›</button></div></div>'+
   '<p class="muted">Coloured cells are games. Click a game to open it. <span class="cal-legend"><span><i class="lg-low"></i>easier</span><span><i class="lg-mid"></i>medium</span><span><i class="lg-high"></i>harder</span><span>● back-to-back</span><span>✈ away</span><span>outlined = today</span></span></p>'+
   '<div class="cal-wrap"><table class="cal"><thead><tr><th>Week of</th>'+["Mon","Tue","Wed","Thu","Fri","Sat","Sun"].map(function(d){return "<th>"+d+"</th>";}).join("")+'</tr></thead><tbody>';
  weeks.forEach(function(days){
    h+='<tr><th>'+days[0].date.slice(5)+'</th>'+days.map(function(d){
      if(!d.game) return '<td class="cal-empty'+(d.date===todayStr?" cal-today":"")+'" title="'+d.date+(d.date===todayStr?" (today)":"")+'"></td>';
      var r=d.game;
      return '<td><button type="button" class="cal-game'+(d.date===todayStr?" cal-today":"")+((r.profile==='B2B'||r.profile==='3IN4-B2B')?" cal-b2b":"")+'" data-cal-date="'+r.game_date_local+'" style="'+indexColor(r.index)+
       '" title="'+r.game_date_local+' '+(r.is_home?"vs":"@")+' '+esc(r.opponent)+' · '+esc(r.profile)+' · index '+fmt(r.index)+'">'+esc(r.opponent)+(r.profile==='B2B'||r.profile==='3IN4-B2B'?' ●':'')+(r.is_home?'':' ✈')+'</button></td>';
    }).join("")+'</tr>';
  });
  return h+'</tbody></table></div></div>';
}
function renderHistorical(holder){
  var cur=seasonSummary(teamRows());
  holder.innerHTML='<h3>Historical compare — '+seasonLabel(state.season)+' vs '+seasonLabel(state.season-1)+'</h3><p class="muted">Loading previous season…</p>';
  if(state.prevSeason && state.prevSeason.season===state.season-1){ drawHist(holder,cur); return; }
  if(state.prevLoading) return; state.prevLoading=true;
  fetchJSON(API_BASE+"/v1/schedule?season="+(state.season-1)).then(function(p){
    var games=unwrap(p,"games"); if(!games||!games.length) throw new Error("No previous-season games returned.");
    var comp=computeSeason(regularSeasonOnly(games),state.weights,state.rolling);
    state.prevSeason={season:state.season-1, byTeam:comp.byTeam}; state.prevLoading=false;
    drawHist(holder,cur);
  }).catch(function(e){ state.prevLoading=false;
    holder.innerHTML='<h3>Historical compare</h3><p class="muted">Previous season unavailable: '+esc(e.message)+'</p>'; });
}
function drawHist(holder,cur){
  var prev=seasonSummary((state.prevSeason.byTeam[state.team]||[]).slice());
  if(!cur||!prev){ holder.innerHTML='<h3>This season vs last season</h3><p class="muted">Not enough data.</p>'; return; }
  var played=cur.wins+cur.losses, prevPlayed=prev.wins+prev.losses;
  function per82(v,g){return Math.round(10*v*82/Math.max(1,g))/10;}
  var metrics=[
    ["Average density index",cur.avgIndex,prev.avgIndex,1,"Higher is harder"],
    ["Back-to-backs per 82 games",per82(cur.b2b,cur.games),per82(prev.b2b,prev.games),1,"Regular season only"],
    ["Three in four per 82 games",per82(cur.threeInFour,cur.games),per82(prev.threeInFour,prev.games),1,"Regular season only"],
    ["Rest deficit 2+ days per 82",per82(cur.restDeficit2,cur.games),per82(prev.restDeficit2,prev.games),1,"Games vs a fresher opponent"],
    ["Travel per game (km)",Math.round(cur.travelKm/Math.max(1,cur.games)),Math.round(prev.travelKm/Math.max(1,prev.games)),0,"Venue to venue, known legs"]];
  holder.innerHTML='<h3>This season vs last season — '+esc(TEAM_NAME[state.team])+'</h3>'+
   '<p class="muted">'+seasonLabel(state.season)+' is '+(played<prevPlayed?'still in progress: '+played+' of '+cur.games+' games played. ':'complete. ')+
   'Schedule counts cover all '+cur.games+' scheduled games; last season had '+prev.games+'. Same index weights both seasons.</p>'+
   '<div class="hist-grid">'+metrics.map(function(m){
     var mx=Math.max(m[1],m[2],1), d=Math.round(10*(m[1]-m[2]))/10;
     var cls=d>0?"harder":d<0?"easier":"same";
     return '<div class="hist-card"><div class="hist-head"><strong>'+m[0]+'</strong>'+
      '<span class="change-pill '+cls+'">'+(d>0?"+":"")+fmt(d,m[3])+(d===0?" · same":d>0?" · harder":" · easier")+'</span></div>'+
      (m[4]?'<small class="muted">'+m[4]+'</small>':"")+
      '<div class="hist-row"><span>'+seasonLabel(state.season)+'</span><span class="hist-track"><span class="hist-fill cur" style="width:'+Math.round(100*m[1]/mx)+'%"></span></span><strong>'+fmt(m[1],m[3])+'</strong></div>'+
      '<div class="hist-row"><span>'+seasonLabel(state.season-1)+'</span><span class="hist-track"><span class="hist-fill prev" style="width:'+Math.round(100*m[2]/mx)+'%"></span></span><strong>'+fmt(m[2],m[3])+'</strong></div></div>';
   }).join("")+'</div>'+
   '<p class="muted">Record so far: <strong>'+cur.wins+'–'+cur.losses+'</strong> ('+played+' played). Last season final: <strong>'+prev.wins+'–'+prev.losses+'</strong> ('+prevPlayed+' played). Records are context only — the seasons are not the same length yet, so there is no win/loss change figure.</p>';
}

/* ---------- Schedule Table ---------- */
function renderScheduleTable() {
  var el = $("tab-scheduletable");
  el.innerHTML = infoBtn("index", "About Game Index") + sectionHead("Every game","Full schedule table","Grouped by month. Difficulty and density are schedule measures, not win chances.");
  bindInfo(el);
  var rows = teamRows().map(function (r) {
    return { month: monthName(r._ms), date: r.game_date_local,
      location: r.is_home ? "Home" : "Away",
      fixture: (r.is_home?"vs ":"at ")+(r.opponent_name || TEAM_NAME[r.opponent] || r.opponent),
      outcome: r.outcome || "", _r: r,
      score: r.score_for == null ? "-" : r.score_for + " - " + r.score_against,
      density: r.profile, oppDensity: r.oppProfile,
      index: r.index, oppIndex: r.oppIndex, difficulty:r.difficulty, difficultyBand:r.difficultyBand,
      movIndex: r.movIndex || null, oppMovIndex: r.oppMovIndex || null };
  });
  el.appendChild(dataTable({ rows: rows, groupBy:"month", columns: [
    { key:"date", label:"Date", html:function(r){return fmtDate(r.date);} },
    { key:"fixture", label:"Fixture" },
    { key:"outcome", label:"Result", html:function(r){ return r.outcome?'<strong style="color:'+(r.outcome==="W"?"#0a7d3b":"#c0392b")+'">'+r.outcome+'</strong> '+esc(r.score):'<span class="muted">Upcoming</span>'; } },
    { key:"density", label:"Rest pattern", html:function (r) { return profileChip(r.density); } },
    { key:"oppDensity", label:"Opponent rest", html:function (r) { return profileChip(r.oppDensity); } },
    { key:"difficulty", label:"Difficulty", html:function(r){return '<span class="diff-pill" style="'+indexColor(r.difficulty)+'" title="Difficulty '+r.difficulty+' of 100 — '+esc(r.difficultyBand)+'">'+r.difficulty+" · "+esc(r.difficultyBand)+"</span>";} },
    { key:"index", label:"Density index", style:function (r) { return indexColor(r.index); } },
    { key:"movIndex", label:"Rolling index", html:function (r) { return fmt(r.movIndex,1); },
      style:function (r) { return indexColor(r.movIndex); } }
  ]}));
}

/* ---------- Rolling Density (canvas) ---------- */
function quantile(sorted, q) {
  if (!sorted.length) return null;
  var pos = (sorted.length - 1) * q, base = Math.floor(pos);
  return sorted[base] + (sorted[base+1] != null
    ? (pos - base) * (sorted[base+1] - sorted[base]) : 0);
}
function renderRolling() {
  var el = $("tab-rollingdensity");
  var rows = teamRows().filter(function (r) { return r.movIndex > 0; });
  var team = TEAM_NAME[state.team];
  var head = infoBtn("rolling", "About This Dashboard") + sectionHead("Rolling index","Hard stretches over time","") +
    "<h3>Rolling density — " + esc(team) + " vs opponents</h3>" +
    '<p class="muted">Each point is the average density index over the last ' + state.rolling +
    ' games. Higher means a harder recent stretch. Hover a point for the game; click to open it.</p>' +
    '<div class="legend-row"><span><i class="legend-line team"></i>' + esc(team) + '</span>' +
    '<span><i class="legend-line opp"></i>Opponent in that game</span></div>';
  if (!rows.length) {
    el.innerHTML = sectionHead("Calendar","The season by day","") + calendarHtml() + head + '<p class="empty-state">Not enough games yet for a ' + state.rolling + '-game rolling average.</p><div class="box" id="historical"></div>';
    bindInfo(el); renderHistorical($("historical")); return;
  }
  var vals=[]; rows.forEach(function(r){vals.push(r.movIndex); if(r.oppMovIndex>0)vals.push(r.oppMovIndex);});
  var lo=Math.max(0,Math.floor((Math.min.apply(null,vals)-5)/5)*5);
  var hi=Math.min(100,Math.ceil((Math.max.apply(null,vals)+5)/5)*5);
  var W=760,H=320,padL=44,padR=16,padT=18,padB=42;
  function X(i){return padL+(rows.length===1?(W-padL-padR)/2:i/(rows.length-1)*(W-padL-padR));}
  function Y(v){return padT+(hi-v)/Math.max(1,hi-lo)*(H-padT-padB);}
  var grid=""; for(var v=lo;v<=hi;v+=10){ grid+='<line x1="'+padL+'" y1="'+Y(v)+'" x2="'+(W-padR)+'" y2="'+Y(v)+'" stroke="#e7dcc8"/><text x="'+(padL-8)+'" y="'+(Y(v)+4)+'" text-anchor="end" class="svg-small">'+v+'</text>'; }
  var monthsSeen={}, monthTicks="";
  var lastTickX=-999;
  rows.forEach(function(r,i){ var m=r.game_date_local.slice(0,7);
    if(!monthsSeen[m]){monthsSeen[m]=1; var tx=Math.max(padL+18,Math.min(W-padR-18,X(i)));
      if(tx-lastTickX>=64){lastTickX=tx; monthTicks+='<text x="'+tx.toFixed(1)+'" y="'+(H-14)+'" text-anchor="middle" class="svg-small">'+monthName(r._ms).slice(0,3)+'</text>';}} });
  function line(get){ return rows.map(function(r,i){var val=get(r); return val>0?X(i).toFixed(1)+","+Y(val).toFixed(1):null;}).filter(Boolean).join(" "); }
  var area=line(function(r){return r.movIndex;});
  var dots=rows.map(function(r,i){
    return '<circle cx="'+X(i).toFixed(1)+'" cy="'+Y(r.movIndex).toFixed(1)+'" r="7" fill="transparent" data-open-game="'+r.game_date_local+'" style="cursor:pointer"><title>'+esc(r.game_date_local)+' '+(r.is_home?"vs":"at")+' '+esc(r.opponent)+' · '+esc(team)+' rolling '+fmt(r.movIndex,1)+' · opponent '+fmt(r.oppMovIndex,1)+(r.outcome?' · '+r.outcome:'')+' — click to open</title></circle>'+
     '<circle cx="'+X(i).toFixed(1)+'" cy="'+Y(r.movIndex).toFixed(1)+'" r="2.6" fill="#b3402a" pointer-events="none"/>'; }).join("");
  function medianOf(get){var a=rows.map(get).filter(function(v){return v>0;}).sort(function(x,y){return x-y;});return a.length?a[Math.floor(a.length/2)]:null;}
  var svg='<svg class="chart-svg rolling-svg" viewBox="0 0 '+W+' '+H+'" role="img" aria-label="Rolling density chart">'+grid+
    '<polygon points="'+padL+','+Y(lo)+' '+area+' '+(W-padR)+','+Y(lo)+'" fill="rgba(179,64,42,.10)"/>'+
    '<polyline points="'+line(function(r){return r.oppMovIndex;})+'" fill="none" stroke="#245a7a" stroke-width="2" stroke-dasharray="6 4"/>'+
    '<polyline points="'+area+'" fill="none" stroke="#b3402a" stroke-width="2.8"/>'+dots+monthTicks+'</svg>';
  el.innerHTML = sectionHead("Calendar","The season by day","") + calendarHtml() + head + svg +
    '<div class="stat-strip"><span>Typical (median) rolling index: <strong>'+esc(team)+' '+fmt(medianOf(function(r){return r.movIndex;}),1)+'</strong></span>'+
    '<span>Opponents <strong>'+fmt(medianOf(function(r){return r.oppMovIndex;}),1)+'</strong></span>'+
    '<span>Axis starts at '+lo+', not zero, so changes are visible.</span></div>' +
    '<div class="box" id="historical"></div>';
  bindInfo(el);
  el.querySelectorAll("[data-cal-date],[data-open-game]").forEach(function(b){
    b.addEventListener("click",function(){ state.date=b.getAttribute("data-cal-date")||b.getAttribute("data-open-game");
      renderGameCard(); renderDailyGames(); showView("matchup"); });});
  renderHistorical($("historical"));
}

/* ---------- Outcome ---------- */
function renderOutcome() {
  var el = $("tab-outcome");
  el.innerHTML = infoBtn("outcome", "About This Dashboard") + sectionHead("Outcomes","Rest and results so far","Played games only. Small samples: read as context, not proof.");
  bindInfo(el);
  var rows = teamRows();
  var combo = [];
  PROFILES.forEach(function (p) { PROFILES.forEach(function (q) {
    var games = rows.filter(function (r) {
      return r.profile === p && r.oppProfile === q && r.outcome; });
    combo.push({ team: p, opponent: q,
      W: games.filter(function (r) { return r.outcome === "W"; }).length,
      L: games.filter(function (r) { return r.outcome === "L"; }).length });
  }); });
  var wlCols = [
    { key:"team", label: TEAM_NAME[state.team],
      html:function (r) { return profileChip(r.team); } },
    { key:"opponent", label:"Opponent",
      html:function (r) { return profileChip(r.opponent); } },
    { key:"W", label:"W", style:function () { return "background:#bfc9ca;color:darkgreen;font-weight:700"; } },
    { key:"L", label:"L", style:function () { return "background:#bfc9ca;color:darkred;font-weight:700"; } }
  ];
  el.appendChild(dataTable({ rows: combo.filter(function(r){return r.W+r.L>0;}), columns: wlCols,
    caption: "Wins and losses by rest pattern, team vs opponent." }));
  var ha = ["Home","Away"].map(function (loc) {
    var games = rows.filter(function (r) {
      return (r.is_home ? "Home" : "Away") === loc && r.outcome; });
    return { location: loc,
      W: games.filter(function (r) { return r.outcome === "W"; }).length,
      L: games.filter(function (r) { return r.outcome === "L"; }).length };
  });
  el.appendChild(dataTable({ rows: ha, caption: "Wins and losses by location.",
    columns: [
      { key:"location", label: TEAM_NAME[state.team], style:function (r) {
          return "color:" + (r.location === "Home" ? "#1f6f9f" : "#c0392b") + ";font-weight:700"; } },
      wlCols[2], wlCols[3] ] }));
}

/* ---------- Player Load (Team by Team) ---------- */
function participation(logs, tri) {
  var teamDates = {}, byPlayer = {};
  logs.forEach(function (l) {
    teamDates[l.game_date] = 1;
    var k = l.player_id || l.player;
    (byPlayer[k] = byPlayer[k] || {})[l.game_date] = 1;
  });
  var total = Object.keys(teamDates).length;
  var out = {};
  Object.keys(byPlayer).forEach(function (k) {
    out[k] = total ? Math.round(100 * Object.keys(byPlayer[k]).length / total) : null;
  });
  return out;
}
function renderPlayerLoad() {
  var el = $("tab-playerload");
  el.innerHTML = infoBtn("playerload", "About Player Load") +
    '<p class="muted">Loading player game logs for ' +
    esc(TEAM_NAME[state.team]) + "…</p>";
  bindInfo(el);
  var injHolder=document.createElement("div"); injHolder.className="box"; el.appendChild(injHolder); renderInjuries(injHolder);
  loadLogs(state.team).then(function (logs) {
    if (!logs.length) {
      el.innerHTML = infoBtn("playerload", "About Player Load") +
        '<p class="empty-state">No player game logs returned for ' +
        esc(TEAM_NAME[state.team]) + " in " + seasonLabel(state.season) +
        ". Nothing has been substituted.</p>";
      bindInfo(el); el.appendChild(injHolder); return;
    }
    var players = [];
    var seen = {};
    logs.forEach(function (l) {
      var k = l.player_id || l.player;
      if (!seen[k]) { seen[k] = l; players.push(l); }
    });
    var recentMins={}; logs.forEach(function(l){ var k=l.player_id||l.player;
      (recentMins[k]=recentMins[k]||[]).push(l); });
    Object.keys(recentMins).forEach(function(k){ recentMins[k]=recentMins[k]
      .sort(function(a,b){return a._ms-b._ms;}).slice(-10)
      .reduce(function(s,l){return s+(+l.minutes||0);},0); });
    players.sort(function (a,b) { return (recentMins[b.player_id||b.player]||0)-(recentMins[a.player_id||a.player]||0); });
    if (!state.player || !seen[state.player])
      state.player = players[0].player_id || players[0].player;
    var mine = logs.filter(function (l) {
      return (l.player_id || l.player) === state.player;
    }).sort(function (a,b) { return a._ms - b._ms; });
    var me = seen[state.player];

    /* Full roster heatmap */
    var dates = Array.from(new Set(logs.map(function (l) { return l.game_date; }))).sort();
    var byPD = {};
    logs.forEach(function (l) { byPD[(l.player_id||l.player) + "|" + l.game_date] = l; });
    var heat = '<div class="heatmap-wrap"><table class="heat"><colgroup><col class="heat-name">'+dates.map(function(){return '<col>';}).join('')+'</colgroup><tbody>' +
      players.map(function (p) {
        var k = p.player_id || p.player;
        return "<tr><th>" + esc(p.player) + "</th>" + dates.map(function (d) {
          var l = byPD[k + "|" + d];
          if (!l || l.load == null) return "<td></td>";
          return '<td title="' + esc(p.player) + " " + d + " Load " + fmt(l.load) +
            '" style="background:rgba(255,0,0,' + (0.08 + l.load/115).toFixed(2) + ')"></td>';
        }).join("") + "</tr>";
      }).join("") + "</tbody></table></div>";

    /* Last N summary (earliest game's rest zeroed, as audited) */
    var lastN = mine.slice(-Math.max(1, state.lastN));
    function sumRest(field) {
      if(field==="team_rest_days"){
        var byDate={}; teamRows().forEach(function(r){byDate[r.game_date_local]=r.restDays;});
        return lastN.reduce(function(s,l){ return s+(byDate[l.game_date]||0); },0);
      }
      return lastN.reduce(function (s, l, i) {
        return s + (i === 0 ? 0 : (+l[field] || 0)); }, 0);
    }
    var span = lastN.length > 1
      ? dayDiff(lastN[lastN.length-1]._ms, lastN[0]._ms) : 0;
    var totalMins = lastN.reduce(function (s,l) { return s + (+l.minutes || 0); }, 0);
    var meanLoad = lastN.length
      ? lastN.reduce(function (s,l) { return s + (l.load || 0); }, 0) / lastN.length : 0;
    var summary = [
      ["Time Span", Math.trunc(span) + " days"],
      ["Team Rest", Math.trunc(sumRest("team_rest_days")) + " days"],
      ["Player Rest", Math.trunc(sumRest("player_rest_days")) + " days"],
      ["Player Load", Math.trunc(meanLoad)],
      ["Total Mins", Math.trunc(totalMins)],
      ["Mins per Game", lastN.length ? Math.trunc(totalMins / lastN.length) : 0]
    ];

    var roster=players.map(function(p){ var k=p.player_id||p.player;
      var list=logs.filter(function(l){return (l.player_id||l.player)===k&&+l.minutes>0;})
        .sort(function(a,b){return a._ms-b._ms;});
      var half=Math.max(1,Math.floor(list.length/2));
      function avgLoad(a){return a.length?a.reduce(function(s,l){return s+(l.load||0);},0)/a.length:0;}
      var change=avgLoad(list.slice(half))-avgLoad(list.slice(0,half));
      var mins=list.slice(-12).map(function(l){return +l.minutes||0;});
      var mx=Math.max.apply(null,mins.concat([1]));
      var pts=mins.map(function(v,i){return (i*8)+","+(26-22*v/mx).toFixed(1);}).join(" ");
      return {player:p.player,key:k,games:list.length,change:Math.round(change*10)/10,
        spark:'<svg class="spark" viewBox="0 0 96 30" role="img" aria-label="Minutes last 12 games for '+esc(p.player)+'"><polyline points="'+pts+'" fill="none" stroke="#b3402a" stroke-width="2"/></svg>'};
    }).filter(function(r){return r.games>=10;}).sort(function(a,b){return b.change-a.change;});
    var rosterHtml='<div class="box"><h3>Roster load change</h3><p class="muted">Players with 10+ appearances, sorted by load change, second half vs first. Click a player to open them. Sparkline is minutes, last 12 games.</p>'+
      '<div class="table-wrap"><table class="data"><thead><tr><th>Player</th><th>Games</th><th>Minutes trend</th><th>Load change</th></tr></thead><tbody>'+
      roster.map(function(r){return '<tr data-roster-player="'+esc(r.key)+'" tabindex="0" style="cursor:pointer" title="Open '+esc(r.player)+'"><td>'+esc(r.player)+'</td><td>'+r.games+'</td><td>'+r.spark+'</td><td title="Average load change, second half vs first">'+(r.change>0?"+":"")+r.change+'</td></tr>';}).join("")+
      '</tbody></table></div></div>';
    el.innerHTML = infoBtn("playerload", "About Player Load") +
      sectionHead("Roster","Who carries the load","Load change across the season, then one player in detail.") + rosterHtml +
      '<div class="box"><h3>One player</h3><div class="player-flex">' +
      "<div>" + (me.headshot_url
        ? '<img class="headshot" src="' + esc(me.headshot_url) + '" alt="' +
          esc(me.player) + '" onerror="this.remove()">' : "") +
      '<select id="player-filter" aria-label="Select Player">' +
      players.map(function (p) {
        var k = p.player_id || p.player;
        return '<option value="' + esc(k) + '"' +
          (k === state.player ? " selected" : "") + ">" + esc(p.player) + "</option>";
      }).join("") + "</select>" +
      '<label class="side-label" for="lastn">Select Last N Games</label>' +
      '<input type="number" id="lastn" min="1" max="200" placeholder="Enter a number" value="' +
      state.lastN + '">' +
      '<table class="data"><tbody>' + summary.map(function (r) {
        return "<tr><td>" + esc(r[0]) + "</td><td>" + esc(r[1]) + "</td></tr>";
      }).join("") + "</tbody></table></div>" +
      "<div><h3>" + esc(me.player) + " played in " + mine.length +
      " games in the " + seasonLabel(state.season) + " season.</h3>" +
      '<canvas class="chart" id="load-trend" width="900" height="520"></canvas>' +
      '<p class="muted">' + esc(loadScopeNote()) + "</p></div>" +
      "</div></div>";
    bindInfo(el); el.insertBefore(injHolder, el.children[1]||null);
    $("player-filter").addEventListener("change", function (e) {
      state.player = e.target.value; syncURL(true); renderPlayerLoad();
    });
    el.querySelectorAll("[data-roster-player]").forEach(function(row){
      function open(){ state.player=row.getAttribute("data-roster-player"); syncURL(true); renderPlayerLoad(); }
      row.addEventListener("click",open);
      row.addEventListener("keydown",function(e){if(e.key==="Enter"||e.key===" "){e.preventDefault();open();}}); });
    $("lastn").addEventListener("change", function (e) {
      state.lastN = Math.max(1, +e.target.value || 82); renderPlayerLoad();
    });

    var lm=loadMetrics(mine, teamRows()), td=travelDirection(teamRows());
    var loadBox=document.createElement("div"); loadBox.className="box";
    loadBox.innerHTML=sectionHead("One player","Load in detail","")+"<h3>Load analysis — "+esc(me.player)+"</h3>"+
     "<div class='table-wrap'><table class='data compare'><tbody>"+
     "<tr><th>Minutes-weighted density index</th><td>"+fmt(lm.minutesWeightedIndex,1)+"</td></tr>"+
     "<tr><th>Acute minutes (last 7 days)</th><td>"+lm.acute7+"</td></tr>"+
     "<tr><th>Chronic weekly minutes (prior 28 days / 4)</th><td>"+lm.chronicWeekly+"</td></tr>"+
     "<tr><th>Acute:chronic ratio (factual)</th><td>"+acGauge(lm.acuteChronic)+"</td></tr>"+
     "<tr><th>Altitude exposure</th><td>"+lm.highAltitudeGames+" games ≥1,500 m · "+lm.highAltitudeMinutes+" min · weighted "+fmt(lm.altitudeWeightedM)+" m</td></tr>"+
     "<tr><th>Team travel direction</th><td>East "+td.eastGames+" legs / "+td.eastKm+" km · West "+td.westGames+" legs / "+td.westKm+" km · net shift "+td.netShift+"h</td></tr>"+
     "<tr><th>Late finishes (estimate)</th><td>"+td.lateSleepGames+" of "+td.sleepGames+" team games where tip-off + 3.5h falls 02:00–06:00 local. Crude estimate from tip-off time and venue longitude, not measured sleep.</td></tr>"+
     "<tr><th>Return-from-injury ramp</th><td id='return-ramp'>Checking injury listings…</td></tr>"+
     "</tbody></table></div><p class='muted'>Exposure facts only. No injury-risk probability, no readiness verdict.</p>";
    el.appendChild(loadBox);
    var heatBox=document.createElement("details"); heatBox.className="box";
    heatBox.innerHTML='<summary>Full roster load heatmap</summary>'+
      "<h3>" + esc(TEAM_NAME[state.team]) + " player load, " + seasonLabel(state.season) + "</h3>" +
      '<p class="muted">Regular-season games in date order. Tile colour is player load, white to red. ' + esc(loadScopeNote()) + "</p>" + heat;
    el.appendChild(heatBox);
    (function(){ var starts=[0,31,62,93,124,155,186].map(function(off){
        var d=new Date(Date.UTC(state.season,9,1)+off*86400000); return d.toISOString().slice(0,10); });
      Promise.all(starts.map(function(from){
        return fetchJSON(API_BASE+"/v1/teams/"+state.team+"/players/road-trip?from="+from+"&days=31")
          .then(function(p){return injuryEvents(p.data||p);}).catch(function(){return [];}); }))
      .then(function(lists){ var seen={}, ev=[];
        lists.forEach(function(l){l.forEach(function(e){var k=e.player+"|"+e.date+"|"+e.reason;
          if(!seen[k]){seen[k]=1;ev.push(e);}});});
        ev.sort(function(a,b){return String(a.date).localeCompare(String(b.date));});
        var mineEv=ev.filter(function(e){return String(e.player||"").toLowerCase()===String(me.player).toLowerCase();});
        var cell=$("return-ramp"); if(!cell) return;
        if(!mineEv.length){ cell.textContent="No injury listing for this player this season."; return; }
        var lastEv=mineEv[mineEv.length-1];
        var ret=parseDate(lastEv.last_seen||lastEv.LastSeen||lastEv.date);
        if(!ret){ cell.textContent="Listed, return date not reported."; return; }
        var rr=returnRamp(mine,ret);
        cell.innerHTML="Last listed "+esc(lastEv.last_seen||lastEv.date)+" · next 14 days: "+rr.games14+" games, "+
          rr.minutes14+" min, "+fmt(rr.mpg14,1)+" min/game vs baseline "+fmt(rr.baselineMpg,1)+rampChart(mine,ret,rr);
      }).catch(function(){ var cell=$("return-ramp"); if(cell)cell.textContent="Injury listings unavailable."; });
    })();
    drawLoadTrend(mine);
  }).catch(function (e) {
    el.innerHTML = infoBtn("playerload", "About Player Load") +
      '<p class="empty-state">Could not load player game logs: ' +
      esc(e.message) + "</p>";
    bindInfo(el);
  });
}
function acGauge(v){
  if(v==null) return "—";
  var pct=Math.max(0,Math.min(100,v/2*100));
  return '<span class="ac-gauge" title="Acute 7-day minutes divided by chronic weekly minutes. 1.0 means the same as usual. Factual exposure only, no risk verdict."><i style="width:'+pct+'%"></i><b></b></span> '+fmt(v,2)+' <span class="muted">(1.0 = usual week)</span>';
}
function rampChart(mine,ret,rr){
  var after=mine.filter(function(l){return l._ms>=ret&&l._ms<ret+14*86400000&&+l.minutes>0;});
  if(!after.length||rr.baselineMpg==null) return "";
  var mx=Math.max(rr.baselineMpg,Math.max.apply(null,after.map(function(l){return +l.minutes;})))*1.15;
  var bars=after.map(function(l,i){ var h=Math.round(64*(+l.minutes)/mx);
    return '<rect x="'+(30+i*34)+'" y="'+(84-h)+'" width="22" height="'+h+'" fill="#245a7a"><title>'+esc(l.game_date)+' · '+fmt(l.minutes)+' min</title></rect>';}).join("");
  var by=84-64*rr.baselineMpg/mx;
  return '<svg class="chart-svg ramp-chart" viewBox="0 0 560 104" role="img" aria-label="Minutes in first 14 days back versus baseline">'+bars+
   '<line x1="24" y1="'+by.toFixed(1)+'" x2="540" y2="'+by.toFixed(1)+'" stroke="#b3402a" stroke-dasharray="5 4"/>'+
   '<text x="540" y="'+(by-6).toFixed(1)+'" text-anchor="end" class="svg-small">Baseline '+fmt(rr.baselineMpg,1)+' min/game</text>'+
   '<text x="30" y="100" class="svg-small">Minutes per game, first 14 days back</text></svg>';
}
function drawLoadTrend(mine) {
  var cv = $("load-trend"); if (!cv) return;
  var ctx = cv.getContext("2d"), W = cv.width, H = cv.height;
  var padL = 58, padB = 38, padT = 18, padR = 18;
  function Y(v) { return padT + (100 - v) / 100 * (H - padT - padB); }
  /* No colour bands: load is exposure, not danger. */
  var loads = mine.map(function (l) { return l.load; })
                  .filter(function (v) { return v != null; });
  if (!loads.length) return;
  var mean = loads.reduce(function (a,b) { return a+b; }, 0) / loads.length;
  var sd = Math.sqrt(loads.reduce(function (s,v) {
    return s + (v-mean)*(v-mean); }, 0) / loads.length);
  ctx.font = "13px sans-serif"; ctx.fillStyle = "#5f6a64"; ctx.textAlign = "right";
  for (var gv = 0; gv <= 100; gv += 20) {
    ctx.strokeStyle = "rgba(29,36,34,.18)"; ctx.beginPath();
    ctx.moveTo(padL, Y(gv)); ctx.lineTo(W-padR, Y(gv)); ctx.stroke();
    ctx.fillText(String(gv), padL-8, Y(gv)+4);
  }
  ctx.textAlign = "left"; ctx.fillText("Load", 8, padT-4);
  ctx.strokeStyle = "#8a2a1c"; ctx.setLineDash([6,5]);
  [mean - .5*sd, mean + .5*sd].forEach(function (v) {
    ctx.beginPath(); ctx.moveTo(padL, Y(v)); ctx.lineTo(W-padR, Y(v)); ctx.stroke();
  });
  ctx.setLineDash([]);
  function X(i) { return padL + (mine.length === 1 ? (W-padL-16)/2
    : i / (mine.length-1) * (W-padL-16)); }
  ctx.strokeStyle = "#17202a"; ctx.lineWidth = 2; ctx.beginPath();
  var started = false;
  mine.forEach(function (l, i) {
    if (l.load == null) return;
    if (!started) { ctx.moveTo(X(i), Y(l.load)); started = true; }
    else ctx.lineTo(X(i), Y(l.load));
  });
  ctx.stroke(); ctx.fillStyle = "#17202a";
  mine.forEach(function (l, i) {
    if (l.load == null) return;
    ctx.beginPath(); ctx.arc(X(i), Y(l.load), 3.5, 0, 7); ctx.fill();
  });
  ctx.lineWidth = 1; ctx.fillStyle = "#1d2422"; ctx.font = "12px sans-serif";
  var seenM={}, lastX=-999;
  mine.forEach(function(l,i){ var m=String(l.game_date).slice(0,7);
    if(seenM[m]) return; seenM[m]=1;
    if(X(i)-lastX<72 && i<mine.length-1) return; lastX=X(i);
    var lab=monthName(l._ms).slice(0,3)+" "+String(l.game_date).slice(2,4);
    ctx.fillText(lab, Math.max(padL,Math.min(W-padR-44,X(i)-18)), H - 10); });
  ctx.fillStyle = "#8a2a1c";
  ctx.textAlign="right"; ctx.fillText("Mean load "+fmt(mean,1), W-padR-4, Math.max(14,Y(mean)-8)); ctx.textAlign="left";
  mine.forEach(function(l,i){ if(i>0 && dayDiff(l._ms,mine[i-1]._ms)===1){
    ctx.fillStyle="#b3402a"; ctx.fillRect(X(i)-1,Y(100),2,10); } });
  ctx.fillStyle="#b3402a"; ctx.fillText("Red ticks at top: back-to-back games", padL+8, 14);
  cv.title = "Player Load by game date. Dashed lines: mean ± 0.5 SD (" +
    fmt(mean,1) + " ± " + fmt(.5*sd,1) + ").";
}

/* ---------- All Teams: Density Counts ---------- */
var densityLocations = { Home: true, Away: true };
function renderDensityCounts() {
  var el = $("tab-densitycounts");
  el.innerHTML = sectionHead("Rest patterns","Density counts by team","How often each team lands in each rest pattern.") +
    '<div class="box"><div class="controls-row"><div><label>Game location</label>' +
    '<span class="checks">' +
    ["Home","Away"].map(function (loc) {
      return '<label><input type="checkbox" data-loc="' + loc + '"' +
        (densityLocations[loc] ? " checked" : "") + "> " + loc + "</label>";
    }).join("") + "</span></div></div><div id='dc-table'></div>";
  el.querySelectorAll("[data-loc]").forEach(function (c) {
    c.addEventListener("change", function () {
      densityLocations[c.getAttribute("data-loc")] = c.checked;
      renderDensityCounts();
    });
  });
  var order = ["3+","2","1","B2B","3IN4","3IN4-B2B"];
  var rows = TEAMS.map(function (t) {
    var games = teamRows(t[0]).filter(function (r) {
      return densityLocations[r.is_home ? "Home" : "Away"]; });
    var row = { team: t[1], tri: t[0] };
    order.forEach(function (p) {
      row[p] = games.filter(function (r) { return r.profile === p; }).length;
    });
    return row;
  });
  var cols = [{ key:"team", label:"Team", html:function (r) {
      return '<img class="team-logo-sm" src="' + logoUrl(r.tri) + '" alt="" ' +
        'onerror="this.remove()">' + esc(r.team); } }];
  rows.sort(function(a,b){return (b.B2B+b["3IN4-B2B"])-(a.B2B+a["3IN4-B2B"]);});
  order.forEach(function (p) {
    var vals=rows.map(function(r){return r[p];});
    var mn=Math.min.apply(null,vals), mx=Math.max.apply(null,vals);
    cols.push({ key:p, label:PROFILE_LABEL[p], style:function (r) {
      var t=mx>mn?(r[p]-mn)/(mx-mn):0;
      return "background:rgba(179,64,42," + (0.05+t*0.55).toFixed(2) + ")";
    }});
  });
  $("dc-table").appendChild(dataTable({ rows: rows, columns: cols,
    caption: "Games per rest pattern, by team." }));
}

/* ---------- All Teams: Heatmap ---------- */
var heatmapBy = "Teams";
function renderHeatmap() {
  var el = $("tab-heatmap");
  el.innerHTML = infoBtn("heatmap", "More About Heatmaps") + sectionHead("Rolling density","Every team, game by game","") +
    '<div class="controls-row"><span class="checks" role="radiogroup" aria-label="Heatmap values">' +
    ["Teams","Opponents"].map(function (v) {
      return '<label><input type="radio" name="by-team" value="' + v + '"' +
        (heatmapBy === v ? " checked" : "") + "> " + v + "</label>";
    }).join("") + "</span></div>" +
    "<h3>Rolling density index (" + state.rolling + " games), " + seasonLabel(state.season) + "</h3>" +
    '<p class="muted">Start of Season &gt; · Regular Season Games · ' +
    "Rolling density index, blue (easier) to red (harder), centred near the league median.  Games before the " +
    "first full " + state.rolling + "-game window are not shown.</p>";
  bindInfo(el);
  el.querySelectorAll("[name=by-team]").forEach(function (r) {
    r.addEventListener("change", function () {
      heatmapBy = r.value; renderHeatmap();
    });
  });
  var maxGames = Math.max.apply(null, TEAMS.map(function (t) {
    return teamRows(t[0]).length; }));
  var sortedTeams=TEAMS.slice().sort(function(a,b){
    function avg(tri){var rr=teamRows(tri).map(function(r){return heatmapBy==="Teams"?r.movIndex:r.oppMovIndex;})
      .filter(function(v){return v>0;}); return rr.length?rr.reduce(function(x,y){return x+y;},0)/rr.length:0;}
    return avg(b[0])-avg(a[0]); });
  var h = '<p class="muted cal-legend"><span>Sorted hardest first.</span><span><i class="lg-low"></i>easier</span><span><i class="lg-mid"></i>medium</span><span><i class="lg-high"></i>harder</span></p><div class="heatmap-wrap"><table class="heat"><colgroup><col class="heat-name">'+Array(maxGames+1).join('<col>')+'</colgroup><tbody>';
  sortedTeams.forEach(function (t) {
    var rows = teamRows(t[0]);
    h += "<tr><th>" + esc(t[1]) + "</th>";
    for (var i = 0; i < maxGames; i++) {
      var r = rows[i];
      var v = r ? (heatmapBy === "Teams" ? r.movIndex : r.oppMovIndex) : null;
      if (!r || v == null || v === 0) { h += "<td></td>"; continue; }
      h += '<td title="' + esc(t[1]) + " game " + (i+1) + " " +
        r.game_date_local + " vs " + esc(r.opponent) + ": " + fmt(v,1) +
        '" style="' + indexColor(v) + '"></td>';
    }
    h += "</tr>";
  });
  el.insertAdjacentHTML("beforeend", h + "</tbody></table></div>");
}

/* ---------- All Teams: Flight Routes ---------- */
function renderFlightRoutes() {
  var el = $("tab-flightroutes");
  var h = infoBtn("flight", "More About Flight Routes") + sectionHead("Travel","Flight routes by team","") +
    "<p class=\"muted\">Click any map to enlarge it. Season: " +
    seasonLabel(state.season) + '</p><div class="flight-grid">';
  TEAMS.forEach(function (t) {
    var routes = [], points = [], seenPt={}, homeLabel=null;
    teamRows(t[0]).forEach(function (r) {
      if (r.is_home && !homeLabel && r.venue_lat!=null)
        homeLabel={lat:+r.venue_lat,lon:+r.venue_lon,text:r.venue_city};
      if (r.prevLat != null && r.venue_lat != null &&
          normCity(r.prevCity) !== normCity(r.venue_city)) {
        routes.push({ from:[+r.prevLat,+r.prevLon],
                      to:[+r.venue_lat,+r.venue_lon], color:"#e8175d" });
        var pk=r.venue_city;
        if(!seenPt[pk]){seenPt[pk]=1;points.push([+r.venue_lat, +r.venue_lon, 4, "#245a7a"]);}
      }
    });
    var km=Math.round(teamRows(t[0]).reduce(function(a,r){return a+(+r.travel_distance_km||0);},0));
    h += '<button type="button" class="flight-cell" data-flight-team="'+t[0]+'" title="Click to enlarge '+esc(t[1])+' routes"><h4>' + esc(t[1]) + '</h4>' +
      mapSvg(routes, points, homeLabel?[homeLabel]:[], 300) +
      '<span class="flight-meta">'+km.toLocaleString()+' km this season · click to enlarge</span></button>';
  });
  h += "</div><p class='muted'>Distances and flight paths are estimations " +
    "and may not accurately represent actual travel management by teams.</p>";
  el.innerHTML = h;
  bindInfo(el);
  el.querySelectorAll("[data-flight-team]").forEach(function(b){
    b.addEventListener("click",function(){
      var tri=b.getAttribute("data-flight-team"), routes=[],points=[],seenPt={},homeLabel=null;
      teamRows(tri).forEach(function(r){
        if(r.is_home&&!homeLabel&&r.venue_lat!=null)homeLabel={lat:+r.venue_lat,lon:+r.venue_lon,text:r.venue_city};
        if(r.prevLat!=null&&r.venue_lat!=null&&normCity(r.prevCity)!==normCity(r.venue_city)){
          routes.push({from:[+r.prevLat,+r.prevLon],to:[+r.venue_lat,+r.venue_lon],color:"#e8175d"});
          if(!seenPt[r.venue_city]){seenPt[r.venue_city]=1;points.push([+r.venue_lat,+r.venue_lon,5,"#245a7a"]);}
        }});
      var km=Math.round(teamRows(tri).reduce(function(a,r){return a+(+r.travel_distance_km||0);},0));
      openModal("<h2>"+esc(TEAM_NAME[tri])+" flight routes</h2><p>"+seasonLabel(state.season)+" · "+km.toLocaleString()+" km venue to venue. Lines connect consecutive game cities; they are estimates, not actual flight plans.</p>"+mapSvg(routes,points,homeLabel?[homeLabel]:[],520));
    });});
}

/* ---------- All Teams: Player Loads ---------- */
var plFilters = null;
function weekOfYear(ms) {
  var d = new Date(ms), start = Date.UTC(d.getUTCFullYear(), 0, 1);
  return Math.floor((ms - start) / 604800000) + 1;
}
function renderPlayerLoads() {
  var el = $("tab-playerloads");
  el.innerHTML = infoBtn("playerloads", "About This Table") +
    '<p class="muted" id="pl-status">Loading player game logs for all 30 teams…</p>';
  bindInfo(el);
  var done = 0;
  Promise.all(TEAMS.map(function (t) {
    return loadLogs(t[0]).then(function () {
      done++;
      var s = $("pl-status");
      if (s) s.textContent = "Loading player game logs… " + done + " of 30 teams.";
    });
  })).then(function () {
    reannotateLoads();
    var all = [];
    TEAMS.forEach(function (t) { all = all.concat(state.logsByTeam[t[0]] || []); });
    if (!all.length) {
      el.innerHTML = infoBtn("playerloads", "About This Table") +
        '<p class="empty-state">No player game logs returned for ' +
        seasonLabel(state.season) + ". Nothing has been substituted.</p>";
      bindInfo(el); return;
    }
    var months = Array.from(new Set(all.map(function (l) { return monthName(l._ms); })));
    var monthOrder = ["January","February","March","April","May","June","July",
      "August","September","October","November","December"];
    months.sort(function (a,b) { return monthOrder.indexOf(a) - monthOrder.indexOf(b); });
    var weeks = Array.from(new Set(all.map(function (l) { return weekOfYear(l._ms); })))
                     .sort(function (a,b) { return a-b; });
    if (!plFilters || plFilters.season !== state.season)
      plFilters = { season: state.season,
        teams: TEAMS.map(function (t) { return t[0]; }),
        months: months.slice(), weeks: weeks.slice(), metric: "Total load" };
    var partByTeam = {};
    TEAMS.forEach(function (t) {
      partByTeam[t[0]] = participation(state.logsByTeam[t[0]] || [], t[0]);
    });

    function multi(id, label, values, selected, labelOf) {
      return '<div><label for="' + id + '">' + label + '</label>' +
        '<select id="' + id + '" class="multi" multiple>' +
        values.map(function (v) {
          return '<option value="' + esc(v) + '"' +
            (selected.indexOf(v) >= 0 ? " selected" : "") + ">" +
            esc(labelOf ? labelOf(v) : v) + "</option>";
        }).join("") + "</select></div>";
    }
    el.innerHTML = infoBtn("playerloads", "About This Table") +
      sectionHead("Player load","Heaviest loads in the league","Ranked by the metric you choose.") +
      '<details class="box filter-box"><summary>Filters — teams, months, weeks</summary><div class="controls-row">' +
      multi("pl-teams", "Teams", TEAMS.map(function (t) { return t[0]; }),
            plFilters.teams, function (tri) { return TEAM_NAME[tri]; }) +
      multi("pl-months", "Months", months, plFilters.months) +
      multi("pl-weeks", "Weeks", weeks, plFilters.weeks) +
      '<div><label for="pl-metric">Order by Metric</label><select id="pl-metric">' +
      ["Total load","Average load","Total minutes","Average minutes","Games","Back-to-backs","Participation"]
        .map(function (m) {
          return '<option' + (m === plFilters.metric ? " selected" : "") + ">" + m + "</option>";
        }).join("") + "</select></div></div></details>" +
      '<div class="controls-row"><div><label for="pl-search">Search player</label>'+
      '<input type="search" id="pl-search" placeholder="e.g. Jokic"></div>'+
      '<div><label for="pl-limit">Show</label><select id="pl-limit">'+
      '<option value="20" selected>Top 20</option><option value="50">Top 50</option><option value="0">All</option></select></div></div>'+
      '<p class="muted">Top 20 by the chosen metric by default. Hold Ctrl/Cmd to select several filters. Week is the calendar ' +
      "week of the year. " + esc(loadScopeNote()) + '</p><div id="pl-table"></div>';
    bindInfo(el);

    function draw() {
      var filtered = all.filter(function (l) {
        return plFilters.teams.indexOf(l.team) >= 0 &&
          plFilters.months.indexOf(monthName(l._ms)) >= 0 &&
          plFilters.weeks.indexOf(weekOfYear(l._ms)) >= 0;
      });
      var groups = {};
      filtered.forEach(function (l) {
        var k = l.team + "|" + (l.player_id || l.player);
        (groups[k] = groups[k] || []).push(l);
      });
      var rows = Object.keys(groups).map(function (k) {
        var list = groups[k].sort(function (a,b) { return a._ms - b._ms; });
        var first = list[0];
        var totalMins = list.reduce(function (s,l) { return s + (+l.minutes||0); }, 0);
        var totalLoad = list.reduce(function (s,l) { return s + (l.load||0); }, 0);
        var b2b = list.filter(function (l, i) {
          return i > 0 && dayDiff(l._ms, list[i-1]._ms) === 1; }).length;
        return { photo: first.headshot_url, player: first.player,
          totalLoad: Math.round(totalLoad * 10) / 10,
          avgLoad: Math.round(totalLoad / list.length * 10) / 10,
          totalMins: Math.round(totalMins),
          avgMins: Math.round(totalMins / list.length * 10) / 10,
          games: list.length, b2b: b2b,
          participation: (partByTeam[first.team] || {})[first.player_id || first.player],
          spark: list.slice(-10).map(function(l){return +l.minutes||0;}),
          last7: list.filter(function(l){return l._ms>list[list.length-1]._ms-7*86400000;}).reduce(function(s2,l){return s2+(+l.minutes||0);},0),
          team: TEAM_NAME[first.team] || first.team, tri: first.team };
      });
      var metricKey = { "Total load":"totalLoad", "Average load":"avgLoad", "Total minutes":"totalMins", "Average minutes":"avgMins", "Games":"games", "Back-to-backs":"b2b", "Participation":"participation" }[plFilters.metric];
      rows.sort(function (a,b) { return (b[metricKey]||0) - (a[metricKey]||0); });
      var q=(($("pl-search")||{}).value||"").toLowerCase();
      if(q) rows=rows.filter(function(r){return r.player.toLowerCase().indexOf(q)>=0||r.team.toLowerCase().indexOf(q)>=0;});
      var lim=+(($("pl-limit")||{}).value||20); if(lim>0) rows=rows.slice(0,lim);
      var holder = $("pl-table"); holder.innerHTML = rows.length?"":'<p class="empty-state">No players match. Clear the search or widen the filters.</p>';
      var maxLoad=Math.max.apply(null,rows.map(function(r){return r.totalLoad;}).concat([1]));
      holder.innerHTML='<div class="pl-head"><span>#</span><span>Player</span><span>Load</span><span>Minutes</span><span>Games</span><span>Recent</span></div>'+
       rows.map(function(r,i){
        var pts=r.spark.map(function(v,j){return (j*9)+","+(26-Math.min(24,v*0.55)).toFixed(1);}).join(" ");
        return '<div class="pl-row" title="'+esc(r.player)+' · '+esc(r.team)+' · total load '+fmt(r.totalLoad,1)+' · '+r.totalMins+' minutes in '+r.games+' games">'+
         '<span class="pl-rank">'+(i+1)+'</span>'+
         '<span class="pl-player">'+(r.photo?'<img class="pl-photo" src="'+esc(r.photo)+'" alt="" onerror="this.remove()">':"")+
          '<span><strong>'+esc(r.player)+'</strong><small><img class="team-logo-sm" src="'+logoUrl(r.tri)+'" alt="" onerror="this.remove()">'+esc(r.team)+' · '+r.participation+'% of team games</small></span></span>'+
         '<span class="pl-load"><strong>'+fmt(r.totalLoad,1)+'</strong><span class="pl-track"><span style="width:'+Math.round(100*r.totalLoad/maxLoad)+'%"></span></span><small>'+fmt(r.avgLoad,1)+' per game</small></span>'+
         '<span><strong>'+r.totalMins+'</strong><small>'+fmt(r.avgMins,1)+' per game</small></span>'+
         '<span><strong>'+r.games+'</strong><small>'+r.b2b+' back-to-backs</small></span>'+
         '<span class="pl-recent"><svg viewBox="0 0 81 28" class="spark" aria-hidden="true"><polyline points="'+pts+'" fill="none" stroke="#b3402a" stroke-width="2"/></svg><small>'+Math.round(r.last7)+' min last 7 days</small></span></div>';
       }).join("")+
       '<p class="muted">Load combines minutes with how little rest the player had, normalised 0–100 per player-game. Recent shows minutes in the last ten appearances; the 7-day figure ends at each player\'s latest game in the filter.</p>';
    }
    function selected(id) {
      return Array.from($(id).selectedOptions).map(function (o) { return o.value; });
    }
    $("pl-teams").addEventListener("change", function () {
      plFilters.teams = selected("pl-teams"); draw(); });
    $("pl-months").addEventListener("change", function () {
      plFilters.months = selected("pl-months"); draw(); });
    $("pl-weeks").addEventListener("change", function () {
      plFilters.weeks = selected("pl-weeks").map(Number); draw(); });
    $("pl-metric").addEventListener("change", function (e) {
      plFilters.metric = e.target.value; draw(); });
    $("pl-search").addEventListener("input", draw);
    $("pl-limit").addEventListener("change", draw);
    draw();
  }).catch(function (e) {
    el.innerHTML = infoBtn("playerloads", "About This Table") +
      '<p class="empty-state">Could not load player game logs for all teams: ' +
      esc(e.message) + "</p>";
    bindInfo(el);
  });
}

/* ---------- verdict headline + league rank ---------- */
function leagueRanks() {
  var avgs = TEAMS.map(function(t){ var rows=teamRows(t[0]);
    var vals=rows.map(function(r){return r.index;}).filter(function(v){return v!=null;});
    return {team:t[0], avg: vals.length? vals.reduce(function(a,b){return a+b;},0)/vals.length : null}; })
    .filter(function(x){return x.avg!=null;}).sort(function(a,b){return b.avg-a.avg;});
  var mine = avgs.filter(function(x){return x.team===state.team;})[0];
  var rank = mine ? avgs.indexOf(mine)+1 : null;
  return {rank:rank, of:avgs.length, avg:mine?mine.avg:null,
    pct: rank? Math.round(100*(avgs.length-rank)/(avgs.length-1||1)) : null};
}
function renderVerdict() {
  var el=$("verdict"); if(!el||!state.computed) return;
  var rows=teamRows(), lr=leagueRanks();
  var b2b=rows.filter(function(r){return r.profile==="B2B"||r.profile==="3IN4-B2B";}).length;
  var hardest=rows.slice().sort(function(a,b){return (b.index||0)-(a.index||0);})[0];
  var wins=rows.filter(function(r){return r.outcome==="W";}).length;
  var losses=rows.filter(function(r){return r.outcome==="L";}).length;
  el.classList.remove("hidden");
  el.innerHTML = "<strong>"+esc(TEAM_NAME[state.team])+" "+seasonLabel(state.season)+"</strong>"+
   " · Density index "+fmt(lr.avg,1)+" — <strong>"+(lr.rank===1?"Hardest schedule in the league (1st of "+lr.of+")":lr.rank+" of "+lr.of+" hardest")+"</strong>"+(weightsCustom()?" · <strong>Custom weights</strong>":"")+
   " · Elo "+fmt(state.computed.elo[state.team])+" · "+b2b+" back-to-backs · Record "+wins+"–"+losses+
   (hardest? " · Hardest game: "+fmtDate(hardest.game_date_local)+" "+(hardest.is_home?"vs":"at")+" "+esc(hardest.opponent)+" (index "+fmt(hardest.index)+")" : "");
}
/* ---------- injuries / availability (factual spells, no risk score) ---------- */
function renderInjuries(holder) {
  var win = injuryWindow(state.date, teamRows(), new Date().toISOString().slice(0,10));
  var fromStr = win.from, from = win.to;
  var winLabel = fromStr+" to "+from + (win.capped ? " (latest available)" : "");
  holder.innerHTML = "<h3>Availability — injury listings, "+winLabel+"</h3><p class='muted'>Loading…</p>";
  fetchJSON(API_BASE+"/v1/teams/"+state.team+"/players/road-trip?from="+fromStr+"&days=31")
   .then(function(p){ var data=p.data||p;
     var events=injuryEvents(data);
     if(!events.length){ holder.innerHTML="<h3>Availability — injury listings, "+winLabel+"</h3>"+
       "<p class='muted'>No injury listings reported in this window. That is not a guarantee everyone is healthy.</p>"; return; }
     var groups=groupInjuries(events);
     holder.innerHTML="<h3>Availability — "+winLabel+"</h3>"+
      "<p class='muted'>One row per player. Out now means listed in the latest report window; listed recently may have returned. Official reports via airball; no injury-risk probability.</p>"+
      availabilityHtml(groups,parseDate(from));
   }).catch(function(e){ holder.innerHTML="<h3>Availability</h3><p class='muted'>Injury listings unavailable: "+esc(e.message)+"</p>"; });
}
function exportSvgPng(svg,name){ if(!svg)return; var xml=new XMLSerializer().serializeToString(svg);
 var img=new Image(); img.onload=function(){ var c=document.createElement("canvas"); c.width=1440;c.height=300;
  var x=c.getContext("2d"); x.fillStyle="#fffdf8"; x.fillRect(0,0,c.width,c.height); x.drawImage(img,0,0,c.width,c.height);
  var a=document.createElement("a"); a.download=name; a.href=c.toDataURL("image/png"); a.click(); };
 img.src="data:image/svg+xml;charset=utf-8,"+encodeURIComponent(xml); }
/* ---------- Overview dashboard ---------- */
function renderOverview() {
  var el = $("overview-body"); if (!el || !state.computed) return;
  var rows = teamRows(), lr = leagueRanks(), sum = seasonSummary(rows);
  if (!rows.length || !sum) { el.innerHTML = '<p class="empty-state">No games for this team and season.</p>'; return; }
  var next = nextGame(rows, Date.now());
  var nextSeven = next ? rows.filter(function(r){return r._ms>=next._ms;}).slice(0,7) : [];
  var hardest = rows.slice().sort(function(a,b){ return (b.index||0)-(a.index||0); }).slice(0,5);
  function leagueRange(get){ var vals=TEAMS.map(function(t){return get(seasonSummary(teamRows(t[0])));}).filter(function(v){return v!=null;});
    return vals.length?Math.min.apply(null,vals)+"–"+Math.max.apply(null,vals):""; }
  var kpis = [
    ["Back-to-backs", sum.b2b, "league range "+leagueRange(function(x){return x&&x.b2b;})],
    ["Three in four", sum.threeInFour, "league range "+leagueRange(function(x){return x&&x.threeInFour;})],
    ["Rest deficit 2+ days", sum.restDeficit2, "league range "+leagueRange(function(x){return x&&x.restDeficit2;})],
    ["Travel", sum.travelKm.toLocaleString() + " km", "venue to venue, season total"]
  ];
  var h = '<div class="kpi-grid">' + kpis.map(function(k){
    return '<div class="kpi"><span>' + k[0] + '</span><strong>' + k[1] + '</strong><small>' + k[2] + '</small></div>';
  }).join("") + '</div>';

  /* monthly average index bars */
  var months = {};
  rows.forEach(function(r){ var m = r.game_date_local.slice(0,7);
    (months[m] = months[m] || []).push(r.index); });
  var mkeys = Object.keys(months).sort();
  var mavgs = mkeys.map(function(m){ return months[m].reduce(function(a,b){return a+b;},0)/months[m].length; });
  var mmax = Math.max.apply(null, mavgs.concat([1]));
  var mmin = Math.min.apply(null, mavgs.concat([mmax]));
  var mbase = Math.max(0, Math.floor((mmin-6)/5)*5);
  h += '<div class="dash-grid"><div class="box"><h3>Density by month</h3>' +
    '<p class="muted">Average density index per game. Taller means a harder month. Bars start at '+mbase+', not zero, so month-to-month differences are visible.</p>' +
    '<div class="month-bars">' + mkeys.map(function(m){
      var avg = months[m].reduce(function(a,b){return a+b;},0)/months[m].length;
      return '<div class="month-bar"><div class="month-track"><div class="month-fill" style="height:' +
        Math.max(6,Math.round(100*(avg-mbase)/Math.max(1,mmax-mbase))) + '%"></div></div><span>' + fmt(avg) + '</span><small>' +
        monthName(parseDate(m + "-01")).slice(0,3) + '</small></div>';
    }).join("") + '</div></div>';

  /* rest profile mix */
  var profiles = ["3IN4-B2B","3IN4","B2B","1","2","3+"];
  var counts = profiles.map(function(p){ return rows.filter(function(r){return r.profile===p;}).length; });
  var cmax = Math.max.apply(null, counts.concat([1]));
  h += '<div class="box"><h3>Rest profile mix</h3>' +
    '<p class="muted">Games by rest pattern. B2B is a back-to-back, 3IN4 is three games in four days.</p>' +
    profiles.map(function(p,i){
      return '<div class="mix-row"><span>' + profileChip(p) + '</span>' +
        '<div class="mix-track"><div class="mix-fill" style="width:' + Math.round(100*counts[i]/cmax) + '%"></div></div>' +
        '<strong>' + counts[i] + '</strong></div>';
    }).join("") + '</div></div>';

  h += '<div class="dash-grid"><div class="box"><h3>Hardest games</h3>' +
    '<p class="muted">Highest density index. Click one to open the matchup.</p><ul class="hard-list">' +
    hardest.map(function(r){
      return '<li><button type="button" data-open-game="' + r.game_date_local + '">' +
        '<span>' + fmtDate(r.game_date_local) + ' · ' + (r.is_home ? "vs " : "at ") +
        esc(r.opponent_name || TEAM_NAME[r.opponent] || r.opponent) + '</span>' +
        '<strong>index ' + fmt(r.index) + '</strong></button></li>';
    }).join("") + '</ul></div>';

  h += '<div class="box"><h3>Next game</h3>' + (next
    ? '<p class="next-game">' + fmtDate(next.game_date_local) + ' · ' + (next.is_home ? "vs " : "at ") +
      esc(next.opponent_name || TEAM_NAME[next.opponent] || next.opponent) + '</p>' +
      '<p class="muted">Difficulty ' + fmt(next.difficulty) + ' (' + esc(next.difficultyBand || "") +
      '), density index ' + fmt(next.index) + ', rest ' +
      (next.restDays == null ? "—" : next.restDays + " day(s)") + ' vs opponent ' +
      (next.oppRestDays == null ? "—" : next.oppRestDays + " day(s)") + '.</p>' +
      '<div class="next-stats"><span>Opponent Elo<strong>' + fmt(next.oppEloBefore) + '</strong></span><span>Rest pattern<strong>' + esc(next.profile||"—") + '</strong></span><span>Travel in<strong>' + (next.travel_distance_km!=null?fmt(next.travel_distance_km)+" km":"—") + '</strong></span><span>Venue<strong>' + esc(next.venue_city||(next.is_home?"Home":"Away")) + '</strong></span></div>' +
      '<button type="button" class="btn" data-open-game="' + next.game_date_local + '">Open matchup</button>'
    : '<p class="muted">Season finished — no next game.</p>') + '</div></div>' +
    (nextSeven.length ? '<div class="box"><h3>Next seven games</h3><ul class="hard-list">' +
      nextSeven.map(function(r){ return '<li><button type="button" data-open-game="'+r.game_date_local+'"><span>'+fmtDate(r.game_date_local)+' · '+(r.is_home?"vs ":"at ")+esc(r.opponent_name||TEAM_NAME[r.opponent]||r.opponent)+' · '+esc(PROFILE_LABEL[r.profile]||r.profile)+'</span><strong>index '+fmt(r.index)+' · difficulty '+fmt(r.difficulty)+'</strong></button></li>'; }).join("") +
      '</ul></div>' : '');


  /* --- centrepiece: hero, league strip, timeline, calendar, insights --- */
  var color = TEAM_COLOR[state.team] || "#b3402a";
  var avgsAll = TEAMS.map(function(t){ var rr=teamRows(t[0]);
    return {tri:t[0], avg: rr.length? rr.reduce(function(a,r){return a+(r.index||0);},0)/rr.length : null}; })
    .filter(function(x){return x.avg!=null;}).sort(function(a,b){return a.avg-b.avg;});
  var ranked=avgsAll.slice().sort(function(a,b){return b.avg-a.avg;});
  var median=avgsAll.length?(avgsAll.length%2?avgsAll[(avgsAll.length-1)/2].avg:(avgsAll[avgsAll.length/2-1].avg+avgsAll[avgsAll.length/2].avg)/2):null;
  var lo=ranked[ranked.length-1].avg, hi=ranked[0].avg, span=Math.max(1,hi-lo);
  var strip='<div class="rank-bars" role="img" aria-label="All 30 teams ranked hardest to easiest schedule">'+
    ranked.map(function(x,i){ var sel=x.tri===state.team;
      var w=Math.round(8+92*(x.avg-lo)/span);
      return '<button type="button" class="rank-row'+(sel?' sel':'')+'" data-rank-team="'+x.tri+'" title="'+esc(TEAM_NAME[x.tri])+' · index '+fmt(x.avg,1)+' · '+(i+1)+' of 30 hardest — click to open">'+
       '<span class="rank-n">'+(i+1)+'</span><span class="rank-tri">'+x.tri+'</span>'+
       '<span class="rank-track"><span class="rank-fill" style="width:'+w+'%;background:'+(sel?color:'#9aa79e')+'"></span></span>'+
       '<strong>'+fmt(x.avg,1)+'</strong></button>'; }).join("")+'</div>'+
    '<p class="muted rank-note">Hardest at the top. Bars are stretched between the easiest ('+fmt(lo,1)+') and hardest ('+fmt(hi,1)+') team so small gaps are visible. League median '+fmt(median,1)+'. Click a team to open it.</p>';
  var maxI=Math.max.apply(null,rows.map(function(r){return r.index||0;}).concat([1]));
  var rollVals=rows.map(function(r){return r.movIndex>0?r.movIndex:null;});
  var pts=rows.map(function(r,i){ return rollVals[i]==null?null:(36+648*i/Math.max(1,rows.length-1)).toFixed(1)+","+(118-92*rollVals[i]/maxI).toFixed(1); }).filter(Boolean).join(" ");
  var singleDots=rows.map(function(r,i){ var cx=36+648*i/Math.max(1,rows.length-1), cy=118-92*(r.index||0)/maxI;
    return '<circle cx="'+cx.toFixed(1)+'" cy="'+cy.toFixed(1)+'" r="2" fill="'+color+'" opacity="0.25"><title>'+fmtDate(r.game_date_local)+' index '+fmt(r.index)+'</title></circle>'; }).join("");
  var todayMs=Date.now(), todayIdx=rows.findIndex(function(r){return r._ms>=todayMs;});
  var todayMark=todayIdx>=0?'<line x1="'+(36+648*todayIdx/Math.max(1,rows.length-1))+'" y1="18" x2="'+(36+648*todayIdx/Math.max(1,rows.length-1))+'" y2="118" stroke="#245a7a" stroke-dasharray="4 3"/><text x="'+(40+648*todayIdx/Math.max(1,rows.length-1))+'" y="16" class="svg-small">Today</text>':"";
  var monthSeen={}, monthLabs="", lastMonthX=-999; rows.forEach(function(r,i){ var m=r.game_date_local.slice(0,7);
    if(!monthSeen[m]){monthSeen[m]=1; var mx=36+648*i/Math.max(1,rows.length-1);
      if(mx-lastMonthX>=60){lastMonthX=mx;
        monthLabs+='<text x="'+mx.toFixed(1)+'" y="142" class="svg-small">'+monthName(r._ms).slice(0,3)+'</text>';}} });
  var timeline='<svg id="density-timeline" class="chart-svg" viewBox="0 0 720 150" role="img" aria-label="Density index across the season">'+
    '<line x1="36" y1="118" x2="684" y2="118" stroke="#cbbfa9"/>'+
    singleDots+'<polyline points="'+pts+'" fill="none" stroke="'+color+'" stroke-width="2.5"/>' + todayMark +
    rows.map(function(r,i){ if((r.index||0)<maxI*0.82) return "";
      var cx=36+648*i/Math.max(1,rows.length-1), cy=118-92*(r.index||0)/maxI;
      return '<circle cx="'+cx.toFixed(1)+'" cy="'+cy.toFixed(1)+'" r="6" fill="#b3402a" data-open-game="'+r.game_date_local+'" style="cursor:pointer"><title>Pinch point: '+esc(r.game_date_local)+' '+(r.is_home?"vs":"@")+' '+esc(r.opponent)+' · index '+fmt(r.index)+' — click to open matchup</title></circle>'; }).join("")+
    '<text x="36" y="142" class="svg-small">'+esc(rows[0].game_date_local)+'</text>'+
    monthLabs+'</svg>';
  var pinch=rows.filter(function(r){return r.restDiff!=null&&r.restDiff<=-2;});
  var hero='<div class="hero" style="--team:'+color+'"><img class="hero-logo" src="'+logoUrl(state.team)+'" alt="" onerror="this.style.visibility=\'hidden\'">'+
    '<div class="hero-main"><div class="hero-name">'+esc(TEAM_NAME[state.team])+'</div>'+
    '<div class="hero-headline" title="Average density index, 0 to 100. Higher is a harder schedule.">'+fmt(lr.avg,1)+'<small> density index · '+lr.rank+' of '+lr.of+' hardest</small></div>'+
    '<div class="hero-sub">'+seasonLabel(state.season)+' · '+sum.wins+'–'+sum.losses+' · Elo '+fmt(state.computed.elo[state.team])+' · league median '+fmt(median,1)+'</div>'+
    (next?'<button type="button" class="hero-next" data-open-game="'+next.game_date_local+'">Next: '+fmtDate(next.game_date_local)+' '+(next.is_home?"vs":"at")+' '+esc(next.opponent_name||TEAM_NAME[next.opponent])+' · difficulty '+fmt(next.difficulty)+' →</button>':"")+
    '</div><div class="hero-actions"><button type="button" class="btn" id="share-link">Copy link</button>'+
    '<button type="button" class="btn btn-ghost" id="export-chart">Export chart PNG</button></div></div>';
  var parts=h.split('<div class="dash-grid">');
  h = hero + sectionHead("At a glance","The pressure in four numbers","") + parts[0] +
    sectionHead("Season shape","Where the pressure sits","Density game by game, then by month and rest pattern.") +
    '<div class="box"><h3>Density across the season</h3><p class="muted">Seven-game rolling average, single games as faint dots. <span class="cal-legend"><i class="lg-high"></i>pinch point (top games by index) — click one to open that matchup</span></p>'+timeline+'</div>' +
    '<div class="dash-grid">' + parts[1] +
    sectionHead("Pressure points","Hardest games and what is next","") +
    '<div class="dash-grid">' + parts[2] +
    sectionHead("Calendar","The season by day","Click a game to open its matchup.") + calendarHtml() +
    '<details class="box rank-details"><summary>League schedule ranking — '+lr.rank+' of '+lr.of+' hardest</summary>' +
    '<p class="muted">Average density index for every team this season, hardest first. Higher means a harder schedule. '+esc(TEAM_NAME[state.team])+' is highlighted.</p>'+strip+'</details>';
  el.innerHTML = h;
  el.querySelectorAll("[data-cal-date]").forEach(function(b){b.addEventListener("click",function(){state.date=b.getAttribute("data-cal-date");renderGameCard();renderDailyGames();showView("matchup");});});
  el.querySelectorAll("[data-rank-team]").forEach(function(b){b.addEventListener("click",function(){state.team=b.getAttribute("data-rank-team");var sel=$("team-filter");if(sel)sel.value=state.team;syncURL();recompute();renderAll();});});
  var sh=$("share-link"); if(sh)sh.addEventListener("click",function(){syncURL(); if(navigator.clipboard)navigator.clipboard.writeText(location.href); toast("Link copied");});
  var ex=$("export-chart"); if(ex)ex.addEventListener("click",function(){exportSvgPng($("density-timeline"),state.team+"-density.png");});
  el.querySelectorAll("[data-open-game]").forEach(function(b){
    b.addEventListener("click", function(){
      state.date = b.getAttribute("data-open-game");
      renderGameCard(); renderDailyGames(); showView("matchup");
    });
  });
  el.querySelectorAll("[data-goto]").forEach(function(b){
    b.addEventListener("click", function(){ showView(b.getAttribute("data-goto")); });
  });
}
var VIEWS = ["overview","matchup","players","schedule","league","settings"];
function showView(name) {
  if (VIEWS.indexOf(name) < 0) name = "overview";
  state.view = name; state.tab = name; syncURL(true);
  VIEWS.forEach(function(v){ $("view-" + v).classList.toggle("hidden", v !== name); });
  document.querySelectorAll("#main-nav [data-view]").forEach(function(b){
    b.classList.toggle("active", b.getAttribute("data-view") === name);
  });
  if (window.innerWidth <= 1020) { $("sidebar").classList.remove("open"); $("sidebar").classList.add("closed"); }
  if (!state.computed) return;
  if (name === "players") renderPlayerLoad();
  if (name === "league") renderPlayerLoads();
  window.scrollTo(0, 0);
}

var GLOSSARY=[["Density index","Schedule hardness per game, 0 to 100. Higher is harder. Built from location, travel, time zones, rest and accumulated games."],
["Moving index","Rolling average of the density index over the last n games (7 by default)."],
["Back-to-back (B2B)","A game the day after the previous game, 0 rest days."],
["3-in-4 (3IN4)","Third game within a four-day span. 3IN4-B2B is both."],
["Rest difference","Your rest days minus the opponent's. Negative means they are fresher."],
["Elo","Team strength rating from prior results only. 1500 is average; home advantage added for the home team."],
["Form (last 10)","Wins and losses in the previous ten games."],
["Difficulty","Model-free game difficulty, base 50. Positive factors make it harder. Not a win probability."],
["Player load","Minutes combined with player rest, normalised 0 to 100 over loaded player-games."],
["Acute:chronic ratio","Last 7 days of minutes divided by the usual weekly minutes from the prior 28 days. 1.0 is a usual week. Factual only."],
["Availability","Players listed Out, Doubtful or Questionable on official injury reports in the window shown. No risk probability."],
["Travel distance","Venue to venue great-circle distance into the game, not actual flight routing."],
["Altitude","Venue elevation in metres. Denver is the only regular venue above 1,500 m."],
["Sleep opportunity","Earliest estimated sleep after tip-off plus 3.5 hours. An estimate, not measured sleep."]];
function renderGlossary(){
  var el=$("glossary"); if(!el)return;
  el.innerHTML='<summary>Glossary</summary><div class="controls-row"><div><label for="glossary-search">Search terms</label>'+
   '<input type="search" id="glossary-search" placeholder="e.g. rest, Elo, load"></div></div><dl class="glossary-list" id="glossary-list"></dl>';
  function draw(){ var q=($("glossary-search").value||"").toLowerCase();
    var rows=GLOSSARY.filter(function(g){return !q||(g[0]+" "+g[1]).toLowerCase().indexOf(q)>=0;});
    $("glossary-list").innerHTML=rows.length?rows.map(function(g){
      return "<dt>"+esc(g[0])+"</dt><dd>"+esc(g[1])+"</dd>";}).join("")
      :'<p class="empty-state">No term matches. Try a shorter search.</p>'; }
  $("glossary-search").addEventListener("input",draw); draw();
}
/* ---------- shell wiring ---------- */
function renderAll() {
  if (!state.computed) return;
  renderDailyGames(); renderWatchlist(); renderOverview();
  renderGameCard(); renderScheduleTable(); renderRolling(); renderOutcome(); renderVerdict();
  renderDensityCounts(); renderHeatmap(); renderFlightRoutes();
  /* Player views fetch logs; only refresh the visible one to avoid
     30 requests on every slider move. */
  if (state.view === "players") renderPlayerLoad();
  if (state.view === "league") renderPlayerLoads();
}
function init() {
  var seasonSel = $("season-filter");
  for (var y = latestSeason; y >= latestSeason - 4; y--) {
    var o = document.createElement("option");
    o.value = y; o.textContent = seasonLabel(y);
    seasonSel.appendChild(o);
  }
  seasonSel.value = state.season;
  seasonSel.addEventListener("change", function () {
    state.season = +seasonSel.value; state.date = null; plFilters = null;
    loadSeason();
  });
  var teamSel = $("team-filter");
  TEAMS.forEach(function (t) {
    var o = document.createElement("option");
    o.value = t[0]; o.textContent = t[1]; teamSel.appendChild(o);
  });
  teamSel.value = state.team;
  teamSel.addEventListener("change", function () {
    state.team = teamSel.value; state.player = null; syncURL();
    if (state.computed) { recompute(); renderAll(); }
  });
  document.querySelectorAll("#main-nav [data-view]").forEach(function (b) {
    b.addEventListener("click", function () { showView(b.getAttribute("data-view")); });
  });
  $("about-btn").addEventListener("click", function () { openModal(INFO.about); });
  $("controlbar-toggle").addEventListener("click", function () { showView("settings"); });
  $("sidebar-toggle").addEventListener("click", function () {
    $("sidebar").classList.toggle("open"); $("sidebar").classList.toggle("closed");
  });
  $("loader-retry").addEventListener("click", loadSeason);
  document.addEventListener("click",function(e){ var b=e.target.closest?e.target.closest("[data-cal-month]"):null;
    if(!b||b.disabled)return; var rows=teamRows(); var months=[];
    calendarWeeks(rows).forEach(function(w){var m=w[0].date.slice(0,7); if(months.indexOf(m)<0)months.push(m);});
    var i=months.indexOf(calMonth)+(+b.getAttribute("data-cal-month"));
    if(i>=0&&i<months.length){calMonth=months[i]; renderOverview(); renderRolling();} });
  window.addEventListener("popstate",function(){
    var q=new URLSearchParams(location.search);
    state.team=(q.get("team")||state.team).toUpperCase();
    state.season=+q.get("season")||state.season;
    state.date=q.get("date")||state.date; state.player=q.get("player")||state.player;
    var v=q.get("view")||"overview";
    loadSeason().then(function(){ showView(v); });
  });
  renderControlbar(); renderGlossary();
  showView(state.view || "overview");
  if (window.innerWidth <= 760) $("sidebar").classList.add("closed");
  loadSeason();
}
init();
})();
