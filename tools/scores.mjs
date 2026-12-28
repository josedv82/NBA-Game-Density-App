/* Final scores from ESPN's scoreboard, used only to fill blanks the
   season cache has not caught up with yet. The cache stays the record:
   a score already present is never overwritten, and a game is only
   filled when ESPN says it is final and both teams match our row. */

/* ESPN writes six teams differently from the schedule. */
const ESPN_TEAM = { GS: "GSW", NO: "NOP", NY: "NYK", SA: "SAS", UTAH: "UTA", WSH: "WAS" };
const team = (abbr) => ESPN_TEAM[abbr] || abbr;

/* One scoreboard answer -> Map of ESPN game id to the final score. */
export function espnFinals(payload) {
  const finals = new Map();
  for (const ev of (payload && payload.events) || []) {
    const comp = (ev.competitions || [])[0];
    const status = ev.status && ev.status.type;
    if (!comp || !status || !(status.completed || status.name === "STATUS_FINAL")) continue;
    const home = (comp.competitors || []).find((c) => c.homeAway === "home");
    const away = (comp.competitors || []).find((c) => c.homeAway === "away");
    if (!home || !away) continue;
    const homeScore = Number(home.score), awayScore = Number(away.score);
    if (!Number.isFinite(homeScore) || !Number.isFinite(awayScore)) continue;
    finals.set(String(ev.id), {
      home: team(home.team && home.team.abbreviation),
      away: team(away.team && away.team.abbreviation),
      homeScore, awayScore,
    });
  }
  return finals;
}

/* Fill score_for / score_against / margin / result on schedule rows that
   have no score yet. Rows are one per team, so a game fills twice.
   Returns how many rows were filled. */
export function applyScores(games, finals) {
  let filled = 0;
  for (const g of games || []) {
    if (g.score_for != null || g.score_against != null) continue;
    const f = finals.get(String(g.game_id_espn || g.game_id));
    if (!f) continue;
    const teams = [g.team, g.opponent].sort().join("|");
    if (teams !== [f.home, f.away].sort().join("|")) continue;
    const mine = g.team === f.home ? f.homeScore : f.awayScore;
    const theirs = g.team === f.home ? f.awayScore : f.homeScore;
    g.score_for = mine;
    g.score_against = theirs;
    g.margin = mine - theirs;
    g.result = mine > theirs ? "W" : "L";
    filled++;
  }
  return filled;
}

/* The local dates worth asking ESPN about: games that have tipped off in
   the last four days and still have no score. Older blanks are the
   cache's job (a postponement, say), not the overlay's. */
export function pendingDates(games, now) {
  const dates = new Set();
  for (const g of games || []) {
    if (g.score_for != null || !g.tipoff_utc || !g.game_date_local) continue;
    const tip = new Date(g.tipoff_utc);
    if (tip <= now && now - tip <= 4 * 864e5) dates.add(g.game_date_local.replaceAll("-", ""));
  }
  return [...dates].sort();
}
