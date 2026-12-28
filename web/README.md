# NBA Schedule Density

A static web app that looks at how dense each team's schedule is: rest
days, back-to-backs, three games in four days, travel, time-zone changes,
and how those stack up against the opponent.

Open `index.html` in a browser, or serve the folder with any static file
server. There is no build step and no library to install. The two fonts
(Source Serif 4 for headings, Inter for text) are hosted in this folder,
embedded in `fonts.css`, so the page makes no font requests to anyone else.

## The four screens

- **Team**: how hard the schedule is and when it is worst: the next game,
  the next seven, season totals against the league, and the season as a
  bar chart with one bar per game, a calendar or a table. Densest nights, rest and results, and
  a comparison with last season sit underneath. A Season / Next stretch
  switch under the title swaps the screen for any 3 to 31 days: day by
  day, the same dates against the other 29 teams, pinch points, the route,
  and the same length before and after. A Next road trip button finds the
  next trip by itself, and 14 days print on one A4 page. Tired against
  fresh lists the nights when only one of the two teams is on a
  back-to-back, and the game tiles and day cards carry the same mark.
- **Game**: who has the tougher night and why: both teams' density,
  travel, rest and strength side by side, the reasons for the difficulty
  score, a map of how each team got there, who is out, and the box score
  once the game has been played. The game picker is one line that opens
  over the page, with Coming up and Played as separate tabs, and the
  comparison includes the earliest each team can be asleep. A Win
  chance card sits under the comparison for each team's next game and
  for games already played (never a later game): both teams' chances
  adding to 100, and SHAP arrows in plain words, highest first, showing what
  pushed the model each way. The five longest show, a button brings in the
  other seven, and selecting an arrow gives the name and number in the model.
  The arrows are the first of three tabs, Biggest factors. Step by step is
  the route of the model to its win chance: a line that starts from two equal
  teams, answers four big questions (strength, players, margin,
  back-to-back) and then corrects itself in 250 small steps, added up by
  topic. It opens with the whole game in a few sentences, and every stop says
  what the model saw and what that did to the chance. Play walks through it,
  a tap or a drag on the line goes to any stop. Two windows go deeper: why
  the model repeats a question, and all the corrections of the game. What if changes the minutes of the players, or sits them out, and
  gives the new win chance with a likely range. Each player has a score there
  from 40 to 99, drawn as a ring.
  On nights when only one team is tired, one line says what that is worth
  between two teams like these. Under 700 px the win chance and who is out
  come before the comparison. The tip-off is shown in the arena's time and
  in the reader's own.
- **Players**: who is available and who is carrying more than usual:
  players out on the newest official report and since when, minutes (or
  load) game by game, his last seven days next to a usual week, and the
  whole roster as a heatmap. Just back lists regulars who
  are playing again after a short injury absence. The panel of a
  player has his injury history in one line. Opened, it shows five seasons:
  a timeline of his absences, a map of the body and a list. Facts only, no
  risk score and no prediction about who will miss a game.
- **League**: where a team stands against everyone else: schedule
  density with a strip for every team, rest patterns, Schedule luck (who
  is the only tired or the only fresh team, and how often), travel with a map,
  player loads across all 30 teams, ranked by minutes in the last seven
  days, night by night and next to a usual week, and a Model view: how often the win chance is
  right over seven seasons, whether 65% really means 65%, what the model
  learns from, and a plain-terms card saying what type of model it is, what
  it predicts and what goes into it.

The **Weights** button opens a panel over any screen. It shows what a hard
game looks like under the current weights, four presets (Default, Classic,
Travel-heavy, Rest-heavy), four quick sliders, the rolling-average length,
and every one of the 25 settings if you want to fine-tune them. A
**How density works** (More, the footer, the (i) next to Density, and the
Weights panel) takes the game on screen apart into rest, venue and trip,
shows what a score means and the results behind the default weights.
`?help=density` in the address opens it.

**Glossary** explains the terms in plain words.

Links are shareable: screen, team, season, tab, date, player, weights and
more travel in the address, and the browser's Back and Forward buttons
work. Links from the older six-view version still open the matching
screen.

## Colours and phone layout

Red always means harder and blue always means easier, on every screen. Teams
never get those colours: the chosen team is black, the other one tan, next to
their logos, and on the map the other team's line is dashed. In the comparison
on Game a red number has it harder and a black number is the stronger team.
Differences up to `COMPARE_LEVEL` (150 km, 30 minutes of sleep, one game in 14
days, 2 points of 7-game density, 25 Elo, one win in ten, .050 of win rate) are
not marked.

Under 700 px the Team screen opens with the next game, the next seven games and
Tired against fresh. The other cards are one line until they are tapped
(`foldHtml`). Tables that do not fit fade at the right edge and say "Swipe the
table for more" (`markSwipe`).

## How the numbers work

**Density.** Each game is labelled from the team's own game dates:
back-to-back when the team played the day before, 3 in 4 when it is the
third game within a four-day span, both when both apply, and otherwise
the rest days before the game. A season opener counts as three or more
rest days. Six factors are added together for every team-game: where the
game is played, the density label, days since the last game, whether the
team travelled, time zones crossed, and direction of travel. Each factor
takes its weight from the Weights panel.

The NBA Cup final is left out of the 82-game totals, rankings, Elo and
form, but it is a real game, so rest, travel and density count it: the
game after the final gets one rest day after the final's city, not four
rest days after the game before it. It is labelled Cup final wherever it
appears. Earlier Cup games count as regular-season games and are
labelled Cup game when the data flags them. Season travel keeps the
kilometres into the final, because that trip really happened. Play-in
games are treated the same way: labelled Play-in, left out of the
82-game totals, rankings, Elo and form, but counted for rest, travel
and density, so a team that came through the play-in does not look
rested before its playoff opener.

The totals are rescaled from 0 to 100 across all team-games in the season
under whichever weights are in force, so changing the weights rescales
every game and figures are not comparable across settings. The seven-game
density is a plain rolling average of the last seven games (the length
can be changed in the Weights panel); before a full window exists there
is no line, rather than a line at zero.

**Where the weights come from.** The default since 25 December 2026 starts
from the original weights (kept as Classic) and moves them as far as nine
seasons of results support: 9,754 regular-season games from 2018-19 to
December 2026, allowing for home court and for how strong both teams were
that season. A back-to-back that is also a third game in four days cost
about 2.7 points, another back-to-back about 2, a trip one time zone east
about 0.9. Distance alone and trips west showed no clear cost, so they keep
a small weight only. Home or away was left as it was: most of it is home
court, not schedule. The weights were then rounded to the slider's steps.
Density explains results better than before in every one of the nine
seasons. It is still a simple index of the schedule, not a prediction and
not an injury risk.

A typical game is about 38 and about one in fourteen reaches 80. "Against
last season" scores both seasons on this season's scale. Links with custom
weights made before that date still open with the numbers they had.

**Tired and fresh.** A team is tired when it played the day before, and
fresh when it did not. Only games with one tired and one fresh team
count: about one in four. A tired team lost about 2.7 points on a
back-to-back that was also a third game in four days, and 2.0 on any
other (`EVIDENCE`). Schedule luck adds these up: plus for each night as
the only fresh team, minus for each night as the only tired one. The
Cup final and play-in games stay out. About 30 points over a season is
one win, so it is small. The Tired and Fresh tags are buttons: they open
the explanation, starting with the game they belong to: the points, what
a tired team does worse (`TIRED_BOX`), and the home team's chance by how
good both teams are and who is tired (`TIRED_FIT`, `chanceBy`). Those
numbers come from 9,718 regular-season games, October 2018 to 23 December
2026. Between even teams a tired night is worth about seven points of win
chance, less when one team is much better.

**Who is out.** For every game the app takes the last version of the NBA's
official injury report before tip-off, from `/v1/injuries` of airball_api.
That is the version that says who really played: of 57,195 players listed
Out since December 2018, two played that night. A player who is out for
months is on every list, and one who was questionable in the morning and
played at night is on none. `reportFor` picks the list of a game. When a
team has not sent its report yet the list is unknown, not empty: the app
shows the one of its last game and says so. Players with the G League team
are only counted. From the day before a game the app also asks the server
for a newer version, at most every ten minutes (`refreshReports`).

**Just back.** A regular (15 minutes a game or more, at least five
games) who was listed Out with an injury, missed one or more games, was
back within seven days, was last seen before the absence in the last 28
days, and played in one of his team's last two games. Illness, rest and
injury management do not count. `tools/build-data.mjs` works it out for
all teams and saves `data/back.json`, together with the players who
changed teams (`movedTo`). In nine seasons, players like this got a new
injury of more than a week in about 3 of every 100 games, others in
1.5. That is a rate for the league, not a prediction for a player.

**Difficulty.** A game's difficulty starts at 50 and adds or subtracts
for rest, travel, altitude, home court, opponent strength and recent
form. With who is out counted, each player on that game's injury report
moves it a little further: Out and Doubtful count as a whole player,
Questionable as half of one, Probable as none (`OUT_WEIGHT`).

**Win chance.** A separate XGBoost model, published by the
[NBA Schedule XGBoost Classifier](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier)
repo as small JSON files this page reads; the League Model view shows
its track record. It is shown only for each team's next game and for
games already played, because form, strength and injuries change after
every game. It uses the players listed Out, and the card says which report
that was; once a game starts its prediction is frozen.
The model has two parts: a first estimate from four things (team strength,
the players available, scoring margins, back-to-backs), then 250 small trees
that correct it.
**Step by step** walks one game through the model in the browser (`walkSteps`).
`steps-<season>.json` from the same repo holds the 250 trees and for each game
its 46 inputs and the four big questions. It is loaded only when someone opens
the tab, and `?win=steps` in the address opens it. `moveWords` has the words of
the big questions, `stepWords` turns a limit in a tree into a question. The
model asks the same things again and again, a little each time.
`stepCorrections` adds the steps up by the topic of their first question
(`STEP_TOPICS`, the same seven topics as in `generate_predictions.py`), biggest
first: three get a stop of their own (`FIXES`) and the rest share the last one.
It only changes the order of the small steps, so the end stays the same. Of the
questions of a topic it shows the closest limits, three at most (`mainAsked`).
`winStory` writes the few sentences that open the tab. If the steps do not end
at the win chance on the card, they are not shown.
**What if** works the win chance out again in the browser (`whatIfChance`), so
nothing is sent anywhere. `players-<season>.json` has the players of each
team's next game: score, likely range, usual minutes and value. When a player
plays less, the others share his minutes, and a team with too few players
fills up with bench players (`lineupStrength`, the same sum as in `players.py`
in the model repo). His lost minutes also go into the 250 trees
(`whatIfValues`). The likely range is the same sum with 40 other samples of
past games, from the 10th to the 90th percentile. With nothing changed it is
always the win chance on the card. `?win=whatif` opens it. It is there only
before a game starts.
Difficulty stays on every game, because it covers them all; win chance
replaces it only on the Team screen's dark next-game card. One naming
trap: the model's Elo carries over from last season, while the Elo in
the Game comparison restarts at 1500 every season, so the arrows say
"Home Elo (model)" / "Away Elo (model)" and the numbers differ,
typically by about 80 points. Both are right.

**Info windows.** The i buttons open `openHelp(term)`. `HELP` has one function
for each term, which returns the text and the pictures. They use the game or
player on the screen when there is one.

**Player load.** For each player-game, minutes are multiplied by a rest
factor based on the player's own rest days before the game, not the
team's (5 for no rest day, 4 for one, 3.5 for two, 2 for three, 1.5 for
four, 1 for five or more), divided by 240 and multiplied by 100, capped
at 100. So 36 minutes on a back-to-back scores 75, and 100 always means
48 minutes on no rest.

**Injury history.** Short injuries (a week or less) in the last four weeks,
and long ones this season and last, from the official report
(`injuryAbsences`, `injuryHistory`). Starting a season injured counts too.
Illness and rest do not count, injury management or recovery only when it lasts
more than a week. The info window has what this means across the league: with
none of these injuries 11 players in 100 had a long injury in their next ten
games, with one or two 17, with three or more 25 (`INJURY_RATES`, 129,648
player-games since 2019-20, at most two of each kind counted). The order was
the same in all seven full seasons. It says little about one player: 65% of the
long injuries happened to players with fewer than three. So the app shows the
facts and puts no risk on a player.
**The opened card** (`drawHistory`) reads `absences.json`, one row for each time
a player was out, for the five seasons of the season menu. `bodyPart` finds the
part of the body and the side in the words of the report. Without a side the
absence counts for both, and a reason that names no part is in the timeline and
the list but not on the body. The colour of a part is the games missed, the
number is how many times he was out with it. A player who comes back and goes out
again has two absences, so the card says "times out injured". When the words of
the report change, the ones used most often count. The body is drawn from the
MakeHuman base mesh, which is in the public domain (CC0).

**Usual week.** The minutes of the four weeks before the last seven days,
divided by four. The last seven days end at the team's last game, so a
player who is out shows no minutes. It is exposure, not risk.

## Data

Schedule, player game logs and injury reports come from
[airball_api](https://airball-api.onrender.com). Win chance comes from
the model repo's published files (`win-chance-<season>.json`,
`steps-<season>.json`, `players-<season>.json` and `model-card.json`), updated seven times a day in season; if that file
fails to load, the rest of the page still works.

The app opens from files saved next to it in `web/data/`, not from the
server, which sleeps when nobody uses it. `.github/workflows/publish.yml`
runs `tools/build-data.mjs` six times a day in season and publishes the
result with GitHub Pages (Settings, Pages, Source must be "GitHub
Actions"). The files hold the server's own answers: five seasons of
schedule, this season's player games and this season's injury reports, and what
the script works out from them: who is just back (`back.json`) and each player's
injury history (`injury-history.json`) and absences (`absences.json`). For the
last two it asks once for the games and reports of the four seasons before this
one and keeps what it needs (`past-absences.json`).
They are not stored in the repo. The server is still asked for anything
that is not saved: past seasons' player games and injury reports. If
the saved schedule is over 14 hours old, the app also asks the server
quietly and redraws when it knows more results. If a request fails, the
error shows with a Try again button. There is no built-in sample data.

For real numbers on your own computer, run this once from the repo root:

```
node tools/build-data.mjs
```

Team logos and player pictures come from the NBA's image servers, with
letters in their place if an image does not load. A missing venue city
is shown as the venue name or a neutral-site label, never as "None",
and travel that is not listed is shown as not listed, not as zero.

## Tests

```
node --test tests/*.test.js
```

The tests cover the density labels, the density and difficulty sums, the
rolling average, player load, the injury reports (who is out, for how
long, a list that has not been sent yet, a newer version), the Cup final staying in rest and density but out of the totals,
the Next stretch sums, pinch points, earliest sleep, next road trip and
game picker groups, win chance showing for the next game only and the
model-Elo arrow labels, the steps and their questions, What if and its
minutes, the injury history and the body map, the verdict sentences on
each screen, the Weights examples, old-link handling, and Denver's
2026-27 figures against a frozen copy of the schedule from 24 December
2026 (`tests/fixture-2026-12-24.json`). Those figures use the Classic
weights; `tests/weights.test.js` covers the default.

## The rest of the suite

- [airball](https://github.com/josedv82/airball): the R package behind
  the schedule data.
- [airball_api](https://github.com/josedv82/airball_api): the API this
  page reads from.
- [NBA Schedule XGBoost Classifier](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier):
  the win-chance model behind the Game card and League Model view.
- [Schedule Density for Meta Ray-Ban Display](https://josedv82.github.io/nba_schedule_meta_display/):
  the glasses version ([code](https://github.com/josedv82/nba_schedule_meta_display)).
- [NBA Schedule Density](https://github.com/josedv82/NBA-Game-Density-App):
  this repo. Next stretch is the stretch view, and League, Model
  is the predictions' home.
