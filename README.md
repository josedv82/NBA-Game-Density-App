# NBA Schedule Density

A static web app to explore how dense the NBA schedule gets: games in
short windows, rest, travel and time zones, for a team and its
opponents, season by season from 2018-19.

Live: https://josedv82.github.io/NBA-Game-Density-App/web/

The app in `web/` is the current version, and now the only app: plain
HTML, CSS and JavaScript, no build step and no framework. Verdict
first, opponent side-by-side comparison, players and injury reports,
season calendar heatmap, historical season compare, and a
browser-local watchlist that flags upcoming back-to-backs and 2+ day
rest deficits. Team, Next stretch lays out a chosen stretch of dates,
and the win-probability model shows as the Game screen's Win chance
card (next game and played games only) plus League, Model. Tired and
Fresh tags mark the nights when only one team played the day before,
League, Schedule luck adds those nights up for all 30 teams, and
Players, Just back lists regulars playing again after a short injury
absence. Red always means harder and blue always means easier; the
two teams in a game are black and tan, next to their logos. The
season chart is one bar per game in its density colour, the win
chance reasons are short plain words with the five longest arrows
first, and on a phone the League tables fit the screen and the Team
page opens with three cards, five closed.

See [`web/README.md`](web/README.md) for how each screen and number
works.

## What it shows

Four screens: Team (season and next stretch), Game (both teams side
by side, difficulty, who is out, win chance for the next game),
Players (availability, Just back and load, facts only) and League
(density, rest patterns, Schedule luck, travel, player loads and the
Model view). A Weights panel lets you
change what counts as a hard game; the density scores are simple
weighted indexes, not predictions. They are there to spot the hard
stretches, nothing more. The default weights follow nine seasons of
results; the original ones are kept as Classic.

## Data

Schedule, rest, scores, player game logs and the official injury reports come from
[airball](https://github.com/josedv82/airball) through
[airball_api](https://github.com/josedv82/airball_api), the same source
the rest of the suite uses. Win chance comes from the model repo's
published JSON files, updated seven times a day in season. This app
does not rebuild schedule logic itself. It opens from files that a
scheduled job saves next to it; see `web/README.md`.

Rest is whole calendar days off before the game. A back-to-back is 0.
The season opener has no previous game, so its rest is missing rather
than invented. Travel is venue to venue, a load proxy, not a flight
plan.

## Running it

Serve the `web/` folder with any static file server, or open
`web/index.html` in a browser:

```sh
cd web && python3 -m http.server
```

Tests, no dependencies:

```sh
cd web && node --test tests/*.test.js
```

The original R/Shiny version this app grew from, and the early Excel
prototypes, have been removed from the repo. They remain in the git
history.

## Part of the suite

- [airball](https://github.com/josedv82/airball) — the schedule engine
- [airball_api](https://github.com/josedv82/airball_api) — the API
- [NBA Schedule XGBoost Classifier](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier) — the win-chance model; its predictions now show in this app, and its old site forwards to League, Model
- [Schedule Density for Meta Ray-Ban Display](https://josedv82.github.io/nba_schedule_meta_display/) — the glasses version ([code](https://github.com/josedv82/nba_schedule_meta_display))

Jose Fernandez on X: [@the_hidden_game](https://x.com/the_hidden_game).

## Licence

MIT. See [LICENSE](LICENSE).
