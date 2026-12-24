# NBA Schedule Density

A static web app to explore how dense the NBA schedule gets: games in
short windows, rest, travel and time zones, for a team and its
opponents, season by season from 2018-19.

Live: https://josedv82.github.io/NBA-Game-Density-App/web/

The app in `web/` is the current version, and now the only app: plain
HTML, CSS and JavaScript, no build step and no framework. Verdict
first, opponent side-by-side comparison, players and injury listings,
season calendar heatmap, historical season compare, and a
browser-local watchlist that flags upcoming back-to-backs and 2+ day
rest deficits. The Road Trip Report lives inside it as Team, Next
stretch, and the win-probability model as the Game screen's Win chance
card (next game and played games only) plus League, Model. The old
Road Trip Report and prediction sites forward to those screens.

See [`web/README.md`](web/README.md) for how each screen and number
works.

## What it shows

Four screens: Team (season and next stretch), Game (both teams side
by side, difficulty, who is out, win chance for the next game),
Players (availability and load, facts only) and League (density, rest,
travel, player loads and the Model view). A Weights panel lets you
change what counts as a hard game; the density scores are simple
weighted indexes, not predictions. They are there to spot the hard
stretches, nothing more.

## Data

Schedule, rest, scores, player game logs and injury listings come from
[airball](https://github.com/josedv82/airball) through
[airball_api](https://github.com/josedv82/airball_api), the same source
the rest of the suite uses. Win chance comes from the model repo's
published JSON files, updated three times a day in season. This app
does not rebuild schedule logic itself.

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

The R files in the repo root are the original version this app grew
from. They are kept for history, are not the live app, and are not
maintained.

## Part of the suite

- [airball](https://github.com/josedv82/airball) — the schedule engine
- [airball_api](https://github.com/josedv82/airball_api) — the API
- [NBA Schedule XGBoost Classifier](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier) — the win-chance model; its predictions now show in this app, and its old site forwards to League, Model
- [Road Trip Report](https://github.com/josedv82/road-trip-report) — retired as a separate app; it forwards to Team, Next stretch in this app

Jose Fernandez on X: [@the_hidden_game](https://x.com/the_hidden_game).

## Licence

MIT. See [LICENSE](LICENSE).
