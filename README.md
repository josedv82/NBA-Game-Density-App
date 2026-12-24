# NBA Game Density App

A Shiny app to explore how dense the NBA schedule gets: games in short
windows, rest, travel and time zones, for a team and its opponents over
the last five seasons.

Live: https://josedv82.github.io/NBA-Game-Density-App/web/

The web app in `web/` is the current version, and now the only app:
verdict first, opponent side-by-side comparison, players and injury
listings, season calendar heatmap, historical season compare, and a
browser-local watchlist that flags upcoming back-to-backs and 2+ day
rest deficits. The Road Trip Report lives inside it as Team, Next
stretch, and the win-probability model as the Game screen's Win chance
card (next game and played games only) plus League, Model. The old
Road Trip Report and prediction sites forward to those screens. The
Shiny app below is the original.

## What it shows

Pick a season and a team. The app gives you a game card for each game
(score, location, rest for both teams, density scores, travel map),
a full-season schedule table, a rolling density view, outcome splits
by density type, and a player load view. An all-teams tab counts each
density type (back-to-backs, 3-in-4, 4-in-6 and so on) per team.

The density scores are simple weighted indexes, not predictions. They
are there to spot the hard stretches, nothing more.

## Data

Schedule, rest and scores come from
[airball](https://github.com/josedv82/airball) through
[airball_api](https://github.com/josedv82/airball_api), the same source
the rest of the suite uses. This app no longer fetches or rebuilds
schedule logic itself. Set `AIRBALL_API_URL` to point at another host.

Shot charts, player game logs and headshots still come from nbastatR.
That package is no longer maintained, so those tabs are the fragile
part of the app. The schedule side does not depend on it.

Rest is whole calendar days off before the game. A back-to-back is 0.
The season opener has no previous game, so its rest is missing rather
than invented. Travel is venue to venue, a load proxy, not a flight
plan.

## Running it

You need R with shiny and the packages loaded at the top of `app.R`
and `data_load.R`. Then:

```r
shiny::runApp()
```

First load is slow. It pulls five seasons from the API, plus shot and
game-log data.

## Part of the suite

- [airball](https://github.com/josedv82/airball) — the schedule engine
- [airball_api](https://github.com/josedv82/airball_api) — the API
- [NBA Schedule XGBoost Classifier](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier) — the win-chance model; its predictions now show in this app, and its old site forwards to League, Model
- [Road Trip Report](https://github.com/josedv82/road-trip-report) — retired as a separate app; it forwards to Team, Next stretch in this app

Jose Fernandez on X: [@the_hidden_game](https://x.com/the_hidden_game).

## Licence

MIT. See [LICENSE](LICENSE).
