# NBA Schedule Density

A static web version of the NBA Game Density app. It looks at how dense each
team's schedule is: rest days, back-to-backs, three games in four days,
travel, time-zone changes, and how those stack up against the opponent.

Open `index.html` in a browser, or serve the folder with any static file
server. There is no build step and no library to install.

## What is in it

- **Team by Team** — Game Card for one game, the full Schedule Table,
  Rolling Density over a moving window, Outcome counts by density profile,
  and Player Load for the roster and for individual players.
- **All Teams** — Density Counts per team, a rolling-density Heatmap,
  Flight Routes for every team, and a Player Loads summary table you can
  filter by team, month and week.
- **Research / Media Articles** — currently empty. The original articles
  spreadsheet (`articles.xlsx`) is not available to this version, so the
  page says so instead of showing a made-up list.
- The cogs button (top right) opens the factor sliders. Every weight in
  the Game Index can be changed, and the rolling window can be set from
  1 to 31 games (7 by default). Tables can be searched and sorted by
  clicking a column heading.

## How the numbers work

**Density profile.** Each game is labelled from the team's own game dates:
`B2B` when the team played the day before (0 rest days), `3IN4` when it is
the team's third game within a four-day span, `3IN4-B2B` when both apply,
and otherwise `1`, `2` or `3+` for the rest days before the game. A season
opener counts as `3+`.

**Game Index.** Six factors are added together for every team-game: game
location, density profile, days since the last game, whether the team
travelled, time zones crossed, and direction of travel. Each factor takes
its weight from the sliders. The totals are then rescaled from 0 to 100
across all team-games in the selected season, so the index is relative to
that season and those weights — changing a slider rescales every game.
The Moving Index is a plain rolling average of the last *n* games; the
first games of a season, before a full window exists, show 0.

**Player Load.** For each player-game, minutes are multiplied by a rest
factor (5 for 0 rest days, down to 1 for 5 or more), then rescaled 0 to
100. The page states the set of games the rescaling covers; opening
Player Loads under All Teams loads every team, which makes it the full
season.

## Data

Schedule and player game logs come from
[airball_api](https://airball-api.onrender.com) (`/v1/schedule` and
`/v1/players/game-logs`). The API can take a while to wake up after being
idle, so the page shows a loader while it waits, and shows the error if a
request fails. There is no built-in sample data.

Two parts of the original app are not wired up yet, and the page says so
where they would appear: shot charts (there is no shot-chart endpoint
yet) and exact video-highlight links (the video button links to a search
for the game's highlights instead).

## Tests

```
node --test tests/*.test.js
```

The tests cover the density profile, the Game Index factors, the moving
average, and Player Load.

## The rest of the suite

- [airball](https://github.com/josedv82/airball) — the R package behind
  the schedule data.
- [airball_api](https://github.com/josedv82/airball_api) — the API this
  page reads from.
- [Road Trip Report](https://josedv82.github.io/road-trip-report/) — a
  game-by-game look at one team's trip.
- [NBA Game Density App](https://github.com/josedv82/NBA-Game-Density-App)
  — the original Shiny app this page follows.
