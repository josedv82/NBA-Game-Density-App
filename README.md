<h1><img src="images/banner.png" width="100%" alt="NBA Schedule Density: rest, travel, injuries and win chance for all 30 teams" /></h1>

This is a demo app to showcase how the data from [airball R package](https://github.com/josedv82/airball) and [airball-API](https://github.com/josedv82/airball_api) can be used for schedule analysis. Predictions and win chance shown throughout the app come from the predictive model work I've explained [here](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier). The app showcases various types of schedule, load, travel and injury analysis and dashboards at a team and player level. Please visit the links mentioned above for anything related to the data used in this project and its extraction.

**[Open the app](https://josedv82.github.io/NBA-Game-Density-App/web/)**. It
works on a phone too.

<p><a href="https://josedv82.github.io/NBA-Game-Density-App/web/"><img src="images/demo.gif" width="100%" alt="A tour of the app: Denver's next games, the next two weeks and the route, the game against New York, the win chance dropping from 56 to 35 percent without Nikola Jokić, and all 30 teams ranked" /></a></p>

The big number is density: how tight the schedule is that night, from 0 to 100.
Red is harder, blue is easier.

## Team

The whole season, one bar per game.

<p><img src="images/season.png" width="880" alt="Denver's season as bars, with the hardest seven games marked at the end of March" /></p>

Or the next two weeks, day by day, with the hard spots and the route.

<p><img src="images/next-stretch.PNG" width="880" alt="Denver's next 14 days, the pinch points and a map of the route" /></p>

## Game

Who has the tougher night?

<p><img src="images/game.png" width="720" alt="Golden State and Denver side by side: travel, rest, sleep, games in seven days and strength" /></p>

Who is likely to win, and what are the biggest factors?

<p><img src="images/win-chance.PNG" width="720" alt="Win chance: Denver 57 percent, with arrows for what helps each team" /></p>

How did the model get there? Step by step, in plain words.

<p><img src="images/step-by-step.PNG" width="720" alt="Step by step: a line from two equal teams to Denver's 57 percent, with a short explanation of the game under it" /></p>

What if a player plays less, or not at all?

<p><img src="images/what-if.PNG" width="720" alt="What if: without Nikola Jokić Denver go from 57 to 36 percent, likely 18 to 23 points less" /></p>

## Players

Who is out, who is just back, who is playing more than usual, and each player's
injury history.

<p><img src="images/players.PNG" width="880" alt="Denver's players and Nikola Jokić's minutes game by game: 135 in the last seven days against 99 in a usual week" /></p>

Every time a player was out injured, and where.

<p><img src="images/injuries.PNG" width="720" alt="Stephen Curry's injury history: 20 times out and 87 games missed in five seasons, as a timeline and on a map of the body" /></p>

## League

Every team's season in one strip.

<p><img src="images/league.png" width="880" alt="Teams ranked by density, with a coloured strip for each season" /></p>

Who gets the lucky nights? A team is tired if it played the day before.

<p><img src="images/schedule-luck.png" width="880" alt="Nights as the only tired team and as the only fresh team, for each team" /></p>

The players with the most minutes in the last seven days.

<p><img src="images/player-loads.png" width="880" alt="Players ranked by minutes in the last seven days, with a bar for each night" /></p>

## On a phone

<p><img src="images/phone.PNG" width="880" alt="Four phone screens: team, game, next stretch and player loads" /></p>

## Run it

Plain HTML, CSS and JavaScript. Nothing to install.

```sh
git clone https://github.com/josedv82/NBA-Game-Density-App
cd NBA-Game-Density-App
node tools/build-data.mjs        # today's data
cd web && python3 -m http.server # open http://localhost:8000
```

```sh
node --test web/tests/*.test.js  # the tests, from the main folder
```

A job on GitHub gets new data and publishes the site through the day in
season, including the morning after games finish. Final scores the data
server has not caught up with yet are filled in from ESPN's scoreboard
when the data is built, so a result does not wait for the server's next
rebuild.

How each number is worked out is in [`web/README.md`](web/README.md).

## Where the data comes from

- Schedule, travel, box scores and the NBA's injury report:
  [airball](https://github.com/josedv82/airball), through
  [airball_api](https://github.com/josedv82/airball_api)
- Win chance: [NBA Schedule XGBoost Classifier](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier)

Travel is a straight line from arena to arena. Density says how tight the
schedule is. It doesn't predict results or injuries.

There is also a [version for the Meta Ray-Ban Display glasses](https://github.com/josedv82/nba_schedule_meta_display).

Logos and photos belong to the NBA and its teams. The code is MIT, see
[LICENSE](LICENSE).
