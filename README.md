<h1><a href="https://josedv82.github.io/NBA-Game-Density-App/web/"><img src="images/intro.gif" width="100%" alt="NBA Schedule Density: rest, travel, injuries and win chance for all 30 teams" /></a></h1>

This is a demo app to showcase how the data from [airball R package](https://github.com/josedv82/airball) and [airball-API](https://github.com/josedv82/airball_api) can be used for schedule analysis. Predictions and win chance shown throughout the app come from the predictive model work I've explained [here](https://github.com/josedv82/NBA_Schedule_XGBoost_Classifier). The app showcases various types of schedule, load, travel and injury analysis and dashboards at a team and player level. Please visit the links mentioned above for anything related to the data used in this project and its extraction.

<p align="center">
<b><a href="https://josedv82.github.io/NBA-Game-Density-App/web/">Open the app</a></b> &nbsp;·&nbsp;
<a href="web/README.md">How each number is worked out</a> &nbsp;·&nbsp;
<a href="#run-it">Run it</a> &nbsp;·&nbsp;
<a href="#where-the-data-comes-from">Where the data comes from</a>
</p>

> **The big number is density:** how tight the schedule is that night, from 0 to 100.
> Red is harder, blue is easier.

## Team

The whole season, one bar per game. Then the next two weeks, day by day, with
the hard spots and the route.

<p align="center">
<a href="images/readme/season.png"><img src="images/readme/season.png" width="99%" alt="Denver's season as bars, one per game, with the hardest seven games marked at the end of the season" /></a>
</p>

<p align="center">
<a href="images/readme/days.png"><img src="images/readme/days.png" width="49%" alt="Denver's next 14 days, each game coloured by density" /></a>
<a href="images/readme/route.png"><img src="images/readme/route.png" width="49%" alt="A map of Denver's route from 2 to 15 January, with the distance of each trip" /></a>
</p>

## Game

Who has the tougher night, who is likely to win, and how the model got there,
step by step. Then change a player's minutes and see what happens.

<p align="center">
<a href="images/readme/compare.png"><img src="images/readme/compare.png" width="49%" alt="Denver and New York side by side: travel, rest, games in seven days and strength" /></a>
<a href="images/readme/win.png"><img src="images/readme/win.png" width="49%" alt="Win chance: Denver 56 percent, with arrows for what helps each team" /></a>
</p>

<p align="center">
<a href="images/readme/steps.png"><img src="images/readme/steps.png" width="49%" alt="Step by step: a line from two equal teams to Denver's 56 percent" /></a>
<a href="images/readme/whatif.png"><img src="images/readme/whatif.png" width="49%" alt="What if: without Nikola Jokić Denver go from 56 to 35 percent" /></a>
</p>

## Players

Who is playing more than usual, who is out, who is just back, and every time a
player was out injured.

<p align="center">
<a href="images/readme/minutes.png"><img src="images/readme/minutes.png" width="49%" alt="Jamal Murray's minutes game by game: 148 in the last seven days against 93 in a usual week" /></a>
<a href="images/readme/hurt.png"><img src="images/readme/hurt.png" width="49%" alt="A player's injury history: five seasons as a timeline and on a map of the body" /></a>
</p>

## League

Every team's season in one strip. Who gets the lucky nights: a team is tired if
it played the day before. And the players with the most minutes in the last
seven days.

<p align="center">
<a href="images/readme/strips.png"><img src="images/readme/strips.png" width="99%" alt="Teams ranked by density, with a coloured strip for each season" /></a>
</p>

<p align="center">
<a href="images/readme/luck.png"><img src="images/readme/luck.png" width="49%" alt="Nights as the only tired team and as the only fresh team, for each team" /></a>
<a href="images/readme/loads.png"><img src="images/readme/loads.png" width="49%" alt="Players ranked by minutes in the last seven days, with a bar for each night" /></a>
</p>

## On a phone

<p align="center">
<a href="images/readme/phone.png"><img src="images/readme/phone.png" width="99%" alt="Three phone screens: the next seven games, a game and the league" /></a>
</p>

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
