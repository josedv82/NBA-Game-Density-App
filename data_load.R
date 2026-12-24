
################################################################################

#NBA Game Density APP
#Jose Fernandez
#March-June 2020 (Updated March 2022)

#Data Loading File. 
#Cleans and tidy raw datasets and converts to feather objects for lighter weight

################################################################################
Sys.setenv("VROOM_CONNECTION_SIZE" = 131072 * 2)

#loading required libraries####

library(tidyverse)
library(readxl)
library(RcppRoll)
library(nbastatR)
library(maps)
library(httr)
library(jsonlite)

#################################################################################

#loading data from NBA stats API (schedule and scores)####

current_date <- Sys.Date()
current_year <- lubridate::year(current_date)
current_end_year <- if (lubridate::month(current_date) >= 10) current_year + 1 else current_year
season_years <- seq(current_end_year - 4, current_end_year)
season_labels <- sprintf("%d-%02d", season_years - 1, season_years %% 100)

# Schedule, rest and scores come from airball (via airball_api), the
# single source for the suite. This app no longer fetches or rebuilds
# schedule logic itself. Override the host with AIRBALL_API_URL.
airball_api <- Sys.getenv("AIRBALL_API_URL",
                          "https://airball-api.onrender.com")

fetch_airball_features <- function(start_season, end_season) {
  url <- sprintf("%s/nba_travel?start_season=%d&end_season=%d",
                 airball_api, start_season, end_season)
  response <- httr::GET(url, httr::timeout(180))
  httr::stop_for_status(response)
  payload <- httr::content(response, as = "text", encoding = "UTF-8")
  tibble::as_tibble(jsonlite::fromJSON(payload, simplifyVector = TRUE))
}

features <- fetch_airball_features(min(season_years) - 1,
                                   max(season_years) - 1)

# Legacy city labels the app's zone/map code expects.
legacy_city <- function(city, team) {
  dplyr::case_when(
    team == "Brooklyn Nets" ~ "New York",
    team == "Golden State Warriors" ~ "San Francisco",
    team == "Minnesota Timberwolves" ~ "Minnesota",
    team == "Utah Jazz" ~ "Utah",
    team == "Indiana Pacers" ~ "Indiana",
    team == "Washington Wizards" ~ "Washington D.C.",
    team == "Oklahoma City Thunder" ~ "Oklahoma",
    TRUE ~ city
  )
}

sche <- features %>%
  mutate(
    Date = as.Date(Date),
    Season = as.character(Season),
    Month = lubridate::month(Date),
    Time = as.character(Date),
    City = legacy_city(City, ifelse(Location == "Home", Team, Opponent)),
    Arena = Venue,
    Rest = ifelse(is.na(Rest), NA_character_,
                  ifelse(Rest >= 3, "3+", as.character(Rest))),
    `Opp Rest` = ifelse(is.na(opponent_rest_days), NA_character_,
                        ifelse(opponent_rest_days >= 3, "3+",
                               as.character(opponent_rest_days))),
    Team_pts = score_for,
    Opp_pts = score_against,
    Attendance = NA_real_
  ) %>%
  select(Season, Team, Month, Date, Time, Opponent, Location, City,
         Arena, Rest, `Opp Rest`, Team_pts, Opp_pts, Attendance,
         game_id_nba, game_id_espn) %>%
  arrange(Date)




#################################################################################

#Code to get city coordinates (longitude and latitude) and overall tidying of the table####

#coordinates for all US cities where games are playes
city_lookup <- tibble::tibble(
  City = c("Atlanta", "Boston", "Charlotte", "Chicago", "Cleveland", "Dallas", "Denver", "Detroit",
           "Houston", "Indiana", "Los Angeles", "Memphis", "Miami", "Milwaukee", "Minnesota", "New Orleans",
           "New York", "Oklahoma", "Orlando", "Philadelphia", "Phoenix", "Portland", "Sacramento",
           "San Antonio", "San Francisco", "Utah", "Washington D.C."),
  us_name = c("Atlanta GA", "Boston MA", "Charlotte NC", "Chicago IL", "Cleveland OH", "Dallas TX", "Denver CO",
              "Detroit MI", "Houston TX", "Indianapolis IN", "Los Angeles CA", "Memphis TN", "Miami FL",
              "Milwaukee WI", "Minneapolis MN", "New Orleans LA", "New York NY", "Oklahoma City OK", "Orlando FL",
              "Philadelphia PA", "Phoenix AZ", "Portland OR", "Sacramento CA", "San Antonio TX", "San Francisco CA",
              "Salt Lake City UT", "WASHINGTON DC")
)

acities <- us.cities %>%
  inner_join(city_lookup, by = c("name" = "us_name")) %>%
  transmute(City, Latitude = lat, Longitude = long) %>%
  bind_rows(tibble::tibble(City = "Toronto", Latitude = 43.65, Longitude = -79.38)) %>%
  distinct()



#################################################################################

#Code to import team logos from internet and assing to teams and opponents. Consider future refactoring for efficiency#####

Logos <- sche %>% 
  select(Date, Team, Opponent) %>%
  
  mutate(Team_Logo = 
          ifelse(Team == "Atlanta Hawks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/atlanta-hawks-logo.png' width=200px></img>", 
          ifelse(Team == "Boston Celtics", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/boston-celtics-logo.png' width=200px></img>", 
          ifelse(Team == "Brooklyn Nets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/brooklyn-nets-logo.png' width=200px></img>", 
          ifelse(Team == "Charlotte Hornets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/charlotte-hornets-logo.png' width=200px></img>", 
          ifelse(Team == "Chicago Bulls", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/chicago-bulls-logo.png' width=200px></img>", 
          ifelse(Team == "Cleveland Cavaliers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/cleveland-cavaliers-logo.png' width=200px></img>", 
          ifelse(Team == "Dallas Mavericks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/dallas-mavericks-logo.png' width=200px></img>", 
          ifelse(Team == "Denver Nuggets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/denver-nuggets-logo.png' width=200px></img>", 
          ifelse(Team == "Detroit Pistons", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/detroit-pistons-logo.png' width=200px></img>", 
          ifelse(Team == "Golden State Warriors", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/golden-state-warriors-logo.png' width=200px></img>", 
          ifelse(Team == "Houston Rockets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/houston-rockets-logo.png' width=200px></img>", 
          ifelse(Team == "Indiana Pacers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/indiana-pacers-logo.png' width=200px></img>", 
          ifelse(Team == "Los Angeles Clippers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/los-angeles-clippers-logo.png' width=200px></img>", 
          ifelse(Team == "Los Angeles Lakers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/los-angeles-lakers-logo.png' width=200px></img>", 
          ifelse(Team == "Memphis Grizzlies", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/memphis-grizzlies-logo.png' width=200px></img>", 
          ifelse(Team == "Miami Heat", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/miami-heat-logo.png' width=200px></img>", 
          ifelse(Team == "Milwaukee Bucks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/milwaukee-bucks-logo.png' width=200px></img>", 
          ifelse(Team == "Minnesota Timberwolves", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/minnesota-timberwolves-logo.png' width=200px></img>", 
          ifelse(Team == "New Orleans Pelicans", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/new-orleans-pelicans-logo.png' width=200px></img>", 
          ifelse(Team == "New York Knicks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/new-york-knicks-logo.png' width=200px></img>", 
          ifelse(Team == "Oklahoma City Thunder", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/oklahoma-city-thunder-logo.png' width=200px></img>", 
          ifelse(Team == "Orlando Magic", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/orlando-magic-logo.png' width=200px></img>", 
          ifelse(Team == "Philadelphia 76ers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/philadelphia-76ers-logo.png' width=200px></img>", 
          ifelse(Team == "Phoenix Suns", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/phoenix-suns-logo.png' width=200px></img>",
          ifelse(Team == "Portland Trail Blazers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/portland-trail-blazers-logo.png' width=200px></img>", 
          ifelse(Team == "Sacramento Kings", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/sacramento-kings-logo.png' width=200px></img>", 
          ifelse(Team == "San Antonio Spurs", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/san-antonio-spurs-logo.png' width=200px></img>", 
          ifelse(Team == "Toronto Raptors", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/toronto-raptors-logo.png' width=200px></img>", 
          ifelse(Team == "Washington Wizards", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/washington-wizards-logo.png' width=200px></img>", 
          ifelse(Team == "Utah Jazz", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/utah-jazz-logo.png' width=200px></img>", ""))))))))))))))))))))))))))))))) %>%
  
  mutate(Opp_Logo = 
           ifelse(Opponent == "Atlanta Hawks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/atlanta-hawks-logo.png' width=200px></img>", 
           ifelse(Opponent == "Boston Celtics", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/boston-celtics-logo.png' width=200px></img>", 
           ifelse(Opponent == "Brooklyn Nets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/brooklyn-nets-logo.png' width=200px></img>", 
           ifelse(Opponent == "Charlotte Hornets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/charlotte-hornets-logo.png' width=200px></img>", 
           ifelse(Opponent == "Chicago Bulls", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/chicago-bulls-logo.png' width=200px></img>", 
           ifelse(Opponent == "Cleveland Cavaliers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/cleveland-cavaliers-logo.png' width=200px></img>", 
           ifelse(Opponent == "Dallas Mavericks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/dallas-mavericks-logo.png' width=200px></img>", 
           ifelse(Opponent == "Denver Nuggets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/denver-nuggets-logo.png' width=200px></img>", 
           ifelse(Opponent == "Detroit Pistons", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/detroit-pistons-logo.png' width=200px></img>", 
           ifelse(Opponent == "Golden State Warriors", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/golden-state-warriors-logo.png' width=200px></img>", 
           ifelse(Opponent == "Houston Rockets", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/houston-rockets-logo.png' width=200px></img>", 
           ifelse(Opponent == "Indiana Pacers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/indiana-pacers-logo.png' width=200px></img>", 
           ifelse(Opponent == "Los Angeles Clippers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/los-angeles-clippers-logo.png' width=200px></img>", 
           ifelse(Opponent == "Los Angeles Lakers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/los-angeles-lakers-logo.png' width=200px></img>", 
           ifelse(Opponent == "Memphis Grizzlies", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/memphis-grizzlies-logo.png' width=200px></img>", 
           ifelse(Opponent == "Miami Heat", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/miami-heat-logo.png' width=200px></img>", 
           ifelse(Opponent == "Milwaukee Bucks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/milwaukee-bucks-logo.png' width=200px></img>", 
           ifelse(Opponent == "Minnesota Timberwolves", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/minnesota-timberwolves-logo.png' width=200px></img>", 
           ifelse(Opponent == "New Orleans Pelicans", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/new-orleans-pelicans-logo.png' width=200px></img>", 
           ifelse(Opponent == "New York Knicks", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/new-york-knicks-logo.png' width=200px></img>", 
           ifelse(Opponent == "Oklahoma City Thunder", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/oklahoma-city-thunder-logo.png' width=200px></img>", 
           ifelse(Opponent == "Orlando Magic", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/orlando-magic-logo.png' width=200px></img>", 
           ifelse(Opponent == "Philadelphia 76ers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/philadelphia-76ers-logo.png' width=200px></img>", 
           ifelse(Opponent == "Phoenix Suns", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/phoenix-suns-logo.png' width=200px></img>",
           ifelse(Opponent == "Portland Trail Blazers", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/portland-trail-blazers-logo.png' width=200px></img>", 
           ifelse(Opponent == "Sacramento Kings", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/sacramento-kings-logo.png' width=200px></img>", 
           ifelse(Opponent == "San Antonio Spurs", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/san-antonio-spurs-logo.png' width=200px></img>", 
           ifelse(Opponent == "Toronto Raptors", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/toronto-raptors-logo.png' width=200px></img>", 
           ifelse(Opponent == "Washington Wizards", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/washington-wizards-logo.png' width=200px></img>", 
           ifelse(Opponent == "Utah Jazz", "<img src='https://cdn.freebiesupply.com/images/thumbs/2x/utah-jazz-logo.png' width=200px></img>", "")))))))))))))))))))))))))))))))



#################################################################################

#Loading shotchart datasets using NBAstatR package####

shots <- teams_shots(
  all_active_teams = T,
  season_types = "Regular Season",
  seasons = season_years,
  measures = "FGA",
  return_message = F,
  nest_data = F
)

all <- shots %>%
  mutate(Date = as.Date(as.character(dateGame), format = "%Y%m%d")) %>%
  select(Season = slugSeason, Date, Player = namePlayer, Team = nameTeam, Event = typeEvent, Action = typeAction,
         Shot = typeShot, Quarter = numberPeriod, minRemaining = minutesRemaining, secRemaining = secondsRemaining,
         Zone = zoneBasic, Zone2 = nameZone, Range = zoneRange, Distance = distanceShot, locX = locationX,
         locY = locationY)



#################################################################################

#Loading Game Logs and Stats for each game in the last 3 seasons using NBAstatR function####
statlogs <- game_logs(
  seasons = season_years,
  league = "NBA",
  result_types = "player",
  season_types = "Regular Season",
  nest_data = F,
  assign_to_environment = F,
  return_message = F
) %>%
  
  
  select(Season = slugSeason, Date = dateGame, Team = nameTeam, Team_Rest = countDaysRestTeam, Player = namePlayer, Rest = countDaysRestPlayer, MINS = minutes, FG_M = fgm, FG_A = fga, `FG_%` = pctFG, FG3_M = fg3m, FG3_A = fg3a, `FG3_%` = pctFG3, FG2_M = fg2m, FG2_A = fg2a, `FG2_%` = pctFG2, FT_M = ftm, FT_A = fta, `FT_%` = pctFT, OffReb = oreb, DeffReb = dreb, TotalReb = treb, AST = ast, STL = stl, BLK = blk, TOV = tov, PF = pf, PTS = pts, `+/-` = plusminus, Photo = urlPlayerThumbnail) %>%
  
  mutate(`FG_%` = round(`FG_%`,2), `FG3_%` = round(`FG3_%`,2), `FG2_%` = round(`FG2_%`,2), `FT_%` = round(`FT_%`,2)) %>%
  
  mutate(RestIndex = ifelse(Rest == 0, 5, 
                            ifelse(Rest == 1, 4,
                                   ifelse(Rest == 2, 3.5,
                                          ifelse(Rest == 3, 2,
                                                 ifelse(Rest == 4, 1.5, 1)))))) %>%
  mutate(Load = RestIndex * MINS) %>%
  
  group_by(Season) %>%
  
  mutate(Load = (round((Load-min(Load))/(max(Load)-min(Load)),2)) * 100) %>%
  
  select(-RestIndex) %>%
  
  mutate(Team = ifelse(Team == "LA Clippers", "Los Angeles Clippers", Team)) %>%
  
  ungroup()

#count total games by team
team_games <- statlogs %>% select(Season, Team, Date) %>% group_by(Season, Team) %>% distinct(Date) %>% summarise(Count = n())
#count total games by player
player_games <- statlogs %>% select(Season, Team, Player, Date) %>% group_by(Season, Team, Player) %>% distinct(Date) %>% summarise(Count1 = n())


statlogs2 <- full_join(team_games, player_games) %>% mutate(Participation = round((Count1 * 100) / Count, 0)) %>%
  full_join(statlogs)





#################################################################################

#loading data from other excels docs that will be used in the app ####

#dataset containing all research and media articles
articles <- if (file.exists("articles.xlsx")) {
  read_excel("articles.xlsx", sheet = "articles")
} else {
  tibble::tibble(Type = character(), Year = integer())
} 

#dataset containing links to video highlights from the NBA content API.
extract_video_url <- function(x) {
  if (is.null(x)) {
    return(NA_character_)
  }
  if (is.character(x)) {
    urls <- x[stringr::str_detect(x, "^https?://")]
    if (length(urls) > 0) {
      return(urls[[1]])
    }
    return(NA_character_)
  }
  if (is.list(x)) {
    for (item in x) {
      url <- extract_video_url(item)
      if (!is.na(url)) {
        return(url)
      }
    }
  }
  NA_character_
}

fetch_game_highlight <- function(game_id, team, opponent, date) {
  response <- httr::GET(
    url = sprintf("https://content-api-prod.nba.com/public/1/nba/v2/en-us/game/%s/videos.json", game_id),
    httr::add_headers(
      `User-Agent` = "Mozilla/5.0",
      Referer = "https://www.nba.com/",
      Origin = "https://www.nba.com"
    )
  )
  if (httr::http_error(response)) {
    return(tibble::tibble(Team = team, Opponent = opponent, Date = date, Link = NA_character_))
  }
  payload <- httr::content(response, as = "text", encoding = "UTF-8")
  data <- jsonlite::fromJSON(payload, simplifyVector = FALSE)
  link <- extract_video_url(data)
  tibble::tibble(Team = team, Opponent = opponent, Date = date, Link = link)
}

highlights_index <- sche %>%
  filter(!is.na(game_id_nba)) %>%
  distinct(GAME_ID = game_id_nba, Team, Opponent, Date)

highlights <- purrr::pmap_dfr(
  list(highlights_index$GAME_ID, highlights_index$Team, highlights_index$Opponent, highlights_index$Date),
  fetch_game_highlight
)

highlights2 <- highlights %>% select(Team = Opponent, Opponent = Team, Date, Link) #video highlights for away games

#profile images (headshots) used for shotcharts
pro_file <- nbastatR::seasons_players(seasons = season_years) %>% select(Player = namePlayer, Image = urlPlayerHeadshot) #loads profile image of players

#################################################################################
