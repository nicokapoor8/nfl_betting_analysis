library(tidyverse)
library(ggplot2)
library(dplyr)
library(tidyr)
setwd("/Users/nicokapoor/Desktop/School/UCR Work/Econ 106/NFLspreaddata")
NFL_0 <- read_csv("spreadspoke_scores.csv")
NFL_0 <- filter(NFL_0, schedule_season >= 1979)
NFL_0$schedule_date <- as.Date(NFL_0$schedule_date, format="%m/%d/%Y")
NFL_0[11333, "team_favorite_id"] <- "NYJ"
NFL_0[11056, "team_favorite_id"] <- "LVR"
NFL_0$team_favorite_id <- as.factor(NFL_0$team_favorite_id)
NFL_0$team_favorite_id <- droplevels(NFL_0$team_favorite_id)
NFL_0 <- NFL_0 %>%
  mutate(total_score = score_home + score_away) %>%
  mutate(team_favorite = case_when(
    team_favorite_id == "BUF" ~ "Buffalo Bills",
    team_favorite_id == "MIA" ~ "Miami Dolphins",
    team_favorite_id == "NE"  ~ "New England Patriots",
    team_favorite_id == "NYJ" ~ "New York Jets",
    team_favorite_id == "PIT" ~ "Pittsburgh Steelers",
    team_favorite_id == "CIN" ~ "Cincinnati Bengals",
    team_favorite_id == "CLE" ~ "Cleveland Browns",
    team_favorite_id == "BAL" ~ "Baltimore Ravens",
    team_favorite_id == "HOU" ~ "Houston Texans",
    team_favorite_id == "IND" ~ ifelse(team_home == "Baltimore Colts" | team_away == "Baltimore Colts", "Baltimore Colts", "Indianapolis Colts"),
    team_favorite_id == "JAX" ~ "Jacksonville Jaguars",
    team_favorite_id == "TEN" ~ case_when(
      team_home == "Houston Oilers" | team_away == "Houston Oilers" ~ "Houston Oilers",
      team_home == "Tennessee Oilers" | team_away == "Tennessee Oilers" ~ "Tennessee Oilers",
      TRUE ~ "Tennessee Titans"),
    team_favorite_id == "KC"  ~ "Kansas City Chiefs",
    team_favorite_id == "LAC" ~ ifelse(team_home == "San Diego Chargers" | team_away == "San Diego Chargers", "San Diego Chargers", "Los Angeles Chargers"),
    team_favorite_id == "DEN" ~ "Denver Broncos",
    team_favorite_id == "LVR" ~ case_when(
      team_home == "Oakland Raiders" | team_away == "Oakland Raiders" ~ "Oakland Raiders",
      team_home == "Los Angeles Raiders" | team_away == "Los Angeles Raiders" ~ "Los Angeles Raiders",
      TRUE ~ "Las Vegas Raiders"),
    team_favorite_id == "CHI" ~ "Chicago Bears",
    team_favorite_id == "GB"  ~ "Green Bay Packers",
    team_favorite_id == "MIN" ~ "Minnesota Vikings",
    team_favorite_id == "DET" ~ "Detroit Lions",
    team_favorite_id == "PHI" ~ "Philadelphia Eagles",
    team_favorite_id == "WAS" ~ case_when(
      team_home == "Washington Redskins" | team_away == "Washington Redskins" ~ "Washington Redskins",
      team_home == "Washington Football Team" | team_away == "Washington Football Team" ~ "Washington Football Team",
      TRUE ~ "Washington Commanders"),
    team_favorite_id == "DAL" ~ "Dallas Cowboys",
    team_favorite_id == "NYG" ~ "New York Giants",
    team_favorite_id == "TB"  ~ "Tampa Bay Buccaneers",
    team_favorite_id == "ATL" ~ "Atlanta Falcons",
    team_favorite_id == "CAR" ~ "Carolina Panthers",
    team_favorite_id == "NO"  ~ "New Orleans Saints",
    team_favorite_id == "SF"  ~ "San Francisco 49ers",
    team_favorite_id == "SEA" ~ "Seattle Seahawks",
    team_favorite_id == "LAR" ~ ifelse(team_home == "St. Louis Rams" | team_away == "St. Louis Rams", "St. Louis Rams", "Los Angeles Rams"),
    team_favorite_id == "ARI" ~ case_when(
      team_home == "St. Louis Cardinals" | team_away == "St. Louis Cardinals" ~ "St. Louis Cardinals",
      team_home == "Phoenix Cardinals" | team_away == "Phoenix Cardinals" ~ "Phoenix Cardinals",
      TRUE ~ "Arizona Cardinals"),
    team_favorite_id == "PICK" ~ "No Favorite")) %>%
  mutate(away_division = case_when(
    team_away %in% c("Pittsburgh Steelers", "Cincinnati Bengals", "Cleveland Browns", "Baltimore Ravens") ~ "AFC North",
    team_away %in% c("Buffalo Bills", "Miami Dolphins", "New England Patriots", "New York Jets") ~ "AFC East",
    team_away %in% c("Houston Texans", "Houston Oilers", "Tennessee Oilers", "Baltimore Colts", "Indianapolis Colts", "Jacksonville Jaguars", "Tennessee Titans") ~ "AFC South",
    team_away %in% c("Kansas City Chiefs", "San Diego Chargers", "Los Angeles Chargers", "Denver Broncos", "Oakland Raiders", "Las Vegas Raiders", "Los Angeles Raiders") ~ "AFC West",
    team_away %in% c("Chicago Bears", "Green Bay Packers", "Minnesota Vikings", "Detroit Lions") ~ "NFC North",
    team_away %in% c("Philadelphia Eagles", "Washington Redskins", "Washington Commanders", "Washington Football Team", "Dallas Cowboys", "New York Giants") ~ "NFC East",
    team_away %in% c("Tampa Bay Buccaneers", "Atlanta Falcons", "Carolina Panthers", "New Orleans Saints") ~ "NFC South",
    team_away %in% c("San Francisco 49ers", "Seattle Seahawks", "Los Angeles Rams", "St. Louis Rams", "St. Louis Cardinals", "Phoenix Cardinals", "Arizona Cardinals") ~ "NFC West"
  )) %>%
  mutate(home_division = case_when(
    team_home %in% c("Pittsburgh Steelers", "Cincinnati Bengals", "Cleveland Browns", "Baltimore Ravens") ~ "AFC North",
    team_home %in% c("Buffalo Bills", "Miami Dolphins", "New England Patriots", "New York Jets") ~ "AFC East",
    team_home %in% c("Houston Texans", "Houston Oilers", "Tennessee Oilers", "Baltimore Colts", "Indianapolis Colts", "Jacksonville Jaguars", "Tennessee Titans") ~ "AFC South",
    team_home %in% c("Kansas City Chiefs", "San Diego Chargers", "Los Angeles Chargers", "Denver Broncos", "Oakland Raiders", "Las Vegas Raiders", "Los Angeles Raiders") ~ "AFC West",
    team_home %in% c("Chicago Bears", "Green Bay Packers", "Minnesota Vikings", "Detroit Lions") ~ "NFC North",
    team_home %in% c("Philadelphia Eagles", "Washington Redskins", "Washington Commanders", "Washington Football Team", "Dallas Cowboys", "New York Giants") ~ "NFC East",
    team_home %in% c("Tampa Bay Buccaneers", "Atlanta Falcons", "Carolina Panthers", "New Orleans Saints") ~ "NFC South",
    team_home %in% c("San Francisco 49ers", "Seattle Seahawks", "Los Angeles Rams", "St. Louis Rams", "St. Louis Cardinals", "Phoenix Cardinals", "Arizona Cardinals") ~ "NFC West"
  )) %>%
  mutate(favorite_division = case_when(
    team_favorite_id %in% c("PIT", "CIN", "CLE", "BAL") ~ "AFC North",
    team_favorite_id %in% c("BUF", "MIA", "NE", "NYJ") ~ "AFC East",
    team_favorite_id %in% c("HOU", "IND", "JAX", "TEN") ~ "AFC South",
    team_favorite_id %in% c("KC", "LAC", "DEN", "LVR") ~ "AFC West",
    team_favorite_id %in% c("CHI", "GB", "MIN", "DET") ~ "NFC North",
    team_favorite_id %in% c("PHI", "WAS", "DAL", "NYG") ~ "NFC East",
    team_favorite_id %in% c("TB", "ATL", "CAR", "NO") ~ "NFC South",
    team_favorite_id %in% c("SF", "SEA", "LAR", "ARI") ~ "NFC West",
    team_favorite_id %in% c("PICK") ~ "No Favorite"
  )) %>%
  mutate(favored = case_when(
    team_favorite == team_home ~ "home",
    team_favorite == team_away ~ "away",
    team_favorite == "No Favorite" ~ "no favorite"
  )) %>%
  mutate(final_score_favorite = case_when(
    team_favorite == team_home ~ score_away - score_home,
    team_favorite == team_away ~ score_home - score_away,
    team_favorite == "No Favorite" ~ score_away - score_home
  )) %>%
  mutate(state = case_when(
    stadium %in% c("Houlihan's Stadium", "Orange Bowl", "Tampa Stadium", "Sun Life Stadium", "Joe Robbie Stadium", "EverBank Field", "Raymond James Stadium", "Pro Player Stadium", "Alltel Stadium", "Dolphin Stadium", "Hard Rock Stadium", "TIAA Bank Field") ~ "Florida",
    stadium %in% c("Ralph Wilson Stadium", "New Era Field") ~ "New York",
    stadium %in% c("Soldier Field", "Memorial Stadium (Champaign)") ~ "Illinois",
    stadium %in% c("Mile High Stadium", "Sports Authority Field at Mile High", "Empower Field at Mile High") ~ "Colorado",
    stadium %in% c("Arrowhead Stadium", "Busch Memorial Stadium", "Edward Jones Dome", "GEHA Field at Arrowhead Stadium") ~ "Missouri",
    stadium %in% c("Anaheim Stadium", "Qualcomm Stadium", "Candlestick Park", "Oakland Coliseum", "Rose Bowl", "Los Angeles Memorial Coliseum", "Stanford Stadium", "Jack Murphy Stadium", "SoFi Stadium", "StubHub Center", "Levi's Stadium", "Dignity Health Sports Park") ~ "California",
    stadium %in% c("Metropolitan Stadium", "Hubert H. Humphrey Metrodome", "Mall of America Field", "TCF Bank Stadium", "U.S. Bank Stadium") ~ "Minnesota",
    stadium %in% c("Louisiana Superdome", "Tiger Stadium (LSU)", "Mercedes-Benz Superdome", "Caesars Superdome") ~ "Louisiana",
    stadium %in% c("Giants Stadium", "MetLife Stadium") ~ "New Jersey",
    stadium %in% c("Veterans Stadium", "Three Rivers Stadium", "Heinz Field", "Lincoln Financial Field", "Highmark Stadium", "Acrisure Stadium") ~ "Pennsylvania",
    stadium %in% c("Seattle Kingdome", "Husky Stadium", "CenturyLink Field", "Lumen Field") ~ "Washington",
    stadium %in% c("RFK Memorial Stadium") ~ "Washington D.C.",
    stadium %in% c("Foxboro Stadium", "Gillette Stadium") ~ "Massachusetts",
    stadium %in% c("Pontiac Silverdome", "Ford Field") ~ "Michigan",
    stadium %in% c("Lambeau Field") ~ "Wisconsin",
    stadium %in% c("Memorial Stadium (Baltimore)", "FedEx Field", "M&T Bank Stadium") ~ "Maryland",
    stadium %in% c("Atlanta-Fulton County Stadium", "Orange Bowl", "Georgia Dome", "Mercedes-Benz Stadium") ~ "Georgia",
    stadium %in% c("Cinergy Field", "Cleveland Municipal Stadium", "FirstEnergy Stadium", "Paul Brown Stadium", "Paycor Stadium") ~ "Ohio",
    stadium %in% c("Texas Stadium", "Houston Astrodome", "Reliant Stadium", "Alamo Dome", "Cowboys Stadium", "NRG Stadium", "AT&T Stadium") ~ "Texas",
    stadium %in% c("RCA Dome", "Lucas Oil Stadium") ~ "Indiana",
    stadium %in% c("Sun Devil Stadium", "University of Phoenix Stadium", "State Farm Stadium") ~ "Arizona",
    stadium %in% c("Memorial Stadium (Clemson)") ~ "South Carolina",
    stadium %in% c("Bank of America Stadium") ~ "North Carolina",
    stadium %in% c("Liberty Bowl Memorial Stadium", "Vanderbilt Stadium", "Nissan Stadium", "LP Stadium") ~ "Tennessee",
    stadium %in% c("Estadio Azteca", "Wembley Stadium", "Rogers Centre", "Twickenham Stadium", "Tottenham Stadium", "Tottenham Hotspur Stadium", "Allianz Arena", "Frankfurt Stadium", "Corinthians Arena") ~ "International",
    stadium %in% c("Allegiant Stadium") ~ "Nevada"
  )) %>%
  mutate(region = case_when(
    state %in% c("Connecticut", "Maine", "Massachusetts", "New Hampshire", "Rhode Island", "Vermont", 
                 "New Jersey", "New York", "Pennsylvania") ~ "Northeast",
    state %in% c("Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin", 
                 "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska", "North Dakota", "South Dakota") ~ "Midwest",
    state %in% c("Delaware", "Florida", "Georgia", "Maryland", "North Carolina", "South Carolina", 
                 "Virginia", "West Virginia", "Alabama", "Kentucky", "Mississippi", "Tennessee", 
                 "Arkansas", "Louisiana", "Oklahoma", "Texas", "Washington D.C.") ~ "South",
    state %in% c("Arizona", "Colorado", "Idaho", "Montana", "Nevada", "New Mexico", "Utah", "Wyoming", 
                 "Alaska", "California", "Hawaii", "Oregon", "Washington") ~ "West",
    state %in% c("International") ~ "International"
  )) 
NFL_0$schedule_playoff <- as.factor(NFL_0$schedule_playoff)
NFL_0$home_division <- as.factor(NFL_0$home_division)
NFL_0$region <- as.factor(NFL_0$region)
NFL_0$favorite_division <- as.factor(NFL_0$favorite_division)
NFL_regszn <- NFL_0 %>%
  filter(schedule_playoff == "FALSE")
NFL_regszn$schedule_week <- as.numeric(NFL_regszn$schedule_week)
NFL_regszn$schedule_playoff <- NULL
NFL_playoff <- NFL_0 %>%
  filter(schedule_playoff == "TRUE")
NFL_playoff$schedule_playoff <- NULL

#MILESTONE1

##Categorical Variables####

#show first ten values of categorical variable 1 
#provide the level check for each categorical variable
playoff_first_10 <- NFL_0 %>%
  select(schedule_playoff) %>%
  slice_head(n=10)

playoff_differences <- NFL_0 %>%
  select(schedule_playoff) %>%
  unique()

#show first ten values of categorical variable 2
#convert to factor then check # levels if necessary
home_first_10 <- NFL_0 %>%
  select(team_home) %>%
  slice_head(n=10)

home_differences <- NFL_0 %>%
  select(team_home) %>%
  unique()

#show first ten values of categorical variable 3 
stadium_first_10 <- NFL_0 %>%
  select(stadium) %>%
  slice_head(n=10)

stadium_differences <- NFL_0 %>%
  select(stadium) %>%
  unique()

#show first ten values of categorical variable 4 
teamID_first_10 <- NFL_0 %>%
  select(team_favorite_id) %>%
  slice_head(n=10)

teamID_differences <- NFL_0 %>%
  select(team_favorite_id) %>%
  unique()

##Quantitative Variables####

#show first ten values of quantitative variable 1 
season_first_10 <- NFL_0 %>%
  select(schedule_season) %>%
  slice_head(n=10)

#show first ten values of quantitative variable 2 
spread_first_10 <- NFL_0 %>%
  select(spread_favorite) %>%
  slice_head(n=10)

#show first ten values of quantitative variable 3 
total_first_10 <- NFL_0 %>%
  select(over_under_line) %>%
  slice_head(n=10)

#show first ten values of quantitative variable 4 
temp_first_10 <- NFL_0 %>%
  select(weather_temperature) %>%
  slice_head(n=10)

#MILESTONE2

##Categorical Data Cleaning####

#categorical variable 1 (repeat for all 4 categorical variables)

#convert to factor variable
NFL_0$schedule_playoff <- as.factor(NFL_0$schedule_playoff)
NFL_0$home_division <- as.factor(NFL_0$home_division)
NFL_0$region <- as.factor(NFL_0$region)
NFL_0$favorite_division <- as.factor(NFL_0$favorite_division)

#report the current number of levels

nlevels(NFL_0$schedule_playoff)
nlevels(NFL_0$home_division)
nlevels(NFL_0$region)
nlevels(NFL_0$favorite_division)

#list the current levels 
summary(NFL_0$schedule_playoff)
summary(NFL_0$home_division)
summary(NFL_0$region)
summary(NFL_0$favorite_division)

#collapse the levels to no more than 5 (if you needed)
ggplot(data = NFL_0,
       mapping = aes(x = schedule_playoff)) + 
  geom_bar(aes(fill = schedule_playoff))

ggplot(data = NFL_0,
       mapping = aes(x = home_division)) + 
  geom_bar(aes(fill = home_division))

ggplot(data = NFL_0,
       mapping = aes(x = region)) + 
  geom_bar(aes(fill = region))

ggplot(data = NFL_0,
       mapping = aes(x = favorite_division)) + 
  geom_bar(aes(fill = favorite_division))

##Quantitative Data Cleaning####

#quantitative variable 1 (repeat for all 4 quantitative variables)

#check how it's stored (character, numeric, etc.) and convert as needed

#attach the information you got from environment pane. 

#create a summary table with n, min, mean, median, and max (dplyr)

summary(NFL_0)

library(skimr)

skim(NFL_0)

skim(NFL_0$schedule_season)

#create a density plot or histogram

ggplot(data = NFL_0,
       mapping=aes(x=schedule_season))+
  geom_density()

ggplot(data = NFL_0, aes(x = spread_favorite)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  scale_x_continuous(breaks = seq(-30, 30, by = 2)) 

ggplot(data = NFL_0, aes(x = over_under_line)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  scale_x_continuous(breaks = seq(0, 100, by = 2))

ggplot(data = NFL_0,
       mapping=aes(x=weather_temperature))+
  geom_density()

#MILESTONE3

#1 over_under_line vs total_score by weather_temperature (bar plot)
NFL_0 %>%
  filter(!is.na(weather_temperature)) %>%
  mutate(temp_bin = cut(weather_temperature, breaks = seq(-10, 100, by = 11))) %>%
  pivot_longer(cols = c(total_score, over_under_line), names_to = "metric", values_to = "value") %>%
  ggplot(aes(x = temp_bin, y = value, fill = metric)) +
  stat_summary(geom = "bar", fun = mean, position = position_dodge(width = 0.9)) +
  scale_fill_manual(values = c("total_score" = "blue", "over_under_line" = "orange")) +
  labs(
    title = "Average Total Score vs Over/Under Line by Temperature",
    x = "Temperature (°F)",
    y = "Average Score",
    fill = "Key"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#supplement to visualization #1
NFL_0 %>%
  filter(!is.na(weather_temperature)) %>%
  mutate(temp_bin = cut(weather_temperature, breaks = seq(-10, 100, by = 11))) %>%
  count(temp_bin) %>%
  ggplot(aes(x = temp_bin, y = n)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(
    title = "Number of Games in Each Temperature Bin",
    x = "Temperature (°F)",
    y = "Game Count"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

#2 over_under_line & total_score vs schedule_season (line plot)
ggplot(NFL_0, aes(x = schedule_season)) +
  stat_summary(aes(y = total_score, color = "Total Score"), fun = mean, geom = "line", size = 1.2) +
  stat_summary(aes(y = over_under_line, color = "Over/Under Line"), fun = mean, geom = "line", size = 1.2) +
  scale_color_manual(values = c("Total Score" = "blue", "Over/Under Line" = "orange")) +
  labs(
    title = "Average Total Score vs Over/Under Line by Season",
    x = "Season",
    y = "Average Score",
    color = "Key"
  ) +
  theme_minimal()

#3 spread_favorite vs final_score_favorite, faceted for reg szn & playoffs (scatter plot) 
ggplot(NFL_0, aes(x = spread_favorite, y = final_score_favorite)) +
  geom_point(alpha = 0.5, color = "darkgreen") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  geom_vline(xintercept = 0, linetype = "dotted", color = "gray") +
  geom_smooth(method = "lm", color = "red") +
  facet_wrap(~ schedule_playoff, labeller = as_labeller(c("FALSE" = "Regular Season", "TRUE" = "Playoffs"))) +
  labs(
    title = "Spread vs. Actual Favorite Result: Regular Season vs. Playoffs",
    x = "Spread Favoring Team (Predicted Margin)",
    y = "Final Score Margin for Favorite (Actual Margin)"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
  )

#4 home_division vs spread_favorite, filtered for favored == home (box plot)
ggplot(NFL_0 %>% filter(favored == "home"), 
       aes(x = home_division, y = spread_favorite, fill = home_division)) +
  geom_boxplot() +
  labs(
    title = "Spread Distribution by Home Division",
    x = "Home Team Division",
    y = "Spread Favoring Home Team"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

#5 total score, faceted by region (density plot)
ggplot(NFL_0, aes(x = total_score)) +
  geom_density(fill = "steelblue", alpha = 0.5) +
  facet_wrap(~ region) +
  labs(
    title = "Total Score Distribution by Region",
    x = "Total Score",
    y = "Density"
  ) +
  theme(plot.title = element_text(hjust = 0.5))

