library(dplyr)
library(readr)
library(tidyr)
library(stringr)

#configuration
seasons         <- 2016:2025   # 2015 is the first season with the current 20+ club set; Chivas USA (folded 2014) has no coordinates
exclude_seasons <- 2020        # COVID: Florida bubble + home-market-only schedule so travel is not comparable
results_url  <- "https://www.football-data.co.uk/new/USA.csv"
stadium_url  <- "https://raw.githubusercontent.com/gavinr/usa-soccer/master/mls.csv"
results_file <- "data/raw/USA.csv"
stadium_file <- "data/raw/mls_stadiums.csv"

#extraction
message("Working directory: ", getwd())
for (d in c("data/raw", "data/processed")) dir.create(d, recursive = TRUE, showWarnings = FALSE)

fetch <- function(url, dest) {
  if (!file.exists(dest)) {
    message("Downloading ", url)
    try(download.file(url, dest, mode = "wb", quiet = TRUE), silent = TRUE)
    if (!file.exists(dest))
      stop("Download failed: ", url,
           "\n  Download it in your browser and save it as ", file.path(getwd(), dest), call. = FALSE)
  }
  dest
}
fetch(results_url, results_file)
fetch(stadium_url, stadium_file)

raw_results  <- read_csv(results_file,  show_col_types = FALSE, col_types = cols(.default = "c"))
raw_stadiums <- read_csv(stadium_file, show_col_types = FALSE)

need <- c("Season", "Date", "Home", "Away", "HG", "AG")
if (!all(need %in% names(raw_results)))
  stop("USA.csv is missing columns: ", paste(setdiff(need, names(raw_results)), collapse = ", "),
       "\n  Columns found: ", paste(names(raw_results), collapse = ", "))

#transformation
##team-name harmonization: normalizing, then applying a small alias table
norm_name <- function(x) {
  x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_replace_all("\\bd\\.c\\.", "dc") |> str_replace_all("[.'’]", "") |>
    str_replace_all("\\butd\\b", "united") |>
    str_replace_all("\\b(fc|sc|cf)\\b", "") |> str_squish()
}
alias <- tribble(
  ~from,                    ~key,
  "montreal impact",        "montreal",
  "ny red bulls",           "new york red bulls",
  "new york rb",            "new york red bulls",
  "red bulls",              "new york red bulls",
  "ny city",                "new york city",
  "nycfc",                  "new york city",
  "la galaxy",              "la galaxy",
  "los angeles galaxy",     "la galaxy",
  "lafc",                   "los angeles",
  "los angeles fc",         "los angeles",
  "la fc",                  "los angeles",
  "sporting kc",            "sporting kansas city",
  "kansas city",            "sporting kansas city",
  "seattle",                "seattle sounders",
  "portland",               "portland timbers",
  "vancouver",              "vancouver whitecaps",
  "colorado",               "colorado rapids",
  "columbus",               "columbus crew",
  "houston",                "houston dynamo",
  "chicago",                "chicago fire",
  "minnesota",              "minnesota united",
  "new england",            "new england revolution",
  "philadelphia",           "philadelphia union",
  "salt lake",              "real salt lake",
  "san jose",               "san jose earthquakes",
  "orlando",                "orlando city",
  "atlanta",                "atlanta united",
  "miami",                  "inter miami",
  "new york",               "new york red bulls",   
  "st louis",               "st louis city",
  "saint louis city",       "st louis city"
)
to_key <- function(x) {
  k <- norm_name(x)
  hit <- match(k, alias$from)
  ifelse(is.na(hit), k, alias$key[hit])
}

##stadium table + time zones (standard-time UTC offset; hand-coded, 30 clubs)
tz_tbl <- tribble(
  ~key,                      ~tz_offset, ~tz_name,
  "atlanta united", -5, "Eastern", "montreal", -5, "Eastern", "charlotte", -5, "Eastern",
  "columbus crew", -5, "Eastern", "dc united", -5, "Eastern", "cincinnati", -5, "Eastern",
  "inter miami", -5, "Eastern", "new england revolution", -5, "Eastern",
  "new york city", -5, "Eastern", "new york red bulls", -5, "Eastern",
  "orlando city", -5, "Eastern", "philadelphia union", -5, "Eastern", "toronto", -5, "Eastern",
  "austin", -6, "Central", "chicago fire", -6, "Central", "dallas", -6, "Central",
  "houston dynamo", -6, "Central", "minnesota united", -6, "Central", "nashville", -6, "Central",
  "sporting kansas city", -6, "Central", "st louis city", -6, "Central",
  "colorado rapids", -7, "Mountain", "real salt lake", -7, "Mountain",
  "la galaxy", -8, "Pacific", "los angeles", -8, "Pacific", "portland timbers", -8, "Pacific",
  "san diego", -8, "Pacific", "san jose earthquakes", -8, "Pacific",
  "seattle sounders", -8, "Pacific", "vancouver whitecaps", -8, "Pacific"
)

stadiums <- raw_stadiums |>
  transmute(team, city, state, stadium, lat = latitude, lon = longitude, joined,
            key = to_key(team)) |>
  left_join(tz_tbl, by = "key")

if (any(is.na(stadiums$tz_offset)))
  stop("No time zone for: ", paste(stadiums$team[is.na(stadiums$tz_offset)], collapse = ", "),
       "\n  Add them to tz_tbl (the stadium file may have new clubs).")

##cleaning results
parse_date <- function(x) coalesce(as.Date(x, "%d/%m/%Y"), as.Date(x, "%Y-%m-%d"), as.Date(x, "%d/%m/%y"))

matches <- raw_results |>
  transmute(season = as.integer(Season), date = parse_date(Date),
            home_raw = Home, away_raw = Away,
            hg = as.integer(HG), ag = as.integer(AG)) |>
  filter(season %in% seasons, !season %in% exclude_seasons, !is.na(hg), !is.na(ag)) |>
  mutate(home_key = to_key(home_raw), away_key = to_key(away_raw))

if (nrow(matches) == 0) stop("No matches after filtering. Check `seasons` and the Season column in USA.csv.")
if (any(is.na(matches$date))) warning(sum(is.na(matches$date)), " matches have unparseable dates (rest days will be NA).")

unmatched <- setdiff(unique(c(matches$home_key, matches$away_key)), stadiums$key)
if (length(unmatched) > 0)
  stop("Team names with no stadium match (add them to `alias`):\n  ",
       paste(unmatched, collapse = "\n  "),
       "\n  Known keys: ", paste(sort(stadiums$key), collapse = ", "))

##travel features
haversine_mi <- function(lat1, lon1, lat2, lon2) {
  r <- 3958.8; rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 +
       cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}
st <- stadiums |> select(key, team, lat, lon, tz_offset)

enriched <- matches |>
  left_join(st |> rename(home = team, h_lat = lat, h_lon = lon, h_tz = tz_offset), by = c("home_key" = "key")) |>
  left_join(st |> rename(away = team, a_lat = lat, a_lon = lon, a_tz = tz_offset), by = c("away_key" = "key")) |>
  mutate(
    dist_miles = haversine_mi(a_lat, a_lon, h_lat, h_lon),       #away team's home venue -> host venue
    tz_east    = h_tz - a_tz,                                    # + = away team travelled EAST, - = WEST
    gd         = hg - ag,                                        # home perspective
    result     = case_when(gd > 0 ~ "Home win", gd == 0 ~ "Draw", TRUE ~ "Away win"),
    home_pts   = case_when(gd > 0 ~ 3L, gd == 0 ~ 1L, TRUE ~ 0L),
    away_pts   = case_when(gd < 0 ~ 3L, gd == 0 ~ 1L, TRUE ~ 0L)
  )

##rest days (league matches only; first match of a season = 14 days assumed)
team_games <- bind_rows(
  enriched |> transmute(season, date, team = home_key, row = row_number(), side = "home"),
  enriched |> transmute(season, date, team = away_key, row = row_number(), side = "away")
) |>
  arrange(team, season, date) |>
  group_by(team, season) |>
  mutate(rest = as.integer(date - lag(date)), rest = pmin(coalesce(rest, 14L), 14L),
         game_no = row_number()) |>
  ungroup()

n_all <- nrow(enriched)
enriched <- enriched |>
  mutate(row = row_number()) |>
  left_join(team_games |> filter(side == "home") |> select(row, home_rest = rest, home_gn = game_no), by = "row") |>
  left_join(team_games |> filter(side == "away") |> select(row, away_rest = rest, away_gn = game_no), by = "row") |>
  mutate(rest_diff = home_rest - away_rest) |>
  # a playoff match is a club's 35th+ game, so keep only regular-season matches
  filter(home_gn <= 34, away_gn <= 34) |>
  select(season, date, home, away, hg, ag, gd, result, home_pts, away_pts,
         dist_miles, tz_east, home_rest, away_rest, rest_diff,
         h_lat, h_lon, a_lat, a_lon)

#data quality checks
message("Dropped ", n_all - nrow(enriched), " playoff / beyond-34-game matches; kept ", nrow(enriched), " of ", n_all, ".")
games_per_team <- bind_rows(count(enriched, season, team = home), count(enriched, season, team = away)) |>
  group_by(season, team) |> summarise(n_games = sum(n), .groups = "drop")
if (any(games_per_team$n_games > 34)) warning("Some clubs still have >34 games - inspect games_per_team.")
# Expect (clubs x 34 / 2) matches per season; fewer in 2021 if COVID cancelled games
check <- enriched |> count(season, name = "matches") |>
  left_join(games_per_team |> count(season, name = "clubs"), by = "season") |>
  mutate(expected = clubs * 34 / 2)
print(as.data.frame(check))

#loading
team_season <- bind_rows(
  enriched |> transmute(season, team = away, side = "away", dist_miles, tz_east, pts = away_pts),
  enriched |> transmute(season, team = home, side = "home", dist_miles = 0, tz_east = 0, pts = home_pts)
) |>
  group_by(season, team) |>
  summarise(away_games = sum(side == "away"),
            avg_away_miles = mean(dist_miles[side == "away"]),
            total_away_miles = sum(dist_miles[side == "away"]),
            away_ppg = mean(pts[side == "away"]), home_ppg = mean(pts[side == "home"]),
            .groups = "drop") |>
  left_join(stadiums |> select(team, city, state, stadium, lat, lon), by = "team")

write_csv(enriched,    "data/processed/matches_enriched.csv")
write_csv(team_season, "data/processed/team_season_travel.csv")
write_csv(stadiums |> select(-key), "data/processed/stadiums.csv")
message("Wrote ", nrow(enriched), " matches, ", nrow(team_season), " team-seasons.")

# previewing model
# gd ~ travel + rest, with home- and away-team-season fixed effects so that
# 'good teams' and 'long-distance teams' are not confused.
mod_df <- enriched |>
  mutate(home_ts = paste(home, season), away_ts = paste(away, season),
         dist_1000mi = dist_miles / 1000,
         tz_east_hrs = pmax(tz_east, 0), tz_west_hrs = pmax(-tz_east, 0))
fit <- lm(gd ~ dist_1000mi + tz_east_hrs + tz_west_hrs + rest_diff +
            factor(home_ts) + factor(away_ts), data = mod_df)
keep <- c("dist_1000mi", "tz_east_hrs", "tz_west_hrs", "rest_diff")
cat("\nPreview: home goal difference ~ travel (team-season fixed effects)\n")
print(round(summary(fit)$coefficients[keep, ], 4))
