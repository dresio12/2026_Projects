# Fast, resumable MiLB play-by-play download from the MLB Stats API
# Output columns/names/order match baseballr::get_pbp_mlb() (131 template columns
# + the 20 columns baseballr adds when the feed contains them = 151 total).
# Packages: httr2 (>= 1.0), jsonlite, purrr, dplyr, tibble, arrow, furrr, future

library(httr2)
library(jsonlite)
library(purrr)
library(tibble)
library(arrow)
library(furrr)
library(future)
library(tidyverse)

# ---- Config ------------------------------------------------------------
start_date   <- "2026-03-01"
end_date     <- "2026-11-30"
# 11 = AAA, 12 = AA, 13 = High-A, 14 = Single-A, 16 = Rookie/complex/DSL
sport_ids    <- c(11, 12, 13, 14, 16)
game_types   <- c("R")        # "R" regular season; add "F","D","L","W" for postseason
out_dir      <- "milb_2026"   # parsed parquet batches land here
batch_size   <- 200           # games per batch
max_active   <- 8             # concurrent requests; keep modest to be polite
parse_workers <- max(1, parallel::detectCores(logical = FALSE) - 1)  # parallel parse workers
# -------------------------------------------------------------------------

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
done_file <- paste0(out_dir, "_done_pks.rds")  # outside out_dir so open_dataset() only sees parquet
ua <- "milb-pbp-research-script"

# ---- Output schema (name = type), in baseballr's column order ----------
# Factors in baseballr (batter/pitcher name, atBatIndex, batting/fielding team,
# last.pitch.of.ab) are stored as character here; integer columns as numeric.
# Delete any rows you don't want and they'll be dropped from the output.
col_spec <- c(
  `game_pk` = "numeric",
  `game_date` = "character",
  `index` = "numeric",
  `startTime` = "character",
  `isPitch` = "logical",
  `type` = "character",
  `pitchNumber` = "numeric",
  `details.description` = "character",
  `details.event` = "character",
  `details.awayScore` = "numeric",
  `details.homeScore` = "numeric",
  `details.isScoringPlay` = "logical",
  `details.hasReview` = "logical",
  `details.isInPlay` = "logical",
  `details.isStrike` = "logical",
  `details.isBall` = "logical",
  `details.call.description` = "character",
  `count.balls.start` = "numeric",
  `count.strikes.start` = "numeric",
  `count.outs.start` = "numeric",
  `player.id` = "numeric",
  `pitchData.strikeZoneTop` = "numeric",
  `pitchData.strikeZoneBottom` = "numeric",
  `details.fromCatcher` = "logical",
  `pitchData.coordinates.x` = "numeric",
  `pitchData.coordinates.y` = "numeric",
  `hitData.trajectory` = "character",
  `hitData.hardness` = "character",
  `hitData.location` = "character",
  `hitData.coordinates.coordX` = "numeric",
  `hitData.coordinates.coordY` = "numeric",
  `details.eventType` = "character",
  `details.runnerGoing` = "logical",
  `position.abbreviation` = "character",
  `atBatIndex` = "character",
  `result.type` = "character",
  `result.event` = "character",
  `result.eventType` = "character",
  `result.description` = "character",
  `result.rbi` = "numeric",
  `result.awayScore` = "numeric",
  `result.homeScore` = "numeric",
  `about.atBatIndex` = "numeric",
  `about.halfInning` = "character",
  `about.inning` = "numeric",
  `about.isScoringPlay` = "logical",
  `about.hasReview` = "logical",
  `about.hasOut` = "logical",
  `count.balls.end` = "numeric",
  `count.strikes.end` = "numeric",
  `count.outs.end` = "numeric",
  `matchup.batter.id` = "numeric",
  `matchup.batter.fullName` = "character",
  `matchup.batSide.code` = "character",
  `matchup.pitcher.id` = "numeric",
  `matchup.pitcher.fullName` = "character",
  `matchup.pitchHand.code` = "character",
  `matchup.splits.batter` = "character",
  `matchup.splits.pitcher` = "character",
  `matchup.splits.menOnBase` = "character",
  `home_team` = "character",
  `home_level_id` = "numeric",
  `home_level_name` = "character",
  `home_parentOrg_id` = "numeric",
  `home_parentOrg_name` = "character",
  `home_league_id` = "numeric",
  `home_league_name` = "character",
  `away_team` = "character",
  `away_level_id` = "numeric",
  `away_level_name` = "character",
  `away_parentOrg_id` = "numeric",
  `away_parentOrg_name` = "character",
  `away_league_id` = "numeric",
  `away_league_name` = "character",
  `batting_team` = "character",
  `fielding_team` = "character",
  `last.pitch.of.ab` = "character",
  `details.type.code` = "character",
  `details.type.description` = "character",
  `pitchData.startSpeed` = "numeric",
  `pitchData.endSpeed` = "numeric",
  `pitchData.zone` = "numeric",
  `pitchData.typeConfidence` = "numeric",
  `pitchData.plateTime` = "numeric",
  `pitchData.extension` = "numeric",
  `pitchData.coordinates.aY` = "numeric",
  `pitchData.coordinates.aZ` = "numeric",
  `pitchData.coordinates.pfxX` = "numeric",
  `pitchData.coordinates.pfxZ` = "numeric",
  `pitchData.coordinates.pX` = "numeric",
  `pitchData.coordinates.pZ` = "numeric",
  `pitchData.coordinates.vX0` = "numeric",
  `pitchData.coordinates.vY0` = "numeric",
  `pitchData.coordinates.vZ0` = "numeric",
  `pitchData.coordinates.x0` = "numeric",
  `pitchData.coordinates.y0` = "numeric",
  `pitchData.coordinates.z0` = "numeric",
  `pitchData.coordinates.aX` = "numeric",
  `pitchData.breaks.breakAngle` = "numeric",
  `pitchData.breaks.breakLength` = "numeric",
  `pitchData.breaks.breakY` = "numeric",
  `pitchData.breaks.spinRate` = "numeric",
  `pitchData.breaks.spinDirection` = "numeric",
  `hitData.launchSpeed` = "numeric",
  `hitData.launchAngle` = "numeric",
  `hitData.totalDistance` = "numeric",
  `injuryType` = "character",
  `umpire.id` = "numeric",
  `details.isOut` = "logical",
  `pitchData.breaks.breakVertical` = "numeric",
  `pitchData.breaks.breakVerticalInduced` = "numeric",
  `pitchData.breaks.breakHorizontal` = "numeric",
  `details.disengagementNum` = "numeric",
  `isBaseRunningPlay` = "logical",
  `isSubstitution` = "logical",
  `replacedPlayer.id` = "numeric",
  `result.isOut` = "logical",
  `about.isTopInning` = "logical",
  `matchup.postOnFirst.id` = "numeric",
  `matchup.postOnFirst.fullName` = "character",
  `matchup.postOnSecond.id` = "numeric",
  `matchup.postOnSecond.fullName` = "character",
  `matchup.postOnThird.id` = "numeric",
  `matchup.postOnThird.fullName` = "character",
  `pitchData.strikeZoneWidth` = "numeric",
  `pitchData.strikeZoneDepth` = "numeric",
  `reviewDetails.isOverturned.x` = "logical",
  `reviewDetails.reviewType.x` = "character",
  `reviewDetails.challengeTeamId.x` = "numeric",
  `reviewDetails.player.id.x` = "numeric",
  `reviewDetails.player.fullName.x` = "character",
  `reviewDetails.isOverturned.y` = "logical",
  `reviewDetails.reviewType.y` = "character",
  `reviewDetails.challengeTeamId.y` = "numeric",
  `reviewDetails.player.id.y` = "numeric",
  `reviewDetails.player.fullName.y` = "character",
  `reviewDetails.isOverturned` = "logical",
  `reviewDetails.inProgress` = "logical",
  `reviewDetails.reviewType` = "character",
  `reviewDetails.challengeTeamId` = "numeric",
  `reviewDetails.player.id` = "numeric",
  `reviewDetails.player.fullName` = "character",
  `matchup.batter.nameSlug` = "character",
  `matchup.pitcher.nameSlug` = "character",
  `matchup.postOnFirst.nameSlug` = "character",
  `matchup.postOnSecond.nameSlug` = "character",
  `matchup.postOnThird.nameSlug` = "character",
  `base` = "character",
  `details.violation.description` = "character",
  `details.violation.player.id` = "numeric",
  `details.violation.player.fullName` = "character"
)

conform <- function(df) {
  for (m in setdiff(names(col_spec), names(df))) df[[m]] <- NA
  df <- df[names(col_spec)]
  for (nm in names(col_spec)) {
    df[[nm]] <- switch(col_spec[[nm]],
                       character = as.character(df[[nm]]),
                       numeric   = as.numeric(df[[nm]]),
                       logical   = as.logical(df[[nm]]))
  }
  df
}

# ---- 1. Team lookup (level / league / parent org), like gameData.teams --
get_teams <- function() {
  resp <- request("https://statsapi.mlb.com/api/v1/teams") |>
    req_user_agent(ua) |>
    req_url_query(sportIds = paste(sport_ids, collapse = ","),
                  season = substr(start_date, 1, 4)) |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_json(simplifyVector = FALSE)
  
  map_dfr(resp$teams, function(t) {
    tibble(
      team_id           = pluck(t, "id", .default = NA),
      level_id          = pluck(t, "sport", "id", .default = NA),
      level_name        = pluck(t, "sport", "name", .default = NA),
      parentOrg_id      = pluck(t, "parentOrgId", .default = NA),
      parentOrg_name    = pluck(t, "parentOrgName", .default = NA),
      league_id         = pluck(t, "league", "id", .default = NA),
      league_name       = pluck(t, "league", "name", .default = NA)
    )
  })
}

# ---- 2. Schedule: all final games + team metadata -----------------------
get_schedule <- function(sport_id) {
  resp <- request("https://statsapi.mlb.com/api/v1/schedule") |>
    req_user_agent(ua) |>
    req_url_query(
      sportId   = sport_id,
      startDate = start_date,
      endDate   = end_date,
      gameType  = paste(game_types, collapse = ",")
    ) |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_json(simplifyVector = FALSE)
  
  map_dfr(resp$dates, function(d) {
    map_dfr(d$games, function(g) {
      tibble(
        game_pk      = g$gamePk,
        # baseballr uses the UTC date of gameData.datetime.dateTime
        game_date    = substr(g$gameDate, 1, 10),
        state        = g$status$abstractGameState,
        home_team    = g$teams$home$team$name,
        home_team_id = g$teams$home$team$id,
        away_team    = g$teams$away$team$name,
        away_team_id = g$teams$away$team$id
      )
    })
  })
}

message("Fetching teams + schedules...")
teams_lu <- get_teams()
home_lu  <- rename_with(teams_lu, ~ paste0("home_", .x))   # home_team_id, home_level_id, ...
away_lu  <- rename_with(teams_lu, ~ paste0("away_", .x))

sched <- map_dfr(sport_ids, get_schedule) |>
  filter(state == "Final") |>
  distinct(game_pk, .keep_all = TRUE) |>
  left_join(home_lu, by = "home_team_id") |>
  left_join(away_lu, by = "away_team_id")
message(nrow(sched), " final games found.")

meta_cols <- c("home_team", "home_level_id", "home_level_name",
               "home_parentOrg_id", "home_parentOrg_name",
               "home_league_id", "home_league_name",
               "away_team", "away_level_id", "away_level_name",
               "away_parentOrg_id", "away_parentOrg_name",
               "away_league_id", "away_league_name")

done_pks <- if (file.exists(done_file)) readRDS(done_file) else integer(0)
todo <- sched |> filter(!game_pk %in% done_pks)
message(nrow(todo), " games left to download.")

# ---- 3. Parser: mirrors baseballr::mlb_pbp() on the playByPlay payload --
parse_game <- function(json_txt, m) {
  payload   <- jsonlite::fromJSON(json_txt, flatten = TRUE)
  all_plays <- payload$allPlays
  if (is.null(all_plays) || NROW(all_plays) == 0) return(NULL)
  
  # play events (pitches + pickoffs, substitutions, etc.), tied to at-bats by position
  play_events <- all_plays$playEvents
  names(play_events) <- as.character(seq_along(play_events))
  plays <- bind_rows(play_events, .id = "ab_row")
  if (nrow(plays) == 0) return(NULL)
  
  # at-bat-level columns (drop list columns, as baseballr does)
  at_bats <- all_plays
  at_bats$ab_row <- as.character(seq_len(nrow(at_bats)))
  list_cols <- names(at_bats)[map_lgl(at_bats, ~ identical(class(.x), "list"))]
  at_bats <- at_bats[setdiff(names(at_bats), list_cols)]
  
  pbp <- plays |>
    left_join(at_bats, by = "ab_row") |>
    select(-any_of(c("ab_row", "playEndTime")))
  
  pbp$game_pk   <- m$game_pk
  pbp$game_date <- m$game_date
  for (nm in meta_cols) pbp[[nm]] <- m[[nm]]
  pbp$atBatIndex <- as.character(pbp$atBatIndex)
  
  pbp <- pbp |>
    mutate(
      batting_team  = if_else(about.halfInning == "bottom", home_team, away_team),
      fielding_team = if_else(about.halfInning == "bottom", away_team, home_team)
    ) |>
    rename(any_of(c(
      count.balls.start   = "count.balls.x",
      count.strikes.start = "count.strikes.x",
      count.outs.start    = "count.outs.x",
      count.balls.end     = "count.balls.y",
      count.strikes.end   = "count.strikes.y",
      count.outs.end      = "count.outs.y"
    ))) |>
    group_by(atBatIndex) |>
    arrange(index, .by_group = TRUE) |>
    mutate(
      # baseballr: pre-pitch count = previous event's post-event count (0-0 for first event)
      count.balls.start   = lag(count.balls.start, default = 0),
      count.strikes.start = lag(count.strikes.start, default = 0),
      # na.rm = TRUE so one non-pitch event doesn't blank the whole at-bat
      last.pitch.of.ab = ifelse(pitchNumber == suppressWarnings(max(pitchNumber, na.rm = TRUE)),
                                "true", "false")
    ) |>
    ungroup() |>
    arrange(as.numeric(atBatIndex), index)
  
  extras <- setdiff(names(pbp), names(col_spec))
  out <- conform(pbp)
  attr(out, "extras") <- extras
  out
}

# ---- 4. Download in parallel batches -----------------------------------
make_req <- function(pk) {
  request(sprintf("https://statsapi.mlb.com/api/v1/game/%s/playByPlay", pk)) |>
    req_user_agent(ua) |>
    req_retry(max_tries = 3, backoff = ~ 2) |>
    req_error(is_error = \(r) FALSE)   # handle failures ourselves
}

safe_parse <- function(json_txt, m) {
  tryCatch(parse_game(json_txt, m),
           error = function(e) {
             message("  parse failed for game_pk ", m$game_pk, ": ", conditionMessage(e))
             NULL
           })
}

plan(multisession, workers = parse_workers)
message("Parsing with ", parse_workers, " workers.")
furo <- furrr_options(
  packages = c("dplyr", "purrr", "jsonlite"),
  globals  = c("parse_game", "safe_parse", "conform", "col_spec", "meta_cols"),
  seed     = NULL
)

batches <- split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / batch_size))

for (b in seq_along(batches)) {
  meta <- todo[batches[[b]], ]
  message(sprintf("Batch %d/%d (%d games)", b, length(batches), nrow(meta)))
  
  t_dl <- system.time({
    resps <- req_perform_parallel(
      map(meta$game_pk, make_req),
      max_active = max_active,
      on_error   = "continue",
      progress   = TRUE
    )
  })[["elapsed"]]
  
  ok <- map_lgl(resps, \(r) inherits(r, "httr2_response") && resp_status(r) == 200)
  if (any(!ok)) message("  ", sum(!ok), " failed; they will be retried on next run.")
  
  t_parse <- system.time({
    meta_ok <- split(meta[ok, ], seq_len(sum(ok)))
    bodies  <- map_chr(resps[ok], resp_body_string)   # raw JSON text, shipped to workers
    parsed  <- future_map2(bodies, meta_ok, safe_parse, .options = furo)
    batch_df <- bind_rows(parsed)
  })[["elapsed"]]
  
  extras <- unique(unlist(map(parsed, \(p) attr(p, "extras"))))
  if (length(extras)) message("  columns not in schema (dropped): ", paste(extras, collapse = ", "))
  message(sprintf("  download: %.1fs | parse: %.1fs | rows: %d", t_dl, t_parse, nrow(batch_df)))
  
  if (nrow(batch_df) > 0) {
    write_parquet(batch_df, file.path(out_dir, sprintf("batch_%04d_%s.parquet", b, format(Sys.time(), "%H%M%S"))))
  }
  
  done_pks <- union(done_pks, meta$game_pk[ok])
  saveRDS(done_pks, done_file)
}

plan(sequential)

# ---- 5. Load everything ------------------------------------------------
milb <- open_dataset(out_dir) |> collect()