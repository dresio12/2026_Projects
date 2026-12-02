# =============================================================================
# 2026 MiLB catcher ABS challenges: analysis + infographics
#   1. Org ranking graphic        -> catcher_challenges_by_org.png
#   2. Top / bottom 10 catchers   -> top_bottom_catchers.png
#
# Run top to bottom. Sections: setup, data, tables, cutoff, assets, graphics.
# =============================================================================


# ---- 0. Setup ---------------------------------------------------------------

library(tidyverse)   # dplyr, purrr, stringr, ggplot2, ...
library(arrow)       # open_dataset()
library(scales)      # percent()
library(ggimage)     # geom_image()
library(rsvg)        # SVG logos -> PNG
library(magick)      # white circle behind logos
library(ragg)        # clean image export

# Config
data_dir           <- "milb_2026"   # folder of parquet batches
target_reliability <- 0.25          # how reliable a catcher's rate must be to "qualify"
min_n              <- 10            # light floor, only used by the optional shrinkage table
n_show             <- 10            # rows in each top / bottom list
mlb_levels         <- c(`11` = "AAA", `14` = "A")   # home_level_id -> label

dir.create("logos",     showWarnings = FALSE)
dir.create("headshots", showWarnings = FALSE)


# ---- 1. Load challenge data -------------------------------------------------

ds <- open_dataset(data_dir, unify_schemas = TRUE)

# Only plays that involved a review
milb <- ds |>
  filter(details.hasReview == TRUE | about.hasReview == TRUE) |>
  collect()

# One row per challenge. A challenge either happened mid at-bat (the reviewed
# event itself) or ended the at-bat (the last event of the at-bat).
challenges <- bind_rows(
  milb |>
    filter(details.hasReview == TRUE) |>
    mutate(challenge_type = "mid_at_bat"),
  
  milb |>
    filter(about.hasReview == TRUE,
           str_detect(result.description, "challenged")) |>
    group_by(game_pk, atBatIndex) |>
    filter(index == max(index)) |>
    ungroup() |>
    mutate(challenge_type = "ended_at_bat")
) |>
  distinct(game_pk, atBatIndex, index, .keep_all = TRUE)

# Challenger, id and outcome. Mid at-bat challenges store review info in the
# event-level (.x) columns; at-bat-ending ones in the at-bat-level (.y) columns.
# The un-suffixed column is used when only one side had review data in a game.
challenges <- challenges |>
  mutate(
    challenging_player = case_when(
      challenge_type == "mid_at_bat"   ~ coalesce(reviewDetails.player.fullName.x,
                                                  reviewDetails.player.fullName),
      challenge_type == "ended_at_bat" ~ coalesce(reviewDetails.player.fullName.y,
                                                  reviewDetails.player.fullName)
    ),
    challenger_id = case_when(
      challenge_type == "mid_at_bat"   ~ coalesce(reviewDetails.player.id.x,
                                                  reviewDetails.player.id),
      challenge_type == "ended_at_bat" ~ coalesce(reviewDetails.player.id.y,
                                                  reviewDetails.player.id)
    ),
    overturned = case_when(
      challenge_type == "mid_at_bat"   ~ coalesce(reviewDetails.isOverturned.x,
                                                  reviewDetails.isOverturned),
      challenge_type == "ended_at_bat" ~ coalesce(reviewDetails.isOverturned.y,
                                                  reviewDetails.isOverturned)
    )
  )

# Keep ball/strike challenges only (review type "MJ"): every populated review
# type must be MJ, and at least one must be populated.
rt_cols <- c("reviewDetails.reviewType.x",
             "reviewDetails.reviewType",
             "reviewDetails.reviewType.y")

challenges <- challenges |>
  filter(
    if_all(all_of(rt_cols), ~ is.na(.x) | .x == "MJ"),
    if_any(all_of(rt_cols), ~ !is.na(.x))
  )

# One row is known to be missing a challenger name (verified manually).
# Stop if that ever changes so a wrong name is never filled in silently.
n_missing_name <- sum(is.na(challenges$challenging_player))
if (n_missing_name > 1) {
  stop(n_missing_name, " challenges are missing a challenger name; inspect them ",
       "before filling any in.")
}
if (n_missing_name == 1) {
  challenges$challenging_player[is.na(challenges$challenging_player)] <- "Endy Rodríguez"
  message("Filled 1 missing challenger name with Endy Rodríguez.")
}

# Team, role and organization of the challenger. Catchers are defensive
# challengers, so anyone who isn't the batter or pitcher of record counts.
challenges <- challenges |>
  mutate(
    challenging_team = ifelse(challenging_player == matchup.batter.fullName,
                              batting_team, fielding_team),
    is_catcher       = !(challenging_player == matchup.batter.fullName |
                           challenging_player == matchup.pitcher.fullName),
    parent_org       = ifelse(challenging_team == home_team,
                              home_parentOrg_name, away_parentOrg_name),
    parent_org_id    = ifelse(challenging_team == home_team,
                              home_parentOrg_id, away_parentOrg_id)
  )

# Challenges with a known outcome: every rate below is computed from these so
# numerators and denominators always match.
chal_known <- challenges |> filter(!is.na(overturned))
message(nrow(challenges) - nrow(chal_known),
        " challenges have no recorded outcome and are excluded from rates.")


# ---- 2. Performance tables ----------------------------------------------------

# Organizations, all challengers
org_performance_total <- chal_known |>
  group_by(parent_org) |>
  summarise(n_challenges = n(),
            n_overturned = sum(overturned),
            success_rate = mean(overturned),
            .groups = "drop") |>
  arrange(desc(success_rate))

# Organizations, catchers only
org_performance_c <- chal_known |>
  filter(is_catcher) |>
  group_by(parent_org) |>
  summarise(n_challenges = n(),
            n_overturned = sum(overturned),
            success_rate = mean(overturned),
            .groups = "drop") |>
  arrange(desc(success_rate))

# Individual catchers (one row per catcher / org)
c_performance_indiv <- chal_known |>
  filter(is_catcher) |>
  group_by(challenging_player, parent_org) |>
  summarise(n_challenges = n(),
            n_overturned = sum(overturned),
            success_rate = n_overturned / n_challenges,
            .groups = "drop")

# Season-long, one row per catcher regardless of org
c_performance_season <- chal_known |>
  filter(is_catcher) |>
  group_by(challenging_player) |>
  summarise(n_challenges = n(),
            n_overturned = sum(overturned),
            success_rate = n_overturned / n_challenges,
            .groups = "drop")

# Catchers by level, plus a check on whether AAA and Single-A differ
level_rates <- chal_known |>
  filter(is_catcher) |>
  mutate(level = recode(as.character(home_level_id), !!!mlb_levels)) |>
  group_by(level) |>
  summarise(n_challenges = n(),
            n_overturned = sum(overturned),
            success_rate = mean(overturned),
            .groups = "drop")

lv       <- level_rates |> filter(level %in% mlb_levels)
level_p  <- prop.test(lv$n_overturned, lv$n_challenges)$p.value
aaa_rate <- lv$success_rate[lv$level == "AAA"]
a_rate   <- lv$success_rate[lv$level == "A"]
message(sprintf("AAA vs Single-A overturn rate difference: p = %.3f", level_p))

# Overall catcher rate: the reference line on the org graphic
league_rate <- sum(c_performance_indiv$n_overturned) /
  sum(c_performance_indiv$n_challenges)


# ---- 3. Qualified-catcher cutoff ---------------------------------------------
# Estimate how much real skill varies between catchers, then convert that into
# a minimum number of challenges (reliability = n / (n + k)).

p_bar   <- league_rate
v_obs   <- weighted.mean((c_performance_season$success_rate - p_bar)^2,
                         c_performance_season$n_challenges)           # observed spread
v_noise <- weighted.mean(p_bar * (1 - p_bar) / c_performance_season$n_challenges,
                         c_performance_season$n_challenges)           # spread from luck alone
tau2    <- v_obs - v_noise                                            # real skill variance

if (tau2 <= 0) stop("Little or no detectable skill variance between catchers; any ranking is mostly noise.")

k <- p_bar * (1 - p_bar) / tau2 - 1   # prior strength: challenges for 50% reliability

# What each reliability target would mean
print(
  tibble(reliability = c(.25, .3, .7),
         qualified_n = ceiling(k * reliability / (1 - reliability))) |>
    mutate(n_catchers = sapply(qualified_n, \(q) sum(c_performance_season$n_challenges >= q)))
)

qualified_n <- ceiling(k * target_reliability / (1 - target_reliability))
message("Qualified cutoff: ", qualified_n, " challenges")

# Qualified catchers, ranked by raw success rate
catchers     <- c_performance_season |> filter(n_challenges >= qualified_n)  # season-long: top/bottom lists
catchers_org <- c_performance_indiv  |> filter(n_challenges >= qualified_n)  # within-org: org graphic callouts

# Most common affiliate per catcher / org (shown in the org graphic)
affil <- chal_known |>
  filter(is_catcher) |>
  count(challenging_player, parent_org, challenging_team) |>
  group_by(challenging_player, parent_org) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(challenging_player, parent_org, affiliate = challenging_team)

# OPTIONAL: shrinkage-adjusted rankings (not used by the graphics below).
# Pulls small samples toward the league rate so luck can't top the list.
catchers_shrunk <- c_performance_indiv |>
  left_join(affil, by = c("challenging_player", "parent_org")) |>
  mutate(shrunk_rate = (n_overturned + p_bar * k) / (n_challenges + k),
         reliability = n_challenges / (n_challenges + k),
         raw_rate    = success_rate) |>
  filter(n_challenges >= min_n) |>
  arrange(desc(shrunk_rate)) |>
  mutate(rank = row_number())


# ---- 4. Shared assets: logos, headshots, white circle ---------------------------

# Org logo: download the MLB SVG once and convert to PNG
get_logo <- function(id) {
  if (is.na(id)) return(NA_character_)
  f <- file.path("logos", paste0(id, ".png"))
  if (!file.exists(f)) {
    tryCatch(rsvg_png(sprintf("https://www.mlbstatic.com/team-logos/%s.svg", id), f, width = 600),
             error = function(e) message("logo failed for org id ", id))
  }
  if (file.exists(f)) f else NA_character_
}

# Player headshot: MiLB photo, falling back to the MLB headshot. Cached on disk,
# so delete the headshots folder if you change the URLs.
get_headshot <- function(id) {
  if (is.na(id)) return(NA_character_)
  id     <- as.integer(id)
  f_milb <- file.path("headshots", paste0(id, "_milb.png"))
  f_mlb  <- file.path("headshots", paste0(id, "_mlb.png"))
  
  try_dl <- function(url, f) {
    ok <- tryCatch(download.file(url, f, mode = "wb", quiet = TRUE) == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    ok <- isTRUE(ok) && file.exists(f) && file.size(f) > 0
    if (!ok && file.exists(f)) file.remove(f)
    ok
  }
  
  milb_url <- sprintf(
    "https://img.mlbstatic.com/mlb-photos/image/upload/c_fill,g_auto,w_360/v1/people/%d/headshot/milb/current",
    id
  )
  mlb_url  <- sprintf(paste0("https://img.mlbstatic.com/mlb-photos/image/upload/",
                             "d_people:generic:headshot:67:current.png/w_360,q_auto:best/",
                             "v1/people/%d/headshot/67/current"), id)
  
  if (file.exists(f_milb) && file.size(f_milb) > 0) return(f_milb)
  if (try_dl(milb_url, f_milb))                       return(f_milb)
  if (file.exists(f_mlb)  && file.size(f_mlb)  > 0)  return(f_mlb)
  if (try_dl(mlb_url, f_mlb))                         return(f_mlb)
  NA_character_
}

# White circle that sits behind each logo so dark logos stand out
white_circle <- "logos/white_circle.png"
if (!file.exists(white_circle)) {
  px   <- 300
  circ <- image_draw(image_blank(px, px))
  symbols(px / 2, px / 2, circles = px / 2 - 2, add = TRUE,
          inches = FALSE, bg = "white", fg = "white")
  dev.off()
  image_write(circ, white_circle, format = "png")
}

# Org id lookup (for the org graphic's logos)
org_ids <- chal_known |>
  filter(!is.na(parent_org_id)) |>
  distinct(parent_org, parent_org_id) |>
  group_by(parent_org) |>
  slice(1) |>
  ungroup()

panel_cols <- c("TOP 10" = "#8B0000", "BOTTOM 10" = "#3b82c4")   # header bars
text_cols  <- c("TOP 10" = "#ff6b6b", "BOTTOM 10" = "#6aa9e8")   # lighter, for rate text on dark rows


# ---- 5. Graphic 1: success rate by organization ----------------------------------

# Top qualified catcher per org, by raw rate (shown under each org's bar)
top_catcher <- catchers_org |>
  left_join(affil, by = c("challenging_player", "parent_org")) |>
  arrange(desc(success_rate), desc(n_challenges)) |>
  group_by(parent_org) |>
  slice(1) |>
  ungroup() |>
  transmute(parent_org,
            top_label = sprintf("Top: %s (%s)  %s (%d/%d)",
                                challenging_player, affiliate,
                                percent(success_rate, accuracy = 1),
                                n_overturned, n_challenges))

org_df <- c_performance_indiv |>
  group_by(parent_org) |>
  summarise(n_chal = sum(n_challenges),
            rate   = sum(n_overturned) / sum(n_challenges),
            .groups = "drop") |>
  left_join(org_ids,     by = "parent_org") |>
  left_join(top_catcher, by = "parent_org") |>
  arrange(desc(rate)) |>
  mutate(rank      = row_number(),
         top_label = coalesce(top_label, "No qualified catcher"),
         logo      = map_chr(parent_org_id, get_logo))

# Diverging fill, Statcast-style: blue = below league average, gray = at average, red = above
rate_lim <- max(abs(org_df$rate - league_rate))

scale_rate_fill <- scale_fill_gradient2(
  low      = "#3b82c4",     # cold
  mid      = "#6b7b8c",     # gray, dark enough for the white numbers
  high     = "#8B0000",     # hot
  midpoint = league_rate,
  limits   = league_rate + c(-rate_lim, rate_lim),
  guide    = "none"
)

# Layout: ranks 1-15 on the left, 16-30 on the right
bar_x0   <- 0.17
bar_w    <- 0.78
max_rate <- ceiling(max(org_df$rate) * 20) / 20     # round up to nearest 5%

org_plot_df <- org_df |>
  mutate(
    panel   = factor(if_else(rank <= 15, "1-15", "16-30"), levels = c("1-15", "16-30")),
    row     = ((rank - 1) %% 15) + 1,
    y       = 16 - row,
    bar_end = bar_x0 + rate / max_rate * bar_w
  )

league_x <- bar_x0 + league_rate / max_rate * bar_w

# Caption note on the AAA / Single-A comparison; wording follows the test result
level_note <- if (level_p > 0.05) {
  sprintf("AAA and Single-A overturn rates are statistically similar (%s vs. %s).",
          percent(aaa_rate, accuracy = 0.1), percent(a_rate, accuracy = 0.1))
} else {
  sprintf("AAA and Single-A overturn rates differ (%s vs. %s); the dashed line combines both.",
          percent(aaa_rate, accuracy = 0.1), percent(a_rate, accuracy = 0.1))
}

p_org <- ggplot(org_plot_df) +
  geom_vline(xintercept = league_x, linetype = "dashed", colour = "grey55") +
  geom_rect(aes(xmin = bar_x0, xmax = bar_end, ymin = y - 0.05, ymax = y + 0.35, fill = rate)) +
  geom_text(aes(x = 0.04, y = y + 0.15, label = rank),
            colour = "white", fontface = "bold", size = 6) +
  geom_image(aes(x = 0.11, y = y + 0.15), image = white_circle, size = 0.0625) +
  geom_image(aes(x = 0.11, y = y + 0.15, image = logo), size = 0.035) +
  geom_text(aes(x = bar_end - 0.01, y = y + 0.15, label = percent(rate, accuracy = 0.1)),
            hjust = 1, colour = "white", fontface = "bold", size = 4) +
  geom_text(aes(x = bar_x0, y = y - 0.24, label = top_label),
            hjust = 0, colour = "grey80", size = 3.2) +
  facet_wrap(~ panel, nrow = 1) +
  scale_rate_fill +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.5, 15.6), expand = FALSE) +
  labs(
    title    = "2026 Minor League ABS Challenges: Catcher Success Rate by Organization",
    subtitle = sprintf("Dashed line = combined AAA and Single-A average (%s). Red = above average, blue = below.",
                       percent(league_rate, accuracy = 0.1)),
    caption  = paste0(
      sprintf("Top catcher = highest overturn rate among catchers with at least %d challenges.", qualified_n),
      "\n", level_note,
      "\nData: MLB Stats API"
    )
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#10161d", colour = NA),
    plot.title      = element_text(colour = "white", face = "bold", size = 16, hjust = 0.5,
                                   margin = margin(t = 12, b = 4)),
    plot.subtitle   = element_text(colour = "grey75", size = 9, hjust = 0.5, margin = margin(b = 10)),
    plot.caption    = element_text(colour = "grey60", size = 8, hjust = 0.5, lineheight = 1.1,
                                   margin = margin(t = 8, b = 8)),
    strip.text      = element_blank(),
    panel.spacing.x = unit(0.6, "cm")
  )

p_org
ggsave("catcher_challenges_by_org.png", p_org, width = 14.5, height = 11, dpi = 300,
       device = ragg::agg_png)


# ---- 6. Graphic 2: top and bottom catchers --------------------------------------

# The lists use season-long totals, so a catcher who changed orgs is one row.
# He gets ONE org (logo) and affiliate label, chosen by team_rule:
#   "most"   = org where he made the most challenges
#   "latest" = org of his most recent challenge
team_rule <- "most"

org_pick <- chal_known |>
  filter(is_catcher) |>
  group_by(challenging_player, parent_org, parent_org_id) |>
  summarise(n_chal = n(), last_game = max(game_date), .groups = "drop") |>
  group_by(challenging_player) |>
  mutate(n_orgs     = n(),
         pick_score = if (team_rule == "latest") rank(last_game, ties.method = "first") else n_chal) |>
  slice_max(pick_score, n = 1, with_ties = FALSE) |>
  ungroup()

# affiliate = his most recent affiliate within the chosen org
aff_pick <- chal_known |>
  filter(is_catcher) |>
  group_by(challenging_player, parent_org, challenging_team) |>
  summarise(last_game = max(game_date), .groups = "drop") |>
  group_by(challenging_player, parent_org) |>
  slice_max(last_game, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(challenging_player, parent_org, affiliate = challenging_team)

player_team <- org_pick |>
  left_join(aff_pick, by = c("challenging_player", "parent_org")) |>
  select(challenging_player, parent_org, parent_org_id, affiliate, n_orgs)

# MLB person id for headshots
player_id_lu <- challenges |>
  filter(is_catcher, !is.na(challenger_id)) |>
  count(challenging_player, challenger_id) |>
  group_by(challenging_player) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(-n)

# Qualified catchers (season totals) ranked best to worst
ranked <- catchers |>
  left_join(player_team,  by = "challenging_player") |>
  left_join(player_id_lu, by = "challenging_player") |>
  arrange(desc(success_rate), desc(n_challenges)) |>
  mutate(overall_rank = row_number(),
         # flag catchers whose totals include another org, e.g. "Worcester Red Sox +1"
         affiliate = if_else(n_orgs > 1, paste0(affiliate, " +", n_orgs - 1), affiliate))

N <- nrow(ranked)

top_n_df    <- ranked |> slice_head(n = n_show) |> mutate(panel = "TOP 10")
bottom_n_df <- ranked |> arrange(desc(overall_rank)) |> slice_head(n = n_show) |>
  mutate(panel = "BOTTOM 10")        # worst first, so row 1 = lowest rate

tb_plot_df <- bind_rows(top_n_df, bottom_n_df) |>
  group_by(panel) |>
  mutate(row = row_number()) |>
  ungroup() |>
  mutate(
    panel     = factor(panel, levels = c("TOP 10", "BOTTOM 10")),
    y         = n_show + 1 - row,
    headshot  = map_chr(challenger_id, get_headshot),
    logo      = map_chr(parent_org_id, get_logo),
    bg_circle = white_circle,
    rate_lab  = percent(success_rate, accuracy = 0.1),
    n_lab     = sprintf("%d of %d", n_overturned, n_challenges)
  )

# Headshot source check: how many came from the MiLB URL vs the MLB fallback
tb_plot_df |>
  mutate(source = if_else(str_detect(headshot, "_mlb\\.png$"), "MLB fallback", "MiLB")) |>
  count(source)

tb_plot_df |>
  filter(str_detect(headshot, "_mlb\\.png$")) |>
  select(challenging_player, challenger_id)

# Header bars, styled as one more row at the top of each list
header_df <- tibble(
  panel = factor(c("TOP 10", "BOTTOM 10"), levels = c("TOP 10", "BOTTOM 10")),
  label = c("TOP 10", "BOTTOM 10"),
  y     = n_show + 1
)

# Only mention multi-org totals if someone in the lists actually has them
multi_org_note <- if (any(tb_plot_df$n_orgs > 1)) {
  "+N = also challenged for N other org(s); rates are season totals.\n"
} else ""

p_tb <- ggplot(tb_plot_df) +
  # header bars
  geom_rect(data = header_df,
            aes(xmin = 0.01, xmax = 0.99, ymin = y - 0.45, ymax = y + 0.45, fill = panel)) +
  geom_text(data = header_df, aes(x = 0.5, y = y, label = label),
            colour = "white", fontface = "bold", size = 8) +
  # rows: background, position (1-10 in both lists), photo, name / affiliate, rate / sample, logo
  geom_rect(aes(xmin = 0.01, xmax = 0.99, ymin = y - 0.45, ymax = y + 0.45), fill = "#1a232d") +
  geom_text(aes(x = 0.045, y = y, label = row),
            colour = "white", fontface = "bold", size = 6) +
  geom_image(aes(x = 0.15, y = y, image = headshot), size = 0.052) +
  geom_text(aes(x = 0.25, y = y + 0.12, label = challenging_player),
            hjust = 0, colour = "white", fontface = "bold", size = 4.6) +
  geom_text(aes(x = 0.25, y = y - 0.22, label = affiliate),
            hjust = 0, colour = "grey70", size = 3.3) +
  geom_text(aes(x = 0.70, y = y + 0.10, label = rate_lab, colour = panel),
            fontface = "bold", size = 6.5) +
  geom_text(aes(x = 0.70, y = y - 0.25, label = n_lab), colour = "grey65", size = 3.1) +
  geom_image(aes(x = 0.90, y = y, image = bg_circle), size = 0.078) +   # white circle behind logo
  geom_image(aes(x = 0.90, y = y, image = logo),      size = 0.042) +
  facet_wrap(~ panel, nrow = 1) +
  scale_colour_manual(values = text_cols, guide = "none") +
  scale_fill_manual(values = panel_cols, guide = "none") +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.5, n_show + 1.5), expand = FALSE) +
  labs(
    title    = "Best and Worst Catchers at ABS Challenges",
    subtitle = sprintf("2026 MiLB Overturn Rate  |  Minimum %d Challenges", qualified_n),
    caption  = paste0("Success rate = share of challenges overturned. Bottom 10 counts up from the lowest rate (1 = worst).\n",
                      multi_org_note,
                      "Small samples are noisy. Data: MLB Stats API")
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#10161d", colour = NA),
    plot.title      = element_text(colour = "white", face = "bold", size = 24, hjust = 0.5,
                                   margin = margin(t = 18, b = 4)),
    plot.subtitle   = element_text(colour = "grey75", size = 12, hjust = 0.5, margin = margin(b = 14)),
    plot.caption    = element_text(colour = "grey60", size = 9, hjust = 0.5, lineheight = 1.1,
                                   margin = margin(t = 10, b = 14)),
    strip.text      = element_blank(),
    panel.spacing.x = unit(0.5, "cm"),
    plot.margin     = margin(l = 14, r = 14)
  )

p_tb
ggsave("top_bottom_catchers.png", p_tb, width = 11, height = 10.5, dpi = 300,
       device = ragg::agg_png)