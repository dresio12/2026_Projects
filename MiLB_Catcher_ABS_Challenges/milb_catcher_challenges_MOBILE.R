# =============================================================================
# Mobile-friendly exports (1080 x 1350 px, 4:5) for LinkedIn / X
# Run AFTER catcher_challenges.R: it uses tb_plot_df, org_df, panel_cols,
# league_rate, qualified_n, level_note and white_circle from that script.
#
# Outputs:
#   mobile_top_10.png, mobile_bottom_10.png
#   mobile_org_1_10.png, mobile_org_11_20.png, mobile_org_21_30.png
#
# Sizing: canvas is 6 x 7.5 in at 180 dpi = 1080 x 1350 px. At that scale,
# 1 mm of geom_text size ~ 7 px of text height, so size 4 ~ 28 px (the smallest
# text that stays readable on a ~390 px wide phone screen).
# =============================================================================

img_w <- 6; img_h <- 7.5; img_dpi <- 450
slots <- 10                                   # rows per image
wrap  <- function(x, w = 70) stringr::str_wrap(x, w)

mobile_theme <- theme_void() +
  theme(
    plot.background = element_rect(fill = "#10161d", colour = NA),
    plot.title      = element_text(colour = "white", face = "bold", size = 21, hjust = 0.5,
                                   margin = margin(t = 22, b = 6)),
    plot.subtitle   = element_text(colour = "grey75", size = 13, hjust = 0.5,
                                   margin = margin(b = 16)),
    plot.caption    = element_text(colour = "grey60", size = 10, hjust = 0.5,
                                   lineheight = 1.15, margin = margin(t = 14, b = 18)),
    plot.margin     = margin(l = 16, r = 16)
  )

save_mobile <- function(p, file) {
  ggsave(file, p, width = img_w, height = img_h, dpi = img_dpi, device = ragg::agg_png)
  file
}

# ---- Top / bottom lists: one image each --------------------------------------

make_list_image <- function(panel_name, title, file) {
  d   <- tb_plot_df |>
    filter(panel == panel_name) |>
    mutate(y = slots + 1 - row)
  col <- panel_cols[[panel_name]]
  hdr <- tibble(y = slots + 1, label = paste(panel_name, "CATCHERS"))
  
  caption <- wrap(paste0(
    "Success rate = share of challenges overturned. ",
    if (panel_name == "BOTTOM 10") "1 = lowest rate. " else "",
    "Minimum ", qualified_n, " challenges. ",
    if (any(d$n_orgs > 1)) "+N = also challenged for N other org(s); rates are season totals. " else "",
    "Small samples are noisy. Data: MLB Stats API"
  ))
  
  p <- ggplot(d) +
    geom_rect(data = hdr, aes(xmin = 0.01, xmax = 0.99, ymin = y - 0.45, ymax = y + 0.45),
              fill = col) +
    geom_text(data = hdr, aes(x = 0.5, y = y, label = label),
              colour = "white", fontface = "bold", size = 7.3) +
    geom_rect(aes(xmin = 0.01, xmax = 0.99, ymin = y - 0.45, ymax = y + 0.45), fill = "#1a232d") +
    geom_text(aes(x = 0.055, y = y, label = row),
              colour = "white", fontface = "bold", size = 6.2) +
    geom_image(aes(x = 0.16, y = y, image = headshot), size = 0.051, use_cache = FALSE) +
    geom_text(aes(x = 0.23, y = y + 0.15, label = challenging_player),
              hjust = 0, colour = "white", fontface = "bold", size = 5.4) +
    geom_text(aes(x = 0.23, y = y - 0.22, label = affiliate),
              hjust = 0, colour = "grey72", size = 3.8) +
    geom_text(aes(x = 0.75, y = y + 0.12, label = rate_lab),
              colour = text_cols[[panel_name]], fontface = "bold", size = 7.6) +
    geom_text(aes(x = 0.75, y = y - 0.26, label = n_lab),
              colour = "grey68", size = 3.8) +
    geom_image(aes(x = 0.91, y = y, image = bg_circle), size = 0.075, use_cache = FALSE) +
    geom_image(aes(x = 0.91, y = y, image = logo),      size = 0.042, use_cache = FALSE) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0.5, slots + 1.5), expand = FALSE) +
    labs(title    = title,
         subtitle = "2026 MiLB ABS Challenge Overturn Rate",
         caption  = caption) +
    mobile_theme
  
  save_mobile(p, file)
}

make_list_image("TOP 10",    "Best Catchers at ABS Challenges",  "mobile_top_10.png")
make_list_image("BOTTOM 10", "Worst Catchers at ABS Challenges", "mobile_bottom_10.png")

# ---- Org ranking: three images of 10 orgs -------------------------------------

bar_x0   <- 0.25
bar_w    <- 0.71
max_rate <- ceiling(max(org_df$rate) * 20) / 20     # shared across all three images
league_x <- bar_x0 + league_rate / max_rate * bar_w
n_orgs   <- nrow(org_df)

make_org_image <- function(rank_from, rank_to, file) {
  d <- org_df |>
    filter(rank >= rank_from, rank <= rank_to) |>
    mutate(y       = slots + 1 - (rank - rank_from + 1),
           bar_end = bar_x0 + rate / max_rate * bar_w,
           above   = rate >= league_rate)
  
  caption <- wrap(paste0(
    "Red = above league average, blue = below. ",
    "Top catcher = highest overturn rate among catchers with at least ", qualified_n,
    " challenges. ", level_note, " Data: MLB Stats API"
  ))
  
  p <- ggplot(d) +
    geom_rect(aes(xmin = bar_x0, xmax = bar_end, ymin = y - 0.08, ymax = y + 0.38, fill = rate)) +
    # league-average marker: one short dashed segment per row, level with the bar only,
    # so it never runs through the label text underneath
    geom_segment(aes(x = league_x, xend = league_x, y = y - 0.12, yend = y + 0.42),
                 linetype = "dashed", colour = "grey75", linewidth = 0.5) +
    geom_text(aes(x = 0.055, y = y + 0.15, label = rank),
              colour = "white", fontface = "bold", size = 6.2) +
    geom_image(aes(x = 0.15, y = y + 0.15), image = white_circle, size = 0.075, use_cache = FALSE) +
    geom_image(aes(x = 0.15, y = y + 0.15, image = logo), size = 0.042, use_cache = FALSE) +
    geom_text(aes(x = bar_end - 0.015, y = y + 0.15, label = percent(rate, accuracy = 0.1)),
              hjust = 1, colour = "white", fontface = "bold", size = 6) +
    geom_text(aes(x = bar_x0, y = y - 0.25, label = top_label),
              hjust = 0, colour = "grey80", size = 3.9) +
    scale_rate_fill +
    coord_cartesian(xlim = c(0, 1), ylim = c(0.5, slots + 0.6), expand = FALSE) +
    labs(title    = "Catcher Success Rate by Org",
         subtitle = sprintf("Ranks %d-%d of %d  |  Dashed Line = Combined MiLB Average (%s)",
                            rank_from, min(rank_to, n_orgs), n_orgs,
                            percent(league_rate, accuracy = 0.1)),
         caption  = caption) +
    mobile_theme
  
  save_mobile(p, file)
}

make_org_image(1,  10, "mobile_org_1_10.png")
make_org_image(11, 20, "mobile_org_11_20.png")
make_org_image(21, 30, "mobile_org_21_30.png")

# ---- Phone preview ------------------------------------------------------------
# Shrinks an export to phone width so you can check readability at true scale.
# Open the result at 100% zoom: if you can't read it, a phone user can't either.
preview_phone <- function(path, width = 390) {
  out <- sub("\\.png$", "_phone.png", path)
  magick::image_read(path) |>
    magick::image_scale(as.character(width)) |>
    magick::image_write(out)
  out
}
# preview_phone("mobile_top_10.png")