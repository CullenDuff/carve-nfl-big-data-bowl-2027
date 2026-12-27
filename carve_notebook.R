# NFL Big Data Bowl 2027 - CARVE (Cuts At Rapid VElocity)
# One clean script that runs top to bottom. Sections become notebook cells on Kaggle.

# ---- 0. Setup --------------------------------------------------------------
suppressPackageStartupMessages({
  library(tidyverse)
  library(lme4)
  library(lmerTest)
  library(cowplot)   # used for the animated Figure 1
  library(ragg)      # clean figure files
})

# One path variable: Kaggle folder if it exists, otherwise the local data folder
kaggle_path <- "../input/competitions/nfl-big-data-bowl-2027/nfl-big-data-bowl-2027/"
path <- if (dir.exists(kaggle_path)) kaggle_path else "data/"

# ---- 1. Load data ----------------------------------------------------------
players <- read_csv(paste0(path, "players.csv"), show_col_types = FALSE)
combine <- read_csv(paste0(path, "combine_results.csv"), show_col_types = FALSE)
ctrack  <- read_csv(paste0(path, "combine_tracking.csv"), show_col_types = FALSE,
                    guess_max = 100000)

# ---- 2. CARVE --------------------------------------------------------------
# For every WR drill rep: turn = change in direction between frames (deg, wrapped to +/-180),
# lat = speed x turn rate (yd/s^2). Rep score = mean of the 5 hardest-cut frames (s > 2).
# Average reps within each drill, z-score within drill (drills with >= 10 WRs),
# average across drills, then re-scale so 1 = 1 SD above the average WR.
wr_ids <- players %>% filter(nfl_position == "WR") %>% pull(nfl_id)

carve <- ctrack %>%
  filter(entity_type == "PLAYER", nfl_id %in% wr_ids, drill_type == "SKILL_DRILLS_WR") %>%
  arrange(event_id, time) %>%
  group_by(event_id) %>%
  mutate(turn = ((dir - lag(dir) + 180) %% 360) - 180,
         lat  = s * abs(turn * pi / 180) / 0.1) %>%
  filter(s > 2, !is.na(lat)) %>%
  slice_max(lat, n = 5, with_ties = FALSE) %>%
  summarise(nfl_id = first(nfl_id), drill_name = first(drill_name),
            rep_carve = mean(lat), .groups = "drop") %>%
  group_by(nfl_id, drill_name) %>%
  summarise(drill_carve = mean(rep_carve), .groups = "drop") %>%
  group_by(drill_name) %>% filter(n() >= 10) %>%
  mutate(z = (drill_carve - mean(drill_carve)) / sd(drill_carve)) %>%
  ungroup()

carve_drills <- carve   # one row per receiver per drill (kept for the uncertainty bars in Figure 6)

carve <- carve_drills %>%
  group_by(nfl_id) %>%
  summarise(carve_raw = mean(z), n_drills = n(),
            carve_se_raw = sd(z) / sqrt(n()),   # how much his score bounces from drill to drill
            .groups = "drop") %>%
  mutate(carve    = (carve_raw - mean(carve_raw)) / sd(carve_raw),
         carve_se = carve_se_raw / sd(carve_raw))

# Check values: Tre Tucker ~ +1.18, Jalin Hyatt ~ -1.81
carve %>%
  left_join(players %>% select(nfl_id, display_name), by = "nfl_id") %>%
  filter(display_name %in% c("Tre Tucker", "Jalin Hyatt")) %>%
  mutate(carve = round(carve, 2)) %>%
  select(display_name, carve, n_drills) %>%
  print()
cat("WRs with CARVE:", nrow(carve), "\n")

# ---- 3. Main model: yards after catch over expected (YACOE) ------------------
# Question: at the same draft pick, weight, route, coverage, down and distance,
# do receivers with higher Combine CARVE gain more yards after the catch than expected?
pp_full <- read_csv(paste0(path, "player_play.csv"),
  col_select = c(game_id, play_id, nfl_id, yards_after_catch, expected_yards_after_catch,
                 route_ran, team_coverage_man_zone, down, yards_to_go,
                 receiver_alignment, separation_at_pass_forward),
  guess_max = 100000, show_col_types = FALSE)

# One row per WR: draft pick (UDFA = 260), weight, CARVE. z-scores = "SDs above average WR".
wr_info <- players %>%
  filter(nfl_position == "WR") %>%
  select(nfl_id, draft_overall_pick) %>%
  left_join(combine %>% select(nfl_id, combine_weight), by = "nfl_id") %>%
  inner_join(carve %>% select(nfl_id, carve), by = "nfl_id") %>%
  mutate(pick     = ifelse(is.na(draft_overall_pick), 260, draft_overall_pick),
         log_pick = log(pick),
         carve_z  = as.numeric(scale(carve)),
         weight_z = as.numeric(scale(combine_weight)))

# One row per catch: a "catch" = any row with both YAC and expected YAC
catches <- pp_full %>%
  filter(!is.na(yards_after_catch), !is.na(expected_yards_after_catch)) %>%
  inner_join(wr_info, by = "nfl_id") %>%
  filter(!is.na(route_ran), !is.na(team_coverage_man_zone),
         !is.na(down), !is.na(receiver_alignment)) %>%
  mutate(yacoe = yards_after_catch - expected_yards_after_catch,
         ytg_z = as.numeric(scale(yards_to_go)),
         down  = factor(down))

m <- lmer(yacoe ~ carve_z + log_pick + weight_z + route_ran + team_coverage_man_zone +
            down + ytg_z + receiver_alignment + (1 | nfl_id),
          data = catches, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))

# Check values: CARVE ~ +0.24 yd/catch per SD, p ~ 0.003, 99 WRs, 4,489 catches
cat("\nCatches:", nrow(catches), " WRs:", n_distinct(catches$nfl_id), "\n")
print(round(coef(summary(m))["carve_z", ], 4))

# ---- 3b. Two baseline checks used in the writeup ---------------------------------
# (a) How many WRs ran the official Combine agility drills? (most skip them)
agility <- combine %>%
  filter(nfl_id %in% carve$nfl_id) %>%
  summarise(wrs = n_distinct(nfl_id),
            ran_40 = sum(!is.na(forty)),
            ran_3cone = sum(!is.na(three_cone)),
            ran_shuttle = sum(!is.na(short_shuttle)))
cat("\nAgility drills at the Combine (WRs with CARVE):\n"); print(agility)

# (b) Head-to-head: CARVE vs the 40 vs NGS athleticism, same WRs (those with all three).
# Same YACOE model and controls as section 3. Planned as one check (not fishing).
h2h <- catches %>%
  left_join(combine %>% select(nfl_id, forty, ngs_athleticism_score), by = "nfl_id") %>%
  filter(!is.na(forty), !is.na(ngs_athleticism_score))
h2h_wr <- h2h %>% distinct(nfl_id, forty, ngs_athleticism_score) %>%
  mutate(forty_z = as.numeric(scale(forty)), ngs_z = as.numeric(scale(ngs_athleticism_score)))
h2h <- h2h %>% left_join(h2h_wr %>% select(nfl_id, forty_z, ngs_z), by = "nfl_id")

base <- "yacoe ~ log_pick + weight_z + route_ran + team_coverage_man_zone + down + ytg_z + receiver_alignment + (1 | nfl_id)"
fit_h2h <- function(extra) lmer(as.formula(paste(base, extra)), data = h2h, REML = FALSE,
                                control = lmerControl(optimizer = "bobyqa"))
h2h_models <- list(none = fit_h2h(""), forty = fit_h2h("+ forty_z"), ngs = fit_h2h("+ ngs_z"),
                   carve = fit_h2h("+ carve_z"), all = fit_h2h("+ forty_z + ngs_z + carve_z"))
cat("\nHead-to-head: catches", nrow(h2h), " WRs", n_distinct(h2h$nfl_id), "\n")
print(round(sapply(h2h_models, AIC), 1))
h2h_vars <- c(forty = "forty_z", ngs = "ngs_z", carve = "carve_z")
for (k in names(h2h_vars)) {
  alone <- coef(summary(h2h_models[[k]]))[h2h_vars[[k]], ]
  cat(k, "alone: est", round(alone["Estimate"], 3), " p", signif(alone["Pr(>|t|)"], 2), "\n")
}
print(round(coef(summary(h2h_models$all))[c("forty_z", "ngs_z", "carve_z"), c("Estimate", "Pr(>|t|)")], 3))

# ---- 4. Figure 1: Tucker vs Hyatt, one speed-out rep each ------------------------
# Same 4.40 forty, different cuts. Each dot = one 0.1 s frame, colored by how hard
# he is cutting (speed x turn rate). Rings = the 5 frames CARVE uses.
drill_pick <- "SPEED_OUT_ROUTE_LEFT"
carve_lab <- c("Jalin Hyatt" = "Jalin Hyatt  |  CARVE -1.8",
               "Tre Tucker"  = "Tre Tucker  |  CARVE +1.2")
ids <- players %>% filter(display_name %in% names(carve_lab)) %>% select(nfl_id, display_name)

fig1_data <- ctrack %>%
  filter(entity_type == "PLAYER", nfl_id %in% ids$nfl_id, drill_name == drill_pick) %>%
  left_join(ids, by = "nfl_id") %>%
  group_by(display_name) %>%
  filter(attempt == min(attempt)) %>%
  arrange(time, .by_group = TRUE) %>%
  mutate(x0 = x - first(x), y0 = y - first(y),
         flip = if_else(last(x0) < 0, -1, 1),
         x0 = x0 * flip, y0 = y0 * flip,
         turn = (dir - lag(dir) + 180) %% 360 - 180,
         turn_rate = abs(turn) * pi / 180 / 0.1,
         cut = if_else(s > 2, s * turn_rate, NA_real_)) %>%
  ungroup() %>%
  mutate(panel = factor(carve_lab[display_name], levels = carve_lab))

top5 <- fig1_data %>% filter(!is.na(cut)) %>% group_by(panel) %>% slice_max(cut, n = 5) %>% ungroup()

notes <- top5 %>% group_by(panel, display_name) %>%
  summarise(avg5 = mean(cut), .groups = "drop") %>%
  mutate(px = -6, py = 5,
         label = paste0(if_else(display_name == "Tre Tucker", "Snaps the cut", "Rounds the break"),
                        "\nTop-5 avg: ", round(avg5, 1), " yd/s²"))

top <- quantile(fig1_data$cut, 0.98, na.rm = TRUE)

fig1 <- ggplot(fig1_data, aes(x = -y0, y = x0)) +
  geom_path(color = "grey85", linewidth = 1.2) +
  geom_point(aes(color = cut), size = 2.2) +
  geom_point(data = top5, shape = 21, size = 4.2, stroke = 1, color = "black", fill = NA) +
  geom_text(data = notes, aes(x = px, y = py, label = label), size = 3.8, color = "grey30") +
  scale_color_viridis_c(option = "plasma", end = 0.95, limits = c(0, top), oob = scales::squish,
                        na.value = "grey85",
                        name = "How hard he's cutting\n(speed × turn rate, yd/s²)") +
  facet_wrap(~ panel) + coord_equal() +
  labs(title = "Same 4.40 forty, different cuts",
       subtitle = "One Combine speed-out rep each  |  rings = the 5 frames CARVE uses\ngrey = moving slower than 2 yd/s",
       x = "Yards toward sideline", y = "Yards upfield") +
  theme_minimal(base_size = 13) + theme(legend.position = "bottom")
ggsave("fig1_carve_speed_out.png", fig1, width = 9, height = 6, dpi = 300)
print(notes %>% select(display_name, avg5))

# ---- 5. In-game route CARVE (data for Figure 2) ----------------------------------
# Same idea as Combine CARVE, but measured on real routes: after the snap, until the throw
# (or 3 s if no throw), frames with s > 2. Play value = mean of the 5 hardest-cut frames.
# WR value = mean over plays (WRs with >= 20 route plays).
# The game files are big (~2 GB), so read them in chunks and keep only WR route plays.
route_play_ids <- pp_full %>%
  filter(!is.na(route_ran)) %>%
  distinct(game_id, play_id, nfl_id)

read_wr_routes <- function(year) {
  read_csv_chunked(
    paste0(path, "game_tracking_", year, ".csv"),
    DataFrameCallback$new(function(chunk, pos) {
      chunk %>%
        filter(nfl_id %in% wr_ids) %>%
        semi_join(route_play_ids, by = c("game_id", "play_id", "nfl_id"))
    }),
    chunk_size = 1e6,
    col_types = cols_only(game_id = "d", play_id = "i", nfl_id = "i", time = "c",
                          s = "d", dir = "d", event = "c"),
    progress = FALSE)
}
game_wr <- map_dfr(2023:2025, read_wr_routes)
gc()

game_wr <- game_wr %>%
  arrange(game_id, play_id, nfl_id, time) %>%
  group_by(game_id, play_id, nfl_id) %>%
  mutate(i      = row_number(),
         snap_i = which(event == "ball_snap")[1],
         pf_i   = which(event == "pass_forward")[1],
         d      = abs(((dir - lag(dir) + 180) %% 360) - 180),
         lat    = s * d * pi / 180 * 10) %>%
  ungroup()

top5_mean <- function(v) if (length(v) >= 5) mean(sort(v, decreasing = TRUE)[1:5]) else NA_real_

route_carve <- game_wr %>%
  filter(!is.na(snap_i), i > snap_i, i <= coalesce(pf_i, snap_i + 30L), s > 2, !is.na(lat)) %>%
  group_by(game_id, play_id, nfl_id) %>%
  summarise(route_carve = top5_mean(lat), .groups = "drop") %>%
  filter(is.finite(route_carve))

game_route <- route_carve %>%
  group_by(nfl_id) %>% filter(n() >= 20) %>%
  summarise(game_route_carve = mean(route_carve), .groups = "drop")
rm(game_wr); gc()

cat("\nRoutes measured:", nrow(route_carve), " WRs with >= 20 routes:", nrow(game_route), "\n")

# One row per WR: Combine CARVE, 40, in-game route CARVE, plus pick/weight to adjust for
fig2_df <- wr_info %>%
  left_join(combine %>% select(nfl_id, forty), by = "nfl_id") %>%
  inner_join(game_route, by = "nfl_id") %>%
  mutate(weight = combine_weight)

# r_raw = plain correlation. r_adj = correlation after removing what draft pick and weight explain.
test_pair <- function(df, x, y, label) {
  df <- df %>% filter(is.finite(.data[[x]]), is.finite(.data[[y]]),
                      is.finite(pick), is.finite(weight))
  r_raw <- cor(df[[x]], df[[y]])
  r_adj <- cor(resid(lm(df[[x]] ~ log(df$pick) + df$weight)),
               resid(lm(df[[y]] ~ log(df$pick) + df$weight)))
  p <- 2 * pt(-abs(r_adj * sqrt((nrow(df) - 4) / (1 - r_adj^2))), nrow(df) - 4)
  tibble(test = label, n = nrow(df), r_raw = round(r_raw, 2), r_adj = round(r_adj, 2), p = signif(p, 2))
}

# Check values: routes 42,125; 40 -> in-game: n 92, r_raw 0.04, r_adj 0.14, p 0.20
# Old (original bend) Combine CARVE -> in-game: n 101, r_raw 0.26, r_adj 0.25, p 0.014
fig2_tests <- bind_rows(
  test_pair(fig2_df, "carve", "game_route_carve", "Combine CARVE -> in-game route CARVE"),
  test_pair(fig2_df, "forty", "game_route_carve", "40 time -> in-game route CARVE"))
print(fig2_tests)

# ---- 6. Figure 2: Combine CARVE vs in-game route CARVE (and the 40 for comparison) -----
# Two panels side by side, each with a colored header band and its r / n / p line.
# Tucker (orange) and Hyatt (blue) are labeled in both panels.
orange <- "#d95f02"; blue <- "#1b6ca8"; charcoal <- "#4d4d4d"

fig2_names <- fig2_df %>%
  left_join(players %>% select(nfl_id, display_name), by = "nfl_id") %>%
  filter(display_name %in% c("Tre Tucker", "Jalin Hyatt"))
# Check: Tucker and Hyatt ran the same 4.40 forty (the subtitle says so)
stopifnot(all(fig2_names$forty == 4.40))

y_lim <- range(fig2_df$game_route_carve) + c(-0.05, 0.05)

fig2_panel <- function(xvar, line_col, band_col, line_type, xbreaks, xlabels, xtitle,
                       lab_dx, show_y) {
  d   <- fig2_df %>% filter(is.finite(.data[[xvar]]))
  nm  <- fig2_names %>% mutate(x = .data[[xvar]],
                               col = ifelse(display_name == "Tre Tucker", orange, blue),
                               lx = x + lab_dx[display_name], ly = game_route_carve - c(0.3, 0.07)[match(display_name, c("Tre Tucker", "Jalin Hyatt"))])
  ggplot(d, aes(x = .data[[xvar]], y = game_route_carve)) +
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = line_col, fill = band_col,
                alpha = 0.15, linewidth = 1.3, linetype = line_type) +
    geom_point(shape = 21, fill = "grey55", color = "white", size = 2.6, stroke = 0.5) +
    geom_segment(data = nm, aes(x = x, y = game_route_carve, xend = lx, yend = ly + 0.02),
                 color = "grey25", linewidth = 0.4) +
    geom_point(data = nm, aes(x = x, y = game_route_carve, fill = col), shape = 21,
               color = "grey10", size = 4.6, stroke = 1) +
    geom_label(data = nm, aes(x = lx, y = ly, label = display_name,
                              hjust = ifelse(lx > x, 0, 1)),
               fontface = "bold", size = 3.6, linewidth = 0, fill = "white",
               label.padding = unit(0.1, "lines"), color = "grey10") +
    scale_fill_identity() +
    scale_x_continuous(breaks = xbreaks, labels = xlabels) +
    coord_cartesian(ylim = y_lim) +
    labs(x = xtitle, y = if (show_y) "In-game route CARVE (yd/s²)" else NULL) +
    theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          axis.text = element_text(color = "grey30", size = 12),
          axis.title = element_text(color = "grey20"),
          axis.text.y = if (show_y) element_text() else element_blank(),
          plot.margin = margin(2, 8, 4, 4))
}

p_carve <- fig2_panel("carve", orange, orange, "solid", -2:3,
                      c("-2", "-1", "0 = avg", "+1", "+2", "+3"),
                      "Combine CARVE (SDs above the average WR)",
                      lab_dx = c("Tre Tucker" = 0.6, "Jalin Hyatt" = 0.5), show_y = TRUE)
p_forty <- fig2_panel("forty", charcoal, "grey60", "dashed", seq(4.3, 4.7, 0.1),
                      c("4.3", "4.4", "4.5", "4.6", "4.7"),
                      "40-yard dash time (seconds)      ← faster  |  slower →",
                      lab_dx = c("Tre Tucker" = -0.02, "Jalin Hyatt" = 0.03), show_y = FALSE)

fig2_header <- function(txt, fill_col) {
  ggdraw() + draw_grob(grid::rectGrob(gp = grid::gpar(fill = fill_col, col = NA))) +
    draw_label(txt, x = 0.02, hjust = 0, color = "white", fontface = "bold", size = 13.5)
}
fig2_stat <- function(i, col) {
  t <- fig2_tests[i, ]
  ggdraw() + draw_label(sprintf("r = %.2f   (n = %d, p = %s)", t$r_adj, t$n, round(t$p, 2)),
                        x = 0.02, hjust = 0, color = col, fontface = "bold", size = 11.5)
}
col_carve <- plot_grid(fig2_header("COMBINE CARVE  •  Clear link to in-game cutting", orange),
                       fig2_stat(1, orange), p_carve, ncol = 1, rel_heights = c(0.09, 0.06, 1))
col_forty <- plot_grid(fig2_header("40-YARD DASH  •  No clear link", charcoal),
                       fig2_stat(2, charcoal), p_forty, ncol = 1, rel_heights = c(0.09, 0.06, 1))

fig2_top <- ggdraw() +
  draw_label("Receivers who cut hard at the Combine also cut hard in games. The 40-yard dash has no clear link.",
             x = 0.008, y = 0.8, hjust = 0, fontface = "bold", size = 14, color = "grey10") +
  draw_label(paste0("Each dot is one receiver. In-game CARVE = his 5 hardest-cut frames on each route, averaged over all his routes.\n",
                    "Line = simple trend with its uncertainty band; r adjusts for draft pick and weight. Tucker and Hyatt (Figure 1) ran the same 4.40 forty."),
             x = 0.008, y = 0.28, hjust = 0, size = 10.5, color = "grey35", lineheight = 1.15)

fig2 <- plot_grid(fig2_top,
                  plot_grid(col_carve, col_forty, nrow = 1, rel_widths = c(1.02, 1)),
                  ncol = 1, rel_heights = c(0.15, 1)) +
  theme(plot.background = element_rect(fill = "white", color = NA))
ggsave("fig2_combine_vs_game.png", fig2, width = 10, height = 5.5, dpi = 300, device = ragg::agg_png)

# ---- 7. Figure 3: yards after catch over expected, by CARVE level (football-field version) --
# One value per WR = his average YACOE per catch. Split the 99 WRs into thirds by CARVE.
# Descriptive only (no controls): it shows the shape; the model (section 3) is the test.
players_nm <- players %>% select(nfl_id, display_name)
group_lab <- c("Low CARVE", "Middle CARVE", "High CARVE")

fig3_wr <- catches %>%
  group_by(nfl_id, carve_z) %>%
  summarise(yacoe = mean(yacoe), n_catches = n(), .groups = "drop") %>%
  mutate(g = ntile(carve_z, 3),
         group = factor(group_lab[g], levels = group_lab)) %>%
  left_join(players_nm, by = "nfl_id")

fig3_means <- fig3_wr %>%
  group_by(g, group) %>%
  summarise(mean_yacoe = mean(yacoe), se = sd(yacoe) / sqrt(n()), n_wr = n(), .groups = "drop")
print(fig3_means)   # Check: -0.33 (se 0.17), +0.14 (0.19), +0.02 (0.15), 33 WRs each
stopifnot(all(abs(round(fig3_means$mean_yacoe, 2) - c(-0.33, 0.14, 0.02)) < 1e-9),
          all(abs(round(fig3_means$se, 2) - c(0.17, 0.19, 0.15)) < 1e-9),
          all(fig3_means$n_wr == 33))

# Layout: three horizontal lanes (Low on top), x = yards over expected
lane_y  <- c(3, 2, 1)
fig3_wr    <- fig3_wr %>% mutate(y = lane_y[g])
fig3_means <- fig3_means %>% mutate(y = lane_y[g])
set.seed(1)
fig3_wr <- fig3_wr %>% mutate(yj = y + runif(n(), -0.28, 0.28))   # vertical spread only
xmin <- -4; xmax <- 4                  # symmetric, covers every dot, 1 unit = 1 yard

# Name Tucker, Hyatt and the biggest gainer/loser
lab_ids <- c(fig3_wr$nfl_id[which.max(fig3_wr$yacoe)], fig3_wr$nfl_id[which.min(fig3_wr$yacoe)])
labs_df <- fig3_wr %>%
  filter(display_name %in% c("Tre Tucker", "Jalin Hyatt") | nfl_id %in% lab_ids) %>%
  mutate(lab = paste0(display_name, " ", sprintf("%+.1f", yacoe), " (", n_catches, " catches)"))
# where each name goes (text position), chosen by eye to sit in open grass
lab_pos <- tribble(~display_name,     ~tx,   ~tdy,  ~hj,
                   "Isaiah Bond",    -2.95,  0.25,  0,
                   "Jalin Hyatt",    -1.85, -0.40,  0.5,
                   "Jordan Watkins",  3.35, -0.30,  1,
                   "Tre Tucker",     -0.15, -0.40,  1)
labs_df <- labs_df %>% left_join(lab_pos, by = "display_name") %>% mutate(ty = y + tdy)
lane_lab <- fig3_means %>%
  mutate(name = group_lab[g],
         sub  = c("bottom third", "middle third", "top third")[g],
         avg  = paste0("avg ", sprintf("%+.2f", mean_yacoe), " yd  (se ", sprintf("%.2f", se), ")"))

turf_dark <- "#33703F"; turf_light <- "#3A7C47"; gold <- "#F2B705"
stripes <- tibble(x0 = seq(xmin, xmax - 1), x1 = x0 + 1,
                  fill = rep(c(turf_dark, turf_light), length.out = length(x0)))
yard_lines <- tibble(x = seq(xmin, xmax))

fig3 <- ggplot() +
  geom_rect(data = stripes, aes(xmin = x0, xmax = x1, ymin = 0.5, ymax = 3.5, fill = fill)) +
  scale_fill_identity() +
  geom_segment(data = yard_lines, aes(x = x, xend = x, y = 0.5, yend = 3.5),
               color = "white", alpha = 0.3, linewidth = 0.4) +
  geom_hline(yintercept = c(1.5, 2.5), color = "white", alpha = 0.6, linewidth = 0.5) +
  # "expected" line: solid, thick, with a dark edge so it stands out from the yard lines
  geom_segment(aes(x = 0, xend = 0, y = 0.5, yend = 3.5), color = "grey10", linewidth = 2.6) +
  geom_segment(aes(x = 0, xend = 0, y = 0.5, yend = 3.5), color = "white", linewidth = 1.6) +
  # one dot per receiver
  geom_point(data = fig3_wr, aes(x = yacoe, y = yj), shape = 21, size = 2.3,
             fill = "white", color = "grey15", stroke = 0.3, alpha = 0.85) +
  # group average +/- 1 SE
  geom_segment(data = fig3_means, aes(y = y, yend = y, x = mean_yacoe - se, xend = mean_yacoe + se),
               linewidth = 4.2, color = "grey10", lineend = "round") +
  geom_segment(data = fig3_means, aes(y = y, yend = y, x = mean_yacoe - se, xend = mean_yacoe + se),
               linewidth = 2.8, color = gold, lineend = "round") +
  geom_point(data = fig3_means, aes(x = mean_yacoe, y = y), shape = 21, size = 5.2,
             fill = gold, color = "grey10", stroke = 1.1) +
  # named receivers
  geom_segment(data = labs_df, aes(x = yacoe, y = yj, xend = tx, yend = ty + 0.04 * sign(-tdy)),
               color = "white", linewidth = 0.3, alpha = 0.9) +
  geom_text(data = labs_df, aes(x = tx, y = ty, label = lab, hjust = hj), color = "white",
            size = 2.8, fontface = "italic") +
  # lane names + group averages in the left margin
  geom_text(data = lane_lab, aes(x = xmin - 0.12, y = y + 0.13, label = name), hjust = 1,
            fontface = "bold", size = 3.9, color = "grey10") +
  geom_text(data = lane_lab, aes(x = xmin - 0.12, y = y - 0.03, label = sub), hjust = 1,
            size = 3.1, color = "grey35") +
  geom_text(data = lane_lab, aes(x = xmin - 0.12, y = y - 0.19, label = avg), hjust = 1,
            fontface = "bold", size = 3.1, color = "#8A6100") +
  annotate("text", x = 0, y = 3.62, label = "EXPECTED", color = "grey15", fontface = "bold", size = 3.4) +
  annotate("text", x = -0.75, y = 3.62, label = "← fewer yards than expected", hjust = 1, color = "grey30", size = 3.3) +
  annotate("text", x =  0.75, y = 3.62, label = "more yards than expected →", hjust = 0, color = "grey30", size = 3.3) +
  scale_x_continuous(breaks = seq(xmin, xmax),
                     labels = function(b) sub("^\\+0$", "0", sprintf("%+d", as.integer(b))),
                     expand = c(0, 0)) +
  scale_y_continuous(breaks = NULL, expand = c(0, 0)) +
  coord_cartesian(xlim = c(xmin - 1.75, xmax), ylim = c(0.5, 3.72), clip = "off") +
  labs(title = "Receivers who can't cut at high speed tend to do worse after the catch",
       subtitle = paste0("Each white dot is one receiver: his average yards after catch over expected (33 receivers per group).\n",
                         "Gold = group average ± 1 standard error. White line = what the NFL model expected."),
       x = "Yards after catch over expected, per catch", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        plot.title = element_text(face = "bold", size = 14.5),
        plot.subtitle = element_text(size = 10, color = "grey25", lineheight = 1.1),
        axis.text.x = element_text(size = 10, color = "grey20"),
        axis.title.x = element_text(size = 11, margin = margin(t = 6), hjust = 0.6),
        plot.background = element_rect(fill = "white", color = NA),
        plot.title.position = "plot",
        plot.margin = margin(12, 16, 10, 10))
ggsave("fig3_field.png", fig3, width = 9, height = 6, dpi = 300, device = ragg::agg_png)

# ---- 8. Does CARVE help a receiver get open? (separation model) -------------------------
# Same controls as the YACOE model. Outcome = separation (yards between receiver and the
# nearest defender) at the moment the ball is thrown, one row per route.
sep <- pp_full %>%
  filter(!is.na(separation_at_pass_forward), !is.na(route_ran),
         !is.na(team_coverage_man_zone), !is.na(down), !is.na(receiver_alignment)) %>%
  inner_join(wr_info, by = "nfl_id") %>%
  mutate(ytg_z = as.numeric(scale(yards_to_go)),
         down  = factor(down),
         breaking = route_ran %in% c("SLANT", "OUT", "IN", "POST", "CORNER", "HITCH", "ANGLE", "CROSS"))

m_sep <- lmer(separation_at_pass_forward ~ carve_z + log_pick + weight_z + route_ran +
                team_coverage_man_zone + down + ytg_z + receiver_alignment + (1 | nfl_id),
              data = sep, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))

# Result: -0.023 yd per SD, p = 0.28, 36,202 routes, 103 WRs (not significant)
cat("\nSeparation model: routes", nrow(sep), " WRs", n_distinct(sep$nfl_id), "\n")
print(round(coef(summary(m_sep))["carve_z", ], 4))
cat("95% CI for CARVE (yd per SD):\n")
print(round(confint(m_sep, "carve_z", method = "Wald"), 3))

# Does CARVE matter on breaking routes (cuts) specifically?
m_sep_int <- lmer(separation_at_pass_forward ~ carve_z * breaking + log_pick + weight_z + route_ran +
                    team_coverage_man_zone + down + ytg_z + receiver_alignment + (1 | nfl_id),
                  data = sep, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))
cat("\nCARVE x breaking-route interaction:\n")
print(round(coef(summary(m_sep_int))[c("carve_z", "carve_z:breakingTRUE"), ], 4))

# ---- 9. Figure 4: what CARVE does and doesn't predict ------------------------------------
# Effect of +1 SD of CARVE on each outcome, in yards, with a 95% confidence range.
# Both come from the same-controls models (sections 3 and 8).
effect_row <- function(model, label) {
  cf <- coef(summary(model))["carve_z", ]
  tibble(outcome = label, est = cf[["Estimate"]], se = cf[["Std. Error"]],
         lo = est - 1.96 * se, hi = est + 1.96 * se, p = cf[["Pr(>|t|)"]])
}
fig4_df <- bind_rows(
  effect_row(m,     "Yards after the catch\n(vs. expected, per catch)"),
  effect_row(m_sep, "Separation at the throw\n(yards from nearest defender, per route)")) %>%
  mutate(outcome = factor(outcome, levels = rev(outcome)),
         label = sprintf("%+.2f yd  (p = %s)", est, if_else(p < 0.01, sprintf("%.3f", p), sprintf("%.2f", p))))
print(fig4_df)

fig4 <- ggplot(fig4_df, aes(y = outcome, x = est, color = outcome)) +
  geom_vline(xintercept = 0, color = "grey50", linetype = "dashed") +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 1, linewidth = 1.2) +
  geom_text(aes(label = label), vjust = -1.6, size = 4.2, fontface = "bold") +
  scale_color_manual(values = c("Yards after the catch\n(vs. expected, per catch)" = "#d95f02",
                                "Separation at the throw\n(yards from nearest defender, per route)" = "grey45"),
                     guide = "none") +
  scale_x_continuous(limits = c(-0.2, 0.45)) +
  labs(title = "CARVE is relevant after the catch, but it isn't linked with greater separation",
       subtitle = "Effect of being 1 standard deviation higher in CARVE. Dots = estimate,\nlines = 95% confidence range. Dashed line = no effect.\nBoth models adjust for draft pick, weight, route, coverage, alignment, down and distance.",
       x = "Change in yards per +1 SD of CARVE", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(plot.title.position = "plot")
ggsave("fig4_after_catch_vs_get_open.png", fig4, width = 9, height = 4.5, dpi = 300)

# ---- 10. Figure 5: do teams pay for CARVE? (draft value) ---------------------------------
# One row per WR. Pick = overall pick (undrafted = 260). Check: after the other measures
# teams already use, does CARVE still line up with an earlier pick?
dv <- wr_info %>%
  left_join(combine %>% select(nfl_id, forty, ngs_athleticism_score, ngs_college_production_score),
            by = "nfl_id") %>%
  mutate(forty_z = as.numeric(scale(forty)),
         ath_z   = as.numeric(scale(ngs_athleticism_score)),
         prod_z  = as.numeric(scale(ngs_college_production_score)))

a_raw <- lm(log_pick ~ carve_z, data = dv)
a_adj <- lm(log_pick ~ carve_z + forty_z + weight_z + ath_z + prod_z, data = dv)
b     <- coef(a_adj)["carve_z"]
p_adj <- summary(a_adj)$coef["carve_z", 4]
pct   <- (exp(b) - 1) * 100
ci    <- (exp(confint(a_adj)["carve_z", ]) - 1) * 100

# Check (rebuilt CARVE): raw r -0.15 (p 0.12, n 106); adjusted n 96, -11.1% per SD, p 0.041, CI -20.6 to -0.5
cat("\nRaw: r =", round(cor(dv$carve_z, dv$log_pick), 2), " p =", round(summary(a_raw)$coef[2, 4], 3),
    " n =", nrow(dv), "\n")
cat("Adjusted: n =", nobs(a_adj), " pick", round(pct, 1), "% per SD (95% CI", round(ci[1], 1), "to",
    round(ci[2], 1), "), p =", round(p_adj, 3), "\n")

# Draft-board layout: one column per round, Undrafted far left ... Round 1 far right.
# Dot = one receiver, height = CARVE. Orange = above average, blue = below.
# Dots are spread sideways in a scrambled lane order (0,3,1,4,2 going up in CARVE) so they
# don't overlap and don't form a fake staircase. Sideways position means nothing.
# Black line = simple lm(carve_z ~ log_pick), shown at each round's median pick, with 95% band.
round_lev <- c("Undrafted", paste("Round", 7:1))
dv5 <- dv %>%
  left_join(players %>% select(nfl_id, display_name, draft_round), by = "nfl_id") %>%
  mutate(rnd = ifelse(is.na(draft_round), "Undrafted", paste("Round", draft_round)),
         col_x = match(rnd, round_lev),
         col = ifelse(carve_z > 0, orange, blue)) %>%
  arrange(carve_z) %>%
  group_by(rnd) %>%
  mutate(lane = c(0, 3, 1, 4, 2)[(row_number() - 1) %% 5 + 1],   # CARVE neighbors sit 2+ lanes apart
         x = col_x + (lane - 2) * 0.16) %>%
  ungroup()

trend_fit <- lm(carve_z ~ log_pick, data = dv)
trend <- dv5 %>% group_by(col_x) %>% summarise(pick = median(pick), .groups = "drop") %>%
  mutate(log_pick = log(pick)) %>%
  bind_cols(as_tibble(predict(trend_fit, newdata = ., interval = "confidence")))
rnd_n <- dv5 %>% count(col_x, rnd)
names5 <- dv5 %>% filter(display_name %in% c("Tre Tucker", "Jalin Hyatt")) %>%
  mutate(lab = paste0(display_name, "\n(pick ", pick, ")"),
         ly = ifelse(carve_z > 0, 2.55, -2.5))
share_und <- with(filter(dv5, rnd == "Undrafted"), mean(carve_z > 0))
cat("Share of undrafted WRs above average CARVE:", round(share_und, 2), "\n")

fig5 <- ggplot(dv5) +
  annotate("rect", xmin = seq(1.5, 7.5, 2), xmax = seq(2.5, 8.5, 2), ymin = -2.8, ymax = 3.15,
           fill = "grey95") +
  geom_hline(yintercept = 0, color = "grey60", linewidth = 0.8) +
  annotate("segment", x = 1.5, xend = 1.5, y = -2.8, yend = 3.15, linetype = "dotted", color = "grey40", linewidth = 0.6) +
  geom_ribbon(data = trend, aes(x = col_x, ymin = lwr, ymax = upr), fill = "grey55", alpha = 0.25) +
  geom_line(data = trend, aes(x = col_x, y = fit), color = "grey10", linewidth = 1.6) +
  geom_point(aes(x = x, y = carve_z, fill = col), shape = 21, color = "white", size = 3.6, stroke = 0.6) +
  geom_segment(data = names5, aes(x = x, y = carve_z, xend = col_x, yend = ly), color = "grey30", linewidth = 0.4) +
  geom_point(data = names5, aes(x = x, y = carve_z, fill = col), shape = 21, color = "grey10",
             size = 5.2, stroke = 1.2) +
  geom_label(data = names5, aes(x = col_x, y = ly, label = lab), fontface = "bold", size = 3.6,
             lineheight = 0.95, color = "grey10", fill = "white") +
  annotate("text", x = 1:8, y = 3.62, label = toupper(round_lev), fontface = "bold", size = 4.1, color = "grey10") +
  annotate("text", x = rnd_n$col_x, y = 3.38, label = paste(rnd_n$n, "WRs"), size = 3.4, color = "grey40") +
  annotate("text", x = c(0.55, 8.45), y = 4.05, label = c("← LATER / UNDRAFTED", "EARLIER PICKS →"),
           hjust = c(0, 1), fontface = "bold", size = 3.3, color = "grey40") +
  annotate("text", x = 0.55, y = c(3.05, -2.72), label = c("↑ cuts harder at speed", "↓ cuts softer at speed"),
           hjust = 0, fontface = "bold", size = 3.6, color = c(orange, blue)) +
  scale_fill_identity() +
  scale_x_continuous(limits = c(0.5, 8.5), expand = c(0, 0)) +
  scale_y_continuous(breaks = -2:3, labels = c("-2", "-1", "0 = avg", "+1", "+2", "+3")) +
  coord_cartesian(ylim = c(-2.8, 3.15), clip = "off") +
  # Stats (r, p, % earlier, CI) are in the writeup text and printed above; the figure only says how to read it.
  # The trailing blank lines leave room for the round headers drawn above the panel.
  labs(title = "Teams only slightly draft for higher CARVE",
       subtitle = sprintf(paste0("Each dot is one of %d receivers. Orange = cuts harder than average, blue = softer.\n",
                                 "Black line = simple trend (band = uncertainty).\n\n\n"), nrow(dv)),
       caption = "Dots within a round are spread sideways only so they don't overlap.",
       x = NULL, y = "Combine CARVE (SDs above the average WR)") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = 12, color = "grey25"),
        axis.title.y = element_text(size = 11.5, color = "grey10"),
        plot.title = element_text(face = "bold", size = 19, color = "grey10"),
        plot.subtitle = element_text(size = 12, color = "grey30", lineheight = 1.2),
        plot.caption = element_text(size = 9.5, color = "grey40", face = "italic", hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(12, 12, 8, 12))
ggsave("fig5_draft_value.png", fig5, width = 9, height = 6, dpi = 300, device = ragg::agg_png)

# ---- 11. Figure 6: a sample CARVE board (leaderboard) ------------------------------------
# The 10 highest and 10 lowest CARVE receivers in the 2023-25 classes. Bar = CARVE (0 = average
# receiver); whisker = +/- 1 standard error (how much the score bounces between drills).
board <- carve %>%
  left_join(players %>% select(nfl_id, display_name, draft_year), by = "nfl_id")
board_top <- board %>% slice_max(carve, n = 10) %>% arrange(desc(carve)) %>% mutate(grp = "top", rank = 1:10)
board_bot <- board %>% slice_min(carve, n = 10) %>% arrange(carve)       %>% mutate(grp = "bot", rank = 1:10)
print(bind_rows(board_top, board_bot) %>% select(grp, rank, display_name, draft_year, carve, carve_se, n_drills), n = 20)

# Check (rebuilt CARVE): Nacua +2.92 ... Wilson +1.36; TeSlaa -2.02 ... Ford-Wheaton -1.40
expect <- c(2.92, 2.81, 2.43, 1.94, 1.82, 1.50, 1.42, 1.38, 1.36, 1.36,
            -2.02, -1.81, -1.70, -1.68, -1.67, -1.66, -1.48, -1.47, -1.45, -1.40)
stopifnot(all(abs(round(c(board_top$carve, board_bot$carve), 2) - expect) < 0.006))

orange <- "#d95f02"; blue <- "#1b6ca8"
board_df <- bind_rows(
  board_top %>% mutate(y = 23 - rank),     # rows 22 .. 13
  board_bot %>% mutate(y = 11 - rank)) %>% # rows 10 .. 1
  mutate(col = ifelse(grp == "top", orange, blue),
         cls = paste0("'", substr(draft_year, 3, 4)),
         val = sprintf("%+.2f", carve))
board_hdr <- tibble(
  y = c(23.15, 11.15), col = c(orange, blue),
  lab = c("HIGHEST CARVE  •  cut hardest at speed. Fit for screens and quick slants",
          "LOWEST CARVE  •  cut softest at speed. Tend to gain fewer yards after the catch"))

x_rank <- -6.75; x_name <- -6.45; x_cls <- -3.85; x_val <- 4.35   # text columns
x_left <- -7.0; x_right <- 4.85
board_ticks <- tibble(x = -3:3)

fig6 <- ggplot() +
  geom_rect(data = board_df %>% filter(rank %% 2 == 0),
            aes(xmin = x_left, xmax = x_right, ymin = y - 0.5, ymax = y + 0.5), fill = "grey95", color = NA) +
  geom_segment(data = board_ticks, aes(x = x, xend = x, y = 0.5, yend = 22.5), color = "grey85", linewidth = 0.3) +
  geom_segment(aes(x = 0, xend = 0, y = 0.5, yend = 22.5), color = "grey25", linewidth = 0.7) +
  geom_rect(data = board_hdr, aes(xmin = x_left, xmax = x_right, ymin = y - 0.45, ymax = y + 0.45, fill = col), color = NA) +
  geom_text(data = board_hdr, aes(x = x_left + 0.15, y = y, label = lab), hjust = 0, color = "white",
            fontface = "bold", size = 4.1) +
  geom_rect(data = board_df, aes(xmin = 0, xmax = carve, ymin = y - 0.3, ymax = y + 0.3, fill = col)) +
  geom_errorbar(data = board_df, aes(xmin = carve - carve_se, xmax = carve + carve_se, y = y),
                orientation = "y", width = 0.35, linewidth = 0.45, color = "grey15") +
  geom_point(data = board_df, aes(x = carve, y = y), size = 1.6, color = "grey15") +
  geom_text(data = board_df, aes(x = x_rank, y = y, label = rank), hjust = 1, color = "grey45", size = 3.6) +
  geom_text(data = board_df, aes(x = x_name, y = y, label = display_name), hjust = 0, fontface = "bold",
            color = "grey10", size = 3.8) +
  geom_text(data = board_df, aes(x = x_cls, y = y, label = cls), hjust = 0.5, color = "grey45", size = 3.5) +
  geom_text(data = board_df, aes(x = x_val, y = y, label = val, color = col), hjust = 0.5,
            fontface = "bold", size = 3.9) +
  annotate("text", x = c(x_rank, x_name, x_cls, x_val), y = 24.1,
           label = c("#", "RECEIVER", "CLASS", "CARVE"), hjust = c(1, 0, 0.5, 0.5),
           color = "grey40", size = 3.1, fontface = "bold") +
  annotate("text", x = c(-0.15, 0.15), y = 24.1,
           label = c("← BELOW AVERAGE", "ABOVE AVERAGE →"), hjust = c(1, 0),
           color = "grey40", size = 3.1, fontface = "bold") +
  geom_text(data = board_ticks, aes(x = x, y = 0.2, label = ifelse(x == 0, "0 = avg", sprintf("%+d", x))),
            color = "grey35", size = 3.3, vjust = 1) +
  annotate("text", x = 0.125, y = -0.75, label = "Combine CARVE (SDs above the average WR)",
           color = "grey25", size = 3.6, vjust = 1) +
  scale_fill_identity() + scale_color_identity() +
  scale_x_continuous(limits = c(x_left, x_right), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-1.5, 24.6), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(title = "A sample CARVE board: who to lean on after the catch, who to be careful with",
       subtitle = paste0("The 10 highest and 10 lowest Combine CARVE scores among ", nrow(board),
                         " receivers in the 2023-25 classes. Bar = CARVE, in SDs\nabove the average receiver (0). ",
                         "Thin whisker = ± 1 standard error, how much the score bounces from drill to drill.\n",
                         "Ranks within a group are close: whiskers overlap, so read these as tiers, not an exact order."),
       caption = "Low CARVE does not mean a bad player. It says how hard a receiver can cut at speed, not whether he can win deep.") +
  theme_void(base_size = 12) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(14, 18, 12, 18),
        plot.title = element_text(face = "bold", size = 15.5, color = "grey10", margin = margin(b = 6)),
        plot.subtitle = element_text(size = 10.5, color = "grey30", lineheight = 1.15, margin = margin(b = 4)),
        plot.caption = element_text(size = 10.5, color = "grey20", face = "italic", hjust = 0, margin = margin(t = 6)),
        plot.title.position = "plot", plot.caption.position = "plot")
ggsave("fig6_leaderboard.png", fig6, width = 10, height = 7.5, dpi = 300, device = ragg::agg_png)

# ---- 12. Animated Figure 1: Tucker vs Hyatt, one speed-out rep each ----------------------
# Same data as Figure 1 (section 4). Draws one PNG per 0.1 s frame, then joins them into a GIF
# with ffmpeg. If ffmpeg isn't found the GIF is skipped (everything above still works).
ffmpeg <- Sys.which("ffmpeg")
if (!nzchar(ffmpeg)) {
  winget <- Sys.glob(file.path(Sys.getenv("LOCALAPPDATA"),
                               "Microsoft/WinGet/Packages/Gyan.FFmpeg*/ffmpeg-*/bin/ffmpeg.exe"))
  if (length(winget) > 0) ffmpeg <- winget[1]
}
if (!nzchar(ffmpeg)) {
  message("ffmpeg not found: skipping fig1_carve_animation.gif")
} else {
  anim_dir <- file.path(tempdir(), "carve_frames"); dir.create(anim_dir, showWarnings = FALSE)
  unlink(list.files(anim_dir, full.names = TRUE))

  a_d <- fig1_data %>%
    group_by(panel) %>% arrange(time, .by_group = TRUE) %>%
    mutate(i = row_number(), t = (i - 1) / 10) %>% ungroup() %>%
    mutate(fx = -y0, fy = x0)
  a_top5 <- a_d %>% filter(!is.na(cut)) %>% group_by(panel) %>% slice_max(cut, n = 5) %>% ungroup()
  a_avg5 <- a_top5 %>% group_by(panel, display_name) %>% summarise(avg5 = mean(cut), .groups = "drop") %>%
    mutate(label = paste0(if_else(display_name == "Tre Tucker", "Snaps the cut", "Rounds the break"),
                          "\nTop-5 avg: ", sprintf("%.1f", avg5), " yd/s²"))
  a_cap <- quantile(a_d$cut, 0.98, na.rm = TRUE)   # same color cap as the static figure
  a_n   <- max(a_d$i)
  a_xl <- c(-11.8, 0.8); a_yl <- c(-0.8, 14)       # fixed axes so nothing jumps between frames
  a_yards <- tibble(y = seq(0, 14, by = 2))
  a_scale <- scale_fill_viridis_c(option = "plasma", end = 0.95, limits = c(0, a_cap),
                                  oob = scales::squish, na.value = "grey75",
                                  name = "How hard he's cutting (speed × turn rate, yd/s²)  ",
                                  guide = guide_colorbar(barwidth = 14, barheight = 0.7,
                                                         title.position = "left", title.vjust = 0.9))

  # Smoothness: the moving dot slides between real 0.1 s samples (straight-line in-between
  # positions); the coloured trail dots are only ever the real samples.
  a_cur <- function(k) {
    lo <- floor(k); hi <- min(ceiling(k), a_n); w <- k - lo
    a_d %>% filter(i %in% c(lo, hi)) %>% group_by(panel, display_name) %>% arrange(i, .by_group = TRUE) %>%
      summarise(fx = first(fx) + w * (last(fx) - first(fx)),
                fy = first(fy) + w * (last(fy) - first(fy)),
                t  = first(t)  + w * (last(t)  - first(t)),
                cut = if (anyNA(cut)) (if (w < 0.5) first(cut) else last(cut))
                      else first(cut) + w * (last(cut) - first(cut)), .groups = "drop")
  }
  a_field <- function(k, final) {
    trail <- a_d %>% filter(i <= floor(k)); cur <- a_cur(k)
    p <- ggplot() +
      geom_hline(data = a_yards, aes(yintercept = y), color = "white", linewidth = 0.8) +
      geom_path(data = bind_rows(trail, cur), aes(fx, fy), color = "grey70", linewidth = 1.1) +
      geom_point(data = trail, aes(fx, fy, fill = cut), shape = 21, size = 2.4, stroke = 0.25, color = "grey35") +
      facet_wrap(~ panel, drop = FALSE) +
      coord_equal(xlim = a_xl, ylim = a_yl, expand = FALSE) + a_scale +
      labs(x = "Yards toward sideline", y = "Yards upfield") +
      theme_minimal(base_size = 13) +
      theme(panel.background = element_rect(fill = "#eef2ea", color = NA), panel.grid = element_blank(),
            panel.spacing = unit(1.2, "lines"), strip.text = element_text(size = 13, face = "bold"),
            legend.position = "bottom", legend.title = element_text(size = 11.5))
    if (!final) {
      p + geom_point(data = cur, aes(fx, fy, fill = cut), shape = 21, size = 5.5, stroke = 1, color = "black")
    } else {
      p + geom_point(data = a_top5, aes(fx, fy), shape = 21, size = 4.6, stroke = 1.1, color = "black", fill = NA) +
        geom_label(data = a_avg5, aes(x = -6, y = 4.5, label = label), size = 4.3, color = "grey15",
                   fill = "white", label.size = 0, lineheight = 1.05)
    }
  }
  a_meter <- function(k, final) {
    trail <- a_d %>% filter(i <= floor(k)); cur <- a_cur(k)
    p <- ggplot() +
      geom_line(data = bind_rows(trail, cur), aes(t, cut), color = "grey55", linewidth = 0.7, na.rm = TRUE) +
      geom_point(data = trail %>% filter(!is.na(cut)), aes(t, cut, fill = cut), shape = 21,
                 size = 1.8, stroke = 0.2, color = "grey35") +
      facet_wrap(~ panel, drop = FALSE) +
      scale_x_continuous(limits = c(0, (a_n - 1) / 10), breaks = 0:4) +
      scale_y_continuous(limits = c(0, 8), breaks = c(0, 2, 4, 6, 8)) + a_scale +
      labs(x = "Seconds into the rep", y = "Speed × turn\nrate (yd/s²)") +
      theme_minimal(base_size = 12) +
      theme(strip.text = element_blank(), legend.position = "none",
            panel.grid.minor = element_blank(), panel.spacing = unit(1.2, "lines"))
    if (!final) {
      p + geom_point(data = cur %>% filter(!is.na(cut)), aes(t, cut, fill = cut), shape = 21,
                     size = 4, stroke = 0.9, color = "black")
    } else {
      p + geom_hline(data = a_avg5, aes(yintercept = avg5), linetype = "dashed", color = "grey25") +
        geom_point(data = a_top5, aes(t, cut), shape = 21, size = 3.6, stroke = 1, color = "black", fill = NA) +
        geom_text(data = a_avg5, aes(x = 0.05, y = avg5, label = paste0("top-5 avg ", sprintf("%.1f", avg5))),
                  hjust = 0, vjust = -0.6, size = 3.8, color = "grey20")
    }
  }
  a_frame <- function(k, final, file) {
    sub <- if (final) "The 5 hardest-cut frames (rings) are the ones CARVE uses" else
      sprintf("One Combine speed-out rep each, shown at real speed   |   %.1f s", (k - 1) / 10)
    header <- ggdraw() +
      draw_label("Jalin Hyatt (4.40) vs Tre Tucker (4.40) on a speed-out route", x = 0.02, y = 0.68, hjust = 0, size = 20, fontface = "bold") +
      draw_label(sub, x = 0.02, y = 0.22, hjust = 0, size = 13, color = "grey25")
    foot <- ggdraw() +
      draw_label("Grey dots = moving slower than 2 yd/s (not counted).",
                 x = 0.02, hjust = 0, size = 10.5, color = "grey40")
    g <- plot_grid(header, a_field(k, final), a_meter(k, final), foot,
                   ncol = 1, rel_heights = c(0.11, 0.64, 0.22, 0.04), align = "v", axis = "lr")
    ragg::agg_png(file, width = 900, height = 900, res = 100, background = "white")
    print(g); invisible(dev.off())
  }

  # 2 GIF frames per 0.1 s of data, 0.05 s each = 20 fps at real speed, then a held final frame
  a_sub <- 2
  a_ks <- seq(1, a_n, by = 1 / a_sub)
  a_list <- c()
  for (j in seq_along(a_ks)) {
    k <- a_ks[j]
    f <- file.path(anim_dir, sprintf("f%04d.png", j))
    a_frame(k, FALSE, f)
    dur <- if (j == 1) 0.8 else if (k == a_n) 0.6 else 0.1 / a_sub
    a_list <- c(a_list, sprintf("file '%s'", f), sprintf("duration %.2f", dur))
  }
  f_final <- file.path(anim_dir, "f999_final.png")
  a_frame(a_n, TRUE, f_final)
  a_list <- c(a_list, sprintf("file '%s'", f_final), "duration 3.50", sprintf("file '%s'", f_final))
  list_file <- file.path(anim_dir, "frames.txt"); writeLines(a_list, list_file)
  pal <- file.path(anim_dir, "palette.png")
  system2(ffmpeg, c("-y", "-loglevel", "error", "-f", "concat", "-safe", "0", "-i", shQuote(list_file),
                    "-vf", shQuote("palettegen=max_colors=128:stats_mode=full"), shQuote(pal)))
  system2(ffmpeg, c("-y", "-loglevel", "error", "-f", "concat", "-safe", "0", "-i", shQuote(list_file),
                    "-i", shQuote(pal), "-lavfi", shQuote("paletteuse=dither=none"),
                    "-fps_mode", "vfr", "-loop", "0", "fig1_carve_animation.gif"))
  cat("GIF size (MB):", round(file.size("fig1_carve_animation.gif") / 1e6, 2), "\n")
}
