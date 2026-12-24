# =============================================================
# cs2_playoffs.R  -  playoff predictions (8 teams, Bo3, Bo5 grand final)
# Same model as cs2_major_sim_v2.R (fitted win scale, map veto, form shock,
# rating updates from major_results.csv), run over several scenarios.
#
# Inputs (same folder):
#   bracket.csv              slot, team   - slots 1..8 in bracket order:
#                            QF1 = 1 v 2, QF2 = 3 v 4, QF3 = 5 v 6, QF4 = 7 v 8,
#                            SF1 = winners of QF1 v QF2, SF2 = QF3 v QF4
#   major_results.csv        add the Stage 3 results first!
#   major_teams_all.csv, maps.csv, calibration_params.csv, stage_teams.csv
# Output: out_playoffs.csv + the picks printed below
# =============================================================
suppressMessages({library(dplyr); library(readr); library(tidyr); library(purrr)})
set.seed(2026)
N <- 20000
MAPS <- c("Ancient", "Anubis", "Cache", "Dust2", "Inferno", "Mirage", "Nuke")

cal <- read_csv("calibration_params.csv", show_col_types = FALSE)
SCALE_SERIES <- cal$scale_top50; K_UPDATE <- cal$K
elo <- function(d, s) 1 / (1 + 10^(-d / s))
bo3 <- function(p) p^2 * (3 - 2 * p)
grid_d <- seq(-400, 400, 10)
SCALE_MAP <- optimize(function(s) sum((bo3(elo(grid_d, s)) - elo(grid_d, SCALE_SERIES))^2), c(100, 4000))$minimum

br    <- read_csv("bracket.csv", show_col_types = FALSE) |> arrange(slot)
TN    <- br$team; stopifnot(length(TN) == 8)
all_t <- read_csv("major_teams_all.csv", show_col_types = FALSE)
res   <- read_csv("major_results.csv", show_col_types = FALSE) |> arrange(date)
st    <- read_csv("stage_teams.csv", show_col_types = FALSE)
MAPS_FILE <- "maps.csv"   # "maps.csv" = last 3 months, "maps_last_month.csv" = last month only
mp    <- read_csv(MAPS_FILE, show_col_types = FALSE)
if (MAPS_FILE != "maps.csv") {   # teams missing from the chosen file fall back to 3-month data
  mp3 <- read_csv("maps.csv", show_col_types = FALSE)
  mp  <- bind_rows(mp, filter(mp3, !team %in% mp$team))
}
roster_adj    <- replace_na(st$roster_adj[match(TN, st$team)], 0)
roster_change <- replace_na(st$roster_change[match(TN, st$team)], 0)

scenarios <- tribble(
  ~name,              ~major_w, ~roster_mult, ~map_w, ~team_sd, ~extra_sd,
  "base",                  1,        1,          1,      75,       50,
  "vrs_only",              0,        0,          0,       0,        0,
  "no_major_update",       0,        1,          1,      75,       50,
  "heavy_major_update",  1.5,        1,          1,      75,       50,
  "high_uncertainty",      1,        1,          1,     113,       75,
  "no_maps",               1,        1,          0,      75,       50,
  "no_roster_penalty",     1,        0,          1,      75,       50)

rating <- function(w) {
  base <- setNames(all_t$vrs_points, all_t$team)
  for (i in seq_len(nrow(res))) {
    a <- res$team_a[i]; b <- res$team_b[i]
    if (is.na(base[a]) || is.na(base[b])) next
    p <- elo(base[a] - base[b], SCALE_SERIES); y <- as.numeric(res$winner[i] == a)
    base[a] <- base[a] + K_UPDATE * w * (y - p); base[b] <- base[b] - K_UPDATE * w * (y - p)
  }
  unname(base[TN])
}

map_tables <- function() {
  m <- expand_grid(team = TN, map = MAPS) |>
    left_join(select(mp, team, map, wins, played), by = c("team", "map")) |>
    mutate(wins = replace_na(wins, 0), played = replace_na(played, 0),
           wr = (wins + 5) / (played + 10),
           off = pmax(-150, pmin(150, SCALE_MAP * log10(wr / (1 - wr))))) |>
    group_by(team) |>
    mutate(has = sum(played) > 0,
           off = if_else(played > 0, off - weighted.mean(off[played > 0], played[played > 0]), 0)) |>
    ungroup() |>
    mutate(woff = if_else(played == 0 & has, 0, off), pref = if_else(played == 0 & has, -1000, off))
  to_mat <- function(col) {
    x <- m |> select(team, map, v = all_of(col)) |> pivot_wider(names_from = map, values_from = v)
    as.matrix(x[match(TN, x$team), MAPS])
  }
  list(woff = to_mat("woff"), pref = to_mat("pref"))
}

play_series <- function(a, b, bo, R, M, map_w) {
  e <- M$pref[a, ] - M$pref[b, ]; pool <- MAPS
  win_map <- function(m) runif(1) < elo(R[a] + map_w * M$woff[a, m] - R[b] - map_w * M$woff[b, m], SCALE_MAP)
  if (bo == 3) {   # ban, ban, pick, pick, ban, ban, decider
    pool <- pool[-which.min(e[pool])]; pool <- pool[-which.max(e[pool])]
    pa <- pool[which.max(e[pool])]; pool <- setdiff(pool, pa)
    pb <- pool[which.min(e[pool])]; pool <- setdiff(pool, pb)
    pool <- pool[-which.min(e[pool])]; pool <- pool[-which.max(e[pool])]
    order <- c(pa, pb, pool)
  } else {         # Bo5: one ban each, then alternate picks, last map is the decider
    pool <- pool[-which.min(e[pool])]; pool <- pool[-which.max(e[pool])]
    order <- character(0); turn <- 1
    while (length(pool) > 1) {
      p <- if (turn == 1) pool[which.max(e[pool])] else pool[which.min(e[pool])]
      order <- c(order, p); pool <- setdiff(pool, p); turn <- -turn
    }
    order <- c(order, pool)
  }
  need <- (bo + 1) / 2; wa <- 0; wb <- 0
  for (m in order) {
    if (win_map(m)) wa <- wa + 1 else wb <- wb + 1
    if (wa == need || wb == need) break
  }
  wa == need
}

sim_bracket <- function(sc, n) {
  R0 <- rating(sc$major_w) + sc$roster_mult * roster_adj; M <- map_tables()
  sd_i <- sc$team_sd + sc$extra_sd * roster_change
  t(replicate(n, {
    R <- R0 + rnorm(8, 0, sd_i)
    qf <- sapply(c(1, 3, 5, 7), function(i) if (play_series(i, i + 1, 3, R, M, sc$map_w)) i else i + 1)
    sf <- c(if (play_series(qf[1], qf[2], 3, R, M, sc$map_w)) qf[1] else qf[2],
            if (play_series(qf[3], qf[4], 3, R, M, sc$map_w)) qf[3] else qf[4])
    ch <- if (play_series(sf[1], sf[2], 5, R, M, sc$map_w)) sf[1] else sf[2]
    c(qf, sf, ch)              # 7 columns: 4 QF winners, 2 SF winners, champion
  }))
}

out <- map_dfr(seq_len(nrow(scenarios)), function(k) {
  sc <- scenarios[k, ]; cat("scenario:", sc$name, "\n")
  S <- sim_bracket(sc, N)
  tibble(scenario = sc$name, team = TN,
         p_win_qf   = map_dbl(1:8, ~ mean(rowSums(S[, 1:4] == .x) > 0)),   # won its quarterfinal
         p_final    = map_dbl(1:8, ~ mean(rowSums(S[, 5:6] == .x) > 0)),   # reached the grand final
         p_champion = map_dbl(1:8, ~ mean(S[, 7] == .x)))
})
write_csv(out, sub(".csv", paste0("_", sub(".csv", "", MAPS_FILE), ".csv"), "out_playoffs.csv"))

base <- filter(out, scenario == "base")
avg  <- out |> group_by(team) |> summarise(across(starts_with("p_"), mean), .groups = "drop")
cat("\n=== Base scenario ===\n"); print(base |> select(-scenario) |> mutate(across(where(is.numeric), ~ round(.x, 3))))

# Picks: each match pick = higher probability averaged over scenarios (robust choice)
pick <- function(teams, col) teams[which.max(avg[[col]][match(teams, avg$team)])]
qf_picks <- sapply(c(1, 3, 5, 7), function(i) pick(TN[i:(i + 1)], "p_win_qf"))
sf_picks <- c(pick(TN[1:4], "p_final"), pick(TN[5:8], "p_final"))
gf_pick  <- pick(TN, "p_champion")
qf_conf  <- avg$p_win_qf[match(qf_picks, avg$team)]
cat("\n=== Picks (averaged over all scenarios) ===\n")
for (i in 1:4) cat(sprintf("QF%d: %-20s %.0f%%\n", i, qf_picks[i], 100 * qf_conf[i]))
cat(sprintf("SF1: %-20s  SF2: %s\nGrand final: %s (%.0f%% to win the Major)\n",
            sf_picks[1], sf_picks[2], gf_pick, 100 * avg$p_champion[avg$team == gf_pick]))
cat("Note: the SF and final picks need the right team to win earlier rounds too.\n")
