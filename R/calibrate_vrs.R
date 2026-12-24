# =============================================================
# calibrate_vrs.R  -  estimate the win-probability formula from history
# Uses Valve's monthly VRS snapshots (github.com/ValveSoftware/counter-strike_regional_standings)
# Leakage rule: a match played between snapshot k-1 and snapshot k is predicted
# ONLY with the points published at snapshot k-1 (before the match happened).
# Usage: Rscript calibrate_vrs.R <path-to-repo> <output-dir>
# =============================================================
suppressMessages({library(dplyr); library(readr); library(purrr); library(tidyr)})
args <- commandArgs(trailingOnly = TRUE)
REPO <- if (length(args) >= 1) args[1] else "counter-strike_regional_standings"
OUT  <- if (length(args) >= 2) args[2] else "."
TEST_FROM <- as.Date("2026-07-01")   # chronological split: train before, test after

# ---- 1. snapshots ---------------------------------------------
snap_dirs <- list.files(file.path(REPO, "live"), pattern = "^\\d{4}_\\d\\d_\\d\\d$",
                        recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
snap_dirs <- snap_dirs[grepl("/details/", snap_dirs)]
snaps <- tibble(dir = snap_dirs, date = as.Date(gsub("_", "-", basename(snap_dirs)))) |>
  filter(date >= as.Date("2025-01-01")) |> distinct(date, .keep_all = TRUE) |> arrange(date)

read_standings <- function(d) {
  f <- file.path(REPO, "live", format(d, "%Y"), sprintf("standings_global_%s.md", format(d, "%Y_%m_%d")))
  if (!file.exists(f)) return(NULL)
  x <- readLines(f, warn = FALSE)
  m <- regmatches(x, regexec("^\\|\\s*(\\d+)\\s*\\|\\s*(\\d+)\\s*\\|\\s*(.+?)\\s*\\|", x))
  m <- m[lengths(m) == 4]
  tibble(snap = d, team = map_chr(m, 4), points = as.numeric(map_chr(m, 3))) |>
    distinct(snap, team, .keep_all = TRUE)
}
read_matches <- function(dir, d) {
  map_dfr(list.files(dir, full.names = TRUE), function(f) {
    x <- readLines(f, warn = FALSE)
    team <- sub("<br />$", "", sub("^Team Name: ", "", x[grepl("^Team Name:", x)][1]))
    rows <- x[grepl("^\\|\\s*\\d+\\s*\\|\\s*\\d+\\s*\\|\\s*\\d{4}-\\d\\d-\\d\\d", x)]
    if (!length(rows)) return(NULL)
    p <- strsplit(rows, "\\|")
    tibble(snap = d, match_id = trimws(map_chr(p, 3)), date = as.Date(trimws(map_chr(p, 4))),
           team = team, opp = trimws(map_chr(p, 5)), win = trimws(map_chr(p, 6)) == "W")
  })
}

st <- map_dfr(snaps$date, read_standings)
snaps <- snaps |> filter(date %in% st$snap)
cat("snapshots:", nrow(snaps), "\n")

games <- map_dfr(seq_len(nrow(snaps))[-1], function(k) {
  prev <- snaps$date[k - 1]
  read_matches(snaps$dir[k], snaps$date[k]) |>
    filter(date > prev, date <= snaps$date[k]) |>
    mutate(prev_snap = prev)
}) |>
  # each match appears in both teams' files: keep one row per match
  mutate(a = pmin(team, opp)) |> filter(team == a) |> select(-a) |>
  distinct(snap, match_id, .keep_all = TRUE) |>
  left_join(st |> rename(prev_snap = snap, pts_team = points), by = c("prev_snap", "team")) |>
  left_join(st |> rename(prev_snap = snap, opp = team, pts_opp = points), by = c("prev_snap", "opp")) |>
  filter(!is.na(pts_team), !is.na(pts_opp)) |>
  mutate(diff = pts_team - pts_opp, y = as.integer(win)) |>
  arrange(date)
cat("matches with both ratings known before the match:", nrow(games), "\n")

train <- filter(games, date <  TEST_FROM)
test  <- filter(games, date >= TEST_FROM)

# ---- 2. fit P(win series) = logistic(b * diff) on TRAIN ----------
fit <- glm(y ~ 0 + diff, data = train, family = binomial)
b   <- unname(coef(fit)); scale_series <- log(10) / b
cat(sprintf("fitted series-level Elo scale: %.0f  (formula assumed 400)\n", scale_series))
# robustness: only matches where both teams were top-50 before the match (Major-level teams)
top50 <- st |> group_by(snap) |> slice_max(points, n = 50) |> ungroup() |> select(prev_snap = snap, team)
tr50 <- train |> semi_join(top50, by = c("prev_snap", "team")) |>
  semi_join(rename(top50, opp = team), by = c("prev_snap", "opp"))
scale_top50 <- log(10) / unname(coef(glm(y ~ 0 + diff, data = tr50, family = binomial)))
cat(sprintf("same fit, top-50 vs top-50 only (n = %d): scale %.0f\n", nrow(tr50), scale_top50))

elo  <- function(d, s) 1 / (1 + 10^(-d / s))
bo3  <- function(p) p^2 * (3 - 2 * p)
brier <- function(p, y) mean((p - y)^2)

# Map-level scale that reproduces the fitted series curve, assuming series are mostly Bo3
grid_d <- seq(-400, 400, 10)
target <- elo(grid_d, scale_series)
scale_map <- optimize(function(s) sum((bo3(elo(grid_d, s)) - target)^2), c(100, 3000))$minimum
cat(sprintf("implied map-level scale (if series are Bo3): %.0f\n", scale_map))

# ---- 3. out-of-sample comparison on TEST -------------------------
cmp <- tibble(
  model = c("coin flip (0.5)", "old engine: Elo 400 per map, Bo3",
            "Elo 400 per series", "fitted on train data"),
  brier = c(brier(0.5, test$y),
            brier(bo3(elo(test$diff, 400)), test$y),
            brier(elo(test$diff, 400), test$y),
            brier(elo(test$diff, scale_series), test$y)))
print(cmp)

# calibration table: predicted vs observed, by bins of predicted win chance
calib <- test |> mutate(p_old = bo3(elo(diff, 400)), p_fit = elo(diff, scale_series),
                        bin = cut(abs(diff), c(0, 50, 100, 200, 300, 2000), include.lowest = TRUE)) |>
  mutate(fav_y = if_else(diff >= 0, y, 1L - y),
         fav_old = if_else(diff >= 0, p_old, 1 - p_old),
         fav_fit = if_else(diff >= 0, p_fit, 1 - p_fit)) |>
  group_by(rating_gap = bin) |>
  summarise(n = n(), favourite_won = mean(fav_y), old_engine = mean(fav_old),
            fitted = mean(fav_fit), .groups = "drop")
print(calib)

# ---- 4. how much should matches AFTER the snapshot move a rating? ----
# Elo update inside each month: r <- r + K * (result - expected). K = 0 means "ignore recent matches".
run_k <- function(K, d) {
  d |> group_split(prev_snap) |> map_dfr(function(w) {
    r <- list(); p <- numeric(nrow(w))
    for (i in seq_len(nrow(w))) {
      a <- w$team[i]; o <- w$opp[i]
      ra <- if (is.null(r[[a]])) w$pts_team[i] else r[[a]]
      ro <- if (is.null(r[[o]])) w$pts_opp[i]  else r[[o]]
      p[i] <- elo(ra - ro, scale_series)
      r[[a]] <- ra + K * (w$y[i] - p[i]); r[[o]] <- ro - K * (w$y[i] - p[i])
    }
    tibble(p = p, y = w$y)
  }) |> summarise(K = K, brier = brier(p, y))
}
k_tbl <- map_dfr(c(0, 10, 20, 30, 45, 60, 80, 100, 130, 160), run_k, d = train)
print(k_tbl)
K_best <- k_tbl$K[which.min(k_tbl$brier)]
k_test <- bind_rows(run_k(0, test), run_k(K_best, test))
cat(sprintf("chosen K on train = %s; test Brier K=0: %.4f, K=%s: %.4f\n",
            K_best, k_test$brier[1], K_best, k_test$brier[2]))

# ---- 5. how uncertain is a rating? month-to-month change of points ----
vol <- st |> group_by(team) |> arrange(snap) |> mutate(chg = points - lag(points)) |>
  ungroup() |> filter(!is.na(chg)) |>
  inner_join(st |> group_by(snap) |> slice_max(points, n = 60) |> ungroup() |> select(snap, team),
             by = c("snap", "team"))
sd_month <- sd(vol$chg)
cat(sprintf("SD of monthly rating change, top-60 teams: %.0f points\n", sd_month))

params <- tibble(scale_series = scale_series, scale_top50 = scale_top50, scale_map = scale_map, K = K_best,
                 rating_sd_month = sd_month, n_train = nrow(train), n_test = nrow(test))
write_csv(params, file.path(OUT, "calibration_params.csv"))
write_csv(cmp, file.path(OUT, "calibration_brier.csv"))
write_csv(calib, file.path(OUT, "calibration_table.csv"))
write_csv(k_tbl, file.path(OUT, "calibration_k.csv"))
print(params)
