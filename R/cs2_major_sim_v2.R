# =============================================================
# CS2 Major Pick'Em engine  -  v2
# Changes from v1 follow the econometrics review (see CHANGES at the bottom).
#
# Inputs (same folder):
#   stage_teams.csv   team, seed, vrs_points, stage_entry, roster_adj, roster_change
#   major_teams_all.csv  team, vrs_points          (all 32 Major teams)
#   round1.csv        team_a, team_b              (real round 1 matchups)
#   major_results.csv date, team_a, team_b, winner (all Major matches so far)
#   maps.csv          team, map, wins, played      (last 3 months)
#   bootcamps.csv     team, tz_diff_to_sg, arrival_sg, assumed_days_before_stage
#   calibration_params.csv   output of calibrate_vrs.R
# =============================================================
suppressMessages({library(dplyr); library(readr); library(tidyr); library(purrr)})
set.seed(2026)

# ---- 0. SETTINGS -------------------------------------------------
STAGE_START <- as.Date("2026-12-02")
BO3_RULE    <- "all"        # Stage 3: every match Bo3 (Stage 1-2 used "decisive")
N_SEARCH    <- 10000        # simulations used to FIND the card
N_EVAL      <- 10000        # fresh simulations used to SCORE cards (never reused for search)
ADV_COUNTS_3_0 <- FALSE     # an "advance" pick counts only for 3-1 / 3-2
MAPS <- c("Ancient", "Anubis", "Cache", "Dust2", "Inferno", "Mirage", "Nuke")

cal <- read_csv("calibration_params.csv", show_col_types = FALSE)
SCALE_SERIES <- cal$scale_top50          # fitted on top-50 vs top-50 matches, train period only
K_UPDATE     <- cal$K                    # rating update per Major match, chosen on train period

elo <- function(d, s) 1 / (1 + 10^(-d / s))
bo3 <- function(p) p^2 * (3 - 2 * p)
bo5 <- function(p) p^3 * (1 + 3 * (1 - p) + 6 * (1 - p)^2)
# map-level scale that reproduces the fitted series curve when a series is a Bo3
grid_d <- seq(-400, 400, 10)
SCALE_MAP <- optimize(function(s) sum((bo3(elo(grid_d, s)) - elo(grid_d, SCALE_SERIES))^2),
                      c(100, 4000))$minimum

# Scenarios = plausible assumption sets. "base" is the best guess; the others move one
# assumption at a time (plus a plain VRS-only baseline).
scenarios <- tribble(
  ~name,             ~major_w, ~jetlag, ~stage_bonus, ~roster_mult, ~map_w, ~team_sd, ~extra_sd, ~permaban,
  "base",                 1,       2,          0,            1,       1,       75,        50,        0,
  "vrs_only",             0,       0,          0,            0,       0,        0,         0,        0,
  "no_major_update",      0,       2,          0,            1,       1,       75,        50,        0,
  "heavy_major_update", 1.5,       2,          0,            1,       1,       75,        50,        0,
  "high_uncertainty",     1,       2,          0,            1,       1,      113,        75,        0,
  "no_maps",              1,       2,          0,            1,       0,       75,        50,        0,
  "half_maps",            1,       2,          0,            1,     0.5,       75,        50,        0,
  "jetlag_4_exp_plus10",  1,       4,         10,            1,       1,       75,        50,        0,
  "fatigue_minus10",      1,       2,        -10,            1,       1,       75,        50,        0,
  "no_roster_penalty",    1,       2,          0,            0,       1,       75,        50,        0,
  "permaban_minus100",    1,       2,          0,            1,       1,       75,        50,     -100
)

# ---- 1. DATA ------------------------------------------------------
teams <- read_csv("stage_teams.csv", show_col_types = FALSE) |> arrange(seed)
r1    <- read_csv("round1.csv", show_col_types = FALSE)
all_teams <- read_csv("major_teams_all.csv", show_col_types = FALSE)   # team, vrs_points for all 32
res   <- if (file.exists("major_results.csv")) arrange(read_csv("major_results.csv", show_col_types = FALSE), date) else
           tibble(date = as.Date(character()), team_a = character(), team_b = character(), winner = character())
boot  <- read_csv("bootcamps.csv", show_col_types = FALSE)
mp    <- read_csv("maps.csv", show_col_types = FALSE)
n <- nrow(teams); TN <- teams$team

# ---- 2. RATING: VRS points updated with this Major's results ---------
# Elo update in VRS-point units: r <- r + K * w * (result - expected). w = 0 ignores the Major.
major_update <- function(w) {
  base <- setNames(all_teams$vrs_points, all_teams$team)   # every Major team, so any opponent is rated
  for (i in seq_len(nrow(res))) {
    a <- res$team_a[i]; b <- res$team_b[i]
    if (is.na(base[a]) || is.na(base[b])) next
    p <- elo(base[a] - base[b], SCALE_SERIES); y <- as.numeric(res$winner[i] == a)
    base[a] <- base[a] + K_UPDATE * w * (y - p); base[b] <- base[b] - K_UPDATE * w * (y - p)
  }
  unname(base[TN])
}

# ---- 3. MAPS: performance vs selection kept apart ---------------------
# WOFF = how well a team plays a map IF it is played (relative to its own average, shrunk).
# PREF = how much it wants the map (used only in the veto). Unplayed map = top ban, but if
#        forced onto it the team plays at its average (+ optional permaban penalty scenario).
PRIOR_MAPS <- 10   # shrinkage: a record is mixed with 10 imaginary maps at 50%
CAP        <- 150  # no single map shifts a rating by more than 150 points
map_tables <- function(permaban) {
  m <- expand_grid(team = TN, map = MAPS) |>
    left_join(select(mp, team, map, wins, played), by = c("team", "map")) |>
    mutate(wins = replace_na(wins, 0), played = replace_na(played, 0),
           wr = (wins + PRIOR_MAPS / 2) / (played + PRIOR_MAPS),
           off = pmax(-CAP, pmin(CAP, SCALE_MAP * log10(wr / (1 - wr))))) |>
    group_by(team) |>
    mutate(has_data = sum(played) > 0,
           off = if_else(played > 0, off - weighted.mean(off[played > 0], played[played > 0]), 0)) |>
    ungroup() |>
    mutate(woff = if_else(played == 0 & has_data, permaban, off),
           pref = if_else(played == 0 & has_data, -1000, off))
  to_mat <- function(col) {
    x <- m |> select(team, map, v = all_of(col)) |> pivot_wider(names_from = map, values_from = v)
    mm <- as.matrix(x[match(TN, x$team), MAPS]); rownames(mm) <- TN; mm
  }
  list(woff = to_mat("woff"), pref = to_mat("pref"))
}

# ---- 4. ONE SERIES ---------------------------------------------------
play_series <- function(a, b, bo, R, M, map_w) {
  e <- M$pref[a, ] - M$pref[b, ]; pool <- MAPS
  win_map <- function(m) runif(1) < elo(R[a] + map_w * M$woff[a, m] - R[b] - map_w * M$woff[b, m], SCALE_MAP)
  if (bo == 1) {
    turn <- 1
    while (length(pool) > 1) {
      pool <- pool[-(if (turn == 1) which.min(e[pool]) else which.max(e[pool]))]; turn <- -turn
    }
    return(win_map(pool))
  }
  pool <- pool[-which.min(e[pool])]; pool <- pool[-which.max(e[pool])]
  pa <- pool[which.max(e[pool])]; pool <- setdiff(pool, pa)
  pb <- pool[which.min(e[pool])]; pool <- setdiff(pool, pb)
  # real veto (HLTV): after the picks, each team bans one more map; the last map is the decider.
  # Each team bans the remaining map that is best for its opponent -> the middle map is left.
  pool <- pool[-which.min(e[pool])]; pool <- pool[-which.max(e[pool])]
  dec <- pool
  need <- (bo + 1) / 2; wa <- 0; wb <- 0
  for (m in c(pa, pb, dec)) {
    if (win_map(m)) wa <- wa + 1 else wb <- wb + 1
    if (wa == need || wb == need) break
  }
  wa == need
}

# ---- 5. ONE SWISS STAGE -----------------------------------------------
pairs_r1 <- cbind(match(r1$team_a, TN), match(r1$team_b, TN))
stopifnot(!anyNA(pairs_r1))
sim_swiss <- function(R, M, map_w) {
  w <- integer(n); l <- integer(n); opp <- vector("list", n); pairs <- pairs_r1
  for (round in 1:5) {
    if (round > 1) {
      active <- which(w < 3 & l < 3)
      diff <- sapply(1:n, function(i) sum(w[opp[[i]]] - l[opp[[i]]]))
      pairs <- NULL
      for (rec in unique(paste(w[active], l[active]))) {
        grp <- active[paste(w[active], l[active]) == rec]
        grp <- grp[order(-diff[grp], teams$seed[grp])]
        while (length(grp) >= 2) {
          a <- grp[1]; cand <- rev(grp[-1])
          b <- cand[!(cand %in% opp[[a]])][1]; if (is.na(b)) b <- cand[1]
          pairs <- rbind(pairs, c(a, b)); grp <- setdiff(grp, c(a, b))
        }
      }
    }
    for (k in seq_len(nrow(pairs))) {
      a <- pairs[k, 1]; b <- pairs[k, 2]
      bo <- if (BO3_RULE == "all" || w[a] == 2 || l[a] == 2) 3 else 1
      if (play_series(a, b, bo, R, M, map_w)) { w[a] <- w[a] + 1; l[b] <- l[b] + 1 }
      else { w[b] <- w[b] + 1; l[a] <- l[a] + 1 }
      opp[[a]] <- c(opp[[a]], b); opp[[b]] <- c(opp[[b]], a)
    }
  }
  paste0(w, "-", l)
}

# ---- 6. SCENARIO -> simulated records ------------------------------------
fixed_rating <- function(sc) {
  bt <- boot[match(TN, boot$team), ]
  days <- if_else(is.na(bt$arrival_sg), bt$assumed_days_before_stage,
                  as.numeric(STAGE_START - as.Date(bt$arrival_sg)))
  lag_h <- pmax(0, replace_na(bt$tz_diff_to_sg, 0) - replace_na(days, 0))
  major_update(sc$major_w) -
    sc$jetlag * lag_h +
    sc$stage_bonus * (teams$stage_entry < max(teams$stage_entry)) +
    sc$roster_mult * replace_na(teams$roster_adj, 0)
}
simulate <- function(sc, N) {
  R0 <- fixed_rating(sc); M <- map_tables(sc$permaban)
  sd_i <- sc$team_sd + sc$extra_sd * replace_na(teams$roster_change, 0)
  out <- t(replicate(N, {
    R <- R0 + rnorm(n, 0, sd_i)   # one form shock per team per simulated stage
    sim_swiss(R, M, sc$map_w)
  }))
  colnames(out) <- TN; out
}

# ---- 7. PICK'EM CARD -----------------------------------------------------
ok_adv <- if (ADV_COUNTS_3_0) c("3-0", "3-1", "3-2") else c("3-1", "3-2")
score_card <- function(card, S) {
  correct <- rowSums(S[, card$c30, drop = FALSE] == "3-0") +
             rowSums(S[, card$c03, drop = FALSE] == "0-3") +
             rowSums(matrix(S[, card$adv] %in% ok_adv, nrow = nrow(S)))
  mean(correct >= 5)
}
find_card <- function(S) {
  p30 <- colMeans(S == "3-0"); p03 <- colMeans(S == "0-3")
  pad <- setNames(colMeans(matrix(S %in% ok_adv, nrow = nrow(S))), colnames(S))
  c30 <- names(sort(p30, decreasing = TRUE))[1:2]
  c03 <- setdiff(names(sort(p03, decreasing = TRUE)), c30)[1:2]
  adv <- setdiff(names(sort(pad, decreasing = TRUE)), c(c30, c03))[1:6]
  card <- list(c30 = c30, adv = adv, c03 = c03); best <- score_card(card, S); improved <- TRUE
  while (improved) {
    improved <- FALSE
    for (slot in names(card)) for (i in seq_along(card[[slot]])) for (t in setdiff(TN, unlist(card))) {
      trial <- card; trial[[slot]][i] <- t; s <- score_card(trial, S)
      if (s > best + 1e-9) { best <- s; card <- trial; improved <- TRUE }
    }
  }
  card
}
card_label <- function(card) paste0("3-0: ", paste(sort(card$c30), collapse = ", "),
                                    " | adv: ", paste(sort(card$adv), collapse = ", "),
                                    " | 0-3: ", paste(sort(card$c03), collapse = ", "))

# ---- 8. RUN: every scenario finds a card on one set of sims, all cards are scored on fresh sims ----
cands <- list(); evals <- list(); probs <- list()
for (k in seq_len(nrow(scenarios))) {
  sc <- scenarios[k, ]
  cat(sprintf("[%d/%d] %s\n", k, nrow(scenarios), sc$name))
  S_search <- simulate(sc, N_SEARCH)
  cands[[sc$name]] <- find_card(S_search)
  evals[[sc$name]] <- simulate(sc, N_EVAL)          # independent draw: no search bias
  E <- evals[[sc$name]]
  probs[[sc$name]] <- tibble(scenario = sc$name, team = TN,
    p_3_0 = colMeans(E == "3-0"), p_adv_31_32 = colMeans(matrix(E %in% c("3-1", "3-2"), nrow = nrow(E))),
    p_advance = colMeans(substr(E, 1, 1) == "3"), p_0_3 = colMeans(E == "0-3"))
}
uniq <- cands[!duplicated(map_chr(cands, card_label))]
robust <- imap_dfr(uniq, function(card, found_in) {
  sc_scores <- map_dbl(evals, ~ score_card(card, .x))
  tibble(card = card_label(card), found_in = found_in,
         mean_p5 = mean(sc_scores), worst_p5 = min(sc_scores), base_p5 = sc_scores[["base"]],
         !!!as.list(round(sc_scores, 3)))
}) |> arrange(desc(mean_p5))

best <- robust[1, ]
se <- sqrt(best$base_p5 * (1 - best$base_p5) / N_EVAL)
prob_tbl <- bind_rows(probs)

write_csv(prob_tbl, "out_team_probabilities.csv")
write_csv(robust, "out_candidate_cards.csv")
cat("\n=== Team probabilities, base scenario (fresh simulations) ===\n")
print(prob_tbl |> filter(scenario == "base") |> select(-scenario) |> arrange(desc(p_advance)) |>
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = n)
cat("\n=== Candidate cards, scored on fresh simulations under every scenario ===\n")
print(robust |> select(found_in, mean_p5, worst_p5, base_p5) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
cat("\n=== Recommended card (best average across scenarios) ===\n", best$card, "\n")
cat(sprintf("P(>= 5 correct): base %.1f%% (+/- %.1f), average over scenarios %.1f%%, worst %.1f%%\n",
            100 * best$base_p5, 100 * 1.96 * se, 100 * best$mean_p5, 100 * best$worst_p5))

# ---- 9. PLAYOFFS (run once the 8 qualifiers and the bracket are known) ------
# bracket.csv: slot 1..8 in bracket order (QF1 = 1v2, QF2 = 3v4, ...), team
if (file.exists("bracket.csv")) {
  br <- read_csv("bracket.csv", show_col_types = FALSE) |> arrange(slot)
  sc <- scenarios[scenarios$name == "base", ]
  R0 <- setNames(fixed_rating(sc), TN); M <- map_tables(sc$permaban)
  idx <- match(br$team, TN)
  champs <- replicate(N_EVAL, {
    R <- R0 + rnorm(n, 0, sc$team_sd + sc$extra_sd * replace_na(teams$roster_change, 0))
    alive <- idx
    while (length(alive) > 1) {
      bo <- if (length(alive) == 2) 5 else 3
      alive <- sapply(seq(1, length(alive), 2), function(i)
        if (play_series(alive[i], alive[i + 1], bo, R, M, sc$map_w)) alive[i] else alive[i + 1])
    }
    TN[alive]
  })
  print(sort(table(champs) / N_EVAL, decreasing = TRUE))
}

# =============================================================
# CHANGES (v1 -> v2)
# 1  Win probability is estimated, not assumed (calibrate_vrs.R): logistic fit on ~9,000
#    past matches using only ratings published before each match; scored on later matches.
# 2  Adjustments are scenarios (ranges and both signs), not one fixed value each.
#    Roster penalty is per team (roster_adj column), not one number for everyone.
# 3  Map ratings: stronger shrinkage, a cap, weighted centring; map weight is a scenario.
# 4  Unplayed maps: affect the veto (banned first) but not the win chance if played anyway.
# 5  Form shock: each team gets one random rating shift per simulated stage, bigger for
#    teams with roster changes, so results inside a stage are correlated.
# 6  This Major's results update ratings with a weight (0, 1, 1.5) and K chosen on history.
# 7  The card is found on one set of simulations and scored on a fresh, independent set.
# 8  Cards from every scenario are scored under every scenario; the recommended card has
#    the best average (worst case reported too).
# =============================================================
