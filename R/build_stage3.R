# =============================================================
# build_stage3.R  -  creates the Stage 3 input files for cs2_major_sim_v2.R
# Usage: Rscript build_stage3.R "<3-2 team 1>" "<3-2 team 2>" "<3-2 team 3>"
#        (the three 3-2 qualifiers, best seed first, as PGL lists them)
# Run it in the folder that holds the data files.
# =============================================================
suppressMessages({library(dplyr); library(readr)})
q32 <- commandArgs(trailingOnly = TRUE)
stopifnot(length(q32) == 3)

ROSTER_ADJ <- c("Astralis" = -40, "Legacy" = -15, "FUT" = -10)   # rating points, edit here

vrs   <- read_csv("vrs_standings_2026_11_02.csv", show_col_types = FALSE)
teams <- read_csv("teams.csv", show_col_types = FALSE)

invites <- c("MOUZ", "Vitality", "FURIA", "Aurora", "Spirit", "BETBOOM", "Falcons", "Legacy")
quals   <- c("FUT", "G2", "Ninjas in Pyjamas", "1win", "Astralis", q32)   # Stage 2 record, then seed
order   <- c(invites, quals)

points_of <- function(t) vrs$vrs_points[match(teams$vrs_name[match(t, teams$team)], vrs$team)]

stage_teams <- tibble(
  team          = order,
  seed          = seq_along(order),
  vrs_points    = points_of(order),
  stage_entry   = teams$stage_entry[match(order, teams$team)],
  roster_adj    = unname(ifelse(order %in% names(ROSTER_ADJ), ROSTER_ADJ[order], 0)),
  roster_change = as.integer(order %in% names(ROSTER_ADJ))
)
stopifnot(!anyNA(stage_teams$vrs_points))
write_csv(stage_teams, "stage_teams.csv")

# Round 1 from the official PGL bracket (invited team vs Stage 2 qualifier)
round1 <- tribble(~team_a, ~team_b,
  "Falcons", "100 Thieves", "BETBOOM", "Nemiga", "Spirit", "Astralis", "MOUZ", "FUT",
  "Vitality", "G2", "Legacy", "Natus Vincere", "FURIA", "Ninjas in Pyjamas", "Aurora", "1win")
write_csv(round1, "round1.csv")

# Ratings for every Major team, so any Major opponent can update a rating
write_csv(tibble(team = teams$team, vrs_points = points_of(teams$team)), "major_teams_all.csv")

cat("Round 1:\n"); print(round1)
