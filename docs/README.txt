CS2 Major engine - Stage 3 run (PGL Major Singapore 2026)

Run in R (Positron), with this folder as the working directory:

  install.packages(c("dplyr", "readr", "tidyr", "purrr"))   # once
  source("cs2_major_sim_v2.R")

Takes about 10 minutes. For a quick test, set N_SEARCH and N_EVAL to 1000 at the top
of cs2_major_sim_v2.R. Results go to out_team_probabilities.csv and out_candidate_cards.csv.
Your numbers will differ slightly from mine (Monte Carlo noise, about +/- 1 point).

Files the engine reads:
  stage_teams.csv          16 Stage 3 teams: seed, VRS points, roster penalty
  round1.csv               official round 1 matchups
  major_teams_all.csv      VRS points for all 32 Major teams
  major_results.csv        matches used to update ratings (Major + November)
  maps.csv                 map stats, last 3 months
  bootcamps.csv            travel / arrival info
  calibration_params.csv   fitted win-probability scale (from calibrate_vrs.R)

Optional:
  build_stage3.R           rebuilds stage_teams.csv, round1.csv, major_teams_all.csv
                           (needs teams.csv and vrs_standings_2026_11_02.csv, included)
  calibrate_vrs.R          re-estimates calibration_params.csv; needs a clone of
                           github.com/ValveSoftware/counter-strike_regional_standings
                           Rscript calibrate_vrs.R <repo-folder> .
