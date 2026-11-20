# 2026 10-0+ scoring runs, REG weeks 1-10
Coverage: 150 completed games, 32 teams, 228 runs of 10+ unanswered points.
nflverse source timestamp: 2026-11-19 13:13:13 EST
Source: https://nflreadr.nflverse.com/reference/load_pbp.html
Scoring events come from changes in total_home_score / total_away_score, so every way to score
counts (offense, defense, special teams, safeties) and penalty-nullified points do not.
A run is a maximal streak of consecutive scores by one team totaling run_size+ points.
Each streak counts once regardless of length; streaks carry across quarters and halves.
Every game's final play-by-play score was checked against the official schedule result.
Season totals, not per game: teams with a bye have fewer games (see games column).
Every run is in run_audit.csv. Y axis is reversed so fewer runs allowed sits higher.
Recreate: Rscript scoring_runs.r 2026 10 10 outputs/scoring_runs_2026_through_week_10/source_pbp.rds
