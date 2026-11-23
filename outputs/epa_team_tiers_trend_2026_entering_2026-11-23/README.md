# 2026 EPA/play team tiers with 4-game trend trails, REG games before 2026-11-23 (through week 11)
Coverage: 162 games, 32 teams, 18067 eligible plays.
nflverse source timestamp: 2026-11-23 16:15:04 EST
Logo = season-to-date offense EPA/play vs defense EPA/play allowed (same as epa_team_tiers.r date mode).
Trend line = straight path from the team's cumulative season position before its last 4 games to now.
Window is fitted to all logos and trail starts; the x and y axes use different scales to fill the panel.
Uses each team's own games, so bye weeks do not shorten the window. Hollow dot marks the start.
Trend colour: net EPA/play change >= +0.03 rising, <= -0.03 falling, otherwise neutral grey.
Biggest movers rank the same season net EPA/play change (net_change in team_summary.csv).
team_summary.csv also lists recent_*: EPA over only the last 4 games.
Tier cutoffs: Struggling < -0.20; Shaky [-0.20,-0.05); Middle [-0.05,0.05); Strong [0.05,0.20); Elite >= 0.20.
Play filter: run/pass, finite EPA, WP 2-98%; no kneels, spikes, two-point tries or deleted plays.
No opponent adjustment or predictive claim.
Recreate: Rscript epa_team_tiers_trend.r 2026 2026-11-23 4
