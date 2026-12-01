# 2026 net EPA/play vs strength of schedule, REG games before 2026-11-24 (through week 11)
Coverage: 163 games, 32 teams, 18185 eligible plays.
nflverse source timestamp: 2026-11-24 15:08:19 EST
Source: https://nflreadr.nflverse.com/reference/load_pbp.html
Y: net EPA/play = mean offensive EPA minus mean EPA allowed (play-weighted, season to date).
X: SOS = mean over the team's games of the opponent's net EPA/play, computed with every
   game against this team removed (rematches included). sos_raw keeps those games.
SOS is past schedule only (games already played), not remaining schedule.
Neither axis is opponent-adjusted beyond this; the chart is descriptive, not predictive.
Play filter: run/pass, finite EPA, WP 2-98%; no kneels, spikes, two-point tries or deleted plays.
Quadrant labels are editorial. Dashed lines mark zero (league-average) on each axis.
Logos are separated deterministically for readability. Leaders/dots show displaced true locations.
Per-game opponent ratings are in schedule_audit.csv.
Recreate: Rscript epa_sos.r 2026 2026-11-24
