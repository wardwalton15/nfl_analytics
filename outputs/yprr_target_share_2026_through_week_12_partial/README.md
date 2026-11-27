# 2026 yards per estimated route run vs target share, REG through week 12 (4 of 16 games)
nflverse source timestamp: 2026-11-27 05:02:10 EST
Qualifiers: 40+ targets (95 players).
Targets: pass attempts with a listed receiver; no two-point tries or deleted plays (matches target_share.r).
Target share = player targets / all team targets this season. Traded players get one row per team.
Est. routes = sum over games of PFR offensive snaps x (team dropbacks / team offensive plays) in that game.
Dropbacks = qb_dropback (passes, sacks, scrambles). Offensive plays = pass, run, kneel, spike.
Caveat: assumes a player runs a route on every dropback he is on the field for; inflates routes
  (deflates Y/RR) for blocking TEs and RBs kept in protection.
Y/RR = receiving yards / est. routes.
Recreate: Rscript yprr_target_share.r 2026 12 40
