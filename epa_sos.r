# Run: Rscript epa_sos.r [season=2026] [YYYY-MM-DD = today] [optional PBP .rds]
# Scatter of season-to-date net EPA/play vs strength of schedule faced so far.
# SOS = mean, over a team's games, of that opponent's net EPA/play in its OTHER games
# (games against the team itself are removed so a team doesn't grade its own schedule).
# Packages: nflreadr, dplyr, ggplot2, ggpath, ragg.
.libPaths(c('/private/tmp/nfl-chart-r-library', .libPaths()))
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(grid)})
args <- commandArgs(trailingOnly = TRUE)
season_id <- if (length(args) >= 1) as.integer(args[1]) else 2026L
before_date <- if (length(args) >= 2) as.Date(args[2]) else Sys.Date()
stopifnot(!is.na(season_id), !is.na(before_date))
out_dir <- sprintf('outputs/epa_sos_%s_entering_%s', season_id, before_date)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
cache <- file.path(out_dir, 'source_pbp.rds')
source_path <- if (length(args) >= 3) args[3] else if (file.exists(cache)) cache else NULL
pbp <- if (!is.null(source_path)) readRDS(source_path) else nflreadr::load_pbp(season_id)
source_time <- attr(pbp, 'nflverse_timestamp')
season_pbp <- pbp |>
  filter(season == season_id, season_type == 'REG', !coalesce(play_deleted == 1, FALSE),
         as.Date(game_date) < before_date)
if (!nrow(season_pbp)) stop('No REG plays before ', before_date)
week_id <- max(season_pbp$week)
plays <- season_pbp |>
  filter(play_type %in% c('run', 'pass'), is.finite(epa),
         !is.na(posteam), !is.na(defteam), coalesce(qb_kneel, 0) == 0,
         coalesce(qb_spike, 0) == 0, coalesce(two_point_attempt, 0) == 0,
         between(wp, .02, .98))
if (!nrow(plays)) stop('No eligible plays before ', before_date)
stopifnot(!anyDuplicated(plays[c('game_id', 'play_id')]))
saveRDS(season_pbp, cache)

# Per team-game EPA sums so opponent ratings can drop specific games.
team_games <- bind_rows(
  plays |> group_by(team = posteam, opp = defteam, game_id) |>
    summarise(off_n = n(), off_sum = sum(epa), def_n = 0L, def_sum = 0, .groups = 'drop'),
  plays |> group_by(team = defteam, opp = posteam, game_id) |>
    summarise(off_n = 0L, off_sum = 0, def_n = n(), def_sum = sum(epa), .groups = 'drop')
) |>
  group_by(team, opp, game_id) |>
  summarise(across(c(off_n, off_sum, def_n, def_sum), sum), .groups = 'drop')
stopifnot(!anyDuplicated(team_games[c('team', 'game_id')]))
season_totals <- team_games |> group_by(team) |>
  summarise(games = n(), across(c(off_n, off_sum, def_n, def_sum), sum), .groups = 'drop') |>
  mutate(offense_epa = off_sum / off_n, defense_epa_allowed = def_sum / def_n,
         net_epa = offense_epa - defense_epa_allowed)
# Opponent's totals minus every game it played against this team (handles division rematches).
vs_team <- team_games |> rename(team = opp, opp = team) |> group_by(team, opp) |>
  summarise(across(c(off_n, off_sum, def_n, def_sum), sum), .groups = 'drop')
opp_rating <- season_totals |> select(opp = team, off_n, off_sum, def_n, def_sum) |>
  inner_join(vs_team, by = 'opp', suffix = c('', '_vs'), relationship = 'one-to-many') |>
  transmute(team, opp,
            opp_net_raw = off_sum / off_n - def_sum / def_n,
            opp_net_adj = (off_sum - off_sum_vs) / (off_n - off_n_vs) -
                          (def_sum - def_sum_vs) / (def_n - def_n_vs))
schedule <- team_games |> select(team, opp, game_id) |>
  left_join(opp_rating, by = c('team', 'opp'))
# An opponent with no other games has no independent rating; fall back to its raw number.
schedule <- schedule |> mutate(opp_net = ifelse(is.finite(opp_net_adj), opp_net_adj, opp_net_raw))
stopifnot(all(is.finite(schedule$opp_net)))
sos <- schedule |> group_by(team) |>
  summarise(sos = mean(opp_net), sos_raw = mean(opp_net_raw),
            opponents = paste(opp, collapse = ' '), .groups = 'drop')
teams <- season_totals |> inner_join(sos, by = 'team') |>
  select(team, games, offense_epa, defense_epa_allowed, net_epa, sos, sos_raw, opponents) |>
  arrange(desc(net_epa), team)
games_n <- n_distinct(plays$game_id)
stopifnot(nrow(teams) == 32, all(is.finite(teams$net_epa)), all(is.finite(teams$sos)))
write.csv(teams, file.path(out_dir, 'team_summary.csv'), row.names = FALSE)
write.csv(schedule, file.path(out_dir, 'schedule_audit.csv'), row.names = FALSE)

# Reuse existing logos, then download missing ones from nflverse team metadata.
logo_dir <- file.path(out_dir, 'logos')
dir.create(logo_dir, showWarnings = FALSE)
for (tm in teams$team) {
  dest <- file.path(logo_dir, paste0(tm, '.png'))
  existing <- file.path('outputs/first_down_drives_2025/logos', paste0(tm, '.png'))
  if (!file.exists(dest) && file.exists(existing)) file.copy(existing, dest)
  if (!file.exists(dest)) {
    meta <- nflreadr::load_teams()
    url <- meta$team_logo_espn[match(tm, meta$team_abbr)]
    if (is.na(url)) stop('No logo available for ', tm)
    download.file(url, dest, mode = 'wb', quiet = TRUE)
  }
}
teams$logo <- file.path(logo_dir, paste0(teams$team, '.png'))

# Crop each axis to the teams, keeping zero visible so the quadrants always read.
xr <- range(c(teams$sos, 0)); yr <- range(c(teams$net_epa, 0))
xl <- xr + c(-1, 1) * diff(xr) * .10; yl <- yr + c(-1, 1) * diff(yr) * .09
asp <- 1.2

# Deterministic collision resolution in panel units (width = 1, height = asp).
anchor <- cbind((teams$sos - xl[1]) / diff(xl), asp * (teams$net_epa - yl[1]) / diff(yl))
pos <- anchor
min_distance <- .083
for (iteration in 1:800) {
  pos <- pos + .012 * (anchor - pos)
  for (i in 1:(nrow(pos) - 1)) for (j in (i + 1):nrow(pos)) {
    delta <- pos[j, ] - pos[i, ]; distance <- sqrt(sum(delta^2))
    if (distance < min_distance) {
      direction <- if (distance < 1e-10) c(1, 0) else delta / distance
      push <- direction * (min_distance - distance) * .5
      pos[i, ] <- pos[i, ] - push; pos[j, ] <- pos[j, ] + push
    }
  }
  pos[, 1] <- pmax(min_distance / 2, pmin(1 - min_distance / 2, pos[, 1]))
  pos[, 2] <- pmax(min_distance / 2, pmin(asp - min_distance / 2, pos[, 2]))
}
teams$logo_x <- xl[1] + pos[, 1] * diff(xl); teams$logo_y <- yl[1] + pos[, 2] / asp * diff(yl)
teams$moved <- sqrt(rowSums((pos - anchor)^2)) > .005
write.csv(teams |> select(team, sos, net_epa, logo_x, logo_y, moved),
          file.path(out_dir, 'logo_positions.csv'), row.names = FALSE)

bg <- '#F7F3EA'; ink <- '#292923'; muted <- '#716E64'; green <- '#2E7058'; red <- '#944D4B'
# Quadrant shading: good team vs tough slate is the strongest résumé.
quads <- data.frame(
  xmin = c(0, xl[1], xl[1], 0), xmax = c(xl[2], 0, 0, xl[2]),
  ymin = c(0, 0, yl[1], yl[1]), ymax = c(yl[2], yl[2], 0, 0),
  fill = c('#CFE3D6', '#E8E5DC', '#EED8D3', '#E8E5DC'))
qlab <- data.frame(
  x = c(xl[2], xl[1], xl[1], xl[2]) - c(1, -1, -1, 1) * diff(xl) * .02,
  y = c(yl[2], yl[2], yl[1], yl[1]) - c(1, 1, -1, -1) * diff(yl) * .02,
  hjust = c(1, 0, 0, 1), vjust = c(1, 1, 0, 0),
  label = c('PROVEN', 'UNTESTED', 'NO EXCUSES', 'BATTLE-WORN'),
  color = c(green, muted, red, muted))
break_step <- .1
plot <- ggplot() +
  geom_rect(data = quads, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill)) +
  scale_fill_identity() +
  geom_hline(yintercept = 0, color = '#898477', linewidth = .35, linetype = 'dashed', alpha = .65) +
  geom_vline(xintercept = 0, color = '#898477', linewidth = .35, linetype = 'dashed', alpha = .65) +
  geom_text(data = qlab, aes(x, y, label = label, hjust = hjust, vjust = vjust, color = color),
            family = 'Arial', fontface = 'bold', size = 3.6) +
  scale_color_identity() +
  geom_segment(data = filter(teams, moved), aes(x = sos, y = net_epa, xend = logo_x, yend = logo_y),
               color = muted, linewidth = .4) +
  geom_point(data = filter(teams, moved), aes(sos, net_epa), color = muted, size = 1.1) +
  ggpath::geom_from_path(data = teams, aes(logo_x, logo_y, path = logo), width = .070) +
  scale_x_continuous(breaks = seq(ceiling(xl[1] / .05), floor(xl[2] / .05)) * .05,
                     labels = function(x) sub('-', '−', sprintf('%+.2f', ifelse(abs(x) < 1e-8, 0, x)))) +
  scale_y_continuous(breaks = seq(ceiling(yl[1] / break_step), floor(yl[2] / break_step)) * break_step,
                     labels = function(x) sub('-', '−', sprintf('%+.1f', ifelse(abs(x) < 1e-8, 0, x)))) +
  coord_cartesian(xlim = xl, ylim = yl, expand = FALSE) +
  labs(x = 'STRENGTH OF SCHEDULE  →  TOUGHER', y = 'NET EPA / PLAY  →  BETTER') +
  theme_minimal(base_family = 'Arial', base_size = 12) +
  theme(aspect.ratio = asp, plot.background = element_rect(fill = bg, color = NA),
        panel.grid = element_blank(),
        panel.border = element_rect(fill = NA, color = '#C7C0B1', linewidth = .5),
        axis.text = element_text(color = muted, size = 11),
        axis.title = element_text(color = ink, size = 12, face = 'bold'),
        axis.title.x = element_text(margin = margin(t = 12)),
        axis.title.y = element_text(margin = margin(r = 10)),
        plot.margin = margin(5, 5, 5, 5))

draw_poster <- function(path, scale = 1) {
  ragg::agg_png(path, width = 1080 * scale, height = 1920 * scale, res = 144 * scale, background = bg)
  grid.newpage()
  txt <- function(label, x, y, size, color = ink, face = 'plain', just = 'left') {
    grid.text(label, x, y, just = just,
              gp = gpar(fontfamily = 'Arial', fontsize = size, col = color, fontface = face))
  }
  grid.roundrect(x = .205, y = .940, width = .29, height = .029,
                 r = unit(.008, 'npc'), gp = gpar(fill = green, col = NA))
  txt(sprintf('%s  /  THRU WEEK %02d', season_id, week_id), .205, .940, 13, bg, 'bold', 'center')
  txt('WHO HAVE THEY BEATEN?', .06, .885, 34, face = 'bold')
  grid.lines(x = c(.06, .92), y = c(.842, .842), gp = gpar(col = '#C7C0B1', lwd = 1))
  txt('NET EPA / PLAY  vs  SCHEDULE', .065, .822, 12, face = 'bold')
  txt('PROVEN TEAMS  ↗', .92, .822, 12, green, 'bold', 'right')
  print(plot, newpage = FALSE, vp = viewport(x = .485, y = .5, width = .93, height = .62))
  txt('STRENGTH OF SCHEDULE = AVG NET EPA / PLAY OF OPPONENTS', .065, .162, 11, face = 'bold')
  txt('Opponents rated on their other games only, so a team never grades its own slate.',
      .065, .135, 10, muted)
  txt('Net EPA / play = offense EPA / play minus defense EPA / play allowed.', .065, .112, 10, muted)
  txt('SOURCE: NFLVERSE', .065, .062, 11, muted, 'bold')
  txt('WARD WALTON', .92, .062, 11, muted, 'bold', 'right')
  dev.off()
}
draw_poster(file.path(out_dir, 'epa_sos_tiktok.png'))
draw_poster(file.path(out_dir, 'epa_sos_tiktok_2x.png'), 2)
writeLines(c(
  sprintf('# %s net EPA/play vs strength of schedule, REG games before %s (through week %s)',
          season_id, before_date, week_id),
  sprintf('Coverage: %s games, %s teams, %s eligible plays.', games_n, nrow(teams), nrow(plays)),
  paste('nflverse source timestamp:', paste(source_time, collapse = ' ')),
  'Source: https://nflreadr.nflverse.com/reference/load_pbp.html',
  'Y: net EPA/play = mean offensive EPA minus mean EPA allowed (play-weighted, season to date).',
  'X: SOS = mean over the team\'s games of the opponent\'s net EPA/play, computed with every',
  '   game against this team removed (rematches included). sos_raw keeps those games.',
  'SOS is past schedule only (games already played), not remaining schedule.',
  'Neither axis is opponent-adjusted beyond this; the chart is descriptive, not predictive.',
  'Play filter: run/pass, finite EPA, WP 2-98%; no kneels, spikes, two-point tries or deleted plays.',
  'Quadrant labels are editorial. Dashed lines mark zero (league-average) on each axis.',
  'Logos are separated deterministically for readability. Leaders/dots show displaced true locations.',
  'Per-game opponent ratings are in schedule_audit.csv.',
  sprintf('Recreate: Rscript epa_sos.r %s %s', season_id, before_date)
), file.path(out_dir, 'README.md'))
print(teams |> select(team, games, net_epa, sos, sos_raw), n = 32)
message('Saved chart and audit files to ', out_dir)
