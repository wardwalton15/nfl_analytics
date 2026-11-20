# Run: Rscript scoring_runs.r [season=2026] [through_week=latest] [run_size=10] [optional PBP .rds]
# Counts 10-0+ scoring runs (10+ unanswered points) for and against every team, as a logo scatter.
# Packages: nflreadr, dplyr, ggplot2, ggpath, ragg.
.libPaths(c('/private/tmp/nfl-chart-r-library', .libPaths()))
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(grid)})
args <- commandArgs(trailingOnly = TRUE)
season_id <- if (length(args) >= 1) as.integer(args[1]) else 2026L
run_size <- if (length(args) >= 3) as.integer(args[3]) else 10L
pbp <- if (length(args) >= 4) readRDS(args[4]) else nflreadr::load_pbp(season_id)
source_time <- attr(pbp, 'nflverse_timestamp')
reg <- pbp |> filter(season == season_id, season_type == 'REG', !coalesce(play_deleted == 1, FALSE))
week_id <- if (length(args) >= 2) as.integer(args[2]) else max(reg$week)
stopifnot(!is.na(season_id), week_id %in% 1:18, run_size >= 1)
reg <- reg |> filter(week <= week_id)

# Only completed games: a run in a game still in progress could still grow or be answered.
sched <- nflreadr::load_schedules(season_id) |> filter(game_type == 'REG', week <= week_id)
final <- sched |> filter(!is.na(result))
reg <- reg |> filter(game_id %in% final$game_id)
scheduled <- sum(sched$week == week_id); played <- sum(final$week == week_id)
partial <- played < scheduled
out_dir <- sprintf('outputs/scoring_runs_%s_through_week_%s%s',
                   season_id, week_id, if (partial) '_partial' else '')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(reg, file.path(out_dir, 'source_pbp.rds'))

# Scoring events from the running scoreboard (total_*_score is the score after each play).
# Score changes capture every way to score, including defensive/special-teams TDs, safeties
# and defensive 2-point returns, and they ignore plays whose points were wiped out by penalty.
events <- reg |>
  arrange(game_id, play_id) |>
  group_by(game_id) |>
  # Some non-plays (e.g. timeouts) carry a stale score; real scores never fall, so take the
  # running max. The final-score check below confirms the result.
  mutate(total_home_score = cummax(total_home_score), total_away_score = cummax(total_away_score),
         home_pts = total_home_score - lag(total_home_score, default = 0),
         away_pts = total_away_score - lag(total_away_score, default = 0)) |>
  ungroup() |>
  filter(home_pts != 0 | away_pts != 0)
stopifnot(all(events$home_pts >= 0), all(events$away_pts >= 0),
          !any(events$home_pts > 0 & events$away_pts > 0))
events <- events |>
  transmute(game_id, play_id, week, qtr, home_team, away_team,
            scorer = if_else(home_pts > 0, home_team, away_team),
            points = home_pts + away_pts, home_score = total_home_score,
            away_score = total_away_score,
            score_before = sprintf('%s-%s', total_away_score - away_pts, total_home_score - home_pts), desc)

# The play-by-play scoreboard must end at the official final score for every game.
check <- events |> group_by(game_id) |> slice_tail(n = 1) |> ungroup() |>
  select(game_id, home_score, away_score) |>
  right_join(final |> select(game_id, final_home = home_score, final_away = away_score), by = 'game_id') |>
  mutate(across(c(home_score, away_score), \(x) coalesce(x, 0)))
bad <- check |> filter(home_score != final_home | away_score != final_away)
if (nrow(bad)) { print(bad); stop('Play-by-play scores do not match final scores.') }

# A run is a maximal streak of consecutive scores by one team. It counts once, no matter how
# long it gets (17-0 is one run, not two), and it carries across quarters and halves.
runs <- events |>
  group_by(game_id) |>
  mutate(streak = cumsum(scorer != lag(scorer, default = ''))) |>
  group_by(game_id, week, home_team, away_team, streak, scorer) |>
  summarise(points = sum(points), scores = n(),
            start_score = first(score_before),
            end_score = sprintf('%s-%s', last(away_score), last(home_score)),
            start_qtr = first(qtr), end_qtr = last(qtr), .groups = 'drop') |>
  filter(points >= run_size) |>
  mutate(opponent = if_else(scorer == home_team, away_team, home_team)) |>
  select(game_id, week, team = scorer, opponent, points, scores,
         `start_score (away-home)` = start_score, `end_score (away-home)` = end_score,
         start_qtr, end_qtr)
write.csv(runs, file.path(out_dir, 'run_audit.csv'), row.names = FALSE)

games <- bind_rows(final |> select(game_id, team = home_team), final |> select(game_id, team = away_team)) |>
  count(team, name = 'games')
teams <- games |>
  left_join(count(runs, team, name = 'runs_for'), by = 'team') |>
  left_join(count(runs, team = opponent, name = 'runs_allowed'), by = 'team') |>
  mutate(across(c(runs_for, runs_allowed), \(x) coalesce(x, 0L)),
         net_runs = runs_for - runs_allowed) |>
  arrange(desc(net_runs), desc(runs_for), team)
stopifnot(nrow(teams) == 32L, sum(teams$runs_for) == nrow(runs), sum(teams$runs_allowed) == nrow(runs))
write.csv(teams, file.path(out_dir, 'team_summary.csv'), row.names = FALSE)

# Reuse existing logos, then download missing ones from nflverse team metadata.
meta <- nflreadr::load_teams()
logo_dir <- file.path(out_dir, 'logos')
dir.create(logo_dir, showWarnings = FALSE)
existing_dirs <- c('outputs/epa_team_tiers_2026_entering_2026-11-17/logos',
                   'outputs/epa_team_tiers_trend_2026_entering_2026-11-17/logos')
for (tm in teams$team) {
  dest <- file.path(logo_dir, paste0(tm, '.png'))
  existing <- file.path(existing_dirs, paste0(tm, '.png'))
  existing <- existing[file.exists(existing)]
  if (!file.exists(dest) && length(existing)) file.copy(existing[1], dest)
  if (!file.exists(dest)) {
    url <- meta$team_logo_espn[match(tm, meta$team_abbr)]
    if (is.na(url)) stop('No logo available for ', tm)
    download.file(url, dest, mode = 'wb', quiet = TRUE)
  }
}
teams$logo <- file.path(logo_dir, paste0(teams$team, '.png'))

# Runs allowed axis is flipped so up/right always means better, matching the team tiers chart.
# Integer counts stack teams on identical points, so logos are spread deterministically;
# a dot and leader marks each displaced team's true location.
xl <- c(-.6, max(teams$runs_for) + .6)
yl <- c(-.6, max(teams$runs_allowed) + .6)
asp <- 1.2
anchor <- cbind((teams$runs_for - xl[1]) / diff(xl),
                asp * (yl[2] - teams$runs_allowed) / diff(yl))
pos <- anchor
min_distance <- .083
for (iteration in 1:800) {
  pos <- pos + .012 * (anchor - pos)
  for (i in 1:(nrow(pos) - 1)) for (j in (i + 1):nrow(pos)) {
    delta <- pos[j, ] - pos[i, ]; distance <- sqrt(sum(delta^2))
    if (distance < min_distance) {
      direction <- if (distance < 1e-10) c(cos(i + j), sin(i + j)) else delta / distance
      push <- direction * (min_distance - distance) * .5
      pos[i, ] <- pos[i, ] - push; pos[j, ] <- pos[j, ] + push
    }
  }
  pos[, 1] <- pmax(min_distance / 2, pmin(1 - min_distance / 2, pos[, 1]))
  pos[, 2] <- pmax(min_distance / 2, pmin(asp - min_distance / 2, pos[, 2]))
}
teams$logo_x <- xl[1] + pos[, 1] * diff(xl); teams$logo_y <- yl[2] - pos[, 2] / asp * diff(yl)
teams$moved <- sqrt(rowSums((pos - anchor)^2)) > .005
write.csv(teams |> select(team, runs_for, runs_allowed, logo_x, logo_y, moved),
          file.path(out_dir, 'logo_positions.csv'), row.names = FALSE)

bg <- '#F7F3EA'; ink <- '#292923'; muted <- '#716E64'; good <- '#2E7058'; bad <- '#944D4B'
mid_x <- mean(teams$runs_for)
diag_lim <- c(min(xl[1], yl[1]), max(xl[2], yl[2]))
plot <- ggplot(teams) +
  annotate('polygon', x = c(diag_lim[1], diag_lim[2], diag_lim[2]), y = c(diag_lim[1], diag_lim[1], diag_lim[2]),
           fill = '#CFE3D6', alpha = .55) +
  annotate('polygon', x = c(diag_lim[1], diag_lim[1], diag_lim[2]), y = c(diag_lim[1], diag_lim[2], diag_lim[2]),
           fill = '#EED8D3', alpha = .55) +
  geom_abline(intercept = 0, slope = -1, color = '#898477', linewidth = .4, linetype = 'dashed') +
  geom_hline(yintercept = mean(teams$runs_allowed), color = '#B5AE9F', linewidth = .3) +
  geom_vline(xintercept = mid_x, color = '#B5AE9F', linewidth = .3) +
  geom_segment(data = filter(teams, moved),
               aes(x = runs_for, y = runs_allowed, xend = logo_x, yend = logo_y),
               color = muted, linewidth = .4) +
  geom_point(data = filter(teams, moved), aes(runs_for, runs_allowed), color = muted, size = 1.1) +
  ggpath::geom_from_path(aes(logo_x, logo_y, path = logo), width = .070) +
  scale_x_continuous(breaks = seq(0, xl[2], by = 2)) +
  scale_y_reverse(breaks = seq(0, yl[2], by = 2)) +
  coord_cartesian(xlim = xl, ylim = rev(yl), expand = FALSE) +
  labs(x = sprintf('%s-0+ RUNS  →', run_size), y = sprintf('%s-0+ RUNS ALLOWED  →  (FEWER IS UP)', run_size)) +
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
  grid.roundrect(x = .225, y = .940, width = .33, height = .029,
                 r = unit(.008, 'npc'), gp = gpar(fill = good, col = NA))
  txt(sprintf('%s  /  THRU WEEK %02d%s', season_id, week_id, if (partial) '*' else ''),
      .225, .940, 13, bg, 'bold', 'center')
  txt(sprintf('%s-0 RUNS', run_size), .06, .885, 38, face = 'bold')
  grid.lines(x = c(.06, .92), y = c(.842, .842), gp = gpar(col = '#C7C0B1', lwd = 1))
  txt('UNANSWERED SCORING STREAKS', .065, .822, 12, face = 'bold')
  txt('BETTER TEAMS  ↗', .92, .822, 12, good, 'bold', 'right')
  print(plot, newpage = FALSE, vp = viewport(x = .485, y = .5, width = .93, height = .62))
  grid.roundrect(x = .065 + .135, y = .178, width = .27, height = .027,
                 r = unit(.005, 'npc'), gp = gpar(fill = '#CFE3D6', col = NA))
  txt('MORE RUNS THAN ALLOWED', .2, .178, 9.8, good, 'bold', 'center')
  grid.roundrect(x = .35 + .135, y = .178, width = .27, height = .027,
                 r = unit(.005, 'npc'), gp = gpar(fill = '#EED8D3', col = NA))
  txt('MORE ALLOWED THAN RUNS', .485, .178, 9.8, bad, 'bold', 'center')
  txt(sprintf('A run = %s+ straight points by one team. Each streak counts once (17-0 = 1 run).', run_size),
      .065, .145, 10, muted)
  txt('Streaks carry across halves. Includes defensive and special teams scores.', .065, .126, 10, muted)
  txt('Dashed line = even. Solid lines = league average.', .065, .107, 10, muted)
  if (partial) txt(sprintf('*Week %s in progress: %s of %s games included.', week_id, played, scheduled),
                   .065, .088, 10, muted, 'bold')
  txt('SOURCE: NFLVERSE', .065, .062, 11, muted, 'bold')
  txt('WARD WALTON', .92, .062, 11, muted, 'bold', 'right')
  dev.off()
}
draw_poster(file.path(out_dir, 'scoring_runs_tiktok.png'))
draw_poster(file.path(out_dir, 'scoring_runs_tiktok_2x.png'), 2)
writeLines(c(
  sprintf('# %s %s-0+ scoring runs, REG weeks 1-%s%s', season_id, run_size, week_id,
          if (partial) sprintf(' (week %s partial: %s of %s games)', week_id, played, scheduled) else ''),
  sprintf('Coverage: %s completed games, %s teams, %s runs of %s+ unanswered points.',
          nrow(final), nrow(teams), nrow(runs), run_size),
  paste('nflverse source timestamp:', paste(source_time, collapse = ' ')),
  'Source: https://nflreadr.nflverse.com/reference/load_pbp.html',
  'Scoring events come from changes in total_home_score / total_away_score, so every way to score',
  'counts (offense, defense, special teams, safeties) and penalty-nullified points do not.',
  'A run is a maximal streak of consecutive scores by one team totaling run_size+ points.',
  'Each streak counts once regardless of length; streaks carry across quarters and halves.',
  'Every game\'s final play-by-play score was checked against the official schedule result.',
  'Season totals, not per game: teams with a bye have fewer games (see games column).',
  'Every run is in run_audit.csv. Y axis is reversed so fewer runs allowed sits higher.',
  sprintf('Recreate: Rscript scoring_runs.r %s %s %s %s', season_id, week_id, run_size,
          file.path(out_dir, 'source_pbp.rds'))
), file.path(out_dir, 'README.md'))
print(teams |> select(team, games, runs_for, runs_allowed, net_runs), n = 32)
message('Saved chart and audit files to ', out_dir)
