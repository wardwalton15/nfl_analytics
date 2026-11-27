# Run: Rscript yprr_target_share.r [season=2026] [through_week=latest] [min_targets=40] [optional PBP .rds]
# Receiving yards per ESTIMATED route run vs target share, pass catchers with min_targets+ targets.
# nflverse has no 2026 route data, so routes are estimated per game:
#   est. routes = player offensive snaps (PFR) x team dropback share of offensive plays in that game.
# This overstates routes for in-line TEs / pass-pro RBs (snaps where they blocked count as routes).
# Packages: nflreadr, dplyr, ggplot2, ggrepel, ragg, scales.
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(grid)})
args <- commandArgs(trailingOnly = TRUE)
season_id <- if (length(args) >= 1) as.integer(args[1]) else 2026L
min_targets <- if (length(args) >= 3) as.integer(args[3]) else 40L
pbp <- if (length(args) >= 4) readRDS(args[4]) else nflreadr::load_pbp(season_id)
source_time <- attr(pbp, 'nflverse_timestamp')
reg <- pbp |> filter(season == season_id, season_type == 'REG', !coalesce(play_deleted == 1, FALSE))
week_id <- if (length(args) >= 2) as.integer(args[2]) else max(reg$week)
stopifnot(!is.na(season_id), week_id %in% 1:18, min_targets > 0)
reg <- reg |> filter(week <= week_id)

scheduled <- nflreadr::load_schedules(season_id) |> filter(game_type == 'REG', week == week_id) |> nrow()
played <- n_distinct(reg$game_id[reg$week == week_id])
partial <- played < scheduled
out_dir <- sprintf('outputs/yprr_target_share_%s_through_week_%s%s', season_id, week_id, if (partial) '_partial' else '')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(reg, file.path(out_dir, 'source_pbp.rds'))

# Targets & receiving yards (same target definition as target_share.r).
targets <- reg |>
  filter(play_type == 'pass', coalesce(pass_attempt, 0) == 1, coalesce(two_point_attempt, 0) == 0,
         !is.na(posteam), !is.na(receiver_player_id), receiver_player_id != '')
stopifnot(nrow(targets) > 0, !anyDuplicated(targets[c('game_id', 'play_id')]))
team_targets <- targets |> count(posteam, name = 'team_targets')

# Team dropback share per game: dropbacks (incl. sacks, scrambles) / offensive plays.
team_games <- reg |>
  filter(!is.na(posteam), coalesce(two_point_attempt, 0) == 0,
         play_type %in% c('pass', 'run', 'qb_kneel', 'qb_spike')) |>
  group_by(game_id, posteam) |>
  summarise(off_plays = n(), dropbacks = sum(coalesce(qb_dropback, 0) == 1), .groups = 'drop') |>
  mutate(db_share = dropbacks / off_plays)

# Snap counts -> gsis ids, then estimated routes per player-game.
players <- nflreadr::load_players()
id_map <- players |> filter(!is.na(pfr_id), !is.na(gsis_id)) |> distinct(pfr_id, .keep_all = TRUE) |>
  select(pfr_player_id = pfr_id, gsis_id, display_name, position_group = position, headshot)
snaps <- nflreadr::load_snap_counts(season_id) |>
  filter(game_type == 'REG', week <= week_id, offense_snaps > 0) |>
  left_join(id_map, by = 'pfr_player_id')
unmatched_teams <- setdiff(unique(snaps$team), unique(team_games$posteam))
if (length(unmatched_teams)) stop('Snap-count team codes not in PBP: ', paste(unmatched_teams, collapse = ', '))
routes <- snaps |>
  inner_join(team_games, by = c(game_id = 'game_id', team = 'posteam')) |>
  mutate(est_routes = offense_snaps * db_share) |>
  filter(!is.na(gsis_id)) |>
  group_by(gsis_id, team) |>
  summarise(games = n(), offense_snaps = sum(offense_snaps), est_routes = sum(est_routes), .groups = 'drop')
write.csv(snaps |> filter(is.na(gsis_id)) |> distinct(player, pfr_player_id, team, position),
          file.path(out_dir, 'unmatched_snap_players.csv'), row.names = FALSE)

rec <- targets |>
  group_by(gsis_id = receiver_player_id, team = posteam) |>
  summarise(short_name = last(receiver_player_name), targets = n(),
            receptions = sum(complete_pass == 1, na.rm = TRUE),
            rec_yards = sum(receiving_yards, na.rm = TRUE), .groups = 'drop') |>
  left_join(team_targets, by = c(team = 'posteam')) |>
  mutate(target_share = targets / team_targets)

qual <- rec |>
  filter(targets >= min_targets) |>
  left_join(routes, by = c('gsis_id', 'team')) |>
  left_join(id_map |> select(-pfr_player_id) |> distinct(gsis_id, .keep_all = TRUE), by = 'gsis_id') |>
  mutate(player = coalesce(display_name, short_name), yprr = rec_yards / est_routes,
         pos = case_when(position_group %in% c('WR', 'TE', 'RB') ~ position_group,
                         position_group == 'FB' ~ 'RB', TRUE ~ 'WR')) |>
  arrange(desc(yprr))
missing_routes <- qual |> filter(is.na(est_routes))
if (nrow(missing_routes)) {
  warning('Dropping (no snap match): ', paste(missing_routes$player, collapse = ', '))
  qual <- qual |> filter(!is.na(est_routes))
}
stopifnot(nrow(qual) >= 10, all(qual$est_routes >= qual$targets * .9))
write.csv(qual |> select(player, team, pos, games, targets, team_targets, target_share, receptions,
                         rec_yards, offense_snaps, est_routes, yprr),
          file.path(out_dir, 'receiver_summary.csv'), row.names = FALSE)

# ---- Chart ----
bg <- '#F7F3EA'; ink <- '#292923'; muted <- '#716E64'; rule <- '#C7C0B1'
pos_cols <- c(WR = '#1F6FB5', TE = '#D0641E', RB = '#7B5EA7')
med_x <- median(qual$target_share); med_y <- median(qual$yprr)
# Label the standouts: top on either axis plus anyone far from the pack.
qual <- qual |>
  mutate(z = sqrt(((target_share - med_x) / sd(target_share))^2 + ((yprr - med_y) / sd(yprr))^2),
         label = if_else(rank(-yprr) <= 8 | rank(-target_share) <= 8 | z > 2.2 | rank(yprr) <= 3,
                         toupper(sub('^(\\S)\\S*\\s', '\\1. ', player)), NA_character_),
         has_shot = rank(-yprr) <= 8 | rank(-target_share) <= 8 | (z > 2.2 & yprr > med_y))

# Headshots for the top players: circular crop with a position-color ring.
shot_dir <- file.path(out_dir, 'headshots'); dir.create(shot_dir, showWarnings = FALSE)
make_shot <- function(id, url, name, ring_col) {
  raw <- file.path(shot_dir, paste0(id, '_raw.png'))
  out <- file.path(shot_dir, paste0(id, '.png'))
  if (!file.exists(raw) && !is.na(url)) {
    url <- sub('f_auto,q_auto', 'f_png,q_auto,w_400', url, fixed = TRUE)
    try(download.file(url, raw, mode = 'wb', quiet = TRUE), silent = TRUE)
  }
  size <- 300; ring <- 16
  face <- if (file.exists(raw) && file.info(raw)$size > 0) {
    img <- magick::image_read(raw)
    info <- magick::image_info(img)
    side <- min(info$width, info$height)
    img <- magick::image_crop(img, sprintf('%dx%d+%d+0', side, side, (info$width - side) %/% 2))
    magick::image_background(magick::image_resize(img, sprintf('%dx%d!', size, size)), '#E9E4D8')
  } else {
    message('No headshot for ', name, '; using a blank badge.')
    magick::image_blank(size, size, '#E9E4D8')
  }
  mask <- magick::image_draw(magick::image_blank(size, size, 'none'))
  symbols(size / 2, size / 2, circles = size / 2 - ring, bg = 'white', fg = NA, inches = FALSE, add = TRUE)
  dev.off()
  face <- magick::image_composite(face, mask, operator = 'CopyOpacity')
  canvas <- magick::image_draw(magick::image_blank(size, size, 'none'))
  symbols(size / 2, size / 2, circles = size / 2 - 1, bg = ring_col, fg = NA, inches = FALSE, add = TRUE)
  dev.off()
  magick::image_write(magick::image_composite(canvas, face), out, format = 'png')
  out
}
qual$shot <- NA_character_
for (i in which(qual$has_shot)) {
  qual$shot[i] <- make_shot(qual$gsis_id[i], qual$headshot[i], qual$player[i], pos_cols[[qual$pos[i]]])
}
shots <- filter(qual, has_shot)

plot <- ggplot(qual, aes(target_share, yprr)) +
  geom_hline(yintercept = med_y, color = '#898477', linewidth = .35, linetype = 'dashed', alpha = .65) +
  geom_vline(xintercept = med_x, color = '#898477', linewidth = .35, linetype = 'dashed', alpha = .65) +
  geom_point(data = filter(qual, !has_shot), aes(fill = pos), shape = 21, color = bg, stroke = .6, size = 3.2) +
  ggpath::geom_from_path(data = shots, aes(path = shot), width = .054) +
  ggrepel::geom_text_repel(aes(label = label, point.size = if_else(has_shot, 15, 3.2)),
                           family = 'Arial', fontface = 'bold', size = 2.5,
                           color = ink, segment.color = muted, segment.size = .25,
                           min.segment.length = .3, box.padding = .3, point.padding = .05, force = 2,
                           max.overlaps = Inf, seed = 11, na.rm = TRUE) +
  scale_continuous_identity(aesthetics = 'point.size') +
  scale_fill_manual(values = pos_cols, breaks = c('WR', 'TE', 'RB'), name = NULL) +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
  scale_y_continuous(labels = function(y) sprintf('%.1f', y)) +
  labs(x = 'TARGET SHARE  →', y = 'YARDS / EST. ROUTE RUN  →') +
  theme_minimal(base_family = 'Arial', base_size = 12) +
  theme(plot.background = element_rect(fill = bg, color = NA),
        panel.grid = element_blank(),
        panel.border = element_rect(fill = NA, color = rule, linewidth = .5),
        axis.text = element_text(color = muted, size = 10),
        axis.title = element_text(color = ink, size = 11, face = 'bold'),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 8)),
        legend.position = 'top', legend.justification = 'right',
        legend.text = element_text(color = ink, size = 10, face = 'bold'),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(4, 'pt'),
        plot.margin = margin(5, 5, 5, 5)) +
  guides(fill = guide_legend(override.aes = list(size = 3.6)))

draw_poster <- function(path, scale = 1) {
  ragg::agg_png(path, width = 1080 * scale, height = 1920 * scale, res = 144 * scale, background = bg)
  grid.newpage()
  txt <- function(label, x, y, size, color = ink, face = 'plain', just = 'left') {
    grid.text(label, x, y, just = just,
              gp = gpar(fontfamily = 'Arial', fontsize = size, col = color, fontface = face))
  }
  grid.roundrect(x = .225, y = .940, width = .33, height = .029,
                 r = unit(.008, 'npc'), gp = gpar(fill = pos_cols[['WR']], col = NA))
  txt(sprintf('%s  /  THRU WEEK %02d%s', season_id, week_id, if (partial) '*' else ''), .225, .940, 13, bg, 'bold', 'center')
  txt('VOLUME vs\nEFFICIENCY', .06, .870, 34, face = 'bold')
  grid.lines(x = c(.06, .94), y = c(.808, .808), gp = gpar(col = rule, lwd = 1))
  txt(sprintf('YARDS / ROUTE RUN  vs  TARGET SHARE  ·  %s+ TARGETS', min_targets), .065, .788, 12, face = 'bold')
  print(plot, newpage = FALSE, vp = viewport(x = .5, y = .475, width = .93, height = .6))
  txt(sprintf('%s pass catchers. Dashed lines = group medians (%.0f%% target share, %.2f yds / route).',
              nrow(qual), 100 * med_x, med_y), .065, .150, 10, muted)
  txt('Routes estimated: offensive snaps x team dropback rate each game (no public', .065, .128, 10, muted)
  txt('route data for 2026). Blocking TEs/RBs are credited with extra routes.', .065, .110, 10, muted)
  if (partial) txt(sprintf('*Week %s in progress: %s of %s games included.', week_id, played, scheduled),
                   .065, .090, 10, muted, 'bold')
  txt('SOURCE: NFLVERSE / PFR SNAP COUNTS', .065, .055, 11, muted, 'bold')
  txt('WARD WALTON', .94, .055, 11, muted, 'bold', 'right')
  dev.off()
}
draw_poster(file.path(out_dir, 'yprr_target_share_tiktok.png'))
draw_poster(file.path(out_dir, 'yprr_target_share_tiktok_2x.png'), 2)
writeLines(c(
  sprintf('# %s yards per estimated route run vs target share, REG through week %s%s',
          season_id, week_id, if (partial) sprintf(' (%s of %s games)', played, scheduled) else ''),
  paste('nflverse source timestamp:', paste(source_time, collapse = ' ')),
  sprintf('Qualifiers: %s+ targets (%s players).', min_targets, nrow(qual)),
  'Targets: pass attempts with a listed receiver; no two-point tries or deleted plays (matches target_share.r).',
  'Target share = player targets / all team targets this season. Traded players get one row per team.',
  'Est. routes = sum over games of PFR offensive snaps x (team dropbacks / team offensive plays) in that game.',
  'Dropbacks = qb_dropback (passes, sacks, scrambles). Offensive plays = pass, run, kneel, spike.',
  'Caveat: assumes a player runs a route on every dropback he is on the field for; inflates routes',
  '  (deflates Y/RR) for blocking TEs and RBs kept in protection.',
  'Y/RR = receiving yards / est. routes.',
  sprintf('Recreate: Rscript yprr_target_share.r %s %s %s', season_id, week_id, min_targets)
), file.path(out_dir, 'README.md'))
print(qual |> select(player, team, pos, targets, target_share, rec_yards, est_routes, yprr), n = 15)
message('Saved chart and audit files to ', out_dir)
