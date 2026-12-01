# Run: Rscript receiving_zones.r [season=2026] [through_week=latest] [optional PBP .rds]
# Receiving map: the field split into 12 zones (pass_location left/middle/right x air-yards depth)
# with the receptions leader (and runner-up) in each zone.
# Zone = where the ball was thrown/caught: pass_location (QB's view) and air_yards at the catch point.
# Packages: nflreadr, dplyr, ggplot2, ggpath, magick, ragg.
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(grid)})
args <- commandArgs(trailingOnly = TRUE)
season_id <- if (length(args) >= 1) as.integer(args[1]) else 2026L
pbp <- if (length(args) >= 3) readRDS(args[3]) else nflreadr::load_pbp(season_id)
source_time <- attr(pbp, 'nflverse_timestamp')
reg <- pbp |> filter(season == season_id, season_type == 'REG', !coalesce(play_deleted == 1, FALSE))
week_id <- if (length(args) >= 2) as.integer(args[2]) else max(reg$week)
stopifnot(!is.na(season_id), week_id %in% 1:18)
reg <- reg |> filter(week <= week_id)

scheduled <- nflreadr::load_schedules(season_id) |> filter(game_type == 'REG', week == week_id) |> nrow()
played <- n_distinct(reg$game_id[reg$week == week_id])
partial <- played < scheduled
out_dir <- sprintf('outputs/receiving_zones_%s_through_week_%s%s', season_id, week_id, if (partial) '_partial' else '')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(reg, file.path(out_dir, 'source_pbp.rds'))

depth_levels <- c('BEHIND LOS', '0-9 YDS', '10-19 YDS', '20+ YDS')
side_levels <- c('LEFT', 'MIDDLE', 'RIGHT')
catches <- reg |>
  filter(play_type == 'pass', complete_pass == 1, coalesce(two_point_attempt, 0) == 0,
         !is.na(posteam), !is.na(receiver_player_id), receiver_player_id != '')
stopifnot(nrow(catches) > 0, !anyDuplicated(catches[c('game_id', 'play_id')]))
unzoned <- catches |> filter(is.na(pass_location) | is.na(air_yards))
zoned <- catches |>
  filter(!is.na(pass_location), !is.na(air_yards)) |>
  mutate(side = factor(toupper(pass_location), side_levels),
         depth = factor(case_when(air_yards < 0 ~ depth_levels[1], air_yards < 10 ~ depth_levels[2],
                                  air_yards < 20 ~ depth_levels[3], TRUE ~ depth_levels[4]), depth_levels))
stopifnot(!anyNA(zoned$side))

players <- nflreadr::load_players() |> filter(!is.na(gsis_id)) |> distinct(gsis_id, .keep_all = TRUE) |>
  select(gsis_id, display_name, position_group = position, headshot)
# Players are counted across teams (a traded player's catches combine); team shown = most recent.
by_zone <- zoned |>
  arrange(game_id, play_id) |>
  group_by(side, depth, gsis_id = receiver_player_id) |>
  summarise(short_name = last(receiver_player_name), team = last(posteam), rec = n(),
            yards = sum(receiving_yards, na.rm = TRUE), .groups = 'drop') |>
  left_join(players, by = 'gsis_id') |>
  mutate(player = coalesce(display_name, short_name),
         pos = case_when(position_group %in% c('WR', 'TE', 'RB') ~ position_group,
                         position_group == 'FB' ~ 'RB', TRUE ~ 'WR')) |>
  group_by(side, depth) |>
  arrange(desc(rec), desc(yards), .by_group = TRUE) |>
  mutate(rank = row_number(), zone_rec = sum(rec),
         tied = rec == first(rec) & sum(rec == first(rec)) > 1) |>
  ungroup()
write.csv(by_zone |> filter(rank <= 10) |>
            select(side, depth, rank, player, team, pos, rec, yards, zone_rec),
          file.path(out_dir, 'zone_top10.csv'), row.names = FALSE)
leaders <- by_zone |> filter(rank == 1)
runners <- by_zone |> filter(rank == 2)
stopifnot(nrow(leaders) == 12)

# ---- Headshots (same circular badge as yprr_target_share.r) ----
bg <- '#F7F3EA'; ink <- '#292923'; muted <- '#716E64'; rule <- '#C7C0B1'
turf <- '#3F6B4A'; turf_alt <- '#386142'; chalk <- '#F4F1E8'
pos_cols <- c(WR = '#1F6FB5', TE = '#D0641E', RB = '#7B5EA7')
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
leaders$shot <- vapply(seq_len(nrow(leaders)), function(i)
  make_shot(leaders$gsis_id[i], leaders$headshot[i], leaders$player[i], pos_cols[[leaders$pos[i]]]), '')

# ---- Field ----
# Each zone is a 1 x 1 tile: x = column centre (1..3), y = depth row centre (1..4, downfield = up).
initials <- function(p) toupper(sub('^(\\S)\\S*\\s', '\\1. ', p))
leaders <- leaders |>
  mutate(x = as.integer(side), y = as.integer(depth),
         name = initials(player), rec_lab = sprintf('%s%d REC', if_else(tied, 'T-', ''), rec),
         sub_lab = sprintf('%s  ·  %d YDS', team, yards))
runners <- runners |>
  mutate(x = as.integer(side), y = as.integer(depth),
         lab = sprintf('2. %s  %d', initials(player), rec))
zone_tot <- leaders |> mutate(lab = sprintf('%s CATCHES', format(zone_rec, big.mark = ',')))
tiles <- expand.grid(x = 1:3, y = 1:4) |> mutate(fill = if_else((x + y) %% 2 == 0, turf, turf_alt))

plot <- ggplot() +
  geom_tile(data = tiles, aes(x, y, fill = fill), width = 1, height = 1) +
  scale_fill_identity() +
  # zone boundaries; the line of scrimmage sits between the behind-LOS row and the 0-9 row
  geom_segment(aes(x = c(1.5, 2.5), xend = c(1.5, 2.5), y = .5, yend = 4.5),
               color = chalk, linewidth = .5, linetype = 'dashed', alpha = .55) +
  geom_segment(aes(x = .5, xend = 3.5, y = c(2.5, 3.5), yend = c(2.5, 3.5)), color = chalk, linewidth = .7, alpha = .8) +
  geom_segment(aes(x = .5, xend = 3.5, y = 1.5, yend = 1.5), color = '#4BA3E3', linewidth = 1.6) +
  geom_rect(aes(xmin = .5, xmax = 3.5, ymin = .5, ymax = 4.5), fill = NA, color = chalk, linewidth = 1.2) +
  geom_text(data = zone_tot, aes(x, y + .42, label = lab), family = 'Arial', fontface = 'bold',
            size = 2.1, color = chalk, alpha = .6) +
  ggpath::geom_from_path(data = leaders, aes(x, y + .14, path = shot), width = .15) +
  geom_text(data = leaders, aes(x, y - .13, label = name), family = 'Arial', fontface = 'bold',
            size = 3.5, color = 'white') +
  geom_text(data = leaders, aes(x, y - .24, label = rec_lab), family = 'Arial', fontface = 'bold',
            size = 4.3, color = '#FFD66B') +
  geom_text(data = leaders, aes(x, y - .335, label = sub_lab), family = 'Arial', fontface = 'bold',
            size = 2.3, color = chalk, alpha = .8) +
  geom_text(data = runners, aes(x, y - .42, label = lab), family = 'Arial',
            size = 2.2, color = chalk, alpha = .65) +
  scale_x_continuous(breaks = 1:3, labels = side_levels, position = 'top', expand = c(0, 0)) +
  scale_y_continuous(breaks = 1:4, labels = sub(' ', '\n', depth_levels), expand = c(0, 0)) +
  coord_cartesian(xlim = c(.5, 3.5), ylim = c(.5, 4.5), clip = 'off') +
  theme_void(base_family = 'Arial') +
  theme(axis.text.x.top = element_text(color = ink, size = 11, face = 'bold', margin = margin(b = 6)),
        axis.text.y = element_text(color = ink, size = 9.5, face = 'bold', hjust = 1, margin = margin(r = 6)),
        plot.background = element_rect(fill = bg, color = NA),
        plot.margin = margin(5, 10, 5, 5))

draw_poster <- function(path, scale = 1) {
  ragg::agg_png(path, width = 1080 * scale, height = 1920 * scale, res = 144 * scale, background = bg)
  grid.newpage()
  txt <- function(label, x, y, size, color = ink, face = 'plain', just = 'left') {
    grid.text(label, x, y, just = just,
              gp = gpar(fontfamily = 'Arial', fontsize = size, col = color, fontface = face))
  }
  grid.roundrect(x = .225, y = .940, width = .33, height = .029,
                 r = unit(.008, 'npc'), gp = gpar(fill = turf, col = NA))
  txt(sprintf('%s  /  THRU WEEK %02d%s', season_id, week_id, if (partial) '*' else ''), .225, .940, 13, bg, 'bold', 'center')
  txt('RECEIVING\nMAP', .06, .870, 34, face = 'bold')
  grid.lines(x = c(.06, .94), y = c(.808, .808), gp = gpar(col = rule, lwd = 1))
  txt('RECEPTIONS LEADER IN EVERY ZONE OF THE FIELD', .065, .788, 12, face = 'bold')
  print(plot, newpage = FALSE, vp = viewport(x = .5, y = .465, width = .95, height = .62))
  txt('Zone = where the ball was caught: throw direction from the QB\'s view (left /', .065, .130, 10, muted)
  txt(sprintf('middle / right) and air yards past the line of scrimmage. %s catches mapped.',
              format(nrow(zoned), big.mark = ',')), .065, .112, 10, muted)
  txt('Blue line = line of scrimmage. Headshot ring = position:', .065, .092, 10, muted)
  for (i in seq_along(pos_cols)) {
    grid.circle(.59 + (i - 1) * .085, .092, r = unit(4.5, 'pt'), gp = gpar(fill = pos_cols[[i]], col = NA))
    txt(names(pos_cols)[i], .603 + (i - 1) * .085, .092, 10, ink, 'bold')
  }
  if (partial) txt(sprintf('*Week %s in progress: %s of %s games included.', week_id, played, scheduled),
                   .065, .072, 10, muted, 'bold')
  txt('SOURCE: NFLVERSE', .065, .040, 11, muted, 'bold')
  txt('WARD WALTON', .94, .040, 11, muted, 'bold', 'right')
  dev.off()
}
draw_poster(file.path(out_dir, 'receiving_zones_tiktok.png'))
draw_poster(file.path(out_dir, 'receiving_zones_tiktok_2x.png'), 2)
writeLines(c(
  sprintf('# %s receiving map: receptions leader by field zone, REG through week %s%s',
          season_id, week_id, if (partial) sprintf(' (%s of %s games)', played, scheduled) else ''),
  paste('nflverse source timestamp:', paste(source_time, collapse = ' ')),
  'Catches: complete passes with a listed receiver; no two-point tries or deleted plays.',
  'Zone columns: pass_location (left/middle/right, from the offense\'s perspective).',
  'Zone rows: air_yards at the catch point: < 0, 0-9, 10-19, 20+.',
  sprintf('%s catches mapped; %s dropped for missing pass_location or air_yards.', nrow(zoned), nrow(unzoned)),
  'Ties broken by receiving yards in the zone (shown as T-). Traded players combined across teams.',
  'Full top-10 per zone in zone_top10.csv.',
  sprintf('Recreate: Rscript receiving_zones.r %s %s', season_id, week_id)
), file.path(out_dir, 'README.md'))
print(leaders |> arrange(desc(depth), side) |> select(depth, side, player, team, rec, yards, zone_rec), n = 12)
message('Saved chart and audit files to ', out_dir)
