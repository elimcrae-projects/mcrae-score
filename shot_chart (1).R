# =====================================================================
# Shot charts for the Game Score Explorer
#
#   Sourced by the app (after model_functions.R). Provides:
#     build_shots(d)                  -> list(shots, note): every shot with court x/y, zone, made
#     shots_for_team(...)             -> a team's shots (or both teams')
#     zone_stats(sel, base)           -> FGM / FGA / FG% / z-score per zone
#     draw_shot_chart(zs, title, ...) -> ggplot, hoop at top, zones coloured red-yellow-green
#
#   COLOUR = standard deviations from the average FG% in that zone:
#       z = (zone FG% - average FG% in that zone) / sqrt(p * (1 - p) / attempts)
#   The "average" is every shot in the loaded data (both teams, every game of the
#   loaded team-season). Using the sample size in the denominator means a 1-for-1
#   zone stays yellow instead of turning dark green.
#
#   I could not see your play-by-play columns, so build_shots() looks for them by
#   name. If it cannot find them the chart area tells you which columns look
#   relevant; then set SHOT_COLS below to the exact names.
# =====================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(tibble); library(ggplot2)
})

# ---- settings -------------------------------------------------------------
# Set any of these to the exact column name in your play-by-play to skip detection,
# e.g. SHOT_COLS <- list(x = "ShotX", y = "ShotY", made = "ShotMade", shooter = "ShooterId", team = "Team")
SHOT_COLS <- list(x = NULL, y = NULL, made = NULL, shooter = NULL, team = NULL)

SHOT_HEAT_BW     <- 3     # heatmap smoothing in feet (smaller = sharper, noisier; larger = smoother)
SHOT_HEAT_MIN    <- 0.75  # areas with less smoothed shot weight than this are left blank
SHOT_HEAT_LABELS <- TRUE  # print FGM / FGA / FG% for each of the 14 zones on top of the heatmap
SHOT_FLIP_LR   <- FALSE   # TRUE if left and right come out mirrored
SHOT_Z_LIMIT   <- 2       # colours saturate at +/- this many SDs
SHOT_CENTER_DEG <- 15     # centre wedge is within this many degrees of straight out from the hoop
SHOT_ELBOW_DEG  <- 55     # elbow wedge up to here; wing wedge from here to the baseline line

# College (NCAA men's) court, feet. Origin = centre of the hoop, y grows toward half court.
COURT <- list(hoop_from_baseline = 5.25, half_length = 47, width = 50,
              lane_half = 6, ft_y = 13.75, ft_r = 6, ra_r = 4,
              corner_x = 21.65, arc_r = 22.146, corner_break_y = 14)

SHOT_ZONES <- c("Paint", "FT circle", "Mid center",
                "Mid elbow L", "Mid elbow R", "Mid wing L", "Mid wing R",
                "Mid baseline L", "Mid baseline R",
                "Corner 3 L", "Corner 3 R", "ATB 3 L", "ATB 3 C", "ATB 3 R")

# ---- zones (14, laid out like the reference image) -------------------------
# L / R are as drawn: hoop at the top, left of the picture = L.
classify_zone <- function(x, y) {
  ax    <- abs(x)
  side  <- ifelse(x < 0, "L", "R")
  dist  <- sqrt(x^2 + y^2)
  theta <- atan2(ax, y) * 180 / pi                 # 0 = straight out, 90 = level with hoop
  ft_d  <- sqrt(x^2 + (y - COURT$ft_y)^2)
  three <- ax >= COURT$corner_x | dist >= COURT$arc_r
  case_when(
    three & y <= COURT$corner_break_y        ~ paste("Corner 3", side),
    three & theta < SHOT_CENTER_DEG          ~ "ATB 3 C",
    three                                    ~ paste("ATB 3", side),
    ft_d <= COURT$ft_r                       ~ "FT circle",
    ax <= COURT$lane_half & y <= COURT$ft_y  ~ "Paint",     # restricted area + the rest of the lane
    theta < SHOT_CENTER_DEG                  ~ "Mid center",
    theta < SHOT_ELBOW_DEG                   ~ paste("Mid elbow", side),
    y >= 0                                   ~ paste("Mid wing", side),
    TRUE                                     ~ paste("Mid baseline", side))
}

# ---- pulling shots out of the play-by-play ---------------------------------
.find_col <- function(d, override, candidates) {
  if (!is.null(override)) return(if (override %in% names(d)) override else NA_character_)
  key <- tolower(gsub("[^A-Za-z0-9]", "", names(d)))
  i <- match(candidates, key); i <- i[!is.na(i)][1]
  if (is.na(i)) NA_character_ else names(d)[i]
}

.normalize_court_xy <- function(px, py) {
  # the long axis (up to ~94 ft) is court length; scale tenths-of-feet down
  len_is_x <- max(px) > 55 && max(px) > max(py)
  len <- if (len_is_x) px else py
  wid <- if (len_is_x) py else px
  if (max(len) > 200) { len <- len / 10; wid <- wid / 10 }
  far <- len > COURT$half_length                      # shots at the other basket: rotate 180 degrees
  len <- ifelse(far, 2 * COURT$half_length - len, len)
  wid <- ifelse(far, COURT$width - wid, wid)
  x <- wid - COURT$width / 2
  if (SHOT_FLIP_LR) x <- -x
  tibble(x = x, y = len - COURT$hoop_from_baseline)
}

build_shots <- function(d) {
  cx <- .find_col(d, SHOT_COLS$x, c("shotinfolocationx", "shotlocationx", "locationx", "shotx",
                                    "coordinatex", "locx", "xcoordinate", "x"))
  cy <- .find_col(d, SHOT_COLS$y, c("shotinfolocationy", "shotlocationy", "locationy", "shoty",
                                    "coordinatey", "locy", "ycoordinate", "y"))
  cm <- .find_col(d, SHOT_COLS$made, c("shotinfomade", "shotmade", "made", "shotresult", "fgmade"))
  cs <- .find_col(d, SHOT_COLS$shooter, c("shotinfoshooterid", "shooterid", "shotshooterid",
                                          "athleteid1", "athlete1id", "playerid", "participant1id"))
  ct <- .find_col(d, SHOT_COLS$team, c("team", "teamname", "shotteam"))

  if (is.na(cx) || is.na(cy) || is.na(cm)) {
    hint <- grep("loc|coord|shot|made|(^|[^a-z])[xy]([^a-z]|$)", names(d), ignore.case = TRUE, value = TRUE)
    return(list(shots = NULL, note = sprintf(
      paste("Shot charts need shot x/y and made/missed columns, and I couldn't find them (x: %s, y: %s, made: %s).",
            "Columns that might be them: %s.",
            "Set SHOT_COLS at the top of shot_chart.R to the exact names."),
      cx, cy, cm, if (length(hint)) paste(hint, collapse = ", ") else "none matched")))
  }

  raw <- tibble(GameId = as.character(d$GameId),
                px = suppressWarnings(as.numeric(d[[cx]])),
                py = suppressWarnings(as.numeric(d[[cy]])),
                made_raw = as.character(d[[cm]]),
                shooter = if (!is.na(cs)) as.character(d[[cs]]) else NA_character_,
                shot_team = if (!is.na(ct)) as.character(d[[ct]]) else NA_character_) %>%
    filter(!is.na(d[[cm]]), is.finite(px), is.finite(py),
           abs(px) < 1e4, abs(py) < 1e4,          # drops sentinel values like -214748340
           !(px == 0 & py == 0))
  if (nrow(raw) == 0) {
    return(list(shots = NULL, note = "No rows with shot locations were found in this play-by-play."))
  }

  xy <- .normalize_court_xy(raw$px, raw$py)
  shots <- bind_cols(select(raw, GameId, made_raw, shooter, shot_team), xy) %>%
    mutate(made = as.integer(made_raw %in% c("TRUE", "true", "T", "1", "Made", "made", "MADE"))) %>%
    filter(abs(x) <= COURT$width / 2 + 0.5, y >= -COURT$hoop_from_baseline - 0.5,
           y <= COURT$half_length - COURT$hoop_from_baseline) %>%
    mutate(zone = classify_zone(x, y)) %>%
    select(GameId, x, y, made, zone, shooter, shot_team)

  near <- mean(sqrt(shots$x^2 + shots$y^2) <= 5)
  note <- if (near < 0.12 || near > 0.50) {
    sprintf(paste("Check the coordinates: only %.0f%% of shots are within 5 ft of the hoop (usually 20-35%%).",
                  "The x/y columns may use a different origin or scale."), 100 * near)
  } else ""
  list(shots = shots, note = note)
}

# own team's shots (by shooter id; falls back to the team column), or everyone's
shots_for_team <- function(shots, players, home_team, include_opp = FALSE) {
  if (include_opp) return(shots)
  out <- shots[0, ]
  if (any(!is.na(shots$shooter))) {
    own <- players %>% filter(team == home_team) %>%
      distinct(GameId, athlete_id_1) %>%
      mutate(GameId = as.character(GameId), athlete_id_1 = as.character(athlete_id_1))
    out <- shots %>% semi_join(own, by = c("GameId", "shooter" = "athlete_id_1"))
  }
  if (nrow(out) == 0 && any(!is.na(shots$shot_team))) {
    out <- shots %>% filter(norm_name(shot_team) == norm_name(home_team))
  }
  out
}

# ---- per-zone numbers --------------------------------------------------------
zone_stats <- function(sel, base) {
  out <- tibble(zone = SHOT_ZONES) %>%
    left_join(sel %>% group_by(zone) %>%
                summarise(fga = n(), fgm = sum(made), .groups = "drop"), by = "zone") %>%
    left_join(base %>% group_by(zone) %>%
                summarise(base_pct = mean(made), .groups = "drop"), by = "zone") %>%
    mutate(fga = coalesce(fga, 0L), fgm = coalesce(fgm, 0L),
           pct = if_else(fga > 0, fgm / fga, NA_real_),
           se  = sqrt(base_pct * (1 - base_pct) / pmax(fga, 1L)),
           z   = if_else(fga > 0 & is.finite(se) & se > 0, (pct - base_pct) / se, NA_real_))
  # the heatmap is drawn from the individual shots, so carry them along for draw_shot_chart()
  attr(out, "sel_shots")  <- sel
  attr(out, "base_shots") <- base
  out
}

# ---- smoothed heatmap surface --------------------------------------------------
# Shots are binned to 1 ft squares, then every grid cell gets a Gaussian-weighted
# FG% (bandwidth SHOT_HEAT_BW ft) for the selected shots and for the baseline shots.
#   z = (smoothed FG% - smoothed baseline FG%) / sqrt(p * (1 - p) / effective attempts)
# so thinly-shot areas stay yellow, and areas with almost no shots are left blank.
heat_surface <- function(sel, base) {
  xs <- seq(-24.5, 24.5, by = 1)
  ys <- seq(-COURT$hoop_from_baseline + 0.5, COURT$half_length - COURT$hoop_from_baseline - 0.5, by = 1)
  cells <- expand_grid(x = xs, y = ys)
  bin <- function(s) s %>% mutate(bx = round(x + 0.5) - 0.5, by = round(y + 0.5) - 0.5) %>%
    group_by(bx, by) %>% summarise(n = n(), m = sum(made), .groups = "drop")
  smooth <- function(b) {
    if (nrow(b) == 0) return(list(n = rep(0, nrow(cells)), m = rep(0, nrow(cells))))
    w <- exp(-((outer(cells$x, b$bx, "-"))^2 + (outer(cells$y, b$by, "-"))^2) / (2 * SHOT_HEAT_BW^2))
    list(n = as.vector(w %*% b$n), m = as.vector(w %*% b$m))
  }
  s <- smooth(bin(sel)); b <- smooth(bin(base))
  # attempts-equivalent for the selected shots (kernel mass scaled to a bandwidth-sized area)
  cells %>% mutate(
    n_eff = s$n,
    p     = if_else(s$n > 0, s$m / s$n, NA_real_),
    p0    = if_else(b$n > 0, b$m / b$n, NA_real_),
    se    = sqrt(p0 * (1 - p0) / pmax(n_eff, 1e-6)),
    z     = if_else(n_eff >= SHOT_HEAT_MIN & is.finite(se) & se > 0, (p - p0) / se, NA_real_),
    py    = -y)
}

# ---- drawing ------------------------------------------------------------------
SHOT_GRID <- local({
  xs <- seq(-25, 25, by = 0.2)
  ys <- seq(-COURT$hoop_from_baseline, COURT$half_length - COURT$hoop_from_baseline, by = 0.2)
  g  <- expand_grid(y = ys, x = xs) %>% mutate(zone = classify_zone(x, y))
  m  <- matrix(match(g$zone, SHOT_ZONES), nrow = length(xs))     # [x, y]
  e  <- matrix(FALSE, nrow(m), ncol(m))
  e[-nrow(m), ] <- e[-nrow(m), ] | (m[-nrow(m), ] != m[-1, ])
  e[, -ncol(m)] <- e[, -ncol(m)] | (m[, -ncol(m)] != m[, -1])
  g$edge <- as.vector(e)
  g$py   <- -g$y                                                  # hoop at the top
  g
})

SHOT_COURT <- local({
  base <- COURT$hoop_from_baseline
  L    <- COURT$half_length - base
  circle <- function(id, r, cx, cy, from = 0, to = 2 * pi, dash = "solid", n = 120) {
    t <- seq(from, to, length.out = n)
    tibble(id = id, dash = dash, x = cx + r * cos(t), y = cy + r * sin(t))
  }
  a   <- acos(COURT$corner_x / COURT$arc_r)
  t   <- seq(pi - a, a, length.out = 150)
  y0  <- COURT$arc_r * sin(a)
  bind_rows(
    tibble(id = "frame", dash = "solid", x = c(-25, -25, 25, 25, -25), y = c(L, -base, -base, L, L)),
    tibble(id = "lane",  dash = "solid", x = c(-6, -6, 6, 6), y = c(-base, COURT$ft_y, COURT$ft_y, -base)),
    tibble(id = "board", dash = "solid", x = c(-3, 3), y = c(-1.25, -1.25)),
    circle("hoop", 0.75, 0, 0),
    circle("ra", COURT$ra_r, 0, 0, 0, pi),
    circle("ft_solid", COURT$ft_r, 0, COURT$ft_y, 0, pi),
    circle("ft_dash",  COURT$ft_r, 0, COURT$ft_y, pi, 2 * pi, dash = "dashed"),
    tibble(id = "three", dash = "solid",
           x = c(-COURT$corner_x, -COURT$corner_x, COURT$arc_r * cos(t), COURT$corner_x, COURT$corner_x),
           y = c(-base, y0, COURT$arc_r * sin(t), y0, -base))
  ) %>% mutate(py = -y)
})

SHOT_LABELS <- tribble(
  ~zone,            ~lx,   ~ly,
  "Paint",             0,   4.5,
  "FT circle",         0,  13.0,
  "Mid center",        0,  20.9,
  "Mid elbow L",   -11.5,  14.5,
  "Mid elbow R",    11.5,  14.5,
  "Mid wing L",    -14.5,   6.0,
  "Mid wing R",     14.5,   6.0,
  "Mid baseline L",-13.0,  -2.4,
  "Mid baseline R", 13.0,  -2.4,
  "Corner 3 L",    -23.3,   4.0,
  "Corner 3 R",     23.3,   4.0,
  "ATB 3 L",       -17.0,  27.0,
  "ATB 3 C",         0.0,  29.5,
  "ATB 3 R",        17.0,  27.0)

draw_shot_chart <- function(zs, title, subtitle = NULL) {
  sel  <- attr(zs, "sel_shots"); base <- attr(zs, "base_shots")
  heat <- heat_surface(sel, base) %>% filter(!is.na(z))
  lab  <- SHOT_LABELS %>% left_join(zs, by = "zone") %>% filter(fga > 0) %>%
    mutate(txt = sprintf("%d / %d\n%.1f%%", fgm, fga, 100 * pct), py = -ly)
  lim <- SHOT_Z_LIMIT
  p <- ggplot() +
    annotate("rect", xmin = -25, xmax = 25, ymin = -(COURT$half_length - COURT$hoop_from_baseline),
             ymax = COURT$hoop_from_baseline, fill = "#3a3a3a") +      # dark court so blank areas read as "no shots"
    geom_raster(data = heat, aes(x, py, fill = z), interpolate = TRUE) +
    geom_path(data = SHOT_COURT, aes(x, py, group = id, linetype = dash),
              colour = "white", linewidth = 0.8, show.legend = FALSE) +
    scale_linetype_identity()
  if (isTRUE(SHOT_HEAT_LABELS) && nrow(lab) > 0) {
    p <- p + geom_label(data = lab, aes(lx, py, label = txt), size = 2.8, colour = "white",
                        fill = "grey15", alpha = 0.6, lineheight = 0.95,
                        label.size = 0, label.padding = unit(0.15, "lines"))
  }
  p <-
    p +
    scale_fill_gradientn(
      colours = c("#d7301f", "#f7d84a", "#1a9641"), limits = c(-lim, lim),
      oob = scales::squish, na.value = "grey85",
      breaks = seq(-lim, lim, by = 1),
      labels = c(paste0("<= -", lim), if (lim > 1) -(lim - 1):(lim - 1), paste0(">= +", lim)) %>%
        { if (length(.) == length(seq(-lim, lim, by = 1))) . else seq(-lim, lim, by = 1) },
      name = "SD vs average",
      guide = guide_colourbar(barwidth = 14, barheight = 0.8, title.position = "top")) +
    coord_fixed(xlim = c(-25.3, 25.3), ylim = c(-COURT$half_length + COURT$hoop_from_baseline - 0.3, 5.6),
                expand = FALSE) +
    labs(title = title, subtitle = subtitle) +
    theme_void() +
    theme(legend.position = "bottom",
          plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
          plot.subtitle = element_text(size = 10, colour = "grey30", hjust = 0.5),
          plot.background = element_rect(fill = "white", colour = NA))
  p
}
