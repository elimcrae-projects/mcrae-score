# model_functions.R  --  every function from mcraescore_v_3.Rmd, with the run/diagnostic chunks removed.
# Sourced by app.R. Edit the model here (or re-export it from the Rmd).
library(tidyverse)
library(plotly)

# ---- from chunk: helpers ----
# =====================================================================
# 1. HELPERS: loading, event classification, data-driven weights
# =====================================================================

DEFAULT_TO_REGEX <- paste(
  "turnover", "traveling", "double dribble", "shot clock",
  "three second", "3 second", "five second", "5 second", "offensive charge",
  sep = "|"
)

mode_chr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
}

# Read the CSV and force every ID column to character (avoids bind_rows type clashes)
load_pbp <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    mutate(across(matches("Id$", ignore.case = FALSE), as.character))
}

# Shot type from play text (used for blocked shots, where only the text tells us)
shot_type_from_text <- function(txt) {
  case_when(
    str_detect(txt, regex("three point|3-pt|3pt", ignore_case = TRUE)) ~ "three",
    str_detect(txt, regex("layup|dunk|tip",       ignore_case = TRUE)) ~ "rim",
    TRUE                                                               ~ "jump2"
  )
}

# Row-wise event classification (does not depend on play order, so it can be
# run on the whole season at once).
classify_events <- function(d, turnover_regex = DEFAULT_TO_REGEX) {
  d %>%
    mutate(
      text1    = str_replace_all(PlayText, "[\r\n]+", " "),
      is_score = ScoringPlay %in% TRUE,
      is3      = (!is.na(ScoreValue) & ScoreValue == 3) |
                 str_detect(text1, regex("three point|3-pt|3pt", ignore_case = TRUE)),
      is3      = replace_na(is3, FALSE),
      is_rim   = PlayType %in% c("LayUpShot", "DunkShot", "TipShot"),
      is_jump  = PlayType %in% "JumpShot",
      is_ft    = PlayType %in% "MadeFreeThrow",
      event = case_when(
        is_ft   &  is_score          ~ "ft_made",
        is_ft   & !is_score          ~ "ft_miss",
        is_rim  &  is_score          ~ "rim_made",
        is_rim  & !is_score          ~ "rim_miss",
        is_jump &  is_score & is3    ~ "three_made",
        is_jump &  is_score          ~ "jump2_made",
        is_jump & !is_score & is3    ~ "three_miss",
        is_jump & !is_score          ~ "jump2_miss",
        PlayType %in% "Steal"             ~ "steal",
        PlayType %in% "Block Shot"        ~ "block",
        PlayType %in% "Offensive Rebound" ~ "oreb",
        PlayType %in% "Defensive Rebound" ~ "dreb",
        PlayType %in% "PersonalFoul"      ~ "foul",
        str_detect(PlayType, regex(turnover_regex, ignore_case = TRUE)) ~ "turnover",
        TRUE ~ NA_character_
      )
    ) %>%
    select(-is_rim, -is_jump, -is_ft)
}

# Non-shooting weights are hand-tuned. Shooting weights are CENTERED on the
# league average points per attempt (computed from your data), so a shot only
# earns credit for beating the average and a miss only costs what an average
# attempt was expected to produce. This removes the "chucking is rewarded" bias.
fixed_weights <- tribble(
  ~event,      ~family,    ~w,
  "assist",    "assist",    0.40,
  "oreb",      "reb",       0.38,
  "dreb",      "reb",       0.20,
  "steal",     "steal",     0.48,
  "block",     "block",     0.42,
  "turnover",  "turnover", -0.55,
  "foul",      "foul",     -0.15
)

build_weights <- function(d, pt_scale = 0.28, turnover_regex = DEFAULT_TO_REGEX) {
  pts_lookup <- tibble(type = c("three", "jump2", "rim", "ft"), pts = c(3, 2, 2, 1))

  rates <- classify_events(d, turnover_regex) %>%
    filter(str_detect(event, "_(made|miss)$")) %>%        # NA events drop out here
    mutate(type = str_remove(event, "_(made|miss)$"),
           made = str_detect(event, "_made$")) %>%
    group_by(type) %>%
    summarise(attempts = n(), make_rate = mean(made), .groups = "drop") %>%
    left_join(pts_lookup, by = "type") %>%
    mutate(pps = pts * make_rate)                         # expected points per attempt

  message("League shooting rates used to center weights:")
  print(rates)

  shot_w <- rates %>%
    crossing(outcome = c("made", "miss")) %>%
    mutate(
      event  = paste0(type, "_", outcome),
      family = case_when(type == "ft" ~ "ft", outcome == "made" ~ "score", TRUE ~ "miss"),
      w      = if_else(outcome == "made", (pts - pps) * pt_scale, -pps * pt_scale)
    ) %>%
    select(event, family, w)

  bind_rows(shot_w, fixed_weights)
}

# Quick audit: every PlayType you care about should map to an event
audit_playtypes <- function(d, turnover_regex = DEFAULT_TO_REGEX) {
  classify_events(d, turnover_regex) %>%
    count(PlayType, event, sort = TRUE) %>%
    print(n = Inf)
}

# ---------------------------------------------------------------------
# Team inference that does NOT trust the TeamId column.
# Sides are "home"/"away". Evidence:
#   1. Whoever scores (or assists) on a play where only HomeScore rose is home;
#      where only AwayScore rose is away.
#   2. Ten players are on the floor, five per side. Whenever a lineup already
#      has five known players of one side, every other player in it is the
#      other side. Repeat until nothing changes (substitutions carry labels
#      from one lineup to the next).
# `pbp` needs idx, d_home, d_away; `floor_long` needs idx, athlete_id_1.
# ---------------------------------------------------------------------
infer_sides <- function(pbp, floor_long, team_names = NULL) {
  side_of_play <- case_when(
    pbp$d_home > 0 & pbp$d_away == 0 ~ "home",
    pbp$d_away > 0 & pbp$d_home == 0 ~ "away",
    TRUE                             ~ NA_character_
  )

  shooter_cols <- intersect(c("ShotInfo Shooter Id", "Participants[0] Id"), names(pbp))
  if (length(shooter_cols) == 0) {
    stop("Need a 'ShotInfo Shooter Id' or 'Participants[0] Id' column to infer sides.")
  }
  shooter <- reduce(map(shooter_cols, \(cn) as.character(pbp[[cn]])), coalesce)

  seeds_raw <- bind_rows(
    tibble(athlete_id_1 = shooter, side = side_of_play),
    if ("ShotInfo AssistedBy Id" %in% names(pbp))
      tibble(athlete_id_1 = as.character(pbp[["ShotInfo AssistedBy Id"]]), side = side_of_play)
  ) %>%
    filter(!is.na(athlete_id_1), !is.na(side)) %>%
    count(athlete_id_1, side)

  conflicts <- seeds_raw %>% count(athlete_id_1) %>% filter(n > 1)
  if (nrow(conflicts) > 0) {
    warning(nrow(conflicts), " player(s) scored/assisted for BOTH sides; ",
            "check ScoringPlay / score columns.", call. = FALSE)
  }

  seeds <- seeds_raw %>%
    group_by(athlete_id_1) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup()

  side_vec <- setNames(seeds$side, seeds$athlete_id_1)

  # If the data says which team each on-floor player belongs to (CBBD's
  # on-floor team columns), turn team names into sides using the players whose
  # side we already know from scoring, then label everyone on those teams.
  # Score-based seeds are never overridden.
  if (!is.null(team_names) && nrow(team_names) > 0) {
    team_side <- seeds %>%
      inner_join(team_names, by = "athlete_id_1") %>%
      count(tm, side) %>%
      group_by(tm) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(tm, side)
    from_team <- team_names %>% inner_join(team_side, by = "tm")
    new_ids   <- setdiff(from_team$athlete_id_1, names(side_vec))
    side_vec[new_ids] <- from_team$side[match(new_ids, from_team$athlete_id_1)]
  }

  lineups <- floor_long %>%
    group_by(idx) %>%
    summarise(key = paste(sort(unique(athlete_id_1)), collapse = "|"), .groups = "drop") %>%
    distinct(key) %>%
    pull(key) %>%
    str_split("\\|")

  repeat {
    changed <- FALSE
    for (L in lineups) {
      s   <- unname(side_vec[L])
      unk <- L[is.na(s)]
      if (length(unk) == 0) next
      n_home <- sum(s == "home", na.rm = TRUE)
      n_away <- sum(s == "away", na.rm = TRUE)
      if (n_home >= 5)      { side_vec[unk] <- "away"; changed <- TRUE }
      else if (n_away >= 5) { side_vec[unk] <- "home"; changed <- TRUE }
    }
    if (!changed) break
  }

  bad_lineups <- sum(map_lgl(lineups, \(L) {
    s <- unname(side_vec[L])
    sum(s == "home", na.rm = TRUE) > 5 || sum(s == "away", na.rm = TRUE) > 5
  }))
  if (bad_lineups > 0) {
    warning(bad_lineups, " lineup(s) have more than 5 players on one side; ",
            "side inference is inconsistent for this game.", call. = FALSE)
  }

  tibble(athlete_id_1 = names(side_vec), team_id = unname(side_vec))
}

# ---------------------------------------------------------------------
# Run this on a game that warns, and read the output. It shows lineup coverage
# by period, whether TeamId / IsHomeTeam line up with who actually scored, etc.
# ---------------------------------------------------------------------
diagnose_game <- function(d, gid) {
  g <- d %>% filter(GameId == gid)
  cat("Rows:", nrow(g), "\n")

  floor_cols <- names(g)[str_detect(names(g), "^OnFloor\\[\\d+\\] Id$")]
  cat("OnFloor id columns:", length(floor_cols), "\n")
  n_on <- rowSums(!is.na(g[floor_cols]))
  cat("\nPlayers on floor per row:\n"); print(table(n_on))

  cat("\nRows with a full lineup (>=10 players) by period:\n")
  g %>% mutate(n_on = n_on) %>%
    group_by(Period) %>%
    summarise(rows = n(), full_lineup = sum(n_on >= 10), .groups = "drop") %>%
    print()

  cat("\nDistinct TeamId values:", n_distinct(g$TeamId, na.rm = TRUE), "\n")
  cat("Team names seen:", paste(unique(na.omit(g$Team)), collapse = ", "), "\n")

  scored <- g %>%
    arrange(Period, desc(SecondsRemaining)) %>%
    fill(HomeScore, AwayScore, .direction = "down") %>%
    mutate(HomeScore = replace_na(HomeScore, 0), AwayScore = replace_na(AwayScore, 0),
           d_home = HomeScore - lag(HomeScore, default = 0),
           d_away = AwayScore - lag(AwayScore, default = 0)) %>%
    filter((d_home > 0) != (d_away > 0)) %>%
    mutate(score_side = if_else(d_home > 0, "home", "away"),
           flag_side  = if_else(IsHomeTeam %in% TRUE, "home", "away"))

  cat("\nIsHomeTeam agrees with the scoring side on",
      round(100 * mean(scored$score_side == scored$flag_side), 1), "% of scoring plays\n")
  cat("\nScoring side (rows) vs TeamId (columns) on scoring plays:\n")
  print(table(scored$score_side, scored$TeamId))
  invisible(NULL)
}

# ---- Box score helpers (built from the rate_game() ledger) ---------------
BOX_COLS <- c("pts","fgm","fga","tpm","tpa","ftm","fta","oreb","dreb","ast","stl","blk","tov","pf")

# One row of 0/1 counts per ledger event
box_flags <- function(ev) {
  made <- c("three_made", "jump2_made", "rim_made")
  miss <- c("three_miss", "jump2_miss", "rim_miss")
  tibble(
    pts  = 3 * (ev == "three_made") + 2 * (ev %in% c("jump2_made", "rim_made")) + (ev == "ft_made"),
    fgm  = ev %in% made,
    fga  = ev %in% c(made, miss),
    tpm  = ev == "three_made",
    tpa  = ev %in% c("three_made", "three_miss"),
    ftm  = ev == "ft_made",
    fta  = ev %in% c("ft_made", "ft_miss"),
    oreb = ev == "oreb",
    dreb = ev == "dreb",
    ast  = ev == "assist",
    stl  = ev == "steal",
    blk  = ev == "block",
    tov  = ev == "turnover",
    pf   = ev == "foul"
  ) %>% mutate(across(everything(), as.integer))
}

# Box score per game for one player (needs rate_all_games(..., keep_ledger = TRUE))
player_box_by_game <- function(ledger, player_id) {
  led <- ledger %>% filter(athlete_id_1 == player_id)
  bind_cols(select(led, GameId), box_flags(led$event)) %>%
    group_by(GameId) %>%
    summarise(across(all_of(BOX_COLS), sum), .groups = "drop")
}

# Hover text from a data frame with the BOX_COLS columns
box_line <- function(b) {
  if (!all(BOX_COLS %in% names(b))) return(rep("", nrow(b)))
  with(b, sprintf(
    "PTS %.0f | REB %.0f (%.0f off) | AST %.0f | STL %.0f | BLK %.0f | TO %.0f | PF %.0f<br>FG %.0f-%.0f | 3P %.0f-%.0f | FT %.0f-%.0f",
    pts, oreb + dreb, oreb, ast, stl, blk, tov, pf, fgm, fga, tpm, tpa, ftm, fta))
}

# ---- from chunk: rate_game ----
# =====================================================================
# 2. rate_game(): one game -> one rating per player
# =====================================================================
# All tuning knobs are arguments (no hidden globals).
#   t_floor, t_span, margin_scale : context multiplier (close + late = more weight)
#   alpha, p_lo, p_hi             : share-vs-minutes multiplier and its clamp
#   n0                            : shrinkage; team family counts << n0 pull P_share toward 1
#   pm_weight                     : rating points per point of *centered* plus-minus
#   k                             : tanh scale for the final 1-10 style rating
#   mu_fixed                      : fixed per-minute baseline (NULL = this game's average)
#   min_clean_share               : a game is skipped if less than this share of its time
#                                   has exactly 10 players on the floor (CBBD lineups are
#                                   rebuilt from substitutions, which are sometimes unclean)
#   roster                        : optional data frame (athlete_id_1, side) with side
#                                   "home"/"away"; overrides inferred sides
#   blocked_shot_miss             : credit a blocked shot as a miss for the shooter
#                                   (set FALSE if your data already lists the miss separately)

rate_game <- function(d, gid, weights, roster = NULL,
                      t_floor = 0.70, t_span = 0.80, margin_scale = 8,
                      alpha = 1.0, p_lo = 0.80, p_hi = 1.25, n0 = 5,
                      pm_weight = 0.03, k = 5, mu_fixed = NULL,
                      min_minutes = 4, blocked_shot_miss = TRUE, min_clean_share = 0.85,
                      turnover_regex = DEFAULT_TO_REGEX) {

  # ---- Empty-game check FIRST ----
  pbp <- d %>% filter(GameId == gid)
  if (nrow(pbp) == 0) stop("No rows found for GameId ", gid)
  gid <- as.character(gid)

  required <- c("GameId", "Period", "SecondsRemaining", "HomeScore", "AwayScore",
                "PlayText", "PlayType", "ScoringPlay", "ScoreValue",
                "Participants[0] Id", "ShotInfo Shooter Id", "ShotInfo AssistedBy Id")
  missing_cols <- setdiff(required, names(pbp))
  if (length(missing_cols) > 0) {
    stop("Missing column(s) in the CSV: ", paste(missing_cols, collapse = ", "),
         ". Check the exact names with names(pbp_data).")
  }

  # ---- Chronological ordering ----
  # Sort by period, then clock (SecondsRemaining is assumed to be per-period),
  # then a sequence column if present, else original row order.
  seq_col <- intersect(c("SequenceNumber", "Sequence", "sequence_number"), names(pbp))[1]
  tie <- if (!is.na(seq_col)) suppressWarnings(as.numeric(pbp[[seq_col]])) else seq_len(nrow(pbp))
  pbp$tiebreak <- coalesce(tie, as.numeric(seq_len(nrow(pbp))))

  pbp <- pbp %>%
    arrange(Period, desc(SecondsRemaining), tiebreak) %>%
    mutate(idx = row_number()) %>%
    fill(HomeScore, AwayScore, .direction = "down") %>%
    mutate(
      HomeScore  = replace_na(HomeScore, 0),
      AwayScore  = replace_na(AwayScore, 0),
      elapsed    = case_when(
        Period == 1 ~ 1200 - SecondsRemaining,
        Period == 2 ~ 2400 - SecondsRemaining,
        TRUE        ~ 2400 + (Period - 3) * 300 + (300 - SecondsRemaining)
      ),
      lateness   = pmin(elapsed / 2400, 1),
      d_home     = HomeScore - lag(HomeScore, default = 0),
      d_away     = AwayScore - lag(AwayScore, default = 0),
      # margin BEFORE the play, from the previous row's score
      pre_margin = lag(HomeScore, default = 0) - lag(AwayScore, default = 0),
      abs_margin = abs(pre_margin)
    ) %>%
    classify_events(turnover_regex)

  game_end <- max(pbp$elapsed, na.rm = TRUE)
  game_min <- game_end / 60

  # ---- Names for display only (labels are "home"/"away" internally) ----
  home_name <- mode_chr(pbp$Team[pbp$d_home > 0 & pbp$d_away == 0])
  away_name <- mode_chr(pbp$Team[pbp$d_away > 0 & pbp$d_home == 0])
  if (identical(home_name, away_name)) {
    away_name <- mode_chr(pbp$Opponent[pbp$d_home > 0 & pbp$d_away == 0])
  }
  teams_fallback <- tibble(team_id = c("home", "away"), team = c(home_name, away_name))

  # ---- Name map: any number of OnFloor / Participants columns ----
  id_cols <- names(pbp)[str_detect(names(pbp), "^(Participants|OnFloor)\\[\\d+\\] Id$")]
  id_cols <- c(id_cols, intersect(c("ShotInfo Shooter Id", "ShotInfo AssistedBy Id"), names(pbp)))
  nm_cols <- str_replace(id_cols, " Id$", " Name")
  has_nm  <- nm_cols %in% names(pbp)

  name_map <- map2(id_cols[has_nm], nm_cols[has_nm],
                   \(i, n) tibble(id = as.character(pbp[[i]]), nm = as.character(pbp[[n]]))) %>%
    list_rbind() %>%
    filter(!is.na(id), !is.na(nm)) %>%
    distinct(id, .keep_all = TRUE)

  # ---- On-floor presence (long) ----
  floor_cols <- names(pbp)[str_detect(names(pbp), "^OnFloor\\[\\d+\\] Id$")]
  if (length(floor_cols) == 0) stop("Game ", gid, ": no OnFloor[#] Id columns found.")
  floor_long <- pbp %>%
    select(idx, all_of(floor_cols)) %>%
    mutate(across(all_of(floor_cols), as.character)) %>%
    pivot_longer(all_of(floor_cols), values_to = "athlete_id_1") %>%
    filter(!is.na(athlete_id_1)) %>%
    select(-name)

  # ---- Per-row durations, score changes, lineup coverage ----
  n_on <- floor_long %>% count(idx, name = "n_on")
  rows <- pbp %>%
    transmute(
      idx,
      duration = pmax(0, lead(elapsed, default = game_end) - elapsed),
      d_home, d_away
    ) %>%
    left_join(n_on, by = "idx") %>%
    mutate(n_on = replace_na(n_on, 0L))

  # Only time with EXACTLY 10 players on the floor is trusted. More or fewer than
  # 10 means the substitution data is unclean for that stretch.
  covered     <- rows$n_on == 10
  covered_min <- sum(rows$duration[covered], na.rm = TRUE) / 60
  clean_share <- covered_min / game_min
  if (!is.finite(clean_share) || clean_share < min_clean_share) {
    stop(sprintf("Game %s: only %.0f%% of game time has exactly 10 players on the floor (unclean substitution data); skipped.",
                 gid, 100 * ifelse(is.finite(clean_share), clean_share, 0)))
  }
  if (clean_share < 0.95) {
    warning(sprintf("Game %s: only %.0f%% of game time has exactly 10 players on the floor (e.g. overtime missing); ratings use only that time.",
                    gid, 100 * clean_share), call. = FALSE)
  }
  clean_idx  <- rows$idx[covered]
  floor_long <- floor_long %>% filter(idx %in% clean_idx)

  home_margin_covered <- sum((rows$d_home - rows$d_away)[covered])
  team_margin <- tibble(team_id = c("home", "away"),
                        margin  = c(home_margin_covered, -home_margin_covered))

  # ---- Player -> side (home/away) ----
  # If the CSV has "OnFloor[#] Team" columns, use them; otherwise fall back to
  # scoring plays + lineup propagation.
  team_names <- NULL
  tm_cols <- str_replace(floor_cols, " Id$", " Team")
  has_tm  <- tm_cols %in% names(pbp)
  if (any(has_tm)) {
    team_names <- map2(floor_cols[has_tm], tm_cols[has_tm],
                       \(i, t) tibble(athlete_id_1 = as.character(pbp[[i]]),
                                      tm           = as.character(pbp[[t]]))) %>%
      list_rbind() %>%
      filter(!is.na(athlete_id_1), !is.na(tm)) %>%
      count(athlete_id_1, tm) %>%
      group_by(athlete_id_1) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(athlete_id_1, tm)
  }

  player_team <- infer_sides(pbp, floor_long, team_names)
  if (!is.null(roster)) {
    roster <- roster %>% transmute(athlete_id_1 = as.character(athlete_id_1),
                                   team_id      = as.character(side))
    player_team <- bind_rows(roster, player_team %>% anti_join(roster, by = "athlete_id_1"))
  }
  player_team <- player_team %>% filter(!is.na(team_id))

  teams <- teams_fallback
  if (!is.null(team_names)) {
    teams <- player_team %>%
      inner_join(team_names, by = "athlete_id_1") %>%
      count(team_id, tm) %>%
      group_by(team_id) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      transmute(team_id, team = tm) %>%
      bind_rows(teams_fallback) %>%
      distinct(team_id, .keep_all = TRUE)
  }

  floor_all <- floor_long %>%
    left_join(rows, by = "idx") %>%
    left_join(player_team, by = "athlete_id_1")

  n_unmapped <- n_distinct(floor_all$athlete_id_1[is.na(floor_all$team_id)])
  if (n_unmapped > 0) {
    warning(sprintf("Game %s: %d on-floor player(s) could not be assigned a side (%.1f player-minutes); excluded. ",
                    gid, n_unmapped,
                    sum(floor_all$duration[is.na(floor_all$team_id)], na.rm = TRUE) / 60),
            "Supply `roster` to fix.", call. = FALSE)
  }
  floor_rows <- floor_all %>% filter(!is.na(team_id))

  # ---- Minutes ----
  minutes_tbl <- floor_rows %>%
    group_by(athlete_id_1, team_id) %>%
    summarise(minutes = sum(duration, na.rm = TRUE) / 60, .groups = "drop") %>%
    filter(minutes > 0)

  team_minutes <- minutes_tbl %>%
    group_by(team_id) %>%
    summarise(team_minutes = sum(minutes), .groups = "drop")

  # Sanity check: each side should have ~5 players x covered game time
  expected_team_min <- 5 * covered_min
  off <- team_minutes %>% filter(abs(team_minutes / expected_team_min - 1) > 0.10)
  if (nrow(team_minutes) < 2 || nrow(off) > 0) {
    warning(sprintf("Game %s: team minutes look off (expected ~%.0f per side; got %s). ",
                    gid, expected_team_min,
                    paste(round(team_minutes$team_minutes), collapse = ", ")),
            "Run diagnose_game(pbp_data, \"", gid, "\").", call. = FALSE)
  }

  # ---- Plus-minus (signed by side) ----
  plus_minus_tbl <- floor_rows %>%
    mutate(pm_delta = case_when(
      team_id == "home" ~ d_home - d_away,
      team_id == "away" ~ d_away - d_home,
      TRUE              ~ NA_real_
    )) %>%
    group_by(athlete_id_1) %>%
    summarise(plus_minus = sum(pm_delta, na.rm = TRUE), .groups = "drop")

  # ---- Event ledger ----
  # CBBD lists the ASSISTER as the first participant on an assisted shot and the
  # shooter second, so shots must be credited to the shooter column, not Participants[0].
  shot_events <- c("three_made", "three_miss", "jump2_made", "jump2_miss",
                   "rim_made", "rim_miss", "ft_made", "ft_miss")
  base <- pbp %>%
    mutate(athlete_id_1 = if_else(event %in% shot_events & !is.na(`ShotInfo Shooter Id`),
                                  `ShotInfo Shooter Id`, `Participants[0] Id`)) %>%
    filter(!is.na(event), !is.na(athlete_id_1))

  assists <- base %>%
    filter(event %in% c("rim_made", "jump2_made", "three_made"),
           !is.na(`ShotInfo AssistedBy Id`)) %>%
    mutate(event = "assist", athlete_id_1 = `ShotInfo AssistedBy Id`)

  parts <- list(base, assists)

  # Blocked shot: ESPN usually records one "Block Shot" play, so the shooter's
  # miss would otherwise vanish. Participants[1] is assumed to be the shooter.
  if (blocked_shot_miss && "Participants[1] Id" %in% names(pbp)) {
    blocked <- pbp %>%
      filter(event == "block", !is.na(`Participants[1] Id`)) %>%
      mutate(athlete_id_1 = `Participants[1] Id`,
             event        = paste0(shot_type_from_text(text1), "_miss"))
    parts <- c(parts, list(blocked))
  }

  ev <- bind_rows(parts) %>%
    select(idx, text1, Period, any_of("Clock"), elapsed, lateness, abs_margin,
           athlete_id_1, event) %>%
    left_join(player_team, by = "athlete_id_1") %>%
    left_join(weights, by = "event") %>%
    left_join(minutes_tbl %>% select(athlete_id_1, minutes), by = "athlete_id_1") %>%
    left_join(team_minutes, by = "team_id")

  # No silent NA drops: report what is lost and why
  is_bad <- is.na(ev$team_id) | is.na(ev$minutes) | is.na(ev$w) | is.na(ev$elapsed) |
    !(ev$idx %in% clean_idx)
  if (any(is_bad)) {
    message(sprintf("Game %s: dropped %d of %d events (no side / no minutes / no weight / no clock / unclean lineup).",
                    gid, sum(is_bad), nrow(ev)))
  }
  ev <- ev[!is_bad, ]

  team_fam <- ev %>% count(team_id, family, name = "team_n")

  ev <- ev %>%
    add_count(athlete_id_1, family, name = "player_n") %>%
    left_join(team_fam, by = c("team_id", "family")) %>%
    mutate(
      closeness = exp(-abs_margin / margin_scale),
      T_ctx     = t_floor + t_span * closeness * (0.5 + 0.5 * lateness),
      share     = player_n / team_n,
      exp_share = minutes / team_minutes,
      shrink    = team_n / (team_n + n0),          # small team counts -> P_share near 1
      P_share   = pmin(pmax(1 + alpha * shrink * (share - exp_share), p_lo), p_hi),
      contrib   = w * T_ctx * P_share
    )
  stopifnot(!anyNA(ev$contrib))

  # ---- Player summary ----
  ev_sum <- ev %>%
    group_by(athlete_id_1) %>%
    summarise(S_events = sum(contrib), events = n(), .groups = "drop")

  players_all <- minutes_tbl %>%
    left_join(ev_sum,         by = "athlete_id_1") %>%
    left_join(plus_minus_tbl, by = "athlete_id_1") %>%
    left_join(team_margin,    by = "team_id") %>%
    mutate(
      S_events   = replace_na(S_events, 0),
      events     = replace_na(events, 0L),
      plus_minus = replace_na(plus_minus, 0),
      margin     = replace_na(margin, 0),
      # Center plus-minus: an average player's expected total is margin * share of covered time
      pm_centered = plus_minus - margin * minutes / covered_min,
      S           = S_events + pm_weight * pm_centered
    )

  # Baseline per-minute value, computed over ALL players before the minutes filter
  mu <- if (is.null(mu_fixed)) sum(players_all$S) / sum(players_all$minutes) else mu_fixed

  players <- players_all %>%
    filter(minutes > min_minutes) %>%
    left_join(name_map, by = c("athlete_id_1" = "id")) %>%
    left_join(teams,    by = "team_id") %>%
    mutate(
      player = coalesce(nm, athlete_id_1),
      S_adj  = S - mu * minutes,
      rating = round(6 + 4 * tanh(S_adj / k), 2)
    ) %>%
    select(athlete_id_1, team, player, minutes, plus_minus, pm_centered,
           events, S_events, S, S_adj, rating) %>%
    arrange(desc(rating))

  ledger <- ev %>% left_join(name_map, by = c("athlete_id_1" = "id")) %>% rename(player = nm)

  # Extra pieces used by plot_game_progress() (section 6)
  list(players = players, ledger = ledger, mu = mu,
       floor = floor_rows, covered_min = covered_min, team_margin = team_margin,
       timeline = pbp %>% select(idx, elapsed) %>%
         left_join(rows %>% select(idx, duration), by = "idx"))
}

# ---- from chunk: multi_game ----
# =====================================================================
# 3. Many games -> per-player averages
# =====================================================================

rate_all_games <- function(d, weights, roster = NULL, keep_ledger = FALSE, ...) {
  gids <- unique(d$GameId)
  safe_rate <- safely(rate_game)
  results <- map(gids, \(g) safe_rate(d, g, weights = weights, roster = roster, ...))
  names(results) <- gids

  failed <- names(results)[map_lgl(results, \(r) !is.null(r$error))]
  if (length(failed) > 0) {
    message(length(failed), " game(s) failed: ", paste(failed, collapse = ", "))
    walk(failed, \(g) message("  ", g, ": ", conditionMessage(results[[g]]$error)))
  }

  ok <- keep(results, \(r) is.null(r$error))
  players <- imap(ok, \(r, g) mutate(r$result$players, GameId = g)) %>% list_rbind()
  out <- list(players = players, failed = failed)
  if (keep_ledger) {
    out$ledger <- imap(ok, \(r, g) mutate(r$result$ledger, GameId = g)) %>% list_rbind()
  }
  out
}

# Rating is a tanh squash, so averaging ratings is NOT the same as rating the
# average. For stable multi-game numbers, average S_adj per 40 minutes first and
# squash once at the end.
# NOTE: inside summarise(), a column you define is visible to the lines after it.
# That is why the total is named total_minutes (not minutes): reusing `minutes`
# would shadow the per-game column and break weighted.mean().
season_summary <- function(game_players, k = 5, min_games = 1) {
  game_players %>%
    group_by(athlete_id_1) %>%
    summarise(
      player          = first(player),
      team            = last(team),
      games           = n(),
      avg_game_rating = weighted.mean(rating, minutes),
      S_adj_per40     = sum(S_adj) / sum(minutes) * 40,
      total_minutes   = sum(minutes),
      .groups = "drop"
    ) %>%
    filter(games >= min_games) %>%
    mutate(season_rating = round(6 + 4 * tanh(S_adj_per40 / k), 2)) %>%
    arrange(desc(season_rating))
}

# ---- from chunk: get_data_hoopr ----
# =====================================================================
# 0. GET DATA WITH hoopR (CollegeBasketballData play-by-play incl. lineups)
# =====================================================================
# hoopR (>= 3.1.0) wraps the CollegeBasketballData API, which is the source of
# the on-floor lineups the model needs. (hoopR's ESPN play-by-play,
# load_mbb_pbp() / espn_mbb_pbp(), has NO lineup columns, so it won't work.)
#
# One-time setup:
#   1. Free API key: https://collegebasketballdata.com/key
#   2. install.packages("hoopR")        # needs version 3.1.0 or later
#   3. Sys.setenv(CBBD_API_KEY = "your-key")   # or put it in .Renviron
#
# Free keys have a monthly call limit, so fetch each team-season ONCE and cache
# it to a CSV (fetch_season_pbp() does this for you).

# Turn hoopR's plays tibble into the column layout rate_game() expects.
# Column names are matched ignoring case/punctuation, so shot_info_shooter_id
# and "ShotInfo Shooter Id" are treated as the same column.
cbbd_to_model_format <- function(raw, games = NULL) {
  norm <- \(x) tolower(gsub("[^A-Za-z0-9]", "", x))
  raw  <- as_tibble(raw)

  as_df <- function(x) {
    if (is.null(x) || length(x) == 0) return(NULL)
    if (is.data.frame(x)) return(x)
    tryCatch(
      bind_rows(lapply(x, \(e) as_tibble(lapply(e, \(v) if (is.null(v)) NA else v)))),
      error = function(e) NULL)
  }

  # list-column (on_floor / participants) -> "Prefix[0] Id", "Prefix[0] Name", ...
  expand_slots <- function(lst, prefix) {
    dfs     <- lapply(lst, as_df)
    n_slots <- max(c(0L, vapply(dfs, \(x) if (is.null(x)) 0L else nrow(x), integer(1))))
    out <- list()
    for (i in seq_len(n_slots)) {
      for (f in c("id", "name", "team")) {
        out[[sprintf("%s[%d] %s", prefix, i - 1L, str_to_title(f))]] <-
          vapply(dfs, \(x) {
            if (is.null(x) || nrow(x) < i || !(f %in% names(x))) NA_character_
            else as.character(x[[f]][i])
          }, character(1))
      }
    }
    as_tibble(out, .name_repair = "minimal")
  }

  nm <- norm(names(raw))
  slot_src <- c(OnFloor = "onfloor", Participants = "participants")
  extra <- list()
  for (p in names(slot_src)) {
    j <- match(slot_src[[p]], nm)
    if (!is.na(j) && is.list(raw[[j]])) extra[[p]] <- expand_slots(raw[[j]], p)
  }
  raw <- raw %>% select(-any_of(names(raw)[na.omit(match(unname(slot_src), nm))]))
  raw <- bind_cols(raw, !!!unname(extra))

  # rename flat columns to the model's names
  targets <- c("GameId", "Season", "StartDate", "Period", "Clock", "SecondsRemaining",
               "HomeScore", "AwayScore", "PlayText", "PlayType", "ScoringPlay",
               "ScoreValue", "TeamId", "Team", "Opponent", "IsHomeTeam",
               "ShotInfo Shooter Id", "ShotInfo Shooter Name",
               "ShotInfo AssistedBy Id", "ShotInfo AssistedBy Name")
  hit <- match(norm(targets), norm(names(raw)))
  names(raw)[hit[!is.na(hit)]] <- targets[!is.na(hit)]

  # optional: game dates from a cbbd_games() table (plays have no date)
  if (!is.null(games) && !("StartDate" %in% names(raw))) {
    g   <- as_tibble(games); gn <- norm(names(g))
    gid <- match(c("gameid", "id"), gn); gid <- gid[!is.na(gid)][1]
    gdt <- match("startdate", gn)
    if (!is.na(gid) && !is.na(gdt)) {
      lk <- tibble(GameId = as.character(g[[gid]]), StartDate = as.character(g[[gdt]])) %>%
        distinct(GameId, .keep_all = TRUE)
      raw <- raw %>% mutate(GameId = as.character(GameId)) %>% left_join(lk, by = "GameId")
    }
  }

  raw <- raw %>% mutate(across(matches("Id$", ignore.case = FALSE), as.character))

  required <- c("GameId", "Period", "SecondsRemaining", "HomeScore", "AwayScore",
                "PlayText", "PlayType", "ScoringPlay", "ScoreValue",
                "Participants[0] Id", "ShotInfo Shooter Id", "ShotInfo AssistedBy Id",
                "OnFloor[0] Id")
  missing <- setdiff(required, names(raw))
  if (length(missing) > 0) {
    stop("After conversion these columns are still missing: ", paste(missing, collapse = ", "),
         "\nColumns available: ", paste(names(raw), collapse = ", "),
         "\nRun glimpse() on the raw hoopR result and tell me what the names look like.")
  }
  raw
}

# Fetch (or load from cache) one team-season of play-by-play in model format.
# season = the ENDING year (2025-26 season -> 2026). team as CBBD spells it ("NC State").
fetch_season_pbp <- function(team, season, cache_dir = ".", refresh = FALSE) {
  f <- file.path(cache_dir, sprintf("pbp_%s_%s.csv", gsub("[^A-Za-z0-9]", "", team), season))
  if (file.exists(f) && !refresh) {
    message("Loading cached ", f)
    return(load_pbp(f))
  }
  if (!requireNamespace("hoopR", quietly = TRUE)) stop("install.packages('hoopR')  (3.1.0+)")
  raw   <- hoopR::cbbd_plays_team(season = season, team = team)
  games <- tryCatch(hoopR::cbbd_games(season = season, team = team), error = \(e) NULL)
  d     <- cbbd_to_model_format(raw, games)
  write_csv(d, f)
  message("Fetched ", n_distinct(d$GameId), " games; saved ", f)
  load_pbp(f)
}

# Quick check that a season is usable: both teams' plays present, lineups mostly full
check_pbp <- function(d) {
  floor_cols <- names(d)[str_detect(names(d), "^OnFloor\\[\\d+\\] Id$")]
  cat("Games:", n_distinct(d$GameId), "| rows:", nrow(d), "\n")
  cat("\nTeams on the plays (should be BOTH sides of each game):\n")
  print(d %>% count(Team, sort = TRUE) %>% head(8))
  q <- d %>%
    mutate(n_on = rowSums(!is.na(pick(all_of(floor_cols))))) %>%
    group_by(GameId) %>%
    summarise(share_10 = mean(n_on == 10), .groups = "drop")
  cat("\nShare of rows with exactly 10 on the floor, by game (want > ~0.9):\n")
  print(summary(q$share_10))
  invisible(q)
}

# ---- from chunk: pathway_helpers ----
# =====================================================================
# 6. PLAYER PATHWAY (any season, any player, any game)
# =====================================================================
# Needs rate_game() to return `floor`, `timeline`, `covered_min` and `team_margin`
# (already patched in this file, see the last line of rate_game()).
#
# Seasons are kept as a NAMED LIST of data frames, one per season, so files with
# different column types never have to be bound together:
#   seasons <- list("2024-25" = load_pbp("a.csv"), "2025-26" = load_pbp("b.csv"))

# ---- Find a player by name fragment or athlete id ----------------------
player_lookup <- function(d) {
  id_cols <- names(d)[str_detect(names(d), "^(Participants|OnFloor)\\[\\d+\\] Id$")]
  id_cols <- c(id_cols, intersect(c("ShotInfo Shooter Id", "ShotInfo AssistedBy Id"), names(d)))
  nm_cols <- str_replace(id_cols, " Id$", " Name")
  ok <- nm_cols %in% names(d)
  map2(id_cols[ok], nm_cols[ok],
       \(i, n) tibble(id = as.character(d[[i]]), nm = as.character(d[[n]]))) %>%
    list_rbind() %>%
    filter(!is.na(id), !is.na(nm)) %>%
    distinct(id, nm)
}

find_player_id <- function(d, player) {
  lk <- player_lookup(d)
  if (player %in% lk$id) return(as.character(player))
  hit <- lk %>% filter(str_detect(nm, fixed(player, ignore_case = TRUE)))
  if (nrow(hit) == 0) stop("No player matching '", player, "'.")
  if (n_distinct(hit$id) > 1) {
    stop("'", player, "' matches several players: ",
         paste(sprintf("%s [%s]", hit$nm, hit$id), collapse = "; "),
         ". Pass the athlete id instead.")
  }
  hit$id[1]
}

# GameIds in which the player was on the floor at least once
games_for_player <- function(d, id) {
  floor_cols <- names(d)[str_detect(names(d), "^OnFloor\\[\\d+\\] Id$")]
  if (length(floor_cols) == 0) stop("No OnFloor[#] Id columns found.")
  on <- Reduce(`|`, map(floor_cols, \(cn) d[[cn]] %in% id))
  unique(as.character(d$GameId[on]))
}

# Game order: uses the first column with "date" in its name; otherwise the
# order games first appear in the file.
game_calendar <- function(d) {
  safe_date <- function(x) {
    tryCatch(as.Date(substr(as.character(x), 1, 10)),
             error = function(e) rep(as.Date(NA), length(x)))
  }
  seen <- d %>% mutate(GameId = as.character(GameId)) %>%
    distinct(GameId) %>% mutate(file_order = row_number())
  date_col <- names(d)[str_detect(names(d), regex("date", ignore_case = TRUE))][1]
  if (is.na(date_col)) {
    message("No date column found: ordering games by their position in the file.")
    return(seen %>% mutate(game_date = as.Date(NA)))
  }
  dates <- d %>%
    mutate(GameId = as.character(GameId), game_date = safe_date(.data[[date_col]])) %>%
    group_by(GameId) %>%
    summarise(game_date = first(game_date[!is.na(game_date)]), .groups = "drop")
  seen %>% left_join(dates, by = "GameId")
}

# ---- Team / opponent labels ---------------------------------------------
# Does NOT use rate_game()'s team names. For every game the player was in, the
# team comes from (first available):
#   1. my_team            you say it ("NC State"); always wins
#   2. OnFloor[#] Team    the team column in the slot where HE is standing
#   3. Team               on plays he took part in (shooter / first participant)
# The opponent is the most common OTHER team name seen in that game.
player_team_labels <- function(d, id, my_team = NULL) {
  d  <- d %>% mutate(GameId = as.character(GameId))
  mt <- if (is.null(my_team)) NA_character_ else my_team

  floor_id <- names(d)[str_detect(names(d), "^OnFloor\\[\\d+\\] Id$")]
  floor_tm <- str_replace(floor_id, " Id$", " Team")
  has_tm   <- floor_tm %in% names(d)

  own_floor <- if (any(has_tm)) {
    map2(floor_id[has_tm], floor_tm[has_tm], \(i, t) {
      k <- d[[i]] %in% id
      tibble(GameId = d$GameId[k], nm = as.character(d[[t]][k]))
    }) %>% list_rbind() %>% filter(!is.na(nm))
  } else tibble(GameId = character(), nm = character())

  k <- (d[["Participants[0] Id"]] %in% id) | (d[["ShotInfo Shooter Id"]] %in% id)
  own_plays <- tibble(GameId = d$GameId[k], nm = as.character(d$Team[k])) %>%
    filter(!is.na(nm))

  pick <- function(x, col) {
    x %>% group_by(GameId) %>% summarise(!!col := mode_chr(nm), .groups = "drop")
  }
  games <- tibble(GameId = games_for_player(d, id)) %>%
    left_join(pick(own_floor, "t_floor"), by = "GameId") %>%
    left_join(pick(own_plays, "t_plays"), by = "GameId") %>%
    mutate(team = coalesce(mt, t_floor, t_plays))

  message("Team label source: ",
          if (!is.na(mt)) "my_team argument"
          else if (any(!is.na(games$t_floor))) "OnFloor Team columns"
          else "Team column on his plays")

  # every team name seen per game (prefer the on-floor columns: consistent naming)
  seen <- if (any(has_tm)) {
    map(floor_tm[has_tm], \(cn) tibble(GameId = d$GameId, nm = as.character(d[[cn]]))) %>%
      list_rbind()
  } else {
    bind_rows(tibble(GameId = d$GameId, nm = as.character(d$Team)),
              if ("Opponent" %in% names(d))
                tibble(GameId = d$GameId, nm = as.character(d$Opponent)))
  }
  seen <- seen %>% filter(!is.na(nm), GameId %in% games$GameId) %>% count(GameId, nm)

  own_names <- bind_rows(own_floor, own_plays, games %>% transmute(GameId, nm = team)) %>%
    distinct(GameId, nm)

  opp <- seen %>%
    anti_join(own_names, by = c("GameId", "nm")) %>%
    group_by(GameId) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(GameId, opponent = nm)

  games %>% select(GameId, team) %>% left_join(opp, by = "GameId")
}

# Run this if labels look wrong and paste the output
diagnose_team_labels <- function(d, player) {
  id <- find_player_id(d, player)
  d  <- d %>% mutate(GameId = as.character(GameId))
  k  <- (d[["Participants[0] Id"]] %in% id) | (d[["ShotInfo Shooter Id"]] %in% id)
  cat("Player id:", id, "\n\nTeam / Opponent columns on plays he took part in:\n")
  print(d[k, ] %>% count(across(any_of(c("Team", "Opponent"))), sort = TRUE) %>% head(10))

  floor_id <- names(d)[str_detect(names(d), "^OnFloor\\[\\d+\\] Id$")]
  floor_tm <- str_replace(floor_id, " Id$", " Team")
  has_tm   <- floor_tm %in% names(d)
  if (any(has_tm)) {
    cat("\nOnFloor Team value in the slot where he stands:\n")
    map2(floor_id[has_tm], floor_tm[has_tm],
         \(i, t) tibble(nm = as.character(d[[t]][d[[i]] %in% id]))) %>%
      list_rbind() %>% count(nm, sort = TRUE) %>% print()
  } else cat("\nNo OnFloor[#] Team columns in this file.\n")

  cat("\nTeam values in the whole file:\n")
  print(d %>% count(Team, sort = TRUE) %>% head(10))
  invisible(NULL)
}

# ---- Season score + season trajectory ----------------------------------
# One row per game for the player, with:
#   rating         the game rating from rate_game()
#   season_rating  rating of everything played so far (S_adj per 40, squashed
#                  once, exactly like season_summary(), so the LAST row is the
#                  player's season score)
#   roll_rating    same calculation over only the last `roll` games
build_player_season <- function(all_res, player_id, calendar, labels, k = 5, roll = 5) {
  me <- all_res$players %>%
    filter(athlete_id_1 == player_id) %>%
    select(-team) %>%
    left_join(labels,   by = "GameId") %>%
    left_join(calendar, by = "GameId") %>%
    arrange(game_date, file_order) %>%
    mutate(game_num = row_number())
  if (nrow(me) == 0) stop("Player has no rated games (all games skipped or under min_minutes).")

  me %>%
    mutate(
      cum_minutes   = cumsum(minutes),
      season_S40    = cumsum(S_adj) / cum_minutes * 40,
      season_rating = 6 + 4 * tanh(season_S40 / k),
      roll_S40      = map_dbl(seq_len(n()), \(i) {
        j <- seq(max(1, i - roll + 1), i)
        sum(S_adj[j]) / sum(minutes[j]) * 40
      }),
      roll_rating   = 6 + 4 * tanh(roll_S40 / k)
    )
}

# Works for one season, or for several (rows carrying a `season` column are
# faceted, one panel per season).
plot_player_season <- function(me, roll = 5) {
  # Guard against empty or insufficient data causing zero_range errors
  if (nrow(me) < 2) {
    message("Not enough games (fewer than 2) to plot player season trajectory.")
    return(NULL)
  }
  
  multi <- "season" %in% names(me) && n_distinct(na.omit(me$season)) > 1
  if (multi) me <- me %>% mutate(season = factor(season, levels = unique(season)))

  roll_lab <- paste("Last", roll, "games")
  team <- mode_chr(me$team)
  ttl  <- if (is.na(team)) me$player[1] else paste0(me$player[1], " (", team, ")")
  sub  <- if (multi) {
    sprintf("%d games over %d seasons, %.0f minutes",
            nrow(me), n_distinct(me$season), sum(me$minutes))
  } else {
    sprintf("%d games, %.0f minutes | season rating %.2f",
            nrow(me), sum(me$minutes), tail(me$season_rating, 1))
  }

  me <- me %>% mutate(
    hover = sprintf("<b>%s%s</b><br>Rating %.2f | %.0f min<br>%s",
                    if_else(is.na(opponent), "Game", paste("vs", opponent)),
                    if_else(is.na(game_date), "", paste0(" (", format(game_date, "%b %d"), ")")),
                    rating, minutes, box_line(pick(everything()))))

  # marker size computed here (not by plotly's size mapping, which throws zero_range errors)
  min_rng <- range(me$minutes, na.rm = TRUE)
  msize <- function(x) {
    if (!all(is.finite(min_rng)) || diff(min_rng) == 0) return(rep(14, length(x)))
    replace_na(scales::rescale(x, to = c(8, 22), from = min_rng), 8)
  }

  panel <- function(m, first) {
    plot_ly(m, x = ~game_num) %>%
      add_lines(y = ~roll_rating, name = roll_lab,
                line = list(color = "#d95f02", dash = "dash", width = 2),
                text = ~sprintf("Last %d games: %.2f", roll, roll_rating),
                hoverinfo = "text", showlegend = first) %>%
      add_lines(y = ~season_rating, name = "Season to date",
                line = list(color = "#1b6ca8", width = 3),
                text = ~sprintf("Season to date: %.2f", season_rating),
                hoverinfo = "text", showlegend = first) %>%
      add_markers(y = ~rating, text = ~hover,
                  hoverinfo = "text", name = "Single game", showlegend = first,
                  marker = list(size = msize(m$minutes), color = "rgba(110,110,110,0.65)",
                                line = list(color = "white", width = 1))) %>%
      layout(xaxis = list(title = "Game of season"),
             yaxis = list(title = "Rating (6 = baseline)", range = c(1, 10)))
  }

  if (multi) {
    panels <- me %>% group_split(season)
    n      <- length(panels)
    p <- subplot(imap(panels, \(m, i) panel(m, i == 1)),
                 nrows = 1, shareY = TRUE, titleX = TRUE) %>%
      layout(annotations = imap(panels, \(m, i) list(
        text = as.character(m$season[1]), x = (i - 0.5) / n, y = 1,
        xref = "paper", yref = "paper", xanchor = "center", yanchor = "bottom",
        showarrow = FALSE)))
  } else {
    p <- panel(me, TRUE)
  }

  p %>% layout(
    title  = list(text = paste0("<b>", ttl, "</b><br><sup>", sub, "</sup>"), x = 0.02),
    margin = list(t = 90),
    shapes = list(list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = 6, y1 = 6,
                       line = list(color = "grey", dash = "dot", width = 1))),
    legend = list(orientation = "h", y = -0.2),
    hovermode = "closest",
    hoverlabel = list(align = "left"))
}

# ---- One player, one season ---------------------------------------------
# pbp_data     : ONE season's data frame (from load_pbp)
# player       : name fragment or athlete id
# weights      : NULL = built from this season's data
# my_team      : the team name to show ("NC State"); skips guessing entirely
# season_label : label for the table/plots, e.g. "2025-26"
run_player_pathway <- function(pbp_data, player, weights = NULL, my_team = NULL,
                               season_label = NULL, k = 5, pm_weight = 0.03,
                               roll = 5, ...) {
  id <- find_player_id(pbp_data, player)
  if (is.null(weights)) weights <- build_weights(pbp_data)
  gids <- games_for_player(pbp_data, id)
  message(sprintf("Player id %s appears in %d game(s).", id, length(gids)))

  d_sub   <- pbp_data %>% filter(as.character(GameId) %in% gids)
  all_res <- rate_all_games(d_sub, weights, keep_ledger = TRUE, k = k,
                            pm_weight = pm_weight, ...)

  labels <- player_team_labels(pbp_data, id, my_team)
  lab    <- if (is.null(season_label)) NA_character_ else season_label
  me     <- build_player_season(all_res, id, game_calendar(pbp_data), labels,
                                k = k, roll = roll) %>%
    mutate(season = lab)
  box <- player_box_by_game(all_res$ledger, id)
me  <- me %>%
  left_join(box, by = "GameId") %>%
  mutate(across(all_of(BOX_COLS), \(x) replace_na(x, 0L)))
  season <- season_summary(me, k = k) %>% mutate(season = lab)

  list(player_id = id, games = me, season = season,
       plot = plot_player_season(me, roll = roll),
       all_res = all_res, weights = weights)
}

# ---- One player, several seasons ----------------------------------------
# seasons: named list of data frames, e.g. list("2024-25" = d1, "2025-26" = d2)
# Seasons where the player does not appear are skipped.
run_player_seasons <- function(seasons, player, my_team = NULL, roll = 5, ...) {
  outs <- imap(seasons, \(d, nm) {
    id <- tryCatch(find_player_id(d, player),
                   error = function(e) {
                     if (str_detect(conditionMessage(e), "^No player")) NULL else stop(e)
                   })
    if (is.null(id)) { message(nm, ": '", player, "' not found; skipped."); return(NULL) }
    message("---- ", nm, " ----")
    run_player_pathway(d, id, my_team = my_team, season_label = nm, roll = roll, ...)
  }) %>% compact()
  if (length(outs) == 0) stop("'", player, "' was not found in any season.")

  list(by_season = outs,
       summary   = map(outs, "season") %>% list_rbind(),
       games     = map(outs, "games")  %>% list_rbind(),
       plot      = plot_player_season(map(outs, "games") %>% list_rbind(), roll = roll))
}

# ---- from chunk: pathway_game ----
# ---- Progression through ONE game ---------------------------------------
# Rebuilds the player's rating as the game unfolds:
#   S(t) = events so far + pm_weight * centered plus-minus so far - mu * minutes so far
#   rating(t) = 6 + 4 * tanh(S(t) / k)
# Contributions use the full-game P_share/T_ctx values, and plus-minus is
# centered with the full-game margin, so the line ENDS exactly on the rating
# rate_game() reports. Early points are provisional and swing a lot.
game_progress_data <- function(res, player_id, k = 5, pm_weight = 0.03) {
  need <- c("timeline", "floor", "covered_min", "team_margin")
  if (!all(need %in% names(res))) {
    stop("rate_game() must return: ", paste(need, collapse = ", "),
         ". Use the patched return line at the end of rate_game().")
  }
  me_floor <- res$floor %>% filter(athlete_id_1 == player_id)
  if (nrow(me_floor) == 0) stop("Player was not on the floor in this game (or it was skipped).")

  side   <- me_floor$team_id[1]
  sgn    <- if (side == "home") 1 else -1
  margin <- res$team_margin$margin[res$team_margin$team_id == side]

  led <- res$ledger %>% filter(athlete_id_1 == player_id)

  ev <- led %>%
    group_by(idx) %>%
    summarise(ev_contrib = sum(contrib),
              event = paste(unique(event), collapse = " + "), .groups = "drop")

  # box-score increments per play
  bx <- bind_cols(select(led, idx), box_flags(led$event)) %>%
    group_by(idx) %>%
    summarise(across(all_of(BOX_COLS), sum), .groups = "drop")

  res$timeline %>%
    arrange(idx) %>%
    mutate(duration = coalesce(duration, 0)) %>%
    left_join(me_floor %>% select(idx, d_home, d_away), by = "idx") %>%
    left_join(ev, by = "idx") %>%
    left_join(bx, by = "idx") %>%
    mutate(
      on_floor   = idx %in% me_floor$idx,
      min_inc    = if_else(on_floor, duration / 60, 0),
      pm_inc     = if_else(on_floor, sgn * (d_home - d_away), 0),
      ev_contrib = coalesce(ev_contrib, 0),
      x_end      = elapsed + duration,
      cum_min    = cumsum(min_inc),
      cum_ev     = cumsum(ev_contrib),
      cum_pm     = cumsum(pm_inc),
      S          = cum_ev + pm_weight * (cum_pm - margin * cum_min / res$covered_min),
      S_adj      = S - res$mu * cum_min,
      rating     = 6 + 4 * tanh(S_adj / k),
      across(all_of(BOX_COLS), \(x) cumsum(coalesce(x, 0L)))   # running box score
    ) %>%
    filter(!is.na(x_end))
}

plot_game_progress <- function(res, player_id, k = 5, pm_weight = 0.03,
                               label_n = 8, matchup = NULL) {
  tl   <- game_progress_data(res, player_id, k, pm_weight)
  info <- res$players %>% filter(athlete_id_1 == player_id)
  nm   <- if (nrow(info)) info$player[1] else player_id
  if (is.null(matchup)) matchup <- paste(unique(res$players$team), collapse = " vs ")

  line <- bind_rows(tibble(t = 0, rating = 6),
                    tl %>% transmute(t = x_end / 60, rating))

  evp <- tl %>%
    filter(ev_contrib != 0) %>%
    mutate(
      t     = x_end / 60,
      event = str_replace_all(event, "_", " "),
      dir   = if_else(ev_contrib > 0, "helped", "hurt"),
      clock = sprintf("%d:%02d", floor(t), floor((t - floor(t)) * 60)),
      hover = sprintf("<b>%s</b> (%+.2f)<br>Game time %s | Rating %.2f<br>Box score so far (%.1f min):<br>%s",
                      event, ev_contrib, clock, rating, cum_min,
                      box_line(pick(all_of(BOX_COLS)))))
  lab <- evp %>% slice_max(abs(ev_contrib), n = label_n, with_ties = FALSE)

  # bench stretches shaded grey
  r      <- rle(tl$on_floor)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  bench  <- tibble(x0 = tl$elapsed[starts[!r$values]] / 60,
                   x1 = tl$x_end[ends[!r$values]] / 60)

  x_max <- max(line$t, na.rm = TRUE)
  brks  <- c(20, 40, if (x_max > 40) seq(45, x_max, by = 5))
  brks  <- brks[brks < x_max]

  final <- tail(line$rating, 1)
  if (nrow(info) && abs(final - info$rating[1]) > 0.02) {
    warning(sprintf("Rebuilt final rating %.2f differs from rate_game's %.2f; check k / pm_weight match.",
                    final, info$rating[1]), call. = FALSE)
  }

  shapes <- c(
    lapply(seq_len(nrow(bench)), \(i) list(
      type = "rect", xref = "x", yref = "paper", x0 = bench$x0[i], x1 = bench$x1[i],
      y0 = 0, y1 = 1, fillcolor = "rgba(190,190,190,0.4)", line = list(width = 0),
      layer = "below")),
    lapply(brks, \(b) list(
      type = "line", xref = "x", yref = "paper", x0 = b, x1 = b, y0 = 0, y1 = 1,
      line = list(color = "grey", dash = "dash", width = 1))),
    list(list(type = "line", xref = "x", yref = "y", x0 = 0, x1 = x_max, y0 = 6, y1 = 6,
              line = list(color = "grey", dash = "dot", width = 1)))
  )

  plot_ly() %>%
    add_lines(data = line, x = ~t, y = ~rating, hoverinfo = "skip", showlegend = FALSE,
              line = list(color = "#1b6ca8", width = 2)) %>%
    add_markers(data = filter(evp, dir == "helped"), x = ~t, y = ~rating, text = ~hover,
                hoverinfo = "text", name = "Helped",
                marker = list(color = "#2a9d4a", size = 9, line = list(color = "white", width = 1))) %>%
    add_markers(data = filter(evp, dir == "hurt"), x = ~t, y = ~rating, text = ~hover,
                hoverinfo = "text", name = "Hurt",
                marker = list(color = "#d62728", size = 9, line = list(color = "white", width = 1))) %>%
    add_text(data = lab, x = ~t, y = ~rating, text = ~event, textposition = "top center",
             textfont = list(size = 10), hoverinfo = "skip", showlegend = FALSE) %>%
    layout(
      title  = list(text = sprintf("<b>%s: rating through the game</b><br><sup>%s | ends at %.2f (grey = on the bench)</sup>",
                                   nm, matchup, final), x = 0.02),
      margin = list(t = 90),
      xaxis  = list(title = "Game minute", tickvals = seq(0, ceiling(x_max), by = 5)),
      yaxis  = list(title = "Running rating (6 = baseline)"),
      shapes = shapes,
      legend = list(orientation = "h", y = -0.2),
      hovermode = "closest",
      hoverlabel = list(align = "left"))
}

# Which game? A GameId, or "best" / "worst" / "first" / "last" (needs `pathway`),
# or vs = "Texas" to match the opponent name (needs `pathway`).
resolve_game <- function(pathway, gid = NULL, vs = NULL) {
  if (!is.null(gid) && !(gid %in% c("best", "worst", "first", "last"))) return(as.character(gid))
  if (is.null(pathway)) stop("Give a GameId, or pass the run_player_pathway() result as `pathway`.")
  g <- pathway$games
  if (!is.null(vs)) {
    g <- g %>% filter(str_detect(opponent, fixed(vs, ignore_case = TRUE)))
    if (nrow(g) == 0) {
      stop("No game vs '", vs, "'. Opponents: ",
           paste(unique(pathway$games$opponent), collapse = ", "))
    }
    if (nrow(g) > 1) message("Several games match '", vs, "'; using the first.")
    return(g$GameId[1])
  }
  mode <- if (is.null(gid)) "best" else gid
  switch(mode,
         best  = g$GameId[which.max(g$rating)],
         worst = g$GameId[which.min(g$rating)],
         first = g$GameId[1],
         last  = g$GameId[nrow(g)])
}

# Rate one game and plot one player's progression through it. Any player in any
# game of `pbp_data` works (either team); `pathway` is only needed for
# gid = "best"/"worst"/"first"/"last" or vs = "...".
plot_player_game <- function(pbp_data, player, gid = NULL, vs = NULL, pathway = NULL,
                             weights = NULL, my_team = NULL, k = 5, pm_weight = 0.03, ...) {
  id  <- find_player_id(pbp_data, player)
  if (is.null(weights)) {
    weights <- if (!is.null(pathway)) pathway$weights else build_weights(pbp_data)
  }
  gid <- resolve_game(pathway, gid, vs)
  message("Game: ", gid)

  res <- rate_game(pbp_data, gid, weights, k = k, pm_weight = pm_weight, ...)
  lab <- player_team_labels(pbp_data, id, my_team) %>% filter(GameId == gid)
  matchup <- if (nrow(lab) && !is.na(lab$team[1])) {
    paste(lab$team[1], "vs", coalesce(lab$opponent[1], "?"))
  } else NULL
  plot_game_progress(res, id, k = k, pm_weight = pm_weight, matchup = matchup)
}
