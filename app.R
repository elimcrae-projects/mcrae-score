# =====================================================================
# Game Score Explorer  (Shiny app on top of mcraescore_v_3)
#
#   Search by TEAM or by PLAYER, then see a SEASON TOTAL or a SPECIFIC GAME.
#   Player search works on its own: picking a player loads their team's
#   season automatically.
#
# Run:   shiny::runApp()          (from the folder holding app.R and model_functions.R)
# Needs: shiny, DT, tidyverse, plotly, hoopR (3.1.0+) and a CBBD API key in the
#        CBBD_API_KEY environment variable (only for downloads).
# =====================================================================
# (keep the big comment header as is)

Sys.setenv(CBBD_API_KEY = "MVevHxzv/BZquZJeCWIl8FenST9MRP4AydZU3D6IFx47aYxkJuweGh9tKvZ8PiBZ")
library(shiny)
library(DT)
source("model_functions (1).R")
source("shot_chart (1).R")

`%||%` <- function(a, b) if (is.null(a)) b else a

CACHE_DIR  <- Sys.getenv("MCRAE_CACHE_DIR", "cache")
dir.create(CACHE_DIR, showWarnings = FALSE, recursive = TRUE)

K         <- 5        # same k / pm_weight as rate_game()'s defaults
PM_WEIGHT <- 0.03
ROLL      <- 5

# ---------------------------------------------------------------------
# helpers
# ---------------------------------------------------------------------
slug <- function(x) gsub("[^A-Za-z0-9]", "", x)

# Display-only renames (the real name is still used for downloads and matching)
TEAM_DISPLAY <- c("North Carolina" = "Shit Ass School")
display_team <- function(x) {
  x   <- as.character(x)
  out <- unname(TEAM_DISPLAY[x])
  ifelse(is.na(out), x, out)
}

# lower-case letters only, accents folded: "Dārrion  Williams" ~ "darrionwilliams"
norm_name <- function(x) {
  y <- suppressWarnings(iconv(as.character(x), to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- as.character(x)[is.na(y)]
  gsub("[^a-z]", "", tolower(y))
}

# Team names for the search box (cached after the first successful call)
get_team_choices <- function() {
  f <- file.path(CACHE_DIR, "teams.rds")
  if (file.exists(f)) return(readRDS(f))
  x <- tryCatch(suppressMessages(hoopR::cbbd_teams()), error = function(e) NULL)
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0) return(character(0))
  nm  <- tolower(gsub("[^A-Za-z]", "", names(x)))
  col <- match(c("school", "team", "displayname", "name"), nm)
  col <- col[!is.na(col)][1]
  if (is.na(col)) return(character(0))
  out <- sort(unique(as.character(x[[col]])))
  saveRDS(out, f)
  out
}

# ---------------------------------------------------------------------
# PLAYER INDEX: what the player search box searches.
# One row per (season, team, player). `fetch_team` is the team name used to
# download that team-season. Filled from three places:
#   1. team-seasons already in your cache folder (seeded once, automatically)
#   2. every team-season you load (the opponents' players get added too)
#   3. the "pull rosters" link in the sidebar (any player, uses API calls)
# ---------------------------------------------------------------------
INDEX_FILE <- file.path(CACHE_DIR, "player_index.rds")

empty_index <- function() {
  tibble(season = integer(), fetch_team = character(), team = character(),
         player = character(), athlete_id_1 = character())
}

merge_index <- function(old, new) {
  bind_rows(new, old) %>%
    mutate(.nm = norm_name(player), .tm = norm_name(fetch_team)) %>%
    arrange(is.na(athlete_id_1)) %>%                 # keep rows that carry an id
    distinct(season, .tm, .nm, .keep_all = TRUE) %>%
    select(-.nm, -.tm)
}

seed_index_from_cache <- function() {
  fs <- list.files(CACHE_DIR, pattern = "^rated_.*_[0-9]{4}\\.rds$", full.names = TRUE)
  out <- map(fs, \(f) {
    season <- as.integer(str_match(basename(f), "_([0-9]{4})\\.rds$")[, 2])
    r <- tryCatch(readRDS(f), error = \(e) NULL)
    if (is.null(r) || is.null(r$players)) return(NULL)
    r$players %>%
      filter(!is.na(team)) %>%
      distinct(athlete_id_1, player, team) %>%
      transmute(season = season, fetch_team = team, team, player,
                athlete_id_1 = as.character(athlete_id_1))
  }) %>% compact()
  if (length(out) == 0) empty_index() else list_rbind(out)
}

load_index <- function() {
  if (file.exists(INDEX_FILE)) return(readRDS(INDEX_FILE))
  ix <- seed_index_from_cache()
  if (nrow(ix) > 0) {
    ix <- merge_index(empty_index(), ix)
    saveRDS(ix, INDEX_FILE)
  }
  ix
}

# rows for every player in a loaded team-season (both teams in each game)
index_from_bundle <- function(b) {
  b$players %>%
    filter(!is.na(team)) %>%
    distinct(athlete_id_1, player, team) %>%
    transmute(season = as.integer(b$season),
              fetch_team = if_else(team == b$home_team, b$team, team),
              team, player, athlete_id_1 = as.character(athlete_id_1))
}

# ---- roster pull (OPTIONAL, uses API calls) ------------------------------
# NOTE: I have not verified hoopR::cbbd_team_roster() against your hoopR
# version (function name, arguments, column names). It is wrapped in
# tryCatch; if it fails the app tells you and everything else still works.
# Roster ids are NOT trusted (they may not match the play-by-play ids), so
# these rows carry athlete_id_1 = NA and players are matched by name after
# the team-season loads.
first_col <- function(df, candidates) {
  nm <- tolower(gsub("[^A-Za-z]", "", names(df)))
  i  <- match(candidates, nm); i <- i[!is.na(i)][1]
  if (is.na(i)) NULL else df[[i]]
}

roster_to_index <- function(x, season, team_default = NULL) {
  x  <- as_tibble(x)
  nm <- first_col(x, c("name", "playername", "fullname", "athletename"))
  if (is.null(nm)) {
    f <- first_col(x, "firstname"); l <- first_col(x, "lastname")
    if (!is.null(f) && !is.null(l)) nm <- paste(f, l)
  }
  tm <- first_col(x, c("team", "school", "teamname"))
  if (is.null(tm) && !is.null(team_default)) tm <- rep(team_default, nrow(x))
  if (is.null(nm) || is.null(tm)) return(empty_index())
  tibble(season = as.integer(season), fetch_team = as.character(tm),
         team = as.character(tm), player = as.character(nm),
         athlete_id_1 = NA_character_) %>%
    filter(!is.na(player), !is.na(team))
}

# Call inside withProgress(). Tries one season-wide call first, then falls
# back to one call per team (many API calls).
fetch_roster_index <- function(season, teams = character()) {
  all <- tryCatch(suppressMessages(hoopR::cbbd_team_roster(season = season)),
                  error = function(e) NULL)
  out <- if (is.data.frame(all) && nrow(all) > 0) roster_to_index(all, season) else empty_index()
  if (nrow(out) == 0 && length(teams) > 0) {
    for (t in teams) {
      incProgress(1 / length(teams), detail = t)
      r <- tryCatch(suppressMessages(hoopR::cbbd_team_roster(season = season, team = t)),
                    error = function(e) NULL)
      if (is.data.frame(r) && nrow(r) > 0) {
        out <- bind_rows(out, roster_to_index(r, season, team_default = t) %>% mutate(fetch_team = t))
      }
    }
  }
  out
}

# (GameId, athlete id) -> team name as written in the on-floor columns
floor_map <- function(d, fallback_players) {
  d      <- d %>% mutate(GameId = as.character(GameId))
  id_col <- names(d)[str_detect(names(d), "^OnFloor\\[\\d+\\] Id$")]
  tm_col <- str_replace(id_col, " Id$", " Team")
  ok     <- tm_col %in% names(d)
  if (!any(ok)) {
    return(fallback_players %>% distinct(GameId, athlete_id_1, team_fl = team))
  }
  map2(id_col[ok], tm_col[ok], \(i, t) {
    tibble(GameId = d$GameId, athlete_id_1 = as.character(d[[i]]),
           team_fl = as.character(d[[t]]))
  }) %>%
    list_rbind() %>%
    filter(!is.na(athlete_id_1), !is.na(team_fl)) %>%
    distinct(GameId, athlete_id_1, .keep_all = TRUE)
}

# Final score line from the selected team's point of view, e.g. "W 78-70"
game_results <- function(d, home_team) {
  need <- c("HomeScore", "AwayScore", "Period", "SecondsRemaining", "IsHomeTeam", "Team")
  if (!all(need %in% names(d))) return(tibble(GameId = character(), result = character()))
  d %>%
    mutate(GameId = as.character(GameId),
           is_home = as.character(IsHomeTeam) %in% c("TRUE", "true", "T", "1")) %>%
    group_by(GameId) %>%
    summarise(
      home_name = mode_chr(Team[is_home]),
      last_row  = which.max(Period * 10000 - SecondsRemaining),
      hs = HomeScore[last_row], as_ = AwayScore[last_row], .groups = "drop") %>%
    mutate(
      mine   = if_else(home_name == home_team, hs, as_),
      theirs = if_else(home_name == home_team, as_, hs),
      result = if_else(is.na(mine) | is.na(home_name), NA_character_,
                       sprintf("%s %d-%d", if_else(mine > theirs, "W", "L"),
                               as.integer(mine), as.integer(theirs)))) %>%
    select(GameId, result)
}

# Everything the app needs for one team-season, built once per "Load"
build_bundle <- function(team, season, refresh = FALSE) {
  d <- fetch_season_pbp(team, season, cache_dir = CACHE_DIR, refresh = refresh)
  d <- d %>% mutate(GameId = as.character(GameId))
  weights <- suppressMessages(build_weights(d))

  f <- file.path(CACHE_DIR, sprintf("rated_%s_%s.rds", slug(team), season))
  if (file.exists(f) && !refresh) {
    all_res <- readRDS(f)
  } else {
    incProgress(0.3, detail = "rating every game (this can take a minute)")
    all_res <- suppressWarnings(suppressMessages(
      rate_all_games(d, weights, keep_ledger = TRUE, k = K, pm_weight = PM_WEIGHT)))
    saveRDS(all_res, f)
  }
  if (nrow(all_res$players) == 0) stop("No game could be rated. Run check_pbp() on this file.")

  incProgress(0.3, detail = "building tables")
  fm <- floor_map(d, all_res$players)
  players <- all_res$players %>%
    select(-team) %>%
    left_join(fm, by = c("GameId", "athlete_id_1")) %>%
    rename(team = team_fl)

  # the selected team = the name present in the most games
  home_team <- fm %>% distinct(GameId, team_fl) %>% count(team_fl, sort = TRUE) %>%
    slice(1) %>% pull(team_fl)

  cal <- game_calendar(d)
  opp <- fm %>% distinct(GameId, team_fl) %>% filter(team_fl != home_team) %>%
    group_by(GameId) %>% summarise(opponent = first(team_fl), .groups = "drop")
  game_tbl <- cal %>%
    filter(GameId %in% players$GameId) %>%
    left_join(opp, by = "GameId") %>%
    left_join(game_results(d, home_team), by = "GameId") %>%
    arrange(game_date, file_order) %>%
    mutate(label = paste0(
      if_else(is.na(game_date), paste("Game", row_number()), format(game_date, "%b %d")),
      " - vs ", display_team(coalesce(opponent, "?")),
      if_else(is.na(result), "", paste0(" (", result, ")"))))

  led <- all_res$ledger
  box_pg <- bind_cols(select(led, GameId, athlete_id_1), box_flags(led$event)) %>%
    group_by(GameId, athlete_id_1) %>%
    summarise(across(all_of(BOX_COLS), sum), .groups = "drop")

  shot_info <- tryCatch(build_shots(d),
                        error = function(e) list(shots = NULL,
                                                 note = paste("Shot chart error:", conditionMessage(e))))

  list(team = team, season = season, d = d, weights = weights, all_res = all_res, shot_info = shot_info,
       players = players, home_team = home_team, calendar = cal,
       game_tbl = game_tbl, box_pg = box_pg, n_failed = length(all_res$failed),
       n_games = n_distinct(d$GameId), cache = new.env())
}

# Opponent-aware team/opponent labels for one player's games
player_labels <- function(b, id) {
  b$players %>%
    filter(athlete_id_1 == id) %>%
    select(GameId, team) %>%
    left_join(b$game_tbl %>% select(GameId, opp_of_home = opponent), by = "GameId") %>%
    mutate(opponent = if_else(team == b$home_team, opp_of_home, b$home_team)) %>%
    select(GameId, team, opponent)
}

# Season trajectory table for one player (+ box score per game)
player_season_tbl <- function(b, id) {
  build_player_season(b$all_res, id, b$calendar, player_labels(b, id),
                      k = K, roll = ROLL) %>%
    mutate(season = as.character(b$season)) %>%
    left_join(b$box_pg, by = c("GameId", "athlete_id_1")) %>%
    mutate(across(all_of(BOX_COLS), \(x) replace_na(x, 0L))) %>%
    mutate(team = display_team(team), opponent = display_team(opponent))
}

# Rate one game on demand and remember it
get_game_res <- function(b, gid) {
  key <- paste0("g", gid)
  if (is.null(b$cache[[key]])) {
    b$cache[[key]] <- suppressWarnings(suppressMessages(
      rate_game(b$d, gid, b$weights, k = K, pm_weight = PM_WEIGHT)))
  }
  b$cache[[key]]
}

box_cols_pretty <- c(pts = "PTS", oreb = "OREB", dreb = "DREB", ast = "AST", stl = "STL",
                     blk = "BLK", tov = "TOV", pf = "PF", fgm = "FGM", fga = "FGA",
                     tpm = "3PM", tpa = "3PA", ftm = "FTM", fta = "FTA")

stat_card <- function(label, value, sub = NULL) {
  div(style = paste("display:inline-block; min-width:130px; margin:0 10px 10px 0; padding:10px 14px;",
                    "border:1px solid #ddd; border-radius:8px; background:#fafafa;"),
      div(style = "font-size:12px; color:#666;", label),
      div(style = "font-size:26px; font-weight:600; line-height:1.1;", value),
      if (!is.null(sub)) div(style = "font-size:12px; color:#666;", sub))
}

# horizontal bars drawn from the 6.0 baseline
rating_bars <- function(df, title) {
  df <- df %>% arrange(rating)
  plot_ly(df, type = "bar", orientation = "h",
          x = ~(rating - 6), base = 6, y = ~player,
          text = ~hover, hoverinfo = "text",
          marker = list(color = ifelse(df$rating >= 6, "#06402B", "#990f02"))) %>%
    layout(title = list(text = title, x = 0.02),
           xaxis = list(title = "Rating (6 = baseline)", range = c(1, 10),
                        tickvals = 1:10),
           yaxis = list(title = "", categoryorder = "array", categoryarray = df$player),
           shapes = list(list(type = "line", xref = "x", yref = "paper",
                              x0 = 6, x1 = 6, y0 = 0, y1 = 1,
                              line = list(color = "grey", dash = "dot", width = 1))),
           margin = list(l = 140, t = 60), showlegend = FALSE)
}

# shot chart block used under every view
shot_ui <- function() {
  tagList(h4("Shot chart"), uiOutput("shot_note"),
          plotOutput("shot_chart", width = "560px", height = "660px"))
}

dt_table <- function(df, round_cols = character(), order_col = NULL, selection = "none",
                     page_length = 25) {
  opts <- list(pageLength = page_length, dom = "tip", scrollX = TRUE)
  if (!is.null(order_col)) opts$order <- list(list(order_col, "desc"))
  t <- datatable(df, rownames = FALSE, options = opts,
                 selection = if (selection == "single") list(mode = "single", selected = 1) else "none")
  if (length(round_cols)) t <- formatRound(t, round_cols, 1)
  t
}

# ---------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("McRae Score"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("season", "Season", c("2025-26" = 2026, "2024-25" = 2025, "2023-24" = 2024)),

      # ---- CHANGED: choose how to search first --------------------------
      radioButtons("lookup", "Search by", c("Team", "Player"), inline = TRUE),

      conditionalPanel("input.lookup == 'Team'",
        selectizeInput("team", "Team (type to search)", choices = NULL,
                       options = list(create = TRUE, placeholder = "e.g. NC State"))),

      conditionalPanel("input.lookup == 'Player'",
        selectizeInput("player", "Player (type to search)", choices = NULL,
                       options = list(placeholder = "e.g. Preston Edmead")),
        uiOutput("index_status"),
        actionLink("build_index", "Add more players: pull rosters for this season (uses API calls)")),
      # -------------------------------------------------------------------

      checkboxInput("refresh", "Re-download and re-rate (uses API calls)", FALSE),
      actionButton("load", "Load", class = "btn-primary"),
      uiOutput("load_status"),
      hr(),
      radioButtons("scope", "Show", c("Season total", "Specific game"), inline = TRUE),
      conditionalPanel("input.scope == 'Specific game'",
        selectInput("game", "Game", choices = NULL)),
      conditionalPanel("input.lookup == 'Team' && input.scope == 'Specific game'",
        checkboxInput("show_opp", "Include opponent's players", FALSE)),
      conditionalPanel("input.lookup == 'Team' && input.scope == 'Season total'",
        numericInput("min_min", "Hide players under __ total minutes", 50, min = 0, step = 10),
        checkboxInput("per_game", "Per-game averages", FALSE)),
      hr(),
      helpText("Rating: 6 = baseline; each game's weighted event score, adjusted for minutes.",
               "Season rating averages the minute-adjusted score, then squashes once.",
               "In Player mode, picking a player loads their team's season automatically.")
    ),
    mainPanel(width = 9, uiOutput("main"))
  )
)

# ---------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------
server <- function(input, output, session) {

  # team search box ---------------------------------------------------
  observe({
    ch <- get_team_choices()
    updateSelectizeInput(session, "team", choices = setNames(ch, display_team(ch)), server = TRUE,
                         selected = if ("NC State" %in% ch) "NC State" else character(0))
  })

  # ---------------------------------------------------------------
  # PLAYER SEARCH (NEW)
  # Choice values are "fetch_team||player name"; labels are "Name (Team)".
  # ---------------------------------------------------------------
  index <- reactiveVal(load_index())

  set_player_choices <- function(keep) {
    ix  <- index() %>% filter(season == as.integer(input$season)) %>% arrange(player)
    ch  <- setNames(paste(ix$fetch_team, ix$player, sep = "||"),
                    sprintf("%s (%s)", ix$player, display_team(ix$team)))
    ch  <- ch[!duplicated(ch)]
    sel <- if (keep) isolate(input$player) else NULL
    has_sel <- nzchar(sel %||% "")
    if (has_sel && !(sel %in% ch)) {
      p  <- strsplit(sel, "||", fixed = TRUE)[[1]]
      ch <- c(setNames(sel, sprintf("%s (%s)", p[2], display_team(p[1]))), ch)
    }
    updateSelectizeInput(session, "player", choices = ch, server = TRUE,
                         selected = if (has_sel) sel else character(0))
  }
  observeEvent(input$season, set_player_choices(FALSE))            # new season: clear
  observeEvent(index(), set_player_choices(TRUE), ignoreInit = TRUE)  # index grew: keep pick

  output$index_status <- renderUI({
    n <- index() %>% filter(season == as.integer(input$season)) %>% nrow()
    if (n == 0) {
      helpText("No players are searchable for this season yet. Load a team (Search by Team), ",
               "or pull rosters below.")
    } else {
      helpText(sprintf("%s players searchable for this season.", format(n, big.mark = ",")))
    }
  })

  observeEvent(input$build_index, {
    season <- as.integer(input$season)
    new <- withProgress(message = "Pulling rosters...", value = 0,
                        fetch_roster_index(season, teams = get_team_choices()))
    if (nrow(new) == 0) {
      showNotification(paste("The roster pull returned nothing. hoopR::cbbd_team_roster() may have a",
                             "different name or arguments in your hoopR version, or the API key",
                             "is missing. Loading teams still adds their players to the search."),
                       type = "warning", duration = NULL)
      return()
    }
    merged <- merge_index(index(), new)
    index(merged)
    saveRDS(merged, INDEX_FILE)
    showNotification(sprintf("Added %s roster entries.", format(nrow(new), big.mark = ",")))
  })

  # ---------------------------------------------------------------
  # load one team-season
  # Team mode: the Load button. Player mode: picking a player (or Load).
  # ---------------------------------------------------------------
  trigger <- reactiveVal(NULL)
  observeEvent(input$load, trigger((trigger() %||% 0) + 1))
  observeEvent(input$player, {
    if (input$lookup == "Player" && nzchar(input$player %||% "")) trigger((trigger() %||% 0) + 1)
  }, ignoreInit = TRUE)

  last_bundle <- new.env()   # remembers the most recent team-season

  bundle <- eventReactive(trigger(), {
    season <- as.integer(input$season)

    if (input$lookup == "Player") {
      validate(need(nzchar(input$player %||% ""), "Search for a player first."))
      team <- strsplit(input$player, "||", fixed = TRUE)[[1]][1]
    } else {
      team <- trimws(input$team)
      validate(need(nzchar(team), "Type a team name first."))
    }

    key <- paste(team, season)
    if (!isTRUE(input$refresh) && identical(last_bundle$key, key)) return(last_bundle$b)

    season_lab <- names(which(c("2025-26" = 2026, "2024-25" = 2025, "2023-24" = 2024) == season))
    b <- tryCatch(
      withProgress(message = sprintf("Loading %s %s", team, season_lab), value = 0.1, {
        build_bundle(team, season, refresh = isTRUE(input$refresh))
      }),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL)
        NULL
      })
    if (!is.null(b)) { last_bundle$key <- key; last_bundle$b <- b }
    b
  })

  # every loaded team-season adds its players (both teams) to the search index
  observeEvent(bundle(), {
    b <- bundle(); req(b)
    merged <- merge_index(index(), index_from_bundle(b))
    index(merged)
    saveRDS(merged, INDEX_FILE)
  })

  # which athlete id is the selected player, inside the loaded data (matched by name)
  sel_id <- reactive({
    b <- bundle(); req(b, input$player)
    nm <- strsplit(input$player, "||", fixed = TRUE)[[1]][2]
    req(nzchar(nm %||% ""))
    cand <- b$players %>% distinct(athlete_id_1, player, team)
    hit  <- cand %>% filter(norm_name(player) == norm_name(nm))
    if (nrow(hit) == 0) hit <- cand %>% filter(str_detect(norm_name(player), fixed(norm_name(nm))))
    if (nrow(hit) > 1 && any(hit$team == b$home_team)) hit <- hit %>% filter(team == b$home_team)
    validate(need(nrow(hit) >= 1,
                  sprintf("'%s' was not found in the loaded %s %s data.", nm, b$team, b$season)))
    hit$athlete_id_1[1]
  })

  output$load_status <- renderUI({
    b <- bundle()
    if (is.null(b)) {
      key_ok <- tryCatch(isTRUE(hoopR::has_cbbd_key()), error = function(e) FALSE)
      return(if (!key_ok) helpText("No CBBD API key set: only team-seasons already saved in the cache folder will load.")
             else helpText("Pick a team or player, then Load."))
    }
    helpText(sprintf("Loaded %s: %d games in the file, %d rated%s.", display_team(b$home_team), b$n_games,
                     n_distinct(b$players$GameId),
                     if (b$n_failed > 0) sprintf(" (%d skipped: unclean lineup data)", b$n_failed) else ""))
  })

  # game dropdown: team's games, or the chosen player's games ----------
  observe({
    b <- bundle(); req(b)
    gt <- b$game_tbl
    if (input$lookup == "Player") {
      id <- sel_id()
      gt <- gt %>% filter(GameId %in% b$players$GameId[b$players$athlete_id_1 == id])
    }
    updateSelectInput(session, "game",
                      choices = setNames(gt$GameId, gt$label),
                      selected = if (nrow(gt)) gt$GameId[nrow(gt)] else character(0))
  })

  # ---------------------------------------------------------------
  # main panel layout
  # ---------------------------------------------------------------
  output$main <- renderUI({
    if (is.null(bundle())) {
      msg <- if (input$lookup == "Player") {
        list(h4("Search for a player in the sidebar."),
             p("Picking a name loads that player's team and season automatically.",
               "Only players in the search list can be found: load a team, or use",
               "'pull rosters' to add everyone for the season."))
      } else {
        list(h4("Pick a team and season, then press Load."),
             p("The first load downloads the play-by-play and rates every game; after that it comes from the cache folder."))
      }
      return(div(style = "margin-top:40px; color:#666;", msg))
    }
    if (input$lookup == "Team" && input$scope == "Season total") {
      tagList(h3(textOutput("t_title")),
              plotlyOutput("team_season_plot", height = "480px"),
              h4("Roster"), DTOutput("team_season_tbl"),
              shot_ui())
    } else if (input$lookup == "Team") {
      tagList(h3(textOutput("t_title")), uiOutput("team_game_cards"),
              plotlyOutput("team_game_plot", height = "420px"),
              h4("Players (click a row to see that player's game)"),
              DTOutput("team_game_tbl"),
              plotlyOutput("team_game_progress", height = "460px"),
              shot_ui())
    } else if (input$scope == "Season total") {
      tagList(h3(textOutput("p_title")), uiOutput("player_cards"),
              plotlyOutput("player_season_plot", height = "460px"),
              h4("Game by game"), DTOutput("player_games_tbl"),
              shot_ui())
    } else {
      tagList(h3(textOutput("p_title")), uiOutput("player_game_cards"),
              plotlyOutput("player_game_progress", height = "500px"),
              shot_ui())
    }
  })

  # ================= SHOT CHART (all four views) ===================
  # Colour = SD vs the average FG% in that zone across every shot in the loaded
  # data (both teams, every game). Team mode charts the team's shots; Player mode
  # charts that player's shots. Season total = all games, Specific game = one game.
  shot_sel <- reactive({
    b <- bundle(); req(b)
    si <- b$shot_info
    if (is.null(si$shots)) return(list(sel = NULL, note = si$note, base = NULL))
    s <- si$shots
    if (input$lookup == "Team") {
      sel <- shots_for_team(s, b$players, b$home_team)
    } else {
      if (!any(!is.na(s$shooter))) {
        return(list(sel = NULL, base = NULL,
                    note = "This play-by-play has no shooter id column, so shots can't be assigned to a player."))
      }
      sel <- s %>% filter(shooter == as.character(sel_id()))
    }
    if (input$scope == "Specific game") {
      req(input$game)
      sel <- sel %>% filter(GameId == as.character(input$game))
    }
    list(sel = sel, base = s, note = si$note)
  })

  output$shot_note <- renderUI({
    n <- shot_sel()$note
    if (!is.null(n) && nzchar(n)) helpText(n)
  })

  output$shot_chart <- renderPlot({
    x <- shot_sel(); b <- bundle()
    validate(need(!is.null(x$sel), x$note))
    validate(need(nrow(x$sel) > 0, "No shots with locations for this selection."))
    zs <- zone_stats(x$sel, x$base)
    if (input$lookup == "Team") {
      ttl <- display_team(b$home_team)
    } else {
      ttl <- strsplit(input$player, "||", fixed = TRUE)[[1]][2]
    }
    sub <- if (input$scope == "Specific game") {
      sprintf("%s  |  %d shots", game_row()$label[1], nrow(x$sel))
    } else {
      sprintf("Season total  |  %d shots", nrow(x$sel))
    }
    draw_shot_chart(zs, ttl, sub)
  }, res = 96)

  # ================= TEAM / SEASON TOTAL ==========================
  team_season_df <- reactive({
    b <- bundle(); req(b)
    own <- b$players %>% filter(team == b$home_team)
    box <- own %>% select(GameId, athlete_id_1) %>%
      left_join(b$box_pg, by = c("GameId", "athlete_id_1")) %>%
      group_by(athlete_id_1) %>%
      summarise(across(all_of(BOX_COLS), \(x) sum(x, na.rm = TRUE)), .groups = "drop")
    season_summary(own, k = K) %>%
      left_join(box, by = "athlete_id_1") %>%
      filter(total_minutes >= (input$min_min %||% 0))
  })

  output$t_title <- renderText({
    b <- bundle(); req(b)
    if (input$scope == "Season total") sprintf("%s: season totals", display_team(b$home_team))
    else sprintf("%s: single game", display_team(b$home_team))
  })

  output$team_season_plot <- renderPlotly({
    df <- team_season_df(); b <- bundle()
    validate(need(nrow(df) > 0, "No players above the minutes filter."))
    df <- df %>% mutate(rating = season_rating,
                        hover = sprintf("<b>%s</b><br>Season rating %.2f<br>%d games, %.0f min",
                                        player, season_rating, games, total_minutes))
    rating_bars(df, sprintf("%s: season rating by player", display_team(b$home_team)))
  })

  output$team_season_tbl <- renderDT({
    df <- team_season_df()
    pg <- isTRUE(input$per_game)
    div_by <- if (pg) df$games else 1
    out <- tibble(Player = df$player, GP = df$games,
                  MIN = df$total_minutes / div_by, Rating = df$season_rating)
    for (cn in names(box_cols_pretty)) out[[box_cols_pretty[[cn]]]] <- df[[cn]] / div_by
    out$REB <- out$OREB + out$DREB
    out <- out %>% relocate(REB, .after = PTS)
    dt_table(out, round_cols = setdiff(names(out), c("Player", "GP", "Rating")), order_col = 3) %>%
      formatRound("Rating", 2)
  })

  # ================= TEAM / SPECIFIC GAME =========================
  team_game_df <- reactive({
    b <- bundle(); req(b, input$game)
    gid <- input$game
    df <- b$players %>% filter(GameId == gid)
    if (!isTRUE(input$show_opp)) df <- df %>% filter(team == b$home_team)
    df %>%
      left_join(b$box_pg, by = c("GameId", "athlete_id_1")) %>%
      mutate(across(all_of(BOX_COLS), \(x) replace_na(x, 0L)),
             hover = sprintf("<b>%s</b> (%s)<br>Rating %.2f | %.0f min<br>%s", player, display_team(team),
                             rating, minutes, box_line(pick(all_of(BOX_COLS))))) %>%
      arrange(desc(rating))
  })

  game_row <- reactive({
    b <- bundle(); req(b, input$game)
    b$game_tbl %>% filter(GameId == input$game)
  })

  output$team_game_cards <- renderUI({
    b <- bundle(); g <- game_row(); df <- team_game_df()
    own <- df %>% filter(team == b$home_team)
    top <- own %>% slice_max(rating, n = 1, with_ties = FALSE)
    tagList(
      p(strong(g$label[1])),
      stat_card("Best rating", sprintf("%.2f", top$rating), top$player),
      stat_card("Team points", sum(own$pts), "from rated events"),
      stat_card("Players rated", nrow(own)))
  })

  output$team_game_plot <- renderPlotly({
    df <- team_game_df(); g <- game_row()
    validate(need(nrow(df) > 0, "No rated players in this game."))
    rating_bars(df %>% mutate(player = if_else(team == bundle()$home_team, player,
                                                paste0(player, " (opp)"))),
                g$label[1])
  })

  output$team_game_tbl <- renderDT({
    df <- team_game_df()
    out <- tibble(Player = df$player, Team = display_team(df$team), MIN = df$minutes, Rating = df$rating,
                  `+/-` = df$plus_minus, PTS = df$pts, REB = df$oreb + df$dreb, AST = df$ast,
                  STL = df$stl, BLK = df$blk, TOV = df$tov, PF = df$pf,
                  FG = sprintf("%d-%d", df$fgm, df$fga), `3P` = sprintf("%d-%d", df$tpm, df$tpa),
                  FT = sprintf("%d-%d", df$ftm, df$fta))
    dt_table(out, round_cols = "MIN", selection = "single", page_length = 20) %>%
      formatRound("Rating", 2)
  })

  output$team_game_progress <- renderPlotly({
    b <- bundle(); df <- team_game_df()
    sel <- input$team_game_tbl_rows_selected
    validate(need(length(sel) == 1, "Click a player in the table."))
    id  <- df$athlete_id_1[sel]
    res <- get_game_res(b, input$game)
    g   <- game_row()
    plot_game_progress(res, id, k = K, pm_weight = PM_WEIGHT,
                       matchup = paste(display_team(b$home_team), "vs", display_team(coalesce(g$opponent[1], "?"))))
  })

  # ================= PLAYER / SEASON TOTAL ========================
  player_me <- reactive({
    b <- bundle(); req(b)
    player_season_tbl(b, sel_id())
  })

  output$p_title <- renderText({
    me <- player_me()
    tm <- mode_chr(me$team)
    base <- if (is.na(tm)) me$player[1] else sprintf("%s (%s)", me$player[1], tm)
    if (input$scope == "Season total") paste0(base, ": season") else paste0(base, ": single game")
  })

  output$player_cards <- renderUI({
    me <- player_me()
    s  <- season_summary(me, k = K)
    n  <- nrow(me)
    tagList(
      stat_card("Season rating", sprintf("%.2f", s$season_rating), "6 = baseline"),
      stat_card("Games", n, sprintf("%.0f min total", sum(me$minutes))),
      stat_card("PTS / game", sprintf("%.1f", sum(me$pts) / n)),
      stat_card("REB / game", sprintf("%.1f", sum(me$oreb + me$dreb) / n)),
      stat_card("AST / game", sprintf("%.1f", sum(me$ast) / n)),
      stat_card("Best game", sprintf("%.2f", max(me$rating)),
                me$opponent[which.max(me$rating)]))
  })

  output$player_season_plot <- renderPlotly({
    me <- player_me()
    validate(need(nrow(me) >= 2, "Only one rated game, so there is no season trend to draw yet."))
    plot_player_season(me, roll = ROLL)
  })

  output$player_games_tbl <- renderDT({
    me <- player_me()
    out <- tibble(`#` = me$game_num,
                  Date = if_else(is.na(me$game_date), "", format(me$game_date, "%b %d")),
                  Opponent = me$opponent, MIN = me$minutes, Rating = me$rating,
                  `Season to date` = me$season_rating, `+/-` = me$plus_minus,
                  PTS = me$pts, REB = me$oreb + me$dreb, AST = me$ast, STL = me$stl,
                  BLK = me$blk, TOV = me$tov, PF = me$pf,
                  FG = sprintf("%d-%d", me$fgm, me$fga), `3P` = sprintf("%d-%d", me$tpm, me$tpa),
                  FT = sprintf("%d-%d", me$ftm, me$fta))
    dt_table(out, round_cols = "MIN") %>% formatRound(c("Rating", "Season to date"), 2)
  })

  # ================= PLAYER / SPECIFIC GAME =======================
  output$player_game_cards <- renderUI({
    me <- player_me(); req(input$game)
    r  <- me %>% filter(GameId == input$game)
    validate(need(nrow(r) == 1, "This player was not rated in that game."))
    g  <- game_row()
    tagList(
      p(strong(g$label[1])),
      stat_card("Game rating", sprintf("%.2f", r$rating), "6 = baseline"),
      stat_card("Minutes", sprintf("%.0f", r$minutes)),
      stat_card("Plus/minus", sprintf("%+.0f", r$plus_minus)),
      stat_card("Box score", sprintf("%d pts, %d reb, %d ast", r$pts, r$oreb + r$dreb, r$ast),
                sprintf("%d stl, %d blk, %d tov", r$stl, r$blk, r$tov)))
  })

  output$player_game_progress <- renderPlotly({
    b <- bundle(); me <- player_me(); req(input$game)
    r <- me %>% filter(GameId == input$game)
    validate(need(nrow(r) == 1, "This player was not rated in that game."))
    res <- get_game_res(b, input$game)
    g   <- game_row()
    plot_game_progress(res, sel_id(), k = K, pm_weight = PM_WEIGHT,
                       matchup = paste(r$team, "vs", coalesce(r$opponent, "?")))
  })
}

shinyApp(ui, server)
