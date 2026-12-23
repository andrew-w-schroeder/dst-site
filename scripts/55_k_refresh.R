# ==============================================================================
# 55_k_refresh.R — daily re-score of this week's kicker projections with the latest Vegas lines AND
# weather forecasts. Runs on GitHub Actions right after 45_dst_refresh.R (same job), or locally.
#
# No data downloads (besides the forecast) and no refitting: reads the weekly scoring bundle written by
# 50_k_model.R (output/k/bundle_<season>_wk<ww>.rds: the fitted blend as coefficients).
#   1. Lines: reuses data/lines/line_history.csv that 45_dst_refresh.R just updated (no extra Odds API
#      credits). Per game: newest consensus line pulled before kickoff; unpriced games keep the weekly line.
#   2. Weather: Open-Meteo hourly forecast (free, no key) at kickoff +2 h for outdoor / retractable venues,
#      appended to data/lines/weather_history.csv. Per game: newest forecast pulled before kickoff, so started
#      games are frozen. Fetch failure → last stored forecast, else the weekly-run value.
#   2b. Who kicks: a released / ruled-out kicker is swapped for the team's current K1 (starters.R + the bundle's kicker pool).
#   3. Re-score (projection, components, ranges, boom/bust, P(top N), bootstrap CI) for ESPN + decimal; keeps
#      the weekly-run values as the "since Tuesday" baseline.
#   4. Writes re-scored report parts to work/, runs 54_k_report.R there, copies the page to site/k/index.html
#      (+ site/k/archive/). The D/ST page (site/index.html) is not touched.
# Usage: Rscript scripts/55_k_refresh.R          (REFRESH_NOW=2026-09-27T16:00:00Z for testing;
#        NO_WEATHER=1 skips the forecast fetch)
# ==============================================================================

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr); library(tibble) })
PROJ_DIR <- Sys.getenv("FF_PROJ_DIR", getwd())
K_DIR    <- file.path(PROJ_DIR, "output/k")
LINE_CSV <- file.path(PROJ_DIR, "data/lines/line_history.csv")
WX_CSV   <- file.path(PROJ_DIR, "data/lines/weather_history.csv")
SITE_DIR <- file.path(PROJ_DIR, "site")
WORK_DIR <- file.path(PROJ_DIR, "work")
SITE_BASE <- Sys.getenv("SITE_BASE", "/dst-site/")        # GitHub Pages project path (for the D/ST ↔ kicker links)
source(file.path(PROJ_DIR, "scripts/k_blend_utils.R"))
source(file.path(PROJ_DIR, "scripts/site_utils.R"))
PH_CSV <- file.path(PROJ_DIR, "data/lines/proj_history.csv")
utc <- function(x) as.POSIXct(sub("Z$", "", x), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
NOW <- if (nzchar(Sys.getenv("REFRESH_NOW"))) utc(Sys.getenv("REFRESH_NOW")) else as.POSIXct(format(Sys.time(), tz = "UTC"), tz = "UTC")

## ---- 1. Newest bundle ----
bf <- list.files(K_DIR, pattern = "^bundle_\\d{4}_wk\\d{2}\\.rds$")
if (!length(bf)) {                                  # no kicker model published yet: placeholder page instead of a 404
  dir.create(file.path(SITE_DIR, "k"), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file.path(SITE_DIR, "k", "index.html")))
    writeLines(c('<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Kicker projections</title>',
                 '<style>body{font-family:system-ui,sans-serif;max-width:700px;margin:2rem auto;padding:0 16px}</style></head><body>',
                 '<h1>Kicker projections</h1><p>Not published yet: run 50_k_model.R and 46_dst_publish.R (or 43_dst_run_all.R).</p>',
                 sprintf('<p><a href="%s">D/ST projections</a></p></body></html>', SITE_BASE)), file.path(SITE_DIR, "k", "index.html"))
  message("no kicker bundle under ", K_DIR, ": placeholder page only"); quit(save = "no")
}
key <- max(sub("bundle_(\\d{4})_wk(\\d{2}).*", "\\1\\2", bf)); SEASON <- as.integer(substr(key, 1, 4)); WEEK <- as.integer(substr(key, 5, 6))
B <- readRDS(file.path(K_DIR, sprintf("bundle_%d_wk%02d.rds", SEASON, WEEK)))
parts_file <- file.path(K_DIR, sprintf("report_parts_%d_wk%02d.rds", SEASON, WEEK))
if (!file.exists(parts_file)) stop("no kicker report parts for ", key)
P <- readRDS(parts_file)
message(sprintf("kickers: refreshing %d week %d", SEASON, WEEK))
games <- B$te %>% filter(home == 1 | !duplicated(game_id)) %>% distinct(game_id, .keep_all = TRUE) %>%
  transmute(game_id, home_team = ifelse(home == 1, team, opp), away_team = ifelse(home == 1, opp, team), gameday, gametime, stadium_id, indoor,
            ko_sched = as.POSIXct(paste(gameday, gametime), tz = "America/New_York"))

## ---- 2. Lines (from the D/ST refresh's history; no extra API calls) ----
hist <- if (file.exists(LINE_CSV)) read.csv(LINE_CSV, stringsAsFactors = FALSE) %>% as_tibble() else tibble()
if (nrow(hist)) {
  # nflverse schedule home/away can be "neutral" for international games: match either orientation
  pre <- hist %>% mutate(t = utc(pulled_at), ko = utc(commence_time)) %>% filter(t < ko)
  m1 <- pre %>% inner_join(games %>% select(game_id, home = home_team, away = away_team, gameday), by = c("home", "away")) %>% mutate(flip = FALSE)
  m2 <- pre %>% inner_join(games %>% select(game_id, home = away_team, away = home_team, gameday), by = c("home", "away")) %>% mutate(flip = TRUE)
  latest <- bind_rows(m1, m2) %>% filter(abs(as.numeric(difftime(ko, as.POSIXct(gameday, tz = "UTC"), units = "days"))) <= 2) %>%
    group_by(game_id) %>% slice_max(t, n = 1, with_ties = FALSE) %>% ungroup() %>%
    transmute(game_id, ko, n_books, home_spread = ifelse(flip, -home_spread, home_spread), total)
} else latest <- tibble(game_id = character(), ko = as.POSIXct(character()), n_books = integer(), home_spread = numeric(), total = numeric())
lines <- games %>% left_join(latest, by = "game_id") %>% mutate(ko = coalesce(ko, ko_sched), locked = NOW >= ko, src = ifelse(is.na(home_spread), "weekly run", "sportsbooks"))
message(sprintf("kickers: lines %d games · %d from sportsbooks · %d started", nrow(lines), sum(lines$src == "sportsbooks"), sum(lines$locked)))

## ---- 3. Weather forecasts (site_utils.R; the D/ST refresh usually fetched them minutes ago → reused) ----
wk_games <- tryCatch(week_games(SEASON, WEEK), error = function(e) NULL)
wx_hist <- tryCatch(wx_update(WX_CSV, wk_games, NOW), error = function(e) { message("kickers: weather ", conditionMessage(e)); read_wx_hist(WX_CSV) })
wx_all <- wx_latest(wx_hist) %>% filter(game_id %in% games$game_id)
wx_use <- wx_all %>% select(game_id, temp_new = temp, wind_new = wind)

## ---- 3b. Who kicks (Andrew 2026-10-14) ----
# A kicker who has been released (on neither Sleeper's nor Ourlads' list for his team) or ruled out (Out / IR) is replaced by the
# team's current K1 (starters.R kicker_swaps()), and that team is re-scored with the new kicker's own career features from the
# bundle's kicker pool (league priors for a kicker with no NFL kicks), in his team's environment. Started games are not touched.
source(file.path(PROJ_DIR, "scripts/starters.R"))
te_k <- B$te; k_swapped <- NULL
tryCatch({
  started_t <- c(lines$home_team[lines$locked], lines$away_team[lines$locked])
  sw <- tryCatch({
    S_k <- starter_sources(SEASON, WEEK, sort(unique(P$pred$team)), cache = file.path(WORK_DIR, "starter_sources.rds"), now = NOW,
                           snap_dir = file.path(PROJ_DIR, "data/lines/sources"))
    kicker_swaps(S_k, P$pred %>% filter(!team %in% started_t) %>%
                   transmute(team, kicker_id = if ("kicker_id" %in% names(P$pred)) kicker_id else NA_character_, kicker)) },
    error = function(e) { message("kickers: roster check failed — ", conditionMessage(e), " (override file still applies)")
      tibble(team = character(), old_kicker = character(), old_id = character(), kicker = character(), kicker_id = character(), reason = character(), src = character()) })
  ## projections check (Andrew 2026-12-02: "use highest projected team kicker on ESPN, etc as a backup"): a team's kicker is swapped
  ## when at least two of ESPN, Sleeper and FantasyPros ECR name the same other kicker as that team's (top-projected) kicker, e.g.
  ## a healthy kicker benched (KC Butker -> Tucker, wk 13) whom no depth chart or injury list shows. Depth / injury swaps above keep
  ## priority; the override file below wins over both.
  tryCatch({
    src_ext <- file.path(PROJ_DIR, "scripts/ext_utils.R"); if (!exists("ext_top_k") && file.exists(src_ext)) source(src_ext)
    tk <- if (nzchar(Sys.getenv("K_PROJ_CHECK_MOCK"))) readRDS(Sys.getenv("K_PROJ_CHECK_MOCK")) else ext_top_k(SEASON, WEEK)
    ek <- tryCatch(ecr_now(file.path(PROJ_DIR, "data/lines/ecr_history.csv"), SEASON, WEEK,
                           bind_rows(lines %>% transmute(team = home_team, ko), lines %>% transmute(team = away_team, ko)), "K"), error = function(e) NULL)
    if (!is.null(ek) && nrow(ek)) tk <- bind_rows(tk, ek %>% transmute(source = "ECR", team, name, pts = NA_real_))
    if (!is.null(tk) && nrow(tk)) {
      cur_k <- P$pred %>% filter(!team %in% started_t, !team %in% sw$team) %>% select(team, kicker, any_of("kicker_id"))
      pv <- tk %>% filter(team %in% cur_k$team, !is.na(name)) %>% mutate(nk = st_norm(name)) %>% left_join(cur_k %>% transmute(team, ck = st_norm(kicker)), by = "team") %>%
        filter(nk != ck) %>% group_by(team, nk) %>% summarise(name = st_title(name[1]), n = n_distinct(source), srcs = paste(sort(unique(source)), collapse = " + "), .groups = "drop") %>%
        filter(n >= 2) %>% group_by(team) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup()
      if (nrow(pv)) { cc <- cur_k[match(pv$team, cur_k$team), ]
        sw <- bind_rows(sw, tibble(team = pv$team, old_kicker = cc$kicker, old_id = if ("kicker_id" %in% names(cc)) cc$kicker_id else NA_character_,
                                   kicker = pv$name, kicker_id = NA_character_, src = "projections",
                                   reason = paste0("projections: ", pv$srcs, " list ", pv$name))) }
    } }, error = function(e) message("kickers: projections check failed — ", conditionMessage(e)))
  ## manual override (Andrew 2026-12-02: KC benched a healthy Butker for Justin Tucker; no depth chart showed it):
  ## data/lines/k_override.csv (season, week, team, k_name, note), edited on GitHub like qb_override.csv; wins over the automatic check
  KO_CSV <- file.path(PROJ_DIR, "data/lines/k_override.csv")
  ko <- if (file.exists(KO_CSV)) utils::read.csv(KO_CSV, stringsAsFactors = FALSE, colClasses = "character") else NULL
  if (!is.null(ko) && nrow(ko)) {
    ko <- ko[trimws(ko$season) == as.character(SEASON) & trimws(ko$week) == as.character(WEEK) & trimws(ko$team) %in% setdiff(P$pred$team, started_t) &
             nzchar(trimws(ko$k_name)), , drop = FALSE]
    if (nrow(ko)) { ko$team <- trimws(ko$team); cur <- P$pred[match(ko$team, P$pred$team), ]
      keep <- st_norm(ko$k_name) != st_norm(cur$kicker); ko <- ko[keep, , drop = FALSE]; cur <- cur[keep, , drop = FALSE]
      if (nrow(ko)) sw <- bind_rows(sw %>% filter(!team %in% ko$team),
        tibble(team = ko$team, old_kicker = cur$kicker, old_id = if ("kicker_id" %in% names(cur)) cur$kicker_id else NA_character_,
               kicker = trimws(ko$k_name), kicker_id = NA_character_, src = "override",
               reason = paste0("override file", ifelse(nzchar(trimws(ko$note %||% "")), paste0(" (", trimws(ko$note), ")"), "")))) } }
  if (nrow(sw) && is.null(B$k_pool)) {
    message("kickers: ", paste(sprintf("%s %s → %s", sw$team, sw$old_kicker, sw$kicker), collapse = ", "),
            " — this bundle has no kicker pool (rerun 50_k_model.R); projections kept")
  } else if (nrow(sw)) {
    j <- vapply(seq_len(nrow(sw)), function(r) k_pool_find(B$k_pool, sw$kicker[r], sw$kicker_id[r], st_norm), 1L)
    te_k <- k_pool_swap(te_k, B$k_pool, sw$team, j)
    pid <- B$k_pool$feat$kicker_id[j]; i <- match(sw$team, P$pred$team)
    P$pred$kicker[i] <- sw$kicker
    if ("kicker_id" %in% names(P$pred)) P$pred$kicker_id[i] <- ifelse(pid == "ROOKIE", sw$kicker_id, pid)
    D <- B$k_pool$disp; jd <- match(pid, D$kicker_id)
    for (v in intersect(setdiff(names(D), "kicker_id"), names(P$pred))) P$pred[[v]][i] <- D[[v]][jd]
    if (all(c("k_fgoe_ver", "k_fgoe_disp") %in% names(P$pred))) {
      fv <- sub("^kicker_", "k_", P$pred$k_fgoe_ver[i])
      P$pred$k_fgoe_disp[i] <- vapply(seq_along(i), function(r) if (fv[r] %in% names(D)) D[[fv[r]]][jd[r]] else NA_real_, 0)
    }
    for (v in intersect(c("injury", "practice"), names(P$pred))) P$pred[[v]][i] <- NA      # the weekly run's report rows were for the old kicker
    k_swapped <- sw %>% mutate(pool = ifelse(pid == "ROOKIE", "league priors (no NFL kicks)", "own career"))
    message("kickers: auto-swap · ", paste(sprintf("%s %s → %s (%s; %s)", sw$team, sw$old_kicker, sw$kicker, sw$reason, k_swapped$pool), collapse = " · "))
  }
}, error = function(e) message("kickers: roster check failed — ", conditionMessage(e)))

## ---- 4. Re-score ----
l2 <- bind_rows(lines %>% transmute(game_id, team = home_team, sp = home_spread, tot = total),
                lines %>% transmute(game_id, team = away_team, sp = -home_spread, tot = total))
te_now <- te_k %>% left_join(l2, by = c("game_id", "team")) %>% left_join(wx_use, by = "game_id") %>%
  mutate(spread = coalesce(sp, spread), total_line = coalesce(tot, total_line),
         wind_known = ifelse(indoor == 0 & !is.na(wind_new), 1L, wind_known),
         temp = coalesce(temp_new, temp), wind = coalesce(wind_new, wind)) %>%
  select(-sp, -tot, -temp_new, -wind_new) %>% derive_vegas() %>% derive_env()
base <- score_bundle(B, B$te); now <- score_bundle(B, te_now)
# what drives each kicker's projection vs an average kicker this week (Vegas + league-level terms excluded)
grp <- k_groups(setdiff(names(te_now), c("game_id", "team", "opp", "gameday", "gametime", "stadium_id", "k_long_share_raw", "wind", "wind_known")))
for (sy in names(B$SCORING)) now[[paste0("why_", sy)]] <- drivers(te_now, function(t) blend_score(B, t, sy), grp)$text
dyn <- setdiff(names(now), c("game_id", "team"))
base_cols <- base %>% select(team, starts_with("proj_")) %>% rename_with(~ sub("^proj_", "proj_base_", .x), starts_with("proj_"))
info <- bind_rows(lines %>% transmute(team = home_team, ko, locked, src), lines %>% transmute(team = away_team, ko, locked, src))
P$pred <- P$pred %>% select(-any_of(c(dyn, "spread", "total_line", "implied_own", "implied_opp", "wind", "temp", "wind_known", "ko", "locked", "src",
                                      names(base_cols)[-1], "implied_own_base", "wx_gust", "wx_precip_prob", "wx_precip_in", "wx_precip_max", "wx_obs", "wx_obs_at"))) %>%
  left_join(now %>% select(-game_id), by = "team") %>%
  left_join(te_now %>% select(team, spread, total_line, implied_own, implied_opp, wind, temp, wind_known), by = "team") %>%
  left_join(base_cols, by = "team") %>% left_join(B$te %>% transmute(team, implied_own_base = (total_line + spread) / 2), by = "team") %>%
  left_join(info, by = "team") %>%
  left_join(wx_all %>% select(game_id, wx_gust = gust, wx_precip_prob = precip_prob, wx_precip_in = precip_in, wx_precip_max = precip_max, wx_obs = obs_wx, wx_obs_at = obs_at), by = "game_id")
# kicker injury status (starters.R; the sources were fetched by the D/ST refresh minutes ago and are reused).
# Display only: an Out kicker is flagged with the likely replacement; the projection keeps the listed kicker.
source(file.path(PROJ_DIR, "scripts/starters.R"))
ks <- tryCatch({
  S <- starter_sources(SEASON, WEEK, sort(unique(P$pred$team)), cache = file.path(WORK_DIR, "starter_sources.rds"), now = NOW,
                       snap_dir = file.path(PROJ_DIR, "data/lines/sources"))
  k <- kicker_status(S, P$pred %>% transmute(team, kicker_id = if ("kicker_id" %in% names(P$pred)) kicker_id else NA_character_, kicker))
  started <- P$pred$team[P$pred$locked %in% TRUE]
  log_starters(file.path(PROJ_DIR, "data/lines/starter_history.csv"), NOW, SEASON, WEEK,
               k %>% filter(!team %in% started) %>% left_join(P$pred %>% select(team, kicker, any_of("kicker_id")), by = "team") %>%
                 transmute(team, pos = "K", player = kicker, player_id = if ("kicker_id" %in% names(.)) kicker_id else "", status = coalesce(k_status, ""),
                           rule = if (is.null(k_swapped)) "weekly run (status check only)" else
                             ifelse(team %in% k_swapped$team, paste("auto-swap:", k_swapped$reason[match(team, k_swapped$team)]), "weekly run (status check only)"),
                           note = ifelse(team %in% k_swapped$team, paste("replaces", k_swapped$old_kicker[match(team, k_swapped$team)]),
                                         ifelse(is.na(k_alt), "", paste("replacement:", k_alt)))))
  message(sprintf("kickers: status checked (%s) · flagged: %s", paste(S$ok, collapse = ", "),
                  if (any(!is.na(k$k_status))) paste(sprintf("%s %s", k$team, k$k_status)[!is.na(k$k_status)], collapse = ", ") else "none"))
  k }, error = function(e) { message("kickers: status check failed — ", conditionMessage(e)); NULL })
if (!is.null(ks)) P$pred <- P$pred %>% select(-any_of(c("k_status", "k_out", "k_status_detail", "k_alt"))) %>% left_join(ks, by = "team")
# projection history → dotted trend line (weekly run + one point per refresh)
ph <- ph_update(PH_CSV, "k", SEASON, WEEK, fit_time = B$created,
                base = bind_rows(map(names(B$SCORING), ~ tibble(system = .x, team = P$pred$team, proj = P$pred[[paste0("proj_base_", .x)]], implied = P$pred$implied_own_base))),
                cur  = bind_rows(map(names(B$SCORING), ~ tibble(system = .x, team = P$pred$team, proj = P$pred[[paste0("proj_", .x)]], implied = P$pred$implied_own))), now = NOW)
# Δ columns: always vs the week's FIRST weekly run (normally Tuesday); a mid-week model rerun does not reset them
fb <- ph_base(ph)
for (sy in names(B$SCORING)) {
  f <- fb$tbl[fb$tbl$system == sy, ]; i <- match(P$pred$team, f$team)
  P$pred[[paste0("proj_base_", sy)]] <- coalesce(f$proj_first[i], P$pred[[paste0("proj_base_", sy)]])
  if (sy == names(B$SCORING)[1]) P$pred$implied_own_base <- coalesce(f$implied_first[i], P$pred$implied_own_base)
  P$pred[[paste0("trend_svg_", sy)]] <- map_chr(P$pred$team, ~ sparkline(trend_points(ph[ph$system == sy & ph$team == .x, ])))
}
# Vegas-only projection re-scored with the refreshed lines (coefficients from the weekly bundle)
if (!is.null(B$vegas)) for (sy in names(B$SCORING)) P$pred[[paste0("vegas_proj_", sy)]] <- vegas_proj(B$vegas[[sy]], te_now)[match(P$pred$team, te_now$team)]
# this week's latest Sleeper / ESPN kicker rank per team (snapshot taken by the D/ST refresh; frozen at kickoff)
ext_f <- file.path(PROJ_DIR, "data/lines/ext_rank_history.csv")
if (file.exists(ext_f) && file.exists(file.path(PROJ_DIR, "scripts/ext_utils.R"))) tryCatch({
  source(file.path(PROJ_DIR, "scripts/ext_utils.R"))
  kt <- bind_rows(lines %>% transmute(team = home_team, ko), lines %>% transmute(team = away_team, ko)) %>% mutate(season = as.integer(SEASON), week = as.integer(WEEK))
  en <- ext_latest(read_ext_hist(ext_f) %>% filter(season == SEASON, week == WEEK), kt) %>% filter(pos == "K") %>% select(team, source, rank, pts)
  for (src in c("ESPN", "Sleeper")) { e <- en[en$source == src, ]; i <- match(P$pred$team, e$team)
    P$pred[[paste0(tolower(src), "_rank")]] <- e$rank[i]; P$pred[[paste0(tolower(src), "_pts")]] <- e$pts[i] }
}, error = function(e) message("kickers: Sleeper / ESPN ranks — ", conditionMessage(e)))
# FantasyPros kicker ECR (snapshot taken by the D/ST refresh, data/lines/ecr_history.csv; frozen at kickoff)
tryCatch({ if (!exists("ecr_now")) source(file.path(PROJ_DIR, "scripts/ext_utils.R"))
  kt <- bind_rows(lines %>% transmute(team = home_team, ko), lines %>% transmute(team = away_team, ko))
  ek <- ecr_now(file.path(PROJ_DIR, "data/lines/ecr_history.csv"), SEASON, WEEK, kt, "K")
  if (!is.null(ek) && nrow(ek)) { i <- match(P$pred$team, ek$team)
    P$pred$ecr_rank <- ek$rank[i]; P$pred$ecr_avg <- ek$ecr_avg[i]; P$pred$ecr_sd <- ek$ecr_sd[i]; P$pred$ecr_name <- ek$name[i] }
}, error = function(e) message("kickers: ECR — ", conditionMessage(e)))
P$refresh <- list(time = NOW, n_priced = sum(lines$src == "sportsbooks"), n_locked = sum(lines$locked), n_games = nrow(lines),
                  books = if (any(!is.na(lines$n_books))) median(lines$n_books, na.rm = TRUE) else NA,
                  weather = if (nrow(wx_use)) sprintf("Open-Meteo forecasts for %d outdoor games", nrow(wx_use)) else "weekly-run values",
                  model_fit = B$created, base_time = if (is.na(fb$time)) B$created else fb$time)
P$nav <- site_nav("k", SITE_BASE)
mv <- P$pred[which.max(abs(P$pred$proj_espn - P$pred$proj_base_espn)), ]
message(sprintf("kickers: re-scored · biggest ESPN move %s %+.2f", mv$team, mv$proj_espn - mv$proj_base_espn))

## ---- 5. Report + site ----
dir.create(file.path(WORK_DIR, "output/k"), recursive = TRUE, showWarnings = FALSE)
saveRDS(P, file.path(WORK_DIR, "output/k", basename(parts_file)))
Sys.setenv(FF_PROJ_DIR = WORK_DIR, TRACK_DIR = file.path(PROJ_DIR, "output/track"))       # track record = the published file
st <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(PROJ_DIR, "scripts/54_k_report.R")), SEASON, WEEK))
Sys.setenv(FF_PROJ_DIR = PROJ_DIR)
if (!identical(as.integer(st), 0L)) stop("54_k_report.R failed")
html <- file.path(WORK_DIR, "output/k", sprintf("k_proj_%d_wk%02d.html", SEASON, WEEK))
dir.create(file.path(SITE_DIR, "k", "archive"), recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(html, file.path(SITE_DIR, "k", c("index.html", file.path("archive", basename(html)))), overwrite = TRUE))
arch <- sort(list.files(file.path(SITE_DIR, "k", "archive"), pattern = "^k_proj.*\\.html$"), decreasing = TRUE)
writeLines(c('<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Kicker archive</title>',
             '<style>body{font-family:system-ui,sans-serif;max-width:700px;margin:2rem auto;padding:0 16px}</style></head><body><h1>Kickers: past weeks</h1><ul>',
             sprintf('<li><a href="%s">%s</a></li>', arch, sub("k_proj_(\\d{4})_wk(\\d{2})\\.html", "\\1 week \\2", arch)),
             sprintf('</ul><p><a href="%sk/">Current week</a> · <a href="%s">D/ST projections</a></p></body></html>', SITE_BASE, SITE_BASE)),
           file.path(SITE_DIR, "k", "archive", "index.html"))
message("kickers: site updated: ", file.path(SITE_DIR, "k", "index.html"))
