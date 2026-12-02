# ==============================================================================
# ext_utils.R — Sleeper and ESPN weekly D/ST + kicker projections → ESPN-standard RANKS, for the track record
# (62_track_record.R) and the snapshots the daily refresh (45_dst_refresh.R) takes before each kickoff.
#
#   Sleeper : api.sleeper.com/projections/nfl/<season>/<week> (public; Rotowire's numbers). Projected stats are
#             re-scored into ESPN standard (D/ST: points / yards-allowed tiers applied to the projected mean, as
#             Sleeper does; kickers: FG by distance, misses, PATs — exact).
#   ESPN    : lm-api-reads.fantasy.espn.com kona_player_info, ESPN standard league defaults: ESPN's own projected
#             points for D/ST; kickers re-scored from the projected stats (falls back to ESPN's points).
# Stored per snapshot (data/lines/ext_rank_history.csv in the public site repo): each source's weekly rank and its
# ESPN-standard projected points (needed for RMSE and projection correlation; Andrew, 2026-09-25). Base R + dplyr / tibble / purrr + jsonlite / curl (runs on the GitHub runner).
# ==============================================================================

EXT_COLS <- c("pulled_at", "season", "week", "source", "pos", "team", "rank", "pts")   # pts (ESPN-standard projection) added 2026-09-25
ext_norm_team <- function(x) dplyr::recode(x, OAK = "LV", SD = "LAC", STL = "LA", LAR = "LA", JAC = "JAX", WSH = "WAS", ARZ = "ARI")
ext_get <- function(url, headers = NULL, tries = 2) {
  for (k in seq_len(tries)) {
    h <- curl::new_handle(timeout = 45, useragent = "Mozilla/5.0 (personal projections track record)")
    if (length(headers)) curl::handle_setheaders(h, .list = headers)
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) { message("  ", sub("\\?.*", "", url), ": ", conditionMessage(e)); NULL })
    if (!is.null(r) && r$status_code == 200) { txt <- rawToChar(r$content); Encoding(txt) <- "UTF-8"; return(txt) }
    if (!is.null(r)) message(sprintf("  %s: HTTP %d %s", sub("\\?.*", "", url), r$status_code, substr(rawToChar(r$content), 1, 200)))
    if (!is.null(r) && r$status_code >= 400 && r$status_code < 500) return(NULL)
    Sys.sleep(2 * k)
  }
  NULL
}
.num <- function(x) if (is.null(x) || !length(x)) NA_real_ else suppressWarnings(as.numeric(x[[1]]))
.chr <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])
.z0  <- function(x) dplyr::coalesce(x, 0)
ESPN_DST_RULE <- list(sack = 1, int = 2, fr = 2, safety = 2, blk = 2, td = 6, pa_b = c(-Inf, 0, 6, 13, 17, 27, 34, 45, Inf), pa_p = c(5, 4, 3, 1, 0, -1, -3, -5),
                      ya_b = c(-Inf, 99, 199, 299, 349, 399, 449, 499, 549, Inf), ya_p = c(5, 3, 2, 0, -1, -3, -5, -6, -7))
.tier <- function(x, b, p) ifelse(is.na(x), 0, p[cut(x, b, labels = FALSE)])

# Sleeper → one row per player: pos (K / DEF), team, ESPN-standard projected points
ext_sleeper <- function(season, week) {
  st_names <- c("gp", "fga", "fgm", "fgm_0_19", "fgm_20_29", "fgm_30_39", "fgm_40_49", "fgm_50p", "xpm",
                "sack", "int", "fum_rec", "def_td", "safe", "blk_kick", "def_st_td", "st_td", "pr_td", "kr_td", "pts_allow", "yds_allow")
  purrr::map_dfr(c("K", "DEF"), function(pos) {
    txt <- ext_get(sprintf("https://api.sleeper.com/projections/nfl/%d/%d?season_type=regular&position[]=%s", season, week, pos))
    if (is.null(txt)) return(NULL)
    js <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
    x <- purrr::map_dfr(js, function(e) { st <- e$stats; if (is.null(st) || is.null(e$team)) return(NULL)
      nm <- if (!is.null(e$player)) trimws(paste(.chr(e$player$first_name), .chr(e$player$last_name))) else NA_character_
      tibble::as_tibble(c(list(pos = pos, team = .chr(e$team), name = nm), stats::setNames(lapply(st_names, function(s) .num(st[[s]])), st_names))) })
    if (!nrow(x)) return(NULL)
    x <- x[dplyr::coalesce(x$gp, 1) > 0, ]
    if (pos == "K") {
      b3 <- .z0(x$fgm_0_19) + .z0(x$fgm_20_29) + .z0(x$fgm_30_39); b3 <- b3 + pmax(.z0(x$fgm) - b3 - .z0(x$fgm_40_49) - .z0(x$fgm_50p), 0)
      x$pts <- 3 * b3 + 4 * .z0(x$fgm_40_49) + 5 * .z0(x$fgm_50p) - pmax(.z0(x$fga) - .z0(x$fgm), 0) + .z0(x$xpm)
    } else { r <- ESPN_DST_RULE
      x$pts <- r$sack * .z0(x$sack) + r$int * .z0(x$int) + r$fr * .z0(x$fum_rec) + r$safety * .z0(x$safe) + r$blk * .z0(x$blk_kick) +
        r$td * (.z0(x$def_td) + .z0(x$def_st_td) + .z0(x$st_td) + .z0(x$pr_td) + .z0(x$kr_td)) + .tier(x$pts_allow, r$pa_b, r$pa_p) + .tier(x$yds_allow, r$ya_b, r$ya_p) }
    tibble::tibble(source = "Sleeper", pos = pos, team = ext_norm_team(x$team), pts = x$pts, name = x$name)
  })
}
ESPN_TEAM_ID <- c(`1` = "ATL", `2` = "BUF", `3` = "CHI", `4` = "CIN", `5` = "CLE", `6` = "DAL", `7` = "DEN", `8` = "DET", `9` = "GB", `10` = "TEN",
                  `11` = "IND", `12` = "KC", `13` = "LV", `14` = "LA", `15` = "MIA", `16` = "MIN", `17` = "NE", `18` = "NO", `19` = "NYG", `20` = "NYJ",
                  `21` = "PHI", `22` = "ARI", `23` = "PIT", `24` = "LAC", `25` = "SF", `26` = "SEA", `27` = "TB", `28` = "WAS", `29` = "CAR", `30` = "JAX",
                  `33` = "BAL", `34` = "HOU")
# ESPN → one row per player: pos, team, ESPN-standard projected points (stat ids: 74/77/80 FG made 50+/40–49/<40, 201 = 60+, 85 missed, 86 PAT)
ext_espn <- function(season, week) {
  # Same request as the 2025 pull that worked (60_ext_proj_pull.R): first ask for this week's projection split
  # explicitly (needed for past weeks), then the plain request. I(1L) keeps the split filter a JSON array.
  flt <- list(filterSlotIds = list(value = c(16L, 17L)), filterStatsForSourceIds = list(value = c(0L, 1L)),
              filterStatsForSplitTypeIds = list(value = I(1L)), limit = 400L, sortPercOwned = list(sortPriority = 1L, sortAsc = FALSE))
  url <- sprintf("https://lm-api-reads.fantasy.espn.com/apis/v3/games/ffl/seasons/%d/segments/0/leaguedefaults/3?scoringPeriodId=%d&view=kona_player_info", season, week)
  for (variant in 1:2) {
    f <- if (variant == 1) c(flt, list(filterStatsForTopScoringPeriodIds = list(value = 25L,
                                         additionalValue = list(sprintf("11%d%d", season, week), sprintf("01%d%d", season, week))))) else flt
    hdr <- c(`X-Fantasy-Filter` = as.character(jsonlite::toJSON(list(players = f), auto_unbox = TRUE)), Accept = "application/json")
    txt <- ext_get(url, hdr); if (is.null(txt)) next
    js <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL); if (is.null(js)) next
    x <- purrr::map_dfr(js$players, function(pe) {
      p <- if (!is.null(pe$player)) pe$player else pe; slot <- .num(p$defaultPositionId)
      pos <- if (identical(slot, 16)) "DEF" else if (identical(slot, 5)) "K" else return(NULL)
      for (s in p$stats) if (identical(.num(s$seasonId), as.numeric(season)) && identical(.num(s$scoringPeriodId), as.numeric(week)) &&
                             identical(.num(s$statSourceId), 1) && identical(.num(s$statSplitTypeId), 1)) {
        tm <- unname(ESPN_TEAM_ID[as.character(.num(s$proTeamId))]); if (is.na(tm)) tm <- unname(ESPN_TEAM_ID[as.character(.num(p$proTeamId))])
        g <- function(k) .num(s$stats[[k]])
        pts <- if (pos == "K" && !all(is.na(c(g("80"), g("77"), g("74"))))) 3 * .z0(g("80")) + 4 * .z0(g("77")) + 5 * (.z0(g("74")) - .z0(g("201"))) +
          6 * .z0(g("201")) - .z0(g("85")) + .z0(g("86")) else .num(s$appliedTotal)
        return(tibble::tibble(source = "ESPN", pos = pos, team = tm, pts = pts, name = .chr(p$fullName)))
      }
      NULL
    })
    if (nrow(x)) return(x)
    message(sprintf("  ESPN week %d (request %d): %d players returned but no week-%d projections in them", week, variant, length(js$players), week))
  }
  NULL
}
# Each source's top-projected kicker per team, with his name (Andrew 2026-12-02: ESPN had Butker at 0 and projected Justin Tucker
# for KC while every depth chart still listed Butker). Used by 55_k_refresh.R as a backup check of who kicks.
ext_top_k <- function(season, week) {
  x <- dplyr::bind_rows(tryCatch(ext_sleeper(season, week), error = function(e) NULL), tryCatch(ext_espn(season, week), error = function(e) NULL))
  if (!NROW(x)) return(NULL)
  x <- x[x$pos == "K" & !is.na(x$team) & !is.na(x$pts) & x$pts > 0 & !is.na(x$name), ]
  dplyr::ungroup(dplyr::slice_max(dplyr::group_by(x, source, team), pts, n = 1, with_ties = FALSE))[c("source", "team", "name", "pts")]
}
# both sources → rank + ESPN-standard projected points per source × position (a team's top-projected kicker = that source's kicker; 1 = best)
ext_ranks <- function(season, week, sources = c("Sleeper", "ESPN")) {
  x <- dplyr::bind_rows(if ("Sleeper" %in% sources) tryCatch(ext_sleeper(season, week), error = function(e) NULL),
                        if ("ESPN" %in% sources) tryCatch(ext_espn(season, week), error = function(e) NULL))
  if (!nrow(x)) return(NULL)
  x <- x[!is.na(x$team) & !is.na(x$pts), ]
  x <- dplyr::ungroup(dplyr::slice_max(dplyr::group_by(x, source, pos, team), pts, n = 1, with_ties = FALSE))
  x <- dplyr::mutate(dplyr::group_by(x, source, pos), rank = rank(-pts, ties.method = "first"))
  dplyr::ungroup(x)[c("source", "pos", "team", "rank", "pts")]
}
read_ext_hist <- function(file) {
  if (!file.exists(file)) return(tibble::tibble(pulled_at = character(), season = integer(), week = integer(), source = character(),
                                                pos = character(), team = character(), rank = integer(), pts = numeric()))
  h <- tibble::as_tibble(utils::read.csv(file, stringsAsFactors = FALSE, colClasses = c(pulled_at = "character", source = "character", pos = "character", team = "character")))
  if (!"pts" %in% names(h)) h$pts <- NA_real_                    # rows from before 2026-09-25 stored the rank only
  h
}
# snapshot this week's ranks + projected points for ALL teams (ranks stay comparable across teams). Scoring and display
# use the last pull before each kickoff (ext_latest); games already started keep that pre-kickoff pull.
ext_snapshot <- function(file, season, week, now, ko) {
  r <- ext_ranks(season, week); if (is.null(r) || !nrow(r)) { message("Sleeper / ESPN ranks: nothing pulled"); return(invisible(read_ext_hist(file))) }
  h <- dplyr::bind_rows(read_ext_hist(file), dplyr::mutate(r, pulled_at = format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), season = as.integer(season), week = as.integer(week))[EXT_COLS])
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE); utils::write.csv(h, file, row.names = FALSE)
  tb <- table(paste(r$source, r$pos))
  message("Sleeper / ESPN ranks snapshotted: ", paste(names(tb), tb, collapse = ", "))
  invisible(h)
}
# per team: the last snapshot before its kickoff; if none exists (e.g. the site's first pull came after a Thursday game),
# the first pull after kickoff (after_ko = TRUE) — both sites keep a game's pre-game projection once it is played.
ext_latest <- function(h, ko) {
  if (!nrow(h)) return(h)
  h$t <- as.POSIXct(sub("Z$", "", h$pulled_at), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  h <- dplyr::inner_join(h, ko, by = c("season", "week", "team"))
  pre  <- dplyr::ungroup(dplyr::slice_max(dplyr::group_by(h[is.na(h$ko) | h$t < h$ko, ], season, week, source, pos, team), t, n = 1, with_ties = FALSE))
  post <- h[!is.na(h$ko) & h$t >= h$ko, ]
  post <- dplyr::anti_join(post, pre, by = c("season", "week", "source", "pos", "team"))
  post <- dplyr::ungroup(dplyr::slice_min(dplyr::group_by(post, season, week, source, pos, team), t, n = 1, with_ties = FALSE))
  dplyr::bind_rows(dplyr::mutate(pre, after_ko = FALSE), dplyr::mutate(post, after_ko = TRUE))
}

## ---- FantasyPros ECR for D/ST and kickers (Andrew 2026-09-29) ----
# FantasyPros' own weekly pages (dst.php, k.php: the `ecrData` JSON embedded in each), else DynastyProcess's scrape of
# them (files/fp_latest_weekly.csv, about twice a day). Rows whose listed game is not this week's (within 2 days of one
# of `ko`) or whose page week differs are dropped. Snapshots go to data/lines/ecr_history.csv (same columns as the
# Sleeper / ESPN rank history, source = "ECR", plus name / ecr_avg / ecr_sd); pages use each team's last pull before kickoff.
ECR_COLS <- c(EXT_COLS, "name", "ecr_avg", "ecr_sd")
ECR_PAGES <- c(dst = "DEF", k = "K")
.ecr_near <- function(ts, ko) { t <- suppressWarnings(as.numeric(ts))
  if (all(is.na(t))) return(rep(TRUE, length(ts)))
  t <- as.POSIXct(t, origin = "1970-01-01", tz = "UTC")
  vapply(t, function(x) !is.na(x) && any(abs(as.numeric(difftime(ko, x, units = "days"))) <= 2), TRUE) }
ext_ecr_fp <- function(week, ko) {
  purrr::map_dfr(names(ECR_PAGES), function(pg) {
    html <- ext_get(sprintf("https://www.fantasypros.com/nfl/rankings/%s.php", pg), tries = 1)
    if (is.null(html)) return(NULL)
    m <- regmatches(html, regexpr("var ecrData = \\{.*?\\};", html, perl = TRUE))
    js <- if (length(m)) tryCatch(jsonlite::fromJSON(sub(";$", "", sub("^var ecrData = ", "", m)), simplifyVector = TRUE), error = function(e) NULL) else NULL
    if (is.null(js) || !length(js$players)) { message("  ECR (FantasyPros ", pg, " page): no table found"); return(NULL) }
    if (!is.null(js$week) && suppressWarnings(as.integer(js$week)) %in% 1:22 && as.integer(js$week) != week) { message("  ECR (FantasyPros ", pg, " page): still week ", js$week); return(NULL) }
    p <- as.data.frame(js$players, stringsAsFactors = FALSE)
    g <- function(...) { for (k in c(...)) if (k %in% names(p)) return(p[[k]]); rep(NA, nrow(p)) }
    p <- p[.ecr_near(g("player_game_kickoff_ts"), ko), , drop = FALSE]; if (!nrow(p)) return(NULL)
    tibble::tibble(source = "ECR", pos = unname(ECR_PAGES[pg]), team = ext_norm_team(as.character(g("player_team_id", "team"))),
                   rank = suppressWarnings(as.integer(g("rank_ecr", "rank"))), pts = suppressWarnings(as.numeric(g("r2p_pts"))),
                   name = as.character(g("player_name")), ecr_avg = suppressWarnings(as.numeric(g("rank_ave", "ecr"))), ecr_sd = suppressWarnings(as.numeric(g("rank_std", "sd"))))
  })
}
ext_ecr_dp <- function(ko) {
  txt <- ext_get("https://raw.githubusercontent.com/dynastyprocess/data/master/files/fp_latest_weekly.csv", tries = 1)
  if (is.null(txt)) return(NULL)
  x <- tryCatch(utils::read.csv(text = txt, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(x) || !nrow(x)) return(NULL)
  x <- x[x$page %in% names(ECR_PAGES), ]; x <- x[.ecr_near(x$player_game_kickoff_ts, ko), ]
  if (!nrow(x)) return(NULL)
  tibble::tibble(source = "ECR", pos = unname(ECR_PAGES[x$page]), team = ext_norm_team(x$team), rank = as.integer(x$rank),
                 pts = suppressWarnings(as.numeric(x$r2p_pts)), name = x$player_name, ecr_avg = as.numeric(x$ecr), ecr_sd = as.numeric(x$sd))
}
read_ecr_hist <- function(file) {
  if (!file.exists(file)) return(tibble::tibble(pulled_at = character(), season = integer(), week = integer(), source = character(), pos = character(),
                                                team = character(), rank = integer(), pts = numeric(), name = character(), ecr_avg = numeric(), ecr_sd = numeric()))
  tibble::as_tibble(utils::read.csv(file, stringsAsFactors = FALSE, colClasses = c(pulled_at = "character", source = "character", pos = "character", team = "character", name = "character")))
}
# snapshot (ko = this week's kickoffs, POSIXct UTC); nothing written when neither source has this week yet
ecr_snapshot <- function(file, season, week, now, ko) {
  x <- tryCatch(ext_ecr_fp(week, ko), error = function(e) { message("  ECR (FantasyPros): ", conditionMessage(e)); NULL })
  src <- "FantasyPros pages"
  if (is.null(x) || !nrow(x)) { x <- tryCatch(ext_ecr_dp(ko), error = function(e) NULL); src <- "DynastyProcess file" }
  if (is.null(x) || !nrow(x)) { message("ECR (D/ST, K): no rankings for this week yet"); return(invisible(read_ecr_hist(file))) }
  x <- x[!is.na(x$team) & !is.na(x$rank), ]
  x <- dplyr::ungroup(dplyr::slice_min(dplyr::group_by(x, pos, team), rank, n = 1, with_ties = FALSE))   # one kicker per team (the best-ranked)
  x <- dplyr::mutate(x, pulled_at = format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), season = as.integer(season), week = as.integer(week))
  h <- dplyr::bind_rows(read_ecr_hist(file), x[ECR_COLS])
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE); utils::write.csv(h, file, row.names = FALSE)
  tb <- table(x$pos); message("ECR snapshot (", src, "): ", paste(names(tb), tb, collapse = ", "))
  invisible(h)
}
# per team: its ECR rank from the last snapshot before kickoff (ext_latest), re-ranked 1..n among the teams listed
ecr_now <- function(file, season, week, kt, pos) {
  if (!file.exists(file)) return(NULL)
  h <- read_ecr_hist(file); h <- h[h$season == season & h$week == week & h$pos == pos, ]
  if (!nrow(h)) return(NULL)
  l <- ext_latest(h, kt %>% dplyr::mutate(season = as.integer(season), week = as.integer(week)))
  if (!nrow(l)) return(NULL)
  l$rank_all <- l$rank; l$rank <- rank(l$rank, ties.method = "first")
  l[c("team", "rank", "rank_all", "name", "ecr_avg", "ecr_sd")]
}
