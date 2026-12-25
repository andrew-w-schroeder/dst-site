# ==============================================================================
# 97s_sd_refresh.R — DK NFL Showdown page (…/dfs/showdown/): 20 lineups for each primetime game (Andrew 2026-11-05)
#   + every game with its own kickoff slot: international mornings, holiday games, Saturday games (Andrew 2026-11-07)
#
# Sourced at the end of 96_dfs_refresh.R (GitHub Site refresh, DFS step) and uses its objects: the Players page's props
# (cur), the DFS spec (S, DK bonus fits), the week's games, the D/ST bundle (dst_b) and line history. A failure here never
# affects the DFS page.
#   1. Primetime games of the week (kickoff 7 pm ET or later). Their DK showdown salaries (captain + flex rows, DK ids)
#      from a DK Showdown export uploaded by site_publish.R (data/dfs/DKSalaries_sd_<game_id>.csv; Andrew 2026-11-23, stat-api plan
#      ended), else from stat-api (STAT_API_KEY, a repo secret), re-pulled every run until kickoff (injury status), stored in
#      data/dfs/showdown/live/sd_sal_<game_id>.csv.
#   2. Projections in DK points, as in the back-test (91s stage 1 / 2):
#      skill players = the Players page's props (dk_project, 94's bonus fits; no-props rows are not used);
#      kickers = Andrew's kicker model (ESPN, the kicker page's last pre-kickoff refresh) + salary + DK average, for the kicker page's starter
#      (output/dfs/showdown/sd_live_spec.rds, fitted on 2023-26 showdowns: beat salary + average with t 4.8);
#      D/ST = Vegas-only (the Yahoo bundle's Vegas fit on the game's last pre-kickoff line, as the DFS page).
#   3. The build that won the back-test (162 flagship Play-Actions 2023-26, leaving each season out): the 20 best
#      projections with no player lacking props / a model, $1K or less left, at least 2 of 6 slots different
#      (captain swaps count). Rebuilt every run until kickoff, then frozen (data/dfs/showdown/live/sd_lineups_<game_id>.rds).
#   4. site/dfs/showdown/index.html + one DK upload CSV per game (CPT, FLEX x 5 by DK id).
# 2026-11-09 (Andrew): two models, each with its own tab.
#   "Highest projected" (dfs/showdown/, the build above, unchanged)
#   "Captain spread" (dfs/showdown-cpt/): every QB / RB / WR / TE projected >= SDS$rules$cpt_thr DK points captains at least
#      one lineup (that player's best lineup), then the rest are the best projections; >= 2 of 6 slots different throughout.
#      Why: TB @ CHI (wk 9 SNF) went 0 for 20 with Caleb Williams in all 20 and the MVP (Bucky Irving) in none; 91s_sd_spread.R
#      tested ways of spreading the 20. Both models are frozen at kickoff in the same file (lineups / lineups_cpt).
# 2026-11-12 (Andrew): a third model, "Winners' mix" (dfs/showdown-mix/): "balance captain spread and highest projections while
#   also keeping our 20 lineups consistent with >$100 cash frequencies across both play-action and milly". 93u found $100+
#   lineups captain WR / RB far more than QB, unlike our builds. The 20 lineups follow 20 profiles drawn from the $100+ lineups'
#   joint mix (captain position, 2 QBs, K / D/ST / TE in or out, captain's team heavy / even / light), each the best projection
#   that fits, with Captain spread inside each captain position (variant chosen by 91s_sd_captain.R's back-test; SDS$mix).
#   Code: sd_mix_utils.R (shared with the back-test and 98s). Frozen with the other two (lineups_mix).
# 2026-12-22 (Andrew): "Model 150 (test)" (dfs/showdown-model150/): 150 lineups ranked by their modelled chance of being the best one (91w's
#   ranking model; SDS$rank from 91x_sd_rank_fit.R, code in sd_mix_utils.R). Frozen as lineups_rank150; the same ranking without the
#   "2 of 6 slots different" rule is frozen as lineups_rank150p for the Track record only (no tab). Without SDS$rank nothing changes.
# Env: STAT_API_KEY; SD_SA_BASE (test server only).
# ==============================================================================
local({
SD_LIVE <- file.path(PROJ_DIR, "data/dfs/showdown/live"); dir.create(SD_LIVE, recursive = TRUE, showWarnings = FALSE)
SPEC_F <- file.path(PROJ_DIR, "output/dfs/showdown/sd_live_spec.rds")
SDS <- if (file.exists(SPEC_F)) readRDS(SPEC_F) else NULL
if (is.null(SDS)) { message("showdown: output/dfs/showdown/sd_live_spec.rds missing (91s_sd_live_spec.R): skipped"); return(invisible()) }
KEY <- Sys.getenv("STAT_API_KEY"); BASE <- Sys.getenv("SD_SA_BASE", "https://api.stat-api.com/api/v1")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
ET <- "America/New_York"
OUT_ST <- c("O", "OUT", "IR", "D", "DOUBTFUL", "SUSP", "PUP", "NFI")

## ---- 1. the tab's games + salaries: primetime (7 pm ET or later) or alone in its kickoff slot (international, holiday, Saturday games) ----
gm <- games |> mutate(et_h = as.integer(format(ko, "%H", tz = ET)), et_date = as.Date(format(ko, "%Y-%m-%d", tz = ET))) |>
  add_count(ko, name = "n_slot") |> filter(et_h >= 19 | n_slot == 1) |> arrange(ko)
if (!nrow(gm)) { message("showdown: no primetime / standalone games this week"); return(invisible()) }
sa_get <- function(path, query = list()) {
  if (!nzchar(KEY)) return(NULL)
  q <- if (length(query)) paste0("?", paste(names(query), vapply(query, \(v) utils::URLencode(as.character(v), reserved = TRUE), ""), sep = "=", collapse = "&")) else ""
  h <- curl::new_handle(); curl::handle_setheaders(h, Authorization = paste("Bearer", KEY), Accept = "application/json")
  for (k in 1:4) { r <- tryCatch(curl::curl_fetch_memory(paste0(BASE, "/", path, q), handle = h), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200) return(tryCatch(jsonlite::fromJSON(rawToChar(r$content), flatten = TRUE), error = function(e) NULL))
    if (!is.null(r) && r$status_code %in% c(400, 401, 403, 404)) { message(sprintf("showdown: stat-api %s: HTTP %d", path, r$status_code)); return(NULL) }
    Sys.sleep(2^k) }
  NULL }
rows_of <- function(j, nm) { d <- j[[nm]]; if (is.data.frame(d)) d else NULL }
team_of <- function(ids) SDS$team_map$team[match(as.numeric(ids), SDS$team_map$team_id)]
pull_sal <- function(g) {
  sl <- rows_of(sa_get("dfs/slates", list(operator = "draftkings", league = "NFL", date = format(g$et_date))), "slates")
  if (is.null(sl) || !nrow(sl)) return(NULL)
  if (!"part_of_game" %in% names(sl)) sl$part_of_game <- NA
  sl <- sl |> filter(game_type == "showdown", !grepl("in-game", tolower(name)), is.na(part_of_game) | part_of_game == "full")
  for (sid in sl$id) {
    sp <- rows_of(sa_get("dfs/slate_players", list(slate_id = sid, limit = 5000)), "slate_players"); if (is.null(sp) || !nrow(sp)) next
    tm <- unique(na.omit(team_of(sp$team_id)))
    if (setequal(tm, c(g$home_team, g$away_team)))
      return(sp |> transmute(slate_id = sid, player_id, name = display_name, position, team = team_of(team_id), salary = as.numeric(salary),
                             export_id = as.character(export_id), avg_points = suppressWarnings(as.numeric(avg_points)),
                             injury_status = toupper(coalesce(as.character(injury_status), "")), pulled_at = isoz(NOW)))
  }
  NULL }

## ---- 2. projections ----
dk_rows <- if (nrow(cur)) {
  d <- cur |> filter(include %in% TRUE, !(fallback %in% TRUE), game_id %in% gm$game_id)
  for (s in c(paste0("e.", c("pass_yds", "pass_td", "pass_int", "rush_yds", "rec", "rec_yds", "tds", "fum_lost", "two_pt")), paste0("line.", c("pass_yds", "rush_yds", "rec_yds")), "inj_out"))
    if (!s %in% names(d)) d[[s]] <- NA
  if (nrow(d)) bind_cols(d |> select(game_id, gsis_id, player_name, pos, team, inj_out), dk_project(d, list(pass_yds = !is.na(d$line.pass_yds), rush_yds = !is.na(d$line.rush_yds), rec_yds = !is.na(d$line.rec_yds)), S$bonus) |> select(dk_proj)) else tibble()
} else tibble()
ph <- tryCatch(as_tibble(read.csv(file.path(PROJ_DIR, "data/lines/proj_history.csv"), stringsAsFactors = FALSE)), error = function(e) NULL)
k_espn <- if (!is.null(ph)) ph |> filter(model == "k", system == "espn", season == SEASON, week == WEEK) |> mutate(t = utc(time)) |>
  inner_join(gl |> select(game_id, team, ko), by = "team") |> filter(t < ko, game_id %in% gm$game_id) |> group_by(team) |> slice_max(t, n = 1, with_ties = FALSE) |> ungroup() |>
  select(team, k_espn = proj) else tibble(team = character(), k_espn = numeric())
## kicker page's starter per team (starters.R / 55 auto-swap), so the Showdown K matches the kicker page (Andrew 2026-11-16: BAL Patterson, not Mevis)
k_names <- tryCatch(as_tibble(read.csv(file.path(PROJ_DIR, "data/lines/starter_history.csv"), stringsAsFactors = FALSE)) |>
  filter(pos == "K", season == SEASON, week == WEEK) |> mutate(t = utc(pulled_at)) |>
  inner_join(gl |> select(game_id, team, ko), by = "team") |> filter(t < ko) |> group_by(team) |> slice_max(t, n = 1, with_ties = FALSE) |> ungroup() |>
  transmute(team, k_key = own_key(player)), error = function(e) tibble(team = character(), k_key = character()))
dst_v <- tryCatch({
  lh <- as_tibble(read.csv(file.path(PROJ_DIR, "data/lines/line_history.csv"), stringsAsFactors = FALSE)) |> mutate(t = utc(pulled_at), ct = utc(commence_time)) |> filter(t < ct)
  lx <- bind_rows(lh |> inner_join(gm |> select(game_id, home = home_team, away = away_team, ko), by = c("home", "away")) |> mutate(sp = home_spread),
                  lh |> inner_join(gm |> select(game_id, home = away_team, away = home_team, ko), by = c("home", "away")) |> mutate(sp = -home_spread)) |>
    filter(abs(as.numeric(difftime(ct, ko, units = "days"))) <= 2, t < ko) |> group_by(game_id) |> slice_max(t, n = 1, with_ties = FALSE) |> ungroup()
  g2 <- gm |> select(game_id, home_team, away_team) |> inner_join(lx |> select(game_id, sp, total), by = "game_id")
  df <- bind_rows(g2 |> transmute(game_id, team = home_team, spread = sp, total_line = total, home = 1), g2 |> transmute(game_id, team = away_team, spread = -sp, total_line = total, home = 0)) |>
    mutate(implied_opp = (total_line - spread) / 2, implied_own = (total_line + spread) / 2)
  df$dst_proj <- vegas_proj(dst_b$vegas, df); df |> select(game_id, team, dst_proj, spread, total_line) }, error = function(e) tibble(game_id = character(), team = character(), dst_proj = numeric()))
kc <- SDS$kicker_combo
k_combo <- function(k, sal, avg) { b <- kc; b[is.na(b)] <- 0
  b[["(Intercept)"]] + b[["k_espn"]] * k + b[["salary"]] * sal + b[["avg0"]] * coalesce(avg, 0) + (b[["has_avgTRUE"]] %||% 0) * (!is.na(avg) & avg > 0) }

## ---- 3. lineups: the 20 best projections, >= md of 6 slots different, <= max_left unused (50000 = no rule, Andrew 2026-11-05) ----
## force_cpt (Captain spread, Andrew 2026-11-09): first one lineup captained by each of these players (his best lineup that
## still differs from the earlier ones), then the best projections; the same cuts throughout (91s_sd_spread.R's build_cpt)
sd_best_n <- function(d, n_l = SDS$rules$n, md = SDS$rules$md, floor_sal = 50000 - SDS$rules$max_left, force_cpt = integer()) {
  n <- nrow(d); tA <- d$team == d$team[1]
  A <- rbind(c(rep(1, n), rep(0, n)), c(rep(0, n), rep(1, n)), cbind(diag(n), diag(n)), c(d$salary, d$cpt_salary), c(d$salary, d$cpt_salary), c(tA, tA) * 1, c(!tA, !tA) * 1)
  dir <- c("=", "=", rep("<=", n), "<=", ">=", ">=", ">="); rhs <- c(5, 1, rep(1, n), 50000, floor_sal, 1, 1); obj <- c(d$proj, 1.5 * d$proj); out <- list()
  one <- function(cp = NA) { A2 <- A; d2 <- dir; r2 <- rhs
    if (!is.na(cp)) { r <- rep(0, 2 * n); r[n + cp] <- 1; A2 <- rbind(A2, r); d2 <- c(d2, "="); r2 <- c(r2, 1) }
    s <- lpSolve::lp("max", obj, A2, d2, r2, all.bin = TRUE, scale = 0); if (s$status != 0) return(NULL)   # scale 0: default scaling returned non-optimal lineups in tests
    which(round(s$solution) == 1) }
  add <- function(sel) { out[[length(out) + 1]] <<- list(cpt = sel[sel > n] - n, flex = sel[sel <= n])
    cut <- rep(0, 2 * n); cut[sel] <- 1; A <<- rbind(A, cut); dir <<- c(dir, "<="); rhs <<- c(rhs, 6 - md) }
  for (cp in head(force_cpt, n_l)) { if (cp %in% vapply(out, `[[`, 0, "cpt")) next; sel <- one(cp); if (!is.null(sel)) add(sel) }
  while (length(out) < n_l) { sel <- one(); if (is.null(sel)) break; add(sel) }
  out }
CPT_THR <- SDS$rules$cpt_thr %||% 8.5                                      # Captain spread threshold (DK points), from 91s_sd_live_spec.R
MIX <- SDS$mix; MIX_F <- file.path(PROJ_DIR, "scripts/sd_mix_utils.R")
if (!is.null(MIX) && file.exists(MIX_F)) source(MIX_F, local = TRUE) else MIX <- NULL   # Winners' mix (Andrew 2026-11-12)
mix_build <- function(d, n_l = SDS$rules$n) {   # n_l = 150 (Winners' mix all 150, Andrew 2026-12-07): captain caps scaled from 20 to n_l
  prof <- if (is.null(MIX$prof)) NULL else switch(MIX$prof, full = mix_profiles(MIX$table, n_l), cpt = mix_profiles(MIX$table, n_l, cpt_only = TRUE), NULL)
  caps <- if (length(MIX$caps)) lapply(MIX$caps, \(v) if (v == 0) 0 else ceiling(v * n_l / SDS$rules$n)) else MIX$caps
  sd_mix_build(d, n_l = n_l, md = SDS$rules$md, floor_sal = 50000 - SDS$rules$max_left, oc = if (isTRUE(MIX$ceil) && !is.null(MIX$SF)) sd_ceiling(d, MIX$SF, MIX$ceil_p %||% 0.85) else NULL,
               cs_thr = if (isTRUE(MIX$cs)) CPT_THR else NA, cpt_caps = caps, prof = prof, cpt_rel = MIX$rel %||% NA) }
## Winners' mix all (Andrew 2026-12-07, live for MNF, NOT back-tested): the Winners' mix 20, then every player with a projection who
## is in none of them gets a lineup: the best projection that includes him (no K captain, >= md of 6 different from every lineup),
## highest-projected first; a forced lineup covers any other unused players it happens to include. The Winners' mix lineups dropped
## to make room are the last-built ones whose players all still appear elsewhere.
mixall_build <- function(d, base, n_l = SDS$rules$n) {
  n <- nrow(d); tA <- d$team == d$team[1]; md <- SDS$rules$md
  covered <- function(bl) unique(unlist(lapply(bl, \(b) c(b$cpt, b$flex))))
  unc <- setdiff(seq_len(n), covered(base)); unc <- unc[order(-d$proj[unc])]
  if (!length(unc)) return(structure(base, forced = character()))
  A <- rbind(c(rep(1, n), rep(0, n)), c(rep(0, n), rep(1, n)), cbind(diag(n), diag(n)), c(d$salary, d$cpt_salary), c(tA, tA) * 1, c(!tA, !tA) * 1)
  dir <- c("=", "=", rep("<=", n), "<=", ">=", ">="); rhs <- c(5, 1, rep(1, n), 50000, 1, 1); obj <- c(d$proj, 1.5 * d$proj)
  for (ps in names(MIX$caps)[unlist(MIX$caps) == 0]) { A <- rbind(A, c(rep(0, n), (d$pos == ps) * 1)); dir <- c(dir, "="); rhs <- c(rhs, 0) }
  cutl <- function(b) { r <- rep(0, 2 * n); r[c(b$flex, n + b$cpt)] <- 1; r }
  for (b in base) { A <- rbind(A, cutl(b)); dir <- c(dir, "<="); rhs <- c(rhs, 6 - md) }
  forced <- list(); fn <- character()
  while (length(unc) && length(forced) < n_l) {
    j <- unc[1]; r <- rep(0, 2 * n); r[c(j, n + j)] <- 1
    sv <- lpSolve::lp("max", obj, rbind(A, r), c(dir, "="), c(rhs, 1), all.bin = TRUE, scale = 0)
    if (sv$status != 0) { unc <- unc[-1]; next }
    sel <- which(round(sv$solution) == 1); b <- list(cpt = sel[sel > n] - n, flex = sel[sel <= n])
    forced[[length(forced) + 1]] <- b; fn <- c(fn, d$name[j])
    A <- rbind(A, cutl(b)); dir <- c(dir, "<="); rhs <- c(rhs, 6 - md); unc <- setdiff(unc, c(b$cpt, b$flex)) }
  keep <- base
  while (length(keep) + length(forced) > n_l) {
    all_p <- covered(c(keep, forced)); drop <- NA
    for (k in rev(seq_along(keep))) { if (all(all_p %in% covered(c(keep[-k], forced)))) { drop <- k; break } }
    keep <- keep[-(if (is.na(drop)) length(keep) else drop)] }
  structure(c(keep, forced), forced = fn) }
## Model 150 (test) (Andrew 2026-12-22): list(main, pure); favourite and total from the game's last pre-kickoff line, as in the back-test
RANK <- if (!is.null(MIX) && exists("sd_rank_build", inherits = FALSE)) SDS$rank else NULL
rank_build <- function(d, gid, n_l) { v <- dst_v[dst_v$game_id == gid, ]; sp <- if (nrow(v) && "spread" %in% names(v)) v$spread[match(d$team, v$team)] else NA_real_
  d$spread_team <- sp; d$fav <- (sp > 0) %in% TRUE; d$total <- if (nrow(v) && "total_line" %in% names(v)) v$total_line[1] else NA_real_
  sd_rank_build(d, RANK$all, n_l, as.integer(SDS$rules$md)) }
lu_tbl <- function(bl, d, keep_order = FALSE) { L <- bind_rows(lapply(seq_along(bl), \(k) { b <- bl[[k]]; bind_rows(
    tibble(lineup = k, slot = "CPT", name = d$name[b$cpt], pos = d$pos[b$cpt], team = d$team[b$cpt], salary = d$cpt_salary[b$cpt], proj = 1.5 * d$proj[b$cpt], dk_id = d$cpt_id[b$cpt]),
    tibble(lineup = k, slot = "FLEX", name = d$name[b$flex], pos = d$pos[b$flex], team = d$team[b$flex], salary = d$salary[b$flex], proj = d$proj[b$flex], dk_id = d$export_id[b$flex])) }))
  ## cards in order of projection (Captain spread builds its forced captains first)
  o <- L |> group_by(lineup) |> summarise(p = sum(proj), .groups = "drop") |> arrange(desc(p)) |> mutate(new = row_number())
  if (keep_order) return(L)                                                  # Model 150: in order of modelled chance
  L |> mutate(lineup = o$new[match(lineup, o$lineup)]) |> arrange(lineup, slot != "CPT") }

SEC <- list(); n_built <- 0L
for (i in seq_len(nrow(gm))) {
  g <- gm[i, ]; started <- NOW >= g$ko; lab <- sprintf("%s @ %s", g$away_team, g$home_team)
  sal_f <- file.path(SD_LIVE, sprintf("sd_sal_%s.csv", g$game_id)); lu_f <- file.path(SD_LIVE, sprintf("sd_lineups_%s.rds", g$game_id))
  sal <- if (file.exists(sal_f)) read.csv(sal_f, stringsAsFactors = FALSE, colClasses = c(export_id = "character")) else NULL
  ## Andrew 2026-11-23 (stat-api plan ended): a DK Showdown export uploaded by site_publish.R as data/dfs/DKSalaries_sd_<game_id>.csv
  ## comes first; stat-api is only tried when there is none. Stored as sd_sal_<game_id>.csv like a pull (no injury flags in the export:
  ## the Players page's Out still removes players).
  up_f <- file.path(PROJ_DIR, "data/dfs", sprintf("DKSalaries_sd_%s.csv", g$game_id)); up <- NULL
  if (!started && file.exists(up_f)) {
    up <- tryCatch(dk_parse_sd_csv(up_f), error = function(e) { message("showdown: ", basename(up_f), " — ", conditionMessage(e)); NULL })
    if (!is.null(up) && !setequal(unique(up$team), c(g$home_team, g$away_team))) { message("showdown: ", basename(up_f), " isn't ", lab, " — skipped"); up <- NULL }
    if (!is.null(up) && nrow(up) >= 20) {
      sal <- up |> select(-game) |> mutate(pulled_at = isoz(file.mtime(up_f)))
      ## a DK export has no injury flags: take stat-api's when it answers (Andrew 2026-12-24)
      fl <- tryCatch(pull_sal(g), error = function(e) NULL)
      if (!is.null(fl) && nrow(fl) >= 20) { sal$injury_status <- coalesce(fl$injury_status[match(paste(own_key(sal$name), sal$team), paste(own_key(fl$name), fl$team))], "")
        message(sprintf("showdown: %s injury flags from stat-api for %d of %d rows", lab, sum(nzchar(sal$injury_status)), nrow(sal))) }
      write.csv(sal, sal_f, row.names = FALSE)
      message(sprintf("showdown: %s salaries from the uploaded DK export (%d rows)", lab, nrow(sal)))
    } else up <- NULL }
  if (!started && is.null(up)) { new <- tryCatch(pull_sal(g), error = function(e) { message("showdown: salary pull — ", conditionMessage(e)); NULL })
    ## Andrew 2026-11-21: from Fri 11/20 stat-api returned only the 5 highest-salary CPT rows per slate, and each run overwrote the
    ## full stored file, so the games lost their pool. A pull with fewer than 20 players, or under half the stored count, is treated
    ## as a failed pull: the stored salaries are kept (only their injury flags go stale; the Players page's Out still applies).
    n_old <- if (!is.null(sal)) nrow(sal) else 0L
    if (!is.null(new) && nrow(new) >= 20 && nrow(new) >= 0.5 * n_old) { sal <- new; write.csv(sal, sal_f, row.names = FALSE) }
    else if (!is.null(new) && nrow(new)) message(sprintf("showdown: stat-api returned only %d salary rows for %s (stored: %d) — %s", nrow(new), lab,
                                                        n_old, if (n_old >= 20) "kept the stored salaries" else "not enough to build lineups")) }
  if (started && file.exists(lu_f)) { LU <- readRDS(lu_f); LU$frozen <- TRUE; SEC[[length(SEC) + 1]] <- list(g = g, lab = lab, LU = LU); next }
  if (is.null(sal) || !nrow(sal)) { SEC[[length(SEC) + 1]] <- list(g = g, lab = lab, LU = NULL,
      msg = "No DK Showdown salaries yet: export this game's DKSalaries.csv from a DK Showdown contest into ~/ML/ff/data/dfs/ and run site_publish.R."); next }
  fx <- sal |> filter(position != "CPT") |> distinct(player_id, .keep_all = TRUE)
  cp <- sal |> filter(position == "CPT") |> distinct(player_id, .keep_all = TRUE) |> transmute(player_id, cpt_salary = salary, cpt_id = export_id)
  pool <- fx |> left_join(cp, by = "player_id") |> mutate(cpt_salary = coalesce(cpt_salary, 1.5 * salary), pos = ifelse(position %in% c("D", "DST"), "DST", position),
                                                          key = own_key(name), out = injury_status %in% OUT_ST)
  sk <- dk_rows |> filter(game_id == g$game_id) |> mutate(key = own_key(player_name)) |> distinct(key, team, .keep_all = TRUE)
  pool <- pool |> left_join(sk |> select(key, team, dk_proj, inj_out), by = c("key", "team"))
  ks <- k_espn |> filter(team %in% c(g$home_team, g$away_team))
  ## Andrew 2026-12-02 (Tucker at 2.8): the combo's "no DK average" term (-5.35) is for backup kickers who rarely kick. The kicker
  ## page's starter with no DK average this season (a signing, an elevated practice-squad kicker) uses his kicker-page projection
  ## as his average instead.
  ## starter K = the kicker page's starter when DK lists him; else the highest-salary K (one only: ties broken by DK average)
  pool <- pool |> left_join(k_names, by = "team") |> group_by(team) |>
    mutate(k_hit = pos == "K" & !is.na(k_key) & key == k_key, k_rank = ifelse(pos == "K", rank(-(salary + 1e-3 * coalesce(avg_points, 0)), ties.method = "first"), NA),
           k_start = pos == "K" & (if (any(k_hit)) k_hit else k_rank == min(c(k_rank, Inf), na.rm = TRUE))) |> ungroup() |> select(-k_key, -k_hit, -k_rank) |>
    left_join(ks, by = "team") |> left_join(dst_v |> filter(game_id == g$game_id) |> select(team, dst_proj), by = "team") |>
    mutate(proj = case_when(out | inj_out %in% TRUE ~ NA_real_, pos %in% c("QB", "RB", "WR", "TE") ~ dk_proj,
                            pos == "K" & k_start & !is.na(k_espn) ~ pmax(k_combo(k_espn, salary, ifelse(is.na(avg_points) | avg_points <= 0, k_espn, avg_points)), 0), pos == "DST" ~ dst_proj, TRUE ~ NA_real_),
           src = case_when(pos %in% c("QB", "RB", "WR", "TE") & !is.na(proj) ~ "props", pos == "K" & !is.na(proj) ~ "kicker model", pos == "DST" & !is.na(proj) ~ "Vegas D/ST", TRUE ~ NA_character_))
  d <- pool |> filter(!is.na(proj), proj > 0) |> arrange(team, desc(proj))
  if (nrow(d) < 8 || n_distinct(d$team) < 2) { SEC[[length(SEC) + 1]] <- list(g = g, lab = lab, LU = NULL, pool = pool,
      msg = sprintf("Only %d players with props / model numbers so far (props usually post Tuesday-Wednesday).", nrow(d))); next }
  L <- lu_tbl(sd_best_n(d), d)
  sk_i <- which(d$pos %in% c("QB", "RB", "WR", "TE") & d$proj >= CPT_THR); sk_i <- sk_i[order(-d$proj[sk_i])]
  Lc <- lu_tbl(sd_best_n(d, force_cpt = sk_i), d)
  bm <- if (!is.null(MIX)) tryCatch(mix_build(d), error = function(e) { message("showdown: Winners' mix — ", conditionMessage(e)); NULL }) else NULL
  Lm <- if (!is.null(bm)) lu_tbl(bm, d) else NULL
  bma <- if (!is.null(bm)) tryCatch(mixall_build(d, bm), error = function(e) { message("showdown: Winners' mix all — ", conditionMessage(e)); NULL }) else NULL
  Lma <- if (!is.null(bma)) lu_tbl(bma, d) else NULL
  N150 <- as.integer(Sys.getenv("SD_N_BIG", "150"))
  bma150 <- if (!is.null(MIX)) tryCatch(mixall_build(d, mix_build(d, N150), N150), error = function(e) { message("showdown: Winners' mix all 150 — ", conditionMessage(e)); NULL }) else NULL
  Lma150 <- if (!is.null(bma150)) lu_tbl(bma150, d) else NULL
  rk <- if (!is.null(RANK)) tryCatch(rank_build(d, g$game_id, N150), error = function(e) { message("showdown: Model 150 — ", conditionMessage(e)); NULL }) else NULL
  Lr <- if (length(rk$main)) lu_tbl(rk$main, d, TRUE) else NULL; Lrp <- if (length(rk$pure)) lu_tbl(rk$pure, d, TRUE) else NULL
  LU <- list(game_id = g$game_id, label = lab, ko = g$ko, built = NOW, lineups = L, lineups_cpt = Lc, cpt_thr = CPT_THR, cpt_forced = d$name[sk_i],
             lineups_mix = Lm, mix_variant = MIX$variant, lineups_mixall = Lma, mixall_forced = attr(bma, "forced"), lineups_mixall150 = Lma150, mixall150_forced = attr(bma150, "forced"),
             lineups_rank150 = Lr, lineups_rank150p = Lrp, rank_built = RANK$built, pool = pool, frozen = FALSE,
             avail = if (exists("AVAIL") && !is.null(AVAIL)) AVAIL |> filter(game_id == g$game_id) else NULL)
  saveRDS(LU, lu_f); n_built <- n_built + 1L
  write.csv(pool |> transmute(game_id = g$game_id, refreshed = isoz(NOW), name, pos, team, salary, cpt_salary, proj = round(proj, 3), src, injury_status, dk_id = export_id, cpt_id),
            file.path(SD_LIVE, sprintf("sd_proj_%s.csv", g$game_id)), row.names = FALSE)
  SEC[[length(SEC) + 1]] <- list(g = g, lab = lab, LU = LU)
}

## ---- 4. pages + upload CSVs: one page per model (Andrew 2026-11-09) ----
f1 <- function(x) ifelse(is.na(x), "", sprintf("%.1f", x)); dol <- function(x) paste0("$", trimws(format(round(x), big.mark = ",")))
BT <- SDS$backtest; BTS <- SDS$backtest_spread                               # BTS: 91s_sd_spread.R, same scoring for both models
MODELS <- list(top = list(dir = "showdown", nav = "showdown", name = "Highest projected", lu = "lineups", csv = "DK_showdown_%s.csv", bt = "cur"),
               cpt = list(dir = "showdown-cpt", nav = "showdown_cpt", name = "Captain spread", lu = "lineups_cpt", csv = "DK_showdown_cpt_%s.csv", bt = "cpt"))
if (!is.null(MIX)) MODELS$mix <- list(dir = "showdown-mix", nav = "showdown_mix", name = "Winners' mix", lu = "lineups_mix", csv = "DK_showdown_mix_%s.csv", bt = "mix")
if (!is.null(MIX)) MODELS$mixall <- list(dir = "showdown-mixall", nav = "showdown_mixall", name = "Winners' mix all", lu = "lineups_mixall", csv = "DK_showdown_mixall_%s.csv", bt = "mixall")
if (!is.null(MIX)) MODELS$mixall150 <- list(dir = "showdown-mixall150", nav = "showdown_mixall150", name = "Winners' mix all 150", lu = "lineups_mixall150",
                                            csv = "DK_showdown_mixall150_%s.csv", bt = "mixall150", cards = FALSE)   # no cards: table + CSV + entries form
bts_txt <- function(b) if (is.null(b)) "" else sprintf("%d flagship showdowns 2023–26, each season left out: %.2f cashes per 20, %.1f%% of games with no cash, %.1f%% with 2 or fewer, %d games with a top-0.1%% lineup, ROI %+.0f%% (%+.0f%% without the best game)",
  b$games, b$cash, 100 * b$zero, 100 * b$le2, as.integer(round(b$top01)), 100 * b$roi, 100 * b$roi_wo)
if (!is.null(RANK)) MODELS$rank150 <- list(dir = "showdown-model150", nav = "showdown_model150", name = "Model 150 (test)", lu = "lineups_rank150",
                                           csv = "DK_showdown_model150_%s.csv", bt = "rank150", cards = FALSE)   # Andrew 2026-12-22
for (MD in names(MODELS)) { M <- MODELS[[MD]]
odir <- file.path(SITE_DIR, "dfs", M$dir); dir.create(odir, recursive = TRUE, showWarnings = FALSE)
sec_html <- vapply(SEC, \(s) {
  h <- sprintf("<h2>%s <span class='s'>%s ET</span></h2>", s$lab, pp_et(s$g$ko, "%a %b %d %I:%M %p"))
  if (is.null(s$LU)) return(paste0(h, "<p class='s'>", s$msg %||% "No lineups yet.", "</p>"))
  L <- s$LU[[M$lu]]
  if (is.null(L) || !nrow(L)) return(paste0(h, "<p class='s'>This game started before the ", M$name, " tab existed: no lineups.</p>"))
  nl <- n_distinct(L$lineup)
  csv <- sprintf(M$csv, s$g$game_id)
  fc <- if (MD == "cpt") sprintf("<p class='s'><b>Captains required</b> (QB / RB / WR / TE projected %s+ DK points): %s.</p>", format(s$LU$cpt_thr %||% CPT_THR),
                                 if (length(s$LU$cpt_forced)) paste(s$LU$cpt_forced, collapse = ", ") else "none") else
        if (MD %in% c("mix", "mixall", "mixall150", "rank150")) { cc <- table(factor(L$pos[L$slot == "CPT"], c("WR", "RB", "QB", "TE", "DST", "K"))); cc <- cc[cc > 0]
          paste0(sprintf("<p class='s'><b>Captain positions</b>%s: %s. Lineups with 2 QBs %d, a kicker %d, a D/ST %d, a TE %d of %d.</p>",
                  if (MD == "rank150") "" else " (winners' mix)", paste(names(cc), cc, collapse = " · "), sum(tapply(L$pos == "QB", L$lineup, sum) == 2), sum(tapply(L$pos == "K", L$lineup, any)),
                  sum(tapply(L$pos == "DST", L$lineup, any)), sum(tapply(L$pos == "TE", L$lineup, any)), nl),
                 if (MD %in% c("mixall", "mixall150")) { fz <- s$LU[[paste0(MD, "_forced")]]
                   sprintf("<p class='s'><b>Every projected player in at least one lineup:</b> %d lineups added for %s.</p>", length(fz),
                           if (length(fz)) paste(fz, collapse = ", ") else "nobody (the Winners' mix already used everyone)") } else "") } else ""
  up <- L |> group_by(lineup) |> summarise(ids = paste(c(dk_id[slot == "CPT"], dk_id[slot == "FLEX"]), collapse = ","), .groups = "drop")
  writeLines(c("CPT,FLEX,FLEX,FLEX,FLEX,FLEX", up$ids), file.path(odir, csv))
  when <- if (isTRUE(s$LU$frozen)) sprintf("<b>Frozen at kickoff</b> (built %s ET).", pp_et(s$LU$built, "%a %I:%M %p")) else
    sprintf("Built %s ET; rebuilt at every refresh until kickoff, then frozen.", pp_et(s$LU$built, "%a %I:%M %p"))
  cards <- if (isFALSE(M$cards)) character() else vapply(seq_len(nl), \(k) { x <- L |> filter(lineup == k)
    sprintf("<div class='lu'><h3><span>#%d</span><span>%s pts · %s</span></h3><table><tbody>%s</tbody></table></div>", k, f1(sum(x$proj)), dol(sum(x$salary)),
            paste0(sprintf("<tr><td class='sl'>%s</td><td class='l'>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>", x$slot, x$name, x$pos, x$team, dol(x$salary), f1(x$proj)), collapse = "")) }, "")
  ## one table (Andrew 2026-12-02): every player in DK's pool with salaries, projection and exposure across the 20 (by slot)
  ex <- L |> group_by(name, team) |> summarise(cpt = sum(slot == "CPT"), flex = sum(slot == "FLEX"), .groups = "drop")
  pl <- s$LU$pool |> left_join(ex, by = c("name", "team")) |> mutate(cpt = coalesce(cpt, 0L), flex = coalesce(flex, 0L), n = cpt + flex,
          why = case_when(!is.na(proj) ~ src, out | inj_out %in% TRUE ~ "out", pos == "K" ~ "not the starting K", TRUE ~ "no props")) |>
    filter(!is.na(proj)) |> arrange(desc(proj), desc(salary))                      # Andrew 2026-12-07: projected players only, by projection
  ex_html <- sprintf("<h3 class='ex'>Players and exposure across the %d</h3><p class='s'>The %d players with a projection, of %d DK lists for the game (players without one aren't used).</p><div class='tw'><table><thead><tr><th class='l'>Player</th><th class='l'>Pos</th><th class='l'>Team</th><th>Flex $</th><th>Captain $</th><th>Proj</th><th>Captain proj</th><th>Captain</th><th>Flex</th><th>Lineups</th><th class='l'>Source</th></tr></thead><tbody>%s</tbody></table></div>",
    nl, nrow(pl), nrow(s$LU$pool),
    paste0(sprintf("<tr%s><td class='l'>%s</td><td class='l'>%s</td><td class='l'>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td class='l'>%s</td></tr>",
                   ifelse(is.na(pl$proj), " style='opacity:.55'", ""), pl$name, pl$pos, pl$team, dol(pl$salary), dol(pl$cpt_salary),
                   ifelse(is.na(pl$proj), "&ndash;", f1(pl$proj)), ifelse(is.na(pl$proj), "&ndash;", f1(1.5 * pl$proj)),
                   ifelse(pl$cpt > 0, as.character(pl$cpt), ""), ifelse(pl$flex > 0, as.character(pl$flex), ""),
                   ifelse(pl$n > 0, sprintf("%d of %d", pl$n, nl), ""), pl$why), collapse = ""))
  ptab <- ""
  av <- if (isTRUE(s$LU$frozen) || !exists("avail_box")) "" else avail_box(s$LU$avail, unique(L$name))
  paste0(h, av, fc, sprintf("<p class='s'>%s %d lineups. Not reserving? <a href='%s' download>New-lineups CSV (%d lineups)</a> for DK &rarr; Lineups &rarr; Upload Lineups.</p>", when, nl, csv, nl),
         if (length(cards)) sprintf("<div class='sdwrap'><div class='sdrow'>%s</div></div>", paste0(cards, collapse = "")) else "", ex_html, ptab) }, "")
note <- paste0("<p class='s'>For the DK NFL Showdown ", if (MD == "rank150") "$0.50 mini-MAX [150 Entry Max]" else "Play-Action [20 Entry Max]", " of each primetime game and every game with its own kickoff slot (international, holiday and Saturday games)", if (MD == "rank150") ". " else " ($200K–$400K, ~80–120K entries). ",
  "Captain scores 1.5× (salary 1.5×). Projections in DK points: props for skill players (the Players page), the kicker model + salary + DK average for kickers, Vegas-only D/ST. ",
  if (MD == "rank150") paste0("<b>Test build (Andrew 2026-12-22), shown next to Winners' mix all 150 until enough new games are in.</b> <b>Build:</b> of the 10,000 highest-projected legal lineups, the 150 a model gives the best chance of being the game's best lineup, ",
          "at least 2 of 6 slots different, in order of that chance. The model learned from about 1,000 past Showdowns which kinds of lineups end up best (captain and flex positions, who is paired with whom, salary left, spread of outcomes, favourite, total); it uses no ownership. ",
          "Unlike Winners' mix all 150, not every projected player is used and a kicker can captain. <b>Back-test</b> (999 games 2023–26, each season left out): its best lineup was closer to the best possible one than Winners' mix all 150 in 506 games and further in 308; it had the exact best lineup about as often (4.2% against 4.0%).") else
  sprintf("<b>Build:</b> %sthe 20 best projections with no player lacking props / a model, %s, at least 2 of 6 slots different (a captain swap counts).",
          if (MD == "cpt") sprintf("every QB / RB / WR / TE projected %s+ DK points captains at least one lineup (his best lineup); the rest are ", format(CPT_THR)) else
          if (MD %in% c("mix", "mixall") && !is.null(MIX$prof)) paste0("the 20 lineups follow the make-up of every lineup that won $100+ in the Showdown Play-Actions and Millionaires of 2023–26 (",
                                  "captain position, 2 QBs or 1, kicker / D/ST / TE in or out, how many of the 6 come from the captain's team): each lineup is ",
                                  if (isTRUE(MIX$ceil)) "the best lineup for its profile, with the captain chosen by his 85th-percentile outcome; " else "the best projection that fits its profile; ",
                                  if (isTRUE(MIX$cs)) sprintf("inside each captain position, every QB / RB / WR / TE projected %s+ captains before anyone captains twice. Otherwise ", format(CPT_THR)) else "otherwise ") else
          if (MD %in% c("mix", "mixall")) paste0(if (isTRUE(MIX$cs)) sprintf("every QB / RB / WR / TE projected %s+ DK points captains at least one lineup; ", format(CPT_THR)) else "",
                                  if (length(MIX$caps)) paste0(paste(sprintf(ifelse(MIX$caps == 0, "no %s captain", "at most %2$d %1$s captains"), names(MIX$caps), MIX$caps), collapse = ", "),
                                                               ", which brings the captain mix close to that of lineups that won $100+ (QB ~20%, RB ~30%, WR ~35%). ") else "",
                                  "Otherwise ") else "",
          if ((SDS$rules$max_left %||% 1000) >= 50000) "any amount of salary left unused" else sprintf("$%s or less left", format(SDS$rules$max_left, big.mark = ","))),
  if (MD == "cpt") " <b>Why:</b> the Highest projected build puts its 20 lineups on one game script; when its core busts, all 20 bust together (TB @ CHI, 2026 week 9: 0 of 20, the game's MVP in none). This build makes sure each good skill player captains at least once." else
  if (MD == "mixall150") " <b>Winners' mix all 150</b> (Andrew 2026-12-07): the same build for 150 lineups (the Winners' mix with its captain caps scaled from 20 to 150, then every projected player in at least one lineup); no lineup cards, use the CSV or the entries form. <b>Not back-tested yet.</b>" else "",
  if (MD == "mixall") " <b>Winners' mix all</b> (Andrew 2026-12-07): the Winners' mix, then every player with a projection who is in none of its lineups gets one lineup (the best projection that includes him, highest-projected first), replacing the last-built Winners' mix lineups. <b>Not back-tested yet.</b>" else "",
  if (MD == "mix") " <b>Why:</b> lineups that won $100+ in 2023–26 captain a WR or RB about 60–70% of the time, a QB about 20% and a kicker about 2%; the Highest projected build captains QBs about half the time, because QBs project highest." else "",
  if (!is.null(BTS[[M$bt]])) paste0(" <b>Back-test</b> (", bts_txt(BTS[[M$bt]]), if (MD != "top" && !is.null(BTS$cur)) sprintf("; Highest projected: %s", sub("^.*?: ", "", bts_txt(BTS$cur), perl = TRUE)) else "",
    "). Levels are optimistic; the comparison is the point.") else
  if (MD == "top" && !is.null(BT)) sprintf(" <b>Back-test</b> (%d flagship showdowns 2023–26, each season left out): %.1f cashes per 20, %.2f top-1%% lineups per game, %d games with a top-0.01%% lineup, ROI %+.0f%% (plain top projection %.1f / %.2f / %d / %+.0f%%). Levels are optimistic; the comparison is the point. Game script (spread / total) and fading chalk did not help.",
                            BT$games, BT$cash, BT$top1, BT$top001, 100 * BT$roi, BT$tp_cash, BT$tp_top1, BT$tp_top001, 100 * BT$tp_roi) else "",
  sprintf(" Other models: %s.", paste(vapply(setdiff(names(MODELS), MD), \(o) sprintf("<a href='%sdfs/%s/'>%s</a>", SITE_BASE, MODELS[[o]]$dir, MODELS[[o]]$name), ""), collapse = ", ")), "</p>")
## reserved entries (Andrew 2026-11-08): one form for every game; the game whose players are in DK's file is used
fill_sets <- Filter(Negate(is.null), lapply(SEC, \(s) if (is.null(s$LU) || is.null(s$LU[[M$lu]]) || !nrow(s$LU[[M$lu]])) NULL else {
  L <- s$LU[[M$lu]] |> group_by(lineup) |> arrange(slot != "CPT", .by_group = TRUE) |> ungroup()
  list(label = s$lab, lineups = dk_fill_lineups(L)) }))
fill_html <- if (length(fill_sets) && exists("dk_fill_box")) dk_fill_box(fill_sets, "our showdown lineups (the right game is picked from your file)") else ""
html <- paste0('<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
  sprintf("<title>DK Showdown %s %d wk %d</title>", M$name, SEASON, WEEK),
  '<style>:root{--bg:#fff;--fg:#1d1d1f;--mut:#666;--bd:#ddd;--th:#f3f3f5;--acc:#2b6cb0}
@media (prefers-color-scheme:dark){:root{--bg:#141416;--fg:#e8e8ea;--mut:#9a9aa0;--bd:#333;--th:#1f1f23;--acc:#7fb0ef}}
body{background:var(--bg);color:var(--fg);font-family:system-ui,sans-serif;max-width:1500px;margin:1.5rem auto;padding:0 16px}
h1{font-size:1.4rem;margin:.2rem 0}h2{font-size:1.1rem;margin:1.4rem 0 .4rem}.s{color:var(--mut);font-size:13px}a{color:var(--acc)}.tw{overflow-x:auto}
table{border-collapse:collapse;font-size:13px;white-space:nowrap}th,td{border:1px solid var(--bd);padding:3px 7px;text-align:right}th{background:var(--th)}td.l,th.l{text-align:left}
details{margin:.6rem 0}summary{cursor:pointer;color:var(--acc)}
.sdwrap{position:relative;margin:.4rem 0 .8rem}.sdrow{display:flex;gap:12px;overflow-x:auto;scrollbar-width:none;-webkit-overflow-scrolling:touch;padding:2px 0}
.sdrow::-webkit-scrollbar{display:none}.sdrow .lu{flex:0 0 auto;width:max-content;overflow:visible}.sdrow .lu table{width:auto;white-space:nowrap}
@media (max-width:560px){.sdrow .lu table{font-size:11.5px}.sdrow .lu td{padding:3px 4px}}
h3.ex{font-size:14px;margin:.8rem 0 .3rem}', DFS_SUBNAV_CSS, DFS_LU_CSS, SITE_CSS, if (exists("DKFILL_CSS")) DKFILL_CSS else "",
  '</style>', if (exists("DKFILL_JS")) paste0("<script>", DKFILL_JS, "</script>") else "", '<script>
/* lineup rows scroll like the D/ST and kicker tables (site_utils dragScroll): drag anywhere with the mouse, swipe on touch, or hold the arrows */
function sdDrag(){document.querySelectorAll(".sdrow").forEach(sc=>{if(sc.dataset.drag)return;sc.dataset.drag="1";sc.classList.add("dragx");
let down=false,x0=0,s0=0,moved=false;
sc.addEventListener("mousedown",e=>{if(e.button!==0)return;down=true;moved=false;x0=e.pageX;s0=sc.scrollLeft});
window.addEventListener("mousemove",e=>{if(!down)return;const dx=e.pageX-x0;if(Math.abs(dx)>5){moved=true;sc.classList.add("dragging")}if(moved){sc.scrollLeft=s0-dx;e.preventDefault()}});
window.addEventListener("mouseup",()=>{down=false;sc.classList.remove("dragging")});
sc.addEventListener("click",e=>{if(moved){e.stopPropagation();e.preventDefault();moved=false}},true);
const bar=document.createElement("div");bar.className="scrollbtns";bar.innerHTML=`<span>drag the lineups or hold</span><button type="button" data-d="-1" aria-label="scroll left">\u25C0</button><button type="button" data-d="1" aria-label="scroll right">\u25B6</button>`;
sc.parentNode.insertBefore(bar,sc);
bar.querySelectorAll("button").forEach(b=>{let iv=null;const go=()=>{sc.scrollLeft+=(+b.dataset.d)*14};
const start=e=>{e.preventDefault();go();clearInterval(iv);iv=setInterval(go,16)},stop=()=>{clearInterval(iv);iv=null};
b.addEventListener("mousedown",start);b.addEventListener("touchstart",start,{passive:false});
["mouseup","mouseleave","touchend","touchcancel"].forEach(ev=>b.addEventListener(ev,stop))})})}
window.addEventListener("load",sdDrag);
</script></head><body>', site_nav("dfs", SITE_BASE), dfs_subnav(M$nav, SITE_BASE),
  sprintf("<h1>DraftKings Showdown: %s — %d week %d</h1>", M$name, SEASON, WEEK), note, fill_html, paste0(sec_html, collapse = ""), "</body></html>")
writeLines(html, file.path(odir, "index.html"))
}
message(sprintf("showdown: pages written (%d models; %d showdown game%s, %d built this run)", length(MODELS), nrow(gm), if (nrow(gm) == 1) "" else "s", n_built))
})
