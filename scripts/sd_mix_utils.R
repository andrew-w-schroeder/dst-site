## ---- sd_mix_utils.R: DK Showdown lineup builder with captain rules and a winners'-mix portfolio (Andrew 2026-11-12) ----
## One implementation, used by the back-test (91s_sd_captain.R), the live tab (97s_sd_refresh.R, "Winners' mix") and its
## Track record (98s_sd_track.R).
## Why: 93u (2026-11-12) pulled every $100+ lineup of 277 Showdown Play-Actions / Millionaires. Their captains are WR 31-41%,
## RB 27-31%, QB 18-20%, TE 7-10%, D/ST 5%, K 2-3%; our Highest projected build captained QBs 56% and WRs 8% (captain =
## 1.5 x mean projection, and QBs project highest). Andrew: a new model that "balance[s] captain spread and highest projections
## while also keeping our 20 lineups consistent with >$100 cash frequencies across both play-action and milly".
##
## sd_mix_build(d, ...) -> list of lineups, each list(cpt = row of d, flex = rows of d) (the 97s format)
##   d: one game's pool with proj, salary, cpt_salary, team, pos (players the build may use)
##   oc        captain values (default 1.5 x proj; sd_ceiling() for a ceiling captain)
##   cs_thr    Captain spread: every QB/RB/WR/TE projected >= cs_thr captains at least once (NA = off)
##   cpt_caps  most captains by position over the 20, e.g. c(QB = 4, K = 0)
##   prof      a portfolio of n_l lineup profiles (mix_profiles()): lineup j must match profile j (captain position, 2 QBs or
##             not, K / D/ST / TE in or out, captain's team heavy / even / light), relaxed step by step when nothing fits
##   cpt_rel   a captain must project at least cpt_rel x the best projection at his position in the game (e.g. 0.5): stops a
##             position quota from being filled with punt captains (NA = off)
##   fv        flex values (default proj; e.g. proj - lambda x log(predicted ownership) for leverage)
##   prev      lineups already built (same format): kept, and the new ones must differ from them (to finish a portfolio another way)
##   md, floor_sal: >= md of 6 slots different from every earlier lineup; salary floor
## Every lineup is the highest-projected lineup that satisfies its rules (sequential ILPs, lpSolve, scale 0).

sd_both <- function(z) c(z, z) * 1
## constraint groups for one profile (rows over x = (flex_1..n, cpt_1..n))
sd_prof_rows <- function(d, p, cpt_only = FALSE) {
  n <- nrow(d); P <- d$pos; tA <- d$team == d$team[1]; z <- rep(0, n); g <- list()
  g$cpt <- list(list(a = c(z, (P == p$cpt_pos) * 1), dir = "=", rhs = 1))
  if (cpt_only) return(g)
  g$qb2 <- list(list(a = sd_both(P == "QB"), dir = if (isTRUE(p$qb2)) "=" else "<=", rhs = if (isTRUE(p$qb2)) 2 else 1))
  for (k in c("k", "dst", "te")) { pos <- c(k = "K", dst = "DST", te = "TE")[[k]]
    g[[k]] <- list(list(a = sd_both(P == pos), dir = if (isTRUE(p[[k]])) ">=" else "=", rhs = if (isTRUE(p[[k]])) 1 else 0)) }
  nA <- sd_both(tA); cA <- c(z, tA * 1)                                   # players from team A; captain on team A (0/1)
  g$side <- switch(as.character(p$side),
    heavy = list(list(a = nA - 4 * cA, dir = ">=", rhs = 0), list(a = nA - 4 * cA, dir = "<=", rhs = 2)),     # captain's team 4-5 of 6
    even  = list(list(a = nA, dir = "=", rhs = 3)),
    light = list(list(a = nA + 4 * cA, dir = "<=", rhs = 6), list(a = nA + 4 * cA, dir = ">=", rhs = 4)),     # captain's team 1-2 of 6
    NULL)
  g
}
SD_RELAX <- c("side", "te", "dst", "k", "qb2", "cpt")                     # order in which a profile is relaxed when nothing fits

sd_mix_build <- function(d, n_l = 20, md = 2, floor_sal = 0, oc = NULL, cs_thr = NA, cpt_caps = NULL, prof = NULL, cpt_rel = NA, fv = NULL, prev = NULL) {
  n <- nrow(d); pr <- d$proj; tA <- d$team == d$team[1]; P <- d$pos
  ocv <- if (is.null(oc)) 1.5 * pr else oc
  A <- rbind(c(rep(1, n), rep(0, n)), c(rep(0, n), rep(1, n)), cbind(diag(n), diag(n)), c(d$salary, d$cpt_salary), c(d$salary, d$cpt_salary), sd_both(tA), sd_both(!tA))
  dir <- c("=", "=", rep("<=", n), "<=", ">=", ">=", ">="); rhs <- c(5, 1, rep(1, n), 50000, floor_sal, 1, 1); obj <- c(if (is.null(fv)) pr else fv, ocv)
  if (!is.na(cpt_rel)) { ok <- pr >= cpt_rel * ave(pr, P, FUN = max); if (any(!ok)) { A <- rbind(A, c(rep(0, n), (!ok) * 1)); dir <- c(dir, "="); rhs <- c(rhs, 0) } }
  out <- list(); ccnt <- c(QB = 0, RB = 0, WR = 0, TE = 0, K = 0, DST = 0); relaxed <- 0L
  solve <- function(groups = list(), cp = NA) {
    A2 <- A; d2 <- dir; r2 <- rhs
    add <- function(a, dd, rr) { A2 <<- rbind(A2, a); d2 <<- c(d2, dd); r2 <<- c(r2, rr) }
    if (length(cpt_caps)) for (ps in names(cpt_caps)) if (ccnt[[ps]] >= cpt_caps[[ps]]) add(c(rep(0, n), (P == ps) * 1), "=", 0)
    for (g in groups) for (r in g) add(r$a, r$dir, r$rhs)
    if (!is.na(cp)) { r <- rep(0, 2 * n); r[n + cp] <- 1; add(r, "=", 1) }
    s <- lpSolve::lp("max", obj, A2, d2, r2, all.bin = TRUE, scale = 0); if (s$status != 0) return(NULL)
    sel <- which(round(s$solution) == 1); if (length(sel) != 6) NULL else sel }
  take <- function(sel) { cp <- sel[sel > n] - n; out[[length(out) + 1]] <<- list(cpt = cp, flex = sel[sel <= n])
    if (P[cp] %in% names(ccnt)) ccnt[[P[cp]]] <<- ccnt[[P[cp]]] + 1
    cut <- rep(0, 2 * n); cut[sel] <- 1; A <<- rbind(A, cut); dir <<- c(dir, "<="); rhs <<- c(rhs, 6 - md) }
  for (b in prev) take(c(b$flex, n + b$cpt))
  elig <- if (is.na(cs_thr)) integer() else { e <- which(P %in% c("QB", "RB", "WR", "TE") & pr >= cs_thr); e[order(-pr[e])] }
  used_cpt <- function() vapply(out, `[[`, 0, "cpt")
  if (is.null(prof)) {
    for (cp in head(elig, n_l)) { if (cp %in% used_cpt()) next; if (length(cpt_caps) && P[cp] %in% names(cpt_caps) && ccnt[[P[cp]]] >= cpt_caps[[P[cp]]]) next
      sel <- solve(cp = cp); if (!is.null(sel)) take(sel) }
  } else {
    for (j in seq_len(min(nrow(prof), n_l))) { p <- prof[j, , drop = FALSE]; G <- sd_prof_rows(d, p, cpt_only = !all(c("qb2", "k", "dst", "te", "side") %in% names(prof)))
      cands <- setdiff(elig[P[elig] == p$cpt_pos], used_cpt())
      sel <- NULL
      for (lv in 0:length(SD_RELAX)) { keep <- G[setdiff(names(G), head(SD_RELAX, lv))]
        if (length(cands)) sel <- solve(keep, cands[1]); if (is.null(sel)) sel <- solve(keep); if (!is.null(sel)) { relaxed <- relaxed + (lv > 0); break } }
      if (!is.null(sel)) take(sel) }
  }
  while (length(out) < n_l) { sel <- solve(); if (is.null(sel)) break; take(sel) }
  attr(out, "relaxed") <- relaxed; out
}

## ceiling captain value: projection x the p-quantile of actual/projected for the player's group (stage 3's outcome model: QB / RB /
## WR / TE by projection tercile, K, DST; SF = fit_sim() output with $cuts and $Q on the grid (0:400)/400)
sd_ceiling <- function(d, SF, p = 0.85) {
  g <- d$pos; for (ps in c("QB", "RB", "WR", "TE")) { i <- d$pos == ps; if (any(i) && !is.null(SF$cuts[[ps]])) g[i] <- paste0(ps, findInterval(d$proj[i], SF$cuts[[ps]]) + 1) }
  k <- round(p * 400) + 1; q <- vapply(seq_len(nrow(d)), \(i) { x <- SF$Q[[g[i]]] %||% SF$Q[[d$pos[i]]]; if (is.null(x)) 1 else x[k] }, 0)
  1.5 * d$proj * q
}
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a

## winners' mix: the weighted joint distribution of $100+ lineup profiles (93u lineups.csv), each contest weighted equally within its
## contest type and the types (Play-Action, Millionaire) weighted equally
mix_table <- function(W) {
  W <- W[W$cpt_pos %in% c("QB", "RB", "WR", "TE", "K", "DST"), ]
  W$w <- 1 / ave(rep(1, nrow(W)), W$contest_id, FUN = sum)                    # each contest sums to 1
  W$w <- W$w / ave(W$w, W$tier, FUN = sum) / length(unique(W$tier))         # each type sums to 1 / types
  W$qb2 <- W$n_QB >= 2; W$k <- W$n_K >= 1; W$dst <- W$n_DST >= 1; W$te <- W$n_TE >= 1
  W$side <- ifelse(W$cpt_team_n >= 4, "heavy", ifelse(W$cpt_team_n == 3, "even", "light"))
  T <- aggregate(w ~ cpt_pos + qb2 + k + dst + te + side, data = W, FUN = sum); T$w <- T$w / sum(T$w); T[order(-T$w), ]
}
## n profiles by systematic sampling down the table ordered captain position (most common first), then the other attributes:
## the n lineups reproduce the captain mix (to rounding) and, within each captain position, the mix of the rest
mix_profiles <- function(T, n = 20, cpt_only = FALSE) {
  if (cpt_only) { T <- aggregate(w ~ cpt_pos, data = T, FUN = sum) }
  pw <- tapply(T$w, T$cpt_pos, sum); T$po <- match(T$cpt_pos, names(sort(pw, decreasing = TRUE)))
  T <- if (cpt_only) T[order(T$po), ] else T[order(T$po, -T$qb2, -T$k, -T$dst, -T$te, T$side), ]
  cw <- cumsum(T$w) / sum(T$w); u <- (seq_len(n) - 0.5) / n
  T[findInterval(u, c(0, cw), left.open = TRUE), setdiff(names(T), c("w", "po")), drop = FALSE]
}

## ---- "Winners' mix all": every projected player in at least one lineup (Andrew 2026-12-07; shared copy 2026-12-21) ----
## The same steps as 97s_sd_refresh.R's mixall_build (the live tab), for the back-test (91u_sd_20.R) and the Track record (98s):
## each projected player in none of the base lineups gets the best lineup that includes him (no captain at a position capped at 0,
## >= md of 6 slots different from every lineup), highest-projected first; the base lineups dropped to make room are the last-built
## ones whose players all still appear elsewhere.
##   min_proj   only players projected >= min_proj are forced in (0 = everyone, the live rule)
##   cap_forced the captain caps also bind the forced lineups (live: only a cap of 0 does, so with 4 QB captains already in the base,
##              forced lineups add more: 11 of 20 in LAC @ LV and PIT @ JAX, week 14)
##   protect    base lineups that are never dropped while another one can be (positions in base; 91u's underdog lineups)
## Returns the lineups with attr "forced" (rows of d) and "type" ("base" / "forced"), "from" (position in base, NA = forced)
sd_mixall_build <- function(d, base, n_l = 20, md = 2, caps = NULL, floor_sal = 0, min_proj = 0, cap_forced = FALSE, protect = integer()) {
  n <- nrow(d); tA <- d$team == d$team[1]
  covered <- function(bl) unique(unlist(lapply(bl, \(b) c(b$cpt, b$flex))))
  need <- which(d$proj >= min_proj); unc <- setdiff(need, covered(base)); unc <- unc[order(-d$proj[unc])]
  done <- function(bl, forced, from) structure(bl, forced = forced, from = from, type = ifelse(is.na(from), "forced", "base"))
  if (!length(unc)) return(done(base, integer(), seq_along(base)))
  A <- rbind(c(rep(1, n), rep(0, n)), c(rep(0, n), rep(1, n)), cbind(diag(n), diag(n)), c(d$salary, d$cpt_salary), c(d$salary, d$cpt_salary), sd_both(tA), sd_both(!tA))
  dir <- c("=", "=", rep("<=", n), "<=", ">=", ">=", ">="); rhs <- c(5, 1, rep(1, n), 50000, floor_sal, 1, 1); obj <- c(d$proj, 1.5 * d$proj)
  for (ps in names(caps)[unlist(caps) == 0]) { A <- rbind(A, c(rep(0, n), (d$pos == ps) * 1)); dir <- c(dir, "="); rhs <- c(rhs, 0) }
  cutl <- function(b) { r <- rep(0, 2 * n); r[c(b$flex, n + b$cpt)] <- 1; r }
  for (b in base) { A <- rbind(A, cutl(b)); dir <- c(dir, "<="); rhs <- c(rhs, 6 - md) }
  forced <- list(); fj <- integer(); cp0 <- d$pos[vapply(base, `[[`, 0, "cpt")]
  while (length(unc) && length(forced) < n_l) {
    j <- unc[1]; r <- rep(0, 2 * n); r[c(j, n + j)] <- 1; A2 <- rbind(A, r); d2 <- c(dir, "="); r2 <- c(rhs, 1)
    if (cap_forced) { now <- c(cp0, d$pos[vapply(forced, `[[`, 0, "cpt")])
      for (ps in names(caps)[unlist(caps) > 0]) if (sum(now == ps) >= caps[[ps]]) { A2 <- rbind(A2, c(rep(0, n), (d$pos == ps) * 1)); d2 <- c(d2, "="); r2 <- c(r2, 0) } }
    sv <- lpSolve::lp("max", obj, A2, d2, r2, all.bin = TRUE, scale = 0)
    if (sv$status != 0) { unc <- unc[-1]; next }
    sel <- which(round(sv$solution) == 1); b <- list(cpt = sel[sel > n] - n, flex = sel[sel <= n])
    forced[[length(forced) + 1]] <- b; fj <- c(fj, j)
    A <- rbind(A, cutl(b)); dir <- c(dir, "<="); rhs <- c(rhs, 6 - md); unc <- setdiff(unc, c(b$cpt, b$flex)) }
  keep <- base; from <- seq_along(base)
  while (length(keep) + length(forced) > n_l && length(keep)) {
    must <- intersect(covered(c(keep, forced)), need); drop <- NA; free <- which(!from %in% protect); if (!length(free)) free <- seq_along(keep)
    for (k in rev(free)) { if (all(must %in% covered(c(keep[-k], forced)))) { drop <- k; break } }
    if (is.na(drop)) drop <- max(free)
    keep <- keep[-drop]; from <- from[-drop] }
  done(c(keep, forced), fj, c(from, rep(NA_integer_, length(forced)))) }

## ---- "Model 150 (test)": lineups ranked by their modelled chance of being the best one (Andrew 2026-12-22) ----
## 91w_sd_rankmodel.R's model (passed its preset rule 2026-12-22: closer to the best possible lineup than the live 150 in 506 of 814 games
## that differed, t 3.0; the exact best lineup about as often). Fitted by 91x_sd_rank_fit.R and stored in sd_live_spec.rds as SDS$rank
## (all = every game, for the live tab; by_season = each season left out, for the Track record's backfill).
## The four functions roles / covm / feat / pick are 91w's, unchanged (91x checks that both give the same lineups).
## d: projected players sorted by team, then projection, with proj, salary, cpt_salary, pos, team, fav, spread_team, total.
sd_rank_roles <- function(d) { r <- ave(-d$proj, d$team, d$pos, FUN = \(x) rank(x, ties.method = "first")); lim <- c(QB = 1, RB = 2, WR = 3, TE = 1, K = 1, DST = 1)[d$pos]; ifelse(r <= lim, ifelse(d$pos %in% c("RB", "WR"), paste0(d$pos, r), d$pos), "OTH") }
sd_rank_vv <- function(V) function(pos, proj) { b <- V[pos]; pmax(vapply(b, `[`, 0, 1) + vapply(b, `[`, 0, 2) * proj, 4) }
sd_rank_covm <- function(d, N) { r <- sd_rank_roles(d); s <- sqrt(N$vv(d$pos, d$proj)); k <- outer(seq_along(r), seq_along(r), \(i, j) paste(r[i], r[j], ifelse(d$team[i] == d$team[j], "s", "o"))); R <- matrix(coalesce(unname(N$rho[k]), 0), length(r)); diag(R) <- 1; R * outer(s, s) }
sd_rank_feat <- function(d, C, F, p, N) { n <- nrow(d); m <- length(C); W <- matrix(0, m, n); W[cbind(seq_len(m), C)] <- 1.5; for (k in 1:5) W[cbind(seq_len(m), F[k, ])] <- 1; fl <- W == 1; is <- \(q) (d$pos == q) * 1; cnt <- \(v) as.vector(fl %*% v)
  sdv <- sqrt(pmax(rowSums((W %*% sd_rank_covm(d, N)) * W), 1)); T1 <- d$team == d$team[1]; cp <- d$pos[C]; cA <- T1[C]; own <- \(v) ifelse(cA, cnt(v * T1), cnt(v * !T1)); opp <- \(v) ifelse(cA, cnt(v * !T1), cnt(v * T1)); inn <- \(v) as.vector((W > 0) %*% v)
  nQB <- cnt(is("QB")); nRB <- cnt(is("RB")); nTE <- cnt(is("TE")); nK <- cnt(is("K")); nD <- cnt(is("DST")); oq <- own(is("QB")); xq <- opp(is("QB")); rec <- cp %in% c("WR", "TE"); q1 <- inn(is("QB") * T1) > 0; q2 <- inn(is("QB") * !T1) > 0; d1 <- inn(is("DST") * T1) > 0; d2 <- inn(is("DST") * !T1) > 0; k1 <- inn(is("K") * T1) > 0; k2 <- inn(is("K") * !T1) > 0
  tm <- 1 + own(rep(1, n)); left <- (50000 - d$cpt_salary[C] - cnt(d$salary)) / 1000; nf <- inn(d$fav * 1); sp <- max(abs(d$spread_team)) / 7; tt <- (d$total[1] - 44) / 5; mp <- matrix(d$proj[F], 5); gap <- p[1] - p
  cbind(gap = gap, gap2 = gap^2 / 10, spread = sdv, spread_gap = sdv * gap / 10, c_RB = cp == "RB", c_WR = cp == "WR", c_TE = cp == "TE", c_K = cp == "K", c_DST = cp == "DST", c_proj = d$proj[C], c_value = 1000 * d$proj[C] / d$salary[C],
    f_QB = nQB, f_RB = nRB, f_TE = nTE, f_K = nK, f_DST = nD, two_QBs = (nQB + (cp == "QB")) >= 2, rec_cpt_own_QB = rec & oq > 0, rec_cpt_opp_QB = rec & xq > 0, RB_cpt_own_QB = cp == "RB" & oq > 0, QB_cpt_receivers = (cp == "QB") * own(is("WR") + is("TE")), RB_cpt_own_DST = cp == "RB" & own(is("DST")) > 0,
    DST_against_QB = (d1 & q2) + (d2 & q1), K_with_DST = (d1 & k1) + (d2 & k2), team_4plus = tm >= 4, team_2less = tm <= 2, salary_left = left, salary_left2 = left^2, cheap = cnt((d$salary < 3000) * 1), lowest_proj = do.call(pmin, as.data.frame(t(mp))), from_favourite = nf, favourite_x_spread = nf * sp, c_favourite = d$fav[C], total_x_DST = tt * nD, total_x_K = tt * nK, total_x_QB = tt * nQB) * 1 }
sd_rank_pick <- function(x, o, N, md) { if (md == 0) return(head(o, N)); sel <- integer(); CH <- integer(); n <- max(x$c, x$F); FM <- matrix(FALSE, 0, n); for (r in o) { if (length(sel) >= N) break; if (length(CH) && max((CH == x$c[r]) + rowSums(FM[, x$F[, r], drop = FALSE])) > 6 - md) next; sel <- c(sel, r); CH <- c(CH, x$c[r]); v <- logical(n); v[x$F[, r]] <- TRUE; FM <- rbind(FM, v) }; sel }
## the K highest-projected legal lineups (91w's enum, keeping only what can be among them, so it needs little memory)
sd_rank_top <- function(d, K = 10000L) { n <- nrow(d); C5 <- combn(n - 1L, 5L); tA <- (d$team == d$team[1]) * 1; R <- vector("list", n)
  for (i in seq_len(n)) { o <- seq_len(n)[-i]; F <- matrix(o[C5], 5L); s <- d$cpt_salary[i] + colSums(matrix(d$salary[F], 5L)); tt <- tA[i] + colSums(matrix(tA[F], 5L)); ok <- which(s <= 50000 & tt > 0 & tt < 6); if (!length(ok)) next
    p <- 1.5 * d$proj[i] + colSums(matrix(d$proj[F[, ok, drop = FALSE]], 5L)); k <- head(order(-p), K); R[[i]] <- list(c = rep(i, length(k)), F = F[, ok[k], drop = FALSE], p = p[k]) }
  R <- Filter(Negate(is.null), R); if (!length(R)) return(NULL); p <- unlist(lapply(R, `[[`, "p")); o <- head(order(-p), K); list(c = unlist(lapply(R, `[[`, "c"))[o], F = do.call(cbind, lapply(R, `[[`, "F"))[, o, drop = FALSE], p = p[o]) }
## Returns list(main = lineups at least md of 6 slots apart, pure = the same ranking without that rule), each a list of list(cpt, flex) in
## order of modelled chance; m = SDS$rank$all or SDS$rank$by_season[["2024"]]. More than 32 projected players: the 32 highest projections.
sd_rank_build <- function(d, m, n_l = 150L, md = 2L, K = 10000L) {
  row <- seq_len(nrow(d)); if (nrow(d) > 32) row <- sort(order(-d$proj)[1:32]); d <- d[row, ]
  d$fav <- d$fav %in% TRUE; d$spread_team <- ifelse(is.na(d$spread_team), 0, d$spread_team); d$total <- ifelse(is.na(d$total), 44, d$total)
  x <- sd_rank_top(d, K); if (is.null(x)) return(NULL)
  Z <- sd_rank_feat(d, x$c, x$F, x$p, list(V = m$V, rho = m$rho, vv = sd_rank_vv(m$V))); e <- as.vector(Z[, names(m$coef), drop = FALSE] %*% m$coef); if (anyNA(e)) stop("ranking model: missing features"); o <- order(-e)
  out <- \(k) lapply(k, \(i) list(cpt = row[x$c[i]], flex = row[x$F[, i]]))
  list(main = out(sd_rank_pick(x, o, n_l, md)), pure = out(head(o, n_l))) }
