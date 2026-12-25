## ---- dfs_opt.R: DraftKings lineup simulator and optimizer (cash and large-field tournaments) ----
## Andrew 2026-10-04: lineups for cash and for large tournaments; since 2026-10-29: 20 high-floor + 20 high-ceiling (section 4).
## finishes in the top 1%)), downloadable as a DK upload CSV. Used by 96_dfs_refresh.R; needs dfs_utils.R and lpSolve.
##
## 1. Outcomes: every slate player's DK points simulated jointly, S times. Each player's own distribution is the outcome
##    model at his projection (94's quantile grid; D/ST: the Yahoo bundle's back-test residuals); players in the same game
##    are tied together by a Gaussian copula with 94's role-pair correlations for that game's environment (QB + his
##    receivers, RB + his D/ST, D/ST vs the opposing QB, RB + opposing WR in blowouts, opposing WRs in shootouts, ...).
## 2. The field: F lineups drawn from projected ownership under the $50K cap (60% stack their QB with a teammate). In every
##    simulation two cash lines: the field's 55th percentile (double-ups / 50-50s pay ~ the top 45%) and its 76th
##    (Play-Action / Millionaire pay ~ the top 22-25%); the top-1% line is its 99th.
## 3. Candidates: lineups from an integer program (lpSolve) that maximises points of one simulated week, or the
##    projection with noise and an ownership discount, under different stack rules (none; QB + 1 or 2 pass catchers;
##    + a bring-back; RB + his D/ST). Each candidate's P(cash) and P(top 1%) = its share of simulations above the line.
## 4. Portfolios (Andrew 2026-10-29, from the 2023-26 back-tests 91b / 91c on real Play-Action + Millionaire results):
##    cash ("cash" page, double-ups; Andrew 2026-10-29: keep it, 7-8 of 10 cashed) = the 10 best simulated P(beat the 55th
##      percentile), each differing by 3+ players (as since 2026-10-04);
##    high floor ("floor" page, tournament cashing) = the 20 best projections with a QB stack (QB + 1+ of his WR / TE) and no player facing our
##      own D/ST, each differing by 3+ players (most cashes: 8.4 / 9.7 of 20 per week in the Millionaire / Play-Action);
##    high ceiling ("gpp" page) = ~2,500 candidate lineups (projection x noise, random stack rules, some with a $49.9K floor
##      or a light ownership discount; nobody facing our D/ST) ranked by the trait model (91c: which traits finish top 1%
##      at equal projection: projection, QB stacks, lower total ownership ...); the 20 best, 3+ players different
##      (out of sample: top 0.1% in 7 of 116 contest-weeks vs 0, about 1-1.5 fewer cashes, same money).
##    The simulation (1-3) still gives every lineup's P(cash) / P(top 1%) / P(top 0.01%) for the page.
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr) })

## Tournament target (Andrew 2026-10-04, NFL $700K Play-Action: $3, 277,447 entries, 20-entry max, $50K to 1st): 20 lineups
## maximising P(at least one finishes in the top 0.01%, about the top 28 places), which is where the prize money is.
## max ceiling (Andrew 2026-10-30; 91e build search, 527K back-test lineups): QB + 3 receivers + a bring-back, >= $49.9K, aimed at the
## 90th percentile, no ownership discount, nobody facing our D/ST
MAX_RECIPE <- list(k = 3, bb = TRUE, floor = 49900, aim = "ceil", fade = 0, sd = 0.20, n = 20, tries = 600)
## Millionaire 150 (Andrew 2026-11-08; 91j / 91k / 91l back-tests on 58 real 2023-26 Millionaires, objective capped ROI with
## the most cashes while keeping the top-0.1% finishes): build "A" = 60% high floor (best projections with QB + 1+ of his
## WR / TE, nobody facing our D/ST), then 25% Max-recipe lineups (QB + 3 + bring-back, >= $49.9K, 90th pct x noise; 2/3 plain,
## 1/3 light ownership fade) ranked by ceiling, then the rest high floor again; every lineup >= 3 players different, no caps.
## In sample: 55.8 cashes of 150 a week (base 39.9), capped ROI +11.5% (base -7.7%), top 0.1% in 15 of 58 weeks.
MILLY150 <- list(n = 150, core_first = 0.6, max_share = 0.25, min_diff = 3, core_draws = 1200, draws = 450, light_share = 1 / 3, light_fade = 0.3)
## Millionaire 150, TOP FINISHES (test; Andrew 2026-12-24: "two different 150 models"; 91z back-test on 58 real Millionaires, build "cover150"):
## the 150 are chosen TOGETHER on simulated weeks. u = how close a lineup comes to that week's top-0.01% score (1 = there, 0.5 = at the
## top-0.1% score); each pick is the lineup that adds the most to the expected u of the set's BEST lineup, >= 3 players different.
## 91z: closer to the real top-0.01% score than MILLY150 on average (u .413 vs .368, t 1.4: not proven), top 0.1% in 16 of 58 slates vs 15,
## 27% of entries paid vs 37%. Candidate mix, simulation sizes and the rule are 91z's.
TOP150 <- list(n = 150, S = 6000, F = 20000, seed = 2026, n_ceil = 3500, n_max = 600, n_maxl = 300, n_qb2 = 300, n_fade = 400, n_core = 200, light_fade = 0.3)
OPT <- list(S = 10000, F = 20000, cash_q = 0.55, gcash_q = 0.76, top_q = 0.99, n_gpp_cand = 2500, n_cash_cand = 300, n_lineups = 10, floor_n = 20,
            gpp_n = 20, gpp_top = 1e-4, contest_n = 277447, min_diff = 3, max_expo_frac = 0.5, smooth = 2.5,
            field_stack = 0.60, cap = 50000, field_min_sal = 48500, seed = 7)

## ---- quantile functions ----
## player rows: matrix of quantiles on a fine u grid, from 94's quantile grid (skill) or the D/ST residual kernel
OPT_U <- c(0.001, seq(0.02, 0.98, by = 0.02), 0.999)
q_skill <- function(v, pos, qg, tail = NULL) {
  taus <- sort(unique(qg$tau)); out <- matrix(NA_real_, length(v), length(OPT_U))
  for (p in unique(pos)) { i <- which(pos == p); r <- qg[qg$pos == p, ]
    b0 <- r$coef[r$term == "(Intercept)"][match(taus, r$tau[r$term == "(Intercept)"])]
    b1 <- r$coef[r$term == "v"][match(taus, r$tau[r$term == "v"])]
    Q <- outer(v[i], b1) + matrix(b0, length(i), length(taus), byrow = TRUE); Q <- t(apply(Q, 1, sort)); Q <- matrix(Q, nrow = length(i))
    j90 <- which.min(abs(taus - 0.90)); n <- ncol(Q)
    s <- pmax((Q[, n] - Q[, j90]) / log((1 - taus[j90]) / (1 - taus[n])), 0.5)
    lo <- pmax(-2, Q[, 1] - (Q[, 3] - Q[, 1]))
    hi <- Q[, n] + s * log((1 - taus[n]) / 0.001)
    out[i, ] <- cbind(lo, Q, hi)
    ## boom tail (94 section 5b, 94b): above the 90th percentile, generalised Pareto quantiles instead of the exponential extension
    if (!is.null(tail) && any(tail$pos == p)) { tp <- dk_tail_par(v[i], p, tail); j <- which.min(abs(OPT_U - 0.90)); hiu <- which(OPT_U > OPT_U[j])
      q90 <- out[i, j]
      for (jj in hiu) out[i, jj] <- q90 + dk_gpd_Q((1 - OPT_U[jj]) / (1 - OPT_U[j]), tp$scale, tp$shape)
      out[i, ] <- t(apply(out[i, , drop = FALSE], 1, cummax)) } }
  out
}
q_dst <- function(proj, unc) {
  wq <- function(x, w, p) { o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w); vapply(p, \(pp) x[which(cw >= pp)[1]], 0) }
  t(vapply(proj, \(p) { w <- dnorm((unc$proj - p) / unc$bw); wq(p + unc$resid, w, OPT_U) }, numeric(length(OPT_U))))
}
## u (n x S) -> points through each row's quantile function (linear between grid points)
u_to_pts <- function(Q, U) {
  out <- matrix(0, nrow(U), ncol(U)); k <- findInterval(U, OPT_U, all.inside = TRUE)
  K <- matrix(k, nrow(U)); w <- (U - OPT_U[K]) / (OPT_U[K + 1] - OPT_U[K])
  for (i in seq_len(nrow(U))) { kk <- K[i, ]; out[i, ] <- Q[i, kk] + w[i, ] * (Q[i, kk + 1] - Q[i, kk]) }
  out
}

## ---- 1. Correlated outcomes ----
## P: players (id, pos, team, opp, game_id, proj, role, env, fav, q = quantile rows). cor: 94's table
near_pd <- function(C) { e <- eigen(C, symmetric = TRUE); C2 <- e$vectors %*% diag(pmax(e$values, 1e-4)) %*% t(e$vectors)
  d <- sqrt(diag(C2)); C2 / outer(d, d) }
sim_outcomes <- function(P, Q, cor, S, seed) {
  set.seed(seed); Z <- matrix(0, nrow(P), S)
  for (g in unique(P$game_id)) {
    i <- which(P$game_id == g); n <- length(i)
    C <- diag(n)
    if (!is.null(cor) && n > 1) for (a in 1:(n - 1)) for (b in (a + 1):n) {
      ia <- i[a]; ib <- i[b]; same <- P$team[ia] == P$team[ib]
      r <- dfs_pair_r(cor, same, P$role[ia], P$role[ib], P$env[ia], if (!same && P$env[ia] == "blow") P$fav[ia] else NA)
      C[a, b] <- C[b, a] <- r }
    L <- chol(near_pd(C))
    Z[i, ] <- t(L) %*% matrix(rnorm(n * S), n, S)
  }
  u_to_pts(Q, pnorm(Z))
}

## ---- 2. The simulated field ----
## Entrants' lineups are sampled from P(lineup) proportional to the product of per-player weights over all valid lineups
## (9 slots, $48.5K-$50K: real entrants leave little salary unused), by Gibbs sampling: swap one slot at a time for a
## player drawn from those that keep the lineup valid, 25 swaps between recorded lineups. Receivers on the lineup's QB's
## team get a stacking boost. The weights are tuned (iterative proportional fitting, 5 rounds) until the field's exposure
## to every player matches our projected ownership.
FIELD_SLOTS <- list("QB", "RB", "RB", "WR", "WR", "WR", "TE", c("RB", "WR", "TE"), "DST")
sim_field <- function(P, F, opt = OPT, seed = 11, say = message) {
  set.seed(seed); n <- nrow(P); sal <- P$salary
  pools <- lapply(FIELD_SLOTS, \(ps) which(P$pos %in% ps))
  target <- pmin(pmax(coalesce(P$own, 0), 0.001), 0.95); wt <- target
  ## start: the projection-maximising lineup (valid by construction), in slot order
  l <- dk_slots(lp_solve_lineup(P$dk_proj, lp_base(P, opt$cap), list(A = list(), dir = c(), rhs = c())), P)
  rec <- P$pos %in% c("WR", "TE"); boost <- 1 + opt$field_stack * 6
  chain <- function(m, thin = 25) {
    out <- matrix(NA_integer_, m, 9)
    for (e in seq_len(m)) {
      for (t in seq_len(thin)) {
        j <- sample.int(9, 1); cand <- pools[[j]]; cand <- cand[!cand %in% l[-j]]
        so <- sum(sal[l[-j]]); ok <- cand[so + sal[cand] <= opt$cap & so + sal[cand] >= opt$field_min_sal]
        if (!length(ok)) next
        w <- wt[ok] * ifelse(rec[ok] & P$team[ok] == P$team[l[1]], boost, 1)
        l[j] <<- if (length(ok) == 1) ok else sample(ok, 1, prob = w) }
      out[e, ] <- l }
    out }
  for (round in 1:5) { L <- chain(600); ex <- pmax(tabulate(L, n) / nrow(L), 0.25 / nrow(L))
    wt <- wt * (target / ex)^0.8; wt <- wt / mean(wt) }
  L <- chain(F); ex <- tabulate(L, n) / nrow(L)
  stk <- mean(vapply(seq_len(nrow(L)), \(k) any(rec[L[k, ]] & P$team[L[k, ]] == P$team[L[k, 1]]), TRUE))
  say(sprintf("opt: field exposure vs projected ownership: correlation %.3f, mean |gap| %.1f points among players owned 5%%+; %.0f%% QB stacks; mean salary $%s",
              cor(ex, target), 100 * mean(abs(ex - target)[target >= 0.05]), 100 * stk, format(round(mean(rowSums(matrix(sal[L], nrow(L))))), big.mark = ",")))
  L
}
## lineup matrix (k x 9 player indices) -> scores in every simulation (k x S), in chunks
lineup_scores <- function(L, X) { k <- nrow(L); out <- matrix(0, k, ncol(X))
  for (j in 1:9) out <- out + X[L[, j], , drop = FALSE]
  out }

## ---- 3. Candidates (integer program) ----
STACKS <- list(none = list(k = 0, bb = FALSE, rbd = FALSE), qb1 = list(k = 1, bb = FALSE, rbd = FALSE),
               qb2 = list(k = 2, bb = FALSE, rbd = FALSE), qb1_bb = list(k = 1, bb = TRUE, rbd = FALSE),
               qb2_bb = list(k = 2, bb = TRUE, rbd = FALSE), qb1_rbd = list(k = 1, bb = FALSE, rbd = TRUE),
               qb2_bb_rbd = list(k = 2, bb = TRUE, rbd = TRUE))
lp_base <- function(P, cap) {
  n <- nrow(P); A <- list(); dir <- c(); rhs <- c()
  add <- function(a, d, r) { A[[length(A) + 1]] <<- a; dir <<- c(dir, d); rhs <<- c(rhs, r) }
  add(P$salary, "<=", cap)
  for (p in c("QB", "DST")) add(as.numeric(P$pos == p), "=", 1)
  add(as.numeric(P$pos == "RB"), ">=", 2); add(as.numeric(P$pos == "RB"), "<=", 3)
  add(as.numeric(P$pos == "WR"), ">=", 3); add(as.numeric(P$pos == "WR"), "<=", 4)
  add(as.numeric(P$pos == "TE"), ">=", 1); add(as.numeric(P$pos == "TE"), "<=", 2)
  add(as.numeric(P$pos %in% c("RB", "WR", "TE")), "=", 7)
  list(A = A, dir = dir, rhs = rhs)
}
lp_stack <- function(P, st) {
  A <- list(); dir <- c(); rhs <- c(); n <- nrow(P)
  add <- function(a, d, r) { A[[length(A) + 1]] <<- a; dir <<- c(dir, d); rhs <<- c(rhs, r) }
  for (q in which(P$pos == "QB")) {
    if (st$k > 0) { a <- as.numeric(P$team == P$team[q] & P$pos %in% c("WR", "TE")); a[q] <- -st$k; add(a, ">=", 0) }
    if (st$bb) { a <- as.numeric(P$team == P$opp[q] & P$pos %in% c("WR", "TE", "RB")); a[q] <- -1; add(a, ">=", 0) }
  }
  if (st$rbd) for (dd in which(P$pos == "DST")) { a <- as.numeric(P$team == P$team[dd] & P$pos == "RB"); a[dd] <- -1; add(a, ">=", 0) }
  list(A = A, dir = dir, rhs = rhs)
}
lp_solve_lineup <- function(w, base, stk) {
  A <- do.call(rbind, c(base$A, stk$A)); r <- lpSolve::lp("max", w, A, c(base$dir, stk$dir), c(base$rhs, stk$rhs), all.bin = TRUE)
  if (r$status != 0) return(NULL)
  which(r$solution > 0.5)
}
## order a lineup's 9 players into DK's slots: QB, RB, RB, WR, WR, WR, TE, FLEX, DST
dk_slots <- function(l, P) {
  qb <- l[P$pos[l] == "QB"]; dst <- l[P$pos[l] == "DST"]
  rb <- l[P$pos[l] == "RB"]; wr <- l[P$pos[l] == "WR"]; te <- l[P$pos[l] == "TE"]
  ## FLEX = the extra player at the latest-kickoff slot (late-swap friendly)
  fl_c <- c(if (length(rb) == 3) rb, if (length(wr) == 4) wr, if (length(te) == 2) te)
  fl <- fl_c[which.max(as.numeric(P$ko[fl_c]))]
  rb <- setdiff(rb, fl); wr <- setdiff(wr, fl); te <- setdiff(te, fl)
  c(qb, rb[1:2], wr[1:3], te[1], fl, dst)
}
stack_label <- function(l, P) {
  qb <- l[P$pos[l] == "QB"]; mates <- sum(P$team[l] == P$team[qb] & P$pos[l] %in% c("WR", "TE"))
  bb <- any(P$team[l] == P$opp[qb] & P$pos[l] %in% c("WR", "TE", "RB")); dst <- l[P$pos[l] == "DST"]
  rbd <- any(P$team[l] == P$team[dst] & P$pos[l] == "RB"); dvq <- P$opp[dst] == P$team[qb]
  paste0(if (mates == 0) "no QB stack" else sprintf("QB + %d", mates), if (bb) " + bring-back" else "", if (rbd) ", RB + his D/ST" else "",
         if (dvq) ", D/ST vs own QB" else "")
}

## ---- 4. Portfolios ----
pick_cash <- function(pc, Lc, n, min_diff) { o <- order(-pc); keep <- integer()
  for (k in o) { if (length(keep) >= n) break
    if (all(vapply(keep, \(j) 9 - length(intersect(Lc[k, ], Lc[j, ])) >= min_diff, TRUE))) keep <- c(keep, k) }
  keep }
## tournament: greedy on P(at least one of the portfolio in the elite band). h = each candidate's (smoothed) chance of
## clearing the elite line in every simulation; a candidate's gain = sum over sims of P(none so far) x its h, divided by
## (1 + its expected duplicates in the contest: an elite score shared with copies of the same lineup splits the prize)
pick_gpp <- function(h, Lc, n, min_diff, max_expo, dup = rep(0, nrow(h))) { keep <- integer(); miss <- rep(1, ncol(h)); expo <- integer()
  for (it in 1:n) {
    ok <- vapply(seq_len(nrow(h)), \(k) { if (k %in% keep) return(FALSE)
      if (length(keep) && !all(vapply(keep, \(j) 9 - length(intersect(Lc[k, ], Lc[j, ])) >= min_diff, TRUE))) return(FALSE)
      if (length(expo) && any(Lc[k, ] %in% as.integer(names(expo)[expo >= max_expo]))) return(FALSE); TRUE }, TRUE)
    if (!any(ok)) break
    gain <- drop(h %*% miss) / (1 + dup); gain[!ok] <- -1
    k <- which.max(gain); keep <- c(keep, k); miss <- miss * (1 - h[k, ])
    tb <- table(c(as.integer(unlist(lapply(keep, \(j) Lc[j, ])))))
    expo <- setNames(as.integer(tb), names(tb)) }
  keep }

## top-finish portfolio (91z): exact greedy with lazy evaluation (a candidate's gain can only shrink as the set grows).
## U: simulated weeks x candidates (u of each lineup in each week); Inc: candidates x players (0 / 1)
cover_pick <- function(U, Inc, k, max_overlap = 6) {
  nL <- ncol(U); cur <- numeric(nrow(U)); maxov <- numeric(nL); gain <- colMeans(U); stamp <- integer(nL); keep <- integer()
  for (r in seq_len(k)) {
    repeat { j <- which.max(gain); if (gain[j] < 0 || stamp[j] == r) break
      gain[j] <- mean(pmax(U[, j] - cur, 0)); stamp[j] <- r }
    if (gain[j] < 0) break
    keep <- c(keep, j); cur <- pmax(cur, U[, j]); maxov <- pmax(maxov, drop(Inc %*% Inc[j, ])); gain[maxov > max_overlap] <- -1 }
  keep }
## the 150 lineups (rows of sorted indices into P). have_*: lineups dfs_optimize already built, reused to save time
top150_build <- function(P, Q, cor, have_ceil, have_max, have_core, cap = 50000, tp = TOP150, say = message) {
  t0 <- Sys.time(); if (exists(".Random.seed", globalenv())) { rs <- get(".Random.seed", globalenv()); on.exit(assign(".Random.seed", rs, globalenv()), add = TRUE) }
  set.seed(tp$seed + 1)
  P$own <- pmax(coalesce(P$own_milly %||% P$own, P$own, 0), 0.0005)            # this contest's ownership (candidates and field), as 91z
  q90 <- Q[, which.min(abs(OPT_U - 0.9))]; base <- lp_base(P, cap); nvd <- lp_no_vs_dst(P); flc <- list(A = list(P$salary), dir = ">=", rhs = 49900)
  cands <- c(have_ceil, have_max, head(have_core, tp$n_core)); add <- function(l) if (!is.null(l)) cands[[length(cands) + 1]] <<- l; n <- nrow(P)
  for (it in seq_len(max(0, tp$n_ceil - length(have_ceil)))) { st <- STACKS[[sample(length(STACKS), 1)]]; ex <- lp_join(lp_stack(P, st), nvd); if (runif(1) < 0.3) ex <- lp_join(ex, flc)
    add(lp_solve_lineup(P$dk_proj * exp(rnorm(n, 0, sample(c(0.08, 0.15, 0.25, 0.40), 1))) * (if (runif(1) < 0.25) (1 - P$own)^runif(1, 0.05, 0.5) else 1), base, ex)) }
  exm <- lp_join(lp_stack(P, list(k = MAX_RECIPE$k, bb = MAX_RECIPE$bb, rbd = FALSE)), nvd, flc)
  for (it in seq_len(max(0, tp$n_max + tp$n_maxl - length(have_max)))) add(lp_solve_lineup(q90 * exp(rnorm(n, 0, MAX_RECIPE$sd)) * (if (it %% 3 == 0) (1 - P$own)^tp$light_fade else 1), base, exm))
  ex2 <- lp_join(lp_stack(P, STACKS$qb2), nvd, flc)
  for (it in seq_len(tp$n_qb2)) add(lp_solve_lineup(P$dk_proj * exp(rnorm(n, 0, 0.25)) * (1 - P$own)^0.3, base, ex2))
  for (it in seq_len(tp$n_fade)) add(lp_solve_lineup(P$dk_proj * exp(rnorm(n, 0, 0.2)) * (1 - P$own)^runif(1, 0.7, 1.3), base, lp_join(lp_stack(P, STACKS[[sample(c("qb1", "qb2"), 1)]]), nvd)))
  L <- do.call(rbind, lapply(cands, sort)); L <- L[!duplicated(L) & apply(L, 1, \(l) length(unique(P$game_id[l])) >= 2), , drop = FALSE]; nL <- nrow(L)
  X <- sim_outcomes(P, Q, cor, tp$S, tp$seed)                                   # its own simulated weeks: the page's odds come from others
  FL <- sim_field(P, tp$F, OPT, seed = tp$seed, say = function(...) invisible(NULL)); nF <- nrow(FL); kk <- nF + 1 - c(max(1, floor(nF * 1e-4)), max(1, floor(nF * 1e-3)))
  bar <- matrix(NA_real_, tp$S, 2)
  for (ch in split(seq_len(tp$S), ceiling(seq_len(tp$S) / 500))) bar[ch, ] <- t(apply(lineup_scores(FL, X[, ch, drop = FALSE]), 2, \(v) sort(v, partial = sort(kk))[kk]))
  g <- pmax(bar[, 1] - bar[, 2], 1); U <- matrix(0, tp$S, nL)
  for (b in split(seq_len(nL), ceiling(seq_len(nL) / 500))) U[, b] <- 2^(-pmax(bar[, 1] - t(lineup_scores(L[b, , drop = FALSE], X)), 0) / g)
  Inc <- matrix(0, nL, n); Inc[cbind(rep(seq_len(nL), 9), c(L))] <- 1
  k <- cover_pick(U, Inc, tp$n)
  say(sprintf("opt: %d top-finish Millionaire lineups chosen together from %d candidates (%.0f s)", length(k), nL, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  L[k, , drop = FALSE]
}

## ---- 4b. Rules and traits (Andrew 2026-10-29; 91c_dfs_traits.R fits the trait model on the same traits) ----
## no player facing our own D/ST: x_dst + x_p <= 1 for every skill player p on the team our D/ST plays
lp_no_vs_dst <- function(P) {
  A <- list(); n <- nrow(P)
  for (d in which(P$pos == "DST")) for (p in which(P$team == P$opp[d] & P$pos != "DST")) { a <- numeric(n); a[c(d, p)] <- 1; A[[length(A) + 1]] <- a }
  list(A = A, dir = rep("<=", length(A)), rhs = rep(1, length(A)))
}
lp_join <- function(...) { l <- list(...); list(A = do.call(c, lapply(l, `[[`, "A")), dir = do.call(c, lapply(l, `[[`, "dir")), rhs = do.call(c, lapply(l, `[[`, "rhs"))) }
## the n best lineups by w under extra constraints, each differing from the earlier ones by min_diff+ players (and 2+ games)
lp_best_n <- function(P, w, base, extra, n, min_diff, prior = list()) {
  out <- list(); cuts <- list(A = list(), dir = c(), rhs = c())
  for (l in prior) { a <- numeric(nrow(P)); a[l] <- 1; cuts <- lp_join(cuts, list(A = list(a), dir = "<=", rhs = 9 - min_diff)) }   # differ from earlier picks too
  while (length(out) < n) { l <- lp_solve_lineup(w, base, lp_join(extra, cuts)); if (is.null(l)) break
    a <- numeric(nrow(P)); a[l] <- 1
    if (length(unique(P$game_id[l])) >= 2) { out[[length(out) + 1]] <- sort(l); cuts <- lp_join(cuts, list(A = list(a), dir = "<=", rhs = 9 - min_diff)) }
    else cuts <- lp_join(cuts, list(A = list(a), dir = "<=", rhs = 8)) }
  out
}
TRAIT_TERMS <- c("z_proj", "z_up", "mates", "bbf", "qb_rb", "rb_dst", "vs_dst", "max_game", "n_games", "flex_rb", "flex_te", "rb_pair", "mini_stack",
                 "sal_left", "z_own", "n_low", "n_chalk", "n_punt", "n_stud", "top_game", "z_imp", "qb_sal", "dst_sal")
## traits of lineups L (rows of indices into P). P needs pos, team, opp, game_id, salary, own, imp_team (the player's team
## implied total), total_g (his game's total)
lineup_traits <- function(L, P) {
  nL <- nrow(L); pos <- P$pos; tm <- P$team; op <- P$opp; gm <- P$game_id; sal <- P$salary; own <- P$own
  top_g <- P$game_id[which.max(P$total_g)]
  out <- vector("list", nL)
  for (i in seq_len(nL)) { l <- L[i, ]; q <- l[pos[l] == "QB"][1]; d <- l[pos[l] == "DST"][1]; sk <- l[pos[l] != "DST"]
    rb <- l[pos[l] == "RB"]; nrb <- length(rb); nte <- sum(pos[l] == "TE")
    tt <- table(tm[sk[pos[sk] %in% c("RB", "WR", "TE")]]); tt <- tt[names(tt) != tm[q]]
    out[[i]] <- c(qb_mates = sum(tm[l] == tm[q] & pos[l] %in% c("WR", "TE")), bb = sum(tm[l] == op[q] & pos[l] %in% c("WR", "TE", "RB")),
      qb_rb = as.numeric(any(tm[rb] == tm[q])), rb_dst = as.numeric(any(tm[rb] == tm[d])), vs_dst = sum(tm[sk] == op[d]),
      max_game = max(table(gm[sk])), n_games = length(unique(gm[l])),
      flex_rb = as.numeric(nrb == 3), flex_te = as.numeric(nte == 2), rb_pair = as.numeric(nrb >= 2 && any(duplicated(tm[rb]))),
      mini_stack = as.numeric(length(tt) && max(tt) >= 2),
      sal_left = (50000 - sum(sal[l])) / 100, own_sum = 100 * sum(own[l]), n_low = sum(own[l] < 0.05), n_chalk = sum(own[l] >= 0.25),
      n_punt = sum(sal[sk] <= 4000), n_stud = sum(sal[sk] >= 8000), top_game = sum(gm[sk] == top_g),
      imp_qb = P$imp_team[q], qb_sal = sal[q] / 1000, dst_sal = sal[d] / 1000) }
  as_tibble(do.call(rbind, out))
}
## one slate's candidate set -> model inputs (z = within the set: the model compares lineups of the same slate)
trait_design <- function(Tt) {
  zs <- function(x) { s <- sd(x, na.rm = TRUE); if (!is.finite(s) || s == 0) s <- 1; (x - mean(x, na.rm = TRUE)) / s }
  Tt |> mutate(z_proj = zs(proj), z_up = zs(ceil - proj), z_own = zs(own_sum), z_imp = coalesce(zs(imp_qb), 0),
               mates = factor(pmin(qb_mates, 3), levels = 0:3), bbf = factor(pmin(bb, 2), levels = 0:2))
}
## linear predictor of P(top 1%) (log-odds, up to the slate's constant) from the trait model M (91c: M$b)
trait_score <- function(Tt, M) {
  rhs <- as.formula(paste("~", paste(TRAIT_TERMS, collapse = " + ")))
  X <- model.matrix(rhs, model.frame(rhs, trait_design(Tt), na.action = na.pass))[, -1, drop = FALSE]; X[is.na(X)] <- 0
  b <- M$b[intersect(names(M$b), colnames(X))]; drop(X[, names(b), drop = FALSE] %*% b)
}

## ---- main ----
## rows: 96's slate table (pos QB/RB/WR/TE/DST, salary, dk_proj, own, team, opp, game_id, ko, dk_id, implied, spread ...)
dfs_optimize <- function(rows, S_spec, dst_unc, env_tab, opt = OPT, say = message, trait_model = NULL) {
  t0 <- Sys.time(); el <- function() as.numeric(difftime(Sys.time(), t0, units = "secs"))
  P <- rows |> filter(pos %in% c("QB", "RB", "WR", "TE", "DST"), !is.na(salary), !is.na(dk_proj), dk_proj > 0,
                      !(inj_out %in% TRUE), !(dk_status %in% c("O", "OUT", "IR", "Out"))) |>
    mutate(own = coalesce(own, 0)) |> arrange(game_id, team, pos, desc(dk_proj))
  P$role <- dfs_roles(P$game_id, P$team, P$pos, P$dk_proj)
  P <- P |> left_join(env_tab, by = c("game_id", "team"))
  P$env <- coalesce(P$env, "norm"); P$fav <- coalesce(P$fav, FALSE)
  ## team implied totals (skill rows carry their team's; D/ST rows carry the opponent's) and game totals, for the traits
  ti <- P |> filter(pos != "DST", !is.na(implied)) |> distinct(team, .keep_all = TRUE) |> select(team, game_id, imp_team = implied)
  P$imp_team <- ti$imp_team[match(P$team, ti$team)]
  gt <- ti |> group_by(game_id) |> summarise(total_g = sum(imp_team), .groups = "drop"); P$total_g <- coalesce(gt$total_g[match(P$game_id, gt$game_id)], 0)
  ## quantile rows
  Q <- matrix(NA_real_, nrow(P), length(OPT_U)); sk <- P$pos != "DST"
  Q[sk, ] <- q_skill(P$dk_proj[sk], P$pos[sk], S_spec$qgrid, S_spec$tail)
  if (any(!sk)) Q[!sk, ] <- q_dst(P$dk_proj[!sk], dst_unc)
  X <- sim_outcomes(P, Q, S_spec$cor, opt$S, opt$seed)
  say(sprintf("opt: %d players, %d simulations (%.0f s)", nrow(P), opt$S, el()))
  ## the field; per simulation: cash line (55th pct), top 1%, top 0.1%, and the elite line = the k-th best field score
  ## with k = F x gpp_top (F = 20,000, top 0.01%: the 2nd best), i.e. "beats all but 0.01% of the field"
  FL <- sim_field(P, opt$F, opt, say = say); nF <- nrow(FL)
  kk <- c(cash = round(opt$cash_q * nF), gcash = round(opt$gcash_q * nF), top = round(opt$top_q * nF), top01 = round(0.999 * nF), elite = nF - max(1, round(nF * opt$gpp_top)) + 1)
  lines <- matrix(NA_real_, opt$S, length(kk), dimnames = list(NULL, names(kk)))
  for (ch in split(seq_len(opt$S), ceiling(seq_len(opt$S) / 500))) {
    FS <- matrix(0, nF, length(ch)); for (j in 1:9) FS <- FS + X[FL[, j], ch, drop = FALSE]
    lines[ch, ] <- t(apply(FS, 2, \(v) sort(v, partial = kk)[kk])) }
  field_own <- tabulate(FL, nrow(P)) / nF
  fkey <- apply(t(apply(FL, 1, sort)), 1, paste, collapse = "-")
  say(sprintf("opt: field of %s lineups; median lines: double-up %.1f, tournament cash %.1f, top 1%% %.1f, top 0.1%% %.1f, top %s%% %.1f (%.0f s)", format(nF, big.mark = ","),
              median(lines[, "cash"]), median(lines[, "gcash"]), median(lines[, "top"]), median(lines[, "top01"]), format(100 * opt$gpp_top), median(lines[, "elite"]), el()))
  ## candidates. Tournament: lineups that are best in one simulated week (with and without an ownership discount), and
  ## projection / ceiling lineups that pay for ownership (game theory: a player the field owns at 40% lifts 40% of the
  ## field when he hits, so he barely moves you up; the elite target already rewards being different, this widens the
  ## search toward low-owned builds). Cash: projection + noise with a small variance penalty.
  base <- lp_base(P, opt$cap); cands <- list(); typ <- c(); set.seed(opt$seed + 1)
  q90 <- Q[, which.min(abs(OPT_U - 0.9))]
  nvd <- lp_no_vs_dst(P); floor_c <- list(A = list(P$salary), dir = ">=", rhs = 49900)
  ## high floor: the 20 best projections with a QB stack and nobody facing our D/ST
  hf <- lp_best_n(P, P$dk_proj, base, lp_join(lp_stack(P, STACKS$qb1), nvd), opt$floor_n, opt$min_diff)
  for (l in hf) { cands[[length(cands) + 1]] <- l; typ <- c(typ, "floor") }
  say(sprintf("opt: %d high-floor lineups (%.0f s)", length(hf), el()))
  ## max ceiling: MAX_RECIPE draws until 20 lineups that each differ by 3+ players
  mr <- MAX_RECIPE; mx <- list(); exm <- lp_join(lp_stack(P, list(k = mr$k, bb = mr$bb, rbd = FALSE)), nvd, list(A = list(P$salary), dir = ">=", rhs = mr$floor))
  for (it in seq_len(mr$tries)) { if (length(mx) >= mr$n) break
    w <- (if (mr$aim == "ceil") q90 * exp(rnorm(nrow(P), 0, mr$sd)) else P$dk_proj * exp(rnorm(nrow(P), 0, mr$sd))) * (1 - P$own)^mr$fade
    l <- lp_solve_lineup(w, base, exm); if (is.null(l) || length(unique(P$game_id[l])) < 2) next; l <- sort(l)
    if (all(vapply(mx, \(j) 9 - length(intersect(l, j)) >= opt$min_diff, TRUE))) mx[[length(mx) + 1]] <- l }
  for (l in mx) { cands[[length(cands) + 1]] <- l; typ <- c(typ, "max") }
  say(sprintf("opt: %d max-ceiling lineups (%.0f s)", length(mx), el()))
  ## Millionaire 150 (MILLY150, build A): high floor core, then the Max-recipe slice by ceiling, then the rest high floor
  m1 <- MILLY150; ml <- list()
  if (isTRUE(opt$milly150 %||% TRUE)) {
    exq <- lp_join(lp_stack(P, STACKS$qb1), nvd); own_m <- coalesce(P$own_milly %||% P$own, P$own)
    ## candidate pools (as the back-test's): near-best projections under the high-floor rules (projection x small noise, plus the
    ## exact high-floor lineups), and Max-recipe draws; then greedy, every pick >= min_diff different from all earlier picks
    keyf <- function(x) vapply(x, paste, "", collapse = "-")
    core <- hf; for (it in seq_len(m1$core_draws)) { l <- lp_solve_lineup(P$dk_proj * exp(rnorm(nrow(P), 0, sample(c(0.03, 0.06, 0.10, 0.15), 1))), base, exq)
      if (!is.null(l) && length(unique(P$game_id[l])) >= 2) core[[length(core) + 1]] <- sort(l) }
    core <- core[!duplicated(keyf(core))]; core <- core[order(-vapply(core, \(l) sum(P$dk_proj[l]), 0))]
    dr <- list(); for (it in seq_len(m1$draws)) { w <- q90 * exp(rnorm(nrow(P), 0, mr$sd)) * (if (it <= m1$draws * m1$light_share) (1 - own_m)^m1$light_fade else 1)
      l <- lp_solve_lineup(w, base, exm); if (!is.null(l) && length(unique(P$game_id[l])) >= 2) dr[[length(dr) + 1]] <- sort(l) }
    dr <- dr[!duplicated(keyf(dr))]; dr <- dr[order(-vapply(dr, \(l) sum(q90[l]), 0))]
    greedy <- function(pool, k) { got <- 0; for (l in pool) { if (got >= k || length(ml) >= m1$n) break
        if (!any(keyf(list(l)) == keyf(ml)) && all(vapply(ml, \(j) 9 - length(intersect(l, j)) >= m1$min_diff, TRUE))) { ml[[length(ml) + 1]] <<- l; got <- got + 1 } }; got }
    n1 <- greedy(core, round(m1$core_first * m1$n)); n_m <- greedy(dr, round(m1$max_share * m1$n)); n2 <- greedy(core, m1$n - length(ml))
    n_max <- round(m1$max_share * m1$n) - n_m
    if (length(ml) < m1$n) ml <- c(ml, lp_best_n(P, P$dk_proj, base, exq, m1$n - length(ml), m1$min_diff, prior = ml))   # pool ran dry: exact top-up
    for (l in ml) { cands[[length(cands) + 1]] <- l; typ <- c(typ, "milly") }
    say(sprintf("opt: %d Millionaire-150 lineups (%d Max-recipe) (%.0f s)", length(ml), round(m1$max_share * m1$n) - n_max, el()))
  }
  ## high ceiling candidates (as 91c); q90 is set above: projection x noise under a random stack rule, 30% with a $49.9K floor, 25% with a light
  ## ownership discount; nobody facing our D/ST
  for (it in seq_len(opt$n_gpp_cand)) {
    sdv <- sample(c(0.08, 0.15, 0.25, 0.40), 1); st_n <- sample(names(STACKS), 1)
    w <- P$dk_proj * exp(rnorm(nrow(P), 0, sdv)) * (if (runif(1) < 0.25) (1 - P$own)^runif(1, 0.05, 0.5) else 1)
    ex <- lp_join(lp_stack(P, STACKS[[st_n]]), nvd); if (runif(1) < 0.3) ex <- lp_join(ex, floor_c)
    l <- lp_solve_lineup(w, base, ex); if (!is.null(l)) { cands[[length(cands) + 1]] <- l; typ <- c(typ, "ceiling") } }
  ## double-up candidates (as since 2026-10-04): projection + noise with a small variance penalty
  q25 <- Q[, which.min(abs(OPT_U - 0.25))]
  for (it in seq_len(opt$n_cash_cand)) {
    st_n <- c("none", "qb1")[(it - 1) %% 2 + 1]
    w <- P$dk_proj + rnorm(nrow(P), 0, 0.8) - (q90 - q25) * runif(1, 0, 0.15)
    l <- lp_solve_lineup(w, base, lp_stack(P, STACKS[[st_n]])); if (!is.null(l)) { cands[[length(cands) + 1]] <- l; typ <- c(typ, "cash") } }
  Lc <- t(vapply(cands, \(l) sort(l), integer(9)))
  ok <- apply(Lc, 1, \(l) length(unique(P$game_id[l])) >= 2) & !duplicated(Lc)        # DK: players from 2+ games
  Lc <- Lc[ok, , drop = FALSE]; typ <- typ[ok]
  say(sprintf("opt: %d distinct candidates (%.0f s)", nrow(Lc), el()))
  ## odds per candidate (scores in chunks of simulations)
  nC <- nrow(Lc); p_cash <- p_top <- p_top01 <- p_elite <- mean_sc <- q90_sc <- numeric(nC)
  helite <- matrix(0, nC, opt$S); htop <- matrix(FALSE, nC, opt$S); hcash <- matrix(FALSE, nC, opt$S); hgcash <- matrix(FALSE, nC, opt$S)
  for (ch in split(seq_len(opt$S), ceiling(seq_len(opt$S) / 1000))) {
    SC <- lineup_scores(Lc, X[, ch, drop = FALSE])
    hcash[, ch] <- sweep(SC, 2, lines[ch, "cash"], ">"); hgcash[, ch] <- sweep(SC, 2, lines[ch, "gcash"], ">"); htop[, ch] <- sweep(SC, 2, lines[ch, "top"], ">")
    p_top01 <- p_top01 + rowSums(sweep(SC, 2, lines[ch, "top01"], ">"))
    p_elite <- p_elite + rowSums(sweep(SC, 2, lines[ch, "elite"], ">"))
    helite[, ch] <- plogis(sweep(SC, 2, lines[ch, "elite"], "-") / opt$smooth)
    mean_sc <- mean_sc + rowSums(SC) }
  p_cash <- rowMeans(hcash); p_gcash <- rowMeans(hgcash); p_top <- rowMeans(htop); p_top01 <- p_top01 / opt$S; p_elite <- p_elite / opt$S; mean_sc <- mean_sc / opt$S
  q90_sc <- apply(lineup_scores(Lc, X[, seq_len(min(opt$S, 4000)), drop = FALSE]), 1, quantile, 0.9, names = FALSE)
  ## expected copies of each lineup among the contest's other entries (exact matches in the simulated field, scaled up)
  dup <- tabulate(match(fkey, apply(Lc, 1, paste, collapse = "-")), nC) / nF * opt$contest_n
  say(sprintf("opt: odds computed (%.0f s)", el()))
  ## high floor = the rules lineups in the order found; high ceiling = the 20 best by the trait model (simulated P(top 1%)
  ## if there is no model file)
  key <- apply(Lc, 1, paste, collapse = "-")
  kf <- match(vapply(hf, paste, "", collapse = "-"), key); kf <- kf[!is.na(kf)]
  kc <- pick_cash(p_cash, Lc, opt$n_lineups, opt$min_diff)                             # double-ups: the 10 best P(cash)
  km <- match(vapply(mx, paste, "", collapse = "-"), key); km <- km[!is.na(km)]
  kml <- if (length(ml)) { x <- match(vapply(ml, paste, "", collapse = "-"), key); x[!is.na(x)] } else integer()
  Tt <- lineup_traits(Lc, P) |> mutate(proj = rowSums(matrix(P$dk_proj[Lc], nC)), ceil = rowSums(matrix(q90[Lc], nC)))
  ci <- which(typ == "ceiling")
  sc <- if (!is.null(trait_model)) trait_score(Tt, trait_model) else qlogis(pmin(pmax(p_top, 1e-4), 1 - 1e-4))
  rel <- exp(sc - median(sc[ci]))
  kg <- if (length(ci)) ci[pick_cash(sc[ci], Lc[ci, , drop = FALSE], opt$gpp_n, opt$min_diff)] else integer()
  say(sprintf("opt: high ceiling ranked by %s", if (!is.null(trait_model)) sprintf("the trait model (%s slates)", format(if (is.null(trait_model$slates)) NA else trait_model$slates)) else "simulated P(top 1%) (no trait model file)"))
  lab <- vapply(seq_len(nC), \(k) stack_label(Lc[k, ], P), "")
  mk <- function(keep, kind) {
    if (!length(keep)) return(tibble())
    pk_cash <- if (kind == "cash") p_cash else p_gcash                                 # double-up line for the cash page, tournament line otherwise
    bind_rows(lapply(seq_along(keep), \(r) { k <- keep[r]; sl <- dk_slots(Lc[k, ], P); pc_k <- pk_cash[k]
      tibble(kind = kind, lineup = r, slot = c("QB", "RB", "RB", "WR", "WR", "WR", "TE", "FLEX", "DST"), idx = sl,
             p_cash = pc_k, p_dbl = p_cash[k], p_gcash = p_gcash[k], p_top = p_top[k], p_top01 = p_top01[k], p_elite = p_elite[k], dup = dup[k],
             proj = sum(P$dk_proj[sl]), salary = sum(P$salary[sl]), own_sum = sum(P$own[sl]), own_prod = prod(pmax(P$own[sl], 1e-3)),
             mean_score = mean_sc[k], q90 = q90_sc[k], stack = lab[k], rel_top1 = rel[k]) })) |>
      mutate(name = P$player_name[idx], pos = P$pos[idx], team = P$team[idx], opp = P$opp[idx], player_salary = P$salary[idx],
             player_proj = P$dk_proj[idx], player_own = P$own[idx], dk_id = P$dk_id[idx], ko = P$ko[idx])
  }
  ## portfolio-level odds (raw indicators, not smoothed)
  any_hits <- function(keep, line) { if (!length(keep)) return(NA); hit <- rep(FALSE, opt$S)
    for (ch in split(seq_len(opt$S), ceiling(seq_len(opt$S) / 2000))) hit[ch] <- colSums(sweep(lineup_scores(Lc[keep, , drop = FALSE], X[, ch, drop = FALSE]), 2, lines[ch, line], ">")) > 0
    mean(hit) }
  port_of <- function(k) tibble(any_elite = any_hits(k, "elite"), any_top01 = any_hits(k, "top01"), any_top = any_hits(k, "top"),
                 exp_elite = sum(p_elite[k]), mean_own = mean(P$own[c(Lc[k, ])]), field_mean_own = sum(P$own^2) / sum(P$own))
  port <- port_of(kg); port_max <- if (length(km)) port_of(km) else NULL; port_milly <- if (length(kml)) port_of(kml) else NULL
  n_cash <- if (length(kc)) mean(colSums(hcash[kc, , drop = FALSE])) else NA
  ## Millionaire 150, top finishes (TOP150): last, on its own seeds, and a failure here leaves every other tab as it is
  kt <- integer(); port_top <- NULL; top_n_cash <- NA
  if (isTRUE(opt$top150 %||% TRUE)) tryCatch({
    Lt <- top150_build(P, Q, S_spec$cor, lapply(which(typ == "ceiling"), \(k) Lc[k, ]), if (length(ml)) c(mx, dr) else mx, if (length(ml)) core else hf, cap = opt$cap, say = say)
    if (nrow(Lt)) { k0 <- nC + seq_len(nrow(Lt)); pc <- pg <- pt1 <- p01 <- pe <- ms <- numeric(nrow(Lt)); ng <- 0; s90 <- list()
      for (ch in split(seq_len(opt$S), ceiling(seq_len(opt$S) / 1000))) { SC <- lineup_scores(Lt, X[, ch, drop = FALSE]); h <- \(l) sweep(SC, 2, lines[ch, l], ">")
        hg <- h("gcash"); ng <- ng + sum(hg); pg <- pg + rowSums(hg); pc <- pc + rowSums(h("cash")); pt1 <- pt1 + rowSums(h("top")); p01 <- p01 + rowSums(h("top01")); pe <- pe + rowSums(h("elite")); ms <- ms + rowSums(SC) }
      ## appended after the other candidates, whose places stay the same
      Lc <- rbind(Lc, Lt); p_cash <- c(p_cash, pc / opt$S); p_gcash <- c(p_gcash, pg / opt$S); p_top <- c(p_top, pt1 / opt$S); p_top01 <- c(p_top01, p01 / opt$S); p_elite <- c(p_elite, pe / opt$S)
      mean_sc <- c(mean_sc, ms / opt$S); q90_sc <- c(q90_sc, apply(lineup_scores(Lt, X[, seq_len(min(opt$S, 4000)), drop = FALSE]), 1, quantile, 0.9, names = FALSE))
      dup <- c(dup, tabulate(match(fkey, apply(Lt, 1, paste, collapse = "-")), nrow(Lt)) / nF * opt$contest_n); rel <- c(rel, rep(NA_real_, nrow(Lt)))
      lab <- c(lab, vapply(seq_len(nrow(Lt)), \(k) stack_label(Lt[k, ], P), "")); port_top <- port_of(k0); top_n_cash <- ng / opt$S; kt <- k0 } },
    error = function(e) { message("opt: top-finish Millionaire lineups failed (", conditionMessage(e), "): that tab has none this time"); kt <<- integer() })
  ## stack exploration: every tournament candidate's odds by the stack it ended up with
  stx <- tibble(stack = lab, p_top = p_top, p_elite = p_elite, p_cash = p_cash)[seq_len(nC), ] |> group_by(stack) |>
    summarise(n = n(), best_elite = max(p_elite), mean_elite10 = mean(sort(p_elite, decreasing = TRUE)[1:min(10, n())]),
              best_top = max(p_top), best_cash = max(p_cash), .groups = "drop") |> arrange(desc(mean_elite10))
  say(sprintf("opt: done in %.0f s; tournament P(any of %d in the top %s%%) %.1f%% (top 0.1%%: %.1f%%, top 1%%: %.1f%%); double-up expected cashes %.1f of %d",
              el(), length(kg), format(100 * opt$gpp_top), 100 * port$any_elite, 100 * port$any_top01, 100 * port$any_top, n_cash, length(kc)))
  list(cash = mk(kc, "cash"), floor = mk(kf, "floor"), gpp = mk(kg, "gpp"), max = mk(km, "max"), milly = mk(kml, "milly"), milly_top = mk(kt, "milly_top"), port_milly_top = port_top, milly_top_n_cash = top_n_cash, milly_top_recipe = TOP150, any_top = port$any_top, port = port, port_max = port_max,
       port_milly = port_milly, milly_n_cash = if (length(kml)) mean(colSums(hgcash[kml, , drop = FALSE])) else NA, milly_recipe = MILLY150,
       max_n_cash = if (length(km)) mean(colSums(hgcash[km, , drop = FALSE])) else NA, max_recipe = MAX_RECIPE, n_cash = n_cash, stacks = stx,
       ranker = if (!is.null(trait_model)) "trait" else "sim",
       floor_n_cash = if (length(kf)) mean(colSums(hgcash[kf, , drop = FALSE])) else NA, gpp_n_cash = if (length(kg)) mean(colSums(hgcash[kg, , drop = FALSE])) else NA,
       lines = tibble(cash_med = median(lines[, "cash"]), gcash_med = median(lines[, "gcash"]), gcash_q = opt$gcash_q, top_med = median(lines[, "top"]), top01_med = median(lines[, "top01"]),
                      elite_med = median(lines[, "elite"]), cash_q = opt$cash_q, top_q = opt$top_q, gpp_top = opt$gpp_top),
       field_own = tibble(id = P$gsis_id, name = P$player_name, pos = P$pos, own = P$own, field = field_own),
       n_cand = nC, S = opt$S, F = nF, contest_n = opt$contest_n, gpp_n = opt$gpp_n, secs = el())
}
## DK upload file: one row per lineup, columns QB,RB,RB,WR,WR,WR,TE,FLEX,DST holding DK player IDs
dk_upload_csv <- function(L, file) {
  if (!nrow(L)) return(invisible(NULL))
  w <- L |> select(lineup, slot, dk_id) |> group_by(lineup) |> summarise(v = list(dk_id), .groups = "drop")
  m <- do.call(rbind, lapply(w$v, \(x) as.character(x)))
  writeLines(c("QB,RB,RB,WR,WR,WR,TE,FLEX,DST", apply(m, 1, paste, collapse = ",")), file)
}
