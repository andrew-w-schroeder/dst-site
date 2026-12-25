# ==============================================================================
# 95_dfs_page.R — HTML for the DraftKings DFS page (sourced by 96_dfs_refresh.R)
# dfs_page(P) returns the page: QB / RB / WR / TE / FLEX / DST tabs for the DK main slate, one sortable table each.
# Reuses the Players page's table, range-bar and search helpers (64_player_page.R) and site_utils.R; changes neither.
# ==============================================================================

DFS_TIP <- c(
  Player = "Injury badge after the name as on the Players page (official report from Friday, else Sleeper). DK's own status (Q / O / IR) is shown when it differs. \U0001F512 in Kickoff = game started (late swap: locked at the last pre-kickoff projection).",
  Pos = "FLEX tab: the player's rank at his own position by DK projection.",
  Kickoff = "Kickoff (Eastern). \U0001F512 = game started: frozen at its last pre-kickoff props.",
  Salary = "DraftKings salary on the main slate (classic, $50K cap).",
  Proj = "Vegas-only projection in DK scoring: the Players page's expected stats from sportsbook props, scored 4 per pass TD, 0.04 per pass yard, -1 per INT, 0.1 per rush / receiving yard, 1 per catch, 6 per TD, -1 per fumble lost, plus 3 x the chance of each yardage bonus (300+ pass, 100+ rush, 100+ receiving yards). DST (model) tab: your Yahoo D/ST model (DK's D/ST scoring is Yahoo's); DST (Vegas) tab: the Vegas-only D/ST fit (spread, total, home field).",
  "±" = "Model uncertainty of the projection (half of its 90% interval), from the Players page's PPR bootstrap (resampled sportsbooks + calibration refits); DK differs from PPR only by INT / fumble -1 and the bonuses.",
  "Pts/$1K" = "Projection per $1,000 of salary (the usual DFS value number). 4.0 = 4x salary. Cheap players always look good here; see Value.",
  Value = "Projection minus what a typical player at his position and salary on this slate projects for (a straight-line fit of projection on salary per position). + = more points than his price suggests. Unlike Pts/$1K this doesn't favour minimum-price players.",
  "Own%" = "PROJECTED ownership in the $3 Play-Action tournament (large field, 20-entry max): the share of lineups expected to play him. Fitted to 60 real DraftKings main slates; computed over every player on the salary list (not only those shown), so each position adds up to DK's roster spots (QB 100%, RB ~231%, WR ~336%, TE ~120%, D/ST 100%). See Ownership model in the Glossary.",
  Lev = "Leverage = P(4x) minus projected ownership, in points of %. + = he reaches a tournament-winning score more often than the field plays him (under-owned upside); - = the field is over-exposed to him.",
  "P(boom)" = "Chance of a DK boom week, cut-offs set so they happen as often as the Players page's half-PPR boom (see Glossary). From the outcome distribution at his projection (2023+ results).",
  "P(4x)" = "Chance of scoring at least 4x his salary in DK points (e.g. $7,000 -> 28 points), the usual tournament target. Same outcome distribution as P(boom).",
  Ceiling = "90th percentile of his DK score (1 week in 10 he scores at least this).",
  "Range bar" = "How much his DK score can swing: light band = 80% of outcomes, dark = 50%, line = projection, orange = the ±. Same scale within a tab.",
  Bonus = "Chance of DK's +3 yardage bonus: QB 300+ passing yards; RB 100+ rushing (and 100+ receiving when higher); WR / TE 100+ receiving. Logistic on the expected yards (tighter when a sportsbook line exists), fit on 2023+ results.",
  "P(300+)" = "Chance of 300+ passing yards (DK +3 bonus). Plain = the sportsbooks' alternate passing-yards ladder at 300 (median across books, margin removed); italic* = estimated from his expected passing yards (fit on 2023+ results). Hover for both. The projection's bonus odds always use the estimate.",
  "P(100+ rush)" = "Chance of 100+ rushing yards (DK +3 bonus). Plain = the sportsbooks' alternate rushing-yards ladder at 100 (median across books, margin removed); italic* = estimated from his expected rushing yards (fit on 2023+ results). Hover for both.",
  "P(100+ rec)" = "Chance of 100+ receiving yards (DK +3 bonus). Plain = the sportsbooks' alternate receiving-yards ladder at 100 (median across books, margin removed); italic* = estimated from his expected receiving yards (fit on 2023+ results). Hover for both.",
  "P(2+ TD)" = "Chance of 2+ rushing / receiving TDs. Plain = the sportsbooks' price (player TDs over 1.5, median across books, margin removed); italic* = estimated from his anytime-TD price (fit on 2023+ results). Hover for both.",
  "P(2+ TD or 100+)" = "Chance of 2+ TDs or a DK yardage bonus (RB: 100+ rushing or 100+ receiving; WR / TE: 100+ receiving). Combined from the columns before it with a fit on 2023+ results (they often happen together). Italic* when no part has a sportsbook price.",
  "P(no TD)" = "Chance he doesn't score a rushing / receiving TD (a floor number). Italic* = 1 minus his anytime-TD price calibrated on 2023+ results (The Odds API doesn't carry DraftKings' \"not to score\" market; a \"No\" price would be shown plain if one ever comes through).",
  Imp = "Team implied points from the latest pre-kickoff spread and total. D/ST: the OPPONENT's implied points (lower = better for a defense).",
  Form = "Recent DK points, decay-weighted (x0.5 per game back, this season); used by the ownership model.",
  Last = "His DK points in his most recent game this season (week in brackets).",
  Vegas = "D/ST tab: the Vegas-only D/ST projection (spread, total and home field only, the Yahoo bundle's Vegas fit), for comparison with the model's Proj.",
  Model = "DST Vegas tab: the D/ST model's projection (the D/ST page's Yahoo model), for comparison with this tab's Vegas-only Proj.",
  "Model − Vegas" = "The D/ST model's projection minus the Vegas-only projection. + = the model likes this defense more than the betting lines alone do.")

dfs_pct <- function(x, d = 0) ifelse(is.na(x), "", paste0(formatC(100 * x, format = "f", digits = d), "%"))
dfs_money <- function(x) ifelse(is.na(x), "", paste0("$", formatC(x, format = "d", big.mark = ",")))
## green / red shading for value-type columns: top fifth strong green, next fifth light green, bottom fifth light red
dfs_shade <- function(x, rev = FALSE) { if (all(is.na(x))) return(rep("", length(x))); r <- rank(if (rev) -x else x, na.last = "keep") / sum(!is.na(x))
  ifelse(is.na(r), "", ifelse(r > 0.8, "vg2", ifelse(r > 0.6, "vg1", ifelse(r <= 0.2, "vb1", "")))) }
dfs_lev_cls <- function(x) ifelse(is.na(x), "", ifelse(x >= 0.05, "vg2", ifelse(x >= 0.02, "vg1", ifelse(x <= -0.05, "vb2", ifelse(x <= -0.02, "vb1", "")))))
dfs_own_cls <- function(x) ifelse(is.na(x), "", ifelse(x >= 0.20, "ow3", ifelse(x >= 0.10, "ow2", ifelse(x >= 0.05, "ow1", ""))))

dfs_player_cell <- function(d) {
  st <- if ("inj_status" %in% names(d)) d$inj_status else rep(NA_character_, nrow(d))
  badge <- ifelse(is.na(st) | !nzchar(coalesce(d$inj_badge, "")), "", sprintf(" <span class='inj%s'>(%s)</span>", ifelse(d$inj_out %in% TRUE, " out", ""), d$inj_badge))
  dks <- coalesce(d$dk_status, "")
  dkb <- ifelse(nzchar(dks) & (is.na(st) | dks != coalesce(d$inj_badge, "")), sprintf(" <span class='dks' title='DraftKings status'>DK %s</span>", pp_esc(dks)), "")
  nop <- ifelse(d$fallback %in% TRUE, " <span class='nop'>no props yet</span>", "")
  tip <- paste0("<b>", pp_esc(d$player_name), " (", d$team, ", ", d$pos, ")</b>",
    ifelse(is.na(d$salary), "", sprintf("\nDK %s · projection %.2f = %.2f from the expected stats + %.2f yardage bonus odds", dfs_money(d$salary), d$dk_proj, d$dk_base, d$dk_bonus)),
    ifelse(is.na(d$exp_line) | !nzchar(d$exp_line), "", paste0("\nExpected: ", pp_esc(d$exp_line))),
    ifelse(is.na(st), "", paste0("\n<b>Injury: ", st, "</b>", ifelse(nzchar(coalesce(d$inj_detail, "")), paste0(" — ", pp_esc(d$inj_detail)), ""))),
    ifelse(d$fallback %in% TRUE, "\n<b>No props posted yet for this game:</b> projection from his recent history adjusted for the implied total and spread (Players page).", ""))
  paste0(tip_span(pp_esc(d$player_name), tip), badge, dkb, nop)
}

DFS_STAT_COLS <- list(
  QB = c(pass_yds = "Pass yds", pass_td = "Pass TD", pass_int = "INT", rush_yds = "Rush yds"),
  RB = c(rush_yds = "Rush yds", rec = "Rec", rec_yds = "Rec yds", tds = "TDs"),
  WR = c(rec = "Rec", rec_yds = "Rec yds", tds = "TDs"),
  TE = c(rec = "Rec", rec_yds = "Rec yds", tds = "TDs"),
  FLEX = c(rush_yds = "Rush yds", rec = "Rec", rec_yds = "Rec yds", tds = "TDs"),
  DST = character(), DSTV = character())

dfs_pos_table <- function(P, pos) {
  R <- P$rows
  if (is.null(R) || !nrow(R)) return("<p class='s'>No players yet.</p>")
  flex <- pos == "FLEX"
  d <- R |> filter(if (flex) pos %in% c("RB", "WR", "TE") else pos == !!pos)
  if (!nrow(d)) return("<p class='s'>No players on the slate at this position yet.</p>")
  d <- d |> arrange(desc(dk_proj)); v <- d$dk_proj
  prk <- ave(-v, d$pos, FUN = \(x) rank(x, ties.method = "first"))
  ko <- paste0(ifelse(d$locked %in% TRUE, "\U0001F512 ", ""), pp_et(d$ko, "%a %I:%M %p"))
  is_dst <- d$pos == "DST"
  t <- tibble(Player = dfs_player_cell(d), Team = d$team, Opp = paste0(ifelse(d$home == 1, "vs ", "@ "), d$opp), Kickoff = ko,
              Salary = dfs_money(d$salary), Proj = pp_f(v, 2),
              "±" = ifelse(is.na(d$ci_half), "", pp_f(d$ci_half, 2)),
              "Pts/$1K" = pp_f(d$ppk, 2), Value = ifelse(is.na(d$value), "", pp_sg(d$value, 2)),
              "Own%" = dfs_pct(d$own, 1), Lev = ifelse(is.na(d$lev), "", sprintf("%+.1f", 100 * d$lev)),
              "P(boom)" = dfs_pct(d$p_boom), "P(4x)" = dfs_pct(d$p_4x), Ceiling = pp_f(d$q90, 1))
  hi <- max(35, ceiling(max(d$q90, na.rm = TRUE) / 5) * 5)
  t$`Range bar` <- pp_range_bar(d$q10, d$q25, d$q75, d$q90, v, lo = min(-2, floor(min(d$q10, na.rm = TRUE))), hi = hi,
                                ci_lo = v - d$ci_half, ci_hi = v + d$ci_half)
  if (pos %in% c("DST", "DSTV") && "alt_proj" %in% names(d)) {         # the other D/ST projection, and model - Vegas
    mv <- if (pos == "DST") v - d$alt_proj else d$alt_proj - v
    t <- t |> mutate(!!(if (pos == "DST") "Vegas" else "Model") := pp_f(d$alt_proj, 2), "Model − Vegas" = ifelse(is.na(mv), "", pp_sg(mv, 2)), .after = Proj)
  }
  bnames <- character()
  if (!pos %in% c("DST", "DSTV")) {
    if ("bp_td2" %in% names(d) && exists("boom_cell")) {        # milestone odds (boom_utils.R; Andrew 2026-11-07): replace the single Bonus column
      pc <- function(x) ifelse(is.na(x), "–", paste0(round(100 * x), "%"))
      if (pos == "QB") t$`P(300+)` <- boom_cell(d, "pass300", "300+ passing yards") else {
        if (pos %in% c("RB", "FLEX")) t$`P(100+ rush)` <- ifelse(d$pos == "RB", boom_cell(d, "rush100", "100+ rushing yards"), "")
        t$`P(100+ rec)` <- boom_cell(d, "rec100", "100+ receiving yards")
        t$`P(2+ TD)` <- boom_cell(d, "td2", "2+ rushing / receiving TDs")
        un <- ifelse(is.na(d$bp_boomdk), "", paste0(round(100 * d$bp_boomdk), "%"))
        un <- ifelse(d$bs_boomdk %in% "est", paste0("<i class='fill'>", un, "*</i>"), un)
        t$`P(2+ TD or 100+)` <- ifelse(nzchar(un), tip_span(un, sprintf("<b>2+ TDs or a yardage bonus</b>\n2+ TDs %s%s · 100+ rec %s\nAny: %s (they often happen together)",
          pc(d$bp_td2), ifelse(d$pos == "RB", paste0(" · 100+ rush ", pc(d$bp_rush100)), ""), pc(d$bp_rec100), pc(d$bp_boomdk))), un)
        t$`P(no TD)` <- boom_cell(d, "notd", "No rushing / receiving TD")
      }
      bnames <- intersect(c("P(300+)", "P(100+ rush)", "P(100+ rec)", "P(2+ TD)", "P(2+ TD or 100+)", "P(no TD)"), names(t))
    } else t$Bonus <- dfs_pct(d$p_bonus)
  }
  t$Imp <- pp_f(d$implied)
  scols <- DFS_STAT_COLS[[pos]]
  for (s in names(scols)) {
    x <- d[[paste0("e.", s)]]; x[!is.na(x) & abs(x) < 0.05] <- 0                  # no "-0.0"
    val <- pp_f(x, if (s %in% c("rec", "pass_td", "pass_int", "tds")) 2 else 1)
    t[[scols[[s]]]] <- ifelse(is.na(d[[paste0("e.", s)]]), "", ifelse(d[[paste0("src.", s)]] %in% "prop" | s == "tds", val, paste0("<i class='fill'>", val, "*</i>")))
  }
  if (!pos %in% c("DST", "DSTV")) { t$Form <- pp_f(d$form, 1); t$Last <- ifelse(is.na(d$last_pts), "", sprintf("%.1f (wk %d)", d$last_pts, as.integer(d$last_wk))) }
  if (flex) t <- t |> mutate(Pos = paste0(d$pos, prk), .after = Player)
  cell_cls <- list(`Pts/$1K` = dfs_shade(d$ppk), Value = dfs_shade(d$value), Lev = dfs_lev_cls(d$lev), `Own%` = dfs_own_cls(d$own),
                   `P(4x)` = dfs_shade(d$p_4x))
  if (flex) cell_cls$Pos <- paste0("pz ", tolower(d$pos))
  row_cls <- ifelse(d$fallback %in% TRUE, "nop", "")
  html <- pp_table(t, raw = c("Player", "Range bar", unname(scols), bnames), id = paste0("d_", pos), row_cls = row_cls, cell_cls = cell_cls,
           stick = if (flex) 2 else 1, row_key = pp_search_key(d$player_name, d$team))
  dfs_header_tips(html, names(t))
}
## column headers carry this page's definitions (pp_table puts the Players page's in title=): data-tip, shown by the
## page's own pop-up on hover or tap (Andrew 2026-10-04); stat columns get a short generic definition
dfs_header_tips <- function(html, cols) {
  for (cn in cols) {
    tip <- DFS_TIP[cn]
    st <- c("Pass yds" = "passing yards", "Pass TD" = "passing TDs", INT = "interceptions", "Rush yds" = "rushing yards",
            Rec = "receptions", "Rec yds" = "receiving yards", TDs = "rushing + receiving TDs (from the anytime-TD price)")
    if (is.na(tip)) tip <- if (cn %in% names(st))
      paste0("Expected ", st[[cn]], " from the sportsbook props (italic* = no line for this stat: his career average).") else
      if (cn == "Team") "His team." else if (cn == "Opp") "Opponent (vs = home, @ = away)." else ""
    esc <- gsub("([][(){}.*+?^$|\\\\])", "\\\\\\1", pp_esc(cn))
    html <- sub(sprintf('<th title="[^"]*"( onclick="srt\\(this\\)")?([^>]*)>%s</th>', esc),
                sprintf('<th data-tip="%s"\\1\\2>%s</th>', gsub("\\\\", "\\\\\\\\", pp_esc(tip)), pp_esc(cn)), html)
  }
  html
}

dfs_glossary <- function(P) {
  S <- P$spec; bt <- S$backtest
  cuts <- if (!is.null(S$dk_cut)) paste(sprintf("%s %.1f+", names(S$dk_cut), S$dk_cut), collapse = ", ") else "—"
  acc <- if (!is.null(bt$accuracy)) paste(sprintf("%s RMSE %.2f vs %.2f without the bonus odds", bt$accuracy$pos, bt$accuracy$rmse, bt$accuracy$rmse_no_bonus), collapse = "; ") else ""
  extra <- c(
    "DK scoring" = "Classic: pass TD 4, 0.04 per pass yard, +3 at 300+ pass yards, INT -1; 0.1 per rush / receiving yard, +3 at 100+ rushing and at 100+ receiving; 1 per catch; rush / receiving / return TD 6; 2-pt 2; fumble lost -1. D/ST: sacks 1, INT 2, fumble recovery 2, TD 6, safety 2, blocked kick 2, points allowed 0: 10, 1-6: 7, 7-13: 4, 14-20: 1, 21-27: 0, 28-34: -1, 35+: -4 (the same as Yahoo's).",
    "Main slate" = "The DraftKings classic draft group with no time suffix (not Early / Turbo / Primetime / Showdown), normally the Sunday 1 pm + 4 pm games. Salaries are pulled at every refresh until the slate locks.",
    "DK boom cut-offs" = paste0("The DK score reached as often as the Players page's half-PPR boom (QB 25+, RB / WR 20+, TE 15+): ", cuts, ". D/ST: 10+ (as Yahoo)."),
    "Back-test" = paste0("Leave-one-season-out, ", paste(range(bt$seasons %||% NA), collapse = "-"), ", core players: ", acc, "."),
    "Italic row: no props yet" = "His game's player props aren't posted yet; the projection is the Players page's history-based fallback, in DK scoring.",
    "Italic*" = "No sportsbook line for this stat: from his career average (as on the Players page).",
    "Ownership model" = if (identical(P$own_src, "model")) "Fitted on 60 real DraftKings main slates (2023-26: every salaried player's actual ownership in the $3 Play-Action tournament). 70% a per-position share model with fitted weights + 30% gradient-boosted trees. Drivers, strongest first: having Vegas props at all, value, projection, DK's displayed season average, recent form and last game, a salary rise since last week; injured players faded; the implied team total barely matters. Scored on seasons it wasn't fitted on: about 5.7 ownership points of error on the 25 most-owned players (the old formula: 6.8). The Millionaire's ownership (bigger, more casual field) is modelled separately and saved in the data file." else
      "The ownership formula is a placeholder (the fitted model file wasn't found). Treat it as a ranking of who the field is likely to play, not an exact percentage.")
  gl <- tibble(Term = c(names(DFS_TIP), names(extra)), Definition = c(unname(DFS_TIP), unname(extra)))
  paste0('<div class="tw"><table><thead><tr><th>Term</th><th>Definition</th></tr></thead><tbody>',
         paste0("<tr><td class='l'><b>", pp_esc(gl$Term), "</b></td><td class='l wrap'>", pp_esc(gl$Definition), "</td></tr>", collapse = ""), "</tbody></table></div>")
}

dfs_page <- function(P) {
  tabs <- c("QB", "RB", "WR", "TE", "FLEX", "DST", "DSTV")
  tab_lab <- c(QB = "QB", RB = "RB", WR = "WR", TE = "TE", FLEX = "FLEX", DST = "DST (model)", DSTV = "DST (Vegas)")
  panes <- vapply(tabs, \(p) sprintf('<div class="pane" data-pos="%s">%s</div>', p, dfs_pos_table(P, p)), "")
  b <- P$site_base
  slate <- if (is.null(P$slate) || !nrow(P$slate)) paste0("<b>DraftKings main slate not found yet</b> (DK usually posts the next week's salaries Sunday night / Monday); projections below are for every game this week, without salaries.",
                    if (!is.null(P$dk_err) && !is.na(P$dk_err)) sprintf(" <span class='s'>(DK pull: %s)</span>", pp_esc(P$dk_err)) else "") else
    sprintf("<b>DK main slate: %d games</b> (%s) · salaries pulled %s ET%s.", nrow(P$slate), paste(P$slate$label, collapse = ", "),
            pp_et(P$sal_time, "%a %b %d %I:%M %p"), if (identical(P$sal_src, "csv")) " from the uploaded DKSalaries.csv" else "")
  props <- if (is.na(P$last_pull)) "No props pulled yet this week: rows are history-based until they post." else
    sprintf("Props updated %s ET; %d of %d slate games locked.", pp_et(P$last_pull, "%a %b %d %I:%M %p"), P$n_locked, P$n_slate)
  unm <- if (P$n_unmatched > 0) sprintf(" %d DK player%s not shown: ruled out on the injury report, or backups with no props and too little history.", P$n_unmatched, if (P$n_unmatched == 1) "" else "s") else ""
  paste0('<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
  sprintf("<title>DraftKings DFS %d wk %d</title>", P$season, P$week),
  '<style>' , DFS_SUBNAV_CSS, ':root{--bg:#fff;--fg:#1d1d1f;--mut:#666;--bd:#ddd;--th:#f3f3f5;--acc:#2b6cb0;--vg2:#8fd0a3;--vg1:#d3eedb;--vb1:#f6d5d5;--vb2:#eba8a8;--ow1:#fdf0d9;--ow2:#f9d9a6;--ow3:#f2b766}
@media (prefers-color-scheme:dark){:root{--bg:#141416;--fg:#e8e8ea;--mut:#9a9aa0;--bd:#333;--th:#1f1f23;--acc:#7fb0ef;--vg2:#1f6b3a;--vg1:#163d25;--vb1:#4a2323;--vb2:#6b2a2a;--ow1:#3b3020;--ow2:#5a4320;--ow3:#7a5418}}
body{background:var(--bg);color:var(--fg);font-family:system-ui,sans-serif;max-width:1800px;margin:1.5rem auto;padding:0 16px}
h1{font-size:1.4rem;margin:.2rem 0}.s{color:var(--mut);font-size:13px}.tw{overflow-x:auto}a{color:var(--acc)}
table{border-collapse:collapse;font-size:13px;margin:.6rem 0;white-space:nowrap}th,td{border:1px solid var(--bd);padding:3px 7px;text-align:right}
th{background:var(--th);cursor:pointer;position:sticky;top:0}td.l{text-align:left}td.wrap{white-space:normal;max-width:760px}
.bar{display:flex;flex-wrap:wrap;gap:6px 18px;align-items:center;margin:.6rem 0}
.bar button{background:none;border:1px solid var(--bd);color:var(--fg);padding:6px 12px;border-radius:6px;cursor:pointer;min-height:36px}
.bar button.on{background:var(--acc);color:#fff;border-color:var(--acc)}.pane{display:none}.pane.on{display:block}
i.fill{color:var(--mut)}td.vg2{background:var(--vg2)!important;font-weight:600}td.vg1{background:var(--vg1)!important}td.vb1{background:var(--vb1)!important}td.vb2{background:var(--vb2)!important}
td.ow1{background:var(--ow1)!important}td.ow2{background:var(--ow2)!important}td.ow3{background:var(--ow3)!important;font-weight:600}
.beta{font-size:11px;font-weight:700;border:1px solid #c05621;color:#c05621;border-radius:4px;padding:0 4px;vertical-align:middle}
tr.nop td{font-style:italic}span.nop{font-style:normal;border:1px solid var(--bd);border-radius:4px;padding:0 4px;font-size:11px}
span.dks{font-style:normal;font-size:11px;color:var(--mut)}
span.inj{color:#c05621;font-weight:700;font-size:12px}span.inj.out{color:#c53030}
@media (prefers-color-scheme:dark){span.inj{color:#f6ad55}span.inj.out{color:#fc8181}.beta{color:#f6ad55;border-color:#f6ad55}}
td.pz{font-weight:700;text-align:center;width:1%;padding:3px 4px;font-size:12px}
#hdrtip{position:absolute;z-index:50;display:none;max-width:340px;padding:8px 10px;border-radius:6px;font-size:12.5px;line-height:1.4;white-space:normal;text-align:left;font-weight:400;
  background:var(--fg);color:var(--bg);box-shadow:0 4px 14px rgba(0,0,0,.25);pointer-events:none}
th[data-tip]{text-decoration:underline dotted;text-underline-offset:3px;text-decoration-color:var(--mut)}td.pz.rb{background:rgba(140,90,220,.24)!important}td.pz.wr{background:rgba(0,170,200,.26)!important}td.pz.te{background:rgba(236,130,40,.26)!important}
@media (prefers-color-scheme:dark){td.pz.rb{background:rgba(140,90,220,.42)!important}td.pz.wr{background:rgba(0,170,200,.42)!important}td.pz.te{background:rgba(236,130,40,.45)!important}}
#srch{display:flex;align-items:center;gap:8px}#psearch{padding:7px 10px;border:1px solid var(--bd);border-radius:6px;background:var(--bg);color:var(--fg);min-height:36px;width:240px;font-size:14px}
.sw{display:inline-block;width:12px;height:12px;border:1px solid var(--bd);vertical-align:middle;border-radius:2px}.sw.vg2{background:var(--vg2)}.sw.vb1{background:var(--vb1)}.sw.ow3{background:var(--ow3)}
p.legend{margin:.2rem 0}
@media (max-width:560px){#srch{width:100%}#psearch{flex:1;width:auto}}', RB_CSS, SITE_CSS, '</style></head><body>',
  site_nav("dfs", b), dfs_subnav("players", b),
  sprintf("<h1>DraftKings DFS — %d week %d</h1>", P$season, P$week),
  sprintf("<p class='s'>%s %s%s Vegas-only projections in DK scoring (the Players page's props, plus the odds of DK's yardage bonuses) next to DK salaries. Hover a column header for its definition; click to sort.</p>", slate, props, unm),
  site_key(list(                                                                  # shared page key (Andrew 2026-10-07)
    key_row("Value", kit(ksw("vg2"), "best fifth on the tab"), kit(ksw("vg1"), "second fifth"), kit(ksw("vb1"), "worst fifth"), kit("(Pts/$1K, Value, P(4x))")),
    if (identical(P$own_src, "model")) key_row("Own%", kit(ksw("ow1"), "5%+"), kit(ksw("ow2"), "10%+"), kit(ksw("ow3"), "20%+ projected Play-Action ownership"),
            kit("fitted to 60 real DK main slates")) else
    key_row("Own% <span class='beta'>BETA</span>", kit(ksw("ow1"), "5%+"), kit(ksw("ow2"), "10%+"), kit(ksw("ow3"), "20%+ projected tournament ownership"),
            kit("placeholder formula, not yet fitted to real DK ownership")),
    key_row("Lev", kit("P(4x) minus Own%"), kit(ksw("vg2"), ksw("vg1"), "under-owned upside (+5 / +2 points)"), kit(ksw("vb2"), ksw("vb1"), "over-owned (−5 / −2)")),
    KEY_RANGE,
    key_status(kit("(Q) / (D) / (O): injury status"), kit("<i>italic</i> no props yet: projected from his history")))),
  '<div class="bar"><div id="posb">', paste0(sprintf('<button data-pos="%s">%s</button>', c(tabs, "GL"), c(unname(tab_lab[tabs]), "Glossary")), collapse = ""), '</div>',
  '<div id="srch"><input type="search" id="psearch" placeholder="Search player or team" aria-label="Search a player by name, or a team by city or nickname" autocomplete="off"><span id="pscount" class="s"></span></div></div>',
  paste0(panes, collapse = ""), sprintf('<div class="pane" data-pos="GL">%s</div>', dfs_glossary(P)),
  '<script>', SITE_JS, '
let st={pos:"RB"};try{const s=JSON.parse(localStorage.getItem("dfs_state")||"{}");if(s.pos)st.pos=s.pos}catch(e){}
function show(){document.querySelectorAll(".pane").forEach(p=>p.classList.toggle("on",p.dataset.pos==st.pos));
document.querySelectorAll("#posb button").forEach(b=>b.classList.toggle("on",b.dataset.pos==st.pos));
document.querySelectorAll(".legend").forEach(l=>l.style.display=st.pos=="GL"?"none":"");
document.getElementById("srch").style.display=st.pos=="GL"?"none":"";applySearch();
try{localStorage.setItem("dfs_state",JSON.stringify(st))}catch(e){};stickCols()}
document.querySelectorAll("#posb button").forEach(b=>b.onclick=()=>{st.pos=b.dataset.pos;show()});
function normq(x){return x.toLowerCase().normalize("NFD").replace(/[\\u0300-\\u036f]/g,"").replace(/[^a-z0-9 ]/g,"").trim().split(/\\s+/).filter(Boolean)}
function applySearch(){const q=document.getElementById("psearch");if(!q)return;const toks=normq(q.value);
document.querySelectorAll(".pane tr[data-s]").forEach(r=>{r.style.display=toks.every(t=>r.dataset.s.includes(t))?"":"none"});
const v=document.querySelector(".pane.on"),n=v?[...v.querySelectorAll("tr[data-s]")].filter(r=>r.style.display!="none").length:0;
let msg="";if(toks.length){msg=n?n+" player"+(n==1?"":"s"):"none on this tab";
if(!n){const o=["QB","RB","WR","TE","DST"].map(p=>{const pn=document.querySelector(".pane[data-pos="+p+"]");
const k=pn?[...pn.querySelectorAll("tr[data-s]")].filter(r=>r.style.display!="none").length:0;return k?p+" "+k:""}).filter(Boolean);if(o.length)msg+=" \\u00b7 "+o.join(", ")}}
document.getElementById("pscount").textContent=msg}
document.getElementById("psearch").addEventListener("input",applySearch);show();
const tipEl=document.createElement("div");tipEl.id="hdrtip";document.body.appendChild(tipEl);let tipT=null;
function tipShow(th){const t=th.dataset.tip;if(!t)return;tipEl.textContent=t;tipEl.style.display="block";const r=th.getBoundingClientRect(),w=tipEl.offsetWidth,
vw=document.documentElement.clientWidth;tipEl.style.left=(window.scrollX+Math.max(8,Math.min(r.left,vw-w-8)))+"px";tipEl.style.top=(window.scrollY+r.bottom+6)+"px"}
function tipHide(){tipEl.style.display="none"}
document.querySelectorAll("th[data-tip]").forEach(th=>{th.addEventListener("mouseenter",()=>tipShow(th));th.addEventListener("mouseleave",tipHide);
th.addEventListener("touchstart",()=>{tipShow(th);clearTimeout(tipT);tipT=setTimeout(tipHide,4000)},{passive:true})});
window.addEventListener("scroll",tipHide,{passive:true});
function srt(th){const t=th.closest("table"),b=t.tBodies[0],i=[...th.parentNode.children].indexOf(th),d=th.dataset.d=th.dataset.d=="a"?"d":"a";
const v=r=>{const s=r.children[i].innerText.replace(/[$,%+*\\u{1F512}]/gu,"").trim();const n=parseFloat(s);return isNaN(n)?s:n};
[...b.rows].sort((x,y)=>{const a=v(x),c=v(y);return (a>c?1:a<c?-1:0)*(d=="a"?1:-1)}).forEach(r=>b.appendChild(r))}</script></body></html>')
}

## ---- Sub-navigation of the DFS section and the two lineup pages (Andrew 2026-10-04) ----
DFS_HAS_RANK <- local({ v <- NULL; function() { if (is.null(v)) v <<- tryCatch(!is.null(readRDS(file.path(PROJ_DIR, "output/dfs/showdown/sd_live_spec.rds"))$rank), error = function(e) FALSE); v } })   # Andrew 2026-12-22
dfs_subnav <- function(active, b) {
  it <- c(players = "Players", cash = "Cash (double-ups)", floor = "High floor (tournaments)", gpp = "High ceiling (top 1%)", max = "Max ceiling (top 0.01%)",
          milly = "Millionaire (150)", milly_top = "Millionaire 150 · Top finishes (test)", showdown = "Showdown · Highest projected", showdown_cpt = "Showdown · Captain spread", showdown_mix = "Showdown · Winners' mix", showdown_mixall = "Showdown · Winners' mix all", showdown_mixall150 = "Showdown · Winners' mix all 150", showdown_model150 = "Showdown · Model 150 (test)", track = "Track record")   # showdown_cpt: Andrew 2026-11-09                    # milly: Andrew 2026-11-08                                   # showdown: 97s_sd_refresh.R (Andrew 2026-11-05)
  hr <- c(players = paste0(b, "dfs/"), cash = paste0(b, "dfs/cash/"), floor = paste0(b, "dfs/floor/"), gpp = paste0(b, "dfs/gpp/"), max = paste0(b, "dfs/max/"),
          milly = paste0(b, "dfs/milly/"), milly_top = paste0(b, "dfs/milly-top/"), showdown = paste0(b, "dfs/showdown/"), showdown_cpt = paste0(b, "dfs/showdown-cpt/"), showdown_mix = paste0(b, "dfs/showdown-mix/"), showdown_mixall = paste0(b, "dfs/showdown-mixall/"), showdown_mixall150 = paste0(b, "dfs/showdown-mixall150/"), showdown_model150 = paste0(b, "dfs/showdown-model150/"), track = paste0(b, "dfs/track/"))
  if (!DFS_HAS_RANK()) { it <- it[names(it) != "showdown_model150"]; hr <- hr[names(hr) != "showdown_model150"] }   # no ranking model published yet: no dead link
  paste0('<div class="subnav">', paste0(sprintf('<a class="%s" href="%s">%s</a>', ifelse(names(it) == active, "on", ""), hr, it), collapse = ""), '</div>')
}
DFS_SUBNAV_CSS <- '.subnav{display:flex;flex-wrap:wrap;gap:6px;margin:.2rem 0 .8rem}.subnav a{padding:6px 14px;border:1px solid var(--bd);border-radius:999px;text-decoration:none;color:var(--fg);font-size:14px}
.subnav a.on{background:var(--acc);border-color:var(--acc);color:#fff}'
DFS_LU_CSS <- '.lus{display:grid;grid-template-columns:repeat(auto-fill,minmax(400px,1fr));gap:14px;margin:.8rem 0}
@media (max-width:560px){.lus{grid-template-columns:1fr}}
.lu{border:1px solid var(--bd);border-radius:8px;overflow-x:auto}.lu h3{margin:0;padding:8px 10px;font-size:14px;background:var(--th);display:flex;justify-content:space-between;gap:8px}
.lu table{margin:0;width:100%;font-size:12.5px}.lu td,.lu th{border:none;border-top:1px solid var(--bd);padding:3px 6px}.lu .ft{padding:6px 10px;font-size:12px;color:var(--mut);border-top:1px solid var(--bd)}
.kpis{display:flex;flex-wrap:wrap;gap:10px;margin:.6rem 0}.kpi{border:1px solid var(--bd);border-radius:8px;padding:8px 12px;min-width:150px}.kpi b{display:block;font-size:1.3rem}
.kpi span{font-size:12px;color:var(--mut)}a.btn{display:inline-block;padding:8px 14px;border-radius:6px;background:var(--acc);color:#fff;text-decoration:none;font-weight:600;margin:.4rem 0}
td.sl{font-weight:700;color:var(--mut);width:1%}'
## "before you enter" box on the lineup pages (Andrew 2026-12-24): A = AVAIL rows (65), used = names in these lineups
avail_box <- function(A, used = NULL) {
  if (is.null(A)) return("<p class='s'><b>Availability check didn't run this time:</b> check that every player is active before you enter.</p>")
  o <- A[A$kind == "out", ]; k <- A[A$kind == "check", ]; if (!is.null(used)) k <- k[k$player_name %in% used, ]
  ln <- function(x) paste(vapply(unique(x$why), \(w) { y <- x[x$why == w, ]; sprintf("%s: <strong>%s</strong>", pp_esc(w), paste(sprintf("%s (%s, %s)", pp_esc(y$player_name), y$pos, y$team), collapse = ", ")) }, ""), collapse = ". ")
  paste0('<div style="border:1px solid var(--bd);border-left:4px solid #d9822b;border-radius:6px;padding:8px 12px;max-width:1100px;margin:.6rem 0;font-size:13.5px"><strong>Before you enter.</strong> ',
    if (nrow(o)) paste0("Left out of every lineup: ", ln(o), ". ") else "", if (nrow(k)) paste0("In these lineups, double-check: ", ln(k), ". ") else "Nobody in these lineups is flagged. ",
    "Official inactives come out about 90 minutes before kickoff; refresh after that.</div>")
}
## after the freeze: players of games still to start who are out now, and the lineups they are in
late_box <- function(X, kind) {
  if (is.null(X) || !nrow(X)) return(""); X <- X[X$kind == kind, ]; if (!nrow(X)) return("")
  paste0('<div style="border:1px solid var(--bd);border-left:4px solid #b42318;border-radius:6px;padding:8px 12px;max-width:1100px;margin:.6rem 0;font-size:13.5px"><strong>Late swap needed.</strong> ',
    paste(vapply(unique(X$name), \(n) { y <- X[X$name == n, ]; l <- sort(unique(y$lineup)); sprintf("<strong>%s</strong> (%s, %s) has been ruled out or lost his props: lineup%s %s", pp_esc(n), y$pos[1], y$team[1], if (length(l) > 1) "s" else "",
      if (length(l) > 25) sprintf("%s and %d more", paste(l[1:25], collapse = ", "), length(l) - 25) else paste(l, collapse = ", ")) }, ""), collapse = ". "), ". On DraftKings you can still swap him until his own game kicks off.</div>")
}
dfs_lineup_page <- function(P, kind) {
  b <- P$site_base; LU <- P$lu; is_max <- kind == "max"; is_gpp <- kind %in% c("gpp", "max"); is_floor <- kind == "floor"; is_top <- kind == "milly_top"; is_milly <- kind == "milly" || is_top   # milly_top: Andrew 2026-12-24
  title <- c(cash = "Cash lineups (double-ups)", floor = "High-floor lineups", gpp = "High-ceiling lineups", max = "Max-ceiling lineups", milly = "Millionaire 150 lineups", milly_top = "Millionaire 150 lineups: top finishes (test)")[[kind]]
  head <- paste0('<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
    sprintf("<title>DK %s %d wk %d</title>", title, P$season, P$week),
    '<style>:root{--bg:#fff;--fg:#1d1d1f;--mut:#666;--bd:#ddd;--th:#f3f3f5;--acc:#2b6cb0}
@media (prefers-color-scheme:dark){:root{--bg:#141416;--fg:#e8e8ea;--mut:#9a9aa0;--bd:#333;--th:#1f1f23;--acc:#7fb0ef}}
body{background:var(--bg);color:var(--fg);font-family:system-ui,sans-serif;max-width:1500px;margin:1.5rem auto;padding:0 16px}
h1{font-size:1.4rem;margin:.2rem 0}h2{font-size:1.1rem;margin:1.4rem 0 .4rem}.s{color:var(--mut);font-size:13px}a{color:var(--acc)}.tw{overflow-x:auto}
table{border-collapse:collapse;font-size:13px;white-space:nowrap}th,td{border:1px solid var(--bd);padding:3px 7px;text-align:right}th{background:var(--th)}td.l,th.l{text-align:left}',
    DFS_SUBNAV_CSS, DFS_LU_CSS, SITE_CSS, if (exists("DKFILL_CSS")) DKFILL_CSS else "", '</style>', if (exists("DKFILL_JS")) paste0("<script>", DKFILL_JS, "</script>") else "",
    '</head><body>', site_nav("dfs", b), dfs_subnav(kind, b),
    sprintf("<h1>DraftKings %s — %d week %d</h1>", title, P$season, P$week))
  if (is.null(LU) || is.null(LU[[kind]]) || !nrow(LU[[kind]])) return(paste0(head, "<p>No lineups yet: they're built once DK salaries for the main slate are in (see the Players tab)", if (is_top && !is.null(LU) && isTRUE(LU$frozen)) "; this week's slate had already started when this tab was added, so the first ones come next week" else "", ".</p></body></html>"))
  L <- LU[[kind]]; nl <- n_distinct(L$lineup)
  when <- paste0(if (isTRUE(LU$frozen)) "<b>Frozen at the slate's first kickoff</b> (built " else "Built ", pp_et(LU$built, "%a %b %d %I:%M %p"), " ET",
                 if (isTRUE(LU$frozen)) ")" else "; rebuilt at every refresh until the first kickoff, then frozen", ".")
  csv <- sprintf("DK_%s_lineups_%d_wk%02d.csv", c(cash = "cash", floor = "high_floor", gpp = "tournament", max = "max_ceiling", milly = "millionaire_150", milly_top = "millionaire_150_top")[[kind]], P$season, P$week)
  kp <- function(v, l) sprintf('<div class="kpi"><b>%s</b><span>%s</span></div>', v, l)
  pt <- if (is_max) LU$port_max else LU$port; et <- format(100 * (LU$lines$gpp_top %||% 0.01))
  gq <- LU$lines$gcash_q %||% 0.76
  pc_lab <- sprintf("beats the field's %s percentile (Play-Action / Millionaire pay ~ the top %.0f%%)", paste0(round(100 * gq), "th"), 100 * (1 - gq))
  pm <- if (is_top) LU$port_milly_top else LU$port_milly
  kpis <- if (is_milly) paste0(kp(sprintf("%.0f of %d", (if (is_top) LU$milly_top_n_cash else LU$milly_n_cash) %||% NA, nl), "expected to cash (simulated)"),
                             kp(dfs_pct(pm$any_top %||% NA, 0), sprintf("P(at least one of the %d in the top 1%%)", nl)), kp(dfs_pct(pm$any_top01 %||% NA, 0), "… in the top 0.1%"),
                             kp(dfs_pct(pm$any_elite %||% NA, 1), sprintf("… in the top %s%%", et)), kp(dfs_money(20 * nl), sprintf("entry fees ($20 x %d)", nl)),
                             kp(sprintf("%.0f%% vs %.0f%%", 100 * (pm$mean_own %||% NA), 100 * (pm$field_mean_own %||% NA)), "average ownership of our players vs the field's")) else
    if (is_gpp && !is.null(pt)) paste0(kp(dfs_pct(pt$any_top, 0), sprintf("P(at least one of the %d in the top 1%%)", nl)),
                             kp(dfs_pct(pt$any_top01, 1), "… in the top 0.1%"), kp(dfs_pct(pt$any_elite, 1), sprintf("… in the top %s%%", et)),
                             kp(sprintf("%.1f of %d", (if (is_max) LU$max_n_cash else LU$gpp_n_cash) %||% NA, nl), "expected to cash"),
                             kp(sprintf("%.0f%% vs %.0f%%", 100 * pt$mean_own, 100 * pt$field_mean_own), "average ownership of our players vs the field's")) else if (is_gpp)
    paste0(kp(dfs_pct(LU$any_top, 1), "P(at least one in the top 1%)"), kp(sprintf("%.0f", LU$lines$top_med), "top-1% line, median DK points")) else
    if (is_floor) paste0(kp(sprintf("%.1f of %d", LU$floor_n_cash %||% NA, nl), "expected to cash in a big tournament"),
           kp(dfs_pct(mean(distinct(L, lineup, p_cash)$p_cash), 0), "average P(cash)"),
           kp(sprintf("%.0f", LU$lines$gcash_med %||% NA), "tournament cash line, median DK points")) else
    paste0(kp(sprintf("%.1f of %d", LU$n_cash, nl), "expected to cash (double-up)"),
           kp(dfs_pct(mean(distinct(L, lineup, p_cash)$p_cash), 0), "average P(cash)"),
           kp(sprintf("%.0f", LU$lines$cash_med), "double-up line, median DK points"))
  mr <- LU$max_recipe
  m1 <- LU$milly_recipe %||% list(n = 150, core_first = 0.6, max_share = 0.25)
  how <- if (is_top) paste0("<b>A test, on paper only.</b> A second 150 for the $20 Millionaire Maker, aimed at one very high finish instead of many small prizes. It doesn't replace the Millionaire (150) tab; ",
      "the contest takes 150 entries per person, so you could enter one set or split them, not both in full. ",
      "The 150 are chosen as a group: from about 5,000 candidate lineups, each pick is the one that most improves the group's best result across ", format((LU$milly_top_recipe %||% list(S = 6000))$S, big.mark = ","), " simulated weeks, ",
      "so lineups that win in different ways are preferred. Every lineup differs from every other by at least 3 players, and nobody faces our own D/ST. ",
      "Back-test on 58 real 2023–26 Millionaires against the Millionaire (150) tab: its best lineup came closer to the top 0.01% in 31 weeks and finished further away in 23 (not enough to rule out luck); a top-0.1% finish in 16 weeks vs 15 and a top-0.01% finish in 1 vs 1; ",
      "27% of entries paid vs 37%; ROI with payouts capped at $10K per lineup −12% vs +12%. ",
      "<b>The odds below are too high:</b> in the back-test the same simulation expected a top-0.1% finish in 23 weeks (16 happened) and a top-0.01% finish in 4 (1 happened).") else if (is_milly) paste0("For the DraftKings NFL Millionaire Maker ($20, up to 150 entries, $1M to 1st). Not entered yet: tracked on the Track record tab as if it were ($3,000 a week). ",
      "The ", nl, ": first ", round(m1$core_first * m1$n), " of the best projections with a QB stack (QB + at least one of his WR / TE) and nobody facing our own D/ST, then ",
      round(m1$max_share * m1$n), " Max-ceiling-recipe lineups (QB + 3 + a bring-back, at least $49.9K, aimed at each player's 90th percentile) with the highest ceilings, then the rest from the best projections again; ",
      "every lineup differs from every other by at least 3 players. Chosen in back-tests on 58 real 2023–26 Millionaires (150 lineups a week, real finishes and payouts, payouts capped at $10K per lineup ",
      "so one jackpot can't decide it; 380 builds tested): about 56 of 150 cashed a week vs 40 for the high-ceiling build scaled to 150 (clear), capped ROI about +11% vs −8% (likely, not proven), ",
      "a top-0.1% finish in 15 of 58 weeks. Leaning on ownership fades, exposure caps, QB caps, more differences or salary floors all did worse. ",
      "Odds above = shares of ", format(LU$S, big.mark = ","), " simulated weeks (optimistic in absolute terms). Copies of these lineups entered by others aren't counted yet (being checked).") else
    if (is_max) paste0("Aimed at the very top of the Play-Action / Millionaire (top 0.01%: the big prizes). Every lineup: QB + ", mr$k %||% 3, " of his WR / TE",
      if (isTRUE(mr$bb %||% TRUE)) " + a bring-back from his opponent" else "", ", at least ", dfs_money(mr$floor %||% 49900), " of salary, aimed at each player's 90th-percentile score ",
      "(with randomness, so the ", nl, " differ by at least 3 players), nobody facing our own D/ST. Chosen by a search of 216 build recipes x 40 lineups on 61 real 2023–26 slates (527K lineups): ",
      "bigger QB stacks and using the full cap raised the top-0.01% rate (QB + 3 + bring-back about 3x QB + 1), going under $48K cut it by about 60%, heavy ownership fades didn't help. ",
      "This recipe's 20 a week reached the top 0.01% in 5 of 116 contest-weeks (QB + 1 by projection: 0), but it was picked from 216 on the same data, so expect less. ",
      "Few cashes: this is a lottery-ticket build. Odds below = shares of ", format(LU$S, big.mark = ","), " simulated weeks.") else
    if (is_gpp) paste0("For the top of big tournaments (Play-Action, Millionaire). ", format(LU$n_cand, big.mark = ","), " candidate lineups (projection with random noise, ",
      "random stack rules, some with a $49.9K salary floor or a light ownership discount, never a player facing our own D/ST) are ranked by ",
      if (identical(LU$ranker, "trait")) "the trait model: which lineup traits finished in the top 1% more often at the same projection in 61 real 2023–26 Play-Action and Millionaire slates (QB stacks, 3+ receivers most; lower total ownership; never against our own D/ST). " else
        "simulated P(top 1%) (the trait model file was missing). ",
      "The ", nl, " best, each differing by at least 3 players. Back-test (each season ranked by a model fitted on the others): a top-0.1% finish in 7 of 116 contest-weeks vs 0 for the best projections, ",
      "about 1–1.5 fewer cashes per 20, the same money. The card's ×N = the lineup's top-1% odds vs a typical candidate's. ",
      "P(cash) / P(top 1%) / P(top 0.01%) = shares of ", format(LU$S, big.mark = ","), " simulated weeks against a field of ", format(LU$F, big.mark = ","), " lineups drawn from projected ownership.") else
    if (!is_floor) paste0("For double-ups and 50/50s. Each lineup's P(cash) = the share of ", format(LU$S, big.mark = ","), " simulated weeks in which it beats the field's 55th percentile ",
      "(double-ups and 50/50s pay roughly the top 45%). The ", nl, " highest, each differing by at least 3 players.") else
    paste0("For cashing in big tournaments (Play-Action, Millionaire): the ", nl, " best projections with a QB stack (QB + at least one of his WR / TE) and no player facing our own D/ST, ",
      "each differing by at least 3 players. Back-test 2023–26 (61 slates): the most cashes of every build tested, 8.4 of 20 per week in the Millionaire and 9.7 in the Play-Action; ",
      "at the same projection, stacks and ownership don't change the chance of cashing, so this is projection first. P(cash) = the share of ", format(LU$S, big.mark = ","),
      " simulated weeks in which the lineup ", pc_lab, ".")
  cards <- if (is_milly) character() else vapply(sort(unique(L$lineup)), \(k) { x <- L[L$lineup == k, ]
    rows <- paste0(sprintf("<tr><td class='sl l'>%s</td><td class='l'>%s</td><td class='l'>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>",
      x$slot, pp_esc(x$name), paste(x$team, ifelse(is.na(x$opp), "", paste0("v ", x$opp))), dfs_money(x$player_salary), pp_f(x$player_proj, 1), dfs_pct(x$player_own, 0)), collapse = "")
    sprintf('<div class="lu"><h3><span>#%d</span><span>%s</span></h3><table><thead><tr><th class="l">Slot</th><th class="l">Player</th><th class="l">Team</th><th>Salary</th><th>Proj</th><th>Own</th></tr></thead><tbody>%s</tbody></table><div class="ft">%s · proj %.1f · 90th pct %.1f · own %.0f%% total · %s</div></div>',
      k, if (is_max) sprintf("top 0.01%% %s · 0.1%% %s · 1%% %s", dfs_pct(x$p_elite[1], 2), dfs_pct(x$p_top01[1], 1), dfs_pct(x$p_top[1], 1)) else
         if (is_gpp && "rel_top1" %in% names(x)) sprintf("×%s · top 1%% %s · cash %s", if (x$rel_top1[1] >= 99.5) "99+" else sprintf("%.1f", x$rel_top1[1]), dfs_pct(x$p_top[1], 1), dfs_pct(x$p_cash[1], 0)) else
         if (is_gpp && "p_elite" %in% names(x)) sprintf("top 0.01%% %s · 0.1%% %s · 1%% %s", dfs_pct(x$p_elite[1], 2), dfs_pct(x$p_top01[1], 1), dfs_pct(x$p_top[1], 1)) else
         if (is_gpp) sprintf("P(top 1%%) %s · P(cash) %s", dfs_pct(x$p_top[1], 1), dfs_pct(x$p_cash[1])) else sprintf("P(cash) %s · P(top 1%%) %s", dfs_pct(x$p_cash[1]), dfs_pct(x$p_top[1], 1)),
      rows, dfs_money(x$salary[1]), x$proj[1], x$q90[1], 100 * x$own_sum[1],
      paste0(pp_esc(x$stack[1]), if (is_gpp && "dup" %in% names(x)) (if (x$dup[1] < 1) " · unlikely to be duplicated" else sprintf(" · ~%.0f copies expected in the contest", x$dup[1])) else "")) }, "")
  ex <- L |> group_by(name, pos, team) |> summarise(n = n(), sal = first(player_salary), pj = first(player_proj), ow = first(player_own), .groups = "drop") |> arrange(desc(n), name)
  ex_tab <- function(x) if (is_milly) paste0('<div class="tw"><table><thead><tr><th class="l">Player</th><th class="l">Pos</th><th class="l">Team</th><th>Salary</th><th>Proj</th><th>Proj own</th><th>Lineups</th><th>Exposure</th></tr></thead><tbody>',
    paste0(sprintf("<tr><td class='l'>%s</td><td class='l'>%s</td><td class='l'>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%d of %d</td><td>%s</td></tr>", pp_esc(x$name), x$pos, x$team, dfs_money(x$sal), pp_f(x$pj, 1),
                   dfs_pct(x$ow, 0), x$n, nl, dfs_pct(x$n / nl, 0)), collapse = ""), "</tbody></table></div>") else
    paste0('<div class="tw"><table><thead><tr><th class="l">Player</th><th class="l">Pos</th><th class="l">Team</th><th>Lineups</th></tr></thead><tbody>',
    paste0(sprintf("<tr><td class='l'>%s</td><td class='l'>%s</td><td class='l'>%s</td><td>%d of %d</td></tr>", pp_esc(x$name), x$pos, x$team, x$n, nl), collapse = ""), "</tbody></table></div>")
  ex_html <- paste0(ex_tab(ex[ex$n >= 2, ]), if (any(ex$n < 2)) sprintf("<details><summary class='s'>%d players in one lineup</summary>%s</details>", sum(ex$n < 2), ex_tab(ex[ex$n < 2, ])) else "")
  st_html <- ""
  if (kind == "gpp" && !is.null(LU$stacks) && nrow(LU$stacks) && "mean_elite10" %in% names(LU$stacks)) { st <- head(LU$stacks, 14)
    st_html <- paste0("<h2>Which stacks the simulations favour this week</h2><p class='s'>Every candidate lineup grouped by the stack it ended up with, ranked by the average P(top 0.01%) of its 10 best lineups ",
      "(a fair comparison for groups with many candidates). With about 10 elite weeks per lineup in the simulation, differences under 0.02 points are noise.</p>",
      '<div class="tw"><table><thead><tr><th class="l">Stack</th><th>Candidates</th><th>Top-10 avg P(top 0.01%)</th><th>Best P(top 0.01%)</th><th>Best P(top 1%)</th><th>Best P(cash)</th></tr></thead><tbody>',
      paste0(sprintf("<tr><td class='l'>%s</td><td>%d</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>", pp_esc(st$stack), st$n, dfs_pct(st$mean_elite10, 3), dfs_pct(st$best_elite, 2),
                     dfs_pct(st$best_top, 1), dfs_pct(st$best_cash)), collapse = ""), "</tbody></table></div>") }
  cor_html <- ""
  if (is_gpp && !is.null(P$spec$cor)) { ct <- P$spec$cor
    g <- function(type, a, b, env, fav = NA) { x <- ct[ct$type == type & ct$a == a & ct$b == b & ct$env == env & ((is.na(ct$fav) & is.na(fav)) | ct$fav %in% fav), ]; if (nrow(x)) c(x$r[1], x$n[1]) else c(NA, NA) }
    pr <- list(c("QB + his WR1", "same", "QB", "WR1", "norm"), c("QB + his WR2", "same", "QB", "WR2", "norm"), c("QB + his TE1", "same", "QB", "TE1", "norm"),
               c("WR1 + WR2, same team", "same", "WR1", "WR2", "norm"), c("RB1 + RB2, same team", "same", "RB1", "RB2", "norm"),
               c("RB1 + his D/ST", "same", "DST", "RB1", "norm"), c("RB1 + his D/ST, blowout", "same", "DST", "RB1", "blow"),
               c("D/ST + the QB it faces", "opp", "DST", "QB", "norm"), c("QB + opposing WR1 (bring-back)", "opp", "QB", "WR1", "norm"),
               c("WR1 + opposing WR1, normal game", "opp", "WR1", "WR1", "norm"), c("WR1 + opposing WR1, shootout (total 49+)", "opp", "WR1", "WR1", "shoot"),
               c("Favourite's RB1 + underdog's WR1, blowout (7+)", "opp", "RB1", "WR1", "blow", TRUE))
    rr <- vapply(pr, \(z) g(z[2], z[3], z[4], z[5], if (length(z) > 5) as.logical(z[6]) else NA), numeric(2))
    cor_html <- paste0("<h2>What 2023+ results say about stacks</h2><p class='s'>Correlation of how far each player beat or missed his projection (normal scores), for players in the same game; ",
      "these drive the simulation. + = they tend to hit together. Blowout / shootout values are shrunk toward the all-games value.</p>",
      '<div class="tw"><table><thead><tr><th class="l">Pair</th><th>Correlation</th><th>Team-games</th></tr></thead><tbody>',
      paste0(sprintf("<tr><td class='l'>%s</td><td>%s</td><td>%s</td></tr>", vapply(pr, `[`, "", 1), ifelse(is.na(rr[1, ]), "—", sprintf("%+.2f", rr[1, ])),
                     ifelse(is.na(rr[2, ]), "", format(rr[2, ], big.mark = ","))), collapse = ""), "</tbody></table></div>") }
  paste0(head,
    sprintf("<p class='s'>%s %s</p>", when, how),
    if (isTRUE(LU$frozen)) late_box(P$late, kind) else avail_box(P$avail, unique(L$name)),
    if (exists("dk_fill_box")) dk_fill_box(list(list(label = title, lineups = dk_fill_lineups(L))), sprintf("these %d lineups", nl)) else "",
    sprintf('<p class="s">Not reserving? <a href="%s" download>New-lineups CSV (%d lineups)</a> for DK &rarr; Lineups &rarr; Upload Lineups (player IDs in QB, RB, RB, WR, WR, WR, TE, FLEX, DST order).</p>', csv, nl),
    '<div class="kpis">', kpis, '</div>', if (length(cards)) paste0('<div class="lus">', paste0(cards, collapse = ""), '</div>') else "",
    sprintf("<h2>Exposure across the %d</h2>", nl), ex_html, st_html, cor_html,
    "<p class='s'>Caveats: the simulation treats our projections as the true averages, so the odds are optimistic in absolute terms; ",
    "they rank lineups well against each other. Projected ownership (which sets the field) is the fitted Play-Action model when it is available (see the Players tab).</p>",
    "</body></html>")
}

## ---- Track record of the four lineup tabs (98b_dfs_track.R; Andrew 2026-10-30) ----
dfs_track_page <- function(P) {
  b <- P$site_base; TR <- P$track; season <- P$season
  head <- paste0('<!doctype html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
    sprintf("<title>DFS track record %d</title>", season),
    '<style>:root{--bg:#fff;--fg:#1d1d1f;--mut:#666;--bd:#ddd;--th:#f3f3f5;--acc:#2b6cb0;--pos:#1f7a3a;--neg:#b42318}
@media (prefers-color-scheme:dark){:root{--bg:#141416;--fg:#e8e8ea;--mut:#9a9aa0;--bd:#333;--th:#1f1f23;--acc:#7fb0ef;--pos:#5fd68a;--neg:#ff8a80}}
body{background:var(--bg);color:var(--fg);font-family:system-ui,sans-serif;max-width:1500px;margin:1.5rem auto;padding:0 16px}
h1{font-size:1.4rem;margin:.2rem 0}h2{font-size:1.1rem;margin:1.4rem 0 .4rem}.s{color:var(--mut);font-size:13px}a{color:var(--acc)}.tw{overflow-x:auto}
table{border-collapse:collapse;font-size:13px;white-space:nowrap}th,td{border:1px solid var(--bd);padding:3px 7px;text-align:right}th{background:var(--th)}td.l,th.l{text-align:left}
td.p{color:var(--pos)}td.n{color:var(--neg)}tr.tot td{font-weight:600;background:var(--th)}span.tag{font-size:11px;padding:1px 6px;border-radius:999px;border:1px solid var(--bd);color:var(--mut)}span.live{border-color:var(--acc);color:var(--acc)}',
    DFS_SUBNAV_CSS, DFS_LU_CSS, SITE_CSS, '</style></head><body>', site_nav("dfs", b), dfs_subnav("track", b),
    sprintf("<h1>DFS lineup track record — %d</h1>", season))
  ## Showdown rows (98s_sd_track.R, Andrew 2026-11-05): one row per week (all of that week's flagship games), same columns
  SDT <- P$sd_track; sdg <- if (!is.null(SDT$games)) SDT$games else NULL
  if (!is.null(SDT$track) && nrow(SDT$track)) { if (is.null(TR)) TR <- list(built = SDT$built); TR$track <- bind_rows(TR$track, SDT$track) }
  M150 <- P$m150_track                                                                  # Millionaire 150 (98m_milly150_track.R, Andrew 2026-11-08)
  if (!is.null(M150$track) && nrow(M150$track)) { if (is.null(TR)) TR <- list(built = M150$built); TR$track <- bind_rows(TR$track, M150$track) }
  if (is.null(TR) || is.null(TR$track) || !nrow(TR$track)) return(paste0(head, "<p>No track record yet: run 98b_dfs_track.R on Stratus, then publish.</p></body></html>"))
  T <- TR$track |> filter(season == !!season)
  if (!nrow(T)) return(paste0(head, "<p>No scored weeks for this season yet.</p></body></html>"))
  lf <- TR$live_from %||% c(season = season, week = 8)
  ## Showdown: two models from 2026-11-09 (Andrew): Highest projected (tab "showdown") and Captain spread ("showdown_cpt")
  ## + Winners' mix ("showdown_mix", Andrew 2026-11-12)
  ## + Winners' mix all (20, Play-Action) and all 150 (the mini-MAX) (Andrew 2026-12-21)
  sd_many <- any(T$tab %in% c("showdown_cpt", "showdown_mix", "showdown_mixall", "showdown_mixall150", "showdown_rank150", "showdown_rank150p"))
  cols <- tibble(tab = c("cash", "floor", "floor", "gpp", "gpp", "max", "max", "milly150", "milly150_top", "showdown", "showdown_cpt", "showdown_mix", "showdown_mixall", "showdown_mixall150", "showdown_rank150", "showdown_rank150p"), contest = c("double-up", "pa", "milly", "pa", "milly", "pa", "milly", "milly", "milly", "sd_pa", "sd_pa", "sd_pa", "sd_pa", "sd_mm", "sd_mm", "sd_mm"),
                 head = c("Cash (double-ups)", "High floor · PA", "High floor · Milly", "High ceiling · PA", "High ceiling · Milly", "Max ceiling · PA", "Max ceiling · Milly", "Millionaire 150", "Millionaire 150 · Top (test)",
                          if (sd_many) "Showdown HP · PA" else "Showdown · PA", "Showdown CS · PA", "Showdown WM · PA", "Showdown WM all · PA", "Showdown WM all 150 · mini-MAX", "Showdown Model 150 · mini-MAX", "Showdown Model 150 free · mini-MAX"))
  TAB_ORD <- c("Cash (double-ups)", "High floor", "High ceiling", "Max ceiling", "Millionaire (150)", "Millionaire 150 · Top finishes (test)", "Showdown", "Showdown · Highest projected", "Showdown · Captain spread", "Showdown · Winners' mix", "Showdown · Winners' mix all", "Showdown · Winners' mix all 150", "Showdown · Model 150 (test)", "Showdown · Model 150, no diversity rule")
  if (!any(T$tab == "showdown")) cols <- cols[cols$tab != "showdown", ]
  if (!any(T$tab == "showdown_cpt")) cols <- cols[cols$tab != "showdown_cpt", ]
  if (!any(T$tab == "showdown_mix")) cols <- cols[cols$tab != "showdown_mix", ]
  for (tb in c("showdown_mixall", "showdown_mixall150", "showdown_rank150", "showdown_rank150p")) if (!any(T$tab == tb)) cols <- cols[cols$tab != tb, ]
  for (tb in c("milly150", "milly150_top")) if (!any(T$tab == tb)) cols <- cols[cols$tab != tb, ]
  cell <- function(r) if (is.na(r)) "<td></td>" else sprintf("<td class='%s'>%+.0f%%</td>", if (r >= 0) "p" else "n", 100 * r)
  agg <- function(d) vapply(seq_len(nrow(cols)), \(j) { x <- d[d$tab == cols$tab[j] & d$contest == cols$contest[j], ]; if (!nrow(x)) NA_real_ else sum(x$won) / sum(x$fees) - 1 }, 0)
  wk <- sort(unique(T$week))
  rows <- vapply(wk, \(w) { d <- T[T$week == w, ]; src <- if (any(d$source == "live")) "live" else d$source[1]
    big <- function(x) c(if (any(x$top001, na.rm = TRUE)) "top 0.01%", if (any(x$top01 & !x$top001, na.rm = TRUE)) "top 0.1%")
    hit <- tibble(t = paste(c(big(d |> filter(contest != "double-up", !tab %in% c("showdown", "showdown_cpt", "showdown_mix", "showdown_mixall", "showdown_mixall150", "showdown_rank150", "showdown_rank150p", "milly150", "milly150_top"))),
                              sub("^", "Milly 150 ", big(d |> filter(tab == "milly150"))), sub("^", "Milly 150 top ", big(d |> filter(tab == "milly150_top"))), sub("^", if (sd_many) "Showdown HP " else "Showdown ", big(d |> filter(tab == "showdown"))),
                              sub("^", "Showdown CS ", big(d |> filter(tab == "showdown_cpt"))), sub("^", "Showdown WM ", big(d |> filter(tab == "showdown_mix"))),
                              sub("^", "Showdown WM all ", big(d |> filter(tab == "showdown_mixall"))), sub("^", "Showdown WM all 150 ", big(d |> filter(tab == "showdown_mixall150"))),
                              sub("^", "Showdown Model 150 ", big(d |> filter(tab == "showdown_rank150"))), sub("^", "Showdown Model 150 free ", big(d |> filter(tab == "showdown_rank150p")))), collapse = ", "))
    paste0("<tr><td class='l'>", w, "</td><td class='l'><span class='tag", if (src == "live") " live" else "", "'>", src, "</span></td>",
           paste(vapply(agg(d), cell, ""), collapse = ""), "<td class='l'>", hit$t, "</td></tr>") }, "")
  pre <- T |> filter(week < lf[["week"]]); tot_pre <- if (nrow(pre)) paste0("<tr class='tot'><td class='l' colspan='2'>Through week ", lf[["week"]] - 1, "</td>", paste(vapply(agg(pre), cell, ""), collapse = ""), "<td></td></tr>") else ""
  tot <- paste0("<tr class='tot'><td class='l' colspan='2'>Season to date</td>", paste(vapply(agg(T), cell, ""), collapse = ""), "<td></td></tr>")
  if (!"games" %in% names(T)) T$games <- NA_real_
  sd_lab <- function(x) mutate(x, contest_label = ifelse(grepl("^Showdown", tab_label), sprintf("%s · %d games", contest_label, games), contest_label))
  money <- T |> group_by(tab_label, contest_label) |> summarise(weeks = n(), games = sum(games, na.rm = TRUE), fees = sum(fees), won = sum(won), cashes = sum(cashes, na.rm = TRUE), entries = sum(entries),
    top1 = sum(top1, na.rm = TRUE), top01 = sum(top01, na.rm = TRUE), top001 = sum(top001, na.rm = TRUE), .groups = "drop") |>
    mutate(roi = won / fees - 1, ord = match(tab_label, TAB_ORD)) |> arrange(ord, contest_label) |> sd_lab()
  mt <- paste0('<div class="tw"><table><thead><tr><th class="l">Tab</th><th class="l">Contest</th><th>Weeks</th><th>Entry fees</th><th>Won</th><th>ROI</th><th>Cash rate</th><th>Top-1% weeks</th><th>Top-0.1%</th><th>Top-0.01%</th></tr></thead><tbody>',
    paste0(sprintf("<tr><td class='l'>%s</td><td class='l'>%s</td><td>%d</td><td>%s</td><td>%s</td>%s<td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>", money$tab_label, money$contest_label, money$weeks,
      dfs_money(round(money$fees)), dfs_money(round(money$won)), vapply(money$roi, cell, ""), dfs_pct(money$cashes / money$entries), ifelse(money$contest_label == "Double-up", "", money$top1),
      ifelse(money$contest_label == "Double-up", "", money$top01), ifelse(money$contest_label == "Double-up", "", money$top001)), collapse = ""), "</tbody></table></div>")
  past <- TR$track |> mutate(games = if ("games" %in% names(TR$track)) games else NA_real_) |> filter(season < !!season) |> group_by(tab_label, contest_label) |>
    summarise(weeks = n(), games = sum(games, na.rm = TRUE), roi = sum(won) / sum(fees) - 1, top001 = sum(top001, na.rm = TRUE), .groups = "drop") |>
    mutate(ord = match(tab_label, TAB_ORD)) |> arrange(ord, contest_label) |> sd_lab()
  ## Showdown game by game (this season): which game won or lost inside a week's cell
  if (!is.null(sdg) && !"model" %in% names(sdg)) sdg$model <- "top"
  gt <- if (!is.null(sdg) && nrow(sdg)) sdg |> filter(season == !!season) |> mutate(mo = match(model, c("top", "cpt", "mix", "mixall", "mixall150", "rank150", "rank150p"))) |> arrange(desc(week), desc(ko), mo) else NULL
  two_m <- !is.null(gt) && n_distinct(gt$model) > 1; mlab <- c(top = "Highest projected", cpt = "Captain spread", mix = "Winners' mix", mixall = "Winners' mix all", mixall150 = "Winners' mix all 150 (mini-MAX)", rank150 = "Model 150, test (mini-MAX)", rank150p = "Model 150, no diversity rule (mini-MAX)")
  gt_html <- if (!is.null(gt) && nrow(gt)) paste0("<h2>Showdown, game by game</h2><p class='s'>20 lineups in each game's flagship Play-Action ($3)", if (any(gt$model == "mixall150")) "; Winners' mix all 150 and Model 150 = 150 lineups in the game's largest $0.50 mini-MAX" else "", ". ",
      "<b>On tab</b> = the games the Showdown tabs post: kickoff 7 pm ET or later, or alone in its kickoff slot (international, holiday, Saturday games).</p><div class='tw'><table><thead><tr><th class='l'>Week</th><th class='l'>Game</th><th class='l'>Kickoff (ET)</th>",
      if (two_m) "<th class='l'>Model</th>" else "",
      "<th class='l'>Lineups</th><th>Field</th><th>ROI</th><th>Won</th><th>Cashes</th><th>Top-1% lineups</th><th>Best finish</th><th>Our best</th><th>Winner</th></tr></thead><tbody>",
      paste0(sprintf("<tr><td class='l'>%d</td><td class='l'>%s%s</td><td class='l'>%s</td>%s<td class='l'><span class='tag%s'>%s</span></td><td>%s</td>%s<td>%s</td><td>%s</td><td>%s</td><td>top %s</td><td>%.1f</td><td>%.1f</td></tr>",
        gt$week, gt$game, ifelse((if ("tab_game" %in% names(gt)) gt$tab_game else gt$primetime) %in% TRUE, " <span class='tag'>on tab</span>", ""), gt$ko_et,
        if (two_m) sprintf("<td class='l'>%s</td>", mlab[gt$model]) else "", ifelse(gt$source == "live", " live", ""), gt$source,
        formatC(gt$field, format = "d", big.mark = ","), vapply(gt$roi, cell, ""), dfs_money(round(gt$won)), ifelse(is.na(gt$cashes), "", sprintf("%d of %d", as.integer(gt$cashes), as.integer(gt$entries))),
        ifelse(is.na(gt$n_top1), "", gt$n_top1), ifelse(gt$best_pct < 0.001, sprintf("%.3f%%", 100 * gt$best_pct), sprintf("%.1f%%", 100 * gt$best_pct)), gt$best, gt$win), collapse = ""),
      "</tbody></table></div>") else ""
  pt_html <- if (nrow(past)) paste0("<h2>Back-test, earlier seasons (rebuilt the same way)</h2><div class='tw'><table><thead><tr><th class='l'>Tab</th><th class='l'>Contest</th><th>Weeks</th><th>ROI</th><th>Top-0.01% weeks</th></tr></thead><tbody>",
    paste0(sprintf("<tr><td class='l'>%s</td><td class='l'>%s</td><td>%d</td>%s<td>%s</td></tr>", past$tab_label, past$contest_label, past$weeks, vapply(past$roi, cell, ""),
      ifelse(past$contest_label == "Double-up", "", past$top001)), collapse = ""), "</tbody></table></div>") else ""
  paste0(head,
    sprintf("<p class='s'>ROI = winnings ÷ entry fees − 1, per tab and contest: 20 entries in the Play-Action ($3) and in the Millionaire ($20) for the three tournament tabs, 10 double-ups for the cash tab. <b>live</b> = the lineups the page froze at that slate's first kickoff (from week %d); <b>backfill</b> = earlier weeks rebuilt with today's code from that week's pre-game data, with models fitted without that season (so it is what the tabs would have done, not what was posted). Finishes and payouts come from the real contests (stat-api): exact payouts in the top ~1,000 places, then a smooth line to the real min cash. Double-ups: the real cash line and payout of DK NFL GIANT Double Ups ($5 / $10 / $25, averaged) where stat-api has them (2026); earlier slates use the Play-Action score at the top %.0f%%, where the real double-up lines sit (GIANT fields are much sharper than Play-Action), paid 2×. Updated %s.</p>%s%s",
      lf[["week"]], 100 * (TR$du_frac %||% 0.25), format(TR$built, "%b %d"),
      if (!is.null(SDT$track) && nrow(SDT$track)) sprintf(paste0("<p class='s'><b>Showdown</b> = 20 lineups in each game's flagship Play-Action ($3, the largest \"NFL Showdown $___K Play-Action [20 Entry Max]\"), built the way the Showdown tab builds them ",
        "(the 20 best projections with no player lacking props / a model, ", if ((SDT$rules$max_left %||% 1000) >= 50000) "any salary left unused" else sprintf("$%s or less left", format(SDT$rules$max_left, big.mark = ",")),
        ", at least 2 of 6 slots different)", if (any(T$tab == "showdown_cpt")) sprintf("; <b>HP</b> = Highest projected (that build), <b>CS</b> = Captain spread (every QB / RB / WR / TE projected %s+ DK points captains at least one lineup, the rest the same build)",
          format(SDT$cpt_thr %||% 8.5)) else "",
        if (any(T$tab == "showdown_mix")) "; <b>WM</b> = Winners' mix (captains matched to the captain mix of lineups that won $100+; see its tab)" else "",
        if (any(T$tab == "showdown_mixall")) "; <b>WM all</b> = Winners' mix with every projected player in at least one of the 20" else "",
        if (any(T$tab == "showdown_mixall150")) "; <b>WM all 150</b> = the same build with 150 lineups, in each game's largest $0.50 mini-MAX (150 entry max, $75 a game)" else "",
        if (any(T$tab == "showdown_rank150")) "; <b>Model 150</b> = a test: the 150 lineups a model gives the best chance of being the game's best one, same contests; <b>free</b> = the same without the 2 of 6 slots rule (tracked only, no tab)" else "",
        "; a week's cell adds up all of that week's games. ",
        "<b>backfill</b> = every flagship game (primetime or not) through week %d, with projections fitted without that season; <b>live</b> (from week %d) = the Showdown tab's lineups frozen at kickoff, which it posts for primetime games and games alone in their kickoff slot. ",
        "Scored on the real contest the same way. Updated %s.</p>"), SDT$live_from[["week"]] - 1, SDT$live_from[["week"]], format(SDT$built, "%b %d")) else "",
      if (!is.null(M150$track) && nrow(M150$track)) sprintf(paste0("<p class='s'><b>Millionaire 150</b> = the Millionaire (150) tab's build as if entered: 150 lineups in the $20 Millionaire Maker ($3,000 a week; not actually entered). ",
        "<b>backfill</b> = earlier weeks rebuilt the same way from that week's pre-game data (models fitted without that season)%s; <b>live</b> = the tab's lineups frozen at the first kickoff. Real finishes and payouts (our 150 take separate places). Updated %s.", if (any(T$tab == "milly150_top")) " <b>Top (test)</b> = the Top finishes tab: 150 lineups chosen as a group for one very high finish, same contest; its earlier weeks come from the back-test that picked it, and weeks between that test and the tab's start aren't scored." else "", "</p>"),
        if (!is.null(M150$live_from)) sprintf(" through week %d", M150$live_from[["week"]] - 1) else "", format(M150$built, "%b %d")) else ""),
    "<h2>Week by week</h2><div class='tw'><table><thead><tr><th class='l'>Week</th><th class='l'>Lineups</th>", paste0("<th>", cols$head, "</th>", collapse = ""), "<th class='l'>Big finishes</th></tr></thead><tbody>",
    paste(rows, collapse = ""), tot_pre, tot, "</tbody></table></div>",
    "<h2>Season totals</h2>", mt, gt_html, pt_html, "</body></html>")
}
