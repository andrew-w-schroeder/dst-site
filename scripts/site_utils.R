# ==============================================================================
# site_utils.R — helpers shared by the website refresh scripts (45_dst_refresh.R, 55_k_refresh.R) and the
# reports (44, 54). Base R + dplyr/tibble/purrr only (runs on the GitHub runner).
#   * weather: Open-Meteo forecasts (temp, wind, gusts, precipitation) for this week's outdoor venues,
#     logged to data/lines/weather_history.csv (one fetch per run, shared by D/ST and kickers)
#   * tiers:   natural-break tiers of the projections (optimal 1-D grouping)
#   * trend:   projection history (data/lines/proj_history.csv) and the dotted sparkline
#   * drivers: what moves each team's projection away from an average team this week (Vegas excluded)
# ==============================================================================

## ---- Weather ----
STADIUMS_SITE <- tibble::tribble(               # outdoor / retractable venues (domes need no forecast)
  ~stadium_id, ~lat, ~lon,
  "GNB00", 44.5013, -88.0622, "BUF00", 42.7738, -78.7870, "CLE00", 41.5061, -81.6995, "IND00", 39.7601, -86.1639,
  "JAX00", 30.3239, -81.6373, "MIA00", 25.9580, -80.2389, "NYC01", 40.8135, -74.0745, "PIT00", 40.4468, -80.0158,
  "WAS00", 38.9078, -76.8645, "SFO01", 37.4030, -121.9700, "TAM00", 27.9759, -82.5033, "DAL00", 32.7473, -97.0945,
  "DEN00", 39.7439, -105.0201, "CHI98", 41.8623, -87.6167, "KAN00", 39.0489, -94.4839, "BAL00", 39.2780, -76.6227,
  "CAR00", 35.2258, -80.8528, "CIN00", 39.0955, -84.5161, "NAS00", 36.1665, -86.7713, "BOS00", 42.0909, -71.2643,
  "PHI00", 39.9008, -75.1675, "SEA00", 47.5952, -122.3316, "PHO00", 33.5276, -112.2626, "HOU00", 29.6847, -95.4107,
  "LON00", 51.5560, -0.2796, "LON02", 51.6043, -0.0664, "MEX00", 19.3029, -99.1505, "RIO00", -22.9121, -43.2302,
  "MAD01", 40.4531, -3.6883, "SAO00", -23.5453, -46.4742, "DUB00", 53.3607, -6.2512, "BER00", 52.5147, 13.2395)
utc_time <- function(x) as.POSIXct(sub("Z$", "", x), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
iso_utc  <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
WX_COLS  <- c("pulled_at", "game_id", "kickoff", "temp", "wind", "gust", "precip_prob", "precip_in", "precip_max", "obs_wx", "obs_at", "radar", "radar_dbz", "radar_at")   # precip_max added 2026-09-25, obs_* (station report near kickoff) 2026-12-23, radar 2026-12-24 (older rows NA)

# this week's games from the nflverse schedule (roof, stadium, kickoff in UTC)
week_games <- function(season, week) {
  tmp <- tempfile(fileext = ".rds")
  ok <- tryCatch({ utils::download.file("https://github.com/nflverse/nflverse-data/releases/download/schedules/games.rds", tmp, mode = "wb", quiet = TRUE); TRUE },
                 error = function(e) FALSE)
  if (!ok) return(NULL)
  g <- readRDS(tmp)
  g <- g[g$season == season & g$week == week & g$game_type == "REG", ]
  tibble::tibble(game_id = g$game_id, stadium_id = g$stadium_id, roof = ifelse(is.na(g$roof), "", g$roof),
                 kickoff = as.POSIXct(format(as.POSIXct(paste(g$gameday, g$gametime), tz = "America/New_York"), tz = "UTC"), tz = "UTC"),
                 home_team = g$home_team, away_team = g$away_team,          # projected starters (starters.R)
                 home_qb_id = g$home_qb_id, home_qb_name = g$home_qb_name, away_qb_id = g$away_qb_id, away_qb_name = g$away_qb_name)
}

wx_fetch1 <- function(lat, lon, ko) {          # temp / wind: mean over kickoff hour + 2 h; gust: max. Rain: 1 h before to 3 h after kickoff
  d <- format(ko, "%Y-%m-%d", tz = "America/New_York"); hr <- as.integer(format(ko, "%H", tz = "America/New_York"))
  url <- sprintf(paste0("https://api.open-meteo.com/v1/forecast?latitude=%.4f&longitude=%.4f",
                        "&hourly=temperature_2m,wind_speed_10m,wind_gusts_10m,precipitation_probability,precipitation",
                        "&temperature_unit=fahrenheit&wind_speed_unit=mph&precipitation_unit=inch&timezone=America%%2FNew_York&start_date=%s&end_date=%s"),
                 lat, lon, d, d)
  js <- tryCatch(jsonlite::fromJSON(url), error = function(e) NULL)
  if (is.null(js)) return(NULL)
  h <- js$hourly; hh <- as.integer(substr(h$time, 12, 13))
  idx <- which(hh %in% hr:(hr + 2)); ir <- which(hh %in% (hr - 1):(hr + 3))     # game window / rain window (a wet field matters too)
  if (!length(idx)) return(NULL)
  mx <- function(v, i = idx) if (is.null(v) || all(is.na(v[i]))) NA_real_ else max(v[i], na.rm = TRUE)
  tibble::tibble(temp = round(mean(h$temperature_2m[idx])), wind = round(mean(h$wind_speed_10m[idx])), gust = round(mx(h$wind_gusts_10m)),
                 precip_prob = round(mx(h$precipitation_probability, ir)), precip_in = round(sum(h$precipitation[ir], na.rm = TRUE), 2),
                 precip_max = round(mx(h$precipitation, ir), 3))
}

read_wx_hist <- function(file) {
  if (!file.exists(file)) return(tibble::tibble(pulled_at = character(), game_id = character(), kickoff = character(), temp = numeric(),
                                                wind = numeric(), gust = numeric(), precip_prob = numeric(), precip_in = numeric(), precip_max = numeric(), obs_wx = character(), obs_at = character(), radar = character(), radar_dbz = numeric(), radar_at = character()))
  h <- tibble::as_tibble(utils::read.csv(file, stringsAsFactors = FALSE, colClasses = c(pulled_at = "character", game_id = "character", kickoff = "character")))
  for (v in setdiff(WX_COLS, names(h))) h[[v]] <- if (v %in% c("obs_wx", "obs_at", "radar", "radar_at")) NA_character_ else NA_real_
  for (v in c("obs_wx", "obs_at", "radar", "radar_at")) h[[v]] <- as.character(h[[v]])                 # an all-empty column is read as logical
  h[WX_COLS]
}

## ---- What is falling at the stadium right now? (Andrew 2026-12-23; JAX @ BAL wk 9 showed 45% while it was raining) ----
## A forecast only gives a chance. For games that kick off within OBS_HOURS the refresh also reads the nearest airport's latest weather report
## (METAR; National Weather Service, else aviationweather.gov; free, no key), so the page can say "raining now". Retractable and foreign venues
## without an entry are skipped. Any failure leaves the forecast alone.
OBS_HOURS <- 3.5
## closest first (Andrew 2026-12-23: some stadiums are far from an airport); the next one is read when a station has no usable report
WX_STATION <- list(GNB00 = "KGRB", BUF00 = "KBUF", CLE00 = c("KBKL", "KCLE"), IND00 = c("KIND", "KEYE"), JAX00 = c("KNIP", "KCRG", "KJAX"), MIA00 = c("KHWO", "KOPF", "KMIA"),
                   NYC01 = c("KTEB", "KEWR", "KLGA"), PIT00 = c("KAGC", "KPIT"), WAS00 = c("KCGS", "KADW", "KDCA"), SFO01 = c("KSJC", "KNUQ"), TAM00 = c("KTPA", "KTPF"),
                   DAL00 = c("KGPM", "KGKY", "KDFW"), DEN00 = c("KBJC", "KBKF", "KAPA", "KDEN"), CHI98 = c("KMDW", "KORD"), KAN00 = c("KMKC", "KLXT"), BAL00 = c("KDMH", "KBWI"),
                   CAR00 = "KCLT", CIN00 = c("KLUK", "KCVG"), NAS00 = c("KBNA", "KJWN"), BOS00 = c("KOWD", "KSFZ"), PHI00 = "KPHL", SEA00 = c("KBFI", "KSEA"),
                   PHO00 = c("KGEU", "KLUF", "KPHX"), HOU00 = "KHOU")
# "KPHL 250054Z 09012G20KT 3SM -RA BR ..." -> "light rain"; "none" when nothing falls at the station; NA = unreadable
metar_wx <- function(raw) vapply(raw, function(x) {
  if (is.na(x) || !nzchar(x)) return(NA_character_)
  tk <- strsplit(trimws(sub("\\bRMK\\b.*$", "", x)), "\\s+")[[1]]; if (length(tk) < 4) return(NA_character_)
  w <- tk[grepl("^(-|\\+)?(MI|PR|BC|DR|BL|SH|TS|FZ)?(DZ|RA|SN|SG|PL|GR|GS|IC|UP)+$", tk)]; if (!length(w)) return("none")
  k <- if (any(grepl("RA|DZ|UP", w))) "rain" else if (any(grepl("SN|SG|PL|GS", w))) "snow" else return("none")
  w <- w[grepl(if (k == "rain") "RA|DZ|UP" else "SN|SG|PL|GS", w)]
  paste0(if (any(startsWith(w, "+"))) "heavy " else if (all(startsWith(w, "-") | grepl("^DZ$", w))) "light " else "", k) }, "", USE.NAMES = FALSE)
wx_get <- function(url) { h <- curl::new_handle(useragent = "dst-site weather check (github.com/andrew-w-schroeder/dst-site)", timeout = 15, followlocation = TRUE)
  r <- curl::curl_fetch_memory(url, h); if (r$status_code != 200) stop("HTTP ", r$status_code); jsonlite::fromJSON(rawToChar(r$content)) }
wx_observe1 <- function(stn, now) {                # latest report no older than 80 minutes: list(wx, at) or NULL
  pick <- function(raw, t, txt = NULL) { w <- metar_wx(raw)
    if (!is.null(txt)) { tx <- tolower(txt); f <- ifelse(is.na(tx) | !nzchar(tx), NA, ifelse(grepl("rain|drizzle|shower|thunder", tx) & !grepl("vicinity", tx), "rain", ifelse(grepl("snow", tx), "snow", "none"))); w <- ifelse(is.na(w), f, w) }
    w[w %in% "none" & !grepl("\\bAO2", raw)] <- NA                                  # "dry" only from stations with a rain sensor (AO2); small airports may have none
    ok <- which(!is.na(w) & !is.na(t) & t <= now + 600 & t >= now - 80 * 60); if (!length(ok)) return(NULL); i <- ok[which.max(t[ok])]; list(wx = w[i], at = iso_utc(t[i])) }
  a <- tryCatch({ p <- wx_get(sprintf("https://api.weather.gov/stations/%s/observations?limit=6", stn))$features$properties; pick(as.character(p$rawMessage), utc_time(substr(p$timestamp, 1, 19)), as.character(p$textDescription)) }, error = function(e) NULL)
  if (!is.null(a)) return(a)
  tryCatch({ p <- wx_get(sprintf("https://aviationweather.gov/api/data/metar?ids=%s&format=json&hours=2", stn)); t <- if (is.numeric(p$obsTime)) as.POSIXct(p$obsTime, origin = "1970-01-01", tz = "UTC") else utc_time(sub(" ", "T", substr(p$reportTime, 1, 19))); pick(as.character(p$rawOb), t) }, error = function(e) NULL)
}

## ---- Rain in the live D/ST projections (Andrew 2026-12-23; 39r_dst_rain_test.R passed its preset rule: claude/rain-test.md) ----
## projection + term x (chance of rain - the usual share of rainy outdoor games); indoor games get 0. term = extra D/ST points when it rains at
## kickoff beyond spread, total, venue, wind, cold and snow, 2001-25 (what 39r used for 2026). Update both once a year (39r, rain_history.rds).
RAIN_DST  <- c(espn = 0.441, yahoo = 0.313, ffpc = 0.383)
RAIN_BASE <- 0.0608
## chance of rain at kickoff from the forecast amount (inches, 1 h before to 3 h after kickoff): 39r's curve on 879 games, read off its report
## (dry 2%, up to 0.05 in 37%, 0.05-0.15 43%, 0.15-0.24 49%, 0.24+ 63%). Rain at the nearest airport within 90 minutes of kickoff = 100%;
## a dry report keeps the forecast's chance, since rain can still arrive. Radar (Andrew 2026-12-24): airport AND radar show rain = 100%; the
## airport alone counts as before when there is no radar reading; if the two disagree, the forecast's chance stays and the page shows both.
rain_chance <- function(precip_in, obs_wx = NA, obs_at = NA, kickoff = as.POSIXct(NA)) {
  p <- ifelse(is.na(precip_in), NA_real_, ifelse(precip_in < 0.005, 0.02, stats::plogis(-0.84 + 2.16 * sqrt(pmax(precip_in, 0)))))
  near <- as.numeric(difftime(kickoff, utc_time(as.character(obs_at)), units = "mins")); ifelse(grepl("rain", obs_air(obs_wx)) & !(obs_radar(obs_wx) %in% "none") & !is.na(near) & near <= 90, 1, p) }
rain_points <- function(system, indoor, chance) { b <- unname(RAIN_DST[system]); if (is.na(b)) b <- 0; ifelse(indoor %in% 0 & !is.na(chance), b * (chance - RAIN_BASE), 0) }

## ---- Radar over the stadium, a second source (Andrew 2026-12-23/24) ----
## RainViewer (https://www.rainviewer.com/: free for personal use, no key, credit + link required: obs_txt shows both). One picture centred on the
## stadium (zoom 7, its maximum; ~0.5 km per pixel), newest frame no older than 25 min. Colours -> dBZ with RainViewer's own colour table.
## "rain" / "snow" = at least a quarter of the area within 3 km shows 15+ dBZ (light rain or more); else "none". NA (= not used) when anything
## fails, a colour isn't in the table, or the picture is completely empty while the airport reports rain (a sign of missing radar data).
RADAR <- list(api = Sys.getenv("RADAR_API", "https://api.rainviewer.com/public/weather-maps.json"),
              table = Sys.getenv("RADAR_TABLE", "https://www.rainviewer.com/files/rainviewer_api_colors_table.csv"), km = 3, dbz = 15, share = 0.25, max_age = 25)
radar_env <- new.env()
radar_bytes <- function(url) { r <- curl::curl_fetch_memory(url, curl::new_handle(useragent = "dst-site weather check (github.com/andrew-w-schroeder/dst-site)", timeout = 15, followlocation = TRUE))
  if (r$status_code != 200) stop("HTTP ", r$status_code, " from ", sub("^https?://([^/]+).*$", "\\1", url)); r$content }
radar_setup <- function(now) {                      # frame list and colour table, once per run
  if (!is.null(radar_env$tab)) return(invisible())
  if (!requireNamespace("png", quietly = TRUE) && nzchar(Sys.getenv("GITHUB_ACTIONS"))) utils::install.packages("png", quiet = TRUE)
  if (!requireNamespace("png", quietly = TRUE)) stop("R package png is not installed")
  js <- jsonlite::fromJSON(rawToChar(radar_bytes(RADAR$api))); fr <- js$radar$past; if (is.null(fr) || !nrow(fr)) stop("no radar frames")
  fr <- fr[which.max(fr$time), ]; at <- as.POSIXct(fr$time, origin = "1970-01-01", tz = "UTC")
  if (as.numeric(difftime(now, at, units = "mins")) > RADAR$max_age) stop("newest radar frame is from ", format(at, "%H:%M"), " UTC")
  x <- utils::read.csv(text = rawToChar(radar_bytes(RADAR$table)), check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character", comment.char = "")
  j <- which(trimws(names(x)) == "Universal Blue")[1]; if (is.na(j)) stop("no Universal Blue column in the colour table")
  d <- suppressWarnings(as.numeric(x[[1]])); ok <- !is.na(d) & grepl("^#[0-9A-Fa-f]{8}$", trimws(x[[j]])); d <- d[ok]; h <- trimws(x[[j]])[ok]; if (length(d) < 50) stop("colour table not readable")
  radar_env$tab <- data.frame(dbz = d, kind = ifelse(cumsum(c(0, diff(d) < 0)) == 0, "rain", "snow"), r = strtoi(substr(h, 2, 3), 16), g = strtoi(substr(h, 4, 5), 16), b = strtoi(substr(h, 6, 7), 16), a = strtoi(substr(h, 8, 9), 16))
  radar_env$path <- paste0(js$host, fr$path); radar_env$at <- at; invisible() }
radar_at <- function(lat, lon, now) {               # list(wx, dbz, empty)
  radar_setup(now); im <- png::readPNG(radar_bytes(sprintf("%s/512/7/%.4f/%.4f/2/0_1.png", radar_env$path, lat, lon))); n <- dim(im)[1]
  if (length(dim(im)) != 3 || dim(im)[3] < 3) stop("unexpected radar picture"); al <- if (dim(im)[3] == 4) im[, , 4] else matrix(1, n, dim(im)[2])
  km <- 40075 * cos(lat * pi / 180) / 128 / n; q <- ceiling(RADAR$km / km); c0 <- n / 2 + 0.5; g <- expand.grid(y = seq(floor(c0 - q), ceiling(c0 + q)), x = seq(floor(c0 - q), ceiling(c0 + q)))
  g <- as.matrix(g[(g$y - c0)^2 + (g$x - c0)^2 <= (RADAR$km / km)^2, ]); A <- round(255 * al[g]); ch <- vapply(1:3, \(k) round(255 * im[cbind(g, k)]), numeric(nrow(g)))
  dbz <- rep(-32, nrow(g)); kind <- rep("", nrow(g)); T <- radar_env$tab[radar_env$tab$a > 0, ]
  for (i in which(A > 0)) { e <- (T$r - ch[i, 1])^2 + (T$g - ch[i, 2])^2 + (T$b - ch[i, 3])^2 + (T$a - A[i])^2; j <- which.min(e); if (e[j] > 600) stop("a radar colour is not in the table"); dbz[i] <- T$dbz[j]; kind[i] <- T$kind[j] }
  hit <- dbz >= RADAR$dbz
  list(wx = if (mean(hit) >= RADAR$share) (if (mean(kind[hit] == "snow") > 0.5) "snow" else "rain") else "none", dbz = stats::median(dbz), empty = !any(al > 0)) }
## the station report and the radar travel together as "light rain|radar:rain" (wx_latest) so the pages need no new columns
obs_air <- function(x) { v <- sub("\\|radar:.*$", "", as.character(x)); ifelse(is.na(x) | !nzchar(v), NA_character_, v) }
obs_radar <- function(x) ifelse(grepl("|radar:", x, fixed = TRUE), sub("^.*\\|radar:", "", as.character(x)), NA_character_)

wx_observe <- function(stns, now) { for (z in stns) { o <- wx_observe1(z, now); if (!is.null(o)) return(c(o, stn = z)) }; NULL }

# fetch forecasts for games not yet started (skips games pulled < min_gap minutes ago, so D/ST and
# kickers share one fetch per run); returns the history
wx_update <- function(file, games, now, min_gap = 30, skip = nzchar(Sys.getenv("NO_WEATHER"))) {
  hist <- read_wx_hist(file)
  if (is.null(games) || skip) return(hist)
  recent <- hist$game_id[!is.na(utc_time(hist$pulled_at)) & as.numeric(difftime(now, utc_time(hist$pulled_at), units = "mins")) < min_gap]
  todo <- dplyr::inner_join(games, STADIUMS_SITE, by = "stadium_id")
  todo <- todo[todo$roof != "dome" & todo$kickoff > now & !todo$game_id %in% recent, ]
  ## Andrew 2026-12-22 (wk 16: HOU @ PHI and GB @ CHI blank on the D/ST page): one failed request left a game without a forecast until the
  ## next refresh. Games that fail are asked for again after 5, 15 and 30 s (no new round once 90 s have gone by, so an outage can't stall the run).
  got <- vector("list", nrow(todo)); left <- seq_len(nrow(todo)); t_wx <- Sys.time(); op <- options(timeout = 20); on.exit(options(op), add = TRUE)
  for (pause in c(0, 5, 15, 30)) {
    if (!length(left) || (pause > 0 && as.numeric(difftime(Sys.time(), t_wx, units = "secs")) > 90)) break
    Sys.sleep(pause)
    for (i in left) { w <- tryCatch(wx_fetch1(todo$lat[i], todo$lon[i], todo$kickoff[i]), error = function(e) NULL); if (is.null(w)) next
      got[[i]] <- dplyr::bind_cols(tibble::tibble(pulled_at = iso_utc(now), game_id = todo$game_id[i], kickoff = iso_utc(todo$kickoff[i])), w) }
    left <- which(vapply(got, is.null, NA))
  }
  if (length(left)) message("weather: no forecast after retries for ", paste(todo$game_id[left], collapse = ", "), " (stored values are used where there are any)")
  new <- dplyr::bind_rows(got)
  if (nrow(new)) { new$obs_wx <- NA_character_; new$obs_at <- NA_character_; new$radar <- NA_character_; new$radar_dbz <- NA_real_; new$radar_at <- NA_character_; g <- todo[match(new$game_id, todo$game_id), ]
    for (i in which(as.numeric(difftime(g$kickoff, now, units = "hours")) <= OBS_HOURS & g$stadium_id %in% names(WX_STATION))) {
      o <- tryCatch(wx_observe(WX_STATION[[g$stadium_id[i]]], now), error = function(e) NULL)
      if (is.null(o)) message("weather: no station report for ", new$game_id[i]) else { new$obs_wx[i] <- o$wx; new$obs_at[i] <- o$at; message("weather: ", new$game_id[i], " at ", o$stn, ": ", o$wx) }
      rd <- tryCatch(radar_at(g$lat[i], g$lon[i], now), error = function(e) { message("weather: no radar for ", new$game_id[i], " (", conditionMessage(e), ")"); NULL })
      if (!is.null(rd) && rd$empty && grepl("rain|snow", new$obs_wx[i])) { message("weather: radar picture empty while the airport reports ", new$obs_wx[i], ": not used"); rd <- NULL }
      if (!is.null(rd)) { new$radar[i] <- rd$wx; new$radar_dbz[i] <- rd$dbz; new$radar_at[i] <- iso_utc(radar_env$at); message("weather: ", new$game_id[i], " radar: ", rd$wx, " (median ", rd$dbz, " dBZ)") } } }
  if (nrow(new)) { hist <- dplyr::bind_rows(hist, new); dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
                   utils::write.csv(hist, file, row.names = FALSE); message("weather: ", nrow(new), " forecasts from Open-Meteo") }
  else if (nrow(todo)) message("weather: no new forecasts (fetch failed) — using stored values")
  hist
}
# newest forecast pulled before kickoff, per game (started games stay frozen at their last pre-kickoff forecast)
wx_latest <- function(hist) {
  if (!nrow(hist)) return(tibble::tibble(game_id = character(), temp = numeric(), wind = numeric(), gust = numeric(), precip_prob = numeric(), precip_in = numeric(), precip_max = numeric(), obs_wx = character(), obs_at = character(), wx_time = as.POSIXct(character())))
  h <- dplyr::mutate(hist, t = utc_time(pulled_at), ko = utc_time(kickoff))
  h <- h[!is.na(h$t) & h$t < h$ko, ]
  h <- dplyr::ungroup(dplyr::slice_max(dplyr::group_by(h, game_id), t, n = 1, with_ties = FALSE))
  dplyr::transmute(h, game_id, temp, wind, gust, precip_prob, precip_in, precip_max = dplyr::coalesce(precip_max, precip_in / 3), obs_wx = if (!"obs_wx" %in% names(h)) NA_character_ else if (!"radar" %in% names(h)) obs_wx else ifelse(is.na(radar) | !nzchar(radar), obs_wx, paste0(dplyr::coalesce(as.character(obs_wx), ""), "|radar:", radar)), obs_at = if ("obs_at" %in% names(h)) obs_at else NA_character_, wx_time = t)   # old rows: 3-h total / 3
}
# Rain intensity from the peak hourly rate in the rain window (NWS: light < 0.10 in/h, moderate 0.10–0.30, heavy > 0.30).
# The forecast amount is one best-guess run, so "60% chance, light" is common; the chance says whether it rains at all.
rain_level <- function(mx) ifelse(is.na(mx), NA_character_, ifelse(mx < 0.01, "", ifelse(mx < 0.10, "light", ifelse(mx < 0.30, "moderate", "heavy"))))
RAIN_HIGH <- 50                                   # % chance that counts as "likely"
rain_cls <- function(prob, mx) { lv <- rain_level(mx)
  ifelse(!is.na(prob) & prob >= RAIN_HIGH & lv %in% "heavy", "wx2", ifelse(!is.na(prob) & prob >= RAIN_HIGH & lv %in% "moderate", "wx1", "")) }
wind_cls <- function(x) ifelse(is.na(x), "", ifelse(x > 25, "wx2", ifelse(x > 15, "wx1", "")))     # sustained wind or gust, mph
rain_txt <- function(prob, mx) ifelse(is.na(prob), "", paste0(round(prob), "% rain", ifelse(is.na(rain_level(mx)) | !nzchar(coalesce(rain_level(mx), "")), "", paste0(" (", rain_level(mx), ")"))))
wspan <- function(txt, cls) ifelse(nzchar(cls), sprintf('<span class="%s">%s</span>', cls, txt), txt)
# compact label: "64° · 8 mph (g 17) · 60% rain (moderate)"; html = TRUE colours wind / gust > 15 / 25 mph and likely moderate / heavy rain
wx_label <- function(indoor, temp, wind, gust, precip_prob, precip_max = NA, html = FALSE, obs = NA, obs_at = NA) {
  w <- paste0(round(wind), " mph"); g <- ifelse(is.na(gust), "", paste0("(g ", round(gust), ")")); r <- rain_txt(precip_prob, precip_max)
  if (html) { w <- wspan(w, wind_cls(wind)); g <- ifelse(nzchar(g), wspan(g, wind_cls(gust)), g); r <- ifelse(nzchar(r), wspan(r, rain_cls(precip_prob, precip_max)), r) }
  ifelse(indoor %in% 1, "indoor", ifelse(is.na(wind), "—",
    paste0(ifelse(is.na(temp), "", paste0(round(temp), "° · ")), w, ifelse(nzchar(g), paste0(" ", g), ""), ifelse(nzchar(r), paste0(" · ", r), ""), obs_txt(obs, obs_at, html))))
}
# " · raining at 7:54 PM (light)" from the last station report before kickoff; nothing when there is no report
obs_txt <- function(obs, at, html = FALSE) { rad <- obs_radar(obs); obs <- obs_air(obs); t <- utc_time(as.character(at)); tm <- ifelse(is.na(t), "", paste0(" at ", sub("^0", "", format(t, "%I:%M %p", tz = "America/New_York"))))
  k <- ifelse(grepl("rain", obs), "raining", ifelse(grepl("snow", obs), "snowing", ifelse(obs %in% "none", "dry", ""))); lv <- ifelse(grepl("light", obs), " (light)", ifelse(grepl("heavy", obs), " (heavy)", ""))
  s <- ifelse(nzchar(k), paste0(k, tm, lv), ""); if (html) s <- ifelse(k %in% c("raining", "snowing"), wspan(s, ifelse(grepl("heavy", obs), "wx2", "wx1")), s); s <- ifelse(nzchar(s), paste0(" · ", s), "")
  rk <- c(rain = "rain", snow = "snow", none = "clear")[rad]; nm <- if (html) '<a href="https://www.rainviewer.com/" title="Weather data by RainViewer">radar</a>' else "radar (RainViewer)"; paste0(s, ifelse(is.na(rk), "", paste0(" · ", nm, ": ", rk))) }

## ---- Tiers: optimal 1-D grouping (Jenks natural breaks by dynamic programming) ----
# Returns tier (1 = best) and whether the drop into each tier is a clear break (gap > `clear`).
tiers <- function(x, k = 6, clear = NULL) {
  n <- length(x); k <- min(k, n); o <- order(-x); xs <- x[o]
  cs <- c(0, cumsum(xs)); cs2 <- c(0, cumsum(xs^2))
  sse <- function(i, j) { m <- j - i + 1; s <- cs[j + 1] - cs[i]; cs2[j + 1] - cs2[i] - s^2 / m }
  D <- matrix(Inf, k, n); B <- matrix(0L, k, n); for (j in 1:n) D[1, j] <- sse(1, j)
  if (k >= 2) for (kk in 2:k) for (j in kk:n) for (i in kk:j) { v <- D[kk - 1, i - 1] + sse(i, j); if (v < D[kk, j]) { D[kk, j] <- v; B[kk, j] <- i } }
  cl <- integer(n); j <- n; for (kk in k:1) { i <- if (kk == 1) 1 else B[kk, j]; cl[i:j] <- kk; j <- i - 1 }
  tier <- integer(n); tier[o] <- cl
  gap_in <- sapply(seq_len(k), function(t) if (t == 1) NA else min(x[tier == t - 1]) - max(x[tier == t]))
  list(tier = tier, gap_in = gap_in, clear = if (is.null(clear)) rep(NA, k) else gap_in > clear)
}

# Cell colour by tier: 1 = dark green, 2 = light green, second-to-last = light red, last = dark red
tier_cls <- function(tier, k = max(tier, na.rm = TRUE)) ifelse(tier == 1, "t1", ifelse(tier == 2, "t2", ifelse(tier == k, "t6", ifelse(tier == k - 1, "t5", ""))))

## ---- Projection history + dotted trend sparkline ----
PH_COLS <- c("model", "season", "week", "system", "team", "time", "kind", "proj", "implied")   # implied added 2026-09-25 (older rows NA)
read_ph <- function(file) {
  if (!file.exists(file)) return(tibble::tibble(model = character(), season = integer(), week = integer(), system = character(), team = character(),
                                                time = character(), kind = character(), proj = numeric(), implied = numeric()))
  h <- tibble::as_tibble(utils::read.csv(file, stringsAsFactors = FALSE, colClasses = c(model = "character", system = "character", team = "character", time = "character", kind = "character")))
  if (!"implied" %in% names(h)) h$implied <- NA_real_
  h
}
# base = weekly-run projections (added ONCE per week, at the first weekly run's fit time: a mid-week rerun of the model
# does not replace it, so Δ columns and the trend's open dot always refer to the first (Tuesday) run), cur = this refresh
ph_update <- function(file, model, season, week, fit_time, base, cur, now) {   # base / cur: system, team, proj [, implied]
  ph <- read_ph(file)
  has_base <- any(ph$model == model & ph$season == season & ph$week == week & ph$kind == "weekly")
  add <- dplyr::bind_rows(if (!has_base) dplyr::mutate(base, model = model, season = season, week = week, time = iso_utc(fit_time), kind = "weekly"),
                          dplyr::mutate(cur, model = model, season = season, week = week, time = iso_utc(now), kind = "refresh"))
  if (!"implied" %in% names(add)) add$implied <- NA_real_
  ph <- dplyr::bind_rows(ph, add[PH_COLS]); dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(ph, file, row.names = FALSE)
  ph[ph$model == model & ph$season == season & ph$week == week, ]
}
# the week's baseline = the first weekly run: proj / implied per system × team + its time (for "Δ since Tue")
ph_base <- function(ph) {
  w <- ph[ph$kind == "weekly", ]; w$t <- utc_time(w$time)
  w <- dplyr::ungroup(dplyr::slice_min(dplyr::group_by(w, system, team), t, n = 1, with_ties = FALSE))
  list(tbl = dplyr::transmute(w, system, team, proj_first = proj, implied_first = implied), time = if (nrow(w)) min(w$t) else as.POSIXct(NA))
}
# one point for the weekly run + one per refresh
trend_points <- function(ph_team) {
  ph_team$t <- utc_time(ph_team$time); ph_team <- ph_team[order(ph_team$t), ]
  wk <- ph_team[ph_team$kind == "weekly", ][1, ]
  rf <- ph_team[ph_team$kind == "refresh", ]
  dplyr::bind_rows(if (nrow(wk) && !is.na(wk$proj)) dplyr::mutate(wk, lab = paste0("weekly run ", format(wk$t, "%a %b %d", tz = "America/New_York"))),
                   dplyr::mutate(rf, lab = sub(" 0", " ", format(t, "%a %b %d %I:%M %p", tz = "America/New_York"))))
}
## trend lines show two points per day: each day's first and last (most recent) refresh (Andrew 2026-10-01)
thin_daily <- function(pts) {
  if (is.null(pts) || nrow(pts) < 3 || !"t" %in% names(pts)) return(pts)
  pts <- pts[order(pts$t), ]; day <- format(pts$t, "%Y-%m-%d", tz = "America/New_York")
  pts[!duplicated(day) | !duplicated(day, fromLast = TRUE), ]
}
sparkline <- function(pts, w = NULL, h = 24, min_span = 1) {
  if (is.null(pts) || nrow(pts) < 1) return("")
  pts <- thin_daily(pts)
  v <- pts$proj; n <- length(v); lo <- min(v); hi <- max(v)
  if (is.null(w)) w <- max(96, min(180, 10 + 7 * (n - 1)))            # grows with the number of refreshes
  if (hi - lo < min_span) { mid <- (hi + lo) / 2; lo <- mid - min_span / 2; hi <- mid + min_span / 2 }
  xs <- if (n == 1) w / 2 else 5 + (seq_len(n) - 1) * (w - 10) / (n - 1)
  ys <- h - 4 - (v - lo) / (hi - lo) * (h - 8)
  d <- v[n] - v[1]; col <- if (abs(d) < 0.05) "#888" else if (d > 0) "#1a9850" else "#d73027"
  line <- if (n > 1) sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="1.5" stroke-dasharray="3,2"/>',
                             paste(sprintf("%.1f,%.1f", xs, ys), collapse = " "), col) else ""
  dots <- paste(sprintf('<circle cx="%.1f" cy="%.1f" r="%s" fill="%s"%s><title>%s: %.2f</title></circle>', xs, ys,
                        ifelse(pts$kind == "weekly", "2.6", if (n > 12) "1.7" else "2.2"), ifelse(pts$kind == "weekly", "var(--bg)", col),
                        ifelse(pts$kind == "weekly", sprintf(' stroke="%s" stroke-width="1.3"', col), ""), pts$lab, v), collapse = "")
  sprintf('<svg class="spark" width="%d" height="%d" viewBox="0 0 %d %d" role="img"><title>%s</title>%s%s</svg>', w, h, w, h,
          paste(sprintf("%s: %.2f", pts$lab, v), collapse = "; "), line, dots)
}

## ---- Drivers: occlusion attribution ----
# For each feature group: projection minus the projection with that group set to this week's league average
# (all 32 teams). Positive = the group raises this team's projection. Exact for any model; Vegas groups are excluded.
# always = groups shown whenever they move the projection by min_abs or more, even outside the top `top` (Andrew 2026-10-22:
# player availability always appears once it crosses the threshold)
drivers <- function(te, pred_fun, groups, top = 4, min_abs = 0.05, always = character()) {
  full <- pred_fun(te)
  M <- sapply(names(groups), function(g) {
    v <- intersect(groups[[g]], names(te)); if (!length(v)) return(rep(0, nrow(te)))
    t2 <- te; for (cc in v) t2[[cc]] <- mean(te[[cc]], na.rm = TRUE); full - pred_fun(t2) })
  M <- matrix(M, nrow = nrow(te), dimnames = list(NULL, names(groups)))
  txt <- apply(M, 1, function(r) { r <- r[abs(r) >= min_abs]; if (!length(r)) return("No feature group moves this projection by 0.05+ from an average team.")
    keep <- names(r)[order(-abs(r))][seq_len(min(top, length(r)))]; keep <- union(keep, intersect(always, names(r)))
    r <- r[keep]; r <- r[order(-abs(r))]; paste(sprintf("%+.2f  %s", r, names(r)), collapse = "\n") })
  list(text = txt, matrix = M)
}
# D/ST feature groups: model family × side (mirrors family_of() in 40_dst_model.R)
dst_groups <- function(vars) {
  b <- sub("^(o_|d_|t_)", "", vars)
  fam <- dplyr::case_when(
    vars %in% c("spread", "total_line", "implied_opp", "implied_own", "home") ~ "vegas",
    vars %in% c("indoor", "grass", "temp", "wind", "wind_hi", "cold", "rest_diff", "div_game", "week") ~ "Venue, weather & rest",
    startsWith(vars, "qb_") ~ "Opp. QB career rates",
    b %in% c("qb_cont", "pc_cont", "n_hist") ~ "Opp. QB / play-caller continuity",
    vars %in% c("press_x", "sack_x") ~ "Pass-rush vs pass-pro matchup",
    vars == "to_x" ~ "Turnover matchup",
    b %in% c("epa_play", "epa_pass", "epa_rush", "succ", "succ_pass", "succ_rush", "ypp", "third_conv", "td_drive", "pts_g", "yds_g") ~ "efficiency",
    b %in% c("expl", "expl_pass", "expl_rush") ~ "explosive plays",
    b %in% c("sack_rate", "hit_rate", "sacked_g") ~ "sacks & QB hits",
    b %in% c("press_rate", "hurry_rate", "blitz_rate", "bad_throw") ~ "pressure & blitz",
    b %in% c("int_rate", "fum_rate", "fuml_rate", "to_rate", "to_given_g") ~ "turnovers",
    b %in% c("neg_rate", "runloss_rate") ~ "negative plays",
    b %in% c("pass_rate", "pass_oe", "plays_g", "punt_drive") ~ "play volume & pass rate",
    b %in% c("sec_play", "sec_play_neu") ~ "pace (sec / play)",
    b %in% c("sr_succ", "sr_fail") ~ "success / failure rate (PFR)",
    b %in% c("pen_play", "penyds_g") ~ "penalties",
    startsWith(b, "dst_") | b %in% c("fp_g", "fpc_g") ~ "D/ST points history",
    b %in% c("ngs_press", "ngs_ttp", "ngs_p2s", "ngs_blitz", "ngs_getoff") ~ "pass rush (NGS)",
    b %in% c("ngs_ttt", "ngs_sep", "ngs_yacoe", "ngs_pa") ~ "passing (NGS)",
    b %in% c("ngs_ryoe", "ngs_ybco", "ngs_stuff", "ngs_light", "ngs_stacked") ~ "run game (NGS)",
    startsWith(b, "ftn_") ~ "charting (FTN)",
    b %in% c("rush_out", "front_out", "db_out", "cov_out", "tfl_out", "rush_gone", "front_gone", "db_gone", "cov_gone", "tfl_gone") ~ "Defensive availability",   # Andrew 2026-10-22
    b %in% c("ol_out", "ol_gone") ~ "Opp. OL availability",
    TRUE ~ "other")
  side <- ifelse(grepl("^d_", vars) & !fam %in% c("vegas") & !grepl("^(Venue|Opp\\.|Pass-rush|Turnover|Defensive avail)", fam), "This D: ",
                 ifelse(grepl("^o_", vars) & !grepl("^(Venue|Opp\\.|Pass-rush|Turnover)", fam), "Opp. offense: ",
                        ifelse(grepl("^t_", vars), "Own offense: ", "")))
  lab <- paste0(side, fam)
  keep <- fam != "vegas"
  split(vars[keep], lab[keep])
}
# kicker feature groups (Vegas and the league-level trend terms excluded: the latter are equal for every team)
k_groups <- function(vars) {
  lab <- dplyr::case_when(
    vars %in% c("indoor", "wind_o", "wind_hi", "temp", "cold", "altitude", "grass", "wind_x_long") ~ "Weather & venue",
    vars %in% c("k_fg_pct", "k_fg50_pct", "k_xp_pct") ~ "Kicker career accuracy",
    vars %in% c("k_fgoe", "k_fgoe2", "k_fgoe2r", "k_xpoe", "k_log_fga", "k_new", "k_drafted") ~ "Kicker recent skill & experience",
    vars %in% c("k_long_share", "k_avg_dist") ~ "Kicker range (long attempts)",
    vars %in% c("c_fg_oe", "c_longfg_oe") ~ "Coach FG tendency (LFGOE)",          # split 2026-10-06: FG attempts vs go-for-it
    startsWith(vars, "c_") ~ "Coach go-for-it (GROE)",
    grepl("sec_play", vars) ~ "Game pace (sec / play)",
    startsWith(vars, "o_") ~ "Own offense (scoring / drives)",
    startsWith(vars, "d_") ~ "Opp. defense (points / drives allowed)",
    TRUE ~ NA_character_)
  keep <- !is.na(lab)
  split(vars[keep], lab[keep])
}

## ---- HTML bits shared by the reports ----
tip_span <- function(text, tip) ifelse(is.na(tip) | !nzchar(tip), text,
  sprintf('<span class="tt" tabindex="0">%s<span class="tip">%s</span></span>', text, gsub("\n", "<br>", tip)))
SITE_CSS <- '
.tt{position:relative;cursor:help;border-bottom:1px dotted var(--muted,#888)}
.tt .tip{display:none;position:absolute;left:0;top:1.4em;z-index:20;min-width:260px;max-width:340px;white-space:normal;text-align:left;
  background:var(--bg,#fff);color:var(--fg,#222);border:1px solid var(--line,#ccc);border-radius:6px;padding:6px 8px;font-size:12.5px;
  box-shadow:0 2px 10px rgba(0,0,0,.18);font-weight:400;line-height:1.35}
.tt:hover .tip,.tt:focus .tip{display:block}
tr.tb-clear td{border-top:3px solid var(--fg,#222)}tr.tb-soft td{border-top:2px dashed var(--muted,#888)}
tr.tier-odd td:not(.top):not(.bot):not(.t1):not(.t2):not(.t5):not(.t6):not(.wx1):not(.wx2):not(.fl1):not(.fl2){background:rgba(127,127,127,.08)}
svg.spark{vertical-align:middle;overflow:visible}
:root{--t1:#9fd8b0;--t2:#e0f3e6;--t5:#fbe3e3;--t6:#f2b6b6;--wx1:#fbd5d5;--wx2:#f19a9a}
@media (prefers-color-scheme: dark){:root{--t1:#1f6b3a;--t2:#173a24;--t5:#3d1c1c;--t6:#6e2727;--wx1:#5a2a2a;--wx2:#8f2f2f}}
td.t1{background:var(--t1);font-weight:700}td.t2{background:var(--t2);font-weight:600}td.t5{background:var(--t5)}td.t6{background:var(--t6)}
span.wx1,span.wx2{border-radius:3px;padding:0 3px}span.wx1{background:var(--wx1)}span.wx2{background:var(--wx2);font-weight:600}
td.wx1{background:var(--wx1)}td.wx2{background:var(--wx2);font-weight:600}
td.stk,th.stk{position:sticky;z-index:2}td.stk{background:var(--bg,#fff)}th.stk{z-index:4}
td.stk:hover,td.stk:focus-within{z-index:6}
tr.tier-odd td.stk.stk:not(.top):not(.bot):not(.t1):not(.t2):not(.t5):not(.t6):not(.wx1):not(.wx2):not(.fl1):not(.fl2){background:linear-gradient(rgba(127,127,127,.08),rgba(127,127,127,.08)),var(--bg,#fff)}
td.stk.t1{background:var(--t1)}td.stk.t2{background:var(--t2)}td.stk.t5{background:var(--t5)}td.stk.t6{background:var(--t6)}
td.stk-last,th.stk-last{box-shadow:2px 0 3px -1px rgba(0,0,0,.25)}
:root{--fl1:#fcecc8;--fl2:#f6c86a}@media (prefers-color-scheme: dark){:root{--fl1:#4a3a14;--fl2:#7a5b12}}
td.fl1{background:var(--fl1)}td.fl2{background:var(--fl2);font-weight:700}
.dragx{cursor:grab}.dragx.dragging{cursor:grabbing;user-select:none}.dragx .tt{cursor:help}
.scrollbtns{display:flex;justify-content:flex-end;align-items:center;gap:6px;margin:.4rem 0 -.2rem;font-size:12px;color:var(--muted,var(--mut,#666))}
.scrollbtns button{border:1px solid var(--line,var(--bd,#ccc));background:var(--head,var(--th,#f3f3f3));color:var(--fg,#222);border-radius:6px;
  min-width:44px;height:30px;font-size:14px;cursor:pointer;touch-action:none;user-select:none}
.scrollbtns button:active{filter:brightness(.92)}
td.stk:hover,td.stk:focus-within,td:hover,td:focus-within{z-index:30}td:hover,td:focus-within{position:relative}td.stk:hover,td.stk:focus-within{position:sticky}
.tt .tip{position:fixed}'
# Sticky first columns: tables with data-stick="n" keep their first n columns in view when scrolled sideways.
# Offsets are measured in the browser (column widths vary), and again when a tab is shown or the window resized.
SITE_JS <- 'function stickCols(){document.querySelectorAll("table[data-stick]").forEach(t=>{if(!t.offsetParent)return;
const n=+t.dataset.stick,hr=t.tHead.rows[0];let left=0;for(let c=0;c<n&&c<hr.cells.length;c++){const w=hr.cells[c].getBoundingClientRect().width;
[...t.rows].forEach(r=>{const x=r.cells[c];if(!x)return;x.classList.add("stk");x.classList.toggle("stk-last",c==n-1);x.style.left=left+"px"});left+=w}})}
window.addEventListener("load",stickCols);window.addEventListener("resize",stickCols);
function dragScroll(){document.querySelectorAll("table[data-stick]").forEach(t=>{const sc=t.closest(".tw")||t;if(sc.dataset.drag)return;sc.dataset.drag="1";sc.classList.add("dragx");
let down=false,x0=0,s0=0,moved=false;
sc.addEventListener("mousedown",e=>{if(e.button!==0)return;down=true;moved=false;x0=e.pageX;s0=sc.scrollLeft});
window.addEventListener("mousemove",e=>{if(!down)return;const dx=e.pageX-x0;if(Math.abs(dx)>5){moved=true;sc.classList.add("dragging")}if(moved){sc.scrollLeft=s0-dx;e.preventDefault()}});
window.addEventListener("mouseup",()=>{down=false;sc.classList.remove("dragging")});
sc.addEventListener("click",e=>{if(moved){e.stopPropagation();e.preventDefault();moved=false}},true);
const bar=document.createElement("div");bar.className="scrollbtns";bar.innerHTML=`<span>drag the table or hold</span><button type="button" data-d="-1" aria-label="scroll left">\u25C0</button><button type="button" data-d="1" aria-label="scroll right">\u25B6</button>`;
sc.parentNode.insertBefore(bar,sc);
bar.querySelectorAll("button").forEach(b=>{let iv=null;const go=()=>{sc.scrollLeft+=(+b.dataset.d)*14};
const start=e=>{e.preventDefault();go();clearInterval(iv);iv=setInterval(go,16)},stop=()=>{clearInterval(iv);iv=null};
b.addEventListener("mousedown",start);b.addEventListener("touchstart",start,{passive:false});
["mouseup","mouseleave","touchend","touchcancel"].forEach(ev=>b.addEventListener(ev,stop))})})}
window.addEventListener("load",dragScroll);
function placeTip(t){const tip=t.querySelector(".tip");if(!tip)return;requestAnimationFrame(()=>{const r=t.getBoundingClientRect(),w=tip.offsetWidth||300,h=tip.offsetHeight||120;
let x=Math.max(8,Math.min(r.left,window.innerWidth-w-8)),y=r.bottom+4;if(y+h>window.innerHeight-8)y=Math.max(8,r.top-h-4);tip.style.left=x+"px";tip.style.top=y+"px"})}
document.addEventListener("mouseover",e=>{const t=e.target.closest&&e.target.closest(".tt");if(t)placeTip(t)});
document.addEventListener("focusin",e=>{const t=e.target.closest&&e.target.closest(".tt");if(t)placeTip(t)});'

## ---- This week's Sleeper / ESPN ranks next to ours ----
# Amber: the source ranks it far enough above OR below us. % = the gap divided by the better of the two ranks, and only where it
# matters: one of the two ranks inside `cap` (18 = rostered in a 12-team league; NA = no cap).
# D/ST and kickers (Andrew 2026-10-08, was 25% / 50% / 3 spots): pale ("fl1") = 50%+ AND 5+ spots, strong ("fl2") = 100%+ AND 10+ spots.
# The Players page keeps 25% / 50% / 3 spots with its own rule (64 pp_flag).
AMBER_PCT <- 0.50; AMBER_MIN <- 5; AMBER_STRONG <- 1.00; AMBER_MIN_STRONG <- 10
rank_flag <- function(ours, theirs, cap = 18, pct = c(AMBER_PCT, AMBER_STRONG), min = c(AMBER_MIN, AMBER_MIN_STRONG)) {
  cap <- rep_len(cap, length(ours)); lo <- pmin(ours, theirs); gap <- abs(theirs - ours); pc <- gap / lo
  ok <- !is.na(ours) & !is.na(theirs) & (is.na(cap) | lo <= cap)
  ifelse(!ok, "", ifelse(pc >= pct[2] & gap >= min[2], "fl2", ifelse(pc >= pct[1] & gap >= min[1], "fl1", ""))) }
AMBER_TXT <- sprintf("Shaded when that source ranks it at least %g%% and %d spots (pale) or %g%% and %d spots (strong) higher or lower than we do: %% = the gap divided by the better of the two ranks; one of the two ranks inside the top 18",
                     100 * AMBER_PCT, AMBER_MIN, 100 * AMBER_STRONG, AMBER_MIN_STRONG)
RANKCOL_TIP <- paste0("this week's rank on that site in ESPN standard scoring (their projection re-scored; the last update before kickoff). ", AMBER_TXT, ".")
# Vegas-only projection from lm coefficients stored in the weekly bundle (re-scored with the refreshed lines)
vegas_proj <- function(cf, df) { if (is.null(cf)) return(rep(NA_real_, nrow(df))); cf[is.na(cf)] <- 0; v <- setdiff(names(cf), "(Intercept)")   # NA = aliased term (implied points = total/2 ± spread/2), as predict.lm treats it
  as.numeric(cf["(Intercept)"] + as.matrix(df[v]) %*% cf[v]) }
## range bar styling shared by the three pages (the D/ST page's look; Andrew 2026-10-01): light = 80%, dark = 50%, tick =
## projection, orange = the ±, thin line = 0 points
RB_CSS <- ':root{--rng80:#c9dcf5;--rng50:#6f9ee0}@media (prefers-color-scheme: dark){:root{--rng80:#26395a;--rng50:#4f7fc4}}
.rb{position:relative;width:170px;height:14px}.rb span{position:absolute;top:0;height:14px}
.rb .r80{background:var(--rng80);border-radius:3px}.rb .r50{background:var(--rng50);border-radius:3px}
.rb .pt{width:2px;margin-left:-1px;background:var(--fg);top:-2px;height:18px}.rb .zero{width:1px;background:var(--muted,var(--mut,#888));opacity:.6}
.rb span.ci{top:4px;height:6px;background:#dd6b20;border-radius:2px}'
## Vegas flags vs FantasyPros ECR (D/ST and kicker pages; same rule as the Players page). % = (ECR rank - our rank) / the
## better of the two ranks, and at least LOVE_MIN spots apart. Four levels (Andrew 2026-10-03; before: flame / skull at 25%):
##   love 🔥 >= +50%   like 👍 +25% to +50%   dislike 🤔 -25% to -50%   fade ☠️ <= -50%
LOVE_PCT <- 0.25; LOVE_STRONG <- 0.50; LOVE_MIN <- 3
LF_SYM <- c(love = "\U0001F525", like = "\U0001F44D", dislike = "\U0001F914", fade = "\u2620\uFE0F")
lf_level <- function(pc, gap) ifelse(is.na(pc) | is.na(gap) | abs(gap) < LOVE_MIN, "",
  ifelse(pc >= LOVE_STRONG, "love", ifelse(pc >= LOVE_PCT, "like", ifelse(pc <= -LOVE_STRONG, "fade", ifelse(pc <= -LOVE_PCT, "dislike", "")))))
lf_symbol <- function(lev) unname(ifelse(lev == "", "", LF_SYM[match(lev, names(LF_SYM))]))
love_fade <- function(ours, ecr, what = "team") {
  gap <- ecr - ours; pc <- gap / pmin(ecr, ours)
  lev <- lf_level(pc, gap); sym <- lf_symbol(lev)
  tip <- ifelse(sym == "", "", sprintf("%s: we rank this %s %d, FantasyPros ECR %d (%d spot%s %s, %+.0f%%)", tools::toTitleCase(lev), what,
                                       as.integer(ours), as.integer(ecr), as.integer(abs(gap)), ifelse(abs(gap) == 1, "", "s"), ifelse(gap > 0, "higher", "lower"), 100 * pc))
  ifelse(sym == "", "", sprintf(' <span title="%s">%s</span>', tip, sym))
}
ECR_TIP <- "FantasyPros expert consensus rank this week (their own weekly page, else DynastyProcess's copy of it; the last update before kickoff). Hover for the average expert rank and the spread across experts. Shaded as for the other ranks (see the key). After the name: \U0001F525 love = we rank it at least 50% higher than ECR, \U0001F44D like = 25–50% higher, \U0001F914 dislike = 25–50% lower, \u2620\uFE0F fade = at least 50% lower (the gap divided by the better of the two ranks; always at least 3 spots)."
ecr_cell <- function(rk, avg, sd, html = TRUE) ifelse(is.na(rk), "", if (!html) as.character(rk) else
  tip_span(as.character(rk), ifelse(is.na(avg), "FantasyPros ECR", sprintf("FantasyPros ECR %d: average expert rank %.1f (\u00b1 %.1f)", as.integer(rk), avg, sd))))
rank_pts <- function(rk, pts) ifelse(is.na(rk), "", ifelse(is.na(pts), as.character(rk), sprintf("%d (%.1f)", as.integer(rk), pts)))
## ---- Track record tab (62_track_record.R → output/track/track_<season>.rds; rendered by 44 and 54) ----
## ---- Teams on bye (Andrew 2026-11-04): a line under the weekly D/ST and kicker tables ----
NFL_TEAMS <- c("ARI", "ATL", "BAL", "BUF", "CAR", "CHI", "CIN", "CLE", "DAL", "DEN", "DET", "GB", "HOU", "IND", "JAX", "KC",
               "LA", "LAC", "LV", "MIA", "MIN", "NE", "NO", "NYG", "NYJ", "PHI", "PIT", "SEA", "SF", "TB", "TEN", "WAS")
bye_note <- function(playing, what = "") {
  playing <- dplyr::recode(playing, OAK = "LV", SD = "LAC", STL = "LA", LAR = "LA", JAC = "JAX", WSH = "WAS", ARZ = "ARI")
  bye <- setdiff(NFL_TEAMS, playing)
  if (!length(bye)) return("<p class='s bye-note'><b>On bye:</b> none this week.</p>")
  sprintf("<p class='s bye-note'><b>On bye%s:</b> %s</p>", if (nzchar(what)) paste0(" (no ", what, ")") else "", paste(sort(bye), collapse = ", "))
}
track_file <- function(proj_dir, season) file.path(Sys.getenv("TRACK_DIR", file.path(proj_dir, "output/track")), sprintf("track_%d.rds", season))
`%||%` <- function(a, b) if (is.null(a)) b else a
.tr_esc <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x <- gsub("&", "&amp;", x); x <- gsub("<", "&lt;", x); gsub(">", "&gt;", x) }
.f  <- function(x, d = 2) ifelse(is.na(x), "—", formatC(x, format = "f", digits = d))
.sg <- function(x, d = 2) ifelse(is.na(x), "—", sprintf(paste0("%+.", d, "f"), x))
.pc <- function(x) ifelse(is.na(x), "—", paste0(round(100 * x), "%"))
.cls <- function(x) ifelse(is.na(x) | abs(x) < 0.005, "", ifelse(x > 0, "gain", "loss"))
tr_table <- function(cols, left = 1, foot = NULL, cls_row = NULL) {        # cols: list of list(h, v, tip, cls)
  cols <- Filter(Negate(is.null), cols)                                    # optional columns: if (cond) list(...) gives NULL
  th <- vapply(cols, function(c) sprintf('<th title="%s">%s</th>', .tr_esc(c$tip %||% ""), .tr_esc(c$h)), "")
  n <- length(cols[[1]]$v)
  rows <- vapply(seq_len(n), function(i) paste0(sprintf("<tr%s>", if (!is.null(cls_row) && nzchar(cls_row[i])) sprintf(' class="%s"', cls_row[i]) else ""),
    paste0(vapply(seq_along(cols), function(k) { cl <- c(if (k <= left) "ltxt", if (!is.null(cols[[k]]$cls)) cols[[k]]$cls[i]); cl <- cl[nzchar(cl)]
      sprintf("<td%s>%s</td>", if (length(cl)) sprintf(' class="%s"', paste(cl, collapse = " ")) else "", if (isTRUE(cols[[k]]$raw)) cols[[k]]$v[i] else .tr_esc(cols[[k]]$v[i])) }, ""), collapse = ""), "</tr>"), "")
  sprintf('<div class="tw"><table class="track"><thead><tr>%s</tr></thead><tbody>%s</tbody></table></div>', paste(th, collapse = ""), paste(rows, collapse = ""))
}
# colour follows the source, never its position (palette slots 1-4 of the reference categorical palette)
TR_SLOT <- c(Ours = "tc-s1", `Vegas-only` = "tc-s2", Sleeper = "tc-s3", ESPN = "tc-s4", ECR = "tc-s5")   # ECR: FantasyPros consensus (Andrew 2026-11-04)
# one small line chart: d = week, series, value (already cumulative); lower_better flips the note
tr_chart <- function(d, title, note, fmt = function(v) sprintf("%.2f", v)) {
  d <- d[!is.na(d$value) & d$series %in% names(TR_SLOT), ]; if (!nrow(d)) return("")
  W <- 350; H <- 176; L <- 40; R <- 118; T <- 10; B <- 24
  wks <- sort(unique(d$week)); xr <- if (length(wks) > 1) range(wks) else wks + c(-0.5, 0.5)
  yr <- range(d$value); pad <- max(diff(yr) * 0.15, 0.02 * max(1, abs(yr))); yr <- yr + c(-pad, pad)
  X <- function(w) L + (w - xr[1]) / diff(xr) * (W - L - R); Y <- function(v) T + (yr[2] - v) / diff(yr) * (H - T - B)
  ticks <- pretty(yr, 3); ticks <- ticks[ticks >= yr[1] & ticks <= yr[2]]
  grid <- paste0(sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" class="tc-grid%s"/><text x="%d" y="%.1f" class="tc-ax" text-anchor="end">%s</text>',
                         L, W - R, Y(ticks), Y(ticks), ifelse(ticks == 0, " tc-zero", ""), L - 5, Y(ticks) + 4, format(ticks, drop0trailing = TRUE)), collapse = "")
  xl <- paste0(sprintf('<text x="%.1f" y="%d" class="tc-ax" text-anchor="middle">Wk %d</text>', X(wks), H - 6, wks), collapse = "")
  ser <- intersect(names(TR_SLOT), unique(d$series))
  ends <- do.call(rbind, lapply(ser, function(k) { e <- d[d$series == k, ]; e <- e[order(e$week), ]; data.frame(k = k, y = Y(e$value[nrow(e)])) }))
  ends <- ends[order(ends$y), ]; if (nrow(ends) > 1) for (i in 2:nrow(ends)) ends$y[i] <- max(ends$y[i], ends$y[i - 1] + 13)
  lab_y <- setNames(ends$y, ends$k)
  body <- paste0(vapply(ser, function(k) { e <- d[d$series == k, ]; e <- e[order(e$week), ]
    pl <- if (nrow(e) > 1) sprintf('<polyline class="tc-line %s" points="%s"/>', TR_SLOT[k], paste(sprintf("%.1f,%.1f", X(e$week), Y(e$value)), collapse = " ")) else ""
    dots <- paste0(sprintf('<circle class="tc-dot %s" cx="%.1f" cy="%.1f" r="4"><title>%s, through week %d: %s</title></circle>', TR_SLOT[k], X(e$week), Y(e$value), k, e$week, fmt(e$value)), collapse = "")
    paste0(pl, dots, sprintf('<text x="%.1f" y="%.1f" class="tc-lab">%s %s</text>', X(max(e$week)) + 7, lab_y[k] + 4, k, fmt(e$value[nrow(e)]))) }, ""), collapse = "")
  sprintf('<figure class="tcell"><figcaption><b>%s</b> <span>%s</span></figcaption><svg viewBox="0 0 %d %d" width="100%%" role="img" aria-label="%s">%s%s%s</svg></figure>',
          .tr_esc(title), .tr_esc(note), W, H, .tr_esc(title), grid, xl, body)
}
tr_legend <- function(ser) paste0('<div class="tc-legend">', paste0(vapply(ser, function(k) sprintf('<span class="tc-key"><i class="%s"></i>%s</span>', TR_SLOT[k], k), ""), collapse = ""), "</div>")
# cumulative (season-to-date) value per source: running mean of weekly values; RMSE pooled over team-weeks
tr_cum <- function(m, col) {
  m <- m[order(m$source, m$week), ]
  dplyr::bind_rows(lapply(split(m, m$source), function(g) {
    v <- if (col == "rmse") sqrt(cumsum(g$n * g$rmse^2) / cumsum(g$n)) else cumsum(g[[col]]) / seq_len(nrow(g))
    tibble::tibble(week = g$week, series = g$source, value = v) }))
}
track_tab <- function(TR, pos, systems, ext_system = "espn", unit = "D/ST") {
  if (!identical(TR$version, 2L)) return(NULL)
  mm <- TR$metrics[TR$metrics$pos == pos, ]; if (!nrow(mm)) return(NULL)
  has18 <- all(c("ndcg_lin18", "ndcg_s12") %in% names(mm)) && any(!is.na(mm$ndcg_lin18))   # NDCG@18 (Andrew 2026-10-06; 62 from then on)
  hasss <- all(c("start12", "sit12") %in% names(mm)) && any(!is.na(mm$start12))              # start / sit accuracy (Andrew 2026-10-22)
  units <- if (pos == "DEF") "D/STs" else "kickers"
  wlab <- function(w) if (length(w) > 1) sprintf("weeks %d–%d", min(w), max(w)) else sprintf("week %d", w)
  bf <- sort(unique(mm$week[mm$kind == "backfilled"]))
  bf_note <- if (length(bf)) sprintf(" %s %s backfilled: the current model re-run as of that week, trained only on earlier games, with the closing lines; Sleeper's and ESPN's projections for %s were downloaded afterwards (their final pre-game versions).",
                                     tools::toTitleCase(wlab(bf)), if (length(bf) > 1) "are" else "is", if (length(bf) > 1) "those weeks" else "that week") else ""
  intro <- paste0("<p class='s'>How each source's projections did once the games were played: ours (the Tuesday projection), Vegas-only (a regression on the betting lines alone, refit each week on earlier games, same lines), ",
                  "and in ESPN standard scoring Sleeper's and ESPN's weekly projections (Sleeper's re-scored into ESPN standard from its projected stats; the last version before each kickoff). ",
                  if (any(mm$source == "ECR")) { ew <- sort(unique(mm$week[mm$source == "ECR"])); aw <- sort(unique(mm$week))
                    sprintf("<b>ECR</b> = FantasyPros' expert consensus rank, the last version before each kickoff (ESPN standard section; %s%s): a ranking only, so it has no projection correlation, RMSE or bias%s. ",
                            wlab(ew), if (min(ew) < 4) "; weeks before the site saved it itself (week 4) come from DynastyProcess's archive of the same FantasyPros rankings" else "",
                            if (length(ew) < length(aw)) ", and its averages cover fewer weeks than the others" else "") } else "",
                  "All ", units, " count, rostered or not, and every metric is computed on the teams all sources projected that week. Charts show the season to date after each week; hover a dot for its value.", bf_note, "</p>",
                  "<p class='s'><b>Rank correlation</b>: how well the order matched the actual finish (1 = perfect, 0 = random). <b>Projection correlation</b>: the same for the projected points themselves, so magnitude counts too. ",
                  "<b>Top-weighted score</b>: like rank correlation but mistakes near the top of the list cost the most (NDCG: 1 = perfect order). ",
                  if (has18) "<b>NDCG@18, linear</b> and <b>NDCG@18, S-curve</b>: the same score over the top 18 only (about how many are rostered in 12-team leagues; ranks 19+ count for nothing), with gentler weights: linear = rank 1 counts 1, each rank lower 1/22 less (rank 2 0.95, rank 12 0.50, rank 18 0.23); S-curve = nearly flat through the top 6, half weight at rank 12 (the start line), 0.12 at rank 18. On these, a random order scores about 0.69, and a ranking with rank correlation about 0.3 (typical for these positions) about 0.78. " else "",
                  "<b>RMSE</b>: typical projection error in points (lower = better). ",
                  "<b>Top-12 average</b>: actual points of each source's weekly top 12. ",
                  if (hasss) paste0("<b>Starts correct</b>: share of each source's top 12 that actually finished in the top 12; <b>sits correct</b>: share of its bottom 12 that actually finished in the bottom 12 (a random order gets about 38% on each with 32 teams). ") else "",
                  "<b>Start/sit calls, top 20</b>: the same, counting only pairs that either source ranks in its top 20 (the teams you'd actually choose between). <b>Start/sit calls</b>: every pair of ", units, " two sources ranked in opposite order is one call; points gained per call by following ours.</p>")
  sec <- vapply(names(systems), function(sy) {
    m <- mm[mm$system == sy & mm$source %in% names(TR_SLOT), ]; if (!nrow(m)) return("")
    ser <- intersect(names(TR_SLOT), unique(m$source))
    ss <- TR$startsit[TR$startsit$pos == pos & TR$startsit$system == sy, ]
    ss_cum <- if (nrow(ss)) dplyr::bind_rows(lapply(split(ss[order(ss$vs, ss$week), ], ss$vs[order(ss$vs, ss$week)]), function(g)
      tibble::tibble(week = g$week, series = g$vs, value = cumsum(g$calls * dplyr::coalesce(g$gain, 0)) / pmax(cumsum(g$calls), 1)))) else NULL
    has20 <- nrow(ss) && all(c("calls20", "gain20", "right20") %in% names(ss)) && any(ss$calls20 > 0, na.rm = TRUE)   # top-20 calls (Andrew 2026-10-22)
    ss20_cum <- if (has20) dplyr::bind_rows(lapply(split(ss[order(ss$vs, ss$week), ], ss$vs[order(ss$vs, ss$week)]), function(g)
      tibble::tibble(week = g$week, series = g$vs, value = cumsum(dplyr::coalesce(g$calls20, 0) * dplyr::coalesce(g$gain20, 0)) / pmax(cumsum(dplyr::coalesce(g$calls20, 0)), 1)))) else NULL
    charts <- paste0(
      tr_chart(tr_cum(m, "rho_rank"), "Rank correlation", "higher = better"),
      tr_chart(tr_cum(m, "rho_proj"), "Projection correlation", "higher = better"),
      tr_chart(tr_cum(m, "ndcg"), "Top-weighted score (NDCG)", "higher = better", function(v) sprintf("%.3f", v)),
      if (has18) tr_chart(tr_cum(m, "ndcg_lin18"), "NDCG@18, linear weights", "higher = better", function(v) sprintf("%.3f", v)) else "",
      if (has18) tr_chart(tr_cum(m, "ndcg_s12"), "NDCG@18, S-curve (half weight at 12)", "higher = better", function(v) sprintf("%.3f", v)) else "",
      tr_chart(tr_cum(m, "rmse"), "RMSE (points)", "lower = better"),
      tr_chart(tr_cum(m, "top12"), "Top-12 average (points)", "higher = better"),
      if (hasss) tr_chart(tr_cum(m, "start12"), "Starts correct (top 12 that finished top 12)", "higher = better", function(v) sprintf("%.0f%%", 100 * v)) else "",
      if (hasss) tr_chart(tr_cum(m, "sit12"), "Sits correct (bottom 12 that finished bottom 12)", "higher = better", function(v) sprintf("%.0f%%", 100 * v)) else "",
      if (!is.null(ss20_cum)) tr_chart(ss20_cum, "Our start/sit gain vs each, top 20 (pts per call)", "above 0 = ours better; pairs either ranks top 20", function(v) sprintf("%+.2f", v)) else "",
      if (!is.null(ss_cum)) tr_chart(ss_cum, "Our start/sit gain vs each, all teams (pts per call)", "above 0 = ours better", function(v) sprintf("%+.2f", v)) else "")
    # season-to-date summary: one row per source
    if (!has18) { m$ndcg_lin18 <- NA_real_; m$ndcg_s12 <- NA_real_ }
    if (!hasss) { m$start12 <- NA_real_; m$sit12 <- NA_real_ }
    sm <- m %>% dplyr::group_by(source) %>% dplyr::summarise(weeks = dplyr::n(), rho_rank = mean(rho_rank), rho_proj = mean(rho_proj), ndcg = mean(ndcg),
                                                             ndcg_lin18 = mean(ndcg_lin18), ndcg_s12 = mean(ndcg_s12),
                                                             rmse = sqrt(sum(n * rmse^2) / sum(n)), bias = weighted.mean(bias, n), top12 = mean(top12),
                                                             start12 = mean(start12), sit12 = mean(sit12), .groups = "drop")
    sm <- sm[order(match(sm$source, names(TR_SLOT))), ]
    # (right / gain before calls: inside summarise() a later `calls = sum(calls)` would overwrite the per-week column)
    sp <- if (nrow(ss)) ss %>% dplyr::group_by(vs) %>% dplyr::summarise(right = sum(calls * right, na.rm = TRUE) / sum(calls[!is.na(right)]),
                                                                          gain = sum(calls * gain, na.rm = TRUE) / sum(calls[!is.na(gain)]),
                                                                          right20 = if (has20) sum(calls20 * right20, na.rm = TRUE) / sum(calls20[!is.na(right20)]) else NA_real_,
                                                                          gain20 = if (has20) sum(calls20 * gain20, na.rm = TRUE) / sum(calls20[!is.na(gain20)]) else NA_real_,
                                                                          calls20 = if (has20) sum(calls20, na.rm = TRUE) else NA_real_,
                                                                          calls = sum(calls), .groups = "drop") else NULL
    j <- if (!is.null(sp)) match(sm$source, sp$vs) else rep(NA_integer_, nrow(sm))
    best <- function(x, hi = TRUE) ifelse(!is.na(x) & x == (if (hi) max(x, na.rm = TRUE) else min(x, na.rm = TRUE)), "best", "")
    tbl <- tr_table(list(
      list(h = "Source", v = sm$source), list(h = "Weeks", v = sm$weeks),
      list(h = "Rank corr.", v = .f(sm$rho_rank, 3), cls = best(sm$rho_rank)), list(h = "Projection corr.", v = .f(sm$rho_proj, 3), cls = best(sm$rho_proj)),
      list(h = "Top-weighted (NDCG)", v = .f(sm$ndcg, 3), cls = best(sm$ndcg)),
      if (has18) list(h = "NDCG@18 linear", v = .f(sm$ndcg_lin18, 3), cls = best(sm$ndcg_lin18), tip = "top 18 only; weight 1 at rank 1, falling 1/22 per rank (0.50 at 12, 0.23 at 18)"),
      if (has18) list(h = "NDCG@18 S-curve", v = .f(sm$ndcg_s12, 3), cls = best(sm$ndcg_s12), tip = "top 18 only; nearly flat through rank 6, half weight at rank 12, 0.12 at 18"),
      list(h = "RMSE", v = .f(sm$rmse), cls = best(sm$rmse, FALSE)),
      list(h = "Bias", v = .sg(sm$bias), tip = "average projection minus average actual (+ = projects too high)"),
      list(h = "Top-12 avg", v = .f(sm$top12), cls = best(sm$top12)),
      if (hasss) list(h = "Starts correct", v = .pc(sm$start12), cls = best(sm$start12), tip = "share of the source's weekly top 12 that finished in the actual top 12"),
      if (hasss) list(h = "Sits correct", v = .pc(sm$sit12), cls = best(sm$sit12), tip = "share of the source's weekly bottom 12 that finished in the actual bottom 12"),
      if (has20) list(h = "Calls, top 20", v = ifelse(is.na(j), "", format(sp$calls20[j], big.mark = ",")), tip = "start/sit calls among teams either ranking has in its top 20 (the ones you'd actually choose between)"),
      if (has20) list(h = "Ours right, top 20", v = ifelse(is.na(j), "", .pc(sp$right20[j])), tip = "share of those calls where our pick scored more"),
      if (has20) list(h = "Pts/call, top 20", v = ifelse(is.na(j), "", .sg(sp$gain20[j])), cls = ifelse(is.na(j), "", .cls(sp$gain20[j])), tip = "points gained per top-20 call by following ours"),
      list(h = "Calls vs ours", v = ifelse(is.na(j), "", format(sp$calls[j], big.mark = ",")), tip = "start/sit calls: pairs this source and ours ranked in opposite order"),
      list(h = "Ours right", v = ifelse(is.na(j), "", .pc(sp$right[j])), tip = "share of those calls where our pick scored more"),
      list(h = "Pts/call", v = ifelse(is.na(j), "", .sg(sp$gain[j])), cls = ifelse(is.na(j), "", .cls(sp$gain[j])), tip = "points gained per call by following ours")), left = 1)
    weekly <- m[order(m$week, match(m$source, names(TR_SLOT))), ]
    wtbl <- tr_table(list(list(h = "Week", v = weekly$week), list(h = "Type", v = weekly$kind), list(h = "Source", v = weekly$source),
                          list(h = "Rank corr.", v = .f(weekly$rho_rank, 3)), list(h = "Projection corr.", v = .f(weekly$rho_proj, 3)),
                          list(h = "NDCG", v = .f(weekly$ndcg, 3)),
                          if (has18) list(h = "NDCG@18 lin.", v = .f(weekly$ndcg_lin18, 3)), if (has18) list(h = "NDCG@18 S", v = .f(weekly$ndcg_s12, 3)),
                          list(h = "RMSE", v = .f(weekly$rmse)), list(h = "Bias", v = .sg(weekly$bias)),
                          list(h = "Top-12 avg", v = .f(weekly$top12)),
                          if (hasss) list(h = "Starts correct", v = .pc(weekly$start12)), if (hasss) list(h = "Sits correct", v = .pc(weekly$sit12))), left = 3)
    cal <- TR$calibration[TR$calibration$pos == pos & TR$calibration$system == sy, ]
    cal_txt <- if (nrow(cal)) sprintf("<p class='s'>Our calibration, %s: %s of actual scores landed inside our 80%% range (should be about 80%%); P(boom) averaged %s vs %s that boomed; P(bust) %s vs %s that busted.</p>",
                                      wlab(sort(cal$week)), .pc(weighted.mean(cal$cov80, cal$n)), .pc(weighted.mean(cal$p_boom, cal$n)), .pc(weighted.mean(cal$boom, cal$n)),
                                      .pc(weighted.mean(cal$p_bust, cal$n)), .pc(weighted.mean(cal$bust, cal$n))) else ""
    o <- sm[sm$source == "Ours", ]; v <- sm[sm$source != "Ours", ]
    head <- sprintf("<p class='s'><b>%s, %s:</b> rank correlation ours %s vs %s.</p>", systems[sy], wlab(sort(unique(m$week))), .f(o$rho_rank, 3),
                    paste(sprintf("%s %s", v$source, .f(v$rho_rank, 3)), collapse = " · "))
    paste0(sprintf("<h3>%s</h3>", systems[sy]), head, tr_legend(ser), "<div class='tc-grid-wrap'>", charts, "</div>", tbl, cal_txt,
           "<details><summary>Week by week</summary>", wtbl, "</details>")
  }, "")
  ## disagreements with Sleeper / ESPN (ESPN scoring)
  dz <- TR$disagree[TR$disagree$pos == pos & TR$disagree$system == ext_system, ]
  dis <- if (!nrow(dz)) "" else {
    sums <- vapply(unique(dz$source), function(s) { z <- dz[dz$source == s, ]
      a <- z[startsWith(z$category, "we start"), ]; b <- z[startsWith(z$category, "they start"), ]
      sprintf("<b>vs %s:</b> %d times we started a %s they had as a sit or not rosterable, and it scored %s on average; the %d %s they started instead (that we had as a sit or not rosterable) scored %s.",
              s, nrow(a), if (pos == "DEF") "D/ST" else "kicker", .f(mean(a$actual), 1), nrow(b), units, .f(mean(b$actual), 1)) }, "")
    dz <- dz[order(-dz$week, dz$source, dz$category, dz$our_rank), ]
    cl <- ifelse(startsWith(dz$category, "we start"), ifelse(dz$actual >= stats::median(dz$actual), "gain", ""), ifelse(dz$actual >= stats::median(dz$actual), "loss", ""))
    paste0("<h3>Where we disagreed with Sleeper / ESPN</h3><p class='s'>", systems[ext_system], " scoring. <i>Sit</i> = ranked 13–18, <i>not rosterable</i> = 19 or lower (12-team leagues roster about 18). ",
           paste(sums, collapse = "<br>"), "</p><details><summary>Every disagreement (", nrow(dz), ")</summary>",
           tr_table(list(list(h = "Week", v = dz$week), list(h = "Site", v = dz$source), list(h = unit, v = paste(dz$team, "vs", dz$opp)),
                         list(h = "What happened", v = dz$category), list(h = "Our rank", v = dz$our_rank), list(h = "Their rank", v = dz$their_rank),
                         list(h = "Our proj", v = .f(dz$ours, 1)), list(h = "Their proj", v = .f(dz$theirs, 1)),
                         list(h = "Actual", v = .f(dz$actual, 1), cls = cl), list(h = "Actual rank", v = dz$actual_rank)), left = 4), "</details>")
  }
  paste0(intro, paste(sec, collapse = ""), dis)
}
## ---- Beta tab (41b_dst_beta.R, Andrew 2026-10-28): shadow models scored week by week next to the live model ----
# B = output/track/beta_<season>.rds. Season-to-date report card per format: the 13 metrics + main score + season points;
# a Beta cell is green / red when the whole 90% luck range of its difference from Live is better / worse.
BETA_LAB <- c(M0 = "Live", `Vegas-only` = "Vegas-only", M1 = "M1", M1p = "M1p", M2 = "M2", M3 = "M3", M4 = "M4", M4n = "M4n")
BETA_COLS <- list(   # metric, header, digits ("pct" = percent), higher is better, tip
  list("rank_cor", "Rank corr.", 3, TRUE, "Spearman rank correlation with the actual finish, all teams"),
  list("proj_cor", "Projection corr.", 3, TRUE, "Pearson correlation of projected and actual points (magnitude counts)"),
  list("ndcg", "NDCG", 3, TRUE, "top-weighted ranking score, all teams (1 = perfect)"),
  list("ndcg_lin18", "NDCG@18 lin.", 3, TRUE, "top 18 only; weight 1 at rank 1, falling 1/22 per rank"),
  list("ndcg_s12", "NDCG@18 S", 3, TRUE, "top 18 only; nearly flat through rank 6, half weight at rank 12"),
  list("rmse", "RMSE", 2, FALSE, "typical projection error in points (lower = better)"),
  list("top12", "Top-12 avg", 2, TRUE, "actual points of each model's weekly top 12"),
  list("start12", "Starts correct", "pct", TRUE, "share of its top 12 that finished in the actual top 12 (random: about 38%)"),
  list("sit12", "Sits correct", "pct", TRUE, "share of its bottom 12 that finished in the actual bottom 12 (random: about 38%)"),
  list("b20_gain", "Calls vs Vegas, top 20", 2, TRUE, "points gained per start/sit call vs Vegas-only, pairs either ranks in its top 20"),
  list("calls_gain", "Calls vs Vegas, all", 2, TRUE, "points gained per start/sit call vs Vegas-only, every pair"),
  list("rank_cor_top18", "Rank corr. own top 18", 3, TRUE, "Spearman within the model's own top 18"),
  list("rank_cor_act18", "Rank corr. actual top 18", 3, TRUE, "Spearman of where it ranked the teams that actually finished top 18"))
beta_tab <- function(B) {
  if (!identical(B$version, 1L) || !length(B$formats)) return(NULL)
  fmtv <- function(x, d) if (identical(d, "pct")) .pc(x) else .f(x, d)
  fmtd <- function(x, d) if (identical(d, "pct")) ifelse(is.na(x), "—", sprintf("%+.0f pts", 100 * x)) else .sg(x, d)
  wlab <- function(w) if (length(w) > 1) sprintf("weeks %d–%d", min(w), max(w)) else sprintf("week %d", w)
  mods <- B$models
  intro <- paste0("<p class='s'><b>Beta: candidate models running in the background.</b> Not used for any projection on this site. ",
    "After each week's games, every model below is fitted on all games before that week and projects it with the closing lines (the same protocol as the back-test), ",
    "so the rows are compared under identical conditions. <b>Live</b> is the live model's recipe re-run that way; the site's own published numbers are on the Track record tab. ",
    "<b>Vegas-only</b> is a regression on the betting lines alone. Every Beta model uses every feature family (none dropped; each family's strongest variable is never shrunk away) plus the new features: ",
    "ESPN win-rate matchups (raw and opponent-adjusted, own offense and opponent offense), red zone and red zone+ efficiency, and neutral-situation pass rate and pass rate over expected.</p>",
    "<p class='s'><b>Main score</b>: % better than Vegas-only on squared error and on the boom (10+) and bust (under 3) probabilities, averaged (higher = better; the model-tuning objective). ",
    "<b>Season pts vs Live</b>: actual points of its weekly top 12 minus Live's, per 18-week season (what following it would have gained in a 12-team league, all starts summed). ",
    "Other columns as on the Track record tab (sits correct = share of its bottom 12 that finished in the actual bottom 12). ",
    "Hover a cell for its difference from Live and the 90% luck range (from resampling whole weeks): <span class='bt-k gain'>green</span> = better than Live even at the unlucky end of the range, ",
    "<span class='bt-k loss'>red</span> = worse even at the lucky end; bold = best in the column.</p>",
    "<p class='s'>", paste(sprintf("<b>%s</b>: %s", names(mods), .tr_esc(mods)), collapse = " · "), "</p>")
  sec <- vapply(B$formats, function(X) {
    sets <- intersect(names(BETA_LAB), unique(X$card$set))
    val  <- function(m, s) { r <- X$card[X$card$set == s & X$card$metric == m, ]; if (nrow(r)) r else NULL }
    pts  <- X$points[match(sets, X$points$set), ]
    hpts <- if (!is.null(X$hold_points)) X$hold_points[match(sets, X$hold_points$set), ] else NULL
    best <- function(x, hi = TRUE) { if (all(is.na(x))) return(rep("", length(x))); b <- if (hi) max(x, na.rm = TRUE) else min(x, na.rm = TRUE); ifelse(!is.na(x) & abs(x - b) < 1e-9, "best", "") }
    msd <- if (all(c("ms_lo90", "ms_hi90") %in% names(pts))) pts else NULL
    ms_cls <- if (is.null(msd)) rep("", length(sets)) else ifelse(sets == "M0" | is.na(msd$ms_lo90), "", ifelse(msd$ms_lo90 > 0, "gain", ifelse(msd$ms_hi90 < 0, "loss", "")))
    ms_tip <- if (is.null(msd)) rep("", length(sets)) else ifelse(sets == "M0", "", sprintf("vs Live %+.2f (luck range %+.2f to %+.2f)", pts$main_score - pts$main_score[sets == "M0"], msd$ms_lo90, msd$ms_hi90))
    cols <- list(
      list(h = "Model", v = unname(BETA_LAB[sets])),
      list(h = "Main score", v = .f(pts$main_score), cls = paste(best(pts$main_score), ms_cls), raw = TRUE,
           tip = "% better than Vegas-only (squared error + boom / bust probability scores)"),
      list(h = "Season pts vs Live", v = ifelse(sets == "M0", "—", .sg(pts$top12_pts_vs_ref_per_season, 1)),
           cls = vapply(sets, function(s) { r <- val("top12", s); if (is.null(r) || s == "M0" || is.na(r$lo90)) "" else if (r$lo90 > 0) "gain" else if (r$hi90 < 0) "loss" else "" }, ""),
           tip = "top-12 points vs Live per 18-week season (green / red: the top-12 average's whole luck range is better / worse)"))
    if (!is.null(msd)) cols[[2]]$v <- sprintf('<span title="%s">%s</span>', .tr_esc(ms_tip), .f(pts$main_score))
    for (cc in BETA_COLS) {
      m <- cc[[1]]; rows <- lapply(sets, function(s) val(m, s)); if (all(vapply(rows, is.null, NA))) next
      v  <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$value, 0)
      d  <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$diff_vs_ref, 0)
      lo <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$lo90, 0); hi <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$hi90, 0)
      good <- if (cc[[4]]) !is.na(lo) & lo > 0 else !is.na(hi) & hi < 0
      bad  <- if (cc[[4]]) !is.na(hi) & hi < 0 else !is.na(lo) & lo > 0
      tip <- ifelse(is.na(d), "", sprintf("vs Live %s (luck range %s to %s)", fmtd(d, cc[[3]]), fmtd(lo, cc[[3]]), fmtd(hi, cc[[3]])))
      cols[[length(cols) + 1]] <- list(h = cc[[2]], tip = cc[[5]], raw = TRUE,
        v = ifelse(nzchar(tip), sprintf('<span title="%s">%s</span>', .tr_esc(tip), fmtv(v, cc[[3]])), fmtv(v, cc[[3]])),
        cls = paste(best(v, cc[[4]]), ifelse(good, "gain", ifelse(bad, "loss", ""))))
    }
    if (!is.null(hpts)) cols[[length(cols) + 1]] <- list(h = "Back-test main score", v = .f(hpts$main_score), cls = best(hpts$main_score),
                                                          tip = "main score on the 2024 + 2025 holdout seasons (each predicted from earlier seasons): for context; fixed")
    tbl <- tr_table(cols, left = 1)
    # headline: best main score, and how many metrics each Beta model clearly beats / trails Live on
    clear <- vapply(setdiff(sets, c("M0", "Vegas-only")), function(s) {
      r <- X$card[X$card$set == s & X$card$metric %in% vapply(BETA_COLS, `[[`, "", 1), ]
      hi_b <- vapply(r$metric, function(m) BETA_COLS[[which(vapply(BETA_COLS, `[[`, "", 1) == m)]][[4]], NA)
      c(better = sum(ifelse(hi_b, r$lo90 > 0, r$hi90 < 0), na.rm = TRUE), worse = sum(ifelse(hi_b, r$hi90 < 0, r$lo90 > 0), na.rm = TRUE)) }, c(0, 0))
    bm <- setdiff(sets, c("M0", "Vegas-only")); bi <- bm[which.max(pts$main_score[match(bm, sets)])]
    head <- sprintf("<p class='s'><b>%s, %s:</b> best Beta main score %s %s (Live %s, Vegas-only 0 by definition). Metrics clearly better / worse than Live (whole luck range): %s.</p>",
                    X$label, wlab(X$weeks), BETA_LAB[bi], .f(pts$main_score[sets == bi]), .f(pts$main_score[sets == "M0"]),
                    paste(sprintf("%s %d / %d", BETA_LAB[colnames(clear)], clear["better", ], clear["worse", ]), collapse = " · "))
    if (length(X$provisional)) head <- paste0(head, sprintf("<p class='s'><i>Provisional: %s (the ESPN win rates those games should use weren't on file yet; refitted next run).</i></p>", wlab(sort(X$provisional))))
    # season to date after each week: main score, rank correlation, season points
    thru <- function(metric, d, title, hi = TRUE) {
      cm <- X$cum[X$cum$metric == metric & X$cum$set %in% sets, ]; if (!nrow(cm)) return("")
      wk <- sort(unique(cm$week))
      cl <- c(list(list(h = "Through", v = sprintf("wk %d", wk))), lapply(sets, function(s) {
        v <- vapply(wk, function(w) { x <- cm$value[cm$set == s & cm$week == w]; if (length(x)) x else NA_real_ }, 0)
        list(h = unname(BETA_LAB[s]), v = fmtv(v, d), cls_v = v) }))
      M <- sapply(cl[-1], `[[`, "cls_v"); if (is.null(dim(M))) M <- matrix(M, nrow = 1)
      for (j in seq_along(cl)[-1]) cl[[j]]$cls <- ifelse(apply(M, 1, function(r) if (all(is.na(r))) NA else if (hi) max(r, na.rm = TRUE) else min(r, na.rm = TRUE)) == M[, j - 1], "best", "")
      paste0("<h4>", title, "</h4>", tr_table(lapply(cl, function(z) { z$cls_v <- NULL; z }), left = 1)) }
    paste0(sprintf("<h3>%s</h3>", X$label), head, tbl,
           "<details><summary>Season to date after each week</summary>",
           thru("main_score", 2, "Main score"), thru("rank_cor", 3, "Rank correlation"), thru("rmse", 2, "RMSE (lower = better)", FALSE),
           thru("top12", 2, "Top-12 average"), thru("b20_gain", 2, "Start/sit calls vs Vegas-only, top 20 (pts per call)"), "</details>")
  }, "")
  paste0(intro, paste(sec, collapse = ""), sprintf("<p class='s'>Updated %s (Beta version %s).</p>", format(B$generated, "%Y-%m-%d"), .tr_esc(B$beta_version %||% "")))
}
## ---- Kicker Beta tab (51b_k_beta.R, Andrew 2026-10-29): every model of the 2026-10-28 ladder scored week by week next to the live model ----
# B = output/track/beta_k_<season>.rds. Per format: a feature-set switch (current families / + red zone / + leg strength / both);
# each set shows Live, Vegas-only and M1-M4n with FP Lift vs Vegas-only and vs ECR (points per season), the main score and the 13 metrics.
BETA_K_COLS <- list(   # metric, header, digits ("pct" = percent), higher is better, tip
  list("rank_cor", "Rank corr.", 3, TRUE, "Spearman rank correlation with the actual finish, all kickers"),
  list("proj_cor", "Projection corr.", 3, TRUE, "Pearson correlation of projected and actual points"),
  list("ndcg", "NDCG", 3, TRUE, "top-weighted ranking score, all kickers (1 = perfect)"),
  list("ndcg_lin18", "NDCG@18 lin.", 3, TRUE, "top 18 only; weight 1 at rank 1, falling 1/22 per rank"),
  list("ndcg_s12", "NDCG@18 S", 3, TRUE, "top 18 only; nearly flat through rank 6, half weight at rank 12"),
  list("rmse", "RMSE", 2, FALSE, "typical projection error in points (lower = better)"),
  list("top12", "Top-12 avg", 2, TRUE, "actual points of each model's weekly top 12"),
  list("start12", "Starts correct", "pct", TRUE, "share of its top 12 that finished in the actual top 12"),
  list("sit12", "Sits correct", "pct", TRUE, "share of its bottom 12 that finished in the actual bottom 12 (kickers who played)"),
  list("b20_gain", "Calls vs Vegas, top 20", 2, TRUE, "points gained per start/sit call vs Vegas-only, pairs either ranks in its top 20"),
  list("calls_gain", "Calls vs Vegas, all", 2, TRUE, "points gained per start/sit call vs Vegas-only, every pair"),
  list("rank_cor_top18", "Rank corr. own top 18", 3, TRUE, "Spearman within the model's own top 18"),
  list("rank_cor_act18", "Rank corr. actual top 18", 3, TRUE, "Spearman of where it ranked the kickers that actually finished top 18"))
BETA_K_JS <- '<script>function bkSet(b,s){var p=b.closest(".bk-fmt");p.querySelectorAll(".bk-t").forEach(function(d){d.style.display=d.classList.contains("bk-"+s)?"":"none"});p.querySelectorAll(".bk-sets button").forEach(function(x){x.classList.toggle("on",x===b)});if(window.stickCols)stickCols()}</script>'
BETA_K_CSS <- '<style>.bk-sets{margin:.3rem 0 .2rem}.bk-sets button{background:none;border:1px solid var(--bd,#ddd);color:inherit;padding:3px 10px;margin:0 4px 4px 0;border-radius:12px;cursor:pointer;font-size:12.5px}
.bk-sets button.on{background:var(--acc,#2b6cb0);border-color:var(--acc,#2b6cb0);color:#fff}.track td.fpl{font-weight:600}</style>'
beta_tab_k <- function(B) {
  if (!identical(B$version, 1L) || !identical(B$pos, "K") || !length(B$formats)) return(NULL)
  sw <- B$season_weeks %||% 18
  fmtv <- function(x, d) if (identical(d, "pct")) .pc(x) else .f(x, d)
  fmtd <- function(x, d) if (identical(d, "pct")) ifelse(is.na(x), "—", sprintf("%+.0f pts", 100 * x)) else .sg(x, d)
  wlab <- function(w) if (length(w) > 1) sprintf("weeks %d–%d", min(w), max(w)) else sprintf("week %d", w)
  lab <- function(id) ifelse(id == "M0", "Live", sub("\\|.*", "", id))
  sets <- B$sets
  intro <- paste0("<p class='s'><b>Beta: candidate kicker models running in the background.</b> Not used for any projection on this site. ",
    "After each week's games, every model is fitted on all games before that week and projects it with the closing lines (the same protocol as the back-test), so every row is compared under identical conditions. ",
    "<b>Live</b> is the live model's recipe re-run that way (the site's own published numbers are on the Track record tab); <b>Vegas-only</b> is a regression on the betting lines alone. ",
    "Use the buttons to switch feature sets: the current families (none dropped; each family's strongest variable is never shrunk away), + red zone (red zone and red zone+ trips per drive, TD / field-goal-attempt / empty rate per trip, points per trip, for the offense and the opposing defense, and the stall matchup), + leg strength (kickoff distance and touchback rate vs the league), or both.</p>",
    sprintf("<p class='s'><b>FP Lift</b>: fantasy points gained over a full %d-week season by following the model instead of Vegas-only (or FantasyPros ECR) in your start/sit decisions. ", sw),
    "Every choice between two kickers that either source ranks in its top 20 counts as one decision; you start whichever the model ranks higher instead of whichever the other source ranks higher, and score the actual points of each pick (0 when they agree). ",
    sprintf("The season number is the average gain per decision × %d weeks (one decision a week); <b>per call</b> is the average gain when the two disagree. ", sw),
    "ECR = the last FantasyPros weekly kicker ranking before each kickoff.</p>",
    "<p class='s'><b>Main score</b>: % better than Vegas-only on squared error and on the boom (more than 10) and bust (under 5) probabilities, averaged (the model-tuning objective). ",
    sprintf("<b>Season pts vs Live</b>: actual points of its weekly top 12 minus Live's, per %d-week season. ", sw),
    "Hover a cell for its difference and the 90% luck range (from resampling whole weeks): <span class='bt-k gain'>green</span> = better even at the unlucky end of the range (FP Lift: above 0; other columns: better than Live), ",
    "<span class='bt-k loss'>red</span> = worse even at the lucky end; bold = best in the column.</p>",
    "<p class='s'>", paste(sprintf("<b>%s</b>: %s", names(B$models), .tr_esc(B$models)), collapse = " · "), "</p>")
  sec <- vapply(B$formats, function(X) {
    if (is.null(X$points)) return("")
    tbl_for <- function(st) {
      ids <- c("M0", "Vegas-only", paste0(c("M1", "M2", "M3", "M4", "M4n"), "|", st)); ids <- ids[ids %in% X$points$set]
      pts <- X$points[match(ids, X$points$set), ]; hp <- if (!is.null(X$hold_points)) X$hold_points[match(ids, X$hold_points$set), ] else NULL
      val <- function(m, s) { r <- X$card[X$card$set == s & X$card$metric == m, ]; if (nrow(r)) r else NULL }
      best <- function(x, hi = TRUE, skip = rep(FALSE, length(x))) { y <- ifelse(skip, NA, x); if (all(is.na(y))) return(rep("", length(x)))
        b <- if (hi) max(y, na.rm = TRUE) else min(y, na.rm = TRUE); ifelse(!is.na(y) & abs(y - b) < 1e-9, "best", "") }
      lr <- function(lo, hi) ifelse(is.na(lo), "", ifelse(lo > 0, "gain", ifelse(hi < 0, "loss", "")))
      fp_cell <- function(v, lo, hi, call, dis, vs) ifelse(is.na(v), "—", sprintf('<span title="%s">%s</span>',
        .tr_esc(sprintf("%+.1f pts per season vs %s (luck range %+.1f to %+.1f); %+.2f pts per call; they disagree on %.0f%% of decisions", v, vs, lo, hi, call, 100 * dis)), .sg(v, 1)))
      isv <- ids == "Vegas-only"
      ms_tip <- ifelse(ids == "M0" | is.na(pts$ms_lo90), "", sprintf("vs Live %+.2f (luck range %+.2f to %+.2f)", pts$main_score - pts$main_score[ids == "M0"], pts$ms_lo90, pts$ms_hi90))
      ms_cls <- ifelse(ids == "M0" | is.na(pts$ms_lo90), "", ifelse(pts$ms_lo90 > 0, "gain", ifelse(pts$ms_hi90 < 0, "loss", "")))
      cols <- list(
        list(h = "Model", v = lab(ids)),
        list(h = "FP Lift vs Vegas (pts / season)", raw = TRUE, tip = "fantasy points gained per season by following this model instead of Vegas-only in your start/sit decisions",
             v = ifelse(isv, "—", fp_cell(pts$fp_vegas_season, pts$fp_vegas_lo, pts$fp_vegas_hi, pts$fp_vegas_call, pts$fp_vegas_disagree, "Vegas-only")),
             cls = paste("fpl", ifelse(isv, "", paste(best(pts$fp_vegas_season, skip = isv), lr(pts$fp_vegas_lo, pts$fp_vegas_hi))))),
        list(h = "per call", v = ifelse(isv, "—", .sg(pts$fp_vegas_call, 2)), tip = "average points gained when the model and Vegas-only disagree"),
        list(h = "FP Lift vs ECR (pts / season)", raw = TRUE, tip = "fantasy points gained per season by following this model instead of FantasyPros ECR",
             v = fp_cell(pts$fp_ecr_season, pts$fp_ecr_lo, pts$fp_ecr_hi, pts$fp_ecr_call, pts$fp_ecr_disagree, "ECR"),
             cls = paste("fpl", best(pts$fp_ecr_season), lr(pts$fp_ecr_lo, pts$fp_ecr_hi))),
        list(h = "per call", v = .sg(pts$fp_ecr_call, 2), tip = "average points gained when the model and ECR disagree"),
        list(h = "Main score", raw = TRUE, v = ifelse(nzchar(ms_tip), sprintf('<span title="%s">%s</span>', .tr_esc(ms_tip), .f(pts$main_score)), .f(pts$main_score)),
             cls = paste(best(pts$main_score), ms_cls), tip = "% better than Vegas-only (squared error + boom / bust probability scores)"),
        list(h = "Season pts vs Live", v = ifelse(ids == "M0", "—", .sg(pts$top12_pts_vs_ref_per_season, 1)),
             cls = vapply(ids, function(s) { r <- val("top12", s); if (is.null(r) || s == "M0" || is.na(r$lo90)) "" else if (r$lo90 > 0) "gain" else if (r$hi90 < 0) "loss" else "" }, ""),
             tip = sprintf("top-12 points vs Live per %d-week season", sw)))
      for (cc in BETA_K_COLS) {
        m <- cc[[1]]; rows <- lapply(ids, function(s) val(m, s)); if (all(vapply(rows, is.null, NA))) next
        v  <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$value, 0); d <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$diff_vs_ref, 0)
        lo <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$lo90, 0); hi <- vapply(rows, function(r) if (is.null(r)) NA_real_ else r$hi90, 0)
        good <- if (cc[[4]]) !is.na(lo) & lo > 0 else !is.na(hi) & hi < 0; bad <- if (cc[[4]]) !is.na(hi) & hi < 0 else !is.na(lo) & lo > 0
        tip <- ifelse(is.na(d), "", sprintf("vs Live %s (luck range %s to %s)", fmtd(d, cc[[3]]), fmtd(lo, cc[[3]]), fmtd(hi, cc[[3]])))
        cols[[length(cols) + 1]] <- list(h = cc[[2]], tip = cc[[5]], raw = TRUE,
          v = ifelse(nzchar(tip), sprintf('<span title="%s">%s</span>', .tr_esc(tip), fmtv(v, cc[[3]])), fmtv(v, cc[[3]])),
          cls = paste(best(v, cc[[4]]), ifelse(good, "gain", ifelse(bad, "loss", "")))) }
      if (!is.null(hp)) {
        cols[[length(cols) + 1]] <- list(h = "Back-test main score", v = .f(hp$main_score), cls = best(hp$main_score), tip = "main score on the 2024 + 2025 holdout seasons (each predicted from earlier seasons): for context; fixed")
        cols[[length(cols) + 1]] <- list(h = "Back-test FP Lift vs Vegas", v = ifelse(isv, "—", .sg(hp$fp_vegas_season, 1)), cls = best(hp$fp_vegas_season, skip = isv),
                                         tip = "FP Lift vs Vegas-only per season on the 2024 + 2025 holdouts")
        cols[[length(cols) + 1]] <- list(h = "Back-test FP Lift vs ECR", v = .sg(hp$fp_ecr_season, 1), cls = best(hp$fp_ecr_season), tip = "FP Lift vs ECR per season on the 2024 + 2025 holdouts") }
      thru <- function(metric, d, title, hi = TRUE) {
        cm <- X$cum[X$cum$metric == metric & X$cum$set %in% ids, ]; if (!nrow(cm)) return("")
        wk <- sort(unique(cm$week))
        cl <- c(list(list(h = "Through", v = sprintf("wk %d", wk))), lapply(ids, function(s) {
          v <- vapply(wk, function(w) { x <- cm$value[cm$set == s & cm$week == w]; if (length(x)) x else NA_real_ }, 0)
          list(h = lab(s), v = fmtv(v, d), cls_v = v) }))
        M <- sapply(cl[-1], `[[`, "cls_v"); if (is.null(dim(M))) M <- matrix(M, nrow = 1)
        for (j in seq_along(cl)[-1]) cl[[j]]$cls <- ifelse(apply(M, 1, function(r) if (all(is.na(r))) NA else if (hi) max(r, na.rm = TRUE) else min(r, na.rm = TRUE)) == M[, j - 1], "best", "")
        paste0("<h4>", title, "</h4>", tr_table(lapply(cl, function(z) { z$cls_v <- NULL; z }), left = 1)) }
      paste0(tr_table(cols, left = 1), "<details><summary>Season to date after each week</summary>",
             thru("fp_vegas_season", 1, "FP Lift vs Vegas-only (pts per season)"), thru("main_score", 2, "Main score"), thru("rank_cor", 3, "Rank correlation"),
             thru("rmse", 2, "RMSE (lower = better)", FALSE), thru("top12", 2, "Top-12 average"), "</details>")
    }
    nb <- X$points[!X$points$set %in% c("M0", "Vegas-only"), ]
    bv <- nb[which.max(nb$fp_vegas_season), ]; be <- nb[which.max(nb$fp_ecr_season), ]; l0 <- X$points[X$points$set == "M0", ]
    head <- sprintf("<p class='s'><b>%s, %s.</b> FP Lift per season: Live %s vs Vegas-only, %s vs ECR. Best Beta: %s (%s) %s vs Vegas-only; %s (%s) %s vs ECR.</p>",
                    X$label, wlab(X$weeks), .sg(l0$fp_vegas_season, 1), .sg(l0$fp_ecr_season, 1),
                    lab(bv$set), sets[[sub(".*\\|", "", bv$set)]], .sg(bv$fp_vegas_season, 1), lab(be$set), sets[[sub(".*\\|", "", be$set)]], .sg(be$fp_ecr_season, 1))
    btn <- paste0('<div class="bk-sets">', paste0(sprintf('<button%s onclick="bkSet(this,\'%s\')">%s</button>', ifelse(names(sets) == "base", ' class="on"', ""), names(sets), .tr_esc(sets)), collapse = ""), "</div>")
    divs <- paste0(vapply(names(sets), function(st) sprintf('<div class="bk-t bk-%s"%s>%s</div>', st, if (st == "base") "" else ' style="display:none"', tbl_for(st)), ""), collapse = "")
    paste0('<div class="bk-fmt">', sprintf("<h3>%s</h3>", X$label), head, btn, divs, "</div>")
  }, "")
  paste0(BETA_K_CSS, BETA_K_JS, intro, paste(sec, collapse = ""),
         sprintf("<p class='s'>Updated %s (Beta version %s).</p>", format(B$generated, "%Y-%m-%d"), .tr_esc(B$beta_version %||% "")))
}
TRACK_CSS <- '
.track td.ltxt{text-align:left}.track td.gain{background:var(--t2,#e0f3e6)}.track td.loss{background:var(--t5,#fbe3e3)}.track td.best{font-weight:700}
.tc-grid-wrap{display:grid;grid-template-columns:repeat(auto-fill,minmax(300px,1fr));gap:10px 18px;margin:.4rem 0 1rem}
.tcell{margin:0}.tcell figcaption{font-size:12.5px;margin-bottom:2px}.tcell figcaption span{color:var(--muted,var(--mut,#666))}
.tc-legend{display:flex;flex-wrap:wrap;gap:14px;font-size:12.5px;margin:.3rem 0}
.tc-key i{display:inline-block;width:14px;height:3px;border-radius:2px;vertical-align:middle;margin-right:5px}
:root{--tc1:#2a78d6;--tc2:#eb6834;--tc3:#1baf7a;--tc4:#eda100;--tc5:#8a5cd1}
@media (prefers-color-scheme: dark){:root{--tc1:#3987e5;--tc2:#d95926;--tc3:#199e70;--tc4:#c98500;--tc5:#a07ce6}}
.tc-s1{stroke:var(--tc1);fill:var(--tc1);background:var(--tc1)}.tc-s2{stroke:var(--tc2);fill:var(--tc2);background:var(--tc2)}
.tc-s3{stroke:var(--tc3);fill:var(--tc3);background:var(--tc3)}.tc-s4{stroke:var(--tc4);fill:var(--tc4);background:var(--tc4)}
.tc-s5{stroke:var(--tc5);fill:var(--tc5);background:var(--tc5)}
.tc-line{fill:none;stroke-width:2;stroke-linejoin:round}.tc-dot{stroke:var(--bg,#fff);stroke-width:2}
.tc-grid{stroke:var(--line,var(--bd,#ddd));stroke-width:1}.tc-zero{stroke:var(--muted,var(--mut,#888))}.tc-ax{font-size:10.5px;fill:var(--muted,var(--mut,#666))}
.tc-lab{font-size:11px;fill:var(--fg,#222)}
.bt-k{padding:0 4px;border-radius:3px}.bt-k.gain{background:var(--t2,#e0f3e6)}.bt-k.loss{background:var(--t5,#fbe3e3)}
.panel h4{font-size:13px;margin:.8rem 0 .2rem}'
SITE_CSS <- paste0(SITE_CSS, TRACK_CSS)

## ---- Site navigation: one headline tab bar on every page (D/ST · Kickers · ROS · Players · DFS) ----
# active = "dst" | "k" | "ros" | "players" | "dfs"; the "past weeks" link goes to that page's own archive
# DFS = DraftKings main slate (96_dfs_refresh.R, Andrew 2026-10-03)
site_nav <- function(active, base = Sys.getenv("SITE_BASE", "/dst-site/")) {
  items <- c(dst = "D/ST", k = "Kickers", ros = "ROS", players = "Players", dfs = "DFS")       # ROS = rest of season (49_ros_page.R)
  href  <- c(dst = base, k = paste0(base, "k/"), ros = paste0(base, "ros/"), players = paste0(base, "players/"), dfs = paste0(base, "dfs/"))
  arch  <- c(dst = paste0(base, "archive/"), k = paste0(base, "k/archive/"), ros = NA, players = paste0(base, "players/archive/"), dfs = paste0(base, "dfs/archive/"))
  paste0('<nav class="topnav" aria-label="Pages">',
         paste0(sprintf('<a class="navtab%s" href="%s"%s>%s</a>', ifelse(names(items) == active, " on", ""), href,
                        ifelse(names(items) == active, ' aria-current="page"', ""), items), collapse = ""),
         site_sched_html(),
         if (!is.na(arch[[active]])) sprintf('<a class="navarch" href="%s">past weeks</a>', arch[[active]]) else "", '</nav>')
}
# ---- Update schedule in the nav bar (Andrew 2026-10-07): "Next update ~…" plus the week's run times, Eastern ----
# Shown on hover (desktop) or tap (phones) — Andrew 2026-10-07. Read from the D/ST refresh workflow's cron lines (46 rewrites them weekly from ET_SCHEDULE); every page refreshes in
# those runs (Players a few minutes later, DFS right after Players). The browser converts the UTC crons to Eastern time.
SITE_SCHED_DEFAULT <- c("0 14 * * 2-6", "0 22 * * 2-3", "0 22 * * 5-6", "30 22 * * 4", "0 12 * * 0", "45 15 * * 0",
                        "35 16 * * 0", "5 19 * * 0", "15 23 * * 0", "0 23 * * 1")   # EDT copy of 46's schedule (fallback only)
site_sched_crons <- function() {
  pd <- Sys.getenv("FF_PROJ_DIR", getwd())                                 # the D/ST page is built in <repo>/work: look one level up too
  yml <- c(outer(unique(c(pd, dirname(pd), Sys.getenv("GITHUB_WORKSPACE"), getwd(), path.expand(Sys.getenv("DST_SITE_DIR", "~/ML/dst-site")))),
                 c(".github/workflows/site_refresh.yml", ".github/workflows/dst_refresh.yml"), file.path))   # site_refresh = the one workflow since 2026-10-07
  yml <- yml[file.exists(yml)]
  L <- if (length(yml)) grep('^\\s*#?\\s*- cron:', readLines(yml[1], warn = FALSE), value = TRUE) else character()   # "#- cron:" = run by cron-job.org (2026-12-02)
  cr <- if (length(L)) sub('^\\s*#?\\s*- cron:\\s*"([^"]+)".*$', "\\1", L) else SITE_SCHED_DEFAULT
  ## site_publish fires each run early to absorb GitHub's queue (Andrew 2026-11-07): show the intended time, "[shown <cron>]", when present
  sh <- grepl("\\[shown [^]]+\\]", L); if (length(L)) cr[sh] <- sub("^.*\\[shown ([^]]+)\\].*$", "\\1", L[sh])
  why <- if (length(L)) ifelse(grepl("E[DS]?T:\\s*", L), trimws(sub("\\s*\\[shown [^]]+\\]", "", sub("^.*E[DS]?T:\\s*", "", L))), "") else rep("", length(cr))
  dows <- function(x) unlist(lapply(strsplit(x, ",")[[1]], function(p) if (grepl("-", p)) { r <- as.integer(strsplit(p, "-")[[1]]); r[1]:r[2] } else as.integer(p)))
  out <- lapply(seq_along(cr), function(k) { f <- strsplit(trimws(cr[k]), "\\s+")[[1]]
    if (length(f) != 5 || !grepl("^\\d+$", f[1]) || !grepl("^\\d+$", f[2])) return(NULL)
    list(m = as.integer(f[1]), h = as.integer(f[2]), d = if (f[5] == "*") 0:6 else dows(f[5]) %% 7, w = trimws(why[k])) })
  Filter(Negate(is.null), out)
}
site_sched_html <- function() {
  cr <- tryCatch(site_sched_crons(), error = function(e) NULL); if (!length(cr)) return("")
  paste0('<div class="navsched" id="navsched" tabindex="0"><span class="schedbtn">&#x1F552; <span id="navnext">Update schedule</span></span><div class="schedpop">',
    '<b>Update schedule</b> <span class="schedtz">(Eastern, approximate)</span><table id="schedtab"></table>',
    '<p>All pages (D/ST, Kickers, ROS, Players, DFS) refresh together in each run: new lines, props, weather and starters. ',
    'Runs are started early to allow for GitHub&rsquo;s queue, so pages are usually updated around these times. The weekly models refit on Tuesdays. Games lock at kickoff.</p></div></div>',
    '<script>(function(){const C=', jsonlite::toJSON(cr, auto_unbox = TRUE), ';',
    'const tz="America/New_York",now=new Date(),occ=[];for(let o=-1;o<9;o++){const d=new Date(Date.UTC(now.getUTCFullYear(),now.getUTCMonth(),now.getUTCDate()+o));',
    'C.forEach(c=>{if([].concat(c.d).includes(d.getUTCDay()))occ.push({t:new Date(Date.UTC(d.getUTCFullYear(),d.getUTCMonth(),d.getUTCDate(),c.h,c.m)),w:c.w});});}',
    'occ.sort((a,b)=>a.t-b.t);const fd=new Intl.DateTimeFormat("en-US",{timeZone:tz,weekday:"short"}),ft=new Intl.DateTimeFormat("en-US",{timeZone:tz,hour:"numeric",minute:"2-digit"});',
    'const tm=t=>ft.format(t).replace(":00","").replace(" AM"," am").replace(" PM"," pm"),nx=occ.find(x=>x.t>now);',
    'if(nx)document.getElementById("navnext").textContent="Next update ~"+fd.format(nx.t)+" "+tm(nx.t)+" ET";',
    'const wk=occ.filter(x=>x.t>now&&x.t-now<7*864e5),by={},ord=["Tue","Wed","Thu","Fri","Sat","Sun","Mon"];',
    'wk.forEach(x=>{const k=fd.format(x.t);(by[k]=by[k]||[]).push(x);});',
    'const esc=s=>String(s).replace(/&/g,"&amp;").replace(/</g,"&lt;").replace(/"/g,"&quot;");',
    'document.getElementById("schedtab").innerHTML=ord.filter(k=>by[k]).map(k=>"<tr><th>"+k+"</th><td>"+by[k].map(x=>"<span title=\\""+esc(x.w)+"\\">"+tm(x.t)+"</span>").join(" · ")+"</td></tr>").join("");',
    'const ns=document.getElementById("navsched");ns.addEventListener("click",e=>{if(!e.target.closest(".schedpop"))ns.classList.toggle("open");});',   # tap (phones)
    'ns.addEventListener("keydown",e=>{if(e.key==="Enter"||e.key===" "){e.preventDefault();ns.classList.toggle("open");}if(e.key==="Escape")ns.classList.remove("open");});',
    'document.addEventListener("click",e=>{if(!e.target.closest("#navsched"))ns.classList.remove("open");});})();</script>')
}
NAV_CSS <- '
.topnav{display:flex;flex-wrap:wrap;align-items:flex-end;gap:6px;border-bottom:3px solid var(--acc,var(--accent,#2b6cb0));margin:0 0 16px;padding-top:4px}
.topnav a.navtab{font-size:1.2rem;font-weight:700;letter-spacing:.01em;padding:10px 26px;border:2px solid var(--bd,var(--line,#ccc));border-bottom:none;
  border-radius:10px 10px 0 0;text-decoration:none;color:var(--fg,#222);background:var(--th,var(--head,#f3f3f5));margin-bottom:-3px}
.topnav a.navtab:hover{filter:brightness(.95)}
.topnav a.navtab.on{background:var(--acc,var(--accent,#2b6cb0));border-color:var(--acc,var(--accent,#2b6cb0));color:#fff}
.topnav a.navarch{margin-left:auto;font-size:13px;padding:0 4px 8px;color:var(--acc,var(--accent,#2b6cb0))}
.topnav .navsched{margin-left:auto;position:relative;font-size:13px;padding:0 4px 8px}
.topnav .navsched+a.navarch{margin-left:10px}
.navsched .schedbtn{cursor:default;color:var(--acc,var(--accent,#2b6cb0));font-weight:400}.navsched:focus{outline:none}
.navsched .schedpop{display:none}@media (hover:hover){.navsched:hover .schedpop{display:block}}.navsched.open .schedpop{display:block}
.navsched .schedpop{position:absolute;right:0;top:100%;z-index:60;width:min(340px,92vw);background:var(--bg,#fff);color:var(--fg,#222);
  border:1px solid var(--bd,var(--line,#ccc));border-radius:8px;padding:10px 12px;box-shadow:0 6px 22px rgba(0,0,0,.22);font-size:13px;line-height:1.4}
.navsched .schedtz{color:var(--mut,var(--muted,#666));font-weight:400}.navsched table{border-collapse:collapse;margin:.4rem 0;font-size:13px;display:table}
.navsched th,.navsched td{border:0;padding:2px 8px 2px 0;text-align:left;white-space:normal;background:none;position:static}.navsched th{font-weight:600;color:var(--fg,#222)}
.navsched p{margin:.3rem 0 0;color:var(--mut,var(--muted,#666));font-size:12px}
@media (max-width:560px){.topnav{gap:4px}.topnav a.navtab{font-size:.98rem;padding:8px 11px}.topnav a.navarch{font-size:12px;padding:0 0 7px}}
@media (max-width:420px){.topnav{gap:3px}.topnav a.navtab{font-size:.9rem;padding:7px 8px}}'
SITE_CSS <- paste0(SITE_CSS, NAV_CSS)


## ---- Page key (Andrew 2026-10-07): every page's colour / symbol codes from one place, one row per set ----
## site_key(list(KEY_TIERS, key_amber("top 18"), ...)) -> a collapsible "Key" block (open on desktop, closed on phones).
## Each element: c(label, items html). Pages pick the rows they use.
ksw <- function(var) sprintf('<span class="ksw" style="background:var(--%s)"></span>', var)
kit <- function(...) sprintf('<span class="k">%s</span>', paste0(...))
key_row <- function(label, ...) c(label, paste0(...))
KEY_TIERS <- key_row("Tiers", kit(ksw("t1"), "tier 1"), kit(ksw("t2"), "tier 2"), kit(ksw("t5"), ksw("t6"), "bottom two tiers"),
  kit('<span class="kln"></span>', "clear drop"), kit('<span class="kln d"></span>', "softer break"),
  kit("hover or tap a name for what drives the projection"))
key_amber <- function(within = "the top 18", what = "it", pct = c(AMBER_PCT, AMBER_STRONG), min = c(AMBER_MIN, AMBER_MIN_STRONG)) {
  p <- round(100 * pct); one <- min[1] == min[2]
  key_row("Other rankings",
    kit(ksw("fl1"), "that source ranks ", what, " ", p[1], "–", p[2], "% higher or lower than we do", if (!one) paste0(", at least ", min[1], " spots")),
    kit(ksw("fl2"), p[2], "%+ apart", if (!one) paste0(", at least ", min[2], " spots")),
    kit("(gap ÷ the better rank", if (one) paste0("; at least ", min[1], " spots"), "; one of the two ranks inside ", within, ")")) }
key_flags <- function(vs = "our rank") key_row("Vs ECR",
  kit("\U0001F525 love: ", vs, " at least 50% higher"), kit("\U0001F44D like: 25–50% higher"),
  kit("\U0001F914 dislike: 25–50% lower"), kit("☠️ fade: at least 50% lower"), kit("(gap ÷ the better rank; at least 3 spots)"))
KEY_WEATHER <- key_row("Weather", kit(ksw("wx1"), "wind or gusts over 15 mph, or likely moderate rain"), kit(ksw("wx2"), "over 25 mph, or likely heavy rain"))
KEY_RANGE <- key_row("Range bar", kit('<span class="krb"><span class="r80"></span><span class="r50"></span><span class="ci"></span><span class="pt"></span></span>'),
  kit("light = 80% of outcomes"), kit("dark = 50%"), kit("tick = projection"), kit("orange = the ± (how sure the projection is)"))
key_status <- function(...) key_row("Status", kit("\U0001F512 game started: frozen at the last pre-kickoff line"), ...)
site_key <- function(rows, cls = "") {
  rows <- Filter(Negate(is.null), rows)
  paste0('<details class="sitekey legend', if (nzchar(cls)) paste0(" ", cls) else "", '" open><summary>Key</summary>',
         paste0(vapply(rows, function(r) sprintf('<div class="kr"><span class="kl">%s</span><span class="ki">%s</span></div>', r[1], r[2]), ""), collapse = ""),
         '</details><script>(function(){if(window.innerWidth<640)document.querySelectorAll("details.sitekey").forEach(d=>d.open=false);})();</script>')
}
KEY_CSS <- '
details.sitekey{margin:.5rem 0 .8rem;font-size:13px;color:var(--mut,var(--muted,#666));max-width:1200px}
details.sitekey>summary{cursor:pointer;font-weight:600;color:var(--fg,#222);font-size:13px;margin-bottom:.2rem}
.sitekey .kr{display:flex;gap:10px;align-items:baseline;padding:3px 0;border-top:1px solid var(--bd,var(--line,#e3e3e3))}
.sitekey .kr:first-of-type{border-top:0}.sitekey .kl{flex:0 0 120px;font-weight:600;color:var(--fg,#222)}.sitekey .ki{flex:1;line-height:1.7}
.sitekey .k{display:inline-block;margin-right:16px;white-space:nowrap}
.ksw{display:inline-block;width:14px;height:14px;border-radius:3px;vertical-align:-2px;border:1px solid rgba(127,127,127,.35);margin-right:4px}
.kln{display:inline-block;width:22px;border-top:2px solid var(--fg,#222);vertical-align:3px;margin-right:4px}.kln.d{border-top-style:dashed}
.krb{position:relative;display:inline-block;width:70px;height:12px;vertical-align:-1px}.krb span{position:absolute;top:0;height:12px}
.krb .r80{left:0;width:70px;background:var(--rng80,#c9dcf5);border-radius:3px}.krb .r50{left:18px;width:30px;background:var(--rng50,#6f9ee0);border-radius:3px}
.krb .ci{left:31px;width:8px;top:3px;height:6px;background:#dd6b20;border-radius:2px}.krb .pt{left:34px;width:2px;top:-2px;height:16px;background:var(--fg,#222)}
@media (max-width:640px){.sitekey .kr{display:block}.sitekey .kl{display:block;margin-bottom:1px}.sitekey .k{white-space:normal}}'
SITE_CSS <- paste0(SITE_CSS, KEY_CSS)

## ---- Fill DK reserved entries in the browser (Andrew 2026-11-08: "I'm only going to reserve entries from now on") ----
## DK's Lineups > Edit Entries > Download gives a DKEntries.csv with the reserved entries (Entry ID, contest, fee, then the
## roster columns) and DK's player list; its Upload CSV only takes that layout. dk_fill_box() puts a small form on a lineup
## page: the visitor picks that file (read locally, never sent anywhere), picks the contest, and gets the same file back with
## our lineups in the roster cells (ids checked against DK's player list in the file; name + roster position if an id
## differs, e.g. another draft group). Classic tabs pass their own lineups; the Showdown page passes every game and the
## game whose players are in the file is used. DKFILL_JS goes in the page's <head>.
DKFILL_JS <- r"---(/* DK reserved-entries filler (Andrew 2026-11-08: "I'm only going to reserve entries from now on").
   In the browser: the DKEntries.csv that DK's Lineups > Edit Entries > Download gives you is read locally (never uploaded
   anywhere), our lineups are written into the CPT / FLEX (showdown) or QB..DST (classic) cells of the chosen contest's
   entries, and a filled file is offered for DK's Upload CSV on the same page. Player ids are checked against DK's own player
   list in that file; a player whose id isn't there is matched by name + roster position (another draft group). */
function dkCsvParse(t){t=t.replace(/^﻿/,"");const R=[];let row=[],f="",q=false;
  for(let i=0;i<t.length;i++){const c=t[i];
    if(q){if(c=='"'){if(t[i+1]=='"'){f+='"';i++}else q=false}else f+=c}
    else if(c=='"')q=true;else if(c==','){row.push(f);f=""}else if(c=='\n'||c=='\r'){if(c=='\r'&&t[i+1]=='\n')i++;row.push(f);R.push(row);row=[];f=""}else f+=c}
  if(f.length||row.length){row.push(f);R.push(row)}return R}
function dkCsvCell(x){x=String(x==null?"":x);return /[",\n]/.test(x)?'"'+x.replace(/"/g,'""')+'"':x}
function dkNorm(s){return String(s||"").toLowerCase().normalize("NFD").replace(/[̀-ͯ]/g,"").replace(/\b(jr|sr|ii|iii|iv|v)\b\.?/g,"").replace(/[^a-z0-9]/g,"")}
/* read a DKEntries file: entries, roster headers, player list */
function dkRead(text){const R=dkCsvParse(text);if(!R.length)return{err:"The file is empty."};
  const H=R[0].map(s=>s.trim());if(H[0]!=="Entry ID")return{err:"This isn't DK's entries file: its first column should be “Entry ID”. Download it from DK → Lineups → Edit Entries."};
  const pos=[];for(let j=4;j<H.length&&H[j];j++)pos.push(H[j]);
  const E=R.slice(1).filter(r=>/^\d+$/.test((r[0]||"").trim())).map(r=>({id:r[0].trim(),cname:r[1],cid:r[2],fee:r[3],cur:r.slice(4,4+pos.length)}));
  let P=[],hr=-1,hc=-1;for(let i=0;i<R.length&&hr<0;i++){const k=R[i].indexOf("Name + ID");if(k>0){hr=i;hc=k-1}}
  if(hr>=0)for(let i=hr+1;i<R.length;i++){const r=R[i];const id=(r[hc+3]||"").trim();if(!/^\d+$/.test(id))continue;
    P.push({id:id,name:r[hc+2],rp:(r[hc+4]||"").split("/").map(s=>s.trim()),sal:+r[hc+5]||0,team:(r[hc+7]||"").trim()})}
  return{pos:pos,E:E,P:P}}
/* contests in the file */
function dkContests(F){const m=new Map();F.E.forEach(e=>{const k=e.cid;if(!m.has(k))m.set(k,{cid:e.cid,cname:e.cname,fee:e.fee,n:0,blank:0});const c=m.get(k);c.n++;if(e.cur.every(x=>!String(x).trim()))c.blank++});return[...m.values()]}
/* map one lineup onto the file's ids; slots = the file's roster headers */
function dkMap(lu,F){const byId=new Map(F.P.map(p=>[p.id,p]));const out=[],miss=[];let sal=0;
  for(let k=0;k<F.pos.length;k++){const want=F.pos[k],pl=lu[k];if(!pl){miss.push("(empty slot)");continue}
    let p=byId.get(String(pl.id));
    if(p&&p.rp.indexOf(want)<0)p=null;                                   /* e.g. a FLEX id in the captain slot */
    if(!p){const n=dkNorm(pl.name);const c=F.P.filter(q=>dkNorm(q.name)===n&&q.rp.indexOf(want)>=0&&(!pl.team||!q.team||q.team===pl.team||F.P.filter(z=>dkNorm(z.name)===n).length===1));p=c.length?c[0]:null}
    if(!p){miss.push(pl.name+" ("+want+")");continue}out.push(p.id);sal+=p.sal}
  return{ids:out,miss:miss,sal:sal}}
/* the filled file for one contest; sets = [{label, lineups:[[{id,name,team}...]]}] */
function dkFill(text,sets,opt){opt=opt||{};const F=dkRead(text);if(F.err)return{err:F.err};
  if(!F.E.length)return{err:"No entries in this file. Reserve entries first, then download the file again."};
  const C=dkContests(F);const cid=opt.cid||C.slice().sort((a,b)=>b.n-a.n)[0].cid;const con=C.find(c=>c.cid===cid);
  const fit=sets.filter(s=>s.lineups.length&&s.lineups[0].length===F.pos.length);
  if(!fit.length)return{err:"This file is for a contest with "+F.pos.length+" roster spots ("+F.pos.join(", ")+"); these lineups have "+(sets[0]&&sets[0].lineups[0]?sets[0].lineups[0].length:0)+". Use the "+(F.pos.length===6?"Showdown":"classic lineup")+" tab for this file.",C:C};
  /* the set (game) whose players are in this file */
  const ids=new Set(F.P.map(p=>p.id)),names=new Set(F.P.map(p=>dkNorm(p.name)));
  const score=s=>{let a=0,b=0;s.lineups.forEach(l=>l.forEach(p=>{b++;if(ids.has(String(p.id))||names.has(dkNorm(p.name)))a++}));return b?a/b:0};
  const S=opt.set!=null?fit[opt.set]:fit.slice().sort((x,y)=>score(y)-score(x))[0];
  if(score(S)<0.5)return{err:"These lineups' players aren't in this file (wrong game or slate?).",C:C};
  const E=F.E.filter(e=>e.cid===cid);const rows=[],bad=[];let li=0;
  for(const e of E){let m=null;while(li<S.lineups.length){m=dkMap(S.lineups[li],F);li++;if(!m.miss.length&&(!m.sal||m.sal<=50000))break;bad.push("lineup "+li+": "+(m.miss.length?"not in this file: "+m.miss.join(", "):"salary $"+m.sal));m=null}
    if(!m)break;rows.push([e.id,e.cname,e.cid,e.fee].concat(m.ids))}
  const head=["Entry ID","Contest Name","Contest ID","Entry Fee"].concat(F.pos);
  const csv=[head].concat(rows).map(r=>r.map(dkCsvCell).join(",")).join("\r\n")+"\r\n";
  return{csv:csv,filled:rows.length,entries:E.length,lineups:S.lineups.length,label:S.label,contest:con,C:C,bad:bad}}
/* the box on the page */
function dkFillInit(box){const sets=JSON.parse(box.querySelector("script[type='application/json']").textContent);
  const inp=box.querySelector("input[type=file]"),sel=box.querySelector("select"),btn=box.querySelector("button"),msg=box.querySelector(".dkmsg");let text=null;
  const show=(h,cls)=>{msg.className="dkmsg "+(cls||"");msg.innerHTML=h};
  inp.addEventListener("change",()=>{const f=inp.files[0];if(!f)return;const rd=new FileReader();rd.onload=()=>{text=rd.result;const F=dkRead(text);
    if(F.err){show(F.err,"bad");sel.innerHTML="";btn.disabled=true;return}
    const C=dkContests(F);sel.innerHTML=C.map(c=>`<option value="${c.cid}">${c.cname.replace(/</g,"&lt;")} · ${c.n} entr${c.n===1?"y":"ies"}${c.blank?" ("+c.blank+" empty)":""}</option>`).join("");
    sel.value=C.slice().sort((a,b)=>b.n-a.n)[0].cid;sel.disabled=false;btn.disabled=false;show(`Read ${F.E.length} entr${F.E.length===1?"y":"ies"} in ${C.length} contest${C.length===1?"":"s"}. Pick the contest and press the button.`)};rd.readAsText(f)});
  btn.addEventListener("click",()=>{if(!text)return;const r=dkFill(text,sets,{cid:sel.value});if(r.err){show(r.err,"bad");return}
    const blob=new Blob([r.csv],{type:"text/csv"});const a=document.createElement("a");a.href=URL.createObjectURL(blob);
    a.download="DKEntries_filled_"+(r.label||"lineups").replace(/[^A-Za-z0-9]+/g,"_")+".csv";document.body.appendChild(a);a.click();a.remove();
    show(`<b>Filled ${r.filled} of ${r.entries} entries</b> in ${r.contest.cname.replace(/</g,"&lt;")} with ${r.label} (${r.lineups} lineups available). `+
      (r.filled<r.entries?`${r.entries-r.filled} entr${r.entries-r.filled===1?"y":"ies"} left as they were (more entries than lineups). `:"")+
      (r.bad.length?`<br>Skipped: ${r.bad.slice(0,5).join("; ")}${r.bad.length>5?" …":""}. `:"")+
      "Now upload the downloaded file on DK's Edit Entries page (Upload CSV).",r.bad.length?"warn":"ok")})}
if(typeof window!=="undefined")window.addEventListener("load",()=>document.querySelectorAll(".dkfill").forEach(dkFillInit));
if(typeof module!=="undefined")module.exports={dkCsvParse,dkRead,dkContests,dkMap,dkFill};
)---"
DKFILL_CSS <- ".dkfill{border:1px solid var(--bd,#ddd);border-radius:8px;padding:10px 12px;margin:.8rem 0;max-width:900px;font-size:13px}
.dkfill ol{margin:.3rem 0 .5rem 1.1rem;padding:0}.dkfill .row{display:flex;flex-wrap:wrap;gap:8px;align-items:center}.dkfill select{max-width:100%;font-size:13px}
.dkfill button{background:var(--acc,#2b6cb0);color:#fff;border:0;border-radius:6px;padding:6px 12px;font-size:13px;cursor:pointer}.dkfill button:disabled{opacity:.45;cursor:default}
.dkmsg{margin-top:.5rem}.dkmsg.ok{color:#2f855a}.dkmsg.warn{color:#b7791f}.dkmsg.bad{color:#c53030}@media (prefers-color-scheme:dark){.dkmsg.ok{color:#68d391}.dkmsg.warn{color:#f6c35b}.dkmsg.bad{color:#fc8181}}"
## sets: list of list(label =, lineups = list of lineups, each a list of list(id =, name =, team =) in the contest's roster order)
dk_fill_box <- function(sets, what = "these lineups") {
  js <- gsub("</", "<\\/", as.character(jsonlite::toJSON(sets, auto_unbox = TRUE)), fixed = TRUE)
  paste0('<div class="dkfill"><b>Fill your reserved DraftKings entries with ', what, '</b><ol>',
    '<li>Reserve your entries on DraftKings.</li>',
    '<li>DK &rarr; Lineups &rarr; <b>Edit Entries</b> &rarr; pick NFL, the style and the start time &rarr; <b>Download</b>.</li>',
    '<li>Choose that file here, pick the contest, press <b>Fill and download</b> (the file stays on your device).</li>',
    '<li>Back on Edit Entries &rarr; <b>Upload CSV</b> &rarr; the downloaded <i>DKEntries_filled_&hellip;csv</i>.</li></ol>',
    '<div class="row"><input type="file" accept=".csv,text/csv"><select disabled></select><button type="button" disabled>Fill and download</button></div>',
    '<div class="dkmsg"></div><script type="application/json">', js, '</script></div>')
}
## a lineup table (lineup, slot order as the DK roster, dk_id, name, team) -> the lineups list dk_fill_box() wants
dk_fill_lineups <- function(L) lapply(unname(split(L, L$lineup)[as.character(sort(unique(L$lineup)))]), \(x) lapply(seq_len(nrow(x)), \(i) list(id = as.character(x$dk_id[i]), name = x$name[i], team = x$team[i])))
