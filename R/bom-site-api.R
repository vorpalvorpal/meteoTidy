# BOM's keyless website API (api.bom.gov.au/apikey/v1), the `site_api` rung of
# the BOM forecast ladder. BOM's old web API (api.weather.bom.gov.au/v1) began
# answering HTTP 403 to everyone on 2026-12-09; BOM's own website uses this
# API instead. Rather than a second set of parsers, the pure functions here map
# its payloads onto the OLD web API's JSON body, so bom_parse_webapi_daily(),
# bom_parse_webapi_daily_aux() and bom_parse_webapi_hourly() produce the archive
# rows unchanged. All times in the payloads are UTC ISO strings ending `Z`.
#
# The site opts in with `resolved: bom: site_api: {x, y, precis_aac, fire_aac}`
# (`x`/`y`: BOM's forecast grid cell; `precis_aac`: the precis area whose text
# is used; `fire_aac`: the fire weather district).

.bom_site_api_base <- function() {
  "https://api.bom.gov.au/apikey/v1"
}

# The site's `site_api` config as a list, NULL when the site has none.
.bom_site_api_config <- function(site) {
  cfg <- site_resolved(site, c("bom", "site_api"))
  if (is.list(cfg) && length(cfg) > 0) cfg else NULL
}

# ---- small value helpers ------------------------------------------------

# A numeric payload value rounded to `digits`; NA when absent (NULL/null).
.sa_round <- function(x, digits = 1) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) {
    return(NA_real_)
  }
  round(as.numeric(x[[1]]), digits)
}

# A string payload value; NA when absent.
.sa_chr <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) NA_character_ else as.character(x[[1]])
}

# Walk nested lists by name; NULL as soon as a level is missing.
.sa_pluck <- function(x, ...) {
  Reduce(function(acc, k) if (is.list(acc)) acc[[k]] else NULL, c(...), x)
}

# ---- daily ------------------------------------------------------------------

# `atm$surf_air$weather$icon_code` -> the old API's icon descriptor. Codes
# outside the table are NA: never a guess.
.bom_site_api_icon <- function(code) {
  icons <- c(
    "1" = "sunny", "2" = "clear", "3" = "mostly_sunny", "4" = "cloudy",
    "6" = "hazy", "8" = "light_rain", "9" = "windy", "10" = "fog",
    "11" = "shower", "12" = "rain", "13" = "dusty", "14" = "frost",
    "15" = "snow", "16" = "storm", "17" = "light_shower",
    "18" = "heavy_shower", "19" = "tropical_cyclone"
  )
  code <- .sa_round(code, 0)
  if (is.na(code)) {
    return(NA_character_)
  }
  unname(icons[as.character(code)])
}

# UV index -> the old API's category.
.bom_site_api_uv_category <- function(index) {
  if (is.na(index)) {
    return(NA_character_)
  }
  dplyr::case_when(
    index < 3 ~ "low",
    index < 6 ~ "moderate",
    index < 8 ~ "high",
    index < 11 ~ "veryhigh",
    .default = "extreme"
  )
}

# The index in "Sun protection 8:30am to 5:00pm, UV Index predicted to reach
# 12 [Extreme]"; NA when there is no advice.
.bom_site_api_uv_from_advice <- function(text) {
  text <- .sa_chr(text)
  if (is.na(text) || !grepl("reach\\s+[0-9]+", text)) {
    return(NA_real_)
  }
  as.numeric(sub(".*reach\\s+([0-9]+).*", "\\1", text))
}

# One daily item (+ its texts day, or NULL) in the old API's daily shape.
.bom_site_api_daily_item <- function(d, text_day) {
  air <- .sa_pluck(d, "atm", "surf_air")
  precip <- .sa_pluck(air, "precip")
  advice <- .sa_pluck(text_day, "atm", "surf_air", "radiation", "advice_summary")
  uv_text <- .sa_chr(advice$locality_text)
  if (is.na(uv_text)) {
    uv_text <- .sa_chr(advice$public_district_text)
  }
  uv_index <- .bom_site_api_uv_from_advice(uv_text)
  if (is.na(uv_index)) {
    uv_index <- .sa_round(.sa_pluck(air, "radiation", "uv_clear_sky_max_code"), 0)
  }
  fire <- .sa_chr(.sa_pluck(text_day, "terr", "surf_land", "fire_danger", "rating",
                            "fire_district_code"))
  list(
    date = d$date_utc,
    temp_max = .sa_round(air$temp_max_cel),
    temp_min = .sa_round(air$temp_min_cel),
    rain = list(
      chance = .sa_round(precip$any_probability_percent, 0),
      precipitation_amount_25_percent_chance = .sa_round(precip$exceeding_25percentchance_total_mm),
      precipitation_amount_50_percent_chance = .sa_round(precip$exceeding_50percentchance_total_mm),
      precipitation_amount_75_percent_chance = .sa_round(precip$exceeding_75percentchance_total_mm),
      chance_of_no_rain_category = NA_character_
    ),
    uv = list(max_index = uv_index, category = .bom_site_api_uv_category(uv_index)),
    short_text = .sa_chr(.sa_pluck(text_day, "atm", "surf_air", "weather", "precis_text")),
    extended_text = .sa_chr(.sa_pluck(text_day, "atm", "surf_air", "weather", "locality_text")),
    fire_danger = fire,
    fire_danger_category = list(text = fire),
    icon_descriptor = .bom_site_api_icon(.sa_pluck(air, "weather", "icon_code"))
  )
}

#' Map site-API daily + texts payloads onto the old web API's daily body
#'
#' @param daily Parsed `forecasts/daily/{x}/{y}` JSON.
#' @param texts Parsed `forecasts/texts` JSON, or `NULL` (text fields are then
#'   NA and the UV comes from the clear-sky maximum).
#' @param label String for `metadata$forecast_region`.
#' @return `list(metadata, data)` in the shape `bom_parse_webapi_daily()` reads.
#' @keywords internal
#' @noRd
bom_site_api_daily_body <- function(daily, texts, label) {
  text_days <- .sa_pluck(texts, "fcst", "daily") %||% list()
  text_dates <- vapply(text_days, \(t) .sa_chr(t$date_utc), character(1))
  data <- lapply(.sa_pluck(daily, "fcst", "daily") %||% list(), function(d) {
    text_day <- text_days[match(d$date_utc, text_dates)][[1]]
    .bom_site_api_daily_item(d, text_day)
  })
  list(
    metadata = list(issue_time = daily$meta$issue_time_utc, forecast_region = label),
    data = data
  )
}

# ---- hourly -----------------------------------------------------------------

# 16-point compass name for a bearing in degrees; NA when absent.
.bom_site_api_compass <- function(deg) {
  deg <- .sa_round(deg, 10)
  if (is.na(deg)) {
    return(NA_character_)
  }
  points <- c("N", "NNE", "NE", "ENE", "E", "ESE", "SE", "SSE",
              "S", "SSW", "SW", "WSW", "W", "WNW", "NW", "NNW")
  points[round(deg / 22.5) %% 16 + 1]
}

# m/s -> km/h, 1 decimal; NA when absent.
.bom_site_api_kmh <- function(mps) {
  mps <- .sa_round(mps, 10)
  if (is.na(mps)) NA_real_ else round(mps * 3.6, 1)
}

# The 3-hourly buckets of every fcst entry, flattened.
.bom_site_api_buckets <- function(three_hourly) {
  unlist(lapply(.sa_pluck(three_hourly, "fcst") %||% list(), \(f) f$`3hourly` %||% list()),
         recursive = FALSE)
}

# The bucket with start_time_utc <= time < end_time_utc (ISO `Z` strings sort
# as times), or NULL.
.bom_site_api_bucket_for <- function(buckets, time) {
  Find(\(b) b$start_time_utc <= time && time < b$end_time_utc, buckets)
}

# An hour's rain from its bucket: the bucket's 10/25/50 % amounts are spread
# evenly over its three hours, so they sum to the bucket total.
.bom_site_api_hour_rain <- function(bucket) {
  precip <- .sa_pluck(bucket, "atm", "surf_air", "precip")
  third <- function(x) {
    x <- .sa_round(x, 10)
    if (is.na(x)) NA_real_ else round(x / 3, 2)
  }
  list(
    chance = .sa_round(precip$precip_any_probability_percent, 0),
    precipitation_amount_10_percent_chance = third(precip$exceeding_10percentchance_total_mm),
    precipitation_amount_25_percent_chance = third(precip$exceeding_25percentchance_total_mm),
    precipitation_amount_50_percent_chance = third(precip$exceeding_50percentchance_total_mm)
  )
}

.bom_site_api_hour_item <- function(h, buckets) {
  air <- .sa_pluck(h, "atm", "surf_air")
  wind <- air$wind
  list(
    time = h$time_utc,
    temp = .sa_round(air$temp_cel),
    temp_feels_like = .sa_round(air$temp_apparent_cel),
    dew_point = .sa_round(air$temp_dew_pt_cel),
    relative_humidity = .sa_round(air$hum_relative_percent),
    uv = .sa_round(.sa_pluck(air, "radiation", "uv_clear_sky_code")),
    wind = list(
      speed_kilometre = .bom_site_api_kmh(wind$speed_10m_avg_mps),
      gust_speed_kilometre = .bom_site_api_kmh(wind$gust_speed_10m_max_mps),
      direction = .bom_site_api_compass(wind$dirn_10m_deg_t)
    ),
    rain = .bom_site_api_hour_rain(.bom_site_api_bucket_for(buckets, h$time_utc))
  )
}

#' Map site-API 1-hourly + 3-hourly payloads onto the old web API's hourly body
#'
#' @param hourly Parsed `forecasts/1hourly/{x}/{y}` JSON.
#' @param three_hourly Parsed `forecasts/3hourly/{x}/{y}` JSON; supplies rain.
#' @return `list(metadata, data)` in the shape `bom_parse_webapi_hourly()` reads.
#' @keywords internal
#' @noRd
bom_site_api_hourly_body <- function(hourly, three_hourly) {
  buckets <- .bom_site_api_buckets(three_hourly)
  hours <- unlist(lapply(.sa_pluck(hourly, "fcst") %||% list(), \(f) f$`1hourly` %||% list()),
                  recursive = FALSE)
  hours <- hours[order(vapply(hours, \(h) h$time_utc, character(1)))]
  list(
    metadata = list(issue_time = hourly$meta$issue_time_utc),
    data = lapply(hours, .bom_site_api_hour_item, buckets = buckets)
  )
}

# ---- rungs --------------------------------------------------------------------

.bom_site_api_unconfigured <- function() {
  abort_meteo(
    c("No BOM website API grid is configured for this site.",
      "i" = "Set {.code resolved: bom: site_api:} with {.field x}, {.field y}, {.field precis_aac} and {.field fire_aac} in the site YAML."),
    class = "bom_rung_unconfigured"
  )
}

.bom_site_api_get <- function(path, query = list()) {
  .http_get(
    sprintf("%s/%s", .bom_site_api_base(), path),
    headers = .bom_webapi_headers(),
    query = c(query, list(timezone = "Australia/Sydney"))
  )
}

# Texts are optional: NULL when they cannot be fetched.
.bom_site_api_texts <- function(cfg) {
  aacs <- unlist(cfg[c("precis_aac", "fire_aac")], use.names = FALSE)
  tryCatch(
    .bom_site_api_get("forecasts/texts", stats::setNames(as.list(aacs), rep("aac", length(aacs)))),
    meteoTidy_error = function(cnd) NULL
  )
}

# The site-API daily rung.
.bom_site_api_daily_rung <- function() {
  list(
    id = "site_api",
    kind = "http",
    applies_to = c("precis_daily"),
    fetch_fn = function(request, now = NULL) {
      cfg <- request$site_api
      if (is.null(cfg)) {
        .bom_site_api_unconfigured()
      }
      daily <- .bom_site_api_get(sprintf("forecasts/daily/%s/%s", cfg$x, cfg$y))
      label <- sprintf("BOM website API grid %s/%s; text %s", cfg$x, cfg$y, cfg$precis_aac)
      body <- bom_site_api_daily_body(daily, .bom_site_api_texts(cfg), label)
      list(
        forecast = bom_parse_webapi_daily(body, request$site_id, request$source),
        aux = bom_parse_webapi_daily_aux(body, request$site_id, request$source, geohash = NA)
      )
    }
  )
}

# The site-API hourly rung.
.bom_site_api_hourly_rung <- function() {
  list(
    id = "site_api",
    kind = "http",
    applies_to = c("forecast_hourly"),
    fetch_fn = function(request, now = NULL) {
      cfg <- request$site_api
      if (is.null(cfg)) {
        .bom_site_api_unconfigured()
      }
      hourly <- .bom_site_api_get(sprintf("forecasts/1hourly/%s/%s", cfg$x, cfg$y))
      three <- .bom_site_api_get(sprintf("forecasts/3hourly/%s/%s", cfg$x, cfg$y))
      body <- bom_site_api_hourly_body(hourly, three)
      list(forecast = bom_parse_webapi_hourly(body, request$site_id, request$source))
    }
  )
}
