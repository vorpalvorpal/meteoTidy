# The `site_api` rung: BOM's keyless website API (api.bom.gov.au/apikey/v1)
# mapped onto the old web API's JSON body so the existing parsers produce the
# archive rows. Real payloads fetched 2026-12-09 live in
# _fixtures/bom/site_api/; every hard-coded expectation below was read off
# those files by hand (python3) and the spec's rounding / mapping rules.
# No test touches the network: `.http_get()` / `.ftp_get()` are mocked (and
# METEOTIDY_NO_NET = "1" is set in setup.R).

# ---- helpers -------------------------------------------------------------

sa_read <- function(name) {
  jsonlite::read_json(
    testthat::test_path("_fixtures/bom/site_api", name),
    simplifyVector = FALSE
  )
}

# TRUE when a body field is absent (NULL, zero-length or NA).
sa_absent <- function(x) is.null(x) || length(x) == 0 || is.na(x[[1]])

sa_cfg <- function() {
  list(x = 648, y = 225, precis_aac = "NSW_PT114", fire_aac = "NSW_FW004")
}

# The site-API texts for Penrith (blax) and Katoomba fixtures.
sa_blax_body <- function(texts = sa_read("blax_texts_penrith.json")) {
  bom_site_api_daily_body(sa_read("blax_daily.json"), texts, "test label")
}
sa_hourly_body <- function(three_hourly = sa_read("blax_3hourly.json")) {
  bom_site_api_hourly_body(sa_read("blax_1hourly.json"), three_hourly)
}

# Flatten url + query (a named list or character vector, `aac` may repeat) to
# one list(url =, params =) so tests do not depend on whether the
# implementation puts the query in the URL string or in `query =`.
sa_split_request <- function(url, query) {
  parts <- strsplit(url, "?", fixed = TRUE)[[1]]
  in_url <- if (length(parts) > 1) strsplit(parts[2], "&", fixed = TRUE)[[1]] else character(0)
  in_url <- utils::URLdecode(in_url)
  from_query <- if (length(query)) {
    paste0(names(query), "=", vapply(query, as.character, character(1)))
  } else {
    character(0)
  }
  all <- c(in_url, from_query)
  list(
    url = parts[[1]],
    names = sub("=.*$", "", all),
    values = sub("^[^=]*=", "", all)
  )
}
sa_param <- function(req, name) req$values[req$names == name]

# Mock .http_get() / .ftp_get(). `texts_fails`: the texts endpoint answers
# with a client error. `old_api`: status to fail api.weather.bom.gov.au with
# (NULL = no route, which fails the test if the old API is called).
# Every call is recorded in `rec$calls` (list of list(url, params, headers)).
sa_mock_net <- function(rec, texts_fails = FALSE, old_api = NULL,
                        texts_fixture = "blax_texts_penrith.json",
                        env = parent.frame()) {
  rec$calls <- list()
  fake_http <- function(url, headers = list(), query = list(), ...) {
    req <- sa_split_request(url, query)
    rec$calls <- c(rec$calls, list(list(url = req$url, names = req$names,
                                        values = req$values, headers = headers)))
    if (grepl("api\\.weather\\.bom\\.gov\\.au", url)) {
      if (is.null(old_api)) stop("old BOM web API must not be called: ", url)
      abort_meteo(sprintf("HTTP %d (mock)", old_api), class = "http_client_error")
    }
    if (grepl("api\\.bom\\.gov\\.au/apikey/v1/forecasts/daily/648/225$", req$url)) {
      return(sa_read("blax_daily.json"))
    }
    if (grepl("api\\.bom\\.gov\\.au/apikey/v1/forecasts/1hourly/648/225$", req$url)) {
      return(sa_read("blax_1hourly.json"))
    }
    if (grepl("api\\.bom\\.gov\\.au/apikey/v1/forecasts/3hourly/648/225$", req$url)) {
      return(sa_read("blax_3hourly.json"))
    }
    if (grepl("api\\.bom\\.gov\\.au/apikey/v1/forecasts/texts$", req$url)) {
      if (texts_fails) abort_meteo("HTTP 500 (mock)", class = "http_client_error")
      return(sa_read(texts_fixture))
    }
    stop("sa_mock_net(): unexpected URL ", url)
  }
  fake_ftp <- function(url, ...) {
    rec$calls <- c(rec$calls, list(list(url = url, names = character(0),
                                        values = character(0), headers = list())))
    paste(readLines(testthat::test_path("_fixtures/bom/precis-IDN11060-trimmed.xml"),
                    warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  testthat::local_mocked_bindings(.http_get = fake_http, .ftp_get = fake_ftp, .env = env)
  invisible(rec)
}

sa_urls <- function(rec) vapply(rec$calls, function(cl) cl$url, character(1))

sa_request <- function(site_api = sa_cfg(), product = "precis_daily") {
  list(product = product, variables = NULL, window = NULL,
       site_id = "blax", source = "bom_forecast",
       aac = NA_character_, geohash = NA, site_api = site_api)
}

sa_site <- function(env = parent.frame()) {
  site_set_resolved(make_test_site(site_id = "blax", env = env),
                    c("bom", "site_api"), sa_cfg())
}

# ---- daily body ------------------------------------------------------------

describe("bom_site_api_daily_body(): blax fixtures with Penrith texts", {
  memo <- rlang::env()
  get_body <- function() memo$b %||% (memo$b <- sa_blax_body())
  day <- function(i) get_body()$data[[i]]

  it("takes issue time and label for the metadata", {
    body <- get_body()
    # blax_daily.json meta.issue_time_utc
    expect_equal(body$metadata$issue_time, "2026-12-09T06:00:14Z")
    expect_equal(body$metadata$forecast_region, "test label")
  })

  it("has one entry per daily item (8) with date_utc unchanged", {
    body <- get_body()
    expect_length(body$data, 8)
    expect_equal(day(1)$date, "2026-12-08T13:00:00Z")
    expect_equal(day(2)$date, "2026-12-09T13:00:00Z")
    expect_equal(day(8)$date, "2026-12-15T13:00:00Z")
  })

  it("rounds temperatures to 1 decimal and leaves today's minimum absent", {
    # day 1: temp_max_cel 33.600002, no temp_min_cel
    expect_equal(day(1)$temp_max, 33.6)
    expect_true(sa_absent(day(1)$temp_min))
    # day 2: 32.2 / 13.900001
    expect_equal(day(2)$temp_max, 32.2)
    expect_equal(day(2)$temp_min, 13.9)
    # day 5: 41.600002 / 19.7 ; day 8: 25.7 / 18.800001
    expect_equal(day(5)$temp_max, 41.6)
    expect_equal(day(8)$temp_min, 18.8)
  })

  it("maps rain chance and the 25/50/75 % amounts", {
    # day 2: any_probability_percent 6, all amounts 0
    expect_equal(day(2)$rain$chance, 6)
    expect_equal(day(2)$rain$precipitation_amount_25_percent_chance, 0)
    expect_equal(day(2)$rain$precipitation_amount_50_percent_chance, 0)
    expect_equal(day(2)$rain$precipitation_amount_75_percent_chance, 0)
    # day 6: 58 %, exceeding_25/50/75 = 4.9 / 0.5 / 0.0
    expect_equal(day(6)$rain$chance, 58)
    expect_equal(day(6)$rain$precipitation_amount_25_percent_chance, 4.9)
    expect_equal(day(6)$rain$precipitation_amount_50_percent_chance, 0.5)
    expect_equal(day(6)$rain$precipitation_amount_75_percent_chance, 0)
    # day 7: 68 %, 9.5 / 2.0 / 0.0 ; day 8: 65 %, 5.5 / 1.1 / 0.0
    expect_equal(day(7)$rain$precipitation_amount_25_percent_chance, 9.5)
    expect_equal(day(7)$rain$precipitation_amount_50_percent_chance, 2)
    expect_equal(day(8)$rain$precipitation_amount_50_percent_chance, 1.1)
    expect_true(sa_absent(day(2)$rain$chance_of_no_rain_category))
  })

  it("takes UV from the clear-sky maximum (rounded) when there is no advice", {
    # day 2: uv_clear_sky_max_code 11.77987 -> 12 -> extreme (no advice in texts)
    expect_equal(day(2)$uv$max_index, 12)
    expect_equal(day(2)$uv$category, "extreme")
    # day 1: 11.92666 -> 12
    expect_equal(day(1)$uv$max_index, 12)
  })

  it("leaves UV NULL/NA when neither advice nor clear-sky maximum exists", {
    # day 5 (2026-12-12): no uv_clear_sky_max_code, no advice
    expect_true(sa_absent(day(5)$uv$max_index))
    expect_true(sa_absent(day(5)$uv$category))
  })

  it("maps icon codes to descriptors", {
    # icon_code: day1 2, day2 1, day3 3, day4 4, day6 16, day7 11
    expect_equal(day(1)$icon_descriptor, "clear")
    expect_equal(day(2)$icon_descriptor, "sunny")
    expect_equal(day(3)$icon_descriptor, "mostly_sunny")
    expect_equal(day(4)$icon_descriptor, "cloudy")
    expect_equal(day(6)$icon_descriptor, "storm")
    expect_equal(day(7)$icon_descriptor, "shower")
  })

  it("takes fire danger from the texts' fire_district_code", {
    # day 2 High, day 3 Moderate, day 6 null
    expect_equal(day(2)$fire_danger, "High")
    expect_equal(day(2)$fire_danger_category$text, "High")
    expect_equal(day(3)$fire_danger, "Moderate")
    expect_equal(day(3)$fire_danger_category$text, "Moderate")
    expect_true(sa_absent(day(6)$fire_danger))
    expect_true(sa_absent(day(1)$fire_danger))
  })

  it("takes short and extended text from the texts day with the same date", {
    expect_equal(day(1)$short_text, "Clear.")
    expect_equal(day(2)$short_text, "Sunny.")
    expect_equal(
      day(2)$extended_text,
      "Sunny. Light winds becoming southeasterly 15 to 20 km/h in the late afternoon then becoming light in the evening."
    )
    expect_equal(day(7)$short_text, "Shower or two.")
    expect_equal(
      day(7)$extended_text,
      "Partly cloudy. High chance of showers. The chance of a thunderstorm. Light winds becoming southeasterly 15 to 20 km/h later."
    )
  })
})

describe("bom_site_api_daily_body(): Katoomba, UV advice wins over clear sky", {
  kat_body <- function() {
    bom_site_api_daily_body(sa_read("kat_daily.json"), sa_read("kat_texts.json"), "kat")
  }

  it("reads the UV index from 'predicted to reach N [Category]'", {
    body <- kat_body()
    # kat day 2 (2026-12-09): locality_text "... UV Index predicted to reach 12
    # [Extreme]"; clear sky would be round(12.53779) = 13
    expect_equal(body$data[[2]]$uv$max_index, 12)
    expect_equal(body$data[[2]]$uv$category, "extreme")
    # no advice on day 3: round(12.33921) = 12; day 1: round(12.42563) = 12
    expect_equal(body$data[[3]]$uv$max_index, 12)
    expect_equal(body$data[[1]]$uv$max_index, 12)
  })

  it("maps Katoomba numbers", {
    body <- kat_body()
    # kat_daily day 8 (2026-12-15): 20.5 / 12.6, 70 %, 7.2 / 1.8 / 0.0, icon 11
    expect_equal(body$data[[8]]$temp_max, 20.5)
    expect_equal(body$data[[8]]$temp_min, 12.6)
    expect_equal(body$data[[8]]$rain$chance, 70)
    expect_equal(body$data[[8]]$rain$precipitation_amount_25_percent_chance, 7.2)
    expect_equal(body$data[[8]]$icon_descriptor, "shower")
    # day 7 (2026-12-14): exceeding_25/50/75 = 13.8 / 4.1 / 0.3, icon 16
    expect_equal(body$data[[7]]$rain$precipitation_amount_25_percent_chance, 13.8)
    expect_equal(body$data[[7]]$rain$precipitation_amount_75_percent_chance, 0.3)
    expect_equal(body$data[[7]]$icon_descriptor, "storm")
  })
})

describe("bom_site_api_daily_body(): edge cases", {
  it("with texts = NULL keeps the numbers and leaves text fields NA/NULL", {
    body <- sa_blax_body(texts = NULL)
    expect_length(body$data, 8)
    expect_equal(body$data[[2]]$temp_max, 32.2)
    expect_equal(body$data[[6]]$rain$precipitation_amount_25_percent_chance, 4.9)
    expect_equal(body$data[[2]]$uv$max_index, 12)
    expect_equal(body$data[[2]]$icon_descriptor, "sunny")
    for (i in 1:8) {
      expect_true(sa_absent(body$data[[i]]$short_text))
      expect_true(sa_absent(body$data[[i]]$extended_text))
      expect_true(sa_absent(body$data[[i]]$fire_danger))
    }
  })

  it("maps an unknown or missing icon code to NA, never a guess", {
    daily <- sa_read("blax_daily.json")
    codes <- list(5, 7, 0, 20, NULL, 1, 19, 14)
    daily$fcst$daily <- purrr::map2(daily$fcst$daily, codes, function(d, code) {
      d$atm$surf_air$weather <- if (is.null(code)) list() else list(icon_code = code)
      d
    })
    body <- bom_site_api_daily_body(daily, NULL, "x")
    icons <- purrr::map(body$data, "icon_descriptor")
    expect_true(sa_absent(icons[[1]]))   # 5 is not in the table
    expect_true(sa_absent(icons[[2]]))   # 7
    expect_true(sa_absent(icons[[3]]))   # 0
    expect_true(sa_absent(icons[[4]]))   # 20
    expect_true(sa_absent(icons[[5]]))   # none
    expect_equal(icons[[6]], "sunny")
    expect_equal(icons[[7]], "tropical_cyclone")
    expect_equal(icons[[8]], "frost")
  })

  it("maps every listed icon code", {
    daily <- sa_read("blax_daily.json")
    codes <- c(1, 2, 3, 4, 6, 8, 9, 10)
    want <- c("sunny", "clear", "mostly_sunny", "cloudy", "hazy", "light_rain", "windy", "fog")
    daily$fcst$daily <- purrr::map2(daily$fcst$daily, codes, function(d, code) {
      d$atm$surf_air$weather <- list(icon_code = code)
      d
    })
    got <- purrr::map_chr(bom_site_api_daily_body(daily, NULL, "x")$data, "icon_descriptor")
    expect_equal(got, want)

    codes2 <- c(11, 12, 13, 15, 16, 17, 18, 19)
    want2 <- c("shower", "rain", "dusty", "snow", "storm", "light_shower",
               "heavy_shower", "tropical_cyclone")
    daily$fcst$daily <- purrr::map2(daily$fcst$daily, codes2, function(d, code) {
      d$atm$surf_air$weather <- list(icon_code = code)
      d
    })
    got2 <- purrr::map_chr(bom_site_api_daily_body(daily, NULL, "x")$data, "icon_descriptor")
    expect_equal(got2, want2)
  })

  it("categorises UV: <3 low, 3-5 moderate, 6-7 high, 8-10 veryhigh, >=11 extreme", {
    daily <- sa_read("blax_daily.json")
    uv <- c(2.4, 3, 5.4, 5.6, 7.4, 7.6, 10.4, 10.6)
    want_idx <- c(2, 3, 5, 6, 7, 8, 10, 11)
    want_cat <- c("low", "moderate", "moderate", "high", "high", "veryhigh", "veryhigh", "extreme")
    daily$fcst$daily <- purrr::map2(daily$fcst$daily, uv, function(d, v) {
      d$atm$surf_air$radiation <- list(uv_clear_sky_max_code = v)
      d
    })
    body <- bom_site_api_daily_body(daily, NULL, "x")
    expect_equal(purrr::map_dbl(body$data, \(d) d$uv$max_index), want_idx)
    expect_equal(purrr::map_chr(body$data, \(d) d$uv$category), want_cat)
  })

  it("prefers locality_text over public_district_text for the UV advice", {
    daily <- sa_read("blax_daily.json")
    texts <- sa_read("blax_texts_penrith.json")
    adv <- function(d, loc, dist) {
      d$atm$surf_air$radiation$advice_summary <- list(locality_text = loc, public_district_text = dist)
      d
    }
    # texts day 2 (2026-12-09): both present -> locality (9) wins
    texts$fcst$daily[[2]] <- adv(
      texts$fcst$daily[[2]],
      "Sun protection 8:30am to 5:00pm, UV Index predicted to reach 9 [Very High]",
      "Sun protection 9:00am to 3:00pm, UV Index predicted to reach 4 [Moderate]"
    )
    # texts day 3 (2026-12-10): locality absent -> district (4) used
    texts$fcst$daily[[3]] <- adv(
      texts$fcst$daily[[3]], NULL,
      "Sun protection 9:00am to 3:00pm, UV Index predicted to reach 4 [Moderate]"
    )
    body <- bom_site_api_daily_body(daily, texts, "x")
    expect_equal(body$data[[2]]$uv$max_index, 9)
    expect_equal(body$data[[2]]$uv$category, "veryhigh")
    expect_equal(body$data[[3]]$uv$max_index, 4)
    expect_equal(body$data[[3]]$uv$category, "moderate")
  })
})

# ---- hourly body -------------------------------------------------------------

describe("bom_site_api_hourly_body(): blax fixtures", {
  memo <- rlang::env()
  get_body <- function() memo$b %||% (memo$b <- sa_hourly_body())
  h <- function(i) get_body()$data[[i + 1]] # 0-based hour index, as in the fixture order

  it("has 168 hours in time order with the 1hourly issue time", {
    body <- get_body()
    expect_equal(body$metadata$issue_time, "2026-12-09T05:50:02Z")
    expect_length(body$data, 168)
    times <- purrr::map_chr(body$data, "time")
    expect_equal(times[[1]], "2026-12-09T06:00:00Z")
    expect_equal(times[[168]], "2026-12-16T05:00:00Z")
    expect_equal(times, sort(times))
    expect_false(anyDuplicated(times) > 0)
  })

  it("maps temperatures, humidity and clear-sky UV (1 decimal)", {
    # hour 0 (2026-12-09T06Z): temp_cel 33.100002, apparent 26.7, dew -3.3, rh 9.5, uv 2.70077
    expect_equal(h(0)$temp, 33.1)
    expect_equal(h(0)$temp_feels_like, 26.7)
    expect_equal(h(0)$dew_point, -3.3)
    expect_equal(h(0)$relative_humidity, 9.5)
    expect_equal(h(0)$uv, 2.7)
    # hour 1 (07Z): 31.0 / 24.9 / -1.9 / 11.9 / uv 0.987825
    expect_equal(h(1)$temp, 31)
    expect_equal(h(1)$temp_feels_like, 24.9)
    expect_equal(h(1)$dew_point, -1.9)
    expect_equal(h(1)$relative_humidity, 11.9)
    expect_equal(h(1)$uv, 1)
    # hour 2 (08Z): 28.7 / 23.0 / -0.3 / 15.2 / uv 0.198435
    expect_equal(h(2)$dew_point, -0.3)
    expect_equal(h(2)$uv, 0.2)
    # hour 30 (2026-12-10T12Z): 19.0 / 18.9 / 14.1 / 73.3 / uv 0.0
    expect_equal(h(30)$temp, 19)
    expect_equal(h(30)$temp_feels_like, 18.9)
    expect_equal(h(30)$dew_point, 14.1)
    expect_equal(h(30)$relative_humidity, 73.3)
    expect_equal(h(30)$uv, 0)
  })

  it("leaves UV NULL/NA where the fixture has an empty radiation object", {
    # hour 167 (2026-12-16T05Z): radiation {}
    expect_true(sa_absent(h(167)$uv))
    expect_equal(h(167)$temp, 25.7)
  })

  it("converts wind m/s to km/h (1 decimal) and degrees to a compass name", {
    # hour 0: 5.556 m/s -> 20.0016 -> 20.0 ; gust 9.774 -> 35.1864 -> 35.2 ; 251.8 deg -> WSW
    expect_equal(h(0)$wind$speed_kilometre, 20)
    expect_equal(h(0)$wind$gust_speed_kilometre, 35.2)
    expect_equal(h(0)$wind$direction, "WSW")
    # hour 1: 243.6 deg -> WSW
    expect_equal(h(1)$wind$direction, "WSW")
    # hour 2: 5.278 -> 19.0008 -> 19.0 ; 9.26 -> 33.336 -> 33.3 ; 232.0 -> SW
    expect_equal(h(2)$wind$speed_kilometre, 19)
    expect_equal(h(2)$wind$gust_speed_kilometre, 33.3)
    expect_equal(h(2)$wind$direction, "SW")
    # hour 24: 122.1 -> ESE ; hour 30: 1.944 -> 6.9984 -> 7.0, gust 4.116 -> 14.8176 -> 14.8, 347.6 -> NNW
    expect_equal(h(24)$wind$direction, "ESE")
    expect_equal(h(30)$wind$speed_kilometre, 7)
    expect_equal(h(30)$wind$gust_speed_kilometre, 14.8)
    expect_equal(h(30)$wind$direction, "NNW")
    # hour 39: 13.3 -> NNE ; hour 86: 349.80002 -> N ; hour 167: 115.9 -> ESE
    expect_equal(h(39)$wind$direction, "NNE")
    expect_equal(h(86)$wind$direction, "N")
    expect_equal(h(167)$wind$direction, "ESE")
  })

  it("rounds the compass as the spec states (354 -> N, 11.3 -> NNE, 0 -> N)", {
    hourly <- sa_read("blax_1hourly.json")
    degs <- c(354, 11.3, 0, 180, 348.7, 348.8)
    first <- hourly$fcst[[1]]$`1hourly`
    first <- first[seq_along(degs)]
    first <- purrr::map2(first, degs, function(x, d) {
      x$atm$surf_air$wind$dirn_10m_deg_t <- d
      x
    })
    hourly$fcst <- list(list(date_utc = hourly$fcst[[1]]$date_utc, `1hourly` = first))
    got <- bom_site_api_hourly_body(hourly, sa_read("blax_3hourly.json"))
    expect_equal(purrr::map_chr(got$data, \(x) x$wind$direction),
                 c("N", "NNE", "N", "S", "NNW", "N"))
    expect_length(got$data, 6)
  })

  it("takes rain from the containing 3-hourly bucket, spread over 3 hours", {
    # hour 0-2 (06Z-08Z): bucket [06Z, 09Z) chance 1, amounts 0
    expect_equal(h(0)$rain$chance, 1)
    expect_equal(h(0)$rain$precipitation_amount_10_percent_chance, 0)
    # hours 117-119 (2026-12-14T03Z-05Z): bucket [03Z, 06Z):
    # any 29 %, 10 % 3.3 mm, 25 % 0.3 mm, 50 % 0.0 -> 1.1 / 0.1 / 0 each hour
    for (i in 117:119) {
      expect_equal(h(i)$rain$chance, 29)
      expect_equal(h(i)$rain$precipitation_amount_10_percent_chance, 1.1)
      expect_equal(h(i)$rain$precipitation_amount_25_percent_chance, 0.1)
      expect_equal(h(i)$rain$precipitation_amount_50_percent_chance, 0)
    }
    # hour 120 (2026-12-14T06Z) is in the NEXT bucket [06Z, 09Z): 27 %, 3.7 / 0.3 / 0.0
    # -> 3.7 / 3 = 1.2333 -> 1.23 ; 0.3 / 3 = 0.1
    expect_equal(h(120)$rain$chance, 27)
    expect_equal(h(120)$rain$precipitation_amount_10_percent_chance, 1.23)
    expect_equal(h(120)$rain$precipitation_amount_25_percent_chance, 0.1)
    # the three hours of a real bucket sum to its total within rounding
    sum10 <- sum(purrr::map_dbl(120:122, \(i) h(i)$rain$precipitation_amount_10_percent_chance))
    expect_lte(abs(sum10 - 3.7), 0.015 + 1e-9)
    # hour 167 (last): bucket [2026-12-16T03Z, 06Z) 22 %, 1.6 mm -> 0.53
    expect_equal(h(167)$rain$chance, 22)
    expect_equal(h(167)$rain$precipitation_amount_10_percent_chance, 0.53)
  })

  it("spreads a synthetic non-zero bucket evenly (3 hours sum to the total)", {
    three <- sa_read("blax_3hourly.json")
    p <- three$fcst[[1]]$`3hourly`[[1]]$atm$surf_air$precip
    expect_equal(three$fcst[[1]]$`3hourly`[[1]]$start_time_utc, "2026-12-09T06:00:00Z")
    p$exceeding_10percentchance_total_mm <- 0.7
    p$exceeding_25percentchance_total_mm <- 0.4
    p$exceeding_50percentchance_total_mm <- 0.1
    p$precip_any_probability_percent <- 40.4
    three$fcst[[1]]$`3hourly`[[1]]$atm$surf_air$precip <- p
    got <- sa_hourly_body(three)
    rain <- purrr::map(got$data[1:3], "rain")
    # 0.7 / 3 = 0.2333 -> 0.23 ; 0.4 / 3 = 0.1333 -> 0.13 ; 0.1 / 3 = 0.0333 -> 0.03 ; 40.4 -> 40
    expect_equal(purrr::map_dbl(rain, "chance"), c(40, 40, 40))
    expect_equal(purrr::map_dbl(rain, "precipitation_amount_10_percent_chance"), rep(0.23, 3))
    expect_equal(purrr::map_dbl(rain, "precipitation_amount_25_percent_chance"), rep(0.13, 3))
    expect_equal(purrr::map_dbl(rain, "precipitation_amount_50_percent_chance"), rep(0.03, 3))
    expect_lte(abs(sum(purrr::map_dbl(rain, "precipitation_amount_10_percent_chance")) - 0.7),
               0.015 + 1e-9)
    # the fourth hour (09Z) is in the next, unchanged bucket
    expect_false(identical(got$data[[4]]$rain$chance, 40))
  })

  it("leaves rain NULL/NA for an hour no 3-hourly bucket contains", {
    three <- sa_read("blax_3hourly.json")
    n <- length(three$fcst)
    # drop the final bucket [2026-12-16T03Z, 06Z): hours 165-167 lose their bucket
    last <- three$fcst[[n]]$`3hourly`
    expect_equal(last[[length(last)]]$start_time_utc, "2026-12-16T03:00:00Z")
    three$fcst[[n]]$`3hourly` <- last[-length(last)]
    got <- sa_hourly_body(three)
    expect_length(got$data, 168)
    for (i in 166:168) {
      r <- got$data[[i]]$rain
      expect_true(sa_absent(r$chance))
      expect_true(sa_absent(r$precipitation_amount_10_percent_chance))
      expect_true(sa_absent(r$precipitation_amount_25_percent_chance))
      expect_true(sa_absent(r$precipitation_amount_50_percent_chance))
    }
    # the hour before still has its bucket ([2026-12-16T00Z, 03Z))
    expect_false(sa_absent(got$data[[165]]$rain$chance))
    # temperatures are unaffected
    expect_equal(got$data[[168]]$temp, 25.7)
  })
})

# ---- the existing parsers accept the bodies -----------------------------

describe("existing parsers accept the mapped bodies", {
  it("bom_parse_webapi_daily() yields daily rows", {
    fc <- bom_parse_webapi_daily(sa_blax_body(), "blax", "bom_forecast")
    expect_gt(nrow(fc), 0)
    expect_canonical_forecast(fc)
    expect_true(all(fc$model == "daily"))
    expect_equal(unique(fc$issue_time), as.POSIXct("2026-12-09 06:00:14", tz = "UTC"))
    expect_setequal(
      unique(fc$variable),
      c("temperature_2m_max", "temperature_2m_min", "precipitation_probability_max",
        "precipitation_sum", "uv_index_max")
    )
    v <- function(var, t, stat = NA_character_) {
      fc$value[fc$variable == var & fc$valid_time == as.POSIXct(t, tz = "UTC") &
                 (fc$stat %in% stat)]
    }
    expect_equal(v("temperature_2m_max", "2026-12-09 13:00:00"), 32.2)
    expect_equal(v("temperature_2m_min", "2026-12-09 13:00:00"), 13.9)
    expect_equal(v("uv_index_max", "2026-12-09 13:00:00"), 12)
    # day 6 (2026-12-13T13Z): 25 % chance amount 4.9 -> stat p75, 75 % amount 0 -> p25
    expect_equal(v("precipitation_sum", "2026-12-13 13:00:00", "p75"), 4.9)
    expect_equal(v("precipitation_sum", "2026-12-13 13:00:00", "p50"), 0.5)
    expect_equal(v("precipitation_probability_max", "2026-12-13 13:00:00"), 58)
    # today (2026-12-08T13Z) has no minimum
    expect_length(v("temperature_2m_min", "2026-12-08 13:00:00"), 0)
    # day 5 has no UV
    expect_length(v("uv_index_max", "2026-12-12 13:00:00"), 0)
  })

  it("bom_parse_webapi_daily_aux() yields text rows and a location row", {
    aux <- bom_parse_webapi_daily_aux(sa_blax_body(), "blax", "bom_forecast", geohash = NA)
    expect_gt(nrow(aux), 0)
    expect_canonical_forecast_aux(aux)
    t2 <- as.POSIXct("2026-12-09 13:00:00", tz = "UTC")
    get <- function(f) aux$value_text[aux$field == f & aux$valid_time == t2]
    expect_equal(get("precis"), "Sunny.")
    expect_equal(get("icon"), "sunny")
    expect_equal(get("fire_danger"), "High")
    expect_equal(get("fire_danger_category"), "High")
    expect_equal(get("uv_category"), "extreme")
    expect_match(get("forecast"), "^Sunny\\. Light winds becoming southeasterly")
    loc <- aux$value_text[aux$field == "location"]
    expect_length(loc, 1)
    expect_match(loc, "test label", fixed = TRUE)
  })

  it("bom_parse_webapi_hourly() yields hourly rows with sensible wind", {
    fc <- bom_parse_webapi_hourly(sa_hourly_body(), "blax", "bom_forecast")
    expect_gt(nrow(fc), 0)
    expect_canonical_forecast(fc)
    expect_true(all(fc$model == "hourly"))
    expect_equal(unique(fc$issue_time), as.POSIXct("2026-12-09 05:50:02", tz = "UTC"))
    expect_setequal(
      unique(fc$variable),
      c("temperature_2m", "apparent_temperature", "dewpoint_2m", "relative_humidity_2m",
        "wind_speed_10m", "wind_gusts_10m", "wind_direction_10m", "uv_index",
        "precipitation_probability", "precipitation")
    )
    expect_equal(sum(fc$variable == "temperature_2m"), 168)
    v <- function(var, t, stat = NA_character_) {
      fc$value[fc$variable == var & fc$valid_time == as.POSIXct(t, tz = "UTC") &
                 (fc$stat %in% stat)]
    }
    t0 <- "2026-12-09 06:00:00"
    expect_equal(v("temperature_2m", t0), 33.1)
    expect_equal(v("relative_humidity_2m", t0), 9.5)
    # speed in m/s ~ the original 5.556 (20.0 km/h / 3.6) ; gust ~ 9.774 (35.2 / 3.6 = 9.78)
    expect_equal(v("wind_speed_10m", t0), 5.556, tolerance = 0.01)
    expect_equal(v("wind_gusts_10m", t0), 9.774, tolerance = 0.01)
    # WSW = 247.5 degrees
    expect_equal(v("wind_direction_10m", t0), 247.5)
    expect_equal(v("uv_index", t0), 2.7)
    expect_equal(v("precipitation_probability", t0), 1)
    # hour 118 (2026-12-14T04Z): 29 %, 1.1 / 0.1 / 0 mm at p90 / p75 / p50
    t118 <- "2026-12-14 04:00:00"
    expect_equal(v("precipitation_probability", t118), 29)
    expect_equal(v("precipitation", t118, "p90"), 1.1)
    expect_equal(v("precipitation", t118, "p75"), 0.1)
    expect_equal(v("precipitation", t118, "p50"), 0)
    # last hour has no UV value
    expect_length(v("uv_index", "2026-12-16 05:00:00"), 0)
  })
})

# ---- rungs ----------------------------------------------------------------

describe(".bom_site_api_daily_rung()", {
  it("is the http rung 'site_api' for the daily product", {
    rung <- .bom_site_api_daily_rung()
    expect_equal(rung$id, "site_api")
    expect_equal(rung$kind, "http")
    expect_equal(rung$applies_to, "precis_daily")
    expect_true(is.function(rung$fetch_fn))
  })

  it("fetches daily and texts with the right URLs, query and User-Agent", {
    rec <- new.env()
    sa_mock_net(rec)
    out <- .bom_site_api_daily_rung()$fetch_fn(sa_request(), now = prod_now())
    expect_length(rec$calls, 2)
    daily <- rec$calls[[which(grepl("/forecasts/daily/", sa_urls(rec)))]]
    expect_equal(daily$url, "https://api.bom.gov.au/apikey/v1/forecasts/daily/648/225")
    expect_equal(daily$values[daily$names == "timezone"], "Australia/Sydney")
    texts <- rec$calls[[which(grepl("/forecasts/texts", sa_urls(rec)))]]
    expect_equal(texts$url, "https://api.bom.gov.au/apikey/v1/forecasts/texts")
    expect_equal(texts$values[texts$names == "aac"], c("NSW_PT114", "NSW_FW004"))
    expect_equal(texts$values[texts$names == "timezone"], "Australia/Sydney")
    for (cl in rec$calls) {
      ua <- cl$headers[["User-Agent"]]
      expect_true(is.character(ua) && nzchar(ua))
    }
    expect_named(out, c("forecast", "aux"), ignore.order = TRUE)
    expect_gt(nrow(out$forecast), 0)
    expect_true(all(out$forecast$model == "daily"))
    expect_true(all(out$forecast$site_id == "blax"))
    expect_equal(out$forecast$value[out$forecast$variable == "temperature_2m_max" &
                                     out$forecast$valid_time == as.POSIXct("2026-12-09 13:00:00", tz = "UTC")],
                 32.2)
    # the aux location row says where the forecast came from
    loc <- out$aux$value_text[out$aux$field == "location"]
    expect_match(loc, "BOM website API grid 648/225; text NSW_PT114", fixed = TRUE)
    expect_true("precis" %in% out$aux$field)
    expect_equal(out$aux$value_text[out$aux$field == "fire_danger" &
                                      out$aux$valid_time == as.POSIXct("2026-12-09 13:00:00", tz = "UTC")],
                 "High")
  })

  it("carries on without text when the texts fetch fails", {
    rec <- new.env()
    sa_mock_net(rec, texts_fails = TRUE)
    out <- .bom_site_api_daily_rung()$fetch_fn(sa_request(), now = prod_now())
    expect_gt(nrow(out$forecast), 0)
    expect_true("temperature_2m_max" %in% out$forecast$variable)
    expect_false(any(out$aux$field %in% c("precis", "forecast", "fire_danger")))
    expect_match(out$aux$value_text[out$aux$field == "location"], "grid 648/225", fixed = TRUE)
  })

  it("aborts bom_rung_unconfigured, without any request, when site_api is NULL", {
    rec <- new.env()
    sa_mock_net(rec)
    expect_error(
      .bom_site_api_daily_rung()$fetch_fn(sa_request(site_api = NULL), now = prod_now()),
      class = "meteoTidy_error_bom_rung_unconfigured"
    )
    expect_length(rec$calls, 0)
  })
})

describe(".bom_site_api_hourly_rung()", {
  it("is the http rung 'site_api' for the hourly product", {
    rung <- .bom_site_api_hourly_rung()
    expect_equal(rung$id, "site_api")
    expect_equal(rung$kind, "http")
    expect_equal(rung$applies_to, "forecast_hourly")
  })

  it("fetches 1hourly and 3hourly and returns hourly rows", {
    rec <- new.env()
    sa_mock_net(rec)
    out <- .bom_site_api_hourly_rung()$fetch_fn(sa_request(product = "forecast_hourly"), now = prod_now())
    urls <- sa_urls(rec)
    expect_setequal(urls, c(
      "https://api.bom.gov.au/apikey/v1/forecasts/1hourly/648/225",
      "https://api.bom.gov.au/apikey/v1/forecasts/3hourly/648/225"
    ))
    for (cl in rec$calls) {
      expect_equal(cl$values[cl$names == "timezone"], "Australia/Sydney")
      expect_true(nzchar(cl$headers[["User-Agent"]]))
    }
    expect_true(all(out$forecast$model == "hourly"))
    expect_equal(sum(out$forecast$variable == "temperature_2m"), 168)
    expect_true("precipitation" %in% out$forecast$variable)
  })

  it("aborts bom_rung_unconfigured when site_api is NULL", {
    rec <- new.env()
    sa_mock_net(rec)
    expect_error(
      .bom_site_api_hourly_rung()$fetch_fn(
        sa_request(site_api = NULL, product = "forecast_hourly"), now = prod_now()
      ),
      class = "meteoTidy_error_bom_rung_unconfigured"
    )
    expect_length(rec$calls, 0)
  })
})

describe("the web-API hourly rung without a geohash", {
  it("aborts bom_rung_unconfigured so the ladder moves on", {
    rec <- new.env()
    sa_mock_net(rec)
    expect_error(
      .bom_webapi_hourly_rung()$fetch_fn(
        list(product = "forecast_hourly", site_id = "blax", source = "bom_forecast",
             geohash = NA, site_api = sa_cfg()),
        now = prod_now()
      ),
      class = "meteoTidy_error_bom_rung_unconfigured"
    )
    expect_length(rec$calls, 0)
  })
})

# ---- request and adapter ---------------------------------------------------------

describe(".bom_forecast_request() carries the site_api config", {
  it("adds the configured list", {
    site <- sa_site()
    adapter <- source_bom_forecast(store_root = site_store_root(site), allow_web_api = TRUE)
    req <- .bom_forecast_request(adapter, site, "precis_daily")
    expect_equal(req$site_api, sa_cfg())
  })

  it("adds NULL for a site without site_api", {
    site <- make_test_site(env = environment())
    adapter <- source_bom_forecast(store_root = site_store_root(site), allow_web_api = TRUE)
    req <- .bom_forecast_request(adapter, site, "precis_daily")
    expect_true("site_api" %in% names(req))
    expect_null(req$site_api)
  })
})

describe("source_bom_forecast() daily ladder", {
  it("is web_api -> site_api -> ftp_feeds when the web API is allowed", {
    adapter <- source_bom_forecast(store_root = withr::local_tempdir(), allow_web_api = TRUE)
    expect_equal(
      purrr::map_chr(adapter@ladder, "id"),
      c("web_api", "site_api", "ftp_feeds")
    )
    expect_match(paste(format(adapter), collapse = "\n"),
                 "daily rungs: web_api -> site_api -> ftp_feeds", fixed = TRUE)
  })

  it("is site_api -> ftp_feeds when old_web_api = FALSE (the old API is gone)", {
    adapter <- source_bom_forecast(store_root = withr::local_tempdir(),
                                   allow_web_api = TRUE, old_web_api = FALSE)
    expect_equal(purrr::map_chr(adapter@ladder, "id"), c("site_api", "ftp_feeds"))
  })

  it("builds an adapter with old_web_api from a source config", {
    adapter <- meteoTidy:::.adapter_from_source_config(
      "bom_forecast",
      list(adapter = "bom_forecast", allow_web_api = TRUE, old_web_api = FALSE,
           store_root = withr::local_tempdir())
    )
    expect_equal(purrr::map_chr(adapter@ladder, "id"), c("site_api", "ftp_feeds"))
    expect_false(adapter@old_web_api)
  })

  it("is only ftp_feeds when the web API is not allowed", {
    adapter <- source_bom_forecast(store_root = withr::local_tempdir(), allow_web_api = FALSE)
    expect_equal(purrr::map_chr(adapter@ladder, "id"), "ftp_feeds")
  })
})

describe("fetch_forecast() falls through from the dead old API to site_api", {
  it("returns daily and hourly rows when api.weather.bom.gov.au answers 403", {
    rec <- new.env()
    sa_mock_net(rec, old_api = 403L)
    site <- site_set_resolved(make_prod_site("blax"), c("bom", "site_api"), sa_cfg())
    adapter <- source_bom_forecast(store_root = site_store_root(site), allow_web_api = TRUE)
    fc <- fetch_forecast(adapter, site, adapter@provides,
                         list(from = prod_now() - 86400, to = prod_now()), now = prod_now())
    expect_canonical_forecast(fc)
    expect_setequal(unique(fc$model), c("daily", "hourly"))
    daily <- fc[fc$model == "daily", ]
    hourly <- fc[fc$model == "hourly", ]
    expect_equal(unique(daily$issue_time), as.POSIXct("2026-12-09 06:00:14", tz = "UTC"))
    expect_equal(unique(hourly$issue_time), as.POSIXct("2026-12-09 05:50:02", tz = "UTC"))
    expect_equal(
      daily$value[daily$variable == "temperature_2m_max" &
                    daily$valid_time == as.POSIXct("2026-12-09 13:00:00", tz = "UTC")],
      32.2
    )
    expect_equal(length(unique(hourly$valid_time)), 168)
    # the old API was tried first, then the site API; the FTP feed was not needed
    urls <- sa_urls(rec)
    expect_true(any(grepl("api\\.weather\\.bom\\.gov\\.au", urls)))
    expect_true(any(grepl("api\\.bom\\.gov\\.au/apikey/v1/forecasts/daily/648/225", urls)))
    expect_false(any(grepl("reg\\.bom\\.gov\\.au", urls)))
    aux <- attr(fc, "aux")
    expect_match(aux$value_text[aux$field == "location"], "grid 648/225", fixed = TRUE)
  })

  it("never asks the old API when old_web_api = FALSE (daily and hourly)", {
    rec <- new.env()
    sa_mock_net(rec, old_api = 403L)
    site <- site_set_resolved(make_prod_site("blax"), c("bom", "site_api"), sa_cfg())
    adapter <- source_bom_forecast(store_root = site_store_root(site),
                                   allow_web_api = TRUE, old_web_api = FALSE)
    fc <- fetch_forecast(adapter, site, adapter@provides,
                         list(from = prod_now() - 86400, to = prod_now()), now = prod_now())
    expect_setequal(unique(fc$model), c("daily", "hourly"))
    expect_false(any(grepl("api\\.weather\\.bom\\.gov\\.au", sa_urls(rec))))
  })

  it("serves a site that has site_api but no geohash (daily and hourly)", {
    rec <- new.env()
    sa_mock_net(rec) # the old API must not be called: no geohash
    site <- sa_site()
    adapter <- source_bom_forecast(store_root = site_store_root(site), allow_web_api = TRUE)
    fc <- fetch_forecast(adapter, site, adapter@provides,
                         list(from = prod_now() - 86400, to = prod_now()), now = prod_now())
    expect_setequal(unique(fc$model), c("daily", "hourly"))
    expect_equal(length(unique(fc$valid_time[fc$model == "hourly"])), 168)
    expect_false(any(grepl("api\\.weather\\.bom\\.gov\\.au", sa_urls(rec))))
  })

  it("does not use site_api when the web API is not allowed", {
    rec <- new.env()
    sa_mock_net(rec)
    site <- site_set_resolved(sa_site(), c("bom", "aac"), "NSW_PT129")
    adapter <- source_bom_forecast(store_root = site_store_root(site), allow_web_api = FALSE)
    fc <- fetch_forecast(adapter, site, adapter@provides,
                         list(from = prod_now() - 86400, to = prod_now()), now = prod_now())
    expect_true(all(fc$model == "daily_precis"))
    expect_false(any(grepl("api\\.bom\\.gov\\.au", sa_urls(rec))))
  })
})
