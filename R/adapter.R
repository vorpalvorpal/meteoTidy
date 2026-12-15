# Plan 04 — the adapter contract: S7 base class, `fetch()`/`fetch_forecast()`/
# `resolve_station()` generics, and the return-contract checker every
# adapter's `fetch()` runs on its own output before returning.
#
# This is the interface Plans 05-08 (Open-Meteo, SILO/GHCNh, BOM, ECMWF)
# implement for specific external sources; it is also the interface a user
# can implement for a bespoke source (SCOPING §5).

#' The meteoTidy adapter contract
#'
#' `met_adapter` is the S7 base class every acquisition adapter extends
#' (`source_rest()`, `source_file()`, and provider-specific adapters added by
#' later plans). It carries only the properties shared by every adapter; the
#' actual fetch behaviour is implemented by [fetch()] methods on subclasses.
#'
#' @param source_id Single string, the `source` value stamped into every row
#'   returned by this adapter's [fetch()] (e.g. `"site_aws"`, `"silo"`,
#'   `"openmeteo"`).
#' @param provides Character vector of dictionary variable names this adapter
#'   can return.
#' @param cadence A documentation/scheduling hint, not enforced. Usually a
#'   single string, one of `"hourly"`, `"daily"`, `"subdaily"`, `"per_issue"`.
#'   An adapter may instead give a structured list when a simple label isn't
#'   enough — e.g. `source_ghcnh()` (Plan 06) sets `cadence = list(live =
#'   FALSE, lag_days = 7)` so the pipeline (Plan 16) can programmatically tell
#'   a best-effort backfill source apart from a live-head one.
#'
#' @return A `met_adapter` S7 object. In practice, users construct a subclass
#'   ([source_rest()], [source_file()]) rather than `met_adapter()` directly.
#' @family adapter
#' @export
#' @examples
#' met_adapter(source_id = "example", provides = "temperature_2m")
met_adapter <- S7::new_class(
  "met_adapter",
  package = "meteoTidy",
  properties = list(
    source_id = S7::class_character,
    provides = S7::class_character,
    cadence = S7::class_any
  )
)

#' Fetch canonical observations from an adapter
#'
#' The core of the adapter contract (SCOPING §5): every adapter implements a
#' `fetch()` method returning a canonical long observation tibble (see the
#' internal `new_obs()`) for the requested `variables` over `window`.
#'
#' Implementations must:
#' 1. Request/parse only the requested `variables` (intersected with
#'    `provides`).
#' 2. Convert every value to canonical units via `to_canonical()` **before**
#'    returning (SCOPING §3.1 unit pinning).
#' 3. Stamp `source = source_id`, an appropriate `method`, and
#'    `qc_flag = "ok"` (QC happens later; the adapter asserts nothing about
#'    quality beyond "as delivered").
#' 4. Return an empty (0-row) canonical table, not `NULL`, when the source has
#'    no data for `window`.
#'
#' @param adapter A [met_adapter()] subclass instance.
#' @param site A `met_site` object (see Plan 02).
#' @param variables Character vector of dictionary variable names requested.
#' @param window A list with `from`/`to`, both UTC `POSIXct` scalars.
#' @param now Injectable clock; defaults to `.now()`.
#'
#' @return A canonical long observation tibble.
#' @family adapter
#' @export
fetch <- S7::new_generic(
  "fetch", "adapter",
  function(adapter, site, variables, window, now = .now()) {
    S7::S7_dispatch()
  }
)

#' Fetch canonical forecasts from an adapter
#'
#' Like [fetch()], but for forecast products (see the internal
#' `new_forecast()`). The default method aborts class `"no_forecast_support"`;
#' only adapters that implement forecast retrieval (Open-Meteo, BOM, ECMWF —
#' Plans 05/07/08) override it.
#'
#' @inheritParams fetch
#' @param issue_window A list with `from`/`to`, both UTC `POSIXct` scalars,
#'   bounding the forecast issue times of interest.
#'
#' @return A canonical forecast tibble.
#' @family adapter
#' @export
fetch_forecast <- S7::new_generic(
  "fetch_forecast", "adapter",
  function(adapter, site, variables, issue_window, now = .now()) {
    S7::S7_dispatch()
  }
)

S7::method(fetch_forecast, met_adapter) <- function(
  adapter, site, variables, issue_window, now = .now()
) {
  abort_meteo(
    c(
      "{.arg adapter} ({.cls {class(adapter)[1]}}) does not support forecast retrieval.",
      "i" = "Only Open-Meteo/BOM/ECMWF adapters implement {.fn fetch_forecast}."
    ),
    class = "no_forecast_support"
  )
}

#' Fetch canonical forecast_aux rows from an adapter
#'
#' A deliberate, documented extension of the Plan 04 adapter contract, added
#' in Plan 07: the first adapter with a non-numeric forecast companion table
#' as a first-class fetch path is BOM's précis product (short/extended text,
#' fire-danger and UV categories). Like [fetch_forecast()], the default
#' method aborts (class `"no_forecast_aux_support"`); only adapters that
#' implement it (currently `source_bom_forecast()`) override it.
#'
#' @param adapter A [met_adapter()] subclass instance.
#' @param site A `met_site` object.
#' @param window A list with `from`/`to`, both UTC `POSIXct` scalars.
#' @param now Injectable clock; defaults to `.now()`.
#'
#' @return A canonical forecast_aux tibble.
#' @family adapter
#' @export
fetch_forecast_aux <- S7::new_generic(
  "fetch_forecast_aux", "adapter",
  function(adapter, site, window, now = .now()) {
    S7::S7_dispatch()
  }
)

S7::method(fetch_forecast_aux, met_adapter) <- function(adapter, site, window, now = .now()) {
  abort_meteo(
    c(
      "{.arg adapter} ({.cls {class(adapter)[1]}}) does not support forecast_aux retrieval.",
      "i" = "Only adapters with a non-numeric forecast companion table (e.g. BOM precis) implement {.fn fetch_forecast_aux}." # nolint: line_length_linter.
    ),
    class = "no_forecast_aux_support"
  )
}

#' Resolve a site's external station/grid identifier for an adapter
#'
#' Some adapters (BOM, GHCNh, SILO — Plans 06-07) need to resolve a site's
#' coordinates to an external station or grid identifier before they can
#' fetch data, and cache the result on the site's `resolved` slot (see
#' `site_resolved()`/`site_set_resolved()`). The default method is a no-op:
#' it returns `site` unchanged, which is correct for adapters (like
#' `source_rest()`/`source_file()`) that need no such resolution.
#'
#' @param adapter A [met_adapter()] subclass instance.
#' @param site A `met_site` object.
#' @param ... Passed on to specific methods. `source_ghcnh()` (Plan 06)
#'   accepts `n` here: how many nearest stations to resolve. `n = 1`
#'   (default) sets `c("ghcnh", "station_id")` and
#'   `c("ghcnh", "distance_km")`; `n > 1` additionally sets
#'   `c("ghcnh", "station_ids")` to the `n` nearest ids, ascending distance.
#'
#' @return A `met_site` object (possibly with `resolved` updated).
#' @family adapter
#' @export
resolve_station <- S7::new_generic("resolve_station", "adapter", function(adapter, site, ...) {
  S7::S7_dispatch()
})

S7::method(resolve_station, met_adapter) <- function(adapter, site, ...) {
  site
}

#' Check that a fetched table honours the adapter contract
#'
#' An internal, belt-and-braces contract checker every adapter's `fetch()`
#' runs on its own output before returning: validates that `x` is a
#' well-formed canonical observation table, that `source` is uniformly
#' `adapter@source_id`, and that every `variable` present in `x` is one of
#' the requested `variables`. This is what guarantees a *user-written*
#' adapter that passes its tests actually honours the contract (SCOPING §5).
#'
#' @param x A tibble, the candidate canonical observation table.
#' @param adapter A [met_adapter()] subclass instance.
#' @param variables Character vector of the variables that were requested.
#'
#' @return `x`, invisibly, if it satisfies the contract.
#' @keywords internal
#' @noRd
check_fetch_result <- function(x, adapter, variables) {
  x <- new_obs(x)

  sources <- unique(x$source)
  if (length(sources) > 1) {
    abort_meteo(
      c(
        "{.arg x} must have a uniform {.field source} column.",
        "x" = "Found {.val {sources}}."
      ),
      class = "source_not_uniform"
    )
  }

  unrequested <- setdiff(unique(x$variable), variables)
  if (length(unrequested) > 0) {
    abort_meteo(
      c(
        "{cli::qty(length(unrequested))}{.arg x} contains variable{?s} that {?was/were} not requested.", # nolint: line_length_linter.
        "x" = "Unrequested: {.val {unrequested}}.",
        "i" = "Requested: {.val {variables}}."
      ),
      class = "unrequested_variable"
    )
  }

  invisible(x)
}

# Adapter names that are recognised (so they get a specific, tested stub
# error) but not yet implemented. "silo"/"ghcnh" moved out of this list in
# Plan 06, "bom_forecast"/"bom_obs" in Plan 07, "ecmwf" in Plan 08, which wire
# them to real constructors below.
.adapter_not_yet_implemented_names <- function() {
  character(0)
}

# Build one met_adapter from a single named entry of site_sources(site),
# e.g. list(adapter = "rest", endpoint = ..., mapping = ...). A `provides`
# entry narrows any adapter kind's variables (see .narrow_provides()).
.adapter_from_source_config <- function(source_name, config) {
  adapter <- .adapter_from_source_config_impl(source_name, config)
  if (!is.null(config$provides) && !(config$adapter %in% c("rest", "file", "openmeteo"))) {
    adapter@provides <- .narrow_provides(adapter@provides, config$provides, source_name)
  }
  adapter
}

.adapter_from_source_config_impl <- function(source_name, config) {
  kind <- config$adapter
  if (is.null(kind)) {
    abort_meteo(
      "Source {.val {source_name}} is missing an {.field adapter} field.",
      class = "unknown_adapter"
    )
  }

  if (kind == "rest") {
    return(source_rest(
      source_id = source_name,
      endpoint = config$endpoint,
      mapping = config$mapping,
      auth = config$auth %||% "none",
      token_env = config$token_env,
      provides = config$provides,
      cadence = config$cadence %||% "hourly"
    ))
  }

  if (kind == "file") {
    return(source_file(
      source_id = source_name,
      glob = config$glob,
      mapping = config$mapping,
      provides = config$provides,
      cadence = config$cadence %||% "daily"
    ))
  }

  if (kind == "openmeteo") {
    return(source_openmeteo(
      product = config$product %||% "forecast",
      models = if (is.null(config$models)) NULL else as.character(unlist(config$models)),
      api_key_env = config$api_key_env,
      source_id = source_name,
      provides = config$provides,
      forecast_days = config$forecast_days
    ))
  }

  if (kind == "silo") {
    return(source_silo(
      api_key_env = config$api_key_env,
      dataset = config$dataset %||% "patched_point",
      source_id = source_name
    ))
  }

  if (kind == "ghcnh") {
    return(source_ghcnh(source_id = source_name))
  }

  if (kind == "bom_forecast") {
    return(source_bom_forecast(
      allow_web_api = config$allow_web_api %||% FALSE,
      old_web_api = config$old_web_api %||% TRUE,
      store_root = config$store_root,
      source_id = source_name,
      products = as.character(unlist(config$products %||% c("daily", "hourly")))
    ))
  }

  if (kind == "bom_obs") {
    return(source_bom_obs(
      allow_web_api = config$allow_web_api %||% FALSE,
      store_root = config$store_root,
      source_id = source_name
    ))
  }

  if (kind == "eagleio") {
    return(source_eagleio(
      nodes = config$nodes,
      api_key_env = config$api_key_env %||% "EAGLE_API_KEY",
      source_id = source_name,
      base_url = config$base_url %||% "https://api.eagle.io/api/v1",
      stale_after_hours = config$stale_after_hours %||% 6
    ))
  }

  if (kind == "ecmwf") {
    return(source_ecmwf(
      stream = config$stream %||% "enfo",
      resolution = config$resolution %||% "0p25",
      source_id = source_name
    ))
  }

  if (kind %in% .adapter_not_yet_implemented_names()) {
    abort_meteo(
      c(
        "Adapter kind {.val {kind}} (source {.val {source_name}}) is not yet implemented.",
        "i" = "This is a temporary stub; a later plan replaces it with a real adapter."
      ),
      class = "adapter_not_yet_implemented"
    )
  }

  abort_meteo(
    c(
      "Source {.val {source_name}} declares unknown adapter kind {.val {kind}}.",
      "i" = "Recognised kinds: {.val {c('rest', 'file', 'openmeteo', 'silo', 'ghcnh', 'bom_forecast', 'bom_obs', 'ecmwf', 'eagleio', .adapter_not_yet_implemented_names())}}." # nolint: line_length_linter.
    ),
    class = "unknown_adapter"
  )
}

#' Build the adapters configured for a site
#'
#' Reads a site's `sources` configuration (see `site_sources()`, populated
#' from YAML by Plan 02) and constructs one [met_adapter()] per entry,
#' dispatching on each source's `adapter` field: `"rest"` builds a
#' [source_rest()], `"file"` builds a [source_file()], `"openmeteo"` builds a
#' [source_openmeteo()], `"silo"` builds a [source_silo()], `"ghcnh"` builds a
#' [source_ghcnh()], `"bom_forecast"` builds a [source_bom_forecast()],
#' `"bom_obs"` builds a [source_bom_obs()], `"ecmwf"` builds a
#' [source_ecmwf()]. Anything else aborts `"unknown_adapter"`.
#'
#' @param site A `met_site` object.
#'
#' @return A named list of [met_adapter()] objects, named by source name.
#' @family adapter
#' @export
adapters_for_site <- function(site) {
  sources <- site_sources(site)
  adapters <- lapply(names(sources), function(nm) {
    cfg <- sources[[nm]]
    # BOM adapters persist breaker state under a store_root; default it to
    # the site's own store rather than requiring it in every source block.
    cfg$store_root <- cfg$store_root %||% site_store_root(site)
    .adapter_from_source_config(nm, cfg)
  })
  names(adapters) <- names(sources)
  adapters
}

# Narrow an adapter's default `provides` to a configured subset (problem 6 of
# the production review: site YAML could not narrow what a built-in adapter
# requests, so e.g. the Open-Meteo ensemble always asked for every dictionary
# variable and got HTTP 400/429). NULL keeps the defaults; naming a variable
# the adapter cannot serve is a configuration error, not a silent no-op.
.narrow_provides <- function(defaults, provides, source_id) {
  if (is.null(provides)) {
    return(defaults)
  }
  provides <- as.character(unlist(provides, use.names = FALSE))
  unknown <- setdiff(provides, defaults)
  if (length(unknown) > 0) {
    abort_meteo(
      c(
        "Source {.val {source_id}} cannot provide {.val {unknown}}.",
        "i" = "It can provide: {.val {defaults}}."
      ),
      class = "bad_provides"
    )
  }
  provides
}
